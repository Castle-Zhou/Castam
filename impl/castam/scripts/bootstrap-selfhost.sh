#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
castam_dir="$repo_root/impl/castam"
dist_bin="$castam_dir/dist/castam"
native_c_seed="$castam_dir/dist/castam-cir-c"
native_cl_seed="$castam_dir/dist/castam-cir"

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-bootstrap-selfhost.XXXXXX")
staging_bin=""
cleanup() {
  if [ -n "$staging_bin" ] && [ -f "$staging_bin" ]; then
    rm -f "$staging_bin"
  fi
  if [ "${KEEP_BOOTSTRAP_TMP:-0}" != "1" ]; then
    rm -rf "$tmp_dir"
  fi
}
trap cleanup EXIT
trap 'cleanup; exit 130' INT
trap 'cleanup; exit 143' TERM
trap 'cleanup; exit 129' HUP

if [ "${KEEP_BOOTSTRAP_TMP:-0}" = "1" ]; then
  echo "Keeping bootstrap temp dir: $tmp_dir"
fi

hard_stack=$(ulimit -Hs 2>/dev/null || true)
if [ -n "$hard_stack" ] && [ "$hard_stack" != "unlimited" ]; then
  ulimit -s "$hard_stack" 2>/dev/null || true
fi

now_s() {
  if command -v perl >/dev/null 2>&1; then
    perl -MTime::HiRes=time -e 'printf "%.3f\n", time'
  else
    date +%s
  fi
}

elapsed_s() {
  awk -v a="$1" -v b="$2" 'BEGIN { printf "%.2fs", b - a }'
}

sha256_file() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" | awk '{ print $1 }'
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | awk '{ print $1 }'
  else
    echo "unavailable"
  fi
}

# Ensure libcastam_rt.a is built and current
"$script_dir/build-c-rt.sh" >/dev/null

# Stage 1: Produce seed native compiler binary ($tmp_dir/castam-stage1)
t0=$(now_s)
if [ -n "${SEED_BIN:-}" ]; then
  if [ ! -x "$SEED_BIN" ]; then
    echo "SEED_BIN is not executable: $SEED_BIN" >&2
    exit 1
  fi
  stage1_kind="native seed ($SEED_BIN)"
  CTM_CHECK_LEAKS=1 "$SEED_BIN" emit-c "$castam_dir" -o "$tmp_dir/stage1.c"
else
  heap_mb="${STAGE1_HEAP_MB:-8192}"
  sbcl --dynamic-space-size "$heap_mb" \
    --noinform --disable-debugger --non-interactive \
    --eval '(require :asdf)' \
    --eval '(let ((argv (rest sb-ext:*posix-argv*)))
              (asdf:load-asd (truename (first argv)))
              (let ((*compile-verbose* nil) (*load-verbose* nil))
                (asdf:load-system :castam :silent t))
              (uiop:quit (uiop:symbol-call :castam :run-cli (rest argv))))' \
    --end-toplevel-options \
    "$repo_root/impl/cl/castam.asd" \
    export-erased "$castam_dir" --out "$tmp_dir/stage1.sexp"

  if [ "${FORCE_CL_SEED:-0}" != "1" ] && [ -x "$native_c_seed" ]; then
    stage1_kind="CL export + castam-cir-c"
    CTM_CHECK_LEAKS=1 "$native_c_seed" emit-c "$tmp_dir/stage1.sexp" -o "$tmp_dir/stage1.c"
  elif [ -x "$native_cl_seed" ]; then
    stage1_kind="CL export + castam-cir"
    "$native_cl_seed" emit-c "$tmp_dir/stage1.sexp" -o "$tmp_dir/stage1.c"
  else
    stage1_kind="CL export + CL interpreter"
    sbcl --dynamic-space-size "$heap_mb" \
      --noinform --disable-debugger --non-interactive \
      --eval '(require :asdf)' \
      --eval '(let ((argv (rest sb-ext:*posix-argv*)))
                (asdf:load-asd (truename (first argv)))
                (let ((*compile-verbose* nil) (*load-verbose* nil))
                  (asdf:load-system :castam :silent t))
                (uiop:quit (uiop:symbol-call :castam :run-cli (rest argv))))' \
      --end-toplevel-options \
      "$repo_root/impl/cl/castam.asd" \
      run "$castam_dir" -- emit-c "$tmp_dir/stage1.sexp" -o "$tmp_dir/stage1.c"
  fi
fi
t1=$(now_s)
stage1_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage1_bin="$tmp_dir/castam-stage1"
t0=$(now_s)
"$script_dir/build-c-bin.sh" "$tmp_dir/stage1.c" "$stage1_bin"
t1=$(now_s)
stage1_build_elapsed=$(elapsed_s "$t0" "$t1")

# Stage 2: 100% CL-free self-compilation (stage1 -> stage2.c -> castam-stage2)
t0=$(now_s)
CTM_CHECK_LEAKS=1 "$stage1_bin" emit-c "$castam_dir" -o "$tmp_dir/stage2.c"
t1=$(now_s)
stage2_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage2_bin="$tmp_dir/castam-stage2"
t0=$(now_s)
"$script_dir/build-c-bin.sh" "$tmp_dir/stage2.c" "$stage2_bin"
t1=$(now_s)
stage2_build_elapsed=$(elapsed_s "$t0" "$t1")

# Stage 3: 100% CL-free fixed-point verification (stage2 -> stage3.c)
t0=$(now_s)
CTM_CHECK_LEAKS=1 "$stage2_bin" emit-c "$castam_dir" -o "$tmp_dir/stage3.c"
t1=$(now_s)
stage3_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage1_bytes=$(wc -c < "$tmp_dir/stage1.c" | tr -d ' ')
stage2_bytes=$(wc -c < "$tmp_dir/stage2.c" | tr -d ' ')
stage3_bytes=$(wc -c < "$tmp_dir/stage3.c" | tr -d ' ')
stage2_sha=$(sha256_file "$tmp_dir/stage2.c")
stage3_sha=$(sha256_file "$tmp_dir/stage3.c")

if ! cmp -s "$tmp_dir/stage2.c" "$tmp_dir/stage3.c"; then
  echo "FIXED POINT FAILED: stage2.c != stage3.c" >&2
  echo "  stage2.c: $stage2_bytes bytes, sha256=$stage2_sha" >&2
  echo "  stage3.c: $stage3_bytes bytes, sha256=$stage3_sha" >&2
  diff -u "$tmp_dir/stage2.c" "$tmp_dir/stage3.c" | head -n 60 >&2
  exit 1
fi

mkdir -p "$(dirname -- "$dist_bin")"
staging_bin="${dist_bin}.tmp.$$"
cp "$stage2_bin" "$staging_bin"
chmod +x "$staging_bin"
mv -f "$staging_bin" "$dist_bin"
staging_bin=""

bin_bytes=$(wc -c < "$dist_bin" | tr -d ' ')

echo "Self-Hosting Bootstrap Summary (100% CL-Free Fixed Point):"
echo "  Stage 1 ($stage1_kind) -> stage1.c: $stage1_emit_elapsed ($stage1_bytes bytes)"
echo "  Stage 1 C11 build:                  $stage1_build_elapsed"
echo "  Stage 2 (CL-free, 0 leaks) -> stage2.c: $stage2_emit_elapsed ($stage2_bytes bytes)"
echo "    sha256: $stage2_sha"
echo "  Stage 2 C11 build:                  $stage2_build_elapsed ($dist_bin, $bin_bytes bytes)"
echo "  Stage 3 (CL-free, 0 leaks) -> stage3.c: $stage3_emit_elapsed ($stage3_bytes bytes)"
echo "    sha256: $stage3_sha"
echo "  FIXED POINT OK: stage2.c == stage3.c"
