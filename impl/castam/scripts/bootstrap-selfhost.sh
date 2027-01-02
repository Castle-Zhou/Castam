#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
castam_dir="$repo_root/impl/castam"
dist_bin="$castam_dir/dist/castam"
native_c_seed="$castam_dir/dist/castam-cir-c"
native_cl_seed="$castam_dir/dist/castam-cir"

split_chunks="${CTM_SPLIT_CHUNKS:-16}"
case "$split_chunks" in
  ''|*[!0-9]*)
    echo "invalid CTM_SPLIT_CHUNKS value: $split_chunks" >&2
    exit 1
    ;;
esac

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

sha256_stdin() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 | awk '{ print $1 }'
  elif command -v sha256sum >/dev/null 2>&1; then
    sha256sum | awk '{ print $1 }'
  else
    echo "unavailable"
  fi
}

sha256_target() {
  if [ -d "$1" ]; then
    (
      cd "$1"
      LC_ALL=C sh -c 'for f in *; do [ -f "$f" ] || continue; printf "%s\n" "$f"; cat -- "$f"; done'
    ) | sha256_stdin
  else
    sha256_stdin < "$1"
  fi
}

bytes_target() {
  if [ -d "$1" ]; then
    (
      cd "$1"
      LC_ALL=C sh -c 'for f in *; do [ -f "$f" ] || continue; cat -- "$f"; done'
    ) | wc -c | tr -d ' '
  else
    wc -c < "$1" | tr -d ' '
  fi
}

file_count_dir() {
  (
    cd "$1"
    n=0
    for f in *; do
      [ -f "$f" ] || continue
      n=$((n + 1))
    done
    echo "$n"
  )
}

supports_split_dir() {
  "$1" emit-c --help 2>&1 | grep -q -- --split-dir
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
  if [ "$split_chunks" -gt 0 ] && supports_split_dir "$SEED_BIN"; then
    stage1_src="$tmp_dir/stage1"
    stage1_label="stage1/"
    mkdir -p "$stage1_src"
    CTM_CHECK_LEAKS=1 "$SEED_BIN" emit-c "$castam_dir" --split-dir "$stage1_src" --chunks "$split_chunks"
  else
    stage1_src="$tmp_dir/stage1.c"
    stage1_label="stage1.c"
    CTM_CHECK_LEAKS=1 "$SEED_BIN" emit-c "$castam_dir" -o "$stage1_src"
  fi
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
    if [ "$split_chunks" -gt 0 ] && supports_split_dir "$native_c_seed"; then
      stage1_src="$tmp_dir/stage1"
      stage1_label="stage1/"
      mkdir -p "$stage1_src"
      CTM_CHECK_LEAKS=1 "$native_c_seed" emit-c "$tmp_dir/stage1.sexp" --split-dir "$stage1_src" --chunks "$split_chunks"
    else
      stage1_src="$tmp_dir/stage1.c"
      stage1_label="stage1.c"
      CTM_CHECK_LEAKS=1 "$native_c_seed" emit-c "$tmp_dir/stage1.sexp" -o "$stage1_src"
    fi
  elif [ -x "$native_cl_seed" ]; then
    stage1_kind="CL export + castam-cir"
    if [ "$split_chunks" -gt 0 ] && supports_split_dir "$native_cl_seed"; then
      stage1_src="$tmp_dir/stage1"
      stage1_label="stage1/"
      mkdir -p "$stage1_src"
      "$native_cl_seed" emit-c "$tmp_dir/stage1.sexp" --split-dir "$stage1_src" --chunks "$split_chunks"
    else
      stage1_src="$tmp_dir/stage1.c"
      stage1_label="stage1.c"
      "$native_cl_seed" emit-c "$tmp_dir/stage1.sexp" -o "$stage1_src"
    fi
  else
    stage1_kind="CL export + CL interpreter"
    if [ "$split_chunks" -gt 0 ]; then
      stage1_src="$tmp_dir/stage1"
      stage1_label="stage1/"
      mkdir -p "$stage1_src"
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
        run "$castam_dir" -- emit-c "$tmp_dir/stage1.sexp" --split-dir "$stage1_src" --chunks "$split_chunks"
    else
      stage1_src="$tmp_dir/stage1.c"
      stage1_label="stage1.c"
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
        run "$castam_dir" -- emit-c "$tmp_dir/stage1.sexp" -o "$stage1_src"
    fi
  fi
fi
t1=$(now_s)
stage1_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage1_bin="$tmp_dir/castam-stage1"
t0=$(now_s)
"$script_dir/build-c-bin.sh" "$stage1_src" "$stage1_bin"
t1=$(now_s)
stage1_build_elapsed=$(elapsed_s "$t0" "$t1")

# Stage 2: 100% CL-free self-compilation (stage1 -> stage2 -> castam-stage2)
t0=$(now_s)
if [ "$split_chunks" -gt 0 ]; then
  stage2_src="$tmp_dir/stage2"
  stage2_label="stage2/"
  mkdir -p "$stage2_src"
  CTM_CHECK_LEAKS=1 "$stage1_bin" emit-c "$castam_dir" --split-dir "$stage2_src" --chunks "$split_chunks"
else
  stage2_src="$tmp_dir/stage2.c"
  stage2_label="stage2.c"
  CTM_CHECK_LEAKS=1 "$stage1_bin" emit-c "$castam_dir" -o "$stage2_src"
fi
t1=$(now_s)
stage2_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage2_bin="$tmp_dir/castam-stage2"
t0=$(now_s)
"$script_dir/build-c-bin.sh" "$stage2_src" "$stage2_bin"
t1=$(now_s)
stage2_build_elapsed=$(elapsed_s "$t0" "$t1")

# Stage 3: 100% CL-free fixed-point verification (stage2 -> stage3)
t0=$(now_s)
if [ "$split_chunks" -gt 0 ]; then
  stage3_src="$tmp_dir/stage3"
  stage3_label="stage3/"
  mkdir -p "$stage3_src"
  CTM_CHECK_LEAKS=1 "$stage2_bin" emit-c "$castam_dir" --split-dir "$stage3_src" --chunks "$split_chunks"
else
  stage3_src="$tmp_dir/stage3.c"
  stage3_label="stage3.c"
  CTM_CHECK_LEAKS=1 "$stage2_bin" emit-c "$castam_dir" -o "$stage3_src"
fi
t1=$(now_s)
stage3_emit_elapsed=$(elapsed_s "$t0" "$t1")

stage1_bytes=$(bytes_target "$stage1_src")
stage2_bytes=$(bytes_target "$stage2_src")
stage3_bytes=$(bytes_target "$stage3_src")
stage2_sha=$(sha256_target "$stage2_src")
stage3_sha=$(sha256_target "$stage3_src")

if [ "$split_chunks" -gt 0 ]; then
  stage2_files=$(file_count_dir "$stage2_src")
  stage3_files=$(file_count_dir "$stage3_src")
  if ! diff -rq "$stage2_src" "$stage3_src" >/dev/null; then
    echo "FIXED POINT FAILED: stage2/ != stage3/" >&2
    echo "  stage2/: $stage2_files files, $stage2_bytes bytes, sha256=$stage2_sha" >&2
    echo "  stage3/: $stage3_files files, $stage3_bytes bytes, sha256=$stage3_sha" >&2
    diff -ru "$stage2_src" "$stage3_src" | head -n 60 >&2
    exit 1
  fi
  stage2_detail="$stage2_files files, $stage2_bytes bytes"
  stage3_detail="$stage3_files files, $stage3_bytes bytes"
  fixed_point_msg="stage2/ == stage3/"
else
  if ! cmp -s "$stage2_src" "$stage3_src"; then
    echo "FIXED POINT FAILED: stage2.c != stage3.c" >&2
    echo "  stage2.c: $stage2_bytes bytes, sha256=$stage2_sha" >&2
    echo "  stage3.c: $stage3_bytes bytes, sha256=$stage3_sha" >&2
    diff -u "$stage2_src" "$stage3_src" | head -n 60 >&2
    exit 1
  fi
  stage2_detail="$stage2_bytes bytes"
  stage3_detail="$stage3_bytes bytes"
  fixed_point_msg="stage2.c == stage3.c"
fi

mkdir -p "$(dirname -- "$dist_bin")"
staging_bin="${dist_bin}.tmp.$$"
cp "$stage2_bin" "$staging_bin"
chmod +x "$staging_bin"
mv -f "$staging_bin" "$dist_bin"
staging_bin=""

bin_bytes=$(wc -c < "$dist_bin" | tr -d ' ')

echo "Self-Hosting Bootstrap Summary (100% CL-Free Fixed Point):"
echo "  Stage 1 ($stage1_kind) -> $stage1_label: $stage1_emit_elapsed ($stage1_bytes bytes)"
echo "  Stage 1 C11 build:                  $stage1_build_elapsed"
echo "  Stage 2 (CL-free, 0 leaks) -> $stage2_label: $stage2_emit_elapsed ($stage2_detail)"
echo "    sha256: $stage2_sha"
echo "  Stage 2 C11 build:                  $stage2_build_elapsed ($dist_bin, $bin_bytes bytes)"
echo "  Stage 3 (CL-free, 0 leaks) -> $stage3_label: $stage3_emit_elapsed ($stage3_detail)"
echo "    sha256: $stage3_sha"
echo "  FIXED POINT OK: $fixed_point_msg"
