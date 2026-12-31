#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
castam_bin="$repo_root/impl/cl/dist/castam"
castam_cir_dir="$repo_root/impl/castam"
native_c_bin="$castam_cir_dir/dist/castam-cir-c"
native_cl_bin="$castam_cir_dir/dist/castam-cir"

if [ ! -x "$castam_bin" ]; then
  echo "missing compiler binary: $castam_bin (build it with ./impl/cl/build.sh)" >&2
  exit 1
fi

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-bootstrap-c.XXXXXX")
staging_bin=""
cleanup() {
  if [ -n "$staging_bin" ] && [ -f "$staging_bin" ]; then
    rm -f "$staging_bin"
  fi
  if [ "${KEEP_BOOTSTRAP_TMP:-0}" != "1" ]; then
    rm -rf "$tmp_dir"
  fi
}
trap cleanup EXIT INT TERM HUP

if [ "${KEEP_BOOTSTRAP_TMP:-0}" = "1" ]; then
  echo "Keeping bootstrap temp dir: $tmp_dir"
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

"$castam_bin" export-erased "$castam_cir_dir" --out "$tmp_dir/impl-castam.sexp"

t0=$(now_s)
if [ "${COLD_C_BOOTSTRAP:-0}" != "1" ] && [ -x "$native_c_bin" ]; then
  stage0_kind="native C seed"
  "$native_c_bin" emit-c "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage1.c"
elif [ -x "$native_cl_bin" ] && "$native_cl_bin" emit-c --help >/dev/null 2>&1; then
  stage0_kind="native CL seed"
  "$native_cl_bin" emit-c "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage1.c"
else
  stage0_kind="cold CL interpreter"
  sbcl --dynamic-space-size "${STAGE0_HEAP_MB:-4096}" \
    --noinform --disable-debugger --non-interactive \
    --eval '(require :asdf)' \
    --eval '(let ((argv (rest sb-ext:*posix-argv*)))
              (asdf:load-asd (truename (first argv)))
              (let ((*compile-verbose* nil) (*load-verbose* nil))
                (asdf:load-system :castam :silent t))
              (uiop:quit (uiop:symbol-call :castam :run-cli (rest argv))))' \
    --end-toplevel-options \
    "$repo_root/impl/cl/castam.asd" \
    run "$castam_cir_dir" -- emit-c "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage1.c"
fi
t1=$(now_s)
stage0_elapsed=$(elapsed_s "$t0" "$t1")

stage1_bin="$tmp_dir/castam-cir-c"
t0=$(now_s)
"$script_dir/build-c-bin.sh" "$tmp_dir/stage1.c" "$stage1_bin"
t1=$(now_s)
build_elapsed=$(elapsed_s "$t0" "$t1")

t0=$(now_s)
CTM_CHECK_LEAKS=1 "$stage1_bin" emit-c "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage2.c"
t1=$(now_s)
stage1_elapsed=$(elapsed_s "$t0" "$t1")

if ! cmp -s "$tmp_dir/stage1.c" "$tmp_dir/stage2.c"; then
  echo "FIXED POINT FAILED: stage1.c != stage2.c" >&2
  diff -u "$tmp_dir/stage1.c" "$tmp_dir/stage2.c" | head -n 40 >&2
  exit 1
fi

mkdir -p "$(dirname -- "$native_c_bin")"
staging_bin="${native_c_bin}.tmp.$$"
cp "$stage1_bin" "$staging_bin"
chmod +x "$staging_bin"
mv -f "$staging_bin" "$native_c_bin"
staging_bin=""

stage1_bytes=$(wc -c < "$tmp_dir/stage1.c" | tr -d ' ')
stage2_bytes=$(wc -c < "$tmp_dir/stage2.c" | tr -d ' ')
bin_bytes=$(wc -c < "$native_c_bin" | tr -d ' ')

echo "Bootstrap summary (C11):"
echo "  Stage 0 ($stage0_kind) -> stage1.c: $stage0_elapsed ($stage1_bytes bytes)"
echo "  C11 native build:       $build_elapsed ($native_c_bin, $bin_bytes bytes)"
echo "  Stage 1 -> stage2.c:    $stage1_elapsed ($stage2_bytes bytes)"
echo "  FIXED POINT OK: stage1.c == stage2.c"
