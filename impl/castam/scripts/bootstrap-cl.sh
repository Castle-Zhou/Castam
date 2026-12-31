#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
castam_bin="$repo_root/impl/cl/dist/castam"
castam_cir_dir="$repo_root/impl/castam"
native_bin="$castam_cir_dir/dist/castam-cir"

if [ ! -x "$castam_bin" ]; then
  echo "missing compiler binary: $castam_bin (build it with ./impl/cl/build.sh)" >&2
  exit 1
fi

tmp_dir=$(mktemp -d /tmp/castam-bootstrap-XXXXXX)
if [ "${KEEP_BOOTSTRAP_TMP:-0}" = "1" ]; then
  echo "Keeping bootstrap temp dir: $tmp_dir"
else
  trap 'rm -rf "$tmp_dir"' EXIT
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
"$castam_bin" run "$castam_cir_dir" -- emit-cl "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage1.lisp"
t1=$(now_s)
stage0_elapsed=$(elapsed_s "$t0" "$t1")

t0=$(now_s)
"$script_dir/build-cl-bin.sh" "$tmp_dir/stage1.lisp" "$native_bin"
t1=$(now_s)
build_elapsed=$(elapsed_s "$t0" "$t1")

t0=$(now_s)
"$native_bin" emit-cl "$tmp_dir/impl-castam.sexp" -o "$tmp_dir/stage2.lisp"
t1=$(now_s)
stage1_elapsed=$(elapsed_s "$t0" "$t1")

if ! cmp -s "$tmp_dir/stage1.lisp" "$tmp_dir/stage2.lisp"; then
  echo "FIXED POINT FAILED: stage1.lisp != stage2.lisp" >&2
  diff -u "$tmp_dir/stage1.lisp" "$tmp_dir/stage2.lisp" | head -n 40 >&2
  exit 1
fi

stage1_bytes=$(wc -c < "$tmp_dir/stage1.lisp" | tr -d ' ')
stage2_bytes=$(wc -c < "$tmp_dir/stage2.lisp" | tr -d ' ')

echo "Bootstrap summary:"
echo "  Stage 0 -> stage1.lisp: $stage0_elapsed ($stage1_bytes bytes)"
echo "  SBCL native build:      $build_elapsed ($native_bin)"
echo "  Stage 1 -> stage2.lisp: $stage1_elapsed ($stage2_bytes bytes)"
echo "  FIXED POINT OK: stage1.lisp == stage2.lisp"
