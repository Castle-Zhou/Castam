#!/bin/sh
set -eu

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
castam_dir=$(CDPATH= cd -- "$script_dir/.." && pwd)
rt_dir="$castam_dir/runtime/c"
dist_dir="$castam_dir/dist"

mkdir -p "$dist_dir"

cc="${CC:-clang}"
cflags="-std=c11 -O2 -Wall -Wextra -Werror -pthread"
archive_name="libcastam_rt.a"

case "${CTM_SANITIZE:-0}" in
  1|asan)
    cflags="$cflags -fsanitize=address,undefined -fno-omit-frame-pointer -g"
    archive_name="libcastam_rt_asan.a"
    ;;
  tsan)
    cflags="$cflags -fsanitize=thread -fno-omit-frame-pointer -g"
    archive_name="libcastam_rt_tsan.a"
    ;;
  0|"")
    ;;
  *)
    echo "unsupported CTM_SANITIZE value: $CTM_SANITIZE" >&2
    exit 1
    ;;
esac

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-build-c-rt.XXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT INT TERM HUP

objs=""
for src in rc.c bigint.c string.c oracle.c simd.c io.c conc.c; do
  obj="$tmp_dir/${src%.c}.o"
  # shellcheck disable=SC2086
  "$cc" $cflags -I"$rt_dir" -c "$rt_dir/$src" -o "$obj"
  objs="$objs $obj"
done

out_archive="$dist_dir/$archive_name"
rm -f "$out_archive"
# shellcheck disable=SC2086
ar rcs "$out_archive" $objs
echo "built $out_archive"
