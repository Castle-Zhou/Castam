#!/bin/sh
set -eu

if [ "$#" -ne 2 ]; then
  echo "usage: $0 <prog.c|split-dir> <out-bin>" >&2
  exit 1
fi

prog_input=$1
out_bin=$2

is_split_dir=0
if [ -d "$prog_input" ]; then
  if [ ! -f "$prog_input/prog.h" ]; then
    echo "missing prog.h in split directory: $prog_input" >&2
    exit 1
  fi
  is_split_dir=1
  header_src="$prog_input/prog.h"
elif [ -f "$prog_input" ]; then
  header_src="$prog_input"
else
  echo "file or directory not found: $prog_input" >&2
  exit 1
fi

mkdir -p "$(dirname -- "$out_bin")"
out_dir=$(CDPATH= cd -- "$(dirname -- "$out_bin")" && pwd)
out_bin_abs="$out_dir/$(basename -- "$out_bin")"

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
rt_dir="$repo_root/impl/castam/runtime/c"
dist_dir="$repo_root/impl/castam/dist"

cc="${CC:-clang}"
opt_flag="${CTM_OPT:--O2}"
compile_flags="-std=c11 $opt_flag -Wall -Wextra -Werror -pthread"
link_flags="-pthread"
archive_name="libcastam_rt.a"

if [ -n "${CTM_CFLAGS:-}" ]; then
  compile_flags="$compile_flags $CTM_CFLAGS"
fi

case "${CTM_SANITIZE:-0}" in
  1|asan)
    compile_flags="$compile_flags -fsanitize=address,undefined -fno-omit-frame-pointer -g"
    link_flags="$link_flags -fsanitize=address,undefined"
    archive_name="libcastam_rt_asan.a"
    ;;
  tsan)
    compile_flags="$compile_flags -fsanitize=thread -fno-omit-frame-pointer -g"
    link_flags="$link_flags -fsanitize=thread"
    archive_name="libcastam_rt_tsan.a"
    ;;
  0|"")
    ;;
  *)
    echo "unsupported CTM_SANITIZE value: $CTM_SANITIZE" >&2
    exit 1
    ;;
esac

rt_archive="$dist_dir/$archive_name"
need_rt_build=0
if [ ! -f "$rt_archive" ]; then
  need_rt_build=1
elif [ -n "$(find "$rt_dir" "$script_dir/build-c-rt.sh" -maxdepth 1 \( -name '*.c' -o -name '*.h' -o -name 'build-c-rt.sh' \) -newer "$rt_archive" 2>/dev/null)" ]; then
  need_rt_build=1
fi

if [ "$need_rt_build" = "1" ]; then
  "$script_dir/build-c-rt.sh" >/dev/null
fi

raw_libs=$(sed -n '1,16p' "$header_src" | awk '
  /^[[:space:]]*\/\*[[:space:]]*CTM_LINK_LIBS:/ {
    line = $0
    if (line !~ /\*\/[[:space:]]*$/) {
      print "malformed CTM_LINK_LIBS header" > "/dev/stderr"
      exit 2
    }
    sub(/^[[:space:]]*\/\*[[:space:]]*CTM_LINK_LIBS:[[:space:]]*/, "", line)
    sub(/[[:space:]]*\*\/[[:space:]]*$/, "", line)
    print line
  }
')

extra_libs=""
if [ -n "$raw_libs" ]; then
  set -f
  for lib in $raw_libs; do
    if ! printf '%s\n' "$lib" | grep -Eq '^[A-Za-z0-9_+-]+$'; then
      echo "invalid CTM_LINK_LIBS token: $lib" >&2
      exit 1
    fi
    if [ "$lib" != "m" ]; then
      case " $extra_libs " in
        *" -l$lib "*) ;;
        *) extra_libs="$extra_libs -l$lib" ;;
      esac
    fi
  done
  set +f
fi

if [ "$is_split_dir" = "0" ]; then
  # shellcheck disable=SC2086
  "$cc" $compile_flags -I"$rt_dir" "$prog_input" "$rt_archive" $extra_libs -lm -o "$out_bin_abs"
  exit 0
fi

set -- "$prog_input"/*.c
if [ ! -f "$1" ]; then
  echo "no .c files found in split directory: $prog_input" >&2
  exit 1
fi

obj_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-c-objs.XXXXXX")
cleanup() {
  if [ -n "$obj_dir" ] && [ -d "$obj_dir" ]; then
    rm -rf "$obj_dir"
  fi
}
trap cleanup EXIT
trap 'cleanup; exit 130' INT
trap 'cleanup; exit 143' TERM
trap 'cleanup; exit 129' HUP

jobs="${CTM_JOBS:-}"
if [ -z "$jobs" ]; then
  jobs=$(sysctl -n hw.ncpu 2>/dev/null || nproc 2>/dev/null || echo 8)
fi
case "$jobs" in
  ''|*[!0-9]*|0) jobs=8 ;;
esac

(
  LC_ALL=C
  for src in "$prog_input"/*.c; do
    [ -f "$src" ] || continue
    printf '%s\0' "$src"
  done
) | \
  xargs -0 -n 1 -P "$jobs" sh -c '
    cc=$1
    cflags=$2
    rt_dir=$3
    inc_dir=$4
    obj_dir=$5
    src=$6
    base=$(basename -- "$src" .c)
    # shellcheck disable=SC2086
    "$cc" $cflags -I"$rt_dir" -I"$inc_dir" -c "$src" -o "$obj_dir/$base.o"
  ' _ "$cc" "$compile_flags" "$rt_dir" "$prog_input" "$obj_dir"

# shellcheck disable=SC2086
"$cc" $link_flags "$obj_dir"/*.o "$rt_archive" $extra_libs -lm -o "$out_bin_abs"
