#!/bin/sh
set -eu

if [ "$#" -ne 2 ]; then
  echo "usage: $0 <prog.c> <out-bin>" >&2
  exit 1
fi

prog_c=$1
out_bin=$2

if [ ! -f "$prog_c" ]; then
  echo "file not found: $prog_c" >&2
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

raw_libs=$(sed -n '1,16p' "$prog_c" | awk '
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

# shellcheck disable=SC2086
"$cc" $cflags -I"$rt_dir" "$prog_c" "$rt_archive" $extra_libs -lm -o "$out_bin_abs"
