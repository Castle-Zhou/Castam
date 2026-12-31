#!/bin/sh
set -eu

if [ "$#" -lt 1 ]; then
  echo "usage: $0 <prog.c> [-- arg1 arg2 ...]" >&2
  exit 1
fi

prog_c=$1
shift

if [ "$#" -gt 0 ]; then
  if [ "$1" != "--" ]; then
    echo "usage: $0 <prog.c> [-- arg1 arg2 ...]" >&2
    exit 1
  fi
  shift
fi

if [ ! -f "$prog_c" ]; then
  echo "file not found: $prog_c" >&2
  exit 1
fi

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-run-c.XXXXXX")
cleanup() {
  rm -rf "$tmp_dir"
}
trap cleanup EXIT INT TERM HUP

out_bin="$tmp_dir/prog"
"$script_dir/build-c-bin.sh" "$prog_c" "$out_bin"

set +e
"$out_bin" "$@"
status=$?
exit "$status"
