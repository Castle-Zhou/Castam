#!/bin/sh
set -eu

if [ "$#" -ne 2 ]; then
  echo "usage: $0 <generated.lisp> <output-binary>" >&2
  exit 1
fi

prog_lisp=$1
out_bin=$2

if [ ! -f "$prog_lisp" ]; then
  echo "file not found: $prog_lisp" >&2
  exit 1
fi

mkdir -p "$(dirname -- "$out_bin")"
out_dir=$(CDPATH= cd -- "$(dirname -- "$out_bin")" && pwd)
out_bin_abs="$out_dir/$(basename -- "$out_bin")"

script_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH= cd -- "$script_dir/../../.." && pwd)
pr_lisp="$repo_root/impl/cl/src/runtime/primitive-runtime.lisp"
rt_lisp="$repo_root/impl/castam/runtime/cl/runtime.lisp"

tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/castam-build-cl.XXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT

set +e
sbcl --dynamic-space-size "${CL_HEAP_MB:-4096}" --noinform --disable-debugger --non-interactive \
  --eval '(let* ((argv (rest sb-ext:*posix-argv*))
                 (pr-src (nth 0 argv))
                 (rt-src (nth 1 argv))
                 (prog-src (nth 2 argv))
                 (fasl-dir (nth 3 argv))
                 (out-bin (nth 4 argv))
                 (*compile-verbose* nil)
                 (*compile-print* nil)
                 (*load-verbose* nil)
                 (*load-print* nil))
            (flet ((compile-and-load (src fasl-name)
                     (let ((out (concatenate (quote string) fasl-dir "/" fasl-name)))
                       (multiple-value-bind (fasl warnings-p failure-p)
                           (handler-bind ((sb-ext:compiler-note #'\''muffle-warning))
                             (compile-file src :output-file out
                                           :external-format :utf-8
                                           :verbose nil :print nil))
                         (declare (ignore warnings-p))
                         (when (or failure-p (null fasl))
                           (format *error-output* "compile failed: ~A~%" src)
                           (finish-output *error-output*)
                           (sb-ext:exit :code 1))
                         (load fasl :external-format :utf-8
                               :verbose nil :print nil)))))
              (compile-and-load pr-src "primitive-runtime.fasl")
              (compile-and-load rt-src "runtime.fasl")
              (compile-and-load prog-src "prog.fasl"))
            ;; Leave override unbound so the binary reads sb-ext:*posix-argv*
            (setf (symbol-value (find-symbol "*OVERRIDE-CLI-ARGS*" "CIR-RT"))
                  :unbound)
            (finish-output *standard-output*)
            (finish-output *error-output*)
            (sb-ext:save-lisp-and-die
             out-bin
             :toplevel (symbol-function (find-symbol "CIR-MAIN" "CIR-PROG"))
             :executable t
             :save-runtime-options t
             :compression nil))' \
  --end-toplevel-options \
  "$pr_lisp" "$rt_lisp" "$prog_lisp" "$tmp_dir" "$out_bin_abs"
status=$?
exit "$status"
