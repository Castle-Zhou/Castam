(in-package #:castam)

(defun prelude-source-pathname ()
  (asdf:system-relative-pathname "castam" "../../stdlib/prelude.ctm"))

(defun read-prelude-source ()
  (uiop:read-file-string (prelude-source-pathname)))

(defparameter *prelude-source* (read-prelude-source))
