(in-package #:castam)

(defun primitive-source-pathname ()
  (asdf:system-relative-pathname "castam" "../../stdlib/primitive.ctm"))

(defun read-primitive-source ()
  (uiop:read-file-string (primitive-source-pathname)))

(defparameter *primitive-source* (read-primitive-source))

(defun prelude-source-pathname ()
  (asdf:system-relative-pathname "castam" "../../stdlib/prelude.ctm"))

(defun read-prelude-source ()
  (uiop:read-file-string (prelude-source-pathname)))

(defparameter *prelude-source* (read-prelude-source))
