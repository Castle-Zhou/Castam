(in-package #:castam)

(defun eval-erased-term (term program &optional env)
  (runtime-eval-term term program env))
