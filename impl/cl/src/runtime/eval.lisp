(in-package #:castam)

(defun eval-erased-term (term program &optional env exec)
  (runtime-eval-term term program env exec))
