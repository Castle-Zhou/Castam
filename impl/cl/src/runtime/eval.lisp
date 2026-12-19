(in-package #:castam)

(defun eval-erased-term (term program &optional env)
  (eval-erased-term-in-scheduler term program env))
