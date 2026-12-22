(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-posix)
  (defpackage #:castam-primitive-runtime
    (:nicknames #:pr)
    (:use #:cl)
    (:export #:call-with-float-traps-masked
             #:wrap-fixed-integer
             #:int-to-nat-count
             #:positive-int-p)))

(in-package #:castam-primitive-runtime)

(defun call-with-float-traps-masked (function)
  (sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :underflow)
    (funcall function)))

(defun wrap-fixed-integer (value bits signed)
  (if bits
      (let* ((modulus (ash 1 bits))
             (unsigned (mod value modulus)))
        (if (and signed (>= unsigned (ash 1 (1- bits))))
            (- unsigned modulus)
            unsigned))
      value))

(defun int-to-nat-count (value)
  (if (plusp value) value 0))

(defun positive-int-p (value)
  (plusp value))
