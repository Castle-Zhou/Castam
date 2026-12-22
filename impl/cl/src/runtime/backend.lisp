(in-package #:castam)

;;; Runtime backend interface.
;;;
;;; The interpreter and driver only cross into runtime services through these
;;; operations.  A backend owns primitive resolution and invocation, foreign
;;; oracle calls, value construction/formatting/equality, effect token and
;;; OSWorld handle creation, release of dropped affine values, and the root
;;; evaluation entry point.  The Common Lisp implementation is selected by
;;; default through *cl-runtime-backend*; tests and future hosts can bind
;;; *runtime-backend* to another implementation.

(defstruct runtime-backend
  (name :cl)
  resolve-primitive
  invoke-primitive
  invoke-foreign
  register-foreign-adapter
  lookup-foreign-adapter
  literal-value
  boolean-constructor
  condition-boolean
  format-value
  values-equal-p
  release-value
  make-io-witness
  make-osworld-handle
  eval-term)

(defvar *runtime-backend* nil)
(defvar *cl-runtime-backend* nil)

(defun current-runtime-backend ()
  (or *runtime-backend*
      *cl-runtime-backend*
      (error "no runtime backend is configured")))

(defun runtime-backend-operation (backend accessor name)
  (let ((operation (funcall accessor backend)))
    (unless operation
      (error "runtime backend ~S does not implement ~S"
             (runtime-backend-name backend) name))
    operation))

(defun runtime-backend-call (accessor name &rest arguments)
  (let* ((backend (current-runtime-backend))
         (operation (runtime-backend-operation backend accessor name)))
    (apply operation arguments)))

(defun lookup-oracle-primitive (id)
  (runtime-backend-call #'runtime-backend-resolve-primitive
                        :resolve-primitive id))

(defun apply-oracle-primitive (primitive arguments term &optional exec)
  (runtime-backend-call #'runtime-backend-invoke-primitive
                        :invoke-primitive primitive arguments term exec))

(defun apply-foreign-oracle (foreign arguments term &optional exec)
  (runtime-backend-call #'runtime-backend-invoke-foreign
                        :invoke-foreign foreign arguments term exec))

(defun register-foreign-effect-adapter (library symbol function)
  (runtime-backend-call #'runtime-backend-register-foreign-adapter
                        :register-foreign-adapter library symbol function))

(defun foreign-effect-adapter (library symbol)
  (runtime-backend-call #'runtime-backend-lookup-foreign-adapter
                        :lookup-foreign-adapter library symbol))

(defun oracle-boolean-constructor (value)
  (runtime-backend-call #'runtime-backend-boolean-constructor
                        :boolean-constructor value))

(defun oracle-literal-value (literal)
  (runtime-backend-call #'runtime-backend-literal-value
                        :literal-value literal))

(defun oracle-condition-boolean (value &key span term)
  (runtime-backend-call #'runtime-backend-condition-boolean
                        :condition-boolean value :span span :term term))

(defun oracle-format-value (value)
  (runtime-backend-call #'runtime-backend-format-value
                        :format-value value))

(defun oracle-primitive-equal (left right)
  (runtime-backend-call #'runtime-backend-values-equal-p
                        :values-equal-p left right))

(defun release-runtime-value (value &optional exec)
  (runtime-backend-call #'runtime-backend-release-value
                        :release-value value exec))

(defun runtime-make-io-witness ()
  (runtime-backend-call #'runtime-backend-make-io-witness
                        :make-io-witness))

(defun runtime-make-osworld-handle (state &key exit-code token exec)
  (runtime-backend-call #'runtime-backend-make-osworld-handle
                        :make-osworld-handle state
                        :exit-code exit-code :token token :exec exec))

(defun runtime-eval-term (term program &optional env exec)
  (runtime-backend-call #'runtime-backend-eval-term
                        :eval-term term program env exec))
