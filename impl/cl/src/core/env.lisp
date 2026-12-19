(in-package #:castam)

(defstruct core-definition
  id
  kind
  signature
  body
  total-p
  pure-p
  result-erased-p
  (coverage-complete-p t)
  (value-multiplicity :default)
  (unrestricted-p nil)
  (runtime-representation nil)
  span)

(define-condition core-definition-error (error)
  ((id :initarg :id :reader core-definition-error-id)
   (message :initarg :message :reader core-definition-error-message))
  (:report (lambda (condition stream)
             (format stream "~A: ~A"
                     (core-definition-error-id condition)
                     (core-definition-error-message condition)))))

(defun empty-core-environment ()
  nil)

(defun lookup-core-definition (environment id)
  (cdr (assoc id environment :test #'string=)))

(defun register-core-definition (environment definition)
  (let ((id (core-definition-id definition)))
    (when (lookup-core-definition environment id)
      (error 'core-definition-error
             :id id
             :message "duplicate global definition"))
    (unless (member (core-definition-kind definition)
                    '(:alias
                      :function
                      :recursive-function
                      :inductive
                      :type-family
                      :nominal
                      :oracle))
      (error 'core-definition-error
             :id id
             :message "invalid global definition kind"))
    (acons id definition environment)))
