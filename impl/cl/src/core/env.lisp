(in-package #:castam)

(defstruct core-definition
  id
  kind
  signature
  body
  total-p
  pure-p
  (coverage-complete-p t)
  (value-multiplicity :default)
  (unrestricted-p nil)
  (runtime-representation nil)
  (mutual-group-id nil)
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

(defvar *core-env-index-cache* (make-hash-table :test #'eq :size 16))
(defconstant +core-env-index-cache-limit+ 12)
(defvar *last-core-env-key* nil)
(defvar *last-core-env-tail* nil)
(defvar *last-core-env-index* nil)

(defconstant +core-environment-index-threshold+ 16)

(defun lookup-core-env-mru (environment)
  (gethash environment *core-env-index-cache*))

(defun cache-last-core-environment (environment index)
  (setf *last-core-env-key* environment
        *last-core-env-tail* environment
        *last-core-env-index* index)
  (when (>= (hash-table-count *core-env-index-cache*)
            +core-env-index-cache-limit+)
    (clrhash *core-env-index-cache*))
  (setf (gethash environment *core-env-index-cache*) index)
  index)

(defun build-core-environment-index (environment)
  (let ((prefix nil)
        (base-index nil)
        (cursor environment))
    (loop while cursor
          do (let ((existing (lookup-core-env-mru cursor)))
               (when existing
                 (setf base-index existing)
                 (return)))
             (push (car cursor) prefix)
             (setf cursor (cdr cursor)))
    (let ((table (make-hash-table
                  :test #'equal
                  :size (+ (if base-index (hash-table-count base-index) 0)
                           (length prefix)
                           16))))
      (when base-index
        (maphash (lambda (k v)
                   (setf (gethash k table) v))
                 base-index))
      (dolist (entry prefix)
        (setf (gethash (car entry) table) (cdr entry)))
      (cache-last-core-environment environment table))))

(defun lookup-core-definition (environment id)
  (when (null environment)
    (return-from lookup-core-definition nil))
  (when (eq environment *last-core-env-key*)
    (let ((tail *last-core-env-tail*)
          (index *last-core-env-index*))
      (if (eq environment tail)
          (return-from lookup-core-definition (gethash id index))
          (let ((cursor environment))
            (loop while (and cursor (not (eq cursor tail)))
                  do (let ((entry (car cursor)))
                       (when (string= (car entry) id)
                         (return-from lookup-core-definition (cdr entry))))
                     (setf cursor (cdr cursor)))
            (return-from lookup-core-definition
              (when index (gethash id index)))))))
  (let ((mru (lookup-core-env-mru environment)))
    (when mru
      (setf *last-core-env-key* environment
            *last-core-env-tail* environment
            *last-core-env-index* mru)
      (return-from lookup-core-definition (gethash id mru))))
  (let ((cursor environment)
        (steps 0))
    (loop while cursor
          do (let ((mru (lookup-core-env-mru cursor)))
               (when mru
                 (setf *last-core-env-key* environment
                       *last-core-env-tail* cursor
                       *last-core-env-index* mru)
                 (return-from lookup-core-definition (gethash id mru))))
             (let ((entry (car cursor)))
               (when (string= (car entry) id)
                 (return-from lookup-core-definition (cdr entry))))
             (incf steps)
             (when (>= steps +core-environment-index-threshold+)
               (let ((index (build-core-environment-index environment)))
                 (return-from lookup-core-definition
                   (gethash id index))))
             (setf cursor (cdr cursor)))
    (setf *last-core-env-key* environment
          *last-core-env-tail* nil
          *last-core-env-index* nil)
    nil))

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
