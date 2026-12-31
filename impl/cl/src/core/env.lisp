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

(defvar *core-environment-index-cache*
  #+sbcl (make-hash-table :test #'eq :weakness :key)
  #-sbcl (make-hash-table :test #'eq))

(defvar *last-core-environment* nil)
(defvar *last-core-environment-index* nil)
(defvar *prev-core-environment* nil)
(defvar *prev-core-environment-index* nil)

(defconstant +core-environment-index-threshold+ 16)

(defun cache-last-core-environment (environment index)
  (unless (eq environment *last-core-environment*)
    (setf *prev-core-environment* *last-core-environment*
          *prev-core-environment-index* *last-core-environment-index*
          *last-core-environment* environment
          *last-core-environment-index* index))
  index)

(defun build-core-environment-index (environment)
  (let ((prefix nil)
        (base-index nil)
        (cursor environment))
    (loop while cursor
          do (let ((existing
                     (cond
                       ((eq cursor *last-core-environment*)
                        *last-core-environment-index*)
                       ((eq cursor *prev-core-environment*)
                        *prev-core-environment-index*)
                       (t
                        (gethash cursor *core-environment-index-cache*)))))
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
      (setf (gethash environment *core-environment-index-cache*) table)
      (cache-last-core-environment environment table))))

(defun lookup-core-definition (environment id)
  (when (null environment)
    (return-from lookup-core-definition nil))
  (when (eq environment *last-core-environment*)
    (return-from lookup-core-definition
      (gethash id *last-core-environment-index*)))
  (when (eq environment *prev-core-environment*)
    (return-from lookup-core-definition
      (gethash id *prev-core-environment-index*)))
  (let ((cached (gethash environment *core-environment-index-cache*)))
    (when cached
      (cache-last-core-environment environment cached)
      (return-from lookup-core-definition
        (gethash id cached))))
  (let ((cursor environment)
        (steps 0))
    (loop while cursor
          do (when (eq cursor *last-core-environment*)
               (return-from lookup-core-definition
                 (gethash id *last-core-environment-index*)))
             (when (eq cursor *prev-core-environment*)
               (return-from lookup-core-definition
                 (gethash id *prev-core-environment-index*)))
             (let ((entry (car cursor)))
               (when (string= (car entry) id)
                 (return-from lookup-core-definition (cdr entry))))
             (incf steps)
             (when (>= steps +core-environment-index-threshold+)
               (let ((index (build-core-environment-index environment)))
                 (return-from lookup-core-definition
                   (gethash id index))))
             (setf cursor (cdr cursor)))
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
