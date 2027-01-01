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

(defvar *core-env-mru-keys* (make-array 8 :initial-element nil))
(defvar *core-env-mru-vals* (make-array 8 :initial-element nil))
(defvar *core-env-mru-cursor* 0)
(defvar *last-core-env-key* nil)
(defvar *last-core-env-tail* nil)
(defvar *last-core-env-index* nil)

(defconstant +core-environment-index-threshold+ 16)

(defun lookup-core-env-mru (environment)
  (let ((keys *core-env-mru-keys*)
        (vals *core-env-mru-vals*))
    (declare (type simple-vector keys vals))
    (dotimes (i 8 nil)
      (when (eq environment (svref keys i))
        (return (svref vals i))))))

(defun cache-last-core-environment (environment index)
  (setf *last-core-env-key* environment
        *last-core-env-tail* environment
        *last-core-env-index* index)
  (let ((keys *core-env-mru-keys*)
        (vals *core-env-mru-vals*))
    (declare (type simple-vector keys vals))
    (dotimes (i 8)
      (when (eq environment (svref keys i))
        (setf (svref vals i) index)
        (return-from cache-last-core-environment index)))
    (let ((slot *core-env-mru-cursor*))
      (setf (svref keys slot) environment
            (svref vals slot) index
            *core-env-mru-cursor* (logand (1+ slot) 7))))
  index)

(defun build-core-environment-index (environment)
  (let ((prefix nil)
        (base-index nil)
        (cursor environment))
    (loop while cursor
          do (let ((existing
                     (or (lookup-core-env-mru cursor)
                         (gethash cursor *core-environment-index-cache*))))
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
  (let ((cached (gethash environment *core-environment-index-cache*)))
    (when cached
      (cache-last-core-environment environment cached)
      (return-from lookup-core-definition
        (gethash id cached))))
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
