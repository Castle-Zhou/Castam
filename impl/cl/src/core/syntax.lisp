(in-package #:castam)

(defstruct core-var
  index
  span)

(defstruct core-global
  id
  span)

(defstruct core-universe
  level
  span)

(defstruct core-binder
  name
  type
  (multiplicity :default)
  (visibility :explicit)
  (relevance :runtime)
  span)

(defstruct core-field
  name
  type
  (multiplicity :default)
  (relevance :runtime)
  span)

(defstruct core-pi-group
  binders
  result
  total-p
  span)

(defstruct core-lam-group
  binders
  body
  span)

(defstruct core-app-group
  function
  arguments
  span)

(defstruct core-record-type
  fields
  span)

(defstruct core-record-entry
  name
  value
  span)

(defstruct core-record-value
  entries
  span)

(defstruct core-projection
  object
  key
  span)

(defstruct core-let
  binder
  value
  body
  span)

(defstruct core-literal
  kind
  value
  span)

(defstruct core-if
  condition
  then
  else
  span)

(define-condition core-syntax-error (error)
  ((message :initarg :message :reader core-syntax-error-message))
  (:report (lambda (condition stream)
             (write-string (core-syntax-error-message condition) stream))))

(defun core-walk-binders (binders on-var depth)
  (if (null binders)
      (values nil depth)
      (let* ((binder (first binders))
             (type (core-walk (core-binder-type binder) on-var depth))
             (copy (copy-core-binder binder)))
        (setf (core-binder-type copy) type)
        (multiple-value-bind (rest-binders inner-depth)
            (core-walk-binders (rest binders) on-var (1+ depth))
          (values (cons copy rest-binders) inner-depth)))))

(defun core-walk-fields (fields on-var depth)
  (if (null fields)
      (values nil depth)
      (let* ((field (first fields))
             (type (core-walk (core-field-type field) on-var depth))
             (copy (copy-core-field field)))
        (setf (core-field-type copy) type)
        (multiple-value-bind (rest-fields inner-depth)
            (core-walk-fields (rest fields) on-var (1+ depth))
          (values (cons copy rest-fields) inner-depth)))))

(defun core-walk (term on-var depth)
  (etypecase term
    (core-var
     (funcall on-var term depth))
    (core-global
     term)
    (core-universe
     (make-core-universe
      :level (core-walk (core-universe-level term) on-var depth)
      :span (core-universe-span term)))
    (core-pi-group
     (multiple-value-bind (binders inner-depth)
         (core-walk-binders (core-pi-group-binders term) on-var depth)
       (make-core-pi-group
        :binders binders
        :result (core-walk (core-pi-group-result term) on-var inner-depth)
        :total-p (core-pi-group-total-p term)
        :span (core-pi-group-span term))))
    (core-lam-group
     (multiple-value-bind (binders inner-depth)
         (core-walk-binders (core-lam-group-binders term) on-var depth)
       (make-core-lam-group
        :binders binders
        :body (core-walk (core-lam-group-body term) on-var inner-depth)
        :span (core-lam-group-span term))))
    (core-app-group
     (make-core-app-group
      :function (core-walk (core-app-group-function term) on-var depth)
      :arguments (mapcar (lambda (argument)
                           (core-walk argument on-var depth))
                         (core-app-group-arguments term))
      :span (core-app-group-span term)))
    (core-record-type
     (multiple-value-bind (fields inner-depth)
         (core-walk-fields (core-record-type-fields term) on-var depth)
       (declare (ignore inner-depth))
       (make-core-record-type
        :fields fields
        :span (core-record-type-span term))))
    (core-record-value
     (make-core-record-value
      :entries (mapcar
                (lambda (entry)
                  (make-core-record-entry
                   :name (core-record-entry-name entry)
                   :value (core-walk (core-record-entry-value entry)
                                     on-var depth)
                   :span (core-record-entry-span entry)))
                (core-record-value-entries term))
      :span (core-record-value-span term)))
    (core-projection
     (make-core-projection
      :object (core-walk (core-projection-object term) on-var depth)
      :key (core-projection-key term)
      :span (core-projection-span term)))
    (core-let
     (let ((binder (copy-core-binder (core-let-binder term))))
       (setf (core-binder-type binder)
             (core-walk (core-binder-type (core-let-binder term))
                        on-var depth))
       (make-core-let
        :binder binder
        :value (core-walk (core-let-value term) on-var depth)
        :body (core-walk (core-let-body term) on-var (1+ depth))
        :span (core-let-span term))))
    (core-literal
     term)
    (core-if
     (make-core-if
      :condition (core-walk (core-if-condition term) on-var depth)
      :then (core-walk (core-if-then term) on-var depth)
      :else (core-walk (core-if-else term) on-var depth)
      :span (core-if-span term)))))

(defun core-shift (term delta cutoff)
  (core-walk
   term
   (lambda (var depth)
     (if (>= (core-var-index var) (+ cutoff depth))
         (let ((index (+ (core-var-index var) delta)))
           (when (minusp index)
             (error 'core-syntax-error
                    :message "de Bruijn shift produced a negative index"))
           (make-core-var :index index :span (core-var-span var)))
         var))
   0))

(defun core-subst-many (term replacements)
  (let ((count (length replacements)))
    (core-walk
     term
     (lambda (var depth)
       (let* ((index (core-var-index var))
              (relative (- index depth)))
         (cond
           ((< relative 0)
            var)
           ((< relative count)
            (core-shift (nth relative replacements) depth 0))
           (t
            (make-core-var :index (- index count)
                           :span (core-var-span var))))))
     0)))

(defun core-instantiate-group (body arguments)
  (core-subst-many body (reverse arguments)))
