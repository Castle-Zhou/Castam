(in-package #:castam)

(defstruct pattern-binding
  name
  type
  core
  span)

(defstruct pattern-plan
  bindings
  (irrefutable-p t)
  (refutable-p nil)
  choice-p
  stage3
  span)

(defun pattern-projection-core (path span)
  (let ((core (make-core-var :index 0 :span span)))
    (dolist (key path core)
      (setf core (make-core-projection
                  :object core
                  :key key
                  :span span)))))

(defun make-pattern-binding-entry (name type path span)
  (make-pattern-binding
   :name name
   :type type
   :core (pattern-projection-core path span)
   :span span))

(defun ensure-unique-pattern-binding (name pattern seen)
  (when (member name seen :test #'string=)
    (elaborate-fail :duplicate-binding
                    (format nil "duplicate pattern binding ~S" name)
                    pattern
                    :details (list :name name)))
  (cons name seen))

(defun pattern-record-type (pattern subject-type)
  (unless (sem-record-type-p subject-type)
    (elaborate-fail :not-a-record
                    "record pattern requires a record type"
                    pattern
                    :actual subject-type))
  subject-type)

(defun record-field-projection-values (subject-value fields count)
  (loop for field in (subseq fields 0 count)
        collect (project-semantic-record
                 subject-value
                 (core-field-name field))))

(defun elaborate-pattern-node (state pattern subject-type subject-value path seen)
  (cond
    ((surface-variable-pattern-p pattern)
     (let* ((name (surface-variable-pattern-name pattern))
            (span (surface-variable-pattern-span pattern))
            (seen (ensure-unique-pattern-binding name pattern seen))
            (binding (make-pattern-binding-entry
                      name subject-type path span)))
       (values (list binding) seen nil)))
    ((surface-wildcard-pattern-p pattern)
     (values nil seen nil))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (surface-named-pattern-span pattern))
            (seen (ensure-unique-pattern-binding name pattern seen))
            (whole (make-pattern-binding-entry
                    name subject-type path span)))
       (multiple-value-bind (sub-bindings sub-seen sub-refutable)
           (elaborate-pattern-node
            state
            (surface-named-pattern-pattern pattern)
            subject-type subject-value path seen)
         (values (cons whole sub-bindings)
                 sub-seen
                 sub-refutable))))
    ((surface-record-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (bindings nil)
            (refutable nil))
       (dolist (entry (surface-record-pattern-entries pattern))
         (let* ((key (surface-record-pattern-entry-key entry))
                (index (position key fields
                                 :key #'core-field-name
                                 :test #'equal)))
           (unless index
             (elaborate-fail :missing-field
                             (format nil "record type has no field ~S" key)
                             entry
                             :actual subject-type
                             :details (list :field key)))
           (let* ((prior-values
                    (record-field-projection-values
                     subject-value fields index))
                  (field-type
                    (instantiate-record-field-type
                     record-type index prior-values))
                  (field-value
                    (project-semantic-record subject-value key)))
             (multiple-value-bind (entry-bindings new-seen entry-refutable)
                 (elaborate-pattern-node
                  state
                  (surface-record-pattern-entry-pattern entry)
                  field-type field-value
                  (append path (list key))
                  seen)
               (setf bindings (append bindings entry-bindings)
                     seen new-seen
                     refutable (or refutable entry-refutable))))))
       (values bindings seen refutable)))
    ((surface-open-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (name (surface-open-pattern-name pattern))
            (span (surface-open-pattern-span pattern))
            (bindings nil)
            (seen seen))
       (when name
         (setf seen (ensure-unique-pattern-binding name pattern seen))
         (push (make-pattern-binding-entry
                name subject-type path span)
               bindings))
       (loop for field in fields
             for index from 0
             do
                (let* ((key (core-field-name field))
                       (prior-values
                         (record-field-projection-values
                          subject-value fields index))
                       (field-type
                         (instantiate-record-field-type
                          record-type index prior-values))
                       (field-span (or (core-field-span field) span)))
                  (setf seen (ensure-unique-pattern-binding
                              key pattern seen))
                  (push (make-pattern-binding-entry
                         key field-type (append path (list key))
                         field-span)
                        bindings)))
       (values (nreverse bindings) seen nil)))
    ((surface-constructor-pattern-p pattern)
     (elaborate-fail
      :unsupported-choice-pattern
      "constructor patterns require choice support in stage 3"
      pattern
      :details (list :stage 3
                     :constructor (surface-constructor-pattern-name pattern)
                     :arguments (surface-constructor-pattern-arguments
                                 pattern))))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported pattern form"
                     pattern))))

(defun elaborate-pattern (state context pattern subject-type)
  (let* ((context (ensure-kernel-context context))
         (subject-value
           (make-sem-neutral-var (kernel-context-depth context))))
    (multiple-value-bind (bindings seen refutable)
        (elaborate-pattern-node
         state pattern subject-type subject-value nil nil)
      (declare (ignore seen))
      (make-pattern-plan
       :bindings bindings
       :irrefutable-p (not refutable)
       :refutable-p refutable
       :choice-p nil
       :stage3 (when refutable
                 (list :kind :constructor-pattern :stage 3))
       :span (surface-span pattern)))))
