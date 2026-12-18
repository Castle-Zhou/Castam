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

;;; Constructor-aware pattern matching compiler

(defun pattern-contains-constructor-p (pattern)
  (cond
    ((surface-constructor-pattern-p pattern) t)
    ((surface-named-pattern-p pattern)
     (pattern-contains-constructor-p
      (surface-named-pattern-pattern pattern)))
    ((surface-record-pattern-p pattern)
     (some (lambda (entry)
             (pattern-contains-constructor-p
              (surface-record-pattern-entry-pattern entry)))
           (surface-record-pattern-entries pattern)))
    (t nil)))

(defun match-binding-relevance (binding)
  (if (sem-universe-p (pattern-binding-type binding))
      :erased
      :runtime))

(defun ensure-unique-match-binding (name bindings pattern)
  (when (find name bindings
              :key #'pattern-binding-name
              :test #'string=)
    (elaborate-fail :duplicate-binding
                    (format nil "duplicate pattern binding ~S" name)
                    pattern
                    :details (list :name name)))
  bindings)

(defun make-match-binding-binder (binding depth)
  (make-core-binder
   :name (pattern-binding-name binding)
   :type (readback-value (pattern-binding-type binding) depth)
   :multiplicity :default
   :visibility :explicit
   :relevance (match-binding-relevance binding)
   :span (pattern-binding-span binding)))

(defun extend-match-context (context bindings)
  (let ((current (ensure-kernel-context context)))
    (dolist (binding bindings current)
      (setf current
            (kernel-context-extend
             current
             (pattern-binding-name binding)
             (pattern-binding-type binding)
             :relevance (match-binding-relevance binding)
             :span (pattern-binding-span binding))))))

(defun wrap-match-bindings (inner bindings leaf-depth)
  (let ((body inner)
        (specs (loop for binding in bindings
                     for index from 0
                     collect (list binding index))))
    (dolist (spec (reverse specs) body)
      (let* ((binding (first spec))
             (index (second spec))
             (binder (make-match-binding-binder binding (+ leaf-depth index)))
             (value (core-shift (pattern-binding-core binding) index 0)))
        (setf body
              (make-core-let
               :binder binder
               :value value
               :body body
               :span (pattern-binding-span binding)))))))

(defun pattern-record-field-info (subject-type subject-value key)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term subject-type)))
         (index (position key fields
                          :key #'core-field-name
                          :test #'equal)))
    (unless index
      (elaborate-fail :missing-field
                      (format nil "record type has no field ~S" key)
                      nil))
    (let ((field-type (instantiate-record-field-type
                       subject-type index
                       (record-field-projection-values
                        subject-value fields index)))
          (field-value (project-semantic-record subject-value key)))
      (values field-type field-value))))

(defun copy-pattern-binding-shifted (binding shift)
  (make-pattern-binding
   :name (pattern-binding-name binding)
   :type (pattern-binding-type binding)
   :core (if (zerop shift)
             (pattern-binding-core binding)
             (core-shift (pattern-binding-core binding) shift 0))
   :span (pattern-binding-span binding)))

(defun shift-match-item (item shift)
  (if (zerop shift)
      item
      (list (first item)
            (core-shift (second item) shift 0)
            (third item)
            (fourth item))))

(defun ensure-match-result-compatible (matched-type fallback-type node)
  (when fallback-type
    (multiple-value-bind (ok reason)
        (convert-type matched-type fallback-type)
      (unless ok
        (elaborate-fail :branch-type-mismatch
                        "pattern branches have different types"
                        node
                        :expected matched-type
                        :actual fallback-type
                        :details (list :reason reason))))))

(declaim (ftype (function (t t t t t t t t t t t t t) (values t t))
                compile-pattern-match)
         (ftype (function (t t t t t t t t t t) (values t t))
                compile-pattern-items))

(defun compile-pattern-items
    (state context items bindings on-fail-core on-fail-type fail-depth
     result-type-value result-type-term success-fn)
  (if (null items)
      (funcall success-fn context bindings)
      (let* ((depth (kernel-context-depth context))
             (item (first items))
             (rest-items (rest items)))
        (compile-pattern-match
         state context
         (second item) (third item) (fourth item) (first item)
         bindings on-fail-core on-fail-type fail-depth
         result-type-value result-type-term
         (lambda (next-context next-bindings)
           (let* ((new-depth (kernel-context-depth next-context))
                  (shift (- new-depth depth)))
             (compile-pattern-items
              state next-context
              (mapcar (lambda (remaining)
                        (shift-match-item remaining shift))
                      rest-items)
              next-bindings on-fail-core on-fail-type fail-depth
              result-type-value result-type-term success-fn)))))))

(defun compile-constructor-pattern
    (state context subject-core subject-type subject-value pattern bindings
     on-fail-core on-fail-type fail-depth result-type-value result-type-term
     success-fn)
  (declare (ignore subject-value))
  (let* ((global-env (elaboration-state-global-env state))
         (choice-type (kernel-resolve-choice-value global-env subject-type)))
    (unless choice-type
      (elaborate-fail :not-a-choice
                      "constructor pattern requires a choice type"
                      pattern
                      :actual subject-type))
    (let* ((name (surface-constructor-pattern-name pattern))
           (specs (sem-choice-constructor-specs choice-type))
           (spec (find-if (lambda (candidate)
                            (string= (core-constructor-spec-name candidate)
                                     name))
                          specs)))
      (unless spec
        (elaborate-fail :unknown-constructor
                        (format nil "choice has no constructor ~S" name)
                        pattern
                        :details (list :name name)))
      (let* ((payload-types (eval-choice-payload-types choice-type spec))
             (arguments (surface-constructor-pattern-arguments pattern)))
        (unless (= (length payload-types) (length arguments))
          (elaborate-fail :constructor-arity
                          (format nil
                                  "constructor ~S expects ~D payload~%got ~D pattern arguments"
                                  name
                                  (length payload-types)
                                  (length arguments))
                          pattern
                          :details (list :expected (length payload-types)
                                         :actual (length arguments))))
        (let* ((depth (kernel-context-depth context))
               (binders
                 (loop for index from 0 below (length payload-types)
                       for payload-type in payload-types
                       collect (make-core-binder
                                :name (format nil "$pattern-payload~D" index)
                                :type (readback-value payload-type depth)
                                :multiplicity :default
                                :visibility :explicit
                                :relevance (if (sem-universe-p payload-type)
                                               :erased
                                               :runtime))))
               (alt-context context))
          (loop for binder in binders
                for payload-type in payload-types
                do (setf alt-context
                         (kernel-context-extend
                          alt-context
                          (core-binder-name binder)
                          payload-type
                          :relevance (core-binder-relevance binder)
                          :span (core-binder-span binder))))
          (let* ((shifted-bindings
                   (mapcar (lambda (binding)
                             (copy-pattern-binding-shifted
                              binding (length payload-types)))
                           bindings))
                 (items
                   (loop for argument in arguments
                         for payload-type in payload-types
                         for index from 0
                         collect (list argument
                                       (make-core-var
                                        :index (- (length payload-types) 1 index)
                                        :span (surface-span argument))
                                       payload-type
                                       (make-sem-neutral-var (+ depth index))))))
            (multiple-value-bind (matched-core matched-type)
                (compile-pattern-items
                 state alt-context items shifted-bindings
                 on-fail-core on-fail-type fail-depth
                 result-type-value result-type-term success-fn)
              (ensure-match-result-compatible
               matched-type on-fail-type pattern)
              (let* ((final-type (or result-type-value matched-type))
                     (other-specs (remove spec specs))
                     (other-alternatives
                       (when on-fail-core
                         (loop for other in other-specs
                               collect
                               (let* ((other-types
                                        (eval-choice-payload-types
                                         choice-type other))
                                      (other-binders
                                        (loop for index from 0
                                              below (length other-types)
                                              for payload-type in other-types
                                              collect
                                              (make-core-binder
                                               :name
                                               (format nil
                                                       "$pattern-other~D"
                                                       index)
                                               :type
                                               (readback-value payload-type depth)
                                               :multiplicity :default
                                               :visibility :explicit
                                               :relevance
                                               (if (sem-universe-p
                                                    payload-type)
                                                   :erased
                                                   :runtime))))
                                      (shift
                                        (- (+ depth (length other-types))
                                           fail-depth)))
                                 (make-core-case-alternative
                                  :constructor-name
                                  (core-constructor-spec-name other)
                                  :constructor-unique-id
                                  (core-constructor-spec-unique-id other)
                                  :binders other-binders
                                  :body (core-shift on-fail-core
                                                    (max 0 shift)
                                                    0)
                                  :span (surface-span pattern))))))
                     (matched-alternative
                       (make-core-case-alternative
                        :constructor-name
                        (core-constructor-spec-name spec)
                        :constructor-unique-id
                        (core-constructor-spec-unique-id spec)
                        :binders binders
                        :body matched-core
                        :span (surface-span pattern)))
                     (alternatives
                       (append (list matched-alternative)
                               other-alternatives))
                     (result-term
                       (or result-type-term
                           (readback-value final-type depth)))
                     (case-core
                       (make-core-case
                        :scrutinee subject-core
                        :scrutinee-type
                        (readback-value choice-type depth)
                        :result-type result-term
                        :alternatives alternatives
                        :span (surface-span pattern))))
                (values case-core final-type)))))))))

(defun compile-pattern-match
    (state context subject-core subject-type subject-value pattern bindings
     on-fail-core on-fail-type fail-depth result-type-value result-type-term
     success-fn)
  (cond
    ((surface-variable-pattern-p pattern)
     (let* ((name (surface-variable-pattern-name pattern))
            (span (surface-variable-pattern-span pattern)))
       (ensure-unique-match-binding name bindings pattern)
       (let ((binding (make-pattern-binding
                       :name name
                       :type subject-type
                       :core subject-core
                       :span span)))
         (funcall success-fn context (cons binding bindings)))))
    ((surface-wildcard-pattern-p pattern)
     (funcall success-fn context bindings))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (surface-named-pattern-span pattern)))
       (ensure-unique-match-binding name bindings pattern)
       (let ((binding (make-pattern-binding
                       :name name
                       :type subject-type
                       :core subject-core
                       :span span)))
         (compile-pattern-match
          state context subject-core subject-type subject-value
          (surface-named-pattern-pattern pattern)
          (cons binding bindings)
          on-fail-core on-fail-type fail-depth
          result-type-value result-type-term success-fn))))
    ((surface-record-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (items nil))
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
           (multiple-value-bind (field-type field-value)
               (pattern-record-field-info record-type subject-value key)
             (push (list (surface-record-pattern-entry-pattern entry)
                         (make-core-projection
                          :object subject-core
                          :key key
                          :span (surface-span entry))
                         field-type
                         field-value)
                   items))))
       (compile-pattern-items
        state context (nreverse items) bindings
        on-fail-core on-fail-type fail-depth
        result-type-value result-type-term success-fn)))
    ((surface-open-pattern-p pattern)
     (let* ((record-type (pattern-record-type pattern subject-type))
            (fields (core-record-type-fields
                     (sem-record-type-term record-type)))
            (bindings bindings)
            (whole-name (surface-open-pattern-name pattern)))
       (when whole-name
         (ensure-unique-match-binding whole-name bindings pattern)
         (push (make-pattern-binding
                :name whole-name
                :type subject-type
                :core subject-core
                :span (surface-open-pattern-span pattern))
               bindings))
       (loop for field in fields
             do (let ((key (core-field-name field)))
                  (ensure-unique-match-binding key bindings pattern)
                  (multiple-value-bind (field-type field-value)
                      (pattern-record-field-info record-type subject-value key)
                    (declare (ignore field-value))
                    (push (make-pattern-binding
                           :name key
                           :type field-type
                           :core (make-core-projection
                                  :object subject-core
                                  :key key
                                  :span (or (core-field-span field)
                                            (surface-open-pattern-span pattern)))
                           :span (or (core-field-span field)
                                     (surface-open-pattern-span pattern)))
                          bindings))))
       (funcall success-fn context bindings)))
    ((surface-constructor-pattern-p pattern)
     (compile-constructor-pattern
      state context subject-core subject-type subject-value pattern bindings
      on-fail-core on-fail-type fail-depth
      result-type-value result-type-term success-fn))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported pattern form" pattern))))

(defun pattern-exhaustive-p (state context pattern subject-type)
  (declare (ignore context))
  (let ((global-env (elaboration-state-global-env state)))
    (labels ((check (pattern subject-type subject-value)
               (cond
                 ((surface-variable-pattern-p pattern) t)
                 ((surface-wildcard-pattern-p pattern) t)
                 ((surface-open-pattern-p pattern) t)
                 ((surface-named-pattern-p pattern)
                  (check (surface-named-pattern-pattern pattern)
                         subject-type subject-value))
                 ((surface-record-pattern-p pattern)
                  (let ((record-type
                          (pattern-record-type pattern subject-type)))
                    (every
                     (lambda (entry)
                       (multiple-value-bind (field-type field-value)
                           (pattern-record-field-info
                            record-type subject-value
                            (surface-record-pattern-entry-key entry))
                         (check
                          (surface-record-pattern-entry-pattern entry)
                          field-type field-value)))
                     (surface-record-pattern-entries pattern))))
                 ((surface-constructor-pattern-p pattern)
                  (let* ((choice-type
                           (kernel-resolve-choice-value
                            global-env subject-type)))
                    (unless choice-type
                      (elaborate-fail :not-a-choice
                                      "constructor pattern requires a choice type"
                                      pattern
                                      :actual subject-type))
                    (let* ((name (surface-constructor-pattern-name pattern))
                           (specs (sem-choice-constructor-specs choice-type))
                           (spec (find-if
                                  (lambda (candidate)
                                    (string= (core-constructor-spec-name
                                              candidate)
                                             name))
                                  specs)))
                      (unless spec
                        (elaborate-fail :unknown-constructor
                                        (format nil
                                                "choice has no constructor ~S"
                                                name)
                                        pattern))
                      (let ((payload-types
                              (eval-choice-payload-types choice-type spec))
                            (arguments
                              (surface-constructor-pattern-arguments pattern)))
                        (unless (= (length payload-types)
                                   (length arguments))
                          (elaborate-fail
                           :constructor-arity
                           (format nil
                                   "constructor ~S expects ~D payload~%got ~D pattern arguments"
                                   name
                                   (length payload-types)
                                   (length arguments))
                           pattern))
                        (and (= 1 (length specs))
                             (every (lambda (argument payload-type)
                                      (check argument
                                             payload-type
                                             (make-sem-neutral-var 0)))
                                    arguments
                                    payload-types))))))
                 (t nil))))
      (check pattern subject-type (make-sem-neutral-var 0)))))
