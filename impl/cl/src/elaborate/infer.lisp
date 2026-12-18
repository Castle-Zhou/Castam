(in-package #:castam)

(defvar *current-definition-id* nil)
(defvar *current-choice-nominal-id* nil)

(declaim (ftype (function (t t t) (values t t)) elaborate-infer)
         (ftype (function (t t t t) t) elaborate-check))

(defun elaborate-fail (code message node &key
                                           span
                                           expected
                                           actual
                                           term
                                           details)
  (elaboration-error
   code message
   :span (or span (surface-span node))
   :expected expected
   :actual actual
   :term term
   :details details))

(defun elaborate-primitive-type (state name)
  (kernel-primitive-type (elaboration-state-global-env state) name))

(defun elaborate-bool-type (state)
  (elaborate-primitive-type state "std:Bool"))

(defun elaborate-bool-literal (value span)
  (make-core-constructor
   :owner (make-core-global :id "std:Bool" :span span)
   :name (if value "True" "False")
   :unique-id (if value "std:True" "std:False")
   :arguments nil
   :span span))

(defun fresh-choice-id (state)
  (format nil "$choice~D" (incf (elaboration-state-choice-counter state))))

(defun elaborate-choice-type (state context surface-choice nominal-id)
  (let ((owner-id (or *current-definition-id*
                      nominal-id
                      (fresh-choice-id state)))
        (constructors nil)
        (seen nil)
        (unique-entries nil))
    (dolist (surface-constructor (surface-choice-constructors surface-choice))
      (let ((name (surface-constructor-name surface-constructor)))
        (when (member name seen :test #'string=)
          (elaborate-fail :duplicate-constructor
                          (format nil "duplicate constructor name ~S" name)
                          surface-constructor
                          :details (list :name name)))
        (push name seen)
        (let* ((payload-types
                 (mapcar
                  (lambda (payload)
                    (multiple-value-bind (core semantic)
                        (elaborate-surface-type state context payload)
                      (declare (ignore semantic))
                      core))
                  (surface-constructor-payload-types surface-constructor)))
               (unique-p (surface-constructor-unique-p surface-constructor))
               (unique-id
                 (when unique-p
                   (format nil "~A:ctor:~A" owner-id name)))
               (spec (make-core-constructor-spec
                      :name name
                      :payload-types payload-types
                      :unique-id unique-id
                      :span (surface-constructor-span surface-constructor))))
          (push spec constructors)
          (when unique-p
            (push (list name unique-id) unique-entries)))))
    (let ((core (make-core-choice
                 :constructors (nreverse constructors)
                 :nominal-id nominal-id
                 :span (surface-choice-span surface-choice))))
      (when (and *current-definition-id* (not (null unique-entries)))
        (dolist (entry (nreverse unique-entries))
          (register-unique-constructor
           state
           (first entry)
           *current-definition-id*
           (second entry))))
      core)))

(defun surface-newtype-choice-p (surface)
  (and (surface-newtype-p surface)
       (let ((inner (surface-newtype-type surface)))
         (or (surface-choice-p inner)
             (surface-newtype-choice-p inner)))))

(defun surface-newtype-choice-expression-p (surface)
  (cond
    ((surface-newtype-choice-p surface) t)
    ((surface-lambda-p surface)
     (surface-newtype-choice-expression-p
      (surface-lambda-body surface)))
    (t nil)))

(defun surface-choice-type-expression-p (surface)
  (cond
    ((surface-choice-p surface) t)
    ((surface-newtype-choice-p surface) t)
    ((surface-lambda-p surface)
     (and (null (surface-lambda-implicit-parameters surface))
          (null (surface-lambda-implicit-constraints surface))
          (surface-choice-type-expression-p
           (surface-lambda-body surface))))
    (t nil)))

(defun surface-nominal-expression-p (surface)
  (cond
    ((surface-newtype-p surface) t)
    ((surface-lambda-p surface)
     (and (null (surface-lambda-implicit-parameters surface))
          (null (surface-lambda-implicit-constraints surface))
          (surface-nominal-expression-p
           (surface-lambda-body surface))))
    (t nil)))

(defun surface-choice-definition-p (surface)
  (surface-choice-type-expression-p surface))

(defun core-choice-type-expression-p (term)
  (cond
    ((core-choice-p term) t)
    ((core-lam-group-p term)
     (core-choice-type-expression-p (core-lam-group-body term)))
    (t nil)))

(defun set-core-choice-expression-nominal-id (term id)
  (cond
    ((core-choice-p term)
     (setf (core-choice-nominal-id term) id)
     term)
    ((core-lam-group-p term)
     (setf (core-lam-group-body term)
           (set-core-choice-expression-nominal-id
            (core-lam-group-body term) id))
     term)
    (t term)))

(defun elaborate-recursive-choice-signature (state context surface)
  (cond
    ((or (surface-choice-p surface)
         (surface-newtype-choice-p surface))
     (make-core-universe
      :level (make-core-global :id "std:Z")))
    ((surface-lambda-p surface)
     (let ((cur context)
           (binders nil)
           (seen nil))
       (dolist (parameter (surface-lambda-parameters surface))
         (let ((pattern (surface-pattern-parameter-pattern parameter))
               (annotation (surface-pattern-parameter-annotation parameter)))
           (unless (surface-variable-pattern-p pattern)
             (elaborate-fail :unsupported-pattern
                             "recursive type parameters must be variables"
                             parameter))
           (let ((name (surface-variable-pattern-name pattern)))
             (when (member name seen :test #'string=)
               (elaborate-fail :duplicate-binding
                               (format nil "duplicate type parameter ~S" name)
                               parameter))
             (push name seen)
             (unless annotation
               (elaborate-fail :missing-annotation
                               "recursive type parameter requires an annotation"
                               parameter))
             (multiple-value-bind (type-core type-semantic erased)
                 (elaborate-binder-annotation
                  state cur annotation parameter)
               (let ((relevance (if erased :erased :runtime)))
                 (push (make-core-binder
                        :name name
                        :type type-core
                        :multiplicity :default
                        :visibility :explicit
                        :relevance relevance
                        :span (surface-pattern-parameter-span parameter))
                       binders)
                 (setf cur
                       (kernel-context-extend
                        cur name type-semantic
                        :relevance relevance
                        :span (surface-pattern-parameter-span parameter))))))))
       (let ((result
               (elaborate-recursive-choice-signature
                state cur (surface-lambda-body surface))))
         (make-core-pi-group
          :binders (nreverse binders)
          :result result
          :total-p nil
          :span (surface-span surface)))))
    (t
     (elaborate-fail :invalid-choice-definition
                     "recursive choice definition must return a choice"
                     surface))))

(defun elaborate-unique-constructor-term (state context name arguments span node)
  (let* ((entry (lookup-unique-constructor state name)))
    (unless entry
      (return-from elaborate-unique-constructor-term nil))
    (let* ((global-env (elaboration-state-global-env state))
           (owner (make-core-global
                   :id (unique-constructor-entry-choice-id entry)
                   :span span))
           (owner-type
             (kernel-resolve-choice-value
              global-env
              (kernel-evaluate-type global-env context owner))))
      (unless owner-type
        (elaborate-fail :not-a-choice
                        "unique constructor owner is not a choice"
                        node))
      (let* ((spec (find-choice-constructor-spec-by-key
                    owner-type name
                    (unique-constructor-entry-unique-id entry)))
             (payload-types (when spec
                              (eval-choice-payload-types owner-type spec))))
        (unless spec
          (elaborate-fail :unknown-constructor
                          (format nil "unknown unique constructor ~S" name)
                          node
                          :details (list :name name)))
        (unless (= (length payload-types) (length arguments))
          (elaborate-fail :constructor-arity
                          (format nil
                                  "constructor ~S expects ~D payload~:P, got ~D"
                                  name
                                  (length payload-types)
                                  (length arguments))
                          node
                          :details (list :expected (length payload-types)
                                         :actual (length arguments))))
        (let ((core-arguments
                (loop for argument in arguments
                      for payload-type in payload-types
                      collect (elaborate-check
                               state context argument payload-type))))
          (values
           (make-core-constructor
            :owner owner
            :name name
            :unique-id (unique-constructor-entry-unique-id entry)
            :arguments core-arguments
            :span span)
           owner-type))))))

(defun surface-constructor-call (surface)
  (cond
    ((surface-variable-p surface)
     (values (surface-variable-name surface) nil t))
    ((and (surface-application-p surface)
          (surface-variable-p (surface-application-function surface)))
     (values (surface-variable-name
              (surface-application-function surface))
             (surface-application-arguments surface)
             t))
    (t (values nil nil nil))))

(defun surface-name-bound-in-value-position-p (state context name)
  (or (multiple-value-bind (index binding)
          (elaborate-context-lookup context name)
        (declare (ignore index))
        (not (null binding)))
      (not (null (lookup-surface-global
                  (elaboration-state-names state) name)))
      (not (null (assoc name *builtin-type-names* :test #'string=)))))

(defun elaborate-constructor-check (state context surface expected-type)
  (multiple-value-bind (name arguments call-p)
      (surface-constructor-call surface)
    (unless call-p
      (return-from elaborate-constructor-check nil))
    (when (surface-name-bound-in-value-position-p state context name)
      (return-from elaborate-constructor-check nil))
    (let* ((global-env (elaboration-state-global-env state))
           (choice-type
             (kernel-resolve-choice-value global-env expected-type)))
      (unless choice-type
        (return-from elaborate-constructor-check nil))
      (let ((spec (find-if
                   (lambda (candidate)
                     (string= (core-constructor-spec-name candidate) name))
                   (sem-choice-constructor-specs choice-type))))
        (unless spec
          (return-from elaborate-constructor-check nil))
        (let ((payload-types (eval-choice-payload-types choice-type spec)))
          (unless (= (length payload-types) (length arguments))
            (elaborate-fail
             :constructor-arity
             (format nil
                     "constructor ~S expects ~D payload~:P, got ~D"
                     name (length payload-types) (length arguments))
             surface
             :details (list :expected (length payload-types)
                            :actual (length arguments))))
          (let ((core-arguments
                  (loop for argument in arguments
                        for payload-type in payload-types
                        collect (elaborate-check
                                 state context argument payload-type)))
                (owner-term
                  (readback-value expected-type
                                  (kernel-context-depth context))))
            (values
             (make-core-constructor
              :owner owner-term
              :name (core-constructor-spec-name spec)
              :unique-id (core-constructor-spec-unique-id spec)
              :arguments core-arguments
              :span (surface-span surface))
             t)))))))

(defun elaborate-check-implicit (node implicit-parameters implicit-constraints)
  (unless (null implicit-constraints)
    (elaborate-fail :unsupported-constraint
                    "implicit constraints are not supported in stage 2"
                    node))
  (unless (null implicit-parameters)
    (elaborate-fail :unsupported-implicit-parameter
                    "implicit parameters are not supported in stage 2"
                    node)))

(defparameter *pattern-subject-temp-name* "$pattern-subject")

(defun pattern-binding-core-shift (binding shift)
  (core-shift (pattern-binding-core binding) shift 0))

(defun pattern-binding-core-with-subject-global (binding global-id span)
  (core-subst-many
   (pattern-binding-core binding)
   (list (make-core-global :id global-id :span span))))

(defun pattern-binding-relevance (binding)
  (if (sem-universe-p (pattern-binding-type binding))
      :erased
      :runtime))

(defun pattern-binding-binder (binding depth)
  (make-core-binder
   :name (pattern-binding-name binding)
   :type (readback-value (pattern-binding-type binding) depth)
   :multiplicity :default
   :visibility :explicit
   :relevance (pattern-binding-relevance binding)
   :span (pattern-binding-span binding)))

(defun extend-context-with-pattern-plan (context plan)
  (let ((current context))
    (dolist (binding (pattern-plan-bindings plan) current)
      (setf current
            (kernel-context-extend
             current
             (pattern-binding-name binding)
             (pattern-binding-type binding)
             :relevance (pattern-binding-relevance binding)
             :span (pattern-binding-span binding))))))

(defun extend-context-with-subject-and-pattern (context subject-type plan span)
  (let ((current
          (kernel-context-extend
           context
           *pattern-subject-temp-name*
           subject-type
           :relevance (if (sem-universe-p subject-type)
                          :erased
                          :runtime)
           :span span)))
    (extend-context-with-pattern-plan current plan)))

(defun wrap-let-pattern-bindings (inner plan base-depth)
  (let ((specs (loop for binding in (pattern-plan-bindings plan)
                     for index from 0
                     collect (list binding index)))
        (body inner))
    (dolist (spec (reverse specs) body)
      (let* ((binding (first spec))
             (index (second spec))
             (binder (pattern-binding-binder binding (+ base-depth 1 index)))
             (value (pattern-binding-core-shift binding index)))
        (setf body
              (make-core-let
               :binder binder
               :value value
               :body body
               :span (pattern-binding-span binding)))))))

(defun make-pattern-subject-let (rhs-core rhs-type inner base-depth span)
  (let ((binder
          (make-core-binder
           :name *pattern-subject-temp-name*
           :type (readback-value rhs-type base-depth)
           :multiplicity :default
           :visibility :explicit
           :relevance (if (sem-universe-p rhs-type)
                          :erased
                          :runtime)
           :span span)))
    (make-core-let
     :binder binder
     :value rhs-core
     :body inner
     :span span)))

(defun check-pattern-exhaustiveness (plan else-branch node)
  (when (pattern-plan-refutable-p plan)
    (if else-branch
        (elaborate-fail
         :unsupported-choice-pattern
         "refutable pattern matching requires stage 3 choice support"
         node
         :details (list :stage 3))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node)))
  plan)

(defun ensure-lambda-pattern-irrefutable (plan parameter)
  (when (pattern-plan-refutable-p plan)
    (elaborate-fail
     :unsupported-choice-pattern
     "refutable lambda parameter patterns require stage 3 choice support"
     parameter
     :details (list :stage 3)))
  plan)

(defun check-new-pattern-binding-names (plan seen node)
  (let ((current seen))
    (dolist (binding (pattern-plan-bindings plan) current)
      (let ((name (pattern-binding-name binding)))
        (when (member name current :test #'string=)
          (elaborate-fail :duplicate-binding
                          (format nil "duplicate parameter binding ~S" name)
                          node))
        (push name current)))))

(defun elaborate-parse-literal-value (node)
  (let ((kind (surface-literal-kind node))
        (lexeme (surface-literal-lexeme node)))
    (case kind
      (:integer
       (parse-integer lexeme))
      (:float
       (let* ((dot (position #\. lexeme))
              (integer-part (parse-integer lexeme :end dot))
              (fraction-text (subseq lexeme (1+ dot)))
              (fraction-part (if (plusp (length fraction-text))
                                 (parse-integer fraction-text)
                                 0))
              (scale (expt 10 (length fraction-text))))
         (coerce (+ integer-part (/ fraction-part scale))
                 'double-float)))
      (:string
       (or (surface-literal-value node) ""))
      (otherwise
       (elaborate-fail :invalid-literal
                       "unsupported literal kind"
                       node)))))

(defun elaborate-binder-annotation (state context annotation node)
  (declare (ignore node))
  (let ((type-node annotation)
        (explicit-erase nil))
    (when (surface-multiplicity-p type-node)
      (let ((kind (surface-multiplicity-kind type-node)))
        (if (string= kind "erase")
            (progn
              (setf explicit-erase t)
              (setf type-node (surface-multiplicity-type type-node)))
            (elaborate-fail :unsupported-multiplicity
                            (format nil "multiplicity ~S is not supported in stage 2"
                                    kind)
                            type-node))))
    (multiple-value-bind (type-core type-semantic)
        (elaborate-surface-type state context type-node)
      (values type-core type-semantic
              (or explicit-erase (sem-universe-p type-semantic))))))

(defun pi-group-implicit-p (type)
  (and (sem-pi-group-p type)
       (let ((binders
               (core-pi-group-binders (sem-pi-group-term type))))
         (and binders
              (every (lambda (binder)
                       (eq (core-binder-visibility binder) :implicit))
                     binders)))))

(defun elaborate-surface-implicit-binders
    (state context implicit-parameters implicit-constraints node)
  (let ((cur context)
        (binders nil)
        (seen nil))
    (dolist (parameter implicit-parameters)
      (let* ((pattern (surface-pattern-parameter-pattern parameter))
             (annotation (surface-pattern-parameter-annotation parameter)))
        (unless (surface-variable-pattern-p pattern)
          (elaborate-fail :unsupported-pattern
                          "implicit parameter patterns are not supported here"
                          parameter))
        (let ((name (surface-variable-pattern-name pattern)))
          (when (member name seen :test #'string=)
            (elaborate-fail :duplicate-binding
                            (format nil "duplicate implicit parameter ~S" name)
                            parameter))
          (push name seen)
          (unless annotation
            (elaborate-fail :missing-annotation
                            "implicit parameter requires a type annotation"
                            parameter))
          (multiple-value-bind (type-core type-semantic erased)
              (elaborate-binder-annotation state cur annotation parameter)
            (let ((relevance (if erased :erased :runtime)))
              (push (make-core-binder
                     :name name
                     :type type-core
                     :multiplicity :default
                     :visibility :implicit
                     :relevance relevance
                     :role nil
                     :span (surface-pattern-parameter-span parameter))
                    binders)
              (setf cur
                    (kernel-context-extend
                     cur name type-semantic
                     :multiplicity :default
                     :visibility :implicit
                     :relevance relevance
                     :span (surface-pattern-parameter-span parameter))))))))
    (multiple-value-bind (constraint-binders constraint-context)
        (elaborate-implicit-constraint-binders
         state cur implicit-constraints node)
      (values (append (nreverse binders) constraint-binders)
              constraint-context))))

(defun elaborate-explicit-function-type-core (state context node)
  (let ((cur context)
        (binders nil)
        (seen nil))
    (dolist (parameter (surface-function-type-parameters node))
      (let ((annotation (surface-parameter-annotation parameter))
            (name (surface-parameter-name parameter)))
        (unless annotation
          (elaborate-fail :missing-annotation
                          "function type parameter requires a type annotation"
                          parameter))
        (when (and name (member name seen :test #'string=))
          (elaborate-fail :duplicate-binding
                          (format nil "duplicate parameter name ~S" name)
                          parameter))
        (when name (push name seen))
        (multiple-value-bind (type-core type-semantic erased)
            (elaborate-binder-annotation state cur annotation parameter)
          (let ((relevance (if erased :erased :runtime)))
            (push (make-core-binder
                   :name name
                   :type type-core
                   :multiplicity :default
                   :visibility :explicit
                   :relevance relevance
                   :span (surface-parameter-span parameter))
                  binders)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :relevance relevance
                   :span (surface-parameter-span parameter)))))))
    (multiple-value-bind (result-core result-semantic)
        (elaborate-surface-type
         state cur (surface-function-type-result node))
      (declare (ignore result-semantic))
      (make-core-pi-group
       :binders (nreverse binders)
       :result result-core
       :total-p nil
       :span (surface-function-type-span node)))))

(defun elaborate-function-type-core (state context node)
  (let ((implicit-parameters
          (surface-function-type-implicit-parameters node))
        (implicit-constraints
          (surface-function-type-implicit-constraints node)))
    (if (and (null implicit-parameters)
             (null implicit-constraints))
        (elaborate-explicit-function-type-core state context node)
        (multiple-value-bind (implicit-binders implicit-context)
            (elaborate-surface-implicit-binders
             state context implicit-parameters implicit-constraints node)
          (let ((explicit-core
                  (elaborate-explicit-function-type-core
                   state implicit-context node)))
            (make-core-pi-group
             :binders implicit-binders
             :result explicit-core
             :total-p nil
             :span (surface-function-type-span node)))))))

(defun elaborate-combination-type-core (state context node)
  (let ((cur context)
        (fields nil)
        (seen nil))
    (dolist (key (surface-combination-type-keys node))
      (unless (surface-signature-p key)
        (elaborate-fail :unsupported-syntax
                        "record type fields must be signatures"
                        key))
      (let ((name (surface-signature-name key))
            (annotation (surface-signature-annotation key)))
        (when (member name seen :test #'equal)
          (elaborate-fail :duplicate-field
                          (format nil "duplicate record field ~S" name)
                          key))
        (push name seen)
        (unless annotation
          (elaborate-fail :missing-annotation
                          "record field requires a type annotation"
                          key))
        (multiple-value-bind (type-core type-semantic erased)
            (elaborate-binder-annotation state cur annotation key)
          (let ((relevance (if erased :erased :runtime)))
            (push (make-core-field
                   :name name
                   :type type-core
                   :multiplicity :default
                   :relevance relevance
                   :span (surface-signature-span key))
                  fields)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :relevance relevance
                   :span (surface-signature-span key)))))))
    (make-core-record-type
     :fields (nreverse fields)
     :span (surface-combination-type-span node))))

(defun elaborate-surface-type (state context surface)
  (multiple-value-bind (core type)
      (elaborate-infer state context surface)
    (unless (sem-universe-p type)
      (elaborate-fail :not-a-type
                      "expression is not a type"
                      surface
                      :expected nil
                      :actual type
                      :term core))
    (values core
            (kernel-evaluate-type
             (elaboration-state-global-env state)
             context
             core))))

(defun elaborate-variable-infer (state context node)
  (let* ((name (surface-variable-name node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state)))
    (multiple-value-bind (index binding)
        (elaborate-context-lookup context name)
      (when binding
        (let ((core (make-core-var :index index :span span)))
          (return-from elaborate-variable-infer
            (values core
                    (infer-core-term global-env context core))))))
    (let ((id (lookup-surface-global
               (elaboration-state-names state) name)))
      (when id
        (let ((core (make-core-global :id id :span span)))
          (return-from elaborate-variable-infer
            (values core
                    (infer-core-term global-env context core))))))
    (let ((unique (lookup-unique-constructor state name)))
      (when unique
        (multiple-value-bind (core type)
            (elaborate-unique-constructor-term
             state context name nil span node)
          (return-from elaborate-variable-infer (values core type)))))
    (let ((type-id (cdr (assoc name *builtin-type-names* :test #'string=)))
          (value-entry (assoc name *builtin-value-names* :test #'string=)))
      (cond
        (type-id
         (let ((core (make-core-global :id type-id :span span)))
           (values core
                   (infer-core-term global-env context core))))
        (value-entry
         (let ((core (elaborate-bool-literal (cdr value-entry) span)))
           (values core
                   (infer-core-term global-env context core))))
        ((string= name "Type")
         (let ((core (make-core-universe
                      :level (make-core-global :id "std:Z")
                      :span span)))
           (values core
                   (infer-core-term global-env context core))))
        (t
         (let ((oracle-id
                 (cdr (assoc name *builtin-oracle-names* :test #'string=))))
           (if oracle-id
               (let ((core (make-core-global :id oracle-id :span span)))
                 (values core
                         (infer-core-term global-env context core)))
               (multiple-value-bind (method-core method-type found)
                   (elaborate-method-reference state context name)
                 (if found
                     (values method-core method-type)
                     (elaborate-fail :unknown-name
                                     (format nil "unknown name ~S" name)
                                     node
                                     :details (list :name name)))))))))))

(defun elaborate-literal-infer (state context node)
  (let ((core (make-core-literal
               :kind (surface-literal-kind node)
               :value (elaborate-parse-literal-value node)
               :span (surface-span node))))
    (values core
            (infer-core-term
             (elaboration-state-global-env state)
             context core))))

(defun record-value-bindings (node)
  (let ((seen nil)
        (result nil))
    (dolist (key (surface-combination-keys node))
      (unless (surface-binding-p key)
        (elaborate-fail :unsupported-syntax
                        "record value entries must be bindings"
                        key))
      (when (surface-binding-recursive-p key)
        (elaborate-fail :unsupported-recursive-definition
                        "recursive bindings are not supported in stage 2"
                        key))
      (when (surface-binding-annotation key)
        (elaborate-fail :unsupported-field-annotation
                        "annotated record fields are not supported in stage 2"
                        key))
      (let ((name (surface-binding-name key)))
        (when (member name seen :test #'equal)
          (elaborate-fail :duplicate-field
                          (format nil "duplicate record field ~S" name)
                          key))
        (push name seen)
        (push key result)))
    (nreverse result)))

(defun wrap-record-value-lets (specs inner)
  (let ((body inner))
    (dolist (spec (reverse specs) body)
      (let ((binding (first spec))
            (binder (second spec))
            (value (third spec)))
        (setf body
              (make-core-let
               :binder binder
               :value value
               :body body
               :span (surface-span binding)))))))

(defun elaborate-record-value-infer (state context node)
  (let* ((bindings (record-value-bindings node))
         (global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (cur context)
         (specs nil))
    (dolist (binding bindings)
      (multiple-value-bind (core-value value-type)
          (elaborate-infer state cur (surface-binding-value binding))
        (let* ((name (surface-binding-name binding))
               (type-term (readback-value
                           value-type (kernel-context-depth cur)))
               (relevance (if (sem-universe-p value-type)
                              :erased
                              :runtime))
               (binder (make-core-binder
                        :name name
                        :type type-term
                        :multiplicity :default
                        :visibility :explicit
                        :relevance relevance
                        :span (surface-span binding))))
          (push (list binding binder core-value) specs)
          (setf cur
                (kernel-context-extend
                 cur name value-type
                 :relevance relevance
                 :span (surface-span binding))))))
    (let* ((specs (nreverse specs))
           (count (length specs))
           (entries
             (loop for spec in specs
                   for index from 0
                   for binding = (first spec)
                   collect (make-core-record-entry
                            :name (surface-binding-name binding)
                            :value (make-core-var
                                    :index (- count 1 index)
                                    :span (surface-span binding))
                            :span (surface-span binding))))
           (record-core
             (make-core-record-value
              :entries entries
              :span (surface-span node)))
           (core (wrap-record-value-lets specs record-core))
           (fields
             (loop for spec in specs
                   for binding = (first spec)
                   for binder = (second spec)
                   collect (make-core-field
                            :name (surface-binding-name binding)
                            :type (core-binder-type binder)
                            :span (surface-span binding))))
           (record-type-term
             (make-core-record-type
              :fields fields
              :span (surface-span node))))
      (values core
              (eval-core record-type-term
                         (kernel-env-for-depth depth)
                         global-env)))))

(defun elaborate-record-value-check-sequential
    (state context node expected-type bindings expected-fields)
  (let* ((global-env (elaboration-state-global-env state))
         (outer-depth (kernel-context-depth context))
         (cur context)
         (prior-values nil)
         (specs nil))
    (loop for binding in bindings
          for field in expected-fields
          for index from 0
          do (let* ((domain
                      (instantiate-record-field-type
                       expected-type index prior-values))
                    (current-depth (kernel-context-depth cur))
                    (type-term (readback-value domain current-depth))
                    (relevance
                      (if (or (eq (core-field-relevance field) :erased)
                              (sem-universe-p domain))
                          :erased
                          :runtime))
                    (core-value
                      (elaborate-check
                       state cur
                       (surface-binding-value binding)
                       domain))
                    (name (surface-binding-name binding))
                    (binder (make-core-binder
                             :name name
                             :type type-term
                             :multiplicity (core-field-multiplicity field)
                             :visibility :explicit
                             :relevance relevance
                             :span (surface-span binding)))
                    (prior-value
                      (safe-evaluate-core-in-env
                       core-value
                       (semantic-env-extend
                        (kernel-env-for-depth outer-depth)
                        prior-values)
                       global-env)))
               (push (list binding binder core-value) specs)
               (setf prior-values
                     (append prior-values (list prior-value))
                     cur
                     (kernel-context-extend
                      cur name domain
                      :multiplicity (core-field-multiplicity field)
                      :relevance relevance
                      :span (surface-span binding)))))
    (let* ((specs (nreverse specs))
           (count (length specs))
           (entries
             (loop for spec in specs
                   for index from 0
                   for binding = (first spec)
                   collect (make-core-record-entry
                            :name (surface-binding-name binding)
                            :value (make-core-var
                                    :index (- count 1 index)
                                    :span (surface-span binding))
                            :span (surface-span binding))))
           (record-core
             (make-core-record-value
              :entries entries
              :span (surface-span node))))
      (wrap-record-value-lets specs record-core))))

(defun elaborate-record-value-check (state context node expected-type)
  (let* ((bindings (record-value-bindings node))
         (expected-fields
           (core-record-type-fields
            (sem-record-type-term expected-type))))
    (unless (= (length bindings) (length expected-fields))
      (elaborate-fail :record-field-mismatch
                      "record value field count does not match record type"
                      node
                      :expected expected-type))
    (loop for binding in bindings
          for field in expected-fields
          do (unless (equal (surface-binding-name binding)
                            (core-field-name field))
               (elaborate-fail :record-field-mismatch
                               (format nil "record field ~S does not match expected ~S"
                                       (surface-binding-name binding)
                                       (core-field-name field))
                               node
                               :expected expected-type)))
    (elaborate-record-value-check-sequential
     state context node expected-type bindings expected-fields)))

(defvar *elaboration-fallback-level* 0)

(defun safe-evaluate-core-in-env (core env global-env)
  (handler-case
      (eval-core core env global-env)
    (core-eval-error ()
      (make-sem-neutral-var (- (incf *elaboration-fallback-level*))))))

(defun safe-elaborate-evaluate-core (core depth global-env)
  (safe-evaluate-core-in-env core (kernel-env-for-depth depth) global-env))

(defun elaborate-implicit-binder-meta
    (state context cur-type binder prior-values span)
  (let* ((domain (instantiate-pi-domain cur-type prior-values))
         (meta-core (fresh-elab-meta
                     state domain context span :implicit-argument))
         (cell (core-meta-cell meta-core))
         (meta-value (meta-semantic-value cell span)))
    (let ((role (core-binder-role binder)))
      (when (member role '(:dictionary :proof))
        (let* ((role-data (core-binder-role-data binder))
               (interface-id (getf role-data :interface-id))
               (arg-cores (getf role-data :arg-cores))
               (env (semantic-env-extend
                     (sem-pi-group-env cur-type) prior-values))
               (global-env (sem-pi-group-global-env cur-type))
               (argument-values
                 (mapcar (lambda (arg-core)
                           (eval-core arg-core env global-env))
                         arg-cores)))
          (add-elab-constraint
           state :interface
           (list :interface-id interface-id
                 :arguments argument-values
                 :context context
                 :depth (kernel-context-depth context)
                 :meta-cell cell)
           :span span
           :origin :implicit-argument))))
    (values meta-core meta-value)))

(defun elaborate-implicit-application-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (surface-arguments
           (surface-implicit-application-arguments node))
         (argument-count (length surface-arguments)))
    (multiple-value-bind (core-function function-type)
        (elaborate-infer state context
                         (surface-implicit-application-function node))
      (unless (pi-group-implicit-p function-type)
        (elaborate-fail :not-a-function
                        "implicit application requires an implicit PiGroup"
                        node
                        :actual function-type))
      (let ((binders
              (core-pi-group-binders (sem-pi-group-term function-type)))
            (prior-values nil)
            (core-arguments nil)
            (arg-index 0))
        (dolist (binder binders)
          (let ((domain (instantiate-pi-domain function-type prior-values)))
            (if (and (null (core-binder-role binder))
                     (< arg-index argument-count))
                (let ((argument (nth arg-index surface-arguments)))
                  (incf arg-index)
                  (let ((core-argument
                          (elaborate-check state context argument domain)))
                    (push core-argument core-arguments)
                    (setf prior-values
                          (append prior-values
                                  (list (safe-elaborate-evaluate-core
                                         core-argument depth global-env))))))
                (multiple-value-bind (meta-core meta-value)
                    (elaborate-implicit-binder-meta
                     state context function-type binder prior-values
                     (surface-span node))
                  (push meta-core core-arguments)
                  (setf prior-values
                        (append prior-values (list meta-value)))))))
        (unless (= arg-index argument-count)
          (elaborate-fail
           :arity-mismatch
           (format nil "too many implicit arguments: expected at most ~D, got ~D"
                   (count-if (lambda (binder)
                               (null (core-binder-role binder)))
                             binders)
                   argument-count)
           node))
        (values
         (make-core-app-group
          :function core-function
          :arguments (nreverse core-arguments)
          :span (surface-span node))
         (instantiate-pi-result function-type prior-values))))))

(defun elaborate-application-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (function-surface (surface-application-function node))
         (arguments (surface-application-arguments node)))
    (when (surface-variable-p function-surface)
      (let ((name (surface-variable-name function-surface)))
        (when (and (not (surface-name-bound-in-value-position-p
                         state context name))
                   (lookup-unique-constructor state name))
          (multiple-value-bind (core type)
              (elaborate-unique-constructor-term
               state context name arguments (surface-span node) node)
            (return-from elaborate-application-infer
              (values core type))))))
    (multiple-value-bind (core-function function-type)
        (elaborate-infer state context function-surface)
      (let ((cur-core core-function)
            (cur-type function-type))
        (loop while (pi-group-implicit-p cur-type)
              do (let ((binders
                         (core-pi-group-binders
                          (sem-pi-group-term cur-type)))
                       (prior-values nil)
                       (core-arguments nil))
                   (dolist (binder binders)
                     (multiple-value-bind (meta-core meta-value)
                         (elaborate-implicit-binder-meta
                          state context cur-type binder prior-values
                          (surface-span node))
                       (push meta-core core-arguments)
                       (setf prior-values
                             (append prior-values (list meta-value)))))
                   (setf cur-core
                         (make-core-app-group
                          :function cur-core
                          :arguments (nreverse core-arguments)
                          :span (surface-span node))
                         cur-type
                         (instantiate-pi-result cur-type prior-values))))
        (setf core-function cur-core
              function-type cur-type)
        (unless (sem-pi-group-p function-type)
          (elaborate-fail :not-a-function
                          "function position does not have a PiGroup type"
                          node
                          :actual function-type
                          :term core-function))
        (let* ((binders
                 (core-pi-group-binders (sem-pi-group-term function-type)))
               (expected-count (length binders)))
          (unless (= expected-count (length arguments))
            (elaborate-fail :arity-mismatch
                            (format nil "expected ~D argument~:P, got ~D"
                                    expected-count (length arguments))
                            node
                            :details (list :expected expected-count
                                           :actual (length arguments))))
          (let ((prior-values nil)
                (core-arguments nil))
            (dolist (argument arguments)
              (let* ((domain
                       (instantiate-pi-domain function-type prior-values))
                     (core-argument
                       (elaborate-check state context argument domain)))
                (push core-argument core-arguments)
                (setf prior-values
                      (append prior-values
                              (list (safe-elaborate-evaluate-core
                                     core-argument depth global-env))))))
            (values
             (make-core-app-group
              :function core-function
              :arguments (nreverse core-arguments)
              :span (surface-span node))
             (instantiate-pi-result function-type prior-values))))))))

(defun elaborate-projection-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (key (surface-projection-key node))
         (object-surface (surface-projection-object node)))
    (when (surface-variable-p object-surface)
      (multiple-value-bind (core type found)
          (elaborate-method-reference
           state context key (surface-variable-name object-surface))
        (when found
          (return-from elaborate-projection-infer
            (values core type)))))
    (multiple-value-bind (core-object raw-object-type)
        (elaborate-infer state context (surface-projection-object node))
      (let ((object-type (unwrap-semantic-newtype raw-object-type)))
      (unless (sem-record-type-p object-type)
        (elaborate-fail :not-a-record
                        "projection object does not have a record type"
                        node
                        :actual object-type))
      (let* ((fields
               (core-record-type-fields
                (sem-record-type-term object-type)))
             (index (position key fields
                              :key #'core-field-name
                              :test #'equal)))
        (unless index
          (elaborate-fail :missing-field
                          (format nil "record type has no field ~S" key)
                          node
                          :actual object-type))
        (let ((object-value
                (safe-elaborate-evaluate-core
                 core-object depth global-env))
              (prior-values nil))
          (loop for field in (subseq fields 0 index)
                do (setf prior-values
                         (append prior-values
                                 (list (project-semantic-record
                                        object-value
                                        (core-field-name field))))))
          (values
           (make-core-projection
            :object core-object
            :key key
            :span (surface-span node))
           (instantiate-record-field-type
            object-type index prior-values))))))))

(defun surface-method-projection (interface-name method-name span)
  (make-surface-projection
   :object (make-surface-variable :name interface-name :span span)
   :key method-name
   :span span))

(defun surface-method-application (interface-name method-name arguments span)
  (make-surface-application
   :function (surface-method-projection interface-name method-name span)
   :arguments arguments
   :span span))

(defun elaborate-prefix-infer (state context node)
  (let ((operator (surface-prefix-operator node))
        (span (surface-span node)))
    (cond
      ((string= operator "!")
       (let* ((bool-type (elaborate-bool-type state))
              (condition
                (elaborate-check
                 state context (surface-prefix-operand node) bool-type))
              (core (make-core-if
                     :condition condition
                     :then (elaborate-bool-literal nil span)
                     :else (elaborate-bool-literal t span)
                     :span span)))
         (values core bool-type)))
      ((string= operator "-")
       (elaborate-infer
        state context
        (surface-method-application
         "Neg" "neg" (list (surface-prefix-operand node)) span)))
      ((string= operator "+")
       (elaborate-infer state context (surface-prefix-operand node)))
      (t
       (elaborate-fail :unsupported-operator
                       (format nil "operator ~S is not supported" operator)
                       node)))))

(defun elaborate-infix-infer (state context node)
  (let* ((operator (surface-infix-operator node))
         (span (surface-span node))
         (left (surface-infix-left node))
         (right (surface-infix-right node)))
    (cond
      ((string= operator "&&")
       (let* ((bool-type (elaborate-bool-type state))
              (left-core (elaborate-check state context left bool-type))
              (right-core (elaborate-check state context right bool-type)))
         (values
          (make-core-if
           :condition left-core
           :then right-core
           :else (elaborate-bool-literal nil span)
           :span span)
          bool-type)))
      ((string= operator "||")
       (let* ((bool-type (elaborate-bool-type state))
              (left-core (elaborate-check state context left bool-type))
              (right-core (elaborate-check state context right bool-type)))
         (values
          (make-core-if
           :condition left-core
           :then (elaborate-bool-literal t span)
           :else right-core
           :span span)
          bool-type)))
      ((string= operator "+")
       (elaborate-infer
        state context
        (surface-method-application "Add" "add" (list left right) span)))
      ((string= operator "*")
       (elaborate-infer
        state context
        (surface-method-application "Mul" "mul" (list left right) span)))
      ((string= operator "/")
       (elaborate-infer
        state context
        (surface-method-application "Div" "div" (list left right) span)))
      ((string= operator "-")
       (elaborate-infer
        state context
        (surface-method-application
         "Add" "add"
         (list left
               (make-surface-prefix
                :operator "-"
                :operand right
                :span span))
         span)))
      ((string= operator "==")
       (elaborate-infer
        state context
        (surface-method-application "Eq" "eq" (list left right) span)))
      ((string= operator "!=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Eq" "eq" (list left right) span)
         :span span)))
      ((string= operator "<")
       (elaborate-infer
        state context
        (surface-method-application "Ord" "less" (list left right) span)))
      ((string= operator ">")
       (elaborate-infer
        state context
        (surface-method-application "Ord" "less" (list right left) span)))
      ((string= operator "<=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Ord" "less" (list right left) span)
         :span span)))
      ((string= operator ">=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Ord" "less" (list left right) span)
         :span span)))
      (t
       (elaborate-fail :unsupported-operator
                       (format nil "operator ~S is not supported" operator)
                       node)))))

(defun elaborate-if-infer (state context node)
  (let* ((bool-type (elaborate-bool-type state))
         (condition
           (elaborate-check
            state context (surface-if-condition node) bool-type)))
    (multiple-value-bind (then-core then-type)
        (elaborate-infer state context (surface-if-then-branch node))
      (multiple-value-bind (else-core else-type)
          (elaborate-infer state context (surface-if-else-branch node))
        (ensure-elaborate-type-compatible
         state then-type else-type context
         (kernel-context-depth context)
         (surface-span node) node
         :code :branch-type-mismatch)
        (values
         (make-core-if
          :condition condition
          :then then-core
          :else else-core
          :span (surface-span node))
         then-type)))))

(defun elaborate-if-check (state context node expected-type)
  (let* ((bool-type (elaborate-bool-type state))
         (condition
           (elaborate-check
            state context (surface-if-condition node) bool-type))
         (then-core
           (elaborate-check
            state context (surface-if-then-branch node) expected-type))
         (else-core
           (elaborate-check
            state context (surface-if-else-branch node) expected-type)))
    (make-core-if
     :condition condition
     :then then-core
     :else else-core
     :span (surface-span node))))

(defun lambda-pattern-complex-p (pattern)
  (not (or (surface-variable-pattern-p pattern)
           (surface-wildcard-pattern-p pattern))))

(defun lambda-parameter-binder-name (pattern index)
  (if (surface-variable-pattern-p pattern)
      (surface-variable-pattern-name pattern)
      (format nil "$pattern-param~D" index)))

(defun extend-context-with-lambda-leading-lets (context leading-specs)
  (let ((current context))
    (dolist (spec leading-specs current)
      (let ((binding (first spec)))
        (setf current
              (kernel-context-extend
               current
               (pattern-binding-name binding)
               (pattern-binding-type binding)
               :relevance (pattern-binding-relevance binding)
               :span (pattern-binding-span binding)))))))

(defun wrap-lambda-leading-lets (inner leading-specs outer-depth param-count)
  (let ((body inner))
    (dolist (spec (reverse leading-specs) body)
      (let* ((binding (first spec))
             (param-index (second spec))
             (offset (third spec))
             (depth (+ outer-depth param-count offset))
             (shift (+ (- param-count 1 param-index) offset))
             (binder (pattern-binding-binder binding depth))
             (value (pattern-binding-core-shift binding shift)))
        (setf body
              (make-core-let
               :binder binder
               :value value
               :body body
               :span (pattern-binding-span binding)))))))

(defun bind-expected-implicit-binders
    (state context expected-type surface-parameters node)
  (let* ((expected-binders
           (core-pi-group-binders (sem-pi-group-term expected-type)))
         (user-binder-count
           (count-if (lambda (binder)
                       (null (core-binder-role binder)))
                     expected-binders))
         (surface-count (length surface-parameters)))
    (when (and surface-parameters
               (/= surface-count user-binder-count))
      (elaborate-fail
       :binder-mismatch
       (format nil
               "lambda provides ~D implicit parameter~:P, expected ~D"
               surface-count user-binder-count)
       node))
    (let ((cur context)
          (prior-values nil)
          (binders nil)
          (surface-index 0))
      (dolist (expected-binder expected-binders)
        (let* ((current-depth (kernel-context-depth cur))
               (domain (instantiate-pi-domain expected-type prior-values))
               (domain-core (readback-value domain current-depth))
               (role (core-binder-role expected-binder))
               (surface-parameter
                 (when (and (null role)
                            (< surface-index (length surface-parameters)))
                   (prog1 (nth surface-index surface-parameters)
                     (incf surface-index))))
               (binder-name (core-binder-name expected-binder)))
          (when surface-parameter
            (let ((pattern
                    (surface-pattern-parameter-pattern surface-parameter))
                  (annotation
                    (surface-pattern-parameter-annotation surface-parameter)))
              (cond
                ((surface-variable-pattern-p pattern)
                 (setf binder-name (surface-variable-pattern-name pattern)))
                ((surface-wildcard-pattern-p pattern)
                 (unless binder-name
                   (setf binder-name
                         (format nil "$implicit~D" surface-index))))
                (t
                 (elaborate-fail
                  :unsupported-pattern
                  "implicit lambda patterns must be variable or wildcard"
                  surface-parameter)))
              (when annotation
                (multiple-value-bind (type-core type-semantic erased)
                    (elaborate-binder-annotation
                     state cur annotation surface-parameter)
                  (declare (ignore type-core erased))
                  (ensure-elaborate-type-compatible
                   state type-semantic domain cur current-depth
                   (surface-span surface-parameter) surface-parameter
                   :code :binder-type-mismatch)))))
          (unless binder-name
            (setf binder-name
                  (format nil "$implicit~D" (length binders))))
          (let* ((role-data (core-binder-role-data expected-binder))
                 (interface-id
                   (when (member role '(:dictionary :proof))
                     (getf role-data :interface-id)))
                 (dictionary-arguments
                   (when interface-id
                     (let ((arg-cores (getf role-data :arg-cores))
                           (env (semantic-env-extend
                                 (sem-pi-group-env expected-type)
                                 prior-values))
                           (global-env (sem-pi-group-global-env expected-type)))
                       (mapcar (lambda (arg-core)
                                 (eval-core arg-core env global-env))
                               arg-cores))))
                 (binder
                   (make-core-binder
                    :name binder-name
                    :type domain-core
                    :multiplicity
                    (core-binder-multiplicity expected-binder)
                    :visibility
                    (core-binder-visibility expected-binder)
                    :relevance
                    (core-binder-relevance expected-binder)
                    :role role
                    :role-data role-data
                    :span (or (core-binder-span expected-binder)
                              (surface-span node)))))
            (push binder binders)
            (setf cur
                  (kernel-context-extend
                   cur binder-name domain
                   :multiplicity (core-binder-multiplicity expected-binder)
                   :visibility (core-binder-visibility expected-binder)
                   :relevance (core-binder-relevance expected-binder)
                   :dictionary-interface-id interface-id
                   :dictionary-arguments dictionary-arguments
                   :span (core-binder-span binder)))
            (setf prior-values
                  (append prior-values
                          (list (make-sem-neutral-var current-depth)))))))
      (when (and surface-parameters (/= surface-index surface-count))
        (elaborate-fail :binder-mismatch
                        "too many implicit lambda parameters" node))
      (values (nreverse binders)
              cur
              (instantiate-pi-result expected-type prior-values)))))

(defun elaborate-implicit-lambda-infer (state context node)
  (multiple-value-bind (implicit-binders implicit-context)
      (elaborate-surface-implicit-binders
       state context
       (surface-lambda-implicit-parameters node)
       (surface-lambda-implicit-constraints node)
       node)
    (let* ((inner-node (copy-surface-lambda node))
           (outer-depth (kernel-context-depth context))
           (global-env (elaboration-state-global-env state)))
      (setf (surface-lambda-implicit-parameters inner-node) nil
            (surface-lambda-implicit-constraints inner-node) nil)
      (multiple-value-bind (inner-core inner-type)
          (elaborate-lambda-infer state implicit-context inner-node)
        (let* ((inner-type-core
                 (readback-value inner-type
                                 (kernel-context-depth implicit-context)))
               (pi-term
                 (make-core-pi-group
                  :binders implicit-binders
                  :result inner-type-core
                  :total-p nil
                  :span (surface-span node)))
               (pi-semantic
                 (eval-core pi-term
                            (kernel-env-for-depth outer-depth)
                            global-env))
               (lambda-core
                 (make-core-lam-group
                  :binders implicit-binders
                  :body inner-core
                  :span (surface-span node))))
          (values lambda-core pi-semantic))))))

(defun lambda-pattern-parameters-contain-constructor-p (node)
  (some (lambda (parameter)
          (pattern-contains-constructor-p
           (surface-pattern-parameter-pattern parameter)))
        (surface-lambda-parameters node)))

(defun elaborate-lambda-infer (state context node)
  (when (or (surface-lambda-implicit-parameters node)
            (surface-lambda-implicit-constraints node))
    (return-from elaborate-lambda-infer
      (elaborate-implicit-lambda-infer state context node)))
  (when (lambda-pattern-parameters-contain-constructor-p node)
    (return-from elaborate-lambda-infer
      (elaborate-branch-list-infer
       state context (list node) (surface-span node))))
  (elaborate-check-implicit
   node
   (surface-lambda-implicit-parameters node)
   (surface-lambda-implicit-constraints node))
  (let* ((outer-depth (kernel-context-depth context))
         (parameters (surface-lambda-parameters node))
         (param-count (length parameters))
         (cur context)
         (binders nil)
         (leading-specs nil)
         (leading-count 0)
         (seen nil))
    (loop for parameter in parameters
          for index from 0
          do
             (let ((annotation
                     (surface-pattern-parameter-annotation parameter)))
               (unless annotation
                 (elaborate-fail
                  :cannot-infer-lambda
                  "unannotated lambda parameters require an expected function type"
                  node))
               (multiple-value-bind (type-core type-semantic erased)
                   (elaborate-binder-annotation
                    state cur annotation parameter)
                 (let* ((pattern
                          (surface-pattern-parameter-pattern parameter))
                        (plan
                          (elaborate-pattern state cur pattern type-semantic))
                        (complex-p (lambda-pattern-complex-p pattern))
                        (binder-name
                          (lambda-parameter-binder-name pattern index))
                        (relevance (if erased :erased :runtime)))
                   (setf seen
                         (check-new-pattern-binding-names
                          (ensure-lambda-pattern-irrefutable
                           plan parameter)
                          seen parameter))
                   (when complex-p
                     (dolist (binding (pattern-plan-bindings plan))
                       (setf leading-specs
                             (nconc leading-specs
                                    (list (list binding index leading-count))))
                       (incf leading-count)))
                   (push (make-core-binder
                          :name binder-name
                          :type type-core
                          :multiplicity :default
                          :visibility :explicit
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter))
                         binders)
                   (setf cur
                         (kernel-context-extend
                          cur binder-name type-semantic
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter)))))))
    (setf binders (nreverse binders))
    (let* ((global-env (elaboration-state-global-env state))
           (body-context
             (extend-context-with-lambda-leading-lets cur leading-specs))
           (result-annotation (surface-lambda-result-annotation node))
           (body-surface (surface-lambda-body node)))
      (multiple-value-bind (body-core result-core)
          (if result-annotation
              (multiple-value-bind (result-type-core result-semantic)
                  (elaborate-surface-type state cur result-annotation)
                (let* ((raw-body
                         (elaborate-check
                          state body-context body-surface result-semantic))
                       (wrapped-body
                         (wrap-lambda-leading-lets
                          raw-body leading-specs outer-depth param-count)))
                  (values wrapped-body result-type-core)))
              (let* ((raw-body
                       (elaborate-infer
                        state body-context body-surface))
                     (wrapped-body
                       (wrap-lambda-leading-lets
                        raw-body leading-specs outer-depth param-count))
                     (body-type
                       (infer-core-term global-env cur wrapped-body)))
                (values wrapped-body
                        (readback-value
                         body-type (kernel-context-depth cur)))))
        (let* ((pi-term (make-core-pi-group
                         :binders binders
                         :result result-core
                         :total-p nil
                         :span (surface-span node)))
               (lambda-core (make-core-lam-group
                             :binders binders
                             :body body-core
                             :span (surface-span node))))
          (infer-core-term global-env context pi-term)
          (values
           lambda-core
           (eval-core pi-term
                      (kernel-env-for-depth outer-depth)
                      global-env)))))))

(defun elaborate-lambda-check (state context node expected-type)
  (let ((implicit-parameters (surface-lambda-implicit-parameters node))
        (implicit-constraints (surface-lambda-implicit-constraints node)))
    (cond
      ((or implicit-parameters implicit-constraints
           (pi-group-implicit-p expected-type))
       (unless (sem-pi-group-p expected-type)
         (elaborate-fail :type-mismatch
                         "lambda requires a PiGroup expected type"
                         node
                         :expected expected-type))
       (unless (pi-group-implicit-p expected-type)
         (elaborate-fail :binder-mismatch
                         "lambda has implicit parameters but expected type does not"
                         node
                         :expected expected-type))
       (multiple-value-bind (implicit-binders implicit-context result-type)
           (bind-expected-implicit-binders
            state context expected-type implicit-parameters node)
         (unless (surface-lambda-implicit-parameters node)
           (setf implicit-parameters nil))
         (let ((inner-node (copy-surface-lambda node)))
           (setf (surface-lambda-implicit-parameters inner-node) nil
                 (surface-lambda-implicit-constraints inner-node) nil)
           (let ((inner-core
                   (elaborate-explicit-lambda-check
                    state implicit-context inner-node result-type)))
             (make-core-lam-group
              :binders implicit-binders
              :body inner-core
              :span (surface-span node))))))
      (t
       (elaborate-explicit-lambda-check
        state context node expected-type)))))

(defun elaborate-explicit-lambda-check (state context node expected-type)
  (when (lambda-pattern-parameters-contain-constructor-p node)
    (return-from elaborate-explicit-lambda-check
      (multiple-value-bind (core type)
          (elaborate-branch-list-check
           state context (list node) (surface-span node) expected-type)
        (declare (ignore type))
        core)))
  (unless (sem-pi-group-p expected-type)
    (elaborate-fail :type-mismatch
                    "lambda requires a PiGroup expected type"
                    node
                    :expected expected-type))
  (let* ((global-env (elaboration-state-global-env state))
         (outer-depth (kernel-context-depth context))
         (expected-binders
           (core-pi-group-binders (sem-pi-group-term expected-type)))
         (parameters (surface-lambda-parameters node))
         (param-count (length parameters)))
    (declare (ignore global-env))
    (unless (= (length expected-binders) (length parameters))
      (elaborate-fail :arity-mismatch
                      (format nil "lambda has ~D parameter~:P, expected ~D"
                              (length parameters)
                              (length expected-binders))
                      node
                      :details (list :expected (length expected-binders)
                                     :actual (length parameters))))
    (let ((cur context)
          (prior-values nil)
          (binders nil)
          (leading-specs nil)
          (leading-count 0)
          (seen nil))
      (loop for parameter in parameters
            for expected-binder in expected-binders
            for index from 0
            do
               (let* ((current-depth (kernel-context-depth cur))
                      (domain (instantiate-pi-domain
                               expected-type prior-values))
                      (domain-core (readback-value domain current-depth))
                      (annotation
                        (surface-pattern-parameter-annotation parameter))
                      (annotation-core domain-core)
                      (annotation-erased nil))
                 (when annotation
                   (multiple-value-bind
                         (type-core type-semantic erased)
                       (elaborate-binder-annotation
                        state cur annotation parameter)
                     (ensure-elaborate-type-compatible
                      state type-semantic domain cur current-depth
                      (surface-span parameter) parameter
                      :code :binder-type-mismatch)
                     (setf annotation-core type-core
                           annotation-erased erased)))
                 (let* ((pattern
                          (surface-pattern-parameter-pattern parameter))
                        (plan
                          (elaborate-pattern state cur pattern domain))
                        (complex-p (lambda-pattern-complex-p pattern))
                        (binder-name
                          (lambda-parameter-binder-name pattern index))
                        (relevance
                          (if (or annotation-erased
                                  (sem-universe-p domain)
                                  (eq (core-binder-relevance expected-binder)
                                      :erased))
                              :erased
                              :runtime)))
                   (setf seen
                         (check-new-pattern-binding-names
                          (ensure-lambda-pattern-irrefutable
                           plan parameter)
                          seen parameter))
                   (when complex-p
                     (dolist (binding (pattern-plan-bindings plan))
                       (setf leading-specs
                             (nconc leading-specs
                                    (list (list binding index leading-count))))
                       (incf leading-count)))
                   (push (make-core-binder
                          :name binder-name
                          :type annotation-core
                          :multiplicity
                          (core-binder-multiplicity expected-binder)
                          :visibility
                          (core-binder-visibility expected-binder)
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter))
                         binders)
                   (setf cur
                         (kernel-context-extend
                          cur binder-name domain
                          :multiplicity
                          (core-binder-multiplicity expected-binder)
                          :visibility
                          (core-binder-visibility expected-binder)
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter)))
                   (setf prior-values
                         (append prior-values
                                 (list (make-sem-neutral-var
                                        current-depth)))))))
      (let* ((result-type
               (instantiate-pi-result expected-type prior-values))
             (body-context
               (extend-context-with-lambda-leading-lets cur leading-specs))
             (raw-body
               (elaborate-check
                state body-context (surface-lambda-body node) result-type))
             (wrapped-body
               (wrap-lambda-leading-lets
                raw-body leading-specs outer-depth param-count)))
        (make-core-lam-group
         :binders (nreverse binders)
         :body wrapped-body
         :span (surface-span node))))))

(defun call-with-elaboration-state-snapshot (state thunk)
  (let ((meta-counter (elaboration-state-meta-counter state))
        (metavariables (elaboration-state-metavariables state))
        (constraints (elaboration-state-constraints state))
        (constraint-counter (elaboration-state-constraint-counter state))
        (meta-level-counter (elaboration-state-meta-level-counter state))
        (pattern-counter (elaboration-state-pattern-counter state))
        (choice-counter (elaboration-state-choice-counter state)))
    (handler-case
        (values (funcall thunk) t)
      (castam-elaboration-error (condition)
        (declare (ignore condition))
        (setf (elaboration-state-meta-counter state) meta-counter
              (elaboration-state-metavariables state) metavariables
              (elaboration-state-constraints state) constraints
              (elaboration-state-constraint-counter state) constraint-counter
              (elaboration-state-meta-level-counter state) meta-level-counter
              (elaboration-state-pattern-counter state) pattern-counter
              (elaboration-state-choice-counter state) choice-counter)
        (values nil nil))
      (core-type-error (condition)
        (declare (ignore condition))
        (setf (elaboration-state-meta-counter state) meta-counter
              (elaboration-state-metavariables state) metavariables
              (elaboration-state-constraints state) constraints
              (elaboration-state-constraint-counter state) constraint-counter
              (elaboration-state-meta-level-counter state) meta-level-counter
              (elaboration-state-pattern-counter state) pattern-counter
              (elaboration-state-choice-counter state) choice-counter)
        (values nil nil))
      (core-eval-error (condition)
        (declare (ignore condition))
        (setf (elaboration-state-meta-counter state) meta-counter
              (elaboration-state-metavariables state) metavariables
              (elaboration-state-constraints state) constraints
              (elaboration-state-constraint-counter state) constraint-counter
              (elaboration-state-meta-level-counter state) meta-level-counter
              (elaboration-state-pattern-counter state) pattern-counter
              (elaboration-state-choice-counter state) choice-counter)
        (values nil nil)))))

(defun elaborate-as-core (state context node target-core target-type)
  (multiple-value-bind (core ok)
      (call-with-elaboration-state-snapshot
       state
       (lambda ()
         (elaborate-check
          state context (surface-as-expression node) target-type)))
    (if ok
        core
        (multiple-value-bind (source-core source-type)
            (elaborate-infer state context (surface-as-expression node))
          (unless (or (sem-newtype-type-p source-type)
                      (sem-newtype-type-p target-type))
            (elaborate-fail
             :type-mismatch
             "as can only convert between types with the same newtype representation"
             node
             :expected target-type
             :actual source-type))
          (multiple-value-bind (same reason)
              (semantic-same-representation-p source-type target-type)
            (unless same
              (elaborate-fail
               :type-mismatch
               "as conversion changes the concrete representation"
               node
               :expected target-type
               :actual source-type
               :details (list :reason reason))))
          (make-core-coerce
           :term source-core
           :type target-core
           :span (surface-span node))))))

(defun elaborate-as-infer (state context node)
  (multiple-value-bind (type-core type-semantic)
      (elaborate-surface-type state context (surface-as-type node))
    (let ((core (elaborate-as-core
                 state context node type-core type-semantic)))
      (values core type-semantic))))

(defun elaborate-as-check (state context node expected-type)
  (multiple-value-bind (type-core type-semantic)
      (elaborate-surface-type state context (surface-as-type node))
    (let ((core (elaborate-as-core
                 state context node type-core type-semantic)))
      (ensure-elaborate-type-compatible
       state type-semantic expected-type context
       (kernel-context-depth context)
       (surface-span node) node)
      core)))

(defun elaborate-let-constructor-infer (state context node)
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (value-surface (surface-let-value node))
         (else-surface (surface-let-else-branch node))
         (body-surface (surface-let-body node))
         (span (surface-span node)))
    (multiple-value-bind (rhs-core rhs-type)
        (elaborate-infer state context value-surface)
      (unless (or else-surface
                  (pattern-exhaustive-p state context pattern rhs-type))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node
         :details (list :pattern pattern)))
      (multiple-value-bind (fallback-core fallback-type)
          (if else-surface
              (elaborate-infer state context else-surface)
              (values nil nil))
        (let* ((subject-context
                 (kernel-context-extend
                  context
                  *pattern-subject-temp-name*
                  rhs-type
                  :relevance (if (sem-universe-p rhs-type)
                                 :erased
                                 :runtime)
                  :span span))
               (subject-core (make-core-var :index 0 :span span))
               (subject-value (make-sem-neutral-var base-depth))
               (success-fn
                 (lambda (leaf-context bindings)
                   (let* ((body-context
                            (extend-match-context leaf-context bindings))
                          (raw-body
                            (elaborate-infer state
                                             body-context
                                             body-surface))
                          (wrapped-body
                            (wrap-match-bindings
                             raw-body bindings
                             (kernel-context-depth leaf-context)))
                          (body-type
                            (infer-core-term
                             (elaboration-state-global-env state)
                             leaf-context
                             wrapped-body)))
                     (values wrapped-body body-type)))))
          (multiple-value-bind (match-core match-type)
              (compile-pattern-items
               state subject-context
               (list (list pattern subject-core rhs-type subject-value))
               nil
               fallback-core fallback-type base-depth
               nil nil success-fn)
            (make-pattern-subject-let
             rhs-core rhs-type match-core base-depth span)
            (values
             (make-pattern-subject-let
              rhs-core rhs-type match-core base-depth span)
             match-type)))))))

(defun elaborate-let-constructor-check (state context node expected-type)
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (value-surface (surface-let-value node))
         (else-surface (surface-let-else-branch node))
         (body-surface (surface-let-body node))
         (span (surface-span node)))
    (multiple-value-bind (rhs-core rhs-type)
        (elaborate-infer state context value-surface)
      (unless (or else-surface
                  (pattern-exhaustive-p state context pattern rhs-type))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node
         :details (list :pattern pattern)))
      (let ((fallback-core
              (when else-surface
                (elaborate-check state context else-surface expected-type)))
            (result-type-term
              (readback-value expected-type base-depth)))
        (let* ((subject-context
                 (kernel-context-extend
                  context
                  *pattern-subject-temp-name*
                  rhs-type
                  :relevance (if (sem-universe-p rhs-type)
                                 :erased
                                 :runtime)
                  :span span))
               (subject-core (make-core-var :index 0 :span span))
               (subject-value (make-sem-neutral-var base-depth))
               (success-fn
                 (lambda (leaf-context bindings)
                   (let* ((body-context
                            (extend-match-context leaf-context bindings))
                          (raw-body
                            (elaborate-check state
                                             body-context
                                             body-surface
                                             expected-type))
                          (wrapped-body
                            (wrap-match-bindings
                             raw-body bindings
                             (kernel-context-depth leaf-context))))
                     (values wrapped-body expected-type)))))
          (multiple-value-bind (match-core match-type)
              (compile-pattern-items
               state subject-context
               (list (list pattern subject-core rhs-type subject-value))
               nil
               fallback-core
               (when fallback-core expected-type)
               base-depth
               expected-type
               result-type-term
               success-fn)
            (declare (ignore match-type))
            (make-pattern-subject-let
             rhs-core rhs-type match-core base-depth span)))))))

(defun elaborate-let-infer-node (state context node)
  (when (pattern-contains-constructor-p (surface-let-pattern node))
    (return-from elaborate-let-infer-node
      (elaborate-let-constructor-infer state context node)))
  (let* ((global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (body-surface (surface-let-body node)))
    (multiple-value-bind (core-value value-type)
        (elaborate-infer state context (surface-let-value node))
      (let* ((plan (elaborate-pattern state context pattern value-type)))
        (check-pattern-exhaustiveness plan else-surface node)
        (let* ((body-context
                 (extend-context-with-subject-and-pattern
                  context value-type plan (surface-span node)))
               (body-core
                 (elaborate-infer state body-context body-surface))
               (wrapped
                 (wrap-let-pattern-bindings body-core plan base-depth))
               (full-core
                 (make-pattern-subject-let
                  core-value value-type wrapped base-depth
                  (surface-span node)))
               (result-type
                 (infer-core-term global-env context full-core)))
          (when else-surface
            (multiple-value-bind (else-core else-type)
                (elaborate-infer state context else-surface)
              (declare (ignore else-core))
              (ensure-elaborate-type-compatible
               state result-type else-type context
               (kernel-context-depth context)
               (surface-span else-surface) else-surface
               :code :branch-type-mismatch)))
          (values full-core result-type))))))

(defun elaborate-let-check-node (state context node expected-type)
  (when (pattern-contains-constructor-p (surface-let-pattern node))
    (return-from elaborate-let-check-node
      (elaborate-let-constructor-check
       state context node expected-type)))
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (body-surface (surface-let-body node)))
    (multiple-value-bind (core-value value-type)
        (elaborate-infer state context (surface-let-value node))
      (let* ((plan (elaborate-pattern state context pattern value-type)))
        (check-pattern-exhaustiveness plan else-surface node)
        (let* ((body-context
                 (extend-context-with-subject-and-pattern
                  context value-type plan (surface-span node)))
               (body-core
                 (elaborate-check state body-context body-surface expected-type))
               (wrapped
                 (wrap-let-pattern-bindings body-core plan base-depth))
               (full-core
                 (make-pattern-subject-let
                  core-value value-type wrapped base-depth
                  (surface-span node))))
          (when else-surface
            (elaborate-check state context else-surface expected-type))
          full-core)))))

(defun branch-lambda-implicit-check (branch)
  (elaborate-check-implicit
   branch
   (surface-lambda-implicit-parameters branch)
   (surface-lambda-implicit-constraints branch)))

(defun strip-branch-implicit-parameters (branch)
  (let ((copy (copy-surface-lambda branch)))
    (setf (surface-lambda-implicit-parameters copy) nil
          (surface-lambda-implicit-constraints copy) nil)
    copy))

(defun normalized-branch-parameters (branch expected-count)
  (let ((parameters (surface-lambda-parameters branch)))
    (if (and (> expected-count 1)
             (= 1 (length parameters))
             (surface-wildcard-pattern-p
              (surface-pattern-parameter-pattern (first parameters))))
        (let* ((parameter (first parameters))
               (span (surface-pattern-parameter-span parameter)))
          (loop repeat expected-count
                collect (make-surface-pattern-parameter
                         :pattern (make-surface-wildcard-pattern :span span)
                         :annotation (surface-pattern-parameter-annotation parameter)
                         :span span)))
        parameters)))

(defun elaborate-branch-list-check (state context branches span expected-type)
  (when (pi-group-implicit-p expected-type)
    (let* ((first-implicit
             (surface-lambda-implicit-parameters (first branches)))
           (first-constraints
             (surface-lambda-implicit-constraints (first branches))))
      (dolist (branch branches)
        (unless (= (length (surface-lambda-implicit-parameters branch))
                   (length first-implicit))
          (elaborate-fail
           :binder-mismatch
           "all branches must bind the same implicit parameters"
           branch))
        (unless (null (surface-lambda-implicit-constraints branch))
          (unless (null first-constraints)
            (elaborate-fail :unsupported-constraint
                            "implicit constraints are not supported yet"
                            branch))))
      (multiple-value-bind (implicit-binders implicit-context result-type)
          (bind-expected-implicit-binders
           state context expected-type first-implicit (first branches))
        (let ((clean-branches
                (mapcar #'strip-branch-implicit-parameters branches)))
          (multiple-value-bind (inner-core inner-type)
              (elaborate-branch-list-check
               state implicit-context clean-branches span result-type)
            (declare (ignore inner-type))
            (return-from elaborate-branch-list-check
              (values
               (make-core-lam-group
                :binders implicit-binders
                :body inner-core
                :span span)
               expected-type)))))))
  (unless (sem-pi-group-p expected-type)
    (elaborate-fail :type-mismatch
                    "branch lambda requires a PiGroup expected type"
                    nil
                    :span span
                    :expected expected-type))
  (unless branches
    (elaborate-fail :unsupported-pattern
                    "branch list must contain at least one branch"
                    nil
                    :span span))
  (let* ((expected-binders
           (core-pi-group-binders (sem-pi-group-term expected-type)))
         (param-count (length expected-binders)))
    (dolist (branch branches)
      (branch-lambda-implicit-check branch)
      (let ((parameters (normalized-branch-parameters branch param-count)))
        (unless (= (length parameters) param-count)
          (elaborate-fail
           :arity-mismatch
           (format nil "branch lambda has ~D parameter~:P, expected ~D"
                   (length parameters)
                   param-count)
           branch
           :details (list :expected param-count
                          :actual (length parameters))))))
    (let* ((cur context)
           (prior-values nil)
           (binders nil)
           (param-domains nil))
      (loop for expected-binder in expected-binders
            for index from 0
            do (let* ((current-depth (kernel-context-depth cur))
                      (domain (instantiate-pi-domain
                               expected-type prior-values))
                      (domain-core (readback-value domain current-depth))
                      (relevance
                        (if (or (sem-universe-p domain)
                                (eq (core-binder-relevance expected-binder)
                                    :erased))
                            :erased
                            :runtime))
                      (binder-name (format nil "$branch-arg~D" index)))
                 (push domain param-domains)
                 (push (make-core-binder
                        :name binder-name
                        :type domain-core
                        :multiplicity
                        (core-binder-multiplicity expected-binder)
                        :visibility
                        (core-binder-visibility expected-binder)
                        :relevance relevance
                        :span (core-binder-span expected-binder))
                       binders)
                 (setf cur
                       (kernel-context-extend
                        cur binder-name domain
                        :multiplicity
                        (core-binder-multiplicity expected-binder)
                        :visibility
                        (core-binder-visibility expected-binder)
                        :relevance relevance
                        :span (core-binder-span expected-binder)))
                 (setf prior-values
                       (append prior-values
                               (list (make-sem-neutral-var current-depth))))))
      (let* ((binders (nreverse binders))
             (param-domains (nreverse param-domains))
             (param-depth (kernel-context-depth cur))
             (result-type (instantiate-pi-result expected-type prior-values))
             (result-type-term (readback-value result-type param-depth))
             (param-items
               (loop for index from 0 below param-count
                     collect (list nil
                                   (make-core-var
                                    :index (- param-count 1 index)
                                    :span span)
                                   (nth index param-domains)
                                   (nth index prior-values))))
             (fallback-core nil)
             (fallback-type nil))
        (dolist (branch (reverse branches))
          (let* ((parameters (normalized-branch-parameters branch param-count))
                 (patterns
                   (mapcar (lambda (parameter)
                             (surface-pattern-parameter-pattern parameter))
                           parameters))
                 (items
                   (loop for pattern in patterns
                         for template in param-items
                         collect (list pattern
                                       (second template)
                                       (third template)
                                       (fourth template))))
                 (success-fn
                   (lambda (leaf-context bindings)
                     (let* ((body-context
                              (extend-match-context leaf-context bindings))
                            (raw-body
                              (elaborate-check state
                                               body-context
                                               (surface-lambda-body branch)
                                               result-type))
                            (wrapped-body
                              (wrap-match-bindings
                               raw-body bindings
                               (kernel-context-depth leaf-context))))
                       (values wrapped-body result-type)))))
            (multiple-value-bind (branch-core branch-type)
                (compile-pattern-items
                 state cur items nil
                 fallback-core fallback-type param-depth
                 result-type result-type-term
                 success-fn)
              (declare (ignore branch-type))
              (setf fallback-core branch-core
                    fallback-type result-type))))
        (let ((lambda-core
                (make-core-lam-group
                 :binders binders
                 :body fallback-core
                 :span span)))
          (values lambda-core expected-type))))))

(defun elaborate-branch-list-infer (state context branches span)
  (when (or (some (lambda (branch)
                    (surface-lambda-implicit-parameters branch))
                  branches)
            (some (lambda (branch)
                    (surface-lambda-implicit-constraints branch))
                  branches))
    (let* ((first (first branches))
           (implicit-parameters
             (surface-lambda-implicit-parameters first))
           (implicit-constraints
             (surface-lambda-implicit-constraints first))
           (outer-depth (kernel-context-depth context))
           (global-env (elaboration-state-global-env state)))
      (dolist (branch branches)
        (unless (= (length (surface-lambda-implicit-parameters branch))
                   (length implicit-parameters))
          (elaborate-fail
           :binder-mismatch
           "all branches must bind the same implicit parameters"
           branch)))
      (multiple-value-bind (implicit-binders implicit-context)
          (elaborate-surface-implicit-binders
           state context implicit-parameters implicit-constraints first)
        (let ((clean-branches
                (mapcar #'strip-branch-implicit-parameters branches)))
          (multiple-value-bind (inner-core inner-type)
              (elaborate-branch-list-infer
               state implicit-context clean-branches span)
            (let* ((inner-type-core
                     (readback-value inner-type
                                     (kernel-context-depth implicit-context)))
                   (pi-term
                     (make-core-pi-group
                      :binders implicit-binders
                      :result inner-type-core
                      :total-p nil
                      :span span))
                   (pi-semantic
                     (eval-core pi-term
                                (kernel-env-for-depth outer-depth)
                                global-env)))
              (return-from elaborate-branch-list-infer
                (values
                 (make-core-lam-group
                  :binders implicit-binders
                  :body inner-core
                  :span span)
                 pi-semantic))))))))
  (unless branches
    (elaborate-fail :unsupported-pattern
                    "branch list must contain at least one branch"
                    nil
                    :span span))
  (let* ((first-branch (first branches))
         (parameters (surface-lambda-parameters first-branch))
         (result-annotation
           (surface-lambda-result-annotation first-branch)))
    (dolist (branch branches)
      (branch-lambda-implicit-check branch))
    (unless result-annotation
      (elaborate-fail
       :cannot-infer-lambda
       "branch match without expected type requires a result annotation"
       first-branch))
    (let* ((cur context)
           (binders nil)
           (seen nil))
      (dolist (parameter parameters)
        (let ((annotation
                (surface-pattern-parameter-annotation parameter))
              (pattern (surface-pattern-parameter-pattern parameter)))
          (unless annotation
            (elaborate-fail
             :cannot-infer-lambda
             "unannotated branch parameter requires an expected function type"
             parameter))
          (unless (surface-variable-pattern-p pattern)
            (elaborate-fail
             :cannot-infer-lambda
             "pattern branch parameter requires an expected function type"
             parameter))
          (let ((name (surface-variable-pattern-name pattern)))
            (when (member name seen :test #'string=)
              (elaborate-fail :duplicate-binding
                              (format nil "duplicate parameter ~S" name)
                              parameter))
            (push name seen)
            (multiple-value-bind (type-core type-semantic erased)
                (elaborate-binder-annotation
                 state cur annotation parameter)
              (let ((relevance (if erased :erased :runtime)))
                (push (make-core-binder
                       :name name
                       :type type-core
                       :multiplicity :default
                       :visibility :explicit
                       :relevance relevance
                       :span (surface-pattern-parameter-span parameter))
                      binders)
                (setf cur
                      (kernel-context-extend
                       cur name type-semantic
                       :relevance relevance
                       :span (surface-pattern-parameter-span parameter))))))))
      (multiple-value-bind (result-core result-semantic)
          (elaborate-surface-type state cur result-annotation)
        (declare (ignore result-semantic))
        (let* ((pi-term
                 (make-core-pi-group
                  :binders (nreverse binders)
                  :result result-core
                  :total-p nil
                  :span span))
               (pi-semantic
                 (eval-core pi-term
                            (kernel-env-for-depth
                             (kernel-context-depth context))
                            (elaboration-state-global-env state))))
          (multiple-value-bind (lambda-core lambda-type)
              (elaborate-branch-list-check
               state context branches span pi-semantic)
            (declare (ignore lambda-type))
            (values lambda-core pi-semantic)))))))

(defun elaborate-mutual-infer (state context node)
  (let ((signature-items nil)
        (bindings nil)
        (signature-names nil)
        (binding-names nil))
    (dolist (item (surface-mutual-items node))
      (cond
        ((surface-signature-p item)
         (let ((name (surface-signature-name item)))
           (when (member name signature-names :test #'string=)
             (elaborate-fail :duplicate-definition
                             (format nil "duplicate mutual signature ~S" name)
                             item))
           (push name signature-names)
           (push (cons name item) signature-items)))
        ((surface-binding-p item)
         (let ((name (surface-binding-name item)))
           (when (member name binding-names :test #'string=)
             (elaborate-fail :duplicate-definition
                             (format nil "duplicate mutual definition ~S" name)
                             item))
           (push name binding-names)
           (push item bindings)))
        (t
         (elaborate-fail :unsupported-syntax
                         "mutual block only allows signatures and definitions"
                         item))))
    (setf bindings (nreverse bindings))
    (dolist (name signature-names)
      (unless (member name binding-names :test #'string=)
        (elaborate-fail :missing-definition
                        (format nil "signature ~S has no mutual definition" name)
                        node)))
    (let* ((entries
             (loop for binding in bindings
                   collect
                   (let* ((name (surface-binding-name binding))
                          (signature-item
                            (cdr (assoc name signature-items :test #'string=)))
                          (annotation-node
                            (cond
                              (signature-item
                               (when (surface-binding-annotation binding)
                                 (elaborate-fail
                                  :duplicate-definition
                                  (format nil
                                          "mutual member ~S already has a signature"
                                          name)
                                  binding))
                               (surface-signature-annotation signature-item))
                              ((surface-binding-annotation binding)
                               (surface-binding-annotation binding))
                              (t
                               (elaborate-fail
                                :missing-annotation
                                (format nil
                                        "mutual member ~S requires a type signature"
                                        name)
                                binding)))))
                     (multiple-value-bind (type-core type-semantic)
                         (elaborate-surface-type state context annotation-node)
                       (list name type-core type-semantic binding))))))
      (let* ((global-env (elaboration-state-global-env state))
             (group-context context))
        (dolist (entry entries)
          (let ((name (first entry))
                (type-semantic (third entry))
                (binding (fourth entry)))
            (setf group-context
                  (kernel-context-extend
                   group-context name type-semantic
                   :relevance (if (sem-universe-p type-semantic)
                                  :erased
                                  :runtime)
                   :span (surface-binding-span binding)))))
        (let ((core-entries nil))
          (dolist (entry entries)
            (let* ((name (first entry))
                   (type-core (second entry))
                   (type-semantic (third entry))
                   (binding (fourth entry))
                   (body-core
                     (elaborate-check state
                                      group-context
                                      (surface-binding-value binding)
                                      type-semantic)))
              (push (make-core-rec-entry
                     :name name
                     :type type-core
                     :body body-core
                     :span (surface-binding-span binding))
                    core-entries)))
          (let* ((group-core
                   (make-core-rec-group
                    :entries (nreverse core-entries)
                    :span (surface-span node)))
                 (group-type
                   (infer-core-term global-env context group-core)))
            (values group-core group-type)))))))

(defun elaborate-infer (state context surface)
  (let ((context (ensure-kernel-context context))
        (global-env (elaboration-state-global-env state)))
    (cond
      ((surface-variable-p surface)
       (elaborate-variable-infer state context surface))
      ((surface-literal-p surface)
       (elaborate-literal-infer state context surface))
      ((surface-application-p surface)
       (elaborate-application-infer state context surface))
      ((surface-projection-p surface)
       (elaborate-projection-infer state context surface))
      ((surface-prefix-p surface)
       (elaborate-prefix-infer state context surface))
      ((surface-infix-p surface)
       (elaborate-infix-infer state context surface))
      ((surface-if-p surface)
       (elaborate-if-infer state context surface))
      ((surface-lambda-p surface)
       (elaborate-lambda-infer state context surface))
      ((surface-combination-p surface)
       (elaborate-record-value-infer state context surface))
      ((surface-combination-type-p surface)
       (let ((core (elaborate-combination-type-core
                    state context surface)))
         (values core (infer-core-term global-env context core))))
      ((surface-function-type-p surface)
       (let ((core (elaborate-function-type-core
                    state context surface)))
         (values core (infer-core-term global-env context core))))
      ((surface-as-p surface)
       (elaborate-as-infer state context surface))
      ((surface-let-p surface)
       (elaborate-let-infer-node state context surface))
      ((surface-implicit-application-p surface)
       (elaborate-implicit-application-infer state context surface))
      ((surface-choice-p surface)
       (let ((core (elaborate-choice-type
                    state context surface *current-choice-nominal-id*)))
         (values core (infer-core-term global-env context core))))
      ((surface-newtype-p surface)
       (if (surface-newtype-choice-p surface)
           (let* ((nominal-id
                    (or *current-choice-nominal-id*
                        *current-definition-id*
                        (fresh-choice-id state)))
                  (inner (surface-newtype-type surface)))
             (labels ((unwrap-choice (node)
                        (if (surface-newtype-p node)
                            (unwrap-choice (surface-newtype-type node))
                            node)))
               (let* ((choice-surface (unwrap-choice inner))
                      (core (elaborate-choice-type
                             state context choice-surface nominal-id)))
                 (values core
                         (infer-core-term global-env context core)))))
           (multiple-value-bind (underlying-core underlying-semantic)
               (elaborate-surface-type state context (surface-newtype-type surface))
             (declare (ignore underlying-semantic))
             (let* ((nominal-id
                      (or *current-choice-nominal-id*
                          *current-definition-id*
                          (fresh-choice-id state)))
                    (core (make-core-newtype
                           :nominal-id nominal-id
                           :underlying underlying-core
                           :span (surface-span surface))))
               (values core
                       (infer-core-term global-env context core))))))
      ((surface-interface-p surface)
       (elaborate-fail :unsupported-interface
                       "interface must be bound at top level" surface))
      ((surface-impl-p surface)
       (elaborate-fail :unsupported-impl
                       "impl expressions are not supported in stage 2" surface))
      ((surface-mutual-p surface)
       (elaborate-mutual-infer state context surface))
      ((surface-section-p surface)
       (elaborate-fail :unsupported-section
                       "sections are not supported in stage 2" surface))
      ((surface-sequence-p surface)
       (elaborate-sequence-infer state context surface))
      ((surface-import-p surface)
       (elaborate-fail :unsupported-module
                       "imports are not supported in stage 2" surface))
      ((surface-import-impl-p surface)
       (elaborate-fail :unsupported-module
                       "importImpl is not supported in stage 2" surface))
      ((surface-export-p surface)
       (elaborate-fail :unsupported-module
                       "exports are not supported in stage 2" surface))
      ((surface-export-impl-p surface)
       (elaborate-fail :unsupported-module
                       "exportImpl is not supported in stage 2" surface))
      ((surface-export-instance-p surface)
       (elaborate-fail :unsupported-module
                       "exported instances are not supported in stage 2"
                       surface))
      ((surface-total-p surface)
       (elaborate-fail :unsupported-total
                       "explicit total annotations are not supported in stage 2"
                       surface))
      ((surface-multiplicity-p surface)
       (elaborate-fail :unsupported-multiplicity
                       "multiplicity annotations are not supported here in stage 2"
                       surface))
      ((surface-where-p surface)
       (elaborate-fail :unsupported-where
                       "where expressions are not supported in stage 2" surface))
      ((surface-hole-p surface)
       (elaborate-fail :unsupported-hole
                       "holes are not supported in stage 2" surface))
      ((surface-impossible-p surface)
       (elaborate-fail :unsupported-impossible
                       "impossible is not supported in stage 2" surface))
      ((surface-branches-p surface)
       (elaborate-branch-list-infer
        state context
        (surface-branches-branches surface)
        (surface-span surface)))
      ((surface-pattern-binding-p surface)
       (elaborate-fail :unsupported-pattern
                       "pattern bindings are not supported in expression position"
                       surface))
      ((surface-namespace-p surface)
       (elaborate-fail :unsupported-namespace
                       "type namespaces are not supported in stage 2" surface))
      ((surface-instance-binding-p surface)
       (elaborate-fail :unsupported-instance
                       "interface instances are not supported in stage 2"
                       surface))
      ((surface-signature-p surface)
       (elaborate-fail :unsupported-syntax
                       "signature cannot appear in expression position"
                       surface))
      (t
       (elaborate-fail :unsupported-syntax
                       "unsupported surface expression in stage 2"
                       surface)))))

(defun elaborate-default-check (state context surface expected-type)
  (multiple-value-bind (core actual)
      (elaborate-infer state context surface)
    (ensure-elaborate-type-compatible
     state actual expected-type context
     (kernel-context-depth context)
     (surface-span surface) surface)
    core))

(defun elaborate-check (state context surface expected-type)
  (let ((context (ensure-kernel-context context)))
    (cond
      ((surface-lambda-p surface)
       (elaborate-lambda-check state context surface expected-type))
      ((surface-if-p surface)
       (elaborate-if-check state context surface expected-type))
      ((surface-as-p surface)
       (elaborate-as-check state context surface expected-type))
      ((surface-combination-p surface)
       (if (sem-record-type-p expected-type)
           (elaborate-record-value-check
            state context surface expected-type)
           (elaborate-default-check
            state context surface expected-type)))
      ((surface-let-p surface)
       (elaborate-let-check-node state context surface expected-type))
      ((and (surface-literal-p surface)
            (eq (surface-literal-kind surface) :integer))
       (elaborate-integer-literal-check
        state context surface expected-type))
      ((surface-sequence-p surface)
       (elaborate-sequence-check state context surface expected-type))
      ((surface-branches-p surface)
       (elaborate-branch-list-check
        state context (surface-branches-branches surface)
        (surface-span surface) expected-type))
      ((or (surface-variable-p surface)
           (surface-application-p surface))
       (multiple-value-bind (core matched)
           (elaborate-constructor-check
            state context surface expected-type)
         (if matched
             core
             (elaborate-default-check
              state context surface expected-type))))
      (t
       (elaborate-default-check state context surface expected-type)))))

(defun elaborate-toplevel-constructor-pattern-binding
    (state item pending)
  (let* ((pattern (surface-pattern-binding-pattern item))
         (value-surface (surface-pattern-binding-value item)))
    (multiple-value-bind (rhs-core rhs-type)
        (elaborate-infer state (empty-kernel-context) value-surface)
      (unless (pattern-exhaustive-p state (empty-kernel-context)
                                    pattern rhs-type)
        (elaborate-fail
         :non-exhaustive-pattern
         "top-level constructor pattern binding must be exhaustive"
         item
         :details (list :pattern pattern)))
      (let ((names (surface-pattern-bound-names pattern))
            (seen nil))
        (dolist (name names)
          (when (member name seen :test #'string=)
            (elaborate-fail :duplicate-binding
                            (format nil "duplicate pattern binding ~S" name)
                            item
                            :details (list :name name)))
          (push name seen)
          (when (or (reserved-surface-name-p name)
                    (lookup-surface-global
                     (elaboration-state-names state) name)
                    (assoc name pending :test #'string=))
            (elaborate-fail
             :duplicate-definition
             (format nil "duplicate or reserved top-level name ~S" name)
             item)))
        (let* ((global-env (elaboration-state-global-env state))
               (counter (incf (elaboration-state-pattern-counter state)))
               (hidden-id
                 (format nil "~A:$pattern~D"
                         (elaboration-state-module-name state)
                         counter))
               (hidden-definition
                 (make-core-definition
                  :id hidden-id
                  :kind (if (surface-lambda-p value-surface)
                            :function
                            :alias)
                  :signature (readback-value rhs-type 0)
                  :body rhs-core
                  :total-p t
                  :pure-p t
                  :span (surface-span item)))
               (new-global-env global-env)
               (new-definitions (elaboration-state-definitions state))
               (new-names (elaboration-state-names state)))
          (let ((checked-hidden
                  (finalize-core-definition
                   state hidden-definition global-env)))
            (setf hidden-definition checked-hidden)
            (setf new-global-env
                  (register-core-definition global-env hidden-definition)
                  new-definitions
                  (cons hidden-definition new-definitions)))
          (dolist (name names)
            (let* ((subject-core (make-core-global
                                  :id hidden-id
                                  :span (surface-span item)))
                   (success-fn
                     (lambda (leaf-context bindings)
                       (declare (ignore leaf-context))
                       (let ((binding
                               (find name bindings
                                     :key #'pattern-binding-name
                                     :test #'string=)))
                         (unless binding
                           (elaborate-fail :internal-error
                                           "pattern binding was not produced"
                                           item))
                         (values (pattern-binding-core binding)
                                 (pattern-binding-type binding)))))
                   (body-core
                     (multiple-value-bind (core type)
                         (compile-pattern-items
                          state (empty-kernel-context)
                          (list (list pattern subject-core rhs-type
                                      (make-sem-neutral-var 0)))
                          nil nil nil 0 nil nil success-fn)
                       (declare (ignore type))
                       core))
                   (inferred-type
                     (infer-core-term new-global-env
                                      (empty-kernel-context)
                                      body-core))
                   (id (format nil "~A:~A"
                               (elaboration-state-module-name state)
                               name))
                   (span (surface-span item))
                   (definition
                     (make-core-definition
                      :id id
                      :kind :alias
                      :signature (readback-value inferred-type 0)
                      :body body-core
                      :total-p t
                      :pure-p t
                      :span span)))
              (let ((checked-definition
                      (finalize-core-definition
                       state definition new-global-env)))
                (setf new-global-env
                      (register-core-definition
                       new-global-env checked-definition)
                      new-definitions
                      (cons checked-definition new-definitions)
                      new-names (cons (cons name id) new-names)))))
          (setf (elaboration-state-global-env state) new-global-env
                (elaboration-state-definitions state) new-definitions
                (elaboration-state-names state) new-names)
          (values pending nil))))))

(defun elaborate-toplevel-pattern-binding (state item pending)
  (when (pattern-contains-constructor-p
         (surface-pattern-binding-pattern item))
    (return-from elaborate-toplevel-pattern-binding
      (elaborate-toplevel-constructor-pattern-binding
       state item pending)))
  (let* ((pattern (surface-pattern-binding-pattern item))
         (value-surface (surface-pattern-binding-value item)))
    (multiple-value-bind (rhs-core rhs-type)
        (elaborate-infer state (empty-kernel-context) value-surface)
      (let ((plan
              (elaborate-pattern state (empty-kernel-context)
                                 pattern rhs-type)))
        (when (pattern-plan-refutable-p plan)
          (elaborate-fail
           :non-exhaustive-pattern
           "top-level pattern binding must be irrefutable"
           item))
        (dolist (binding (pattern-plan-bindings plan))
          (let ((name (pattern-binding-name binding)))
            (when (or (reserved-surface-name-p name)
                      (lookup-surface-global
                       (elaboration-state-names state) name)
                      (assoc name pending :test #'string=))
              (elaborate-fail
               :duplicate-definition
               (format nil "duplicate or reserved top-level name ~S" name)
               item))))
        (let* ((global-env (elaboration-state-global-env state))
               (counter (incf (elaboration-state-pattern-counter state)))
               (hidden-id
                 (format nil "~A:$pattern~D"
                         (elaboration-state-module-name state)
                         counter))
               (hidden-definition
                 (make-core-definition
                  :id hidden-id
                  :kind (if (surface-lambda-p value-surface)
                            :function
                            :alias)
                  :signature (readback-value rhs-type 0)
                  :body rhs-core
                  :total-p t
                  :pure-p t
                  :span (surface-span item)))
               (new-global-env global-env)
               (new-definitions (elaboration-state-definitions state))
               (new-names (elaboration-state-names state)))
          (let ((checked-hidden
                  (finalize-core-definition
                   state hidden-definition global-env)))
            (setf hidden-definition checked-hidden)
            (setf new-global-env
                  (register-core-definition global-env hidden-definition)
                  new-definitions
                  (cons hidden-definition new-definitions)))
          (dolist (binding (pattern-plan-bindings plan))
            (let* ((name (pattern-binding-name binding))
                   (id (format nil "~A:~A"
                               (elaboration-state-module-name state)
                               name))
                   (span (or (pattern-binding-span binding)
                             (surface-span item)))
                   (body-core
                     (pattern-binding-core-with-subject-global
                      binding hidden-id span))
                   (inferred-type
                     (infer-core-term new-global-env
                                      (empty-kernel-context)
                                      body-core))
                   (definition
                     (make-core-definition
                      :id id
                      :kind :alias
                      :signature (readback-value inferred-type 0)
                      :body body-core
                      :total-p t
                      :pure-p t
                      :span span)))
              (let ((checked-definition
                      (finalize-core-definition
                       state definition new-global-env)))
                (setf new-global-env
                      (register-core-definition
                       new-global-env checked-definition)
                      new-definitions
                      (cons checked-definition new-definitions)
                      new-names (cons (cons name id) new-names)))))
          (setf (elaboration-state-global-env state) new-global-env
                (elaboration-state-definitions state) new-definitions
                (elaboration-state-names state) new-names)
          (values pending nil))))))

(defun elaborate-toplevel-item (state item pending)
  (cond
    ((surface-signature-p item)
     (let ((name (surface-signature-name item)))
       (when (or (reserved-surface-name-p name)
                 (lookup-surface-global
                  (elaboration-state-names state) name)
                 (assoc name pending :test #'string=))
         (elaborate-fail :duplicate-definition
                         (format nil "duplicate or reserved top-level name ~S" name)
                         item))
       (let ((core-signature
               (elaborate-surface-type
                state (empty-kernel-context)
                (surface-signature-annotation item))))
         (values (cons (cons name
                             (list :signature core-signature
                                   :span (surface-signature-span item)))
                       pending)
                 nil))))
    ((surface-binding-p item)
     (let* ((name (surface-binding-name item))
            (annotation (surface-binding-annotation item))
            (value (surface-binding-value item))
            (recursive-p (surface-binding-recursive-p item))
            (id (format nil "~A:~A"
                        (elaboration-state-module-name state)
                        name)))
       (when (reserved-surface-name-p name)
         (elaborate-fail :duplicate-definition
                         (format nil "cannot redefine built-in name ~S" name)
                         item))
       (when (lookup-surface-global
              (elaboration-state-names state) name)
         (elaborate-fail :duplicate-definition
                         (format nil "duplicate definition ~S" name)
                         item))
       (when (surface-interface-p value)
         (when (or annotation recursive-p
                   (assoc name pending :test #'string=))
           (elaborate-fail :duplicate-definition
                           (format nil "interface ~S cannot have a separate signature" name)
                           item))
         (let ((checked
                 (elaborate-interface-definition
                  state item name value (surface-span item))))
           (return-from elaborate-toplevel-item
             (values pending checked))))
       (let* ((pending-entry (assoc name pending :test #'string=))
              (has-signature nil)
              (signature-core nil)
              (declared-type nil))
         (cond
           (pending-entry
            (when annotation
              (elaborate-fail
               :duplicate-definition
               (format nil "definition ~S already has a signature" name)
               item))
            (setf has-signature t
                  signature-core (getf (cdr pending-entry) :signature)
                  pending (remove name pending
                                  :key #'car :test #'string=)))
           (annotation
            (let ((*current-definition-id* id))
              (multiple-value-bind (core semantic)
                  (elaborate-surface-type
                   state (empty-kernel-context) annotation)
                (setf has-signature t
                      signature-core core
                      declared-type semantic)))))
         (cond
           ((and recursive-p (surface-choice-definition-p value))
            (let* ((kind (if (surface-newtype-choice-expression-p value)
                             :nominal
                             :inductive))
                   (placeholder-signature
                     (or signature-core
                         (elaborate-recursive-choice-signature
                          state (empty-kernel-context) value)))
                   (old-env (elaboration-state-global-env state))
                   (old-names (elaboration-state-names state))
                   (placeholder
                     (make-core-definition
                      :id id :kind kind
                      :signature placeholder-signature
                      :body nil
                      :total-p nil :pure-p t
                      :span (surface-span item))))
              (setf (elaboration-state-global-env state)
                    (register-core-definition old-env placeholder)
                    (elaboration-state-names state)
                    (cons (cons name id) old-names))
              (let* ((*current-definition-id* id)
                     (*current-choice-nominal-id* id)
                     (body-core
                       (if has-signature
                           (let ((semantic-type
                                   (or declared-type
                                       (eval-core signature-core
                                                  nil
                                                  (elaboration-state-global-env state)))))
                             (elaborate-check state
                                              (empty-kernel-context)
                                              value semantic-type))
                           (multiple-value-bind (core inferred-type)
                               (elaborate-infer state
                                                (empty-kernel-context)
                                                value)
                             (declare (ignore inferred-type))
                             (setf signature-core
                                   (readback-value
                                    (eval-core placeholder-signature
                                               nil
                                               (elaboration-state-global-env state))
                                    0))
                             core))))
                (setf (elaboration-state-global-env state) old-env
                      (elaboration-state-names state) old-names)
                (unless (core-choice-type-expression-p body-core)
                  (elaborate-fail
                   :invalid-choice-definition
                   "recursive choice definition must produce a choice"
                   item))
                (set-core-choice-expression-nominal-id body-core id)
                (let ((definition
                        (make-core-definition
                         :id id :kind kind
                         :signature signature-core
                         :body body-core
                         :total-p t :pure-p t
                         :span (surface-span item))))
                  (let ((checked-definition
                          (finalize-core-definition
                           state definition old-env)))
                    (setf (elaboration-state-global-env state)
                          (register-core-definition
                           old-env checked-definition)
                          (elaboration-state-names state)
                          (cons (cons name id) old-names)
                          (elaboration-state-definitions state)
                          (cons checked-definition
                                (elaboration-state-definitions state)))
                    (values pending checked-definition))))))
           ((and recursive-p (not (surface-choice-definition-p value)))
            (unless has-signature
              (elaborate-fail
               :missing-annotation
               "recursive definition requires a type signature"
               item))
            (let* ((old-env (elaboration-state-global-env state))
                   (old-names (elaboration-state-names state))
                   (semantic-type
                     (or declared-type
                         (eval-core signature-core nil old-env)))
                   (placeholder
                     (make-core-definition
                      :id id :kind :recursive-function
                      :signature signature-core
                      :body nil
                      :total-p nil :pure-p t
                      :span (surface-span item))))
              (setf (elaboration-state-global-env state)
                    (register-core-definition old-env placeholder)
                    (elaboration-state-names state)
                    (cons (cons name id) old-names))
              (let* ((*current-definition-id* id)
                     (body-core
                       (elaborate-check state
                                        (empty-kernel-context)
                                        value semantic-type)))
                (setf (elaboration-state-global-env state) old-env
                      (elaboration-state-names state) old-names)
                (let ((definition
                        (make-core-definition
                         :id id :kind :recursive-function
                         :signature signature-core
                         :body body-core
                         :total-p nil :pure-p t
                         :span (surface-span item))))
                  (let ((checked-definition
                          (finalize-core-definition
                           state definition old-env)))
                    (setf (elaboration-state-global-env state)
                          (register-core-definition
                           old-env checked-definition)
                          (elaboration-state-names state)
                          (cons (cons name id) old-names)
                          (elaboration-state-definitions state)
                          (cons checked-definition
                                (elaboration-state-definitions state)))
                    (values pending checked-definition))))))
           (t
            (let* ((*current-definition-id* id)
                   (*current-choice-nominal-id*
                     (when (and (not recursive-p)
                                (surface-nominal-expression-p value))
                       id))
                   (global-env (elaboration-state-global-env state))
                   (body-core
                     (if has-signature
                         (let ((semantic-type
                                 (or declared-type
                                     (eval-core signature-core
                                                nil global-env))))
                           (elaborate-check
                            state (empty-kernel-context)
                            value semantic-type))
                         (multiple-value-bind (core inferred-type)
                             (elaborate-infer
                              state (empty-kernel-context) value)
                           (setf signature-core
                                 (readback-value inferred-type 0))
                           core)))
                   (kind
                     (cond
                       ((surface-nominal-expression-p value) :nominal)
                       ((or (surface-lambda-p value)
                            (surface-branches-p value))
                        :function)
                       (t :alias)))
                   (definition
                     (make-core-definition
                      :id id
                      :kind kind
                      :signature signature-core
                      :body body-core
                      :total-p t
                      :pure-p t
                      :span (surface-span item))))
              (let ((checked-definition
                      (finalize-core-definition
                       state definition global-env)))
                (setf (elaboration-state-global-env state)
                      (register-core-definition
                       global-env checked-definition)
                      (elaboration-state-names state)
                      (cons (cons name id)
                            (elaboration-state-names state))
                      (elaboration-state-definitions state)
                      (cons checked-definition
                            (elaboration-state-definitions state)))
                (values pending checked-definition))))))))
    ((surface-import-p item)
     (elaborate-fail :unsupported-module
                     "imports are not supported in stage 2" item))
    ((surface-import-impl-p item)
     (elaborate-fail :unsupported-module
                     "importImpl is not supported in stage 2" item))
    ((surface-export-p item)
     (elaborate-fail :unsupported-module
                     "exports are not supported in stage 2" item))
    ((surface-export-impl-p item)
     (elaborate-fail :unsupported-module
                     "exportImpl is not supported in stage 2" item))
    ((surface-pattern-binding-p item)
     (elaborate-toplevel-pattern-binding state item pending))
    ((surface-instance-binding-p item)
     (let ((checked (elaborate-toplevel-instance-binding state item)))
       (values pending checked)))
    ((surface-namespace-p item)
     (elaborate-fail :unsupported-namespace
                     "type namespaces are not supported in stage 2" item))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported top-level item in stage 2" item))))

(defun elaborate-program-internal (surface-program module-name)
  (unless (surface-program-p surface-program)
    (elaborate-fail :invalid-program
                    "elaborate-program requires a surface program"
                    nil))
  (let ((state (make-elaboration-state
                :module-name "std"
                :global-env (standard-core-environment)))
        (pending nil))
    (dolist (item (surface-program-items
                   (parse-program-raw *prelude-source*)))
      (multiple-value-bind (new-pending definition)
          (elaborate-toplevel-item state item pending)
        (declare (ignore definition))
        (setf pending new-pending)))
    (when pending
      (elaborate-fail :missing-definition
                      "prelude has an unfinished signature"
                      nil))
    (let ((prelude-definitions
            (nreverse (elaboration-state-definitions state))))
      (setf (elaboration-state-definitions state) nil
            (elaboration-state-module-name state) module-name)
      (dolist (item (surface-program-items surface-program))
        (multiple-value-bind (new-pending definition)
            (elaborate-toplevel-item state item pending)
          (declare (ignore definition))
          (setf pending new-pending)))
      (when pending
        (let* ((entry (first pending))
               (span (getf (cdr entry) :span)))
          (elaborate-fail :missing-definition
                          (format nil "signature ~S has no definition" (car entry))
                          nil
                          :span span)))
      (check-core-program
       (standard-core-environment)
       (nreverse (elaboration-state-definitions state))
       :prelude-definitions prelude-definitions))))

(defun elaborate-program (surface-program &key (module-name "main"))
  (handler-case
      (elaborate-program-internal surface-program module-name)
    (castam-elaboration-error (condition)
      (castam-elaboration-error-diagnostic condition))
    (core-type-error (condition)
      (core-type-error->diagnostic condition))
    (core-definition-error (condition)
      (core-definition-error->diagnostic condition))
    (core-eval-error (condition)
      (core-eval-error->diagnostic condition))
    (core-syntax-error (condition)
      (core-syntax-error->diagnostic condition))))
