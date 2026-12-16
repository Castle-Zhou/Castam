(in-package #:castam)

(defstruct elaboration-state
  module-name
  (global-env nil)
  (names nil)
  (definitions nil)
  (pattern-counter 0))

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
  (make-core-literal :kind :boolean :value value :span span))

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

(defun elaborate-function-type-core (state context node)
  (elaborate-check-implicit
   node
   (surface-function-type-implicit-parameters node)
   (surface-function-type-implicit-constraints node))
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
         (elaborate-fail :unknown-name
                         (format nil "unknown name ~S" name)
                         node
                         :details (list :name name)))))))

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
                      (eval-core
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

(defun elaborate-application-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (function-surface (surface-application-function node))
         (arguments (surface-application-arguments node)))
    (multiple-value-bind (core-function function-type)
        (elaborate-infer state context function-surface)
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
                            (list (eval-core
                                   core-argument
                                   (kernel-env-for-depth depth)
                                   global-env))))))
          (values
           (make-core-app-group
            :function core-function
            :arguments (nreverse core-arguments)
            :span (surface-span node))
           (instantiate-pi-result function-type prior-values)))))))

(defun elaborate-projection-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (key (surface-projection-key node)))
    (multiple-value-bind (core-object object-type)
        (elaborate-infer state context (surface-projection-object node))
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
                (eval-core core-object
                           (kernel-env-for-depth depth)
                           global-env))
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
            object-type index prior-values)))))))

(defun elaborate-prefix-infer (state context node)
  (let ((operator (surface-prefix-operator node)))
    (unless (string= operator "!")
      (elaborate-fail :unsupported-operator
                      (format nil "operator ~S is not supported in stage 2"
                              operator)
                      node))
    (let* ((bool-type (elaborate-bool-type state))
           (condition
             (elaborate-check
              state context (surface-prefix-operand node) bool-type))
           (core (make-core-if
                  :condition condition
                  :then (elaborate-bool-literal nil (surface-span node))
                  :else (elaborate-bool-literal t (surface-span node))
                  :span (surface-span node))))
      (values core bool-type))))

(defun elaborate-infix-infer (state context node)
  (let ((operator (surface-infix-operator node)))
    (cond
      ((string= operator "&&")
       (let* ((bool-type (elaborate-bool-type state))
              (left
                (elaborate-check
                 state context (surface-infix-left node) bool-type))
              (right
                (elaborate-check
                 state context (surface-infix-right node) bool-type)))
         (values
          (make-core-if
           :condition left
           :then right
           :else (elaborate-bool-literal nil (surface-span node))
           :span (surface-span node))
          bool-type)))
      ((string= operator "||")
       (let* ((bool-type (elaborate-bool-type state))
              (left
                (elaborate-check
                 state context (surface-infix-left node) bool-type))
              (right
                (elaborate-check
                 state context (surface-infix-right node) bool-type)))
         (values
          (make-core-if
           :condition left
           :then (elaborate-bool-literal t (surface-span node))
           :else right
           :span (surface-span node))
          bool-type)))
      (t
       (elaborate-fail :unsupported-operator
                       (format nil "operator ~S is not supported in stage 2"
                               operator)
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
        (multiple-value-bind (ok reason)
            (convert-type then-type else-type)
          (unless ok
            (elaborate-fail :branch-type-mismatch
                            "conditional branches have different types"
                            node
                            :expected then-type
                            :actual else-type
                            :details (list :reason reason))))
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

(defun elaborate-lambda-infer (state context node)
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
  (elaborate-check-implicit
   node
   (surface-lambda-implicit-parameters node)
   (surface-lambda-implicit-constraints node))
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
                     (multiple-value-bind (ok reason)
                         (convert-type type-semantic domain)
                       (unless ok
                         (elaborate-fail
                          :binder-type-mismatch
                          "lambda parameter annotation does not match expected domain"
                          parameter
                          :expected domain
                          :actual type-semantic
                          :details (list :reason reason))))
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

(defun elaborate-as-infer (state context node)
  (multiple-value-bind (type-core type-semantic)
      (elaborate-surface-type state context (surface-as-type node))
    (declare (ignore type-core))
    (let ((core (elaborate-check
                 state context
                 (surface-as-expression node)
                 type-semantic)))
      (values core type-semantic))))

(defun elaborate-as-check (state context node expected-type)
  (multiple-value-bind (type-core type-semantic)
      (elaborate-surface-type state context (surface-as-type node))
    (declare (ignore type-core))
    (let ((core (elaborate-check
                 state context
                 (surface-as-expression node)
                 type-semantic)))
      (kernel-check-compatible type-semantic expected-type core)
      core)))

(defun elaborate-let-infer-node (state context node)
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
              (multiple-value-bind (ok reason)
                  (convert-type result-type else-type)
                (unless ok
                  (elaborate-fail
                   :branch-type-mismatch
                   "let fallback branch has a different type"
                   else-surface
                   :expected result-type
                   :actual else-type
                   :details (list :reason reason))))))
          (values full-core result-type))))))

(defun elaborate-let-check-node (state context node expected-type)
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
       (elaborate-fail :unsupported-implicit-parameter
                       "implicit application is not supported in stage 2"
                       surface))
      ((surface-choice-p surface)
       (elaborate-fail :unsupported-choice
                       "choice types are not supported in stage 2" surface))
      ((surface-newtype-p surface)
       (elaborate-fail :unsupported-newtype
                       "newtype is not supported in stage 2" surface))
      ((surface-interface-p surface)
       (elaborate-fail :unsupported-interface
                       "interfaces are not supported in stage 2" surface))
      ((surface-impl-p surface)
       (elaborate-fail :unsupported-impl
                       "impl expressions are not supported in stage 2" surface))
      ((surface-mutual-p surface)
       (elaborate-fail :unsupported-mutual
                       "mutual blocks are not supported in stage 2" surface))
      ((surface-section-p surface)
       (elaborate-fail :unsupported-section
                       "sections are not supported in stage 2" surface))
      ((surface-sequence-p surface)
       (elaborate-fail :unsupported-array
                       "sequence and array literals are not supported in stage 2"
                       surface))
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
       (elaborate-fail :unsupported-pattern
                       "pattern branches are not supported in stage 2" surface))
      ((surface-pattern-binding-p surface)
       (elaborate-fail :unsupported-pattern
                       "pattern bindings are not supported in stage 2" surface))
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
           (progn
             (multiple-value-bind (core actual)
                 (elaborate-infer state context surface)
               (kernel-check-compatible actual expected-type core)
               core))))
      ((surface-let-p surface)
       (elaborate-let-check-node state context surface expected-type))
      (t
       (multiple-value-bind (core actual)
           (elaborate-infer state context surface)
         (kernel-check-compatible actual expected-type core)
         core)))))

(defun elaborate-toplevel-pattern-binding (state item pending)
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
          (check-core-definition global-env hidden-definition)
          (setf new-global-env
                (register-core-definition global-env hidden-definition)
                new-definitions
                (cons hidden-definition new-definitions))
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
              (check-core-definition new-global-env definition)
              (setf new-global-env
                    (register-core-definition new-global-env definition)
                    new-definitions (cons definition new-definitions)
                    new-names (cons (cons name id) new-names))))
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
     (let ((name (surface-binding-name item))
           (annotation (surface-binding-annotation item))
           (value (surface-binding-value item)))
       (when (surface-binding-recursive-p item)
         (elaborate-fail :unsupported-recursive-definition
                         "recursive definitions are not supported in stage 2"
                         item))
       (when (reserved-surface-name-p name)
         (elaborate-fail :duplicate-definition
                         (format nil "cannot redefine built-in name ~S" name)
                         item))
       (when (lookup-surface-global
              (elaboration-state-names state) name)
         (elaborate-fail :duplicate-definition
                         (format nil "duplicate definition ~S" name)
                         item))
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
            (multiple-value-bind (core semantic)
                (elaborate-surface-type
                 state (empty-kernel-context) annotation)
              (setf has-signature t
                    signature-core core
                    declared-type semantic))))
         (let* ((global-env (elaboration-state-global-env state))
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
                (id (format nil "~A:~A"
                            (elaboration-state-module-name state)
                            name))
                (kind (if (surface-lambda-p value)
                          :function
                          :alias))
                (definition
                  (make-core-definition
                   :id id
                   :kind kind
                   :signature signature-core
                   :body body-core
                   :total-p t
                   :pure-p t
                   :span (surface-span item))))
           (check-core-definition global-env definition)
           (setf (elaboration-state-global-env state)
                 (register-core-definition global-env definition)
                 (elaboration-state-names state)
                 (cons (cons name id)
                       (elaboration-state-names state))
                 (elaboration-state-definitions state)
                 (cons definition
                       (elaboration-state-definitions state)))
           (values pending definition)))))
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
     (elaborate-fail :unsupported-instance
                     "interface instances are not supported in stage 2" item))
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
                :module-name module-name
                :global-env (standard-core-environment)))
        (pending nil))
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
     (nreverse (elaboration-state-definitions state)))))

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
