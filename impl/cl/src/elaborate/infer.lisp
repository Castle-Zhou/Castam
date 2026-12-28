(in-package #:castam)

(defstruct threaded-token
  name
  type
  multiplicity
  span)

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
  (elaborate-primitive-type state *bool-type-id*))

(defun elaborate-bool-constructor (value span)
  (make-core-constructor
   :owner (make-core-global :id *bool-type-id* :span span)
   :name (if value *true-constructor-name* *false-constructor-name*)
   :unique-id (if value *true-constructor-unique-id*
                   *false-constructor-unique-id*)
   :arguments nil
   :span span))

(defun fresh-choice-id (state)
  (format nil "$choice~D" (incf (elaboration-state-choice-counter state))))

(defun elaborate-choice-type (state context surface-choice nominal-id)
  (let ((owner-id (or (elaboration-state-current-definition-id state)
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
        (let* ((payload-info
                 (mapcar
                  (lambda (payload)
                    (multiple-value-bind (core semantic multiplicity erased)
                        (elaborate-surface-type-annotation
                         state context payload)
                      (list (annotation-multiplicity-core core multiplicity)
                            multiplicity
                            erased
                            semantic)))
                  (surface-constructor-payload-types surface-constructor)))
               (payload-types (mapcar #'first payload-info))
               (payload-multiplicities (mapcar #'second payload-info))
               (payload-semantics (mapcar #'fourth payload-info))
               (payload-names
                 (surface-constructor-payload-names surface-constructor))
               (payload-name-spans
                 (surface-constructor-payload-name-spans surface-constructor))
               (surface-proof-types
                 (surface-constructor-proof-types surface-constructor))
               (proof-binders nil)
               (unique-p (surface-constructor-unique-p surface-constructor))
               (unique-id
                 (when unique-p
                   (format nil "~A:ctor:~A" owner-id name))))
          (let ((seen-param-names nil))
            (dolist (pname payload-names)
              (when (and (stringp pname) (plusp (length pname)))
                (when (member pname seen-param-names :test #'string=)
                  (elaborate-fail
                   :duplicate-binding
                   (format nil "duplicate constructor parameter name ~S" pname)
                   surface-constructor
                   :details (list :name pname)))
                (push pname seen-param-names))))
          (when (or surface-proof-types (some #'identity payload-names))
            (let ((proof-context (ensure-kernel-context context)))
              (loop for psem in payload-semantics
                    for mult in payload-multiplicities
                    for index from 0
                    for pname = (and (< index (length payload-names))
                                     (nth index payload-names))
                    for pspan = (and (< index (length payload-name-spans))
                                     (nth index payload-name-spans))
                    do (when (and pname pspan)
                         (record-parameter-occurrence
                          state pname pspan psem pspan
                          :multiplicity mult
                          :context proof-context))
                       (setf proof-context
                             (kernel-context-extend
                              proof-context
                              (or pname (format nil "$payload~D" index))
                              psem
                              :multiplicity (if (eq mult :erased) :default mult)
                              :visibility :explicit
                              :relevance (if (or (eq mult :erased)
                                                 (sem-universe-p psem))
                                             :erased
                                             :runtime)
                              :span (or pspan
                                        (surface-constructor-span
                                         surface-constructor)))))
              (when surface-proof-types
                (loop for proof-surface in surface-proof-types
                      for j from 0
                      do (multiple-value-bind (pcore psem pmult perased)
                             (elaborate-surface-type-annotation
                              state proof-context proof-surface)
                           (declare (ignore pmult perased))
                           (let ((binder
                                   (make-core-binder
                                    :name (format nil "$proof~D" j)
                                    :type pcore
                                    :multiplicity :default
                                    :visibility :implicit
                                    :relevance :erased
                                    :span (surface-span proof-surface))))
                             (push binder proof-binders)
                             (setf proof-context
                                   (kernel-context-extend
                                    proof-context
                                    (core-binder-name binder)
                                    psem
                                    :multiplicity :default
                                    :visibility :implicit
                                    :relevance :erased
                                    :span (core-binder-span binder))))))
                (setf proof-binders (nreverse proof-binders)))))
          (let ((spec (make-core-constructor-spec
                       :name name
                       :payload-types payload-types
                       :payload-multiplicities payload-multiplicities
                       :payload-names payload-names
                       :proof-binders proof-binders
                       :unique-id unique-id
                       :span (surface-constructor-span surface-constructor))))
            (push spec constructors)
            (when unique-p
              (push (list name unique-id) unique-entries))))))
    (let ((core (make-core-choice
                 :constructors (nreverse constructors)
                 :nominal-id nominal-id
                 :span (surface-choice-span surface-choice))))
      (when (and (elaboration-state-current-definition-id state) (not (null unique-entries)))
        (dolist (entry (nreverse unique-entries))
          (register-unique-constructor
           state
           (first entry)
           (elaboration-state-current-definition-id state)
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
             (multiple-value-bind (type-core type-semantic multiplicity erased)
                 (elaborate-binder-annotation
                  state cur annotation parameter)
               (let ((relevance (if erased :erased :runtime)))
                 (record-parameter-occurrence
                  state name
                  (surface-variable-pattern-span pattern)
                  type-semantic
                  (surface-pattern-parameter-span parameter)
                  :multiplicity multiplicity
                  :context cur)
                 (push (make-core-binder
                        :name name
                        :type type-core
                        :multiplicity (stored-multiplicity multiplicity)
                        :visibility :explicit
                        :relevance relevance
                        :span (surface-pattern-parameter-span parameter))
                       binders)
                 (setf cur
                       (kernel-context-extend
                        cur name type-semantic
                        :multiplicity (stored-multiplicity multiplicity)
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

(defvar *verification-evidence* nil)
(defvar *active-wf-self-recursion* nil)

(defstruct wf-self-recursion-info
  name
  target-id
  rec-var-name
  arity
  implicit-levels
  signature-type
  span)

(defstruct verification-evidence-entry
  depth
  companion-call
  span)

(defun core-call-head-canonical-id (global-env head)
  "resolve a Core call head (global or module projection) to its canonical global ID"
  (cond
    ((core-global-p head)
     (resolve-canonical-global-id global-env (core-global-id head)))
    ((core-projection-p head)
     (let* ((obj (core-projection-object head))
            (key (core-projection-key head))
            (obj-id (and (core-global-p obj)
                         (resolve-canonical-global-id
                          global-env (core-global-id obj))))
            (obj-def (and obj-id (lookup-core-definition global-env obj-id)))
            (obj-body (and obj-def (core-definition-body obj-def))))
       (when obj-body
         (core-record-field-global-id global-env obj-body key))))
    (t nil)))

(defun core-app-spine-parts (term)
  "unwind nested core-app-group into (values head list-of-argument-lists)"
  (let ((groups nil)
        (cur term))
    (loop while (core-app-group-p cur)
          do (push (core-app-group-arguments cur) groups)
             (setf cur (core-app-group-function cur)))
    (values cur groups)))

(defun build-core-app-spine (head arg-groups span)
  (let ((cur head))
    (dolist (args arg-groups cur)
      (setf cur (make-core-app-group
                 :function cur
                 :arguments args
                 :span span)))))

(defun record-verification-evidence-for-app-core (state context app-core span)
  (let ((contracts (elaboration-state-ensures-contracts state)))
    (when contracts
      (multiple-value-bind (head arg-groups)
          (core-app-spine-parts app-core)
        (let* ((global-env (elaboration-state-global-env state))
               (canonical-id (core-call-head-canonical-id global-env head))
               (arities (mapcar #'length arg-groups))
               (depth (kernel-context-depth context)))
          (when canonical-id
            (dolist (contract contracts)
              (when (and (string= (ensures-contract-target-id contract)
                                  canonical-id)
                         (equal (ensures-contract-group-arities contract)
                                arities))
                (let ((companion-call
                        (build-core-app-spine
                         (make-core-global
                          :id (ensures-contract-companion-id contract)
                          :span span)
                         arg-groups
                         span)))
                  (push (make-verification-evidence-entry
                         :depth depth
                         :companion-call companion-call
                         :span span)
                        *verification-evidence*))))))))))

(defun snapshot-verification-evidence (target-depth)
  (loop for entry in *verification-evidence*
        for entry-depth = (verification-evidence-entry-depth entry)
        when (<= entry-depth target-depth)
          collect (let ((shift (- target-depth entry-depth))
                        (term (verification-evidence-entry-companion-call entry)))
                    (if (plusp shift)
                        (core-shift term shift 0)
                        term))))

(defun elaborate-constructor-proof-arguments
    (state context choice-type spec runtime-cores span origin)
  (let ((proof-binders (core-constructor-spec-proof-binders spec)))
    (when proof-binders
      (let* ((context (ensure-kernel-context context))
             (global-env (elaboration-state-global-env state))
             (depth (kernel-context-depth context))
             (evidence (snapshot-verification-evidence depth))
             (runtime-values
               (mapcar (lambda (arg)
                         (safe-elaborate-evaluate-core
                          state arg context global-env))
                       runtime-cores))
             (choice-global-env (sem-choice-type-global-env choice-type))
             (proof-env (semantic-env-extend
                         (sem-choice-type-env choice-type)
                         runtime-values))
             (proof-cores nil))
        (dolist (pb proof-binders)
          (let* ((proof-type
                   (force-semantic-value
                    (eval-core (core-binder-type pb)
                               proof-env choice-global-env)))
                 (proof-meta
                   (fresh-elab-meta state proof-type context span :proof-goal))
                 (cell (core-meta-cell proof-meta)))
            (add-elab-constraint
             state :proof-goal
             (list :meta-cell cell
                   :target proof-type
                   :context context
                   :depth depth
                   :span span
                   :evidence evidence
                   :constructor-name (core-constructor-spec-name spec))
             :span span
             :origin origin)
            (push proof-meta proof-cores)
            (setf proof-env
                  (semantic-env-extend
                   proof-env
                   (list (meta-semantic-value cell span))))))
        (resolve-ready-constraints state)
        (nreverse proof-cores)))))

(defun elaborate-unique-constructor-term
    (state context name arguments span node &optional name-span)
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
        (when (and (null arguments)
                   (or (plusp (length payload-types))
                       (core-constructor-spec-proof-binders spec)))
          (let* ((depth (kernel-context-depth context))
                 (payload-count (length payload-types))
                 (binders
                   (loop for index from 0 below payload-count
                         for payload-type in payload-types
                         collect (make-core-binder
                                  :name (constructor-payload-binder-name spec index)
                                  :type (readback-value payload-type
                                                        (+ depth index))
                                  :multiplicity :default
                                  :visibility :explicit
                                  :relevance (if (sem-universe-p payload-type)
                                                 :erased
                                                 :runtime)
                                  :span span)))
                 (body-context context))
            (loop for binder in binders
                  for payload-type in payload-types
                  do (setf body-context
                           (kernel-context-extend
                            body-context
                            (core-binder-name binder)
                            payload-type
                            :multiplicity :default
                            :visibility :explicit
                            :relevance (core-binder-relevance binder)
                            :span span)))
            (let* ((runtime-vars
                     (loop for index from 0 below payload-count
                           collect (make-core-var
                                    :index (- payload-count 1 index)
                                    :span span)))
                   (proof-cores
                     (elaborate-constructor-proof-arguments
                      state body-context owner-type spec runtime-vars
                      span node))
                   (constructor-core
                     (make-core-constructor
                      :owner (if (zerop payload-count)
                                 owner
                                 (core-shift owner payload-count 0))
                      :name name
                      :unique-id (unique-constructor-entry-unique-id entry)
                      :arguments (append runtime-vars proof-cores)
                      :span span)))
              (if (zerop payload-count)
                  (return-from elaborate-unique-constructor-term
                    (values constructor-core owner-type))
                  (let ((lambda-core
                          (make-core-lam-group
                           :binders binders
                           :body constructor-core
                           :span span))
                        (pi-term
                          (make-core-pi-group
                           :binders binders
                           :result (readback-value owner-type
                                                   (+ depth payload-count))
                           :total-p nil
                           :span span)))
                    (return-from elaborate-unique-constructor-term
                      (values lambda-core
                              (kernel-evaluate-type global-env context pi-term))))))))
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
        (let* ((runtime-cores
                 (loop for argument in arguments
                       for payload-type in payload-types
                       collect (elaborate-check
                                state context argument payload-type)))
               (proof-cores
                 (elaborate-constructor-proof-arguments
                  state context owner-type spec runtime-cores span node)))
          (record-semantic-occurrence
           state :name name :span (or name-span span)
           :target-kind :constructor
           :target-id (unique-constructor-entry-unique-id entry)
           :type (constructor-callable-type
                  state context owner-type spec payload-types)
           :context context)
          (values
           (make-core-constructor
            :owner owner
            :name name
            :unique-id (unique-constructor-entry-unique-id entry)
            :arguments (append runtime-cores proof-cores)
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
          (let* ((name-span
                   (cond
                     ((surface-variable-p surface)
                      (surface-span surface))
                     ((and (surface-application-p surface)
                           (surface-variable-p
                            (surface-application-function surface)))
                      (surface-span
                       (surface-application-function surface)))
                     (t nil)))
                 (runtime-cores
                   (loop for argument in arguments
                         for payload-type in payload-types
                         collect (elaborate-check
                                  state context argument payload-type)))
                 (proof-cores
                   (elaborate-constructor-proof-arguments
                    state context choice-type spec runtime-cores
                    (surface-span surface) surface))
                 (core-arguments (append runtime-cores proof-cores))
                 (owner-term
                   (readback-value expected-type
                                   (kernel-context-depth context))))
            (record-semantic-occurrence
             state :name name :span name-span
             :target-kind :constructor
             :target-id (core-constructor-spec-unique-id spec)
             :type (constructor-callable-type
                    state context choice-type spec payload-types)
             :context context)
            (values
             (make-core-constructor
              :owner owner-term
              :name (core-constructor-spec-name spec)
              :unique-id (core-constructor-spec-unique-id spec)
              :arguments core-arguments
              :span (surface-span surface))
             t)))))))

(defun elaborate-check-implicit (node implicit-parameters implicit-constraints)
  (declare (ignore implicit-constraints))
  (unless (null implicit-parameters)
    (elaborate-fail :unsupported-implicit-parameter
                    "implicit parameters are not supported here"
                    node)))

(defparameter *pattern-subject-temp-name* "$pattern-subject")

(defun pattern-binding-core-shift (binding shift)
  (core-shift (pattern-binding-core binding) shift 0))

(defun pattern-binding-core-with-subject-global (binding global-id span)
  (core-subst-many
   (pattern-binding-core binding)
   (list (make-core-global :id global-id :span span))))

(defun pattern-binding-relevance (binding)
  (if (or (mc-erased-type-p (pattern-binding-type binding))
          (eq (pattern-binding-multiplicity binding) :erased))
      :erased
      :runtime))

(defun pattern-binding-stored-multiplicity (binding)
  (if (eq (pattern-binding-multiplicity binding) :erased)
      :default
      (pattern-binding-multiplicity binding)))

(defun pattern-binding-binder (binding depth)
  (make-core-binder
   :name (pattern-binding-name binding)
   :type (readback-value (pattern-binding-type binding) depth)
   :multiplicity (pattern-binding-stored-multiplicity binding)
   :visibility :explicit
   :relevance (pattern-binding-relevance binding)
   :span (pattern-binding-span binding)))

(defun extend-context-with-pattern-plan (context plan &key state global-env
                                                      propagate-definitions-p)
  (let ((current context))
    (loop for binding in (pattern-plan-bindings plan)
          for index from 0
          do (let ((definition
                     (when (and propagate-definitions-p state global-env)
                       (handler-case
                           (safe-elaborate-evaluate-core
                            state
                            (pattern-binding-core-shift binding index)
                            current
                            global-env)
                         (error () nil)))))
               (setf current
                     (kernel-context-extend
                      current
                      (pattern-binding-name binding)
                      (pattern-binding-type binding)
                      :multiplicity (pattern-binding-stored-multiplicity binding)
                      :relevance (pattern-binding-relevance binding)
                      :definition definition
                      :span (pattern-binding-span binding)))))
    current))

(defun extend-context-with-subject-and-pattern
    (context subject-type plan span
     &key subject-definition subject-multiplicity state global-env)
  (let ((current
          (kernel-context-extend
           context
           *pattern-subject-temp-name*
           subject-type
           :relevance (if (or (eq subject-multiplicity :erased)
                              (sem-universe-p subject-type)
                              (mc-erased-type-p subject-type))
                          :erased
                          :runtime)
           :definition subject-definition
           :span span)))
    (extend-context-with-pattern-plan
     current plan
     :state state
     :global-env global-env
     :propagate-definitions-p (not (null subject-definition)))))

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

(defun semantic-known-multiplicity (type inherited)
  (let ((value (handler-case (force-semantic-value type)
                 (core-eval-error () nil))))
    (cond
      ((null value)
       (if (eq inherited :erased) :erased inherited))
      ((sem-multiplicity-type-p value)
       (let* ((combined
                (mc-combine inherited
                            (sem-multiplicity-type-multiplicity value))))
         (if (eq combined :default)
             (semantic-known-multiplicity
              (sem-multiplicity-type-type value) :default)
             combined)))
      ((sem-newtype-type-p value)
       (semantic-known-multiplicity
        (sem-newtype-type-underlying value) inherited))
      ((sem-choice-type-p value)
       (let ((leaves
               (mc-type-leaves
                value '(0) inherited
                (make-hash-table :test #'equal) 0)))
         (let ((joined (mc-join-all (mapcar #'cdr leaves))))
           (if (not (eq joined :default))
               joined
               (if (eq inherited :erased) :erased inherited)))))
      ((sem-pi-group-p value)
       (let ((combined
               (mc-combine inherited
                           (core-pi-group-outer-multiplicity
                            (sem-pi-group-term value)))))
         combined))
      ((sem-record-type-p value)
       (if (eq inherited :erased) :erased inherited))
      (t
       (if (eq inherited :erased) :erased inherited)))))

(defun core-expression-known-multiplicity (state context core)
  (let ((global-env (elaboration-state-global-env state)))
    (cond
      ((core-var-p core)
       (let ((binding (nth (core-var-index core)
                           (kernel-context-bindings context))))
         (cond
           ((null binding) :default)
           ((eq (kernel-binding-relevance binding) :erased) :erased)
           (t (semantic-known-multiplicity
               (kernel-binding-type binding)
               (kernel-binding-multiplicity binding))))))
      ((core-global-p core)
       (let ((definition
               (lookup-core-definition global-env (core-global-id core))))
         (if (null definition)
             :default
             (let ((value-mult
                     (core-definition-value-multiplicity definition)))
               (let ((signature (core-definition-signature definition)))
                 (if signature
                     (handler-case
                         (let ((type (eval-core signature nil global-env)))
                           (semantic-known-multiplicity type value-mult))
                       (core-eval-error () value-mult))
                     value-mult))))))
      ((core-coerce-p core)
       (core-expression-known-multiplicity
        state context (core-coerce-term core)))
      ((core-multiplicity-p core)
       (core-multiplicity-kind core))
      ((core-projection-p core)
       (let ((object-type
               (handler-case
                   (infer-core-term
                    global-env context (core-projection-object core))
                 (core-type-error () nil)
                 (core-eval-error () nil))))
         (multiple-value-bind (record field field-type)
             (mc-field-info object-type (core-projection-key core))
           (declare (ignore record))
           (if field
               (semantic-known-multiplicity
                field-type (core-effective-field-multiplicity field))
               :default))))
      ((core-let-p core)
       (let* ((binder (core-let-binder core))
              (value-mult
                (core-expression-known-multiplicity
                 state context (core-let-value core)))
              (binder-type
                (handler-case
                    (eval-core (core-binder-type binder)
                               (kernel-env-for-context context)
                               global-env)
                  (core-eval-error () nil))))
         (if (null binder-type)
             :default
             (let* ((effective-mult
                      (if (eq value-mult :erased)
                          :erased
                          (core-effective-binder-multiplicity binder)))
                    (inner-context
                      (kernel-context-extend
                       context
                       (core-binder-name binder)
                       binder-type
                       :multiplicity
                       (if (eq effective-mult :erased)
                           :default
                           effective-mult)
                       :visibility (core-binder-visibility binder)
                       :relevance
                       (if (eq effective-mult :erased)
                           :erased
                           (core-binder-relevance binder))
                       :span (core-binder-span binder))))
               (core-expression-known-multiplicity
                state inner-context (core-let-body core))))))
      ((core-app-group-p core)
       (let ((function-type
               (handler-case
                   (infer-core-term global-env context
                                    (core-app-group-function core))
                 (core-type-error () nil)
                 (core-eval-error () nil))))
         (if (and function-type (sem-pi-group-p function-type))
             (let* ((pi-term (sem-pi-group-term function-type))
                    (declared
                      (core-effective-pi-result-multiplicity pi-term)))
               (if (not (eq declared :default))
                   declared
                   (let* ((arguments
                            (core-app-group-arguments core))
                          (values
                            (mapcar
                             (lambda (argument)
                               (handler-case
                                   (kernel-evaluate-type
                                    global-env context argument)
                                 (core-eval-error () nil)))
                             arguments))
                          (result-type
                            (when (every #'identity values)
                              (handler-case
                                  (instantiate-pi-result function-type values)
                                (core-eval-error () nil)))))
                     (if result-type
                         (semantic-known-multiplicity result-type :default)
                         :default))))
             :default)))
      (t
       (let ((type
               (handler-case
                   (infer-core-term global-env context core)
                 (core-type-error () nil)
                 (core-eval-error () nil))))
         (if type
             (semantic-known-multiplicity type :default)
             :default))))))

(defun make-pattern-subject-let
    (rhs-core rhs-type inner base-depth span
     &optional (multiplicity :default))
  (let* ((erased (or (eq multiplicity :erased)
                     (sem-universe-p rhs-type)
                     (mc-erased-type-p rhs-type)))
         (binder
           (make-core-binder
            :name *pattern-subject-temp-name*
            :type (readback-value rhs-type base-depth)
            :multiplicity (if erased :default multiplicity)
            :visibility :explicit
            :relevance (if erased :erased :runtime)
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
         "refutable pattern matching requires choice support"
         node)
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node)))
  plan)

(defun ensure-lambda-pattern-irrefutable (plan parameter)
  (when (pattern-plan-refutable-p plan)
    (elaborate-fail
     :unsupported-choice-pattern
     "refutable lambda parameter patterns require choice support"
     parameter))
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
      (:character
       (let ((value (surface-literal-value node)))
         (unless (characterp value)
           (elaborate-fail :invalid-literal
                           "character literal is malformed"
                           node))
         value))
      (otherwise
       (elaborate-fail :invalid-literal
                       "unsupported literal kind"
                       node)))))

(defun surface-multiplicity-keyword (kind node)
  (cond
    ((string= kind "erase") :erased)
    ((string= kind "affine") :affine)
    ((string= kind "linear") :linear)
    (t (elaborate-fail :invalid-multiplicity
                       (format nil "unknown multiplicity ~S" kind)
                       node))))

(defun stored-multiplicity (multiplicity)
  (if (eq multiplicity :erased) :default multiplicity))

(defun annotation-multiplicity-core (core multiplicity)
  (if (and (not (eq multiplicity :default))
           (core-pi-group-p core))
      (let ((copy (copy-core-pi-group core)))
        (setf (core-pi-group-multiplicity copy) multiplicity)
        copy)
      core))

(defun wrap-annotation-type-core (core multiplicity span)
  (cond
    ((eq multiplicity :default) core)
    ((core-pi-group-p core)
     (annotation-multiplicity-core core multiplicity))
    (t (make-core-multiplicity
        :kind multiplicity
        :type core
        :span span))))

(defun elaborate-surface-type-annotation (state context annotation)
  (let ((type-node annotation)
        (multiplicity :default)
        (seen-multiplicity nil))
    (loop while (surface-multiplicity-p type-node)
          do (let ((kind (surface-multiplicity-kind type-node)))
               (when seen-multiplicity
                 (elaborate-fail :invalid-multiplicity
                                 "nested multiplicity annotations are not supported"
                                 type-node))
               (setf seen-multiplicity t
                     multiplicity (surface-multiplicity-keyword kind type-node)
                     type-node (surface-multiplicity-type type-node))))
    (multiple-value-bind (type-core type-semantic)
        (elaborate-surface-type state context type-node)
      (values type-core type-semantic multiplicity
              (eq multiplicity :erased)))))

(defun elaborate-binder-annotation (state context annotation node)
  (declare (ignore node))
  (multiple-value-bind (type-core type-semantic multiplicity explicit-erase)
      (elaborate-surface-type-annotation state context annotation)
    (values (annotation-multiplicity-core type-core multiplicity)
            type-semantic
            multiplicity
            (or explicit-erase (sem-universe-p type-semantic)))))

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
          (multiple-value-bind (type-core type-semantic multiplicity erased)
              (elaborate-binder-annotation state cur annotation parameter)
            (let ((relevance (if erased :erased :runtime)))
              (push (make-core-binder
                     :name name
                     :type type-core
                     :multiplicity (stored-multiplicity multiplicity)
                     :visibility :implicit
                     :relevance relevance
                     :role nil
                     :span (surface-pattern-parameter-span parameter))
                    binders)
              (setf cur
                    (kernel-context-extend
                     cur name type-semantic
                     :multiplicity (stored-multiplicity multiplicity)
                     :visibility :implicit
                     :relevance relevance
                     :span (surface-pattern-parameter-span parameter)))
              (record-parameter-occurrence
               state name
               (surface-variable-pattern-span pattern)
               type-semantic
               (surface-pattern-parameter-span parameter)
               :multiplicity (stored-multiplicity multiplicity)
               :context cur))))))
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
        (multiple-value-bind (type-core type-semantic multiplicity erased)
            (elaborate-binder-annotation state cur annotation parameter)
          (let ((relevance (if erased :erased :runtime)))
            (when name
              (record-parameter-occurrence
               state name
               (prefix-span (surface-parameter-span parameter)
                            (length name))
               type-semantic
               (surface-parameter-span parameter)
               :multiplicity multiplicity
               :context cur))
            (push (make-core-binder
                   :name name
                   :type type-core
                   :multiplicity (stored-multiplicity multiplicity)
                   :visibility :explicit
                   :relevance relevance
                   :span (surface-parameter-span parameter))
                  binders)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :multiplicity (stored-multiplicity multiplicity)
                   :relevance relevance
                   :span (surface-parameter-span parameter)))))))
    (multiple-value-bind (result-core result-semantic result-multiplicity
                          result-erased)
        (elaborate-surface-type-annotation
         state cur (surface-function-type-result node))
      (declare (ignore result-semantic))
      (make-core-pi-group
       :binders (nreverse binders)
       :result (annotation-multiplicity-core result-core result-multiplicity)
       :total-p nil
       :result-relevance (if result-erased :erased :runtime)
       :result-multiplicity (if result-erased
                                :default
                                result-multiplicity)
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
        (multiple-value-bind (type-core type-semantic multiplicity erased)
            (elaborate-binder-annotation state cur annotation key)
          (let ((relevance (if erased :erased :runtime)))
            (record-semantic-occurrence
             state
             :name name
             :span (prefix-span (surface-signature-span key) (length name))
             :target-kind :field
             :target-id name
             :type type-semantic
             :multiplicity (stored-multiplicity multiplicity)
             :definition-span (surface-signature-span key)
             :context cur)
            (push (make-core-field
                   :name name
                   :type type-core
                   :multiplicity (stored-multiplicity multiplicity)
                   :relevance relevance
                   :span (surface-signature-span key))
                  fields)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :multiplicity (stored-multiplicity multiplicity)
                   :relevance relevance
                   :span (surface-signature-span key)))))))
    (make-core-record-type
     :fields (nreverse fields)
     :span (surface-combination-type-span node))))

(defun resolve-surface-type-literal-constraints (state)
  (loop
    (resolve-ready-constraints state)
    (unless (some (lambda (constraint)
                    (default-pending-constraint state constraint))
                  (elaboration-state-constraints state))
      (return)))
  (resolve-ready-constraints state))

(defun elaborate-surface-type (state context surface)
  (multiple-value-bind (core type)
      (elaborate-infer state context surface)
    (unless (or (sem-universe-p type)
                (sem-meta-p (force-semantic-value type)))
      (elaborate-fail :not-a-type
                      "expression is not a type"
                      surface
                      :expected nil
                      :actual type
                      :term core))
    (resolve-surface-type-literal-constraints state)
    (kernel-check-type-term-globals
     core (elaboration-state-global-env state)
     (elaboration-state-current-definition-id state))
    (values core
            (kernel-evaluate-type
             (elaboration-state-global-env state)
             context
             core))))

(defun elaborate-surface-total (state context surface)
  (multiple-value-bind (core semantic)
      (elaborate-surface-type state context (surface-total-type surface))
    (declare (ignore semantic))
    (unless (core-pi-group-p core)
      (elaborate-fail :not-a-total-type
                      "total annotation requires a function type"
                      surface
                      :term core))
    (let ((copy (copy-core-pi-group core)))
      (setf (core-pi-group-total-p copy) t)
      (values copy
              (infer-core-term
               (elaboration-state-global-env state)
               context
               copy)))))

(defun core-type-result-erased-p (type-core)
  (cond
    ((core-pi-group-p type-core)
     (or (eq (core-pi-group-result-relevance type-core) :erased)
         (core-type-result-erased-p (core-pi-group-result type-core))))
    (t nil)))

(defun semantic-erased-result-p (value depth)
  (let ((value (force-semantic-value value)))
    (cond
      ((sem-pi-group-p value)
       (let* ((term (sem-pi-group-term value))
              (binders (core-pi-group-binders term)))
         (cond
           ((eq (core-pi-group-result-relevance term) :erased) t)
           ((> depth 64) nil)
           (t
            (let ((fresh
                    (loop for index from 0 below (length binders)
                          collect (make-sem-neutral-var (+ depth index)))))
              (semantic-erased-result-p
               (instantiate-pi-result value fresh)
               (+ depth (length binders))))))))
      ((or (sem-equal-type-p value) (sem-acc-type-p value)) t)
      ((semantic-empty-type-p value) t)
      (t nil))))

(defun definition-result-erased-p
    (signature-core signature-erased-p declared-type global-env)
  (or signature-erased-p
      (core-type-result-erased-p signature-core)
      (let ((signature-type
              (or declared-type
                  (handler-case
                      (eval-core signature-core nil global-env)
                    (core-eval-error () nil)))))
        (and signature-type
             (semantic-erased-result-p signature-type 0)))))

(defun elaborate-variable-infer (state context node)
  (let* ((name (surface-variable-name node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state)))
    (multiple-value-bind (index binding)
        (elaborate-context-lookup context name)
      (when binding
        (let* ((core (make-core-var :index index :span span))
               (type (infer-core-term global-env context core)))
          (record-semantic-occurrence
           state :name name :span span
           :target-kind :local :target-id index
           :type type
           :definition-path *diagnostic-path*
           :definition-span (kernel-binding-span binding)
           :context context)
          (return-from elaborate-variable-infer
            (values core type)))))
    (when (and *active-wf-self-recursion*
               (string= name
                        (wf-self-recursion-info-name
                         *active-wf-self-recursion*)))
      (elaborate-fail
       :unapplied-recursion
       (format nil
               "well-founded recursive function ~S cannot escape unapplied; call it directly with all arguments"
               name)
       node
       :span span
       :details (list :name name
                      :reason :unapplied-recursion)))
    (let ((id (lookup-surface-global
               (elaboration-state-names state) name)))
      (when id
        (let* ((core (make-core-global :id id :span span))
               (type (infer-core-term global-env context core))
               (definition (lookup-core-definition global-env id)))
          (record-semantic-occurrence
           state :name name :span span
           :target-kind :global :target-id id
           :type type
           :definition-span (when definition
                              (core-definition-span definition))
           :context context)
          (return-from elaborate-variable-infer
            (values core type)))))
    (let ((unique (lookup-unique-constructor state name)))
      (when unique
        (multiple-value-bind (core type)
            (elaborate-unique-constructor-term
             state context name nil span node)
          (record-semantic-occurrence
           state :name name :span span
           :target-kind :constructor
           :target-id (unique-constructor-entry-unique-id unique)
           :type type
           :context context)
          (return-from elaborate-variable-infer (values core type)))))
    (let ((type-id (cdr (assoc name *builtin-type-names* :test #'string=))))
      (cond
        (type-id
         (let* ((core (make-core-global :id type-id :span span))
                (type (infer-core-term global-env context core)))
           (record-semantic-occurrence
            state :name name :span span
            :target-kind :type :target-id type-id :type type
            :context context)
           (values core type)))
        ((string= name "Type")
         (let* ((core (make-core-universe
                       :level (make-core-global :id "std:Z")
                       :span span))
                (type (infer-core-term global-env context core)))
           (record-semantic-occurrence
            state :name name :span span
            :target-kind :type :target-id "std:Type" :type type
            :context context)
           (values core type)))
        (t
         (let ((oracle-id
                 (cdr (assoc name *builtin-oracle-names* :test #'string=))))
           (if oracle-id
               (let* ((core (make-core-global :id oracle-id :span span))
                      (type (infer-core-term global-env context core)))
                 (record-semantic-occurrence
                  state :name name :span span
                  :target-kind :oracle :target-id oracle-id :type type
                  :context context)
                 (values core type))
               (multiple-value-bind (method-core method-type found)
                   (elaborate-method-reference state context name)
                 (if found
                     (progn
                       (record-semantic-occurrence
                        state :name name :span span
                        :target-kind :method :target-id name
                        :type method-type
                        :context context)
                       (values method-core method-type))
                     (if (poisoned-name-p state name)
                         (signal-poisoned-reference name)
                         (let ((suggestions
                                 (unknown-name-suggestions
                                  state context name)))
                           (elaborate-fail
                            :unknown-name
                            (if suggestions
                                (format nil "unknown name ~S (did you mean ~S?)"
                                        name (first suggestions))
                                (format nil "unknown name ~S" name))
                            node
                            :details (list :name name
                                           :suggestions suggestions)))))))))))))

(defun elaborate-literal-infer (state context node)
  (let* ((core (make-core-literal
                :kind (surface-literal-kind node)
                :value (elaborate-parse-literal-value node)
                :span (surface-span node)))
         (type (infer-core-term
                (elaboration-state-global-env state)
                context core)))
    (record-semantic-occurrence
     state :name (surface-literal-lexeme node)
     :span (surface-span node)
     :target-kind :literal
     :target-id (surface-literal-kind node)
     :type type
     :context context)
    (values core type)))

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
                        "recursive bindings are not supported"
                        key))
      (when (surface-binding-annotation key)
        (elaborate-fail :unsupported-field-annotation
                        "annotated record fields are not supported"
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
         (cur context)
         (specs nil))
    (dolist (binding bindings)
      (multiple-value-bind (core-value value-type)
          (elaborate-infer state cur (surface-binding-value binding))
        (let* ((name (surface-binding-name binding))
               (type-term (readback-value
                           value-type (kernel-context-depth cur)))
               (value-multiplicity
                 (core-expression-known-multiplicity state cur core-value))
               (relevance (if (mc-erased-type-p value-type)
                              :erased
                              :runtime))
               (binder (make-core-binder
                        :name name
                        :type type-term
                        :multiplicity (stored-multiplicity value-multiplicity)
                        :visibility :explicit
                        :relevance relevance
                        :span (surface-span binding))))
          (push (list binding binder core-value) specs)
          (setf cur
                (kernel-context-extend
                 cur name value-type
                 :multiplicity (stored-multiplicity value-multiplicity)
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
                            :multiplicity
                            (core-binder-multiplicity binder)
                            :relevance
                            (core-binder-relevance binder)
                            :span (surface-span binding))))
           (record-type-term
             (make-core-record-type
              :fields fields
              :span (surface-span node))))
      (values core
              (eval-core record-type-term
                         (kernel-env-for-context context)
                         global-env)))))

(defun elaborate-record-value-check-sequential
    (state context node expected-type bindings expected-fields
     &key prebuilt-values binder-names record-field-occurrences-p)
  (let* ((global-env (elaboration-state-global-env state))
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
                    (prebuilt (when prebuilt-values
                                (nth index prebuilt-values)))
                    (entry-span (if binding
                                    (surface-span binding)
                                    (and prebuilt (core-term-span prebuilt))))
                    (name (core-field-name field))
                    (binder-name (if binder-names
                                     (nth index binder-names)
                                     name))
                    (core-value
                      (if prebuilt
                          (let ((actual-type
                                  (infer-core-term global-env cur prebuilt)))
                            (ensure-elaborate-type-compatible
                             state actual-type domain cur
                             current-depth entry-span node)
                            prebuilt)
                          (progn
                            (when record-field-occurrences-p
                              (record-semantic-occurrence
                               state
                               :name name
                               :span (prefix-span (surface-span binding)
                                                  (length name))
                               :target-kind :field
                               :target-id name
                               :type domain
                               :multiplicity
                               (core-effective-field-multiplicity field)
                               :definition-span (core-field-span field)
                               :context cur))
                            (elaborate-check
                             state cur
                             (surface-binding-value binding)
                             domain))))
                    (binder (make-core-binder
                             :name binder-name
                             :type type-term
                             :multiplicity (core-field-multiplicity field)
                             :visibility :explicit
                             :relevance relevance
                             :span entry-span))
                    (prior-value
                      (safe-evaluate-core-in-env state
                       core-value
                       (semantic-env-extend
                        (kernel-env-for-context context)
                        prior-values)
                       global-env)))
               (push (list name entry-span binder core-value) specs)
               (setf prior-values
                     (append prior-values (list prior-value))
                     cur
                     (kernel-context-extend
                      cur binder-name domain
                      :multiplicity (core-field-multiplicity field)
                      :relevance relevance
                      :span entry-span))))
    (let* ((specs (nreverse specs))
           (count (length specs))
           (entries
             (loop for spec in specs
                   for index from 0
                   collect (make-core-record-entry
                            :name (first spec)
                            :value (make-core-var
                                    :index (- count 1 index)
                                    :span (second spec))
                            :span (second spec))))
           (record-core
             (make-core-record-value
              :entries entries
              :span (surface-span node)))
           (body record-core))
      (dolist (spec (reverse specs) body)
        (setf body
              (make-core-let
               :binder (third spec)
               :value (fourth spec)
               :body body
               :span (second spec)))))))

(defun record-update-validate-overrides
    (overrides expected-fields expected-type)
  (let ((expected-names (mapcar #'core-field-name expected-fields))
        (seen nil)
        (table (make-hash-table :test #'equal)))
    (dolist (binding overrides)
      (unless (surface-binding-p binding)
        (elaborate-fail :unsupported-syntax
                        "record update entries must be bindings"
                        binding))
      (when (surface-binding-recursive-p binding)
        (elaborate-fail :unsupported-recursive-definition
                        "recursive bindings are not supported"
                        binding))
      (when (surface-binding-annotation binding)
        (elaborate-fail :unsupported-field-annotation
                        "annotated record update fields are not supported"
                        binding))
      (let ((name (surface-binding-name binding)))
        (when (member name seen :test #'equal)
          (elaborate-fail :duplicate-field
                          (format nil "duplicate record field ~S" name)
                          binding))
        (unless (member name expected-names :test #'equal)
          (elaborate-fail :record-field-mismatch
                          (format nil "record type has no field ~S" name)
                          binding
                          :expected expected-type
                          :details
                          (list :expected-fields expected-names
                                :actual-fields
                                (mapcar #'surface-binding-name overrides))))
        (push name seen)
        (setf (gethash name table) binding)))
    table))

(defun elaborate-record-update-expand
    (state context node base-core base-type)
  (let ((forced-base-type (force-semantic-value base-type)))
    (unless (sem-record-type-p forced-base-type)
      (elaborate-fail :not-a-record
                      "record spread base does not have a record type"
                      (surface-record-update-base node)
                      :actual forced-base-type))
    (let* ((expected-fields
             (core-record-type-fields
              (sem-record-type-term forced-base-type)))
           (overrides (surface-record-update-updates node))
           (override-table
             (record-update-validate-overrides
              overrides expected-fields forced-base-type))
           (base-span (surface-span (surface-record-update-base node)))
           (base-name "$record_base")
           (base-type-term
             (readback-value forced-base-type (kernel-context-depth context)))
           (base-mult
             (core-expression-known-multiplicity state context base-core))
           (base-relevance
             (if (mc-erased-type-p forced-base-type) :erased :runtime))
           (base-binder
             (make-core-binder
              :name base-name
              :type base-type-term
              :multiplicity (stored-multiplicity base-mult)
              :visibility :explicit
              :relevance base-relevance
              :span base-span))
           (base-context
             (kernel-context-extend
              context base-name forced-base-type
              :multiplicity (stored-multiplicity base-mult)
              :relevance base-relevance
              :span base-span))
           (field-bindings nil)
           (prebuilt-values nil)
           (binder-names nil))
      (loop for field in expected-fields
            for index from 0
            for name = (core-field-name field)
            for override = (gethash name override-table)
            do (push override field-bindings)
               (push (unless override
                       (make-core-projection
                        :object (make-core-var :index index :span base-span)
                        :key name
                        :span base-span))
                     prebuilt-values)
               (push (format nil "$record_field~D" index) binder-names))
      (let* ((inner-core
               (elaborate-record-value-check-sequential
                state base-context node forced-base-type
                (nreverse field-bindings) expected-fields
                :prebuilt-values (nreverse prebuilt-values)
                :binder-names (nreverse binder-names)
                :record-field-occurrences-p t))
             (full-core
               (make-core-let
                :binder base-binder
                :value base-core
                :body inner-core
                :span (surface-span node))))
        (values full-core forced-base-type)))))

(defun elaborate-record-update-infer (state context node)
  (multiple-value-bind (base-core base-type)
      (elaborate-infer state context (surface-record-update-base node))
    (elaborate-record-update-expand state context node base-core base-type)))

(defun elaborate-record-update-check (state context node expected-type)
  (let ((forced-expected (force-semantic-value expected-type)))
    (if (sem-record-type-p forced-expected)
        (let ((base-core
                (elaborate-check
                 state context
                 (surface-record-update-base node)
                 forced-expected)))
          (values
           (elaborate-record-update-expand
            state context node base-core forced-expected)))
        (multiple-value-bind (core actual)
            (elaborate-record-update-infer state context node)
          (ensure-elaborate-type-compatible
           state actual expected-type context
           (kernel-context-depth context)
           (surface-span node) node)
          core))))

(defun elaborate-record-value-check (state context node expected-type)
  (let* ((bindings (record-value-bindings node))
         (expected-fields
           (core-record-type-fields
            (sem-record-type-term expected-type))))
    (unless (= (length bindings) (length expected-fields))
      (elaborate-fail :record-field-mismatch
                      "record value field count does not match record type"
                      node
                      :expected expected-type
                      :details
                      (list :expected-fields
                            (mapcar #'core-field-name expected-fields)
                            :actual-fields
                            (mapcar #'surface-binding-name bindings))))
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
     state context node expected-type bindings expected-fields
     :record-field-occurrences-p t)))

(defun safe-evaluate-core-in-env (state core env global-env)
  (handler-case
      (eval-core core env global-env)
    (core-eval-error ()
      (make-sem-neutral-var
       (- (incf (elaboration-state-fallback-counter state)))))))

(defun safe-elaborate-evaluate-core (state core context global-env)
  (safe-evaluate-core-in-env
   state core (kernel-env-for-context context) global-env))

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
      (let ((cur-core core-function)
            (cur-type function-type)
            (arg-index 0)
            (total-user-binders 0))
        (loop while (pi-group-implicit-p cur-type)
              do (let ((binders
                         (core-pi-group-binders
                          (sem-pi-group-term cur-type)))
                       (prior-values nil)
                       (core-arguments nil))
                   (dolist (binder binders)
                     (let ((domain
                             (instantiate-pi-domain cur-type prior-values)))
                       (if (and (null (core-binder-role binder))
                                (< arg-index argument-count))
                           (let ((argument
                                   (nth arg-index surface-arguments)))
                             (incf arg-index)
                             (when (null (core-binder-role binder))
                               (incf total-user-binders))
                             (let ((core-argument
                                     (elaborate-check
                                      state context argument domain)))
                               (push core-argument core-arguments)
                               (resolve-ready-constraints state)
                               (setf prior-values
                                     (append prior-values
                                             (list
                                              (safe-elaborate-evaluate-core state
                                               core-argument context
                                               global-env))))))
                           (progn
                             (when (null (core-binder-role binder))
                               (incf total-user-binders))
                             (multiple-value-bind (meta-core meta-value)
                                 (elaborate-implicit-binder-meta
                                  state context cur-type binder
                                  prior-values (surface-span node))
                               (push meta-core core-arguments)
                               (setf prior-values
                                     (append prior-values
                                             (list meta-value))))))))
                   (setf cur-core
                         (make-core-app-group
                          :function cur-core
                          :arguments (nreverse core-arguments)
                          :span (surface-span node))
                         cur-type
                         (instantiate-pi-result cur-type prior-values))))
        (unless (= arg-index argument-count)
          (elaborate-fail
           :arity-mismatch
           (format nil
                   "too many implicit arguments: expected at most ~D, got ~D"
                   total-user-binders argument-count)
           node))
        (values cur-core cur-type)))))

(defun surface-special-name-free-p (state context name)
  (and (null (nth-value 1 (elaborate-context-lookup context name)))
       (null (lookup-surface-global
              (elaboration-state-names state) name))
       (null (lookup-unique-constructor state name))))

(defun strip-binder-names-from-sexpr (sexpr)
  (cond
    ((atom sexpr) sexpr)
    ((and (consp sexpr) (eq (first sexpr) :binder))
     (list :binder nil
           (strip-binder-names-from-sexpr (third sexpr))
           (fourth sexpr)
           (fifth sexpr)
           (sixth sexpr)))
    ((and (consp sexpr) (eq (first sexpr) :rec-entry))
     (list :rec-entry
           (second sexpr)
           (strip-binder-names-from-sexpr (third sexpr))
           (strip-binder-names-from-sexpr (fourth sexpr))))
    (t (mapcar #'strip-binder-names-from-sexpr sexpr))))

(defun core-term-same-shape-p (left right)
  (equal (core-term->canonical-sexpr left :strip-names t :allow-meta t)
         (core-term->canonical-sexpr right :strip-names t :allow-meta t)))

(defun core-abstract-subterm (term target-core depth)
  (labels
      ((rec (node current-depth)
         (if (core-term-same-shape-p
              node (core-shift target-core current-depth 0))
             (values (make-core-var :index current-depth
                                    :span (core-term-span node))
                     t)
             (etypecase node
               (core-var
                (let ((index (core-var-index node)))
                  (values
                   (make-core-var
                    :index (if (>= index current-depth)
                               (1+ index)
                               index)
                    :span (core-var-span node))
                   nil)))
               (core-global node)
               (core-literal node)
               (core-meta node)
               (core-universe
                (multiple-value-bind (level replaced)
                    (rec (core-universe-level node) current-depth)
                  (values
                   (make-core-universe :level level
                                       :span (core-universe-span node))
                   replaced)))
               (core-pi-group
                (multiple-value-bind (binders final-depth replaced)
                    (rec-binders (core-pi-group-binders node)
                                 current-depth)
                  (multiple-value-bind (result result-replaced)
                      (rec (core-pi-group-result node) final-depth)
                    (values
                     (make-core-pi-group
                      :binders binders
                      :result result
                      :total-p (core-pi-group-total-p node)
                      :result-relevance
                      (core-pi-group-result-relevance node)
                      :result-multiplicity
                      (core-pi-group-result-multiplicity node)
                      :multiplicity (core-pi-group-multiplicity node)
                      :span (core-pi-group-span node))
                     (or replaced result-replaced)))))
               (core-lam-group
                (multiple-value-bind (binders final-depth replaced)
                    (rec-binders (core-lam-group-binders node)
                                 current-depth)
                  (multiple-value-bind (body body-replaced)
                      (rec (core-lam-group-body node) final-depth)
                    (values
                     (make-core-lam-group
                      :binders binders
                      :body body
                      :span (core-lam-group-span node))
                     (or replaced body-replaced)))))
               (core-app-group
                (multiple-value-bind (function f-replaced)
                    (rec (core-app-group-function node) current-depth)
                  (multiple-value-bind (arguments a-replaced)
                      (rec-list (core-app-group-arguments node)
                                current-depth)
                    (values
                     (make-core-app-group
                      :function function
                      :arguments arguments
                      :span (core-app-group-span node))
                     (or f-replaced a-replaced)))))
               (core-record-type
                (multiple-value-bind (fields final-depth replaced)
                    (rec-fields (core-record-type-fields node)
                                current-depth)
                  (declare (ignore final-depth))
                  (values
                   (make-core-record-type
                    :fields fields
                    :span (core-record-type-span node))
                   replaced)))
               (core-record-value
                (multiple-value-bind (entries replaced)
                    (rec-entries (core-record-value-entries node)
                                 current-depth)
                  (values
                   (make-core-record-value
                    :entries entries
                    :span (core-record-value-span node))
                   replaced)))
               (core-projection
                (multiple-value-bind (object replaced)
                    (rec (core-projection-object node) current-depth)
                  (values
                   (make-core-projection
                    :object object
                    :key (core-projection-key node)
                    :span (core-projection-span node))
                   replaced)))
               (core-let
                (multiple-value-bind (binder binders-replaced)
                    (rec-binder (core-let-binder node) current-depth)
                  (multiple-value-bind (value value-replaced)
                      (rec (core-let-value node) current-depth)
                    (multiple-value-bind (body body-replaced)
                        (rec (core-let-body node) (1+ current-depth))
                      (values
                       (make-core-let
                        :binder binder
                        :value value
                        :body body
                        :span (core-let-span node))
                       (or binders-replaced value-replaced
                           body-replaced))))))
               (core-constructor-spec
                (multiple-value-bind (payloads payloads-replaced)
                    (rec-list (core-constructor-spec-payload-types node)
                              current-depth)
                  (multiple-value-bind (proof-binders proofs-replaced)
                      (if (core-constructor-spec-proof-binders node)
                          (rec-binders (core-constructor-spec-proof-binders node)
                                       (+ current-depth (length payloads)))
                          (values nil nil))
                    (values
                     (make-core-constructor-spec
                      :name (core-constructor-spec-name node)
                      :payload-types payloads
                      :payload-multiplicities
                      (copy-list
                       (core-constructor-spec-payload-multiplicities node))
                      :payload-names
                      (copy-list
                       (core-constructor-spec-payload-names node))
                      :proof-binders proof-binders
                      :unique-id (core-constructor-spec-unique-id node)
                      :span (core-constructor-spec-span node))
                     (or payloads-replaced proofs-replaced)))))
               (core-choice
                (multiple-value-bind (constructors replaced)
                    (rec-list (core-choice-constructors node)
                              current-depth)
                  (values
                   (make-core-choice
                    :constructors constructors
                    :nominal-id (core-choice-nominal-id node)
                    :span (core-choice-span node))
                   replaced)))
               (core-constructor
                (multiple-value-bind (owner o-replaced)
                    (rec (core-constructor-owner node) current-depth)
                  (multiple-value-bind (arguments a-replaced)
                      (rec-list (core-constructor-arguments node)
                                current-depth)
                    (values
                     (make-core-constructor
                      :owner owner
                      :name (core-constructor-name node)
                      :unique-id (core-constructor-unique-id node)
                      :arguments arguments
                      :span (core-constructor-span node))
                     (or o-replaced a-replaced)))))
               (core-case-alternative
                (multiple-value-bind (index-binders index-depth ib-replaced)
                    (rec-binders (core-case-alternative-index-binders node)
                                 current-depth)
                  (multiple-value-bind (binders final-depth replaced)
                      (rec-binders (core-case-alternative-binders node)
                                   index-depth)
                    (multiple-value-bind (body body-replaced)
                        (rec (core-case-alternative-body node)
                             final-depth)
                      (values
                       (make-core-case-alternative
                        :constructor-name
                        (core-case-alternative-constructor-name node)
                        :constructor-unique-id
                        (core-case-alternative-constructor-unique-id node)
                        :binders binders
                        :index-binders index-binders
                        :refinements
                        (core-case-alternative-refinements node)
                        :impossible-p
                        (core-case-alternative-impossible-p node)
                        :body body
                        :span (core-case-alternative-span node))
                       (or ib-replaced replaced body-replaced))))))
               (core-case
                (multiple-value-bind (scrutinee s-replaced)
                    (rec (core-case-scrutinee node) current-depth)
                  (multiple-value-bind (scrutinee-type st-replaced)
                      (rec (core-case-scrutinee-type node) current-depth)
                    (multiple-value-bind (result-type rt-replaced)
                        (rec (core-case-result-type node) current-depth)
                      (multiple-value-bind (motive m-replaced)
                          (if (core-case-motive node)
                              (rec (core-case-motive node) current-depth)
                              (values nil nil))
                        (multiple-value-bind (alternatives al-replaced)
                            (rec-list (core-case-alternatives node)
                                      current-depth)
                          (values
                           (make-core-case
                            :scrutinee scrutinee
                            :scrutinee-type scrutinee-type
                            :result-type result-type
                            :motive motive
                            :alternatives alternatives
                            :span (core-case-span node))
                           (or s-replaced st-replaced rt-replaced
                               m-replaced al-replaced))))))))
               (core-rec-entry
                (multiple-value-bind (type type-replaced)
                    (rec (core-rec-entry-type node) current-depth)
                  (multiple-value-bind (body body-replaced)
                      (rec (core-rec-entry-body node) current-depth)
                    (values
                     (make-core-rec-entry
                      :name (core-rec-entry-name node)
                      :type type
                      :body body
                      :span (core-rec-entry-span node))
                     (or type-replaced body-replaced)))))
               (core-rec-group
                (let ((entries (core-rec-group-entries node)))
                  (multiple-value-bind (types types-replaced)
                      (rec-list (mapcar #'core-rec-entry-type entries)
                                current-depth)
                    (multiple-value-bind (bodies bodies-replaced)
                        (rec-list (mapcar #'core-rec-entry-body entries)
                                  (+ current-depth (length entries)))
                      (values
                       (make-core-rec-group
                        :entries
                        (loop for entry in entries
                              for type in types
                              for body in bodies
                              collect
                              (make-core-rec-entry
                               :name (core-rec-entry-name entry)
                               :type type
                               :body body
                               :span (core-rec-entry-span entry)))
                        :span (core-rec-group-span node))
                       (or types-replaced bodies-replaced))))))
               (core-newtype
                (multiple-value-bind (underlying replaced)
                    (rec (core-newtype-underlying node) current-depth)
                  (values
                   (make-core-newtype
                    :nominal-id (core-newtype-nominal-id node)
                    :underlying underlying
                    :span (core-newtype-span node))
                   replaced)))
               (core-coerce
                (multiple-value-bind (inner replaced)
                    (rec (core-coerce-term node) current-depth)
                  (multiple-value-bind (type type-replaced)
                      (rec (core-coerce-type node) current-depth)
                    (values
                     (make-core-coerce
                      :term inner
                      :type type
                      :span (core-coerce-span node))
                     (or replaced type-replaced)))))
               (core-multiplicity
                (multiple-value-bind (type replaced)
                    (rec (core-multiplicity-type node) current-depth)
                  (values
                   (make-core-multiplicity
                    :kind (core-multiplicity-kind node)
                    :type type
                    :span (core-multiplicity-span node))
                   replaced)))
               (core-refl
                (multiple-value-bind (type t-replaced)
                    (rec (core-refl-type node) current-depth)
                  (multiple-value-bind (value v-replaced)
                      (rec (core-refl-value node) current-depth)
                    (values
                     (make-core-refl
                      :type type :value value
                      :span (core-refl-span node))
                     (or t-replaced v-replaced)))))
               (core-rewrite
                (multiple-value-bind (motive m-replaced)
                    (rec (core-rewrite-motive node) current-depth)
                  (multiple-value-bind (proof p-replaced)
                      (rec (core-rewrite-proof node) current-depth)
                    (multiple-value-bind (value v-replaced)
                        (rec (core-rewrite-value node) current-depth)
                      (values
                       (make-core-rewrite
                        :motive motive :proof proof :value value
                        :span (core-rewrite-span node))
                       (or m-replaced p-replaced v-replaced))))))
               (core-acc
                (let ((types nil)
                      (indices nil)
                      (t-replaced nil)
                      (i-replaced nil))
                  (dolist (type-term (core-acc-types node))
                    (multiple-value-bind (zonked rep) (rec type-term current-depth)
                      (push zonked types)
                      (when rep (setf t-replaced t))))
                  (multiple-value-bind (relation r-replaced)
                      (rec (core-acc-relation node) current-depth)
                    (dolist (index-term (core-acc-indices node))
                      (multiple-value-bind (zonked rep) (rec index-term current-depth)
                        (push zonked indices)
                        (when rep (setf i-replaced t))))
                    (values
                     (make-core-acc
                      :types (nreverse types)
                      :relation relation
                      :indices (nreverse indices)
                      :span (core-acc-span node))
                     (or t-replaced r-replaced i-replaced)))))
               (core-acc-intro
                (let ((types nil)
                      (indices nil)
                      (t-replaced nil)
                      (i-replaced nil))
                  (dolist (type-term (core-acc-intro-types node))
                    (multiple-value-bind (zonked rep) (rec type-term current-depth)
                      (push zonked types)
                      (when rep (setf t-replaced t))))
                  (multiple-value-bind (relation r-replaced)
                      (rec (core-acc-intro-relation node) current-depth)
                    (dolist (index-term (core-acc-intro-indices node))
                      (multiple-value-bind (zonked rep) (rec index-term current-depth)
                        (push zonked indices)
                        (when rep (setf i-replaced t))))
                    (multiple-value-bind (below b-replaced)
                        (rec (core-acc-intro-below node) current-depth)
                      (values
                       (make-core-acc-intro
                        :types (nreverse types)
                        :relation relation
                        :indices (nreverse indices)
                        :below below
                        :span (core-acc-intro-span node))
                       (or t-replaced r-replaced i-replaced b-replaced))))))
               (core-wf-rec
                (multiple-value-bind (evidence e-replaced)
                    (rec (core-wf-rec-evidence node) current-depth)
                  (multiple-value-bind (step s-replaced)
                      (rec (core-wf-rec-step node) current-depth)
                    (let ((indices nil)
                          (i-replaced nil))
                      (dolist (index-term (core-wf-rec-indices node))
                        (multiple-value-bind (zonked rep) (rec index-term current-depth)
                          (push zonked indices)
                          (when rep (setf i-replaced t))))
                      (values
                       (make-core-wf-rec
                        :evidence evidence
                        :step step
                        :indices (nreverse indices)
                        :span (core-wf-rec-span node))
                       (or e-replaced s-replaced i-replaced)))))))))
       (rec-binder (binder current-depth)
         (multiple-value-bind (type replaced)
             (rec (core-binder-type binder) current-depth)
           (let ((copy (copy-core-binder binder)))
             (setf (core-binder-type copy) type)
             (values copy replaced))))
       (rec-binders (binders current-depth)
         (let ((current current-depth)
               (result nil)
               (replaced nil))
           (dolist (binder binders)
             (multiple-value-bind (copy binder-replaced)
                 (rec-binder binder current)
               (push copy result)
               (setf replaced (or replaced binder-replaced))
               (incf current)))
           (values (nreverse result) current replaced)))
       (rec-field (field current-depth)
         (multiple-value-bind (type replaced)
             (rec (core-field-type field) current-depth)
           (let ((copy (copy-core-field field)))
             (setf (core-field-type copy) type)
             (values copy replaced))))
       (rec-fields (fields current-depth)
         (let ((current current-depth)
               (result nil)
               (replaced nil))
           (dolist (field fields)
             (multiple-value-bind (copy field-replaced)
                 (rec-field field current)
               (push copy result)
               (setf replaced (or replaced field-replaced))
               (incf current)))
           (values (nreverse result) current replaced)))
       (rec-entry (entry current-depth)
         (multiple-value-bind (value replaced)
             (rec (core-record-entry-value entry) current-depth)
           (values
            (make-core-record-entry
             :name (core-record-entry-name entry)
             :value value
             :span (core-record-entry-span entry))
            replaced)))
       (rec-entries (entries current-depth)
         (let ((result nil) (replaced nil))
           (dolist (entry entries)
             (multiple-value-bind (copy entry-replaced)
                 (rec-entry entry current-depth)
               (push copy result)
               (setf replaced (or replaced entry-replaced))))
           (values (nreverse result) replaced)))
       (rec-list (items current-depth)
         (let ((result nil) (replaced nil))
           (dolist (item items)
             (multiple-value-bind (copy item-replaced)
                 (rec item current-depth)
               (push copy result)
               (setf replaced (or replaced item-replaced))))
           (values (nreverse result) replaced))))
    (rec term depth)))

(defun abstract-rewrite-motive
    (state context expected-core target-core domain depth span)
  (declare (ignore state context))
  (multiple-value-bind (body replaced-p)
      (core-abstract-subterm expected-core target-core 0)
    (when replaced-p
      (let ((binder
              (make-core-binder
               :name "$rewrite"
               :type (readback-value domain depth)
               :multiplicity :default
               :visibility :explicit
               :relevance :runtime
               :span span)))
        (values
         (make-core-lam-group
          :binders (list binder)
          :body body
          :span span)
         t)))))

(defun make-constant-motive-lambda
    (expected-core domain depth span)
  (let ((binder
          (make-core-binder
           :name "$rewrite"
           :type (readback-value domain depth)
           :multiplicity :default
           :visibility :explicit
           :relevance :runtime
           :span span)))
    (make-core-lam-group
     :binders (list binder)
     :body (core-shift expected-core 1 0)
     :span span)))

(defun make-core-sym-proof (proof-core proof-type depth span)
  (let* ((domain (sem-equal-type-type proof-type))
         (left (sem-equal-type-left proof-type))
         (right (sem-equal-type-right proof-type))
         (domain-core (readback-value domain depth))
         (left-core (readback-value left depth))
         (right-core (readback-value right depth))
         (implicit-application
           (make-core-app-group
            :function (make-core-global :id "std:sym" :span span)
            :arguments (list domain-core left-core right-core)
            :span span)))
    (make-core-app-group
     :function implicit-application
     :arguments (list proof-core)
     :span span)))

(defun split-rewrite-application (surface)
  (when (and (surface-application-p surface)
             (surface-variable-p (surface-application-function surface)))
    (let ((name (surface-variable-name
                 (surface-application-function surface))))
      (when (string= name "rewrite")
        (let ((arguments (surface-application-arguments surface)))
          (when (= (length arguments) 2)
            (values (first arguments) (second arguments) t)))))))

(defun elaborate-refl-check (state context node expected-type)
  (let ((forced (force-semantic-value expected-type)))
    (unless (sem-equal-type-p forced)
      (elaborate-fail
       :type-mismatch
       "Refl requires an equality expected type"
       node
       :expected expected-type))
    (let* ((domain (sem-equal-type-type forced))
           (left (sem-equal-type-left forced))
           (right (sem-equal-type-right forced))
           (depth (kernel-context-depth context)))
      (multiple-value-bind (ok reason)
          (unify-elab-values state left right context depth
                             (surface-span node)
                             :type domain)
        (unless ok
          (elaborate-fail
           :type-mismatch
           "Refl requires definitionally equal endpoints"
           node
           :expected expected-type
           :details (list :reason reason))))
      (make-core-refl
       :type (readback-value (sem-equal-type-type forced) depth)
       :value (readback-value left depth)
       :span (surface-span node)))))

(defun elaborate-rewrite-check (state context node proof-surface value-surface
                                expected-type span)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context)))
    (multiple-value-bind (proof-core proof-type)
        (elaborate-infer state context proof-surface)
      (let ((forced-proof (force-semantic-value proof-type)))
        (unless (sem-equal-type-p forced-proof)
          (elaborate-fail
           :not-an-equality
           "rewrite proof does not have an equality type"
           proof-surface
           :actual forced-proof))
        (let* ((domain (sem-equal-type-type forced-proof))
               (left (sem-equal-type-left forced-proof))
               (right (sem-equal-type-right forced-proof))
               (expected-core (readback-value expected-type depth))
               (left-core (readback-value left depth))
               (right-core (readback-value right depth)))
          (flet ((candidate-works-p (motive-core result-role result-value
                                                  argument-value)
                   (let* ((motive-value
                            (eval-core motive-core
                                       (kernel-env-for-context context)
                                       global-env))
                          (motive-result
                            (apply-semantic-function
                             motive-value (list result-value)))
                          (argument-type
                            (apply-semantic-function
                             motive-value (list argument-value))))
                     (multiple-value-bind (expected-ok expected-reason)
                         (convert-type motive-result expected-type)
                       (declare (ignore expected-reason))
                       (when expected-ok
                         (multiple-value-bind (arg-ok arg-reason)
                             (convert-type argument-type
                                           (if (eq result-role :forward)
                                               argument-type
                                               argument-type))
                           (declare (ignore arg-ok arg-reason)))
                         (values t motive-core argument-type))))))
            (multiple-value-bind (motive replaced)
                (abstract-rewrite-motive
                 state context expected-core right-core domain depth span)
              (declare (ignore replaced))
              (when motive
                (let* ((motive-value
                         (eval-core motive
                                    (kernel-env-for-context context)
                                    global-env))
                       (motive-y
                         (apply-semantic-function motive-value (list right)))
                       (motive-x
                         (apply-semantic-function motive-value (list left))))
                  (multiple-value-bind (ok reason)
                      (convert-type motive-y expected-type)
                    (declare (ignore reason))
                    (when ok
                      (let ((value-core
                              (elaborate-check state context value-surface
                                               motive-x)))
                        (return-from elaborate-rewrite-check
                          (make-core-rewrite
                           :motive motive
                           :proof proof-core
                           :value value-core
                           :span span))))))))
            (multiple-value-bind (motive replaced)
                (abstract-rewrite-motive
                 state context expected-core left-core domain depth span)
              (declare (ignore replaced))
              (when motive
                (let* ((motive-value
                         (eval-core motive
                                    (kernel-env-for-context context)
                                    global-env))
                       (motive-x
                         (apply-semantic-function motive-value (list left)))
                       (motive-y
                         (apply-semantic-function motive-value (list right))))
                  (multiple-value-bind (ok reason)
                      (convert-type motive-x expected-type)
                    (declare (ignore reason))
                    (when ok
                      (let* ((sym-proof
                               (make-core-sym-proof
                                proof-core forced-proof depth span))
                             (value-core
                               (elaborate-check state context value-surface
                                                motive-y)))
                        (return-from elaborate-rewrite-check
                          (make-core-rewrite
                           :motive motive
                           :proof sym-proof
                           :value value-core
                           :span span))))))))
            (let* ((motive
                     (make-constant-motive-lambda
                      expected-core domain depth span))
                   (value-core
                     (elaborate-check state context value-surface
                                      expected-type)))
              (return-from elaborate-rewrite-check
                (make-core-rewrite
                 :motive motive
                 :proof proof-core
                 :value value-core
                 :span span)))
            (elaborate-fail
             :cannot-infer-rewrite-motive
             "could not infer a rewrite motive from the expected type"
             node
             :expected expected-type)))))))

(defun elaborate-rewrite-infer (state context proof-surface value-surface span)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context)))
    (multiple-value-bind (proof-core proof-type)
        (elaborate-infer state context proof-surface)
      (let ((forced-proof (force-semantic-value proof-type)))
        (unless (sem-equal-type-p forced-proof)
          (elaborate-fail
           :not-an-equality
           "rewrite proof does not have an equality type"
           proof-surface
           :actual forced-proof))
        (let* ((domain (sem-equal-type-type forced-proof))
               (left (sem-equal-type-left forced-proof))
               (right (sem-equal-type-right forced-proof))
               (left-core (readback-value left depth)))
          (multiple-value-bind (value-core value-type)
              (elaborate-infer state context value-surface)
            (let* ((value-type-core (readback-value value-type depth))
                   (motive
                     (multiple-value-bind (motive replaced)
                         (abstract-rewrite-motive
                          state context value-type-core left-core
                          domain depth span)
                       (if (and motive replaced)
                           motive
                           (make-constant-motive-lambda
                            value-type-core domain depth span))))
                   (motive-value
                     (eval-core motive
                                (kernel-env-for-context context)
                                global-env))
                   (left-type (apply-semantic-function
                               motive-value (list left))))
              (multiple-value-bind (ok reason)
                  (convert-type left-type value-type)
                (declare (ignore reason))
                (when ok
                  (return-from elaborate-rewrite-infer
                    (values
                     (make-core-rewrite
                      :motive motive
                      :proof proof-core
                      :value value-core
                      :span span)
                     (apply-semantic-function
                      motive-value (list right))))))))
          (elaborate-fail
           :cannot-infer-rewrite-motive
           "could not infer a rewrite motive" nil
           :span span))))))

(defun elaborate-acc-type-core
    (state context node type-surfaces relation-surface index-surfaces span)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (arity (length index-surfaces)))
    (unless (plusp arity)
      (elaborate-fail :arity-mismatch
                      "Acc requires a relation and at least one index"
                      node))
    (multiple-value-bind (relation-core relation-type)
        (elaborate-infer state context relation-surface)
      (let ((forced-relation-type (force-semantic-value relation-type)))
        (unless (sem-pi-group-p forced-relation-type)
          (elaborate-fail
           :invalid-acc-relation
           "Acc relation must have a function type"
           relation-surface
           :actual forced-relation-type))
        (let* ((binders (core-pi-group-binders
                          (sem-pi-group-term forced-relation-type))))
          (unless (= (length binders) (* 2 arity))
            (elaborate-fail
             :invalid-acc-relation
             (format nil "Acc relation must take ~D arguments" (* 2 arity))
             relation-surface))
          (let ((inferred-domains nil)
                (prior nil))
            (loop for i from 0 below arity
                  do (let ((dom (instantiate-pi-domain forced-relation-type prior)))
                       (push dom inferred-domains)
                       (setf prior (append prior
                                           (list (make-sem-neutral-var (+ depth i)))))))
            (setf inferred-domains (nreverse inferred-domains))
            (let ((type-cores nil)
                  (domains nil))
              (if type-surfaces
                  (progn
                    (unless (= (length type-surfaces) arity)
                      (elaborate-fail
                       :arity-mismatch
                       (format nil "Acc expects ~D implicit type argument~:P" arity)
                       node))
                    (dolist (type-surface type-surfaces)
                      (multiple-value-bind (tc dom)
                          (elaborate-surface-type state context type-surface)
                        (push tc type-cores)
                        (push dom domains)))
                    (setf type-cores (nreverse type-cores)
                          domains (nreverse domains)))
                  (setf type-cores (mapcar (lambda (dom)
                                             (readback-value dom depth))
                                           inferred-domains)
                        domains inferred-domains))
              (let ((index-cores
                      (loop for index-surface in index-surfaces
                            for domain in domains
                            collect (elaborate-check state context
                                                     index-surface domain))))
                (let ((core (make-core-acc
                             :types type-cores
                             :relation relation-core
                             :indices index-cores
                             :span span)))
                  (values core
                          (infer-core-term global-env context core)))))))))))

(defun make-acc-below-type
    (state context domains relation indices depth span)
  (declare (ignore state))
  (let* ((arity (length domains))
         (y-binders
           (loop for domain in domains
                 for i from 0
                 collect (make-core-binder
                          :name (if (= arity 1)
                                    "$acc-y"
                                    (format nil "$acc-y~D" i))
                          :type (readback-value domain (+ depth i))
                          :multiplicity :default
                          :visibility :explicit
                          :relevance :runtime
                          :span span)))
         (y-values
           (loop for i from 0 below arity
                 collect (make-sem-neutral-var (+ depth i))))
         (relation-result
           (handler-case
               (apply-semantic-function relation (append y-values indices))
             (core-eval-error (condition)
               (elaborate-fail :invalid-acc-relation
                               (core-eval-error-message condition)
                               nil :span span))))
         (binder-proof
           (make-core-binder
            :name "$acc-proof"
            :type (readback-value relation-result (+ depth arity))
            :multiplicity :default
            :visibility :explicit
            :relevance :erased
            :span span))
         (result-type
           (make-sem-acc-type
            :types domains
            :relation relation
            :indices y-values
            :term nil
            :span span)))
    (make-core-pi-group
     :binders (append y-binders (list binder-proof))
     :result (readback-value result-type (+ depth arity 1))
     :total-p t
     :span span)))

(defun elaborate-acc-intro-check
    (state context node below-surface expected-type span)
  (let* ((global-env (elaboration-state-global-env state))
         (forced (force-semantic-value expected-type))
         (depth (kernel-context-depth context)))
    (unless (sem-acc-type-p forced)
      (elaborate-fail
       :type-mismatch
       "AccIntro requires an Acc expected type"
       node
       :expected expected-type))
    (let* ((domains (sem-acc-type-types forced))
           (relation (sem-acc-type-relation forced))
           (indices (sem-acc-type-indices forced))
           (below-type-core
             (make-acc-below-type
              state context domains relation indices depth span))
           (below-type
             (kernel-evaluate-type global-env context below-type-core))
           (below-core
             (elaborate-check state context below-surface below-type))
           (core (make-core-acc-intro
                  :types (mapcar (lambda (d) (readback-value d depth)) domains)
                  :relation (readback-value relation depth)
                  :indices (mapcar (lambda (idx) (readback-value idx depth)) indices)
                  :below below-core
                  :span span)))
      (values core (infer-core-term global-env context core)))))

(defun elaborate-wf-rec-check
    (state context node wf-surface step-surface expected-type span)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (forced-expected (force-semantic-value expected-type)))
    (unless (sem-pi-group-p forced-expected)
      (elaborate-fail
       :type-mismatch
       "wfRec result must be a function type"
       node
       :expected expected-type))
    (multiple-value-bind (wf-core wf-type)
        (elaborate-infer state context wf-surface)
      (let ((forced-wf (force-semantic-value wf-type)))
        (unless (sem-pi-group-p forced-wf)
          (elaborate-fail
           :invalid-wf-rec
           "wfRec well-founded argument must be a function"
           wf-surface
           :actual forced-wf))
        (let* ((wf-binders
                 (core-pi-group-binders (sem-pi-group-term forced-wf)))
               (arity (length wf-binders))
               (domains nil)
               (x-probes nil))
          (unless (plusp arity)
            (elaborate-fail
             :invalid-wf-rec
             "wfRec well-founded argument must take at least one index argument"
             wf-surface))
          (loop for i from 0 below arity
                do (let ((dom (instantiate-pi-domain forced-wf x-probes)))
                     (push dom domains)
                     (setf x-probes
                           (append x-probes
                                   (list (make-sem-neutral-var (+ depth i)))))))
          (setf domains (nreverse domains))
          (let ((result-acc
                  (force-semantic-value
                   (instantiate-pi-result forced-wf x-probes))))
            (unless (sem-acc-type-p result-acc)
              (elaborate-fail
               :invalid-wf-rec
               "wfRec well-founded argument must return accessibility evidence"
               wf-surface
               :actual result-acc))
            (let* ((relation (sem-acc-type-relation result-acc))
                   (expected-binders
                     (core-pi-group-binders
                      (sem-pi-group-term forced-expected))))
              (unless (= arity (length expected-binders))
                (elaborate-fail
                 :type-mismatch
                 (format nil "wfRec result function must take ~D index argument~:P" arity)
                 node
                 :expected expected-type))
              (let ((expected-domains nil)
                    (expected-probes nil))
                (loop for i from 0 below arity
                      for domain in domains
                      do (let ((expected-domain
                                 (instantiate-pi-domain forced-expected expected-probes)))
                           (multiple-value-bind (ok reason)
                               (convert-type domain expected-domain)
                             (unless ok
                               (elaborate-fail
                                :type-mismatch
                                "wfRec expected result domain does not match indexed type"
                                node
                                :expected expected-domain
                                :actual domain
                                :details (list :reason reason))))
                           (push expected-domain expected-domains)
                           (setf expected-probes
                                 (append expected-probes
                                         (list (make-sem-neutral-var (+ depth i)))))))
                (setf expected-domains (nreverse expected-domains))
                (let* ((x-neutrals
                         (loop for i from 0 below arity
                               collect (make-sem-neutral-var (+ depth i))))
                       (y-neutrals
                         (loop for i from 0 below arity
                               collect (make-sem-neutral-var (+ depth arity i))))
                       (relation-yx
                         (handler-case
                             (apply-semantic-function
                              relation (append y-neutrals x-neutrals))
                           (core-eval-error (condition)
                             (elaborate-fail
                              :invalid-wf-rec
                              (core-eval-error-message condition)
                              nil :span span))))
                       (rec-y-binders
                         (loop for domain in domains
                               for i from 0
                               collect (make-core-binder
                                        :name (if (= arity 1)
                                                  "$wf-y"
                                                  (format nil "$wf-y~D" i))
                                        :type (readback-value domain (+ depth arity i))
                                        :multiplicity :default
                                        :visibility :explicit
                                        :relevance (if (sem-universe-p domain)
                                                       :erased
                                                       :runtime)
                                        :span span)))
                       (rec-type-term
                         (make-core-pi-group
                          :binders
                          (append
                           rec-y-binders
                           (list
                            (make-core-binder
                             :name "$wf-proof"
                             :type (readback-value relation-yx (+ depth (* 2 arity)))
                             :multiplicity :default
                             :visibility :explicit
                             :relevance :erased
                             :span span)))
                          :result
                          (readback-value
                           (instantiate-pi-result forced-expected y-neutrals)
                           (+ depth (* 2 arity) 1))
                          :total-p nil
                          :span span))
                       (step-x-binders
                         (loop for expected-domain in expected-domains
                               for i from 0
                               collect (make-core-binder
                                        :name (if (= arity 1)
                                                  "$wf-x"
                                                  (format nil "$wf-x~D" i))
                                        :type (readback-value expected-domain (+ depth i))
                                        :multiplicity :default
                                        :visibility :explicit
                                        :relevance (if (sem-universe-p expected-domain)
                                                       :erased
                                                       :runtime)
                                        :span span)))
                       (step-type-term
                         (make-core-pi-group
                          :binders
                          (append
                           step-x-binders
                           (list
                            (make-core-binder
                             :name "$wf-rec"
                             :type rec-type-term
                             :multiplicity :default
                             :visibility :explicit
                             :relevance :runtime
                             :span span)))
                          :result
                          (readback-value
                           (instantiate-pi-result forced-expected x-neutrals)
                           (+ depth arity 1))
                          :total-p t
                          :span span))
                       (step-type
                         (kernel-evaluate-type global-env context
                                               step-type-term))
                       (step-core
                         (elaborate-check state context step-surface
                                          step-type))
                       (outer-binders
                         (loop for expected-domain in expected-domains
                               for i from 0
                               collect (make-core-binder
                                        :name (if (= arity 1)
                                                  "$wf-index"
                                                  (format nil "$wf-index~D" i))
                                        :type (readback-value expected-domain (+ depth i))
                                        :multiplicity :default
                                        :visibility :explicit
                                        :relevance (if (sem-universe-p expected-domain)
                                                       :erased
                                                       :runtime)
                                        :span span)))
                       (index-vars
                         (loop for i from 0 below arity
                               collect (make-core-var :index (- arity 1 i)
                                                      :span span)))
                       (body
                         (make-core-wf-rec
                          :evidence
                          (make-core-app-group
                           :function (core-shift wf-core arity 0)
                           :arguments index-vars
                           :span span)
                          :step (core-shift step-core arity 0)
                          :indices index-vars
                          :span span)))
                  (make-core-lam-group
                   :binders outer-binders
                   :body body
                   :span span))))))))))

(defun elaborate-wf-rec-infer
    (state context wf-surface step-surface span)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context)))
    (multiple-value-bind (wf-core wf-type)
        (elaborate-infer state context wf-surface)
      (let ((forced-wf-type (force-semantic-value wf-type)))
        (unless (sem-pi-group-p forced-wf-type)
          (elaborate-fail
           :invalid-wf-rec
           "wfRec well-founded argument must be a function"
           wf-surface
           :actual forced-wf-type))
        (let* ((wf-binders
                 (core-pi-group-binders (sem-pi-group-term forced-wf-type)))
               (arity (length wf-binders))
               (domains nil)
               (x-neutrals nil))
          (unless (plusp arity)
            (elaborate-fail
             :invalid-wf-rec
             "wfRec well-founded argument must take at least one index argument"
             wf-surface))
          (loop for i from 0 below arity
                do (let ((dom (instantiate-pi-domain forced-wf-type x-neutrals)))
                     (push dom domains)
                     (setf x-neutrals
                           (append x-neutrals
                                   (list (make-sem-neutral-var (+ depth i)))))))
          (setf domains (nreverse domains))
          (let ((result-acc
                  (force-semantic-value
                   (instantiate-pi-result forced-wf-type x-neutrals))))
            (unless (sem-acc-type-p result-acc)
              (elaborate-fail
               :invalid-wf-rec
               "wfRec well-founded argument must return accessibility evidence"
               wf-surface
               :actual result-acc))
            (multiple-value-bind (step-core step-type)
                (elaborate-infer state context step-surface)
              (declare (ignore step-type))
              (let* ((binders
                       (loop for domain in domains
                             for i from 0
                             collect (make-core-binder
                                      :name (if (= arity 1)
                                                "$wf-index"
                                                (format nil "$wf-index~D" i))
                                      :type (readback-value domain (+ depth i))
                                      :multiplicity :default
                                      :visibility :explicit
                                      :relevance (if (sem-universe-p domain)
                                                     :erased
                                                     :runtime)
                                      :span span)))
                     (index-vars
                       (loop for i from 0 below arity
                             collect (make-core-var :index (- arity 1 i)
                                                    :span span)))
                     (shifted-wf (core-shift wf-core arity 0))
                     (shifted-step (core-shift step-core arity 0))
                     (body
                       (make-core-wf-rec
                        :evidence
                        (make-core-app-group
                         :function shifted-wf
                         :arguments index-vars
                         :span span)
                        :step shifted-step
                        :indices index-vars
                        :span span))
                     (lambda-core
                       (make-core-lam-group
                        :binders binders
                        :body body
                        :span span)))
                (let* ((type-value
                         (infer-core-term global-env context lambda-core))
                       (pi-term
                         (copy-core-pi-group
                          (sem-pi-group-term type-value))))
                  (unless (sem-pi-group-p type-value)
                    (elaborate-fail
                     :invalid-wf-rec
                     "wfRec did not produce a function type"
                     nil :span span))
                  (setf (core-pi-group-total-p pi-term) t)
                  (let ((total-type
                          (make-sem-pi-group
                           :term pi-term
                           :env (sem-pi-group-env type-value)
                           :global-env (sem-pi-group-global-env type-value)
                           :span (sem-pi-group-span type-value))))
                    (values lambda-core total-type)))))))))))

(defun elaborate-wf-rec-acc-infer
    (state context node ev-surface step-surface index-surfaces span)
  (let ((global-env (elaboration-state-global-env state)))
    (multiple-value-bind (ev-core ev-type)
        (elaborate-infer state context ev-surface)
      (let ((forced-ev (force-semantic-value ev-type)))
        (unless (sem-acc-type-p forced-ev)
          (elaborate-fail
           :not-an-acc-proof
           "wfRecAcc first argument must have an Acc type"
           ev-surface
           :actual forced-ev))
        (let ((domains (sem-acc-type-types forced-ev)))
          (unless (= (length domains) (length index-surfaces))
            (elaborate-fail
             :arity-mismatch
             (format nil "wfRecAcc expects ~D index argument~:P, got ~D"
                     (length domains) (length index-surfaces))
             node))
          (multiple-value-bind (step-core step-type)
              (elaborate-infer state context step-surface)
            (declare (ignore step-type))
            (let* ((index-cores
                     (loop for index-surface in index-surfaces
                           for domain in domains
                           collect (elaborate-check state context
                                                    index-surface domain)))
                   (core (make-core-wf-rec
                          :evidence ev-core
                          :step step-core
                          :indices index-cores
                          :span span)))
              (values core (infer-core-term global-env context core)))))))))

(defun direct-lambda-application-lambda
    (state context node)
  (declare (ignore state context))
  (let* ((function-surface (surface-application-function node))
         (arguments (surface-application-arguments node))
         (lambda
           (cond
             ((surface-section-p function-surface)
              (section-synthetic-lambda function-surface))
             ((surface-lambda-p function-surface)
              function-surface)
             (t nil))))
    (when (and lambda
               (null (surface-lambda-implicit-parameters lambda))
               (null (surface-lambda-implicit-constraints lambda))
               (not (lambda-pattern-parameters-contain-constructor-p lambda))
               (= (length (surface-lambda-parameters lambda))
                  (length arguments))
               (every (lambda (parameter)
                        (null (surface-pattern-parameter-annotation parameter)))
                      (surface-lambda-parameters lambda)))
      lambda)))

(defun elaborate-application-arguments (state context arguments)
  (let ((cores nil)
        (types nil)
        (multiplicities nil))
    (dolist (argument arguments)
      (multiple-value-bind (core type)
          (elaborate-infer state context argument)
        (push core cores)
        (push type types)
        (push (core-expression-known-multiplicity state context core)
              multiplicities)))
    (values (nreverse cores)
            (nreverse types)
            (nreverse multiplicities))))

(defun direct-parameter-type-specs (argument-types argument-multiplicities)
  (loop for type in argument-types
        for index from 0
        for multiplicity = (or (nth index argument-multiplicities)
                               :default)
        collect (list :type type
                      :multiplicity multiplicity
                      :erased (or (eq multiplicity :erased)
                                  (sem-universe-p type)))))

(defun elaborate-direct-lambda-application
    (state context node lambda argument-cores argument-types
     argument-multiplicities)
  (let* ((global-env (elaboration-state-global-env state))
         (parameter-types
           (direct-parameter-type-specs
            argument-types argument-multiplicities)))
    (multiple-value-bind (lambda-core function-type)
        (elaborate-lambda-infer state context lambda parameter-types)
      (resolve-ready-constraints state)
      (let* ((argument-values
               (mapcar (lambda (core)
                         (safe-elaborate-evaluate-core state
                          core context global-env))
                       argument-cores))
             (result-type
               (instantiate-pi-result function-type argument-values))
             (core
               (if (and (= 1 (length argument-cores))
                        (= 1 (length (core-lam-group-binders lambda-core))))
                   (make-core-let
                    :binder (first (core-lam-group-binders lambda-core))
                    :value (first argument-cores)
                    :body (core-lam-group-body lambda-core)
                    :span (surface-span node))
                   (make-core-app-group
                    :function lambda-core
                    :arguments argument-cores
                    :span (surface-span node)))))
        (values core result-type)))))

(defun surface-pipe-match-branches (right)
  (cond
    ((surface-branches-p right)
     (surface-branches-branches right))
    ((surface-lambda-p right)
     (list right))
    (t nil)))

(defun direct-application-branch-branches
    (function-surface arguments expected-type)
  (and expected-type
       (= 1 (length arguments))
       (or (surface-branches-p function-surface)
           (and (surface-lambda-p function-surface)
                (lambda-pattern-parameters-contain-constructor-p
                 function-surface)
                (null (surface-lambda-implicit-parameters
                       function-surface))
                (null (surface-lambda-implicit-constraints
                       function-surface))))
       (let ((branches
               (surface-pipe-match-branches function-surface)))
         (and branches
              (every
               (lambda (branch)
                 (= 1 (length (surface-lambda-parameters branch))))
               branches)
              branches))))

(defun elaborate-branch-match-check
    (state context subject-core subject-type branches span expected-type)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context)))
    (dolist (branch branches)
      (unless (= 1 (length (surface-lambda-parameters branch)))
        (elaborate-fail
         :arity-mismatch
         "match branches must take one pattern"
         branch)))
    (let* ((rows (branch-pattern-matrix-rows branches 1))
           (subject-value
             (handler-case
                 (kernel-evaluate-type global-env context subject-core)
               (core-eval-error ()
                 (make-sem-neutral-var depth)))))
      (unless (branch-patterns-covered-p
               state (list subject-type) (list subject-value)
               rows depth)
        (setf (elaboration-state-definition-coverage-complete-p state) nil))
      (compile-branch-decision-tree
       state context
       (list (list nil subject-core subject-type subject-value
                   (core-expression-known-multiplicity
                    state context subject-core)))
       expected-type branches span))))

(defun elaborate-match-check (state context node expected-type &key threaded-body-p)
  (let* ((global-env (elaboration-state-global-env state))
         (scrutinees (surface-match-scrutinees node))
         (branches (surface-match-branches node))
         (param-count (length scrutinees))
         (span (surface-span node))
         (base-depth (kernel-context-depth context)))
    (dolist (branch branches)
      (let ((parameters (normalized-branch-parameters branch param-count)))
        (unless (= param-count (length parameters))
          (elaborate-fail
           :arity-mismatch
           (format nil "match branch expects ~D pattern~:P, got ~D"
                   param-count
                   (length parameters))
           branch
           :details (list :expected param-count
                          :actual (length parameters))))))
    (let ((match-context context)
          (bound-count 0)
          (let-wrappers nil)
          (raw-items nil))
      (dolist (scrutinee scrutinees)
        (multiple-value-bind (rhs-core rhs-type)
            (elaborate-infer state context scrutinee)
          (let ((rhs-mult
                  (core-expression-known-multiplicity
                   state context rhs-core)))
            (if (core-var-p rhs-core)
                (push (list :var rhs-core rhs-type rhs-mult) raw-items)
                (let* ((slot-offset bound-count)
                       (erased (or (eq rhs-mult :erased)
                                   (sem-universe-p rhs-type)))
                       (stored-mult (if erased :default rhs-mult)))
                  (setf match-context
                        (kernel-context-extend
                         match-context
                         *pattern-subject-temp-name*
                         rhs-type
                         :multiplicity stored-mult
                         :relevance (if erased :erased :runtime)
                         :span (surface-span scrutinee)))
                  (push (list rhs-core rhs-type rhs-mult slot-offset
                              (surface-span scrutinee))
                        let-wrappers)
                  (push (list :bound slot-offset rhs-type rhs-mult
                              (surface-span scrutinee))
                        raw-items)
                  (incf bound-count))))))
      (let* ((final-depth (+ base-depth bound-count))
             (param-items
               (mapcar
                (lambda (item)
                  (ecase (first item)
                    (:var
                     (let* ((shifted (core-shift (second item) bound-count 0))
                            (ty (third item))
                            (mult (fourth item))
                            (val
                              (handler-case
                                  (kernel-evaluate-type
                                   global-env match-context shifted)
                                (core-eval-error ()
                                  (make-sem-neutral-var final-depth)))))
                       (list nil shifted ty val mult)))
                    (:bound
                     (let* ((slot-offset (second item))
                            (ty (third item))
                            (mult (fourth item))
                            (item-span (fifth item))
                            (var-core
                              (make-core-var
                               :index (- bound-count 1 slot-offset)
                               :span item-span))
                            (val (make-sem-neutral-var
                                  (+ base-depth slot-offset))))
                       (list nil var-core ty val mult)))))
                (nreverse raw-items)))
             (rows (branch-pattern-matrix-rows branches param-count))
             (subject-types (mapcar #'third param-items))
             (subject-values (mapcar #'fourth param-items)))
        (unless (branch-patterns-covered-p
                 state subject-types subject-values rows final-depth)
          (setf (elaboration-state-definition-coverage-complete-p state) nil))
        (let* ((*branch-compile-threaded-branches*
                 (if threaded-body-p
                     (append branches *branch-compile-threaded-branches*)
                     *branch-compile-threaded-branches*))
               (core
                 (compile-branch-decision-tree
                  state match-context param-items
                  expected-type branches span)))
          (dolist (wrapper let-wrappers core)
            (destructuring-bind (rhs-core rhs-type rhs-mult slot-offset wspan)
                wrapper
              (setf core
                    (make-pattern-subject-let
                     (core-shift rhs-core slot-offset 0)
                     rhs-type core (+ base-depth slot-offset)
                     wspan rhs-mult)))))))))

(defun elaborate-match-infer (state context node &key threaded-body-p)
  (let* ((result-meta
           (fresh-elaboration-type-meta
            state context (surface-span node) :match-result))
         (core (elaborate-match-check state context node result-meta
                                      :threaded-body-p threaded-body-p)))
    (values core result-meta)))

(defun elaborate-direct-branch-match-application
    (state context node branches subject-core subject-type expected-type)
  (values
   (elaborate-branch-match-check
    state context subject-core subject-type
    branches (surface-span node) expected-type)
   expected-type))

(defun surface-method-reference-span (surface)
  (cond
    ((surface-projection-p surface)
     (surface-projection-key-span surface))
    ((surface-variable-p surface)
     (surface-span surface))
    (t nil)))

(defun new-semantic-occurrences-since (state before)
  (loop for tail on (elaboration-state-semantic-occurrences state)
        until (eq tail before)
        collect (car tail)))

(defun find-method-occurrence (occurrences surface)
  (let ((span (surface-method-reference-span surface)))
    (when span
      (find-if (lambda (occurrence)
                 (and (eq (semantic-occurrence-target-kind occurrence)
                          :method)
                      (span-equal-p (semantic-occurrence-span occurrence)
                                    span)))
               occurrences))))

(defun update-method-occurrence
    (state occurrence function-type dictionary-metas)
  (when occurrence
    (let ((method-name (semantic-occurrence-name occurrence)))
      (multiple-value-bind (path span)
          (resolved-instance-method-location
           state dictionary-metas method-name)
        (when (and path span)
          (setf (semantic-occurrence-type occurrence) function-type
                (semantic-occurrence-definition-path occurrence) path
                (semantic-occurrence-definition-span occurrence) span))))))

(defun elaborate-wf-self-call (state context node info function-surface arguments)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (span (surface-span node))
         (name (wf-self-recursion-info-name info))
         (expected-arity (wf-self-recursion-info-arity info))
         (implicit-levels (wf-self-recursion-info-implicit-levels info))
         (fn-name-span (if (surface-implicit-application-p function-surface)
                           (surface-span
                            (surface-implicit-application-function
                             function-surface))
                           (surface-span function-surface))))
    (when (surface-implicit-application-p function-surface)
      (let ((impl-args (surface-implicit-application-arguments function-surface)))
        (unless (= (length impl-args) (length implicit-levels))
          (elaborate-fail
           :arity-mismatch
           (format nil
                   "recursive call to ~S expects ~D implicit argument~:P, got ~D"
                   name (length implicit-levels) (length impl-args))
           node
           :details (list :expected (length implicit-levels)
                          :actual (length impl-args))))
        (loop for impl-arg in impl-args
              for level in implicit-levels
              do (multiple-value-bind (arg-core arg-type)
                     (elaborate-infer state context impl-arg)
                   (declare (ignore arg-type))
                   (let* ((arg-val (safe-elaborate-evaluate-core
                                    state arg-core context global-env))
                          (expected-val (make-sem-neutral-var level)))
                     (multiple-value-bind (ok reason)
                         (convert-canonical arg-val expected-val)
                       (unless ok
                         (elaborate-fail
                          :polymorphic-wf-recursion
                          (format nil
                                  "well-founded recursive call to ~S cannot change implicit type arguments"
                                  name)
                          impl-arg
                          :details (list :name name :reason reason)))))))))
    (unless (= (length arguments) expected-arity)
      (elaborate-fail
       :arity-mismatch
       (format nil "recursive call to ~S expects ~D argument~:P, got ~D"
               name expected-arity (length arguments))
       node
       :details (list :expected expected-arity
                      :actual (length arguments))))
    (multiple-value-bind (rec-index rec-binding)
        (elaborate-context-lookup context
                                  (wf-self-recursion-info-rec-var-name info))
      (unless rec-binding
        (elaborate-fail
         :internal-error
         (format nil "missing well-founded recursion binder for ~S" name)
         node))
      (let* ((rec-type (force-semantic-value (kernel-binding-type rec-binding)))
             (prior-values nil)
             (arg-cores nil))
        (dolist (argument arguments)
          (let* ((domain (instantiate-pi-domain rec-type prior-values))
                 (arg-core
                   (elaborate-check state context argument domain)))
            (push arg-core arg-cores)
            (resolve-ready-constraints state)
            (setf prior-values
                  (append prior-values
                          (list (safe-elaborate-evaluate-core
                                 state arg-core context global-env))))))
        (let* ((dec-goal-type
                 (force-semantic-value
                  (instantiate-pi-domain rec-type prior-values)))
               (proof-meta
                 (fresh-elab-meta state dec-goal-type context span :proof-goal))
               (cell (core-meta-cell proof-meta))
               (evidence (snapshot-verification-evidence depth)))
          (add-elab-constraint
           state :proof-goal
           (list :meta-cell cell
                 :target dec-goal-type
                 :context context
                 :depth depth
                 :span span
                 :evidence evidence
                 :decreases-target name)
           :span span
           :origin node)
          (resolve-ready-constraints state)
          (record-semantic-occurrence
           state :name name
           :span fn-name-span
           :target-kind :global
           :target-id (wf-self-recursion-info-target-id info)
           :type (wf-self-recursion-info-signature-type info)
           :definition-span (wf-self-recursion-info-span info)
           :context context)
          (let* ((all-args (append (nreverse arg-cores) (list proof-meta)))
                 (call-core
                   (make-core-app-group
                    :function (make-core-var :index rec-index :span fn-name-span)
                    :arguments all-args
                    :span span))
                 (result-type
                   (instantiate-pi-result
                    rec-type
                    (append prior-values
                            (list (meta-semantic-value cell span))))))
            (values call-core result-type)))))))

(defun instantiate-implicit-pi-groups (state context core type span)
  (let ((cur-core core)
        (cur-type type)
        (dictionary-metas nil))
    (loop while (pi-group-implicit-p
                 (unwrap-semantic-multiplicity
                  (force-semantic-value cur-type)))
          do (let* ((forced (unwrap-semantic-multiplicity
                             (force-semantic-value cur-type)))
                    (binders
                      (core-pi-group-binders
                       (sem-pi-group-term forced)))
                    (prior-values nil)
                    (core-arguments nil))
               (dolist (binder binders)
                 (multiple-value-bind (meta-core meta-value)
                     (elaborate-implicit-binder-meta
                      state context forced binder prior-values span)
                   (when (eq (core-binder-role binder) :dictionary)
                     (push (cons binder meta-value)
                           dictionary-metas))
                   (push meta-core core-arguments)
                   (setf prior-values
                         (append prior-values (list meta-value)))))
               (setf cur-core
                     (make-core-app-group
                      :function cur-core
                      :arguments (nreverse core-arguments)
                      :span span)
                     cur-type
                     (instantiate-pi-result forced prior-values))))
    (values cur-core cur-type dictionary-metas)))

(defun elaborate-application-infer
    (state context node &optional expected-type
     &key pipe-argument-type pipe-result-type)
  (let* ((function-surface (surface-application-function node))
         (arguments (surface-application-arguments node))
         (direct-lambda
           (direct-lambda-application-lambda state context node))
         (match-branches
           (and (null direct-lambda)
                (direct-application-branch-branches
                 function-surface arguments expected-type))))
    (when (or direct-lambda match-branches)
      (multiple-value-bind (argument-cores argument-types argument-multiplicities)
          (elaborate-application-arguments state context arguments)
        (if direct-lambda
            (return-from elaborate-application-infer
              (elaborate-direct-lambda-application
               state context node direct-lambda
               argument-cores argument-types argument-multiplicities))
            (return-from elaborate-application-infer
              (elaborate-direct-branch-match-application
               state context node match-branches
               (first argument-cores) (first argument-types)
               expected-type)))))
    (when (surface-variable-p function-surface)
      (let ((name (surface-variable-name function-surface)))
        (when (surface-special-name-free-p state context name)
          (cond
            ((string= name "Acc")
             (unless (>= (length arguments) 2)
               (elaborate-fail :arity-mismatch
                               "Acc expects a relation and at least one index"
                               node))
             (record-semantic-occurrence
              state :name "Acc"
              :span (surface-span function-surface)
              :target-kind :type
              :target-id "std:Acc"
              :context context)
             (return-from elaborate-application-infer
               (elaborate-acc-type-core
                state context node nil
                (first arguments) (rest arguments)
                (surface-span node))))
            ((string= name "wfRec")
             (unless (= (length arguments) 2)
               (elaborate-fail :arity-mismatch
                               "wfRec expects a well-founded proof and a step"
                               node))
             (record-semantic-occurrence
              state :name "wfRec"
              :span (surface-span function-surface)
              :target-kind :oracle
              :target-id "std:wfRec"
              :context context)
             (return-from elaborate-application-infer
               (elaborate-wf-rec-infer
                state context
                (first arguments) (second arguments)
                (surface-span node))))
            ((string= name "wfRecAcc")
             (unless (>= (length arguments) 3)
               (elaborate-fail :arity-mismatch
                               "wfRecAcc expects an Acc proof, a step, and at least one index"
                               node))
             (record-semantic-occurrence
              state :name "wfRecAcc"
              :span (surface-span function-surface)
              :target-kind :oracle
              :target-id "std:wfRecAcc"
              :context context)
             (return-from elaborate-application-infer
               (elaborate-wf-rec-acc-infer
                state context node
                (first arguments) (second arguments) (cddr arguments)
                (surface-span node))))
            ((string= name "rewrite")
             (unless (= (length arguments) 2)
               (elaborate-fail :arity-mismatch
                               "rewrite expects a proof and a value"
                               node))
             (return-from elaborate-application-infer
               (elaborate-rewrite-infer
                state context
                (first arguments) (second arguments)
                (surface-span node))))))))
    (when (and (surface-implicit-application-p function-surface)
               (surface-variable-p
                (surface-implicit-application-function function-surface)))
      (let ((name (surface-variable-name
                   (surface-implicit-application-function function-surface))))
        (when (and (string= name "Acc")
                   (surface-special-name-free-p state context name))
          (let ((implicit-arguments
                  (surface-implicit-application-arguments
                   function-surface)))
            (unless (>= (length implicit-arguments) 1)
              (elaborate-fail :arity-mismatch
                              (format nil "~A expects at least one implicit type argument"
                                      name)
                              node))
            (unless (= (length arguments) (1+ (length implicit-arguments)))
              (elaborate-fail :arity-mismatch
                              (format nil "~A expects a relation and ~D index argument~:P"
                                      name (length implicit-arguments))
                              node))
            (record-semantic-occurrence
             state :name "Acc"
             :span (surface-span
                    (surface-implicit-application-function function-surface))
             :target-kind :type
             :target-id "std:Acc"
             :context context)
            (return-from elaborate-application-infer
              (elaborate-acc-type-core
               state context node
               implicit-arguments
               (first arguments) (rest arguments)
               (surface-span node)))))))
    (when *active-wf-self-recursion*
      (let* ((wf-info *active-wf-self-recursion*)
             (wf-name (wf-self-recursion-info-name wf-info))
             (head-var (cond
                         ((surface-variable-p function-surface)
                          function-surface)
                         ((and (surface-implicit-application-p function-surface)
                               (surface-variable-p
                                (surface-implicit-application-function
                                 function-surface)))
                          (surface-implicit-application-function
                           function-surface))
                         (t nil))))
        (when (and head-var
                   (string= (surface-variable-name head-var) wf-name)
                   (null (elaborate-context-lookup context wf-name)))
          (return-from elaborate-application-infer
            (elaborate-wf-self-call
             state context node wf-info function-surface arguments)))))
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
               state context name arguments (surface-span node) node
               (surface-span function-surface))
            (return-from elaborate-application-infer
              (values core type))))))
    (let ((occurrences-before
            (elaboration-state-semantic-occurrences state)))
      (multiple-value-bind (core-function function-type)
          (elaborate-infer state context function-surface)
        (multiple-value-bind (inst-core inst-type dictionary-metas)
            (instantiate-implicit-pi-groups
             state context core-function function-type (surface-span node))
          (setf core-function inst-core
                function-type inst-type)
          (unless (sem-pi-group-p function-type)
            (elaborate-fail :not-a-function
                            "function position does not have a PiGroup type"
                            node
                            :actual function-type
                            :term core-function))
          (when expected-type
            (let* ((binders
                     (core-pi-group-binders (sem-pi-group-term function-type)))
                   (depth (kernel-context-depth context))
                   (placeholders
                     (loop for index from 0 below (length binders)
                           collect (make-sem-neutral-var (+ depth index))))
                   (placeholder-result
                     (instantiate-pi-result function-type placeholders)))
              (call-with-elaboration-state-snapshot
               state
               (lambda ()
                 (multiple-value-bind (ok reason)
                     (unify-elab-types-compatible
                      state placeholder-result
                      expected-type context depth
                      (surface-span node))
                   (declare (ignore reason))
                   (unless ok
                     (elaborate-fail
                      :application-expected-mismatch
                      "application result does not match expected type"
                      node))
                   t)))))
          (when pipe-argument-type
            (let* ((binders
                     (core-pi-group-binders (sem-pi-group-term function-type)))
                   (depth (kernel-context-depth context))
                   (placeholders
                     (loop for index from 0 below (length binders)
                           collect (make-sem-neutral-var (+ depth index))))
                   (placeholder-result
                     (unwrap-semantic-multiplicity
                      (force-semantic-value
                       (instantiate-pi-result function-type placeholders)))))
              (when (and (sem-pi-group-p placeholder-result)
                         (not (pi-group-implicit-p placeholder-result))
                         (= 1 (length (core-pi-group-binders
                                       (sem-pi-group-term placeholder-result)))))
                (let ((pipe-domain
                        (instantiate-pi-domain placeholder-result nil))
                      (cell-snapshots (capture-meta-cell-snapshots state)))
                  (multiple-value-bind (ignored ok)
                      (call-with-elaboration-state-snapshot
                       state
                       (lambda ()
                         (multiple-value-bind (dom-ok dom-reason)
                             (unify-elab-types-compatible
                              state pipe-domain pipe-argument-type
                              context depth (surface-span node))
                           (declare (ignore dom-reason))
                           (unless dom-ok
                             (elaborate-fail :pipe-hint-mismatch
                                             "pipe argument hint mismatch"
                                             node))
                           (when pipe-result-type
                             (let ((pipe-return
                                     (instantiate-pi-result
                                      placeholder-result
                                      (list (make-sem-neutral-var
                                             (+ depth (length binders)))))))
                               (multiple-value-bind (res-ok res-reason)
                                   (unify-elab-types-compatible
                                    state pipe-return pipe-result-type
                                    context depth (surface-span node))
                                 (declare (ignore res-reason))
                                 (unless res-ok
                                   (elaborate-fail :pipe-hint-mismatch
                                                   "pipe result hint mismatch"
                                                   node)))))
                           t)))
                    (declare (ignore ignored))
                    (unless ok
                      (restore-meta-cell-snapshots cell-snapshots)))))))
          (let* ((binders
                   (core-pi-group-binders (sem-pi-group-term function-type)))
                 (expected-count (length binders))
                 (actual-count (length arguments)))
            (unless (= expected-count actual-count)
              (elaborate-fail :arity-mismatch
                              (format nil "expected ~D argument~:P, got ~D"
                                      expected-count actual-count)
                              node
                              :details (list :expected expected-count
                                             :actual actual-count)))
            (let ((prior-values nil)
                  (core-arguments nil)
                  (method-occurrence
                    (find-method-occurrence
                     (new-semantic-occurrences-since
                      state occurrences-before)
                     function-surface)))
              (dolist (argument arguments)
                (let* ((domain
                         (instantiate-pi-domain function-type prior-values))
                       (core-argument
                         (elaborate-check state context argument domain)))
                  (push core-argument core-arguments)
                  (resolve-ready-constraints state)
                  (setf prior-values
                        (append prior-values
                                (list (safe-elaborate-evaluate-core state
                                       core-argument context global-env))))))
              (resolve-ready-constraints state)
              (update-method-occurrence
               state method-occurrence function-type dictionary-metas)
              (let ((result-core
                      (make-core-app-group
                       :function core-function
                       :arguments (nreverse core-arguments)
                       :span (surface-span node)))
                    (result-type
                      (instantiate-pi-result function-type prior-values)))
                (record-verification-evidence-for-app-core
                 state context result-core (surface-span node))
                (values result-core result-type))))))))))

(defun elaborate-projection-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth context))
         (key (surface-projection-key node))
         (key-span (surface-projection-key-span node))
         (object-surface (surface-projection-object node)))
    (when (surface-variable-p object-surface)
      (when (and (string= (surface-variable-name object-surface) "std")
                 (null (elaborate-context-lookup context "std"))
                 (null (lookup-surface-global
                        (elaboration-state-names state) "std")))
        (let ((target
                (or (lookup-surface-global
                     (elaboration-state-names state) key)
                    (cdr (assoc key *builtin-type-names* :test #'string=))
                    (cdr (assoc key *builtin-oracle-names* :test #'string=)))))
          (when target
            (let* ((core (make-core-global :id target
                                           :span (surface-span node)))
                   (type (infer-core-term global-env context core)))
              (when key-span
                (record-semantic-occurrence
                 state :name key
                 :span key-span
                 :target-kind :global :target-id target
                 :type type
                 :context context))
              (return-from elaborate-projection-infer
                (values core type))))))
      (multiple-value-bind (core type found)
          (elaborate-method-reference
           state context key (surface-variable-name object-surface))
        (when found
          (when key-span
            (record-semantic-occurrence
             state :name key
             :span key-span
             :target-kind :method :target-id key
             :type type
             :context context))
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
                (safe-elaborate-evaluate-core state
                 core-object context global-env))
              (prior-values nil)
              (field (nth index fields)))
          (loop for prior-field in (subseq fields 0 index)
                do (setf prior-values
                         (append prior-values
                                 (list (project-semantic-record
                                        object-value
                                        (core-field-name prior-field))))))
          (let ((field-type
                  (instantiate-record-field-type
                   object-type index prior-values)))
            (when key-span
              (record-semantic-occurrence
               state :name key
               :span key-span
               :target-kind :field :target-id key
               :type field-type
               :multiplicity (core-effective-field-multiplicity field)
               :definition-span (core-field-span field)
               :context context))
            (values
             (make-core-projection
              :object core-object
              :key key
              :span (surface-span node))
             field-type))))))))

(defun surface-method-projection (interface-name method-name span
                                 &optional key-span)
  (make-surface-projection
   :object (make-surface-variable :name interface-name :span span)
   :key method-name
   :key-span key-span
   :span span))

(defun surface-method-application (interface-name method-name arguments span
                                   &optional key-span)
  (make-surface-application
   :function (surface-method-projection
              interface-name method-name span key-span)
   :arguments arguments
   :span span))

(defun elaborate-prefix-infer (state context node)
  (let ((operator (surface-prefix-operator node))
        (span (surface-span node)))
    (cond
      ((string= operator "!")
       (let* ((bool-type (elaborate-bool-type state))
              (depth (kernel-context-depth context))
              (condition
                (elaborate-check
                 state context (surface-prefix-operand node) bool-type))
              (core (bool-case-core
                     state context condition
                     (readback-value bool-type depth)
                     (elaborate-bool-constructor nil span)
                     (elaborate-bool-constructor t span)
                     span)))
         (values core bool-type)))
      ((string= operator "-")
       (elaborate-infer
        state context
        (surface-method-application
         "Neg" "neg" (list (surface-prefix-operand node)) span
         (surface-prefix-operator-span node))))
      ((string= operator "+")
       (elaborate-infer state context (surface-prefix-operand node)))
      (t
       (elaborate-fail :unsupported-operator
                       (format nil "operator ~S is not supported" operator)
                       node)))))

(defun capture-meta-cell-snapshots (state)
  (mapcar (lambda (cell)
            (list cell
                  (meta-cell-status cell)
                  (meta-cell-solution-core cell)
                  (meta-cell-solution-value cell)))
          (elaboration-state-metavariables state)))

(defun restore-meta-cell-snapshots (cell-snapshots)
  (dolist (entry cell-snapshots)
    (let ((cell (first entry)))
      (setf (meta-cell-status cell) (second entry)
            (meta-cell-solution-core cell) (third entry)
            (meta-cell-solution-value cell) (fourth entry)))))

(defun elaborate-pipe-application (state context left right span
                                   &optional expected-type)
  (flet ((fallback ()
           (let ((application
                   (make-surface-application
                    :function right
                    :arguments (list left)
                    :span span)))
             (if expected-type
                 (values (elaborate-check state context application expected-type)
                         expected-type)
                 (elaborate-infer state context application))))
         (try-pipe-hint ()
           (multiple-value-bind (left-core left-type)
               (elaborate-infer state context left)
             (multiple-value-bind (right-core right-type)
                 (elaborate-application-infer
                  state context right nil
                  :pipe-argument-type left-type
                  :pipe-result-type expected-type)
               (multiple-value-bind (inst-core inst-type)
                   (instantiate-implicit-pi-groups
                    state context right-core right-type span)
                 (let ((forced-right-type
                         (unwrap-semantic-multiplicity
                          (force-semantic-value inst-type))))
                   (unless (sem-pi-group-p forced-right-type)
                     (elaborate-fail :not-a-function
                                     "function position does not have a PiGroup type"
                                     right
                                     :span span
                                     :actual inst-type
                                     :term inst-core))
                   (let* ((binders
                            (core-pi-group-binders
                             (sem-pi-group-term forced-right-type)))
                          (expected-count (length binders)))
                     (unless (= expected-count 1)
                       (elaborate-fail :arity-mismatch
                                       (format nil "expected ~D argument~:P, got 1"
                                               expected-count)
                                       right
                                       :span span
                                       :details (list :expected expected-count
                                                      :actual 1)))
                     (let* ((global-env (elaboration-state-global-env state))
                            (depth (kernel-context-depth context))
                            (domain (instantiate-pi-domain forced-right-type nil)))
                       (ensure-elaborate-type-compatible
                        state left-type domain context depth
                        (or (surface-span left) span) left)
                       (resolve-ready-constraints state)
                       (let* ((left-value
                                (safe-elaborate-evaluate-core
                                 state left-core context global-env))
                              (result-core
                                (make-core-app-group
                                 :function inst-core
                                 :arguments (list left-core)
                                 :span span))
                              (result-type
                                (instantiate-pi-result
                                 forced-right-type (list left-value))))
                         (record-verification-evidence-for-app-core
                          state context result-core span)
                         (when expected-type
                           (ensure-elaborate-type-compatible
                            state result-type expected-type context depth
                            span right))
                         (values result-core result-type))))))))))
    (unless (surface-application-p right)
      (return-from elaborate-pipe-application (fallback)))
    (let ((fallback-snapshot (capture-elaboration-state state))
          (fallback-cells (capture-meta-cell-snapshots state))
          (fallback-evidence *verification-evidence*))
      (handler-case
          (return-from elaborate-pipe-application (fallback))
        ((or castam-elaboration-error core-type-error core-eval-error)
         (fallback-error)
          (setf *verification-evidence* fallback-evidence)
          (restore-meta-cell-snapshots fallback-cells)
          (restore-elaboration-state state fallback-snapshot)
          ;; Only enter the pipe-hint path when right itself fails without left's type;
          ;; if right already elaborated, preserve fallback's error from checking left.
          (let ((right-snapshot (capture-elaboration-state state))
                (right-cells (capture-meta-cell-snapshots state))
                (*verification-evidence* *verification-evidence*))
            (multiple-value-bind (ignored right-ok)
                (call-with-elaboration-state-snapshot
                 state
                 (lambda () (elaborate-infer state context right)))
              (declare (ignore ignored))
              (restore-meta-cell-snapshots right-cells)
              (restore-elaboration-state state right-snapshot)
              (when right-ok
                (error fallback-error))))
          (let ((hint-snapshot (capture-elaboration-state state))
                (hint-cells (capture-meta-cell-snapshots state))
                (hint-evidence *verification-evidence*))
            (handler-case
                (try-pipe-hint)
              ((or castam-elaboration-error core-type-error core-eval-error)
               (hint-error)
                (declare (ignore hint-error))
                (setf *verification-evidence* hint-evidence)
                (restore-meta-cell-snapshots hint-cells)
                (restore-elaboration-state state hint-snapshot)
                (error fallback-error)))))))))

(defun elaborate-pipe-check (state context node expected-type)
  (let* ((left (surface-infix-left node))
         (right (surface-infix-right node))
         (span (surface-span node))
         (match-branches (surface-pipe-match-branches right)))
    (if match-branches
        (multiple-value-bind (left-core left-type)
            (elaborate-infer state context left)
          (elaborate-branch-match-check
           state context left-core left-type
           match-branches span expected-type))
        (values
         (elaborate-pipe-application
          state context left right span expected-type)))))
(defun elaborate-infix-infer (state context node)
  (let* ((operator (surface-infix-operator node))
         (operator-span (surface-infix-operator-span node))
         (span (surface-span node))
         (left (surface-infix-left node))
         (right (surface-infix-right node)))
    (cond
      ((string= operator "|>")
       (elaborate-pipe-application state context left right span))
      ((string= operator "&&")
       (let* ((bool-type (elaborate-bool-type state))
              (depth (kernel-context-depth context))
              (left-core (elaborate-check state context left bool-type))
              (right-core (elaborate-check state context right bool-type)))
         (values
          (bool-case-core
           state context left-core
           (readback-value bool-type depth)
           right-core (elaborate-bool-constructor nil span)
           span)
          bool-type)))
      ((string= operator "||")
       (let* ((bool-type (elaborate-bool-type state))
              (depth (kernel-context-depth context))
              (left-core (elaborate-check state context left bool-type))
              (right-core (elaborate-check state context right bool-type)))
         (values
          (bool-case-core
           state context left-core
           (readback-value bool-type depth)
           (elaborate-bool-constructor t span) right-core
           span)
          bool-type)))
      ((string= operator "+")
       (elaborate-infer
        state context
        (surface-method-application
         "Add" "add" (list left right) span operator-span)))
      ((string= operator "*")
       (elaborate-infer
        state context
        (surface-method-application
         "Mul" "mul" (list left right) span operator-span)))
      ((string= operator "/")
       (elaborate-infer
        state context
        (surface-method-application
         "Div" "div" (list left right) span operator-span)))
      ((string= operator "%")
       (elaborate-infer
        state context
        (surface-method-application
         "Mod" "mod" (list left right) span operator-span)))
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
         span operator-span)))
      ((string= operator "==")
       (elaborate-infer
        state context
        (surface-method-application
         "Eq" "eq" (list left right) span operator-span)))
      ((string= operator "!=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Eq" "eq" (list left right) span operator-span)
         :span span)))
      ((string= operator "<")
       (elaborate-infer
        state context
        (surface-method-application
         "Ord" "less" (list left right) span operator-span)))
      ((string= operator ">")
       (elaborate-infer
        state context
        (surface-method-application
         "Ord" "less" (list right left) span operator-span)))
      ((string= operator "<=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Ord" "less" (list right left) span operator-span)
         :span span)))
      ((string= operator ">=")
       (elaborate-infer
        state context
        (make-surface-prefix
         :operator "!"
         :operand (surface-method-application
                   "Ord" "less" (list left right) span operator-span)
         :span span)))
      (t
       (elaborate-fail :unsupported-operator
                       (format nil "operator ~S is not supported" operator)
                       node)))))

(defun bool-case-core (state context condition result-type-core
                       then-core else-core span)
  (let ((depth (kernel-context-depth context)))
    (make-core-case
     :scrutinee condition
     :scrutinee-type (readback-value (elaborate-bool-type state) depth)
     :result-type result-type-core
     :motive nil
     :alternatives
     (list
      (make-core-case-alternative
       :constructor-name *true-constructor-name*
       :constructor-unique-id *true-constructor-unique-id*
       :binders nil
       :body then-core
       :span span)
      (make-core-case-alternative
       :constructor-name *false-constructor-name*
       :constructor-unique-id *false-constructor-unique-id*
       :binders nil
       :body else-core
       :span span))
     :span span)))

(defun elaborate-if-infer (state context node &key threaded-body-p)
  (let* ((bool-type (elaborate-bool-type state))
         (condition
           (elaborate-check
            state context (surface-if-condition node) bool-type))
         (depth (kernel-context-depth context)))
    (multiple-value-bind (then-core then-type)
        (if threaded-body-p
            (elaborate-threaded-body-infer
             state context (surface-if-then-branch node))
            (elaborate-infer state context (surface-if-then-branch node)))
      (multiple-value-bind (else-core else-type)
          (if threaded-body-p
              (elaborate-threaded-body-infer
               state context (surface-if-else-branch node))
              (elaborate-infer state context (surface-if-else-branch node)))
        (ensure-elaborate-type-compatible
         state then-type else-type context depth
         (surface-span node) node
         :code :branch-type-mismatch)
        (values
         (bool-case-core
          state context condition
          (readback-value then-type depth)
          then-core else-core (surface-span node))
         then-type)))))

(defun elaborate-if-check (state context node expected-type &key threaded-body-p)
  (let* ((bool-type (elaborate-bool-type state))
         (condition
           (elaborate-check
            state context (surface-if-condition node) bool-type))
         (then-core
           (if threaded-body-p
               (elaborate-threaded-body-check
                state context (surface-if-then-branch node) expected-type)
               (elaborate-check
                state context (surface-if-then-branch node) expected-type)))
         (else-core
           (if threaded-body-p
               (elaborate-threaded-body-check
                state context (surface-if-else-branch node) expected-type)
               (elaborate-check
                state context (surface-if-else-branch node) expected-type))))
    (bool-case-core
     state context condition
     (readback-value expected-type (kernel-context-depth context))
     then-core else-core (surface-span node))))

(defun lambda-pattern-complex-p (pattern)
  (not (or (surface-variable-pattern-p pattern)
           (surface-wildcard-pattern-p pattern))))

(defun lambda-parameter-binder-name (pattern index)
  (if (surface-variable-pattern-p pattern)
      (surface-variable-pattern-name pattern)
      (format nil "$pattern-param~D" index)))

(defun record-lambda-parameter-occurrences
    (state context parameter pattern plan type-semantic multiplicity)
  (if (surface-variable-pattern-p pattern)
      (record-parameter-occurrence
       state
       (surface-variable-pattern-name pattern)
       (surface-variable-pattern-span pattern)
       type-semantic
       (surface-pattern-parameter-span parameter)
       :multiplicity multiplicity
       :context context)
      (dolist (binding (pattern-plan-bindings plan))
        (record-parameter-occurrence
         state
         (pattern-binding-name binding)
         (pattern-binding-span binding)
         (pattern-binding-type binding)
         (pattern-binding-span binding)
         :multiplicity (pattern-binding-multiplicity binding)
         :context context))))

(defun extend-context-with-lambda-leading-lets (context leading-specs)
  (let ((current context))
    (dolist (spec leading-specs current)
      (let ((binding (first spec)))
        (setf current
              (kernel-context-extend
               current
               (pattern-binding-name binding)
               (pattern-binding-type binding)
               :multiplicity (pattern-binding-stored-multiplicity binding)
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
                (multiple-value-bind (type-core type-semantic multiplicity
                                      erased)
                    (elaborate-binder-annotation
                     state cur annotation surface-parameter)
                  (declare (ignore type-core multiplicity erased))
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
            (when (and surface-parameter
                       (surface-variable-pattern-p
                        (surface-pattern-parameter-pattern
                         surface-parameter)))
              (let* ((pattern
                       (surface-pattern-parameter-pattern
                        surface-parameter))
                     (parameter-name
                       (surface-variable-pattern-name pattern)))
                (record-parameter-occurrence
                 state parameter-name
                 (surface-variable-pattern-span pattern)
                 domain
                 (core-binder-span binder)
                 :multiplicity (core-binder-multiplicity expected-binder)
                 :context cur)))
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

(defun elaborate-lambda-infer (state context node &optional parameter-types)
  (when (surface-lambda-grouped-body-p node)
    (let ((expansion (grouped-body-lambda-expansion node)))
      (when expansion
        (return-from elaborate-lambda-infer
          (elaborate-infer state context expansion)))))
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
             (let* ((annotation
                      (surface-pattern-parameter-annotation parameter))
                    (provided-type (nth index parameter-types)))
               (multiple-value-bind (type-core type-semantic multiplicity
                                     erased)
                   (cond
                     (annotation
                      (elaborate-binder-annotation
                       state cur annotation parameter))
                     (provided-type
                      (let* ((spec-p
                               (and (consp provided-type)
                                    (getf provided-type :type)))
                             (type (if spec-p
                                       (getf provided-type :type)
                                       provided-type))
                             (multiplicity
                               (if spec-p
                                   (getf provided-type :multiplicity :default)
                                   :default))
                             (erased
                               (if spec-p
                                   (getf provided-type :erased
                                         (sem-universe-p type))
                                   (sem-universe-p type))))
                        (values
                         (readback-value
                          type (kernel-context-depth cur))
                         type
                         multiplicity
                         erased)))
                     (t
                      (elaborate-fail
                       :cannot-infer-lambda
                       "unannotated lambda parameters require an expected function type"
                       node)))
                 (let* ((pattern
                          (surface-pattern-parameter-pattern parameter))
                        (plan
                          (elaborate-pattern
                           state cur pattern type-semantic
                           (if erased :erased multiplicity)))
                        (complex-p (lambda-pattern-complex-p pattern))
                        (binder-name
                          (lambda-parameter-binder-name pattern index))
                        (relevance (if erased :erased :runtime)))
                   (record-lambda-parameter-occurrences
                    state cur parameter pattern plan type-semantic multiplicity)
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
                          :multiplicity (stored-multiplicity multiplicity)
                          :visibility :explicit
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter))
                         binders)
                   (setf cur
                         (kernel-context-extend
                          cur binder-name type-semantic
                          :multiplicity (stored-multiplicity multiplicity)
                          :relevance relevance
                          :span (surface-pattern-parameter-span parameter)))))))
    (setf binders (nreverse binders))
    (let* ((global-env (elaboration-state-global-env state))
           (body-context
             (extend-context-with-lambda-leading-lets cur leading-specs))
           (result-annotation (surface-lambda-result-annotation node))
           (body-surface (surface-lambda-body node)))
      (multiple-value-bind (body-core result-core result-multiplicity)
          (if result-annotation
              (multiple-value-bind (result-type-core result-semantic
                                    result-multiplicity result-erased)
                  (elaborate-surface-type-annotation
                   state cur result-annotation)
                (let* ((raw-body
                         (elaborate-check
                          state body-context body-surface result-semantic))
                       (wrapped-body
                         (wrap-lambda-leading-lets
                          raw-body leading-specs outer-depth param-count)))
                  (values wrapped-body
                          (annotation-multiplicity-core
                           result-type-core result-multiplicity)
                          (if result-erased
                              :default
                              result-multiplicity))))
              (let* ((raw-body
                       (elaborate-infer
                        state body-context body-surface))
                     (wrapped-body
                       (wrap-lambda-leading-lets
                        raw-body leading-specs outer-depth param-count))
                     (body-type
                       (progn
                         (resolve-ready-constraints state)
                         (infer-core-term global-env cur wrapped-body)))
                     (known-multiplicity
                       (core-expression-known-multiplicity
                        state cur wrapped-body)))
                (values wrapped-body
                        (readback-value
                         body-type (kernel-context-depth cur))
                        (if (eq known-multiplicity :erased)
                            :default
                            known-multiplicity))))
        (let* ((pi-term (make-core-pi-group
                         :binders binders
                         :result result-core
                         :result-multiplicity result-multiplicity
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

(defun merge-lambda-implicit-parameters
    (lambda implicit-parameters implicit-constraints)
  (let ((copy (copy-surface-lambda lambda)))
    (setf (surface-lambda-implicit-parameters copy)
          (append implicit-parameters
                  (surface-lambda-implicit-parameters copy))
          (surface-lambda-implicit-constraints copy)
          (append implicit-constraints
                  (surface-lambda-implicit-constraints copy))
          (surface-lambda-grouped-body-p copy) nil)
    copy))

(defun grouped-body-lambda-expansion (node)
  (let ((body (surface-lambda-body node))
        (implicit-parameters (surface-lambda-implicit-parameters node))
        (implicit-constraints (surface-lambda-implicit-constraints node)))
    (cond
      ((surface-branches-p body)
       (make-surface-branches
        :branches
        (mapcar (lambda (branch)
                  (merge-lambda-implicit-parameters
                   branch implicit-parameters implicit-constraints))
                (surface-branches-branches body))
        :span (surface-span body)))
      ((surface-lambda-p body)
       (merge-lambda-implicit-parameters
        body implicit-parameters implicit-constraints))
      (t nil))))

(defun elaborate-lambda-check (state context node expected-type)
  (when (surface-lambda-grouped-body-p node)
    (let ((expansion (grouped-body-lambda-expansion node)))
      (when expansion
        (return-from elaborate-lambda-check
          (elaborate-check state context expansion expected-type)))))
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
                         (type-core type-semantic multiplicity erased)
                       (elaborate-binder-annotation
                        state cur annotation parameter)
                     (ensure-elaborate-type-compatible
                      state type-semantic domain cur current-depth
                      (surface-span parameter) parameter
                      :code :binder-type-mismatch)
                     (unless (or (eq multiplicity :default)
                                 (equal multiplicity
                                        (core-effective-binder-multiplicity
                                         expected-binder)))
                       (elaborate-fail
                        :binder-mismatch
                        "lambda parameter multiplicity does not match PiGroup binder"
                        parameter
                        :expected
                        (core-effective-binder-multiplicity expected-binder)
                        :actual multiplicity))
                     (setf annotation-core type-core
                           annotation-erased erased)))
                 (let* ((pattern
                          (surface-pattern-parameter-pattern parameter))
                        (plan
                          (elaborate-pattern
                           state cur pattern domain
                           (core-effective-binder-multiplicity
                            expected-binder)))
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
                   (record-lambda-parameter-occurrences
                    state cur parameter pattern plan domain
                    (core-effective-binder-multiplicity expected-binder))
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
               (let ((*verification-evidence* *verification-evidence*))
                 (when (and (elaboration-state-ensures-contracts state)
                            (null leading-specs))
                   (let* ((pi-env (sem-pi-group-env expected-type))
                          (pi-env-len (length pi-env)))
                     (when (and (= (kernel-context-depth cur)
                                   (+ pi-env-len (length expected-binders)))
                                (loop for val in (reverse pi-env)
                                      for lvl from 0
                                      always (and (sem-neutral-p val)
                                                  (null (sem-neutral-spine val))
                                                  (eq (sem-neutral-head-kind
                                                       (sem-neutral-head val))
                                                      :var)
                                                  (= (sem-neutral-head-value
                                                      (sem-neutral-head val))
                                                     lvl))))
                       (let ((result-core
                               (core-pi-group-result
                                (sem-pi-group-term expected-type))))
                         (dolist (cand (collect-ensures-candidates-from-core
                                        state result-core (surface-span node)))
                           (push (make-verification-evidence-entry
                                  :depth (kernel-context-depth cur)
                                  :companion-call cand
                                  :span (surface-span node))
                                 *verification-evidence*))))))
                 (elaborate-check
                  state body-context (surface-lambda-body node) result-type)))
             (wrapped-body
               (wrap-lambda-leading-lets
                raw-body leading-specs outer-depth param-count)))
        (make-core-lam-group
         :binders (nreverse binders)
         :body wrapped-body
         :span (surface-span node))))))

(defun call-with-elaboration-state-snapshot (state thunk)
  (let ((snapshot (capture-elaboration-state state)))
    (handler-case
        (values (funcall thunk) t)
      ((or castam-elaboration-error core-type-error core-eval-error)
       (condition)
        (declare (ignore condition))
        (restore-elaboration-state state snapshot)
        (values nil nil)))))

(defun literal-annotation-expression-p (node)
  (or (surface-literal-p node)
      (and (surface-prefix-p node)
           (string= (surface-prefix-operator node) "-")
           (surface-literal-p (surface-prefix-operand node)))))

(defun elaborate-as-core (state context node target-core target-type)
  (let ((expression (surface-as-expression node)))
    (when (and (builtin-numeric-type-descriptor-by-id
                (semantic-primitive-type-id target-type))
               (literal-annotation-expression-p expression))
      (return-from elaborate-as-core
        (elaborate-check state context expression target-type)))
    (multiple-value-bind (core ok)
        (call-with-elaboration-state-snapshot
         state
         (lambda ()
           (elaborate-check
            state context expression target-type)))
      (when ok
        (return-from elaborate-as-core core)))
    (let* ((forced-target (force-semantic-value target-type))
           (underlying-type
             (when (sem-newtype-type-p forced-target)
               (unwrap-semantic-newtype forced-target))))
      (when underlying-type
        (multiple-value-bind (underlying-core underlying-ok)
            (call-with-elaboration-state-snapshot
             state
             (lambda ()
               (elaborate-check state context expression underlying-type)))
          (when underlying-ok
            (return-from elaborate-as-core
              (make-core-coerce
               :term underlying-core
               :type target-core
               :span (surface-span node)))))))
    (multiple-value-bind (source-core source-type)
        (elaborate-infer state context expression)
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
       :span (surface-span node)))))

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

(defun fresh-elaboration-type-meta (state context span reason)
  (let* ((global-env (elaboration-state-global-env state))
         (universe-core
           (make-core-universe
            :level (make-core-global :id "std:Z" :span span)
            :span span))
         (universe (eval-core universe-core nil global-env))
         (meta-core (fresh-elab-meta state universe context span reason)))
    (meta-semantic-value (core-meta-cell meta-core) span)))

(defun handler-surface-branch-patterns (surface)
  (cond
    ((surface-branches-p surface)
     (let ((patterns nil)
           (valid t))
       (dolist (branch (surface-branches-branches surface))
         (let ((parameters (surface-lambda-parameters branch)))
           (if (= 1 (length parameters))
               (push (surface-pattern-parameter-pattern
                      (first parameters))
                     patterns)
               (setf valid nil))))
       (when valid (nreverse patterns))))
    ((surface-lambda-p surface)
     (let ((parameters (surface-lambda-parameters surface)))
       (when (= 1 (length parameters))
         (list (surface-pattern-parameter-pattern
                (first parameters))))))
    (t nil)))

(defun ensure-else-handler-coverage
    (state context pattern handler-surface subject-type span)
  (let ((patterns (handler-surface-branch-patterns handler-surface)))
    (when patterns
      (let* ((subject-value
               (make-sem-neutral-var (kernel-context-depth context)))
             (matrix
               (cons (list pattern)
                     (mapcar #'list patterns))))
        (unless (patterns-covered-p
                 state
                 (list subject-type)
                 (list subject-value)
                 matrix
                 (1+ (kernel-context-depth context)))
          (elaborate-fail
           :non-exhaustive-pattern
           "else! branches do not cover all values not matched by the let pattern"
           handler-surface
           :span span
           :details (list :pattern pattern)))))))

(defun handler-surface-branches (surface)
  (cond
    ((surface-branches-p surface)
     (let ((branches (surface-branches-branches surface)))
       (when (and branches
                  (every
                   (lambda (branch)
                     (and (null (surface-lambda-implicit-parameters branch))
                          (null (surface-lambda-implicit-constraints branch))
                          (= 1 (length (surface-lambda-parameters branch)))))
                   branches))
         branches)))
    ((and (surface-lambda-p surface)
          (null (surface-lambda-implicit-parameters surface))
          (null (surface-lambda-implicit-constraints surface))
          (= 1 (length (surface-lambda-parameters surface))))
     (list surface))
    (t nil)))

(defun elaborate-else-handler-core
    (state context pattern handler-surface
     subject-core subject-type subject-value expected-type span)
  (let ((branches (handler-surface-branches handler-surface)))
    (if branches
        (with-elaboration-state-slots
            state
            ((elaboration-state-definition-coverage-complete-p
              (elaboration-state-definition-coverage-complete-p state)))
          (let ((core
                  (elaborate-branch-match-check
                   state context subject-core subject-type
                   branches span expected-type)))
            (ensure-else-handler-coverage
             state context pattern handler-surface subject-type span)
            (values core expected-type)))
        (multiple-value-bind (handler-core handler-type)
            (elaborate-infer state context handler-surface)
          (let ((forced (force-semantic-value handler-type)))
            (unless (sem-pi-group-p forced)
              (elaborate-fail
               :not-a-function
               "else! handler must be a function"
               handler-surface
               :actual handler-type))
            (let ((binders
                    (core-pi-group-binders (sem-pi-group-term forced))))
              (unless (= 1 (length binders))
                (elaborate-fail
                 :arity-mismatch
                 "else! handler must take one argument"
                 handler-surface
                 :details (list :expected 1
                                :actual (length binders)))))
            (let ((core
                    (make-core-app-group
                     :function handler-core
                     :arguments (list subject-core)
                     :span span)))
              (values
               core
               (instantiate-pi-result forced (list subject-value)))))))))

(defun elaborate-let-else-branches-core
    (state context pattern body-surface else-surface
     subject-core subject-type expected-type span &key threaded-body-p)
  (let* ((else-branches (handler-surface-branches else-surface))
         (let-branch
           (make-surface-lambda
            :parameters (list (make-surface-pattern-parameter
                               :pattern pattern
                               :span (surface-span pattern)))
            :body body-surface
            :span span))
         (all-branches (cons let-branch else-branches))
         (else-block-p (and (surface-branches-p else-surface)
                            (surface-branches-block-p else-surface)))
         (*branch-compile-threaded-branches*
           (if threaded-body-p
               (append (if else-block-p all-branches (list let-branch))
                       *branch-compile-threaded-branches*)
               *branch-compile-threaded-branches*)))
    (with-elaboration-state-slots
        state
        ((elaboration-state-definition-coverage-complete-p
          (elaboration-state-definition-coverage-complete-p state)))
      (let ((core
              (elaborate-branch-match-check
               state context subject-core subject-type
               all-branches span expected-type)))
        (ensure-else-handler-coverage
         state context pattern else-surface subject-type span)
        (values core expected-type)))))

(defun elaborate-let-constructor-infer (state context node &key threaded-body-p)
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (value-surface (surface-let-value node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (result-type-meta
           (when (and else-surface else-handler-p)
             (fresh-elaboration-type-meta
              state context span :let-else-result))))
    (multiple-value-bind (rhs-core rhs-type)
        (elaborate-infer state context value-surface)
      (unless (or else-surface
                  (pattern-exhaustive-p state context pattern rhs-type))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node
         :details (list :pattern pattern)))
      (let* ((rhs-mult
               (core-expression-known-multiplicity
                state context rhs-core))
             (subject-context
               (kernel-context-extend
                context
                *pattern-subject-temp-name*
                rhs-type
                :multiplicity (if (eq rhs-mult :erased)
                                  :default rhs-mult)
                :relevance (if (or (eq rhs-mult :erased)
                                   (sem-universe-p rhs-type))
                               :erased
                               :runtime)
                :span span))
             (subject-core (make-core-var :index 0 :span span))
             (subject-value (make-sem-neutral-var base-depth)))
        (when (and else-surface else-handler-p
                   (handler-surface-branches else-surface))
          (multiple-value-bind (match-core match-type)
              (elaborate-let-else-branches-core
               state subject-context pattern body-surface else-surface
               subject-core rhs-type result-type-meta span
               :threaded-body-p threaded-body-p)
            (return-from elaborate-let-constructor-infer
              (values
               (make-pattern-subject-let
                rhs-core rhs-type match-core base-depth span rhs-mult)
               match-type))))
        (multiple-value-bind (fallback-core fallback-type)
            (cond
              ((null else-surface)
               (values nil nil))
              (else-handler-p
               (elaborate-else-handler-core
                state subject-context pattern else-surface
                subject-core rhs-type subject-value
                result-type-meta span))
              (t
               (elaborate-infer state context else-surface)))
          (let ((fail-depth
                  (if else-handler-p
                      (kernel-context-depth subject-context)
                      base-depth))
                (success-fn
                  (lambda (leaf-context bindings refinements
                           refined-result-type)
                    (declare (ignore refinements refined-result-type))
                    (let* ((body-context
                             (extend-match-context
                              state leaf-context bindings))
                           (raw-body
                             (if threaded-body-p
                                 (elaborate-threaded-body-infer
                                  state body-context body-surface)
                                 (elaborate-infer
                                  state body-context body-surface)))
                           (wrapped-body
                             (wrap-match-bindings
                              raw-body bindings
                              (kernel-context-depth leaf-context)))
                           (body-type
                             (infer-core-term
                              global-env leaf-context wrapped-body)))
                      (values wrapped-body body-type)))))
            (multiple-value-bind (match-core match-type)
                (compile-pattern-items
                 state subject-context
                 (list (list pattern subject-core rhs-type subject-value
                             rhs-mult))
                 nil
                 fallback-core fallback-type fail-depth
                 nil nil success-fn)
              (when else-handler-p
                (ensure-elaborate-type-compatible
                 state match-type result-type-meta context base-depth
                 span node :code :branch-type-mismatch))
              (values
               (make-pattern-subject-let
                rhs-core rhs-type match-core base-depth span rhs-mult)
               match-type))))))))

(defun elaborate-let-constructor-check (state context node expected-type
                                        &key threaded-body-p)
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (value-surface (surface-let-value node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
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
      (let* ((rhs-mult
               (core-expression-known-multiplicity
                state context rhs-core))
             (subject-context
               (kernel-context-extend
                context
                *pattern-subject-temp-name*
                rhs-type
                :multiplicity (if (eq rhs-mult :erased)
                                  :default rhs-mult)
                :relevance (if (or (eq rhs-mult :erased)
                                   (sem-universe-p rhs-type))
                               :erased
                               :runtime)
                :span span))
             (subject-core (make-core-var :index 0 :span span))
             (subject-value (make-sem-neutral-var base-depth)))
        (when (and else-surface else-handler-p
                   (handler-surface-branches else-surface))
          (let ((match-core
                  (elaborate-let-else-branches-core
                   state subject-context pattern body-surface else-surface
                   subject-core rhs-type expected-type span
                   :threaded-body-p threaded-body-p)))
            (return-from elaborate-let-constructor-check
              (make-pattern-subject-let
               rhs-core rhs-type match-core base-depth span rhs-mult))))
        (let* ((fallback-core
                 (cond
                   ((null else-surface) nil)
                   (else-handler-p
                    (elaborate-else-handler-core
                     state subject-context pattern else-surface
                     subject-core rhs-type subject-value
                     expected-type span))
                   (t
                    (elaborate-check
                     state context else-surface expected-type))))
               (fail-depth
                 (if else-handler-p
                     (kernel-context-depth subject-context)
                     base-depth))
               (result-type-term (readback-value expected-type base-depth))
               (success-fn
                 (lambda (leaf-context bindings refinements refined-result-type)
                   (declare (ignore refinements))
                   (let* ((body-type (or refined-result-type expected-type))
                          (body-context
                            (extend-match-context state leaf-context bindings))
                          (raw-body
                            (if threaded-body-p
                                (elaborate-threaded-body-check
                                 state body-context body-surface body-type)
                                (elaborate-check state body-context body-surface
                                                 body-type)))
                          (wrapped-body
                            (wrap-match-bindings
                             raw-body bindings
                             (kernel-context-depth leaf-context))))
                     (values wrapped-body body-type)))))
          (multiple-value-bind (match-core match-type)
              (compile-pattern-items
               state subject-context
               (list (list pattern subject-core rhs-type subject-value rhs-mult))
               nil
               fallback-core
               (when fallback-core expected-type)
               fail-depth
               expected-type
               result-type-term
               success-fn)
            (declare (ignore match-type))
            (make-pattern-subject-let
             rhs-core rhs-type match-core base-depth span rhs-mult)))))))

(defun elaborate-let-infer-node (state context node &key threaded-body-p)
  (when (surface-let-threaded-p node)
    (elaborate-fail
     :threaded-let-outside-do
     "let! is only allowed directly inside a do block"
     node))
  (when (pattern-contains-constructor-p (surface-let-pattern node))
    (return-from elaborate-let-infer-node
      (elaborate-let-constructor-infer
       state context node :threaded-body-p threaded-body-p)))
  (let* ((*verification-evidence* *verification-evidence*)
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node)))
    (multiple-value-bind (core-value value-type)
        (elaborate-infer state context (surface-let-value node))
      (let* ((plan (elaborate-pattern
                    state context pattern value-type
                    (core-expression-known-multiplicity
                     state context core-value))))
        (record-pattern-plan-bindings state plan pattern context)
        (check-pattern-exhaustiveness plan else-surface node)
        (let* ((rhs-mult
                 (core-expression-known-multiplicity
                  state context core-value))
               (subject-def
                 (when (null else-surface)
                   (handler-case
                       (safe-elaborate-evaluate-core
                        state core-value context global-env)
                     (error () nil))))
               (body-context
                 (extend-context-with-subject-and-pattern
                  context value-type plan (surface-span node)
                  :subject-definition subject-def
                  :subject-multiplicity rhs-mult
                  :state state
                  :global-env global-env))
               (body-core
                 (if threaded-body-p
                     (elaborate-threaded-body-infer
                      state body-context body-surface)
                     (elaborate-infer state body-context body-surface)))
               (wrapped
                 (wrap-let-pattern-bindings body-core plan base-depth))
               (full-core
                 (make-pattern-subject-let
                  core-value value-type wrapped base-depth
                  (surface-span node) rhs-mult))
               (result-type
                 (infer-core-term global-env context full-core)))
          (when else-surface
            (if else-handler-p
                (elaborate-else-handler-core
                 state context pattern else-surface
                 core-value value-type
                 (safe-elaborate-evaluate-core state
                  core-value context global-env)
                 result-type (surface-span else-surface))
                (multiple-value-bind (else-core else-type)
                    (elaborate-infer state context else-surface)
                  (declare (ignore else-core))
                  (ensure-elaborate-type-compatible
                   state result-type else-type context
                   (kernel-context-depth context)
                   (surface-span else-surface) else-surface
                   :code :branch-type-mismatch))))
          (values full-core result-type))))))

(defun elaborate-let-check-node (state context node expected-type
                                 &key threaded-body-p)
  (when (surface-let-threaded-p node)
    (elaborate-fail
     :threaded-let-outside-do
     "let! is only allowed directly inside a do block"
     node))
  (when (pattern-contains-constructor-p (surface-let-pattern node))
    (return-from elaborate-let-check-node
      (elaborate-let-constructor-check
       state context node expected-type :threaded-body-p threaded-body-p)))
  (let* ((*verification-evidence* *verification-evidence*)
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node)))
    (multiple-value-bind (core-value value-type)
        (elaborate-infer state context (surface-let-value node))
      (let* ((plan (elaborate-pattern
                    state context pattern value-type
                    (core-expression-known-multiplicity
                     state context core-value))))
        (record-pattern-plan-bindings state plan pattern context)
        (check-pattern-exhaustiveness plan else-surface node)
        (let* ((rhs-mult
                 (core-expression-known-multiplicity
                  state context core-value))
               (subject-def
                 (when (null else-surface)
                   (handler-case
                       (safe-elaborate-evaluate-core
                        state core-value context global-env)
                     (error () nil))))
               (body-context
                 (extend-context-with-subject-and-pattern
                  context value-type plan (surface-span node)
                  :subject-definition subject-def
                  :subject-multiplicity rhs-mult
                  :state state
                  :global-env global-env))
               (body-core
                 (if threaded-body-p
                     (elaborate-threaded-body-check
                      state body-context body-surface expected-type)
                     (elaborate-check state body-context body-surface expected-type)))
               (wrapped
                 (wrap-let-pattern-bindings body-core plan base-depth))
               (full-core
                 (make-pattern-subject-let
                  core-value value-type wrapped base-depth
                  (surface-span node) rhs-mult)))
          (when else-surface
            (if else-handler-p
                (elaborate-else-handler-core
                 state context pattern else-surface
                 core-value value-type
                 (safe-elaborate-evaluate-core state
                  core-value context
                  (elaboration-state-global-env state))
                 expected-type (surface-span else-surface))
                (elaborate-check state context else-surface expected-type)))
          full-core)))))

(defun where-binding-entries (node)
  (let ((target (surface-where-target node))
        (seen nil)
        (result nil))
    (unless (surface-combination-p target)
      (elaborate-fail :unsupported-syntax
                      "where bindings must be a combination"
                      node))
    (dolist (key (surface-combination-keys target))
      (unless (surface-binding-p key)
        (elaborate-fail :unsupported-syntax
                        "where entries must be bindings"
                        key))
      (when (surface-binding-recursive-p key)
        (elaborate-fail :unsupported-recursive-definition
                        "recursive where bindings are not supported"
                        key))
      (when (surface-binding-annotation key)
        (elaborate-fail :unsupported-field-annotation
                        "annotated where bindings are not supported"
                        key))
      (let ((name (surface-binding-name key)))
        (when (member name seen :test #'string=)
          (elaborate-fail :duplicate-binding
                          (format nil "duplicate where binding ~S" name)
                          key))
        (push name seen)
        (push key result)))
    (nreverse result)))

(defun elaborate-where-binding-specs (state context bindings prepare)
  (let ((cur context)
        (specs nil))
    (dolist (binding bindings)
      (multiple-value-bind (core-value value-type)
          (elaborate-infer state cur (surface-binding-value binding))
        (let* ((name (surface-binding-name binding))
               (type-term (readback-value
                           value-type (kernel-context-depth cur)))
               (relevance (if (mc-erased-type-p value-type)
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
          (record-local-binding-occurrence
           state
           name
           (prefix-span (surface-span binding) (length name))
           value-type
           (surface-span binding)
           :context cur)
          (setf cur
                (kernel-context-extend
                 cur name value-type
                 :relevance relevance
                 :span (surface-span binding))))))
    (values (funcall prepare cur) (nreverse specs))))

(defun elaborate-where-infer (state context node &key threaded-body-p)
  (let ((*verification-evidence* *verification-evidence*))
    (ecase (surface-where-kind node)
    (:bindings
     (let* ((global-env (elaboration-state-global-env state))
            (bindings (where-binding-entries node)))
       (multiple-value-bind (body-core specs)
           (elaborate-where-binding-specs
            state context bindings
            (lambda (cur)
              (if threaded-body-p
                  (elaborate-threaded-body-infer
                   state cur (surface-where-body node))
                  (elaborate-infer state cur (surface-where-body node)))))
         (let* ((full-core (wrap-record-value-lets specs body-core))
                (result-type
                  (infer-core-term global-env context full-core)))
           (values full-core result-type)))))
    (:open
     (let* ((span (surface-span node))
            (let-node
              (make-surface-let
               :pattern (make-surface-open-pattern
                         :name nil :span span)
               :value (surface-where-target node)
               :else-branch nil
               :body (surface-where-body node)
               :span span)))
       (elaborate-let-infer-node state context let-node
                                 :threaded-body-p threaded-body-p))))))

(defun elaborate-where-check (state context node expected-type &key threaded-body-p)
  (let ((*verification-evidence* *verification-evidence*))
    (ecase (surface-where-kind node)
    (:bindings
     (let ((bindings (where-binding-entries node)))
       (multiple-value-bind (body-core specs)
           (elaborate-where-binding-specs
            state context bindings
            (lambda (cur)
              (if threaded-body-p
                  (elaborate-threaded-body-check
                   state cur (surface-where-body node) expected-type)
                  (elaborate-check
                   state cur (surface-where-body node) expected-type))))
         (wrap-record-value-lets specs body-core))))
    (:open
     (let* ((span (surface-span node))
            (let-node
              (make-surface-let
               :pattern (make-surface-open-pattern
                         :name nil :span span)
               :value (surface-where-target node)
               :else-branch nil
               :body (surface-where-body node)
               :span span)))
       (elaborate-let-check-node
        state context let-node expected-type
        :threaded-body-p threaded-body-p))))))

;;; Threaded do blocks

(defun threaded-normalize-result-type (type)
  (unwrap-semantic-multiplicity
   (unwrap-semantic-newtype (force-semantic-value type))))

(defun threaded-do-token-entries (state context node)
  (let ((entries nil)
        (seen nil))
    (dolist (token (surface-do-tokens node))
      (let ((name (surface-do-token-name token))
            (span (surface-do-token-span token)))
        (when (member name seen :test #'string=)
          (elaborate-fail
           :duplicate-binding
           (format nil "duplicate do token ~S" name)
           node
           :span span
           :details (list :name name)))
        (push name seen)
        (multiple-value-bind (index binding)
            (elaborate-context-lookup context name)
          (unless binding
            (elaborate-fail
             :unknown-name
             (format nil "do token ~S is not bound in scope" name)
             node
             :span span
             :details (list :name name)))
          (let* ((type (kernel-binding-type binding))
                 (multiplicity
                   (core-expression-known-multiplicity
                    state context
                    (make-core-var :index index :span span))))
            (record-local-binding-occurrence
             state name span type
             (kernel-binding-span binding)
             :multiplicity multiplicity
             :context context)
            (push (make-threaded-token
                   :name name
                   :type type
                   :multiplicity multiplicity
                   :span span)
                  entries)))))
    (nreverse entries)))

(defun threaded-result-pattern (user-pattern record-type tokens value-node)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (field-names (mapcar #'core-field-name fields))
         (has-result (member "result" field-names :test #'equal))
         (entries nil))
    (unless (or has-result
                (surface-wildcard-pattern-p user-pattern))
      (elaborate-fail
       :missing-field
       "operation result record has no result field"
       value-node
       :details (list :field "result")))
    (dolist (field fields)
      (let ((name (core-field-name field)))
        (cond
          ((string= name "result")
           (push (make-surface-record-pattern-entry
                  :key name
                  :pattern user-pattern
                  :span (surface-span user-pattern))
                 entries))
          (t
           (let ((token
                   (find name tokens
                         :key #'threaded-token-name
                         :test #'string=)))
             (when token
               (push (make-surface-record-pattern-entry
                      :key name
                      :pattern (make-surface-variable-pattern
                                :name name
                                :span (threaded-token-span token))
                      :span (threaded-token-span token))
                     entries)))))))
    (make-surface-record-pattern
     :entries (nreverse entries)
     :span (surface-span user-pattern))))

(defun threaded-token-pattern (record-type tokens span)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (entries nil))
    (dolist (field fields)
      (let* ((name (core-field-name field))
             (token (find name tokens
                          :key #'threaded-token-name
                          :test #'string=)))
        (when token
          (let ((token-span (threaded-token-span token)))
            (push (make-surface-record-pattern-entry
                   :key name
                   :pattern (make-surface-variable-pattern
                             :name name
                             :span token-span)
                   :span token-span)
                  entries)))))
    (make-surface-record-pattern
     :entries (nreverse entries)
     :span span)))

(defun threaded-update-tokens-for-record
    (state body-context fields tokens)
  (let ((result nil))
    (dolist (token tokens)
      (let* ((name (threaded-token-name token))
             (field (find name fields
                          :key #'core-field-name
                          :test #'string=)))
        (cond
          (field
           (multiple-value-bind (index binding)
               (elaborate-context-lookup body-context name)
             (unless binding
               (elaborate-fail
                :threaded-token-missing
                (format nil "token ~S is not bound after let! binding"
                        name)
                nil
                :span (threaded-token-span token)))
             (push (make-threaded-token
                    :name name
                    :type (kernel-binding-type binding)
                    :multiplicity
                    (core-expression-known-multiplicity
                     state body-context
                     (make-core-var
                      :index index
                      :span (threaded-token-span token)))
                    :span (threaded-token-span token))
                   result)))
          (t
           (push (make-threaded-token
                  :name name
                  :type (threaded-token-type token)
                  :multiplicity (threaded-token-multiplicity token)
                  :span (threaded-token-span token))
                 result)))))
    (nreverse result)))

(defun elaborate-threaded-let-result-infer
    (state context node rhs-core rhs-type record-type)
  (let* ((pattern (surface-let-pattern node))
         (body-surface (surface-let-body node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (result-field
           (find "result" fields
                 :key #'core-field-name
                 :test #'string=)))
    (unless result-field
      (elaborate-fail
       :missing-field
       "operation result combination has no result field"
       node
       :details (list :field "result")))
    (let* ((rhs-mult
             (core-expression-known-multiplicity
              state context rhs-core))
           (token-pattern
             (threaded-token-pattern
              record-type (elaboration-state-threaded-token-scope state) span))
           (token-plan
             (elaborate-pattern
              state context token-pattern rhs-type rhs-mult)))
      (record-pattern-plan-bindings state token-plan token-pattern context)
      (let* ((body-context
               (extend-context-with-subject-and-pattern
                context rhs-type token-plan span))
             (new-tokens
               (threaded-update-tokens-for-record
                state body-context fields (elaboration-state-threaded-token-scope state)))
             (subject-index
               (multiple-value-bind (index binding)
                   (elaborate-context-lookup
                    body-context *pattern-subject-temp-name*)
                 (declare (ignore binding))
                 index))
             (subject-core
               (make-core-var :index subject-index :span span))
             (result-projection
               (make-core-projection
                :object subject-core :key "result" :span span))
             (result-type
               (progn
                 (resolve-ready-constraints state)
                 (infer-core-term
                  global-env body-context result-projection)))
             (result-mult
               (core-expression-known-multiplicity
                state body-context result-projection))
             (result-erased
               (or (eq result-mult :erased)
                   (sem-universe-p result-type)))
             (stored-result-mult
               (if result-erased :default result-mult))
             (body-depth (kernel-context-depth body-context))
             (result-binder
               (make-core-binder
                :name *pattern-subject-temp-name*
                :type (readback-value result-type body-depth)
                :multiplicity stored-result-mult
                :visibility :explicit
                :relevance (if result-erased :erased :runtime)
                :span span))
             (result-context
               (kernel-context-extend
                body-context
                *pattern-subject-temp-name*
                result-type
                :multiplicity stored-result-mult
                :relevance (if result-erased :erased :runtime)
                :span span))
             (result-var (make-core-var :index 0 :span span))
             (result-neutral (make-sem-neutral-var body-depth))
             (result-type-meta
               (when (and else-surface else-handler-p)
                 (fresh-elaboration-type-meta
                  state context span :threaded-let-result))))
        (unless (or else-surface
                    (pattern-exhaustive-p
                     state result-context pattern result-type))
          (elaborate-fail
           :non-exhaustive-pattern
           "refutable pattern binding requires an else branch"
           node
           :details (list :pattern pattern)))
        (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope new-tokens))
          (when (and else-surface else-handler-p
                     (handler-surface-branches else-surface))
            (multiple-value-bind (match-core match-type)
                (elaborate-let-else-branches-core
                 state result-context pattern body-surface else-surface
                 result-var result-type result-type-meta span
                 :threaded-body-p t)
              (let* ((result-let
                       (make-core-let
                        :binder result-binder
                        :value result-projection
                        :body match-core
                        :span span))
                     (wrapped
                       (wrap-let-pattern-bindings
                        result-let token-plan base-depth))
                     (full-core
                       (make-pattern-subject-let
                        rhs-core rhs-type wrapped base-depth
                        span rhs-mult)))
                (return-from elaborate-threaded-let-result-infer
                  (values full-core match-type)))))
          (multiple-value-bind (fallback-core fallback-type)
              (cond
                ((null else-surface)
                 (values nil nil))
                (else-handler-p
                 (elaborate-else-handler-core
                  state result-context pattern else-surface
                  result-var result-type result-neutral
                  result-type-meta span))
                (t
                 (elaborate-threaded-body-infer
                  state body-context else-surface)))
            (let ((fail-depth
                    (if else-handler-p
                        (kernel-context-depth result-context)
                        body-depth))
                  (success-fn
                    (lambda (leaf-context bindings refinements
                             refined-result-type)
                      (declare (ignore refinements refined-result-type))
                      (let* ((success-context
                               (extend-match-context
                                state leaf-context bindings))
                             (raw-body
                               (elaborate-threaded-body-infer
                                state success-context body-surface))
                             (wrapped-body
                               (wrap-match-bindings
                                raw-body bindings
                                (kernel-context-depth leaf-context)))
                             (body-type
                               (infer-core-term
                                global-env leaf-context wrapped-body)))
                        (values wrapped-body body-type)))))
              (multiple-value-bind (match-core match-type)
                  (compile-pattern-items
                   state result-context
                   (list (list pattern result-var result-type
                               result-neutral result-mult))
                   nil
                   fallback-core fallback-type fail-depth
                   nil nil success-fn)
                (when fallback-type
                  (ensure-elaborate-type-compatible
                   state match-type fallback-type context base-depth
                   span node :code :branch-type-mismatch))
                (let* ((result-let
                         (make-core-let
                          :binder result-binder
                          :value result-projection
                          :body match-core
                          :span span))
                       (wrapped
                         (wrap-let-pattern-bindings
                          result-let token-plan base-depth))
                       (full-core
                         (make-pattern-subject-let
                          rhs-core rhs-type wrapped base-depth
                          span rhs-mult)))
                  (values full-core match-type))))))))))

(defun elaborate-threaded-let-result-check
    (state context node expected-type rhs-core rhs-type record-type)
  (let* ((pattern (surface-let-pattern node))
         (body-surface (surface-let-body node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (result-field
           (find "result" fields
                 :key #'core-field-name
                 :test #'string=)))
    (declare (ignore global-env))
    (unless result-field
      (elaborate-fail
       :missing-field
       "operation result combination has no result field"
       node
       :details (list :field "result")))
    (let* ((rhs-mult
             (core-expression-known-multiplicity
              state context rhs-core))
           (token-pattern
             (threaded-token-pattern
              record-type (elaboration-state-threaded-token-scope state) span))
           (token-plan
             (elaborate-pattern
              state context token-pattern rhs-type rhs-mult)))
      (record-pattern-plan-bindings state token-plan token-pattern context)
      (let* ((body-context
               (extend-context-with-subject-and-pattern
                context rhs-type token-plan span))
             (new-tokens
               (threaded-update-tokens-for-record
                state body-context fields (elaboration-state-threaded-token-scope state)))
             (subject-index
               (multiple-value-bind (index binding)
                   (elaborate-context-lookup
                    body-context *pattern-subject-temp-name*)
                 (declare (ignore binding))
                 index))
             (subject-core
               (make-core-var :index subject-index :span span))
             (result-projection
               (make-core-projection
                :object subject-core :key "result" :span span))
             (result-type
               (progn
                 (resolve-ready-constraints state)
                 (infer-core-term
                  (elaboration-state-global-env state)
                  body-context result-projection)))
             (result-mult
               (core-expression-known-multiplicity
                state body-context result-projection))
             (result-erased
               (or (eq result-mult :erased)
                   (sem-universe-p result-type)))
             (stored-result-mult
               (if result-erased :default result-mult))
             (body-depth (kernel-context-depth body-context))
             (result-binder
               (make-core-binder
                :name *pattern-subject-temp-name*
                :type (readback-value result-type body-depth)
                :multiplicity stored-result-mult
                :visibility :explicit
                :relevance (if result-erased :erased :runtime)
                :span span))
             (result-context
               (kernel-context-extend
                body-context
                *pattern-subject-temp-name*
                result-type
                :multiplicity stored-result-mult
                :relevance (if result-erased :erased :runtime)
                :span span))
             (result-var (make-core-var :index 0 :span span))
             (result-neutral (make-sem-neutral-var body-depth)))
        (unless (or else-surface
                    (pattern-exhaustive-p
                     state result-context pattern result-type))
          (elaborate-fail
           :non-exhaustive-pattern
           "refutable pattern binding requires an else branch"
           node
           :details (list :pattern pattern)))
        (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope new-tokens))
          (when (and else-surface else-handler-p
                     (handler-surface-branches else-surface))
            (let* ((match-core
                     (elaborate-let-else-branches-core
                      state result-context pattern body-surface else-surface
                      result-var result-type expected-type span
                      :threaded-body-p t))
                   (result-let
                     (make-core-let
                      :binder result-binder
                      :value result-projection
                      :body match-core
                      :span span))
                   (wrapped
                     (wrap-let-pattern-bindings
                      result-let token-plan base-depth)))
              (return-from elaborate-threaded-let-result-check
                (make-pattern-subject-let
                 rhs-core rhs-type wrapped base-depth span rhs-mult))))
          (let* ((fallback-core
                   (cond
                     ((null else-surface) nil)
                     (else-handler-p
                      (elaborate-else-handler-core
                       state result-context pattern else-surface
                       result-var result-type result-neutral
                       expected-type span))
                     (t
                      (elaborate-threaded-body-check
                       state body-context else-surface expected-type))))
                 (fail-depth
                   (if else-handler-p
                       (kernel-context-depth result-context)
                       body-depth))
                 (result-type-term
                   (readback-value
                    expected-type
                    (kernel-context-depth result-context)))
                 (success-fn
                   (lambda (leaf-context bindings refinements
                            refined-result-type)
                     (declare (ignore refinements))
                     (let* ((body-type
                              (or refined-result-type expected-type))
                            (success-context
                              (extend-match-context
                               state leaf-context bindings))
                            (raw-body
                              (elaborate-threaded-body-check
                               state success-context body-surface
                               body-type))
                            (wrapped-body
                              (wrap-match-bindings
                               raw-body bindings
                               (kernel-context-depth leaf-context))))
                       (values wrapped-body body-type)))))
            (multiple-value-bind (match-core match-type)
                (compile-pattern-items
                 state result-context
                 (list (list pattern result-var result-type
                             result-neutral result-mult))
                 nil
                 fallback-core
                 (when fallback-core expected-type)
                 fail-depth
                 expected-type
                 result-type-term
                 success-fn)
              (declare (ignore match-type))
              (let* ((result-let
                       (make-core-let
                        :binder result-binder
                        :value result-projection
                        :body match-core
                        :span span))
                     (wrapped
                       (wrap-let-pattern-bindings
                        result-let token-plan base-depth)))
                (make-pattern-subject-let
                 rhs-core rhs-type wrapped base-depth span rhs-mult)))))))))

(defun elaborate-threaded-let-record-infer
    (state context node rhs-core rhs-type record-type)
  (let* ((pattern (surface-let-pattern node))
         (body-surface (surface-let-body node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (synth-pattern
           (threaded-result-pattern
            pattern record-type (elaboration-state-threaded-token-scope state) node)))
    (let* ((rhs-mult
             (core-expression-known-multiplicity
              state context rhs-core))
           (plan (elaborate-pattern
                  state context synth-pattern rhs-type rhs-mult)))
      (when (pattern-plan-refutable-p plan)
        (elaborate-fail
         :unsupported-choice-pattern
         "refutable patterns are not supported in let! bindings"
         node))
      (record-pattern-plan-bindings state plan synth-pattern context)
      (let* ((body-context
               (extend-context-with-subject-and-pattern
                context rhs-type plan span))
             (new-tokens
               (threaded-update-tokens-for-record
                state body-context fields (elaboration-state-threaded-token-scope state))))
        (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope new-tokens))
          (let* ((body-core
                   (elaborate-threaded-body-infer
                    state body-context body-surface))
                 (wrapped
                   (wrap-let-pattern-bindings body-core plan base-depth))
                 (full-core
                   (make-pattern-subject-let
                    rhs-core rhs-type wrapped base-depth span rhs-mult))
                 (result-type
                   (infer-core-term global-env context full-core)))
            (values full-core result-type)))))))

(defun elaborate-threaded-let-record-check
    (state context node expected-type rhs-core rhs-type record-type)
  (let* ((pattern (surface-let-pattern node))
         (body-surface (surface-let-body node))
         (span (surface-span node))
         (base-depth (kernel-context-depth context))
         (fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (synth-pattern
           (threaded-result-pattern
            pattern record-type (elaboration-state-threaded-token-scope state) node)))
    (let* ((rhs-mult
             (core-expression-known-multiplicity
              state context rhs-core))
           (plan (elaborate-pattern
                  state context synth-pattern rhs-type rhs-mult)))
      (when (pattern-plan-refutable-p plan)
        (elaborate-fail
         :unsupported-choice-pattern
         "refutable patterns are not supported in let! bindings"
         node))
      (record-pattern-plan-bindings state plan synth-pattern context)
      (let* ((body-context
               (extend-context-with-subject-and-pattern
                context rhs-type plan span))
             (new-tokens
               (threaded-update-tokens-for-record
                state body-context fields (elaboration-state-threaded-token-scope state))))
        (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope new-tokens))
          (let* ((body-core
                   (elaborate-threaded-body-check
                    state body-context body-surface expected-type))
                 (wrapped
                   (wrap-let-pattern-bindings body-core plan base-depth)))
            (make-pattern-subject-let
             rhs-core rhs-type wrapped base-depth span rhs-mult)))))))

(defun elaborate-threaded-let-infer (state context node)
  (multiple-value-bind (rhs-core rhs-type)
      (elaborate-infer state context (surface-let-value node))
    (let ((normalized (threaded-normalize-result-type rhs-type)))
      (if (sem-record-type-p normalized)
          (if (or (surface-let-else-branch node)
                  (not (pattern-irrefutable-p
                        (surface-let-pattern node))))
              (elaborate-threaded-let-result-infer
               state context node rhs-core rhs-type normalized)
              (elaborate-threaded-let-record-infer
               state context node rhs-core rhs-type normalized))
          (elaborate-fail
           :threaded-result-not-record
           "operation result in let! must be a combination with active token fields"
           node
           :actual rhs-type)))))

(defun elaborate-threaded-let-check (state context node expected-type)
  (multiple-value-bind (rhs-core rhs-type)
      (elaborate-infer state context (surface-let-value node))
    (let ((normalized (threaded-normalize-result-type rhs-type)))
      (if (sem-record-type-p normalized)
          (if (or (surface-let-else-branch node)
                  (not (pattern-irrefutable-p
                        (surface-let-pattern node))))
              (elaborate-threaded-let-result-check
               state context node expected-type
               rhs-core rhs-type normalized)
              (elaborate-threaded-let-record-check
               state context node expected-type
               rhs-core rhs-type normalized))
          (elaborate-fail
           :threaded-result-not-record
           "operation result in let! must be a combination with active token fields"
           node
           :actual rhs-type)))))

(defun elaborate-threaded-body-infer (state context body)
  (cond
    ((surface-let-p body)
     (if (surface-let-threaded-p body)
         (elaborate-threaded-let-infer state context body)
         (elaborate-let-infer-node state context body :threaded-body-p t)))
    ((surface-if-p body)
     (elaborate-if-infer state context body :threaded-body-p t))
    ((surface-match-p body)
     (elaborate-match-infer state context body :threaded-body-p t))
    ((surface-where-p body)
     (elaborate-where-infer state context body :threaded-body-p t))
    (t
     (elaborate-infer state context body))))

(defun elaborate-threaded-body-check (state context body expected-type)
  (cond
    ((surface-let-p body)
     (if (surface-let-threaded-p body)
         (elaborate-threaded-let-check state context body expected-type)
         (elaborate-let-check-node
          state context body expected-type :threaded-body-p t)))
    ((surface-if-p body)
     (elaborate-if-check state context body expected-type :threaded-body-p t))
    ((surface-match-p body)
     (elaborate-match-check state context body expected-type :threaded-body-p t))
    ((surface-where-p body)
     (elaborate-where-check state context body expected-type :threaded-body-p t))
    (t
     (elaborate-check state context body expected-type))))

(defun elaborate-do-infer (state context node)
  (let ((tokens (threaded-do-token-entries state context node)))
    (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope tokens))
      (elaborate-threaded-body-infer
       state context (surface-do-body node)))))

(defun elaborate-do-check (state context node expected-type)
  (let ((tokens (threaded-do-token-entries state context node)))
    (with-elaboration-state-slots state ((elaboration-state-threaded-token-scope tokens))
      (elaborate-threaded-body-check
       state context (surface-do-body node) expected-type))))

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
    (let ((first-implicit
            (surface-lambda-implicit-parameters (first branches))))
      (dolist (branch branches)
        (unless (= (length (surface-lambda-implicit-parameters branch))
                   (length first-implicit))
          (elaborate-fail
           :binder-mismatch
           "all branches must bind the same implicit parameters"
           branch)))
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
             (param-items
               (loop for index from 0 below param-count
                     for expected-binder in expected-binders
                     collect (list nil
                                   (make-core-var
                                    :index (- param-count 1 index)
                                    :span span)
                                   (nth index param-domains)
                                   (nth index prior-values)
                                   (core-effective-binder-multiplicity
                                    expected-binder)))))
        (let ((coverage-matrix
                (branch-pattern-matrix-rows branches param-count)))
          (unless (branch-patterns-covered-p
                   state param-domains prior-values coverage-matrix
                   (kernel-context-depth cur))
            (setf (elaboration-state-definition-coverage-complete-p state) nil)))
        (let* ((body-core
                 (compile-branch-decision-tree
                  state cur param-items result-type branches span))
               (lambda-core
                 (make-core-lam-group
                  :binders binders
                  :body body-core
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
            (multiple-value-bind (type-core type-semantic multiplicity erased)
                (elaborate-binder-annotation
                 state cur annotation parameter)
              (let ((relevance (if erased :erased :runtime)))
                (record-parameter-occurrence
                 state name
                 (surface-variable-pattern-span pattern)
                 type-semantic
                 (surface-pattern-parameter-span parameter)
                 :multiplicity multiplicity
                 :context cur)
                (push (make-core-binder
                       :name name
                       :type type-core
                       :multiplicity (stored-multiplicity multiplicity)
                       :visibility :explicit
                       :relevance relevance
                       :span (surface-pattern-parameter-span parameter))
                      binders)
                (setf cur
                      (kernel-context-extend
                       cur name type-semantic
                       :multiplicity (stored-multiplicity multiplicity)
                       :relevance relevance
                       :span (surface-pattern-parameter-span parameter))))))))
      (multiple-value-bind (result-core result-semantic result-multiplicity
                            result-erased)
          (elaborate-surface-type-annotation state cur result-annotation)
        (declare (ignore result-semantic))
        (let* ((pi-term
                 (make-core-pi-group
                  :binders (nreverse binders)
                  :result (annotation-multiplicity-core
                           result-core result-multiplicity)
                  :result-multiplicity (if result-erased
                                           :default
                                           result-multiplicity)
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

(defun mutual-recursive-node-keys (keys edges-fn)
  "Given node KEYS and EDGES-FN returning neighbor keys, return a hash-table
marking every key that lies on a directed cycle (SCC size > 1 or self-loop)."
  (let ((index-map (make-hash-table :test #'equal))
        (lowlink-map (make-hash-table :test #'equal))
        (on-stack (make-hash-table :test #'equal))
        (recursive (make-hash-table :test #'equal))
        (stack nil)
        (next-index 0))
    (labels ((strongconnect (v)
               (setf (gethash v index-map) next-index
                     (gethash v lowlink-map) next-index
                     (gethash v on-stack) t)
               (incf next-index)
               (push v stack)
               (dolist (w (funcall edges-fn v))
                 (cond
                   ((null (gethash w index-map))
                    (strongconnect w)
                    (setf (gethash v lowlink-map)
                          (min (gethash v lowlink-map)
                               (gethash w lowlink-map))))
                   ((gethash w on-stack)
                    (setf (gethash v lowlink-map)
                          (min (gethash v lowlink-map)
                               (gethash w index-map))))))
               (when (= (gethash v lowlink-map) (gethash v index-map))
                 (let ((scc nil))
                   (loop
                     (let ((w (pop stack)))
                       (remhash w on-stack)
                       (push w scc)
                       (when (equal w v) (return))))
                   (cond
                     ((> (length scc) 1)
                      (dolist (k scc)
                        (setf (gethash k recursive) t)))
                     ((member v (funcall edges-fn v) :test #'equal)
                      (setf (gethash v recursive) t)))))))
      (dolist (k keys)
        (unless (gethash k index-map)
          (strongconnect k))))
    recursive))

(defun core-term-references-free-var-p (term target &optional (depth 0))
  "Return T if core TERM references de Bruijn variable (+ TARGET DEPTH)."
  (when term
    (typecase term
      (core-var (= (core-var-index term) (+ target depth)))
      (core-global nil)
      (core-literal nil)
      (core-meta nil)
      (core-universe
       (core-term-references-free-var-p (core-universe-level term) target depth))
      (core-pi-group
       (let ((d depth))
         (or (loop for b in (core-pi-group-binders term)
                   thereis (prog1 (core-term-references-free-var-p
                                   (core-binder-type b) target d)
                             (incf d)))
             (core-term-references-free-var-p
              (core-pi-group-result term) target d))))
      (core-lam-group
       (let ((d depth))
         (or (loop for b in (core-lam-group-binders term)
                   thereis (prog1 (core-term-references-free-var-p
                                   (core-binder-type b) target d)
                             (incf d)))
             (core-term-references-free-var-p
              (core-lam-group-body term) target d))))
      (core-app-group
       (or (core-term-references-free-var-p
            (core-app-group-function term) target depth)
           (some (lambda (a)
                   (core-term-references-free-var-p a target depth))
                 (core-app-group-arguments term))))
      (core-record-type
       (let ((d depth))
         (loop for f in (core-record-type-fields term)
               thereis (prog1 (core-term-references-free-var-p
                               (core-field-type f) target d)
                         (incf d)))))
      (core-record-value
       (some (lambda (e)
               (core-term-references-free-var-p
                (core-record-entry-value e) target depth))
             (core-record-value-entries term)))
      (core-projection
       (core-term-references-free-var-p
        (core-projection-object term) target depth))
      (core-let
       (or (core-term-references-free-var-p
            (core-let-value term) target depth)
           (and (core-let-binder term)
                (core-term-references-free-var-p
                 (core-binder-type (core-let-binder term)) target depth))
           (core-term-references-free-var-p
            (core-let-body term) target (1+ depth))))
      (core-choice
       (some (lambda (spec)
               (some (lambda (pt)
                       (core-term-references-free-var-p pt target depth))
                     (core-constructor-spec-payload-types spec)))
             (core-choice-constructors term)))
      (core-constructor
       (or (core-term-references-free-var-p
            (core-constructor-owner term) target depth)
           (some (lambda (a)
                   (core-term-references-free-var-p a target depth))
                 (core-constructor-arguments term))))
      (core-case
       (or (core-term-references-free-var-p
            (core-case-scrutinee term) target depth)
           (core-term-references-free-var-p
            (core-case-scrutinee-type term) target depth)
           (core-term-references-free-var-p
            (core-case-result-type term) target depth)
           (core-term-references-free-var-p
            (core-case-motive term) target depth)
           (some (lambda (alt)
                   (let ((d (+ depth
                               (length (core-case-alternative-index-binders alt))
                               (length (core-case-alternative-binders alt)))))
                     (core-term-references-free-var-p
                      (core-case-alternative-body alt) target d)))
                 (core-case-alternatives term))))
      (core-rec-group
       (let* ((ents (core-rec-group-entries term))
              (n (length ents)))
         (or (some (lambda (e)
                     (core-term-references-free-var-p
                      (core-rec-entry-type e) target depth))
                   ents)
             (some (lambda (e)
                     (core-term-references-free-var-p
                      (core-rec-entry-body e) target (+ depth n)))
                   ents))))
      (core-newtype
       (core-term-references-free-var-p
        (core-newtype-underlying term) target depth))
      (core-coerce
       (core-term-references-free-var-p (core-coerce-term term) target depth))
      (core-multiplicity
       (core-term-references-free-var-p
        (core-multiplicity-type term) target depth))
      (core-refl
       (or (core-term-references-free-var-p (core-refl-type term) target depth)
           (core-term-references-free-var-p (core-refl-value term) target depth)))
      (core-rewrite
       (or (core-term-references-free-var-p (core-rewrite-motive term) target depth)
           (core-term-references-free-var-p (core-rewrite-proof term) target depth)
           (core-term-references-free-var-p (core-rewrite-value term) target depth)))
      (core-acc
       (or (some (lambda (ty) (core-term-references-free-var-p ty target depth))
                 (core-acc-types term))
           (core-term-references-free-var-p (core-acc-relation term) target depth)
           (some (lambda (idx) (core-term-references-free-var-p idx target depth))
                 (core-acc-indices term))))
      (core-acc-intro
       (or (some (lambda (ty) (core-term-references-free-var-p ty target depth))
                 (core-acc-intro-types term))
           (core-term-references-free-var-p (core-acc-intro-relation term) target depth)
           (some (lambda (idx) (core-term-references-free-var-p idx target depth))
                 (core-acc-intro-indices term))
           (core-term-references-free-var-p (core-acc-intro-below term) target depth)))
      (core-wf-rec
       (or (core-term-references-free-var-p (core-wf-rec-evidence term) target depth)
           (core-term-references-free-var-p (core-wf-rec-step term) target depth)
           (some (lambda (idx) (core-term-references-free-var-p idx target depth))
                 (core-wf-rec-indices term))))
      (t nil))))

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
        ((surface-instance-binding-p item)
         (elaborate-fail :unsupported-syntax
                         "impl declarations are only allowed in top-level mutual blocks"
                         item))
        (t
         (elaborate-fail :unsupported-syntax
                         "mutual block only allows signatures and definitions"
                         item))))
    (setf bindings (nreverse bindings))
    (dolist (name signature-names)
      (unless (member name binding-names :test #'string=)
        (elaborate-fail :missing-definition
                        (format nil "signature ~S has no mutual definition" name)
                        node
                        :details (list :name name))))
    (let* ((entries
             (loop for binding in bindings
                   collect
                   (let* ((name (surface-binding-name binding))
                          (value (surface-binding-value binding))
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
                              (t nil))))
                     (cond
                       (annotation-node
                        (multiple-value-bind (type-core type-semantic)
                            (elaborate-surface-type state context annotation-node)
                          (list name type-core type-semantic binding)))
                       ((surface-type-forming-definition-p value)
                        (let* ((type-core
                                 (elaborate-mutual-type-signature state context value))
                               (type-semantic
                                 (eval-core
                                  type-core
                                  (kernel-env-for-depth (kernel-context-depth context))
                                  (elaboration-state-global-env state))))
                          (list name type-core type-semantic binding)))
                       (t
                        (elaborate-fail
                         :missing-annotation
                         (format nil
                                 "mutual member ~S requires a type signature"
                                 name)
                         binding)))))))
      (let* ((global-env (elaboration-state-global-env state))
             (group-context context))
        (dolist (entry entries)
          (let ((name (first entry))
                (type-semantic (third entry))
                (binding (fourth entry)))
            (setf group-context
                  (kernel-context-extend
                   group-context name type-semantic
                   :relevance (if (mc-erased-type-p type-semantic)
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
          (let* ((ordered-core-entries (nreverse core-entries))
                 (n (length ordered-core-entries))
                 (value-indices
                   (loop for entry in entries
                         for idx from 0
                         unless (core-type-level-result-p (second entry))
                           collect idx))
                 (recursive-indices
                   (mutual-recursive-node-keys
                    value-indices
                    (lambda (u)
                      (let ((body (core-rec-entry-body
                                   (nth u ordered-core-entries))))
                        (loop for v in value-indices
                              when (core-term-references-free-var-p
                                    body (- n 1 v))
                                collect v))))))
            (dolist (idx value-indices)
              (when (gethash idx recursive-indices)
                (let* ((entry (nth idx entries))
                       (name (first entry))
                       (binding (fourth entry)))
                  (unless (surface-binding-recursive-p binding)
                    (elaborate-fail
                     :invalid-recursion
                     (format nil
                             "recursive definition ~S in mutual block must use '<-'"
                             name)
                     binding
                     :details (list :name name))))))
            (let* ((group-core
                     (make-core-rec-group
                      :entries ordered-core-entries
                      :span (surface-span node)))
                   (group-type
                     (infer-core-term global-env context group-core)))
              (values group-core group-type))))))))

(defun section-synthetic-lambda (node)
  (let ((span (surface-span node)))
    (make-surface-lambda
     :implicit-parameters nil
     :implicit-constraints nil
     :parameters
     (list
      (make-surface-pattern-parameter
       :pattern (make-surface-variable-pattern :name "_" :span span)
       :annotation nil
       :span span))
     :result-annotation nil
     :body (surface-section-body node)
     :span span)))

(defun elaborate-section-infer (state context node)
  (elaborate-lambda-infer
   state context (section-synthetic-lambda node)))

(defun elaborate-section-check (state context node expected-type)
  (elaborate-lambda-check
   state context (section-synthetic-lambda node) expected-type))

(defun elaborate-hole-infer (state context node)
  (let* ((span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (type-core (make-core-universe
                     :level (make-core-global :id "std:Z" :span span)
                     :span span))
         (type-semantic (eval-core type-core nil global-env))
         (type-meta-core
           (fresh-elab-meta state type-semantic context span :hole-type))
         (type-meta-cell (core-meta-cell type-meta-core))
         (type-meta-value (meta-semantic-value type-meta-cell span))
         (core (fresh-elab-meta state type-meta-value context span :typed-hole))
         (cell (core-meta-cell core)))
    (push (make-elab-hole :meta-cell cell
                          :expected-type nil
                          :context context
                          :span span
                          :name (surface-hole-name node))
          (elaboration-state-holes state))
    (values core type-meta-value)))

(defun elaborate-hole-check
    (state context node expected-type)
  (let* ((span (surface-span node))
         (core (fresh-elab-meta state expected-type context span :typed-hole))
         (cell (core-meta-cell core)))
    (push (make-elab-hole :meta-cell cell
                          :expected-type expected-type
                          :context context
                          :span span
                          :name (surface-hole-name node))
          (elaboration-state-holes state))
    core))

(defun desugar-rewrite-block (surface)
  (let ((steps (surface-rewrite-block-steps surface)))
    (unless steps
      (elaborate-fail
       :arity-mismatch
       "rewrite block expects at least one proof and a final expression"
       surface))
    (let ((result (surface-rewrite-block-final surface)))
      (dolist (step (reverse (copy-list steps)) result)
        (setf result
              (make-surface-application
               :function (make-surface-variable
                          :name "rewrite"
                          :span (surface-span surface))
               :arguments (list step result)
               :span (surface-span step)))))))

(defun decide-application-p (state context surface)
  (and (surface-application-p surface)
       (surface-variable-p (surface-application-function surface))
       (string= (surface-variable-name
                 (surface-application-function surface))
                "decide")
       (surface-special-name-free-p state context "decide")))

(defun prelude-dec-type (global-env proposition-type)
  (handler-case
      (let* ((definition (lookup-core-definition global-env "std:Dec"))
             (body (and definition (core-definition-body definition))))
        (when body
          (let ((dec-fun (force-semantic-value (eval-core body nil global-env))))
            (force-semantic-value
             (apply-semantic-function dec-fun (list proposition-type))))))
    (error () nil)))

(defun elaborate-decide (state context surface expected-type)
  (let ((arguments (surface-application-arguments surface))
        (global-env (elaboration-state-global-env state))
        (context (ensure-kernel-context context)))
    (unless (= (length arguments) 1)
      (elaborate-fail :arity-mismatch
                      "decide expects exactly one Dec argument"
                      surface))
    (let ((dec-surface (first arguments))
          (depth (kernel-context-depth context)))
      (multiple-value-bind (dec-core prop-type dec-of-prop)
          (let ((forced-expected (and expected-type
                                      (force-semantic-value expected-type))))
            (if (and forced-expected (not (sem-meta-p forced-expected)))
                (let ((expected-dec (prelude-dec-type global-env forced-expected)))
                  (unless (and expected-dec (sem-choice-type-p expected-dec))
                    (elaborate-fail :type-mismatch
                                    "decide could not form a Dec target type"
                                    surface))
                  (values (elaborate-check state context dec-surface expected-dec)
                          forced-expected
                          expected-dec))
                (multiple-value-bind (inferred-core inferred-type)
                    (elaborate-infer state context dec-surface)
                  (let ((forced-type (force-semantic-value inferred-type)))
                    (unless (sem-choice-type-p forced-type)
                      (elaborate-fail :type-mismatch
                                      "decide expects an argument of type Dec(P)"
                                      dec-surface
                                      :actual inferred-type))
                    (let* ((yes-spec
                             (find-if
                              (lambda (spec)
                                (string= (core-constructor-spec-name spec)
                                         "Yes"))
                              (sem-choice-constructor-specs forced-type)))
                           (payloads
                             (and yes-spec
                                  (eval-choice-payload-types forced-type yes-spec)))
                           (prop-type
                             (and payloads
                                  (force-semantic-value (first payloads))))
                           (dec-of-prop
                             (and prop-type
                                  (prelude-dec-type global-env prop-type))))
                      (unless (and (listp payloads)
                                   (= (length payloads) 1)
                                   dec-of-prop
                                   (convert-type forced-type dec-of-prop))
                        (elaborate-fail :type-mismatch
                                        "decide expects an argument of type Dec(P)"
                                        dec-surface
                                        :actual inferred-type))
                      (when expected-type
                        (ensure-elaborate-type-compatible
                         state expected-type prop-type context depth
                         (surface-span surface) surface))
                      (values inferred-core prop-type dec-of-prop))))))
        (handler-case
            (kernel-check-type-term-globals
             dec-core global-env (elaboration-state-current-definition-id state))
          (core-type-error (condition)
            (elaborate-fail
             (core-type-error-code condition)
             (core-type-error-message condition)
             dec-surface)))
        (let* ((value
                 (handler-case
                     (force-semantic-value
                      (kernel-evaluate-type global-env context dec-core))
                   (core-eval-error (condition)
                     (elaborate-fail
                      :decide-stuck
                      (format nil "decide evaluation failed: ~A"
                              (core-eval-error-message condition))
                      dec-surface))))
               (ctor-name (and (sem-constructor-p value)
                               (sem-constructor-name value)))
               (spec (and ctor-name
                          (find-choice-constructor-spec-by-key
                           dec-of-prop ctor-name
                           (sem-constructor-unique-id value))))
               (owner-ok (and spec
                              (convert-type (sem-constructor-owner value)
                                            dec-of-prop))))
          (unless (and ctor-name spec owner-ok)
            (elaborate-fail :decide-stuck
                            "decide failed: decider did not reduce to a Dec constructor"
                            dec-surface))
          (cond
            ((string= ctor-name "No")
             (elaborate-fail :decide-refuted
                             "decide failed: proposition was refuted by decider"
                             dec-surface))
            ((string= ctor-name "Yes")
             (let ((args (sem-constructor-arguments value)))
               (unless (= (length args) 1)
                 (elaborate-fail :decide-stuck
                                 "decide failed: unexpected Dec payload arity"
                                 dec-surface))
               (let ((proof-core (readback-value (first args) depth)))
                 (handler-case
                     (check-core-term global-env context proof-core prop-type)
                   (core-type-error (condition)
                     (elaborate-fail
                      :type-mismatch
                      (format nil "decide proof failed type check: ~A"
                              (core-type-error-message condition))
                      surface)))
                 (if expected-type
                     proof-core
                     (values proof-core prop-type)))))
            (t
             (elaborate-fail :decide-stuck
                             "decide failed: unexpected Dec constructor"
                             dec-surface))))))))

(defun elaborate-infer-raw (state context surface)
  (when (surface-rewrite-block-p surface)
    (return-from elaborate-infer-raw
      (elaborate-infer state context (desugar-rewrite-block surface))))
  (let ((context (ensure-kernel-context context))
        (global-env (elaboration-state-global-env state)))
    (cond
      ((surface-variable-p surface)
       (elaborate-variable-infer state context surface))
      ((surface-literal-p surface)
       (elaborate-literal-infer state context surface))
      ((decide-application-p state context surface)
       (elaborate-decide state context surface nil))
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
      ((surface-record-update-p surface)
       (elaborate-record-update-infer state context surface))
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
      ((surface-do-p surface)
       (elaborate-do-infer state context surface))
      ((surface-match-p surface)
       (elaborate-match-infer state context surface))
      ((surface-implicit-application-p surface)
       (elaborate-implicit-application-infer state context surface))
      ((surface-choice-p surface)
       (let ((core (elaborate-choice-type
                    state context surface (elaboration-state-current-choice-nominal-id state))))
         (values core (infer-core-term global-env context core))))
      ((surface-newtype-p surface)
       (if (surface-newtype-choice-p surface)
           (let* ((nominal-id
                    (or (elaboration-state-current-choice-nominal-id state)
                        (elaboration-state-current-definition-id state)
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
                      (or (elaboration-state-current-choice-nominal-id state)
                          (elaboration-state-current-definition-id state)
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
                       "impl expressions are not supported" surface))
      ((surface-mutual-p surface)
       (elaborate-mutual-infer state context surface))
      ((surface-section-p surface)
       (elaborate-section-infer state context surface))
      ((surface-sequence-p surface)
       (elaborate-sequence-infer state context surface))
      ((surface-import-p surface)
       (let* ((raw-path (surface-import-path surface))
              (path (resolve-module-spec-id state raw-path))
              (interface
                (cdr (assoc path
                            (elaboration-state-module-imports state)
                            :test #'string=))))
         (unless interface
           (elaborate-fail :unsupported-module
                           "imports require the module loader"
                           surface
                           :details (list :path raw-path)))
         (unless (module-interface-export-core interface)
           (elaborate-fail :module-no-export
                           (format nil "module ~S has no export" raw-path)
                           surface
                           :details (list :path raw-path)))
         (merge-module-ensures-contracts state interface)
         (values (core-shift (module-interface-export-core interface) 0 0)
                 (module-interface-export-type interface))))
      ((surface-import-impl-p surface)
       (elaborate-fail :unsupported-module
                       "import impl is not supported" surface))
      ((surface-export-p surface)
       (elaborate-fail :unsupported-module
                       "exports are not supported" surface))
      ((surface-export-impl-p surface)
       (elaborate-fail :unsupported-module
                       "export impl is not supported" surface))
      ((surface-export-instance-p surface)
       (elaborate-fail :unsupported-module
                       "exported instances are not supported"
                       surface))
      ((surface-total-p surface)
       (elaborate-surface-total state context surface))
      ((surface-multiplicity-p surface)
       (let ((kind (surface-multiplicity-kind surface)))
         (multiple-value-bind (core semantic multiplicity erased)
             (elaborate-surface-type-annotation
              state context surface)
           (declare (ignore semantic))
           (let ((wrapped
                   (wrap-annotation-type-core
                    core multiplicity (surface-span surface))))
             (values wrapped
                     (infer-core-term
                      (elaboration-state-global-env state)
                      context
                      wrapped))))))
      ((surface-where-p surface)
       (elaborate-where-infer state context surface))
      ((surface-hole-p surface)
       (elaborate-hole-infer state context surface))
      ((surface-impossible-p surface)
       (elaborate-fail :unsupported-impossible
                       "impossible is not supported" surface))
      ((surface-branches-p surface)
       (elaborate-branch-list-infer
        state context
        (surface-branches-branches surface)
        (surface-span surface)))
      ((surface-pattern-binding-p surface)
       (elaborate-fail :unsupported-pattern
                       "pattern bindings are not supported in expression position"
                       surface))
      ((surface-instance-binding-p surface)
       (elaborate-fail :unsupported-instance
                       "interface instances are not supported"
                       surface))
      ((surface-signature-p surface)
       (elaborate-fail :unsupported-syntax
                       "signature cannot appear in expression position"
                       surface))
      (t
       (elaborate-fail :unsupported-syntax
                       "unsupported surface expression"
                       surface)))))

(defun elaborate-infer (state context surface)
  (let ((*semantic-occurrence-context* (ensure-kernel-context context)))
    (elaborate-infer-raw state context surface)))

(defun elaborate-default-check (state context surface expected-type)
  (let ((occurrences-before
          (elaboration-state-semantic-occurrences state))
        (instantiated-dict-metas nil)
        (method-occ nil))
    (multiple-value-bind (core actual)
        (elaborate-infer state context surface)
      (let ((forced-actual (force-semantic-value actual))
            (forced-expected (force-semantic-value expected-type)))
        (when (and (pi-group-implicit-p forced-actual)
                   (not (pi-group-implicit-p forced-expected))
                   (not (sem-meta-p forced-expected)))
          (multiple-value-bind (inst-core inst-type dictionary-metas)
              (instantiate-implicit-pi-groups
               state context core forced-actual (surface-span surface))
            (setf core inst-core
                  actual inst-type
                  instantiated-dict-metas dictionary-metas
                  method-occ (find-method-occurrence
                              (new-semantic-occurrences-since
                               state occurrences-before)
                              surface))
            (when method-occ
              (setf (semantic-occurrence-type method-occ) inst-type)))))
      (ensure-elaborate-type-compatible
       state actual expected-type context
       (kernel-context-depth context)
       (surface-span surface) surface)
      (when method-occ
        (resolve-ready-constraints state)
        (update-method-occurrence
         state method-occ actual instantiated-dict-metas))
      core)))

(defun elaborate-check-raw (state context surface expected-type)
  (when (surface-rewrite-block-p surface)
    (return-from elaborate-check-raw
      (elaborate-check state context (desugar-rewrite-block surface)
                       expected-type)))
  (let ((context (ensure-kernel-context context)))
    (when (surface-literal-p surface)
      (record-semantic-occurrence
       state :name (surface-literal-lexeme surface)
       :span (surface-span surface)
       :target-kind :literal
       :target-id (surface-literal-kind surface)
       :type expected-type
       :context context))
    (cond
      ((decide-application-p state context surface)
       (elaborate-decide state context surface expected-type))
      ((and (surface-infix-p surface)
            (string= (surface-infix-operator surface) "|>"))
       (elaborate-pipe-check state context surface expected-type))
      ((and (surface-variable-p surface)
            (string= (surface-variable-name surface)
                     *refl-constructor-name*)
            (surface-special-name-free-p
             state context *refl-constructor-name*))
       (elaborate-refl-check state context surface expected-type))
      ((and (surface-application-p surface)
            (surface-variable-p (surface-application-function surface))
            (string= (surface-variable-name
                      (surface-application-function surface))
                     "wfRec")
            (surface-special-name-free-p state context "wfRec"))
       (let ((arguments (surface-application-arguments surface)))
         (unless (= (length arguments) 2)
           (elaborate-fail :arity-mismatch
                           "wfRec expects a well-founded proof and a step"
                           surface))
         (record-semantic-occurrence
          state :name "wfRec"
          :span (surface-span (surface-application-function surface))
          :target-kind :oracle
          :target-id "std:wfRec"
          :context context)
         (elaborate-wf-rec-check
          state context surface (first arguments) (second arguments)
          expected-type (surface-span surface))))
      ((and (surface-application-p surface)
            (surface-variable-p (surface-application-function surface))
            (string= (surface-variable-name
                      (surface-application-function surface))
                     *acc-intro-constructor-name*)
            (surface-special-name-free-p
             state context *acc-intro-constructor-name*))
       (let ((arguments (surface-application-arguments surface)))
         (unless (= (length arguments) 1)
           (elaborate-fail :arity-mismatch
                           "AccIntro expects a below function"
                           surface))
         (record-semantic-occurrence
          state :name *acc-intro-constructor-name*
          :span (surface-span (surface-application-function surface))
          :target-kind :constructor
          :target-id *acc-intro-constructor-unique-id*
          :context context)
         (elaborate-acc-intro-check
          state context surface (first arguments)
          expected-type (surface-span surface))))
      ((and (surface-application-p surface)
            (surface-special-name-free-p state context "rewrite")
            (split-rewrite-application surface))
       (multiple-value-bind (proof-surface value-surface ok)
           (split-rewrite-application surface)
         (declare (ignore ok))
         (elaborate-rewrite-check
          state context surface proof-surface value-surface
          expected-type (surface-span surface))))
      ((and (surface-prefix-p surface)
            (string= (surface-prefix-operator surface) "-")
            (surface-literal-p (surface-prefix-operand surface))
            (eq (surface-literal-kind (surface-prefix-operand surface))
                :integer)
            (let ((expected (force-semantic-value expected-type)))
              (or (nat-choice-type-p expected)
                  (fin-choice-type-p expected))))
       (elaborate-fail :negative-nat-literal
                       "negative integer literal cannot have type Nat or Fin"
                       surface))
      ((and (surface-prefix-p surface)
            (string= (surface-prefix-operator surface) "-")
            (surface-literal-p (surface-prefix-operand surface))
            (eq (surface-literal-kind (surface-prefix-operand surface))
                :integer)
            (fixed-integer-type-descriptor expected-type))
       (elaborate-negative-integer-literal-check
        state context surface expected-type))
      ((and (surface-prefix-p surface)
            (string= (surface-prefix-operator surface) "-")
            (surface-literal-p (surface-prefix-operand surface))
            (eq (surface-literal-kind (surface-prefix-operand surface))
                :float)
            (fixed-float-type-descriptor expected-type))
       (elaborate-negative-float-literal-check surface))
      ((surface-lambda-p surface)
       (elaborate-lambda-check state context surface expected-type))
      ((surface-section-p surface)
       (elaborate-section-check state context surface expected-type))
      ((surface-hole-p surface)
       (elaborate-hole-check state context surface expected-type))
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
      ((surface-record-update-p surface)
       (elaborate-record-update-check
        state context surface expected-type))
      ((surface-let-p surface)
       (elaborate-let-check-node state context surface expected-type))
      ((surface-do-p surface)
       (elaborate-do-check state context surface expected-type))
      ((surface-match-p surface)
       (elaborate-match-check state context surface expected-type))
      ((surface-where-p surface)
       (elaborate-where-check state context surface expected-type))
      ((and (surface-literal-p surface)
            (eq (surface-literal-kind surface) :float)
            (fixed-float-type-descriptor expected-type))
       (elaborate-float-literal-check surface))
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
             (if (surface-application-p surface)
                 (multiple-value-bind (core actual)
                     (elaborate-application-infer
                      state context surface expected-type)
                   (ensure-elaborate-type-compatible
                    state actual expected-type context
                    (kernel-context-depth context)
                    (surface-span surface) surface)
                   core)
                 (elaborate-default-check
                  state context surface expected-type)))))
      (t
       (elaborate-default-check state context surface expected-type)))))

(defun elaborate-check (state context surface expected-type)
  (let ((*semantic-occurrence-context* (ensure-kernel-context context)))
    (elaborate-check-raw state context surface expected-type)))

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
                     (lambda (leaf-context bindings refinements
                              refined-result-type)
                       (declare (ignore leaf-context refinements
                                        refined-result-type))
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

(defun extract-proof-target-signature-groups (signature)
  "extract leading implicit Pi groups plus the first explicit Pi group from a signature"
  (let ((cur signature)
        (groups nil))
    (loop while (core-multiplicity-p cur)
          do (setf cur (core-multiplicity-type cur)))
    (loop while (and (core-pi-group-p cur)
                     (let ((binders (core-pi-group-binders cur)))
                       (and binders
                            (every (lambda (b)
                                     (eq (core-binder-visibility b) :implicit))
                                   binders))))
          do (push cur groups)
             (setf cur (core-pi-group-result cur)))
    (when (core-pi-group-p cur)
      (push cur groups)
      (setf cur (core-pi-group-result cur)))
    (values (nreverse groups) cur)))

(defun build-proof-param-context (pi-groups global-env span)
  (let ((ctx (empty-kernel-context))
        (level-groups nil)
        (param-names nil))
    (dolist (group pi-groups)
      (let ((levels nil))
        (dolist (binder (core-pi-group-binders group))
          (let* ((level (kernel-context-depth ctx))
                 (env (kernel-env-for-depth level))
                 (domain (force-semantic-value
                          (eval-core (core-binder-type binder) env global-env)))
                 (role (core-binder-role binder))
                 (role-data (core-binder-role-data binder))
                 (interface-id
                   (when (member role '(:dictionary :proof))
                     (getf role-data :interface-id)))
                 (dict-args
                   (when interface-id
                     (mapcar (lambda (arg-core)
                               (eval-core arg-core env global-env))
                             (getf role-data :arg-cores))))
                 (bname (core-binder-name binder)))
            (when (and (stringp bname)
                       (plusp (length bname))
                       (not (char= (char bname 0) #\$)))
              (push bname param-names))
            (setf ctx
                  (kernel-context-extend
                   ctx bname domain
                   :multiplicity (core-binder-multiplicity binder)
                   :visibility (core-binder-visibility binder)
                   :relevance (core-binder-relevance binder)
                   :dictionary-interface-id interface-id
                   :dictionary-arguments dict-args
                   :span (or (core-binder-span binder) span)))
            (push level levels)))
        (push (nreverse levels) level-groups)))
    (values ctx (nreverse level-groups) (nreverse param-names))))

(defun build-core-vars-for-level-groups (level-groups depth span)
  (mapcar (lambda (levels)
            (mapcar (lambda (level)
                      (make-core-var :index (- depth 1 level) :span span))
                    levels))
          level-groups))

(defun build-ensures-pi-signature
    (pi-groups result-core &key (total-p nil) (result-relevance :runtime) span)
  (if (null pi-groups)
      result-core
      (let ((count (length pi-groups)))
        (labels ((build (rest index)
                   (let* ((group (first rest))
                          (last-p (= index (1- count)))
                          (inner (if last-p
                                     result-core
                                     (build (rest rest) (1+ index)))))
                     (make-core-pi-group
                      :binders (mapcar #'copy-core-binder
                                       (core-pi-group-binders group))
                      :result inner
                      :total-p (and total-p (zerop index))
                      :result-relevance (if last-p result-relevance :runtime)
                      :result-multiplicity :default
                      :multiplicity :default
                      :span (or span (core-pi-group-span group))))))
          (build pi-groups 0)))))

(defun wrap-ensures-lam-body (pi-groups body-core span)
  (labels ((wrap (rest)
             (if (null rest)
                 body-core
                 (make-core-lam-group
                  :binders (mapcar #'copy-core-binder
                                   (core-pi-group-binders (first rest)))
                  :body (wrap (rest rest))
                  :span span))))
    (wrap pi-groups)))

(defun surface-proof-refers-to-function-p (state surface)
  (when (surface-variable-p surface)
    (let* ((id (lookup-surface-global
                (elaboration-state-names state)
                (surface-variable-name surface)))
           (def (and id
                     (lookup-core-definition
                      (elaboration-state-global-env state) id)))
           (sig (and def (core-definition-signature def))))
      (loop while (core-multiplicity-p sig)
            do (setf sig (core-multiplicity-type sig)))
      (core-pi-group-p sig))))

(defun elaborate-ensures-clause
    (state module-name target-name target-id pi-groups result-core
     param-ctx level-groups param-names fn-call-core fn-call-sem result-type-sem
     clause)
  (declare (ignore result-core))
  (let* ((global-env (elaboration-state-global-env state))
         (clause-span (surface-proof-clause-span clause))
         (explicit-result-name (surface-proof-clause-result-name clause))
         (result-name (or explicit-result-name "result"))
         (result-span (or (surface-proof-clause-result-name-span clause)
                          clause-span))
         (depth (kernel-context-depth param-ctx)))
    (when (member result-name param-names :test #'string=)
      (elaborate-fail
       :duplicate-binding
       (if explicit-result-name
           (format nil
                   "ensures result name ~S conflicts with parameter name ~S"
                   result-name result-name)
           (format nil
                   "parameter ~S shadows implicit 'result' in ensures clause; rename it with 'ensures (r): ...'"
                   result-name))
       clause
       :span result-span
       :details (list :name result-name)))
    (let* ((prop-ctx
             (kernel-context-extend
              param-ctx result-name result-type-sem
              :multiplicity :default
              :visibility :explicit
              :relevance :runtime
              :definition fn-call-sem
              :span result-span))
           (prop-surface (surface-proof-clause-proposition clause))
           (proof-surface (surface-proof-clause-value clause)))
      (when explicit-result-name
        (record-local-binding-occurrence
         state result-name result-span result-type-sem result-span
         :context param-ctx))
      (multiple-value-bind (raw-q-core raw-q-sem q-mult q-erased)
          (elaborate-surface-type-annotation state prop-ctx prop-surface)
        (declare (ignore raw-q-sem q-erased))
        (solve-pending-constraints state)
        (let* ((q-core-at-n1
                 (zonk-core-term
                  (annotation-multiplicity-core raw-q-core q-mult)
                  state (1+ depth)))
               (q-subst-core (core-subst-many q-core-at-n1 (list fn-call-core)))
               (q-subst-sem
                 (force-semantic-value
                  (eval-core q-subst-core (kernel-env-for-depth depth)
                             global-env)))
               (q-sem-at-n1
                 (force-semantic-value
                  (eval-core q-core-at-n1 (kernel-env-for-context prop-ctx)
                             global-env)))
               (body-at-n
                 (cond
                   ((null proof-surface)
                    (let* ((proof-meta
                             (fresh-elab-meta
                              state q-subst-sem param-ctx clause-span
                              :proof-goal))
                           (cell (core-meta-cell proof-meta)))
                      (add-elab-constraint
                       state :proof-goal
                       (list :meta-cell cell
                             :target q-subst-sem
                             :context param-ctx
                             :depth depth
                             :span clause-span
                             :evidence (snapshot-verification-evidence depth)
                             :ensures-target target-name)
                       :span clause-span
                       :origin clause)
                      (solve-pending-constraints state)
                      (zonk-core-term proof-meta state depth)))
                   (t
                    (let ((snapshot (capture-elaboration-state state))
                          (inline-error nil)
                          (lemma-error nil)
                          (solved nil))
                      (handler-case
                          (let ((inline-core
                                  (elaborate-check
                                   state prop-ctx proof-surface q-sem-at-n1)))
                            (solve-pending-constraints state)
                            (setf solved
                                  (core-subst-many
                                   (zonk-core-term inline-core state (1+ depth))
                                   (list fn-call-core))))
                        ((or castam-elaboration-error
                             castam-multiple-diagnostics-error
                             core-type-error
                             core-eval-error)
                          (condition)
                          (setf inline-error condition)))
                      (when (and (null solved) pi-groups)
                        (flet ((try-whole-lemma (result-rel)
                                 (restore-elaboration-state state snapshot)
                                 (let* ((expected-core
                                          (build-ensures-pi-signature
                                           pi-groups q-subst-core
                                           :total-p nil
                                           :result-relevance result-rel
                                           :span clause-span))
                                        (expected-sem
                                          (eval-core expected-core nil
                                                     (elaboration-state-global-env state)))
                                        (lemma-core
                                          (elaborate-check
                                           state (empty-kernel-context)
                                           proof-surface expected-sem)))
                                   (solve-pending-constraints state)
                                   (let* ((zonked (zonk-core-term lemma-core state 0))
                                          (shifted (if (plusp depth)
                                                       (core-shift zonked depth 0)
                                                       zonked))
                                          (var-groups
                                            (build-core-vars-for-level-groups
                                             level-groups depth clause-span)))
                                     (build-core-app-spine
                                      shifted var-groups clause-span)))))
                          (handler-case
                              (setf solved (try-whole-lemma :runtime))
                            ((or castam-elaboration-error
                                 castam-multiple-diagnostics-error
                                 core-type-error
                                 core-eval-error)
                              (condition)
                              (setf lemma-error condition)
                              (handler-case
                                  (setf solved (try-whole-lemma :erased))
                                ((or castam-elaboration-error
                                     castam-multiple-diagnostics-error
                                     core-type-error
                                     core-eval-error)
                                  (condition2)
                                  (declare (ignore condition2))
                                  nil))))))
                      (unless solved
                        (restore-elaboration-state state snapshot)
                        (if (and lemma-error
                                 (surface-proof-refers-to-function-p
                                  state proof-surface))
                            (error lemma-error)
                            (error (or inline-error lemma-error))))
                      solved)))))
          (let* ((companion-id
                   (format nil "~A:$~A$ensures~D"
                           module-name target-name
                           (incf (elaboration-state-proof-counter state))))
                 (companion-sig
                   (build-ensures-pi-signature
                    pi-groups q-subst-core
                    :total-p t
                    :result-relevance :erased
                    :span clause-span))
                 (companion-body
                   (wrap-ensures-lam-body pi-groups body-at-n clause-span))
                 (current-env (elaboration-state-global-env state))
                 (definition
                   (make-core-definition
                    :id companion-id
                    :kind (if pi-groups :function :alias)
                    :signature companion-sig
                    :body companion-body
                    :total-p t
                    :pure-p t
                    :result-erased-p t
                    :coverage-complete-p t
                    :span clause-span))
                 (checked
                   (finalize-core-definition state definition current-env))
                 (final-def
                   (finalize-definition-totality state checked current-env)))
            (unless (and (core-definition-pure-p final-def)
                         (core-definition-total-p final-def))
              (elaborate-fail
               :non-total-proof-term
               (format nil "ensures proof for ~S must be pure and total"
                       target-name)
               clause
               :span (or (and proof-surface (surface-span proof-surface))
                         clause-span)
               :details (list :target target-name)))
            (setf (elaboration-state-global-env state)
                  (register-core-definition current-env final-def)
                  (elaboration-state-definitions state)
                  (cons final-def (elaboration-state-definitions state))
                  (elaboration-state-ensures-contracts state)
                  (append (elaboration-state-ensures-contracts state)
                          (list (make-ensures-contract
                                 :target-id target-id
                                 :companion-id companion-id
                                 :group-arities
                                 (mapcar (lambda (g)
                                           (length (core-pi-group-binders g)))
                                         pi-groups)
                                 :span clause-span))))
            final-def))))))

(defun surface-mentions-name-p (node name)
  "conservatively check whether surface AST NODE mentions identifier NAME"
  (cond
    ((null node) nil)
    ((surface-variable-p node)
     (string= (surface-variable-name node) name))
    ((surface-binding-p node)
     (or (surface-mentions-name-p (surface-binding-annotation node) name)
         (surface-mentions-name-p (surface-binding-value node) name)))
    ((surface-signature-p node)
     (surface-mentions-name-p (surface-signature-annotation node) name))
    ((surface-application-p node)
     (or (surface-mentions-name-p (surface-application-function node) name)
         (some (lambda (a) (surface-mentions-name-p a name))
               (surface-application-arguments node))))
    ((surface-implicit-application-p node)
     (or (surface-mentions-name-p (surface-implicit-application-function node) name)
         (some (lambda (a) (surface-mentions-name-p a name))
               (surface-implicit-application-arguments node))))
    ((surface-lambda-p node)
     (or (some (lambda (p) (surface-mentions-name-p
                            (surface-pattern-parameter-annotation p) name))
               (surface-lambda-implicit-parameters node))
         (some (lambda (c) (surface-mentions-name-p c name))
               (surface-lambda-implicit-constraints node))
         (some (lambda (p) (surface-mentions-name-p
                            (surface-pattern-parameter-annotation p) name))
               (surface-lambda-parameters node))
         (surface-mentions-name-p (surface-lambda-result-annotation node) name)
         (surface-mentions-name-p (surface-lambda-body node) name)))
    ((surface-branches-p node)
     (some (lambda (b) (surface-mentions-name-p b name))
           (surface-branches-branches node)))
    ((surface-match-p node)
     (or (some (lambda (s) (surface-mentions-name-p s name))
               (surface-match-scrutinees node))
         (some (lambda (b) (surface-mentions-name-p b name))
               (surface-match-branches node))))
    ((surface-function-type-p node)
     (or (some (lambda (p) (surface-mentions-name-p
                            (surface-pattern-parameter-annotation p) name))
               (surface-function-type-implicit-parameters node))
         (some (lambda (c) (surface-mentions-name-p c name))
               (surface-function-type-implicit-constraints node))
         (some (lambda (p) (surface-mentions-name-p
                            (surface-parameter-annotation p) name))
               (surface-function-type-parameters node))
         (surface-mentions-name-p (surface-function-type-result node) name)))
    ((surface-let-p node)
     (or (surface-mentions-name-p (surface-let-value node) name)
         (surface-mentions-name-p (surface-let-else-branch node) name)
         (surface-mentions-name-p (surface-let-body node) name)))
    ((surface-where-p node)
     (or (surface-mentions-name-p (surface-where-target node) name)
         (surface-mentions-name-p (surface-where-body node) name)))
    ((surface-if-p node)
     (or (surface-mentions-name-p (surface-if-condition node) name)
         (surface-mentions-name-p (surface-if-then-branch node) name)
         (surface-mentions-name-p (surface-if-else-branch node) name)))
    ((surface-infix-p node)
     (or (surface-mentions-name-p (surface-infix-left node) name)
         (surface-mentions-name-p (surface-infix-right node) name)))
    ((surface-prefix-p node)
     (surface-mentions-name-p (surface-prefix-operand node) name))
    ((surface-as-p node)
     (or (surface-mentions-name-p (surface-as-expression node) name)
         (surface-mentions-name-p (surface-as-type node) name)))
    ((surface-projection-p node)
     (surface-mentions-name-p (surface-projection-object node) name))
    ((surface-combination-p node)
     (some (lambda (k) (surface-mentions-name-p k name))
           (surface-combination-keys node)))
    ((surface-record-update-p node)
     (or (surface-mentions-name-p (surface-record-update-base node) name)
         (some (lambda (k) (surface-mentions-name-p k name))
               (surface-record-update-updates node))))
    ((surface-combination-type-p node)
     (some (lambda (k) (surface-mentions-name-p k name))
           (surface-combination-type-keys node)))
    ((surface-sequence-p node)
     (some (lambda (e) (surface-mentions-name-p e name))
           (surface-sequence-elements node)))
    ((surface-rewrite-block-p node)
     (or (some (lambda (s) (surface-mentions-name-p s name))
               (surface-rewrite-block-steps node))
         (surface-mentions-name-p (surface-rewrite-block-final node) name)))
    ((surface-multiplicity-p node)
     (surface-mentions-name-p (surface-multiplicity-type node) name))
    ((surface-total-p node)
     (surface-mentions-name-p (surface-total-type node) name))
    ((surface-newtype-p node)
     (surface-mentions-name-p (surface-newtype-type node) name))
    ((surface-section-p node)
     (surface-mentions-name-p (surface-section-body node) name))
    ((surface-choice-p node)
     (some (lambda (c)
             (or (some (lambda (p) (surface-mentions-name-p p name))
                       (surface-constructor-payload-types c))
                 (some (lambda (p) (surface-mentions-name-p p name))
                       (surface-constructor-proof-types c))))
           (surface-choice-constructors node)))
    (t nil)))

(defun partition-proof-where-items (where-items target-name)
  "split WHERE-ITEMS into (values pre-target-items post-target-items)"
  (let ((post-names nil)
        (pre-items nil)
        (post-items nil))
    (flet ((mentions-post-p (item)
             (or (surface-mentions-name-p item target-name)
                 (some (lambda (pn) (surface-mentions-name-p item pn))
                       post-names))))
      (dolist (item where-items)
        (when (mentions-post-p item)
          (cond
            ((surface-signature-p item)
             (pushnew (surface-signature-name item) post-names :test #'string=))
            ((surface-binding-p item)
             (pushnew (surface-binding-name item) post-names :test #'string=)))))
      (loop with changed = t
            while changed
            do (setf changed nil)
               (dolist (item where-items)
                 (let ((iname (cond
                                ((surface-signature-p item)
                                 (surface-signature-name item))
                                ((surface-binding-p item)
                                 (surface-binding-name item)))))
                   (when (and iname
                              (not (member iname post-names :test #'string=))
                              (mentions-post-p item))
                     (push iname post-names)
                     (setf changed t)))))
      (dolist (item where-items)
        (let ((iname (cond
                       ((surface-signature-p item)
                        (surface-signature-name item))
                       ((surface-binding-p item)
                        (surface-binding-name item)))))
          (if (and iname (member iname post-names :test #'string=))
              (push item post-items)
              (push item pre-items)))))
    (values (nreverse pre-items) (nreverse post-items))))

(defun termination-proof-pair-p (item next)
  "return T when ITEM is a recursive value binding immediately followed by its acc/decreases proof block"
  (and (surface-binding-p item)
       (surface-binding-recursive-p item)
       (not (surface-choice-definition-p (surface-binding-value item)))
       (surface-proof-block-p next)
       (string= (surface-binding-name item)
                (surface-proof-block-target-name next))
       (some (lambda (clause)
               (member (surface-proof-clause-kind clause) '(:acc :decreases)))
             (surface-proof-block-clauses next))))

(defun append-wf-rec-param-to-surface-body (value rec-var-name span)
  "append a synthetic REC-VAR-NAME parameter to a lambda or every branch in a branch chain"
  (let ((rec-param
          (make-surface-pattern-parameter
           :pattern (make-surface-variable-pattern
                     :name rec-var-name
                     :span span)
           :annotation nil
           :span span)))
    (cond
      ((surface-branches-p value)
       (make-surface-branches
        :branches
        (mapcar (lambda (branch)
                  (let ((copy (copy-surface-lambda branch)))
                    (setf (surface-lambda-parameters copy)
                          (append (surface-lambda-parameters copy)
                                  (list rec-param)))
                    copy))
                (surface-branches-branches value))
        :span (surface-branches-span value)))
      ((surface-lambda-p value)
       (let ((copy (copy-surface-lambda value)))
         (setf (surface-lambda-parameters copy)
               (append (surface-lambda-parameters copy)
                       (list rec-param)))
         copy))
      (t nil))))

(defun peel-wf-surface-implicit-header (value)
  "peel optional leading implicit lambda header, returning (values impl-params inner-body)"
  (cond
    ((and (surface-lambda-p value)
          (surface-lambda-grouped-body-p value))
     (values (surface-lambda-implicit-parameters value)
             (surface-lambda-body value)))
    ((and (surface-lambda-p value)
          (or (surface-lambda-implicit-parameters value)
              (surface-lambda-implicit-constraints value)))
     (let ((copy (copy-surface-lambda value)))
       (setf (surface-lambda-implicit-parameters copy) nil
             (surface-lambda-implicit-constraints copy) nil)
       (values (surface-lambda-implicit-parameters value)
               copy)))
    (t (values nil value))))

(defun elaborate-wf-termination-clause
    (state outer-ctx implicit-groups explicit-group explicit-pi-sem
     explicit-domains x-probes clause target-name)
  "elaborate an acc = wf or decreases = m clause in OUTER-CTX, returning (values wf-core relation)"
  (declare (ignore explicit-pi-sem))
  (let* ((global-env (elaboration-state-global-env state))
         (depth (kernel-context-depth outer-ctx))
         (arity (length explicit-domains))
         (clause-span (surface-proof-clause-span clause))
         (val-surface (surface-proof-clause-value clause)))
    (ecase (surface-proof-clause-kind clause)
      (:acc
       (multiple-value-bind (wf-core wf-type)
           (elaborate-infer state outer-ctx val-surface)
         (let ((cur-core wf-core)
               (cur-type (unwrap-semantic-multiplicity
                          (force-semantic-value wf-type))))
           (loop while (pi-group-implicit-p cur-type)
                 do (let ((binders (core-pi-group-binders
                                    (sem-pi-group-term cur-type)))
                          (prior nil)
                          (meta-args nil))
                      (dolist (binder binders)
                        (multiple-value-bind (mcore mval)
                            (elaborate-implicit-binder-meta
                             state outer-ctx cur-type binder prior clause-span)
                          (push mcore meta-args)
                          (setf prior (append prior (list mval)))))
                      (setf cur-core
                            (make-core-app-group
                             :function cur-core
                             :arguments (nreverse meta-args)
                             :span clause-span)
                            cur-type
                            (unwrap-semantic-multiplicity
                             (force-semantic-value
                              (instantiate-pi-result cur-type prior))))))
           (unless (sem-pi-group-p cur-type)
             (elaborate-fail
              :invalid-wf-rec
              (format nil "acc proof for ~S must be a well-founded function returning Acc"
                      target-name)
              val-surface
              :actual cur-type))
           (let ((wf-binders (core-pi-group-binders (sem-pi-group-term cur-type))))
             (unless (= (length wf-binders) arity)
               (elaborate-fail
                :invalid-wf-rec
                (format nil
                        "acc proof for ~S takes ~D index argument~:P, expected ~D"
                        target-name (length wf-binders) arity)
                val-surface
                :details (list :expected arity :actual (length wf-binders))))
             (let ((wf-probes nil))
               (loop for i from 0 below arity
                     for exp-dom in explicit-domains
                     do (let ((wf-dom (instantiate-pi-domain cur-type wf-probes)))
                          (multiple-value-bind (ok reason)
                              (unify-elab-types-compatible
                               state wf-dom exp-dom outer-ctx depth clause-span)
                            (unless ok
                              (elaborate-fail
                               :type-mismatch
                               (format nil
                                       "acc proof domain does not match parameter ~D of ~S"
                                       (1+ i) target-name)
                               val-surface
                               :expected exp-dom
                               :actual wf-dom
                               :details (list :reason reason))))
                          (setf wf-probes
                                (append wf-probes
                                        (list (make-sem-neutral-var (+ depth i))))))))
             (solve-pending-constraints state)
             (let* ((zonked-wf (zonk-core-term cur-core state depth))
                    (final-wf-type
                      (unwrap-semantic-multiplicity
                       (force-semantic-value
                        (infer-core-term global-env outer-ctx zonked-wf))))
                    (result-acc
                      (force-semantic-value
                       (instantiate-pi-result final-wf-type x-probes))))
               (unless (sem-acc-type-p result-acc)
                 (elaborate-fail
                  :invalid-wf-rec
                  (format nil
                          "acc proof for ~S must return Acc(R, x...)"
                          target-name)
                  val-surface
                  :actual result-acc))
               (unless (= (length (sem-acc-type-indices result-acc)) arity)
                 (elaborate-fail
                  :invalid-wf-rec
                  (format nil
                          "acc proof for ~S returns Acc with ~D index argument~:P, expected ~D"
                          target-name
                          (length (sem-acc-type-indices result-acc))
                          arity)
                  val-surface))
               (loop for idx in (sem-acc-type-indices result-acc)
                     for probe in x-probes
                     for dom in explicit-domains
                     do (multiple-value-bind (ok reason)
                            (convert-value dom idx probe)
                          (unless ok
                            (elaborate-fail
                             :invalid-wf-rec
                             (format nil
                                     "acc proof for ~S must return Acc(R, x...) on the exact parameters"
                                     target-name)
                             val-surface
                             :details (list :reason reason)))))
               (values zonked-wf (sem-acc-type-relation result-acc)))))))
      (:decreases
       (let* ((measure-pi-core
                (make-core-pi-group
                 :binders (mapcar #'copy-core-binder
                                  (core-pi-group-binders explicit-group))
                 :result (make-core-global :id "std:Nat" :span clause-span)
                 :total-p t
                 :result-relevance :runtime
                 :result-multiplicity :default
                 :multiplicity :default
                 :span clause-span))
              (measure-pi-sem
                (eval-core measure-pi-core (kernel-env-for-depth depth) global-env))
              (m-core nil))
         (let ((snapshot (capture-elaboration-state state))
               (inline-error nil))
           (handler-case
               (let ((checked-m (elaborate-check state outer-ctx val-surface
                                                 measure-pi-sem)))
                 (solve-pending-constraints state)
                 (setf m-core (zonk-core-term checked-m state depth)))
             ((or castam-elaboration-error
                  castam-multiple-diagnostics-error
                  core-type-error
                  core-eval-error)
               (condition)
               (setf inline-error condition)))
           (when (and (null m-core) implicit-groups)
             (restore-elaboration-state state snapshot)
             (let* ((full-measure-core
                      (build-ensures-pi-signature
                       implicit-groups measure-pi-core
                       :total-p t :result-relevance :runtime :span clause-span))
                    (full-measure-sem (eval-core full-measure-core nil global-env)))
               (handler-case
                   (let ((poly-m (elaborate-check state (empty-kernel-context)
                                                  val-surface full-measure-sem)))
                     (solve-pending-constraints state)
                     (let* ((zonked (zonk-core-term poly-m state 0))
                            (shifted (if (plusp depth)
                                         (core-shift zonked depth 0)
                                         zonked))
                            (impl-level-groups
                              (let ((lvl 0))
                                (mapcar (lambda (g)
                                          (loop for b in (core-pi-group-binders g)
                                                collect (prog1 lvl (incf lvl))))
                                        implicit-groups))))
                       (setf m-core
                             (build-core-app-spine
                              shifted
                              (build-core-vars-for-level-groups
                               impl-level-groups depth clause-span)
                              clause-span))))
                 ((or castam-elaboration-error
                      castam-multiple-diagnostics-error
                      core-type-error
                      core-eval-error)
                   (condition2)
                   (declare (ignore condition2))
                   (restore-elaboration-state state snapshot)
                   (error inline-error)))))
           (unless m-core
             (restore-elaboration-state state snapshot)
             (error inline-error)))
         (let* ((domain-cores
                  (loop for dom in explicit-domains
                        for i from 0
                        collect (readback-value dom (+ depth i))))
                (wf-core
                  (cond
                    ((= arity 1)
                     (make-core-app-group
                      :function (make-core-app-group
                                 :function (make-core-global
                                            :id "std:wfMeasure"
                                            :span clause-span)
                                 :arguments (list (first domain-cores))
                                 :span clause-span)
                      :arguments (list m-core)
                      :span clause-span))
                    ((= arity 2)
                     (make-core-app-group
                      :function (make-core-app-group
                                 :function (make-core-global
                                            :id "std:wfMeasure2"
                                            :span clause-span)
                                 :arguments (list (first domain-cores)
                                                  (second domain-cores))
                                 :span clause-span)
                      :arguments (list m-core)
                      :span clause-span))
                    (t
                     (elaborate-fail
                      :unsupported-wf-arity
                      (format nil
                              "decreases for ~S currently supports 1 or 2 parameters (got ~D); use 'acc = ...' with a custom WellFounded proof"
                              target-name arity)
                      clause))))
                (wf-type
                  (unwrap-semantic-multiplicity
                   (force-semantic-value
                    (infer-core-term global-env outer-ctx wf-core))))
                (result-acc
                  (force-semantic-value
                   (instantiate-pi-result wf-type x-probes))))
           (values wf-core (sem-acc-type-relation result-acc))))))))

(defun elaborate-proof-where-subset
    (state items private-prefix saved-module-name)
  (when items
    (let ((where-pending nil))
      (setf (elaboration-state-module-name state) private-prefix)
      (dolist (witem items)
        (unless (or (surface-signature-p witem)
                    (surface-binding-p witem))
          (elaborate-fail
           :invalid-proof-where
           "proof block where clause only allows signatures and definitions"
           witem))
        (multiple-value-bind (new-wp wdef)
            (elaborate-toplevel-item state witem where-pending)
          (declare (ignore wdef))
          (setf where-pending new-wp)))
      (when where-pending
        (let* ((entry (first where-pending))
               (span (getf (cdr entry) :span)))
          (elaborate-fail
           :missing-definition
           (format nil
                   "signature ~S in proof where clause has no definition"
                   (car entry))
           nil
           :span span
           :details (list :name (car entry)))))
      (setf (elaboration-state-module-name state) saved-module-name))))

(defun elaborate-toplevel-wf-termination-pair (state binding-item proof-block pending)
  "elaborate a recursive binding immediately followed by its proof block with acc or decreases"
  (let* ((*verification-evidence* nil)
         (name (surface-binding-name binding-item))
         (annotation (surface-binding-annotation binding-item))
         (value (surface-binding-value binding-item))
         (binding-span (surface-span binding-item))
         (saved-module-name (elaboration-state-module-name state))
         (saved-names (elaboration-state-names state))
         (id (format nil "~A:~A" saved-module-name name)))
    (when (reserved-surface-name-p name)
      (elaborate-fail :duplicate-definition
                      (format nil "cannot redefine built-in name ~S" name)
                      binding-item))
    (when (lookup-surface-global saved-names name)
      (elaborate-fail :duplicate-definition
                      (format nil "duplicate definition ~S" name)
                      binding-item))
    (let* ((pending-entry (assoc name pending :test #'string=))
           (has-signature nil)
           (signature-core nil)
           (signature-erased-p nil)
           (signature-multiplicity :default)
           (declared-type nil))
      (cond
        (pending-entry
         (when annotation
           (elaborate-fail
            :duplicate-definition
            (format nil "definition ~S already has a signature" name)
            binding-item))
         (setf has-signature t
               signature-core (getf (cdr pending-entry) :signature)
               signature-erased-p (getf (cdr pending-entry) :erased)
               signature-multiplicity
               (getf (cdr pending-entry) :multiplicity :default)
               pending (remove name pending :key #'car :test #'string=)))
        (annotation
         (with-elaboration-state-slots state ((elaboration-state-current-definition-id id))
           (multiple-value-bind (core semantic multiplicity erased-p)
               (elaborate-surface-type-annotation
                state (empty-kernel-context) annotation)
             (let* ((adjusted (annotation-multiplicity-core core multiplicity))
                    (semantic
                      (if (eq adjusted core)
                          semantic
                          (eval-core adjusted nil
                                     (elaboration-state-global-env state)))))
               (setf has-signature t
                     signature-core adjusted
                     signature-erased-p erased-p
                     signature-multiplicity multiplicity
                     declared-type semantic))))))
      (unless has-signature
        (elaborate-fail
         :missing-annotation
         (format nil "proof block for ~S requires an explicit type signature" name)
         proof-block
         :span (surface-proof-block-target-span proof-block)
         :details (list :name name)))
      (let* ((clauses (surface-proof-block-clauses proof-block))
             (termination-clauses
               (remove-if-not
                (lambda (c)
                  (member (surface-proof-clause-kind c) '(:acc :decreases)))
                clauses))
             (ensures-clauses
               (remove-if-not
                (lambda (c) (eq (surface-proof-clause-kind c) :ensures))
                clauses)))
        (when (> (length termination-clauses) 1)
          (elaborate-fail
           :duplicate-termination-clause
           (format nil
                   "proof block for ~S may contain at most one acc or decreases clause"
                   name)
           (second termination-clauses)))
        (let* ((term-clause (first termination-clauses))
               (where-items (surface-proof-block-where-items proof-block))
               (private-prefix
                 (when where-items
                   (format nil "~A:$proof$~A$~D"
                           saved-module-name name
                           (incf (elaboration-state-proof-counter state)))))
               (registered-def nil))
          (multiple-value-bind (pre-where-items post-where-items)
              (partition-proof-where-items where-items name)
            (unwind-protect
                 (progn
                   (elaborate-proof-where-subset
                    state pre-where-items private-prefix saved-module-name)
                   (multiple-value-bind (pi-groups result-core)
                       (extract-proof-target-signature-groups signature-core)
                     (declare (ignore result-core))
                     (when (or (null pi-groups)
                               (every (lambda (b)
                                        (eq (core-binder-visibility b) :implicit))
                                      (core-pi-group-binders (car (last pi-groups)))))
                       (elaborate-fail
                        :invalid-wf-rec
                        (format nil
                                "acc/decreases for ~S requires a function signature with explicit parameters"
                                name)
                        term-clause))
                     (let* ((implicit-groups (butlast pi-groups))
                            (explicit-group (car (last pi-groups)))
                            (explicit-binders (core-pi-group-binders explicit-group))
                            (arity (length explicit-binders))
                            (global-env (elaboration-state-global-env state)))
                       (multiple-value-bind (surface-impl-params inner-surface-body)
                           (peel-wf-surface-implicit-header value)
                         (when (and surface-impl-params implicit-groups)
                           (let ((flat-binders
                                   (loop for g in implicit-groups
                                         append (core-pi-group-binders g))))
                             (loop for sp in surface-impl-params
                                   for b in flat-binders
                                   for pat = (surface-pattern-parameter-pattern sp)
                                   when (surface-variable-pattern-p pat)
                                     do (setf (core-binder-name b)
                                              (surface-variable-pattern-name pat)))))
                         (multiple-value-bind (outer-ctx impl-level-groups impl-names)
                             (build-proof-param-context
                              implicit-groups global-env binding-span)
                           (declare (ignore impl-names))
                           (let* ((depth (kernel-context-depth outer-ctx))
                                  (implicit-levels (apply #'append impl-level-groups))
                                  (explicit-pi-sem
                                    (force-semantic-value
                                     (eval-core explicit-group
                                                (kernel-env-for-depth depth)
                                                global-env)))
                                  (explicit-domains nil)
                                  (x-probes nil))
                             (loop for i from 0 below arity
                                   do (let ((dom (instantiate-pi-domain
                                                  explicit-pi-sem x-probes)))
                                        (push dom explicit-domains)
                                        (setf x-probes
                                              (append x-probes
                                                      (list (make-sem-neutral-var
                                                             (+ depth i)))))))
                             (setf explicit-domains (nreverse explicit-domains))
                             (multiple-value-bind (wf-core relation)
                                 (elaborate-wf-termination-clause
                                  state outer-ctx implicit-groups explicit-group
                                  explicit-pi-sem explicit-domains x-probes
                                  term-clause name)
                               (let* ((cur-env (elaboration-state-global-env state))
                                      (x-neutrals
                                        (loop for i from 0 below arity
                                              collect (make-sem-neutral-var (+ depth i))))
                                      (y-neutrals
                                        (loop for i from 0 below arity
                                              collect (make-sem-neutral-var
                                                       (+ depth arity i))))
                                      (relation-yx
                                        (handler-case
                                            (apply-semantic-function
                                             relation (append y-neutrals x-neutrals))
                                          (core-eval-error (condition)
                                            (elaborate-fail
                                             :invalid-wf-rec
                                             (core-eval-error-message condition)
                                             term-clause))))
                                      (rec-y-binders
                                        (loop for dom in explicit-domains
                                              for i from 0
                                              collect (make-core-binder
                                                       :name (if (= arity 1)
                                                                 "$wf-y"
                                                                 (format nil "$wf-y~D" i))
                                                       :type (readback-value
                                                              dom (+ depth arity i))
                                                       :multiplicity :default
                                                       :visibility :explicit
                                                       :relevance (if (sem-universe-p dom)
                                                                      :erased
                                                                      :runtime)
                                                       :span binding-span)))
                                      (rec-type-term
                                        (make-core-pi-group
                                         :binders
                                         (append
                                          rec-y-binders
                                          (list
                                           (make-core-binder
                                            :name "$wf-proof"
                                            :type (readback-value
                                                   relation-yx (+ depth (* 2 arity)))
                                            :multiplicity :default
                                            :visibility :explicit
                                            :relevance :erased
                                            :span binding-span)))
                                         :result
                                         (readback-value
                                          (instantiate-pi-result
                                           explicit-pi-sem y-neutrals)
                                          (+ depth (* 2 arity) 1))
                                         :total-p nil
                                         :span binding-span))
                                      (step-x-binders
                                        (loop for dom in explicit-domains
                                              for orig-b in explicit-binders
                                              for i from 0
                                              collect (make-core-binder
                                                       :name (or (core-binder-name orig-b)
                                                                 (if (= arity 1)
                                                                     "$wf-x"
                                                                     (format nil "$wf-x~D" i)))
                                                       :type (readback-value dom (+ depth i))
                                                       :multiplicity :default
                                                       :visibility :explicit
                                                       :relevance (if (sem-universe-p dom)
                                                                      :erased
                                                                      :runtime)
                                                       :span (or (core-binder-span orig-b)
                                                                 binding-span))))
                                      (step-type-term
                                        (make-core-pi-group
                                         :binders
                                         (append
                                          step-x-binders
                                          (list
                                           (make-core-binder
                                            :name "$wf-rec"
                                            :type rec-type-term
                                            :multiplicity :default
                                            :visibility :explicit
                                            :relevance :runtime
                                            :span binding-span)))
                                         :result
                                         (readback-value
                                          (instantiate-pi-result
                                           explicit-pi-sem x-neutrals)
                                          (+ depth arity 1))
                                         :total-p t
                                         :span binding-span))
                                      (step-type
                                        (kernel-evaluate-type
                                         cur-env outer-ctx step-type-term))
                                      (step-surface
                                        (append-wf-rec-param-to-surface-body
                                         inner-surface-body "$wf-rec" binding-span)))
                                 (unless step-surface
                                   (elaborate-fail
                                    :invalid-wf-rec
                                    (format nil
                                            "well-founded recursive definition ~S must be a lambda or branch expression"
                                            name)
                                    binding-item))
                                 (let* ((sig-sem
                                          (or declared-type
                                              (eval-core signature-core nil cur-env)))
                                        (self-info
                                          (make-wf-self-recursion-info
                                           :name name
                                           :target-id id
                                           :rec-var-name "$wf-rec"
                                           :arity arity
                                           :implicit-levels implicit-levels
                                           :signature-type sig-sem
                                           :span binding-span))
                                        (step-core
                                          (with-elaboration-state-slots
                                              state ((elaboration-state-current-definition-id id)
                                                     (elaboration-state-definition-coverage-complete-p t))
                                            (let ((*active-wf-self-recursion* self-info))
                                              (let ((raw (elaborate-check
                                                          state outer-ctx
                                                          step-surface step-type)))
                                                (solve-pending-constraints state)
                                                (zonk-core-term raw state depth)))))
                                        (outer-binders
                                          (loop for dom in explicit-domains
                                                for orig-b in explicit-binders
                                                for i from 0
                                                collect (make-core-binder
                                                         :name (or (core-binder-name orig-b)
                                                                   (if (= arity 1)
                                                                       "$wf-index"
                                                                       (format nil "$wf-index~D" i)))
                                                         :type (readback-value dom (+ depth i))
                                                         :multiplicity :default
                                                         :visibility :explicit
                                                         :relevance (if (sem-universe-p dom)
                                                                        :erased
                                                                        :runtime)
                                                         :span (or (core-binder-span orig-b)
                                                                   binding-span))))
                                        (index-vars
                                          (loop for i from 0 below arity
                                                collect (make-core-var
                                                         :index (- arity 1 i)
                                                         :span binding-span)))
                                        (wf-rec-lambda
                                          (make-core-lam-group
                                           :binders outer-binders
                                           :body (make-core-wf-rec
                                                  :evidence
                                                  (make-core-app-group
                                                   :function (core-shift wf-core arity 0)
                                                   :arguments index-vars
                                                   :span binding-span)
                                                  :step (core-shift step-core arity 0)
                                                  :indices index-vars
                                                  :span binding-span)
                                           :span binding-span))
                                        (full-body
                                          (wrap-ensures-lam-body
                                           implicit-groups wf-rec-lambda binding-span))
                                        (final-env (elaboration-state-global-env state))
                                        (definition
                                          (make-core-definition
                                           :id id
                                           :kind :function
                                           :signature signature-core
                                           :body full-body
                                           :total-p t
                                           :pure-p t
                                           :result-erased-p
                                           (definition-result-erased-p
                                            signature-core signature-erased-p
                                            declared-type final-env)
                                           :coverage-complete-p
                                           (elaboration-state-definition-coverage-complete-p state)
                                           :value-multiplicity signature-multiplicity
                                           :span binding-span))
                                        (checked
                                          (finalize-core-definition
                                           state definition final-env))
                                        (checked-definition
                                          (finalize-definition-totality
                                           state checked final-env)))
                                   (unless (and (core-definition-pure-p checked-definition)
                                                (core-definition-total-p checked-definition))
                                     (elaborate-fail
                                      :not-total
                                      (format nil
                                              "well-founded definition ~S could not be verified as pure and total"
                                              name)
                                      term-clause
                                      :details (list :name name)))
                                   (setf (elaboration-state-global-env state)
                                         (register-core-definition
                                          final-env checked-definition)
                                         (elaboration-state-names state)
                                         (cons (cons name id)
                                               (elaboration-state-names state))
                                         (elaboration-state-definitions state)
                                         (cons checked-definition
                                               (elaboration-state-definitions state))
                                         registered-def checked-definition)
                                   (pushnew id
                                            (elaboration-state-explicit-signature-ids state)
                                            :test #'string=)
                                   (record-semantic-occurrence
                                    state :name name
                                    :span (surface-proof-block-target-span proof-block)
                                    :target-kind :definition
                                    :target-id id
                                    :type (eval-core signature-core nil
                                                     (elaboration-state-global-env state))
                                    :context (empty-kernel-context))
                                   (when ensures-clauses
                                     (elaborate-proof-where-subset
                                      state post-where-items private-prefix
                                      saved-module-name)
                                     (let* ((post-env (elaboration-state-global-env state))
                                            (sig (core-definition-signature checked-definition)))
                                       (multiple-value-bind (ens-pi-groups ens-result-core)
                                           (extract-proof-target-signature-groups sig)
                                         (multiple-value-bind (param-ctx level-groups param-names)
                                             (build-proof-param-context
                                              ens-pi-groups post-env
                                              (surface-proof-block-target-span proof-block))
                                           (let* ((pdepth (kernel-context-depth param-ctx))
                                                  (fn-call-core
                                                    (build-core-app-spine
                                                     (make-core-global
                                                      :id id
                                                      :span (surface-proof-block-target-span
                                                             proof-block))
                                                     (build-core-vars-for-level-groups
                                                      level-groups pdepth
                                                      (surface-proof-block-target-span
                                                       proof-block))
                                                     (surface-proof-block-target-span
                                                      proof-block)))
                                                  (fn-call-sem
                                                    (force-semantic-value
                                                     (eval-core fn-call-core
                                                                (kernel-env-for-depth pdepth)
                                                                post-env)))
                                                  (result-type-sem
                                                    (force-semantic-value
                                                     (eval-core ens-result-core
                                                                (kernel-env-for-depth pdepth)
                                                                post-env))))
                                             (dolist (eclause ensures-clauses)
                                               (elaborate-ensures-clause
                                                state saved-module-name name id
                                                ens-pi-groups ens-result-core param-ctx
                                                level-groups param-names fn-call-core
                                                fn-call-sem result-type-sem eclause))))))))))))))))
              (setf (elaboration-state-module-name state) saved-module-name
                    (elaboration-state-names state)
                    (if registered-def
                        (cons (cons name id) saved-names)
                        saved-names)))
            (values pending registered-def)))))))

(defun elaborate-toplevel-proof-block (state item pending)
  (let* ((target-name (surface-proof-block-target-name item))
         (target-span (surface-proof-block-target-span item))
         (module-name (elaboration-state-module-name state))
         (target-id (lookup-surface-global
                     (elaboration-state-names state) target-name)))
    (unless target-id
      (elaborate-fail
       :unknown-proof-target
       (format nil "unknown function ~S in proof block" target-name)
       item
       :span target-span
       :details (list :name target-name)))
    (let* ((global-env (elaboration-state-global-env state))
           (target-def (lookup-core-definition global-env target-id)))
      (unless target-def
        (elaborate-fail
         :unknown-proof-target
         (format nil "proof target ~S has no checked definition" target-name)
         item
         :span target-span
         :details (list :name target-name)))
      (record-semantic-occurrence
       state :name target-name
       :span target-span
       :target-kind :definition
       :target-id target-id
       :type (eval-core (core-definition-signature target-def) nil global-env)
       :context (empty-kernel-context))
      (unless (module-prefix-p target-id module-name)
        (elaborate-fail
         :orphan-proof-block
         (format nil
                 "proof block for ~S must be declared in the same module as its definition"
                 target-name)
         item
         :span target-span
         :details (list :name target-name :target-id target-id)))
      (unless (member target-id (elaboration-state-explicit-signature-ids state)
                      :test #'string=)
        (elaborate-fail
         :missing-annotation
         (format nil
                 "proof block for ~S requires an explicit type signature"
                 target-name)
         item
         :span target-span
         :details (list :name target-name)))
      (let* ((clauses (surface-proof-block-clauses item))
             (termination-clauses
               (remove-if-not
                (lambda (c)
                  (member (surface-proof-clause-kind c) '(:acc :decreases)))
                clauses))
             (ensures-clauses
               (remove-if-not
                (lambda (c) (eq (surface-proof-clause-kind c) :ensures))
                clauses)))
        (when (> (length termination-clauses) 1)
          (elaborate-fail
           :duplicate-termination-clause
           (format nil
                   "proof block for ~S may contain at most one acc or decreases clause"
                   target-name)
           (second termination-clauses)))
        (when termination-clauses
          (elaborate-fail
           :misplaced-termination-clause
           (format nil
                   "~A clause for ~S must immediately follow its recursive '<-' definition"
                   (string-downcase
                    (symbol-name
                     (surface-proof-clause-kind (first termination-clauses))))
                   target-name)
           (first termination-clauses)))
        (when ensures-clauses
          (when (core-signature-ends-in-universe-p
                 (core-definition-signature target-def))
            (elaborate-fail
             :invalid-proof-target
             (format nil "ensures requires a value-level function, not type ~S"
                     target-name)
             item
             :span target-span
             :details (list :name target-name)))
          (unless (core-definition-pure-p target-def)
            (elaborate-fail
             :impure-proof-target
             (format nil "ensures requires a pure function, but ~S is not pure"
                     target-name)
             item
             :span target-span
             :details (list :name target-name)))
          (unless (core-definition-total-p target-def)
            (elaborate-fail
             :non-total-proof-target
             (format nil "ensures requires a total function, but ~S is not total"
                     target-name)
             item
             :span target-span
             :details (list :name target-name)))
          (let ((saved-names (elaboration-state-names state))
                (saved-module-name (elaboration-state-module-name state))
                (where-items (surface-proof-block-where-items item)))
            (unwind-protect
                 (progn
                   (when where-items
                     (let ((where-pending nil)
                           (private-prefix
                             (format nil "~A:$proof$~A$~D"
                                     saved-module-name target-name
                                     (incf (elaboration-state-proof-counter state)))))
                       (setf (elaboration-state-module-name state) private-prefix)
                       (dolist (witem where-items)
                         (unless (or (surface-signature-p witem)
                                     (surface-binding-p witem))
                           (elaborate-fail
                            :invalid-proof-where
                            "proof block where clause only allows signatures and definitions"
                            witem))
                         (multiple-value-bind (new-wp wdef)
                             (elaborate-toplevel-item state witem where-pending)
                           (declare (ignore wdef))
                           (setf where-pending new-wp)))
                       (when where-pending
                         (let* ((entry (first where-pending))
                                (span (getf (cdr entry) :span)))
                           (elaborate-fail
                            :missing-definition
                            (format nil
                                    "signature ~S in proof where clause has no definition"
                                    (car entry))
                            nil
                            :span span
                            :details (list :name (car entry)))))
                       (setf (elaboration-state-module-name state)
                             saved-module-name)))
                   (let* ((cur-env (elaboration-state-global-env state))
                          (sig (core-definition-signature target-def)))
                     (multiple-value-bind (pi-groups result-core)
                         (extract-proof-target-signature-groups sig)
                       (multiple-value-bind (param-ctx level-groups param-names)
                           (build-proof-param-context
                            pi-groups cur-env target-span)
                         (let* ((depth (kernel-context-depth param-ctx))
                                (fn-call-core
                                  (build-core-app-spine
                                   (make-core-global :id target-id :span target-span)
                                   (build-core-vars-for-level-groups
                                    level-groups depth target-span)
                                   target-span))
                                (fn-call-sem
                                  (force-semantic-value
                                   (eval-core fn-call-core
                                              (kernel-env-for-depth depth)
                                              cur-env)))
                                (result-type-sem
                                  (force-semantic-value
                                   (eval-core result-core
                                              (kernel-env-for-depth depth)
                                              cur-env))))
                           (dolist (clause ensures-clauses)
                             (elaborate-ensures-clause
                              state saved-module-name target-name target-id
                              pi-groups result-core param-ctx level-groups
                              param-names fn-call-core fn-call-sem
                              result-type-sem clause)))))))
              (setf (elaboration-state-names state) saved-names
                    (elaboration-state-module-name state) saved-module-name)))))
      (values pending nil))))

(defun surface-type-forming-definition-p (surface)
  (cond
    ((surface-choice-p surface) t)
    ((surface-combination-type-p surface) t)
    ((surface-newtype-p surface) t)
    ((surface-lambda-p surface)
     (surface-type-forming-definition-p (surface-lambda-body surface)))
    (t nil)))

(defun surface-parameterless-type-forming-p (surface)
  (or (surface-choice-p surface)
      (surface-combination-type-p surface)
      (surface-newtype-p surface)))

(defun elaborate-mutual-type-signature (state context surface)
  "Synthesize a core signature for a type-forming expression (choice, record type, newtype, or parameterized lambda thereof)."
  (cond
    ((surface-parameterless-type-forming-p surface)
     (make-core-universe
      :level (make-core-global :id "std:Z" :span (surface-span surface))
      :span (surface-span surface)))
    ((surface-lambda-p surface)
     (elaborate-recursive-choice-signature state context surface))
    (t nil)))

(defun surface-choice-newtype-constructors (surface)
  (cond
    ((surface-choice-p surface)
     (remove-if-not #'surface-constructor-unique-p
                    (surface-choice-constructors surface)))
    ((surface-newtype-p surface)
     (surface-choice-newtype-constructors (surface-newtype-type surface)))
    ((surface-lambda-p surface)
     (surface-choice-newtype-constructors (surface-lambda-body surface)))
    (t nil)))

(defun elaborate-toplevel-mutual (state item pending)
  (let* ((snapshot (capture-elaboration-state state))
         (old-env (elaboration-state-global-env state))
         (old-names (elaboration-state-names state))
         (module-name (elaboration-state-module-name state))
         (committed-p nil)
         (holes-only-p nil)
         (signature-items nil)
         (bindings nil)
         (instances nil)
         (signature-names nil)
         (binding-names nil))
    (unwind-protect
         (progn
           ;; Phase 0: collect & validate items
           (dolist (member (surface-mutual-items item))
             (cond
               ((surface-signature-p member)
                (let ((name (surface-signature-name member)))
                  (when (or (reserved-surface-name-p name)
                            (lookup-surface-global old-names name)
                            (assoc name pending :test #'string=)
                            (member name signature-names :test #'string=))
                    (elaborate-fail
                     :duplicate-definition
                     (format nil "duplicate or reserved mutual signature ~S" name)
                     member))
                  (push name signature-names)
                  (push (cons name member) signature-items)))
               ((surface-binding-p member)
                (let ((name (surface-binding-name member))
                      (value (surface-binding-value member)))
                  (when (surface-interface-p value)
                    (elaborate-fail
                     :unsupported-syntax
                     "interface definitions are not allowed inside mutual blocks"
                     member))
                  (when (or (reserved-surface-name-p name)
                            (lookup-surface-global old-names name)
                            (assoc name pending :test #'string=)
                            (member name binding-names :test #'string=))
                    (elaborate-fail
                     :duplicate-definition
                     (format nil "duplicate or reserved mutual definition ~S" name)
                     member))
                  (push name binding-names)
                  (push member bindings)))
               ((surface-instance-binding-p member)
                (push member instances))
               (t
                (elaborate-fail
                 :unsupported-syntax
                 "top-level mutual block only allows signatures, definitions, and impl declarations"
                 member))))
           (setf bindings (nreverse bindings)
                 instances (nreverse instances))
           (when (and (null bindings) (null instances) (null signature-items))
             (setf committed-p t)
             (return-from elaborate-toplevel-mutual (values pending nil)))
           (dolist (name signature-names)
             (unless (member name binding-names :test #'string=)
               (let ((sig-item (cdr (assoc name signature-items :test #'string=))))
                 (elaborate-fail
                  :missing-definition
                  (format nil "signature ~S has no mutual definition" name)
                  sig-item
                  :details (list :name name)))))
           ;; Build binding descriptors
           (let* ((descriptors
                    (loop for binding in bindings
                          collect
                          (let* ((name (surface-binding-name binding))
                                 (id (format nil "~A:~A" module-name name))
                                 (value (surface-binding-value binding))
                                 (recursive-p (surface-binding-recursive-p binding))
                                 (sig-item (cdr (assoc name signature-items :test #'string=)))
                                 (inline-ann (surface-binding-annotation binding))
                                 (ann-node
                                   (cond
                                     (sig-item
                                      (when inline-ann
                                        (elaborate-fail
                                         :duplicate-definition
                                         (format nil "mutual member ~S already has a signature" name)
                                         binding))
                                      (surface-signature-annotation sig-item))
                                     (inline-ann inline-ann)
                                     (t nil)))
                                 (choice-def-p (surface-choice-definition-p value))
                                 (nominal-p (surface-nominal-expression-p value))
                                 (type-forming-p (surface-type-forming-definition-p value))
                                 (kind
                                   (cond
                                     ((and recursive-p choice-def-p)
                                      (if (surface-newtype-choice-expression-p value)
                                          :nominal
                                          :inductive))
                                     (nominal-p :nominal)
                                     (type-forming-p :alias)
                                     (recursive-p :recursive-function)
                                     ((or (surface-lambda-p value)
                                          (surface-branches-p value))
                                      :function)
                                     (t :alias))))
                            (list :name name
                                  :id id
                                  :binding binding
                                  :value value
                                  :recursive-p recursive-p
                                  :annotation ann-node
                                  :has-signature (not (null ann-node))
                                  :choice-def-p choice-def-p
                                  :nominal-p nominal-p
                                  :type-forming-p type-forming-p
                                  :kind kind
                                  :signature-core nil
                                  :signature-erased-p nil
                                  :signature-multiplicity :default
                                  :declared-type nil
                                  :definition nil
                                  :registered-p nil))))
                  (mutual-env-entries nil)
                  (mutual-names old-names)
                  (instance-headers nil))
             (labels ((rebuild-mutual-env ()
                        (let ((env old-env))
                          (dolist (def mutual-env-entries env)
                            (setf env (acons (core-definition-id def) def env)))))
                      (sync-state-env ()
                        (setf (elaboration-state-global-env state) (rebuild-mutual-env)
                              (elaboration-state-names state) mutual-names))
                      (set-env-entry (def)
                        (let ((id (core-definition-id def)))
                          (if (find id mutual-env-entries :key #'core-definition-id :test #'string=)
                              (setf mutual-env-entries
                                    (mapcar (lambda (entry)
                                              (if (string= (core-definition-id entry) id)
                                                  def
                                                  entry))
                                            mutual-env-entries))
                              (setf mutual-env-entries
                                    (append mutual-env-entries (list def)))))
                        (sync-state-env))
                      (register-placeholder (desc sig-core &key (erased nil) (mult :default) declared-type)
                        (setf (getf desc :signature-core) sig-core
                              (getf desc :signature-erased-p) erased
                              (getf desc :signature-multiplicity) mult
                              (getf desc :declared-type) declared-type
                              (getf desc :registered-p) t)
                        (let ((name (getf desc :name))
                              (id (getf desc :id)))
                          (unless (assoc name mutual-names :test #'string=)
                            (push (cons name id) mutual-names))
                          (set-env-entry
                           (make-core-definition
                            :id id
                            :kind (getf desc :kind)
                            :signature sig-core
                            :body nil
                            :total-p (if (core-type-level-result-p sig-core) t nil)
                            :pure-p t
                            :span (surface-span (getf desc :binding))))))
                      (unregistered-names ()
                        (loop for desc in descriptors
                              unless (getf desc :registered-p)
                              collect (getf desc :name)))
                      (mentions-unregistered-p (surface-node &optional self-name)
                        (let ((unreg (unregistered-names))
                              (refs (surface-referenced-variable-names surface-node)))
                          (some (lambda (r)
                                  (or (and self-name (string= r self-name))
                                      (member r unreg :test #'string=)))
                                refs))))
               ;; Phase 1a: register parameterless unannotated type-forming bindings (signature = Type)
               (dolist (desc descriptors)
                 (when (and (not (getf desc :has-signature))
                            (surface-parameterless-type-forming-p (getf desc :value)))
                   (register-placeholder
                    desc
                    (make-core-universe
                     :level (make-core-global :id "std:Z"
                                              :span (surface-span (getf desc :binding)))
                     :span (surface-span (getf desc :binding))))))
               ;; Names referenced in any type-forming body, explicit signature, or impl head
               ;; (unannotated non-type-forming bindings referenced there, like TermList = List(Tree),
               ;; are inferred in Phase 1b/1c; other unannotated value bindings are deferred until
               ;; Phase 2b after type bodies are promoted so constructors & record fields are visible).
               (let ((type-referenced-names
                       (let ((names nil))
                         (dolist (d descriptors)
                           (when (getf d :type-forming-p)
                             (dolist (r (surface-referenced-variable-names (getf d :value)))
                               (pushnew r names :test #'string=)))
                           (when (getf d :annotation)
                             (dolist (r (surface-referenced-variable-names (getf d :annotation)))
                               (pushnew r names :test #'string=))))
                         (dolist (inst instances)
                           (dolist (r (surface-referenced-variable-names
                                       (surface-instance-binding-head inst)))
                             (pushnew r names :test #'string=)))
                         ;; Transitive closure across unannotated bindings
                         (loop with changed = t
                               while changed
                               do (setf changed nil)
                                  (dolist (d descriptors)
                                    (when (and (null (getf d :annotation))
                                               (not (getf d :type-forming-p))
                                               (member (getf d :name) names :test #'string=))
                                      (dolist (r (surface-referenced-variable-names (getf d :value)))
                                        (unless (member r names :test #'string=)
                                          (push r names)
                                          (setf changed t))))))
                         names)))
                 ;; Phase 1b/1c: fixed-point registration of parameterized type-forming bindings,
                 ;; explicit signatures, and type-referenced unannotated aliases (e.g. TermList = List(Tree))
                 (loop with progress = t
                       while progress
                       do (setf progress nil)
                          (dolist (desc descriptors)
                            (unless (getf desc :registered-p)
                              (let ((ann (getf desc :annotation))
                                    (val (getf desc :value))
                                    (name (getf desc :name))
                                    (id (getf desc :id)))
                                (cond
                                  ((and (null ann) (getf desc :type-forming-p))
                                   (unless (mentions-unregistered-p val name)
                                     (let ((sig (elaborate-mutual-type-signature
                                                 state (empty-kernel-context) val)))
                                       (register-placeholder desc sig)
                                       (setf progress t))))
                                  (ann
                                   (unless (mentions-unregistered-p ann nil)
                                     (with-elaboration-state-slots state
                                         ((elaboration-state-current-definition-id id))
                                       (multiple-value-bind (core semantic mult erased)
                                           (elaborate-surface-type-annotation
                                            state (empty-kernel-context) ann)
                                         (let* ((adjusted (annotation-multiplicity-core core mult))
                                                (sem (if (eq adjusted core)
                                                         semantic
                                                         (eval-core adjusted nil
                                                                    (elaboration-state-global-env state)))))
                                           (register-placeholder
                                            desc adjusted
                                            :erased erased
                                            :mult (stored-multiplicity mult)
                                            :declared-type sem))))
                                     (setf progress t)))
                                  ((member name type-referenced-names :test #'string=)
                                   (unless (mentions-unregistered-p val name)
                                     (with-elaboration-state-slots state
                                         ((elaboration-state-current-definition-id id)
                                          (elaboration-state-definition-coverage-complete-p t))
                                       (multiple-value-bind (body-core inferred-type)
                                           (elaborate-infer state (empty-kernel-context) val)
                                         (let* ((cur-env (elaboration-state-global-env state))
                                                (sig-core (readback-value inferred-type 0))
                                                (def (make-core-definition
                                                      :id id
                                                      :kind (getf desc :kind)
                                                      :signature sig-core
                                                      :body body-core
                                                      :total-p t
                                                      :pure-p t
                                                      :result-erased-p
                                                      (definition-result-erased-p
                                                       sig-core nil inferred-type cur-env)
                                                      :coverage-complete-p
                                                      (elaboration-state-definition-coverage-complete-p state)
                                                      :span (surface-span (getf desc :binding)))))
                                           (setf (getf desc :signature-core) sig-core
                                                 (getf desc :declared-type) inferred-type
                                                 (getf desc :definition) def
                                                 (getf desc :registered-p) t)
                                           (push (cons name id) mutual-names)
                                           (set-env-entry def)
                                           (setf progress t)))))))))))
                 ;; Any remaining annotated or parameterized-type bindings (e.g. mutually-referential signatures);
                 ;; non-type-referenced unannotated value bindings are deferred until after Phase 2a.
                 (dolist (desc descriptors)
                   (unless (getf desc :registered-p)
                     (cond
                       ((getf desc :annotation)
                        (with-elaboration-state-slots state
                            ((elaboration-state-current-definition-id (getf desc :id)))
                          (multiple-value-bind (core semantic mult erased)
                              (elaborate-surface-type-annotation
                               state (empty-kernel-context) (getf desc :annotation))
                            (let* ((adjusted (annotation-multiplicity-core core mult))
                                   (sem (if (eq adjusted core)
                                            semantic
                                            (eval-core adjusted nil
                                                       (elaboration-state-global-env state)))))
                              (register-placeholder
                               desc adjusted
                               :erased erased
                               :mult (stored-multiplicity mult)
                               :declared-type sem)))))
                       ((getf desc :type-forming-p)
                        (let ((sig (elaborate-mutual-type-signature
                                    state (empty-kernel-context) (getf desc :value))))
                          (register-placeholder desc sig)))
                       ((member (getf desc :name) type-referenced-names :test #'string=)
                        (elaborate-fail
                         :missing-annotation
                         (format nil "mutual member ~S requires a type signature"
                                 (getf desc :name))
                         (getf desc :binding)))))))
               ;; Phase 1d: pre-register ONLY newtype-marked constructors
               (dolist (desc descriptors)
                 (when (getf desc :choice-def-p)
                   (let ((owner-id (getf desc :id)))
                     (dolist (ctor (surface-choice-newtype-constructors (getf desc :value)))
                       (let ((cname (surface-constructor-name ctor)))
                         (register-unique-constructor
                          state cname owner-id
                          (format nil "~A:ctor:~A" owner-id cname)))))))
               ;; Phase 2a: elaborate type-level definitions first, promoting each into mutual-env
               (dolist (desc descriptors)
                 (when (and (getf desc :registered-p)
                            (null (getf desc :definition))
                            (core-type-level-result-p (getf desc :signature-core)))
                   (let* ((id (getf desc :id))
                          (kind (getf desc :kind))
                          (val (getf desc :value))
                          (binding (getf desc :binding))
                          (sig-core (getf desc :signature-core))
                          (nominal-choice-p
                            (and (member kind '(:inductive :nominal))
                                 (getf desc :choice-def-p))))
                     (with-elaboration-state-slots state
                         ((elaboration-state-current-definition-id id)
                          (elaboration-state-current-choice-nominal-id
                           (when (member kind '(:inductive :nominal)) id))
                          (elaboration-state-definition-coverage-complete-p t))
                       (let* ((semantic-type
                                (or (getf desc :declared-type)
                                    (eval-core sig-core nil (elaboration-state-global-env state))))
                              (body-core
                                (if (getf desc :has-signature)
                                    (elaborate-check state (empty-kernel-context) val semantic-type)
                                    (multiple-value-bind (core inferred-type)
                                        (elaborate-infer state (empty-kernel-context) val)
                                      (setf sig-core (readback-value inferred-type 0)
                                            (getf desc :signature-core) sig-core)
                                      core))))
                         (when (and (eq kind :inductive)
                                    (not (core-choice-type-expression-p body-core)))
                           (elaborate-fail
                            :invalid-choice-definition
                            "recursive choice definition must produce a choice"
                            binding))
                         (when (and nominal-choice-p
                                    (core-choice-type-expression-p body-core))
                           (set-core-choice-expression-nominal-id body-core id))
                         (let ((def (make-core-definition
                                     :id id
                                     :kind kind
                                     :signature sig-core
                                     :body body-core
                                     :total-p t
                                     :pure-p t
                                     :value-multiplicity (getf desc :signature-multiplicity)
                                     :span (surface-span binding))))
                           (setf (getf desc :definition) def)
                           (set-env-entry def)))))))
               ;; Phase 1e (after type bodies are available): register impl instance headers
               (dolist (inst-item instances)
                 (let* ((header (elaborate-instance-binding-header state inst-item))
                        (inst-id (getf header :id))
                        (inst-info (getf header :instance-info)))
                   (push header instance-headers)
                   (set-env-entry
                    (make-core-definition
                     :id inst-id
                     :kind (getf header :kind)
                     :signature (getf header :signature-core)
                     :body nil
                     :total-p nil
                     :pure-p t
                     :span (getf header :span)))
                   (setf (elaboration-state-instances state)
                         (append (elaboration-state-instances state)
                                 (list inst-info)))))
               (setf instance-headers (nreverse instance-headers))
               ;; Phase 2b-unannotated: infer deferred unannotated value bindings in topological order
               ;; now that all mutual type bodies and impl headers are in mutual-env.
               (loop with progress = t
                     while progress
                     do (setf progress nil)
                        (dolist (desc descriptors)
                          (unless (getf desc :registered-p)
                            (let ((val (getf desc :value))
                                  (name (getf desc :name))
                                  (id (getf desc :id)))
                              (unless (mentions-unregistered-p val name)
                                (with-elaboration-state-slots state
                                    ((elaboration-state-current-definition-id id)
                                     (elaboration-state-definition-coverage-complete-p t))
                                  (multiple-value-bind (body-core inferred-type)
                                      (elaborate-infer state (empty-kernel-context) val)
                                    (let* ((cur-env (elaboration-state-global-env state))
                                           (sig-core (readback-value inferred-type 0))
                                           (def (make-core-definition
                                                 :id id
                                                 :kind (getf desc :kind)
                                                 :signature sig-core
                                                 :body body-core
                                                 :total-p t
                                                 :pure-p t
                                                 :result-erased-p
                                                 (definition-result-erased-p
                                                  sig-core nil inferred-type cur-env)
                                                 :coverage-complete-p
                                                 (elaboration-state-definition-coverage-complete-p state)
                                                 :span (surface-span (getf desc :binding)))))
                                      (setf (getf desc :signature-core) sig-core
                                            (getf desc :declared-type) inferred-type
                                            (getf desc :definition) def
                                            (getf desc :registered-p) t)
                                      (push (cons name id) mutual-names)
                                      (set-env-entry def)
                                      (setf progress t)))))))))
               (dolist (desc descriptors)
                 (unless (getf desc :registered-p)
                   (elaborate-fail
                    :missing-annotation
                    (format nil "mutual member ~S requires a type signature"
                            (getf desc :name))
                    (getf desc :binding))))
               ;; Phase 2b: elaborate non-type function/value definitions
               (dolist (desc descriptors)
                 (when (null (getf desc :definition))
                   (let* ((id (getf desc :id))
                          (kind (getf desc :kind))
                          (val (getf desc :value))
                          (binding (getf desc :binding))
                          (sig-core (getf desc :signature-core))
                          (cur-env (elaboration-state-global-env state)))
                     (with-elaboration-state-slots state
                         ((elaboration-state-current-definition-id id)
                          (elaboration-state-definition-coverage-complete-p t))
                       (let* ((semantic-type
                                (eval-core sig-core nil cur-env))
                              (body-core
                                (elaborate-check state (empty-kernel-context) val semantic-type))
                              (def (make-core-definition
                                    :id id
                                    :kind kind
                                    :signature sig-core
                                    :body body-core
                                    :total-p (not (eq kind :recursive-function))
                                    :pure-p t
                                    :result-erased-p
                                    (definition-result-erased-p
                                     sig-core (getf desc :signature-erased-p)
                                     semantic-type cur-env)
                                    :coverage-complete-p
                                    (elaboration-state-definition-coverage-complete-p state)
                                    :value-multiplicity (getf desc :signature-multiplicity)
                                    :span (surface-span binding))))
                         (setf (getf desc :definition) def)
                         (set-env-entry def))))))
               ;; Phase 2c: elaborate impl bodies
               (let ((impl-definitions
                       (loop for header in instance-headers
                             collect
                             (with-elaboration-state-slots state
                                 ((elaboration-state-current-definition-id (getf header :id))
                                  (elaboration-state-definition-coverage-complete-p t))
                               (let ((def (elaborate-instance-binding-body state header)))
                                 (set-env-entry def)
                                 def)))))
                 ;; Phase 3: solve constraints, report typed holes, zonk, kernel check, totality
                 (handler-case (solve-pending-constraints state)
                   (castam-elaboration-error (condition)
                     (let* ((diag (castam-elaboration-error-diagnostic condition))
                            (code (diagnostic-code diag)))
                       (cond
                         ((and (elaboration-state-holes state)
                               (member code '(:unsolved-metavariable
                                              :ambiguous-instance
                                              :unresolved-constraint)))
                          (setf holes-only-p t)
                          (record-top-level-semantic-definition state item nil)
                          (report-elaboration-holes state))
                         ((elaboration-state-holes state)
                          ;; Concrete sibling error alongside a typed hole: report both
                          (let* ((holes (reverse (elaboration-state-holes state)))
                                 (constraints (elaboration-state-constraints state))
                                 (hole-diags
                                   (mapcar (lambda (h)
                                             (elab-hole-diagnostic h constraints))
                                           holes)))
                            (setf (elaboration-state-holes state) nil)
                            (error 'castam-multiple-diagnostics-error
                                   :diagnostic diag
                                   :diagnostics (cons diag hole-diags))))
                         (t (error condition))))))
                 (when (elaboration-state-holes state)
                   (setf holes-only-p t)
                   (record-top-level-semantic-definition state item nil)
                   (report-elaboration-holes state))
                 (let* ((raw-defs (append (mapcar (lambda (d) (getf d :definition)) descriptors)
                                          impl-definitions))
                        (zonked-defs (mapcar (lambda (d) (zonk-core-definition state d))
                                             raw-defs))
                        (group-id (when (> (length zonked-defs) 1)
                                    (format nil "~A:$mutual~D"
                                            module-name
                                            (incf (elaboration-state-choice-counter state))))))
                   ;; Every non-type binding participating in a value-level recursive SCC must use '<-'
                   (let* ((value-defs
                            (remove-if #'core-definition-type-level-p zonked-defs))
                          (value-ids (mapcar #'core-definition-id value-defs))
                          (value-map (make-hash-table :test #'equal)))
                     (dolist (def value-defs)
                       (setf (gethash (core-definition-id def) value-map) def))
                     (let ((recursive-ids
                             (mutual-recursive-node-keys
                              value-ids
                              (lambda (uid)
                                (let ((body (core-definition-body
                                             (gethash uid value-map))))
                                  (loop for vid in value-ids
                                        when (and body
                                                  (core-term-contains-global-p
                                                   body vid))
                                          collect vid))))))
                       (dolist (desc descriptors)
                         (let ((id (getf desc :id)))
                           (when (and (gethash id recursive-ids)
                                      (not (getf desc :recursive-p)))
                             (elaborate-fail
                              :invalid-recursion
                              (format nil
                                      "recursive definition ~S in mutual block must use '<-'"
                                      (getf desc :name))
                              (getf desc :binding)
                              :details (list :name (getf desc :name))))))))
                   (when group-id
                     (dolist (def zonked-defs)
                       (setf (core-definition-mutual-group-id def) group-id)))
                   (let* ((checked-defs
                            (check-core-mutual-definitions old-env zonked-defs))
                          (checked-defs
                            (finalize-mutual-definitions-totality
                             state checked-defs old-env))
                          (final-env old-env))
                     (dolist (def checked-defs)
                       (setf final-env (register-core-definition final-env def)))
                     (setf (elaboration-state-global-env state) final-env
                           (elaboration-state-names state) mutual-names
                           (elaboration-state-definitions state)
                           (append (reverse checked-defs)
                                   (elaboration-state-definitions state)))
                     (dolist (desc descriptors)
                       (when (getf desc :has-signature)
                         (pushnew (getf desc :id)
                                  (elaboration-state-explicit-signature-ids state)
                                  :test #'string=)))
                     ;; Refresh instance-info entries with zonked head-args in final-env
                     (when instance-headers
                       (let* ((header-ids (mapcar (lambda (h) (getf h :id)) instance-headers))
                              (preserved
                                (remove-if
                                 (lambda (info)
                                   (member (instance-info-id info) header-ids :test #'string=))
                                 (elaboration-state-instances state)))
                              (refreshed
                                (mapcar (lambda (h)
                                          (finalize-instance-info-for-env state h final-env))
                                        instance-headers)))
                         (setf (elaboration-state-instances state)
                               (append preserved refreshed))))
                     (setf committed-p t)
                     (values pending (first checked-defs))))))))
      (unless committed-p
        (let ((partial-occurrences
                (elaboration-state-semantic-occurrences state))
              (partial-definitions
                (when holes-only-p
                  (elaboration-state-semantic-definitions state))))
          (restore-elaboration-state state snapshot)
          (setf (elaboration-state-semantic-occurrences state)
                partial-occurrences)
          (when partial-definitions
            (setf (elaboration-state-semantic-definitions state)
                  partial-definitions)))))))

(defun elaborate-toplevel-item (state item pending)
  (let ((*verification-evidence* nil))
    (with-elaboration-state-slots state ((elaboration-state-definition-coverage-complete-p t))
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
       (multiple-value-bind (core-signature semantic multiplicity erased-p)
           (elaborate-surface-type-annotation
            state (empty-kernel-context)
            (surface-signature-annotation item))
         (declare (ignore semantic))
         (let* ((adjusted
                  (annotation-multiplicity-core
                   core-signature multiplicity))
                (semantic (if (eq adjusted core-signature)
                              nil
                              (eval-core
                               adjusted nil
                               (elaboration-state-global-env state)))))
           (declare (ignore semantic))
           (values (cons (cons name
                               (list :signature adjusted
                                     :erased erased-p
                                     :multiplicity (stored-multiplicity multiplicity)
                                     :span (surface-signature-span item)
                                     :source *diagnostic-source*
                                     :path *diagnostic-path*))
                         pending)
                   nil)))))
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
              (signature-erased-p nil)
              (signature-multiplicity :default)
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
                  signature-erased-p (getf (cdr pending-entry) :erased)
                  signature-multiplicity
                  (getf (cdr pending-entry) :multiplicity :default)
                  pending (remove name pending
                                  :key #'car :test #'string=)))
           (annotation
            (with-elaboration-state-slots state ((elaboration-state-current-definition-id id))
              (multiple-value-bind (core semantic multiplicity erased-p)
                  (elaborate-surface-type-annotation
                   state (empty-kernel-context) annotation)
                (let* ((adjusted
                         (annotation-multiplicity-core core multiplicity))
                       (semantic
                         (if (eq adjusted core)
                             semantic
                             (eval-core
                              adjusted nil
                              (elaboration-state-global-env state)))))
                  (setf has-signature t
                        signature-core adjusted
                        signature-erased-p erased-p
                        signature-multiplicity multiplicity
                        declared-type semantic))))))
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
              (with-elaboration-state-slots state ((elaboration-state-current-definition-id id) (elaboration-state-current-choice-nominal-id id))
                (let* ((body-core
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
                         :value-multiplicity signature-multiplicity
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
                    (when has-signature
                      (pushnew id (elaboration-state-explicit-signature-ids state)
                               :test #'string=))
                    (values pending checked-definition)))))))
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
              (with-elaboration-state-slots state ((elaboration-state-current-definition-id id))
                (let* ((body-core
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
                         :result-erased-p
                         (definition-result-erased-p
                          signature-core signature-erased-p
                          declared-type old-env)
                         :coverage-complete-p
                         (elaboration-state-definition-coverage-complete-p state)
                         :value-multiplicity signature-multiplicity
                         :span (surface-span item))))
                  (let* ((checked
                           (finalize-core-definition
                            state definition old-env))
                         (checked-definition
                           (finalize-definition-totality
                            state checked old-env)))
                    (setf (elaboration-state-global-env state)
                          (register-core-definition
                           old-env checked-definition)
                          (elaboration-state-names state)
                          (cons (cons name id) old-names)
                          (elaboration-state-definitions state)
                          (cons checked-definition
                                (elaboration-state-definitions state)))
                    (when has-signature
                      (pushnew id (elaboration-state-explicit-signature-ids state)
                               :test #'string=))
                    (values pending checked-definition)))))))
           (t
            (with-elaboration-state-slots state ((elaboration-state-current-definition-id id) (elaboration-state-current-choice-nominal-id (when (and (not recursive-p) (surface-nominal-expression-p value)) id)))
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
                      :result-erased-p
                      (definition-result-erased-p
                       signature-core signature-erased-p
                       declared-type global-env)
                      :coverage-complete-p
                      (elaboration-state-definition-coverage-complete-p state)
                      :value-multiplicity signature-multiplicity
                      :span (surface-span item))))
              (let* ((checked
                       (finalize-core-definition
                        state definition global-env))
                     (checked-definition
                       (finalize-definition-totality
                        state checked global-env)))
                (setf (elaboration-state-global-env state)
                      (register-core-definition
                       global-env checked-definition)
                      (elaboration-state-names state)
                      (cons (cons name id)
                            (elaboration-state-names state))
                      (elaboration-state-definitions state)
                      (cons checked-definition
                            (elaboration-state-definitions state)))
                (when has-signature
                  (pushnew id (elaboration-state-explicit-signature-ids state)
                           :test #'string=))
                (values pending checked-definition)))))))))
    ((surface-import-p item)
     (values pending nil))
    ((surface-import-impl-p item)
     (values pending nil))
    ((surface-export-p item)
     (values pending nil))
    ((surface-export-impl-p item)
     (elaborate-fail :unsupported-module
                     "export impl is not supported" item))
    ((surface-oracle-p item)
     (multiple-value-bind (new-pending definition)
         (elaborate-module-declarations
          state
          (elaboration-state-module-name state)
          (list item)
          :total-functions-p (elaboration-state-module-total-oracle-functions-p state)
          :effectful-names (elaboration-state-module-effectful-oracle-names state)
          :unrestricted-names (elaboration-state-module-unrestricted-oracle-names state)
          :pending pending)
       (values new-pending definition)))
    ((surface-pattern-binding-p item)
     (elaborate-toplevel-pattern-binding state item pending))
    ((surface-instance-binding-p item)
     (let ((checked (elaborate-toplevel-instance-binding state item)))
       (values pending checked)))
    ((surface-proof-block-p item)
     (elaborate-toplevel-proof-block state item pending))
    ((surface-mutual-p item)
     (elaborate-toplevel-mutual state item pending))
    ((surface-error-p item)
     (values pending nil))
    (t
     (elaborate-fail :unsupported-syntax
                     "unsupported top-level item" item))))))

(defun resolve-module-spec-id (state spec)
  (or (cdr (assoc spec (elaboration-state-module-spec-map state)
                  :test #'string=))
      spec))

(defun lookup-module-interface (state path)
  (cdr (assoc path (elaboration-state-module-imports state)
              :test #'string=)))

(defun surface-export-name-id-alist (state surface)
  (let ((names nil))
    (cond
      ((surface-combination-p surface)
       (dolist (key (surface-combination-keys surface))
         (when (surface-binding-p key)
           (let ((name (surface-binding-name key))
                 (value (surface-binding-value key)))
             (when (surface-variable-p value)
               (let ((id (lookup-surface-global
                          (elaboration-state-names state)
                          (surface-variable-name value))))
                 (when id
                   (push (cons name id) names))))))))
      ((surface-variable-p surface)
       (let ((id (lookup-surface-global
                  (elaboration-state-names state)
                  (surface-variable-name surface))))
         (when id
           (push (cons (surface-variable-name surface) id) names)))))
    (nreverse names)))

(defun core-signature-ends-in-universe-p (core)
  (cond
    ((core-universe-p core) t)
    ((core-pi-group-p core)
     (core-signature-ends-in-universe-p
      (core-pi-group-result core)))
    ((core-lam-group-p core)
     (core-signature-ends-in-universe-p
      (core-lam-group-body core)))
    ((core-multiplicity-p core)
     (core-signature-ends-in-universe-p
      (core-multiplicity-type core)))
    (t nil)))

(defun elaborate-declaration-toplevel-item (state item pending)
  (let ((snapshot (capture-elaboration-state state))
        (committed-p nil))
    (unwind-protect
         (progn
           (when (surface-proof-block-p item)
             (elaborate-fail
              :invalid-declaration
              "proof blocks are only allowed in .ctm implementation modules"
              item
              :details (list :name (surface-proof-block-target-name item)
                             :kind :proof-block)))
           (when (surface-mutual-p item)
             (dolist (child (surface-mutual-items item))
               (when (surface-instance-binding-p child)
                 (elaborate-fail
                  :invalid-declaration
                  "impl declarations are not allowed in .d.ctm declaration files"
                  child
                  :details (list :kind :instance)))))
           (multiple-value-bind (new-pending definition)
               (elaborate-toplevel-item state item pending)
             (when (and (surface-binding-p item)
                        definition
                        (not (core-signature-ends-in-universe-p
                              (core-definition-signature definition))))
               (elaborate-fail
                :invalid-declaration
                (format nil "declaration binding ~S must be type-level"
                        (surface-binding-name item))
                item
                :details (list :name (surface-binding-name item)
                               :kind :runtime-definition)))
             (when (surface-mutual-p item)
               (dolist (child (surface-mutual-items item))
                 (when (surface-binding-p child)
                   (let* ((name (surface-binding-name child))
                          (id (lookup-surface-global
                               (elaboration-state-names state) name))
                          (def (and id
                                    (lookup-core-definition
                                     (elaboration-state-global-env state) id))))
                     (when (and def
                                (not (core-signature-ends-in-universe-p
                                      (core-definition-signature def))))
                       (elaborate-fail
                        :invalid-declaration
                        (format nil "declaration binding ~S must be type-level" name)
                        child
                        :details (list :name name
                                       :kind :runtime-definition)))))))
             (setf committed-p t)
             (values new-pending definition)))
      (unless committed-p
        (restore-elaboration-state state snapshot)))))

(defun pending-signature-diagnostic (entry)
  (let* ((details (cdr entry))
         (span (getf details :span))
         (source (getf details :source))
         (path (getf details :path)))
    (make-diagnostic
     :phase :elaborate
     :code :missing-definition
     :message
     (format nil "signature ~S has no definition" (car entry))
     :span span
     :details (list :name (car entry))
     :source (or source *diagnostic-source*)
     :path (or path *diagnostic-path*))))

(defun resolve-declaration-body-oracles (items)
  (let ((pending-signatures (make-hash-table :test #'equal))
        (consumed-signatures (make-hash-table :test #'eq))
        (resolved-items nil))
    (dolist (item items)
      (cond
        ((surface-signature-p item)
         (unless (gethash (surface-signature-name item) pending-signatures)
           (setf (gethash (surface-signature-name item) pending-signatures)
                 item))
         (push item resolved-items))
        ((and (surface-oracle-p item)
              (null (surface-oracle-annotation item)))
         (let* ((name (surface-oracle-name item))
                (sig (gethash name pending-signatures)))
           (if sig
               (progn
                 (remhash name pending-signatures)
                 (setf (gethash sig consumed-signatures) t)
                 (push (make-surface-oracle
                        :name name
                        :annotation (surface-signature-annotation sig)
                        :separated-p t
                        :span (surface-oracle-span item)
                        :documentation (surface-oracle-documentation item))
                       resolved-items))
               (push item resolved-items))))
        (t
         (push item resolved-items))))
    (remove-if (lambda (item) (gethash item consumed-signatures))
               (nreverse resolved-items))))

(defun elaborate-module-declarations
    (state module-name declarations
     &key (total-functions-p nil)
          (effectful-names nil)
          (unrestricted-names nil)
          pending)
  (let ((last-checked nil))
    (dolist (declaration declarations)
      (let* ((name (surface-oracle-name declaration))
             (effectful
               (not (null (member name effectful-names :test #'string=))))
             (unrestricted
               (not (null (member name unrestricted-names :test #'string=))))
             (pending-entry (assoc name pending :test #'string=))
             (annotation (surface-oracle-annotation declaration)))
        (when (or (reserved-surface-name-p name)
                  (lookup-surface-global
                   (elaboration-state-names state) name))
          (elaborate-fail
           :duplicate-definition
           (format nil "oracle declaration ~S conflicts with an existing name"
                   name)
           declaration))
        (when (and pending-entry annotation)
          (elaborate-fail
           :duplicate-definition
           (format nil "oracle ~S already has a signature" name)
           declaration))
        (unless (or pending-entry annotation)
          (elaborate-fail
           :missing-signature
           (format nil "oracle declaration ~S requires a type signature" name)
           declaration
           :details (list :name name)))
        (multiple-value-bind (adjusted multiplicity erased-p)
            (if pending-entry
                (let ((entry (cdr pending-entry)))
                  (setf pending (remove name pending :key #'car :test #'string=))
                  (values (getf entry :signature)
                          (getf entry :multiplicity :default)
                          (getf entry :erased)))
                (multiple-value-bind (core semantic mult erased)
                    (elaborate-surface-type-annotation
                     state (empty-kernel-context) annotation)
                  (declare (ignore semantic))
                  (values (annotation-multiplicity-core core mult)
                          mult
                          erased)))
          (declare (ignore erased-p))
          (let* ((opaque-p
                   (core-signature-ends-in-universe-p adjusted))
                 (id (format nil "~A:~A" module-name name))
                 (oracle-spec (lookup-builtin-oracle-spec id))
                 (definition
                   (make-core-definition
                    :id id
                    :kind :oracle
                    :signature adjusted
                    :body nil
                    :total-p (if oracle-spec
                                 (oracle-spec-total-p oracle-spec)
                                 (if (and (not effectful)
                                          (or opaque-p total-functions-p))
                                     t nil))
                    :pure-p (if oracle-spec
                                (eq (oracle-spec-purity oracle-spec) :pure)
                                (not effectful))
                    :unrestricted-p (if oracle-spec
                                        (oracle-spec-unrestricted-p oracle-spec)
                                        unrestricted)
                    :result-erased-p nil
                    :value-multiplicity (stored-multiplicity multiplicity)
                    :span (surface-oracle-span declaration)))
                 (checked
                   (finalize-core-definition
                    state definition
                    (elaboration-state-global-env state))))
            (setf (elaboration-state-global-env state)
                  (register-core-definition
                   (elaboration-state-global-env state) checked)
                  (elaboration-state-names state)
                  (cons (cons name id) (elaboration-state-names state))
                  (elaboration-state-definitions state)
                  (cons checked (elaboration-state-definitions state))
                  last-checked checked)))))
    (values pending last-checked)))

(defun elaborate-declaration-item
    (state module-name item pending diagnostics
     declaration-source declaration-path effectful-names recover-p)
  (let ((*diagnostic-source*
          (or declaration-source *diagnostic-source*))
        (*diagnostic-path*
          (or declaration-path *diagnostic-path*))
        (*record-signature-definition-id-p* t))
    (cond
      ((surface-oracle-p item)
       (flet ((run ()
                (multiple-value-bind (new-pending definition)
                    (elaborate-module-declarations
                     state module-name (list item)
                     :effectful-names effectful-names
                     :pending pending)
                  (declare (ignore definition))
                  (setf pending new-pending))
                (record-top-level-semantic-definition state item nil)))
         (if recover-p
             (multiple-value-bind (result ok new-diagnostics)
                 (run-elaboration-step-recovering
                  diagnostics (lambda () (run) nil))
               (declare (ignore result ok))
               (values pending new-diagnostics))
             (progn
               (run)
               (values pending diagnostics)))))
      ((or (surface-signature-p item)
           (surface-binding-p item)
           (surface-mutual-p item))
       (if recover-p
           (multiple-value-bind (new-pending definition new-diagnostics)
               (recover-elaboration-item
                state item pending diagnostics
                :item-elaborator #'elaborate-declaration-toplevel-item)
             (declare (ignore definition))
             (values new-pending new-diagnostics))
           (multiple-value-bind (new-pending definition)
               (elaborate-declaration-toplevel-item
                state item pending)
             (record-top-level-semantic-definition
              state item definition)
             (values new-pending diagnostics))))
      (t
       (values pending diagnostics)))))

(defun validate-export-placement (items)
  (let ((seen-export nil))
    (dolist (item items)
      (cond
        ((surface-error-p item) nil)
        ((or (surface-export-p item)
             (surface-export-impl-p item))
         (setf seen-export t))
        (seen-export
         (elaborate-fail
          :export-not-last
          "export and export impl declarations must appear after all definitions"
          item))))))

(defun surface-choice-constructor-names (node)
  (cond
    ((surface-choice-p node)
     (mapcar #'surface-constructor-name
             (surface-choice-constructors node)))
    ((surface-newtype-p node)
     (surface-choice-constructor-names (surface-newtype-type node)))
    (t nil)))

(defun surface-top-level-defined-names (item)
  (cond
    ((surface-signature-p item)
     (list (surface-signature-name item)))
    ((surface-binding-p item)
     (let* ((name (surface-binding-name item))
            (value (surface-binding-value item)))
       (append (list name)
               (surface-choice-constructor-names value))))
    ((surface-pattern-binding-p item)
     (surface-pattern-bound-names (surface-pattern-binding-pattern item)))
    ((surface-oracle-p item)
     (list (surface-oracle-name item)))
    ((surface-mutual-p item)
     (loop for child in (surface-mutual-items item)
           append (surface-top-level-defined-names child)))
    (t nil)))

(defun recover-elaboration-item
    (state item pending diagnostics &key (item-elaborator #'elaborate-toplevel-item))
  (let* ((names (surface-top-level-defined-names item))
         (snapshot (capture-elaboration-state state))
         (saved-pending pending)
         (binding-item-p (surface-binding-p item)))
    (labels ((recover (new-diagnostics)
               (let ((partial-occurrences
                       (elaboration-state-semantic-occurrences state))
                     (partial-definitions
                       (when (and new-diagnostics
                                  (every (lambda (diag)
                                           (eq (diagnostic-code diag) :typed-hole))
                                         new-diagnostics))
                         (elaboration-state-semantic-definitions state))))
                 (restore-elaboration-state state snapshot)
                 (setf (elaboration-state-semantic-occurrences state)
                       partial-occurrences)
                 (when partial-definitions
                   (setf (elaboration-state-semantic-definitions state)
                         partial-definitions)))
               (mark-names-poisoned state names)
               (values
                (if binding-item-p
                    (remove-if
                     (lambda (entry)
                       (member (car entry) names :test #'string=))
                     saved-pending)
                    saved-pending)
                nil
                (append diagnostics new-diagnostics))))
      (handler-case
          (multiple-value-bind (new-pending definition)
              (funcall item-elaborator state item pending)
            (record-top-level-semantic-definition state item definition)
            (unmark-names-poisoned state names)
            (values new-pending definition diagnostics))
        (poisoned-reference (condition)
          (declare (ignore condition))
          (recover nil))
        (castam-multiple-diagnostics-error (condition)
          (recover (castam-multiple-diagnostics-error-diagnostics condition)))
        (castam-elaboration-error (condition)
          (recover (list (castam-elaboration-error-diagnostic condition))))
        (core-type-error (condition)
          (recover (list (core-type-error->diagnostic condition))))
        (core-definition-error (condition)
          (recover (list (core-definition-error->diagnostic condition))))
        (core-eval-error (condition)
          (recover (list (core-eval-error->diagnostic condition))))
        (core-syntax-error (condition)
          (recover (list (core-syntax-error->diagnostic condition))))))))

(defun run-elaboration-step-recovering
    (diagnostics thunk)
  (handler-case
      (values (multiple-value-list (funcall thunk)) t diagnostics)
    (poisoned-reference (condition)
      (declare (ignore condition))
      (values nil nil diagnostics))
    (castam-multiple-diagnostics-error (condition)
      (values nil nil
              (append diagnostics
                      (castam-multiple-diagnostics-error-diagnostics
                       condition))))
    (castam-elaboration-error (condition)
      (values nil nil
              (append diagnostics
                      (list (castam-elaboration-error-diagnostic
                             condition)))))
    (core-type-error (condition)
      (values nil nil
              (append diagnostics
                      (list (core-type-error->diagnostic condition)))))
    (core-definition-error (condition)
      (values nil nil
              (append diagnostics
                      (list (core-definition-error->diagnostic
                             condition)))))
    (core-eval-error (condition)
      (values nil nil
              (append diagnostics
                      (list (core-eval-error->diagnostic condition)))))
    (core-syntax-error (condition)
      (values nil nil
              (append diagnostics
                      (list (core-syntax-error->diagnostic condition)))))))

(defun surface-export-referenced-names (surface)
  (cond
    ((surface-combination-p surface)
     (loop for key in (surface-combination-keys surface)
           append
           (cond
             ((surface-binding-p key)
              (let ((value (surface-binding-value key)))
                (when (surface-variable-p value)
                  (list (surface-variable-name value)))))
             ((surface-variable-p key)
              (list (surface-variable-name key)))
             (t nil))))
    ((surface-variable-p surface)
     (list (surface-variable-name surface)))
    (t nil)))

(defun check-standalone-export
    (state pending export-node declaration-standalone-p)
  (when (and declaration-standalone-p export-node pending)
    (let* ((names
             (surface-export-referenced-names
              (surface-export-value export-node)))
           (unbacked
             (find-if
              (lambda (name)
                (assoc name pending :test #'string=))
              names)))
      (when unbacked
        (elaborate-fail
         :unbacked-declaration
         (format nil
                 "declaration module exports unbacked runtime value ~S"
                 unbacked)
         export-node
         :details (list :name unbacked))))))

(defun elaborate-export-node (state module-name export-node)
  (when export-node
    (multiple-value-bind (core type)
        (elaborate-infer state (empty-kernel-context)
                         (surface-export-value export-node))
      (let* ((export-id (format nil "~A:$export" module-name))
             (definition
               (make-core-definition
                :id export-id
                :kind :alias
                :signature (readback-value type 0)
                :body core
                :total-p t
                :pure-p t
                :span (surface-span export-node)))
             (checked
               (finalize-core-definition
                state definition
                (elaboration-state-global-env state))))
        (setf (elaboration-state-global-env state)
              (register-core-definition
               (elaboration-state-global-env state) checked)
              (elaboration-state-definitions state)
              (cons checked (elaboration-state-definitions state)))
        (values (make-core-global :id export-id)
                (eval-core (core-definition-signature checked)
                           nil
                           (elaboration-state-global-env state))
                (surface-export-name-id-alist
                 state (surface-export-value export-node)))))))

(defun elaborate-import-item (state item)
  (let* ((raw-path (if (surface-import-p item)
                       (surface-import-path item)
                       (surface-import-impl-path item)))
         (path (resolve-module-spec-id state raw-path))
         (interface (lookup-module-interface state path)))
    (unless interface
      (elaborate-fail :module-not-found
                      (format nil "module ~S has not been loaded" raw-path)
                      item
                      :details (list :path raw-path)))
    (when (and (surface-import-p item)
               (null (module-interface-export-core interface)))
      (elaborate-fail :module-no-export
                      (format nil "module ~S has no export" raw-path)
                      item
                      :details (list :path raw-path)))
    (merge-module-interface-into-state
     state interface item
     :names-p (surface-import-p item)
     :instances-p (surface-import-impl-p item))))

(defstruct prelude-snapshot
  source
  state
  definitions
  semantic-info
  erased-definitions)

(defvar *prelude-snapshot-cache* nil)
(defvar *prelude-parse-count* 0)

(defun elaborate-prelude-program
    (program &key (module-name "std") (recover-p nil))
  (let* ((base-environment (standard-core-environment))
         (state
           (make-elaboration-state
            :module-name module-name
            :global-env base-environment))
         (pending nil)
         (diagnostics nil))
    (let ((remaining (surface-program-items program)))
      (loop while remaining
            do (let ((item (pop remaining)))
                 (cond
                   ((surface-oracle-p item)
                    (if recover-p
                        (multiple-value-bind (result ok new-diagnostics)
                            (run-elaboration-step-recovering
                             diagnostics
                             (lambda ()
                               (multiple-value-bind (new-pending definition)
                                   (elaborate-module-declarations
                                    state module-name (list item)
                                    :pending pending)
                                 (declare (ignore definition))
                                 (setf pending new-pending))
                               (record-top-level-semantic-definition state item nil)
                               nil))
                          (declare (ignore result ok))
                          (setf diagnostics new-diagnostics))
                        (multiple-value-bind (new-pending definition)
                            (elaborate-module-declarations
                             state module-name (list item)
                             :pending pending)
                          (declare (ignore definition))
                          (setf pending new-pending)
                          (record-top-level-semantic-definition state item nil))))
                   ((and remaining (termination-proof-pair-p item (first remaining)))
                    (let ((proof-block (pop remaining)))
                      (if recover-p
                          (multiple-value-bind (new-pending definition new-diagnostics)
                              (recover-elaboration-item
                               state item pending diagnostics
                               :item-elaborator
                               (lambda (st it pend)
                                 (elaborate-toplevel-wf-termination-pair
                                  st it proof-block pend)))
                            (declare (ignore definition))
                            (setf pending new-pending
                                  diagnostics new-diagnostics))
                          (multiple-value-bind (new-pending definition)
                              (elaborate-toplevel-wf-termination-pair
                               state item proof-block pending)
                            (record-top-level-semantic-definition
                             state item definition)
                            (setf pending new-pending)))))
                   (t
                    (if recover-p
                        (multiple-value-bind (new-pending definition new-diagnostics)
                            (recover-elaboration-item state item pending diagnostics)
                          (declare (ignore definition))
                          (setf pending new-pending
                                diagnostics new-diagnostics))
                        (multiple-value-bind (new-pending definition)
                            (elaborate-toplevel-item state item pending)
                          (record-top-level-semantic-definition
                           state item definition)
                          (setf pending new-pending))))))))
    (when pending
      (if recover-p
          (dolist (entry pending)
            (let ((span (getf (cdr entry) :span)))
              (setf diagnostics
                    (append diagnostics
                            (list
                             (make-diagnostic
                              :phase :elaborate
                              :code :missing-definition
                              :message
                              (format nil "signature ~S has no definition"
                                      (car entry))
                              :span span
                              :details (list :name (car entry))
                              :source *diagnostic-source*
                              :path *diagnostic-path*))))))
          (elaborate-fail :missing-definition
                          "prelude has an unfinished signature"
                          nil)))
    (values state pending diagnostics)))

(defun build-prelude-snapshot (source)
  (let* ((program (parse-program-raw source)))
    (let ((*diagnostic-source* source)
          (*diagnostic-path* (namestring (prelude-source-pathname))))
      (multiple-value-bind (state pending diagnostics)
          (elaborate-prelude-program program :module-name "std")
        (declare (ignore pending diagnostics))
        (let* ((semantic-info
                 (make-semantic-info
                  :module-name "std"
                  :occurrences
                  (reverse (elaboration-state-semantic-occurrences state))
                  :definitions
                  (reverse (elaboration-state-semantic-definitions state))
                  :module-documentation
                  (surface-program-documentation program)))
               (snapshot (capture-elaboration-state state))
               (definitions
                 (nreverse (elaboration-state-definitions state))))
          (setf (elaboration-state-snapshot-semantic-occurrences snapshot)
                nil
                (elaboration-state-snapshot-semantic-definitions snapshot)
                nil)
          (make-prelude-snapshot
           :source source
           :state snapshot
           :definitions definitions
           :semantic-info semantic-info))))))

(defun current-prelude-semantic-info ()
  (prelude-snapshot-semantic-info
   (prelude-snapshot-for-source *prelude-source*)))

(defun prelude-snapshot-for-source (source)
  (let ((entry (assoc source *prelude-snapshot-cache* :test #'string=)))
    (if entry
        (cdr entry)
        (progn
          (incf *prelude-parse-count*)
          (let ((snapshot (build-prelude-snapshot source)))
            (push (cons source snapshot) *prelude-snapshot-cache*)
            snapshot)))))

(defun elaborate-program-internal
    (surface-program module-name
     &key module-imports module-spec-map prior-definitions declarations ffi-manifest
       declaration-source declaration-path declaration-standalone-p
       failed-module-imports
       (recover-p nil))
  (unless (surface-program-p surface-program)
    (elaborate-fail :invalid-program
                    "elaborate-program requires a surface program"
                    nil))
  (let* ((prelude (prelude-snapshot-for-source *prelude-source*))
         (state (make-elaboration-state
                 :module-name "std"
                 :global-env (standard-core-environment)))
         (pending nil))
    (restore-elaboration-state state (prelude-snapshot-state prelude))
    (dolist (entry failed-module-imports)
      (mark-names-poisoned state (cdr entry)))
    (let ((prelude-definitions (prelude-snapshot-definitions prelude))
          (diagnostics nil))
      (setf (elaboration-state-definitions state) nil
            (elaboration-state-module-name state) module-name
            (elaboration-state-module-imports state) module-imports
            (elaboration-state-module-spec-map state) module-spec-map)
      (dolist (definition prior-definitions)
        (unless (lookup-core-definition
                 (elaboration-state-global-env state)
                 (core-definition-id definition))
          (setf (elaboration-state-global-env state)
                (register-core-definition
                 (elaboration-state-global-env state) definition))))
      (let* ((implementation-items (surface-program-items surface-program))
             (declaration-items (or declarations nil))
             (export-source-items
               (if declaration-standalone-p
                   declaration-items
                   implementation-items))
             (import-entries
               (let ((seen (make-hash-table :test #'equal))
                     (entries nil))
                 (flet ((add (items declaration-p)
                          (dolist (item items)
                            (when (or (surface-import-p item)
                                      (surface-import-impl-p item))
                              (let* ((raw-path
                                       (if (surface-import-p item)
                                           (surface-import-path item)
                                           (surface-import-impl-path item)))
                                     (path (resolve-module-spec-id state raw-path))
                                     (key (list
                                           (if (surface-import-p item)
                                               :import
                                               :import-impl)
                                           path)))
                                (unless (gethash key seen)
                                  (setf (gethash key seen) t)
                                  (push (list item declaration-p)
                                        entries)))))))
                   (add declaration-items t)
                   (add implementation-items nil))
                 (nreverse entries)))
             (export-items
               (remove-if-not #'surface-export-p export-source-items))
             (export-impl-items
               (remove-if-not #'surface-export-impl-p export-source-items))
             (implementation-body-items
               (remove-if (lambda (item)
                            (or (surface-import-p item)
                                (surface-import-impl-p item)
                                (surface-export-p item)
                                (surface-export-impl-p item)))
                          implementation-items))
             (declaration-body-items
               (resolve-declaration-body-oracles
                (remove-if (lambda (item)
                             (or (surface-import-p item)
                                 (surface-import-impl-p item)
                                 (surface-export-p item)
                                 (surface-export-impl-p item)))
                           declaration-items)))
             (effectful-names
               (when ffi-manifest
                 (funcall 'ffi-effectful-declaration-names
                          (append
                           (surface-oracle-declarations
                            declaration-items)
                           (surface-oracle-declarations
                            implementation-items
                            declaration-items))
                          ffi-manifest))))
        (setf (elaboration-state-module-effectful-oracle-names state)
              effectful-names)
        (dolist (entry import-entries)
          (let* ((item (first entry))
                 (declaration-p (second entry))
                 (*diagnostic-source*
                   (if declaration-p
                       (or declaration-source *diagnostic-source*)
                       *diagnostic-source*))
                 (*diagnostic-path*
                   (if declaration-p
                       (or declaration-path *diagnostic-path*)
                       *diagnostic-path*))
                 (raw-path (if (surface-import-p item)
                               (surface-import-path item)
                               (surface-import-impl-path item)))
                 (path (resolve-module-spec-id state raw-path)))
            (unless (assoc path failed-module-imports :test #'string=)
              (if recover-p
                  (multiple-value-bind (result ok new-diagnostics)
                      (run-elaboration-step-recovering
                       diagnostics
                       (lambda () (elaborate-import-item state item)))
                    (declare (ignore result ok))
                    (setf diagnostics new-diagnostics))
                  (elaborate-import-item state item)))))
        (let* ((oracle-items
                 (remove-if-not #'surface-oracle-p
                                declaration-body-items))
               (opaque-oracle-items
                 (remove-if-not
                  (lambda (item)
                    (surface-oracle-annotation-ends-in-universe-p
                     (surface-oracle-annotation item)))
                  oracle-items))
               (oracle-function-items
                 (remove-if
                  (lambda (item)
                    (surface-oracle-annotation-ends-in-universe-p
                     (surface-oracle-annotation item)))
                  oracle-items))
               (type-items
                 (remove-if-not
                  (lambda (item)
                    (or (surface-binding-p item)
                        (surface-mutual-p item)))
                  declaration-body-items))
               (signature-items
                 (remove-if-not #'surface-signature-p
                                declaration-body-items))
               (ordered-declaration-items
                 (append opaque-oracle-items
                         type-items
                         oracle-function-items
                         signature-items)))
          (dolist (item ordered-declaration-items)
            (multiple-value-bind (new-pending new-diagnostics)
                (elaborate-declaration-item
                 state module-name item pending diagnostics
                 declaration-source declaration-path
                 effectful-names recover-p)
              (setf pending new-pending
                    diagnostics new-diagnostics))))
        (let ((remaining implementation-body-items))
          (loop while remaining
                do (let ((item (pop remaining)))
                     (if (and remaining
                              (termination-proof-pair-p item (first remaining)))
                         (let ((proof-block (pop remaining)))
                           (if recover-p
                               (multiple-value-bind (new-pending definition new-diagnostics)
                                   (recover-elaboration-item
                                    state item pending diagnostics
                                    :item-elaborator
                                    (lambda (st it pend)
                                      (elaborate-toplevel-wf-termination-pair
                                       st it proof-block pend)))
                                 (declare (ignore definition))
                                 (setf pending new-pending
                                       diagnostics new-diagnostics))
                               (multiple-value-bind (new-pending definition)
                                   (elaborate-toplevel-wf-termination-pair
                                    state item proof-block pending)
                                 (record-top-level-semantic-definition
                                  state item definition)
                                 (setf pending new-pending))))
                         (if recover-p
                             (multiple-value-bind (new-pending definition new-diagnostics)
                                 (recover-elaboration-item state item pending diagnostics)
                               (declare (ignore definition))
                               (setf pending new-pending
                                     diagnostics new-diagnostics))
                             (multiple-value-bind (new-pending definition)
                                 (elaborate-toplevel-item state item pending)
                               (record-top-level-semantic-definition
                                state item definition)
                               (setf pending new-pending)))))))
        (unless declaration-standalone-p
          (when pending
            (if recover-p
                (dolist (entry pending)
                  (unless (poisoned-name-p state (car entry))
                    (setf diagnostics
                          (append diagnostics
                                  (list
                                   (pending-signature-diagnostic entry))))))
                (error 'castam-elaboration-error
                       :diagnostic
                       (pending-signature-diagnostic
                        (first pending))))))
        (if recover-p
            (multiple-value-bind (result ok new-diagnostics)
                (run-elaboration-step-recovering
                 diagnostics
                 (lambda () (validate-export-placement export-source-items)))
              (declare (ignore result ok))
              (setf diagnostics new-diagnostics))
            (validate-export-placement export-source-items))
        (if recover-p
            (multiple-value-bind (result ok new-diagnostics)
                (run-elaboration-step-recovering
                 diagnostics
                 (lambda ()
                   (when (> (length export-items) 1)
                     (elaborate-fail
                      :duplicate-export
                      "module may contain at most one export declaration"
                      (second export-items)))))
              (declare (ignore result ok))
              (setf diagnostics new-diagnostics))
            (when (> (length export-items) 1)
              (elaborate-fail :duplicate-export
                              "module may contain at most one export declaration"
                              (second export-items))))
        (let ((export-core nil)
              (export-type nil)
              (export-names nil)
              (export-node (first export-items)))
          (if recover-p
              (let ((snapshot (capture-elaboration-state state)))
                (multiple-value-bind (result ok new-diagnostics)
                    (run-elaboration-step-recovering
                     diagnostics
                     (lambda ()
                       (when export-node
                         (check-standalone-export
                          state pending export-node
                          declaration-standalone-p)
                         (elaborate-export-node
                          state module-name export-node))))
                  (setf diagnostics new-diagnostics)
                  (if ok
                      (when result
                        (setf export-core (first result)
                              export-type (second result)
                              export-names (third result)))
                      (restore-elaboration-state state snapshot))))
              (when export-node
                (check-standalone-export
                 state pending export-node declaration-standalone-p)
                (multiple-value-setq (export-core export-type export-names)
                  (elaborate-export-node state module-name export-node))))
          (let ((finalize
                  (lambda ()
                    (let* ((user-definitions
                             (nreverse (elaboration-state-definitions state)))
                           (checked-program
                             (make-checked-program
                              :definitions user-definitions
                              :global-env (elaboration-state-global-env state)
                              :runtime-definitions
                              (append prelude-definitions prior-definitions
                                      user-definitions)
                              :module-sources
                              (let ((entries nil))
                                (when (or *diagnostic-path* *diagnostic-source*)
                                  (push (cons module-name
                                              (cons *diagnostic-path*
                                                    *diagnostic-source*))
                                        entries))
                                (when (and (boundp '*prelude-source*)
                                           *prelude-source*)
                                  (push (cons "std"
                                              (cons "stdlib/prelude.ctm"
                                                    *prelude-source*))
                                        entries))
                                (nreverse entries))))
                           (interface
                             (make-module-interface
                              :name module-name
                              :path module-name
                              :export-core export-core
                              :export-type export-type
                              :exports export-names
                              :interfaces
                              (module-interface-interfaces-for
                               state module-name (mapcar #'cdr export-names))
                              :instances
                              (collect-exported-instances
                               state module-name export-impl-items)
                              :unique-constructors
                              (module-interface-unique-constructors-for
                               state module-name (mapcar #'cdr export-names))
                              :ensures-contracts
                              (module-interface-ensures-contracts-for
                               state (mapcar #'cdr export-names))
                              :ffi-manifest ffi-manifest)))
                      (values checked-program interface)))))
            (if (and recover-p diagnostics)
                (if (every (lambda (diag)
                             (eq (diagnostic-code diag) :typed-hole))
                           diagnostics)
                    (let ((snapshot (capture-elaboration-state state)))
                      (multiple-value-bind (result ok new-diagnostics)
                          (run-elaboration-step-recovering
                           diagnostics
                           (lambda () (funcall finalize)))
                        (setf diagnostics new-diagnostics)
                        (if ok
                            (values nil (second result) diagnostics state)
                            (progn
                              (restore-elaboration-state state snapshot)
                              (values nil nil diagnostics state)))))
                    (values nil nil diagnostics state))
                (let ((snapshot (capture-elaboration-state state)))
                  (multiple-value-bind (result ok new-diagnostics)
                      (run-elaboration-step-recovering
                       diagnostics
                       (lambda () (funcall finalize)))
                    (setf diagnostics new-diagnostics)
                    (if ok
                        (values (first result) (second result)
                                diagnostics state)
                        (progn
                          (restore-elaboration-state state snapshot)
                          (values nil nil diagnostics state))))))))))))

(defun elaborate-program (surface-program &key (module-name "main")
                                              module-imports
                                              module-spec-map
                                              prior-definitions
                                              declarations
                                              declaration-source
                                              declaration-path
                                              declaration-standalone-p
                                              ffi-manifest)
  (handler-case
      (multiple-value-bind (checked interface diagnostics)
          (elaborate-program-internal
           surface-program module-name
           :module-imports module-imports
           :module-spec-map module-spec-map
           :prior-definitions prior-definitions
           :declarations declarations
           :declaration-source declaration-source
           :declaration-path declaration-path
           :declaration-standalone-p declaration-standalone-p
           :ffi-manifest ffi-manifest
           :recover-p nil)
        (if diagnostics
            (first diagnostics)
            (values checked interface)))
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

(defun elaborate-program-recovering
    (surface-program &key (module-name "main")
                           module-imports
                           module-spec-map
                           prior-definitions
                           declarations
                           declaration-source
                           declaration-path
                           declaration-standalone-p
                           ffi-manifest
                           failed-module-imports
                           parse-diagnostics)
  (declare (ignore parse-diagnostics))
  (handler-case
      (multiple-value-bind (checked interface diagnostics state)
          (elaborate-program-internal
           surface-program module-name
           :module-imports module-imports
           :module-spec-map module-spec-map
           :prior-definitions prior-definitions
           :declarations declarations
           :declaration-source declaration-source
           :declaration-path declaration-path
           :declaration-standalone-p declaration-standalone-p
           :ffi-manifest ffi-manifest
           :failed-module-imports failed-module-imports
           :recover-p t)
        (let ((semantic-info
                (make-semantic-info
                 :module-name module-name
                 :occurrences
                 (reverse (elaboration-state-semantic-occurrences state))
                 :definitions
                 (reverse (elaboration-state-semantic-definitions state))
                 :module-documentation
                 (surface-program-documentation surface-program))))
          (values checked interface diagnostics semantic-info)))
    (castam-elaboration-error (condition)
      (values nil nil
              (list (castam-elaboration-error-diagnostic condition))
              nil))))

