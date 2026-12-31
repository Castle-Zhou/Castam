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
                              :multiplicity (if (or (eq mult :erased)
                                                    (sem-universe-p psem))
                                                :erased
                                                mult)
                              :visibility :explicit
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
                                    :multiplicity :erased
                                    :visibility :implicit
                                    :span (surface-span proof-surface))))
                             (push binder proof-binders)
                             (setf proof-context
                                   (kernel-context-extend
                                    proof-context
                                    (core-binder-name binder)
                                    psem
                                    :multiplicity :erased
                                    :visibility :implicit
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
               (let ((effective-mult (if erased :erased multiplicity)))
                 (record-parameter-occurrence
                  state name
                  (surface-variable-pattern-span pattern)
                  type-semantic
                  (surface-pattern-parameter-span parameter)
                  :multiplicity effective-mult
                  :context cur)
                 (push (make-core-binder
                        :name name
                        :type type-core
                        :multiplicity effective-mult
                        :visibility :explicit
                        :span (surface-pattern-parameter-span parameter))
                       binders)
                 (setf cur
                       (kernel-context-extend
                        cur name type-semantic
                        :multiplicity effective-mult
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

(defun instantiate-choice-owner-core (state context choice-id span node)
  (let* ((global-env (elaboration-state-global-env state))
         (base-owner (make-core-global :id choice-id :span span))
         (base-def (lookup-core-definition global-env choice-id))
         (applied-core base-owner)
         (cur-val (kernel-evaluate-type global-env context base-owner))
         (choice-type (kernel-resolve-choice-value global-env cur-val)))
    (when choice-type
      (return-from instantiate-choice-owner-core
        (values applied-core choice-type)))
    (unless base-def
      (elaborate-fail :not-a-choice
                      "constructor owner is not a choice"
                      node))
    (let ((sig-val (force-semantic-value
                    (eval-core (core-definition-signature base-def)
                               nil global-env))))
      (loop while (sem-pi-group-p sig-val)
            do (let* ((pi-term (sem-pi-group-term sig-val))
                      (binders (core-pi-group-binders pi-term))
                      (param-env (sem-pi-group-env sig-val))
                      (param-cores nil)
                      (param-values nil))
                 (dolist (binder binders)
                   (let* ((domain (force-semantic-value
                                   (eval-core (core-binder-type binder)
                                              param-env global-env)))
                          (meta-core
                            (fresh-elab-meta
                             state domain context span
                             :constructor-type-param))
                          (meta-val
                            (meta-semantic-value
                             (core-meta-cell meta-core) span)))
                     (push meta-core param-cores)
                     (push meta-val param-values)
                     (setf param-env
                           (semantic-env-extend param-env (list meta-val)))))
                 (setf param-cores (nreverse param-cores)
                       param-values (nreverse param-values)
                       applied-core (make-core-app-group
                                     :function applied-core
                                     :arguments param-cores
                                     :span span)
                       sig-val (force-semantic-value
                                (instantiate-pi-result sig-val param-values)))))
      (let ((resolved (kernel-resolve-choice-value
                       global-env
                       (kernel-evaluate-type
                        global-env context applied-core))))
        (unless resolved
          (elaborate-fail :not-a-choice
                          "constructor owner is not a choice"
                          node))
        (values applied-core resolved)))))

(defun elaborate-inferred-constructor-term
    (state context name choice-id unique-id arguments span node &optional name-span)
  (let ((global-env (elaboration-state-global-env state)))
    (multiple-value-bind (owner owner-type)
        (instantiate-choice-owner-core state context choice-id span node)
      (let* ((spec (find-choice-constructor-spec-by-key
                    owner-type name unique-id))
             (payload-types (when spec
                              (eval-choice-payload-types owner-type spec))))
        (unless spec
          (elaborate-fail :unknown-constructor
                          (format nil "unknown constructor ~S" name)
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
                                  :multiplicity (if (sem-universe-p payload-type)
                                                    :erased
                                                    :default)
                                  :visibility :explicit
                                  :span span)))
                 (body-context context))
            (loop for binder in binders
                  for payload-type in payload-types
                  do (setf body-context
                           (kernel-context-extend
                            body-context
                            (core-binder-name binder)
                            payload-type
                            :multiplicity (core-binder-multiplicity binder)
                            :visibility :explicit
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
                      :unique-id unique-id
                      :arguments (append runtime-vars proof-cores)
                      :span span)))
              (if (zerop payload-count)
                  (return-from elaborate-inferred-constructor-term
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
                    (return-from elaborate-inferred-constructor-term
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
                       for index from 0
                       collect (let ((*expected-multiplicity*
                                       (core-constructor-payload-multiplicity
                                        spec index)))
                                 (elaborate-check
                                  state context argument payload-type))))
               (proof-cores
                 (elaborate-constructor-proof-arguments
                  state context owner-type spec runtime-cores span node)))
          (record-semantic-occurrence
           state :name name :span (or name-span span)
           :target-kind :constructor
           :target-id unique-id
           :type (constructor-callable-type
                  state context owner-type spec payload-types)
           :context context)
          (values
           (make-core-constructor
            :owner owner
            :name name
            :unique-id unique-id
            :arguments (append runtime-cores proof-cores)
            :span span)
           owner-type))))))

(defun elaborate-unique-constructor-term
    (state context name arguments span node &optional name-span)
  (let ((entry (lookup-unique-constructor state name)))
    (unless entry
      (return-from elaborate-unique-constructor-term nil))
    (elaborate-inferred-constructor-term
     state context name
     (unique-constructor-entry-choice-id entry)
     (unique-constructor-entry-unique-id entry)
     arguments span node name-span)))

(defun elaborate-lexical-constructor-term
    (state context entry arguments span node &optional name-span)
  (elaborate-inferred-constructor-term
   state context
   (lexical-constructor-entry-name entry)
   (lexical-constructor-entry-choice-id entry)
   nil
   arguments span node name-span))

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
                         for index from 0
                         collect (let ((*expected-multiplicity*
                                         (core-constructor-payload-multiplicity
                                          spec index)))
                                   (elaborate-check
                                    state context argument payload-type))))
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

(defun pattern-binding-effective-multiplicity (binding)
  (if (or (mc-erased-type-p (pattern-binding-type binding))
          (eq (pattern-binding-multiplicity binding) :erased))
      :erased
      (pattern-binding-multiplicity binding)))

(defun pattern-binding-binder (binding depth)
  (make-core-binder
   :name (pattern-binding-name binding)
   :type (readback-value (pattern-binding-type binding) depth)
   :multiplicity (pattern-binding-effective-multiplicity binding)
   :visibility :explicit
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
                      :multiplicity (pattern-binding-effective-multiplicity binding)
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
           :multiplicity (if (or (eq subject-multiplicity :erased)
                                 (sem-universe-p subject-type)
                                 (mc-erased-type-p subject-type))
                             :erased
                             (or subject-multiplicity :default))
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
                           (core-pi-group-multiplicity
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
           ((eq (kernel-binding-multiplicity binding) :erased) :erased)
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
                field-type (core-field-multiplicity field))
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
                          (core-binder-multiplicity binder)))
                    (inner-context
                      (kernel-context-extend
                       context
                       (core-binder-name binder)
                       binder-type
                       :multiplicity effective-mult
                       :visibility (core-binder-visibility binder)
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
                      (core-pi-group-result-multiplicity pi-term)))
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
            :multiplicity (if erased :erased multiplicity)
            :visibility :explicit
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
            (let ((effective-mult (if erased :erased multiplicity)))
              (push (make-core-binder
                     :name name
                     :type type-core
                     :multiplicity effective-mult
                     :visibility :implicit
                     :role nil
                     :span (surface-pattern-parameter-span parameter))
                    binders)
              (setf cur
                    (kernel-context-extend
                     cur name type-semantic
                     :multiplicity effective-mult
                     :visibility :implicit
                     :span (surface-pattern-parameter-span parameter)))
              (record-parameter-occurrence
               state name
               (surface-variable-pattern-span pattern)
               type-semantic
               (surface-pattern-parameter-span parameter)
               :multiplicity effective-mult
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
          (let ((effective-mult (if erased :erased multiplicity)))
            (when name
              (record-parameter-occurrence
               state name
               (prefix-span (surface-parameter-span parameter)
                            (length name))
               type-semantic
               (surface-parameter-span parameter)
               :multiplicity effective-mult
               :context cur))
            (push (make-core-binder
                   :name name
                   :type type-core
                   :multiplicity effective-mult
                   :visibility :explicit
                   :span (surface-parameter-span parameter))
                  binders)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :multiplicity effective-mult
                   :span (surface-parameter-span parameter)))))))
    (multiple-value-bind (result-core result-semantic result-multiplicity
                          result-erased)
        (elaborate-surface-type-annotation
         state cur (surface-function-type-result node))
      (declare (ignore result-semantic result-erased))
      (make-core-pi-group
       :binders (nreverse binders)
       :result (annotation-multiplicity-core result-core result-multiplicity)
       :total-p nil
       :result-multiplicity result-multiplicity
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
          (let ((effective-mult (if erased :erased multiplicity)))
            (record-semantic-occurrence
             state
             :name name
             :span (prefix-span (surface-signature-span key) (length name))
             :target-kind :field
             :target-id name
             :type type-semantic
             :multiplicity effective-mult
             :definition-span (surface-signature-span key)
             :context cur)
            (push (make-core-field
                   :name name
                   :type type-core
                   :multiplicity effective-mult
                   :span (surface-signature-span key))
                  fields)
            (setf cur
                  (kernel-context-extend
                   cur name type-semantic
                   :multiplicity effective-mult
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

(defun semantic-erased-result-p (value depth)
  (let ((value (force-semantic-value value)))
    (cond
      ((sem-pi-group-p value)
       (let* ((term (sem-pi-group-term value))
              (binders (core-pi-group-binders term)))
         (cond
           ((eq (core-pi-group-result-multiplicity term) :erased) t)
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

