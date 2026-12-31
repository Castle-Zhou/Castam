(in-package #:castam)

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
  (let* ((empty-block-p
           (and (surface-branches-p handler-surface)
                (surface-branches-block-p handler-surface)
                (null (surface-branches-branches handler-surface))))
         (patterns (handler-surface-branch-patterns handler-surface)))
    (when (or patterns empty-block-p)
      (let* ((subject-value
               (make-sem-neutral-var (kernel-context-depth context)))
             (matrix
               (cons (list pattern)
                     (mapcar #'list patterns))))
        (unless (branch-patterns-covered-p
                 state
                 (list subject-type)
                 (list subject-value)
                 matrix
                 (1+ (kernel-context-depth context)))
          (elaborate-fail
           :non-exhaustive-pattern
           "else! branches do not cover all values not matched by the let pattern"
           handler-surface
           :span (or (surface-span handler-surface) span)
           :details (list :pattern pattern
                          :missing-patterns
                          (missing-branch-pattern-strings
                           state
                           (list subject-type)
                           (list subject-value)
                           matrix
                           (1+ (kernel-context-depth context))))))))))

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
  (let ((branches (handler-surface-branches handler-surface))
        (empty-block-p
          (and (surface-branches-p handler-surface)
               (surface-branches-block-p handler-surface)
               (null (surface-branches-branches handler-surface)))))
    (cond
      (empty-block-p
       (ensure-else-handler-coverage
        state context pattern handler-surface subject-type span)
       (values
        (elaborate-branch-match-check
         state context subject-core subject-type
         nil span expected-type
         :check-exhaustiveness nil)
        expected-type))
      (branches
       (with-elaboration-state-slots
           state
           ((elaboration-state-definition-coverage-complete-p
             (elaboration-state-definition-coverage-complete-p state)))
         (let ((core
                 (elaborate-branch-match-check
                  state context subject-core subject-type
                  branches span expected-type
                  :check-exhaustiveness nil)))
           (ensure-else-handler-coverage
            state context pattern handler-surface subject-type span)
           (values core expected-type))))
      (t
       (if expected-type
           (let* ((depth (kernel-context-depth context))
                  (handler-pi-term
                    (make-core-pi-group
                     :binders (list (make-core-binder
                                     :name "$else-arg"
                                     :type (readback-value subject-type depth)
                                     :multiplicity :default
                                     :visibility :explicit
                                     :span span))
                     :result (readback-value expected-type (1+ depth))
                     :total-p nil
                     :span span))
                  (expected-handler-type
                    (kernel-evaluate-type
                     (elaboration-state-global-env state)
                     context handler-pi-term))
                  (handler-core
                    (elaborate-check
                     state context handler-surface expected-handler-type)))
             (values
              (make-core-app-group
               :function handler-core
               :arguments (list subject-core)
               :span span)
              expected-type))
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
                  (instantiate-pi-result forced (list subject-value)))))))))))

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
               all-branches span expected-type
               :check-exhaustiveness nil)))
        (ensure-else-handler-coverage
         state context pattern else-surface subject-type span)
        (values core expected-type)))))

(defun elaborate-let-value (state context node)
  (let ((value-surface (surface-let-value node))
        (annotation (surface-let-type-annotation node)))
    (if annotation
        (multiple-value-bind (type-core type-semantic multiplicity erased-p)
            (elaborate-surface-type-annotation state context annotation)
          (declare (ignore erased-p))
          (let* ((adjusted (annotation-multiplicity-core type-core multiplicity))
                 (effective-type
                   (if (eq adjusted type-core)
                       type-semantic
                       (kernel-evaluate-type
                        (elaboration-state-global-env state)
                        context adjusted)))
                 (core-value
                   (let ((*expected-multiplicity* multiplicity))
                     (elaborate-check
                      state context value-surface effective-type))))
            (values core-value effective-type multiplicity)))
        (multiple-value-bind (core-value value-type)
            (elaborate-infer state context value-surface)
          (values core-value value-type :default)))))

(defun elaborate-let-constructor-infer (state context node &key threaded-body-p)
  (let* ((base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node))
         (span (surface-span node))
         (global-env (elaboration-state-global-env state))
         (result-type-meta
           (when (and else-surface else-handler-p)
             (fresh-elaboration-type-meta
              state context span :let-else-result))))
    (multiple-value-bind (rhs-core rhs-type ann-mult)
        (elaborate-let-value state context node)
      (unless (or else-surface
                  (pattern-exhaustive-p state context pattern rhs-type))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node
         :details (list :pattern pattern
                        :missing-patterns
                        (missing-pattern-strings-for-pattern
                         state context pattern rhs-type))))
      (let* ((rhs-mult
               (if (not (eq ann-mult :default))
                   ann-mult
                   (core-expression-known-multiplicity
                    state context rhs-core)))
             (subject-context
               (kernel-context-extend
                context
                *pattern-subject-temp-name*
                rhs-type
                :multiplicity (if (or (eq rhs-mult :erased)
                                      (sem-universe-p rhs-type))
                                  :erased
                                  rhs-mult)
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
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node))
         (span (surface-span node)))
    (multiple-value-bind (rhs-core rhs-type ann-mult)
        (elaborate-let-value state context node)
      (unless (or else-surface
                  (pattern-exhaustive-p state context pattern rhs-type))
        (elaborate-fail
         :non-exhaustive-pattern
         "refutable pattern binding requires an else branch"
         node
         :details (list :pattern pattern
                        :missing-patterns
                        (missing-pattern-strings-for-pattern
                         state context pattern rhs-type))))
      (let* ((rhs-mult
               (if (not (eq ann-mult :default))
                   ann-mult
                   (core-expression-known-multiplicity
                    state context rhs-core)))
             (subject-context
               (kernel-context-extend
                context
                *pattern-subject-temp-name*
                rhs-type
                :multiplicity (if (or (eq rhs-mult :erased)
                                      (sem-universe-p rhs-type))
                                  :erased
                                  rhs-mult)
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

(defun elaborate-let-node (state context node expected-type &key threaded-body-p)
  (when (surface-let-threaded-p node)
    (elaborate-fail
     :threaded-let-outside-do
     "let! is only allowed directly inside a do block"
     node))
  (when (pattern-contains-refutable-p (surface-let-pattern node))
    (return-from elaborate-let-node
      (if expected-type
          (elaborate-let-constructor-check
           state context node expected-type :threaded-body-p threaded-body-p)
          (elaborate-let-constructor-infer
           state context node :threaded-body-p threaded-body-p))))
  (let* ((*verification-evidence* *verification-evidence*)
         (global-env (elaboration-state-global-env state))
         (base-depth (kernel-context-depth context))
         (pattern (surface-let-pattern node))
         (else-surface (surface-let-else-branch node))
         (else-handler-p (surface-let-else-handler-p node))
         (body-surface (surface-let-body node)))
    (multiple-value-bind (core-value value-type ann-mult)
        (elaborate-let-value state context node)
      (let* ((rhs-mult
               (if (not (eq ann-mult :default))
                   ann-mult
                   (core-expression-known-multiplicity
                    state context core-value)))
             (plan (elaborate-pattern
                    state context pattern value-type rhs-mult)))
        (record-pattern-plan-bindings state plan pattern context)
        (check-pattern-exhaustiveness plan else-surface node)
        (let* ((subject-def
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
                 (cond
                   ((and expected-type threaded-body-p)
                    (elaborate-threaded-body-check
                     state body-context body-surface expected-type))
                   (expected-type
                    (elaborate-check state body-context body-surface expected-type))
                   (threaded-body-p
                    (elaborate-threaded-body-infer
                     state body-context body-surface))
                   (t
                    (elaborate-infer state body-context body-surface))))
               (wrapped
                 (wrap-let-pattern-bindings body-core plan base-depth))
               (full-core
                 (make-pattern-subject-let
                  core-value value-type wrapped base-depth
                  (surface-span node) rhs-mult))
               (result-type
                 (or expected-type
                     (infer-core-term global-env context full-core))))
          (when else-surface
            (cond
              (else-handler-p
               (elaborate-else-handler-core
                state context pattern else-surface
                core-value value-type
                (safe-elaborate-evaluate-core
                 state core-value context
                 (elaboration-state-global-env state))
                result-type (surface-span else-surface)))
              (expected-type
               (elaborate-check state context else-surface expected-type))
              (t
               (multiple-value-bind (else-core else-type)
                   (elaborate-infer state context else-surface)
                 (declare (ignore else-core))
                 (ensure-elaborate-type-compatible
                  state result-type else-type context
                  (kernel-context-depth context)
                  (surface-span else-surface) else-surface
                  :code :branch-type-mismatch)))))
          (if expected-type
              full-core
              (values full-core result-type)))))))

(defun elaborate-let-infer-node (state context node &key threaded-body-p)
  (elaborate-let-node state context node nil :threaded-body-p threaded-body-p))

(defun elaborate-let-check-node (state context node expected-type
                                 &key threaded-body-p)
  (elaborate-let-node state context node expected-type
                      :threaded-body-p threaded-body-p))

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
               (binding-mult (if (mc-erased-type-p value-type)
                                 :erased
                                 :default))
               (binder (make-core-binder
                        :name name
                        :type type-term
                        :multiplicity binding-mult
                        :visibility :explicit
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
                 :multiplicity binding-mult
                 :span (surface-span binding))))))
    (values (funcall prepare cur) (nreverse specs))))

(defun elaborate-where-node (state context node expected-type &key threaded-body-p)
  (let ((*verification-evidence* *verification-evidence*))
    (ecase (surface-where-kind node)
      (:bindings
       (let* ((global-env (elaboration-state-global-env state))
              (bindings (where-binding-entries node)))
         (multiple-value-bind (body-core specs)
             (elaborate-where-binding-specs
              state context bindings
              (lambda (cur)
                (cond
                  ((and expected-type threaded-body-p)
                   (elaborate-threaded-body-check
                    state cur (surface-where-body node) expected-type))
                  (expected-type
                   (elaborate-check
                    state cur (surface-where-body node) expected-type))
                  (threaded-body-p
                   (elaborate-threaded-body-infer
                    state cur (surface-where-body node)))
                  (t
                   (elaborate-infer state cur (surface-where-body node))))))
           (let ((full-core (wrap-record-value-lets specs body-core)))
             (if expected-type
                 full-core
                 (values full-core
                         (infer-core-term global-env context full-core)))))))
      (:open
       (let* ((span (surface-span node))
              (let-node
                (make-surface-let
                 :pattern (make-surface-open-pattern :name nil :span span)
                 :value (surface-where-target node)
                 :else-branch nil
                 :body (surface-where-body node)
                 :span span)))
         (elaborate-let-node state context let-node expected-type
                             :threaded-body-p threaded-body-p))))))

(defun elaborate-where-infer (state context node &key threaded-body-p)
  (elaborate-where-node state context node nil :threaded-body-p threaded-body-p))

(defun elaborate-where-check (state context node expected-type &key threaded-body-p)
  (elaborate-where-node state context node expected-type
                        :threaded-body-p threaded-body-p))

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

(defun check-threaded-let-type-annotation
    (state context body-context node result-type span)
  (let ((annotation (surface-let-type-annotation node)))
    (if annotation
        (multiple-value-bind (type-core type-semantic multiplicity erased-p)
            (elaborate-surface-type-annotation state context annotation)
          (declare (ignore erased-p))
          (let* ((adjusted (annotation-multiplicity-core type-core multiplicity))
                 (effective-type
                   (if (eq adjusted type-core)
                       type-semantic
                       (kernel-evaluate-type
                        (elaboration-state-global-env state)
                        context adjusted))))
            (ensure-elaborate-type-compatible
             state result-type effective-type
             body-context (kernel-context-depth body-context)
             span node :code :type-mismatch)
            (values effective-type multiplicity)))
        (values result-type :default))))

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
             (raw-result-type
               (progn
                 (resolve-ready-constraints state)
                 (infer-core-term
                  global-env body-context result-projection))))
        (multiple-value-bind (result-type ann-mult)
            (check-threaded-let-type-annotation
             state context body-context node raw-result-type span)
          (let* ((result-mult
                   (if (not (eq ann-mult :default))
                       ann-mult
                       (core-expression-known-multiplicity
                        state body-context result-projection)))
                 (effective-result-mult
                   (if (or (eq result-mult :erased)
                           (sem-universe-p result-type))
                       :erased
                       result-mult))
                 (body-depth (kernel-context-depth body-context))
                 (result-binder
                   (make-core-binder
                    :name *pattern-subject-temp-name*
                    :type (readback-value result-type body-depth)
                    :multiplicity effective-result-mult
                    :visibility :explicit
                    :span span))
                 (result-context
                   (kernel-context-extend
                    body-context
                    *pattern-subject-temp-name*
                    result-type
                    :multiplicity effective-result-mult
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
               :details (list :pattern pattern
                              :missing-patterns
                              (missing-pattern-strings-for-pattern
                               state result-context pattern result-type))))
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
                      (values full-core match-type))))))))))))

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
             (raw-result-type
               (progn
                 (resolve-ready-constraints state)
                 (infer-core-term
                  (elaboration-state-global-env state)
                  body-context result-projection))))
        (multiple-value-bind (result-type ann-mult)
            (check-threaded-let-type-annotation
             state context body-context node raw-result-type span)
          (let* ((result-mult
                   (if (not (eq ann-mult :default))
                       ann-mult
                       (core-expression-known-multiplicity
                        state body-context result-projection)))
                 (effective-result-mult
                   (if (or (eq result-mult :erased)
                           (sem-universe-p result-type))
                       :erased
                       result-mult))
                 (body-depth (kernel-context-depth body-context))
                 (result-binder
                   (make-core-binder
                    :name *pattern-subject-temp-name*
                    :type (readback-value result-type body-depth)
                    :multiplicity effective-result-mult
                    :visibility :explicit
                    :span span))
                 (result-context
                   (kernel-context-extend
                    body-context
                    *pattern-subject-temp-name*
                    result-type
                    :multiplicity effective-result-mult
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
               :details (list :pattern pattern
                              :missing-patterns
                              (missing-pattern-strings-for-pattern
                               state result-context pattern result-type))))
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
                     rhs-core rhs-type wrapped base-depth span rhs-mult)))))))))))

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
                  (surface-let-type-annotation node)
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
                  (surface-let-type-annotation node)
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
                      (effective-mult
                        (if (or (sem-universe-p domain)
                                (eq (core-binder-multiplicity expected-binder)
                                    :erased))
                            :erased
                            (core-binder-multiplicity expected-binder)))
                      (binder-name (format nil "$branch-arg~D" index)))
                 (push domain param-domains)
                 (push (make-core-binder
                        :name binder-name
                        :type domain-core
                        :multiplicity effective-mult
                        :visibility
                        (core-binder-visibility expected-binder)
                        :span (core-binder-span expected-binder))
                       binders)
                 (setf cur
                       (kernel-context-extend
                        cur binder-name domain
                        :multiplicity effective-mult
                        :visibility
                        (core-binder-visibility expected-binder)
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
                                   (core-binder-multiplicity
                                    expected-binder)))))
        (let* ((coverage-matrix
                 (branch-pattern-matrix-rows branches param-count))
               (body-core
                 (let ((*expected-multiplicity*
                         (core-pi-group-result-multiplicity
                          (sem-pi-group-term expected-type))))
                   (compile-branch-decision-tree
                    state cur param-items result-type branches span)))
               (lambda-core
                 (make-core-lam-group
                  :binders binders
                  :body body-core
                  :span span)))
          (unless (branch-patterns-covered-p
                   state param-domains prior-values coverage-matrix
                   (kernel-context-depth cur))
            (setf (elaboration-state-definition-coverage-complete-p state) nil)
            (elaborate-fail
             :non-exhaustive-pattern
             "pattern match is not exhaustive"
             nil
             :span span
             :details (list :missing-patterns
                            (missing-branch-pattern-strings
                             state param-domains prior-values
                             coverage-matrix
                             (kernel-context-depth cur)))))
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
      (multiple-value-bind (result-core result-semantic result-multiplicity
                            result-erased)
          (elaborate-surface-type-annotation state cur result-annotation)
        (declare (ignore result-semantic result-erased))
        (let* ((pi-term
                 (make-core-pi-group
                  :binders (nreverse binders)
                  :result (annotation-multiplicity-core
                           result-core result-multiplicity)
                  :result-multiplicity result-multiplicity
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
  (core-visit-term
   term
   (lambda (node d)
     (when (and (core-var-p node)
                (= (core-var-index node) (+ target d)))
       (return-from core-term-references-free-var-p t)))
   :depth depth))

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
                   :multiplicity (if (mc-erased-type-p type-semantic)
                                     :erased
                                     :default)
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
         (cell (core-meta-cell core))
         (required-mult
           (mc-combine
            (or *expected-multiplicity* :default)
            (if expected-type
                (handler-case (mc-required-result-multiplicity expected-type)
                  (error () :default))
                :default))))
    (push (make-elab-hole :meta-cell cell
                          :expected-type expected-type
                          :required-multiplicity required-mult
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
        (resolve-ready-constraints state)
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
  (let ((*semantic-occurrence-context* (ensure-kernel-context context))
        (*expected-multiplicity* :default))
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

