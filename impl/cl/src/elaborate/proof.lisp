(in-package #:castam)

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
          (dolist (binding (pattern-plan-bindings plan))
            (let* ((name (pattern-binding-name binding))
                   (id (format nil "~A:~A"
                               (elaboration-state-module-name state)
                               name))
                   (canonical-id (resolve-canonical-global-id new-global-env id))
                   (target-def (and canonical-id
                                    (lookup-core-definition
                                     new-global-env canonical-id))))
              (when target-def
                (register-definition-lexical-constructors
                 state target-def
                 :source-kind (if (module-prefix-p
                                   canonical-id
                                   (elaboration-state-module-name state))
                                  :local
                                  :import)))))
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
    (pi-groups result-core &key (total-p nil) (result-multiplicity :default) span)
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
                      :result-multiplicity (if last-p result-multiplicity :default)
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
                        (flet ((try-whole-lemma (result-mult)
                                 (restore-elaboration-state state snapshot)
                                 (let* ((expected-core
                                          (build-ensures-pi-signature
                                           pi-groups q-subst-core
                                           :total-p nil
                                           :result-multiplicity result-mult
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
                              (setf solved (try-whole-lemma :default))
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
                    :result-multiplicity :erased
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
                    :value-multiplicity (if pi-groups :default :erased)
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
     (or (surface-mentions-name-p (surface-let-type-annotation node) name)
         (surface-mentions-name-p (surface-let-value node) name)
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
     (or (some (lambda (e) (surface-mentions-name-p e name))
               (surface-sequence-elements node))
         (and (surface-sequence-tail node)
              (surface-mentions-name-p (surface-sequence-tail node) name))))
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
                       :total-p t :result-multiplicity :default :span clause-span))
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
               signature-multiplicity
               (getf (cdr pending-entry) :multiplicity :default)
               pending (remove name pending :key #'car :test #'string=)))
        (annotation
         (with-elaboration-state-slots state ((elaboration-state-current-definition-id id))
           (multiple-value-bind (core semantic multiplicity erased-p)
               (elaborate-surface-type-annotation
                state (empty-kernel-context) annotation)
             (declare (ignore erased-p))
             (let* ((adjusted (annotation-multiplicity-core core multiplicity))
                    (semantic
                      (if (eq adjusted core)
                          semantic
                          (eval-core adjusted nil
                                     (elaboration-state-global-env state)))))
               (setf has-signature t
                     signature-core adjusted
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
                                                       :multiplicity (if (sem-universe-p dom)
                                                                         :erased
                                                                         :default)
                                                       :visibility :explicit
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
                                            :multiplicity :erased
                                            :visibility :explicit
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
                                                       :multiplicity (if (sem-universe-p dom)
                                                                         :erased
                                                                         :default)
                                                       :visibility :explicit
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
                                                         :multiplicity (if (sem-universe-p dom)
                                                                           :erased
                                                                           :default)
                                                         :visibility :explicit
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

