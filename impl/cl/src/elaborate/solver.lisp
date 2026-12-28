(in-package #:castam)

(defun core-term-has-free-var-p (term)
  (core-visit-term
   term
   (lambda (node depth)
     (when (and (core-var-p node)
                (>= (core-var-index node) depth))
       (return-from core-term-has-free-var-p t)))))

(defun try-solve-proof-goal-from-context (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (var-types (kernel-context-variable-types context))
         (unwrapped-target (unwrap-semantic-multiplicity target)))
    (loop for binding in (kernel-context-bindings context)
          for index from 0 below depth
          for btype = (kernel-binding-type binding)
          when btype
            do (let ((unwrapped-btype
                       (unwrap-semantic-multiplicity
                        (force-semantic-value btype))))
                 (when (nth-value 0 (convert-type unwrapped-btype
                                                  unwrapped-target
                                                  :variable-types var-types))
                   (let ((candidate (make-core-var :index index :span span)))
                     (when (handler-case
                               (progn
                                 (check-core-term global-env context
                                                  candidate target)
                                 t)
                             (core-type-error () nil)
                             (core-eval-error () nil))
                       (return-from try-solve-proof-goal-from-context
                         candidate))))))
    nil))

(defun try-solve-proof-goal-refl (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (unwrapped (unwrap-semantic-multiplicity target)))
    (when (sem-equal-type-p unwrapped)
      (let ((eq-type (sem-equal-type-type unwrapped))
            (left (sem-equal-type-left unwrapped))
            (right (sem-equal-type-right unwrapped))
            (var-types (kernel-context-variable-types context)))
        (when (nth-value 0 (convert-value eq-type left right
                                          :variable-types var-types))
          (let ((refl (make-core-refl
                       :type (readback-value eq-type depth)
                       :value (readback-value left depth)
                       :span span)))
            (when (handler-case
                      (progn
                        (check-core-term global-env context refl target)
                        t)
                    (core-type-error () nil)
                    (core-eval-error () nil))
              refl)))))))

(defun try-solve-proof-goal-closed-decide (state target context depth span)
  (let* ((global-env (elaboration-state-global-env state))
         (unwrapped (unwrap-semantic-multiplicity target)))
    (when (sem-equal-type-p unwrapped)
      (let* ((eq-type (sem-equal-type-type unwrapped))
             (left (sem-equal-type-left unwrapped))
             (right (sem-equal-type-right unwrapped))
             (target-core (handler-case (readback-value unwrapped depth)
                            (error () nil))))
        (when (and target-core (not (core-term-has-free-var-p target-core)))
          (handler-case
              (multiple-value-bind (dict-core status)
                  (resolve-constraint-goal
                   state "std:DecEq" (list eq-type) context depth)
                (when (and (null status) dict-core)
                  (let* ((dec-call
                           (make-core-app-group
                            :function (make-core-projection
                                       :object dict-core
                                       :key "decEq"
                                       :span span)
                            :arguments (list (readback-value left depth)
                                             (readback-value right depth))
                            :span span))
                         (dec-val
                           (force-semantic-value
                            (kernel-evaluate-type global-env context dec-call))))
                    (when (and (sem-constructor-p dec-val)
                               (string= (sem-constructor-name dec-val) "Yes")
                               (= 1 (length (sem-constructor-arguments dec-val))))
                      (let ((proof-core
                              (readback-value
                               (first (sem-constructor-arguments dec-val))
                               depth)))
                        (check-core-term global-env context proof-core target)
                        proof-core)))))
            (error () nil)))))))

(defun collect-ensures-candidates-from-core (state term span)
  "collect companion proof applications for pure+total calls appearing at depth 0 of TERM"
  (let ((contracts (elaboration-state-ensures-contracts state))
        (global-env (elaboration-state-global-env state))
        (candidates nil))
    (when (and contracts term)
      (labels ((emit-call (head arg-groups)
                 (let ((canonical-id (core-call-head-canonical-id global-env head))
                       (arities (mapcar #'length arg-groups)))
                   (when canonical-id
                     (dolist (contract contracts)
                       (when (and (string= (ensures-contract-target-id contract)
                                           canonical-id)
                                  (equal (ensures-contract-group-arities contract)
                                         arities))
                         (push (build-core-app-spine
                                (make-core-global
                                 :id (ensures-contract-companion-id contract)
                                 :span span)
                                arg-groups
                                span)
                               candidates))))))
               (walk (node)
                 (cond
                   ((null node) nil)
                   ((core-app-group-p node)
                    (multiple-value-bind (head arg-groups)
                        (core-app-spine-parts node)
                      (emit-call head arg-groups)
                      (unless (core-global-p head)
                        (walk head))
                      (dolist (group arg-groups)
                        (dolist (arg group)
                          (walk arg)))))
                   ((core-global-p node)
                    (emit-call node nil))
                   ((core-constructor-p node)
                    (walk (core-constructor-owner node))
                    (dolist (arg (core-constructor-arguments node))
                      (walk arg)))
                   ((core-record-value-p node)
                    (dolist (entry (core-record-value-entries node))
                      (walk (core-record-entry-value entry))))
                   ((core-projection-p node)
                    (walk (core-projection-object node)))
                   ((core-multiplicity-p node)
                    (walk (core-multiplicity-type node)))
                   ((core-case-p node)
                    (walk (core-case-scrutinee node)))
                   ((core-acc-p node)
                    (walk (core-acc-relation node))
                    (dolist (idx (core-acc-indices node))
                      (walk idx)))
                   (t nil))))
        (walk term)))
    (nreverse candidates)))

(defun try-solve-proof-goal-from-evidence
    (state target context depth span evidence)
  (let* ((global-env (elaboration-state-global-env state))
         (var-types (kernel-context-variable-types context))
         (unwrapped-target (unwrap-semantic-multiplicity target))
         (contracts (elaboration-state-ensures-contracts state)))
    (when (or evidence contracts)
      (let ((candidates nil))
        (dolist (term evidence)
          (let ((zonked (zonk-core-term-maybe term state depth)))
            (unless (core-term-has-unsolved-meta-p zonked)
              (push zonked candidates))))
        (when contracts
          (let ((target-core (handler-case (readback-value unwrapped-target depth)
                               (error () nil))))
            (when target-core
              (dolist (cand (collect-ensures-candidates-from-core
                             state target-core span))
                (push cand candidates))))
          (dolist (binding (kernel-context-bindings context))
            (let ((def-val (kernel-binding-definition binding)))
              (when def-val
                (let ((def-core (handler-case (readback-value def-val depth)
                                  (error () nil))))
                  (when def-core
                    (dolist (cand (collect-ensures-candidates-from-core
                                   state def-core span))
                      (push cand candidates))))))))
        (dolist (candidate (nreverse candidates))
          (unless (core-term-has-unsolved-meta-p candidate)
            (when (handler-case
                      (let* ((cand-type (infer-core-term global-env context candidate))
                             (unwrapped-cand
                               (unwrap-semantic-multiplicity
                                (force-semantic-value cand-type))))
                        (when (nth-value 0 (convert-type unwrapped-cand
                                                         unwrapped-target
                                                         :variable-types var-types))
                          (check-core-term global-env context candidate target)
                          t))
                    (core-type-error () nil)
                    (core-eval-error () nil)
                    (core-syntax-error () nil))
              (return-from try-solve-proof-goal-from-evidence candidate))))
        nil))))

(defun try-solve-proof-goal (state target context depth span &optional evidence)
  (let ((forced (force-semantic-value target)))
    (cond
      ((semantic-has-unsolved-meta-p forced)
       (values nil :defer))
      (t
       (let ((proof-core
               (or (try-solve-proof-goal-from-context
                    state forced context depth span)
                   (try-solve-proof-goal-from-evidence
                    state forced context depth span evidence)
                   (try-solve-proof-goal-refl
                    state forced context depth span)
                   (try-solve-proof-goal-closed-decide
                    state forced context depth span))))
         (if proof-core
             (values proof-core :solved)
             (values nil :unsolved)))))))

(defun report-unsolved-proof-goal (state constraint)
  (let* ((payload (elab-constraint-payload constraint))
         (cell (getf payload :meta-cell))
         (target (force-semantic-value (getf payload :target)))
         (context (getf payload :context))
         (depth (getf payload :depth))
         (span (or (getf payload :span)
                   (elab-constraint-span constraint)))
         (ctor-name (getf payload :constructor-name))
         (ensures-target (getf payload :ensures-target))
         (decreases-target (getf payload :decreases-target))
         (target-str
           (handler-case
               (let ((*repl-binder-scope* (context-binder-names context)))
                 (repl-format-doc-string
                  (repl-core-term-doc (readback-value target depth))))
             (error () "proof obligation"))))
    (elaborate-fail
     :unsolved-proof-goal
     (cond
       (decreases-target
        (format nil
                "could not prove termination relation ~A for recursive call to ~A; supply a proof in scope with `let _ = <proof> in ...`"
                target-str decreases-target))
       (ensures-target
        (format nil
                "could not prove ~A for ensures clause of ~A; supply an explicit proof term with '= <proof>'"
                target-str ensures-target))
       (t
        (format nil
                "could not prove ~A~@[ for constructor ~A~]; supply a proof in scope with `let _ = <proof> in ...`"
                target-str ctor-name)))
     nil
     :span span
     :expected target
     :details (append (list :meta-id (meta-cell-id cell)
                            :proof-goal-p t)
                      (when ctor-name
                        (list :constructor ctor-name))
                      (when ensures-target
                        (list :ensures-target ensures-target))
                      (when decreases-target
                        (list :decreases-target decreases-target))
                      (typed-hole-context-details context target)))))

(defun solve-elab-constraint (state constraint)
  (case (elab-constraint-kind constraint)
    (:proof-goal
     (let* ((payload (elab-constraint-payload constraint))
            (cell (getf payload :meta-cell))
            (target (getf payload :target))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (evidence (getf payload :evidence))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint)))
            (global-env (elaboration-state-global-env state)))
       (cond
         ((meta-cell-solved-p cell) :drop)
         (t
          (multiple-value-bind (proof-core status)
              (try-solve-proof-goal state target context depth span evidence)
            (case status
              (:solved
               (let ((value (eval-core proof-core
                                       (kernel-env-for-context context)
                                       global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span
                                      :value-core proof-core)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "proof goal solution failed type check (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              (:defer :defer)
              (otherwise :defer)))))))
    (:interface
     (let* ((payload (elab-constraint-payload constraint))
            (interface-id (getf payload :interface-id))
            (args (getf payload :arguments))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (cell (getf payload :meta-cell))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint))))
       (cond
         ((meta-cell-solved-p cell) :drop)
         (t
          (multiple-value-bind (dict-core status)
              (resolve-constraint-goal state interface-id args context depth)
            (cond
              ((null status)
               (let* ((global-env (elaboration-state-global-env state))
                      (value (eval-core dict-core
                                        (kernel-env-for-depth depth)
                                        global-env)))
                 (multiple-value-bind (ok reason)
                     (solve-meta-cell state cell value context depth span
                                      :value-core dict-core)
                   (if ok
                       :solved
                       (elaborate-fail
                        :meta-solution-failed
                        (format nil "dictionary solution failed type check (~A)"
                                reason)
                        nil
                        :span span
                        :details (list :reason reason))))))
              ((eq status :defer) :defer)
              (t
               (elaborate-fail
                (constraint-status-code status)
                (format nil "could not resolve constraint ~A"
                        interface-id)
                nil
                :span span
                :details (list :interface interface-id
                               :status status)))))))))
    (:integer-literal
     (let* ((payload (elab-constraint-payload constraint))
            (type-value (getf payload :type-value))
            (literal-value (getf payload :value))
            (cell (getf payload :meta-cell))
            (context (getf payload :context))
            (depth (getf payload :depth))
            (span (or (getf payload :span)
                      (elab-constraint-span constraint)))
            (global-env (elaboration-state-global-env state)))
       (cond
         ((meta-cell-solved-p cell) :drop)
         ((semantic-has-unsolved-meta-p type-value) :defer)
         (t
          (let* ((raw-forced (force-semantic-value type-value))
                 (forced (or (and (sem-neutral-p raw-forced)
                                  (kernel-try-reduce-neutral-application
                                   raw-forced))
                             raw-forced))
                 (core (resolve-integer-literal-core
                        state context literal-value forced depth span nil))
                 (value (eval-core core
                                   (kernel-env-for-depth depth)
                                   global-env)))
            (multiple-value-bind (ok reason)
                (solve-meta-cell state cell value context depth span
                                 :value-core core)
              (if ok
                  :solved
                  (elaborate-fail
                   :meta-solution-failed
                   (format nil "integer literal type check failed (~A)"
                           reason)
                   nil
                   :span span
                   :details (list :reason reason)))))))))
    (otherwise :defer)))

(defun default-pending-constraint (state constraint)
  (when (eq (elab-constraint-kind constraint) :integer-literal)
    (let* ((payload (elab-constraint-payload constraint))
           (type-value (force-semantic-value (getf payload :type-value))))
      (when (and (sem-meta-p type-value)
                 (not (meta-cell-solved-p (sem-meta-cell type-value))))
        (let* ((cell (sem-meta-cell type-value))
               (global-env (elaboration-state-global-env state))
               (int-type (kernel-primitive-type global-env "std:Int")))
          (multiple-value-bind (ok reason)
              (solve-meta-cell
               state cell int-type
               (getf payload :context)
               (meta-cell-depth cell)
               (or (getf payload :span)
                   (elab-constraint-span constraint)))
            (declare (ignore reason))
            ok))))))
