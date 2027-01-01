(in-package #:castam)

(defun check-core-definition (global-env definition)
  (let* ((id (core-definition-id definition))
         (kind (core-definition-kind definition))
         (span (core-definition-span definition)))
    (unless (and (stringp id) (plusp (length id)))
      (kernel-error :invalid-definition
                    "definition id must be a non-empty string"
                    :span span
                    :id id))
    (unless (member kind '(:alias :function :recursive-function
                           :inductive :nominal :oracle))
      (kernel-error :unsupported-definition-kind
                    (format nil "unsupported definition kind ~S" kind)
                    :span span
                    :id id))
    (let ((signature (core-definition-signature definition)))
      (unless signature
        (kernel-error :invalid-signature
                      "definition has no signature"
                      :span span
                      :id id))
      (when (or (core-term-has-meta-p signature)
                (let ((body (core-definition-body definition)))
                  (and body (core-term-has-meta-p body))))
        (kernel-error :unsolved-metavariable
                      "definition contains an unsolved metavariable"
                      :span span
                      :id id))
      (let* ((recursive-p
               (member kind '(:recursive-function :inductive :nominal)))
             (placeholder
               (when (and recursive-p
                          (null (lookup-core-definition global-env id)))
                 (make-core-definition
                  :id id
                  :kind kind
                  :signature signature
                  :body nil
                  :total-p nil
                  :pure-p t
                  :span span)))
             (check-env
               (if placeholder
                   (acons id placeholder global-env)
                   global-env)))
        (let ((context (make-kernel-context
                        :allowed-definition-id id
                        :type-position-global-env check-env)))
          (let ((signature-type
                  (infer-core-term check-env context signature)))
            (kernel-require-universe signature-type signature context))
          (when (eq kind :oracle)
            (when (core-definition-body definition)
              (kernel-error :invalid-oracle-definition
                            "oracle definition must not have a body"
                            :span span
                            :id id))
            (return-from check-core-definition definition))
          (let ((body (core-definition-body definition)))
            (unless body
              (kernel-error :missing-body
                            "definition has no body"
                            :span span
                            :id id))
            (let ((declared-type (eval-core signature nil check-env)))
              (check-core-term check-env context body declared-type)
              (labels ((choice-expression-p (term)
                         (cond
                           ((core-choice-p term) t)
                           ((core-lam-group-p term)
                            (choice-expression-p
                             (core-lam-group-body term)))
                           (t nil)))
                       (newtype-expression-p (term)
                         (cond
                           ((core-newtype-p term) t)
                           ((core-lam-group-p term)
                            (newtype-expression-p
                             (core-lam-group-body term)))
                           (t nil))))
                (when (member kind '(:inductive :nominal))
                  (unless (or (choice-expression-p body)
                              (newtype-expression-p body))
                    (kernel-error :invalid-choice-definition
                                  "inductive or nominal definition must contain a choice or newtype"
                                  :span span
                                  :id id))
                  (when (and (or (choice-expression-p body)
                                 (newtype-expression-p body))
                             (not (core-strictly-positive-p
                                   body id check-env
                                   (core-leading-lambda-parameter-count body) 0)))
                    (kernel-error :non-positive-recursive-type
                                  (format nil
                                          "recursive type ~S contains a non-positive occurrence"
                                          id)
                                  :span span
                                  :id id)))))))
            (check-core-definition-multiplicity check-env definition)))
    definition))

(defun core-definition-type-level-p (definition)
  (core-type-level-result-p (core-definition-signature definition)))

(defun core-type-definition-nominal-choice-p (definition)
  (and (member (core-definition-kind definition) '(:inductive :nominal))
       (core-definition-body definition)
       (core-choice-p (core-leading-lambda-body (core-definition-body definition)))))

(defun core-definition-referenced-group-ids (definition group-ids)
  (let ((body (core-definition-body definition))
        (sig (core-definition-signature definition)))
    (remove-if-not
     (lambda (target-id)
       (or (and body (core-term-contains-global-p body target-id))
           (and sig (core-term-contains-global-p sig target-id))))
     group-ids)))

(defun core-type-dependency-sccs (type-definitions)
  "Return strongly connected components of TYPE-DEFINITIONS in topological dependency order (dependencies first)."
  (let* ((ids (mapcar #'core-definition-id type-definitions))
         (by-id (make-hash-table :test #'equal))
         (deps (make-hash-table :test #'equal))
         (index-counter 0)
         (indices (make-hash-table :test #'equal))
         (lowlink (make-hash-table :test #'equal))
         (on-stack (make-hash-table :test #'equal))
         (stack nil)
         (sccs nil))
    (dolist (def type-definitions)
      (let ((id (core-definition-id def)))
        (setf (gethash id by-id) def
              (gethash id deps) (core-definition-referenced-group-ids def ids))))
    (labels ((strongconnect (v)
               (setf (gethash v indices) index-counter
                     (gethash v lowlink) index-counter)
               (incf index-counter)
               (push v stack)
               (setf (gethash v on-stack) t)
               (dolist (w (gethash v deps))
                 (cond
                   ((null (gethash w indices))
                    (strongconnect w)
                    (setf (gethash v lowlink)
                          (min (gethash v lowlink) (gethash w lowlink))))
                   ((gethash w on-stack)
                    (setf (gethash v lowlink)
                          (min (gethash v lowlink) (gethash w indices))))))
               (when (= (gethash v lowlink) (gethash v indices))
                 (let ((component nil))
                   (loop
                     (let ((w (pop stack)))
                       (remhash w on-stack)
                       (push (gethash w by-id) component)
                       (when (string= w v)
                         (return))))
                   (push (nreverse component) sccs)))))
      (dolist (id ids)
        (unless (gethash id indices)
          (strongconnect id))))
    ;; Tarjan emits sink SCCs (dependencies) first into SCCS via push, so nreverse gives dependencies first!
    (nreverse sccs)))

(defun core-type-subgraph-has-cycle-p (definitions)
  "Return T when DEFINITIONS form a cycle in their direct global reference graph."
  (let* ((ids (mapcar #'core-definition-id definitions))
         (deps (make-hash-table :test #'equal))
         (state (make-hash-table :test #'equal)))
    (dolist (def definitions)
      (setf (gethash (core-definition-id def) deps)
            (core-definition-referenced-group-ids def ids)))
    (labels ((visit (id)
               (case (gethash id state)
                 (:visiting t)
                 (:done nil)
                 (otherwise
                  (setf (gethash id state) :visiting)
                  (dolist (dep (gethash id deps))
                    (when (visit dep)
                      (return-from visit t)))
                  (setf (gethash id state) :done)
                  nil))))
      (some #'visit ids))))

(defun core-mutual-build-check-env (base-env entries)
  (let ((env base-env))
    (dolist (entry entries env)
      (setf env (acons (core-definition-id entry) entry env)))))

(defun check-core-mutual-definitions (global-env definitions)
  (when (null definitions)
    (return-from check-core-mutual-definitions nil))
  (let ((seen-ids nil)
        (all-ids nil))
    (dolist (definition definitions)
      (let ((id (core-definition-id definition))
            (kind (core-definition-kind definition))
            (span (core-definition-span definition))
            (signature (core-definition-signature definition))
            (body (core-definition-body definition)))
        (unless (and (stringp id) (plusp (length id)))
          (kernel-error :invalid-definition
                        "definition id must be a non-empty string"
                        :span span :id id))
        (when (or (member id seen-ids :test #'string=)
                  (lookup-core-definition global-env id))
          (kernel-error :duplicate-definition
                        (format nil "duplicate definition ~S" id)
                        :span span :id id))
        (unless (member kind '(:alias :function :recursive-function
                               :inductive :nominal :oracle))
          (kernel-error :unsupported-definition-kind
                        (format nil "unsupported definition kind ~S" kind)
                        :span span :id id))
        (unless signature
          (kernel-error :invalid-signature
                        "definition has no signature"
                        :span span :id id))
        (when (or (core-term-has-meta-p signature)
                  (and body (core-term-has-meta-p body)))
          (kernel-error :unsolved-metavariable
                        "definition contains an unsolved metavariable"
                        :span span :id id))
        (when (and (not (eq kind :oracle)) (null body))
          (kernel-error :missing-body
                        "definition has no body"
                        :span span :id id))
        (push id seen-ids)
        (push id all-ids)))
    (setf all-ids (nreverse all-ids))
    ;; Build placeholder map for the group
    (let* ((type-defs (remove-if-not #'core-definition-type-level-p definitions))
           (other-defs (remove-if #'core-definition-type-level-p definitions))
           (pure-type-ids
             (mapcar #'core-definition-id
                     (remove-if-not #'core-definition-pure-p type-defs)))
           (env-entries
             (mapcar
              (lambda (definition)
                (make-core-definition
                 :id (core-definition-id definition)
                 :kind (core-definition-kind definition)
                 :signature (core-definition-signature definition)
                 :body nil
                 :total-p (core-definition-total-p definition)
                 :pure-p (core-definition-pure-p definition)
                 :span (core-definition-span definition)))
              definitions))
           (check-env (core-mutual-build-check-env global-env env-entries)))
      (flet ((promote-entry (definition)
               (setf env-entries
                     (mapcar (lambda (entry)
                               (if (string= (core-definition-id entry)
                                            (core-definition-id definition))
                                   definition
                                   entry))
                             env-entries))
               (setf check-env
                     (core-mutual-build-check-env global-env env-entries)))
             (choice-expression-p (term)
               (core-choice-p (core-leading-lambda-body term)))
             (newtype-expression-p (term)
               (core-newtype-p (core-leading-lambda-body term))))
        ;; Step 1: check all signatures are valid types
        (let ((sig-context (make-kernel-context
                            :allowed-definition-id pure-type-ids
                            :type-position-global-env check-env)))
          (dolist (definition definitions)
            (let* ((signature (core-definition-signature definition))
                   (sig-type (infer-core-term check-env sig-context signature)))
              (kernel-require-universe sig-type signature sig-context))))
        ;; Step 2 & 3: verify type SCCs in topological order
        (let ((type-sccs (core-type-dependency-sccs type-defs)))
          (dolist (scc type-sccs)
            (let* ((scc-ids (mapcar #'core-definition-id scc))
                   (self-recursive-p
                     (and (= 1 (length scc))
                          (let ((def (first scc)))
                            (core-term-contains-global-p
                             (core-definition-body def)
                             (core-definition-id def)))))
                   (recursive-scc-p (or (> (length scc) 1) self-recursive-p)))
              ;; Guard check: every recursive type SCC must pass through a nominal choice
              (when recursive-scc-p
                (let ((non-guard-defs
                        (remove-if #'core-type-definition-nominal-choice-p scc)))
                  (when (core-type-subgraph-has-cycle-p non-guard-defs)
                    (let ((offender (first non-guard-defs)))
                      (kernel-error
                       :non-positive-recursive-type
                       "mutual type cycle must pass through a recursive choice ('<-') or 'newtype choice'"
                       :span (core-definition-span offender)
                       :id (core-definition-id offender))))))
              ;; Check bodies for all members in this type SCC
              (dolist (definition scc)
                (let* ((id (core-definition-id definition))
                       (kind (core-definition-kind definition))
                       (span (core-definition-span definition))
                       (body (core-definition-body definition))
                       (context (make-kernel-context
                                 :allowed-definition-id pure-type-ids
                                 :type-position-global-env check-env))
                       (declared-type
                         (eval-core (core-definition-signature definition)
                                    nil check-env)))
                  (check-core-term check-env context body declared-type)
                  (when (member kind '(:inductive :nominal))
                    (unless (or (choice-expression-p body)
                                (newtype-expression-p body))
                      (kernel-error :invalid-choice-definition
                                    "inductive or nominal definition must contain a choice or newtype"
                                    :span span :id id)))
                  (promote-entry definition)))
              ;; Strict positivity check for this SCC
              (when recursive-scc-p
                (if (= 1 (length scc))
                    (let* ((def (first scc))
                           (id (core-definition-id def))
                           (body (core-definition-body def)))
                      (unless (core-strictly-positive-p
                               body id check-env
                               (core-leading-lambda-parameter-count body) 0)
                        (kernel-error
                         :non-positive-recursive-type
                         (format nil
                                 "recursive type ~S contains a non-positive occurrence"
                                 id)
                         :span (core-definition-span def)
                         :id id)))
                    (dolist (def scc)
                      (let ((id (core-definition-id def))
                            (body (core-definition-body def)))
                        (unless (core-strictly-positive-in-targets-p
                                 body scc-ids check-env 0)
                          (kernel-error
                           :non-positive-recursive-type
                           (format nil
                                   "mutual recursive type ~S contains a non-positive occurrence"
                                   id)
                           :span (core-definition-span def)
                           :id id))))))))
          ;; Step 4: check non-type definitions (functions, values, impls)
          (dolist (definition other-defs)
            (let* ((kind (core-definition-kind definition))
                   (body (core-definition-body definition))
                   (context (make-kernel-context
                             :allowed-definition-id pure-type-ids
                             :type-position-global-env check-env)))
              (unless (eq kind :oracle)
                (let ((declared-type
                        (eval-core (core-definition-signature definition)
                                   nil check-env)))
                  (check-core-term check-env context body declared-type))))
            (promote-entry definition))
          ;; Step 5: check multiplicities with final check-env
          (dolist (definition definitions)
            (check-core-definition-multiplicity check-env definition))))))
  definitions)

(defun check-core-program (global-env definitions &key (prelude-definitions nil))
  (let ((*mc-pass-caches* (or *mc-pass-caches* (make-mc-pass-caches)))
        (env global-env)
        (checked nil)
        (checked-prelude nil))
    (labels ((register-checked (checked-definition)
               (let ((id (core-definition-id checked-definition)))
                 (handler-case
                     (setf env
                           (register-core-definition env checked-definition))
                   (core-definition-error (condition)
                     (kernel-error :duplicate-definition
                                   (core-definition-error-message condition)
                                   :span (core-definition-span checked-definition)
                                   :id id)))
                 checked-definition))
             (check-list (defs target-acc)
               (let ((cursor defs))
                 (loop while cursor
                       do (let* ((head (first cursor))
                                 (group-id (core-definition-mutual-group-id head)))
                            (if group-id
                                (let ((group nil))
                                  (loop while (and cursor
                                                   (equal group-id
                                                          (core-definition-mutual-group-id
                                                           (first cursor))))
                                        do (push (pop cursor) group))
                                  (let ((checked-group
                                          (check-core-mutual-definitions
                                           env (nreverse group))))
                                    (dolist (def checked-group)
                                      (push (register-checked def) target-acc))))
                                (let ((id (core-definition-id head)))
                                  (pop cursor)
                                  (when (lookup-core-definition env id)
                                    (kernel-error
                                     :duplicate-definition
                                     (format nil "duplicate definition ~S" id)
                                     :span (core-definition-span head)
                                     :id id))
                                  (push (register-checked
                                         (check-core-definition env head))
                                        target-acc))))))
               target-acc))
      (setf checked-prelude (check-list prelude-definitions checked-prelude)
            checked (check-list definitions checked)))
    (let ((checked-user (nreverse checked))
          (checked-prelude (nreverse checked-prelude)))
      (make-checked-program
       :definitions checked-user
       :global-env env
       :runtime-definitions (append checked-prelude checked-user)))))
