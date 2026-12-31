(in-package #:castam)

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
                      (register-placeholder (desc sig-core &key (mult :default) declared-type)
                        (setf (getf desc :signature-core) sig-core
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
                                         (declare (ignore erased))
                                         (let* ((adjusted (annotation-multiplicity-core core mult))
                                                (sem (if (eq adjusted core)
                                                         semantic
                                                         (eval-core adjusted nil
                                                                    (elaboration-state-global-env state)))))
                                           (register-placeholder
                                            desc adjusted
                                            :mult mult
                                            :declared-type sem))))
                                     (setf progress t)))
                                  ((member name type-referenced-names :test #'string=)
                                   (unless (mentions-unregistered-p val name)
                                     (with-elaboration-state-slots state
                                         ((elaboration-state-current-definition-id id)
                                          (elaboration-state-definition-coverage-complete-p t))
                                       (multiple-value-bind (body-core inferred-type)
                                           (elaborate-infer state (empty-kernel-context) val)
                                         (let* ((sig-core (readback-value inferred-type 0))
                                                (def (make-core-definition
                                                      :id id
                                                      :kind (getf desc :kind)
                                                      :signature sig-core
                                                      :body body-core
                                                      :total-p t
                                                      :pure-p t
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
                            (declare (ignore erased))
                            (let* ((adjusted (annotation-multiplicity-core core mult))
                                   (sem (if (eq adjusted core)
                                            semantic
                                            (eval-core adjusted nil
                                                       (elaboration-state-global-env state)))))
                              (register-placeholder
                               desc adjusted
                               :mult mult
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
                           (set-env-entry def)
                           (register-definition-lexical-constructors
                            state def :source-kind :local)))))))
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
                                    (let* ((sig-core (readback-value inferred-type 0))
                                           (def (make-core-definition
                                                 :id id
                                                 :kind (getf desc :kind)
                                                 :signature sig-core
                                                 :body body-core
                                                 :total-p t
                                                 :pure-p t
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
                                (let ((*expected-multiplicity*
                                        (or (getf desc :signature-multiplicity) :default)))
                                  (elaborate-check state (empty-kernel-context) val semantic-type)))
                              (def (make-core-definition
                                    :id id
                                    :kind kind
                                    :signature sig-core
                                    :body body-core
                                    :total-p (not (eq kind :recursive-function))
                                    :pure-p t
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

