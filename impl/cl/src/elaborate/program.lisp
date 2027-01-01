(in-package #:castam)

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
                                     :multiplicity multiplicity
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
                  signature-multiplicity
                  (getf (cdr pending-entry) :multiplicity :default)
                  pending (remove name pending
                                  :key #'car :test #'string=)))
           (annotation
            (with-elaboration-state-slots state ((elaboration-state-current-definition-id id))
              (multiple-value-bind (core semantic multiplicity erased-p)
                  (elaborate-surface-type-annotation
                   state (empty-kernel-context) annotation)
                (declare (ignore erased-p))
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
                    (register-definition-lexical-constructors
                     state checked-definition :source-kind :local)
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
                       (let ((*expected-multiplicity* signature-multiplicity))
                         (elaborate-check state
                                          (empty-kernel-context)
                                          value semantic-type))))
                (setf (elaboration-state-global-env state) old-env
                      (elaboration-state-names state) old-names)
                (let ((definition
                        (make-core-definition
                         :id id :kind :recursive-function
                         :signature signature-core
                         :body body-core
                         :total-p nil :pure-p t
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
                           (let ((*expected-multiplicity* signature-multiplicity))
                             (elaborate-check
                              state (empty-kernel-context)
                              value semantic-type)))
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
                (register-definition-lexical-constructors
                 state checked-definition :source-kind :local)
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
                    :value-multiplicity multiplicity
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

(defun register-signed-hole-binding-placeholder
    (state binding-item signature-core multiplicity)
  "Register a non-unfolding placeholder for a signed binding whose body contains only typed holes."
  (let* ((name (surface-binding-name binding-item))
         (module-name (elaboration-state-module-name state))
         (id (format nil "~A:~A" module-name name))
         (value (surface-binding-value binding-item))
         (kind (cond
                 ((or (surface-lambda-p value)
                      (surface-branches-p value)
                      (core-pi-group-p signature-core))
                  :function)
                 (t :alias)))
         (placeholder
           (make-core-definition
            :id id
            :kind kind
            :signature signature-core
            :body nil
            :total-p nil
            :pure-p t
            :value-multiplicity (or multiplicity :default)
            :span (surface-span binding-item))))
    (unless (lookup-core-definition (elaboration-state-global-env state) id)
      (setf (elaboration-state-global-env state)
            (register-core-definition
             (elaboration-state-global-env state) placeholder)))
    (unless (lookup-surface-global (elaboration-state-names state) name)
      (setf (elaboration-state-names state)
            (cons (cons name id) (elaboration-state-names state))))
    (record-top-level-semantic-definition state binding-item placeholder)
    name))

(defun elaborate-signed-hole-annotation (state id annotation)
  (let ((snapshot (capture-elaboration-state state)))
    (handler-case
        (with-elaboration-state-slots state
            ((elaboration-state-current-definition-id id))
          (multiple-value-bind (core semantic mult erased)
              (elaborate-surface-type-annotation
               state (empty-kernel-context) annotation)
            (declare (ignore semantic erased))
            (let* ((adjusted (annotation-multiplicity-core core mult)))
              (solve-pending-constraints state)
              (values (zonk-core-term adjusted state 0) mult t))))
      (error ()
        (restore-elaboration-state state snapshot)
        (values nil nil nil)))))

(defun register-signed-hole-placeholders (state item saved-pending)
  "Register signed top-level definitions whose bodies failed only with :typed-hole diagnostics,
returning the list of unpoisoned definition names."
  (let ((registered nil))
    (cond
      ((surface-binding-p item)
       (let* ((name (surface-binding-name item))
              (pending-entry (assoc name saved-pending :test #'string=))
              (annotation (surface-binding-annotation item)))
         (cond
           (pending-entry
            (push (register-signed-hole-binding-placeholder
                   state item
                   (getf (cdr pending-entry) :signature)
                   (getf (cdr pending-entry) :multiplicity :default))
                  registered))
           (annotation
            (let ((id (format nil "~A:~A"
                              (elaboration-state-module-name state)
                              name)))
              (multiple-value-bind (sig-core mult ok)
                  (elaborate-signed-hole-annotation state id annotation)
                (when ok
                  (push (register-signed-hole-binding-placeholder
                         state item sig-core mult)
                        registered))))))))
      ((surface-mutual-p item)
       (let ((sigs (make-hash-table :test #'equal)))
         (dolist (child (surface-mutual-items item))
           (when (surface-signature-p child)
             (setf (gethash (surface-signature-name child) sigs)
                   (surface-signature-annotation child))))
         (dolist (child (surface-mutual-items item))
           (when (surface-binding-p child)
             (let* ((name (surface-binding-name child))
                    (pending-entry (assoc name saved-pending :test #'string=))
                    (annotation (or (surface-binding-annotation child)
                                    (gethash name sigs))))
               (cond
                 (pending-entry
                  (push (register-signed-hole-binding-placeholder
                         state child
                         (getf (cdr pending-entry) :signature)
                         (getf (cdr pending-entry) :multiplicity :default))
                        registered))
                 (annotation
                  (let ((id (format nil "~A:~A"
                                    (elaboration-state-module-name state)
                                    name)))
                    (multiple-value-bind (sig-core mult ok)
                        (elaborate-signed-hole-annotation state id annotation)
                      (when ok
                        (push (register-signed-hole-binding-placeholder
                               state child sig-core mult)
                              registered))))))))))))
    registered))

(defun recover-elaboration-item
    (state item pending diagnostics &key (item-elaborator #'elaborate-toplevel-item))
  (let* ((names (surface-top-level-defined-names item))
         (snapshot (capture-elaboration-state state))
         (saved-pending pending)
         (binding-item-p (surface-binding-p item)))
    (labels ((recover (new-diagnostics)
               (let* ((hole-only-p
                        (and new-diagnostics
                             (every (lambda (diag)
                                      (eq (diagnostic-code diag) :typed-hole))
                                    new-diagnostics)))
                      (partial-occurrences
                        (elaboration-state-semantic-occurrences state))
                      (partial-definitions
                        (when hole-only-p
                          (elaboration-state-semantic-definitions state))))
                 (restore-elaboration-state state snapshot)
                 (setf (elaboration-state-semantic-occurrences state)
                       partial-occurrences)
                 (when partial-definitions
                   (setf (elaboration-state-semantic-definitions state)
                         partial-definitions))
                 (let ((unpoisoned
                         (when hole-only-p
                           (register-signed-hole-placeholders
                            state item saved-pending))))
                   (mark-names-poisoned
                    state
                    (remove-if (lambda (name)
                                 (member name unpoisoned :test #'string=))
                               names))))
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

(defstruct primitive-snapshot
  source
  state
  definitions
  module-interface
  semantic-info)

(defstruct prelude-snapshot
  source
  state
  definitions
  semantic-info
  erased-definitions)

(defvar *primitive-snapshot-cache* nil)
(defvar *prelude-snapshot-cache* nil)
(defvar *prelude-parse-count* 0)

(defparameter *primitive-prelude-type-names*
  '("List" "Void" "Maybe" "Result" "Pair" "Dec"
    "IOError" "ReadLine" "Reader" "Writer"
    "OpenReaderResult" "OpenWriterResult"
    "OSState" "OSWorld"
    "Vect" "Fin" "Array"
    "Actor" "Join" "Sender" "Receiver"
    "spawn" "actorSend" "actorStop" "actorJoin"
    "channel" "channelSend" "channelRecv"
    "plus" "Less" "Positive"
    "decPositive" "intMeasure" "intMeasureStep"))

(defun elaborate-prelude-program
    (program &key (module-name "std") (recover-p nil) (allow-oracles-p t)
                  initial-state)
  (let* ((base-environment (standard-core-environment))
         (state
           (or initial-state
               (make-elaboration-state
                :module-name module-name
                :global-env base-environment)))
         (pending nil)
         (diagnostics nil)
         (export-node nil))
    (let ((remaining (surface-program-items program)))
      (loop while remaining
            do (let ((item (pop remaining)))
                 (cond
                   ((surface-export-p item)
                    (setf export-node item))
                   ((surface-import-p item)
                    (elaborate-import-item state item))
                   ((surface-oracle-p item)
                    (unless allow-oracles-p
                      (elaborate-fail
                       :invalid-declaration
                       "oracle declarations are only allowed in std:primitive"
                       item))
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
    (when export-node
      (let ((exported-names
              (surface-export-name-id-alist
               state (surface-export-value export-node))))
        (setf (elaboration-state-names state) exported-names)))
    (values state pending diagnostics)))

(defun build-primitive-module-interface (state)
  "Build the internal std:primitive module interface exporting all primitive
definitions and builtin numeric operators."
  (let* ((seen (make-hash-table :test #'equal))
         (keys nil))
    (dolist (entry (elaboration-state-names state))
      (let ((name (car entry)))
        (unless (gethash name seen)
          (setf (gethash name seen) t)
          (push (make-surface-binding
                 :name name
                 :value (make-surface-variable :name name :span nil)
                 :span nil)
                keys))))
    (let ((export-node
            (make-surface-export
             :value (make-surface-combination :keys (nreverse keys) :span nil)
             :span nil)))
      (multiple-value-bind (export-core export-type export-names)
          (elaborate-export-node state "std:primitive" export-node)
        (make-module-interface
         :name "std:primitive"
         :path "std:primitive"
         :export-core export-core
         :export-type export-type
         :exports export-names
         :interfaces nil
         :instances nil
         :unique-constructors nil)))))

(defun build-primitive-snapshot (source)
  (let* ((program (parse-program-raw source))
         (initial-state
           (make-elaboration-state
            :module-name "std"
            :global-env (standard-core-environment)
            :names (copy-list *builtin-oracle-names*))))
    (let ((*diagnostic-source* source)
          (*diagnostic-path* (namestring (primitive-source-pathname))))
      (multiple-value-bind (state pending diagnostics)
          (elaborate-prelude-program program
                                     :module-name "std"
                                     :allow-oracles-p t
                                     :initial-state initial-state)
        (declare (ignore pending diagnostics))
        (let* ((module-interface (build-primitive-module-interface state))
               (semantic-info
                 (make-semantic-info
                  :module-name "std:primitive"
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
          (make-primitive-snapshot
           :source source
           :state snapshot
           :definitions definitions
           :module-interface module-interface
           :semantic-info semantic-info))))))

(defun primitive-snapshot-for-source (source)
  (let ((entry (assoc source *primitive-snapshot-cache* :test #'string=)))
    (if entry
        (cdr entry)
        (let ((snapshot (build-primitive-snapshot source)))
          (push (cons source snapshot) *primitive-snapshot-cache*)
          snapshot))))

(defun build-prelude-snapshot (source)
  (let* ((prim (primitive-snapshot-for-source *primitive-source*))
         (program (parse-program-raw source))
         (initial-state
           (make-elaboration-state
            :module-name "std"
            :global-env (standard-core-environment))))
    (restore-elaboration-state initial-state (primitive-snapshot-state prim))
    (setf (elaboration-state-definitions initial-state) nil
          (elaboration-state-module-imports initial-state)
          (list (cons "std:primitive" (primitive-snapshot-module-interface prim)))
          (elaboration-state-module-spec-map initial-state)
          (list (cons "std:primitive" "std:primitive"))
          (elaboration-state-names initial-state)
          (loop for name in *primitive-prelude-type-names*
                for id = (lookup-surface-global
                          (elaboration-state-names initial-state) name)
                when id collect (cons name id)))
    (let ((*diagnostic-source* source)
          (*diagnostic-path* (namestring (prelude-source-pathname))))
      (multiple-value-bind (state pending diagnostics)
          (elaborate-prelude-program program
                                     :module-name "std"
                                     :allow-oracles-p nil
                                     :initial-state initial-state)
        (declare (ignore pending diagnostics))
        (let* ((exported-prelude-ids
                 (mapcar #'cdr (elaboration-state-names state)))
               (prelude-lexical-constructors
                 (loop for entry in (elaboration-state-lexical-constructors state)
                       when (member (lexical-constructor-entry-choice-id entry)
                                    exported-prelude-ids
                                    :test #'string=)
                         collect (make-lexical-constructor-entry
                                  :name (lexical-constructor-entry-name entry)
                                  :choice-id (lexical-constructor-entry-choice-id entry)
                                  :source-kind :prelude))))
          (setf (elaboration-state-lexical-constructors state)
                prelude-lexical-constructors))
        (let* ((semantic-info
                 (make-semantic-info
                  :module-name "std"
                  :occurrences
                  (reverse (elaboration-state-semantic-occurrences state))
                  :definitions
                  (append
                   (semantic-info-definitions
                    (primitive-snapshot-semantic-info prim))
                   (reverse (elaboration-state-semantic-definitions state)))
                  :module-documentation
                  (surface-program-documentation program)))
               (snapshot (capture-elaboration-state state))
               (definitions
                 (append (primitive-snapshot-definitions prim)
                         (nreverse (elaboration-state-definitions state)))))
          (setf (elaboration-state-snapshot-semantic-occurrences snapshot)
                nil
                (elaboration-state-snapshot-semantic-definitions snapshot)
                nil
                (elaboration-state-snapshot-module-imports snapshot)
                nil
                (elaboration-state-snapshot-module-spec-map snapshot)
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
  (let* ((*mc-pass-caches* (make-mc-pass-caches))
         (prelude (prelude-snapshot-for-source *prelude-source*))
         (state (make-elaboration-state
                 :module-name "std"
                 :global-env (standard-core-environment)))
         (pending nil))
    (restore-elaboration-state state (prelude-snapshot-state prelude))
    (dolist (entry failed-module-imports)
      (mark-names-poisoned state (cdr entry)))
    (let ((prelude-definitions (prelude-snapshot-definitions prelude))
          (effective-imports
            (if (and (equal (module-package-name module-name) "std")
                     (not (assoc "std:primitive" module-imports :test #'string=)))
                (cons (cons "std:primitive"
                            (primitive-snapshot-module-interface
                             (primitive-snapshot-for-source *primitive-source*)))
                      module-imports)
                module-imports))
          (diagnostics nil))
      (setf (elaboration-state-definitions state) nil
            (elaboration-state-module-name state) module-name
            (elaboration-state-module-imports state) effective-imports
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
                              :lexical-constructors
                              (module-interface-lexical-constructors-for
                               state (mapcar #'cdr export-names))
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

