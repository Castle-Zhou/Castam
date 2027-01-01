(in-package #:castam)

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
    (multiple-value-bind (lexical ambiguous-ids)
        (lookup-lexical-constructor state name)
      (when ambiguous-ids
        (fail-ambiguous-constructor name ambiguous-ids node span))
      (when lexical
        (return-from elaborate-variable-infer
          (elaborate-lexical-constructor-term
           state context lexical nil span node))))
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
                                           :suggestions suggestions)))))))))))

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
                 (if (mc-erased-type-p value-type)
                     :erased
                     (core-expression-known-multiplicity state cur core-value)))
               (binder (make-core-binder
                        :name name
                        :type type-term
                        :multiplicity value-multiplicity
                        :visibility :explicit
                        :span (surface-span binding))))
          (push (list binding binder core-value) specs)
          (setf cur
                (kernel-context-extend
                 cur name value-type
                 :multiplicity value-multiplicity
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
                    (field-mult
                      (if (or (eq (core-field-multiplicity field) :erased)
                              (sem-universe-p domain))
                          :erased
                          (core-field-multiplicity field)))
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
                               :multiplicity (core-field-multiplicity field)
                               :definition-span (core-field-span field)
                               :context cur))
                            (let ((*expected-multiplicity* field-mult))
                              (elaborate-check
                               state cur
                               (surface-binding-value binding)
                               domain)))))
                    (binder (make-core-binder
                             :name binder-name
                             :type type-term
                             :multiplicity field-mult
                             :visibility :explicit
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
                      :multiplicity field-mult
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
             (if (mc-erased-type-p forced-base-type)
                 :erased
                 (core-expression-known-multiplicity state context base-core)))
           (base-binder
             (make-core-binder
              :name base-name
              :type base-type-term
              :multiplicity base-mult
              :visibility :explicit
              :span base-span))
           (base-context
             (kernel-context-extend
              context base-name forced-base-type
              :multiplicity base-mult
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

(defun surface-call-head-span (surface)
  (cond
    ((surface-variable-p surface) (surface-span surface))
    ((surface-projection-p surface) (surface-projection-key-span surface))
    ((surface-implicit-application-p surface)
     (surface-call-head-span
      (surface-implicit-application-function surface)))
    (t nil)))

(defun update-instantiated-head-occurrence
    (state occurrences-before function-surface original-type inst-type)
  (when (and inst-type (not (eq inst-type original-type)))
    (let ((head-span (surface-call-head-span function-surface)))
      (when head-span
        (loop for cursor on (elaboration-state-semantic-occurrences state)
              until (eq cursor occurrences-before)
              do (let ((occ (car cursor)))
                   (when (and (semantic-occurrence-span occ)
                              (span-equal-p (semantic-occurrence-span occ)
                                            head-span))
                     (unless (getf (semantic-occurrence-details occ)
                                   :original-type)
                       (setf (semantic-occurrence-details occ)
                             (append (list :original-type
                                           (semantic-occurrence-type occ))
                                     (semantic-occurrence-details occ))))
                     (setf (semantic-occurrence-type occ) inst-type)
                     (return))))))))

(defun elaborate-implicit-application-infer (state context node)
  (let* ((global-env (elaboration-state-global-env state))
         (surface-arguments
           (surface-implicit-application-arguments node))
         (argument-count (length surface-arguments))
         (function-surface (surface-implicit-application-function node))
         (occurrences-before
           (elaboration-state-semantic-occurrences state)))
    (multiple-value-bind (core-function function-type)
        (elaborate-infer state context function-surface)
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
        (update-instantiated-head-occurrence
         state occurrences-before function-surface function-type cur-type)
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
            (make-core-rewrite
             :motive motive
             :proof proof-core
             :value value-core
             :span span)))))))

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
            :multiplicity :erased
            :visibility :explicit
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
                                        :multiplicity (if (sem-universe-p domain)
                                                          :erased
                                                          :default)
                                        :visibility :explicit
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
                             :multiplicity :erased
                             :visibility :explicit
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
                                        :multiplicity (if (sem-universe-p expected-domain)
                                                          :erased
                                                          :default)
                                        :visibility :explicit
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
                                        :multiplicity (if (sem-universe-p expected-domain)
                                                          :erased
                                                          :default)
                                        :visibility :explicit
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
                                      :multiplicity (if (sem-universe-p domain)
                                                        :erased
                                                        :default)
                                      :visibility :explicit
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
    (state context subject-core subject-type branches span expected-type
     &key (check-exhaustiveness t))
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
      (let ((core
              (compile-branch-decision-tree
               state context
               (list (list nil subject-core subject-type subject-value
                           (core-expression-known-multiplicity
                            state context subject-core)))
               expected-type branches span)))
        (unless (branch-patterns-covered-p
                 state (list subject-type) (list subject-value)
                 rows depth)
          (setf (elaboration-state-definition-coverage-complete-p state) nil)
          (when check-exhaustiveness
            (elaborate-fail
             :non-exhaustive-pattern
             "pattern match is not exhaustive"
             nil
             :span span
             :details (list :missing-patterns
                            (missing-branch-pattern-strings
                             state (list subject-type) (list subject-value)
                             rows depth)))))
        core))))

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
                       (effective-mult (if (or (eq rhs-mult :erased)
                                               (sem-universe-p rhs-type))
                                           :erased
                                           rhs-mult)))
                  (setf match-context
                        (kernel-context-extend
                         match-context
                         *pattern-subject-temp-name*
                         rhs-type
                         :multiplicity effective-mult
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
        (when (and (null branches)
                   (not (branch-patterns-covered-p
                         state subject-types subject-values rows final-depth)))
          (setf (elaboration-state-definition-coverage-complete-p state) nil)
          (elaborate-fail
           :non-exhaustive-pattern
           "pattern match is not exhaustive"
           node
           :span span
           :details (list :missing-patterns
                          (missing-branch-pattern-strings
                           state subject-types subject-values
                           rows final-depth))))
        (let* ((*branch-compile-threaded-branches*
                 (if threaded-body-p
                     (append branches *branch-compile-threaded-branches*)
                     *branch-compile-threaded-branches*))
               (core
                 (compile-branch-decision-tree
                  state match-context param-items
                  expected-type branches span)))
          (unless (branch-patterns-covered-p
                   state subject-types subject-values rows final-depth)
            (setf (elaboration-state-definition-coverage-complete-p state) nil)
            (elaborate-fail
             :non-exhaustive-pattern
             "pattern match is not exhaustive"
             node
             :span span
             :details (list :missing-patterns
                            (missing-branch-pattern-strings
                             state subject-types subject-values
                             rows final-depth))))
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
        (unless (surface-name-bound-in-value-position-p
                 state context name)
          (when (lookup-unique-constructor state name)
            (multiple-value-bind (core type)
                (elaborate-unique-constructor-term
                 state context name arguments (surface-span node) node
                 (surface-span function-surface))
              (return-from elaborate-application-infer
                (values core type))))
          (multiple-value-bind (lexical ambiguous-ids)
              (lookup-lexical-constructor state name)
            (when ambiguous-ids
              (fail-ambiguous-constructor
               name ambiguous-ids node (surface-span function-surface)))
            (when lexical
              (multiple-value-bind (core type)
                  (elaborate-lexical-constructor-term
                   state context lexical arguments (surface-span node) node
                   (surface-span function-surface))
                (return-from elaborate-application-infer
                  (values core type))))))))
    (let ((occurrences-before
            (elaboration-state-semantic-occurrences state)))
      (multiple-value-bind (core-function function-type)
          (elaborate-infer state context function-surface)
        (multiple-value-bind (inst-core inst-type dictionary-metas)
            (instantiate-implicit-pi-groups
             state context core-function function-type (surface-span node))
          (update-instantiated-head-occurrence
           state occurrences-before function-surface function-type inst-type)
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
                           collect (make-sem-meta
                                    :cell (make-meta-cell
                                           :id (allocate-meta-cell-id)
                                           :depth depth
                                           :status :unsolved
                                           :reason :ephemeral-placeholder)
                                    :span (surface-span node))))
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
                        (instantiate-pi-domain placeholder-result nil)))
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
                       t)))))))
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
              (loop for argument in arguments
                    for binder in binders
                    do (let* ((domain
                                (instantiate-pi-domain function-type prior-values))
                              (core-argument
                                (let ((*expected-multiplicity*
                                        (core-binder-multiplicity binder)))
                                  (elaborate-check state context argument domain))))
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
                    (cdr (assoc key *builtin-type-names* :test #'string=)))))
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
        (let* ((field (nth index fields))
               (field-type
                 (instantiate-record-field-type-lazy
                  object-type
                  index
                  (lambda ()
                    (safe-elaborate-evaluate-core
                     state core-object context global-env)))))
          (when key-span
            (record-semantic-occurrence
             state :name key
             :span key-span
             :target-kind :field :target-id key
             :type field-type
             :multiplicity (core-field-multiplicity field)
             :definition-span (core-field-span field)
             :context context))
          (values
           (make-core-projection
            :object core-object
            :key key
            :span (surface-span node))
           field-type)))))))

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
          (fallback-evidence *verification-evidence*))
      (handler-case
          (return-from elaborate-pipe-application (fallback))
        ((or castam-elaboration-error core-type-error core-eval-error)
         (fallback-error)
          (setf *verification-evidence* fallback-evidence)
          (restore-elaboration-state state fallback-snapshot)
          ;; Only enter the pipe-hint path when right itself fails without left's type;
          ;; if right already elaborated, preserve fallback's error from checking left.
          (let ((right-snapshot (capture-elaboration-state state))
                (*verification-evidence* *verification-evidence*))
            (multiple-value-bind (ignored right-ok)
                (call-with-elaboration-state-snapshot
                 state
                 (lambda () (elaborate-infer state context right)))
              (declare (ignore ignored))
              (restore-elaboration-state state right-snapshot)
              (when right-ok
                (error fallback-error))))
          (let ((hint-snapshot (capture-elaboration-state state))
                (hint-evidence *verification-evidence*))
            (handler-case
                (try-pipe-hint)
              ((or castam-elaboration-error core-type-error core-eval-error)
               (hint-error)
                (declare (ignore hint-error))
                (setf *verification-evidence* hint-evidence)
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
               :multiplicity (pattern-binding-effective-multiplicity binding)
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
          (pattern-contains-refutable-p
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
                        (effective-mult (if erased :erased multiplicity))
                        (plan
                          (elaborate-pattern
                           state cur pattern type-semantic
                           effective-mult))
                        (complex-p (lambda-pattern-complex-p pattern))
                        (binder-name
                          (lambda-parameter-binder-name pattern index)))
                   (record-lambda-parameter-occurrences
                    state cur parameter pattern plan type-semantic effective-mult)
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
                          :multiplicity effective-mult
                          :visibility :explicit
                          :span (surface-pattern-parameter-span parameter))
                         binders)
                   (setf cur
                         (kernel-context-extend
                          cur binder-name type-semantic
                          :multiplicity effective-mult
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
                (declare (ignore result-erased))
                (let* ((raw-body
                         (elaborate-check
                          state body-context body-surface result-semantic))
                       (wrapped-body
                         (wrap-lambda-leading-lets
                          raw-body leading-specs outer-depth param-count)))
                  (values wrapped-body
                          (annotation-multiplicity-core
                           result-type-core result-multiplicity)
                          result-multiplicity)))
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
                                        (core-binder-multiplicity
                                         expected-binder)))
                       (elaborate-fail
                        :binder-mismatch
                        "lambda parameter multiplicity does not match PiGroup binder"
                        parameter
                        :expected
                        (core-binder-multiplicity expected-binder)
                        :actual multiplicity))
                     (setf annotation-core type-core
                           annotation-erased erased)))
                 (let* ((pattern
                          (surface-pattern-parameter-pattern parameter))
                        (effective-mult
                          (if (or annotation-erased
                                  (sem-universe-p domain)
                                  (eq (core-binder-multiplicity expected-binder)
                                      :erased))
                              :erased
                              (core-binder-multiplicity expected-binder)))
                        (plan
                          (elaborate-pattern
                           state cur pattern domain
                           effective-mult))
                        (complex-p (lambda-pattern-complex-p pattern))
                        (binder-name
                          (lambda-parameter-binder-name pattern index)))
                   (record-lambda-parameter-occurrences
                    state cur parameter pattern plan domain
                    effective-mult)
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
                          :multiplicity effective-mult
                          :visibility
                          (core-binder-visibility expected-binder)
                          :span (surface-pattern-parameter-span parameter))
                         binders)
                   (setf cur
                         (kernel-context-extend
                          cur binder-name domain
                          :multiplicity effective-mult
                          :visibility
                          (core-binder-visibility expected-binder)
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
                 (let ((*expected-multiplicity*
                         (core-pi-group-result-multiplicity
                          (sem-pi-group-term expected-type))))
                   (elaborate-check
                    state body-context (surface-lambda-body node) result-type))))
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

