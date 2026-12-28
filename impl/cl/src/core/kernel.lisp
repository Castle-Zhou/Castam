(in-package #:castam)

(define-condition core-type-error (error)
  ((code :initarg :code :reader core-type-error-code)
   (message :initarg :message :reader core-type-error-message)
   (span :initarg :span :initform nil :reader core-type-error-span)
   (expected :initarg :expected :initform nil :reader core-type-error-expected)
   (actual :initarg :actual :initform nil :reader core-type-error-actual)
   (term :initarg :term :initform nil :reader core-type-error-term)
   (reason :initarg :reason :initform nil :reader core-type-error-reason)
   (id :initarg :id :initform nil :reader core-type-error-id))
  (:report (lambda (condition stream)
             (format stream "Core type error (~A): ~A"
                     (core-type-error-code condition)
                     (core-type-error-message condition)))))

(defun kernel-error (code message &key span expected actual term reason id)
  (error 'core-type-error
         :code code
         :message message
         :span span
         :expected expected
         :actual actual
         :term term
         :reason reason
         :id id))

(defstruct kernel-binding
  name
  type
  multiplicity
  visibility
  relevance
  definition
  dictionary-interface-id
  dictionary-arguments
  span)

(defstruct kernel-context
  (bindings nil)
  (depth 0)
  (allowed-definition-id nil)
  (type-position-global-env nil))

(defstruct checked-program
  definitions
  global-env
  runtime-definitions
  (oracles nil)
  (module-sources nil))

(defun empty-kernel-context ()
  (make-kernel-context))

(defun ensure-kernel-context (context)
  (if (kernel-context-p context)
      context
      (make-kernel-context)))

(defun kernel-context-variable-types (context)
  (let* ((context (ensure-kernel-context context))
         (bindings (kernel-context-bindings context))
         (depth (length bindings)))
    (loop for binding in bindings
          for level from (1- depth) downto 0
          when (kernel-binding-type binding)
          collect (cons level (kernel-binding-type binding)))))

(defun kernel-context-extend (context name type
                              &key
                                (multiplicity :default)
                                (visibility :explicit)
                                (relevance :runtime)
                                definition
                                dictionary-interface-id
                                dictionary-arguments
                                span)
  (let ((context (ensure-kernel-context context)))
    (make-kernel-context
     :bindings
     (cons (make-kernel-binding
            :name name
            :type type
            :multiplicity multiplicity
            :visibility visibility
            :relevance relevance
            :definition definition
            :dictionary-interface-id dictionary-interface-id
            :dictionary-arguments dictionary-arguments
            :span span)
           (kernel-context-bindings context))
     :depth (1+ (kernel-context-depth context))
     :allowed-definition-id (kernel-context-allowed-definition-id context)
     :type-position-global-env (kernel-context-type-position-global-env context))))

(defun kernel-env-for-depth (depth)
  (loop for level from (1- depth) downto 0
        collect (make-sem-neutral-var level)))

(defun kernel-env-for-context (context)
  (let* ((context (ensure-kernel-context context))
         (bindings (kernel-context-bindings context))
         (depth (length bindings)))
    (loop for binding in bindings
          for level from (1- depth) downto 0
          collect (or (kernel-binding-definition binding)
                      (make-sem-neutral-var level)))))

(defun kernel-evaluate-type (global-env context term)
  (let ((context (ensure-kernel-context context)))
    (eval-core term
               (kernel-env-for-context context)
               global-env)))

(defun core-term-span (term)
  (typecase term
    (core-var (core-var-span term))
    (core-global (core-global-span term))
    (core-universe (core-universe-span term))
    (core-literal (core-literal-span term))
    (core-pi-group (core-pi-group-span term))
    (core-lam-group (core-lam-group-span term))
    (core-app-group (core-app-group-span term))
    (core-record-type (core-record-type-span term))
    (core-record-value (core-record-value-span term))
    (core-projection (core-projection-span term))
    (core-let (core-let-span term))
    (core-choice (core-choice-span term))
    (core-constructor (core-constructor-span term))
    (core-case (core-case-span term))
    (core-case-alternative (core-case-alternative-span term))
    (core-rec-group (core-rec-group-span term))
    (core-rec-entry (core-rec-entry-span term))
    (core-meta (core-meta-span term))
    (core-newtype (core-newtype-span term))
    (core-coerce (core-coerce-span term))
    (core-multiplicity (core-multiplicity-span term))
    (core-refl (core-refl-span term))
    (core-rewrite (core-rewrite-span term))
    (core-acc (core-acc-span term))
    (core-acc-intro (core-acc-intro-span term))
    (core-wf-rec (core-wf-rec-span term))
    (t nil)))



(defun standard-core-environment ()
  (flet ((global (id)
           (make-core-global :id id))
         (definition (id kind signature body &key (unrestricted-p nil)
                                                   (runtime-representation nil)
                                                   (total-p t)
                                                   (pure-p t))
           (make-core-definition
            :id id
            :kind kind
            :signature signature
            :body body
            :total-p total-p
            :pure-p pure-p
            :unrestricted-p unrestricted-p
            :runtime-representation runtime-representation)))
    (let* ((type-zero (make-core-universe :level (global "std:Z")))
           (nat (global "std:Nat"))
           (bool (global *bool-type-id*))
           (s-type (make-core-pi-group
                    :binders (list (make-core-binder
                                    :name "n" :type nat))
                    :result nat
                    :total-p nil))
           (max-type (make-core-pi-group
                      :binders (list (make-core-binder
                                      :name "a" :type nat)
                                     (make-core-binder
                                      :name "b" :type nat))
                      :result nat
                      :total-p nil))
           (type-universe-binder
             (make-core-binder
              :name "i"
              :type nat
              :multiplicity :default
              :visibility :explicit
              :relevance :erased))
           (type-universe-type
             (make-core-pi-group
              :binders (list type-universe-binder)
              :result
              (make-core-universe
               :level (make-core-app-group
                       :function (global "std:S")
                       :arguments (list (make-core-var :index 0))))
              :total-p t))
           (type-universe-body
             (make-core-lam-group
              :binders (list (copy-core-binder type-universe-binder))
              :body (make-core-universe
                     :level (make-core-var :index 0))))
           (world-type
             (make-core-pi-group
              :binders (list (make-core-binder
                              :name "M"
                              :type type-zero
                              :multiplicity :default
                              :visibility :explicit
                              :relevance :erased))
              :result
              (make-core-pi-group
               :binders (list (make-core-binder
                               :name "s"
                               :type (make-core-var :index 0)
                               :multiplicity :default
                               :visibility :explicit
                               :relevance :erased))
               :result type-zero
               :total-p nil)
              :total-p nil))
           (empty-record (make-core-record-type :fields nil))
           (true-spec (make-core-constructor-spec
                       :name *true-constructor-name*
                       :payload-types nil
                       :unique-id *true-constructor-unique-id*))
           (false-spec (make-core-constructor-spec
                        :name *false-constructor-name*
                        :payload-types nil
                        :unique-id *false-constructor-unique-id*))
           (bool-choice (make-core-choice
                         :constructors (list true-spec false-spec)
                         :nominal-id *bool-type-id*))
           (true-value (make-core-constructor
                        :owner bool
                        :name *true-constructor-name*
                        :unique-id *true-constructor-unique-id*
                        :arguments nil))
           (false-value (make-core-constructor
                         :owner bool
                         :name *false-constructor-name*
                         :unique-id *false-constructor-unique-id*
                         :arguments nil))
           (nat-choice (make-core-choice
                        :constructors
                        (list (make-core-constructor-spec
                               :name "Z"
                               :payload-types nil
                               :unique-id "std:Nat:ctor:Z")
                              (make-core-constructor-spec
                               :name "S"
                               :payload-types (list nat)
                               :unique-id "std:Nat:ctor:S"))
                        :nominal-id "std:Nat"))
           (int (global "std:Int"))
           (string (global "std:String")))
      (let ((base-environment
              (append
               (list
        (cons "std:Nat" (definition "std:Nat" :inductive type-zero nat-choice))
       (cons "std:String" (definition "std:String" :oracle type-zero nil
                                      :unrestricted-p t
                                      :runtime-representation :value))
       (cons "std:Char" (definition "std:Char" :oracle type-zero nil
                                    :unrestricted-p t
                                    :runtime-representation :value))
       (cons *bool-type-id* (definition *bool-type-id* :nominal type-zero bool-choice))
       (cons "std:Unit" (definition "std:Unit" :alias type-zero empty-record
                                    :unrestricted-p t))
       (cons "std:IO" (definition "std:IO" :oracle type-zero nil
                                  :runtime-representation :io-witness))
       (cons "std:World" (definition "std:World" :oracle world-type nil
                                     :runtime-representation :opaque-handle))
       (cons "std:Z" (definition "std:Z" :oracle nat nil))
       (cons "std:S" (definition "std:S" :oracle s-type nil))
       (cons "std:levelMax" (definition "std:levelMax" :oracle max-type nil))
       (cons "std:TypeUniverse"
             (definition "std:TypeUniverse" :function
                         type-universe-type type-universe-body))
       (cons *true-constructor-unique-id*
             (definition *true-constructor-unique-id* :alias bool true-value))
       (cons *false-constructor-unique-id*
             (definition *false-constructor-unique-id* :alias bool false-value)))
       (mapcar (lambda (definition)
                 (cons (core-definition-id definition) definition))
               (builtin-core-definitions)))))
        base-environment))))

(defun kernel-primitive-type (global-env id)
  (eval-core (make-core-global :id id) nil global-env))

(defun kernel-level-max-list (levels)
  (if (null levels)
      (make-sem-level-zero)
      (reduce #'make-sem-level-max (rest levels)
              :initial-value (first levels))))

(defun kernel-context-definition-allowed-p (allowed id)
  (cond
    ((null allowed) nil)
    ((stringp allowed) (string= id allowed))
    ((consp allowed) (not (null (member id allowed :test #'string=))))
    (t nil)))

(defun core-term-visit-globals (term visitor)
  (labels ((visit (node)
             (when node
               (etypecase node
                 (core-var nil)
                 (core-global (funcall visitor (core-global-id node)))
                 (core-universe (visit (core-universe-level node)))
                 (core-pi-group
                  (dolist (binder (core-pi-group-binders node))
                    (visit (core-binder-type binder)))
                  (visit (core-pi-group-result node)))
                 (core-lam-group
                  (dolist (binder (core-lam-group-binders node))
                    (visit (core-binder-type binder)))
                  (visit (core-lam-group-body node)))
                 (core-app-group
                  (visit (core-app-group-function node))
                  (dolist (arg (core-app-group-arguments node))
                    (visit arg)))
                 (core-record-type
                  (dolist (field (core-record-type-fields node))
                    (visit (core-field-type field))))
                 (core-record-value
                  (dolist (entry (core-record-value-entries node))
                    (visit (core-record-entry-value entry))))
                 (core-projection (visit (core-projection-object node)))
                 (core-let
                  (visit (core-binder-type (core-let-binder node)))
                  (visit (core-let-value node))
                  (visit (core-let-body node)))
                 (core-literal nil)
                 (core-constructor-spec
                  (dolist (payload (core-constructor-spec-payload-types node))
                    (visit payload))
                  (dolist (pb (core-constructor-spec-proof-binders node))
                    (visit (core-binder-type pb))))
                 (core-choice
                  (dolist (ctor (core-choice-constructors node))
                    (visit ctor)))
                 (core-constructor
                  (visit (core-constructor-owner node))
                  (dolist (arg (core-constructor-arguments node))
                    (visit arg)))
                 (core-case-alternative
                  (dolist (binder (core-case-alternative-index-binders node))
                    (visit (core-binder-type binder)))
                  (dolist (binder (core-case-alternative-binders node))
                    (visit (core-binder-type binder)))
                  (visit (core-case-alternative-body node)))
                 (core-case
                  (visit (core-case-scrutinee node))
                  (visit (core-case-scrutinee-type node))
                  (visit (core-case-result-type node))
                  (visit (core-case-motive node))
                  (dolist (alt (core-case-alternatives node))
                    (visit alt)))
                 (core-rec-entry
                  (visit (core-rec-entry-type node))
                  (visit (core-rec-entry-body node)))
                 (core-rec-group
                  (dolist (entry (core-rec-group-entries node))
                    (visit entry)))
                 (core-meta nil)
                 (core-newtype (visit (core-newtype-underlying node)))
                 (core-coerce
                  (visit (core-coerce-term node))
                  (visit (core-coerce-type node)))
                 (core-multiplicity
                  (visit (core-multiplicity-type node)))
                 (core-refl
                  (visit (core-refl-type node))
                  (visit (core-refl-value node)))
                 (core-rewrite
                  (visit (core-rewrite-motive node))
                  (visit (core-rewrite-proof node))
                  (visit (core-rewrite-value node)))
                 (core-acc
                  (dolist (ty (core-acc-types node))
                    (visit ty))
                  (visit (core-acc-relation node))
                  (dolist (idx (core-acc-indices node))
                    (visit idx)))
                 (core-acc-intro
                  (dolist (ty (core-acc-intro-types node))
                    (visit ty))
                  (visit (core-acc-intro-relation node))
                  (dolist (idx (core-acc-intro-indices node))
                    (visit idx))
                  (visit (core-acc-intro-below node)))
                 (core-wf-rec
                  (visit (core-wf-rec-evidence node))
                  (visit (core-wf-rec-step node))
                  (dolist (idx (core-wf-rec-indices node))
                    (visit idx)))))))
    (visit term)))

(defun kernel-check-type-term-globals (term global-env &optional allowed-id)
  (when global-env
    (let ((checked (make-hash-table :test #'equal)))
      (core-term-visit-globals
       term
       (lambda (id)
         (unless (gethash id checked)
           (setf (gethash id checked) t)
           (unless (kernel-context-definition-allowed-p allowed-id id)
             (let ((definition (lookup-core-definition global-env id)))
               (when (and definition
                          (or (not (core-definition-pure-p definition))
                              (not (core-definition-total-p definition))))
                 (kernel-error
                  (if (not (core-definition-pure-p definition))
                      :impure-in-type
                      :non-total-in-type)
                  (if (not (core-definition-pure-p definition))
                      (format nil
                              "definition ~S is not pure and cannot be used in a type-level computation"
                              id)
                      (format nil
                              "definition ~S lacks a termination proof and cannot be used in a type-level computation"
                              id))
                  :span (core-term-span term)
                  :term term
                  :id id)))))))))
  term)

(defun kernel-require-universe (type term context)
  (unless (sem-universe-p type)
    (kernel-error :not-a-type
                  "expected a term of a universe type"
                  :span (core-term-span term)
                  :term term
                  :actual type
                  :reason :not-a-type))
  (when context
    (kernel-check-type-term-globals
     term
     (kernel-context-type-position-global-env context)
     (kernel-context-allowed-definition-id context)))
  type)

(defun kernel-check-compatible (actual expected term &optional context)
  (multiple-value-bind (ok reason)
      (type-compatible actual expected
                       :variable-types
                       (and (kernel-context-p context)
                            (kernel-context-variable-types context)))
    (unless (eq ok :yes)
      (let ((code (cond
                    ((eq reason :total-direction) :total-direction)
                    (t :type-mismatch))))
        (kernel-error code
                      (format nil "type mismatch (~A)" reason)
                      :span (core-term-span term)
                      :term term
                      :expected expected
                      :actual actual
                      :reason reason))))
  t)

(declaim (ftype (function (t t t) t) infer-core-term)
         (ftype (function (t t t t) t) check-core-term))

(defun kernel-context-binding-at (context index term)
  (let ((context (ensure-kernel-context context)))
    (unless (and (integerp index)
                 (>= index 0)
                 (< index (length (kernel-context-bindings context))))
      (kernel-error :unbound-variable
                    (format nil "unbound de Bruijn variable ~S" index)
                    :span (core-term-span term)
                    :term term))
    (nth index (kernel-context-bindings context))))

(defun kernel-literal-type-name (term)
  (let* ((kind (core-literal-kind term))
         (value (core-literal-value term))
         (type-id (builtin-literal-type-id kind)))
    (unless type-id
      (kernel-error :invalid-literal
                    (format nil "unknown literal kind ~S" kind)
                    :span (core-literal-span term)
                    :term term))
    (unless (case kind
              (:integer (integerp value))
              (:float (floatp value))
              (:string (stringp value))
              (:character (characterp value))
              (otherwise nil))
      (kernel-error :invalid-literal
                    (format nil "~A literal has an invalid value" kind)
                    :span (core-literal-span term)
                    :term term))
    type-id))

(defun kernel-infer-pi-group (global-env context term)
  (let ((cur context)
        (levels nil))
    (dolist (binder (core-pi-group-binders term))
      (let ((binder-type (core-binder-type binder)))
        (unless binder-type
          (kernel-error :missing-binder-type
                        "PiGroup binder has no type"
                        :span (core-binder-span binder)
                        :term binder
                        :expected nil
                        :actual nil))
        (let ((universe-type (infer-core-term global-env cur binder-type)))
          (kernel-require-universe universe-type binder-type context)
          (push (sem-universe-level universe-type) levels))
        (let ((domain (kernel-evaluate-type global-env cur binder-type)))
          (setf cur
                (kernel-context-extend
                 cur
                 (core-binder-name binder)
                 domain
                 :multiplicity (core-binder-multiplicity binder)
                 :visibility (core-binder-visibility binder)
                 :relevance (core-binder-relevance binder)
                 :span (core-binder-span binder))))))
    (unless (member (core-pi-group-result-multiplicity term)
                    '(:default :affine :linear :erased))
      (kernel-error :invalid-multiplicity
                    "invalid PiGroup result multiplicity"
                    :span (core-pi-group-span term)
                    :term term))
    (let* ((result (core-pi-group-result term))
           (result-type (infer-core-term global-env cur result)))
      (kernel-require-universe result-type result context)
      (let ((all-levels
              (append (nreverse levels)
                      (list (sem-universe-level result-type)))))
        (make-sem-universe
         :level (kernel-level-max-list all-levels)
         :term term
         :span (core-pi-group-span term))))))

(defun kernel-infer-lam-group (global-env context term)
  (let ((cur context))
    (dolist (binder (core-lam-group-binders term))
      (let ((binder-type (core-binder-type binder)))
        (unless binder-type
          (kernel-error :missing-binder-type
                        "lambda binder has no type"
                        :span (core-binder-span binder)
                        :term binder))
        (let ((universe-type (infer-core-term global-env cur binder-type)))
          (kernel-require-universe universe-type binder-type context))
        (let ((domain (kernel-evaluate-type global-env cur binder-type)))
          (setf cur
                (kernel-context-extend
                 cur
                 (core-binder-name binder)
                 domain
                 :multiplicity (core-binder-multiplicity binder)
                 :visibility (core-binder-visibility binder)
                 :relevance (core-binder-relevance binder)
                 :span (core-binder-span binder))))))
    (let* ((body-type (infer-core-term global-env cur (core-lam-group-body term)))
           (final-depth (kernel-context-depth cur))
           (result-term (readback-value body-type final-depth))
           (pi-term (make-core-pi-group
                     :binders (core-lam-group-binders term)
                     :result result-term
                     :total-p nil
                     :span (core-lam-group-span term))))
      (make-sem-pi-group
       :term pi-term
       :env (kernel-env-for-context context)
       :global-env global-env
       :span (core-lam-group-span term)))))

(defun kernel-infer-app-group (global-env context term)
  (let* ((function-term (core-app-group-function term))
         (function-type (infer-core-term global-env context function-term)))
    (unless (sem-pi-group-p function-type)
      (kernel-error :not-a-function
                    "function position does not have a PiGroup type"
                    :span (or (core-app-group-span term)
                              (core-term-span function-term))
                    :term term
                    :actual function-type))
    (let* ((binders (core-pi-group-binders (sem-pi-group-term function-type)))
           (arguments (core-app-group-arguments term)))
      (unless (= (length binders) (length arguments))
        (kernel-error :arity-mismatch
                      (format nil "expected ~D argument~:P, got ~D"
                              (length binders) (length arguments))
                      :span (core-app-group-span term)
                      :term term
                      :expected (length binders)
                      :actual (length arguments)))
      (let ((prior-values nil))
        (dolist (argument arguments)
          (let ((domain (instantiate-pi-domain function-type prior-values)))
            (check-core-term global-env context argument domain)
            (setf prior-values
                  (append prior-values
                          (list (kernel-evaluate-type
                                 global-env context argument))))))
        (instantiate-pi-result function-type prior-values)))))

(defun kernel-infer-record-type (global-env context term)
  (let ((cur context)
        (levels nil)
        (seen nil))
    (dolist (field (core-record-type-fields term))
      (let ((name (core-field-name field))
            (field-type (core-field-type field)))
        (when (member name seen :test #'equal)
          (kernel-error :duplicate-field
                        (format nil "duplicate record field name ~S" name)
                        :span (core-field-span field)
                        :term field))
        (push name seen)
        (unless field-type
          (kernel-error :missing-binder-type
                        "record field has no type"
                        :span (core-field-span field)
                        :term field))
        (let ((universe-type (infer-core-term global-env cur field-type)))
          (kernel-require-universe universe-type field-type context)
          (push (sem-universe-level universe-type) levels))
        (let ((domain (kernel-evaluate-type global-env cur field-type)))
          (setf cur
                (kernel-context-extend
                 cur
                 name
                 domain
                 :multiplicity (core-field-multiplicity field)
                 :visibility :explicit
                 :relevance (core-field-relevance field)
                 :span (core-field-span field))))))
    (make-sem-universe
     :level (kernel-level-max-list (nreverse levels))
     :term term
     :span (core-record-type-span term))))

(defun kernel-infer-record-value (global-env context term)
  (let ((depth (kernel-context-depth context))
        (seen nil)
        (fields nil)
        (index 0))
    (dolist (entry (core-record-value-entries term))
      (let ((name (core-record-entry-name entry)))
        (when (member name seen :test #'equal)
          (kernel-error :duplicate-field
                        (format nil "duplicate record entry ~S" name)
                        :span (core-record-entry-span entry)
                        :term entry))
        (push name seen)
        (let* ((value-term (core-record-entry-value entry))
               (value-type (infer-core-term global-env context value-term))
               (type-term (readback-value value-type depth))
               (shifted-type (if (zerop index)
                                 type-term
                                 (core-shift type-term index 0))))
          (push (make-core-field
                 :name name
                 :type shifted-type
                 :span (core-record-entry-span entry))
                fields))
        (incf index)))
    (let ((record-type-term
            (make-core-record-type
             :fields (nreverse fields)
             :span (core-record-value-span term))))
      (make-sem-record-type
       :term record-type-term
       :env (kernel-env-for-context context)
       :global-env global-env
       :span (core-record-value-span term)))))

(defun kernel-infer-projection (global-env context term)
  (let* ((object-term (core-projection-object term))
         (object-type
           (unwrap-semantic-newtype
            (infer-core-term global-env context object-term)))
         (key (core-projection-key term)))
    (unless (sem-record-type-p object-type)
      (kernel-error :not-a-record
                    "projection object does not have a record type"
                    :span (core-projection-span term)
                    :term term
                    :actual object-type))
    (let* ((fields (core-record-type-fields
                    (sem-record-type-term object-type)))
           (index (position key fields
                            :key #'core-field-name
                            :test #'equal)))
      (unless index
        (kernel-error :missing-field
                      (format nil "record type has no field ~S" key)
                      :span (core-projection-span term)
                      :term term
                      :actual object-type))
      (let ((object-value (kernel-evaluate-type
                           global-env context object-term))
            (prior-values nil))
        (loop for field-index from 0 below index
              for field in fields
              do (setf prior-values
                       (append prior-values
                               (list (project-semantic-record
                                      object-value
                                      (core-field-name field))))))
        (instantiate-record-field-type object-type index prior-values)))))

(defun kernel-infer-newtype (global-env context term)
  (let* ((underlying-term (core-newtype-underlying term))
         (underlying-type (infer-core-term global-env context underlying-term)))
    (kernel-require-universe underlying-type underlying-term context)
    underlying-type))

(defun kernel-infer-multiplicity-type (global-env context term)
  (let* ((type-term (core-multiplicity-type term))
         (type-universe
           (progn
             (kernel-check-type-term-globals type-term (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
             (infer-core-term global-env context type-term))))
    (kernel-require-universe type-universe type-term context)
    (unless (member (core-multiplicity-kind term)
                    '(:default :affine :linear :erased))
      (kernel-error :invalid-multiplicity
                    (format nil "invalid multiplicity annotation ~S"
                            (core-multiplicity-kind term))
                    :span (core-multiplicity-span term)
                    :term term))
    (make-sem-universe
     :level (sem-universe-level type-universe)
     :term term
     :span (core-multiplicity-span term))))

(defun kernel-infer-coerce (global-env context term)
  (kernel-check-type-term-globals (core-coerce-type term) (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
  (let* ((inner-term (core-coerce-term term))
         (source-type (infer-core-term global-env context inner-term))
         (target-term (core-coerce-type term))
         (target-type
           (kernel-evaluate-type global-env context target-term)))
    (multiple-value-bind (ok reason)
        (semantic-same-representation-p source-type target-type)
      (unless ok
        (kernel-error :invalid-coercion
                      "expression representation cannot be converted with as"
                      :span (core-coerce-span term)
                      :term term
                      :expected target-type
                      :actual source-type
                      :reason reason)))
    target-type))

(defun kernel-infer-let (global-env context term)
  (let* ((binder (core-let-binder term))
         (binder-type-term (core-binder-type binder)))
    (unless binder-type-term
      (kernel-error :missing-binder-type
                    "let binder has no type"
                    :span (core-binder-span binder)
                    :term term))
    (let ((universe-type (infer-core-term global-env context binder-type-term)))
      (kernel-require-universe universe-type binder-type-term context))
    (let* ((binder-type (kernel-evaluate-type
                         global-env context binder-type-term))
           (outer-depth (kernel-context-depth context))
           (value-term (core-let-value term)))
      (check-core-term global-env context value-term binder-type)
      (let* ((value-semantic
               (kernel-evaluate-type global-env context value-term))
             (inner-context
               (kernel-context-extend
                context
                (core-binder-name binder)
                binder-type
                :multiplicity (core-binder-multiplicity binder)
                :visibility (core-binder-visibility binder)
                :relevance (core-binder-relevance binder)
                :definition value-semantic
                :span (core-binder-span binder)))
             (body-type (infer-core-term
                         global-env inner-context
                         (core-let-body term))))
        (kernel-subst-semantic body-type outer-depth value-semantic)))))

(defun kernel-resolve-choice-value (global-env value)
  (cond
    ((sem-choice-type-p value)
     value)
    ((sem-neutral-p value)
     (let ((head (sem-neutral-head value)))
       (when (and (eq (sem-neutral-head-kind head) :global)
                  (null (sem-neutral-spine value)))
         (let* ((id (sem-neutral-head-value head))
                (definition (lookup-core-definition global-env id)))
           (when (and definition
                      (member (core-definition-kind definition)
                              '(:inductive :nominal))
                      (core-choice-p (core-definition-body definition)))
             (let ((choice (eval-core (core-definition-body definition)
                                      nil
                                      global-env)))
               (setf (sem-choice-type-nominal-id choice) id)
               (attach-definition-result-source choice id definition)))))))
    (t nil)))

(defun kernel-infer-choice (global-env context term)
  (let ((levels nil)
        (seen nil))
    (dolist (spec (core-choice-constructors term))
      (let ((name (core-constructor-spec-name spec)))
        (when (member name seen :test #'string=)
          (kernel-error :duplicate-constructor
                        (format nil "duplicate constructor name ~S" name)
                        :span (core-constructor-spec-span spec)
                        :term spec))
        (push name seen)
        (let* ((payloads (core-constructor-spec-payload-types spec))
               (multiplicities
                 (core-constructor-spec-payload-multiplicities spec)))
          (when (and multiplicities
                     (/= (length multiplicities) (length payloads)))
            (kernel-error :invalid-multiplicity
                          "constructor payload multiplicities do not match payload count"
                          :span (core-constructor-spec-span spec)
                          :term spec))
          (unless (every (lambda (m)
                           (member m '(:default :affine :linear :erased)))
                         multiplicities)
            (kernel-error :invalid-multiplicity
                          "constructor payload has an invalid multiplicity"
                          :span (core-constructor-spec-span spec)
                          :term spec)))
        (let ((runtime-types nil))
          (dolist (payload-type
                   (core-constructor-spec-payload-types spec))
            (let ((universe-type
                    (infer-core-term global-env context payload-type)))
              (kernel-require-universe universe-type payload-type context)
              (push (sem-universe-level universe-type) levels)
              (push (kernel-evaluate-type global-env context payload-type)
                    runtime-types)))
          (setf runtime-types (nreverse runtime-types))
          (let ((proof-binders (core-constructor-spec-proof-binders spec)))
            (when proof-binders
              (let ((proof-context context)
                    (payload-names (core-constructor-spec-payload-names spec)))
                (loop for rt in runtime-types
                      for index from 0
                      for mult = (core-constructor-payload-multiplicity spec index)
                      for pname = (or (and (< index (length payload-names))
                                           (nth index payload-names))
                                      (format nil "$payload~D" index))
                      do (setf proof-context
                               (kernel-context-extend
                                proof-context pname rt
                                :multiplicity (if (eq mult :erased) :default mult)
                                :visibility :explicit
                                :relevance (if (or (eq mult :erased)
                                                   (sem-universe-p rt))
                                               :erased
                                               :runtime)
                                :span (core-constructor-spec-span spec))))
                (dolist (pb proof-binders)
                  (unless (eq (core-binder-relevance pb) :erased)
                    (kernel-error :invalid-multiplicity
                                  "constructor proof binder must be erased"
                                  :span (or (core-binder-span pb)
                                            (core-constructor-spec-span spec))
                                  :term pb))
                  (let* ((pb-type-term (core-binder-type pb))
                         (universe-type
                           (infer-core-term global-env proof-context pb-type-term)))
                    (kernel-require-universe universe-type pb-type-term proof-context)
                    (push (sem-universe-level universe-type) levels)
                    (let ((pb-type
                            (kernel-evaluate-type global-env proof-context pb-type-term)))
                      (setf proof-context
                            (kernel-context-extend
                             proof-context (core-binder-name pb) pb-type
                             :multiplicity :default
                             :visibility :implicit
                             :relevance :erased
                             :span (core-binder-span pb))))))))))))
    (make-sem-universe
     :level (kernel-level-max-list (nreverse levels))
     :term term
     :span (core-choice-span term))))

(defun kernel-infer-constructor (global-env context term)
  (kernel-check-type-term-globals (core-constructor-owner term) (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
  (let* ((owner-term (core-constructor-owner term))
         (owner-value
           (kernel-resolve-choice-value
            global-env
            (kernel-evaluate-type global-env context owner-term))))
    (unless owner-value
      (kernel-error :not-a-choice
                    "constructor owner does not have a choice type"
                    :span (core-constructor-span term)
                    :term term
                    :actual (kernel-evaluate-type global-env context owner-term)))
    (let* ((name (core-constructor-name term))
           (unique-id (core-constructor-unique-id term))
           (spec (find-choice-constructor-spec-by-key
                  owner-value name unique-id)))
      (unless spec
        (kernel-error :unknown-constructor
                      (format nil "choice has no constructor ~S" name)
                      :span (core-constructor-span term)
                      :term term))
      (let* ((payload-types
               (eval-choice-payload-types owner-value spec))
             (proof-binders (core-constructor-spec-proof-binders spec))
             (runtime-arity (length payload-types))
             (total-arity (+ runtime-arity (length proof-binders)))
             (arguments (core-constructor-arguments term)))
        (unless (= total-arity (length arguments))
          (kernel-error :constructor-arity
                        (format nil
                                "constructor ~S expects ~D payload~:P, got ~D"
                                name
                                total-arity
                                (length arguments))
                        :span (core-constructor-span term)
                        :term term
                        :expected total-arity
                        :actual (length arguments)))
        (let ((runtime-args (subseq arguments 0 runtime-arity))
              (proof-args (subseq arguments runtime-arity)))
          (loop for argument in runtime-args
                for payload-type in payload-types
                do (check-core-term global-env context argument payload-type))
          (when proof-binders
            (let* ((runtime-values
                     (mapcar (lambda (arg)
                               (kernel-evaluate-type global-env context arg))
                             runtime-args))
                   (choice-global-env (sem-choice-type-global-env owner-value))
                   (proof-env (semantic-env-extend
                               (sem-choice-type-env owner-value)
                               runtime-values)))
              (loop for pb in proof-binders
                    for parg in proof-args
                    do (let ((ptype (force-semantic-value
                                     (eval-core (core-binder-type pb)
                                                proof-env choice-global-env))))
                         (check-core-term global-env context parg ptype)
                         (let ((pval (kernel-evaluate-type
                                      global-env context parg)))
                           (setf proof-env
                                 (semantic-env-extend proof-env (list pval)))))))))
        owner-value))))

(defun kernel-semantic-neutral-var-level (value)
  (let ((value (force-semantic-value value)))
    (when (and (sem-neutral-p value)
               (null (sem-neutral-spine value))
               (eq (sem-neutral-head-kind (sem-neutral-head value)) :var))
      (sem-neutral-head-value (sem-neutral-head value)))))

(defun kernel-semantic-contains-level-p (value level)
  (let ((value (force-semantic-value value)))
    (cond
      ((sem-neutral-p value)
       (let ((head (sem-neutral-head value)))
         (or (and (eq (sem-neutral-head-kind head) :var)
                  (eql (sem-neutral-head-value head) level))
             (some (lambda (frame)
                     (cond
                       ((sem-neutral-app-p frame)
                        (some (lambda (argument)
                                (kernel-semantic-contains-level-p
                                 argument level))
                              (sem-neutral-app-arguments frame)))
                       (t nil)))
                   (sem-neutral-spine value)))))
      ((sem-multiplicity-type-p value)
       (kernel-semantic-contains-level-p
        (sem-multiplicity-type-type value) level))
      ((sem-constructor-p value)
       (or (kernel-semantic-contains-level-p
            (sem-constructor-owner value) level)
           (some (lambda (argument)
                   (kernel-semantic-contains-level-p argument level))
                 (sem-constructor-arguments value))))
      ((sem-record-value-p value)
       (some (lambda (entry)
               (kernel-semantic-contains-level-p
                (sem-record-entry-value entry) level))
             (sem-record-value-entries value)))
      ((sem-equal-type-p value)
       (or (kernel-semantic-contains-level-p
            (sem-equal-type-type value) level)
           (kernel-semantic-contains-level-p
            (sem-equal-type-left value) level)
           (kernel-semantic-contains-level-p
            (sem-equal-type-right value) level)))
      ((sem-refl-p value)
       (or (kernel-semantic-contains-level-p
            (sem-refl-type value) level)
           (kernel-semantic-contains-level-p
            (sem-refl-value value) level)))
      ((sem-blocked-rewrite-p value)
       (or (kernel-semantic-contains-level-p
            (sem-blocked-rewrite-motive value) level)
           (kernel-semantic-contains-level-p
            (sem-blocked-rewrite-proof value) level)
           (kernel-semantic-contains-level-p
            (sem-blocked-rewrite-value value) level)))
      ((sem-blocked-case-p value)
       (or (kernel-semantic-contains-level-p
            (sem-blocked-case-scrutinee value) level)
           (some (lambda (entry)
                   (kernel-semantic-contains-level-p entry level))
                 (sem-blocked-case-env value))))
      ((sem-lam-group-p value)
       (some (lambda (entry)
               (kernel-semantic-contains-level-p entry level))
             (sem-lam-group-env value)))
      ((sem-pi-group-p value)
       (some (lambda (entry)
               (kernel-semantic-contains-level-p entry level))
             (sem-pi-group-env value)))
      ((sem-choice-type-p value)
       (some (lambda (entry)
               (kernel-semantic-contains-level-p entry level))
             (sem-choice-type-env value)))
      ((sem-record-type-p value)
       (some (lambda (entry)
               (kernel-semantic-contains-level-p entry level))
             (sem-record-type-env value)))
      ((sem-newtype-type-p value)
       (or (kernel-semantic-contains-level-p
            (sem-newtype-type-underlying value) level)
           (some (lambda (entry)
                   (kernel-semantic-contains-level-p entry level))
                 (sem-newtype-type-env value))))
      ((sem-meta-p value)
       (some (lambda (argument)
               (kernel-semantic-contains-level-p argument level))
             (sem-meta-arguments value)))
      (t nil))))

(defun kernel-unify-results (statuses)
  (cond
    ((member :impossible statuses) :impossible)
    ((member :unresolved statuses) :unresolved)
    (t :ok)))

(defun kernel-reversible-unify (type left right &key variable-types)
  (let ((left (force-semantic-value left))
        (right (force-semantic-value right)))
    (multiple-value-bind (ok reason)
        (if type
            (convert-value type left right :variable-types variable-types)
            (convert-canonical left right :variable-types variable-types))
      (declare (ignore reason))
      (when ok
        (return-from kernel-reversible-unify (values :ok nil))))
    (let ((left-level (kernel-semantic-neutral-var-level left))
          (right-level (kernel-semantic-neutral-var-level right)))
      (cond
        ((and left-level
              (not (kernel-semantic-contains-level-p right left-level)))
         (values :ok (list (cons left-level right))))
        ((and right-level
              (not (kernel-semantic-contains-level-p left right-level)))
         (values :ok (list (cons right-level left))))
        ((and left-level right-level)
         (values :unresolved nil))
        ((and (sem-constructor-p left) (sem-constructor-p right))
         (unless (and (string= (sem-constructor-name left)
                               (sem-constructor-name right))
                      (let ((left-id (sem-constructor-unique-id left))
                            (right-id (sem-constructor-unique-id right)))
                        (or (and (null left-id) (null right-id))
                            (equal left-id right-id))))
           (return-from kernel-reversible-unify
             (values :impossible nil)))
         (let* ((argument-count (length (sem-constructor-arguments left))))
           (unless (= argument-count
                      (length (sem-constructor-arguments right)))
             (return-from kernel-reversible-unify
               (values :unresolved nil)))
           (let ((payload-types nil)
                 (owner (force-semantic-value (sem-constructor-owner left))))
             (when (sem-choice-type-p owner)
               (let ((spec (find-choice-constructor-spec-by-key
                            owner
                            (sem-constructor-name left)
                            (sem-constructor-unique-id left))))
                 (when spec
                   (setf payload-types
                         (eval-choice-payload-types owner spec)))))
             (let ((statuses nil)
                   (substitutions nil))
               (loop for left-arg in (sem-constructor-arguments left)
                     for right-arg in (sem-constructor-arguments right)
                     for index from 0
                     do (multiple-value-bind (status subs)
                            (kernel-reversible-unify
                             (nth index payload-types)
                             left-arg right-arg
                             :variable-types variable-types)
                          (push status statuses)
                          (setf substitutions
                                (append substitutions subs))))
               (let ((status (kernel-unify-results statuses)))
                 (values status
                         (when (eq status :ok) substitutions)))))))
        ((and (sem-literal-p left) (sem-literal-p right))
         (if (%literal-values-equal-p left right)
             (values :ok nil)
             (values :impossible nil)))
        ((and (or (sem-constructor-p left) (sem-literal-p left))
              (or (sem-constructor-p right) (sem-literal-p right)))
         (values :impossible nil))
        ((and (sem-refl-p left) (sem-refl-p right))
         (multiple-value-bind (status subs)
             (kernel-reversible-unify
              (sem-refl-type left)
              (sem-refl-value left)
              (sem-refl-value right)
              :variable-types variable-types)
           (values status subs)))
        ((or (sem-constructor-p left) (sem-constructor-p right)
             (sem-literal-p left) (sem-literal-p right)
             (sem-refl-p left) (sem-refl-p right))
         (values :unresolved nil))
        (t (values :unresolved nil))))))

(defun kernel-refine-context (context target-level replacement)
  (let* ((context (ensure-kernel-context context))
         (depth (kernel-context-depth context))
         (bindings (kernel-context-bindings context)))
    (make-kernel-context
     :depth depth
     :allowed-definition-id (kernel-context-allowed-definition-id context)
     :type-position-global-env (kernel-context-type-position-global-env context)
     :bindings
     (loop for binding in bindings
           for index from 0
           for level = (- depth 1 index)
           collect
           (let ((copy (copy-kernel-binding binding)))
             (setf (kernel-binding-type copy)
                   (kernel-subst-semantic
                    (kernel-binding-type binding)
                    target-level
                    replacement))
             (setf (kernel-binding-definition copy)
                   (if (= level target-level)
                       replacement
                       (let ((definition
                               (kernel-binding-definition binding)))
                         (when definition
                           (kernel-subst-semantic
                            definition target-level replacement)))))
             copy)))))

(defun kernel-constructor-matches-spec-p (value spec)
  (and (sem-constructor-p value)
       (string= (sem-constructor-name value)
                (core-constructor-spec-name spec))
       (let ((left (sem-constructor-unique-id value))
             (right (core-constructor-spec-unique-id spec)))
         (or (and (null left) (null right))
             (equal left right)))))

(defun kernel-case-refine-branch-context
    (global-env context scrutinee choice-type spec binders payload-types span)
  (let* ((context (ensure-kernel-context context))
         (depth (kernel-context-depth context))
         (scrutinee-value
           (handler-case
               (kernel-evaluate-type global-env context scrutinee)
             (core-eval-error () nil)))
         (matched-value
           (and scrutinee-value
                (kernel-constructor-matches-spec-p scrutinee-value spec)
                (= (length (sem-constructor-arguments scrutinee-value))
                   (length binders))))
         (arguments
           (if matched-value
               (sem-constructor-arguments scrutinee-value)
               (loop for index from 0 below (length binders)
                     collect (make-sem-neutral-var (+ depth index)))))
         (extended context))
    (loop for binder in binders
          for payload-type in payload-types
          for argument in arguments
          do (setf extended
                   (kernel-context-extend
                    extended
                    (core-binder-name binder)
                    payload-type
                    :multiplicity (core-binder-multiplicity binder)
                    :visibility (core-binder-visibility binder)
                    :relevance (core-binder-relevance binder)
                    :definition (when matched-value argument)
                    :span (core-binder-span binder))))
    (let* ((constructor-value
             (if matched-value
                 scrutinee-value
                 (make-sem-constructor
                  :owner choice-type
                  :owner-term
                  (handler-case
                      (readback-value choice-type depth)
                    (core-eval-error ()
                      (make-core-global :id "<choice>")))
                  :name (core-constructor-spec-name spec)
                  :unique-id (core-constructor-spec-unique-id spec)
                  :arguments arguments
                  :term nil
                  :span span)))
           (target-level
             (when (core-var-p scrutinee)
               (- depth 1 (core-var-index scrutinee)))))
      (values
       (if (and (integerp target-level) (>= target-level 0))
           (kernel-refine-context extended target-level constructor-value)
           extended)
       constructor-value))))

(defun kernel-check-case-binders (global-env context binders payload-types alternative)
  (unless (= (length payload-types) (length binders))
    (kernel-error :case-alternative-arity
                  (format nil
                          "case alternative ~S binds ~D value~:P, constructor has ~D"
                          (core-case-alternative-constructor-name alternative)
                          (length binders)
                          (length payload-types))
                  :span (core-case-alternative-span alternative)
                  :term alternative
                  :expected (length payload-types)
                  :actual (length binders)))
  (let ((cur-context context))
    (loop for binder in binders
          for payload-type in payload-types
          do (unless (core-binder-type binder)
               (kernel-error :missing-binder-type
                             "case payload binder has no type"
                             :span (core-binder-span binder)
                             :term binder))
             (let ((binder-universe
                     (infer-core-term global-env
                                      cur-context
                                      (core-binder-type binder))))
               (kernel-require-universe binder-universe
                                        (core-binder-type binder) cur-context))
             (let ((binder-domain
                     (kernel-evaluate-type global-env
                                           cur-context
                                           (core-binder-type binder))))
               (multiple-value-bind (ok reason)
                   (convert-type binder-domain payload-type)
                 (unless ok
                   (kernel-error :binder-type-mismatch
                                 "case payload binder type does not match constructor payload"
                                 :span (core-binder-span binder)
                                 :term (core-binder-type binder)
                                 :expected payload-type
                                 :actual binder-domain
                                 :reason reason)))
               (setf cur-context
                     (kernel-context-extend
                      cur-context
                      (core-binder-name binder)
                      payload-type
                      :multiplicity (core-binder-multiplicity binder)
                      :visibility (core-binder-visibility binder)
                      :relevance (core-binder-relevance binder)
                      :span (core-binder-span binder)))))
    cur-context))

(defun kernel-check-case-alternative
    (global-env context scrutinee choice-type result-type result-term
     motive-value alternative)
  (when (core-case-alternative-index-binders alternative)
    (kernel-error :invalid-case-index-binders
                  "index binders require an indexed family case scrutinee"
                  :span (core-case-alternative-span alternative)
                  :term alternative))
  (let* ((name (core-case-alternative-constructor-name alternative))
         (unique-id
           (core-case-alternative-constructor-unique-id alternative))
         (spec (find-choice-constructor-spec-by-key
                choice-type name unique-id)))
    (cond
      ((core-case-alternative-impossible-p alternative)
       (when spec
         (kernel-error :invalid-impossible-branch
                       (format nil
                               "impossible branch names reachable constructor ~S"
                               name)
                       :span (core-case-alternative-span alternative)
                       :term alternative)))
      (t
       (unless spec
         (kernel-error :unknown-constructor
                       (format nil
                               "case alternative names unknown constructor ~S"
                               name)
                       :span (core-case-alternative-span alternative)
                       :term alternative))
       (let* ((runtime-types (eval-choice-payload-types choice-type spec))
              (proof-binders (core-constructor-spec-proof-binders spec))
              (runtime-arity (length runtime-types))
              (total-arity (+ runtime-arity (length proof-binders)))
              (binders (core-case-alternative-binders alternative)))
         (unless (= total-arity (length binders))
           (kernel-error :case-alternative-arity
                         (format nil
                                 "case alternative ~S binds ~D value~:P, constructor has ~D"
                                 (core-case-alternative-constructor-name alternative)
                                 (length binders)
                                 total-arity)
                         :span (core-case-alternative-span alternative)
                         :term alternative
                         :expected total-arity
                         :actual (length binders)))
         (let* ((runtime-binders (subseq binders 0 runtime-arity))
                (tail-binders (subseq binders runtime-arity))
                (all-payload-types runtime-types))
           (kernel-check-case-binders global-env context
                                      runtime-binders runtime-types alternative)
           (when proof-binders
             (let* ((depth (kernel-context-depth context))
                    (check-ctx context)
                    (runtime-neutrals
                      (loop for i from 0 below runtime-arity
                            collect (make-sem-neutral-var (+ depth i))))
                    (choice-global-env (sem-choice-type-global-env choice-type))
                    (proof-env (semantic-env-extend
                                (sem-choice-type-env choice-type)
                                runtime-neutrals))
                    (proof-types nil))
               (loop for binder in runtime-binders
                     for rtype in runtime-types
                     do (setf check-ctx
                              (kernel-context-extend
                               check-ctx (core-binder-name binder) rtype
                               :multiplicity (core-binder-multiplicity binder)
                               :visibility (core-binder-visibility binder)
                               :relevance (core-binder-relevance binder)
                               :span (core-binder-span binder))))
               (loop for pb in proof-binders
                     for binder in tail-binders
                     for j from 0
                     do (let ((expected-proof-type
                                (force-semantic-value
                                 (eval-core (core-binder-type pb)
                                            proof-env choice-global-env))))
                          (unless (eq (core-binder-relevance binder) :erased)
                            (kernel-error :invalid-multiplicity
                                          "case proof binder must be erased"
                                          :span (core-binder-span binder)
                                          :term binder))
                          (unless (core-binder-type binder)
                            (kernel-error :missing-binder-type
                                          "case proof binder has no type"
                                          :span (core-binder-span binder)
                                          :term binder))
                          (let ((binder-universe
                                  (infer-core-term global-env check-ctx
                                                   (core-binder-type binder))))
                            (kernel-require-universe binder-universe
                                                     (core-binder-type binder)
                                                     check-ctx))
                          (let ((binder-domain
                                  (kernel-evaluate-type global-env check-ctx
                                                        (core-binder-type binder))))
                            (multiple-value-bind (ok reason)
                                (convert-type binder-domain expected-proof-type)
                              (unless ok
                                (kernel-error
                                 :binder-type-mismatch
                                 "case proof binder type does not match constructor proof"
                                 :span (core-binder-span binder)
                                 :term (core-binder-type binder)
                                 :expected expected-proof-type
                                 :actual binder-domain
                                 :reason reason))))
                          (push expected-proof-type proof-types)
                          (setf check-ctx
                                (kernel-context-extend
                                 check-ctx (core-binder-name binder)
                                 expected-proof-type
                                 :multiplicity (core-binder-multiplicity binder)
                                 :visibility (core-binder-visibility binder)
                                 :relevance :erased
                                 :span (core-binder-span binder)))
                          (setf proof-env
                                (semantic-env-extend
                                 proof-env
                                 (list (make-sem-neutral-var
                                        (+ depth runtime-arity j)))))))
               (setf all-payload-types
                     (append runtime-types (nreverse proof-types)))))
           (multiple-value-bind (branch-context constructor-value)
               (kernel-case-refine-branch-context
                global-env context scrutinee choice-type spec binders
                all-payload-types (core-case-alternative-span alternative))
           (let ((branch-type
                   (if motive-value
                       (apply-semantic-function motive-value
                                                (list constructor-value))
                       (if result-term
                           (kernel-evaluate-type global-env context
                                                 result-term)
                           result-type))))
             (unless (core-case-alternative-body alternative)
               (kernel-error :missing-branch-body
                             "case alternative has no body"
                             :span (core-case-alternative-span alternative)
                             :term alternative))
             (check-core-term global-env
                              branch-context
                              (core-case-alternative-body alternative)
                              branch-type)))))))))

(defun kernel-acc-below-type (global-env context acc-type)
  (let* ((domains (sem-acc-type-types acc-type))
         (relation (sem-acc-type-relation acc-type))
         (indices (sem-acc-type-indices acc-type))
         (span (sem-acc-type-span acc-type))
         (depth (kernel-context-depth context))
         (arity (length domains))
         (y-neutrals
           (loop for i from 0 below arity
                 collect (make-sem-neutral-var (+ depth i))))
         (relation-result
           (handler-case
               (apply-semantic-function
                relation (append y-neutrals indices))
             (core-eval-error (condition)
               (kernel-error :invalid-acc-type
                             (core-eval-error-message condition)
                             :span span :term acc-type))))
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
            :indices y-neutrals
            :term nil
            :span span))
         (pi-term
           (make-core-pi-group
            :binders (append y-binders (list binder-proof))
            :result (readback-value result-type (+ depth arity 1))
            :total-p t
            :span span)))
    (kernel-evaluate-type global-env context pi-term)))

(defun kernel-check-acc-case-alternative
    (global-env context scrutinee acc-type result-type result-term
     motive-value alternative)
  (when (core-case-alternative-index-binders alternative)
    (kernel-error :invalid-case-index-binders
                  "index binders are not valid on Acc case alternatives"
                  :span (core-case-alternative-span alternative)
                  :term alternative))
  (let ((unique-id
          (core-case-alternative-constructor-unique-id alternative))
        (binders (core-case-alternative-binders alternative)))
    (unless (equal unique-id *acc-intro-constructor-unique-id*)
      (kernel-error :unknown-constructor
                    (format nil
                            "Acc case alternative has unknown constructor identity ~S"
                            unique-id)
                    :span (core-case-alternative-span alternative)
                    :term alternative))
    (unless (= 1 (length binders))
      (kernel-error :case-alternative-arity
                    "AccIntro branch must bind the below function"
                    :span (core-case-alternative-span alternative)
                    :term alternative))
    (when (core-case-alternative-impossible-p alternative)
      (kernel-error :invalid-impossible-branch
                    "AccIntro branch is reachable"
                    :span (core-case-alternative-span alternative)
                    :term alternative))
    (let* ((below-type (kernel-acc-below-type global-env context acc-type))
           (binder (first binders)))
      (kernel-check-case-binders global-env context
                                 binders (list below-type) alternative)
      (let* ((depth (kernel-context-depth context))
             (scrutinee-value
               (handler-case
                   (kernel-evaluate-type global-env context scrutinee)
                 (core-eval-error () nil)))
             (matched (and scrutinee-value
                           (sem-acc-intro-p scrutinee-value)))
             (below-value
               (if matched
                   (sem-acc-intro-below scrutinee-value)
                   (make-sem-neutral-var depth)))
             (constructor-value
               (if matched
                   scrutinee-value
                   (make-sem-acc-intro
                    :types (sem-acc-type-types acc-type)
                    :relation (sem-acc-type-relation acc-type)
                    :indices (sem-acc-type-indices acc-type)
                    :below below-value
                    :term nil
                    :span (core-case-alternative-span alternative))))
             (extended-context
               (kernel-context-extend
                context
                (core-binder-name binder)
                below-type
                :multiplicity (core-binder-multiplicity binder)
                :visibility (core-binder-visibility binder)
                :relevance (core-binder-relevance binder)
                :definition (when matched below-value)
                :span (core-binder-span binder)))
             (target-level
               (when (core-var-p scrutinee)
                 (- depth 1 (core-var-index scrutinee))))
             (branch-context
               (if (and (integerp target-level) (>= target-level 0))
                   (kernel-refine-context extended-context
                                          target-level constructor-value)
                   extended-context)))
        (let ((branch-type
                (if motive-value
                    (apply-semantic-function motive-value
                                             (list constructor-value))
                    (if result-term
                        (kernel-evaluate-type global-env branch-context
                                              result-term)
                        result-type))))
          (unless (core-case-alternative-body alternative)
            (kernel-error :missing-branch-body
                          "case alternative has no body"
                          :span (core-case-alternative-span alternative)
                          :term alternative))
          (check-core-term global-env branch-context
                           (core-case-alternative-body alternative)
                           branch-type))))))

(defun kernel-check-equality-case-alternative
    (global-env context equality-type result-type result-term motive-value
     alternative)
  (when (core-case-alternative-index-binders alternative)
    (kernel-error :invalid-case-index-binders
                  "index binders are not valid on equality case alternatives"
                  :span (core-case-alternative-span alternative)
                  :term alternative))
  (let ((unique-id
          (core-case-alternative-constructor-unique-id alternative))
        (binders (core-case-alternative-binders alternative)))
    (unless (equal unique-id *refl-constructor-unique-id*)
      (kernel-error :unknown-constructor
                    (format nil
                            "equality case alternative has unknown constructor identity ~S"
                            unique-id)
                    :span (core-case-alternative-span alternative)
                    :term alternative))
    (unless (null binders)
      (kernel-error :case-alternative-arity
                    "Refl branch must not bind payload values"
                    :span (core-case-alternative-span alternative)
                    :term alternative))
    (multiple-value-bind (status substitutions)
        (kernel-reversible-unify
         (sem-equal-type-type equality-type)
         (sem-equal-type-left equality-type)
         (sem-equal-type-right equality-type)
         :variable-types (kernel-context-variable-types context))
      (cond
        ((eq status :impossible)
         (unless (core-case-alternative-impossible-p alternative)
           (kernel-error :invalid-refl-refinement
                         "Refl pattern cannot match contradictory equality indices"
                         :span (core-case-alternative-span alternative)
                         :term alternative))
         t)
        ((eq status :unresolved)
         (kernel-error :cannot-refine-equality
                       "Refl pattern requires reversible index refinement"
                       :span (core-case-alternative-span alternative)
                       :term alternative))
        ((core-case-alternative-impossible-p alternative)
         (kernel-error :invalid-impossible-branch
                       "impossible branch is reachable under Refl refinement"
                       :span (core-case-alternative-span alternative)
                       :term alternative))
        (t
         (unless (core-case-alternative-body alternative)
           (kernel-error :missing-branch-body
                         "case alternative has no body"
                         :span (core-case-alternative-span alternative)
                         :term alternative))
         (let ((branch-context context))
           (dolist (substitution substitutions)
             (setf branch-context
                   (kernel-refine-context
                    branch-context
                    (car substitution)
                    (cdr substitution))))
           (let* ((refl-value
                    (make-sem-refl
                     :type (sem-equal-type-type equality-type)
                     :value (sem-equal-type-left equality-type)
                     :term nil
                     :span (core-case-alternative-span alternative)))
                  (branch-type
                    (if motive-value
                        (apply-semantic-function motive-value
                                                 (list refl-value))
                        (if result-term
                            (kernel-evaluate-type global-env branch-context
                                                  result-term)
                            result-type))))
             (dolist (substitution substitutions)
               (setf branch-type
                     (kernel-subst-semantic
                      branch-type
                      (car substitution)
                      (cdr substitution))))
             (check-core-term global-env
                              branch-context
                              (core-case-alternative-body alternative)
                              branch-type))))))))

(defun kernel-check-family-case-alternative
    (global-env context scrutinee-term family-info result-type result-term
     motive-value alternative)
  (declare (ignore scrutinee-term result-type))
  (let* ((name (core-case-alternative-constructor-name alternative))
         (unique-id (core-case-alternative-constructor-unique-id alternative))
         (binders (core-case-alternative-binders alternative))
         (index-binders (core-case-alternative-index-binders alternative))
         (depth (kernel-context-depth context))
         (bc (length index-binders))
         (pc (length binders))
         (plan (family-case-branch-plan family-info name unique-id depth))
         (span (core-case-alternative-span alternative)))
    (unless plan
      (kernel-error :unknown-constructor
                    (format nil "family case alternative names unknown constructor ~S"
                            name)
                    :span span :term alternative))
    (multiple-value-bind (status context-substitutions all-substs index-values)
        (family-case-unify-branch plan (core-family-info-spine-args family-info) depth)
      (cond
        ((eq status :impossible)
         (unless (core-case-alternative-impossible-p alternative)
           (kernel-error :invalid-index-refinement
                         (format nil "case branch ~S is impossible under the scrutinee index" name)
                         :span span :term alternative))
         t)
        (t
         (when (core-case-alternative-impossible-p alternative)
           (kernel-error :invalid-impossible-branch
                         "impossible branch is reachable under family index refinement"
                         :span span :term alternative))
         (unless (= bc (length (core-family-branch-plan-index-binder-types plan)))
           (kernel-error :case-alternative-arity
                         "index binder count does not match family branch binders"
                         :span span :term alternative))
         (let* ((refined-outer
                  (family-case-context-refine context context-substitutions))
                (plan-index-types
                  (family-case-plan-index-binder-types plan all-substs))
                (payload-types
                  (family-case-plan-payload-types plan all-substs))
                (idx-context refined-outer))
           (loop for binder in index-binders
                 for expected-type in plan-index-types
                 for kval in index-values
                 do (let ((bt (core-binder-type binder)))
                      (unless bt
                        (kernel-error :missing-binder-type
                                      "family index binder has no type"
                                      :span (core-binder-span binder) :term binder))
                      (kernel-require-universe
                       (infer-core-term global-env idx-context bt) bt idx-context)
                      (let ((binder-domain
                              (kernel-evaluate-type global-env idx-context bt)))
                        (multiple-value-bind (ok reason)
                            (convert-type binder-domain expected-type)
                          (unless ok
                            (kernel-error :binder-type-mismatch
                                          "family index binder type mismatch"
                                          :span (core-binder-span binder)
                                          :term bt :expected expected-type
                                          :actual binder-domain :reason reason)))
                        (setf idx-context
                              (kernel-context-extend
                               idx-context (core-binder-name binder) binder-domain
                               :multiplicity :default :visibility :explicit
                               :relevance :erased :definition kval
                               :span (core-binder-span binder))))))
           (let* ((spec (core-family-branch-plan-spec plan))
                  (proof-binders (core-constructor-spec-proof-binders spec))
                  (runtime-arity (length payload-types))
                  (total-arity (+ runtime-arity (length proof-binders))))
             (unless (= total-arity pc)
               (kernel-error :case-alternative-arity
                             (format nil "case alternative ~S binds ~D values, constructor has ~D"
                                     name pc total-arity)
                             :span span :term alternative
                             :expected total-arity :actual pc))
             (let ((branch-context idx-context)
                   (runtime-binders (subseq binders 0 runtime-arity))
                   (tail-binders (subseq binders runtime-arity)))
               (loop for binder in runtime-binders
                     for payload-type in payload-types
                     do (let ((bt (core-binder-type binder)))
                          (unless bt
                            (kernel-error :missing-binder-type
                                          "case payload binder has no type"
                                          :span (core-binder-span binder) :term binder))
                          (kernel-require-universe
                           (infer-core-term global-env branch-context bt) bt branch-context)
                          (let ((binder-domain
                                  (kernel-evaluate-type global-env branch-context bt)))
                            (multiple-value-bind (ok reason)
                                (convert-type binder-domain payload-type)
                              (unless ok
                                (kernel-error :binder-type-mismatch
                                              "case payload binder type does not match constructor payload"
                                              :span (core-binder-span binder)
                                              :term bt :expected payload-type
                                              :actual binder-domain :reason reason)))
                            (setf branch-context
                                  (kernel-context-extend
                                   branch-context (core-binder-name binder) binder-domain
                                   :multiplicity (core-binder-multiplicity binder)
                                   :visibility (core-binder-visibility binder)
                                   :relevance (core-binder-relevance binder)
                                   :span (core-binder-span binder))))))
               (when proof-binders
                 (let* ((branch-choice
                          (family-apply-substs
                           (core-family-branch-plan-choice-type plan)
                           all-substs))
                        (runtime-neutrals
                          (loop for j from 0 below runtime-arity
                                collect (make-sem-neutral-var (+ depth bc j))))
                        (choice-global-env
                          (sem-choice-type-global-env branch-choice))
                        (proof-env (semantic-env-extend
                                    (sem-choice-type-env branch-choice)
                                    runtime-neutrals)))
                   (loop for pb in proof-binders
                         for binder in tail-binders
                         for j from 0
                         do (let ((expected-proof-type
                                    (force-semantic-value
                                     (eval-core (core-binder-type pb)
                                                proof-env choice-global-env)))
                                  (bt (core-binder-type binder)))
                              (unless (eq (core-binder-relevance binder) :erased)
                                (kernel-error :invalid-multiplicity
                                              "case proof binder must be erased"
                                              :span (core-binder-span binder)
                                              :term binder))
                              (unless bt
                                (kernel-error :missing-binder-type
                                              "case proof binder has no type"
                                              :span (core-binder-span binder)
                                              :term binder))
                              (kernel-require-universe
                               (infer-core-term global-env branch-context bt)
                               bt branch-context)
                              (let ((binder-domain
                                      (kernel-evaluate-type
                                       global-env branch-context bt)))
                                (multiple-value-bind (ok reason)
                                    (convert-type binder-domain
                                                  expected-proof-type)
                                  (unless ok
                                    (kernel-error
                                     :binder-type-mismatch
                                     "case proof binder type does not match constructor proof"
                                     :span (core-binder-span binder)
                                     :term bt
                                     :expected expected-proof-type
                                     :actual binder-domain
                                     :reason reason))))
                              (setf branch-context
                                    (kernel-context-extend
                                     branch-context (core-binder-name binder)
                                     expected-proof-type
                                     :multiplicity (core-binder-multiplicity binder)
                                     :visibility (core-binder-visibility binder)
                                     :relevance :erased
                                     :span (core-binder-span binder)))
                              (setf proof-env
                                    (semantic-env-extend
                                     proof-env
                                     (list (make-sem-neutral-var
                                            (+ depth bc runtime-arity j)))))))))
             (let* ((payload-neutrals
                      (loop for j from 0 below pc
                            collect (make-sem-neutral-var (+ depth bc j))))
                    (constructor-value
                      (make-sem-constructor
                       :owner (core-family-branch-plan-choice-type plan)
                       :owner-term nil
                       :name name :unique-id unique-id
                       :arguments payload-neutrals :term nil :span span))
                    (branch-type
                      (if motive-value
                          (apply-semantic-function motive-value (list constructor-value))
                          (kernel-evaluate-type global-env refined-outer result-term))))
               (dolist (sub all-substs)
                 (setf branch-type
                       (kernel-subst-semantic branch-type (car sub) (cdr sub))))
               (unless (core-case-alternative-body alternative)
                 (kernel-error :missing-branch-body
                               "case alternative has no body"
                               :span span :term alternative))
               (check-core-term global-env branch-context
                                (core-case-alternative-body alternative)
                                branch-type))))))))))

(defun kernel-infer-case (global-env context term)
  (let* ((scrutinee-term (core-case-scrutinee term))
         (scrutinee-type
           (infer-core-term global-env context scrutinee-term))
         (forced-scrutinee-type (force-semantic-value scrutinee-type))
         (equality-type (when (sem-equal-type-p forced-scrutinee-type)
                          forced-scrutinee-type))
         (acc-type (when (sem-acc-type-p forced-scrutinee-type)
                     forced-scrutinee-type))
         (choice-type
           (unless (or equality-type acc-type)
             (kernel-resolve-choice-value global-env scrutinee-type)))
         (family-info
           (unless (or equality-type acc-type choice-type)
             (family-case-schemas global-env scrutinee-type))))
    (unless (or choice-type equality-type acc-type family-info)
      (kernel-error :not-a-choice
                    "case scrutinee does not have a choice type"
                    :span (core-case-span term)
                    :term term
                    :actual scrutinee-type))
    (let ((declared-term (core-case-scrutinee-type term)))
      (unless declared-term
        (kernel-error :missing-scrutinee-type
                      "case has no scrutinee type"
                      :span (core-case-span term)
                      :term term))
      (let ((declared-universe
              (infer-core-term global-env context declared-term)))
        (kernel-require-universe declared-universe declared-term context))
      (let ((declared-value
              (kernel-evaluate-type global-env context declared-term)))
        (multiple-value-bind (ok reason)
            (convert-type declared-value
                          (or equality-type acc-type choice-type scrutinee-type))
          (unless ok
            (kernel-error :scrutinee-type-mismatch
                          "case scrutinee type does not match declared type"
                          :span (core-case-span term)
                          :term term
                          :expected (or equality-type acc-type choice-type scrutinee-type)
                          :actual declared-value
                          :reason reason)))))
    (let ((result-term (core-case-result-type term)))
      (unless result-term
        (kernel-error :missing-result-type
                      "case has no result type"
                      :span (core-case-span term)
                      :term term))
      (let ((result-universe
              (infer-core-term global-env context result-term)))
        (kernel-require-universe result-universe result-term context))
      (let* ((result-type
               (kernel-evaluate-type global-env context result-term))
             (motive-term (core-case-motive term))
             (motive-value nil)
             (depth (kernel-context-depth context))
             (seen nil))
        (when motive-term
          (kernel-check-type-term-globals motive-term (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
          (let ((motive-type
                  (infer-core-term global-env context motive-term)))
            (unless (sem-pi-group-p motive-type)
              (kernel-error :invalid-motive
                            "case motive must have a function type"
                            :span (core-case-span term)
                            :term motive-term
                            :actual motive-type))
            (let ((binders
                    (core-pi-group-binders
                     (sem-pi-group-term motive-type))))
              (unless (= 1 (length binders))
                (kernel-error :invalid-motive
                              "case motive must take exactly one scrutinee"
                              :span (core-case-span term)
                              :term motive-term)))
            (multiple-value-bind (ok reason)
                (convert-type (instantiate-pi-domain motive-type nil)
                              scrutinee-type)
              (unless ok
                (kernel-error :motive-domain-mismatch
                              "case motive domain does not match scrutinee type"
                              :span (core-case-span term)
                              :term motive-term
                              :expected scrutinee-type
                              :actual (instantiate-pi-domain motive-type nil)
                              :reason reason)))
            (let ((fresh (make-sem-neutral-var depth)))
              (unless (sem-universe-p
                       (instantiate-pi-result motive-type (list fresh)))
                (kernel-error :invalid-motive
                              "case motive result must be a type"
                              :span (core-case-span term)
                              :term motive-term)))
            (setf motive-value
                  (kernel-evaluate-type global-env context motive-term))
            (let* ((scrutinee-value
                     (kernel-evaluate-type global-env context scrutinee-term))
                   (applied
                     (apply-semantic-function motive-value
                                              (list scrutinee-value))))
              (multiple-value-bind (ok reason)
                  (convert-type applied result-type)
                (unless ok
                  (kernel-error :motive-result-mismatch
                                "case motive applied to scrutinee does not match result type"
                                :span (core-case-span term)
                                :term motive-term
                                :expected result-type
                                :actual applied
                                :reason reason))))))
        (dolist (alternative (core-case-alternatives term))
          (let ((name (core-case-alternative-constructor-name alternative))
                (unique-id
                  (core-case-alternative-constructor-unique-id alternative)))
            (let ((key (if unique-id
                           (cons :unique-id unique-id)
                           (cons :name name))))
              (when (member key seen :test #'equal)
                (kernel-error :duplicate-case-alternative
                              (format nil
                                      "duplicate case alternative for constructor ~S"
                                      name)
                              :span (core-case-alternative-span alternative)
                              :term alternative))
              (push key seen))
            (cond
              (equality-type
               (kernel-check-equality-case-alternative
                global-env context equality-type result-type result-term
                motive-value alternative))
              (acc-type
               (kernel-check-acc-case-alternative
                global-env context scrutinee-term acc-type result-type
                result-term motive-value alternative))
              (family-info
               (kernel-check-family-case-alternative
                global-env context scrutinee-term family-info result-type
                result-term motive-value alternative))
              (t
               (kernel-check-case-alternative
                global-env context scrutinee-term
                choice-type result-type result-term motive-value
                alternative)))))
        result-type))))


(defun core-term-target-var-occurs-p (term targets depth)
  (etypecase term
    (core-var
     (let ((offset (- (core-var-index term) depth)))
       (member offset targets :test #'eql)))
    (core-global nil)
    (core-universe
     (core-term-target-var-occurs-p (core-universe-level term) targets depth))
    (core-literal nil)
    (core-meta nil)
    (core-pi-group
     (let ((current depth))
       (dolist (binder (core-pi-group-binders term))
         (when (core-term-target-var-occurs-p
                (core-binder-type binder) targets current)
           (return-from core-term-target-var-occurs-p t))
         (incf current))
       (core-term-target-var-occurs-p
        (core-pi-group-result term) targets current)))
    (core-lam-group
     (let ((current depth))
       (dolist (binder (core-lam-group-binders term))
         (when (core-term-target-var-occurs-p
                (core-binder-type binder) targets current)
           (return-from core-term-target-var-occurs-p t))
         (incf current))
       (core-term-target-var-occurs-p
        (core-lam-group-body term) targets current)))
    (core-app-group
     (or (core-term-target-var-occurs-p
          (core-app-group-function term) targets depth)
         (some (lambda (argument)
                 (core-term-target-var-occurs-p argument targets depth))
               (core-app-group-arguments term))))
    (core-record-type
     (let ((current depth))
       (dolist (field (core-record-type-fields term))
         (when (core-term-target-var-occurs-p
                (core-field-type field) targets current)
           (return-from core-term-target-var-occurs-p t))
         (incf current))
       nil))
    (core-record-value
     (some (lambda (entry)
             (core-term-target-var-occurs-p
              (core-record-entry-value entry) targets depth))
           (core-record-value-entries term)))
    (core-projection
     (core-term-target-var-occurs-p
      (core-projection-object term) targets depth))
    (core-let
     (or (core-term-target-var-occurs-p
          (core-binder-type (core-let-binder term)) targets depth)
         (core-term-target-var-occurs-p
          (core-let-value term) targets depth)
         (core-term-target-var-occurs-p
          (core-let-body term) targets (1+ depth))))
    (core-choice
     (some (lambda (spec)
             (core-term-target-var-occurs-p spec targets depth))
           (core-choice-constructors term)))
    (core-constructor-spec
     (or (some (lambda (payload)
                 (core-term-target-var-occurs-p
                  payload targets depth))
               (core-constructor-spec-payload-types term))
         (let ((current (+ depth (length (core-constructor-spec-payload-types term)))))
           (some (lambda (pb)
                   (prog1
                       (core-term-target-var-occurs-p
                        (core-binder-type pb) targets current)
                     (incf current)))
                 (core-constructor-spec-proof-binders term)))))
    (core-constructor
     (or (core-term-target-var-occurs-p
          (core-constructor-owner term) targets depth)
         (some (lambda (argument)
                 (core-term-target-var-occurs-p
                  argument targets depth))
               (core-constructor-arguments term))))
    (core-case
     (or (core-term-target-var-occurs-p
          (core-case-scrutinee term) targets depth)
         (core-term-target-var-occurs-p
          (core-case-scrutinee-type term) targets depth)
         (core-term-target-var-occurs-p
          (core-case-result-type term) targets depth)
         (and (core-case-motive term)
              (core-term-target-var-occurs-p
               (core-case-motive term) targets depth))
         (some (lambda (alternative)
                 (let ((current depth))
                   (dolist (binder (append (core-case-alternative-index-binders alternative)
                                           (core-case-alternative-binders alternative)))
                     (when (core-term-target-var-occurs-p
                            (core-binder-type binder) targets current)
                       (return-from core-term-target-var-occurs-p t))
                     (incf current))
                   (and (core-case-alternative-body alternative)
                        (core-term-target-var-occurs-p
                         (core-case-alternative-body alternative)
                         targets current))))
               (core-case-alternatives term))))
    (core-rec-group
     (let* ((entries (core-rec-group-entries term))
            (inner-depth (+ depth (length entries))))
       (some (lambda (entry)
               (or (core-term-target-var-occurs-p
                    (core-rec-entry-type entry) targets depth)
                   (core-term-target-var-occurs-p
                    (core-rec-entry-body entry) targets inner-depth)))
             entries)))
    (core-newtype
     (core-term-target-var-occurs-p
      (core-newtype-underlying term) targets depth))
    (core-coerce
     (or (core-term-target-var-occurs-p
          (core-coerce-term term) targets depth)
         (core-term-target-var-occurs-p
          (core-coerce-type term) targets depth)))
    (core-multiplicity
     (core-term-target-var-occurs-p
      (core-multiplicity-type term) targets depth))
    (core-refl
     (or (core-term-target-var-occurs-p
          (core-refl-type term) targets depth)
         (core-term-target-var-occurs-p
          (core-refl-value term) targets depth)))
    (core-rewrite
     (or (core-term-target-var-occurs-p
          (core-rewrite-motive term) targets depth)
         (core-term-target-var-occurs-p
          (core-rewrite-proof term) targets depth)
         (core-term-target-var-occurs-p
          (core-rewrite-value term) targets depth)))
    (core-acc
     (or (some (lambda (type-term)
                 (core-term-target-var-occurs-p type-term targets depth))
               (core-acc-types term))
         (core-term-target-var-occurs-p
          (core-acc-relation term) targets depth)
         (some (lambda (index-term)
                 (core-term-target-var-occurs-p index-term targets depth))
               (core-acc-indices term))))
    (core-acc-intro
     (or (some (lambda (type-term)
                 (core-term-target-var-occurs-p type-term targets depth))
               (core-acc-intro-types term))
         (core-term-target-var-occurs-p
          (core-acc-intro-relation term) targets depth)
         (some (lambda (index-term)
                 (core-term-target-var-occurs-p index-term targets depth))
               (core-acc-intro-indices term))
         (core-term-target-var-occurs-p
          (core-acc-intro-below term) targets depth)))
    (core-wf-rec
     (or (core-term-target-var-occurs-p
          (core-wf-rec-evidence term) targets depth)
         (core-term-target-var-occurs-p
          (core-wf-rec-step term) targets depth)
         (some (lambda (index-term)
                 (core-term-target-var-occurs-p index-term targets depth))
               (core-wf-rec-indices term))))))

(declaim (ftype (function (t t t &optional t) t)
                core-type-constructor-parameter-positive-p))

(defun core-mutual-positive-p (term targets global-env depth)
  (etypecase term
    (core-var t)
    (core-global t)
    (core-universe t)
    (core-literal t)
    (core-meta t)
    (core-pi-group
     (let ((current depth))
       (dolist (binder (core-pi-group-binders term))
         (when (core-term-target-var-occurs-p
                (core-binder-type binder) targets current)
           (return-from core-mutual-positive-p nil))
         (incf current))
       (core-mutual-positive-p
        (core-pi-group-result term) targets global-env current)))
    (core-lam-group
     (let ((current depth))
       (dolist (binder (core-lam-group-binders term))
         (when (core-term-target-var-occurs-p
                (core-binder-type binder) targets current)
           (return-from core-mutual-positive-p nil))
         (incf current))
       (core-mutual-positive-p
        (core-lam-group-body term) targets global-env current)))
    (core-app-group
     (let ((function (core-app-group-function term))
           (arguments (core-app-group-arguments term)))
       (cond
         ((and (core-var-p function)
               (member (- (core-var-index function) depth)
                       targets :test #'eql))
          (every (lambda (argument)
                   (not (core-term-target-var-occurs-p
                         argument targets depth)))
                 arguments))
         ((core-global-p function)
          (let ((head-id (core-global-id function)))
            (loop for argument in arguments
                  for index from 0
                  do (when (core-term-target-var-occurs-p
                            argument targets depth)
                       (unless (and
                                (core-type-constructor-parameter-positive-p
                                 global-env head-id index)
                                (core-mutual-positive-p
                                 argument targets global-env depth))
                         (return-from core-mutual-positive-p nil)))
                  finally (return t))))
         (t
          (not (core-term-target-var-occurs-p term targets depth))))))
    (core-record-type
     (let ((current depth))
       (dolist (field (core-record-type-fields term))
         (unless (core-mutual-positive-p
                  (core-field-type field) targets global-env current)
           (return-from core-mutual-positive-p nil))
         (incf current))
       t))
    (core-choice
     (every (lambda (spec)
              (core-mutual-positive-p spec targets global-env depth))
            (core-choice-constructors term)))
    (core-constructor-spec
     (and (every (lambda (payload)
                   (core-mutual-positive-p payload targets global-env depth))
                 (core-constructor-spec-payload-types term))
          (let ((current (+ depth (length (core-constructor-spec-payload-types term)))))
            (every (lambda (pb)
                     (prog1
                         (core-mutual-positive-p
                          (core-binder-type pb) targets global-env current)
                       (incf current)))
                   (core-constructor-spec-proof-binders term)))))
    (core-let
     (and (not (core-term-target-var-occurs-p
                (core-let-value term) targets depth))
          (core-mutual-positive-p
           (core-let-body term) targets global-env (1+ depth))))
    (core-newtype
     (core-mutual-positive-p
      (core-newtype-underlying term) targets global-env depth))
    (core-coerce
     (and (core-mutual-positive-p
           (core-coerce-term term) targets global-env depth)
          (core-mutual-positive-p
           (core-coerce-type term) targets global-env depth)))
    (core-multiplicity
     (core-mutual-positive-p
      (core-multiplicity-type term) targets global-env depth))
    (t
     (not (core-term-target-var-occurs-p term targets depth)))))

(defun kernel-infer-rec-group (global-env context term)
  (let ((entries (core-rec-group-entries term))
        (seen nil))
    (dolist (entry entries)
      (let ((name (core-rec-entry-name entry)))
        (when (member name seen :test #'string=)
          (kernel-error :duplicate-definition
                        (format nil "duplicate recursive group member ~S" name)
                        :span (core-rec-entry-span entry)
                        :term entry))
        (push name seen)))
    (let ((type-values nil))
      (dolist (entry entries)
        (let ((type-term (core-rec-entry-type entry)))
          (unless type-term
            (kernel-error :missing-binder-type
                          "recursive group member has no type"
                          :span (core-rec-entry-span entry)
                          :term entry))
          (let ((universe-type
                  (infer-core-term global-env context type-term)))
            (kernel-require-universe universe-type type-term context))
          (push (kernel-evaluate-type global-env context type-term)
                type-values)))
      (setf type-values (nreverse type-values))
      (let* ((entry-count (length entries))
             (targets
               (loop for index from 0 below entry-count
                     collect (- entry-count 1 index))))
        (loop for entry in entries
              for type-value in type-values
              for base in targets
              do (when (sem-universe-p type-value)
                   (let ((body (core-rec-entry-body entry)))
                     (when (and body
                                (or (core-choice-p
                                     (core-leading-lambda-body body))
                                    (core-newtype-p
                                     (core-leading-lambda-body body))
                                    (core-record-type-p
                                     (core-leading-lambda-body body)))
                                (not (core-mutual-positive-p
                                      body targets global-env 0)))
                       (kernel-error
                        :non-positive-recursive-type
                        (format nil
                                "mutual recursive type ~S contains a non-positive occurrence"
                                (core-rec-entry-name entry))
                        :span (core-rec-entry-span entry)
                        :id (core-rec-entry-name entry)))))))
      (let ((body-context context))
        (loop for entry in entries
              for type-value in type-values
              do (setf body-context
                       (kernel-context-extend
                        body-context
                        (core-rec-entry-name entry)
                        type-value
                        :span (core-rec-entry-span entry))))
        (loop for entry in entries
              for type-value in type-values
              do (check-core-term global-env
                                  body-context
                                  (core-rec-entry-body entry)
                                  type-value)))
      (let* ((depth (kernel-context-depth context))
             (fields
               (loop for entry in entries
                     for type-value in type-values
                     for index from 0
                     collect (make-core-field
                              :name (core-rec-entry-name entry)
                              :type (core-shift
                                     (readback-value type-value depth)
                                     index
                                     0)
                              :span (core-rec-entry-span entry))))
             (record-type-term
               (make-core-record-type
                :fields fields
                :span (core-rec-group-span term))))
        (make-sem-record-type
         :term record-type-term
         :env (kernel-env-for-context context)
         :global-env global-env
         :span (core-rec-group-span term))))))

(defun kernel-infer-refl (global-env context term)
  (let* ((type-term (core-refl-type term))
         (type-universe (infer-core-term global-env context type-term)))
    (kernel-require-universe type-universe type-term context)
    (let* ((domain (kernel-evaluate-type global-env context type-term))
           (value-term (core-refl-value term)))
      (kernel-check-type-term-globals value-term (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
      (check-core-term global-env context value-term domain)
      (let ((value (kernel-evaluate-type global-env context value-term)))
        (make-sem-equal-type
         :type domain
         :left value
         :right value
         :term term
         :span (core-refl-span term))))))

(defun kernel-infer-rewrite (global-env context term)
  (let* ((proof-term (core-rewrite-proof term))
         (proof-type
           (force-semantic-value
            (infer-core-term global-env context proof-term))))
    (unless (sem-equal-type-p proof-type)
      (kernel-error :not-an-equality
                    "rewrite proof does not have an equality type"
                    :span (core-rewrite-span term)
                    :term proof-term
                    :actual proof-type))
    (let* ((domain (sem-equal-type-type proof-type))
           (left (sem-equal-type-left proof-type))
           (right (sem-equal-type-right proof-type))
           (motive-term (core-rewrite-motive term))
           (motive-type (progn
                          (kernel-check-type-term-globals motive-term (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
                          (infer-core-term global-env context motive-term))))
      (unless (sem-pi-group-p motive-type)
        (kernel-error :invalid-motive
                      "rewrite motive must have a function type"
                      :span (core-rewrite-span term)
                      :term motive-term
                      :actual motive-type))
      (let ((binders (core-pi-group-binders
                      (sem-pi-group-term motive-type))))
        (unless (= 1 (length binders))
          (kernel-error :invalid-motive
                        "rewrite motive must take one argument"
                        :span (core-rewrite-span term)
                        :term motive-term)))
      (multiple-value-bind (ok reason)
          (convert-type (instantiate-pi-domain motive-type nil) domain)
        (unless ok
          (kernel-error :motive-domain-mismatch
                        "rewrite motive domain does not match equality type"
                        :span (core-rewrite-span term)
                        :term motive-term
                        :expected domain
                        :actual (instantiate-pi-domain motive-type nil)
                        :reason reason)))
      (let ((fresh (make-sem-neutral-var (kernel-context-depth context))))
        (unless (sem-universe-p
                 (instantiate-pi-result motive-type (list fresh)))
          (kernel-error :invalid-motive
                        "rewrite motive result must be a type"
                        :span (core-rewrite-span term)
                        :term motive-term)))
      (let* ((motive-value
               (kernel-evaluate-type global-env context motive-term))
             (left-type
               (apply-semantic-function motive-value (list left)))
             (right-type
               (apply-semantic-function motive-value (list right)))
             (value-term (core-rewrite-value term)))
        (check-core-term global-env context value-term left-type)
        right-type))))

(defun kernel-erased-type-p (value)
  (let ((value (handler-case (force-semantic-value value)
                 (core-eval-error () nil))))
    (cond
      ((null value) nil)
      ((sem-universe-p value) t)
      ((sem-equal-type-p value) t)
      ((sem-acc-type-p value) t)
      ((sem-multiplicity-type-p value)
       (or (eq (sem-multiplicity-type-multiplicity value) :erased)
           (kernel-erased-type-p (sem-multiplicity-type-type value))))
      ((sem-newtype-type-p value)
       (kernel-erased-type-p (sem-newtype-type-underlying value)))
      ((sem-choice-type-p value)
       (null (sem-choice-constructor-specs value)))
      (t nil))))

(defun kernel-validate-acc-relation
    (global-env context relation-term domains span term)
  (kernel-check-type-term-globals relation-term (kernel-context-type-position-global-env context) (kernel-context-allowed-definition-id context))
  (let ((arity (length domains)))
    (unless (plusp arity)
      (kernel-error :invalid-acc-relation
                    "Acc requires at least one indexed domain"
                    :span span :term term))
    (let ((relation-type (infer-core-term global-env context relation-term)))
      (unless (sem-pi-group-p relation-type)
        (kernel-error :invalid-acc-relation
                      "Acc relation must have a function type"
                      :span span :term term :actual relation-type))
      (let ((binders
              (core-pi-group-binders (sem-pi-group-term relation-type))))
        (unless (= (* 2 arity) (length binders))
          (kernel-error :invalid-acc-relation
                        (format nil "Acc relation must take ~D arguments" (* 2 arity))
                        :span span :term term)))
      (let ((depth (kernel-context-depth context))
            (prior nil))
        (loop for i from 0 below (* 2 arity)
              for expected-domain = (nth (mod i arity) domains)
              do (let ((actual-domain (instantiate-pi-domain relation-type prior)))
                   (multiple-value-bind (ok reason)
                       (convert-type actual-domain expected-domain)
                     (unless ok
                       (kernel-error :invalid-acc-relation
                                     "Acc relation domain does not match indexed type"
                                     :span span :term term
                                     :expected expected-domain
                                     :actual actual-domain
                                     :reason reason))))
                 (setf prior (append prior (list (make-sem-neutral-var (+ depth i))))))
        (unless (sem-universe-p (instantiate-pi-result relation-type prior))
          (kernel-error :invalid-acc-relation
                        "Acc relation result must be a type"
                        :span span :term term)))
      (kernel-evaluate-type global-env context relation-term))))

(defun kernel-infer-acc (global-env context term)
  (let ((type-terms (core-acc-types term))
        (index-terms (core-acc-indices term)))
    (unless (and (plusp (length type-terms))
                 (= (length type-terms) (length index-terms)))
      (kernel-error :invalid-acc-type
                    "Acc types and indices must be non-empty and have matching arity"
                    :span (core-acc-span term)
                    :term term))
    (let ((levels nil)
          (domains nil))
      (dolist (type-term type-terms)
        (let ((type-universe (infer-core-term global-env context type-term)))
          (kernel-require-universe type-universe type-term context)
          (push (sem-universe-level type-universe) levels)
          (push (kernel-evaluate-type global-env context type-term) domains)))
      (setf domains (nreverse domains)
            levels (nreverse levels))
      (kernel-validate-acc-relation
       global-env context (core-acc-relation term) domains
       (core-acc-span term) term)
      (loop for index-term in index-terms
            for domain in domains
            do (kernel-check-type-term-globals
                index-term
                (kernel-context-type-position-global-env context)
                (kernel-context-allowed-definition-id context))
               (let ((index-type (infer-core-term global-env context index-term)))
                 (multiple-value-bind (ok reason)
                     (convert-type index-type domain)
                   (unless ok
                     (kernel-error :type-mismatch
                                   "Acc index does not match indexed type"
                                   :span (core-acc-span term)
                                   :term index-term
                                   :expected domain
                                   :actual index-type
                                   :reason reason)))))
      (make-sem-universe
       :level (kernel-level-max-list levels)
       :term term
       :span (core-acc-span term)))))

(defun kernel-infer-acc-intro (global-env context term)
  (let ((type-terms (core-acc-intro-types term))
        (index-terms (core-acc-intro-indices term)))
    (unless (and (plusp (length type-terms))
                 (= (length type-terms) (length index-terms)))
      (kernel-error :invalid-acc-intro
                    "AccIntro types and indices must be non-empty and have matching arity"
                    :span (core-acc-intro-span term)
                    :term term))
    (let ((domains nil))
      (dolist (type-term type-terms)
        (let ((type-universe (infer-core-term global-env context type-term)))
          (kernel-require-universe type-universe type-term context)
          (push (kernel-evaluate-type global-env context type-term) domains)))
      (setf domains (nreverse domains))
      (let ((relation-value
              (kernel-validate-acc-relation
               global-env context (core-acc-intro-relation term) domains
               (core-acc-intro-span term) term))
            (index-values nil)
            (arity (length domains)))
        (loop for index-term in index-terms
              for domain in domains
              do (kernel-check-type-term-globals
                  index-term
                  (kernel-context-type-position-global-env context)
                  (kernel-context-allowed-definition-id context))
                 (let ((index-type (infer-core-term global-env context index-term)))
                   (multiple-value-bind (ok reason)
                       (convert-type index-type domain)
                     (unless ok
                       (kernel-error :type-mismatch
                                     "AccIntro index does not match indexed type"
                                     :span (core-acc-intro-span term)
                                     :term index-term
                                     :expected domain
                                     :actual index-type
                                     :reason reason))))
                 (push (kernel-evaluate-type global-env context index-term)
                       index-values))
        (setf index-values (nreverse index-values))
        (let* ((below-term (core-acc-intro-below term))
               (below-type (infer-core-term global-env context below-term))
               (depth (kernel-context-depth context)))
          (unless (sem-pi-group-p below-type)
            (kernel-error :invalid-acc-intro
                          "AccIntro below argument must be a function"
                          :span (core-acc-intro-span term)
                          :term below-term
                          :actual below-type))
          (let ((binders (core-pi-group-binders
                          (sem-pi-group-term below-type))))
            (unless (= (1+ arity) (length binders))
              (kernel-error :invalid-acc-intro
                            "AccIntro below function must take indices and relation proof"
                            :span (core-acc-intro-span term)
                            :term below-term)))
          (let ((y-neutrals nil))
            (loop for domain in domains
                  for i from 0
                  do (let ((actual-domain (instantiate-pi-domain below-type y-neutrals)))
                       (multiple-value-bind (ok reason)
                           (convert-type actual-domain domain)
                         (unless ok
                           (kernel-error :invalid-acc-intro
                                         "AccIntro below domain does not match indexed type"
                                         :span (core-acc-intro-span term)
                                         :term below-term
                                         :expected domain
                                         :actual actual-domain
                                         :reason reason))))
                     (setf y-neutrals
                           (append y-neutrals
                                   (list (make-sem-neutral-var (+ depth i))))))
            (let* ((proof-neutral (make-sem-neutral-var (+ depth arity)))
                   (proof-domain (instantiate-pi-domain below-type y-neutrals))
                   (expected-relation
                     (handler-case
                         (apply-semantic-function
                          relation-value (append y-neutrals index-values))
                       (core-eval-error (condition)
                         (kernel-error :invalid-acc-relation
                                       (core-eval-error-message condition)
                                       :span (core-acc-intro-span term)
                                       :term term)))))
              (multiple-value-bind (ok reason)
                  (convert-type proof-domain expected-relation)
                (unless ok
                  (kernel-error :invalid-acc-intro
                                "AccIntro relation proof type does not match relation"
                                :span (core-acc-intro-span term)
                                :term below-term
                                :expected expected-relation
                                :actual proof-domain
                                :reason reason)))
              (let* ((result-type
                       (instantiate-pi-result
                        below-type (append y-neutrals (list proof-neutral))))
                     (expected-result
                       (make-sem-acc-type
                        :types domains
                        :relation relation-value
                        :indices y-neutrals
                        :term nil
                        :span (core-acc-intro-span term))))
                (multiple-value-bind (ok reason)
                    (convert-type result-type expected-result)
                  (unless ok
                    (kernel-error :invalid-acc-intro
                                  "AccIntro below result must be Acc at the smaller index"
                                  :span (core-acc-intro-span term)
                                  :term below-term
                                  :expected expected-result
                                  :actual result-type
                                  :reason reason)))
                (make-sem-acc-type
                 :types domains
                 :relation relation-value
                 :indices index-values
                 :term term
                 :span (core-acc-intro-span term))))))))))

(defun kernel-infer-wf-rec (global-env context term)
  (let* ((evidence-term (core-wf-rec-evidence term))
         (evidence-type
           (force-semantic-value
            (infer-core-term global-env context evidence-term))))
    (unless (sem-acc-type-p evidence-type)
      (kernel-error :not-an-acc-proof
                    "wfRec evidence must have an Acc type"
                    :span (core-wf-rec-span term)
                    :term evidence-term
                    :actual evidence-type))
    (let* ((domains (sem-acc-type-types evidence-type))
           (relation (sem-acc-type-relation evidence-type))
           (evidence-indices (sem-acc-type-indices evidence-type))
           (index-terms (core-wf-rec-indices term))
           (arity (length domains)))
      (unless (= arity (length index-terms))
        (kernel-error :wf-rec-arity-mismatch
                      (format nil "wfRec expects ~D index argument~:P, got ~D"
                              arity (length index-terms))
                      :span (core-wf-rec-span term)
                      :term term))
      (let ((index-values nil))
        (loop for index-term in index-terms
              for domain in domains
              for evidence-index in evidence-indices
              do (let ((index-type (infer-core-term global-env context index-term)))
                   (multiple-value-bind (ok reason)
                       (convert-type index-type domain)
                     (unless ok
                       (kernel-error :type-mismatch
                                     "wfRec index does not match indexed type"
                                     :span (core-wf-rec-span term)
                                     :term index-term
                                     :expected domain
                                     :actual index-type
                                     :reason reason))))
                 (let ((index-value (kernel-evaluate-type global-env context index-term)))
                   (multiple-value-bind (ok reason)
                       (convert-value domain evidence-index index-value)
                     (unless ok
                       (kernel-error :wf-rec-index-mismatch
                                     "wfRec evidence does not prove accessibility at index"
                                     :span (core-wf-rec-span term)
                                     :term term
                                     :expected evidence-index
                                     :actual index-value
                                     :reason reason)))
                   (push index-value index-values)))
        (setf index-values (nreverse index-values))
        (let* ((step-term (core-wf-rec-step term))
               (step-type (infer-core-term global-env context step-term)))
          (unless (sem-pi-group-p step-type)
            (kernel-error :invalid-wf-rec-step
                          "wfRec step must be a function"
                          :span (core-wf-rec-span term)
                          :term step-term
                          :actual step-type))
          (let* ((step-pi-term (sem-pi-group-term step-type))
                 (binders (core-pi-group-binders step-pi-term)))
            (unless (= (1+ arity) (length binders))
              (kernel-error :invalid-wf-rec-step
                            "wfRec step must take indices and recursive function"
                            :span (core-wf-rec-span term)
                            :term step-term))
            (when (core-term-target-var-occurs-p
                   (core-pi-group-result step-pi-term) '(0) 0)
              (kernel-error :invalid-wf-rec-step
                            "wfRec step result type cannot depend on recursive function"
                            :span (core-wf-rec-span term)
                            :term step-term)))
          (let ((depth (kernel-context-depth context))
                (x-neutrals nil))
            (loop for domain in domains
                  for i from 0
                  do (let ((actual-domain (instantiate-pi-domain step-type x-neutrals)))
                       (multiple-value-bind (ok reason)
                           (convert-type actual-domain domain)
                         (unless ok
                           (kernel-error :invalid-wf-rec-step
                                         "wfRec step domain does not match indexed type"
                                         :span (core-wf-rec-span term)
                                         :term step-term
                                         :expected domain
                                         :actual actual-domain
                                         :reason reason))))
                     (setf x-neutrals
                           (append x-neutrals
                                   (list (make-sem-neutral-var (+ depth i))))))
            (let ((rec-type (instantiate-pi-domain step-type x-neutrals)))
              (unless (sem-pi-group-p rec-type)
                (kernel-error :invalid-wf-rec-step
                              "wfRec recursive argument must be a function type"
                              :span (core-wf-rec-span term)
                              :term step-term
                              :actual rec-type))
              (let ((rec-binders
                      (core-pi-group-binders (sem-pi-group-term rec-type))))
                (unless (= (1+ arity) (length rec-binders))
                  (kernel-error :invalid-wf-rec-step
                                "wfRec recursive function must take indices and proof"
                                :span (core-wf-rec-span term)
                                :term step-term))
                (let ((y-neutrals nil))
                  (loop for domain in domains
                        for i from 0
                        do (let ((actual-domain (instantiate-pi-domain rec-type y-neutrals)))
                             (multiple-value-bind (ok reason)
                                 (convert-type actual-domain domain)
                               (unless ok
                                 (kernel-error :invalid-wf-rec-step
                                               "wfRec recursive function domain mismatch"
                                               :span (core-wf-rec-span term)
                                               :term step-term
                                               :expected domain
                                               :actual actual-domain
                                               :reason reason))))
                           (setf y-neutrals
                                 (append y-neutrals
                                         (list (make-sem-neutral-var
                                                (+ depth arity i))))))
                  (let* ((rec-proof-domain
                           (instantiate-pi-domain rec-type y-neutrals))
                         (expected-proof-domain
                           (handler-case
                               (apply-semantic-function
                                relation (append y-neutrals x-neutrals))
                             (core-eval-error (condition)
                               (kernel-error :invalid-acc-relation
                                             (core-eval-error-message condition)
                                             :span (core-wf-rec-span term)
                                             :term term))))
                         (proof-binder (car (last rec-binders)))
                         (p-level (+ depth (* 2 arity)))
                         (p-neutral (make-sem-neutral-var p-level))
                         (var-types
                           (append
                            (loop for i from 0 below arity
                                  for d in domains
                                  collect (cons (+ depth i) d))
                            (loop for i from 0 below arity
                                  for d in domains
                                  collect (cons (+ depth arity i) d))
                            (list (cons p-level expected-proof-domain))
                            (kernel-context-variable-types context))))
                    (multiple-value-bind (ok reason)
                        (convert-type rec-proof-domain expected-proof-domain
                                      :variable-types var-types)
                      (unless ok
                        (kernel-error :invalid-wf-rec-step
                                      "wfRec recursive proof domain does not match relation"
                                      :span (core-wf-rec-span term)
                                      :term step-term
                                      :expected expected-proof-domain
                                      :actual rec-proof-domain
                                      :reason reason)))
                    (unless (or (eq (core-effective-binder-multiplicity proof-binder) :erased)
                                (kernel-erased-type-p expected-proof-domain))
                      (kernel-error :invalid-wf-rec-step
                                    "wfRec recursive proof parameter must be erased"
                                    :span (core-wf-rec-span term)
                                    :term step-term))
                    (let* ((dummy-rec
                             (make-sem-wf-rec-closure
                              :below (make-sem-neutral-var (1+ p-level))
                              :step (make-sem-neutral-var (1+ p-level))
                              :arity arity
                              :span (core-wf-rec-span term)))
                           (rec-result
                             (instantiate-pi-result
                              rec-type (append y-neutrals (list p-neutral))))
                           (expected-rec-result
                             (instantiate-pi-result
                              step-type (append y-neutrals (list dummy-rec)))))
                      (multiple-value-bind (ok reason)
                          (convert-type rec-result expected-rec-result
                                        :variable-types var-types)
                        (unless ok
                          (kernel-error :invalid-wf-rec-step
                                        "wfRec recursive function result type does not match step result"
                                        :span (core-wf-rec-span term)
                                        :term step-term
                                        :expected expected-rec-result
                                        :actual rec-result
                                        :reason reason)))
                      (instantiate-pi-result
                       step-type
                       (append index-values (list dummy-rec))))))))))))))

(defun kernel-infer-meta (global-env context term)
  (let ((cell (core-meta-cell term)))
    (unless cell
      (kernel-error :invalid-meta
                    "metavariable term has no cell"
                    :span (core-meta-span term)
                    :term term))
    (let ((type-value (meta-cell-type-semantic cell)))
      (if type-value
          (force-semantic-value type-value)
          (kernel-evaluate-type
           global-env context
           (core-shift (meta-cell-type-core cell)
                       (- (kernel-context-depth context)
                          (meta-cell-depth cell))
                       0))))))

(defun infer-core-term (global-env context term)
  (let ((context (ensure-kernel-context context)))
    (etypecase term
      (core-var
       (let ((binding (kernel-context-binding-at
                       context (core-var-index term) term)))
         (kernel-binding-type binding)))
      (core-global
       (let* ((id (core-global-id term))
              (definition (lookup-core-definition global-env id)))
         (unless definition
           (kernel-error :unknown-global
                         (format nil "unknown global definition ~S" id)
                         :span (core-global-span term)
                         :term term
                         :id id))
         (let ((signature (core-definition-signature definition)))
           (unless signature
             (kernel-error :invalid-signature
                           (format nil "global definition ~S has no signature" id)
                           :span (core-global-span term)
                           :term term
                           :id id))
           (eval-core signature nil global-env))))
      (core-universe
       (let* ((level-term (core-universe-level term))
              (nat-type (kernel-primitive-type global-env "std:Nat"))
              (level-type (infer-core-term global-env context level-term)))
         (multiple-value-bind (ok reason)
             (type-compatible level-type nat-type)
           (unless (eq ok :yes)
             (kernel-error :invalid-universe-level
                           "universe level term must have type Nat"
                           :span (core-universe-span term)
                           :term term
                           :expected nat-type
                           :actual level-type
                           :reason reason)))
         (let ((level (eval-level
                       level-term
                       (kernel-env-for-context context)
                       global-env)))
           (make-sem-universe
            :level (make-sem-level-succ level)
            :span (core-universe-span term)))))
      (core-literal
       (kernel-primitive-type
        global-env (kernel-literal-type-name term)))
      (core-pi-group
       (kernel-infer-pi-group global-env context term))
      (core-lam-group
       (kernel-infer-lam-group global-env context term))
      (core-app-group
       (kernel-infer-app-group global-env context term))
      (core-record-type
       (kernel-infer-record-type global-env context term))
      (core-record-value
       (kernel-infer-record-value global-env context term))
      (core-projection
       (kernel-infer-projection global-env context term))
      (core-let
       (kernel-infer-let global-env context term))
      (core-choice
       (kernel-infer-choice global-env context term))
      (core-constructor
       (kernel-infer-constructor global-env context term))
      (core-case
       (kernel-infer-case global-env context term))
      (core-rec-group
       (kernel-infer-rec-group global-env context term))
      (core-meta
       (kernel-infer-meta global-env context term))
      (core-newtype
       (kernel-infer-newtype global-env context term))
      (core-coerce
       (kernel-infer-coerce global-env context term))
      (core-multiplicity
       (kernel-infer-multiplicity-type global-env context term))
      (core-refl
       (kernel-infer-refl global-env context term))
      (core-rewrite
       (kernel-infer-rewrite global-env context term))
      (core-acc
       (kernel-infer-acc global-env context term))
      (core-acc-intro
       (kernel-infer-acc-intro global-env context term))
      (core-wf-rec
       (kernel-infer-wf-rec global-env context term)))))

(defun kernel-binder-metadata-equal-p (left right)
  (and (equal (core-binder-multiplicity left)
              (core-binder-multiplicity right))
       (equal (core-binder-visibility left)
              (core-binder-visibility right))
       (equal (core-binder-relevance left)
              (core-binder-relevance right))
       (equal (core-binder-role left)
              (core-binder-role right))))

(defun kernel-check-lam-group (global-env context term expected-type)
  (let* ((pi-term (sem-pi-group-term expected-type))
         (expected-binders (core-pi-group-binders pi-term))
         (lambda-binders (core-lam-group-binders term)))
    (unless (= (length expected-binders) (length lambda-binders))
      (kernel-error :arity-mismatch
                    (format nil "lambda has ~D parameter~:P, expected ~D"
                            (length lambda-binders)
                            (length expected-binders))
                    :span (core-lam-group-span term)
                    :term term
                    :expected (length expected-binders)
                    :actual (length lambda-binders)))
    (let ((cur context)
          (prior-values nil))
      (loop for expected-binder in expected-binders
            for binder in lambda-binders
            do
               (let* ((domain (instantiate-pi-domain
                               expected-type prior-values))
                      (binder-type (core-binder-type binder)))
                 (unless binder-type
                   (kernel-error :missing-binder-type
                                 "lambda binder has no type"
                                 :span (core-binder-span binder)
                                 :term binder))
                 (let ((universe-type
                         (infer-core-term global-env cur binder-type)))
                   (kernel-require-universe universe-type binder-type context))
                 (let ((lambda-domain
                         (kernel-evaluate-type global-env cur binder-type)))
                   (multiple-value-bind (ok reason)
                       (convert-type lambda-domain domain)
                     (unless ok
                       (kernel-error :binder-type-mismatch
                                     "lambda parameter type does not match PiGroup domain"
                                     :span (core-binder-span binder)
                                     :term binder-type
                                     :expected domain
                                     :actual lambda-domain
                                     :reason reason))))
                 (unless (kernel-binder-metadata-equal-p binder expected-binder)
                   (kernel-error :binder-mismatch
                                 "lambda binder metadata does not match PiGroup binder"
                                 :span (core-binder-span binder)
                                 :term binder
                                 :expected expected-binder
                                 :actual binder))
                 (let ((new-level (kernel-context-depth cur)))
                   (setf cur
                         (kernel-context-extend
                          cur
                          (core-binder-name binder)
                          domain
                          :multiplicity (core-binder-multiplicity binder)
                          :visibility (core-binder-visibility binder)
                          :relevance (core-binder-relevance binder)
                          :span (core-binder-span binder)))
                   (setf prior-values
                         (append prior-values
                                 (list (make-sem-neutral-var new-level)))))))
      (let ((result-type (instantiate-pi-result
                          expected-type prior-values)))
        (check-core-term global-env cur
                         (core-lam-group-body term)
                         result-type))))
  term)

(defun kernel-check-record-value (global-env context term expected-type)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term expected-type)))
         (entries (core-record-value-entries term)))
    (unless (= (length fields) (length entries))
      (kernel-error :record-field-mismatch
                    (format nil "record value has ~D field~:P, expected ~D"
                            (length entries) (length fields))
                    :span (core-record-value-span term)
                    :term term
                    :expected expected-type))
    (loop for field in fields
          for entry in entries
          do (unless (equal (core-field-name field)
                            (core-record-entry-name entry))
               (kernel-error :record-field-mismatch
                             (format nil "record field ~S does not match expected ~S"
                                     (core-record-entry-name entry)
                                     (core-field-name field))
                             :span (core-record-entry-span entry)
                             :term term
                             :expected expected-type)))
    (let ((prior-values nil))
      (loop for entry in entries
            for index from 0
            do
               (let* ((field-type
                        (instantiate-record-field-type
                         expected-type index prior-values))
                      (entry-term (core-record-entry-value entry)))
                 (check-core-term global-env context entry-term field-type)
                 (setf prior-values
                       (append prior-values
                               (list (kernel-evaluate-type
                                      global-env context entry-term))))))))
  term)

(defun kernel-check-let (global-env context term expected-type)
  (let* ((binder (core-let-binder term))
         (binder-type-term (core-binder-type binder)))
    (unless binder-type-term
      (kernel-error :missing-binder-type
                    "let binder has no type"
                    :span (core-binder-span binder)
                    :term term))
    (let ((universe-type (infer-core-term global-env context binder-type-term)))
      (kernel-require-universe universe-type binder-type-term context))
    (let* ((binder-type (kernel-evaluate-type
                         global-env context binder-type-term))
           (value-term (core-let-value term)))
      (check-core-term global-env context value-term binder-type)
      (let* ((value-semantic
               (kernel-evaluate-type global-env context value-term))
             (inner-context
              (kernel-context-extend
               context
               (core-binder-name binder)
               binder-type
               :multiplicity (core-binder-multiplicity binder)
               :visibility (core-binder-visibility binder)
               :relevance (core-binder-relevance binder)
               :definition value-semantic
               :span (core-binder-span binder))))
        (check-core-term global-env inner-context
                         (core-let-body term)
                         expected-type))))
  term)

(defun kernel-fixed-numeric-type-descriptor (type)
  (let* ((id (semantic-primitive-type-id type))
         (descriptor (and id
                          (builtin-numeric-type-descriptor-by-id id))))
    (when descriptor
      (cond
        ((and (eq (getf descriptor :kind) :integer)
              (getf descriptor :bits))
         descriptor)
        ((and (eq (getf descriptor :kind) :float)
              (eql (getf descriptor :bits) 32))
         descriptor)
        (t nil)))))

(defun kernel-check-fixed-numeric-literal (term expected-type descriptor)
  (declare (ignore expected-type))
  (let ((kind (getf descriptor :kind))
        (literal-kind (core-literal-kind term))
        (value (core-literal-value term)))
    (case kind
      (:integer
       (unless (and (eq literal-kind :integer) (integerp value))
         (kernel-error :invalid-literal
                       "fixed-width integer literal must be an integer"
                       :span (core-literal-span term)
                       :term term))
       (multiple-value-bind (minimum maximum)
           (builtin-fixed-integer-range
            (getf descriptor :bits) (getf descriptor :signed))
         (unless (<= minimum value maximum)
           (kernel-error :integer-literal-out-of-range
                         (format nil
                                 "integer literal ~D is outside the range of ~A"
                                 value (getf descriptor :id))
                         :span (core-literal-span term)
                         :term term)))
       term)
      (:float
       (unless (and (eq literal-kind :float) (floatp value))
         (kernel-error :invalid-literal
                       "float literal must hold a float"
                       :span (core-literal-span term)
                       :term term))
       term)
      (otherwise
       (kernel-error :invalid-literal
                     "unsupported fixed numeric literal type"
                     :span (core-literal-span term)
                     :term term)))))

(defun check-core-term (global-env context term expected-type)
  (let ((context (ensure-kernel-context context)))
    (cond
      ((core-lam-group-p term)
       (if (sem-pi-group-p expected-type)
           (kernel-check-lam-group global-env context term expected-type)
           (progn
             (kernel-check-compatible
              (infer-core-term global-env context term)
              expected-type
              term
              context)
             term)))
      ((core-record-value-p term)
       (if (sem-record-type-p expected-type)
           (kernel-check-record-value global-env context term expected-type)
           (progn
             (kernel-check-compatible
              (infer-core-term global-env context term)
              expected-type
              term
              context)
             term)))
      ((core-let-p term)
       (kernel-check-let global-env context term expected-type))
      ((core-literal-p term)
       (let ((descriptor
               (kernel-fixed-numeric-type-descriptor expected-type)))
         (if descriptor
             (kernel-check-fixed-numeric-literal
              term expected-type descriptor)
             (progn
               (kernel-check-compatible
                (infer-core-term global-env context term)
                expected-type
                term
                context)
               term))))
      (t
       (kernel-check-compatible
        (infer-core-term global-env context term)
        expected-type
        term
        context)
       term))))

(defun kernel-subst-map-list (fn list)
  (if (null list)
      nil
      (let ((changed-p nil)
            (rev nil))
        (dolist (item list)
          (let ((next (funcall fn item)))
            (unless (eq next item)
              (setf changed-p t))
            (push next rev)))
        (if changed-p
            (nreverse rev)
            list))))

(defun kernel-copy-neutral-frame (frame target replacement)
  (cond
    ((sem-neutral-app-p frame)
     (let* ((args (sem-neutral-app-arguments frame))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (eq new-args args)
           frame
           (make-sem-neutral-app :arguments new-args))))
    (t
     frame)))

(defun kernel-subst-level (level target replacement)
  (cond
    ((sem-level-zero-p level) level)
    ((sem-level-succ-p level)
     (let* ((arg (sem-level-succ-argument level))
            (new-arg (kernel-subst-level arg target replacement)))
       (if (eq new-arg arg)
           level
           (make-sem-level-succ new-arg))))
    ((sem-level-max-p level)
     (let* ((left (sem-level-max-left level))
            (right (sem-level-max-right level))
            (new-left (kernel-subst-level left target replacement))
            (new-right (kernel-subst-level right target replacement)))
       (if (and (eq new-left left) (eq new-right right))
           level
           (make-sem-level-max new-left new-right))))
    ((sem-level-neutral-p level)
     (let* ((val (sem-level-neutral-value level))
            (new-val (kernel-subst-semantic val target replacement)))
       (if (eq new-val val)
           level
           (semantic-value->level new-val))))
    (t level)))

(defun kernel-subst-environment (env target replacement)
  (kernel-subst-map-list
   (lambda (value)
     (kernel-subst-semantic value target replacement))
   env))

(defun kernel-subst-type-source (source target replacement)
  (when source
    (let* ((groups (sem-type-source-groups source))
           (new-groups
             (kernel-subst-map-list
              (lambda (group)
                (kernel-subst-map-list
                 (lambda (argument)
                   (kernel-subst-semantic argument target replacement))
                 group))
              groups))
           (inner (sem-type-source-inner source))
           (new-inner
             (when inner
               (kernel-subst-type-source inner target replacement))))
      (if (and (eq new-groups groups) (eq new-inner inner))
          source
          (make-sem-type-source
           :global-id (sem-type-source-global-id source)
           :groups new-groups
           :projections (sem-type-source-projections source)
           :expandable-p (sem-type-source-expandable-p source)
           :kind (sem-type-source-kind source)
           :inner new-inner
           :span (sem-type-source-span source))))))

(defun kernel-try-reduce-neutral-application (neutral)
  (let* ((head (sem-neutral-head neutral))
         (global-env (sem-neutral-global-env neutral))
         (spine (sem-neutral-spine neutral)))
    (when (and global-env
               (eq (sem-neutral-head-kind head) :global)
               (every #'sem-neutral-app-p spine))
      (let* ((id (sem-neutral-head-value head))
             (definition (lookup-core-definition global-env id))
             (arguments
               (loop for frame in spine
                     append (sem-neutral-app-arguments frame))))
        (when (unfold-definition-p definition)
          (handler-case
              (let ((value (eval-core (make-core-global :id id)
                                      nil global-env)))
                (dolist (frame spine)
                  (setf value
                        (apply-semantic-function
                         value
                         (sem-neutral-app-arguments frame))))
                (when (semantic-definition-result-type-p value)
                  (setf value
                        (attach-application-result-source
                         value id arguments definition)))
                (unless (sem-blocked-case-p value)
                  value))
            (core-eval-error () nil)))))))

(defun kernel-subst-semantic (value target replacement)
  (let* ((source (semantic-type-source value))
         (result
           (kernel-subst-semantic-structure value target replacement)))
    (if source
        (let ((new-source
                (kernel-subst-type-source source target replacement)))
          (if (and (eq result value) (eq new-source source))
              value
              (semantic-type-copy-with-source result new-source)))
        result)))

(defun kernel-subst-semantic-structure (value target replacement)
  (cond
    ((sem-universe-p value)
     (let* ((level (sem-universe-level value))
            (new-level (kernel-subst-level level target replacement)))
       (if (eq new-level level)
           value
           (let ((copy (copy-sem-universe value)))
             (setf (sem-universe-level copy) new-level)
             copy))))
    ((sem-pi-group-p value)
     (let* ((env (sem-pi-group-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-pi-group value)))
             (setf (sem-pi-group-env copy) new-env)
             copy))))
    ((sem-record-type-p value)
     (let* ((env (sem-record-type-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-record-type value)))
             (setf (sem-record-type-env copy) new-env)
             copy))))
    ((sem-choice-type-p value)
     (let* ((env (sem-choice-type-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-choice-type value)))
             (setf (sem-choice-type-env copy) new-env)
             copy))))
    ((sem-newtype-type-p value)
     (let* ((env (sem-newtype-type-env value))
            (new-env (kernel-subst-environment env target replacement))
            (underlying (sem-newtype-type-underlying value))
            (new-underlying
              (kernel-subst-semantic underlying target replacement)))
       (if (and (eq new-env env) (eq new-underlying underlying))
           value
           (let ((copy (copy-sem-newtype-type value)))
             (setf (sem-newtype-type-env copy) new-env
                   (sem-newtype-type-underlying copy) new-underlying)
             copy))))
    ((sem-multiplicity-type-p value)
     (let* ((inner (sem-multiplicity-type-type value))
            (new-inner (kernel-subst-semantic inner target replacement)))
       (if (eq new-inner inner)
           value
           (let ((copy (copy-sem-multiplicity-type value)))
             (setf (sem-multiplicity-type-type copy) new-inner)
             copy))))
    ((sem-constructor-p value)
     (let* ((owner (sem-constructor-owner value))
            (new-owner (kernel-subst-semantic owner target replacement))
            (args (sem-constructor-arguments value))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (and (eq new-owner owner) (eq new-args args))
           value
           (make-sem-constructor
            :owner new-owner
            :owner-term (sem-constructor-owner-term value)
            :name (sem-constructor-name value)
            :unique-id (sem-constructor-unique-id value)
            :arguments new-args
            :term (sem-constructor-term value)
            :span (sem-constructor-span value)))))
    ((sem-blocked-case-p value)
     (let* ((scrutinee (sem-blocked-case-scrutinee value))
            (new-scrutinee
              (kernel-subst-semantic scrutinee target replacement))
            (env (sem-blocked-case-env value))
            (new-env (kernel-subst-environment env target replacement))
            (global-env (sem-blocked-case-global-env value)))
       (if (sem-constructor-p new-scrutinee)
           (let* ((term (sem-blocked-case-term value))
                  (alternative
                    (find-if
                     (lambda (candidate)
                       (and (not (core-case-alternative-impossible-p candidate))
                            (semantic-constructor-matches-case-alt-p
                             new-scrutinee candidate)))
                     (core-case-alternatives term))))
             (if alternative
                 (let* ((ib (core-case-alternative-index-binders alternative))
                        (idx-vals
                          (and ib
                               (case-alternative-index-values
                                global-env
                                (handler-case
                                    (eval-core (core-case-scrutinee-type term)
                                               new-env global-env)
                                  (core-eval-error () nil))
                                alternative (length new-env)))))
                   (eval-core
                    (core-case-alternative-body alternative)
                    (if ib
                        (case-branch-env
                         new-env idx-vals
                         (sem-constructor-arguments new-scrutinee))
                        (semantic-env-extend
                         new-env
                         (sem-constructor-arguments new-scrutinee)))
                    global-env))
                 (error 'core-eval-error
                        :kind :pattern-match-failure
                        :message
                        "case scrutinee did not match any alternative")))
           (if (and (eq new-scrutinee scrutinee) (eq new-env env))
               value
               (make-sem-blocked-case
                :term (sem-blocked-case-term value)
                :scrutinee new-scrutinee
                :env new-env
                :global-env global-env
                :span (sem-blocked-case-span value))))))
    ((sem-cell-p value)
     (force-semantic-value value))
    ((sem-meta-p value)
     (let* ((args (sem-meta-arguments value))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (eq new-args args)
           value
           (make-sem-meta
            :cell (sem-meta-cell value)
            :arguments new-args
            :term (sem-meta-term value)
            :span (sem-meta-span value)))))
    ((sem-lam-group-p value)
     (let* ((env (sem-lam-group-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-lam-group value)))
             (setf (sem-lam-group-env copy) new-env)
             copy))))
    ((sem-record-value-p value)
     (let* ((entries (sem-record-value-entries value))
            (new-entries
              (kernel-subst-map-list
               (lambda (entry)
                 (let* ((val (sem-record-entry-value entry))
                        (new-val (kernel-subst-semantic val target replacement)))
                   (if (eq new-val val)
                       entry
                       (make-sem-record-entry
                        :name (sem-record-entry-name entry)
                        :value new-val
                        :span (sem-record-entry-span entry)))))
               entries)))
       (if (eq new-entries entries)
           value
           (make-sem-record-value
            :entries new-entries
            :term (sem-record-value-term value)
            :span (sem-record-value-span value)))))
    ((sem-literal-p value)
     value)
    ((sem-equal-type-p value)
     (let* ((ty (sem-equal-type-type value))
            (left (sem-equal-type-left value))
            (right (sem-equal-type-right value))
            (new-ty (kernel-subst-semantic ty target replacement))
            (new-left (kernel-subst-semantic left target replacement))
            (new-right (kernel-subst-semantic right target replacement)))
       (if (and (eq new-ty ty) (eq new-left left) (eq new-right right))
           value
           (make-sem-equal-type
            :type new-ty
            :left new-left
            :right new-right
            :term (sem-equal-type-term value)
            :span (sem-equal-type-span value)))))
    ((sem-refl-p value)
     (let* ((ty (sem-refl-type value))
            (val (sem-refl-value value))
            (new-ty (kernel-subst-semantic ty target replacement))
            (new-val (kernel-subst-semantic val target replacement)))
       (if (and (eq new-ty ty) (eq new-val val))
           value
           (make-sem-refl
            :type new-ty
            :value new-val
            :term (sem-refl-term value)
            :span (sem-refl-span value)))))
    ((sem-blocked-rewrite-p value)
     (let* ((old-motive (sem-blocked-rewrite-motive value))
            (old-proof (sem-blocked-rewrite-proof value))
            (old-val (sem-blocked-rewrite-value value))
            (motive (kernel-subst-semantic old-motive target replacement))
            (proof (kernel-subst-semantic old-proof target replacement))
            (rewrite-value (kernel-subst-semantic old-val target replacement)))
       (cond
         ((sem-refl-p proof) rewrite-value)
         ((and (eq motive old-motive)
               (eq proof old-proof)
               (eq rewrite-value old-val))
          value)
         (t
          (make-sem-blocked-rewrite
           :motive motive
           :proof proof
           :value rewrite-value
           :term (sem-blocked-rewrite-term value)
           :span (sem-blocked-rewrite-span value))))))
    ((sem-acc-type-p value)
     (let* ((types (sem-acc-type-types value))
            (rel (sem-acc-type-relation value))
            (indices (sem-acc-type-indices value))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (kernel-subst-semantic rel target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-types types) (eq new-rel rel) (eq new-indices indices))
           value
           (make-sem-acc-type
            :types new-types
            :relation new-rel
            :indices new-indices
            :term (sem-acc-type-term value)
            :span (sem-acc-type-span value)))))
    ((sem-acc-intro-p value)
     (let* ((types (sem-acc-intro-types value))
            (rel (sem-acc-intro-relation value))
            (indices (sem-acc-intro-indices value))
            (below (sem-acc-intro-below value))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (kernel-subst-semantic rel target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices))
            (new-below (kernel-subst-semantic below target replacement)))
       (if (and (eq new-types types)
                (eq new-rel rel)
                (eq new-indices indices)
                (eq new-below below))
           value
           (make-sem-acc-intro
            :types new-types
            :relation new-rel
            :indices new-indices
            :below new-below
            :term (sem-acc-intro-term value)
            :span (sem-acc-intro-span value)))))
    ((sem-blocked-wf-rec-p value)
     (let* ((ev (sem-blocked-wf-rec-evidence value))
            (step (sem-blocked-wf-rec-step value))
            (indices (sem-blocked-wf-rec-indices value))
            (new-ev (kernel-subst-semantic ev target replacement))
            (new-step (kernel-subst-semantic step target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-ev ev) (eq new-step step) (eq new-indices indices))
           value
           (eval-wf-rec-value
            new-ev new-step new-indices (sem-blocked-wf-rec-span value)))))
    ((sem-wf-rec-closure-p value)
     (let* ((below (sem-wf-rec-closure-below value))
            (step (sem-wf-rec-closure-step value))
            (types (sem-wf-rec-closure-types value))
            (rel (sem-wf-rec-closure-relation value))
            (indices (sem-wf-rec-closure-indices value))
            (new-below (kernel-subst-semantic below target replacement))
            (new-step (kernel-subst-semantic step target replacement))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (and rel (kernel-subst-semantic rel target replacement)))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-below below)
                (eq new-step step)
                (eq new-types types)
                (eq new-rel rel)
                (eq new-indices indices))
           value
           (make-sem-wf-rec-closure
            :below new-below
            :step new-step
            :arity (sem-wf-rec-closure-arity value)
            :types new-types
            :relation new-rel
            :indices new-indices
            :span (sem-wf-rec-closure-span value)))))
    ((sem-neutral-p value)
     (let ((head (sem-neutral-head value))
           (spine (sem-neutral-spine value)))
       (if (and (eq (sem-neutral-head-kind head) :var)
                (integerp (sem-neutral-head-value head))
                (= (sem-neutral-head-value head) target))
           (let ((result replacement))
             (dolist (frame spine result)
               (cond
                 ((sem-neutral-app-p frame)
                  (setf result
                        (apply-semantic-function
                         result
                         (kernel-subst-map-list
                          (lambda (argument)
                            (kernel-subst-semantic
                             argument target replacement))
                          (sem-neutral-app-arguments frame)))))
                 ((sem-neutral-projection-p frame)
                  (setf result
                        (project-semantic-record
                         result
                         (sem-neutral-projection-key frame)))))))
           (let ((new-spine
                   (kernel-subst-map-list
                    (lambda (frame)
                      (kernel-copy-neutral-frame
                       frame target replacement))
                    spine)))
             (if (eq new-spine spine)
                 value
                 (let ((neutral
                         (make-sem-neutral
                          :head head
                          :spine new-spine
                          :global-env (sem-neutral-global-env value))))
                   (or (kernel-try-reduce-neutral-application neutral)
                       neutral)))))))
    ((or (sem-level-zero-p value)
         (sem-level-succ-p value)
         (sem-level-max-p value)
         (sem-level-neutral-p value))
     (kernel-subst-level value target replacement))
    (t value)))

(defun core-term-contains-global-p (term id)
  (labels ((contains (node)
             (etypecase node
               (core-var nil)
               (core-global (string= id (core-global-id node)))
               (core-universe (contains (core-universe-level node)))
               (core-pi-group
                (or (some (lambda (binder)
                            (contains (core-binder-type binder)))
                          (core-pi-group-binders node))
                    (contains (core-pi-group-result node))))
               (core-lam-group
                (or (some (lambda (binder)
                            (contains (core-binder-type binder)))
                          (core-lam-group-binders node))
                    (contains (core-lam-group-body node))))
               (core-app-group
                (or (contains (core-app-group-function node))
                    (some #'contains (core-app-group-arguments node))))
               (core-record-type
                (some (lambda (field)
                        (contains (core-field-type field)))
                      (core-record-type-fields node)))
               (core-record-value
                (some (lambda (entry)
                        (contains (core-record-entry-value entry)))
                      (core-record-value-entries node)))
               (core-projection (contains (core-projection-object node)))
               (core-let
                (or (contains (core-binder-type (core-let-binder node)))
                    (contains (core-let-value node))
                    (contains (core-let-body node))))
               (core-literal nil)
               (core-constructor-spec
                (or (some #'contains
                          (core-constructor-spec-payload-types node))
                    (some (lambda (pb)
                            (contains (core-binder-type pb)))
                          (core-constructor-spec-proof-binders node))))
               (core-choice
                (some #'contains (core-choice-constructors node)))
               (core-constructor
                (or (contains (core-constructor-owner node))
                    (some #'contains (core-constructor-arguments node))))
               (core-case-alternative
                (or (some (lambda (binder)
                            (contains (core-binder-type binder)))
                          (append (core-case-alternative-index-binders node)
                                  (core-case-alternative-binders node)))
                    (contains (core-case-alternative-body node))))
               (core-case
                (or (contains (core-case-scrutinee node))
                    (contains (core-case-scrutinee-type node))
                    (contains (core-case-result-type node))
                    (and (core-case-motive node)
                         (contains (core-case-motive node)))
                    (some #'contains (core-case-alternatives node))))
               (core-rec-entry
                (or (contains (core-rec-entry-type node))
                    (contains (core-rec-entry-body node))))
               (core-rec-group
                (some #'contains (core-rec-group-entries node)))
               (core-meta nil)
               (core-newtype (contains (core-newtype-underlying node)))
               (core-coerce
                (or (contains (core-coerce-term node))
                    (contains (core-coerce-type node))))
               (core-multiplicity
                (contains (core-multiplicity-type node)))
               (core-refl
                (or (contains (core-refl-type node))
                    (contains (core-refl-value node))))
               (core-rewrite
                (or (contains (core-rewrite-motive node))
                    (contains (core-rewrite-proof node))
                    (contains (core-rewrite-value node))))
               (core-acc
                (or (some #'contains (core-acc-types node))
                    (contains (core-acc-relation node))
                    (some #'contains (core-acc-indices node))))
               (core-acc-intro
                (or (some #'contains (core-acc-intro-types node))
                    (contains (core-acc-intro-relation node))
                    (some #'contains (core-acc-intro-indices node))
                    (contains (core-acc-intro-below node))))
               (core-wf-rec
                (or (contains (core-wf-rec-evidence node))
                    (contains (core-wf-rec-step node))
                    (some #'contains (core-wf-rec-indices node)))))))
    (contains term)))

(defun core-leading-lambda-parameter-count (term)
  (let ((count 0)
        (current term))
    (loop while (core-lam-group-p current)
          do (incf count (length (core-lam-group-binders current)))
             (setf current (core-lam-group-body current)))
    count))

(defun core-leading-lambda-body (term)
  (let ((current term))
    (loop while (core-lam-group-p current)
          do (setf current (core-lam-group-body current)))
    current))

(defun core-term-contains-parameter-index-p (term param-index depth)
  (etypecase term
    (core-var (= (core-var-index term) (- depth 1 param-index)))
    (core-global nil)
    (core-universe
     (core-term-contains-parameter-index-p
      (core-universe-level term) param-index depth))
    (core-literal nil)
    (core-meta nil)
    (core-pi-group
     (let ((current depth))
       (dolist (binder (core-pi-group-binders term))
         (when (core-term-contains-parameter-index-p
                (core-binder-type binder) param-index current)
           (return-from core-term-contains-parameter-index-p t))
         (incf current))
       (core-term-contains-parameter-index-p
        (core-pi-group-result term) param-index current)))
    (core-lam-group
     (let ((current depth))
       (dolist (binder (core-lam-group-binders term))
         (when (core-term-contains-parameter-index-p
                (core-binder-type binder) param-index current)
           (return-from core-term-contains-parameter-index-p t))
         (incf current))
       (core-term-contains-parameter-index-p
        (core-lam-group-body term) param-index current)))
    (core-app-group
     (or (core-term-contains-parameter-index-p
          (core-app-group-function term) param-index depth)
         (some (lambda (argument)
                 (core-term-contains-parameter-index-p
                  argument param-index depth))
               (core-app-group-arguments term))))
    (core-record-type
     (let ((current depth))
       (dolist (field (core-record-type-fields term))
         (when (core-term-contains-parameter-index-p
                (core-field-type field) param-index current)
           (return-from core-term-contains-parameter-index-p t))
         (incf current))
       nil))
    (core-record-value
     (some (lambda (entry)
             (core-term-contains-parameter-index-p
              (core-record-entry-value entry) param-index depth))
           (core-record-value-entries term)))
    (core-projection
     (core-term-contains-parameter-index-p
      (core-projection-object term) param-index depth))
    (core-let
     (or (core-term-contains-parameter-index-p
          (core-binder-type (core-let-binder term)) param-index depth)
         (core-term-contains-parameter-index-p
          (core-let-value term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-let-body term) param-index (1+ depth))))
    (core-choice
     (some (lambda (spec)
             (core-term-contains-parameter-index-p spec param-index depth))
           (core-choice-constructors term)))
    (core-constructor-spec
     (or (some (lambda (payload)
                 (core-term-contains-parameter-index-p
                  payload param-index depth))
               (core-constructor-spec-payload-types term))
         (let ((current (+ depth (length (core-constructor-spec-payload-types term)))))
           (some (lambda (pb)
                   (prog1
                       (core-term-contains-parameter-index-p
                        (core-binder-type pb) param-index current)
                     (incf current)))
                 (core-constructor-spec-proof-binders term)))))
    (core-constructor
     (or (core-term-contains-parameter-index-p
          (core-constructor-owner term) param-index depth)
         (some (lambda (argument)
                 (core-term-contains-parameter-index-p
                  argument param-index depth))
               (core-constructor-arguments term))))
    (core-case
     (or (core-term-contains-parameter-index-p
          (core-case-scrutinee term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-case-scrutinee-type term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-case-result-type term) param-index depth)
         (and (core-case-motive term)
              (core-term-contains-parameter-index-p
               (core-case-motive term) param-index depth))
         (some (lambda (alternative)
                 (let ((current depth))
                   (dolist (binder (append (core-case-alternative-index-binders alternative)
                                           (core-case-alternative-binders alternative)))
                     (when (core-term-contains-parameter-index-p
                            (core-binder-type binder) param-index current)
                       (return-from core-term-contains-parameter-index-p t))
                     (incf current))
                   (and (core-case-alternative-body alternative)
                        (core-term-contains-parameter-index-p
                         (core-case-alternative-body alternative)
                         param-index current))))
               (core-case-alternatives term))))
    (core-rec-group
     (let* ((entries (core-rec-group-entries term))
            (inner-depth (+ depth (length entries))))
       (some (lambda (entry)
               (or (core-term-contains-parameter-index-p
                    (core-rec-entry-type entry) param-index depth)
                   (core-term-contains-parameter-index-p
                    (core-rec-entry-body entry) param-index inner-depth)))
             entries)))
    (core-newtype
     (core-term-contains-parameter-index-p
      (core-newtype-underlying term) param-index depth))
    (core-coerce
     (or (core-term-contains-parameter-index-p
          (core-coerce-term term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-coerce-type term) param-index depth)))
    (core-multiplicity
     (core-term-contains-parameter-index-p
      (core-multiplicity-type term) param-index depth))
    (core-refl
     (or (core-term-contains-parameter-index-p
          (core-refl-type term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-refl-value term) param-index depth)))
    (core-rewrite
     (or (core-term-contains-parameter-index-p
          (core-rewrite-motive term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-rewrite-proof term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-rewrite-value term) param-index depth)))
    (core-acc
     (or (some (lambda (type-term)
                 (core-term-contains-parameter-index-p
                  type-term param-index depth))
               (core-acc-types term))
         (core-term-contains-parameter-index-p
          (core-acc-relation term) param-index depth)
         (some (lambda (index-term)
                 (core-term-contains-parameter-index-p
                  index-term param-index depth))
               (core-acc-indices term))))
    (core-acc-intro
     (or (some (lambda (type-term)
                 (core-term-contains-parameter-index-p
                  type-term param-index depth))
               (core-acc-intro-types term))
         (core-term-contains-parameter-index-p
          (core-acc-intro-relation term) param-index depth)
         (some (lambda (index-term)
                 (core-term-contains-parameter-index-p
                  index-term param-index depth))
               (core-acc-intro-indices term))
         (core-term-contains-parameter-index-p
          (core-acc-intro-below term) param-index depth)))
    (core-wf-rec
     (or (core-term-contains-parameter-index-p
          (core-wf-rec-evidence term) param-index depth)
         (core-term-contains-parameter-index-p
          (core-wf-rec-step term) param-index depth)
         (some (lambda (index-term)
                 (core-term-contains-parameter-index-p
                  index-term param-index depth))
               (core-wf-rec-indices term))))))

(defun core-parameter-positive-p
    (term param-index depth target-id global-env seen)
  (etypecase term
    (core-var t)
    (core-global t)
    (core-universe t)
    (core-literal t)
    (core-meta t)
    (core-pi-group
     (let ((current depth))
       (dolist (binder (core-pi-group-binders term))
         (when (core-term-contains-parameter-index-p
                (core-binder-type binder) param-index current)
           (return-from core-parameter-positive-p nil))
         (incf current))
       (core-parameter-positive-p
        (core-pi-group-result term) param-index current
        target-id global-env seen)))
    (core-lam-group
     (let ((current depth))
       (dolist (binder (core-lam-group-binders term))
         (when (core-term-contains-parameter-index-p
                (core-binder-type binder) param-index current)
           (return-from core-parameter-positive-p nil))
         (incf current))
       (core-parameter-positive-p
        (core-lam-group-body term) param-index current
        target-id global-env seen)))
    (core-app-group
     (let ((function (core-app-group-function term))
           (arguments (core-app-group-arguments term)))
       (if (core-global-p function)
           (let ((head-id (core-global-id function)))
             (if (string= head-id target-id)
                 (every (lambda (argument)
                          (core-parameter-positive-p
                           argument param-index depth
                           target-id global-env seen))
                        arguments)
                 (loop for argument in arguments
                       for index from 0
                       do (when (core-term-contains-parameter-index-p
                                  argument param-index depth)
                            (unless (and
                                     (core-type-constructor-parameter-positive-p
                                      global-env head-id index seen)
                                     (core-parameter-positive-p
                                      argument param-index depth
                                      target-id global-env seen))
                              (return-from core-parameter-positive-p nil)))
                       finally (return t))))
           (not (core-term-contains-parameter-index-p
                 term param-index depth)))))
    (core-record-type
     (let ((current depth))
       (dolist (field (core-record-type-fields term))
         (unless (core-parameter-positive-p
                  (core-field-type field) param-index current
                  target-id global-env seen)
           (return-from core-parameter-positive-p nil))
         (incf current))
       t))
    (core-choice
     (every (lambda (spec)
              (core-parameter-positive-p
               spec param-index depth target-id global-env seen))
            (core-choice-constructors term)))
    (core-constructor-spec
     (and (every (lambda (payload)
                   (core-parameter-positive-p
                    payload param-index depth target-id global-env seen))
                 (core-constructor-spec-payload-types term))
          (let ((current (+ depth (length (core-constructor-spec-payload-types term)))))
            (every (lambda (pb)
                     (prog1
                         (core-parameter-positive-p
                          (core-binder-type pb) param-index current
                          target-id global-env seen)
                       (incf current)))
                   (core-constructor-spec-proof-binders term)))))
    (core-let
     (and (not (core-term-contains-parameter-index-p
                (core-let-value term) param-index depth))
          (core-parameter-positive-p
           (core-let-body term) param-index (1+ depth)
           target-id global-env seen)))
    (core-newtype
     (core-parameter-positive-p
      (core-newtype-underlying term) param-index depth
      target-id global-env seen))
    (core-coerce
     (and (core-parameter-positive-p
           (core-coerce-term term) param-index depth
           target-id global-env seen)
          (core-parameter-positive-p
           (core-coerce-type term) param-index depth
           target-id global-env seen)))
    (core-multiplicity
     (core-parameter-positive-p
      (core-multiplicity-type term) param-index depth
      target-id global-env seen))
    (t
     (not (core-term-contains-parameter-index-p
           term param-index depth)))))

(defun core-type-constructor-parameter-positive-p
    (global-env id index &optional seen)
  (let ((key (cons id index)))
    (when (member key seen :test #'equal)
      (return-from core-type-constructor-parameter-positive-p nil))
    (let* ((definition (lookup-core-definition global-env id))
           (body (and definition (core-definition-body definition))))
      (unless (and definition
                   body
                   (or (member (core-definition-kind definition)
                               '(:inductive :nominal))
                       (and (member (core-definition-kind definition)
                                    '(:alias :function))
                            (core-definition-total-p definition)
                            (core-definition-pure-p definition))))
        (return-from core-type-constructor-parameter-positive-p nil))
      (let* ((param-count (core-leading-lambda-parameter-count body))
             (inner (core-leading-lambda-body body)))
        (when (>= index param-count)
          (return-from core-type-constructor-parameter-positive-p nil))
        (let ((next-seen (cons key seen)))
          (cond
            ((core-choice-p inner)
             (every (lambda (spec)
                      (core-parameter-positive-p
                       spec index param-count id global-env next-seen))
                    (core-choice-constructors inner)))
            ((core-record-type-p inner)
             (core-parameter-positive-p
              inner index param-count id global-env next-seen))
            ((core-newtype-p inner)
             (core-parameter-positive-p
              (core-newtype-underlying inner) index param-count
              id global-env next-seen))
            (t nil)))))))

(defun core-term-contains-any-global-p (term target-ids)
  (some (lambda (id) (core-term-contains-global-p term id)) target-ids))

(defun core-strictly-positive-in-targets-p
    (term target-ids global-env
     &optional (depth 0) uniform-target-id uniform-param-count)
  (etypecase term
    (core-global
     (let ((id (core-global-id term)))
       (if (and uniform-target-id (string= id uniform-target-id))
           (zerop uniform-param-count)
           t)))
    (core-var t)
    (core-universe t)
    (core-literal t)
    (core-meta t)
    (core-pi-group
     (let ((current depth))
       (dolist (binder (core-pi-group-binders term))
         (when (core-term-contains-any-global-p
                (core-binder-type binder) target-ids)
           (return-from core-strictly-positive-in-targets-p nil))
         (incf current))
       (core-strictly-positive-in-targets-p
        (core-pi-group-result term) target-ids global-env
        current uniform-target-id uniform-param-count)))
    (core-record-type
     (let ((current depth))
       (dolist (field (core-record-type-fields term))
         (unless (core-strictly-positive-in-targets-p
                  (core-field-type field) target-ids global-env
                  current uniform-target-id uniform-param-count)
           (return-from core-strictly-positive-in-targets-p nil))
         (incf current))
       t))
    (core-choice
     (every (lambda (spec)
              (core-strictly-positive-in-targets-p
               spec target-ids global-env
               depth uniform-target-id uniform-param-count))
            (core-choice-constructors term)))
    (core-constructor-spec
     (and (every (lambda (payload)
                   (core-strictly-positive-in-targets-p
                    payload target-ids global-env
                    depth uniform-target-id uniform-param-count))
                 (core-constructor-spec-payload-types term))
          (let ((current (+ depth (length (core-constructor-spec-payload-types term)))))
            (every (lambda (pb)
                     (prog1
                         (core-strictly-positive-in-targets-p
                          (core-binder-type pb) target-ids global-env
                          current uniform-target-id uniform-param-count)
                       (incf current)))
                   (core-constructor-spec-proof-binders term)))))
    (core-lam-group
     (let ((current depth))
       (dolist (binder (core-lam-group-binders term))
         (when (core-term-contains-any-global-p
                (core-binder-type binder) target-ids)
           (return-from core-strictly-positive-in-targets-p nil))
         (incf current))
       (core-strictly-positive-in-targets-p
        (core-lam-group-body term) target-ids global-env
        current uniform-target-id uniform-param-count)))
    (core-app-group
     (let ((function (core-app-group-function term))
           (arguments (core-app-group-arguments term)))
       (cond
         ((and (core-global-p function)
               uniform-target-id
               (string= uniform-target-id (core-global-id function)))
          (and (= (length arguments) uniform-param-count)
               (loop for argument in arguments
                     for index from 0
                     always (and (not (core-term-contains-any-global-p
                                       argument target-ids))
                                 (core-var-p argument)
                                 (= (core-var-index argument)
                                    (- depth 1 index))))))
         ((and (core-global-p function)
               (member (core-global-id function) target-ids :test #'string=))
          (every (lambda (argument)
                   (not (core-term-contains-any-global-p argument target-ids)))
                 arguments))
         ((core-global-p function)
          (let ((head-id (core-global-id function)))
            (loop for argument in arguments
                  for index from 0
                  do (when (core-term-contains-any-global-p argument target-ids)
                       (unless (and
                                (core-type-constructor-parameter-positive-p
                                 global-env head-id index)
                                (core-strictly-positive-in-targets-p
                                 argument target-ids global-env
                                 depth uniform-target-id uniform-param-count))
                         (return-from core-strictly-positive-in-targets-p nil)))
                  finally (return t))))
         (t
          (not (core-term-contains-any-global-p term target-ids))))))
    (core-let
     (and (not (core-term-contains-any-global-p (core-let-value term) target-ids))
          (core-strictly-positive-in-targets-p
           (core-let-body term) target-ids global-env
           (1+ depth) uniform-target-id uniform-param-count)))
    (core-newtype
     (core-strictly-positive-in-targets-p
      (core-newtype-underlying term) target-ids global-env
      depth uniform-target-id uniform-param-count))
    (core-coerce
     (and (core-strictly-positive-in-targets-p
           (core-coerce-term term) target-ids global-env
           depth uniform-target-id uniform-param-count)
          (core-strictly-positive-in-targets-p
           (core-coerce-type term) target-ids global-env
           depth uniform-target-id uniform-param-count)))
    (core-multiplicity
     (core-strictly-positive-in-targets-p
      (core-multiplicity-type term) target-ids global-env
      depth uniform-target-id uniform-param-count))
    (t
     (not (core-term-contains-any-global-p term target-ids)))))

(defun core-strictly-positive-p
    (term target-id global-env &optional param-count (depth 0))
  (core-strictly-positive-in-targets-p
   term (list target-id) global-env depth target-id param-count))

(defun core-term-has-meta-p (term)
  (let ((found nil))
    (core-walk term
               (lambda (var depth) (declare (ignore depth)) var)
               0
               (lambda (meta depth)
                 (declare (ignore depth))
                 (setf found t)
                 meta))
    found))

(defun core-term-has-unsolved-meta-p (term &optional (seen-ids nil))
  (block found-unsolved
    (labels ((check-term (core)
               (core-walk
                core
                (lambda (var depth) (declare (ignore depth)) var)
                0
                (lambda (meta depth)
                  (declare (ignore depth))
                  (let* ((cell (core-meta-cell meta))
                         (id (meta-cell-id cell)))
                    (unless (member id seen-ids :test #'eql)
                      (setf seen-ids (cons id seen-ids))
                      (unless (meta-cell-solved-p cell)
                        (return-from found-unsolved t))
                      (when (meta-cell-solution-core cell)
                        (check-term (meta-cell-solution-core cell)))))
                  meta))))
      (check-term term)
      nil)))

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
    (let* ((context (empty-kernel-context))
           (signature (core-definition-signature definition)))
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
  (let ((env global-env)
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
