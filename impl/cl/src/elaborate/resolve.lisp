(in-package #:castam)

(defparameter *diagnostic-source* nil)
(defparameter *diagnostic-path* nil)
(defvar *record-signature-definition-id-p* nil)

(defstruct diagnostic
  (phase :elaborate)
  code
  message
  span
  expected
  actual
  term
  details
  source
  path)

(defvar *expected-multiplicity* :default
  "Expected multiplicity at the current bidirectional check position.")

(defstruct elab-hole
  meta-cell
  expected-type
  (required-multiplicity :default)
  context
  span
  name)

(defstruct semantic-info
  module-name
  (occurrences nil)
  (definitions nil)
  (module-documentation nil))

(defstruct semantic-occurrence
  name
  span
  path
  target-kind
  target-id
  type
  (multiplicity :default)
  definition-path
  definition-span
  details
  context-binders)

(defstruct semantic-definition
  name
  id
  kind
  signature
  expansion
  span
  name-span
  path
  documentation)

(defun prefix-span (span length &optional (start-offset 0))
  (when span
    (make-span
     :start-line (span-start-line span)
     :start-column (+ (span-start-column span) start-offset)
     :end-line (span-start-line span)
     :end-column (+ (span-start-column span) start-offset length))))

(defvar *semantic-occurrence-context* nil)
(defvar *pattern-binding-as-parameter-p* nil)
(defvar *branch-compile-threaded-branches* nil)

(defun context-user-binder-name (name)
  (and (stringp name)
       (plusp (length name))
       (not (char= (char name 0) #\$))
       name))

(defun context-definition-var-level (value)
  (when value
    (let ((forced (handler-case (force-semantic-value value)
                    (error () nil))))
      (when (and (sem-neutral-p forced)
                 (null (sem-neutral-spine forced))
                 (eq (sem-neutral-head-kind (sem-neutral-head forced)) :var)
                 (integerp (sem-neutral-head-value (sem-neutral-head forced))))
        (sem-neutral-head-value (sem-neutral-head forced))))))

(defun context-binder-names (context)
  (when context
    (let* ((bindings (kernel-context-bindings
                      (ensure-kernel-context context)))
           (depth (length bindings))
           (level-aliases (make-hash-table :test #'eql)))
      (dolist (binding bindings)
        (let ((name (context-user-binder-name (kernel-binding-name binding)))
              (target-level (context-definition-var-level
                             (kernel-binding-definition binding))))
          (when (and name target-level
                     (not (nth-value 1 (gethash target-level level-aliases))))
            (setf (gethash target-level level-aliases) name))))
      (loop for binding in bindings
            for level from (1- depth) downto 0
            collect (or (context-user-binder-name (kernel-binding-name binding))
                        (gethash level level-aliases))))))

(defun record-semantic-occurrence
    (state &key name span target-kind target-id type
           (multiplicity :default)
           definition-path definition-span details context)
  (when state
    (push (make-semantic-occurrence
           :name name
           :span span
           :path *diagnostic-path*
           :target-kind target-kind
           :target-id target-id
           :type type
           :multiplicity multiplicity
           :definition-path definition-path
           :definition-span definition-span
           :details details
           :context-binders
           (context-binder-names
            (or context *semantic-occurrence-context*)))
          (elaboration-state-semantic-occurrences state))))

(defun record-parameter-occurrence
    (state name span type definition-span
           &key (multiplicity :default) context)
  (record-semantic-occurrence
   state
   :name name
   :span span
   :target-kind :local
   :target-id name
   :type type
   :multiplicity multiplicity
   :definition-path *diagnostic-path*
   :definition-span definition-span
   :details (list :parameter-p t)
   :context context))

(defun record-local-binding-occurrence
    (state name span type definition-span
           &key (multiplicity :default) context)
  (record-semantic-occurrence
   state
   :name name
   :span span
   :target-kind :local
   :target-id name
   :type type
   :multiplicity multiplicity
   :definition-path *diagnostic-path*
   :definition-span definition-span
   :details (list :local-binding-p t)
   :context context))

(defun span-contained-p (inner outer)
  (and inner outer
       (or (< (span-start-line outer) (span-start-line inner))
           (and (= (span-start-line outer) (span-start-line inner))
                (<= (span-start-column outer)
                    (span-start-column inner))))
       (or (< (span-end-line inner) (span-end-line outer))
           (and (= (span-end-line inner) (span-end-line outer))
                (<= (span-end-column inner)
                    (span-end-column outer))))))

(defun record-pattern-binding (state binding &optional context)
  (let ((span (pattern-binding-span binding)))
    (if *pattern-binding-as-parameter-p*
        (record-parameter-occurrence
         state
         (pattern-binding-name binding)
         span
         (pattern-binding-type binding)
         span
         :multiplicity (pattern-binding-multiplicity binding)
         :context context)
        (record-local-binding-occurrence
         state
         (pattern-binding-name binding)
         span
         (pattern-binding-type binding)
         span
         :multiplicity (pattern-binding-multiplicity binding)
         :context context))))

(defun record-pattern-plan-bindings (state plan pattern &optional context)
  (let ((outer (surface-span pattern)))
    (dolist (binding (pattern-plan-bindings plan))
      (when (span-contained-p (pattern-binding-span binding) outer)
        (record-pattern-binding state binding context)))))

(defun constructor-payload-binder-name (spec index)
  (let* ((names (core-constructor-spec-payload-names spec))
         (raw (and (< index (length names)) (nth index names))))
    (if (and (stringp raw) (plusp (length raw)))
        raw
        (format nil "$constructor-arg~D" index))))

(defun constructor-callable-type
    (state context choice-type spec &optional payload-types)
  (let ((payload-types
          (or payload-types
              (eval-choice-payload-types choice-type spec))))
    (if (null payload-types)
        choice-type
        (let* ((global-env (elaboration-state-global-env state))
               (depth (kernel-context-depth context))
               (payload-count (length payload-types))
               (binders
                 (loop for index from 0 below payload-count
                       for payload-type in payload-types
                       for payload-multiplicity =
                         (core-constructor-payload-multiplicity spec index)
                       collect (make-core-binder
                                :name
                                (constructor-payload-binder-name spec index)
                                :type
                                (readback-value payload-type (+ depth index))
                                :multiplicity
                                (if (or (sem-universe-p payload-type)
                                        (eq payload-multiplicity :erased))
                                    :erased
                                    payload-multiplicity)
                                :visibility :explicit)))
               (pi-term
                 (make-core-pi-group
                  :binders binders
                  :result (readback-value choice-type
                                          (+ depth payload-count))
                  :total-p nil)))
          (kernel-evaluate-type global-env context pi-term)))))

(defun record-semantic-definition
    (state &key name id kind signature expansion span name-span path documentation)
  (when state
    (push (make-semantic-definition
           :name name
           :id id
           :kind kind
           :signature signature
           :expansion expansion
           :span span
           :name-span (or name-span
                          (when (and span (stringp name) (plusp (length name)))
                            (prefix-span span (length name))))
           :path path
           :documentation documentation)
          (elaboration-state-semantic-definitions state))))

(defun surface-item-documentation (item)
  (cond
    ((surface-binding-p item) (surface-binding-documentation item))
    ((surface-signature-p item) (surface-signature-documentation item))
    ((surface-oracle-p item) (surface-oracle-documentation item))
    ((surface-pattern-binding-p item)
     (surface-pattern-binding-documentation item))
    (t nil)))

(defun surface-item-primary-name (item)
  (cond
    ((surface-binding-p item) (surface-binding-name item))
    ((surface-signature-p item) (surface-signature-name item))
    ((surface-oracle-p item) (surface-oracle-name item))
    (t nil)))

(defun collect-surface-pattern-binder-spans (pattern)
  (cond
    ((null pattern) nil)
    ((surface-variable-pattern-p pattern)
     (list (cons (surface-variable-pattern-name pattern)
                 (surface-variable-pattern-span pattern))))
    ((surface-constructor-pattern-p pattern)
     (append
      (loop for arg in (surface-constructor-pattern-arguments pattern)
            append (collect-surface-pattern-binder-spans arg))
      (loop for arg in (surface-constructor-pattern-proof-arguments pattern)
            append (collect-surface-pattern-binder-spans arg))))
    ((surface-named-pattern-p pattern)
     (cons (cons (surface-named-pattern-name pattern)
                 (prefix-span (surface-named-pattern-span pattern)
                              (length (surface-named-pattern-name pattern))))
           (collect-surface-pattern-binder-spans
            (surface-named-pattern-pattern pattern))))
    ((surface-record-pattern-p pattern)
     (loop for entry in (surface-record-pattern-entries pattern)
           append (collect-surface-pattern-binder-spans
                   (surface-record-pattern-entry-pattern entry))))
    ((surface-open-pattern-p pattern)
     (when (surface-open-pattern-name pattern)
       (list (cons (surface-open-pattern-name pattern)
                   (prefix-span (surface-open-pattern-span pattern)
                                (length (surface-open-pattern-name pattern)))))))
    (t nil)))

(defun record-top-level-semantic-definition
    (state item definition)
  (when (and state (surface-mutual-p item))
    (dolist (child (surface-mutual-items item))
      (let* ((name (surface-item-primary-name child))
             (id (and name
                      (lookup-surface-global
                       (elaboration-state-names state) name)))
             (child-def (and id
                             (lookup-core-definition
                              (elaboration-state-global-env state) id))))
        (record-top-level-semantic-definition state child child-def)))
    (return-from record-top-level-semantic-definition nil))
  (when (and state (surface-pattern-binding-p item))
    (let ((path *diagnostic-path*)
          (doc (surface-item-documentation item)))
      (dolist (pair (collect-surface-pattern-binder-spans
                     (surface-pattern-binding-pattern item)))
        (let* ((name (car pair))
               (name-span (cdr pair))
               (id (lookup-surface-global (elaboration-state-names state) name))
               (bound-def (and id
                               (lookup-core-definition
                                (elaboration-state-global-env state) id))))
          (when bound-def
            (record-semantic-definition
             state
             :name name
             :id (core-definition-id bound-def)
             :kind (core-definition-kind bound-def)
             :signature (core-definition-signature bound-def)
             :span (or name-span (surface-span item))
             :name-span name-span
             :path path
             :documentation doc)))))
    (return-from record-top-level-semantic-definition nil))
  (when state
    (let* ((name (surface-item-primary-name item))
           (span (surface-span item))
           (path *diagnostic-path*)
           (raw-id (cond
                     (definition (core-definition-id definition))
                     ((and name
                           (surface-signature-p item)
                           *record-signature-definition-id-p*)
                      (format nil "~A:~A"
                              (elaboration-state-module-name state)
                              name))
                     (name (lookup-surface-global
                            (elaboration-state-names state) name))
                     (t nil)))
           (resolved-definition
             (or definition
                 (and (surface-oracle-p item) raw-id
                      (lookup-core-definition
                       (elaboration-state-global-env state)
                       raw-id))))
           (id (if resolved-definition
                   (core-definition-id resolved-definition)
                   raw-id))
           (kind (cond
                   ((and (surface-binding-p item)
                         (surface-interface-p
                          (surface-binding-value item)))
                    :interface)
                   ((and (surface-binding-p item)
                         (surface-choice-p
                          (surface-binding-value item)))
                    :choice)
                   ((and (surface-binding-p item)
                         (surface-combination-type-p
                          (surface-binding-value item)))
                    :record-type)
                   (resolved-definition
                    (core-definition-kind resolved-definition))
                   (t :signature)))
           (signature (when resolved-definition
                        (core-definition-signature
                         resolved-definition)))
           (expansion
             (when resolved-definition
               (let ((body (core-definition-body resolved-definition)))
                 (when (and body
                            (not (core-lam-group-p body))
                            (or (definition-source-expandable-p
                                 resolved-definition)
                                (core-newtype-p body)))
                   body))))
           (signature-doc
             (when (and name
                        (or (surface-binding-p item)
                            (surface-oracle-p item)))
               (let ((sig-def
                       (find-if
                        (lambda (def)
                          (and (eq (semantic-definition-kind def) :signature)
                               (string= (semantic-definition-name def) name)
                               (semantic-definition-documentation def)))
                        (elaboration-state-semantic-definitions state))))
                 (when sig-def
                   (semantic-definition-documentation sig-def)))))
           (documentation (or signature-doc
                              (surface-item-documentation item))))
      (when name
        (record-semantic-definition
         state :name name :id id :kind kind :signature signature
         :expansion expansion
         :span span :path path :documentation documentation))
      (when (surface-binding-p item)
        (record-surface-choice-definitions
         state (surface-binding-value item) path resolved-definition)
        (record-surface-record-field-definitions
         state (surface-binding-value item) path name)))))

(defun constructor-definition-signature (definition spec)
  (let* ((id (and definition (core-definition-id definition)))
         (body (and definition (core-definition-body definition)))
         (outer-binders nil)
         (span (core-constructor-spec-span spec)))
    (when (and id body)
      (loop while (core-lam-group-p body)
            do (setf outer-binders
                     (append outer-binders
                             (core-lam-group-binders body))
                     body (core-lam-group-body body)))
      (loop while (core-newtype-p body)
            do (setf body (core-newtype-underlying body)))
      (when (core-choice-p body)
        (let* ((outer-count (length outer-binders))
               (payload-types
                 (core-constructor-spec-payload-types spec))
               (payload-count (length payload-types))
               (outer-pi-binders
                 (mapcar (lambda (binder)
                           (let ((copy (copy-core-binder binder)))
                             (setf (core-binder-visibility copy) :implicit)
                             copy))
                         outer-binders))
               (payload-binders
                 (loop for payload-type in payload-types
                       for index from 0
                       for payload-multiplicity =
                         (core-constructor-payload-multiplicity spec index)
                       collect (make-core-binder
                                :name (constructor-payload-binder-name spec index)
                                :type (core-shift payload-type index 0)
                                :multiplicity
                                (if (eq payload-multiplicity :erased)
                                    :erased
                                    payload-multiplicity)
                                :visibility :explicit
                                :span span)))
               (result-term
                 (if (null outer-binders)
                     (make-core-global :id id :span span)
                     (make-core-app-group
                      :function (make-core-global :id id :span span)
                      :arguments
                      (loop for index from 0 below outer-count
                            collect (make-core-var
                                     :index (+ (- outer-count 1 index)
                                               payload-count)
                                     :span span))
                      :span span))))
          (let ((all-binders (append outer-pi-binders payload-binders)))
            (if (null all-binders)
                result-term
                (make-core-pi-group
                 :binders all-binders
                 :result result-term
                 :total-p nil
                 :span span))))))))

(defun record-surface-choice-definitions (state node path &optional definition)
  (cond
    ((surface-choice-p node)
     (let* ((body (and definition (core-definition-body definition))))
       (loop while (core-lam-group-p body)
             do (setf body (core-lam-group-body body)))
       (loop while (core-newtype-p body)
             do (setf body (core-newtype-underlying body)))
       (let ((specs (when (core-choice-p body)
                      (core-choice-constructors body))))
         (dolist (constructor (surface-choice-constructors node))
           (let* ((name (surface-constructor-name constructor))
                  (unique (lookup-unique-constructor state name))
                  (spec (find-if
                         (lambda (candidate)
                           (string= (core-constructor-spec-name candidate)
                                    name))
                         specs)))
             (let* ((ctor-span (surface-span constructor))
                    (ctor-name-span
                      (prefix-span ctor-span (length name)
                                   (if (surface-constructor-unique-p constructor)
                                       8 0))))
               (record-semantic-definition
                state :name name :id (when unique
                                       (unique-constructor-entry-unique-id
                                        unique))
                :kind :constructor
                :signature (and spec
                                (constructor-definition-signature
                                 definition spec))
                :span ctor-name-span
                :name-span ctor-name-span
                :path path
                :documentation
                (surface-constructor-documentation constructor))))))))
    ((surface-newtype-p node)
     (record-surface-choice-definitions
      state (surface-newtype-type node) path definition))
    ((surface-lambda-p node)
     (record-surface-choice-definitions
      state (surface-lambda-body node) path definition))
    ((surface-branches-p node)
     (dolist (branch (surface-branches-branches node))
       (record-surface-choice-definitions state branch path definition)))
    ((surface-match-p node)
     (dolist (scrutinee (surface-match-scrutinees node))
       (record-surface-choice-definitions state scrutinee path definition))
     (dolist (branch (surface-match-branches node))
       (record-surface-choice-definitions state branch path definition)))))

(defun record-surface-record-field-definitions (state node path owner-name)
  (cond
    ((surface-combination-type-p node)
     (dolist (entry (surface-combination-type-keys node))
       (when (and (surface-signature-p entry)
                  (surface-signature-documentation entry))
         (let* ((field-name (surface-signature-name entry))
                (field-id (if owner-name
                              (format nil "~A.~A" owner-name field-name)
                              field-name)))
           (record-semantic-definition
            state :name field-name :id field-id
            :kind :field
            :signature nil
            :span (prefix-span (surface-span entry) (length field-name))
            :path path
            :documentation (surface-signature-documentation entry))))))
    ((surface-newtype-p node)
     (record-surface-record-field-definitions
      state (surface-newtype-type node) path owner-name))
    ((surface-lambda-p node)
     (record-surface-record-field-definitions
      state (surface-lambda-body node) path owner-name))))

(define-condition castam-elaboration-error (error)
  ((diagnostic
    :initarg :diagnostic
    :reader castam-elaboration-error-diagnostic))
  (:report (lambda (condition stream)
             (let ((diagnostic
                     (castam-elaboration-error-diagnostic condition)))
               (format stream "~A: ~A"
                       (diagnostic-code diagnostic)
                       (diagnostic-message diagnostic))))))

(define-condition castam-multiple-diagnostics-error
    (castam-elaboration-error)
  ((diagnostics
    :initarg :diagnostics
    :reader castam-multiple-diagnostics-error-diagnostics)))

(defun typed-hole-context-details (context expected-type
                                   &key (required-multiplicity :default)
                                        usage-statuses)
  (let ((depth (kernel-context-depth context)))
    (list
     :target-type
     (when expected-type
       (handler-case (readback-value expected-type depth)
         (error () nil)))
     :required-multiplicity (or required-multiplicity :default)
     :context
     (loop for binding in (kernel-context-bindings context)
           for index from 0
           for status = (or (and usage-statuses (nth index usage-statuses))
                            (if (eq (kernel-binding-multiplicity binding) :linear)
                                :must-use
                                :available))
           collect (list
                    :name (kernel-binding-name binding)
                    :multiplicity (kernel-binding-multiplicity binding)
                    :usage-status status
                    :dictionary-p
                    (not (null (kernel-binding-dictionary-interface-id binding)))
                    :type (handler-case
                              (readback-value
                               (kernel-binding-type binding) depth)
                            (error () nil))
                    :semantic-type (kernel-binding-type binding))))))

(defun elaboration-error (code message
                          &key
                            phase
                            span
                            expected
                            actual
                            term
                            details)
  (error 'castam-elaboration-error
         :diagnostic
         (make-diagnostic
          :phase (or phase :elaborate)
          :code code
          :message message
          :span span
          :expected expected
          :actual actual
          :term term
          :details details
          :source *diagnostic-source*
          :path *diagnostic-path*)))

(defun core-type-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code (core-type-error-code condition)
   :message (core-type-error-message condition)
   :span (core-type-error-span condition)
   :expected (core-type-error-expected condition)
   :actual (core-type-error-actual condition)
   :term (core-type-error-term condition)
   :details (list :reason (core-type-error-reason condition)
                  :id (core-type-error-id condition))
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun core-definition-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code :duplicate-definition
   :message (core-definition-error-message condition)
   :details (list :id (core-definition-error-id condition))
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun core-eval-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code (core-eval-error-kind condition)
   :message (core-eval-error-message condition)
   :term (core-eval-error-term condition)
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun core-syntax-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code :core-syntax-error
   :message (core-syntax-error-message condition)
   :source *diagnostic-source*
   :path *diagnostic-path*))

(defun surface-oracle-declarations (items &optional ambient-items)
  (let ((signatures (make-hash-table :test #'equal))
        (result nil))
    (labels ((record-signature (item)
               (let ((name (surface-signature-name item)))
                 (unless (gethash name signatures)
                   (setf (gethash name signatures)
                         (surface-signature-annotation item)))))
             (walk-signatures (list)
               (dolist (item list)
                 (when (surface-signature-p item)
                   (record-signature item))))
             (walk (item)
               (cond
                 ((surface-signature-p item)
                  (record-signature item))
                 ((surface-oracle-p item)
                  (let* ((name (surface-oracle-name item))
                         (annotation
                           (or (surface-oracle-annotation item)
                               (gethash name signatures))))
                    (push
                     (if (and (null (surface-oracle-annotation item))
                              annotation)
                         (make-surface-oracle
                          :name name
                          :annotation annotation
                          :separated-p (surface-oracle-separated-p item)
                          :span (surface-oracle-span item)
                          :documentation
                          (surface-oracle-documentation item))
                         item)
                     result))))))
      (walk-signatures ambient-items)
      (dolist (item items)
        (walk item)))
    (nreverse result)))

(defparameter *builtin-type-names*
  (builtin-primitive-type-name-alist))

(defparameter *builtin-oracle-names*
  (builtin-operator-name-alist))

(defparameter *reserved-surface-names*
  (append
   (builtin-reserved-numeric-names)
   (list "String" "Char" "Bool" "Nat" "Unit" "IO" "World"
         "Type" "TypeUniverse"
         *true-constructor-name* *false-constructor-name*
         "Z" "S" "Equal" *refl-constructor-name* "rewrite"
         "Acc" *acc-intro-constructor-name* "wfRec" "wfRecAcc")))

(defstruct unique-constructor-entry
  name
  choice-id
  unique-id)

(defstruct lexical-constructor-entry
  name
  choice-id
  (source-kind :local))

(defun initial-unique-constructors ()
  (list (make-unique-constructor-entry
         :name *true-constructor-name*
         :choice-id *bool-type-id*
         :unique-id *true-constructor-unique-id*)
        (make-unique-constructor-entry
         :name *false-constructor-name*
         :choice-id *bool-type-id*
         :unique-id *false-constructor-unique-id*)
        (make-unique-constructor-entry
         :name "Z" :choice-id "std:Nat" :unique-id "std:Nat:ctor:Z")
        (make-unique-constructor-entry
         :name "S" :choice-id "std:Nat" :unique-id "std:Nat:ctor:S")))

(defstruct ensures-contract
  target-id
  companion-id
  group-arities
  span)

(defstruct module-interface
  name
  path
  export-core
  export-type
  (exports nil)
  (interfaces nil)
  (instances nil)
  (unique-constructors nil)
  (lexical-constructors nil)
  (ensures-contracts nil)
  (ffi-manifest nil))

(defun module-fail (code message &key span details)
  (error 'castam-elaboration-error
         :diagnostic
         (make-diagnostic
          :phase :module
          :code code
          :message message
          :span span
          :details details
          :source *diagnostic-source*
          :path *diagnostic-path*)))

(defmacro with-elaboration-state-slots (state bindings &body body)
  (let ((state-var (gensym "STATE"))
        (prepared
          (mapcar (lambda (binding)
                    (list (first binding) (gensym "NEW")
                          (gensym "OLD") (second binding)))
                  bindings)))
    (list 'let
          (list (list state-var state))
          (list 'let
                (mapcar (lambda (item) (list (second item) (fourth item))) prepared)
                (list 'let
                      (mapcar (lambda (item)
                                (list (third item)
                                      (list (first item) state-var)))
                              prepared)
                      (list 'unwind-protect
                            (cons 'progn
                                  (append
                                   (mapcar (lambda (item)
                                             (list 'setf
                                                   (list (first item) state-var)
                                                   (second item)))
                                           prepared)
                                   body))
                            (cons 'setf
                                  (mapcan (lambda (item)
                                            (list (list (first item) state-var)
                                                  (third item)))
                                          prepared))))))))

(defmacro with-elaboration-state-slots* (state bindings &body body)
  (let ((state-var (gensym "STATE")))
    (labels ((wrap (rest)
               (if (null rest)
                   (cons 'progn body)
                   (let* ((accessor (caar rest))
                          (value (cadar rest))
                          (new-var (gensym "NEW"))
                          (old-var (gensym "OLD")))
                     (list 'let
                           (list (list new-var value)
                                 (list old-var (list accessor state-var)))
                           (list 'unwind-protect
                                 (list 'progn
                                       (list 'setf (list accessor state-var) new-var)
                                       (wrap (cdr rest)))
                                 (list 'setf (list accessor state-var) old-var)))))))
      (list 'let
            (list (list state-var state))
            (wrap bindings)))))

(defstruct elaboration-state
  module-name
  (global-env nil)
  (module-imports nil)
  (module-spec-map nil)
  (names nil)
  (definitions nil)
  (pattern-counter 0)
  (choice-counter 0)
  (meta-counter 0)
  (metavariables nil)
  (holes nil)
  (constraints nil)
  (constraint-counter 0)
  (meta-level-counter 1000000)
  (interfaces nil)
  (instances nil)
  (impl-imports nil)
  (instance-counter 0)
  (unique-constructors (initial-unique-constructors))
  (lexical-constructors nil)
  (poisoned-names nil)
  (semantic-occurrences nil)
  (semantic-definitions nil)
  (solving-meta-stack nil)
  (active-nominal-choices nil)
  (current-definition-id nil)
  (current-choice-nominal-id nil)
  (definition-coverage-complete-p t)
  (threaded-token-scope nil)
  (fallback-counter 0)
  (module-effectful-oracle-names nil)
  (module-unrestricted-oracle-names nil)
  (module-total-oracle-functions-p nil)
  (explicit-signature-ids nil)
  (ensures-contracts nil)
  (proof-counter 0))

(defstruct elaboration-state-snapshot
  module-name
  global-env
  module-imports
  module-spec-map
  names
  definitions
  pattern-counter
  choice-counter
  meta-counter
  metavariables
  holes
  constraints
  constraint-counter
  meta-level-counter
  interfaces
  instances
  impl-imports
  instance-counter
  unique-constructors
  lexical-constructors
  poisoned-names
  semantic-occurrences
  semantic-definitions
  explicit-signature-ids
  ensures-contracts
  proof-counter
  meta-cell-states)

(defun capture-elaboration-state (state)
  (make-elaboration-state-snapshot
   :module-name (elaboration-state-module-name state)
   :global-env (elaboration-state-global-env state)
   :module-imports (elaboration-state-module-imports state)
   :module-spec-map (elaboration-state-module-spec-map state)
   :names (elaboration-state-names state)
   :definitions (elaboration-state-definitions state)
   :pattern-counter (elaboration-state-pattern-counter state)
   :choice-counter (elaboration-state-choice-counter state)
   :meta-counter (elaboration-state-meta-counter state)
   :metavariables (elaboration-state-metavariables state)
   :holes (elaboration-state-holes state)
   :constraints (elaboration-state-constraints state)
   :constraint-counter (elaboration-state-constraint-counter state)
   :meta-level-counter (elaboration-state-meta-level-counter state)
   :interfaces (elaboration-state-interfaces state)
   :instances (elaboration-state-instances state)
   :impl-imports (elaboration-state-impl-imports state)
   :instance-counter (elaboration-state-instance-counter state)
   :unique-constructors (elaboration-state-unique-constructors state)
   :lexical-constructors (elaboration-state-lexical-constructors state)
   :poisoned-names (elaboration-state-poisoned-names state)
   :semantic-occurrences (elaboration-state-semantic-occurrences state)
   :semantic-definitions (elaboration-state-semantic-definitions state)
   :explicit-signature-ids (elaboration-state-explicit-signature-ids state)
   :ensures-contracts (elaboration-state-ensures-contracts state)
   :proof-counter (elaboration-state-proof-counter state)
   :meta-cell-states
   (mapcar (lambda (cell)
             (list cell
                   (meta-cell-status cell)
                   (meta-cell-solution-core cell)
                   (meta-cell-solution-value cell)))
           (elaboration-state-metavariables state))))

(defun restore-elaboration-state (state snapshot)
  (setf (elaboration-state-module-name state)
        (elaboration-state-snapshot-module-name snapshot)
        (elaboration-state-global-env state)
        (elaboration-state-snapshot-global-env snapshot)
        (elaboration-state-module-imports state)
        (elaboration-state-snapshot-module-imports snapshot)
        (elaboration-state-module-spec-map state)
        (elaboration-state-snapshot-module-spec-map snapshot)
        (elaboration-state-names state)
        (elaboration-state-snapshot-names snapshot)
        (elaboration-state-definitions state)
        (elaboration-state-snapshot-definitions snapshot)
        (elaboration-state-pattern-counter state)
        (elaboration-state-snapshot-pattern-counter snapshot)
        (elaboration-state-choice-counter state)
        (elaboration-state-snapshot-choice-counter snapshot)
        (elaboration-state-meta-counter state)
        (elaboration-state-snapshot-meta-counter snapshot)
        (elaboration-state-metavariables state)
        (elaboration-state-snapshot-metavariables snapshot)
        (elaboration-state-holes state)
        (elaboration-state-snapshot-holes snapshot)
        (elaboration-state-constraints state)
        (elaboration-state-snapshot-constraints snapshot)
        (elaboration-state-constraint-counter state)
        (elaboration-state-snapshot-constraint-counter snapshot)
        (elaboration-state-meta-level-counter state)
        (elaboration-state-snapshot-meta-level-counter snapshot)
        (elaboration-state-interfaces state)
        (elaboration-state-snapshot-interfaces snapshot)
        (elaboration-state-instances state)
        (elaboration-state-snapshot-instances snapshot)
        (elaboration-state-impl-imports state)
        (elaboration-state-snapshot-impl-imports snapshot)
        (elaboration-state-instance-counter state)
        (elaboration-state-snapshot-instance-counter snapshot)
        (elaboration-state-unique-constructors state)
        (elaboration-state-snapshot-unique-constructors snapshot)
        (elaboration-state-lexical-constructors state)
        (elaboration-state-snapshot-lexical-constructors snapshot)
        (elaboration-state-poisoned-names state)
        (elaboration-state-snapshot-poisoned-names snapshot)
        (elaboration-state-semantic-occurrences state)
        (elaboration-state-snapshot-semantic-occurrences snapshot)
        (elaboration-state-semantic-definitions state)
        (elaboration-state-snapshot-semantic-definitions snapshot)
        (elaboration-state-explicit-signature-ids state)
        (elaboration-state-snapshot-explicit-signature-ids snapshot)
        (elaboration-state-ensures-contracts state)
        (elaboration-state-snapshot-ensures-contracts snapshot)
        (elaboration-state-proof-counter state)
        (elaboration-state-snapshot-proof-counter snapshot))
  (dolist (entry (elaboration-state-snapshot-meta-cell-states snapshot))
    (let ((cell (first entry)))
      (setf (meta-cell-status cell) (second entry)
            (meta-cell-solution-core cell) (third entry)
            (meta-cell-solution-value cell) (fourth entry))))
  state)

(define-condition poisoned-reference (error)
  ((name
    :initarg :name
    :reader poisoned-reference-name))
  (:report
   (lambda (condition stream)
     (format stream "reference to poisoned name ~S"
             (poisoned-reference-name condition)))))

(defun signal-poisoned-reference (name)
  (error 'poisoned-reference :name name))

(defun poisoned-name-p (state name)
  (not (null (member name (elaboration-state-poisoned-names state)
                     :test #'string=))))

(defun mark-names-poisoned (state names)
  (setf (elaboration-state-poisoned-names state)
        (union names (elaboration-state-poisoned-names state)
               :test #'string=))
  state)

(defun unmark-names-poisoned (state names)
  (setf (elaboration-state-poisoned-names state)
        (remove-if (lambda (name) (member name names :test #'string=))
                   (elaboration-state-poisoned-names state)))
  state)

(defun lookup-unique-constructor (state name)
  (find name (elaboration-state-unique-constructors state)
        :key #'unique-constructor-entry-name
        :test #'string=))

(defun lexical-constructor-source-priority (source-kind)
  (ecase source-kind
    (:local 2)
    (:import 1)
    (:prelude 0)))

(defun register-lexical-constructor (state name choice-id &key (source-kind :local))
  (when (and name choice-id)
    (let ((existing
            (find-if (lambda (entry)
                       (and (string= (lexical-constructor-entry-name entry) name)
                            (string= (lexical-constructor-entry-choice-id entry)
                                     choice-id)
                            (eq (lexical-constructor-entry-source-kind entry)
                                source-kind)))
                     (elaboration-state-lexical-constructors state))))
      (or existing
          (let ((entry (make-lexical-constructor-entry
                        :name name
                        :choice-id choice-id
                        :source-kind source-kind)))
            (push entry (elaboration-state-lexical-constructors state))
            entry)))))

(defun register-definition-lexical-constructors (state definition &key (source-kind :local))
  "Register non-unique constructors of a top-level choice definition in STATE."
  (when (and definition
             (not (eq (core-definition-kind definition) :oracle))
             (core-choice-type-expression-p (core-definition-body definition)))
    (let ((choice-id (core-definition-id definition))
          (body (core-definition-body definition)))
      (loop while (core-lam-group-p body)
            do (setf body (core-lam-group-body body)))
      (when (core-choice-p body)
        (dolist (spec (core-choice-constructors body))
          (when (null (core-constructor-spec-unique-id spec))
            (register-lexical-constructor
             state
             (core-constructor-spec-name spec)
             choice-id
             :source-kind source-kind)))))))

(defun lookup-lexical-constructor (state name)
  "Return (values entry ambiguous-choice-ids) for NAME in lexical constructor scope."
  (let ((best-priority -1)
        (candidates nil))
    (dolist (entry (elaboration-state-lexical-constructors state))
      (when (string= (lexical-constructor-entry-name entry) name)
        (let ((priority (lexical-constructor-source-priority
                         (lexical-constructor-entry-source-kind entry))))
          (cond
            ((> priority best-priority)
             (setf best-priority priority
                   candidates (list entry)))
            ((= priority best-priority)
             (unless (find (lexical-constructor-entry-choice-id entry)
                           candidates
                           :key #'lexical-constructor-entry-choice-id
                           :test #'string=)
               (push entry candidates)))))))
    (cond
      ((null candidates) (values nil nil))
      ((null (rest candidates)) (values (first candidates) nil))
      (t (values nil
                 (sort (mapcar #'lexical-constructor-entry-choice-id
                               candidates)
                       #'string<))))))

(defun format-choice-type-display-name (choice-id)
  (let ((colon (position #\: choice-id :from-end t)))
    (if colon
        (subseq choice-id (1+ colon))
        choice-id)))

(defun fail-ambiguous-constructor (name choice-ids node span)
  (let ((display-names (mapcar #'format-choice-type-display-name choice-ids)))
    (elaborate-fail
     :ambiguous-constructor
     (format nil
             "ambiguous constructor ~S (candidates: ~{~A~^, ~}); annotate with `as <Type>` or `let x: <Type> = ...`"
             name display-names)
     node
     :span span
     :details (list :name name :candidates choice-ids))))

(defun name-edit-distance (left right)
  (let* ((left-length (length left))
         (right-length (length right))
         (table (make-array (list (1+ left-length) (1+ right-length))
                            :initial-element 0)))
    (dotimes (index (1+ left-length))
      (setf (aref table index 0) index))
    (dotimes (index (1+ right-length))
      (setf (aref table 0 index) index))
    (loop for left-index from 1 to left-length
          do (loop for right-index from 1 to right-length
                   do (let* ((left-char (char left (1- left-index)))
                             (right-char (char right (1- right-index)))
                             (cost (if (char-equal left-char right-char) 0 1))
                             (value
                               (min (1+ (aref table (1- left-index)
                                              right-index))
                                    (1+ (aref table left-index
                                              (1- right-index)))
                                    (+ (aref table (1- left-index)
                                             (1- right-index))
                                       cost))))
                        (when (and (> left-index 1)
                                   (> right-index 1)
                                   (char-equal left-char
                                               (char right (- right-index 2)))
                                   (char-equal (char left (- left-index 2))
                                               right-char))
                          (setf value
                                (min value
                                     (+ (aref table (- left-index 2)
                                              (- right-index 2))
                                        1))))
                        (setf (aref table left-index right-index)
                              value))))
    (aref table left-length right-length)))

(defun name-suggestion-distance-limit (name)
  (max 1 (min 3 (floor (length name) 3))))

(defun name-suggestion-less-p (left right)
  (let ((left-distance (first left))
        (right-distance (first right))
        (left-rank (second left))
        (right-rank (second right))
        (left-length (third left))
        (right-length (third right)))
    (or (< left-distance right-distance)
        (and (= left-distance right-distance)
             (or (< left-rank right-rank)
                 (and (= left-rank right-rank)
                      (or (< left-length right-length)
                          (and (= left-length right-length)
                               (string< (fourth left) (fourth right))))))))))

(defun unknown-name-suggestions (state context name &key (limit 3))
  (when (>= (length name) 2)
    (let ((seen (make-hash-table :test #'equal))
          (candidates nil))
      (labels ((add-candidate (candidate rank)
                 (when (and candidate
                            (stringp candidate)
                            (plusp (length candidate))
                            (not (string= candidate name))
                            (not (char= (char candidate 0) #\$))
                            (not (gethash candidate seen)))
                   (setf (gethash candidate seen) t)
                   (push (cons candidate rank) candidates))))
        (dolist (binding (kernel-context-bindings context))
          (add-candidate (kernel-binding-name binding) 0))
        (dolist (entry (elaboration-state-names state))
          (add-candidate (car entry) 1))
        (dolist (entry *builtin-type-names*)
          (add-candidate (car entry) 2))
        (dolist (interface (elaboration-state-interfaces state))
          (dolist (method (funcall 'interface-info-methods interface))
            (add-candidate (funcall 'interface-method-name method) 1)))
        (dolist (entry (elaboration-state-unique-constructors state))
          (add-candidate (unique-constructor-entry-name entry) 2))
        (dolist (entry (elaboration-state-lexical-constructors state))
          (let ((ctor-name (lexical-constructor-entry-name entry)))
            (when (lookup-lexical-constructor state ctor-name)
              (add-candidate ctor-name 2)))))
      (let* ((distance-limit (name-suggestion-distance-limit name))
             (scored
               (loop for (candidate . rank) in candidates
                     for distance = (name-edit-distance name candidate)
                     when (<= distance distance-limit)
                       collect (list distance rank
                                     (length candidate) candidate))))
        (mapcar #'fourth
                (subseq (sort scored #'name-suggestion-less-p)
                        0 (min limit (length scored))))))))

(defun register-unique-constructor (state name choice-id unique-id)
  (let ((existing (lookup-unique-constructor state name)))
    (when existing
      (when (and (equal (unique-constructor-entry-choice-id existing) choice-id)
                 (equal (unique-constructor-entry-unique-id existing) unique-id))
        (return-from register-unique-constructor existing))
      (elaborate-fail :duplicate-constructor
                      (format nil
                              "duplicate global unique constructor ~S"
                              name)
                      nil
                      :details (list :name name))))
  (push (make-unique-constructor-entry
         :name name :choice-id choice-id :unique-id unique-id)
        (elaboration-state-unique-constructors state))
  (lookup-unique-constructor state name))

(defun reserved-surface-name-p (name)
  (or (member name *reserved-surface-names* :test #'string=)
      (surface-keyword-name-p name)))

(defun lookup-surface-global (names name)
  (cdr (assoc name names :test #'string=)))

(defun elaborate-context-lookup (context name)
  (let ((context (ensure-kernel-context context)))
    (loop for binding in (kernel-context-bindings context)
          for index from 0
          do (when (and (kernel-binding-name binding)
                        (string= (kernel-binding-name binding) name))
               (return-from elaborate-context-lookup
                 (values index binding))))
    (values nil nil)))

(defun surface-pattern-bound-names (pattern)
  (cond
    ((null pattern)
     nil)
    ((surface-variable-pattern-p pattern)
     (list (surface-variable-pattern-name pattern)))
    ((surface-wildcard-pattern-p pattern)
     nil)
    ((surface-constructor-pattern-p pattern)
     (mapcan #'surface-pattern-bound-names
             (surface-constructor-pattern-arguments pattern)))
    ((surface-named-pattern-p pattern)
     (cons (surface-named-pattern-name pattern)
           (surface-pattern-bound-names
            (surface-named-pattern-pattern pattern))))
    ((surface-record-pattern-p pattern)
     (mapcan (lambda (entry)
               (surface-pattern-bound-names
                (surface-record-pattern-entry-pattern entry)))
             (surface-record-pattern-entries pattern)))
    ((surface-open-pattern-p pattern)
     (let ((name (surface-open-pattern-name pattern)))
       (when name
         (list name))))
    (t nil)))
