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

(defun kernel-make-lazy-value (global-env context term &key name span)
  (let ((context (ensure-kernel-context context)))
    (make-sem-cell
     :name name
     :state :uninitialized
     :body term
     :env (kernel-env-for-context context)
     :global-env global-env
     :span span)))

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
              :multiplicity :erased
              :visibility :explicit))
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
                              :multiplicity :erased
                              :visibility :explicit))
              :result
              (make-core-pi-group
               :binders (list (make-core-binder
                               :name "s"
                               :type (make-core-var :index 0)
                               :multiplicity :erased
                               :visibility :explicit))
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
                        :nominal-id "std:Nat")))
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
  (cond
    ((null levels) (make-sem-level-zero))
    ((some #'sem-level-has-omega-p levels) (make-sem-level-omega))
    (t (reduce #'simplify-sem-level-max (rest levels)
               :initial-value (first levels)))))

(defun kernel-context-definition-allowed-p (allowed id)
  (cond
    ((null allowed) nil)
    ((stringp allowed) (string= id allowed))
    ((consp allowed) (not (null (member id allowed :test #'string=))))
    (t nil)))

(defun core-term-visit-globals (term visitor)
  (core-visit-term
   term
   (lambda (node depth)
     (declare (ignore depth))
     (when (core-global-p node)
       (funcall visitor (core-global-id node))))))

(defun kernel-resolve-projected-global-id (node global-env)
  (when (core-projection-p node)
    (let ((val (ignore-errors (eval-core node nil global-env))))
      (when (and val
                 (sem-neutral-p val)
                 (null (sem-neutral-spine val))
                 (eq (sem-neutral-head-kind (sem-neutral-head val)) :global))
        (sem-neutral-head-value (sem-neutral-head val))))))

(defun kernel-check-type-term-globals (term global-env &optional allowed-id)
  (when global-env
    (let ((checked (make-hash-table :test #'equal)))
      (flet ((check-id (id)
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
                        :id id)))))))
        (core-visit-term
         term
         (lambda (node depth)
           (declare (ignore depth))
           (cond
             ((core-global-p node)
              (check-id (core-global-id node)))
             ((core-projection-p node)
              (let ((resolved (kernel-resolve-projected-global-id
                               node global-env)))
                (when resolved
                  (check-id resolved))))))))))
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

