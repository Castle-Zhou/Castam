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
  span)

(defstruct kernel-context
  (bindings nil)
  (depth 0))

(defstruct checked-program
  definitions
  global-env)

(defun empty-kernel-context ()
  (make-kernel-context))

(defun ensure-kernel-context (context)
  (if (kernel-context-p context)
      context
      (make-kernel-context)))

(defun kernel-context-extend (context name type
                              &key
                                (multiplicity :default)
                                (visibility :explicit)
                                (relevance :runtime)
                                definition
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
            :span span)
           (kernel-context-bindings context))
     :depth (1+ (kernel-context-depth context)))))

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
    (core-if (core-if-span term))
    (core-pi-group (core-pi-group-span term))
    (core-lam-group (core-lam-group-span term))
    (core-app-group (core-app-group-span term))
    (core-record-type (core-record-type-span term))
    (core-record-value (core-record-value-span term))
    (core-projection (core-projection-span term))
    (core-let (core-let-span term))
    (t nil)))

(defparameter *kernel-default-float-format* 'double-float)

(defun standard-core-environment ()
  (flet ((global (id)
           (make-core-global :id id))
         (definition (id kind signature body)
           (make-core-definition
            :id id
            :kind kind
            :signature signature
            :body body
            :total-p t
            :pure-p t)))
    (let* ((type-zero (make-core-universe :level (global "std:Z")))
           (nat (global "std:Nat"))
           (bool (global "std:Bool"))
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
           (empty-record (make-core-record-type :fields nil))
           (true-value (make-core-literal :kind :boolean :value t))
           (false-value (make-core-literal :kind :boolean :value nil)))
      (list
       (cons "std:Nat" (definition "std:Nat" :oracle type-zero nil))
       (cons "std:Int" (definition "std:Int" :oracle type-zero nil))
       (cons "std:Float" (definition "std:Float" :oracle type-zero nil))
       (cons "std:String" (definition "std:String" :oracle type-zero nil))
       (cons "std:Bool" (definition "std:Bool" :oracle type-zero nil))
       (cons "std:Unit" (definition "std:Unit" :alias type-zero empty-record))
       (cons "std:Z" (definition "std:Z" :oracle nat nil))
       (cons "std:S" (definition "std:S" :oracle s-type nil))
       (cons "std:max" (definition "std:max" :oracle max-type nil))
       (cons "std:True" (definition "std:True" :alias bool true-value))
       (cons "std:False" (definition "std:False" :alias bool false-value))))))

(defun kernel-primitive-type (global-env id)
  (eval-core (make-core-global :id id) nil global-env))

(defun kernel-level-max-list (levels)
  (if (null levels)
      (make-sem-level-zero)
      (reduce #'make-sem-level-max (rest levels)
              :initial-value (first levels))))

(defun kernel-require-universe (type term)
  (unless (sem-universe-p type)
    (kernel-error :not-a-type
                  "expected a term of a universe type"
                  :span (core-term-span term)
                  :term term
                  :actual type
                  :reason :not-a-type))
  type)

(defun kernel-check-compatible (actual expected term)
  (multiple-value-bind (ok reason)
      (type-compatible actual expected)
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
  (let ((kind (core-literal-kind term))
        (value (core-literal-value term)))
    (case kind
      (:integer
       (unless (integerp value)
         (kernel-error :invalid-literal
                       "integer literal must hold an integer"
                       :span (core-literal-span term)
                       :term term))
       "std:Int")
      (:float
       (unless (floatp value)
         (kernel-error :invalid-literal
                       "float literal must hold a float"
                       :span (core-literal-span term)
                       :term term))
       "std:Float")
      (:string
       (unless (stringp value)
         (kernel-error :invalid-literal
                       "string literal must hold a string"
                       :span (core-literal-span term)
                       :term term))
       "std:String")
      (:boolean
       (unless (or (eq value t) (eq value nil))
         (kernel-error :invalid-literal
                       "boolean literal must hold T or NIL"
                       :span (core-literal-span term)
                       :term term))
       "std:Bool")
      (otherwise
       (kernel-error :invalid-literal
                     (format nil "unknown literal kind ~S" kind)
                     :span (core-literal-span term)
                     :term term)))))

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
          (kernel-require-universe universe-type binder-type)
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
    (let* ((result (core-pi-group-result term))
           (result-type (infer-core-term global-env cur result)))
      (kernel-require-universe result-type result)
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
          (kernel-require-universe universe-type binder-type))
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
          (kernel-require-universe universe-type field-type)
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
         (object-type (infer-core-term global-env context object-term))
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

(defun kernel-infer-let (global-env context term)
  (let* ((binder (core-let-binder term))
         (binder-type-term (core-binder-type binder)))
    (unless binder-type-term
      (kernel-error :missing-binder-type
                    "let binder has no type"
                    :span (core-binder-span binder)
                    :term term))
    (let ((universe-type (infer-core-term global-env context binder-type-term)))
      (kernel-require-universe universe-type binder-type-term))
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

(defun kernel-infer-if (global-env context term)
  (let ((condition-term (core-if-condition term))
        (then-term (core-if-then term))
        (else-term (core-if-else term)))
    (check-core-term global-env context condition-term
                     (kernel-primitive-type global-env "std:Bool"))
    (let ((then-type (infer-core-term global-env context then-term))
          (else-type (infer-core-term global-env context else-term)))
      (multiple-value-bind (ok reason)
          (convert-type then-type else-type)
        (unless ok
          (kernel-error :branch-type-mismatch
                        "conditional branches have different types"
                        :span (core-if-span term)
                        :term term
                        :expected then-type
                        :actual else-type
                        :reason reason)))
      then-type)))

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
      (core-if
       (kernel-infer-if global-env context term)))))

(defun kernel-binder-metadata-equal-p (left right)
  (and (equal (core-binder-multiplicity left)
              (core-binder-multiplicity right))
       (equal (core-binder-visibility left)
              (core-binder-visibility right))
       (equal (core-binder-relevance left)
              (core-binder-relevance right))))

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
                   (kernel-require-universe universe-type binder-type))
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

(defun kernel-check-if (global-env context term expected-type)
  (check-core-term global-env context
                   (core-if-condition term)
                   (kernel-primitive-type global-env "std:Bool"))
  (check-core-term global-env context
                   (core-if-then term)
                   expected-type)
  (check-core-term global-env context
                   (core-if-else term)
                   expected-type)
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
      (kernel-require-universe universe-type binder-type-term))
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
              term)
             term)))
      ((core-record-value-p term)
       (if (sem-record-type-p expected-type)
           (kernel-check-record-value global-env context term expected-type)
           (progn
             (kernel-check-compatible
              (infer-core-term global-env context term)
              expected-type
              term)
             term)))
      ((core-if-p term)
       (kernel-check-if global-env context term expected-type))
      ((core-let-p term)
       (kernel-check-let global-env context term expected-type))
      (t
       (kernel-check-compatible
        (infer-core-term global-env context term)
        expected-type
        term)
       term))))

(defun kernel-copy-neutral-frame (frame target replacement)
  (cond
    ((sem-neutral-app-p frame)
     (make-sem-neutral-app
      :arguments
      (mapcar (lambda (argument)
                (kernel-subst-semantic argument target replacement))
              (sem-neutral-app-arguments frame))))
    (t
     frame)))

(defun kernel-subst-level (level target replacement)
  (cond
    ((sem-level-zero-p level) level)
    ((sem-level-succ-p level)
     (make-sem-level-succ
      (kernel-subst-level
       (sem-level-succ-argument level) target replacement)))
    ((sem-level-max-p level)
     (make-sem-level-max
      (kernel-subst-level
       (sem-level-max-left level) target replacement)
      (kernel-subst-level
       (sem-level-max-right level) target replacement)))
    ((sem-level-neutral-p level)
     (semantic-value->level
      (kernel-subst-semantic
       (sem-level-neutral-value level) target replacement)))
    (t level)))

(defun kernel-subst-environment (env target replacement)
  (mapcar (lambda (value)
            (kernel-subst-semantic value target replacement))
          env))

(defun kernel-subst-semantic (value target replacement)
  (cond
    ((sem-universe-p value)
     (let ((copy (copy-sem-universe value)))
       (setf (sem-universe-level copy)
             (kernel-subst-level
              (sem-universe-level value) target replacement))
       copy))
    ((sem-pi-group-p value)
     (let ((copy (copy-sem-pi-group value)))
       (setf (sem-pi-group-env copy)
             (kernel-subst-environment
              (sem-pi-group-env value) target replacement))
       copy))
    ((sem-record-type-p value)
     (let ((copy (copy-sem-record-type value)))
       (setf (sem-record-type-env copy)
             (kernel-subst-environment
              (sem-record-type-env value) target replacement))
       copy))
    ((sem-lam-group-p value)
     (let ((copy (copy-sem-lam-group value)))
       (setf (sem-lam-group-env copy)
             (kernel-subst-environment
              (sem-lam-group-env value) target replacement))
       copy))
    ((sem-record-value-p value)
     (make-sem-record-value
      :entries
      (mapcar (lambda (entry)
                (make-sem-record-entry
                 :name (sem-record-entry-name entry)
                 :value (kernel-subst-semantic
                         (sem-record-entry-value entry)
                         target replacement)
                 :span (sem-record-entry-span entry)))
              (sem-record-value-entries value))
      :term (sem-record-value-term value)
      :span (sem-record-value-span value)))
    ((sem-literal-p value)
     value)
    ((sem-blocked-if-p value)
     (make-sem-blocked-if
      :condition (kernel-subst-semantic
                  (sem-blocked-if-condition value) target replacement)
      :then (kernel-subst-semantic
             (sem-blocked-if-then value) target replacement)
      :else (kernel-subst-semantic
             (sem-blocked-if-else value) target replacement)
      :span (sem-blocked-if-span value)))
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
                         (mapcar (lambda (argument)
                                   (kernel-subst-semantic
                                    argument target replacement))
                                 (sem-neutral-app-arguments frame)))))
                 ((sem-neutral-projection-p frame)
                  (setf result
                        (project-semantic-record
                         result
                         (sem-neutral-projection-key frame)))))))
           (make-sem-neutral
            :head head
            :spine (mapcar (lambda (frame)
                             (kernel-copy-neutral-frame
                              frame target replacement))
                           spine)))))
    ((or (sem-level-zero-p value)
         (sem-level-succ-p value)
         (sem-level-max-p value)
         (sem-level-neutral-p value))
     (kernel-subst-level value target replacement))
    (t value)))

(defun check-core-definition (global-env definition)
  (let* ((id (core-definition-id definition))
         (kind (core-definition-kind definition))
         (span (core-definition-span definition)))
    (unless (and (stringp id) (plusp (length id)))
      (kernel-error :invalid-definition
                    "definition id must be a non-empty string"
                    :span span
                    :id id))
    (unless (member kind '(:alias :function))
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
      (let ((signature-type
              (infer-core-term global-env context signature)))
        (kernel-require-universe signature-type signature))
      (let ((body (core-definition-body definition)))
        (unless body
          (kernel-error :missing-body
                        "definition has no body"
                        :span span
                        :id id))
        (let ((declared-type (eval-core signature nil global-env)))
          (check-core-term global-env context body declared-type))))
    definition))

(defun check-core-program (global-env definitions)
  (let ((env global-env)
        (checked nil))
    (dolist (definition definitions)
      (let ((id (core-definition-id definition)))
        (when (lookup-core-definition env id)
          (kernel-error :duplicate-definition
                        (format nil "duplicate definition ~S" id)
                        :span (core-definition-span definition)
                        :id id))
        (let ((checked-definition
                (check-core-definition env definition)))
          (handler-case
              (setf env
                    (register-core-definition env checked-definition))
            (core-definition-error (condition)
              (kernel-error :duplicate-definition
                            (core-definition-error-message condition)
                            :span (core-definition-span definition)
                            :id id)))
          (push checked-definition checked))))
    (make-checked-program
     :definitions (nreverse checked)
     :global-env env)))
