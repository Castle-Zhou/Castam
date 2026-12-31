(in-package #:castam)

(define-condition erasure-error (error)
  ((code :initarg :code :reader erasure-error-code)
   (message :initarg :message :reader erasure-error-message)
   (span :initarg :span :initform nil :reader erasure-error-span)
   (term :initarg :term :initform nil :reader erasure-error-term))
  (:report (lambda (condition stream)
             (format stream "Erasure error (~A): ~A"
                     (erasure-error-code condition)
                     (erasure-error-message condition)))))

(defun erasure-error (code message &key span term)
  (error 'erasure-error
         :code code
         :message message
         :span span
         :term term))

(defstruct erased-var
  index
  span)

(defstruct erased-global
  id
  span)

(defstruct erased-literal
  kind
  value
  span)

(defstruct erased-runtime-value
  value)

(defstruct erased-lam
  params
  body
  span
  (name nil)
  (module nil)
  (wf-step-p nil)
  (implicit-wrapper-p nil))

(defstruct erased-app
  function
  arguments
  span)

(defstruct erased-record-value
  entries
  span)

(defstruct erased-projection
  object
  slot
  key
  span)

(defstruct erased-let
  binder
  value
  body
  span
  (release-p nil))

(defstruct erased-release
  index
  body
  span)

(defstruct erased-constructor
  tag
  name
  unique-id
  arguments
  span)

(defstruct erased-case-alternative
  tag
  constructor-name
  constructor-unique-id
  binders
  body
  span)

(defstruct erased-case
  scrutinee
  alternatives
  span)

(defstruct erased-rec-entry
  name
  body
  span)

(defstruct erased-rec-group
  entries
  span)

(defstruct erased-wf-rec
  step
  indices
  span
  (name nil)
  (module nil))

(defstruct erased-definition
  id
  body)

(defstruct erased-program
  definitions
  (oracles nil)
  (module-sources nil))

(defstruct erase-context
  (kernel-context (empty-kernel-context))
  (erased-flags nil)
  (owner-id nil)
  (owner-module nil)
  (top-level-p nil))

(defun runtime-module-from-id (id)
  (when (stringp id)
    (let* ((ctor-pos (search ":ctor:" id :from-end t))
           (ctor-base (when (and ctor-pos
                                 (not (position #\: id :start (+ ctor-pos 6))))
                        (subseq id 0 ctor-pos)))
           (base (if (and ctor-base (position #\: ctor-base :from-end t))
                     ctor-base
                     id))
           (colon (position #\: base :from-end t)))
      (when (and colon (plusp colon))
        (subseq base 0 colon)))))

(defun erase-short-type-name (term)
  (typecase term
    (core-global
     (let* ((id (core-global-id term))
            (colon (position #\: id :from-end t)))
       (if colon (subseq id (1+ colon)) id)))
    (core-var "_")
    (core-app-group
     (format nil "~A(~{~A~^, ~})"
             (erase-short-type-name (core-app-group-function term))
             (mapcar #'erase-short-type-name (core-app-group-arguments term))))
    (t "_")))

(defun erase-display-owner-id (definition)
  (let ((id (core-definition-id definition)))
    (if (and (stringp id) (search ":$instance" id))
        (let ((sig (core-definition-signature definition)))
          (loop while (core-pi-group-p sig)
                do (setf sig (core-pi-group-result sig)))
          (if (core-app-group-p sig)
              (erase-short-type-name sig)
              id))
        id)))

(defun erase-context-with-owner (context owner-id &key (top-level-p nil)
                                                    (owner-module nil owner-module-p))
  (make-erase-context
   :kernel-context (erase-context-kernel-context context)
   :erased-flags (erase-context-erased-flags context)
   :owner-id owner-id
   :owner-module (if owner-module-p
                     owner-module
                     (or (erase-context-owner-module context)
                         (runtime-module-from-id owner-id)))
   :top-level-p top-level-p))

(defun erase-context-depth (context)
  (kernel-context-depth (erase-context-kernel-context context)))

(defun erase-context-env (context)
  (kernel-env-for-depth (erase-context-depth context)))

(declaim (ftype (function (t t t t) t) erase-check)
         (ftype (function (t t t) t) erase-infer))

(defun erase-kernel-extend (context binder domain erased-p
                            &key definition)
  (let* ((kernel-context (erase-context-kernel-context context))
         (new-kernel-context
           (kernel-context-extend
            kernel-context
            (core-binder-name binder)
            domain
            :multiplicity (if erased-p
                              :erased
                              (core-binder-multiplicity binder))
            :visibility (core-binder-visibility binder)
            :definition definition
            :span (core-binder-span binder))))
    (make-erase-context
     :kernel-context new-kernel-context
     :erased-flags (cons erased-p
                         (erase-context-erased-flags context))
     :owner-id (erase-context-owner-id context)
     :owner-module (erase-context-owner-module context)
     :top-level-p (erase-context-top-level-p context))))

(defun core-binder-erased-p (binder &optional domain)
  (or (eq (core-binder-multiplicity binder) :erased)
      (and (core-binder-type binder)
           (core-universe-p (core-binder-type binder)))
      (and domain (type-level-signature-p domain))))

(defun core-field-erased-p (field &optional domain)
  (or (eq (core-field-multiplicity field) :erased)
      (and (core-field-type field)
           (core-universe-p (core-field-type field)))
      (and domain (type-level-signature-p domain))))

(defun constructor-payload-erased-p (binder payload-type spec index)
  (or (>= index (core-constructor-spec-runtime-arity spec))
      (core-binder-erased-p binder payload-type)
      (eq (effective-constructor-payload-multiplicity
           payload-type
           (core-constructor-payload-multiplicity spec index))
          :erased)
      (mc-erased-type-p payload-type)))

(defun erase-variable-index (context index term)
  (let ((flags (erase-context-erased-flags context)))
    (unless (and (integerp index)
                 (>= index 0)
                 (< index (length flags)))
      (erasure-error :invalid-variable
                     "erased variable index is out of range"
                     :span (core-var-span term)
                     :term term))
    (when (nth index flags)
      (erasure-error :erased-variable-reference
                     "runtime term references an erased binder"
                     :span (core-var-span term)
                     :term term))
    (let ((runtime-index 0))
      (loop for flag in (subseq flags 0 index)
            do (unless flag (incf runtime-index)))
      runtime-index)))

(defun erasure-uninhabited-result-p (type)
  (let ((type (force-semantic-value type)))
    (or (sem-universe-p type)
        (sem-equal-type-p type)
        (sem-acc-type-p type)
        (and (sem-choice-type-p type)
             (null (sem-choice-constructor-specs type))))))

(defun erase-release-needed-p (binder body target-index)
  (and (member (core-binder-multiplicity binder)
               '(:linear :affine) :test #'eq)
       (not (core-term-target-var-occurs-p
             body (list target-index) 0))))

(defun erase-lambda-check (context term expected-type global-env)
  (let* ((lambda-binders (core-lam-group-binders term))
         (expected-binders
           (core-pi-group-binders (sem-pi-group-term expected-type)))
         (cur context)
         (prior-values nil)
         (runtime-params nil)
         (binder-entries nil))
    (unless (= (length lambda-binders) (length expected-binders))
      (erasure-error :internal-invariant
                     "lambda arity mismatch during erasure"
                     :span (core-lam-group-span term)
                     :term term))
    (loop for binder in lambda-binders
          do
             (let* ((old-depth (erase-context-depth cur))
                    (domain (instantiate-pi-domain
                             expected-type prior-values))
                    (erased-p (core-binder-erased-p binder domain)))
               (push (cons erased-p binder) binder-entries)
               (unless erased-p
                 (push (core-binder-name binder) runtime-params))
               (setf cur (erase-kernel-extend cur binder domain erased-p))
               (setf prior-values
                     (append prior-values
                             (list (make-sem-neutral-var old-depth))))))
    (let* ((result-type
             (instantiate-pi-result expected-type prior-values))
           (ordered-params (nreverse runtime-params))
           (implicit-wrapper-p
             (and (null ordered-params) (plusp (length lambda-binders))))
           (owner-id (erase-context-owner-id context))
           (top-level-p (erase-context-top-level-p context))
           (lam-name
             (cond
               ((and top-level-p owner-id) owner-id)
               (owner-id (format nil "<lambda in ~A>" owner-id))
               (t "<lambda>")))
           (lam-module (or (erase-context-owner-module context)
                           (runtime-module-from-id owner-id)))
           (body-context
             (erase-context-with-owner cur owner-id
                                       :top-level-p implicit-wrapper-p))
           (erased-body
             (if (erasure-uninhabited-result-p result-type)
                 (make-erased-literal
                  :kind :integer
                  :value 0
                  :span (core-lam-group-span term))
                 (erase-check body-context (core-lam-group-body term)
                              result-type global-env)))
           (entries (nreverse binder-entries))
           (binder-count (length entries)))
      (loop for entry in entries
            for position from 0
            do (let ((erased-p (car entry))
                     (binder (cdr entry)))
                 (when (and (not erased-p)
                            (erase-release-needed-p
                             binder
                             (core-lam-group-body term)
                             (- binder-count 1 position)))
                   (let ((runtime-index
                           (count-if (lambda (later)
                                       (not (car later)))
                                     (subseq entries (1+ position)))))
                     (setf erased-body
                           (make-erased-release
                            :index runtime-index
                            :body erased-body
                            :span (or (core-binder-span binder)
                                      (core-lam-group-span term))))))))
      (make-erased-lam
       :params ordered-params
       :body erased-body
       :span (core-lam-group-span term)
       :name lam-name
       :module lam-module
       :implicit-wrapper-p implicit-wrapper-p))))

(defun erase-record-value-check (context term expected-type global-env)
  (let* ((fields
           (core-record-type-fields
            (sem-record-type-term expected-type)))
         (entries (core-record-value-entries term))
         (env (erase-context-env context)))
    (unless (= (length fields) (length entries))
      (erasure-error :internal-invariant
                     "record value field count mismatch during erasure"
                     :span (core-record-value-span term)
                     :term term))
    (let ((prior-values nil)
          (erased-entries nil))
      (loop for field in fields
            for entry in entries
            for index from 0
            do
               (let* ((field-type
                        (instantiate-record-field-type
                         expected-type index prior-values))
                      (entry-term (core-record-entry-value entry))
                      (erased-p (core-field-erased-p field field-type)))
                 (setf prior-values
                       (append prior-values
                               (list (eval-core entry-term env global-env))))
                 (unless erased-p
                   (let* ((owner-id (erase-context-owner-id context))
                          (field-name (core-field-name field))
                          (field-owner
                            (if (and owner-id field-name)
                                (format nil "~A.~A" owner-id field-name)
                                owner-id))
                          (field-context
                            (erase-context-with-owner
                             context field-owner
                             :top-level-p (and (erase-context-top-level-p context)
                                               field-name t))))
                     (push (erase-check field-context entry-term
                                        field-type global-env)
                           erased-entries)))))
      (make-erased-record-value
       :entries (nreverse erased-entries)
       :span (core-record-value-span term)))))

(defun record-type-runtime-field-info (record-type index)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (prior-values nil)
         (slot 0))
    (loop for field in fields
          for field-index from 0
          do (let ((field-type
                     (instantiate-record-field-type
                      record-type field-index prior-values)))
               (when (= field-index index)
                 (return-from record-type-runtime-field-info
                   (values slot field-type)))
               (unless (core-field-erased-p field field-type)
                 (incf slot))
               (setf prior-values
                     (append prior-values
                             (list (make-sem-neutral-var
                                    (+ 100000000 field-index)))))))))

(defun erase-projection-infer (context term global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (object-term (core-projection-object term))
         (key (core-projection-key term))
         (object-type
           (infer-core-term global-env kernel-context object-term))
         (unwrapped-type (unwrap-semantic-newtype object-type)))
    (unless (sem-record-type-p unwrapped-type)
      (erasure-error :internal-invariant
                     "projection object does not have a record type"
                     :span (core-projection-span term)
                     :term term))
    (let* ((fields
             (core-record-type-fields
              (sem-record-type-term unwrapped-type)))
           (index (position key fields
                            :key #'core-field-name
                            :test #'equal)))
      (unless index
        (erasure-error :internal-invariant
                       "projection field is missing from record type"
                       :span (core-projection-span term)
                       :term term))
      (multiple-value-bind (slot field-type)
          (record-type-runtime-field-info unwrapped-type index)
        (when (core-field-erased-p (nth index fields) field-type)
          (erasure-error :erased-field-projection
                         (format nil "runtime projection of erased field ~S" key)
                         :span (core-projection-span term)
                         :term term))
        (make-erased-projection
         :object (erase-check context object-term
                              object-type global-env)
         :slot slot
         :key key
         :span (core-projection-span term))))))

(defun erase-app-infer (context term global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (function-term (core-app-group-function term))
         (function-type
           (infer-core-term global-env kernel-context function-term)))
    (unless (sem-pi-group-p function-type)
      (erasure-error :internal-invariant
                     "application function does not have a PiGroup type"
                     :span (core-app-group-span term)
                     :term term))
    (let* ((binders
             (core-pi-group-binders (sem-pi-group-term function-type)))
           (arguments (core-app-group-arguments term)))
      (unless (= (length binders) (length arguments))
        (erasure-error :internal-invariant
                       "application arity mismatch during erasure"
                       :span (core-app-group-span term)
                       :term term))
      (let ((erased-function
              (erase-check context function-term
                           function-type global-env))
            (prior-values nil)
            (erased-arguments nil))
        (loop for binder-cell on binders
              for binder = (car binder-cell)
              for argument in arguments
              do
                 (let* ((domain
                          (instantiate-pi-domain
                           function-type prior-values))
                        (erased-p (core-binder-erased-p binder domain)))
                   (unless erased-p
                     (push (erase-check context argument
                                        domain global-env)
                           erased-arguments))
                   (when (cdr binder-cell)
                     (setf prior-values
                           (append prior-values
                                   (list (kernel-make-lazy-value
                                          global-env kernel-context argument)))))))
        (make-erased-app
         :function erased-function
         :arguments (nreverse erased-arguments)
         :span (core-app-group-span term))))))

(defun erase-let-parts (context term global-env)
  (let* ((binder (core-let-binder term))
         (kernel-context (erase-context-kernel-context context))
         (binder-type-term (core-binder-type binder))
         (domain (kernel-evaluate-type
                  global-env
                  kernel-context
                  binder-type-term))
         (value-definition
           (kernel-make-lazy-value
            global-env
            kernel-context
            (core-let-value term)
            :name (core-binder-name binder)
            :span (core-binder-span binder))))
    (values binder domain
            (or (core-binder-erased-p binder domain)
                (mc-erased-type-p domain))
            value-definition)))

(defun erase-let-infer (context term global-env)
  (multiple-value-bind (binder domain erased-p value-definition)
      (erase-let-parts context term global-env)
    (let ((inner-context
            (erase-kernel-extend context binder domain erased-p
                                 :definition value-definition)))
      (if erased-p
          (erase-infer inner-context
                       (core-let-body term)
                       global-env)
          (let ((erased-value
                  (erase-check context (core-let-value term)
                               domain global-env))
                (erased-body
                  (erase-infer inner-context
                               (core-let-body term)
                               global-env)))
            (make-erased-let
             :binder (core-binder-name binder)
             :value erased-value
             :body erased-body
             :span (core-let-span term)
             :release-p (erase-release-needed-p
                         binder (core-let-body term) 0)))))))

(defun erase-let-check (context term expected-type global-env)
  (multiple-value-bind (binder domain erased-p value-definition)
      (erase-let-parts context term global-env)
    (let ((inner-context
            (erase-kernel-extend context binder domain erased-p
                                 :definition value-definition)))
      (if erased-p
          (erase-check inner-context
                       (core-let-body term)
                       expected-type global-env)
          (let ((erased-value
                  (erase-check context (core-let-value term)
                               domain global-env))
                (erased-body
                  (erase-check inner-context
                               (core-let-body term)
                               expected-type global-env)))
            (make-erased-let
             :binder (core-binder-name binder)
             :value erased-value
             :body erased-body
             :span (core-let-span term)
             :release-p (erase-release-needed-p
                         binder (core-let-body term) 0)))))))

(defun erase-choice-constructor-tag (choice spec)
  (let ((unique-id (core-constructor-spec-unique-id spec)))
    (cond
      (unique-id unique-id)
      ((= 1 (length (sem-choice-constructor-specs choice))) nil)
      (t
       (position (core-constructor-spec-name spec)
                 (sort (mapcar #'core-constructor-spec-name
                               (sem-choice-constructor-specs choice))
                       #'string<)
                 :test #'string=)))))

(defun erase-constructor-infer (context term global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (owner-term (core-constructor-owner term))
         (type (if owner-term
                   (kernel-evaluate-type global-env kernel-context owner-term)
                   (infer-core-term global-env kernel-context term)))
         (choice (kernel-resolve-choice-value global-env type)))
    (unless choice
      (erasure-error :internal-invariant
                     "constructor type is not a choice"
                     :span (core-constructor-span term)
                     :term term))
    (let* ((name (core-constructor-name term))
           (unique-id (core-constructor-unique-id term))
           (spec (find-choice-constructor-spec-by-key
                  choice name unique-id)))
      (unless spec
        (erasure-error :internal-invariant
                       "constructor is missing from choice"
                       :span (core-constructor-span term)
                       :term term))
      (let* ((payload-types (eval-choice-payload-types choice spec))
             (arguments (core-constructor-arguments term))
             (erased-arguments nil))
        (loop for argument in arguments
              for payload-type in payload-types
              for index from 0
              do (unless (eq (effective-constructor-payload-multiplicity
                              payload-type
                              (core-constructor-payload-multiplicity
                               spec index))
                             :erased)
                   (push (erase-check context argument
                                      payload-type global-env)
                         erased-arguments)))
        (let ((args (nreverse erased-arguments))
              (span (core-constructor-span term)))
          (cond
            ((and (equal unique-id "std:Nat:ctor:Z") (null args))
             (make-erased-literal :kind :nat :value 0 :span span))
            ((and (equal unique-id "std:Nat:ctor:S")
                  (= 1 (length args))
                  (erased-literal-p (first args))
                  (eq (erased-literal-kind (first args)) :nat))
             (make-erased-literal
              :kind :nat
              :value (1+ (erased-literal-value (first args)))
              :span span))
            ((and (equal unique-id "std:Fin:ctor:FZ") (null args))
             (make-erased-literal :kind :fin :value 0 :span span))
            ((and (equal unique-id "std:Fin:ctor:FS")
                  (= 1 (length args))
                  (erased-literal-p (first args))
                  (eq (erased-literal-kind (first args)) :fin))
             (make-erased-literal
              :kind :fin
              :value (1+ (erased-literal-value (first args)))
              :span span))
            (t
             (make-erased-constructor
              :tag (erase-choice-constructor-tag choice spec)
              :name name
              :unique-id unique-id
              :arguments args
              :span span))))))))

(defun erase-case-refine-branch-context
    (context term scrutinee choice spec binders payload-types span global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (depth (kernel-context-depth kernel-context))
         (scrutinee-value
           (handler-case
               (kernel-evaluate-type global-env kernel-context scrutinee)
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
         (runtime-arity (length payload-types))
         (all-payload-types
           (if (core-constructor-spec-proof-binders spec)
               (append payload-types
                       (eval-choice-proof-types
                        choice spec
                        (subseq arguments 0 runtime-arity)
                        (subseq arguments runtime-arity)))
               payload-types))
         (extended context))
    (loop for binder in binders
          for payload-type in all-payload-types
          for argument in arguments
          for index from 0
          do (let ((erased-p
                     (constructor-payload-erased-p
                      binder payload-type spec index)))
               (setf extended
                     (erase-kernel-extend
                      extended binder payload-type erased-p
                      :definition (when matched-value argument)))))
    (let* ((constructor-value
             (if matched-value
                 scrutinee-value
                 (make-sem-constructor
                  :owner choice
                  :owner-term nil
                  :name (core-constructor-spec-name spec)
                  :unique-id (core-constructor-spec-unique-id spec)
                  :arguments arguments
                  :term nil
                  :span span)))
           (target-level
             (when (core-var-p scrutinee)
               (- depth 1 (core-var-index scrutinee))))
           (new-kernel-context
             (erase-context-kernel-context extended)))
      (when (and (integerp target-level) (>= target-level 0))
        (setf new-kernel-context
              (kernel-refine-context new-kernel-context
                                     target-level constructor-value))
        (setf extended
              (make-erase-context
               :kernel-context new-kernel-context
               :erased-flags (erase-context-erased-flags extended)
               :owner-id (erase-context-owner-id extended)
               :owner-module (erase-context-owner-module extended)
               :top-level-p nil)))
      (let* ((motive-term (core-case-motive term))
             (branch-result-type
               (if motive-term
                   (let ((motive-value
                           (kernel-evaluate-type global-env kernel-context
                                                 motive-term)))
                     (apply-semantic-function motive-value
                                              (list constructor-value)))
                   (let ((result-term (core-case-result-type term)))
                     (when result-term
                       (kernel-evaluate-type global-env kernel-context
                                             result-term))))))
        (values extended constructor-value branch-result-type)))))

(defun erase-family-case-alternative
    (context term family-info result-type motive-value alternative global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (depth (kernel-context-depth kernel-context))
         (name (core-case-alternative-constructor-name alternative))
         (unique-id (core-case-alternative-constructor-unique-id alternative))
         (binders (core-case-alternative-binders alternative))
         (index-binders (core-case-alternative-index-binders alternative))
         (bc (length index-binders))
         (plan (family-case-branch-plan family-info name unique-id depth)))
    (unless plan
      (erasure-error :internal-invariant
                     "family case alternative constructor is missing"
                     :span (core-case-alternative-span alternative) :term alternative))
    (multiple-value-bind (status context-substitutions all-substs index-values)
        (family-case-unify-branch plan (core-family-info-spine-args family-info) depth)
      (declare (ignore index-values))
      (when (or (eq status :impossible)
                (core-case-alternative-impossible-p alternative))
        (erasure-error :internal-invariant
                       "impossible family case alternative reached erasure"
                       :span (core-case-alternative-span alternative)
                       :term alternative))
      (let* ((branch-choice
               (family-apply-substs (core-family-branch-plan-choice-type plan)
                                    all-substs))
             (spec (core-family-branch-plan-spec plan))
             (payload-types (family-case-plan-payload-types plan all-substs))
             (plan-index-types
               (family-case-plan-index-binder-types plan all-substs))
             (refined-kctx
               (family-case-context-refine kernel-context context-substitutions))
             (cur-context
               (make-erase-context
                :kernel-context refined-kctx
                :erased-flags (erase-context-erased-flags context)
                :owner-id (erase-context-owner-id context)
                :owner-module (erase-context-owner-module context)
                :top-level-p nil)))
        (loop for ib in index-binders
              for ib-type in plan-index-types
              do (setf cur-context (erase-kernel-extend cur-context ib ib-type t)))
        (let* ((runtime-arity (length payload-types))
               (payload-neutrals
                 (loop for j from 0 below (length binders)
                       collect (make-sem-neutral-var (+ depth bc j))))
               (all-payload-types
                 (if (core-constructor-spec-proof-binders spec)
                     (append payload-types
                             (eval-choice-proof-types
                              branch-choice spec
                              (subseq payload-neutrals 0 runtime-arity)
                              (subseq payload-neutrals runtime-arity)))
                     payload-types))
               (runtime-binders nil))
          (loop for binder in binders
                for payload-type in all-payload-types
                for index from 0
                do (let ((erased-p
                           (constructor-payload-erased-p
                            binder payload-type spec index)))
                     (unless erased-p
                       (push (core-binder-name binder) runtime-binders))
                     (setf cur-context
                           (erase-kernel-extend cur-context binder payload-type erased-p))))
          (let* ((constructor-value
                   (make-sem-constructor
                    :owner branch-choice :owner-term nil
                    :name name :unique-id unique-id
                    :arguments payload-neutrals :term nil
                    :span (core-case-alternative-span alternative)))
                 (branch-type
                   (if motive-value
                       (apply-semantic-function motive-value (list constructor-value))
                       (kernel-evaluate-type global-env refined-kctx
                                             (core-case-result-type term)))))
            (dolist (sub all-substs)
              (setf branch-type
                    (kernel-subst-semantic branch-type (car sub) (cdr sub))))
            (make-erased-case-alternative
             :tag (erase-choice-constructor-tag branch-choice spec)
             :constructor-name name
             :constructor-unique-id unique-id
             :binders (nreverse runtime-binders)
             :body (erase-check cur-context
                                (core-case-alternative-body alternative)
                                (or branch-type result-type) global-env)
             :span (core-case-alternative-span alternative))))))))

(defun erase-family-case-infer (context term global-env family-info
                                &optional expected-type)
  (let* ((kernel-context (erase-context-kernel-context context))
         (result-type
           (or expected-type
               (when (core-case-result-type term)
                 (kernel-evaluate-type global-env kernel-context
                                       (core-case-result-type term)))
               (infer-core-term global-env kernel-context term)))
         (scrutinee-term (core-case-scrutinee term))
         (scrutinee-type
           (if (core-case-scrutinee-type term)
               (kernel-evaluate-type global-env kernel-context
                                     (core-case-scrutinee-type term))
               (infer-core-term global-env kernel-context scrutinee-term)))
         (scrutinee (erase-check context scrutinee-term scrutinee-type global-env))
         (motive-term (core-case-motive term))
         (motive-value (when motive-term
                         (kernel-evaluate-type global-env kernel-context motive-term)))
         (alternatives nil))
    (dolist (alternative (core-case-alternatives term))
      (push (erase-family-case-alternative
             context term family-info result-type motive-value alternative global-env)
            alternatives))
    (make-erased-case
     :scrutinee scrutinee
     :alternatives (nreverse alternatives)
     :span (core-case-span term))))

(defun erase-case-infer (context term global-env &optional expected-type)
  (let* ((kernel-context (erase-context-kernel-context context))
         (result-type
           (or expected-type
               (when (core-case-result-type term)
                 (kernel-evaluate-type global-env kernel-context
                                       (core-case-result-type term)))
               (infer-core-term global-env kernel-context term)))
         (scrutinee-term (core-case-scrutinee term))
         (scrutinee-type
           (if (core-case-scrutinee-type term)
               (kernel-evaluate-type global-env kernel-context
                                     (core-case-scrutinee-type term))
               (infer-core-term global-env kernel-context scrutinee-term)))
         (choice (kernel-resolve-choice-value global-env scrutinee-type)))
    (unless choice
      (let ((family-info (family-case-schemas global-env scrutinee-type)))
        (if family-info
            (return-from erase-case-infer
              (erase-family-case-infer
               context term global-env family-info result-type))
            (erasure-error :internal-invariant
                           "case scrutinee is not a choice"
                           :span (core-case-span term)
                           :term term))))
    (let ((scrutinee (erase-check context scrutinee-term
                                  scrutinee-type global-env))
          (alternatives nil))
      (dolist (alternative (core-case-alternatives term))
        (let* ((name (core-case-alternative-constructor-name alternative))
               (unique-id
                 (core-case-alternative-constructor-unique-id alternative))
               (spec (find-choice-constructor-spec-by-key
                      choice name unique-id)))
          (unless spec
            (erasure-error :internal-invariant
                           "case alternative constructor is missing"
                           :span (core-case-alternative-span alternative)
                           :term alternative))
          (let* ((payload-types (eval-choice-payload-types choice spec))
                 (binders (core-case-alternative-binders alternative))
                 (runtime-binders nil))
            (multiple-value-bind (cur-context constructor-value branch-type)
                (erase-case-refine-branch-context
                 context term scrutinee-term choice spec binders
                 payload-types
                 (core-case-alternative-span alternative)
                 global-env)
              (declare (ignore constructor-value))
              (loop for binder in binders
                    for payload-type in payload-types
                    for index from 0
                    do (let ((erased-p
                               (constructor-payload-erased-p
                                binder payload-type spec index)))
                         (unless erased-p
                           (push (core-binder-name binder)
                                 runtime-binders))))
              (push
               (make-erased-case-alternative
                :tag (erase-choice-constructor-tag choice spec)
                :constructor-name name
                :constructor-unique-id unique-id
                :binders (nreverse runtime-binders)
                :body (erase-check cur-context
                                   (core-case-alternative-body alternative)
                                   (or branch-type result-type)
                                   global-env)
                :span (core-case-alternative-span alternative))
               alternatives)))))
      (make-erased-case
       :scrutinee scrutinee
       :alternatives (nreverse alternatives)
       :span (core-case-span term)))))

(defun erase-rec-group-infer (context term global-env)
  (let* ((kernel-context (erase-context-kernel-context context))
         (entries (core-rec-group-entries term))
         (cur-context context)
         (erased-entries nil))
    (dolist (entry entries)
      (let* ((type-value
               (kernel-evaluate-type global-env kernel-context
                                     (core-rec-entry-type entry)))
             (erased-p (or (type-level-signature-p type-value)
                           (erased-result-signature-p type-value)))
             (binder
               (make-core-binder
                :name (core-rec-entry-name entry)
                :type (readback-value type-value
                                      (erase-context-depth cur-context))
                :multiplicity (if erased-p :erased :default)
                :span (core-rec-entry-span entry))))
        (setf cur-context
              (erase-kernel-extend cur-context binder type-value erased-p))
        (push (list entry type-value erased-p) erased-entries)))
    (let ((result-entries nil))
      (dolist (triple (reverse erased-entries))
        (let* ((entry (first triple))
               (type-value (second triple))
               (erased-p (third triple)))
          (unless erased-p
            (let* ((entry-name (core-rec-entry-name entry))
                   (owner-id (erase-context-owner-id cur-context))
                   (mod-name (runtime-module-from-id owner-id))
                   (entry-owner
                     (cond
                       ((and mod-name entry-name)
                        (format nil "~A:~A" mod-name entry-name))
                       (entry-name entry-name)
                       (t owner-id)))
                   (entry-context
                     (erase-context-with-owner cur-context entry-owner
                                               :top-level-p t))
                   (body (erase-check entry-context
                                      (core-rec-entry-body entry)
                                      type-value
                                      global-env)))
              (push (make-erased-rec-entry
                     :name (core-rec-entry-name entry)
                     :body body
                     :span (core-rec-entry-span entry))
                    result-entries)))))
      (make-erased-rec-group
       :entries (nreverse result-entries)
       :span (core-rec-group-span term)))))

(defun erase-infer (context term global-env)
  (etypecase term
    (core-var
     (make-erased-var
      :index (erase-variable-index
              context (core-var-index term) term)
      :span (core-var-span term)))
    (core-global
     (make-erased-global
      :id (core-global-id term)
      :span (core-global-span term)))
    (core-literal
     (make-erased-literal
      :kind (core-literal-kind term)
      :value (core-literal-value term)
      :span (core-literal-span term)))
    (core-lam-group
     (let* ((kernel-context (erase-context-kernel-context context))
            (type (infer-core-term global-env kernel-context term)))
       (erase-lambda-check context term type global-env)))
    (core-app-group
     (erase-app-infer context term global-env))
    (core-record-value
     (let* ((kernel-context (erase-context-kernel-context context))
            (type (infer-core-term global-env kernel-context term)))
       (erase-record-value-check context term type global-env)))
    (core-projection
     (erase-projection-infer context term global-env))
    (core-let
     (erase-let-infer context term global-env))
    (core-constructor
     (erase-constructor-infer context term global-env))
    (core-case
     (erase-case-infer context term global-env))
    (core-rec-group
     (erase-rec-group-infer context term global-env))
    (core-coerce
     (let ((inner (core-coerce-term term)))
       (erase-check
        context inner
        (infer-core-term global-env
                         (erase-context-kernel-context context)
                         inner)
        global-env)))
    (core-multiplicity
     (erasure-error :type-term-in-runtime
                    "multiplicity type term reached runtime erasure"
                    :span (core-multiplicity-span term)
                    :term term))
    (core-wf-rec
     (let* ((kernel-context (erase-context-kernel-context context))
            (evidence-term (core-wf-rec-evidence term))
            (evidence-type
              (force-semantic-value
               (infer-core-term global-env kernel-context evidence-term)))
            (step-term (core-wf-rec-step term))
            (step-type
              (force-semantic-value
               (infer-core-term global-env kernel-context step-term)))
            (step-binders
              (core-pi-group-binders (sem-pi-group-term step-type)))
            (domains (sem-acc-type-types evidence-type))
            (index-terms (core-wf-rec-indices term))
            (erased-indices nil))
       (loop for index-term in index-terms
             for domain in domains
             for binder in step-binders
             do (unless (core-binder-erased-p binder domain)
                  (push (erase-check context index-term domain global-env)
                        erased-indices)))
       (let* ((owner-id (erase-context-owner-id context))
              (mod-name (or (erase-context-owner-module context)
                            (runtime-module-from-id owner-id)))
              (step-context
                (erase-context-with-owner context owner-id :top-level-p t))
              (erased-step (erase-check step-context step-term step-type global-env)))
         (when (erased-lam-p erased-step)
           (setf (erased-lam-wf-step-p erased-step) t))
         (make-erased-wf-rec
          :step erased-step
          :indices (nreverse erased-indices)
          :span (core-wf-rec-span term)
          :name owner-id
          :module mod-name))))
    (core-refl
     (erasure-error :proof-term-in-runtime
                    "Refl proof term reached runtime erasure"
                    :span (core-refl-span term)
                    :term term))
    (core-rewrite
     (erasure-error :proof-term-in-runtime
                    "rewrite proof term reached runtime erasure"
                    :span (core-rewrite-span term)
                    :term term))
    (core-acc
     (erasure-error :type-term-in-runtime
                    "Acc type term reached runtime erasure"
                    :span (core-acc-span term)
                    :term term))
    (core-acc-intro
     (erasure-error :proof-term-in-runtime
                    "AccIntro proof term reached runtime erasure"
                    :span (core-acc-intro-span term)
                    :term term))
    (core-newtype
     (erasure-error :type-term-in-runtime
                    "newtype type term reached runtime erasure"
                    :span (core-newtype-span term)
                    :term term))
    (core-choice
     (erasure-error :type-term-in-runtime
                    "choice type term reached runtime erasure"
                    :span (core-choice-span term)
                    :term term))
    (core-universe
     (erasure-error :type-term-in-runtime
                    "universe term reached runtime erasure"
                    :span (core-universe-span term)
                    :term term))
    (core-pi-group
     (erasure-error :type-term-in-runtime
                    "PiGroup term reached runtime erasure"
                    :span (core-pi-group-span term)
                    :term term))
    (core-record-type
     (erasure-error :type-term-in-runtime
                    "record type term reached runtime erasure"
                    :span (core-record-type-span term)
                    :term term))))

(defun erase-check (context term expected-type global-env)
  (cond
    ((core-lam-group-p term)
     (erase-lambda-check context term expected-type global-env))
    ((core-record-value-p term)
     (if (sem-record-type-p expected-type)
         (erase-record-value-check
          context term expected-type global-env)
         (erase-infer context term global-env)))
    ((core-let-p term)
     (erase-let-check context term expected-type global-env))
    ((core-case-p term)
     (erase-case-infer context term global-env expected-type))
    ((core-coerce-p term)
     (let ((inner (core-coerce-term term)))
       (erase-check
        context inner
        (infer-core-term global-env
                         (erase-context-kernel-context context)
                         inner)
        global-env)))
    (t
     (erase-infer context term global-env))))

(defun type-level-signature-p (type)
  (let ((compare-context (make-compare-context))
        (current type))
    (loop
      (cond
        ((sem-universe-p current)
         (return t))
        ((sem-pi-group-p current)
         (let* ((binders
                  (core-pi-group-binders
                   (sem-pi-group-term current)))
                (fresh-values
                  (loop repeat (length binders)
                        collect (compare-fresh-variable
                                 compare-context))))
           (setf current
                 (instantiate-pi-result current fresh-values))))
        (t
         (return nil))))))

(defun core-signature-proof-result-p (term)
  (cond
    ((or (core-equal-application-p term) (core-acc-p term)) t)
    ((core-pi-group-p term)
     (core-signature-proof-result-p (core-pi-group-result term)))
    ((core-lam-group-p term)
     (core-signature-proof-result-p (core-lam-group-body term)))
    (t nil)))

(defun erased-result-signature-p (declared-type)
  (or (semantic-erased-result-p declared-type 0)
      (and (sem-pi-group-p declared-type)
           (or (eq (core-pi-group-result-multiplicity
                    (sem-pi-group-term declared-type))
                   :erased)
               (core-signature-proof-result-p
                (sem-pi-group-term declared-type))))))

(defun cached-prelude-snapshot ()
  (let ((entry (assoc *prelude-source* *prelude-snapshot-cache* :test #'string=)))
    (when entry (cdr entry))))

(defun erase-core-definition (definition global-env)
  (let* ((signature (core-definition-signature definition))
         (declared-type (eval-core signature nil global-env)))
    (unless (or (eq (core-definition-kind definition) :oracle)
                (type-level-signature-p declared-type)
                (eq (core-definition-value-multiplicity definition) :erased)
                (erased-result-signature-p declared-type))
      (let* ((def-id (core-definition-id definition))
             (display-owner (erase-display-owner-id definition))
             (context (make-erase-context
                       :owner-id display-owner
                       :owner-module (runtime-module-from-id def-id)
                       :top-level-p t))
             (erased-body
               (erase-check context
                            (core-definition-body definition)
                            declared-type
                            global-env)))
        (make-erased-definition
         :id def-id
         :body erased-body)))))

(defun ensure-prelude-erased-definitions (snapshot global-env)
  (or (prelude-snapshot-erased-definitions snapshot)
      (let ((table (make-hash-table :test #'eq)))
        (dolist (definition (prelude-snapshot-definitions snapshot))
          (let ((erased (erase-core-definition definition global-env)))
            (setf (gethash definition table) (or erased :erased))))
        (setf (prelude-snapshot-erased-definitions snapshot) table)
        table)))

(defun erase-program (checked-program &key definition-cache)
  (let* ((global-env (checked-program-global-env checked-program))
         (snapshot (cached-prelude-snapshot))
         (prelude-cache
           (when snapshot
             (ensure-prelude-erased-definitions snapshot global-env)))
         (erased-definitions nil))
    (dolist (definition (or (checked-program-runtime-definitions checked-program)
                            (checked-program-definitions checked-program)))
      (let ((cached (or (when prelude-cache
                          (gethash definition prelude-cache))
                        (when definition-cache
                          (gethash definition definition-cache)))))
        (cond
          ((eq cached :erased) nil)
          (cached (push cached erased-definitions))
          (t
           (let ((erased (erase-core-definition definition global-env)))
             (when definition-cache
               (setf (gethash definition definition-cache)
                     (or erased :erased)))
             (when erased
               (push erased erased-definitions)))))))
    (make-erased-program
     :definitions (nreverse erased-definitions)
     :oracles (checked-program-oracles checked-program)
     :module-sources (checked-program-module-sources checked-program))))
