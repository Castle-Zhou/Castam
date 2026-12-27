(in-package #:castam)

(defun double-float->uint64-bits (value)
  (let ((double (coerce value 'double-float)))
    #+sbcl (ldb (byte 64 0) (sb-kernel:double-float-bits double))
    #-sbcl (error 'core-syntax-error :message "IEEE-754 float bit serialization requires SBCL")))

(defun uint64-bits->double-float (bits)
  (unless (and (integerp bits) (<= 0 bits) (< bits (ash 1 64)))
    (error 'core-syntax-error :message "invalid canonical float bits"))
  #+sbcl
  (let ((hi (if (logbitp 63 bits)
                (- (ash bits -32) (ash 1 32))
                (ash bits -32)))
        (lo (ldb (byte 32 0) bits)))
    (sb-kernel:make-double-float hi lo))
  #-sbcl (error 'core-syntax-error :message "IEEE-754 float bit deserialization requires SBCL"))

(defun canonical-literal-value->sexpr (value)
  (if (floatp value)
      (list :float-val (double-float->uint64-bits value))
      (list :scalar value)))

(defun canonical-literal-value-from-sexpr (value-sexpr)
  (cond
    ((and (consp value-sexpr) (= (length value-sexpr) 2) (eq (first value-sexpr) :float-val))
     (uint64-bits->double-float (second value-sexpr)))
    ((and (consp value-sexpr) (= (length value-sexpr) 2) (eq (first value-sexpr) :scalar))
     (second value-sexpr))
    (t (error 'core-syntax-error :message "invalid canonical literal value"))))

(defun canonical-binder->sexpr (binder &key strip-names allow-meta)
  (list :binder
        (unless strip-names (core-binder-name binder))
        (core-term->canonical-sexpr (core-binder-type binder) :allow-meta allow-meta)
        (core-binder-multiplicity binder)
        (core-binder-visibility binder)
        (core-binder-relevance binder)
        (core-binder-role binder)
        (let ((role-data (core-binder-role-data binder)))
          (when role-data
            (list :role-data
                  (getf role-data :interface-id)
                  (mapcar (lambda (arg)
                            (core-term->canonical-sexpr arg :allow-meta allow-meta))
                          (getf role-data :arg-cores)))))))

(defun canonical-binder-from-sexpr (sexpr)
  (destructuring-bind (tag name type mult visibility relevance role role-data-sexpr) sexpr
    (unless (eq tag :binder)
      (error 'core-syntax-error :message "invalid canonical binder"))
    (make-core-binder
     :name name
     :type (canonical-sexpr->core-term type)
     :multiplicity mult
     :visibility visibility
     :relevance relevance
     :role role
     :role-data
     (when role-data-sexpr
       (destructuring-bind (rd-tag interface-id arg-cores) role-data-sexpr
         (unless (eq rd-tag :role-data)
           (error 'core-syntax-error :message "invalid canonical role-data"))
         (list :interface-id interface-id
               :arg-cores (mapcar #'canonical-sexpr->core-term arg-cores)))))))

(defun canonical-field->sexpr (field &key allow-meta)
  (list :field
        (core-field-name field)
        (core-term->canonical-sexpr (core-field-type field) :allow-meta allow-meta)
        (core-field-multiplicity field)
        (core-field-relevance field)))

(defun canonical-field-from-sexpr (sexpr)
  (destructuring-bind (tag name type mult relevance) sexpr
    (unless (eq tag :field)
      (error 'core-syntax-error :message "invalid canonical field"))
    (make-core-field
     :name name
     :type (canonical-sexpr->core-term type)
     :multiplicity mult
     :relevance relevance)))

(defun canonical-spec->sexpr (spec &key (strip-names t) allow-meta)
  (let ((proof-binders (core-constructor-spec-proof-binders spec)))
    (append
     (list :constructor-spec
           (core-constructor-spec-name spec)
           (core-constructor-spec-unique-id spec)
           (mapcar (lambda (payload)
                     (core-term->canonical-sexpr payload
                                                 :strip-names strip-names
                                                 :allow-meta allow-meta))
                   (core-constructor-spec-payload-types spec))
           (copy-list (core-constructor-spec-payload-multiplicities spec)))
     (when proof-binders
       (list (mapcar (lambda (binder)
                       (canonical-binder->sexpr binder
                                                :strip-names strip-names
                                                :allow-meta allow-meta))
                     proof-binders))))))

(defun canonical-spec-from-sexpr (sexpr)
  (destructuring-bind (tag name unique-id payloads multiplicities
                       &optional proof-binders)
      sexpr
    (unless (eq tag :constructor-spec)
      (error 'core-syntax-error :message "invalid canonical constructor spec"))
    (make-core-constructor-spec
     :name name
     :unique-id unique-id
     :payload-types (mapcar #'canonical-sexpr->core-term payloads)
     :payload-multiplicities multiplicities
     :proof-binders (when proof-binders
                      (mapcar #'canonical-binder-from-sexpr proof-binders)))))

(defun core-term->canonical-sexpr (term &key (strip-names t) (allow-meta nil))
  (labels ((rec (node)
             (core-term->canonical-sexpr node :strip-names strip-names :allow-meta allow-meta))
           (binders (bs)
             (mapcar (lambda (b) (canonical-binder->sexpr b :strip-names strip-names :allow-meta allow-meta)) bs))
           (terms (xs)
             (mapcar #'rec xs)))
    (etypecase term
      (core-var
       (list :var (core-var-index term)))
      (core-global
       (list :global (core-global-id term)))
      (core-universe
       (list :universe (rec (core-universe-level term))))
      (core-pi-group
       (list :pi-group
             (binders (core-pi-group-binders term))
             (rec (core-pi-group-result term))
             (core-pi-group-total-p term)
             (core-pi-group-result-relevance term)
             (core-pi-group-result-multiplicity term)
             (core-pi-group-multiplicity term)))
      (core-lam-group
       (list :lam-group
             (binders (core-lam-group-binders term))
             (rec (core-lam-group-body term))))
      (core-app-group
       (list :app-group
             (rec (core-app-group-function term))
             (terms (core-app-group-arguments term))))
      (core-record-type
       (list :record-type
             (mapcar (lambda (f) (canonical-field->sexpr f :allow-meta allow-meta))
                     (core-record-type-fields term))))
      (core-record-value
       (list :record-value
             (mapcar (lambda (entry)
                       (list :entry (core-record-entry-name entry)
                             (rec (core-record-entry-value entry))))
                     (core-record-value-entries term))))
      (core-projection
       (list :projection (rec (core-projection-object term)) (core-projection-key term)))
      (core-let
       (list :let
             (canonical-binder->sexpr (core-let-binder term) :strip-names strip-names :allow-meta allow-meta)
             (rec (core-let-value term))
             (rec (core-let-body term))))
      (core-literal
       (list :literal (core-literal-kind term)
             (canonical-literal-value->sexpr (core-literal-value term))))
      (core-constructor-spec
       (canonical-spec->sexpr term :strip-names strip-names :allow-meta allow-meta))
      (core-choice
       (list :choice
             (core-choice-nominal-id term)
             (mapcar (lambda (spec)
                       (canonical-spec->sexpr spec
                                              :strip-names strip-names
                                              :allow-meta allow-meta))
                     (core-choice-constructors term))))
      (core-constructor
       (list :constructor
             (rec (core-constructor-owner term))
             (core-constructor-name term)
             (core-constructor-unique-id term)
             (terms (core-constructor-arguments term))))
      (core-case-alternative
       (when (core-case-alternative-refinements term)
         (error 'core-syntax-error :message "canonical serialization does not support non-nil alternative refinements"))
       (list :alternative
             (core-case-alternative-constructor-name term)
             (core-case-alternative-constructor-unique-id term)
             (binders (core-case-alternative-binders term))
             (core-case-alternative-impossible-p term)
             (when (core-case-alternative-body term)
               (rec (core-case-alternative-body term)))
             (binders (core-case-alternative-index-binders term))))
      (core-case
       (list :case
             (rec (core-case-scrutinee term))
             (rec (core-case-scrutinee-type term))
             (rec (core-case-result-type term))
             (when (core-case-motive term) (rec (core-case-motive term)))
             (terms (core-case-alternatives term))))
      (core-rec-entry
       (list :rec-entry
             (core-rec-entry-name term)
             (rec (core-rec-entry-type term))
             (rec (core-rec-entry-body term))))
      (core-rec-group
       (list :rec-group (terms (core-rec-group-entries term))))
      (core-newtype
       (list :newtype
             (core-newtype-nominal-id term)
             (rec (core-newtype-underlying term))))
      (core-coerce
       (list :coerce
             (rec (core-coerce-term term))
             (rec (core-coerce-type term))))
      (core-multiplicity
       (list :multiplicity (core-multiplicity-kind term) (rec (core-multiplicity-type term))))
      (core-meta
       (if allow-meta
           (list :meta-id (meta-cell-id (core-meta-cell term)))
           (error 'core-syntax-error :message "canonical Core serialization requires a zonked term without core-meta")))
      (core-refl
       (list :refl (rec (core-refl-type term)) (rec (core-refl-value term))))
      (core-rewrite
       (list :rewrite
             (rec (core-rewrite-motive term))
             (rec (core-rewrite-proof term))
             (rec (core-rewrite-value term))))
      (core-acc
       (list :acc
             (mapcar #'rec (core-acc-types term))
             (rec (core-acc-relation term))
             (mapcar #'rec (core-acc-indices term))))
      (core-acc-intro
       (list :acc-intro
             (mapcar #'rec (core-acc-intro-types term))
             (rec (core-acc-intro-relation term))
             (mapcar #'rec (core-acc-intro-indices term))
             (rec (core-acc-intro-below term))))
      (core-wf-rec
       (list :wf-rec
             (rec (core-wf-rec-evidence term))
             (rec (core-wf-rec-step term))
             (mapcar #'rec (core-wf-rec-indices term)))))))

(defun canonical-sexpr->core-term (sexpr)
  (unless (consp sexpr)
    (error 'core-syntax-error :message "canonical Core term must be a non-empty list"))
  (flet ((terms (xs) (mapcar #'canonical-sexpr->core-term xs))
         (binders (bs) (mapcar #'canonical-binder-from-sexpr bs)))
    (ecase (first sexpr)
      (:var
       (destructuring-bind (tag index) sexpr
         (declare (ignore tag))
         (make-core-var :index index)))
      (:global
       (destructuring-bind (tag id) sexpr
         (declare (ignore tag))
         (make-core-global :id id)))
      (:universe
       (make-core-universe :level (canonical-sexpr->core-term (second sexpr))))
      (:pi-group
       (destructuring-bind (tag bs result total-p result-rel result-mult mult) sexpr
         (declare (ignore tag))
         (make-core-pi-group
          :binders (binders bs)
          :result (canonical-sexpr->core-term result)
          :total-p total-p
          :result-relevance result-rel
          :result-multiplicity result-mult
          :multiplicity mult)))
      (:lam-group
       (destructuring-bind (tag bs body) sexpr
         (declare (ignore tag))
         (make-core-lam-group :binders (binders bs) :body (canonical-sexpr->core-term body))))
      (:app-group
       (destructuring-bind (tag fn args) sexpr
         (declare (ignore tag))
         (make-core-app-group :function (canonical-sexpr->core-term fn) :arguments (terms args))))
      (:record-type
       (make-core-record-type
        :fields (mapcar #'canonical-field-from-sexpr (second sexpr))))
      (:record-value
       (make-core-record-value
        :entries (mapcar (lambda (entry-sexpr)
                           (destructuring-bind (tag name value) entry-sexpr
                             (declare (ignore tag))
                             (make-core-record-entry :name name :value (canonical-sexpr->core-term value))))
                         (second sexpr))))
      (:projection
       (make-core-projection :object (canonical-sexpr->core-term (second sexpr)) :key (third sexpr)))
      (:let
       (make-core-let
        :binder (canonical-binder-from-sexpr (second sexpr))
        :value (canonical-sexpr->core-term (third sexpr))
        :body (canonical-sexpr->core-term (fourth sexpr))))
      (:literal
       (make-core-literal :kind (second sexpr) :value (canonical-literal-value-from-sexpr (third sexpr))))
      (:constructor-spec
       (canonical-spec-from-sexpr sexpr))
      (:choice
       (make-core-choice
        :nominal-id (second sexpr)
        :constructors (mapcar #'canonical-spec-from-sexpr (third sexpr))))
      (:constructor
       (destructuring-bind (tag owner name unique-id args) sexpr
         (declare (ignore tag))
         (make-core-constructor
          :owner (canonical-sexpr->core-term owner)
          :name name
          :unique-id unique-id
          :arguments (terms args))))
      (:alternative
       (destructuring-bind (tag ctor-name ctor-id bs impossible-p body ibs) sexpr
         (declare (ignore tag))
         (make-core-case-alternative
          :constructor-name ctor-name
          :constructor-unique-id ctor-id
          :binders (binders bs)
          :index-binders (binders ibs)
          :refinements nil
          :impossible-p impossible-p
          :body (when body (canonical-sexpr->core-term body)))))
      (:case
       (destructuring-bind (tag scrutinee scrutinee-type result-type motive alternatives) sexpr
         (declare (ignore tag))
         (make-core-case
          :scrutinee (canonical-sexpr->core-term scrutinee)
          :scrutinee-type (canonical-sexpr->core-term scrutinee-type)
          :result-type (canonical-sexpr->core-term result-type)
          :motive (when motive (canonical-sexpr->core-term motive))
          :alternatives (terms alternatives))))
      (:rec-entry
       (destructuring-bind (tag name type body) sexpr
         (declare (ignore tag))
         (make-core-rec-entry :name name :type (canonical-sexpr->core-term type) :body (canonical-sexpr->core-term body))))
      (:rec-group
       (make-core-rec-group :entries (terms (second sexpr))))
      (:newtype
       (make-core-newtype :nominal-id (second sexpr) :underlying (canonical-sexpr->core-term (third sexpr))))
      (:coerce
       (make-core-coerce :term (canonical-sexpr->core-term (second sexpr)) :type (canonical-sexpr->core-term (third sexpr))))
      (:multiplicity
       (make-core-multiplicity :kind (second sexpr) :type (canonical-sexpr->core-term (third sexpr))))
      (:refl
       (make-core-refl :type (canonical-sexpr->core-term (second sexpr)) :value (canonical-sexpr->core-term (third sexpr))))
      (:rewrite
       (make-core-rewrite
        :motive (canonical-sexpr->core-term (second sexpr))
        :proof (canonical-sexpr->core-term (third sexpr))
        :value (canonical-sexpr->core-term (fourth sexpr))))
      (:acc
       (make-core-acc
        :types (terms (second sexpr))
        :relation (canonical-sexpr->core-term (third sexpr))
        :indices (terms (fourth sexpr))))
      (:acc-intro
       (make-core-acc-intro
        :types (terms (second sexpr))
        :relation (canonical-sexpr->core-term (third sexpr))
        :indices (terms (fourth sexpr))
        :below (canonical-sexpr->core-term (fifth sexpr))))
      (:wf-rec
       (make-core-wf-rec
        :evidence (canonical-sexpr->core-term (second sexpr))
        :step (canonical-sexpr->core-term (third sexpr))
        :indices (terms (fourth sexpr))))
      (:meta-id
       (error 'core-syntax-error :message "canonical wire format does not deserialize process-local meta IDs")))))
