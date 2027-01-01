(in-package #:castam)

(defun instantiate-pi-domain (pi-value prior-values)
  (let* ((binders (core-pi-group-binders (sem-pi-group-term pi-value)))
         (index (length prior-values)))
    (when (>= index (length binders))
      (error 'core-eval-error
             :kind :pi-domain-out-of-range
             :message "no remaining PiGroup binder domain to instantiate"))
    (let ((binder (nth index binders))
          (env (semantic-env-extend (sem-pi-group-env pi-value) prior-values)))
      (eval-core (core-binder-type binder)
                 env
                 (sem-pi-group-global-env pi-value)))))

(defun instantiate-pi-result (pi-value arguments)
  (let ((binders (core-pi-group-binders (sem-pi-group-term pi-value))))
    (unless (= (length binders) (length arguments))
      (error 'core-eval-error
             :kind :arity-mismatch
             :message "PiGroup instantiation argument count does not match binders"))
    (let ((env (semantic-env-extend (sem-pi-group-env pi-value) arguments)))
      (eval-core (core-pi-group-result (sem-pi-group-term pi-value))
                 env
                 (sem-pi-group-global-env pi-value)))))

(defun instantiate-record-field-type (record-type field-index prior-values)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (field (nth field-index fields)))
    (unless field
      (error 'core-eval-error
             :kind :field-index-out-of-range
             :message "record field index is out of range"))
    (unless (= field-index (length prior-values))
      (error 'core-eval-error
             :kind :record-telescope-mismatch
             :message "record field type prior values do not match field index"))
    (let ((env (semantic-env-extend (sem-record-type-env record-type)
                                    prior-values)))
      (eval-core (core-field-type field)
                 env
                 (sem-record-type-global-env record-type)))))

(defun record-field-depends-on-prior-p (field field-index)
  (when (plusp field-index)
    (core-visit-term
     (core-field-type field)
     (lambda (node depth)
       (cond
         ((core-meta-p node)
          (return-from record-field-depends-on-prior-p t))
         ((core-var-p node)
          (let ((offset (- (core-var-index node) depth)))
            (when (and (>= offset 0) (< offset field-index))
              (return-from record-field-depends-on-prior-p t)))))))))

(defun instantiate-record-field-type-lazy (record-type field-index object-value-thunk)
  (let* ((fields (core-record-type-fields
                  (sem-record-type-term record-type)))
         (field (nth field-index fields)))
    (unless field
      (error 'core-eval-error
             :kind :field-index-out-of-range
             :message "record field index is out of range"))
    (if (not (record-field-depends-on-prior-p field field-index))
        (let ((env (if (zerop field-index)
                       (sem-record-type-env record-type)
                       (nconc (make-list field-index)
                              (sem-record-type-env record-type)))))
          (eval-core (core-field-type field)
                     env
                     (sem-record-type-global-env record-type)))
        (let* ((object-value (funcall object-value-thunk))
               (prior-values
                 (loop for i from 0 below field-index
                       for prior-field in fields
                       collect (project-semantic-record
                                object-value
                                (core-field-name prior-field)))))
          (instantiate-record-field-type record-type field-index prior-values)))))

(defun readback-neutral-head (head depth)
  (let ((kind (sem-neutral-head-kind head))
        (value (sem-neutral-head-value head)))
    (cond
      ((eq kind :var)
       (unless (integerp value)
         (error 'core-eval-error
                :kind :invalid-neutral-head
                :message "neutral variable head level must be an integer"))
       (let ((index (- depth value 1)))
         (when (minusp index)
           (error 'core-eval-error
                  :kind :negative-debruijn
                  :message (format nil
                                   "neutral level ~D cannot be read back at depth ~D"
                                   value depth)))
         (make-core-var :index index)))
      ((eq kind :global)
       (make-core-global :id value))
      ((eq kind :blocked)
       (readback-value value depth))
      (t
       (error 'core-eval-error
              :kind :invalid-neutral-head
              :message (format nil "unknown neutral head kind ~S" kind))))))

(defun readback-neutral (neutral depth)
  (let ((term (readback-neutral-head (sem-neutral-head neutral) depth)))
    (dolist (frame (sem-neutral-spine neutral) term)
      (cond
        ((sem-neutral-app-p frame)
         (setf term
               (make-core-app-group
                :function term
                :arguments (mapcar
                            (lambda (argument)
                              (readback-value argument depth))
                            (sem-neutral-app-arguments frame)))))
        ((sem-neutral-projection-p frame)
         (setf term
               (make-core-projection
                :object term
                :key (sem-neutral-projection-key frame))))
        (t
         (error 'core-eval-error
                :kind :invalid-neutral-frame
                :message "unknown semantic neutral spine frame"))))))

(defun readback-source-frame (source depth span)
  (let* ((frame-span (or (sem-type-source-span source) span))
         (term (make-core-global :id (sem-type-source-global-id source)
                                 :span frame-span)))
    (dolist (key (sem-type-source-projections source))
      (setf term (make-core-projection :object term :key key :span frame-span)))
    (dolist (group (sem-type-source-groups source) term)
      (setf term
            (make-core-app-group
             :function term
             :arguments (mapcar (lambda (argument)
                                  (readback-value argument depth))
                                group)
             :span frame-span)))))

(defun readback-pi-group (pi-value depth)
  (readback-pi-group-structure pi-value depth))

(defun readback-pi-group-structure (pi-value depth)
  (let* ((term (sem-pi-group-term pi-value))
         (original-binders (core-pi-group-binders term))
         (prior-values nil)
         (current-depth depth)
         (out-binders nil))
    (dolist (binder original-binders)
      (let* ((domain-value (instantiate-pi-domain pi-value prior-values))
             (domain-term (readback-value domain-value current-depth))
             (copy (copy-core-binder binder)))
        (setf (core-binder-type copy) domain-term)
        (push copy out-binders)
        (let ((fresh (make-sem-neutral-var current-depth)))
          (setf prior-values (append prior-values (list fresh))))
        (incf current-depth)))
    (let* ((result-value (instantiate-pi-result pi-value prior-values))
           (result-term (readback-value result-value current-depth)))
      (make-core-pi-group
       :binders (nreverse out-binders)
       :result result-term
       :total-p (core-pi-group-total-p term)
       :result-multiplicity (core-pi-group-result-multiplicity term)
       :multiplicity (core-pi-group-multiplicity term)
       :span (core-pi-group-span term)))))

(defun readback-record-type (record-type depth)
  (readback-record-type-structure record-type depth))

(defun readback-record-type-structure (record-type depth)
  (let* ((term (sem-record-type-term record-type))
         (original-fields (core-record-type-fields term))
         (prior-values nil)
         (current-depth depth)
         (out-fields nil))
    (loop for field in original-fields
          for index from 0
          do (let* ((field-type-value
                      (instantiate-record-field-type record-type
                                                     index
                                                     prior-values))
                    (field-type-term (readback-value field-type-value
                                                     current-depth))
                    (copy (copy-core-field field)))
               (setf (core-field-type copy) field-type-term)
               (push copy out-fields)
               (let ((fresh (make-sem-neutral-var current-depth)))
                 (setf prior-values (append prior-values (list fresh))))
               (incf current-depth)))
    (make-core-record-type
     :fields (nreverse out-fields)
     :span (core-record-type-span term))))

(defun readback-choice (choice depth)
  (let* ((term (sem-choice-type-term choice))
         (env (sem-choice-type-env choice))
         (global-env (sem-choice-type-global-env choice)))
    (make-core-choice
     :constructors
     (mapcar
      (lambda (spec)
        (let* ((payload-types
                 (mapcar (lambda (payload-type)
                           (readback-value
                            (eval-core payload-type env global-env)
                            depth))
                         (core-constructor-spec-payload-types spec)))
               (runtime-count (length payload-types))
               (raw-proof-binders (core-constructor-spec-proof-binders spec))
               (proof-binders
                 (when raw-proof-binders
                   (let* ((runtime-neutrals
                            (loop for i from 0 below runtime-count
                                  collect (make-sem-neutral-var (+ depth i))))
                          (proof-env (semantic-env-extend env runtime-neutrals)))
                     (loop for binder in raw-proof-binders
                           for j from 0
                           collect
                           (let* ((ty (eval-core (core-binder-type binder)
                                                 proof-env global-env))
                                  (ty-term (readback-value
                                            ty (+ depth runtime-count j)))
                                  (copy (copy-core-binder binder)))
                             (setf (core-binder-type copy) ty-term)
                             (setf proof-env
                                   (semantic-env-extend
                                    proof-env
                                    (list (make-sem-neutral-var
                                           (+ depth runtime-count j)))))
                             copy))))))
          (make-core-constructor-spec
           :name (core-constructor-spec-name spec)
           :unique-id (core-constructor-spec-unique-id spec)
           :payload-multiplicities
           (copy-list (core-constructor-spec-payload-multiplicities spec))
           :payload-names (copy-list (core-constructor-spec-payload-names spec))
           :payload-types payload-types
           :proof-binders proof-binders
           :span (core-constructor-spec-span spec))))
      (core-choice-constructors term))
     :nominal-id (sem-choice-type-nominal-id choice)
     :span (sem-choice-type-span choice))))

(defun readback-newtype (newtype depth)
  (make-core-newtype
   :nominal-id (sem-newtype-type-nominal-id newtype)
   :underlying (readback-value (sem-newtype-type-underlying newtype) depth)
   :span (sem-newtype-type-span newtype)))

(defun readback-blocked-case (blocked-case depth)
  (let* ((term (sem-blocked-case-term blocked-case))
         (base-env (sem-blocked-case-env blocked-case))
         (global-env (sem-blocked-case-global-env blocked-case))
         (scrutinee (sem-blocked-case-scrutinee blocked-case))
         (alternatives
           (loop for alternative in (core-case-alternatives term)
                 collect
                 (let ((index-binders
                         (core-case-alternative-index-binders alternative)))
                   (if (null index-binders)
                       (let* ((binders
                                (core-case-alternative-binders alternative))
                              (fresh-variables
                                (loop for index from 0 below (length binders)
                                      collect (make-sem-neutral-var
                                               (+ depth index))))
                              (body-env
                                (semantic-env-extend base-env fresh-variables))
                              (normalized-binders
                                (loop for binder in binders
                                      for index from 0
                                      collect
                                      (let* ((b-env
                                               (semantic-env-extend
                                                base-env
                                                (subseq fresh-variables 0 index)))
                                             (type-value
                                               (eval-core (core-binder-type binder)
                                                          b-env
                                                          global-env))
                                             (type-term
                                               (readback-value
                                                type-value (+ depth index)))
                                             (copy (copy-core-binder binder)))
                                        (setf (core-binder-type copy) type-term)
                                        copy)))
                              (body-term
                                (readback-value
                                 (eval-core (core-case-alternative-body alternative)
                                            body-env
                                            global-env)
                                 (+ depth (length binders)))))
                         (make-core-case-alternative
                          :constructor-name
                          (core-case-alternative-constructor-name alternative)
                          :constructor-unique-id
                          (core-case-alternative-constructor-unique-id alternative)
                          :binders normalized-binders
                          :impossible-p
                          (core-case-alternative-impossible-p alternative)
                          :body body-term
                          :span (core-case-alternative-span alternative)))
                       (let* ((binders
                                (core-case-alternative-binders alternative))
                              (bc (length index-binders))
                              (pc (length binders)))
                         (multiple-value-bind (index-values payload-values)
                             (case-branch-fresh-values depth bc pc)
                           (let* ((idx-env
                                    (semantic-env-extend base-env index-values))
                                  (body-env
                                    (case-branch-env base-env index-values
                                                     payload-values))
                                  (normalized-index-binders
                                    (loop for binder in index-binders
                                          for j from 0
                                          for b-env =
                                            (semantic-env-extend
                                             base-env (subseq index-values 0 j))
                                          collect
                                          (let* ((type-value
                                                   (eval-core
                                                    (core-binder-type binder)
                                                    b-env global-env))
                                                 (type-term
                                                   (readback-value
                                                    type-value (+ depth j)))
                                                 (copy (copy-core-binder binder)))
                                            (setf (core-binder-type copy) type-term)
                                            copy)))
                                  (normalized-binders
                                    (loop for binder in binders
                                          for j from 0
                                          for b-env =
                                            (semantic-env-extend
                                             idx-env (subseq payload-values 0 j))
                                          collect
                                          (let* ((type-value
                                                   (eval-core
                                                    (core-binder-type binder)
                                                    b-env global-env))
                                                 (type-term
                                                   (readback-value
                                                    type-value
                                                    (+ depth bc j)))
                                                 (copy (copy-core-binder binder)))
                                            (setf (core-binder-type copy) type-term)
                                            copy)))
                                  (body-term
                                    (readback-value
                                     (eval-core
                                      (core-case-alternative-body alternative)
                                      body-env global-env)
                                     (+ depth bc pc))))
                             (make-core-case-alternative
                              :constructor-name
                              (core-case-alternative-constructor-name alternative)
                              :constructor-unique-id
                              (core-case-alternative-constructor-unique-id alternative)
                              :binders normalized-binders
                              :index-binders normalized-index-binders
                              :impossible-p
                              (core-case-alternative-impossible-p alternative)
                              :body body-term
                              :span (core-case-alternative-span alternative))))))))))
    (make-core-case
     :scrutinee (readback-value scrutinee depth)
     :scrutinee-type
     (readback-value
      (eval-core (core-case-scrutinee-type term) base-env global-env)
      depth)
     :result-type
     (readback-value
      (eval-core (core-case-result-type term) base-env global-env)
      depth)
     :motive (when (core-case-motive term)
               (readback-value
                (eval-core (core-case-motive term) base-env global-env)
                depth))
     :alternatives alternatives
     :span (core-case-span term))))

(defun readback-lam-group (lam depth)
  (let* ((original-binders (sem-lam-group-binders lam))
         (closure-env (sem-lam-group-env lam))
         (global-env (sem-lam-group-global-env lam))
         (prior-values nil)
         (current-depth depth)
         (out-binders nil))
    (dolist (binder original-binders)
      (let* ((type-env (semantic-env-extend closure-env prior-values))
             (type-value (eval-core (core-binder-type binder)
                                    type-env
                                    global-env))
             (type-term (readback-value type-value current-depth))
             (copy (copy-core-binder binder)))
        (setf (core-binder-type copy) type-term)
        (push copy out-binders)
        (let ((fresh (make-sem-neutral-var current-depth)))
          (setf prior-values (append prior-values (list fresh))))
        (incf current-depth)))
    (let* ((body-value (apply-semantic-function lam prior-values))
           (body-term (readback-value body-value current-depth)))
      (make-core-lam-group
       :binders (nreverse out-binders)
       :body body-term
       :span (sem-lam-group-span lam)))))

(defun readback-meta-term (meta-value depth)
  (let* ((base (make-core-meta
                :cell (sem-meta-cell meta-value)
                :span (sem-meta-span meta-value)))
         (arguments (sem-meta-arguments meta-value)))
    (if (null arguments)
        base
        (make-core-app-group
         :function base
         :arguments (mapcar (lambda (argument)
                              (readback-value argument depth))
                            arguments)
         :span (sem-meta-span meta-value)))))

(defun readback-value-structure (value depth)
  (cond
    ((sem-universe-p value)
     (make-core-universe
      :level (level->core-at (sem-universe-level value) depth)
      :span (sem-universe-span value)))
    ((sem-equal-type-p value)
     (make-equal-type-application
      (readback-value (sem-equal-type-type value) depth)
      (readback-value (sem-equal-type-left value) depth)
      (readback-value (sem-equal-type-right value) depth)
      (sem-equal-type-span value)))
    ((sem-refl-p value)
     (make-core-refl
      :type (readback-value (sem-refl-type value) depth)
      :value (readback-value (sem-refl-value value) depth)
      :span (sem-refl-span value)))
    ((sem-blocked-rewrite-p value)
     (make-core-rewrite
      :motive (readback-value (sem-blocked-rewrite-motive value) depth)
      :proof (readback-value (sem-blocked-rewrite-proof value) depth)
      :value (readback-value (sem-blocked-rewrite-value value) depth)
      :span (sem-blocked-rewrite-span value)))
    ((sem-acc-type-p value)
     (make-core-acc
      :types (mapcar (lambda (type-value)
                       (readback-value type-value depth))
                     (sem-acc-type-types value))
      :relation (readback-value (sem-acc-type-relation value) depth)
      :indices (mapcar (lambda (index-value)
                         (readback-value index-value depth))
                       (sem-acc-type-indices value))
      :span (sem-acc-type-span value)))
    ((sem-acc-intro-p value)
     (make-core-acc-intro
      :types (mapcar (lambda (type-value)
                       (readback-value type-value depth))
                     (sem-acc-intro-types value))
      :relation (readback-value (sem-acc-intro-relation value) depth)
      :indices (mapcar (lambda (index-value)
                         (readback-value index-value depth))
                       (sem-acc-intro-indices value))
      :below (readback-value (sem-acc-intro-below value) depth)
      :span (sem-acc-intro-span value)))
    ((sem-blocked-wf-rec-p value)
     (make-core-wf-rec
      :evidence (readback-value (sem-blocked-wf-rec-evidence value) depth)
      :step (readback-value (sem-blocked-wf-rec-step value) depth)
      :indices (mapcar (lambda (index-value)
                         (readback-value index-value depth))
                       (sem-blocked-wf-rec-indices value))
      :span (sem-blocked-wf-rec-span value)))
    ((sem-wf-rec-closure-p value)
     (let* ((domains (sem-wf-rec-closure-types value))
            (relation (sem-wf-rec-closure-relation value))
            (indices (sem-wf-rec-closure-indices value))
            (below (sem-wf-rec-closure-below value))
            (step (sem-wf-rec-closure-step value))
            (arity (sem-wf-rec-closure-arity value))
            (span (sem-wf-rec-closure-span value))
            (y-neutrals
              (loop for i from 0 below arity
                    collect (make-sem-neutral-var (+ depth i))))
            (y-binders
              (loop for domain in domains
                    for i from 0
                    collect (make-core-binder
                             :name (if (= arity 1)
                                       "$wf-y"
                                       (format nil "$wf-y~D" i))
                             :type (readback-value domain (+ depth i))
                             :multiplicity (if (sem-universe-p domain)
                                               :erased
                                               :default)
                             :visibility :explicit
                             :span span)))
            (rel-type
              (apply-semantic-function relation (append y-neutrals indices)))
            (proof-binder
              (make-core-binder
               :name "$wf-proof"
               :type (readback-value rel-type (+ depth arity))
               :multiplicity :erased
               :visibility :explicit
               :span span))
            (p-neutral (make-sem-neutral-var (+ depth arity)))
            (body-val
              (eval-wf-rec-value
               (apply-semantic-function below (append y-neutrals (list p-neutral)))
               step
               y-neutrals
               span)))
       (make-core-lam-group
        :binders (append y-binders (list proof-binder))
        :body (readback-value body-val (+ depth arity 1))
        :span span)))
    ((sem-pi-group-p value)
     (readback-pi-group value depth))
    ((sem-record-type-p value)
     (readback-record-type value depth))
    ((sem-choice-type-p value)
     (readback-choice value depth))
    ((sem-multiplicity-type-p value)
     (make-core-multiplicity
      :kind (sem-multiplicity-type-multiplicity value)
      :type (readback-value (sem-multiplicity-type-type value) depth)
      :span (sem-multiplicity-type-span value)))
    ((sem-newtype-type-p value)
     (readback-newtype value depth))
    ((sem-constructor-p value)
     (make-core-constructor
      :owner (readback-value (sem-constructor-owner value) depth)
      :name (sem-constructor-name value)
      :unique-id (sem-constructor-unique-id value)
      :arguments (mapcar (lambda (argument)
                           (readback-value argument depth))
                         (sem-constructor-arguments value))
      :span (sem-constructor-span value)))
    ((sem-blocked-case-p value)
     (readback-blocked-case value depth))
    ((sem-cell-p value)
     (readback-value (force-semantic-value value) depth))
    ((sem-lam-group-p value)
     (readback-lam-group value depth))
    ((sem-record-value-p value)
     (make-core-record-value
      :entries (mapcar
                (lambda (entry)
                  (make-core-record-entry
                   :name (sem-record-entry-name entry)
                   :value (readback-value (sem-record-entry-value entry)
                                          depth)
                   :span (sem-record-entry-span entry)))
                (sem-record-value-entries value))
      :span (sem-record-value-span value)))
    ((sem-meta-p value)
     (readback-meta-term value depth))
    ((sem-neutral-p value)
     (readback-neutral value depth))
    ((sem-literal-p value)
     (make-core-literal
      :kind (sem-literal-kind value)
      :value (sem-literal-value value)
      :span (sem-literal-span value)))
    ((or (sem-level-zero-p value)
         (sem-level-succ-p value)
         (sem-level-max-p value)
         (sem-level-neutral-p value)
         (sem-level-omega-p value))
     (level->core-at value depth))
    (t
     (error 'core-eval-error
            :kind :invalid-value
            :message "cannot read back unknown semantic value"))))

(defun readback-value (value depth)
  (let* ((value (force-semantic-value value))
         (source (semantic-type-source value)))
    (if source
        (readback-source-frame source depth nil)
        (readback-value-structure value depth))))

(defun readback-value-expanded (value depth)
  (let* ((value (force-semantic-value value))
         (source (semantic-type-source value)))
    (cond
      ((null source)
       (readback-value-structure value depth))
      ((not (sem-type-source-expandable-p source))
       (readback-source-frame source depth nil))
      ((sem-type-source-inner source)
       (readback-source-frame (sem-type-source-inner source) depth nil))
      (t
       (readback-value-structure value depth)))))

(defun readback-pi-eta (type value depth)
  (let* ((term (sem-pi-group-term type))
         (original-binders (core-pi-group-binders term))
         (prior-values nil)
         (current-depth depth)
         (out-binders nil))
    (dolist (binder original-binders)
      (let* ((domain-value (instantiate-pi-domain type prior-values))
             (domain-term (readback-value domain-value current-depth))
             (copy (copy-core-binder binder)))
        (setf (core-binder-type copy) domain-term)
        (push copy out-binders)
        (let ((fresh (make-sem-neutral-var current-depth)))
          (setf prior-values (append prior-values (list fresh))))
        (incf current-depth)))
    (let* ((applied (apply-semantic-function value prior-values))
           (result-type (instantiate-pi-result type prior-values))
           (body-term (readback-at result-type applied current-depth)))
      (make-core-lam-group
       :binders (nreverse out-binders)
       :body body-term
       :span (sem-pi-group-span type)))))

(defun readback-record-eta (type value depth)
  (let* ((term (sem-record-type-term type))
         (fields (core-record-type-fields term))
         (prior-values nil)
         (entries nil))
    (loop for field in fields
          for index from 0
          do (let* ((key (core-field-name field))
                    (field-type-value
                      (instantiate-record-field-type type index prior-values))
                    (field-value (project-semantic-record value key))
                    (field-term (readback-at field-type-value
                                             field-value
                                             depth)))
               (push (make-core-record-entry
                      :name key
                      :value field-term)
                     entries)
               (setf prior-values
                     (append prior-values (list field-value)))))
    (make-core-record-value
     :entries (nreverse entries)
     :span (sem-record-type-span type))))

(defun readback-at (type value depth)
  (cond
    ((sem-pi-group-p type)
     (readback-pi-eta type value depth))
    ((sem-record-type-p type)
     (readback-record-eta type value depth))
    (t
     (readback-value value depth))))

(defun normalize-core (term global-env &key (env nil) (depth 0))
  (readback-value (eval-core term env global-env) depth))

(defun normalize-at (type-term term global-env &key (env nil) (depth 0))
  (let* ((type-value (eval-core type-term env global-env))
         (value (eval-core term env global-env)))
    (readback-at type-value value depth)))
