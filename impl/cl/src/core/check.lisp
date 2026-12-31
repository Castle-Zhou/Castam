(in-package #:castam)

(defun kernel-level-contains-binder-p (level min-depth max-depth)
  (when (< min-depth max-depth)
    (cond
      ((or (sem-level-zero-p level) (sem-level-omega-p level)) nil)
      ((sem-level-succ-p level)
       (kernel-level-contains-binder-p
        (sem-level-succ-argument level) min-depth max-depth))
      ((sem-level-max-p level)
       (or (kernel-level-contains-binder-p
            (sem-level-max-left level) min-depth max-depth)
           (kernel-level-contains-binder-p
            (sem-level-max-right level) min-depth max-depth)))
      ((sem-level-neutral-p level)
       (let ((value (sem-level-neutral-value level)))
         (loop for depth from min-depth below max-depth
               thereis (kernel-semantic-contains-level-p value depth))))
      (t nil))))

(defun kernel-level-close-binder-levels (levels base-depth final-depth)
  (if (some (lambda (level)
              (kernel-level-contains-binder-p level base-depth final-depth))
            levels)
      (make-sem-level-omega)
      (kernel-level-max-list levels)))

(defun kernel-infer-pi-group (global-env context term)
  (let ((cur context)
        (base-depth (kernel-context-depth context))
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
         :level (kernel-level-close-binder-levels
                 all-levels base-depth (kernel-context-depth cur))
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
        (base-depth (kernel-context-depth context))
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
                 :span (core-field-span field))))))
    (make-sem-universe
     :level (kernel-level-close-binder-levels
             (nreverse levels) base-depth (kernel-context-depth cur))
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
               (kernel-make-lazy-value
                global-env context value-term
                :name (core-binder-name binder)
                :span (core-binder-span binder)))
             (inner-context
               (kernel-context-extend
                context
                (core-binder-name binder)
                binder-type
                :multiplicity (core-binder-multiplicity binder)
                :visibility (core-binder-visibility binder)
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
        (base-depth (kernel-context-depth context))
        (max-proof-depth (kernel-context-depth context))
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
                                :multiplicity (if (or (eq mult :erased)
                                                      (sem-universe-p rt))
                                                  :erased
                                                  mult)
                                :visibility :explicit
                                :span (core-constructor-spec-span spec))))
                (dolist (pb proof-binders)
                  (unless (eq (core-binder-multiplicity pb) :erased)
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
                             :multiplicity :erased
                             :visibility :implicit
                             :span (core-binder-span pb))))))
                (setf max-proof-depth
                      (max max-proof-depth
                           (kernel-context-depth proof-context)))))))))
    (make-sem-universe
     :level (kernel-level-close-binder-levels
             (nreverse levels) base-depth max-proof-depth)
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
                               :span (core-binder-span binder))))
               (loop for pb in proof-binders
                     for binder in tail-binders
                     for j from 0
                     do (let ((expected-proof-type
                                (force-semantic-value
                                 (eval-core (core-binder-type pb)
                                            proof-env choice-global-env))))
                          (unless (eq (core-binder-multiplicity binder) :erased)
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
                                 :multiplicity :erased
                                 :visibility (core-binder-visibility binder)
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
                          :span span)))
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
                               :multiplicity :erased :visibility :explicit
                               :definition kval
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
                              (unless (eq (core-binder-multiplicity binder) :erased)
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
                                     :multiplicity :erased
                                     :visibility (core-binder-visibility binder)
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
    (unless (eq (level-leq (sem-universe-level type-universe)
                           (make-sem-level-zero))
                :yes)
      (kernel-error :type-mismatch
                    "Refl domain type must inhabit TypeUniverse(0)"
                    :span (or (core-refl-span term)
                              (core-term-span type-term))
                    :term term
                    :expected (make-sem-universe :level (make-sem-level-zero))
                    :actual type-universe
                    :reason :universe-level))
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
                    (unless (or (eq (core-binder-multiplicity proof-binder) :erased)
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
  (%binder-metadata-compatible-p left right))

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
               (kernel-make-lazy-value
                global-env context value-term
                :name (core-binder-name binder)
                :span (core-binder-span binder)))
             (inner-context
              (kernel-context-extend
               context
               (core-binder-name binder)
               binder-type
               :multiplicity (core-binder-multiplicity binder)
               :visibility (core-binder-visibility binder)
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

