(in-package #:castam)

(defun %binder-metadata-compatible-p (left right)
  (and (equal (core-binder-multiplicity left)
              (core-binder-multiplicity right))
       (equal (core-binder-visibility left)
              (core-binder-visibility right))
       (equal (core-binder-role left)
              (core-binder-role right))))

(defun %binder-lists-compatible-p (left-binders right-binders)
  (and (= (length left-binders) (length right-binders))
       (every #'%binder-metadata-compatible-p
              left-binders
              right-binders)))

(defun %pi-group-total-p (pi-value)
  (core-pi-group-total-p (sem-pi-group-term pi-value)))

(defun %pi-group-binders (pi-value)
  (core-pi-group-binders (sem-pi-group-term pi-value)))

(defun %record-type-fields (record-type)
  (core-record-type-fields (sem-record-type-term record-type)))

(defun %type-value-p (value)
  (or (sem-universe-p value)
      (sem-pi-group-p value)
      (sem-record-type-p value)
      (sem-choice-type-p value)
      (sem-newtype-type-p value)
      (sem-equal-type-p value)
      (sem-acc-type-p value)
      (sem-multiplicity-type-p value)
      (sem-meta-p value)))

(defun %peel-multiplicity-type (value)
  (let ((value (force-semantic-value value)))
    (loop while (sem-multiplicity-type-p value)
          do (setf value (force-semantic-value
                          (sem-multiplicity-type-type value))))
    value))

(defun equal-proof-domain-p (value)
  (sem-equal-type-p (%peel-multiplicity-type value)))

(defun acc-proof-domain-p (value)
  (sem-acc-type-p (%peel-multiplicity-type value)))

(defun %neutral-head-type (neutral variable-types)
  (let ((head (sem-neutral-head neutral)))
    (case (sem-neutral-head-kind head)
      (:var
       (cdr (assoc (sem-neutral-head-value head) variable-types)))
      (:global
       (handler-case
           (let* ((global-env (sem-neutral-global-env neutral))
                  (definition
                    (and global-env
                         (lookup-core-definition
                          global-env (sem-neutral-head-value head))))
                  (signature
                    (and definition (core-definition-signature definition))))
             (when signature
               (force-semantic-value
                (eval-core signature nil global-env))))
         (error () nil)))
      (t nil))))

(defun neutral-spine-argument-domains (neutral variable-types)
  (handler-case
      (let ((current-type (%neutral-head-type neutral variable-types))
            (results nil))
        (dolist (frame (sem-neutral-spine neutral) (nreverse results))
          (let ((current-type
                  (and current-type (force-semantic-value current-type))))
            (cond
              ((and (sem-pi-group-p current-type)
                    (sem-neutral-app-p frame))
               (let* ((arguments (sem-neutral-app-arguments frame))
                      (binders (%pi-group-binders current-type)))
                 (if (= (length arguments) (length binders))
                     (let ((prior nil)
                           (domains nil))
                       (dolist (argument arguments)
                         (let ((domain
                                 (instantiate-pi-domain current-type prior)))
                           (push domain domains)
                           (setf prior (append prior (list argument)))))
                       (push (nreverse domains) results)
                       (setf current-type
                             (instantiate-pi-result current-type prior)))
                     (progn
                       (push :unknown results)
                       (setf current-type nil)))))
              (t
               (push :unknown results)
               (setf current-type nil))))))
    (error ()
      (make-list (length (sem-neutral-spine neutral))
                 :initial-element :unknown))))

(defun %convert-blocked-rewrite (left right context)
  (multiple-value-bind (ok reason)
      (%convert-canonical (sem-blocked-rewrite-motive left)
                          (sem-blocked-rewrite-motive right)
                          context)
    (unless ok
      (return-from %convert-blocked-rewrite
        (values nil (or reason :rewrite-motive)))))
  (multiple-value-bind (ok reason)
      (%convert-canonical (sem-blocked-rewrite-proof left)
                          (sem-blocked-rewrite-proof right)
                          context)
    (unless ok
      (return-from %convert-blocked-rewrite
        (values nil (or reason :rewrite-proof)))))
  (multiple-value-bind (ok reason)
      (%convert-canonical (sem-blocked-rewrite-value left)
                          (sem-blocked-rewrite-value right)
                          context)
    (unless ok
      (return-from %convert-blocked-rewrite
        (values nil (or reason :rewrite-value)))))
  (values t :equal))

(defun %convert-acc-type (left right context)
  (let ((left-types (sem-acc-type-types left))
        (right-types (sem-acc-type-types right))
        (left-indices (sem-acc-type-indices left))
        (right-indices (sem-acc-type-indices right)))
    (unless (and (= (length left-types) (length right-types))
                 (= (length left-indices) (length right-indices))
                 (= (length left-types) (length left-indices)))
      (return-from %convert-acc-type
        (values nil :acc-arity-mismatch)))
    (loop for left-type in left-types
          for right-type in right-types
          do (multiple-value-bind (ok reason)
                 (%convert-type left-type right-type context)
               (unless ok
                 (return-from %convert-acc-type
                   (values nil (or reason :acc-type-mismatch))))))
    (multiple-value-bind (ok reason)
        (%convert-canonical (sem-acc-type-relation left)
                            (sem-acc-type-relation right)
                            context)
      (unless ok
        (return-from %convert-acc-type
          (values nil (or reason :acc-relation-mismatch)))))
    (loop for domain in left-types
          for left-index in left-indices
          for right-index in right-indices
          do (multiple-value-bind (ok reason)
                 (%convert-value domain left-index right-index context)
               (unless ok
                 (return-from %convert-acc-type
                   (values nil (or reason :acc-index-mismatch))))))
    (values t :equal)))

(defun %convert-equal-type (left right context)
  (multiple-value-bind (ok reason)
      (%convert-type (sem-equal-type-type left)
                     (sem-equal-type-type right)
                     context)
    (unless ok
      (return-from %convert-equal-type
        (values nil (or reason :equal-type-mismatch)))))
  (let ((domain (sem-equal-type-type left)))
    (multiple-value-bind (ok reason)
        (%convert-value domain
                        (sem-equal-type-left left)
                        (sem-equal-type-left right)
                        context)
      (unless ok
        (return-from %convert-equal-type
          (values nil (or reason :equal-left-mismatch)))))
    (multiple-value-bind (ok reason)
        (%convert-value domain
                        (sem-equal-type-right left)
                        (sem-equal-type-right right)
                        context)
      (unless ok
        (return-from %convert-equal-type
          (values nil (or reason :equal-right-mismatch)))))
    (values t :equal)))

(defun %safe-apply (function arguments)
  (handler-case
      (values (apply-semantic-function function arguments) t)
    (core-eval-error ()
      (values nil nil))))

(defun %safe-project (record key)
  (handler-case
      (values (project-semantic-record record key) t :equal)
    (core-eval-error (condition)
      (values nil nil
              (if (eq (core-eval-error-kind condition) :missing-field)
                  :field-mismatch
                  :head-mismatch)))))

(defun %check-pi-value (pi-type value)
  (cond
    ((or (sem-neutral-p value)
         (sem-wf-rec-closure-p value))
     nil)
    ((sem-lam-group-p value)
     (if (%binder-lists-compatible-p
          (%pi-group-binders pi-type)
          (sem-lam-group-binders value))
         nil
         :binder-mismatch))
    (t
     :head-mismatch)))

(defun %literal-values-equal-p (left right)
  (and (eq (sem-literal-kind left)
           (sem-literal-kind right))
       (case (sem-literal-kind left)
         ((:integer :float)
          (= (sem-literal-value left)
             (sem-literal-value right)))
         (:string
          (string= (sem-literal-value left)
                   (sem-literal-value right)))
         (:character
          (char= (sem-literal-value left)
                 (sem-literal-value right)))
         (otherwise nil))))

(defun %convert-meta (left right context)
  (unless (meta-cell-same-p (sem-meta-cell left) (sem-meta-cell right))
    (return-from %convert-meta (values nil :meta-mismatch)))
  (let ((left-args (sem-meta-arguments left))
        (right-args (sem-meta-arguments right)))
    (unless (= (length left-args) (length right-args))
      (return-from %convert-meta (values nil :meta-argument-mismatch)))
    (loop for left-arg in left-args
          for right-arg in right-args
          do (multiple-value-bind (ok reason)
                 (%convert-canonical left-arg right-arg context)
               (unless ok
                 (return-from %convert-meta
                   (values nil (or reason :meta-argument-mismatch))))))
    (values t :equal)))

(defun %convert-value (type left right context)
  (setf type (force-semantic-value type)
        left (force-semantic-value left)
        right (force-semantic-value right))
  (cond
    ((or (equal-proof-domain-p type)
         (acc-proof-domain-p type))
     (values t :equal))
    ((sem-pi-group-p type)
     (let ((reason (%check-pi-value type left)))
       (unless (null reason)
         (return-from %convert-value (values nil reason))))
     (let ((reason (%check-pi-value type right)))
       (unless (null reason)
         (return-from %convert-value (values nil reason))))
     (let* ((fresh-variables nil)
            (prior-domains nil)
            (left-applied nil)
            (right-applied nil))
       (loop repeat (length (%pi-group-binders type))
             do (let* ((domain (instantiate-pi-domain type prior-domains))
                       (fresh (compare-fresh-variable context domain)))
                  (push fresh fresh-variables)
                  (setf prior-domains (append prior-domains (list fresh)))))
       (setf fresh-variables (nreverse fresh-variables))
       (multiple-value-bind (value ok)
           (%safe-apply left fresh-variables)
         (unless ok
           (return-from %convert-value (values nil :head-mismatch)))
         (setf left-applied value))
       (multiple-value-bind (value ok)
           (%safe-apply right fresh-variables)
         (unless ok
           (return-from %convert-value (values nil :head-mismatch)))
         (setf right-applied value))
       (let ((result-type (instantiate-pi-result type fresh-variables)))
         (%convert-value result-type
                         left-applied
                         right-applied
                         context))))
    ((sem-choice-type-p type)
     (cond
       ((and (sem-constructor-p left) (sem-constructor-p right))
        (unless (and (string= (sem-constructor-name left)
                              (sem-constructor-name right))
                     (equal (sem-constructor-unique-id left)
                            (sem-constructor-unique-id right)))
          (return-from %convert-value
            (values nil :constructor-mismatch)))
        (unless (and (sem-constructor-owner left)
                     (sem-constructor-owner right))
          (return-from %convert-value
            (values nil :head-mismatch)))
        (multiple-value-bind (owner-ok owner-reason)
            (%convert-type (sem-constructor-owner left) type context)
          (unless owner-ok
            (return-from %convert-value
              (values nil (or owner-reason :constructor-owner-mismatch)))))
        (multiple-value-bind (owner-ok owner-reason)
            (%convert-type (sem-constructor-owner right) type context)
          (unless owner-ok
            (return-from %convert-value
              (values nil (or owner-reason :constructor-owner-mismatch)))))
        (let* ((spec (find-choice-constructor-spec-by-key
                      type
                      (sem-constructor-name left)
                      (sem-constructor-unique-id left)))
               (left-args (sem-constructor-arguments left))
               (right-args (sem-constructor-arguments right))
               (payload-types (when spec
                                (eval-choice-payload-types type spec)))
               (proof-binders (when spec
                                (core-constructor-spec-proof-binders spec)))
               (runtime-arity (length payload-types))
               (total-arity (+ runtime-arity (length proof-binders))))
          (unless spec
            (return-from %convert-value
              (values nil :constructor-mismatch)))
          (unless (= (length left-args) (length right-args) total-arity)
            (return-from %convert-value
              (values nil :constructor-arity)))
          (let ((left-runtime (subseq left-args 0 runtime-arity))
                (right-runtime (subseq right-args 0 runtime-arity))
                (left-proofs (subseq left-args runtime-arity))
                (right-proofs (subseq right-args runtime-arity)))
            (loop for left-arg in left-runtime
                  for right-arg in right-runtime
                  for payload-type in payload-types
                  do (multiple-value-bind (ok reason)
                         (%convert-value payload-type left-arg right-arg context)
                       (unless ok
                         (return-from %convert-value
                           (values nil (or reason :constructor-payload))))))
            (when proof-binders
              (let ((proof-types
                      (eval-choice-proof-types
                       type spec left-runtime left-proofs)))
                (loop for left-arg in left-proofs
                      for right-arg in right-proofs
                      for proof-type in proof-types
                      do (multiple-value-bind (ok reason)
                             (%convert-value proof-type left-arg right-arg context)
                           (unless ok
                             (return-from %convert-value
                               (values nil (or reason :constructor-payload)))))))))
          (values t :equal)))
       ((and (sem-neutral-p left) (sem-neutral-p right))
        (%convert-neutral left right context))
       ((and (sem-blocked-case-p left) (sem-blocked-case-p right))
        (%convert-blocked-case left right context))
       (t
        (%convert-canonical left right context))))
    ((sem-newtype-type-p type)
     (%convert-value (sem-newtype-type-underlying type)
                     left right context))
    ((sem-record-type-p type)
     (let ((fields (%record-type-fields type))
           (prior-values nil))
       (loop for field in fields
             for index from 0
             do (let* ((key (core-field-name field))
                       (left-field nil)
                       (right-field nil))
                  (multiple-value-bind (value ok reason)
                      (%safe-project left key)
                    (unless ok
                      (return-from %convert-value (values nil reason)))
                    (setf left-field value))
                  (multiple-value-bind (value ok reason)
                      (%safe-project right key)
                    (unless ok
                      (return-from %convert-value (values nil reason)))
                    (setf right-field value))
                  (let ((field-type
                          (instantiate-record-field-type type
                                                         index
                                                         prior-values)))
                    (multiple-value-bind (ok reason)
                        (%convert-value field-type
                                        left-field
                                        right-field
                                        context)
                      (unless ok
                        (return-from %convert-value (values nil reason)))))
                  (setf prior-values
                        (append prior-values (list left-field)))))
       (values t :equal)))
    (t
     (%convert-canonical left right context))))

(defun %unfold-neutral-global-application (neutral)
  (when (and (sem-neutral-p neutral)
             (eq (sem-neutral-head-kind (sem-neutral-head neutral)) :global)
             (sem-neutral-spine neutral)
             (every #'sem-neutral-app-p (sem-neutral-spine neutral)))
    (let* ((global-env (sem-neutral-global-env neutral))
           (id (sem-neutral-head-value (sem-neutral-head neutral)))
           (definition (and global-env (lookup-core-definition global-env id))))
      (when (unfold-definition-p definition)
        (handler-case
            (let ((val (eval-core (core-definition-body definition) nil global-env)))
              (dolist (frame (sem-neutral-spine neutral) val)
                (setf val (apply-semantic-function
                           val (sem-neutral-app-arguments frame)))))
          (core-eval-error () nil))))))

(defun %convert-type (left right context)
  (setf left (force-semantic-value left)
        right (force-semantic-value right))
  (when (eq left right)
    (return-from %convert-type (values t :equal)))
  (cond
    ((and (sem-meta-p left) (sem-meta-p right))
     (%convert-meta left right context))
    ((or (sem-meta-p left) (sem-meta-p right))
     (values nil :meta-mismatch))
    ((and (sem-universe-p left) (sem-universe-p right))
     (if (and (eq (level-leq (sem-universe-level left)
                             (sem-universe-level right))
                  :yes)
              (eq (level-leq (sem-universe-level right)
                             (sem-universe-level left))
                  :yes))
         (values t :equal)
         (values nil :universe-level)))
    ((and (sem-multiplicity-type-p left)
          (sem-multiplicity-type-p right))
     (unless (eq (sem-multiplicity-type-multiplicity left)
                 (sem-multiplicity-type-multiplicity right))
       (return-from %convert-type (values nil :multiplicity-mismatch)))
     (%convert-type (sem-multiplicity-type-type left)
                    (sem-multiplicity-type-type right)
                    context))
    ((or (sem-multiplicity-type-p left)
         (sem-multiplicity-type-p right))
     (values nil :multiplicity-mismatch))
    ((and (sem-equal-type-p left) (sem-equal-type-p right))
     (%convert-equal-type left right context))
    ((or (sem-equal-type-p left) (sem-equal-type-p right))
     (values nil :head-mismatch))
    ((and (sem-acc-type-p left) (sem-acc-type-p right))
     (%convert-acc-type left right context))
    ((or (sem-acc-type-p left) (sem-acc-type-p right))
     (values nil :head-mismatch))
    ((or (sem-newtype-type-p left) (sem-newtype-type-p right))
     (unless (and (sem-newtype-type-p left)
                  (sem-newtype-type-p right))
       (return-from %convert-type (values nil :nominal-mismatch)))
     (let ((left-id (sem-newtype-type-nominal-id left))
           (right-id (sem-newtype-type-nominal-id right)))
       (unless (and left-id right-id (equal left-id right-id))
         (return-from %convert-type (values nil :nominal-mismatch)))
       (%convert-type (sem-newtype-type-underlying left)
                      (sem-newtype-type-underlying right)
                      context)))
    ((and (sem-pi-group-p left) (sem-pi-group-p right))
     (when (and (eq (sem-pi-group-term left) (sem-pi-group-term right))
                (null (sem-pi-group-env left))
                (null (sem-pi-group-env right)))
       (return-from %convert-type (values t :equal)))
     (unless (equal (%pi-group-total-p left)
                    (%pi-group-total-p right))
       (return-from %convert-type
         (values nil :total-mismatch)))
     (unless (equal
              (core-pi-group-result-multiplicity
               (sem-pi-group-term left))
              (core-pi-group-result-multiplicity
               (sem-pi-group-term right)))
       (return-from %convert-type
         (values nil :multiplicity-mismatch)))
     (unless (equal
              (core-pi-group-multiplicity (sem-pi-group-term left))
              (core-pi-group-multiplicity (sem-pi-group-term right)))
       (return-from %convert-type
         (values nil :multiplicity-mismatch)))
     (unless (%binder-lists-compatible-p
              (%pi-group-binders left)
              (%pi-group-binders right))
       (return-from %convert-type
         (values nil :binder-mismatch)))
     (let ((prior-values nil)
           (binder-count (length (%pi-group-binders left))))
       (loop for index from 0 below binder-count
             do (let* ((left-domain
                         (instantiate-pi-domain left prior-values))
                       (right-domain
                         (instantiate-pi-domain right prior-values)))
                  (multiple-value-bind (ok reason)
                      (%convert-type left-domain right-domain context)
                    (unless ok
                      (return-from %convert-type
                        (values nil reason))))
                  (setf prior-values
                        (append prior-values
                                (list (compare-fresh-variable
                                       context left-domain))))))
       (let ((left-result (instantiate-pi-result left prior-values))
             (right-result (instantiate-pi-result right prior-values)))
         (%convert-type left-result right-result context))))
    ((and (sem-choice-type-p left) (sem-choice-type-p right))
     (let ((left-id (sem-choice-type-nominal-id left))
           (right-id (sem-choice-type-nominal-id right))
           (left-source (sem-choice-type-source-global-id left))
           (right-source (sem-choice-type-source-global-id right))
           (left-args (sem-choice-type-source-args left))
           (right-args (sem-choice-type-source-args right))
           (saved-active (compare-context-active-nominal-choices context))
           (pushed-nominal-p nil))
       (when (and (eq (sem-choice-type-term left) (sem-choice-type-term right))
                  (null (sem-choice-type-env left))
                  (null (sem-choice-type-env right))
                  (equal left-id right-id))
         (return-from %convert-type (values t :equal)))
       (when (or left-id right-id)
         (unless (and left-id right-id (equal left-id right-id))
           (return-from %convert-type
             (values nil :nominal-mismatch)))
         (when (and left-source right-source
                    (string= left-source right-source)
                    (string= left-source left-id))
           (unless (= (length left-args) (length right-args))
             (return-from %convert-type
               (values nil :source-argument-mismatch)))
           (loop for left-arg in left-args
                 for right-arg in right-args
                 do (multiple-value-bind (ok reason)
                        (%convert-canonical left-arg right-arg context)
                      (unless ok
                        (return-from %convert-type
                          (values nil (or reason :source-argument-mismatch))))))
           (return-from %convert-type (values t :equal)))
         ;; Nominal choice without matching source origin (e.g. implicit parameters,
         ;; readback, or local nominal choice): compare constructor specs & payloads
         ;; with a cycle guard on active nominal IDs.
         (when (member left-id saved-active :test #'equal)
           (let ((env-marker (cons left-id :env))
                 (left-env (sem-choice-type-env left))
                 (right-env (sem-choice-type-env right)))
             (when (or (member env-marker saved-active :test #'equal)
                       (/= (length left-env) (length right-env)))
               (return-from %convert-type (values t :equal)))
             (setf (compare-context-active-nominal-choices context)
                   (cons env-marker saved-active))
             (unwind-protect
                  (loop for le in left-env
                        for re in right-env
                        do (multiple-value-bind (ok reason)
                               (%convert-canonical le re context)
                             (unless ok
                               (return-from %convert-type
                                 (values nil (or reason :source-argument-mismatch))))))
               (setf (compare-context-active-nominal-choices context) saved-active))
             (return-from %convert-type (values t :equal))))
         (setf (compare-context-active-nominal-choices context)
               (cons left-id saved-active)
               pushed-nominal-p t))
       (when (and (null left-id) (null right-id))
         (let* ((left-term (sem-choice-type-term left))
                (right-term (sem-choice-type-term right))
                (pair-active-p
                  (some (lambda (entry)
                          (and (consp entry)
                               (eq (first entry) :structural)
                               (eq (second entry) left-term)
                               (eq (third entry) right-term)))
                        saved-active)))
           (when pair-active-p
             (let ((env-active-p
                     (some (lambda (entry)
                             (and (consp entry)
                                  (eq (first entry) :structural-env)
                                  (eq (second entry) left-term)
                                  (eq (third entry) right-term)))
                           saved-active))
                   (left-env (sem-choice-type-env left))
                   (right-env (sem-choice-type-env right)))
               (when env-active-p
                 (return-from %convert-type (values t :equal)))
               (when (/= (length left-env) (length right-env))
                 (return-from %convert-type (values nil :source-argument-mismatch)))
               (setf (compare-context-active-nominal-choices context)
                     (cons (list :structural-env left-term right-term) saved-active))
               (unwind-protect
                    (loop for le in left-env
                          for re in right-env
                          do (multiple-value-bind (ok reason)
                                 (%convert-canonical le re context)
                               (unless ok
                                 (return-from %convert-type
                                   (values nil (or reason :source-argument-mismatch))))))
                 (setf (compare-context-active-nominal-choices context) saved-active))
               (return-from %convert-type (values t :equal))))
           (setf (compare-context-active-nominal-choices context)
                 (cons (list :structural left-term right-term) saved-active)
                 pushed-nominal-p t)))
       (unwind-protect
            (let ((left-specs (sem-choice-constructor-specs left))
                  (right-specs (sem-choice-constructor-specs right)))
              (unless (= (length left-specs) (length right-specs))
                (return-from %convert-type
                  (values nil :constructor-mismatch)))
              (dolist (left-spec left-specs)
                (let ((right-spec
                        (find-choice-constructor-spec-by-key
                         right
                         (core-constructor-spec-name left-spec)
                         (core-constructor-spec-unique-id left-spec))))
                  (unless right-spec
                    (return-from %convert-type
                      (values nil :constructor-mismatch)))
                  (let ((left-payloads
                          (eval-choice-payload-types left left-spec))
                        (right-payloads
                          (eval-choice-payload-types right right-spec)))
                    (unless (= (length left-payloads) (length right-payloads))
                      (return-from %convert-type
                        (values nil :constructor-arity)))
                    (unless (equal
                             (core-constructor-spec-payload-multiplicities left-spec)
                             (core-constructor-spec-payload-multiplicities right-spec))
                      (return-from %convert-type
                        (values nil :multiplicity-mismatch)))
                    (loop for left-payload in left-payloads
                          for right-payload in right-payloads
                          do (multiple-value-bind (ok reason)
                                 (%convert-type left-payload right-payload context)
                               (unless ok
                                 (return-from %convert-type
                                   (values nil reason)))))
                    (let ((left-proofs (core-constructor-spec-proof-binders left-spec))
                          (right-proofs (core-constructor-spec-proof-binders right-spec)))
                      (unless (= (length left-proofs) (length right-proofs))
                        (return-from %convert-type
                          (values nil :constructor-arity)))
                      (when left-proofs
                        (let* ((runtime-vars
                                 (mapcar (lambda (pt)
                                           (compare-fresh-variable context pt))
                                         left-payloads))
                               (left-env (semantic-env-extend
                                          (sem-choice-type-env left) runtime-vars))
                               (right-env (semantic-env-extend
                                           (sem-choice-type-env right) runtime-vars))
                               (left-genv (sem-choice-type-global-env left))
                               (right-genv (sem-choice-type-global-env right)))
                          (loop for lp in left-proofs
                                for rp in right-proofs
                                do (let ((ltype (force-semantic-value
                                                 (eval-core (core-binder-type lp)
                                                            left-env left-genv)))
                                         (rtype (force-semantic-value
                                                 (eval-core (core-binder-type rp)
                                                            right-env right-genv))))
                                     (multiple-value-bind (ok reason)
                                         (%convert-type ltype rtype context)
                                       (unless ok
                                         (return-from %convert-type
                                           (values nil reason))))
                                     (let ((fresh (compare-fresh-variable context ltype)))
                                       (setf left-env (semantic-env-extend left-env (list fresh))
                                             right-env (semantic-env-extend right-env (list fresh))))))))))))
              (values t :equal))
         (when pushed-nominal-p
           (setf (compare-context-active-nominal-choices context) saved-active)))))
    ((and (sem-record-type-p left) (sem-record-type-p right))
     (when (and (eq (sem-record-type-term left) (sem-record-type-term right))
                (null (sem-record-type-env left))
                (null (sem-record-type-env right)))
       (return-from %convert-type (values t :equal)))
     (let ((left-fields (%record-type-fields left))
           (right-fields (%record-type-fields right)))
       (unless (= (length left-fields) (length right-fields))
         (return-from %convert-type
           (values nil :field-mismatch)))
       (let ((left-env (sem-record-type-env left))
             (right-env (sem-record-type-env right))
             (left-genv (sem-record-type-global-env left))
             (right-genv (sem-record-type-global-env right)))
         (loop for left-field in left-fields
               for right-field in right-fields
               do (unless (and
                           (equal (core-field-name left-field)
                                  (core-field-name right-field))
                           (equal (core-field-multiplicity
                                   left-field)
                                  (core-field-multiplicity
                                   right-field)))
                    (return-from %convert-type
                      (values nil :field-mismatch)))
                  (let ((left-type
                          (eval-core (core-field-type left-field)
                                     left-env left-genv))
                        (right-type
                          (eval-core (core-field-type right-field)
                                     right-env right-genv)))
                    (multiple-value-bind (ok reason)
                        (%convert-type left-type right-type context)
                      (unless ok
                        (return-from %convert-type
                          (values nil reason)))))
                  (let ((fresh (compare-fresh-variable context)))
                    (setf left-env (cons fresh left-env)
                          right-env (cons fresh right-env))))
         (values t :equal))))
    ((and (sem-neutral-p left) (sem-neutral-p right))
     (%convert-neutral left right context))
    ((and (sem-blocked-case-p left) (sem-blocked-case-p right))
     (%convert-blocked-case left right context))
    ((and (sem-blocked-case-p left) (sem-neutral-p right))
     (let ((unfolded (%unfold-neutral-global-application right)))
       (if (sem-blocked-case-p unfolded)
           (%convert-blocked-case left unfolded context)
           (values nil :head-mismatch))))
    ((and (sem-neutral-p left) (sem-blocked-case-p right))
     (let ((unfolded (%unfold-neutral-global-application left)))
       (if (sem-blocked-case-p unfolded)
           (%convert-blocked-case unfolded right context)
           (values nil :head-mismatch))))
    (t
     (values nil :type-head-mismatch))))

(defun %convert-blocked-case (left right context)
  (let ((left-scrutinee (sem-blocked-case-scrutinee left))
        (right-scrutinee (sem-blocked-case-scrutinee right))
        (left-term (sem-blocked-case-term left))
        (right-term (sem-blocked-case-term right)))
    (multiple-value-bind (ok reason)
        (%convert-canonical left-scrutinee right-scrutinee context)
      (unless ok
        (return-from %convert-blocked-case
          (values nil (or reason :blocked-case-scrutinee)))))
    (let ((left-alts (core-case-alternatives left-term))
          (right-alts (core-case-alternatives right-term)))
      (unless (= (length left-alts) (length right-alts))
        (return-from %convert-blocked-case
          (values nil :case-alternative-mismatch)))
      (loop for left-alt in left-alts
            for right-alt in right-alts
            do (unless (and
                        (string= (core-case-alternative-constructor-name left-alt)
                                 (core-case-alternative-constructor-name right-alt))
                        (equal (core-case-alternative-constructor-unique-id left-alt)
                               (core-case-alternative-constructor-unique-id right-alt)))
                 (return-from %convert-blocked-case
                   (values nil :case-alternative-mismatch)))
               (let* ((binder-count
                        (length (core-case-alternative-binders left-alt)))
                      (right-binder-count
                        (length (core-case-alternative-binders right-alt)))
                      (index-count
                        (length (core-case-alternative-index-binders left-alt)))
                      (right-index-count
                        (length (core-case-alternative-index-binders right-alt))))
                 (unless (and (= binder-count right-binder-count)
                              (= index-count right-index-count))
                   (return-from %convert-blocked-case
                     (values nil :case-alternative-mismatch)))
                 (let* ((fresh-variables
                          (loop repeat binder-count
                                collect (compare-fresh-variable context)))
                        (index-values
                          (loop repeat index-count
                                collect (compare-fresh-variable context)))
                        (left-env
                          (if (plusp index-count)
                              (case-branch-env
                               (sem-blocked-case-env left)
                               index-values fresh-variables)
                              (semantic-env-extend
                               (sem-blocked-case-env left)
                               fresh-variables)))
                        (right-env
                          (if (plusp index-count)
                              (case-branch-env
                               (sem-blocked-case-env right)
                               index-values fresh-variables)
                              (semantic-env-extend
                               (sem-blocked-case-env right)
                               fresh-variables)))
                        (left-body
                          (eval-core
                           (core-case-alternative-body left-alt)
                           left-env
                           (sem-blocked-case-global-env left)))
                        (right-body
                          (eval-core
                           (core-case-alternative-body right-alt)
                           right-env
                           (sem-blocked-case-global-env right))))
                   (multiple-value-bind (ok reason)
                       (%convert-canonical left-body right-body context)
                     (unless ok
                       (return-from %convert-blocked-case
                         (values nil (or reason :blocked-case-branch)))))))))
    (values t :equal)))

(defun %convert-canonical (left right context)
  (setf left (force-semantic-value left)
        right (force-semantic-value right))
  (when (eq left right)
    (return-from %convert-canonical (values t :equal)))
  (cond
    ((and (sem-meta-p left) (sem-meta-p right))
     (%convert-meta left right context))
    ((or (sem-meta-p left) (sem-meta-p right))
     (values nil :meta-mismatch))
    ((and (sem-blocked-case-p left) (sem-blocked-case-p right))
     (%convert-blocked-case left right context))
    ((and (sem-blocked-case-p left) (sem-neutral-p right))
     (let ((unfolded (%unfold-neutral-global-application right)))
       (if (sem-blocked-case-p unfolded)
           (%convert-blocked-case left unfolded context)
           (values nil :head-mismatch))))
    ((and (sem-neutral-p left) (sem-blocked-case-p right))
     (let ((unfolded (%unfold-neutral-global-application left)))
       (if (sem-blocked-case-p unfolded)
           (%convert-blocked-case unfolded right context)
           (values nil :head-mismatch))))
    ((and (sem-constructor-p left) (sem-constructor-p right))
     (let ((left-owner (sem-constructor-owner left))
           (right-owner (sem-constructor-owner right)))
       (unless (and (string= (sem-constructor-name left)
                             (sem-constructor-name right))
                    (equal (sem-constructor-unique-id left)
                           (sem-constructor-unique-id right)))
         (return-from %convert-canonical
           (values nil :constructor-mismatch)))
       (multiple-value-bind (owner-ok owner-reason)
           (%convert-type left-owner right-owner context)
         (unless owner-ok
           (return-from %convert-canonical
             (values nil (or owner-reason :constructor-owner-mismatch)))))
       (let* ((left-args (sem-constructor-arguments left))
              (right-args (sem-constructor-arguments right))
              (forced-owner (force-semantic-value left-owner))
              (spec (when (sem-choice-type-p forced-owner)
                      (find-choice-constructor-spec-by-key
                       forced-owner
                       (sem-constructor-name left)
                       (sem-constructor-unique-id left)))))
         (unless (= (length left-args) (length right-args))
           (return-from %convert-canonical
             (values nil :constructor-arity)))
         (if (and spec (core-constructor-spec-proof-binders spec))
             (let* ((payload-types (eval-choice-payload-types forced-owner spec))
                    (runtime-arity (length payload-types))
                    (left-runtime (subseq left-args 0 runtime-arity))
                    (right-runtime (subseq right-args 0 runtime-arity))
                    (left-proofs (subseq left-args runtime-arity))
                    (right-proofs (subseq right-args runtime-arity)))
               (loop for pt in payload-types
                     for larg in left-runtime
                     for rarg in right-runtime
                     do (multiple-value-bind (ok reason)
                            (%convert-value pt larg rarg context)
                          (unless ok
                            (return-from %convert-canonical
                              (values nil (or reason :constructor-payload))))))
               (let ((proof-types
                       (eval-choice-proof-types
                        forced-owner spec left-runtime left-proofs)))
                 (loop for pt in proof-types
                       for larg in left-proofs
                       for rarg in right-proofs
                       do (multiple-value-bind (ok reason)
                              (%convert-value pt larg rarg context)
                            (unless ok
                              (return-from %convert-canonical
                                (values nil (or reason :constructor-payload))))))))
             (loop for left-arg in left-args
                   for right-arg in right-args
                   do (multiple-value-bind (ok reason)
                          (%convert-canonical left-arg right-arg context)
                        (unless ok
                          (return-from %convert-canonical
                            (values nil (or reason :constructor-payload)))))))
         (values t :equal))))
    ((and (sem-literal-p left) (sem-literal-p right))
     (if (%literal-values-equal-p left right)
         (values t :equal)
         (values nil :literal-mismatch)))
    ((or (sem-literal-p left) (sem-literal-p right))
     (values nil :head-mismatch))
    ((and (sem-neutral-p left) (sem-neutral-p right))
     (%convert-neutral left right context))
    ((and (sem-multiplicity-type-p left)
          (sem-multiplicity-type-p right))
     (unless (eq (sem-multiplicity-type-multiplicity left)
                 (sem-multiplicity-type-multiplicity right))
       (return-from %convert-canonical (values nil :multiplicity-mismatch)))
     (%convert-type (sem-multiplicity-type-type left)
                    (sem-multiplicity-type-type right)
                    context))
    ((or (sem-multiplicity-type-p left)
         (sem-multiplicity-type-p right))
     (values nil :multiplicity-mismatch))
    ((and (sem-equal-type-p left) (sem-equal-type-p right))
     (%convert-equal-type left right context))
    ((or (sem-equal-type-p left) (sem-equal-type-p right))
     (values nil :head-mismatch))
    ((and (sem-acc-intro-p left) (sem-acc-intro-p right))
     (let ((left-types (sem-acc-intro-types left))
           (right-types (sem-acc-intro-types right))
           (left-indices (sem-acc-intro-indices left))
           (right-indices (sem-acc-intro-indices right)))
       (unless (and (= (length left-types) (length right-types))
                    (= (length left-indices) (length right-indices))
                    (= (length left-types) (length left-indices)))
         (return-from %convert-canonical
           (values nil :acc-intro-arity)))
       (loop for left-type in left-types
             for right-type in right-types
             do (multiple-value-bind (type-ok type-reason)
                    (%convert-type left-type right-type context)
                  (unless type-ok
                    (return-from %convert-canonical
                      (values nil (or type-reason :acc-intro-type))))))
       (multiple-value-bind (rel-ok rel-reason)
           (%convert-canonical (sem-acc-intro-relation left)
                               (sem-acc-intro-relation right)
                               context)
         (unless rel-ok
           (return-from %convert-canonical
             (values nil (or rel-reason :acc-intro-relation)))))
       (loop for domain in left-types
             for left-index in left-indices
             for right-index in right-indices
             do (multiple-value-bind (idx-ok idx-reason)
                    (%convert-value domain left-index right-index context)
                  (unless idx-ok
                    (return-from %convert-canonical
                      (values nil (or idx-reason :acc-intro-index))))))
       (values t :equal)))
    ((and (sem-blocked-wf-rec-p left) (sem-blocked-wf-rec-p right))
     (multiple-value-bind (ok reason)
         (%convert-canonical (sem-blocked-wf-rec-step left)
                             (sem-blocked-wf-rec-step right)
                             context)
       (unless ok
         (return-from %convert-canonical
           (values nil (or reason :wf-rec-step)))))
     (let ((left-indices (sem-blocked-wf-rec-indices left))
           (right-indices (sem-blocked-wf-rec-indices right)))
       (unless (= (length left-indices) (length right-indices))
         (return-from %convert-canonical
           (values nil :wf-rec-arity)))
       (loop for left-index in left-indices
             for right-index in right-indices
             do (multiple-value-bind (ok reason)
                    (%convert-canonical left-index right-index context)
                  (unless ok
                    (return-from %convert-canonical
                      (values nil (or reason :wf-rec-index))))))
       (values t :equal)))
    ((and (sem-wf-rec-closure-p left) (sem-wf-rec-closure-p right))
     (unless (= (sem-wf-rec-closure-arity left)
                (sem-wf-rec-closure-arity right))
       (return-from %convert-canonical
         (values nil :wf-rec-arity)))
     (%convert-canonical (sem-wf-rec-closure-step left)
                         (sem-wf-rec-closure-step right)
                         context))
    ((and (sem-acc-type-p left) (sem-acc-type-p right))
     (%convert-acc-type left right context))
    ((or (sem-acc-type-p left) (sem-acc-type-p right))
     (values nil :head-mismatch))
    ((and (sem-refl-p left) (sem-refl-p right))
     (multiple-value-bind (ok reason)
         (%convert-type (sem-refl-type left)
                        (sem-refl-type right)
                        context)
       (unless ok
         (return-from %convert-canonical
           (values nil (or reason :refl-type-mismatch)))))
     (%convert-value (sem-refl-type left)
                     (sem-refl-value left)
                     (sem-refl-value right)
                     context))
    ((or (sem-refl-p left) (sem-refl-p right))
     (values nil :head-mismatch))
    ((and (sem-blocked-rewrite-p left)
          (sem-blocked-rewrite-p right))
     (%convert-blocked-rewrite left right context))
    ((and (sem-lam-group-p left) (sem-lam-group-p right))
     (unless (%binder-lists-compatible-p
              (sem-lam-group-binders left)
              (sem-lam-group-binders right))
       (return-from %convert-canonical
         (values nil :binder-mismatch)))
     (let* ((fresh-variables
              (loop repeat (length (sem-lam-group-binders left))
                    collect (compare-fresh-variable context)))
            (left-body (apply-semantic-function left fresh-variables))
            (right-body (apply-semantic-function right fresh-variables)))
       (%convert-canonical left-body right-body context)))
    ((or (sem-lam-group-p left) (sem-lam-group-p right))
     (let* ((closure (if (sem-lam-group-p left) left right))
            (other (if (sem-lam-group-p left) right left)))
       (unless (or (sem-neutral-p other)
                   (sem-wf-rec-closure-p other))
         (return-from %convert-canonical
           (values nil :head-mismatch)))
       (let* ((fresh-variables
                (loop repeat (length (sem-lam-group-binders closure))
                      collect (compare-fresh-variable context)))
              (closure-body (apply-semantic-function closure fresh-variables))
              (other-body (apply-semantic-function other fresh-variables)))
         (%convert-canonical closure-body other-body context))))
    ((and (sem-record-value-p left) (sem-record-value-p right))
     (let ((left-entries (sem-record-value-entries left))
           (right-entries (sem-record-value-entries right)))
       (unless (= (length left-entries) (length right-entries))
         (return-from %convert-canonical
           (values nil :field-mismatch)))
       (loop for left-entry in left-entries
             for right-entry in right-entries
             do (unless (equal (sem-record-entry-name left-entry)
                               (sem-record-entry-name right-entry))
                  (return-from %convert-canonical
                    (values nil :field-mismatch)))
                (multiple-value-bind (ok reason)
                    (%convert-canonical
                     (sem-record-entry-value left-entry)
                     (sem-record-entry-value right-entry)
                     context)
                  (unless ok
                    (return-from %convert-canonical
                      (values nil reason)))))
       (values t :equal)))
    ((or (sem-record-value-p left) (sem-record-value-p right))
     (let* ((record-value (if (sem-record-value-p left) left right))
            (other (if (sem-record-value-p left) right left)))
       (unless (sem-neutral-p other)
         (return-from %convert-canonical
           (values nil :head-mismatch)))
       (dolist (entry (sem-record-value-entries record-value))
         (let ((projected (project-semantic-record
                           other
                           (sem-record-entry-name entry))))
           (multiple-value-bind (ok reason)
               (%convert-canonical (sem-record-entry-value entry)
                                   projected
                                   context)
             (unless ok
               (return-from %convert-canonical
                 (values nil reason))))))
       (values t :equal)))
    ((and (%type-value-p left) (%type-value-p right))
     (%convert-type left right context))
    (t
     (values nil :head-mismatch))))

(defun %convert-neutral (left right context)
  (when (eq left right)
    (return-from %convert-neutral (values t :equal)))
  (unless (and (sem-neutral-p left) (sem-neutral-p right))
    (return-from %convert-neutral (values nil :head-mismatch)))
  (let ((left-head (sem-neutral-head left))
        (right-head (sem-neutral-head right)))
    (unless (eq (sem-neutral-head-kind left-head)
                (sem-neutral-head-kind right-head))
      (return-from %convert-neutral (values nil :head-mismatch)))
    (if (eq (sem-neutral-head-kind left-head) :blocked)
        (multiple-value-bind (ok reason)
            (%convert-canonical (sem-neutral-head-value left-head)
                                (sem-neutral-head-value right-head)
                                context)
          (unless ok
            (return-from %convert-neutral (values nil reason))))
        (unless (equal (sem-neutral-head-value left-head)
                       (sem-neutral-head-value right-head))
          (return-from %convert-neutral (values nil :head-mismatch)))))
  (let ((left-spine (sem-neutral-spine left))
        (right-spine (sem-neutral-spine right)))
    (when (and (null left-spine) (null right-spine))
      (return-from %convert-neutral (values t :equal)))
    (unless (= (length left-spine) (length right-spine))
      (return-from %convert-neutral (values nil :spine-mismatch)))
    (let* ((variable-types
            (and (compare-context-p context)
                 (compare-context-variable-types context)))
           (left-domain-frames
            (neutral-spine-argument-domains left variable-types))
           (right-domain-frames
            (neutral-spine-argument-domains right variable-types)))
    (loop for left-frame in left-spine
          for right-frame in right-spine
          for left-df in left-domain-frames
          for right-df in right-domain-frames
          do (cond
              ((and (sem-neutral-app-p left-frame)
                    (sem-neutral-app-p right-frame))
               (let* ((left-arguments (sem-neutral-app-arguments left-frame))
                      (right-arguments (sem-neutral-app-arguments right-frame))
                      (arg-count (length left-arguments))
                      (use-left
                       (and (listp left-df) (= (length left-df) arg-count)
                            (not (eq left-df :unknown))))
                      (use-right
                       (and (listp right-df) (= (length right-df) arg-count)
                            (not (eq right-df :unknown))))
                      (ldom
                       (if use-left
                           left-df
                           (make-list arg-count)))
                      (rdom
                       (if use-right
                           right-df
                           (make-list arg-count))))
                 (unless (= arg-count (length right-arguments))
                   (return-from %convert-neutral (values nil :spine-mismatch)))
                 (loop for left-argument in left-arguments
                       for right-argument in right-arguments
                       for left-domain in ldom
                       for right-domain in rdom
                       for domain = (cond (use-left left-domain)
                                          (use-right right-domain) (t nil))
                       do (multiple-value-bind (ok reason)
                              (if domain
                                  (%convert-value domain left-argument
                                   right-argument context)
                                  (%convert-canonical left-argument
                                   right-argument context))
                            (declare (ignore reason))
                            (unless ok
                              (return-from %convert-neutral
                                (values nil :spine-mismatch)))))))
              ((and (sem-neutral-projection-p left-frame)
                    (sem-neutral-projection-p right-frame))
               (unless
                   (equal (sem-neutral-projection-key left-frame)
                          (sem-neutral-projection-key right-frame))
                 (return-from %convert-neutral (values nil :spine-mismatch))))
              (t
               (return-from %convert-neutral (values nil :spine-mismatch)))))))
  (values t :equal))

(defun convert-value (type left right &key variable-types)
  (let ((context (make-compare-context :variable-types variable-types)))
    (%convert-value type left right context)))

(defun convert-type (left right &key variable-types)
  (let ((context (make-compare-context :variable-types variable-types)))
    (%convert-type left right context)))

(defun convert-canonical (left right &key variable-types)
  (let ((context (make-compare-context :variable-types variable-types)))
    (%convert-canonical left right context)))

(defun convert-neutral (left right)
  (let ((context (make-compare-context)))
    (%convert-neutral left right context)))

(defun %pi-group-with-total (pi-value total-p)
  (let ((term (sem-pi-group-term pi-value)))
    (if (equal (core-pi-group-total-p term) total-p)
        pi-value
        (let ((copy (copy-sem-pi-group pi-value))
              (term-copy (copy-core-pi-group term)))
          (setf (core-pi-group-total-p term-copy) total-p)
          (setf (sem-pi-group-term copy) term-copy)
          copy))))

(defun semantic-same-representation-p (left right)
  (let ((left (unwrap-semantic-newtype (force-semantic-value left)))
        (right (unwrap-semantic-newtype (force-semantic-value right))))
    (multiple-value-bind (ok reason)
        (convert-type left right)
      (values ok reason))))

(defun type-compatible (actual expected &key variable-types)
  (multiple-value-bind (equal reason)
      (convert-type actual expected :variable-types variable-types)
    (when equal
      (return-from type-compatible (values :yes :equal)))
    (when (and (sem-universe-p actual) (sem-universe-p expected))
      (let ((relation (level-leq (sem-universe-level actual)
                                 (sem-universe-level expected))))
        (return-from type-compatible
          (case relation
            (:yes (values :yes :universe-level))
            (:no (values :no :universe-level))
            (otherwise (values :unknown :blocked-level))))))
    (when (and (sem-pi-group-p actual)
               (sem-pi-group-p expected)
               (%pi-group-total-p actual)
               (not (%pi-group-total-p expected)))
      (let ((stripped-actual (%pi-group-with-total actual nil))
            (stripped-expected (%pi-group-with-total expected nil)))
        (multiple-value-bind (ok sub-reason)
            (convert-type stripped-actual stripped-expected
                          :variable-types variable-types)
          (if ok
              (return-from type-compatible (values :yes :total-subsumption))
              (return-from type-compatible (values :no sub-reason))))))
    (when (and (sem-pi-group-p actual)
               (sem-pi-group-p expected)
               (not (%pi-group-total-p actual))
               (%pi-group-total-p expected))
      (return-from type-compatible (values :no :total-direction)))
    (values :no reason)))
