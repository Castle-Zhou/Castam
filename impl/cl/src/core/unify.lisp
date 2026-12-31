(in-package #:castam)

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
             (and (eq (sem-neutral-head-kind head) :blocked)
                  (kernel-semantic-contains-level-p
                   (sem-neutral-head-value head) level))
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
      ((sem-universe-p value)
       (kernel-semantic-contains-level-p
        (sem-universe-level value) level))
      ((sem-level-succ-p value)
       (kernel-semantic-contains-level-p
        (sem-level-succ-argument value) level))
      ((sem-level-max-p value)
       (or (kernel-semantic-contains-level-p
            (sem-level-max-left value) level)
           (kernel-semantic-contains-level-p
            (sem-level-max-right value) level)))
      ((sem-level-neutral-p value)
       (kernel-semantic-contains-level-p
        (sem-level-neutral-value value) level))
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
  (let* ((*kernel-subst-memo* (make-hash-table :test #'eq))
         (*kernel-subst-memo-target* target-level)
         (*kernel-subst-memo-replacement* replacement)
         (context (ensure-kernel-context context))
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

