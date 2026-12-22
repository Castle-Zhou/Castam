(in-package #:castam)

(declaim (ftype function kernel-reversible-unify kernel-subst-semantic
                kernel-refine-context))

(defstruct core-family-schema
  slot-values
  binder-infos
  choice-type)

(defstruct core-family-info
  family-id
  spine-args
  schemas)

(defstruct core-family-branch-plan
  name
  unique-id
  choice-type
  spec
  base-payload-types
  index-binder-types
  index-patterns)

(defun family-apply-substs (value substitutions)
  (dolist (sub substitutions value)
    (setf value (kernel-subst-semantic value (car sub) (cdr sub)))))

(defun family-bare-var-level (value)
  (let ((value (force-semantic-value value)))
    (when (and (sem-neutral-p value)
               (null (sem-neutral-spine value))
               (eq (sem-neutral-head-kind (sem-neutral-head value)) :var))
      (sem-neutral-head-value (sem-neutral-head value)))))

(defun family-schema-unconstrained-slot-p (schema slot-index)
  (eql (family-bare-var-level
        (nth slot-index (core-family-schema-slot-values schema)))
       slot-index))

(defun family-case-schemas (global-env scrutinee-type)
  (handler-case
      (let ((value (force-semantic-value scrutinee-type)))
        (unless (and (sem-neutral-p value)
                     (eq (sem-neutral-head-kind (sem-neutral-head value)) :global)
                     (sem-neutral-spine value)
                     (every #'sem-neutral-app-p (sem-neutral-spine value)))
          (return-from family-case-schemas nil))
        (family-case-schemas-for-spine
         global-env
         (sem-neutral-head-value (sem-neutral-head value))
         (loop for frame in (sem-neutral-spine value)
               append (sem-neutral-app-arguments frame))))
    (error () nil)))

(defun family-case-schemas-for-spine (global-env family-id spine-args)
  (handler-case
      (let* ((definition (lookup-core-definition global-env family-id))
             (slot-count (length spine-args)))
          (unless (and definition (core-definition-body definition)
                       (plusp slot-count))
            (return-from family-case-schemas-for-spine nil))
          (let ((node (core-definition-body definition))
                (param-binders nil))
            (loop while (and (core-lam-group-p node)
                             (< (length param-binders) slot-count))
                  do (setf param-binders
                           (append param-binders (core-lam-group-binders node)))
                     (setf node (core-lam-group-body node)))
            (unless (= (length param-binders) slot-count)
              (return-from family-case-schemas-for-spine nil))
            (let ((initial-neutrals
                    (loop for i from 0 below slot-count
                          collect (make-sem-neutral-var i)))
                  (env nil))
              (loop for i from 0 below slot-count
                    do (setf env (semantic-env-extend env (list (nth i initial-neutrals)))))
              (labels
                  ((walk (current walk-env binder-infos refinements next-counter)
                     (cond
                       ((core-let-p current)
                        (let* ((val (eval-core (core-let-value current)
                                               walk-env global-env))
                               (next-env (semantic-env-extend walk-env (list val))))
                          (walk (core-let-body current) next-env
                                binder-infos refinements next-counter)))
                       ((core-case-p current)
                        (let ((scr (core-case-scrutinee current)))
                          (unless (core-var-p scr)
                            (return-from walk nil))
                          (let* ((scr-value (nth (core-var-index scr) walk-env))
                                 (level (family-bare-var-level scr-value)))
                            (unless level
                              (return-from walk nil))
                            (let ((case-choice
                                    (eval-core (core-case-scrutinee-type current)
                                               walk-env global-env)))
                              (unless (sem-choice-type-p (force-semantic-value case-choice))
                                (return-from walk nil))
                              (let ((results nil))
                                (dolist (alt (core-case-alternatives current) results)
                                  (unless (core-case-alternative-impossible-p alt)
                                    (let* ((alt-name
                                             (core-case-alternative-constructor-name alt))
                                           (alt-uid
                                             (core-case-alternative-constructor-unique-id alt))
                                           (spec
                                             (find-choice-constructor-spec-by-key
                                              case-choice alt-name alt-uid))
                                           (alt-binders
                                             (core-case-alternative-binders alt))
                                           (bc (length alt-binders))
                                           (levels
                                             (loop for j from 0 below bc
                                                   collect (- (+ next-counter j))))
                                           (fresh-neutrals
                                             (mapcar #'make-sem-neutral-var levels))
                                           (branch-value
                                             (and spec
                                                  (make-sem-constructor
                                                   :owner case-choice
                                                   :owner-term nil
                                                   :name (core-constructor-spec-name spec)
                                                   :unique-id (core-constructor-spec-unique-id spec)
                                                   :arguments fresh-neutrals
                                                   :term nil
                                                   :span (core-case-alternative-span alt)))))
                                      (unless branch-value
                                        (return-from walk nil))
                                      (let ((new-binder-infos
                                              (loop for b in alt-binders
                                                    for wl in levels
                                                    for j from 0
                                                    collect
                                                    (cons wl
                                                          (eval-core
                                                           (core-binder-type b)
                                                           (semantic-env-extend
                                                            walk-env
                                                            (subseq fresh-neutrals 0 j))
                                                           global-env)))))
                                        (let ((sub-schemas
                                                (walk
                                                 (core-case-alternative-body alt)
                                                 (semantic-env-extend walk-env fresh-neutrals)
                                                 (append binder-infos new-binder-infos)
                                                 (append refinements (list (cons level branch-value)))
                                                 (+ next-counter bc))))
                                          (setf results (append results sub-schemas))))))))))))
                       ((core-choice-p current)
                        (let* ((choice (eval-core current walk-env global-env))
                               (choice (force-semantic-value choice)))
                          (unless (sem-choice-type-p choice)
                            (return-from walk nil))
                          (list
                           (make-core-family-schema
                            :slot-values
                            (mapcar (lambda (v)
                                      (family-apply-substs v refinements))
                                    initial-neutrals)
                            :binder-infos
                            (mapcar
                             (lambda (bi)
                               (cons (car bi)
                                     (family-apply-substs (cdr bi) refinements)))
                             binder-infos)
                            :choice-type
                            (family-apply-substs choice refinements)))))
                       (t nil))))
                (let ((schemas (walk node env nil nil 1000000)))
                  (unless (and schemas (every #'core-family-schema-p schemas))
                    (return-from family-case-schemas-for-spine nil))
                  (let ((names
                          (loop for s in schemas
                                append (mapcar #'core-constructor-spec-name
                                               (sem-choice-constructor-specs
                                                (core-family-schema-choice-type s))))))
                    (unless (= (length names)
                               (length (remove-duplicates names :test #'string=)))
                      (return-from family-case-schemas-for-spine nil))
                    (make-core-family-info
                     :family-id family-id
                     :spine-args spine-args
                     :schemas schemas)))))))
    (error () nil)))

(defun family-case-all-candidates (info)
  (loop for schema in (core-family-info-schemas info)
        append (mapcar
                (lambda (spec)
                  (cons schema spec))
                (sem-choice-constructor-specs
                 (core-family-schema-choice-type schema)))))

(defun family-case-branch-plan (info ctor-name ctor-uid base-level)
  (let ((entry
          (find-if
           (lambda (pair)
             (let ((spec (cdr pair)))
               (and (string= (core-constructor-spec-name spec) ctor-name)
                    (equal (core-constructor-spec-unique-id spec) ctor-uid))))
           (family-case-all-candidates info))))
    (unless entry
      (return-from family-case-branch-plan nil))
    (let* ((schema (car entry))
           (spec (cdr entry))
           (slot-count (length (core-family-info-spine-args info)))
           (spine-args (core-family-info-spine-args info))
           (slot-values (core-family-schema-slot-values schema))
           (binder-infos (core-family-schema-binder-infos schema))
           (walk-subst nil))
      (loop for i from 0 below slot-count
            when (family-schema-unconstrained-slot-p schema i)
              do (setf walk-subst
                       (append walk-subst (list (cons i (nth i spine-args))))))
      (loop for bi in binder-infos
            for j from 0
            do (setf walk-subst
                     (append walk-subst
                             (list (cons (car bi)
                                         (make-sem-neutral-var (+ base-level j)))))))
      (let* ((choice-type
               (family-apply-substs (core-family-schema-choice-type schema) walk-subst))
             (base-payload-types
               (mapcar (lambda (pt) (family-apply-substs pt walk-subst))
                       (eval-choice-payload-types
                        (core-family-schema-choice-type schema) spec)))
             (index-binder-types
               (mapcar (lambda (bi) (family-apply-substs (cdr bi) walk-subst))
                       binder-infos))
             (index-patterns
               (loop for i from 0 below slot-count
                     unless (family-schema-unconstrained-slot-p schema i)
                       collect (cons i (family-apply-substs (nth i slot-values)
                                                           walk-subst)))))
        (make-core-family-branch-plan
         :name (core-constructor-spec-name spec)
         :unique-id (core-constructor-spec-unique-id spec)
         :choice-type choice-type
         :spec spec
         :base-payload-types base-payload-types
         :index-binder-types index-binder-types
         :index-patterns index-patterns)))))

(defun family-case-unify-branch (plan spine-args base-level)
  (let ((statuses nil)
        (all-substs nil))
    (dolist (entry (core-family-branch-plan-index-patterns plan))
      (let ((left (family-apply-substs (nth (car entry) spine-args) all-substs))
            (right (family-apply-substs (cdr entry) all-substs)))
        (multiple-value-bind (st subs) (kernel-reversible-unify nil left right)
          (push st statuses)
          (setf all-substs (append all-substs subs)))))
    (let ((status (cond ((member :impossible statuses) :impossible)
                        ((member :unresolved statuses) :unresolved)
                        (t :ok)))
          (context-substitutions
            (remove-if (lambda (s) (>= (car s) base-level)) all-substs))
          (bc (length (core-family-branch-plan-index-binder-types plan))))
      (values
       status
       context-substitutions
       all-substs
       (loop for j from 0 below bc
             collect (family-apply-substs (make-sem-neutral-var (+ base-level j))
                                         all-substs))))))

(defun family-case-plan-index-binder-types (plan substitutions)
  (mapcar (lambda (ty) (family-apply-substs ty substitutions))
          (core-family-branch-plan-index-binder-types plan)))

(defun family-case-plan-payload-types (plan substitutions)
  (mapcar (lambda (ty) (family-apply-substs ty substitutions))
          (core-family-branch-plan-base-payload-types plan)))

(defun family-case-context-refine (context substitutions)
  (let ((current context))
    (dolist (sub substitutions current)
      (setf current (kernel-refine-context current (car sub) (cdr sub))))))

(defun case-alternative-index-values (global-env scrutinee-type-value alternative base-level)
  (let ((index-binders (core-case-alternative-index-binders alternative)))
    (unless index-binders
      (return-from case-alternative-index-values nil))
    (let* ((stv (and scrutinee-type-value (force-semantic-value scrutinee-type-value)))
           (info nil)
           (spine-args nil))
      (cond
        ((and stv (sem-neutral-p stv))
         (setf info (family-case-schemas global-env stv))
         (when info (setf spine-args (core-family-info-spine-args info))))
        ((and stv (sem-choice-type-p stv)
              (sem-choice-type-source-global-id stv))
         (let ((args (sem-choice-type-source-args stv))
               (fid (sem-choice-type-source-global-id stv)))
           (when args
             (setf info (family-case-schemas-for-spine global-env fid args)
                   spine-args args)))))
      (let ((plan (and info
                       (family-case-branch-plan
                        info
                        (core-case-alternative-constructor-name alternative)
                        (core-case-alternative-constructor-unique-id alternative)
                        base-level))))
        (if (and plan spine-args
                 (= (length spine-args)
                    (length (core-family-schema-slot-values
                             (first (core-family-info-schemas info))))))
            (nth-value 3 (family-case-unify-branch plan spine-args base-level))
            (nth-value 0 (case-branch-fresh-values
                          base-level (length index-binders) 0)))))))
