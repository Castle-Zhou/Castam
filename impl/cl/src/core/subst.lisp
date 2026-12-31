(in-package #:castam)

(defun kernel-subst-map-list (fn list)
  (if (null list)
      nil
      (let ((changed-p nil)
            (rev nil))
        (dolist (item list)
          (let ((next (funcall fn item)))
            (unless (eq next item)
              (setf changed-p t))
            (push next rev)))
        (if changed-p
            (nreverse rev)
            list))))

(defun kernel-copy-neutral-frame (frame target replacement)
  (cond
    ((sem-neutral-app-p frame)
     (let* ((args (sem-neutral-app-arguments frame))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (eq new-args args)
           frame
           (make-sem-neutral-app :arguments new-args))))
    (t
     frame)))

(defun kernel-subst-level (level target replacement)
  (cond
    ((sem-level-zero-p level) level)
    ((sem-level-succ-p level)
     (let* ((arg (sem-level-succ-argument level))
            (new-arg (kernel-subst-level arg target replacement)))
       (if (eq new-arg arg)
           level
           (make-sem-level-succ new-arg))))
    ((sem-level-max-p level)
     (let* ((left (sem-level-max-left level))
            (right (sem-level-max-right level))
            (new-left (kernel-subst-level left target replacement))
            (new-right (kernel-subst-level right target replacement)))
       (if (and (eq new-left left) (eq new-right right))
           level
           (make-sem-level-max new-left new-right))))
    ((sem-level-neutral-p level)
     (let* ((val (sem-level-neutral-value level))
            (new-val (kernel-subst-semantic val target replacement)))
       (if (eq new-val val)
           level
           (semantic-value->level new-val))))
    (t level)))

(defun kernel-subst-environment (env target replacement)
  (kernel-subst-map-list
   (lambda (value)
     (kernel-subst-semantic value target replacement))
   env))

(defun kernel-subst-type-source (source target replacement)
  (when source
    (let* ((groups (sem-type-source-groups source))
           (new-groups
             (kernel-subst-map-list
              (lambda (group)
                (kernel-subst-map-list
                 (lambda (argument)
                   (kernel-subst-semantic argument target replacement))
                 group))
              groups))
           (inner (sem-type-source-inner source))
           (new-inner
             (when inner
               (kernel-subst-type-source inner target replacement))))
      (if (and (eq new-groups groups) (eq new-inner inner))
          source
          (make-sem-type-source
           :global-id (sem-type-source-global-id source)
           :groups new-groups
           :projections (sem-type-source-projections source)
           :expandable-p (sem-type-source-expandable-p source)
           :kind (sem-type-source-kind source)
           :inner new-inner
           :span (sem-type-source-span source))))))

(defun kernel-try-reduce-neutral-application (neutral)
  (let* ((head (sem-neutral-head neutral))
         (global-env (sem-neutral-global-env neutral))
         (spine (sem-neutral-spine neutral)))
    (when (and global-env
               (eq (sem-neutral-head-kind head) :global)
               (every #'sem-neutral-app-p spine))
      (let* ((id (sem-neutral-head-value head))
             (definition (lookup-core-definition global-env id))
             (arguments
               (loop for frame in spine
                     append (sem-neutral-app-arguments frame))))
        (when (unfold-definition-p definition)
          (handler-case
              (let ((value (eval-core (make-core-global :id id)
                                      nil global-env)))
                (dolist (frame spine)
                  (setf value
                        (apply-semantic-function
                         value
                         (sem-neutral-app-arguments frame))))
                (when (semantic-definition-result-type-p value)
                  (setf value
                        (attach-application-result-source
                         value id arguments definition)))
                (unless (sem-blocked-case-p value)
                  value))
            (core-eval-error () nil)))))))

(defvar *kernel-subst-memo* nil)
(defvar *kernel-subst-memo-target* nil)
(defvar *kernel-subst-memo-replacement* nil)

(defun %kernel-subst-semantic-memoized (value target replacement)
  (multiple-value-bind (cached found)
      (gethash value *kernel-subst-memo*)
    (if found
        cached
        (let* ((source (semantic-type-source value))
               (result
                 (kernel-subst-semantic-structure value target replacement))
               (final
                 (if source
                     (let ((new-source
                             (kernel-subst-type-source source target replacement)))
                       (if (and (eq result value) (eq new-source source))
                           value
                           (semantic-type-copy-with-source result new-source)))
                     result)))
          (setf (gethash value *kernel-subst-memo*) final)
          final))))

(defun kernel-subst-semantic (value target replacement)
  (if (and *kernel-subst-memo*
           (eql *kernel-subst-memo-target* target)
           (eq *kernel-subst-memo-replacement* replacement))
      (%kernel-subst-semantic-memoized value target replacement)
      (let ((*kernel-subst-memo* (make-hash-table :test #'eq))
            (*kernel-subst-memo-target* target)
            (*kernel-subst-memo-replacement* replacement))
        (%kernel-subst-semantic-memoized value target replacement))))

(defun kernel-subst-semantic-structure (value target replacement)
  (cond
    ((sem-universe-p value)
     (let* ((level (sem-universe-level value))
            (new-level (kernel-subst-level level target replacement)))
       (if (eq new-level level)
           value
           (let ((copy (copy-sem-universe value)))
             (setf (sem-universe-level copy) new-level)
             copy))))
    ((sem-pi-group-p value)
     (let* ((env (sem-pi-group-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-pi-group value)))
             (setf (sem-pi-group-env copy) new-env)
             copy))))
    ((sem-record-type-p value)
     (let* ((env (sem-record-type-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-record-type value)))
             (setf (sem-record-type-env copy) new-env)
             copy))))
    ((sem-choice-type-p value)
     (let* ((env (sem-choice-type-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-choice-type value)))
             (setf (sem-choice-type-env copy) new-env)
             copy))))
    ((sem-newtype-type-p value)
     (let* ((env (sem-newtype-type-env value))
            (new-env (kernel-subst-environment env target replacement))
            (underlying (sem-newtype-type-underlying value))
            (new-underlying
              (kernel-subst-semantic underlying target replacement)))
       (if (and (eq new-env env) (eq new-underlying underlying))
           value
           (let ((copy (copy-sem-newtype-type value)))
             (setf (sem-newtype-type-env copy) new-env
                   (sem-newtype-type-underlying copy) new-underlying)
             copy))))
    ((sem-multiplicity-type-p value)
     (let* ((inner (sem-multiplicity-type-type value))
            (new-inner (kernel-subst-semantic inner target replacement)))
       (if (eq new-inner inner)
           value
           (let ((copy (copy-sem-multiplicity-type value)))
             (setf (sem-multiplicity-type-type copy) new-inner)
             copy))))
    ((sem-constructor-p value)
     (let* ((owner (sem-constructor-owner value))
            (new-owner (kernel-subst-semantic owner target replacement))
            (args (sem-constructor-arguments value))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (and (eq new-owner owner) (eq new-args args))
           value
           (make-sem-constructor
            :owner new-owner
            :owner-term (sem-constructor-owner-term value)
            :name (sem-constructor-name value)
            :unique-id (sem-constructor-unique-id value)
            :arguments new-args
            :term (sem-constructor-term value)
            :span (sem-constructor-span value)))))
    ((sem-blocked-case-p value)
     (let* ((scrutinee (sem-blocked-case-scrutinee value))
            (new-scrutinee
              (kernel-subst-semantic scrutinee target replacement))
            (env (sem-blocked-case-env value))
            (new-env (kernel-subst-environment env target replacement))
            (global-env (sem-blocked-case-global-env value)))
       (if (sem-constructor-p new-scrutinee)
           (let* ((term (sem-blocked-case-term value))
                  (alternative
                    (find-if
                     (lambda (candidate)
                       (and (not (core-case-alternative-impossible-p candidate))
                            (semantic-constructor-matches-case-alt-p
                             new-scrutinee candidate)))
                     (core-case-alternatives term))))
             (if alternative
                 (let* ((ib (core-case-alternative-index-binders alternative))
                        (idx-vals
                          (and ib
                               (case-alternative-index-values
                                global-env
                                (handler-case
                                    (eval-core (core-case-scrutinee-type term)
                                               new-env global-env)
                                  (core-eval-error () nil))
                                alternative (length new-env)))))
                   (eval-core
                    (core-case-alternative-body alternative)
                    (if ib
                        (case-branch-env
                         new-env idx-vals
                         (sem-constructor-arguments new-scrutinee))
                        (semantic-env-extend
                         new-env
                         (sem-constructor-arguments new-scrutinee)))
                    global-env))
                 (error 'core-eval-error
                        :kind :pattern-match-failure
                        :message
                        "case scrutinee did not match any alternative")))
           (if (and (eq new-scrutinee scrutinee) (eq new-env env))
               value
               (make-sem-blocked-case
                :term (sem-blocked-case-term value)
                :scrutinee new-scrutinee
                :env new-env
                :global-env global-env
                :span (sem-blocked-case-span value))))))
    ((sem-cell-p value)
     (case (sem-cell-state value)
       (:ready
        (let ((copy (copy-sem-cell value)))
          (when *kernel-subst-memo*
            (setf (gethash value *kernel-subst-memo*) copy))
          (let* ((old-val (sem-cell-value value))
                 (new-val (kernel-subst-semantic old-val target replacement)))
            (if (eq new-val old-val)
                (progn
                  (when *kernel-subst-memo*
                    (setf (gethash value *kernel-subst-memo*) value))
                  value)
                (progn
                  (setf (sem-cell-value copy) new-val)
                  copy)))))
       (:uninitialized
        (let* ((env (sem-cell-env value))
               (copy (copy-sem-cell value)))
          (when *kernel-subst-memo*
            (setf (gethash value *kernel-subst-memo*) copy))
          (let ((new-env (kernel-subst-environment env target replacement)))
            (if (eq new-env env)
                (progn
                  (when *kernel-subst-memo*
                    (setf (gethash value *kernel-subst-memo*) value))
                  value)
                (progn
                  (setf (sem-cell-env copy) new-env)
                  copy)))))
       (otherwise value)))
    ((sem-meta-p value)
     (let* ((args (sem-meta-arguments value))
            (new-args
              (kernel-subst-map-list
               (lambda (argument)
                 (kernel-subst-semantic argument target replacement))
               args)))
       (if (eq new-args args)
           value
           (make-sem-meta
            :cell (sem-meta-cell value)
            :arguments new-args
            :term (sem-meta-term value)
            :span (sem-meta-span value)))))
    ((sem-lam-group-p value)
     (let* ((env (sem-lam-group-env value))
            (new-env (kernel-subst-environment env target replacement)))
       (if (eq new-env env)
           value
           (let ((copy (copy-sem-lam-group value)))
             (setf (sem-lam-group-env copy) new-env)
             copy))))
    ((sem-record-value-p value)
     (let* ((entries (sem-record-value-entries value))
            (new-entries
              (kernel-subst-map-list
               (lambda (entry)
                 (let* ((val (sem-record-entry-value entry))
                        (new-val (kernel-subst-semantic val target replacement)))
                   (if (eq new-val val)
                       entry
                       (make-sem-record-entry
                        :name (sem-record-entry-name entry)
                        :value new-val
                        :span (sem-record-entry-span entry)))))
               entries)))
       (if (eq new-entries entries)
           value
           (make-sem-record-value
            :entries new-entries
            :term (sem-record-value-term value)
            :span (sem-record-value-span value)))))
    ((sem-literal-p value)
     value)
    ((sem-equal-type-p value)
     (let* ((ty (sem-equal-type-type value))
            (left (sem-equal-type-left value))
            (right (sem-equal-type-right value))
            (new-ty (kernel-subst-semantic ty target replacement))
            (new-left (kernel-subst-semantic left target replacement))
            (new-right (kernel-subst-semantic right target replacement)))
       (if (and (eq new-ty ty) (eq new-left left) (eq new-right right))
           value
           (make-sem-equal-type
            :type new-ty
            :left new-left
            :right new-right
            :term (sem-equal-type-term value)
            :span (sem-equal-type-span value)))))
    ((sem-refl-p value)
     (let* ((ty (sem-refl-type value))
            (val (sem-refl-value value))
            (new-ty (kernel-subst-semantic ty target replacement))
            (new-val (kernel-subst-semantic val target replacement)))
       (if (and (eq new-ty ty) (eq new-val val))
           value
           (make-sem-refl
            :type new-ty
            :value new-val
            :term (sem-refl-term value)
            :span (sem-refl-span value)))))
    ((sem-blocked-rewrite-p value)
     (let* ((old-motive (sem-blocked-rewrite-motive value))
            (old-proof (sem-blocked-rewrite-proof value))
            (old-val (sem-blocked-rewrite-value value))
            (motive (kernel-subst-semantic old-motive target replacement))
            (proof (kernel-subst-semantic old-proof target replacement))
            (rewrite-value (kernel-subst-semantic old-val target replacement)))
       (cond
         ((sem-refl-p proof) rewrite-value)
         ((and (eq motive old-motive)
               (eq proof old-proof)
               (eq rewrite-value old-val))
          value)
         (t
          (make-sem-blocked-rewrite
           :motive motive
           :proof proof
           :value rewrite-value
           :term (sem-blocked-rewrite-term value)
           :span (sem-blocked-rewrite-span value))))))
    ((sem-acc-type-p value)
     (let* ((types (sem-acc-type-types value))
            (rel (sem-acc-type-relation value))
            (indices (sem-acc-type-indices value))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (kernel-subst-semantic rel target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-types types) (eq new-rel rel) (eq new-indices indices))
           value
           (make-sem-acc-type
            :types new-types
            :relation new-rel
            :indices new-indices
            :term (sem-acc-type-term value)
            :span (sem-acc-type-span value)))))
    ((sem-acc-intro-p value)
     (let* ((types (sem-acc-intro-types value))
            (rel (sem-acc-intro-relation value))
            (indices (sem-acc-intro-indices value))
            (below (sem-acc-intro-below value))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (kernel-subst-semantic rel target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices))
            (new-below (kernel-subst-semantic below target replacement)))
       (if (and (eq new-types types)
                (eq new-rel rel)
                (eq new-indices indices)
                (eq new-below below))
           value
           (make-sem-acc-intro
            :types new-types
            :relation new-rel
            :indices new-indices
            :below new-below
            :term (sem-acc-intro-term value)
            :span (sem-acc-intro-span value)))))
    ((sem-blocked-wf-rec-p value)
     (let* ((ev (sem-blocked-wf-rec-evidence value))
            (step (sem-blocked-wf-rec-step value))
            (indices (sem-blocked-wf-rec-indices value))
            (new-ev (kernel-subst-semantic ev target replacement))
            (new-step (kernel-subst-semantic step target replacement))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-ev ev) (eq new-step step) (eq new-indices indices))
           value
           (eval-wf-rec-value
            new-ev new-step new-indices (sem-blocked-wf-rec-span value)))))
    ((sem-wf-rec-closure-p value)
     (let* ((below (sem-wf-rec-closure-below value))
            (step (sem-wf-rec-closure-step value))
            (types (sem-wf-rec-closure-types value))
            (rel (sem-wf-rec-closure-relation value))
            (indices (sem-wf-rec-closure-indices value))
            (new-below (kernel-subst-semantic below target replacement))
            (new-step (kernel-subst-semantic step target replacement))
            (new-types
              (kernel-subst-map-list
               (lambda (type-val)
                 (kernel-subst-semantic type-val target replacement))
               types))
            (new-rel (and rel (kernel-subst-semantic rel target replacement)))
            (new-indices
              (kernel-subst-map-list
               (lambda (idx-val)
                 (kernel-subst-semantic idx-val target replacement))
               indices)))
       (if (and (eq new-below below)
                (eq new-step step)
                (eq new-types types)
                (eq new-rel rel)
                (eq new-indices indices))
           value
           (make-sem-wf-rec-closure
            :below new-below
            :step new-step
            :arity (sem-wf-rec-closure-arity value)
            :types new-types
            :relation new-rel
            :indices new-indices
            :span (sem-wf-rec-closure-span value)))))
    ((sem-neutral-p value)
     (let ((head (sem-neutral-head value))
           (spine (sem-neutral-spine value)))
       (cond
         ((and (eq (sem-neutral-head-kind head) :var)
               (integerp (sem-neutral-head-value head))
               (= (sem-neutral-head-value head) target))
          (let ((result replacement))
            (dolist (frame spine result)
              (cond
                ((sem-neutral-app-p frame)
                 (setf result
                       (apply-semantic-function
                        result
                        (kernel-subst-map-list
                         (lambda (argument)
                           (kernel-subst-semantic
                            argument target replacement))
                         (sem-neutral-app-arguments frame)))))
                ((sem-neutral-projection-p frame)
                 (setf result
                       (project-semantic-record
                        result
                        (sem-neutral-projection-key frame))))))))
         ((eq (sem-neutral-head-kind head) :blocked)
          (let* ((old-head-val (sem-neutral-head-value head))
                 (new-head-val
                   (kernel-subst-semantic old-head-val target replacement))
                 (new-spine
                   (kernel-subst-map-list
                    (lambda (frame)
                      (kernel-copy-neutral-frame
                       frame target replacement))
                    spine)))
            (cond
              ((not (eq new-head-val old-head-val))
               (apply-neutral-spine new-head-val new-spine))
              ((eq new-spine spine) value)
              (t
               (make-sem-neutral
                :head head
                :spine new-spine
                :global-env (sem-neutral-global-env value))))))
         (t
          (let ((new-spine
                  (kernel-subst-map-list
                   (lambda (frame)
                     (kernel-copy-neutral-frame
                      frame target replacement))
                   spine)))
            (if (eq new-spine spine)
                value
                (let ((neutral
                        (make-sem-neutral
                         :head head
                         :spine new-spine
                         :global-env (sem-neutral-global-env value))))
                  (or (kernel-try-reduce-neutral-application neutral)
                      neutral))))))))
    ((or (sem-level-zero-p value)
         (sem-level-succ-p value)
         (sem-level-max-p value)
         (sem-level-neutral-p value)
         (sem-level-omega-p value))
     (kernel-subst-level value target replacement))
    (t value)))

