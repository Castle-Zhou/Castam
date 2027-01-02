(in-package #:castam)

(declaim (ftype function case-alternative-index-values))

(defun unfold-definition-p (definition)
  (and definition
       (member (core-definition-kind definition)
               '(:alias :function :recursive-function :type-family))
       (not (null (core-definition-body definition)))
       (core-definition-pure-p definition)
       (core-definition-total-p definition)))

(defun core-type-level-result-p (term)
  (cond
    ((core-universe-p term) t)
    ((core-pi-group-p term)
     (core-type-level-result-p (core-pi-group-result term)))
    ((core-multiplicity-p term)
     (core-type-level-result-p (core-multiplicity-type term)))
    (t nil)))

(defun definition-source-expandable-p (definition)
  (and definition
       (member (core-definition-kind definition)
               '(:alias :function :recursive-function
                 :type-family :inductive)
               :test #'eq)
       t))

(defun attach-definition-result-source (value id definition)
  (semantic-type-attach-source
   value id nil (definition-source-expandable-p definition)
   :kind (core-definition-kind definition)))

(defun attach-application-result-source (value id arguments definition)
  (let ((source (semantic-type-source value)))
    (if (and source
             (string= id (sem-type-source-global-id source)))
        value
        (semantic-type-attach-source
         value id (if arguments (list arguments) nil)
         (definition-source-expandable-p definition)
         :kind (core-definition-kind definition)))))

(defun semantic-stuck-value-p (value)
  (or (sem-blocked-case-p value)
      (sem-blocked-rewrite-p value)
      (sem-blocked-wf-rec-p value)
      (sem-meta-p value)))

(defun semantic-stuck-global-env (value)
  (when (sem-blocked-case-p value)
    (sem-blocked-case-global-env value)))

(defun apply-neutral-spine (value spine)
  (let ((result value))
    (dolist (frame spine result)
      (cond
        ((sem-neutral-app-p frame)
         (setf result
               (apply-semantic-function
                result (sem-neutral-app-arguments frame))))
        ((sem-neutral-projection-p frame)
         (setf result
               (project-semantic-record
                result (sem-neutral-projection-key frame))))
        (t
         (error 'core-eval-error
                :kind :invalid-neutral-frame
                :message "unknown semantic neutral spine frame"))))))

(defun force-semantic-value (value)
  (loop
    (cond
      ((and (sem-neutral-p value)
            (eq (sem-neutral-head-kind (sem-neutral-head value)) :blocked))
       (let* ((raw-inner (sem-neutral-head-value (sem-neutral-head value)))
              (forced-inner (force-semantic-value raw-inner)))
         (if (eq forced-inner raw-inner)
             (return value)
             (setf value
                   (apply-neutral-spine forced-inner
                                        (sem-neutral-spine value))))))
      ((sem-meta-p value)
       (let ((cell (sem-meta-cell value)))
         (if (eq (meta-cell-status cell) :solved)
             (let* ((solution (force-semantic-value
                               (meta-cell-solution-value cell)))
                    (arguments (sem-meta-arguments value)))
               (setf value
                     (if arguments
                         (apply-semantic-function
                          solution
                          (mapcar #'force-semantic-value arguments))
                         solution)))
             (return value))))
      ((sem-cell-p value)
       (case (sem-cell-state value)
         (:ready (setf value (sem-cell-value value)))
         (:evaluating
          (error 'core-eval-error
                 :kind :recursive-value-cycle
                 :message (format nil
                                  "recursive value ~S was forced before initialization completed"
                                  (sem-cell-name value))))
         (:uninitialized
          (setf (sem-cell-state value) :evaluating)
          (let* ((raw (eval-core (sem-cell-body value)
                                 (sem-cell-env value)
                                 (sem-cell-global-env value)))
                 (src-id (sem-cell-source-global-id value))
                 (src-def (sem-cell-source-definition value))
                 (result
                   (if (and src-id
                            (semantic-type-source-capable-p raw)
                            (null (semantic-type-source raw)))
                       (semantic-type-attach-source
                        raw src-id nil
                        (definition-source-expandable-p src-def)
                        :kind (and src-def (core-definition-kind src-def))
                        :projections (list (sem-cell-name value))
                        :span (sem-cell-span value))
                       raw)))
            (setf (sem-cell-value value) result
                  (sem-cell-state value) :ready)
            (setf value result)))
         (otherwise
          (error 'core-eval-error
                 :kind :invalid-cell-state
                 :message "semantic cell has an invalid state"))))
      (t (return value)))))

(defun semantic-primitive-type-id (value)
  (let ((value (force-semantic-value value)))
    (loop while (sem-multiplicity-type-p value)
          do (setf value (force-semantic-value
                          (sem-multiplicity-type-type value))))
    (when (and (sem-neutral-p value)
               (eq (sem-neutral-head-kind (sem-neutral-head value)) :global)
               (null (sem-neutral-spine value)))
      (sem-neutral-head-value (sem-neutral-head value)))))

(defun equal-type-from-saturated-application (value)
  (when (and (sem-neutral-p value)
             (eq (sem-neutral-head-kind (sem-neutral-head value)) :global)
             (string= (sem-neutral-head-value (sem-neutral-head value))
                      *equal-type-id*))
    (let ((spine (sem-neutral-spine value)))
      (when (and (= (length spine) 2)
                 (every #'sem-neutral-app-p spine))
        (let ((type-args (sem-neutral-app-arguments (first spine)))
              (endpoint-args (sem-neutral-app-arguments (second spine))))
          (when (and (= (length type-args) 1)
                     (= (length endpoint-args) 2))
            (return-from equal-type-from-saturated-application
              (make-sem-equal-type
               :type (force-semantic-value (first type-args))
               :left (force-semantic-value (first endpoint-args))
               :right (force-semantic-value (second endpoint-args)))))))))
  nil)

(defun apply-semantic-function (function arguments)
  (let ((function (force-semantic-value function)))
    (cond
    ((sem-lam-group-p function)
     (let ((binders (sem-lam-group-binders function)))
       (unless (= (length binders) (length arguments))
         (error 'core-eval-error
                :kind :arity-mismatch
                :message (format nil
                                 "function group expects ~D argument~:P, got ~D"
                                 (length binders)
                                 (length arguments))))
       (let ((result
               (eval-core (sem-lam-group-body function)
                          (semantic-env-extend (sem-lam-group-env function)
                                               arguments)
                          (sem-lam-group-global-env function)))
             (fn-source (sem-lam-group-source function)))
         (if (and fn-source
                  (semantic-definition-result-type-p result)
                  (every (lambda (b)
                           (eq (core-binder-visibility b) :explicit))
                         binders))
             (let ((result-source (semantic-type-source result))
                   (id (sem-type-source-global-id fn-source)))
               (if (or (and result-source
                            (string= id (sem-type-source-global-id result-source)))
                       (and result-source
                            (sem-choice-type-p result)
                            (equal (sem-choice-type-nominal-id result)
                                   (sem-type-source-global-id result-source)))
                       (and result-source
                            (sem-newtype-type-p result)
                            (equal (sem-newtype-type-nominal-id result)
                                   (sem-type-source-global-id result-source))))
                   result
                   (semantic-type-attach-source
                    result id
                    (append (sem-type-source-groups fn-source)
                            (list arguments))
                    (sem-type-source-expandable-p fn-source)
                    :kind (sem-type-source-kind fn-source)
                    :projections (sem-type-source-projections fn-source)
                    :span (sem-type-source-span fn-source))))
             result))))
    ((sem-neutral-p function)
     (let ((result
             (make-sem-neutral
              :head (sem-neutral-head function)
              :spine (append (sem-neutral-spine function)
                             (list (make-sem-neutral-app
                                    :arguments arguments)))
              :global-env (sem-neutral-global-env function))))
       (let ((applied
               (if (semantic-type-source function)
                   (semantic-type-append-source-arguments
                    (semantic-type-copy-with-source
                     result (semantic-type-source function))
                    arguments)
                   result)))
         (or (equal-type-from-saturated-application applied)
             applied))))
    ((sem-meta-p function)
     (make-sem-meta
      :cell (sem-meta-cell function)
      :arguments (append (sem-meta-arguments function) arguments)
      :term (sem-meta-term function)
      :span (sem-meta-span function)))
    ((sem-wf-rec-closure-p function)
     (let ((arity (sem-wf-rec-closure-arity function)))
       (unless (= (1+ arity) (length arguments))
         (error 'core-eval-error
                :kind :arity-mismatch
                :message (format nil
                                 "well-founded recursive function expects ~D argument~:P, got ~D"
                                 (1+ arity)
                                 (length arguments))))
       (let* ((below (sem-wf-rec-closure-below function))
              (step (sem-wf-rec-closure-step function))
              (indices (butlast arguments))
              (evidence (apply-semantic-function below arguments)))
         (eval-wf-rec-value evidence step indices
                            (sem-wf-rec-closure-span function)))))
    ((or (sem-blocked-case-p function)
         (sem-blocked-rewrite-p function)
         (sem-blocked-wf-rec-p function))
     (make-sem-neutral
      :head (make-sem-neutral-head :kind :blocked :value function)
      :spine (list (make-sem-neutral-app :arguments arguments))
      :global-env (semantic-stuck-global-env function)))
    (t
     (error 'core-eval-error
            :kind :not-a-function
            :message "attempted to apply a non-function semantic value")))))

(defun eval-wf-rec-value (evidence step indices span)
  (let ((evidence (force-semantic-value evidence))
        (step (force-semantic-value step))
        (indices (mapcar #'force-semantic-value indices)))
    (if (sem-acc-intro-p evidence)
        (let* ((below (sem-acc-intro-below evidence))
               (recursive-function
                 (make-sem-wf-rec-closure
                  :below below
                  :step step
                  :arity (length indices)
                  :types (sem-acc-intro-types evidence)
                  :relation (sem-acc-intro-relation evidence)
                  :indices indices
                  :span span)))
          (apply-semantic-function step (append indices (list recursive-function))))
        (make-sem-blocked-wf-rec
         :evidence evidence
         :step step
         :indices indices
         :term nil
         :span span))))

(defun project-semantic-record (record key)
  (setf record (force-semantic-value record))
  (cond
    ((sem-record-value-p record)
     (let ((entry (find key
                        (sem-record-value-entries record)
                        :key #'sem-record-entry-name
                        :test #'equal)))
       (unless entry
         (error 'core-eval-error
                :kind :missing-field
                :message (format nil "record value has no field ~S" key)))
       (force-semantic-value (sem-record-entry-value entry))))
    ((sem-neutral-p record)
     (semantic-type-copy-with-source
      (make-sem-neutral
       :head (sem-neutral-head record)
       :spine (append (sem-neutral-spine record)
                      (list (make-sem-neutral-projection :key key)))
       :global-env (sem-neutral-global-env record))
      (semantic-type-source record)))
    ((semantic-stuck-value-p record)
     (make-sem-neutral
      :head (make-sem-neutral-head :kind :blocked :value record)
      :spine (list (make-sem-neutral-projection :key key))
      :global-env (semantic-stuck-global-env record)))
    (t
     (error 'core-eval-error
            :kind :not-a-record
            :message "attempted to project a non-record semantic value"))))

(defun semantic-constructor-matches-case-alt-p (constructor alternative)
  (and (string= (sem-constructor-name constructor)
                (core-case-alternative-constructor-name alternative))
       (let ((left (sem-constructor-unique-id constructor))
             (right (core-case-alternative-constructor-unique-id alternative)))
         (or (and (null left) (null right))
             (equal left right)))))

(defun core-global-application-parts (term)
  (cond
    ((core-global-p term)
     (values (core-global-id term) nil t))
    ((core-app-group-p term)
     (multiple-value-bind (id groups ok)
         (core-global-application-parts (core-app-group-function term))
       (if ok
           (values id
                   (append groups
                           (list (core-app-group-arguments term)))
                   t)
           (values nil nil nil))))
    (t (values nil nil nil))))

(defvar *eval-global-cache-keys* (make-array 4 :initial-element nil))
(defvar *eval-global-cache-vals* (make-array 4 :initial-element nil))
(defvar *eval-global-cache-cursor* 0)
(defvar *last-eval-global-env* nil)
(defvar *last-eval-global-table* nil)

(defun clear-eval-global-cache ()
  (setf *last-eval-global-env* nil
        *last-eval-global-table* nil
        *eval-global-cache-cursor* 0)
  (fill *eval-global-cache-keys* nil)
  (fill *eval-global-cache-vals* nil))

(defun eval-global-env-table (global-env)
  (when (eq global-env *last-eval-global-env*)
    (return-from eval-global-env-table *last-eval-global-table*))
  (let ((keys *eval-global-cache-keys*)
        (vals *eval-global-cache-vals*))
    (declare (type simple-vector keys vals))
    (dotimes (i 4)
      (when (eq global-env (svref keys i))
        (let ((table (svref vals i)))
          (setf *last-eval-global-env* global-env
                *last-eval-global-table* table)
          (return-from eval-global-env-table table))))
    (let ((table (make-hash-table :test #'eq))
          (slot *eval-global-cache-cursor*))
      (setf (svref keys slot) global-env
            (svref vals slot) table
            *eval-global-cache-cursor* (logand (1+ slot) 3)
            *last-eval-global-env* global-env
            *last-eval-global-table* table)
      table)))

(defun eval-core-global-definition (id definition global-env)
  (let* ((kind (and definition (core-definition-kind definition)))
         (body (and definition (core-definition-body definition))))
    (cond
      ((and (unfold-definition-p definition)
            (core-type-level-result-p
             (core-definition-signature definition)))
       (let ((value (eval-core body nil global-env)))
         (if (and (sem-lam-group-p value)
                  (sem-lam-group-source value))
             value
             (attach-definition-result-source value id definition))))
      ((and (unfold-definition-p definition)
            (core-rec-group-p body))
       (eval-core-rec-group body nil global-env id definition))
      ((unfold-definition-p definition)
       (eval-core body nil global-env))
      ((and (member kind '(:inductive :nominal))
            (core-choice-p body))
       (let ((choice (eval-core body nil global-env)))
         (setf (sem-choice-type-nominal-id choice) id)
         (attach-definition-result-source choice id definition)))
      ((and (member kind '(:inductive :nominal))
            (or (core-lam-group-p body)
                (core-newtype-p body)))
       (let ((value (eval-core body nil global-env)))
         (cond
           ((and (sem-choice-type-p value)
                 (null (sem-choice-type-nominal-id value)))
            (setf (sem-choice-type-nominal-id value) id))
           ((and (sem-newtype-type-p value)
                 (null (sem-newtype-type-nominal-id value)))
            (setf (sem-newtype-type-nominal-id value) id)))
         (attach-definition-result-source value id definition)))
      (t
       (make-sem-neutral-global id global-env)))))

(defun eval-core (term env global-env)
  (etypecase term
    (core-var
     (force-semantic-value
      (semantic-env-lookup env (core-var-index term))))
    (core-global
     (let* ((id (core-global-id term))
            (definition (lookup-core-definition global-env id)))
       (if (null definition)
           (make-sem-neutral-global id global-env)
           (let ((table (eval-global-env-table global-env)))
             (multiple-value-bind (cached found-p)
                 (gethash definition table)
               (if found-p
                   cached
                   (let ((value (eval-core-global-definition
                                 id definition global-env)))
                     (let ((body (core-definition-body definition)))
                       (when (or (null body)
                                 (not (core-term-has-meta-p body)))
                         (setf (gethash definition table) value)))
                     value)))))))
    (core-universe
     (make-sem-universe
      :level (eval-level (core-universe-level term) env global-env)
      :term term
      :span (core-universe-span term)))
    (core-pi-group
     (make-sem-pi-group
      :term term
      :env env
      :global-env global-env
      :span (core-pi-group-span term)))
    (core-record-type
     (make-sem-record-type
      :term term
      :env env
      :global-env global-env
      :span (core-record-type-span term)))
    (core-lam-group
     (make-sem-lam-group
      :binders (core-lam-group-binders term)
      :body (core-lam-group-body term)
      :env env
      :global-env global-env
      :span (core-lam-group-span term)))
    (core-app-group
     (let* ((function-term (core-app-group-function term))
            (function (eval-core function-term env global-env))
            (arguments (mapcar (lambda (argument)
                                 (eval-core argument env global-env))
                               (core-app-group-arguments term)))
            (result (apply-semantic-function function arguments)))
       (when (sem-blocked-case-p result)
         (multiple-value-bind (id groups ok)
             (core-global-application-parts term)
           (when ok
             (let ((definition (lookup-core-definition global-env id)))
               (when (unfold-definition-p definition)
                 (setf result
                       (make-sem-neutral
                        :head (make-sem-neutral-head :kind :global :value id)
                        :spine
                        (mapcar
                         (lambda (group)
                           (make-sem-neutral-app
                            :arguments
                            (mapcar (lambda (argument)
                                      (eval-core argument env global-env))
                                    group)))
                         groups)
                        :global-env global-env)))))))
       (when (and (core-global-p function-term)
                  (semantic-definition-result-type-p result))
         (let* ((id (core-global-id function-term))
                (definition (lookup-core-definition global-env id))
                (body (and definition (core-definition-body definition))))
           (when (and definition
                      (member (core-definition-kind definition)
                              '(:function :recursive-function
                                :type-family :inductive :nominal :alias))
                      body
                      (or (core-lam-group-p body)
                          (core-newtype-p body)))
             (setf result
                   (attach-application-result-source
                    result id arguments definition)))))
       result))
    (core-record-value
     (make-sem-record-value
      :entries (mapcar
                (lambda (entry)
                  (make-sem-record-entry
                   :name (core-record-entry-name entry)
                   :value (make-sem-cell
                           :name (core-record-entry-name entry)
                           :state :uninitialized
                           :body (core-record-entry-value entry)
                           :env env
                           :global-env global-env
                           :span (core-record-entry-span entry))
                   :span (core-record-entry-span entry)))
                (core-record-value-entries term))
      :term term
      :span (core-record-value-span term)))
    (core-projection
     (let* ((obj-term (core-projection-object term))
            (key (core-projection-key term)))
       (cond
         ((core-record-value-p obj-term)
          (let ((entry (find key (core-record-value-entries obj-term)
                             :key #'core-record-entry-name
                             :test #'equal)))
            (unless entry
              (error 'core-eval-error
                     :kind :missing-field
                     :message (format nil "record value has no field ~S" key)))
            (eval-core (core-record-entry-value entry) env global-env)))
         ((core-global-p obj-term)
          (let* ((gid (core-global-id obj-term))
                 (def (lookup-core-definition global-env gid))
                 (body (and def (core-definition-body def))))
            (if (and (unfold-definition-p def)
                     (core-record-value-p body))
                (let ((entry (find key (core-record-value-entries body)
                                   :key #'core-record-entry-name
                                   :test #'equal)))
                  (unless entry
                    (error 'core-eval-error
                           :kind :missing-field
                           :message (format nil "record value has no field ~S" key)))
                  (let ((result (eval-core (core-record-entry-value entry)
                                           nil global-env)))
                    (if (and (semantic-type-source-capable-p result)
                             (null (semantic-type-source result)))
                        (semantic-type-attach-source
                         result gid nil
                         (definition-source-expandable-p def)
                         :kind (core-definition-kind def)
                         :projections (list key)
                         :span (core-projection-span term))
                        result)))
                (let* ((obj-val (eval-core obj-term env global-env))
                       (result (project-semantic-record obj-val key)))
                  (when (and def
                             (semantic-type-source-capable-p result)
                             (null (semantic-type-source result)))
                    (setf result
                          (semantic-type-attach-source
                           result gid nil
                           (definition-source-expandable-p def)
                           :kind (core-definition-kind def)
                           :projections (list key)
                           :span (core-projection-span term))))
                  result))))
         (t
          (let* ((obj-val (eval-core obj-term env global-env))
                 (result (project-semantic-record obj-val key)))
            (when (and (semantic-type-source-capable-p result)
                       (null (semantic-type-source result))
                       (semantic-type-source obj-val)
                       (null (sem-type-source-groups
                              (semantic-type-source obj-val))))
              (let ((src (semantic-type-source obj-val)))
                (setf result
                      (semantic-type-attach-source
                       result
                       (sem-type-source-global-id src)
                       nil
                       (sem-type-source-expandable-p src)
                       :kind (sem-type-source-kind src)
                       :projections (append (sem-type-source-projections src)
                                            (list key))
                       :span (core-projection-span term)))))
            result)))))
    (core-let
     (let ((value (eval-core (core-let-value term) env global-env)))
       (eval-core (core-let-body term)
                  (semantic-env-extend env (list value))
                  global-env)))
    (core-literal
     (make-sem-literal
      :kind (core-literal-kind term)
      :value (core-literal-value term)
      :span (core-literal-span term)))
    (core-choice
     (make-sem-choice-type
      :term term
      :env env
      :global-env global-env
      :nominal-id (core-choice-nominal-id term)
      :span (core-choice-span term)))
    (core-newtype
     (make-sem-newtype-type
      :term term
      :env env
      :global-env global-env
      :nominal-id (core-newtype-nominal-id term)
      :underlying (force-semantic-value
                   (eval-core (core-newtype-underlying term) env global-env))
      :span (core-newtype-span term)))
    (core-coerce
     (eval-core (core-coerce-term term) env global-env))
    (core-multiplicity
     (make-sem-multiplicity-type
      :multiplicity (core-multiplicity-kind term)
      :type (force-semantic-value
             (eval-core (core-multiplicity-type term) env global-env))
      :term term
      :span (core-multiplicity-span term)))
    (core-constructor
     (make-sem-constructor
      :owner (force-semantic-value
              (eval-core (core-constructor-owner term) env global-env))
      :owner-term (core-constructor-owner term)
      :name (core-constructor-name term)
      :unique-id (core-constructor-unique-id term)
      :arguments (mapcar (lambda (argument)
                           (force-semantic-value
                            (eval-core argument env global-env)))
                         (core-constructor-arguments term))
      :term term
      :span (core-constructor-span term)))
    (core-case
     (let ((scrutinee (force-semantic-value
                       (eval-core (core-case-scrutinee term)
                                  env
                                  global-env))))
       (cond
        ((sem-acc-intro-p scrutinee)
         (let ((alternative
                 (find-if
                  (lambda (candidate)
                    (and (not (core-case-alternative-impossible-p candidate))
                         (equal (core-case-alternative-constructor-unique-id
                                 candidate)
                                *acc-intro-constructor-unique-id*)))
                  (core-case-alternatives term))))
           (if alternative
               (let ((binders
                       (core-case-alternative-binders alternative)))
                 (unless (= 1 (length binders))
                   (error 'core-eval-error
                          :kind :pattern-arity-mismatch
                          :message "AccIntro case alternative expects one binder"))
                 (eval-core (core-case-alternative-body alternative)
                            (semantic-env-extend
                             env (list (sem-acc-intro-below scrutinee)))
                            global-env))
               (error 'core-eval-error
                      :kind :pattern-match-failure
                      :message "case scrutinee did not match any alternative"))))
        ((sem-constructor-p scrutinee)
           (let ((alternative
                   (find-if
                    (lambda (candidate)
                      (semantic-constructor-matches-case-alt-p
                       scrutinee candidate))
                    (core-case-alternatives term))))
             (if alternative
                 (let ((arguments (sem-constructor-arguments scrutinee))
                       (binders (core-case-alternative-binders alternative)))
                   (unless (= (length arguments) (length binders))
                     (error 'core-eval-error
                            :kind :pattern-arity-mismatch
                            :message "constructor payload does not match case alternative"))
                   (let* ((index-binders
                            (core-case-alternative-index-binders alternative))
                          (index-values
                            (and index-binders
                                 (let ((scr-type
                                         (handler-case
                                             (eval-core (core-case-scrutinee-type term)
                                                        env global-env)
                                           (core-eval-error () nil))))
                                   (case-alternative-index-values
                                    global-env scr-type alternative (length env))))))
                     (eval-core
                      (core-case-alternative-body alternative)
                      (if index-binders
                          (case-branch-env env index-values arguments)
                          (semantic-env-extend env arguments))
                      global-env)))
                 (error 'core-eval-error
                        :kind :pattern-match-failure
                        :message "case scrutinee did not match any alternative"))))
        (t
         (make-sem-blocked-case
          :term term
          :scrutinee scrutinee
          :env env
          :global-env global-env
          :span (core-case-span term))))))
    (core-meta
     (make-sem-meta
      :cell (core-meta-cell term)
      :arguments nil
      :term term
      :span (core-meta-span term)))
    (core-refl
     (make-sem-refl
      :type (force-semantic-value
             (eval-core (core-refl-type term) env global-env))
      :value (force-semantic-value
              (eval-core (core-refl-value term) env global-env))
      :term term
      :span (core-refl-span term)))
    (core-rewrite
     (let* ((motive (eval-core (core-rewrite-motive term) env global-env))
            (proof (force-semantic-value
                    (eval-core (core-rewrite-proof term) env global-env)))
            (value (force-semantic-value
                    (eval-core (core-rewrite-value term) env global-env))))
       (if (sem-refl-p proof)
           value
           (make-sem-blocked-rewrite
            :motive motive
            :proof proof
            :value value
            :term term
            :span (core-rewrite-span term)))))
    (core-acc
     (make-sem-acc-type
      :types (mapcar (lambda (type-term)
                       (force-semantic-value
                        (eval-core type-term env global-env)))
                     (core-acc-types term))
      :relation (force-semantic-value
                 (eval-core (core-acc-relation term) env global-env))
      :indices (mapcar (lambda (index-term)
                         (force-semantic-value
                          (eval-core index-term env global-env)))
                       (core-acc-indices term))
      :term term
      :span (core-acc-span term)))
    (core-acc-intro
     (make-sem-acc-intro
      :types (mapcar (lambda (type-term)
                       (force-semantic-value
                        (eval-core type-term env global-env)))
                     (core-acc-intro-types term))
      :relation (force-semantic-value
                 (eval-core (core-acc-intro-relation term) env global-env))
      :indices (mapcar (lambda (index-term)
                         (force-semantic-value
                          (eval-core index-term env global-env)))
                       (core-acc-intro-indices term))
      :below (force-semantic-value
              (eval-core (core-acc-intro-below term) env global-env))
      :term term
      :span (core-acc-intro-span term)))
    (core-wf-rec
     (let ((evidence (force-semantic-value
                      (eval-core (core-wf-rec-evidence term)
                                 env global-env)))
           (step (force-semantic-value
                  (eval-core (core-wf-rec-step term) env global-env)))
           (indices (mapcar (lambda (index-term)
                              (force-semantic-value
                               (eval-core index-term env global-env)))
                            (core-wf-rec-indices term))))
       (eval-wf-rec-value evidence step indices
                          (core-wf-rec-span term))))
    (core-rec-group
     (eval-core-rec-group term env global-env nil nil))))

(defun eval-core-rec-group (term env global-env &optional source-global-id source-definition)
  (let* ((entries (core-rec-group-entries term))
         (cells (mapcar
                 (lambda (entry)
                   (make-sem-cell
                    :name (core-rec-entry-name entry)
                    :state :uninitialized
                    :body (core-rec-entry-body entry)
                    :source-global-id source-global-id
                    :source-definition source-definition
                    :span (core-rec-entry-span entry)))
                 entries))
         (group-env (semantic-env-extend env cells)))
    (loop for cell in cells
          for entry in entries
          do (setf (sem-cell-env cell) group-env
                   (sem-cell-global-env cell) global-env))
    (let ((values (mapcar #'force-semantic-value cells)))
      (make-sem-record-value
       :entries (loop for entry in entries
                      for value in values
                      collect (make-sem-record-entry
                               :name (core-rec-entry-name entry)
                               :value value
                               :span (core-rec-entry-span entry)))
       :term nil
       :span (core-rec-group-span term)))))

(defun sem-choice-constructor-specs (choice)
  (core-choice-constructors (sem-choice-type-term choice)))

(defun find-choice-constructor-spec-by-key (choice name unique-id)
  (find-if (lambda (spec)
             (and (string= (core-constructor-spec-name spec) name)
                  (equal unique-id
                         (core-constructor-spec-unique-id spec))))
           (sem-choice-constructor-specs choice)))

(defun eval-choice-payload-types (choice spec)
  (mapcar (lambda (payload-type)
            (force-semantic-value
             (eval-core payload-type
                        (sem-choice-type-env choice)
                        (sem-choice-type-global-env choice))))
          (core-constructor-spec-payload-types spec)))

(defun eval-choice-proof-types (choice spec runtime-values proof-values)
  (let ((proof-binders (core-constructor-spec-proof-binders spec)))
    (when proof-binders
      (let ((env (semantic-env-extend (sem-choice-type-env choice)
                                      runtime-values))
            (global-env (sem-choice-type-global-env choice))
            (result nil))
        (loop for binder in proof-binders
              for index from 0
              do (let ((ty (force-semantic-value
                            (eval-core (core-binder-type binder)
                                       env global-env))))
                   (push ty result)
                   (when (< index (length proof-values))
                     (setf env (semantic-env-extend
                                env (list (nth index proof-values)))))))
        (nreverse result)))))
