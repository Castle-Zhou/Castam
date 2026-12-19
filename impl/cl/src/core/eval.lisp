(in-package #:castam)

(defun unfold-definition-p (definition)
  (and definition
       (member (core-definition-kind definition)
               '(:alias :function :recursive-function :type-family))
       (not (null (core-definition-body definition)))
       (core-definition-pure-p definition)
       (core-definition-total-p definition)))

(defun force-semantic-value (value)
  (loop
    (cond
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
          (let ((result (eval-core (sem-cell-body value)
                                   (sem-cell-env value)
                                   (sem-cell-global-env value))))
            (setf (sem-cell-value value) result
                  (sem-cell-state value) :ready)
            (setf value result)))
         (otherwise
          (error 'core-eval-error
                 :kind :invalid-cell-state
                 :message "semantic cell has an invalid state"))))
      (t (return value)))))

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
       (eval-core (sem-lam-group-body function)
                  (semantic-env-extend (sem-lam-group-env function)
                                       arguments)
                  (sem-lam-group-global-env function))))
    ((sem-neutral-p function)
     (make-sem-neutral
      :head (sem-neutral-head function)
      :spine (append (sem-neutral-spine function)
                     (list (make-sem-neutral-app :arguments arguments)))
      :global-env (sem-neutral-global-env function)))
    ((sem-blocked-if-p function)
     (make-sem-blocked-if
      :condition (sem-blocked-if-condition function)
      :then (apply-semantic-function
             (sem-blocked-if-then function) arguments)
      :else (apply-semantic-function
             (sem-blocked-if-else function) arguments)
      :span (sem-blocked-if-span function)))
    ((sem-meta-p function)
     (make-sem-meta
      :cell (sem-meta-cell function)
      :arguments (append (sem-meta-arguments function) arguments)
      :term (sem-meta-term function)
      :span (sem-meta-span function)))
    ((sem-wf-rec-closure-p function)
     (unless (= 2 (length arguments))
       (error 'core-eval-error
              :kind :arity-mismatch
              :message "well-founded recursive function expects two arguments"))
     (let* ((below (sem-wf-rec-closure-below function))
            (step (sem-wf-rec-closure-step function))
            (index (first arguments))
            (proof (second arguments))
            (evidence (apply-semantic-function below (list index proof))))
       (eval-wf-rec-value evidence step index
                          (sem-wf-rec-closure-span function))))
    (t
     (error 'core-eval-error
            :kind :not-a-function
            :message "attempted to apply a non-function semantic value")))))

(defun eval-wf-rec-value (evidence step index span)
  (let ((evidence (force-semantic-value evidence))
        (step (force-semantic-value step))
        (index (force-semantic-value index)))
    (if (sem-acc-intro-p evidence)
        (let* ((below (sem-acc-intro-below evidence))
               (recursive-function
                 (make-sem-wf-rec-closure
                  :below below :step step :span span)))
          (apply-semantic-function step (list index recursive-function)))
        (make-sem-blocked-wf-rec
         :evidence evidence
         :step step
         :index index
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
       (sem-record-entry-value entry)))
    ((sem-neutral-p record)
     (make-sem-neutral
      :head (sem-neutral-head record)
      :spine (append (sem-neutral-spine record)
                     (list (make-sem-neutral-projection :key key)))
      :global-env (sem-neutral-global-env record)))
    ((sem-blocked-if-p record)
     (make-sem-blocked-if
      :condition (sem-blocked-if-condition record)
      :then (project-semantic-record
             (sem-blocked-if-then record) key)
      :else (project-semantic-record
             (sem-blocked-if-else record) key)
      :span (sem-blocked-if-span record)))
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

(defun eval-core (term env global-env)
  (etypecase term
    (core-var
     (force-semantic-value
      (semantic-env-lookup env (core-var-index term))))
    (core-global
     (let* ((definition
              (lookup-core-definition global-env (core-global-id term)))
            (kind (and definition (core-definition-kind definition)))
            (body (and definition (core-definition-body definition))))
       (cond
         ((unfold-definition-p definition)
          (eval-core body nil global-env))
         ((and (member kind '(:inductive :nominal))
               (core-choice-p body))
          (let ((choice (eval-core body nil global-env)))
            (setf (sem-choice-type-source-global-id choice)
                  (core-global-id term)
                  (sem-choice-type-nominal-id choice)
                  (core-global-id term))
            choice))
         ((and (member kind '(:inductive :nominal))
               (or (core-lam-group-p body)
                   (core-newtype-p body)))
          (let ((value (eval-core body nil global-env)))
            (cond
              ((and (sem-choice-type-p value)
                    (null (sem-choice-type-nominal-id value)))
               (setf (sem-choice-type-nominal-id value)
                     (core-global-id term)))
              ((and (sem-newtype-type-p value)
                    (null (sem-newtype-type-nominal-id value)))
               (setf (sem-newtype-type-nominal-id value)
                     (core-global-id term))))
            value))
         (t
          (make-sem-neutral-global (core-global-id term) global-env)))))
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
       (when (or (sem-blocked-case-p result)
                 (sem-blocked-if-p result))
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
                  (or (sem-choice-type-p result)
                      (sem-newtype-type-p result)))
         (let* ((id (core-global-id function-term))
                (definition (lookup-core-definition global-env id))
                (body (and definition (core-definition-body definition))))
           (when (and definition
                      (member (core-definition-kind definition)
                              '(:function :recursive-function
                                :type-family :inductive :nominal))
                      body
                      (or (core-lam-group-p body)
                          (core-newtype-p body)))
             (if (sem-choice-type-p result)
                 (setf (sem-choice-type-source-global-id result) id
                       (sem-choice-type-source-args result) arguments)
                 (setf (sem-newtype-type-source-global-id result) id
                       (sem-newtype-type-source-args result) arguments)))))
       result))
    (core-record-value
     (make-sem-record-value
      :entries (mapcar
                (lambda (entry)
                  (make-sem-record-entry
                   :name (core-record-entry-name entry)
                   :value (eval-core (core-record-entry-value entry)
                                     env
                                     global-env)
                   :span (core-record-entry-span entry)))
                (core-record-value-entries term))
      :term term
      :span (core-record-value-span term)))
    (core-projection
     (project-semantic-record
      (eval-core (core-projection-object term) env global-env)
      (core-projection-key term)))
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
    (core-if
     (let ((condition (force-semantic-value
                       (eval-core (core-if-condition term) env global-env))))
       (cond
         ((and (sem-literal-p condition)
               (eq (sem-literal-kind condition) :boolean))
          (if (sem-literal-value condition)
              (eval-core (core-if-then term) env global-env)
              (eval-core (core-if-else term) env global-env)))
         ((sem-constructor-p condition)
          (cond
            ((equal (sem-constructor-unique-id condition)
                    *true-constructor-unique-id*)
             (eval-core (core-if-then term) env global-env))
            ((equal (sem-constructor-unique-id condition)
                    *false-constructor-unique-id*)
             (eval-core (core-if-else term) env global-env))
            (t
             (make-sem-blocked-if
              :condition condition
              :then (eval-core (core-if-then term) env global-env)
              :else (eval-core (core-if-else term) env global-env)
              :span (core-if-span term)))))
         (t
          (make-sem-blocked-if
           :condition condition
           :then (eval-core (core-if-then term) env global-env)
           :else (eval-core (core-if-else term) env global-env)
           :span (core-if-span term))))))
    (core-choice
     (make-sem-choice-type
      :term term
      :env env
      :global-env global-env
      :nominal-id (core-choice-nominal-id term)
      :source-global-id nil
      :source-args nil
      :span (core-choice-span term)))
    (core-newtype
     (make-sem-newtype-type
      :term term
      :env env
      :global-env global-env
      :nominal-id (core-newtype-nominal-id term)
      :underlying (force-semantic-value
                   (eval-core (core-newtype-underlying term) env global-env))
      :source-global-id nil
      :source-args nil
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
                   (eval-core (core-case-alternative-body alternative)
                              (semantic-env-extend env arguments)
                              global-env))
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
    (core-equal
     (make-sem-equal-type
      :type (force-semantic-value
             (eval-core (core-equal-type term) env global-env))
      :left (force-semantic-value
             (eval-core (core-equal-left term) env global-env))
      :right (force-semantic-value
              (eval-core (core-equal-right term) env global-env))
      :term term
      :span (core-equal-span term)))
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
      :type (force-semantic-value
             (eval-core (core-acc-type term) env global-env))
      :relation (force-semantic-value
                 (eval-core (core-acc-relation term) env global-env))
      :index (force-semantic-value
              (eval-core (core-acc-index term) env global-env))
      :term term
      :span (core-acc-span term)))
    (core-acc-intro
     (make-sem-acc-intro
      :type (force-semantic-value
             (eval-core (core-acc-intro-type term) env global-env))
      :relation (force-semantic-value
                 (eval-core (core-acc-intro-relation term) env global-env))
      :index (force-semantic-value
              (eval-core (core-acc-intro-index term) env global-env))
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
           (index (force-semantic-value
                   (eval-core (core-wf-rec-index term) env global-env))))
       (eval-wf-rec-value evidence step index
                          (core-wf-rec-span term))))
    (core-rec-group
     (let* ((entries (core-rec-group-entries term))
            (cells (mapcar
                    (lambda (entry)
                      (make-sem-cell
                       :name (core-rec-entry-name entry)
                       :state :uninitialized
                       :body (core-rec-entry-body entry)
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
          :span (core-rec-group-span term)))))))

(defun sem-choice-constructor-specs (choice)
  (core-choice-constructors (sem-choice-type-term choice)))

(defun find-choice-constructor-spec (choice name &key unique-id)
  (find-if (lambda (spec)
             (and (string= (core-constructor-spec-name spec) name)
                  (or (and (null unique-id)
                           (null (core-constructor-spec-unique-id spec)))
                      (equal unique-id
                             (core-constructor-spec-unique-id spec)))))
           (sem-choice-constructor-specs choice)))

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

(defun eval-choice-payload-type (choice spec index)
  (nth index (eval-choice-payload-types choice spec)))
