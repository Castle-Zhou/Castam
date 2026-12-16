(in-package #:castam)

(defun unfold-definition-p (definition)
  (and definition
       (member (core-definition-kind definition)
               '(:alias :function :recursive-function :type-family))
       (not (null (core-definition-body definition)))
       (core-definition-pure-p definition)
       (core-definition-total-p definition)))

(defun apply-semantic-function (function arguments)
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
                     (list (make-sem-neutral-app :arguments arguments)))))
    ((sem-blocked-if-p function)
     (make-sem-blocked-if
      :condition (sem-blocked-if-condition function)
      :then (apply-semantic-function
             (sem-blocked-if-then function) arguments)
      :else (apply-semantic-function
             (sem-blocked-if-else function) arguments)
      :span (sem-blocked-if-span function)))
    (t
     (error 'core-eval-error
            :kind :not-a-function
            :message "attempted to apply a non-function semantic value"))))

(defun project-semantic-record (record key)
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
                     (list (make-sem-neutral-projection :key key)))))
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

(defun eval-core (term env global-env)
  (etypecase term
    (core-var
     (semantic-env-lookup env (core-var-index term)))
    (core-global
     (let ((definition
             (lookup-core-definition global-env (core-global-id term))))
       (if (unfold-definition-p definition)
           (eval-core (core-definition-body definition) nil global-env)
           (make-sem-neutral-global (core-global-id term)))))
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
     (let ((function (eval-core (core-app-group-function term)
                                env
                                global-env))
           (arguments (mapcar (lambda (argument)
                                (eval-core argument env global-env))
                              (core-app-group-arguments term))))
       (apply-semantic-function function arguments)))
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
     (let ((condition (eval-core (core-if-condition term) env global-env)))
       (if (and (sem-literal-p condition)
                (eq (sem-literal-kind condition) :boolean))
           (if (sem-literal-value condition)
               (eval-core (core-if-then term) env global-env)
               (eval-core (core-if-else term) env global-env))
           (make-sem-blocked-if
            :condition condition
            :then (eval-core (core-if-then term) env global-env)
            :else (eval-core (core-if-else term) env global-env)
            :span (core-if-span term)))))))
