(in-package #:castam)

(defstruct elab-constraint
  kind
  payload
  span
  origin)

(defun fresh-elab-meta (state type-semantic context span &optional reason)
  (let* ((id (allocate-meta-cell-id))
         (depth (kernel-context-depth context))
         (type-core (readback-value type-semantic depth))
         (cell (make-meta-cell
                :id id
                :depth depth
                :type-core type-core
                :type-semantic type-semantic
                :status :unsolved
                :context context
                :global-env (elaboration-state-global-env state)
                :span span
                :reason reason)))
    (push cell (elaboration-state-metavariables state))
    (make-core-meta :cell cell :span span)))

(defun meta-semantic-value (cell &optional span)
  (make-sem-meta :cell cell :arguments nil
                 :term (make-core-meta :cell cell :span span)
                 :span span))

(defun core-term-contains-meta-cell-p (term cell)
  (let ((found nil))
    (core-walk term
               (lambda (var depth) (declare (ignore depth)) var)
               0
               (lambda (meta depth)
                 (declare (ignore depth))
                 (when (meta-cell-same-p (core-meta-cell meta) cell)
                   (setf found t))
                 meta))
    found))

(defun semantic-contains-meta-cell-p (value cell)
  (let ((visited (make-hash-table :test #'eql)))
    (labels ((visit (value)
               (setf value (force-semantic-value value))
               (cond
                 ((or (null value) (numberp value) (stringp value)
                      (symbolp value) (keywordp value))
                  nil)
                 ((gethash value visited) nil)
                 ((sem-meta-p value)
                  (let ((other (sem-meta-cell value)))
                    (or (meta-cell-same-p other cell)
                        (when (gethash (meta-cell-id other) visited)
                          nil)
                        (progn
                          (setf (gethash (meta-cell-id other) visited) t)
                          (when (and (meta-cell-solved-p other)
                                     (visit (meta-cell-solution-value other)))
                            t)
                          (some #'visit (sem-meta-arguments value))))))
                 ((progn (setf (gethash value visited) t) nil) nil)
                 ((some #'visit (semantic-type-source-arguments value))
                  t)
                 ((sem-pi-group-p value)
                  (or (some (lambda (binder)
                              (visit (core-binder-type binder)))
                            (core-pi-group-binders
                             (sem-pi-group-term value)))
                      (some #'visit (sem-pi-group-env value))))
                 ((sem-record-type-p value)
                  (or (some (lambda (field)
                              (visit (core-field-type field)))
                            (core-record-type-fields
                             (sem-record-type-term value)))
                      (some #'visit (sem-record-type-env value))))
                 ((sem-choice-type-p value)
                  (or (some #'visit (sem-choice-type-env value))
                      (when (null (sem-choice-type-source-global-id value))
                        (some (lambda (constructor)
                                (or (some (lambda (payload)
                                            (visit (eval-core
                                                    payload
                                                    (sem-choice-type-env value)
                                                    (sem-choice-type-global-env value))))
                                          (core-constructor-spec-payload-types
                                           constructor))
                                    (some (lambda (pb)
                                            (core-term-contains-meta-cell-p
                                             (core-binder-type pb) cell))
                                          (core-constructor-spec-proof-binders
                                           constructor))))
                              (sem-choice-constructor-specs value)))))
                 ((sem-newtype-type-p value)
                  (or (visit (sem-newtype-type-underlying value))
                      (some #'visit (sem-newtype-type-env value))))
                 ((sem-multiplicity-type-p value)
                  (visit (sem-multiplicity-type-type value)))
                 ((sem-lam-group-p value)
                  (or (some #'visit (sem-lam-group-env value))
                      (some (lambda (binder)
                              (visit (core-binder-type binder)))
                            (sem-lam-group-binders value))))
                 ((sem-constructor-p value)
                  (or (visit (sem-constructor-owner value))
                      (some #'visit (sem-constructor-arguments value))))
                 ((sem-record-value-p value)
                  (some (lambda (entry)
                          (visit (sem-record-entry-value entry)))
                        (sem-record-value-entries value)))
                 ((sem-neutral-p value)
                  (some (lambda (frame)
                          (and (sem-neutral-app-p frame)
                               (some #'visit
                                     (sem-neutral-app-arguments frame))))
                        (sem-neutral-spine value)))
                 ((sem-blocked-case-p value)
                  (or (visit (sem-blocked-case-scrutinee value))
                      (some #'visit (sem-blocked-case-env value))
                      (core-term-contains-meta-cell-p
                       (sem-blocked-case-term value) cell)))
                 ((sem-literal-p value) nil)
                 ((sem-equal-type-p value)
                  (or (visit (sem-equal-type-type value))
                      (visit (sem-equal-type-left value))
                      (visit (sem-equal-type-right value))))
                 ((sem-refl-p value)
                  (or (visit (sem-refl-type value))
                      (visit (sem-refl-value value))))
                 ((sem-blocked-rewrite-p value)
                  (or (visit (sem-blocked-rewrite-motive value))
                      (visit (sem-blocked-rewrite-proof value))
                      (visit (sem-blocked-rewrite-value value))))
                 (t nil))))
      (visit value))))

(defun semantic-contains-out-of-scope-level-p (value limit &optional allowed-levels)
  (let ((visited (make-hash-table :test #'eq)))
    (labels ((term-references-out-of-scope-p (term env local-allowed &optional (start-depth 0))
               (block check-term
                 (core-visit-term
                  term
                  (lambda (node d)
                    (cond
                      ((core-var-p node)
                       (let ((env-index (- (core-var-index node) d)))
                         (when (>= env-index 0)
                           (when (or (>= env-index (length env))
                                     (visit (nth env-index env) local-allowed))
                             (return-from check-term t)))))
                      ((core-meta-p node)
                       (let ((other (core-meta-cell node)))
                         (when (and (meta-cell-solved-p other)
                                    (visit (meta-cell-solution-value other)
                                           local-allowed))
                           (return-from check-term t))))))
                  :depth start-depth
                  :visit-role-data-p t)
                 nil))
             (visit (value local-allowed)
               (setf value (force-semantic-value value))
               (cond
                 ((or (null value) (numberp value) (stringp value)
                      (symbolp value) (keywordp value))
                  nil)
                 ((gethash value visited) nil)
                 ((sem-meta-p value)
                  (let ((other (sem-meta-cell value)))
                    (or (when (meta-cell-solved-p other)
                          (visit (meta-cell-solution-value other) local-allowed))
                        (some (lambda (arg) (visit arg local-allowed))
                              (sem-meta-arguments value)))))
                 ((progn (setf (gethash value visited) t) nil) nil)
                 ((sem-neutral-p value)
                  (let* ((head (sem-neutral-head value))
                         (kind (sem-neutral-head-kind head))
                         (head-value (sem-neutral-head-value head)))
                    (or (and (eq kind :var)
                             (integerp head-value)
                             (>= head-value limit)
                             (not (member head-value local-allowed)))
                        (and (eq kind :blocked)
                             (visit head-value local-allowed))
                        (some (lambda (frame)
                                (and (sem-neutral-app-p frame)
                                     (some (lambda (arg)
                                             (visit arg local-allowed))
                                           (sem-neutral-app-arguments frame))))
                              (sem-neutral-spine value)))))
                 ((some (lambda (arg) (visit arg local-allowed))
                        (semantic-type-source-arguments value))
                  t)
                 ((sem-pi-group-p value)
                  ;; Instantiate domains and result instead of scanning raw closure env
                  ;; so unreferenced variables captured from enclosing scopes do not trigger
                  ;; false scope violations
                  (when (null (semantic-type-source value))
                    (block check-pi
                      (let* ((count (length (core-pi-group-binders
                                             (sem-pi-group-term value))))
                             (base (when (plusp count)
                                     (allocate-synthetic-levels count)))
                             (prior-values nil)
                             (pi-allowed local-allowed))
                        (handler-case
                            (progn
                              (loop for i from 0 below count
                                    do (when (visit (instantiate-pi-domain
                                                     value prior-values)
                                                    pi-allowed)
                                         (return-from check-pi t))
                                       (let ((level (+ base i)))
                                         (push level pi-allowed)
                                         (setf prior-values
                                               (append prior-values
                                                       (list (make-sem-neutral-var
                                                              level))))))
                              (visit (instantiate-pi-result value prior-values)
                                     pi-allowed))
                          (core-eval-error () t))))))
                 ((sem-record-type-p value)
                  (when (null (semantic-type-source value))
                    (block check-record
                      (let* ((count (length (core-record-type-fields
                                             (sem-record-type-term value))))
                             (base (when (plusp count)
                                     (allocate-synthetic-levels count)))
                             (prior-values nil)
                             (rec-allowed local-allowed))
                        (handler-case
                            (progn
                              (loop for i from 0 below count
                                    do (when (visit (instantiate-record-field-type
                                                     value i prior-values)
                                                    rec-allowed)
                                         (return-from check-record t))
                                       (let ((level (+ base i)))
                                         (push level rec-allowed)
                                         (setf prior-values
                                               (append prior-values
                                                       (list (make-sem-neutral-var
                                                              level))))))
                              nil)
                          (core-eval-error () t))))))
                 ((sem-choice-type-p value)
                  (when (null (sem-choice-type-source-global-id value))
                    (some (lambda (constructor)
                            (handler-case
                                (or (some (lambda (payload)
                                            (visit (eval-core
                                                    payload
                                                    (sem-choice-type-env value)
                                                    (sem-choice-type-global-env value))
                                                   local-allowed))
                                          (core-constructor-spec-payload-types
                                           constructor))
                                    (let* ((runtime-count
                                             (length (core-constructor-spec-payload-types
                                                      constructor)))
                                           (proof-binders
                                             (core-constructor-spec-proof-binders
                                              constructor)))
                                      (when proof-binders
                                        (let* ((base (allocate-synthetic-levels
                                                      (+ runtime-count (length proof-binders))))
                                               (choice-allowed local-allowed)
                                               (runtime-values
                                                 (loop for i from 0 below runtime-count
                                                       for level = (+ base i)
                                                       do (push level choice-allowed)
                                                       collect (make-sem-neutral-var level)))
                                               (penv
                                                 (semantic-env-extend
                                                  (sem-choice-type-env value)
                                                  runtime-values)))
                                          (loop for pb in proof-binders
                                                for j from 0
                                                thereis
                                                (prog1
                                                    (visit
                                                     (eval-core
                                                      (core-binder-type pb)
                                                      penv
                                                      (sem-choice-type-global-env value))
                                                     choice-allowed)
                                                  (let ((level (+ base runtime-count j)))
                                                    (push level choice-allowed)
                                                    (setf penv
                                                          (semantic-env-extend
                                                           penv
                                                           (list (make-sem-neutral-var
                                                                  level)))))))))))
                              (core-eval-error () t)))
                          (sem-choice-constructor-specs value))))
                 ((sem-newtype-type-p value)
                  (visit (sem-newtype-type-underlying value) local-allowed))
                 ((sem-multiplicity-type-p value)
                  (visit (sem-multiplicity-type-type value) local-allowed))
                 ((sem-lam-group-p value)
                  ;; Inspect free variables without evaluating the body so recursive
                  ;; closures cannot unfold indefinitely on synthetic neutrals
                  (let* ((binders (sem-lam-group-binders value))
                         (env (sem-lam-group-env value)))
                    (or (loop for binder in binders
                              for i from 0
                              thereis (term-references-out-of-scope-p
                                       (core-binder-type binder)
                                       env local-allowed i))
                        (term-references-out-of-scope-p
                         (sem-lam-group-body value)
                         env local-allowed (length binders)))))
                 ((sem-constructor-p value)
                  (or (visit (sem-constructor-owner value) local-allowed)
                      (some (lambda (arg) (visit arg local-allowed))
                            (sem-constructor-arguments value))))
                 ((sem-record-value-p value)
                  (some (lambda (entry)
                          (visit (sem-record-entry-value entry) local-allowed))
                        (sem-record-value-entries value)))
                 ((sem-blocked-case-p value)
                  (or (visit (sem-blocked-case-scrutinee value) local-allowed)
                      (let* ((term (sem-blocked-case-term value))
                             (base-env (sem-blocked-case-env value)))
                        (or (term-references-out-of-scope-p
                             (core-case-scrutinee-type term)
                             base-env local-allowed)
                            (term-references-out-of-scope-p
                             (core-case-result-type term)
                             base-env local-allowed)
                            (when (core-case-motive term)
                              (term-references-out-of-scope-p
                               (core-case-motive term)
                               base-env local-allowed))
                            (some (lambda (alternative)
                                    (term-references-out-of-scope-p
                                     alternative base-env local-allowed))
                                  (core-case-alternatives term))))))
                 ((sem-literal-p value) nil)
                 ((sem-equal-type-p value)
                  (or (visit (sem-equal-type-type value) local-allowed)
                      (visit (sem-equal-type-left value) local-allowed)
                      (visit (sem-equal-type-right value) local-allowed)))
                 ((sem-refl-p value)
                  (or (visit (sem-refl-type value) local-allowed)
                      (visit (sem-refl-value value) local-allowed)))
                 ((sem-blocked-rewrite-p value)
                  (or (visit (sem-blocked-rewrite-motive value) local-allowed)
                      (visit (sem-blocked-rewrite-proof value) local-allowed)
                      (visit (sem-blocked-rewrite-value value) local-allowed)))
                 (t nil))))
      (visit value allowed-levels))))

(declaim (ftype (function (t t t t t t) (values t t)) unify-elab-types)
         (ftype (function (t t t t t t &key (:type t) (:variable-types t))
                          (values t t))
                unify-elab-values))

(defun solve-meta-cell (state cell value context depth span &key value-core)
  (when (meta-cell-solved-p cell)
    (return-from solve-meta-cell
      (unify-elab-values state
                         (meta-cell-solution-value cell) value
                         context depth span)))
  (let ((cell-id (meta-cell-id cell)))
    (when (member cell-id (elaboration-state-solving-meta-stack state)
                  :test #'eql)
      (return-from solve-meta-cell (values nil :meta-cycle))))
  (when (semantic-contains-meta-cell-p value cell)
    (return-from solve-meta-cell (values nil :occurs-check)))
  (when (semantic-contains-out-of-scope-level-p value (meta-cell-depth cell))
    (return-from solve-meta-cell (values nil :meta-scope-violation)))
  (when (eq (meta-cell-reason cell) :ephemeral-placeholder)
    (setf (meta-cell-status cell) :solved
          (meta-cell-solution-core cell) (or value-core (readback-value value depth))
          (meta-cell-solution-value cell) value)
    (return-from solve-meta-cell (values t :equal)))
  (let* ((meta-depth (meta-cell-depth cell))
         (cell-context (meta-cell-context cell))
         (cell-global-env (meta-cell-global-env cell))
         (value-core (or value-core (readback-value value meta-depth))))
    (when (core-visit-term
           value-core
           (lambda (node d)
             (declare (ignore d))
             (when (and (core-meta-p node)
                        (eq (meta-cell-reason (core-meta-cell node))
                            :ephemeral-placeholder))
               (return-from solve-meta-cell (values nil :meta-scope-violation))))
           :visit-role-data-p t)
      (return-from solve-meta-cell (values nil :meta-scope-violation)))
    (let ((candidate-type
            (handler-case
                (infer-core-term cell-global-env cell-context value-core)
              (core-type-error (condition)
                (return-from solve-meta-cell
                  (values nil (or (core-type-error-reason condition)
                                  :meta-type-mismatch))))
              (core-eval-error () (values nil :meta-type-mismatch)))))
    (let ((previous-stack (elaboration-state-solving-meta-stack state)))
      (setf (elaboration-state-solving-meta-stack state)
            (cons (meta-cell-id cell) previous-stack))
      (unwind-protect
          (multiple-value-bind (ok reason)
              (unify-elab-types-compatible state
                                           candidate-type
                                           (meta-cell-type-semantic cell)
                                           cell-context meta-depth span)
            (unless ok
              (return-from solve-meta-cell
                (values nil (or reason :meta-type-mismatch)))))
        (setf (elaboration-state-solving-meta-stack state) previous-stack)))
    (setf (meta-cell-status cell) :solved
          (meta-cell-solution-value cell) value
          (meta-cell-solution-core cell) value-core)
    (values t :solved))))

(defun try-solve-sourced-eta-meta-pattern
    (state cell arguments value context depth span)
  (let* ((type-sem (force-semantic-value (meta-cell-type-semantic cell)))
         (meta-depth (meta-cell-depth cell)))
    (multiple-value-bind (source-id source-args)
        (sourced-type-info (force-semantic-value value))
      (when (and source-id
                 source-args
                 (sem-pi-group-p type-sem)
                 (semantic-contains-meta-cell-p value cell))
        (return-from try-solve-sourced-eta-meta-pattern
          (values nil :occurs-check)))
      (when (and source-id
                 source-args
                 (sem-pi-group-p type-sem))
        (let* ((binders (core-pi-group-binders (sem-pi-group-term type-sem)))
               (arity (length binders))
               (source-count (length source-args))
               (candidate-count
                 (cond
                   ((= arity (length arguments) source-count)
                    source-count)
                   ((and (= arity 1)
                         (= (length arguments) 1)
                         (> source-count 1))
                    source-count)
                   (t nil))))
          (when candidate-count
            (let* ((template (readback-pi-group type-sem meta-depth))
                   (lambda-binders
                     (core-pi-group-binders template))
                   (positions-list
                     (if (= source-count arity)
                         (list (loop for index from 0 below arity
                                     collect index))
                         (loop for position from 0 below source-count
                               collect (list position)))))
              (dolist (positions positions-list)
                (let* ((body-arguments
                         (loop for source-arg in source-args
                               for source-index from 0
                               for argument-index
                                 = (position source-index positions)
                               collect
                               (if argument-index
                                   (make-core-var
                                    :index (- arity 1 argument-index)
                                    :span span)
                                   (readback-value
                                    source-arg (+ meta-depth arity)))))
                       (body-core
                         (make-core-app-group
                          :function
                          (make-core-global :id source-id :span span)
                          :arguments body-arguments
                          :span span))
                       (solution-core
                         (make-core-lam-group
                          :binders lambda-binders
                          :body body-core
                          :span span))
                       (solution-value
                         (eval-core solution-core
                                    (kernel-env-for-depth meta-depth)
                                    (meta-cell-global-env cell)))
                       (solution-type
                         (handler-case
                             (infer-core-term
                              (meta-cell-global-env cell)
                              (meta-cell-context cell)
                              solution-core)
                           (core-type-error () nil)
                           (core-eval-error () nil))))
                  (multiple-value-bind (type-ok type-reason)
                      (if solution-type
                          (unify-elab-types-compatible
                           state solution-type type-sem
                           context depth span)
                          (values nil :meta-type-mismatch))
                    (declare (ignore type-reason))
                    (when type-ok
                      (let ((args-ok t)
                            (args-reason nil))
                        (loop for argument in arguments
                              for index from 0
                              for source-arg
                                = (nth (nth index positions) source-args)
                              do (multiple-value-bind (ok reason)
                                     (unify-elab-values
                                      state argument source-arg
                                      context depth span)
                                   (unless ok
                                     (setf args-ok nil
                                           args-reason reason)
                                     (return))))
                        (when args-ok
                          (setf (meta-cell-status cell) :solved
                                (meta-cell-solution-core cell)
                                solution-core
                                (meta-cell-solution-value cell)
                                solution-value)
                          (return-from
                              try-solve-sourced-eta-meta-pattern
                            (values t :solved))))))))
              (values nil :source-argument-mismatch))))))))

(defun try-solve-meta-pattern (state cell arguments value context depth span)
  (let ((type-sem (force-semantic-value (meta-cell-type-semantic cell)))
        (meta-depth (meta-cell-depth cell)))
    (unless (sem-pi-group-p type-sem)
      (return-from try-solve-meta-pattern
        (values nil :higher-order-unification)))
    (let* ((binders (core-pi-group-binders (sem-pi-group-term type-sem)))
           (arity (length binders)))
      (unless (= arity (length arguments))
        (return-from try-solve-meta-pattern
          (values nil :higher-order-unification)))
      (let ((levels nil))
        (dolist (argument arguments)
          (let ((argument (force-semantic-value argument)))
            (unless (and (sem-neutral-p argument)
                         (null (sem-neutral-spine argument))
                         (eq (sem-neutral-head-kind
                              (sem-neutral-head argument))
                             :var)
                         (integerp (sem-neutral-head-value
                                    (sem-neutral-head argument)))
                         (not (member (sem-neutral-head-value
                                       (sem-neutral-head argument))
                                      levels :test #'=)))
              (return-from try-solve-meta-pattern
                (try-solve-sourced-eta-meta-pattern
                 state cell arguments value context depth span)))
            (push (sem-neutral-head-value (sem-neutral-head argument))
                  levels)))
        (setf levels (nreverse levels))
        (when (semantic-contains-meta-cell-p value cell)
          (return-from try-solve-meta-pattern
            (values nil :occurs-check)))
        (when (semantic-contains-out-of-scope-level-p value meta-depth levels)
          (return-from try-solve-meta-pattern
            (values nil :meta-scope-violation)))
        (let* ((level-map
                 (loop for level in levels
                       for index from 0
                       collect (cons level index)))
               (bindings (make-hash-table :test #'eql))
               (fresh-values
                 (loop for index from 0 below arity
                       collect (make-sem-neutral-var (+ meta-depth index))))
               (template (readback-pi-group type-sem meta-depth))
               (binder-list (core-pi-group-binders template))
               (body-value nil)
               (body-core nil)
               (solution-core nil)
               (solution-value nil))
          (loop for index from 0 below arity
                do (setf (gethash index bindings)
                         (nth index fresh-values)))
          (setf body-value
                (substitute-semantic-pattern value level-map bindings)
                body-core (readback-value body-value (+ meta-depth arity))
                solution-core
                (make-core-lam-group
                 :binders binder-list
                 :body body-core
                 :span span)
                solution-value
                (eval-core solution-core
                           (kernel-env-for-depth meta-depth)
                           (meta-cell-global-env cell)))
          (let ((solution-type
                  (infer-core-term
                   (meta-cell-global-env cell)
                   (meta-cell-context cell)
                   solution-core)))
            (multiple-value-bind (ok reason)
                (unify-elab-types-compatible
                 state solution-type type-sem
                 context depth span)
              (unless ok
                (return-from try-solve-meta-pattern
                  (values nil (or reason :meta-type-mismatch))))))
          (setf (meta-cell-status cell) :solved
                (meta-cell-solution-core cell) solution-core
                (meta-cell-solution-value cell) solution-value)
          (values t :solved))))))

(defun unify-meta-values (state left right context depth span)
  (let* ((left-cell (sem-meta-cell left))
         (right-cell (sem-meta-cell right))
         (left-args (sem-meta-arguments left))
         (right-args (sem-meta-arguments right)))
    (when (and (meta-cell-same-p left-cell right-cell)
               (= (length left-args) (length right-args)))
      (loop for left-arg in left-args
            for right-arg in right-args
            do (multiple-value-bind (ok reason)
                   (unify-elab-values state left-arg right-arg
                                      context depth span)
                 (unless ok
                   (return-from unify-meta-values
                     (values nil (or reason :meta-argument-mismatch))))))
      (return-from unify-meta-values (values t :equal)))
    (cond
      ((and (null left-args) (not (meta-cell-solved-p left-cell)))
       (if (and (null right-args) (not (meta-cell-solved-p right-cell)))
           (let ((a
                   (if (>= (meta-cell-depth left-cell)
                           (meta-cell-depth right-cell))
                       (solve-meta-cell state left-cell right
                                        context depth span)
                       (solve-meta-cell state right-cell left
                                        context depth span))))
             (if a
                 (values t :solved)
                 (values nil :meta-mismatch)))
           (solve-meta-cell state left-cell right context depth span)))
      ((and (null right-args) (not (meta-cell-solved-p right-cell)))
       (solve-meta-cell state right-cell left context depth span))
      ((not (null left-args))
       (try-solve-meta-pattern state left-cell left-args right
                               context depth span))
      ((not (null right-args))
       (try-solve-meta-pattern state right-cell right-args left
                               context depth span))
      (t (values nil :higher-order-unification)))))

(defun elaborate-normalize-value (value)
  (let ((forced (force-semantic-value value)))
    (if (sem-neutral-p forced)
        (or (kernel-try-reduce-neutral-application forced) forced)
        forced)))

(defun neutral-global-application-arguments (value)
  (when (sem-neutral-p value)
    (let ((head (sem-neutral-head value)))
      (when (eq (sem-neutral-head-kind head) :global)
        (let ((arguments nil)
              (ok t))
          (dolist (frame (sem-neutral-spine value))
            (if (sem-neutral-app-p frame)
                (setf arguments
                      (append arguments
                              (sem-neutral-app-arguments frame)))
                (setf ok nil)))
          (when ok
            (values (sem-neutral-head-value head) arguments t)))))))

(defun sourced-type-info (value)
  (cond
    ((sem-choice-type-p value)
     (values (sem-choice-type-source-global-id value)
             (sem-choice-type-source-args value)))
    ((sem-newtype-type-p value)
     (values (sem-newtype-type-source-global-id value)
             (sem-newtype-type-source-args value)))
    (t (values nil nil))))

(defun neutral-sourced-type-matches-p (neutral sourced)
  (multiple-value-bind (id args ok)
      (neutral-global-application-arguments neutral)
    (multiple-value-bind (source-id source-args)
        (sourced-type-info sourced)
      (and ok
           id source-id
           (string= id source-id)
           (= (length args) (length source-args))))))

(defun unify-neutral-sourced-type
    (state neutral sourced context depth span)
  (multiple-value-bind (id args ok)
      (neutral-global-application-arguments neutral)
    (declare (ignore ok))
    (multiple-value-bind (source-id source-args)
        (sourced-type-info sourced)
      (declare (ignore source-id))
      (loop for left-arg in args
            for right-arg in source-args
            do (multiple-value-bind (equal reason)
                   (unify-elab-values
                    state left-arg right-arg context depth span)
                 (unless equal
                   (return-from unify-neutral-sourced-type
                     (values nil (or reason :source-argument-mismatch))))))
      (values t :equal))))

(defun unify-elab-values (state raw-left raw-right context depth span
                         &key type variable-types)
  (let ((left (elaborate-normalize-value raw-left))
        (right (elaborate-normalize-value raw-right)))
    (flet ((effective-variable-types ()
             (if (kernel-context-p context)
                 (let ((ctx-vars (kernel-context-variable-types context)))
                   (if variable-types
                       (append variable-types ctx-vars)
                       ctx-vars))
                 variable-types)))
      (cond
      ((eq left right) (values t :equal))
      ((and (sem-meta-p left) (sem-meta-p right))
       (unify-meta-values state left right context depth span))
      ((sem-meta-p left)
       (if (null (sem-meta-arguments left))
           (solve-meta-cell state (sem-meta-cell left) right context depth span)
           (try-solve-meta-pattern state (sem-meta-cell left)
                                   (sem-meta-arguments left) right
                                   context depth span)))
      ((sem-meta-p right)
       (if (null (sem-meta-arguments right))
           (solve-meta-cell state (sem-meta-cell right) left context depth span)
           (try-solve-meta-pattern state (sem-meta-cell right)
                                   (sem-meta-arguments right) left
                                   context depth span)))
      ((or (equal-proof-domain-p type)
           (acc-proof-domain-p type))
       (values t :equal))
      ((and (sem-universe-p left) (sem-universe-p right))
       (if (and (eq (level-leq (sem-universe-level left)
                               (sem-universe-level right))
                    :yes)
                (eq (level-leq (sem-universe-level right)
                               (sem-universe-level left))
                    :yes))
           (values t :equal)
           (values nil :universe-level)))
      ((and (sem-pi-group-p left) (sem-pi-group-p right))
       (let* ((left-term (sem-pi-group-term left))
              (right-term (sem-pi-group-term right)))
         (when (and (eq left-term right-term)
                    (null (sem-pi-group-env left))
                    (null (sem-pi-group-env right)))
           (return-from unify-elab-values (values t :equal)))
         (let ((left-binders (core-pi-group-binders left-term))
               (right-binders (core-pi-group-binders right-term)))
         (unless (= (length left-binders) (length right-binders))
           (return-from unify-elab-values
             (values nil :binder-mismatch)))
         (let ((left-total (core-pi-group-total-p left-term))
               (right-total (core-pi-group-total-p right-term)))
           (unless (or (equal left-total right-total)
                       (and left-total (not right-total)))
             (return-from unify-elab-values
               (values nil (if (and (not left-total) right-total)
                               :total-direction
                               :binder-mismatch))))
           (unless (equal (core-pi-group-result-multiplicity left-term)
                          (core-pi-group-result-multiplicity right-term))
             (return-from unify-elab-values
               (values nil :multiplicity-mismatch)))
           (unless (equal (core-pi-group-multiplicity left-term)
                          (core-pi-group-multiplicity right-term))
             (return-from unify-elab-values
               (values nil :multiplicity-mismatch))))
         (unless (every (lambda (a b)
                               (and (equal (core-binder-multiplicity a)
                                           (core-binder-multiplicity b))
                                    (equal (core-binder-visibility a)
                                           (core-binder-visibility b))))
                             left-binders right-binders)
           (return-from unify-elab-values
             (values nil :binder-mismatch)))
         (let ((left-env (sem-pi-group-env left))
               (right-env (sem-pi-group-env right))
               (left-genv (sem-pi-group-global-env left))
               (right-genv (sem-pi-group-global-env right)))
           (loop for left-binder in left-binders
                 for right-binder in right-binders
                 do (let ((left-domain
                            (force-semantic-value
                             (eval-core (core-binder-type left-binder)
                                        left-env left-genv)))
                          (right-domain
                            (force-semantic-value
                             (eval-core (core-binder-type right-binder)
                                        right-env right-genv))))
                      (multiple-value-bind (ok reason)
                          (unify-elab-types state left-domain right-domain
                                            context depth span)
                        (unless ok
                          (return-from unify-elab-values
                            (values nil (or reason :pi-domain-mismatch)))))
                      (let ((fresh (make-sem-neutral-var
                                    (allocate-synthetic-levels 1))))
                        (setf left-env (cons fresh left-env)
                              right-env (cons fresh right-env)))))
           (let ((left-result
                   (force-semantic-value
                    (eval-core (core-pi-group-result left-term)
                               left-env left-genv)))
                 (right-result
                   (force-semantic-value
                    (eval-core (core-pi-group-result right-term)
                               right-env right-genv))))
             (unify-elab-types state left-result right-result
                               context depth span))))))
      ((and (sem-record-type-p left) (sem-record-type-p right))
       (let ((left-term (sem-record-type-term left))
             (right-term (sem-record-type-term right)))
         (when (and (eq left-term right-term)
                    (null (sem-record-type-env left))
                    (null (sem-record-type-env right)))
           (return-from unify-elab-values (values t :equal)))
         (let ((left-fields (core-record-type-fields left-term))
               (right-fields (core-record-type-fields right-term)))
           (unless (= (length left-fields) (length right-fields))
             (return-from unify-elab-values (values nil :field-mismatch)))
           (let ((left-env (sem-record-type-env left))
                 (right-env (sem-record-type-env right))
                 (left-genv (sem-record-type-global-env left))
                 (right-genv (sem-record-type-global-env right)))
             (loop for left-field in left-fields
                   for right-field in right-fields
                   do (unless (equal (core-field-name left-field)
                                     (core-field-name right-field))
                        (return-from unify-elab-values
                          (values nil :field-mismatch)))
                      (let ((left-type
                              (force-semantic-value
                               (eval-core (core-field-type left-field)
                                          left-env left-genv)))
                            (right-type
                              (force-semantic-value
                               (eval-core (core-field-type right-field)
                                          right-env right-genv))))
                        (multiple-value-bind (ok reason)
                            (unify-elab-types state left-type right-type
                                              context depth span)
                          (unless ok
                            (return-from unify-elab-values
                              (values nil (or reason :field-type-mismatch)))))
                        (let ((fresh (make-sem-neutral-var
                                      (allocate-synthetic-levels 1))))
                          (setf left-env (cons fresh left-env)
                                right-env (cons fresh right-env)))))
             (values t :equal)))))
      ((and (sem-choice-type-p left) (sem-choice-type-p right))
       (let ((left-id (sem-choice-type-nominal-id left))
             (right-id (sem-choice-type-nominal-id right))
             (left-source (sem-choice-type-source-global-id left))
             (right-source (sem-choice-type-source-global-id right))
             (left-args (sem-choice-type-source-args left))
             (right-args (sem-choice-type-source-args right))
             (saved-active (elaboration-state-active-nominal-choices state))
             (pushed-nominal-p nil))
         (when (and (eq (sem-choice-type-term left)
                        (sem-choice-type-term right))
                    (null (sem-choice-type-env left))
                    (null (sem-choice-type-env right))
                    (equal left-id right-id))
           (return-from unify-elab-values (values t :equal)))
         (when (or left-id right-id)
           (unless (and left-id right-id (equal left-id right-id))
             (return-from unify-elab-values (values nil :nominal-mismatch)))
           (when (and left-source right-source
                      (string= left-source right-source)
                      (string= left-source left-id))
             (unless (= (length left-args) (length right-args))
               (return-from unify-elab-values
                 (values nil :source-argument-mismatch)))
             (loop for left-arg in left-args
                   for right-arg in right-args
                   do (multiple-value-bind (ok reason)
                          (unify-elab-values state left-arg right-arg
                                             context depth span)
                        (unless ok
                          (return-from unify-elab-values
                            (values nil (or reason
                                            :source-argument-mismatch))))))
             (return-from unify-elab-values (values t :equal)))
           (when (member left-id saved-active :test #'equal)
             (let ((env-marker (cons left-id :env))
                   (left-env (sem-choice-type-env left))
                   (right-env (sem-choice-type-env right)))
               (when (or (member env-marker saved-active :test #'equal)
                         (/= (length left-env) (length right-env)))
                 (return-from unify-elab-values (values t :equal)))
               (setf (elaboration-state-active-nominal-choices state)
                     (cons env-marker saved-active))
               (unwind-protect
                    (loop for le in left-env
                          for re in right-env
                          do (multiple-value-bind (ok reason)
                                 (unify-elab-values state le re
                                                    context depth span)
                               (unless ok
                                 (return-from unify-elab-values
                                   (values nil (or reason
                                                   :source-argument-mismatch))))))
                 (setf (elaboration-state-active-nominal-choices state)
                       saved-active))
               (return-from unify-elab-values (values t :equal))))
           (setf (elaboration-state-active-nominal-choices state)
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
                   (return-from unify-elab-values (values t :equal)))
                 (when (/= (length left-env) (length right-env))
                   (return-from unify-elab-values (values nil :source-argument-mismatch)))
                 (setf (elaboration-state-active-nominal-choices state)
                       (cons (list :structural-env left-term right-term) saved-active))
                 (unwind-protect
                      (loop for le in left-env
                            for re in right-env
                            do (multiple-value-bind (ok reason)
                                   (unify-elab-values state le re
                                                      context depth span)
                                 (unless ok
                                   (return-from unify-elab-values
                                     (values nil (or reason
                                                     :source-argument-mismatch))))))
                   (setf (elaboration-state-active-nominal-choices state)
                         saved-active))
                 (return-from unify-elab-values (values t :equal))))
             (setf (elaboration-state-active-nominal-choices state)
                   (cons (list :structural left-term right-term) saved-active)
                   pushed-nominal-p t)))
         (unwind-protect
              (let ((left-specs (sem-choice-constructor-specs left))
                    (right-specs (sem-choice-constructor-specs right)))
                (unless (= (length left-specs) (length right-specs))
                  (return-from unify-elab-values (values nil :constructor-mismatch)))
                (dolist (left-spec left-specs)
                  (let ((right-spec
                          (find-choice-constructor-spec-by-key
                           right
                           (core-constructor-spec-name left-spec)
                           (core-constructor-spec-unique-id left-spec))))
                    (unless right-spec
                      (return-from unify-elab-values
                        (values nil :constructor-mismatch)))
                    (let ((left-payloads
                            (eval-choice-payload-types left left-spec))
                          (right-payloads
                            (eval-choice-payload-types right right-spec)))
                      (unless (= (length left-payloads) (length right-payloads))
                        (return-from unify-elab-values
                          (values nil :constructor-arity)))
                      (loop for l in left-payloads
                            for r in right-payloads
                            do (multiple-value-bind (ok reason)
                                   (unify-elab-types state l r context depth span)
                                 (unless ok
                                   (return-from unify-elab-values
                                     (values nil (or reason :constructor-payload))))))
                      (let ((left-proofs (core-constructor-spec-proof-binders left-spec))
                            (right-proofs (core-constructor-spec-proof-binders right-spec)))
                        (unless (= (length left-proofs) (length right-proofs))
                          (return-from unify-elab-values
                            (values nil :constructor-arity)))
                        (when left-proofs
                          (let* ((runtime-count (length left-payloads))
                                 (runtime-vars
                                   (loop for i from 0 below runtime-count
                                         collect (make-sem-neutral-var (+ depth i))))
                                 (left-env (semantic-env-extend
                                            (sem-choice-type-env left) runtime-vars))
                                 (right-env (semantic-env-extend
                                             (sem-choice-type-env right) runtime-vars))
                                 (left-genv (sem-choice-type-global-env left))
                                 (right-genv (sem-choice-type-global-env right))
                                 (inner-ctx context))
                            (loop for lt in left-payloads
                                  for i from 0
                                  do (setf inner-ctx
                                           (kernel-context-extend
                                            inner-ctx (format nil "$unify-p~D" i) lt)))
                            (loop for lp in left-proofs
                                  for rp in right-proofs
                                  for j from 0
                                  do (let ((ltype (force-semantic-value
                                                   (eval-core (core-binder-type lp)
                                                              left-env left-genv)))
                                           (rtype (force-semantic-value
                                                   (eval-core (core-binder-type rp)
                                                              right-env right-genv))))
                                       (multiple-value-bind (ok reason)
                                           (unify-elab-types
                                            state ltype rtype inner-ctx
                                            (+ depth runtime-count j) span)
                                         (unless ok
                                           (return-from unify-elab-values
                                             (values nil (or reason :constructor-proof)))))
                                       (let ((fresh (make-sem-neutral-var
                                                     (+ depth runtime-count j))))
                                         (setf left-env (semantic-env-extend left-env (list fresh))
                                               right-env (semantic-env-extend right-env (list fresh))
                                               inner-ctx (kernel-context-extend
                                                          inner-ctx (format nil "$unify-pr~D" j)
                                                          ltype :multiplicity :erased)))))))))))
                (values t :equal))
           (when pushed-nominal-p
             (setf (elaboration-state-active-nominal-choices state) saved-active)))))
      ((and (sem-equal-type-p left) (sem-equal-type-p right))
       (multiple-value-bind (ok reason)
           (unify-elab-types state
                             (sem-equal-type-type left)
                             (sem-equal-type-type right)
                             context depth span)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :equal-type-mismatch)))))
       (multiple-value-bind (ok reason)
           (unify-elab-values state
                              (sem-equal-type-left left)
                              (sem-equal-type-left right)
                              context depth span
                              :type (sem-equal-type-type left)
                              :variable-types variable-types)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :equal-left-mismatch)))))
       (unify-elab-values state
                          (sem-equal-type-right left)
                          (sem-equal-type-right right)
                          context depth span
                          :type (sem-equal-type-type left)
                          :variable-types variable-types))
      ((or (sem-equal-type-p left) (sem-equal-type-p right))
       (values nil :head-mismatch))
      ((and (sem-refl-p left) (sem-refl-p right))
       (multiple-value-bind (ok reason)
           (unify-elab-types state
                             (sem-refl-type left)
                             (sem-refl-type right)
                             context depth span)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :refl-type-mismatch)))))
       (unify-elab-values state
                          (sem-refl-value left)
                          (sem-refl-value right)
                          context depth span))
      ((and (sem-blocked-rewrite-p left)
            (sem-blocked-rewrite-p right))
       (multiple-value-bind (ok reason)
           (unify-elab-values state
                              (sem-blocked-rewrite-motive left)
                              (sem-blocked-rewrite-motive right)
                              context depth span)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :rewrite-motive)))))
       (multiple-value-bind (ok reason)
           (unify-elab-values state
                              (sem-blocked-rewrite-proof left)
                              (sem-blocked-rewrite-proof right)
                              context depth span)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :rewrite-proof)))))
       (unify-elab-values state
                          (sem-blocked-rewrite-value left)
                          (sem-blocked-rewrite-value right)
                          context depth span))
      ((or (sem-multiplicity-type-p left)
           (sem-multiplicity-type-p right))
       (unless (and (sem-multiplicity-type-p left)
                    (sem-multiplicity-type-p right))
         (return-from unify-elab-values
           (values nil :multiplicity-mismatch)))
       (unless (eq (sem-multiplicity-type-multiplicity left)
                   (sem-multiplicity-type-multiplicity right))
         (return-from unify-elab-values
           (values nil :multiplicity-mismatch)))
       (unify-elab-types state
                         (sem-multiplicity-type-type left)
                         (sem-multiplicity-type-type right)
                         context depth span))
      ((or (sem-newtype-type-p left) (sem-newtype-type-p right))
       (unless (and (sem-newtype-type-p left)
                    (sem-newtype-type-p right))
         (return-from unify-elab-values (values nil :nominal-mismatch)))
       (let ((left-id (sem-newtype-type-nominal-id left))
             (right-id (sem-newtype-type-nominal-id right))
             (left-source (sem-newtype-type-source-global-id left))
             (right-source (sem-newtype-type-source-global-id right))
             (left-args (sem-newtype-type-source-args left))
             (right-args (sem-newtype-type-source-args right)))
         (unless (and left-id right-id (equal left-id right-id))
           (return-from unify-elab-values (values nil :nominal-mismatch)))
         (when (and left-source right-source
                    (string= left-source right-source))
           (unless (= (length left-args) (length right-args))
             (return-from unify-elab-values
               (values nil :source-argument-mismatch)))
           (loop for left-arg in left-args
                 for right-arg in right-args
                 do (multiple-value-bind (ok reason)
                        (unify-elab-values state left-arg right-arg
                                           context depth span)
                      (unless ok
                        (return-from unify-elab-values
                          (values nil (or reason
                                          :source-argument-mismatch)))))))
         (unify-elab-types state
                           (sem-newtype-type-underlying left)
                           (sem-newtype-type-underlying right)
                           context depth span)))
      ((and (sem-constructor-p left) (sem-constructor-p right))
       (unless (and (string= (sem-constructor-name left)
                             (sem-constructor-name right))
                    (equal (sem-constructor-unique-id left)
                           (sem-constructor-unique-id right))
                    (= (length (sem-constructor-arguments left))
                       (length (sem-constructor-arguments right))))
         (return-from unify-elab-values
           (values nil :constructor-mismatch)))
       (let* ((left-args (sem-constructor-arguments left))
              (right-args (sem-constructor-arguments right))
              (forced-owner (force-semantic-value (sem-constructor-owner left)))
              (spec (when (sem-choice-type-p forced-owner)
                      (find-choice-constructor-spec-by-key
                       forced-owner
                       (sem-constructor-name left)
                       (sem-constructor-unique-id left)))))
         (if (and spec (core-constructor-spec-proof-binders spec))
             (let* ((payload-types (eval-choice-payload-types forced-owner spec))
                    (runtime-arity (length payload-types))
                    (left-runtime (subseq left-args 0 runtime-arity))
                    (right-runtime (subseq right-args 0 runtime-arity))
                    (left-proofs (subseq left-args runtime-arity))
                    (right-proofs (subseq right-args runtime-arity)))
               (loop for pt in payload-types
                     for l in left-runtime
                     for r in right-runtime
                     do (multiple-value-bind (ok reason)
                            (unify-elab-values state l r context depth span
                                               :type pt
                                               :variable-types variable-types)
                          (unless ok
                            (return-from unify-elab-values
                              (values nil (or reason :constructor-payload))))))
               (let ((proof-types
                       (eval-choice-proof-types
                        forced-owner spec left-runtime left-proofs)))
                 (loop for pt in proof-types
                       for l in left-proofs
                       for r in right-proofs
                       do (multiple-value-bind (ok reason)
                              (unify-elab-values state l r context depth span
                                                 :type pt
                                                 :variable-types variable-types)
                            (unless ok
                              (return-from unify-elab-values
                                (values nil (or reason :constructor-payload))))))))
             (loop for l in left-args
                   for r in right-args
                   do (multiple-value-bind (ok reason)
                          (unify-elab-values state l r context depth span
                                             :variable-types variable-types)
                        (unless ok
                          (return-from unify-elab-values
                            (values nil (or reason :constructor-payload))))))))
       (values t :equal))
      ((and (sem-literal-p left) (sem-literal-p right))
       (if (%literal-values-equal-p left right)
           (values t :equal)
           (values nil :literal-mismatch)))
      ((and (sem-neutral-p left) (sem-neutral-p right))
       (let ((left-head (sem-neutral-head left))
             (right-head (sem-neutral-head right)))
         (unless (eq (sem-neutral-head-kind left-head)
                     (sem-neutral-head-kind right-head))
           (return-from unify-elab-values (values nil :head-mismatch)))
         (if (eq (sem-neutral-head-kind left-head) :blocked)
             (multiple-value-bind (ok reason)
                 (unify-elab-values state
                                    (sem-neutral-head-value left-head)
                                    (sem-neutral-head-value right-head)
                                    context depth span
                                    :variable-types variable-types)
               (unless ok
                 (return-from unify-elab-values
                   (values nil (or reason :head-mismatch)))))
             (unless (equal (sem-neutral-head-value left-head)
                            (sem-neutral-head-value right-head))
               (return-from unify-elab-values (values nil :head-mismatch)))))
       (let ((left-spine (sem-neutral-spine left))
             (right-spine (sem-neutral-spine right)))
         (when (and (null left-spine) (null right-spine))
           (return-from unify-elab-values (values t :equal)))
         (unless (= (length left-spine) (length right-spine))
           (return-from unify-elab-values (values nil :spine-mismatch)))
         (let* ((eff-var-types (effective-variable-types))
                (left-domain-frames
                  (neutral-spine-argument-domains left eff-var-types))
                (right-domain-frames
                  (neutral-spine-argument-domains right eff-var-types)))
           (loop for lf in left-spine
                 for rf in right-spine
                 for ldf in left-domain-frames
                 for rdf in right-domain-frames
                 do (cond
                      ((and (sem-neutral-app-p lf) (sem-neutral-app-p rf))
                       (unless (= (length (sem-neutral-app-arguments lf))
                                  (length (sem-neutral-app-arguments rf)))
                         (return-from unify-elab-values
                           (values nil :spine-mismatch)))
                       (let ((args (sem-neutral-app-arguments lf))
                             (ras (sem-neutral-app-arguments rf))
                             (ld (if (eq ldf :unknown) nil ldf))
                             (rd (if (eq rdf :unknown) nil rdf)))
                         (loop for la in args
                               for ra in ras
                               for ld1 in (or ld (make-list (length args)))
                               for rd1 in (or rd (make-list (length ras)))
                               for domain = (or ld1 rd1)
                               do (multiple-value-bind (ok reason)
                                      (unify-elab-values state la ra
                                                         context depth span
                                                         :type domain
                                                         :variable-types
                                                         variable-types)
                                    (unless ok
                                      (return-from unify-elab-values
                                        (values nil (or reason :spine-mismatch))))))))
                      ((and (sem-neutral-projection-p lf)
                            (sem-neutral-projection-p rf))
                       (unless (equal (sem-neutral-projection-key lf)
                                      (sem-neutral-projection-key rf))
                         (return-from unify-elab-values
                           (values nil :spine-mismatch))))
                      (t (return-from unify-elab-values
                           (values nil :spine-mismatch)))))
           (values t :equal))))
      ((and (sem-record-value-p left) (sem-record-value-p right))
       (let ((le (sem-record-value-entries left))
             (re (sem-record-value-entries right)))
         (unless (= (length le) (length re))
           (return-from unify-elab-values (values nil :field-mismatch)))
         (loop for l in le for r in re
               do (unless (equal (sem-record-entry-name l)
                                 (sem-record-entry-name r))
                    (return-from unify-elab-values
                      (values nil :field-mismatch)))
                  (multiple-value-bind (ok reason)
                      (unify-elab-values state
                                         (sem-record-entry-value l)
                                         (sem-record-entry-value r)
                                         context depth span)
                    (unless ok
                      (return-from unify-elab-values (values nil reason)))))
         (values t :equal)))
      ((and (sem-acc-type-p left) (sem-acc-type-p right))
       (let ((left-types (sem-acc-type-types left))
             (right-types (sem-acc-type-types right))
             (left-indices (sem-acc-type-indices left))
             (right-indices (sem-acc-type-indices right)))
         (unless (and (= (length left-types) (length right-types))
                      (= (length left-indices) (length right-indices))
                      (= (length left-types) (length left-indices)))
           (return-from unify-elab-values
             (values nil :acc-arity-mismatch)))
         (loop for lt in left-types
               for rt in right-types
               do (multiple-value-bind (ok reason)
                      (unify-elab-types state lt rt context depth span)
                    (unless ok
                      (return-from unify-elab-values
                        (values nil (or reason :acc-type-mismatch))))))
         (multiple-value-bind (ok reason)
             (unify-elab-values state
                                (sem-acc-type-relation left)
                                (sem-acc-type-relation right)
                                context depth span
                                :variable-types variable-types)
           (unless ok
             (return-from unify-elab-values
               (values nil (or reason :acc-relation-mismatch)))))
         (loop for domain in left-types
               for li in left-indices
               for ri in right-indices
               do (multiple-value-bind (ok reason)
                      (unify-elab-values state li ri context depth span
                                         :type domain
                                         :variable-types variable-types)
                    (unless ok
                      (return-from unify-elab-values
                        (values nil (or reason :acc-index-mismatch))))))
         (values t :equal)))
      ((or (sem-acc-type-p left) (sem-acc-type-p right))
       (values nil :head-mismatch))
      ((and (sem-blocked-wf-rec-p left) (sem-blocked-wf-rec-p right))
       (multiple-value-bind (ok reason)
           (unify-elab-values state
                              (sem-blocked-wf-rec-step left)
                              (sem-blocked-wf-rec-step right)
                              context depth span
                              :variable-types variable-types)
         (unless ok
           (return-from unify-elab-values
             (values nil (or reason :wf-rec-step)))))
       (let ((left-indices (sem-blocked-wf-rec-indices left))
             (right-indices (sem-blocked-wf-rec-indices right)))
         (unless (= (length left-indices) (length right-indices))
           (return-from unify-elab-values
             (values nil :wf-rec-arity)))
         (loop for li in left-indices
               for ri in right-indices
               do (multiple-value-bind (ok reason)
                      (unify-elab-values state li ri context depth span
                                         :variable-types variable-types)
                    (unless ok
                      (return-from unify-elab-values
                        (values nil (or reason :wf-rec-index))))))
         (values t :equal)))
      ((and (sem-neutral-p left)
            (or (sem-choice-type-p right)
                (sem-newtype-type-p right))
            (neutral-sourced-type-matches-p left right))
       (unify-neutral-sourced-type
        state left right context depth span))
      ((and (sem-neutral-p right)
            (or (sem-choice-type-p left)
                (sem-newtype-type-p left))
            (neutral-sourced-type-matches-p right left))
       (unify-neutral-sourced-type
        state right left context depth span))
      (t
       (let ((eff-var-types (effective-variable-types)))
         (multiple-value-bind (ok reason)
             (if type
                 (convert-value type left right :variable-types eff-var-types)
                 (convert-canonical left right :variable-types eff-var-types))
           (values ok (or reason :unify-failed)))))))))

(defun unify-elab-types (state left right context depth span)
  (unify-elab-values state left right context depth span))

(defun add-elab-constraint (state kind payload &key span origin)
  (let ((constraint
          (make-elab-constraint
           :kind kind
           :payload payload
           :span span
           :origin origin)))
    (setf (elaboration-state-constraints state)
          (append (elaboration-state-constraints state)
                  (list constraint)))
    constraint))

(defun try-solve-elab-constraint (state constraint)
  (solve-elab-constraint state constraint))

(defun solve-pending-constraints (state)
  (loop
    (let ((progress nil)
          (remaining nil))
      (dolist (constraint (elaboration-state-constraints state))
        (case (try-solve-elab-constraint state constraint)
          ((:solved :drop)
           (setf progress t))
          (:defer
           (push constraint remaining))
          (otherwise
           (push constraint remaining))))
      (setf (elaboration-state-constraints state) (nreverse remaining))
      (cond
        ((null remaining)
         (return t))
        ((not progress)
         (if (some (lambda (constraint)
                     (default-pending-constraint state constraint))
                   remaining)
             nil
             (let ((constraint (first remaining)))
               (if (eq (elab-constraint-kind constraint) :proof-goal)
                   (report-unsolved-proof-goal state constraint)
                   (elaborate-fail
                    :unresolved-constraint
                    (format nil "could not solve ~A constraint"
                            (elab-constraint-kind constraint))
                    nil
                    :span (elab-constraint-span constraint)
                    :details (list :constraint constraint))))))))))

(defun resolve-ready-constraints (state)
  (let ((remaining nil))
    (dolist (constraint (elaboration-state-constraints state))
      (handler-case
          (case (try-solve-elab-constraint state constraint)
            ((:solved :drop) nil)
            (otherwise (push constraint remaining)))
        (error () (push constraint remaining))))
    (setf (elaboration-state-constraints state) (nreverse remaining))
    state))

(defun zonk-core-term (term state &optional (depth 0))
  (core-walk
   term
   (lambda (var depth) (declare (ignore depth)) var)
   depth
   (lambda (meta depth)
     (let* ((cell (core-meta-cell meta))
            (solution (meta-cell-solution-core cell)))
       (unless (and (meta-cell-solved-p cell) solution)
         (elaborate-fail
          :unsolved-metavariable
          (format nil "unsolved metavariable ?~D"
                  (meta-cell-id cell))
          nil
          :span (or (core-meta-span meta) (meta-cell-span cell))
          :details (list :meta-id (meta-cell-id cell)
                         :reason (meta-cell-reason cell))))
       (let ((shift (- depth (meta-cell-depth cell))))
         (when (minusp shift)
           (elaborate-fail
            :meta-scope-error
            "metavariable solution appears in a context shallower than its creation"
            nil
            :span (core-meta-span meta)
            :details (list :meta-id (meta-cell-id cell))))
         (zonk-core-term
          (if (zerop shift)
              solution
              (core-shift solution shift 0))
          state depth))))))

(defun zonk-core-term-maybe (term state &optional (depth 0))
  (core-walk
   term
   (lambda (var depth) (declare (ignore depth)) var)
   depth
   (lambda (meta depth)
     (let* ((cell (core-meta-cell meta))
            (solution (meta-cell-solution-core cell)))
       (if (and (meta-cell-solved-p cell)
                solution
                (>= depth (meta-cell-depth cell)))
           (let ((shift (- depth (meta-cell-depth cell))))
             (zonk-core-term-maybe
              (if (zerop shift)
                  solution
                  (core-shift solution shift 0))
              state depth))
           meta)))))

(defun zonk-core-definition (state definition)
  (let* ((signature (core-definition-signature definition))
         (body (core-definition-body definition)))
    (make-core-definition
     :id (core-definition-id definition)
     :kind (core-definition-kind definition)
     :signature (when signature (zonk-core-term signature state))
     :body (when body (zonk-core-term body state))
     :total-p (core-definition-total-p definition)
     :pure-p (core-definition-pure-p definition)
     :coverage-complete-p (core-definition-coverage-complete-p definition)
     :value-multiplicity (core-definition-value-multiplicity definition)
     :unrestricted-p (core-definition-unrestricted-p definition)
     :runtime-representation (core-definition-runtime-representation definition)
     :span (core-definition-span definition))))

(defun unify-elab-types-compatible
    (state actual expected context depth span)
  (multiple-value-bind (ok reason)
      (unify-elab-types state actual expected context depth span)
    (if ok
        (values t reason)
        (let ((actual-value (elaborate-normalize-value actual))
              (expected-value (elaborate-normalize-value expected)))
          (if (and (sem-universe-p actual-value)
                   (sem-universe-p expected-value)
                   (eq (level-leq (sem-universe-level actual-value)
                                  (sem-universe-level expected-value))
                       :yes))
              (values t :universe-level)
              (values nil reason))))))

(defun ensure-elaborate-type-compatible
    (state actual expected context depth span node &key code)
  (multiple-value-bind (ok reason)
      (unify-elab-types-compatible state actual expected context depth span)
    (unless ok
      (elaborate-fail
       (or code :type-mismatch)
       (format nil "type mismatch (~A)" reason)
       node
       :span span
       :expected expected
       :actual actual
       :details (list :reason reason))))
  t)

(defun core-term-meta-cells (term)
  (let ((cells nil))
    (core-walk term
               (lambda (var depth) (declare (ignore depth)) var)
               0
               (lambda (meta depth)
                 (declare (ignore depth))
                 (pushnew (core-meta-cell meta) cells
                          :key #'meta-cell-id :test #'eql)
                 meta))
    cells))

(defun interface-constraint-display-name (interface-id)
  (if (stringp interface-id)
      (let ((colon (position #\: interface-id :from-end t)))
        (if colon (subseq interface-id (1+ colon)) interface-id))
      (format nil "~A" interface-id)))

(defun hole-type-constraints (hole constraints &optional expected-override)
  (let* ((context (elab-hole-context hole))
         (expected (or expected-override (elab-hole-expected-type hole)))
         (depth (kernel-context-depth context))
         (target-core (when expected
                        (handler-case (readback-value expected depth)
                          (error () nil))))
         (cells (when target-core (core-term-meta-cells target-core)))
         (result nil))
    (when cells
      (dolist (constraint constraints (nreverse result))
        (when (eq (elab-constraint-kind constraint) :interface)
          (let* ((payload (elab-constraint-payload constraint))
                 (interface-id (getf payload :interface-id))
                 (arguments (getf payload :arguments))
                 (argument-depth (or (getf payload :depth) 0)))
            (when (some (lambda (cell)
                          (some (lambda (argument)
                                  (semantic-contains-meta-cell-p
                                   argument cell))
                                arguments))
                        cells)
              (let ((argument-cores
                      (mapcar (lambda (argument)
                                (handler-case
                                    (readback-value argument argument-depth)
                                  (error () nil)))
                              arguments)))
                (when (every #'identity argument-cores)
                  (push (list :interface
                              (interface-constraint-display-name
                               interface-id)
                              :arguments argument-cores)
                        result))))))))))

(defun elab-hole-resolved-expected-type (hole)
  (let* ((cell (elab-hole-meta-cell hole))
         (raw (or (elab-hole-expected-type hole)
                  (meta-cell-type-semantic cell)))
         (forced (when raw
                   (handler-case (force-semantic-value raw)
                     (error () raw)))))
    (cond
      ((null forced) nil)
      ((and (sem-meta-p forced)
            (eq (meta-cell-reason (sem-meta-cell forced)) :hole-type)
            (not (meta-cell-solved-p (sem-meta-cell forced))))
       nil)
      (t forced))))

(defun elab-hole-diagnostic (hole pending-constraints &optional hole-usage-table)
  (let* ((cell (elab-hole-meta-cell hole))
         (expected (elab-hole-resolved-expected-type hole))
         (context (elab-hole-context hole))
         (name (elab-hole-name hole))
         (required-mult
           (let ((site-mult (or (elab-hole-required-multiplicity hole) :default))
                 (type-mult (if expected
                                (handler-case
                                    (mc-required-result-multiplicity expected)
                                  (error () :default))
                                :default)))
             (mc-combine site-mult type-mult)))
         (usage-statuses
           (when hole-usage-table
             (gethash (meta-cell-id cell) hole-usage-table)))
         (infer-p (null expected))
         (constraints (hole-type-constraints hole pending-constraints expected)))
    (make-diagnostic
     :phase :elaborate
     :code :typed-hole
     :message (cond
                ((and infer-p (null name))
                 "cannot infer the type of a typed hole")
                (infer-p
                 (format nil "cannot infer the type of typed hole ?~A" name))
                ((null name)
                 "typed hole cannot be completed in a checked program")
                (t
                 (format nil
                         "typed hole ?~A cannot be completed in a checked program"
                         name)))
     :span (elab-hole-span hole)
     :expected expected
     :details (append (list :meta-id (meta-cell-id cell))
                      (when name (list :hole-name name))
                      (typed-hole-context-details
                       context expected
                       :required-multiplicity required-mult
                       :usage-statuses usage-statuses)
                      (when constraints
                        (list :constraints constraints)))
     :source *diagnostic-source*
     :path *diagnostic-path*)))

(defun report-elaboration-holes (state &optional definition global-env)
  (let ((holes (reverse (elaboration-state-holes state)))
        (constraints (elaboration-state-constraints state)))
    (when holes
      (let* ((hole-usage-table
               (when definition
                 (analyze-definition-hole-usage
                  (or global-env (elaboration-state-global-env state))
                  definition)))
             (diagnostics
               (mapcar (lambda (hole)
                         (elab-hole-diagnostic hole constraints hole-usage-table))
                       holes)))
        (setf (elaboration-state-holes state) nil)
        (if (= 1 (length diagnostics))
            (error 'castam-elaboration-error
                   :diagnostic (first diagnostics))
            (error 'castam-multiple-diagnostics-error
                   :diagnostic (first diagnostics)
                   :diagnostics diagnostics))))))

(defun finalize-core-definition (state definition &optional global-env)
  (handler-case (solve-pending-constraints state)
    (castam-elaboration-error (condition)
      (if (elaboration-state-holes state)
          (report-elaboration-holes state definition global-env)
          (error condition))))
  (report-elaboration-holes state definition global-env)
  (let ((zonked (zonk-core-definition state definition)))
    (check-core-definition
     (or global-env (elaboration-state-global-env state))
     zonked)
    zonked))
