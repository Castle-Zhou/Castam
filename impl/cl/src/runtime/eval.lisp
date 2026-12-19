(in-package #:castam)

(defstruct continuation-app-function
  arguments
  env
  span)

(defstruct continuation-app-argument
  function
  remaining
  evaluated
  env
  span)

(defstruct continuation-record
  remaining
  evaluated
  env
  span)

(defstruct continuation-projection
  slot
  key
  span)

(defstruct continuation-if
  then
  else
  env
  span)

(defstruct continuation-let
  body
  env
  span)

(defstruct continuation-constructor
  tag
  name
  unique-id
  remaining
  evaluated
  env
  span)

(defstruct continuation-case
  alternatives
  env
  span)

(defstruct continuation-wf-rec-step
  index
  env
  span)

(defstruct continuation-wf-rec-index
  step
  env
  span)

(defstruct runtime-context
  program
  definitions
  global-cells)

(defvar *runtime-context* nil)

(defun new-runtime-context (program)
  (make-runtime-context
   :program program
   :definitions (runtime-definition-table program)
   :global-cells (make-hash-table :test #'equal)))

(defun runtime-environment-lookup (env index term)
  (unless (and (integerp index)
               (>= index 0)
               (< index (length env)))
    (signal-runtime-error :invalid-erased-term
                          "runtime environment index is out of range"
                          :term term))
  (nth index env))

(defun runtime-definition-table (program)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (definition (erased-program-definitions program) table)
      (setf (gethash (erased-definition-id definition) table)
            definition))))

(defun runtime-force-cell (cell)
  (case (rt-cell-state cell)
    (:ready (rt-cell-value cell))
    (:evaluating
     (signal-runtime-error
      :recursive-value-cycle
      (format nil "recursive value ~S was forced before initialization"
              (rt-cell-name cell))
      :span (rt-cell-span cell)))
    (:uninitialized
     (setf (rt-cell-state cell) :evaluating)
     (let ((value (eval-erased-term (rt-cell-body cell)
                                    (rt-cell-program cell)
                                    (rt-cell-env cell))))
       (setf (rt-cell-value cell) value
             (rt-cell-state cell) :ready)
       value))
    (otherwise
     (signal-runtime-error :internal-invariant
                           "runtime cell has an invalid state"))))

(defun runtime-apply-step (function arguments term)
  (let ((function (if (rt-cell-p function)
                      (runtime-force-cell function)
                      function)))
    (cond
      ((rt-closure-p function)
       (let ((params (rt-closure-params function)))
         (unless (= (length params) (length arguments))
           (signal-runtime-error
            :arity-mismatch
            (format nil "closure expects ~D argument~:P, got ~D"
                    (length params) (length arguments))
            :term term))
         (values (rt-closure-body function)
                 (append (reverse arguments)
                         (rt-closure-env function))
                 nil nil)))
      ((rt-primitive-p function)
       (let* ((arity (rt-primitive-arity function))
              (supplied (append (rt-primitive-arguments function)
                                arguments)))
         (if (< (length supplied) arity)
             (values nil nil t
                     (make-rt-primitive
                      :name (rt-primitive-name function)
                      :arity arity
                      :arguments supplied))
             (values nil nil t
                     (apply-oracle-primitive function supplied term)))))
      ((rt-foreign-p function)
       (values nil nil t (apply-foreign-oracle function arguments term)))
      ((rt-wf-rec-p function)
       (unless (= 1 (length arguments))
         (signal-runtime-error :arity-mismatch
                               "recursive function expects one argument"
                               :term term))
       (let ((step (rt-wf-rec-step function)))
         (runtime-apply-step
          step
          (list (first arguments)
                (make-rt-wf-rec :step step
                                :span (rt-wf-rec-span function)))
          term)))
      (t
       (signal-runtime-error :not-a-function
                             "attempted to call a non-function value"
                             :term term
                             :value function)))))

(defun runtime-case-alternative-matches-p (alternative constructor)
  (equal (erased-case-alternative-tag alternative)
         (rt-constructor-tag constructor)))

(defun eval-erased-term (term program &optional env)
  (let ((*runtime-context*
          (or *runtime-context* (new-runtime-context program))))
    (let ((globals (runtime-context-definitions *runtime-context*))
          (cells (runtime-context-global-cells *runtime-context*))
          (control term)
          (env env)
          (continuation nil)
          (value nil)
          (returning nil))
      (flet ((enter (next-term next-env)
               (setf control next-term
                     env next-env
                     returning nil))
             (produce (next-value)
               (setf value next-value
                     returning t)))
        (loop
          (if (not returning)
              (typecase control
                (erased-var
                 (let ((raw (runtime-environment-lookup
                             env (erased-var-index control) control)))
                   (produce (if (rt-cell-p raw)
                                (runtime-force-cell raw)
                                raw))))
                (erased-global
                 (let ((id (erased-global-id control)))
                   (let ((definition (gethash id globals)))
                     (cond
                       (definition
                        (let ((cell (or (gethash id cells)
                                        (let ((new-cell
                                                (make-rt-cell
                                                 :name id
                                                 :state :uninitialized
                                                 :body (erased-definition-body
                                                        definition)
                                                 :program program
                                                 :span (erased-global-span
                                                        control))))
                                          (setf (gethash id cells) new-cell)
                                          new-cell))))
                          (produce (runtime-force-cell cell))))
                       (t
                        (let ((oracle
                                (assoc id
                                       (erased-program-oracles
                                        (runtime-context-program
                                         *runtime-context*))
                                       :test #'string=)))
                          (if oracle
                              (produce (make-rt-foreign
                                        :id id :binding (cdr oracle)))
                              (let ((primitive (lookup-oracle-primitive id)))
                                (if primitive
                                    (produce primitive)
                                    (signal-runtime-error
                                     :unknown-global
                                     (format nil "unknown runtime global ~S" id)
                                     :span (erased-global-span control)
                                     :term control))))))))))
                (erased-literal
                 (produce (oracle-literal-value control)))
                (erased-runtime-value
                 (produce (erased-runtime-value-value control)))
                (erased-lam
                 (produce
                  (make-rt-closure
                   :params (erased-lam-params control)
                   :body (erased-lam-body control)
                   :env env)))
                (erased-constructor
                 (let ((arguments (erased-constructor-arguments control)))
                   (if (null arguments)
                       (produce (make-rt-constructor
                                 :tag (erased-constructor-tag control)
                                 :name (erased-constructor-name control)
                                 :unique-id (erased-constructor-unique-id control)
                                 :slots nil))
                       (progn
                         (push (make-continuation-constructor
                                :tag (erased-constructor-tag control)
                                :name (erased-constructor-name control)
                                :unique-id (erased-constructor-unique-id control)
                                :remaining (rest arguments)
                                :evaluated nil
                                :env env
                                :span (erased-constructor-span control))
                               continuation)
                         (enter (first arguments) env)))))
                (erased-case
                 (push (make-continuation-case
                        :alternatives (erased-case-alternatives control)
                        :env env
                        :span (erased-case-span control))
                       continuation)
                 (enter (erased-case-scrutinee control) env))
                (erased-wf-rec
                 (push (make-continuation-wf-rec-step
                        :index (erased-wf-rec-index control)
                        :env env
                        :span (erased-wf-rec-span control))
                       continuation)
                 (enter (erased-wf-rec-step control) env))
                (erased-rec-group
                 (let* ((entries (erased-rec-group-entries control))
                        (group-cells
                          (mapcar
                           (lambda (entry)
                             (make-rt-cell
                              :name (erased-rec-entry-name entry)
                              :state :uninitialized
                              :body (erased-rec-entry-body entry)
                              :program program
                              :span (erased-rec-entry-span entry)))
                           entries))
                        (group-env (append (reverse group-cells) env)))
                   (dolist (cell group-cells)
                     (setf (rt-cell-env cell) group-env))
                   (let ((slots (mapcar #'runtime-force-cell group-cells)))
                     (produce (make-rt-record :slots slots)))))
                (erased-record-value
                 (let ((entries (erased-record-value-entries control)))
                   (if (null entries)
                       (produce (make-rt-record :slots nil))
                       (progn
                         (push (make-continuation-record
                                :remaining (rest entries)
                                :evaluated nil
                                :env env
                                :span (erased-record-value-span control))
                               continuation)
                         (enter (first entries) env)))))
                (erased-if
                 (push (make-continuation-if
                        :then (erased-if-then control)
                        :else (erased-if-else control)
                        :env env
                        :span (erased-if-span control))
                       continuation)
                 (enter (erased-if-condition control) env))
                (erased-projection
                 (push (make-continuation-projection
                        :slot (erased-projection-slot control)
                        :key (erased-projection-key control)
                        :span (erased-projection-span control))
                       continuation)
                 (enter (erased-projection-object control) env))
                (erased-let
                 (push (make-continuation-let
                        :body (erased-let-body control)
                        :env env
                        :span (erased-let-span control))
                       continuation)
                 (enter (erased-let-value control) env))
                (erased-app
                 (push (make-continuation-app-function
                        :arguments (erased-app-arguments control)
                        :env env
                        :span (erased-app-span control))
                       continuation)
                 (enter (erased-app-function control) env))
                (t
                 (signal-runtime-error :invalid-erased-term
                                       "unknown erased term"
                                       :term control)))
              (if (null continuation)
                  (return value)
                  (let ((frame (pop continuation)))
                    (typecase frame
                      (continuation-app-function
                       (let ((arguments
                               (continuation-app-function-arguments frame))
                             (frame-env
                               (continuation-app-function-env frame)))
                         (if (null arguments)
                             (multiple-value-bind
                                   (next-term next-env produced-p produced)
                                 (runtime-apply-step
                                  value nil
                                  (continuation-app-function-span frame))
                               (if produced-p
                                   (produce produced)
                                   (enter next-term next-env)))
                             (progn
                               (push (make-continuation-app-argument
                                      :function value
                                      :remaining (rest arguments)
                                      :evaluated nil
                                      :env frame-env
                                      :span (continuation-app-function-span
                                             frame))
                                     continuation)
                               (enter (first arguments) frame-env)))))
                      (continuation-app-argument
                       (let* ((frame-env
                               (continuation-app-argument-env frame))
                              (evaluated
                                (append (continuation-app-argument-evaluated
                                         frame)
                                        (list value))))
                         (if (continuation-app-argument-remaining frame)
                             (let ((remaining
                                     (continuation-app-argument-remaining
                                      frame)))
                               (push (make-continuation-app-argument
                                      :function
                                      (continuation-app-argument-function frame)
                                      :remaining (rest remaining)
                                      :evaluated evaluated
                                      :env frame-env
                                      :span (continuation-app-argument-span
                                             frame))
                                     continuation)
                               (enter (first remaining) frame-env))
                             (multiple-value-bind
                                   (next-term next-env produced-p produced)
                                 (runtime-apply-step
                                  (continuation-app-argument-function frame)
                                  evaluated
                                  (continuation-app-argument-span frame))
                               (if produced-p
                                   (produce produced)
                                   (enter next-term next-env))))))
                      (continuation-record
                       (let ((frame-env (continuation-record-env frame))
                             (evaluated
                               (append (continuation-record-evaluated frame)
                                       (list value))))
                         (if (continuation-record-remaining frame)
                             (let ((remaining
                                     (continuation-record-remaining frame)))
                               (push (make-continuation-record
                                      :remaining (rest remaining)
                                      :evaluated evaluated
                                      :env frame-env
                                      :span (continuation-record-span frame))
                                     continuation)
                               (enter (first remaining) frame-env))
                             (progn
                               (setf env frame-env)
                               (produce (make-rt-record
                                         :slots evaluated))))))
                      (continuation-constructor
                       (let ((frame-env
                               (continuation-constructor-env frame))
                             (evaluated
                               (append
                                (continuation-constructor-evaluated frame)
                                (list value))))
                         (if (continuation-constructor-remaining frame)
                             (let ((remaining
                                     (continuation-constructor-remaining
                                      frame)))
                               (push (make-continuation-constructor
                                      :tag (continuation-constructor-tag frame)
                                      :name (continuation-constructor-name
                                             frame)
                                      :unique-id
                                      (continuation-constructor-unique-id
                                       frame)
                                      :remaining (rest remaining)
                                      :evaluated evaluated
                                      :env frame-env
                                      :span (continuation-constructor-span
                                             frame))
                                     continuation)
                               (enter (first remaining) frame-env))
                             (progn
                               (setf env frame-env)
                               (produce
                                (make-rt-constructor
                                 :tag (continuation-constructor-tag frame)
                                 :name (continuation-constructor-name frame)
                                 :unique-id
                                 (continuation-constructor-unique-id frame)
                                 :slots evaluated))))))
                      (continuation-case
                       (unless (rt-constructor-p value)
                         (signal-runtime-error
                          :pattern-match-failure
                          "case scrutinee is not a constructor value"
                          :span (continuation-case-span frame)
                          :value value))
                       (let ((alternative
                               (find-if
                                (lambda (candidate)
                                  (runtime-case-alternative-matches-p
                                   candidate value))
                                (continuation-case-alternatives frame))))
                         (unless alternative
                           (signal-runtime-error
                            :pattern-match-failure
                            "case scrutinee did not match any alternative"
                            :span (continuation-case-span frame)
                            :value value))
                         (let ((slots (rt-constructor-slots value))
                               (binders
                                 (erased-case-alternative-binders alternative))
                               (frame-env (continuation-case-env frame)))
                           (unless (= (length slots) (length binders))
                             (signal-runtime-error
                              :pattern-match-failure
                              "constructor payload does not match case binders"
                              :span (continuation-case-span frame)
                              :value value))
                           (enter
                            (erased-case-alternative-body alternative)
                            (append (reverse slots) frame-env)))))
                      (continuation-projection
                       (unless (rt-record-p value)
                         (signal-runtime-error
                          :not-a-record
                          "projection requires a record value"
                          :span (continuation-projection-span frame)
                          :value value))
                       (let* ((slots (rt-record-slots value))
                              (slot (continuation-projection-slot frame)))
                         (unless (and (integerp slot)
                                      (>= slot 0)
                                      (< slot (length slots)))
                           (signal-runtime-error
                            :missing-field
                            (format nil "record has no slot ~S (field ~S)"
                                    slot
                                    (continuation-projection-key frame))
                            :span (continuation-projection-span frame)
                            :value value))
                         (produce (nth slot slots))))
                      (continuation-if
                       (let ((condition
                               (oracle-condition-boolean
                                value
                                :span (continuation-if-span frame))))
                         (enter (if condition
                                    (continuation-if-then frame)
                                    (continuation-if-else frame))
                                (continuation-if-env frame))))
                      (continuation-let
                       (enter (continuation-let-body frame)
                              (cons value (continuation-let-env frame))))
                      (continuation-wf-rec-step
                       (push (make-continuation-wf-rec-index
                              :step value
                              :env (continuation-wf-rec-step-env frame)
                              :span (continuation-wf-rec-step-span frame))
                             continuation)
                       (enter (continuation-wf-rec-step-index frame)
                              (continuation-wf-rec-step-env frame)))
                      (continuation-wf-rec-index
                       (multiple-value-bind
                             (next-term next-env produced-p produced)
                           (runtime-apply-step
                            (continuation-wf-rec-index-step frame)
                            (list value
                                  (make-rt-wf-rec
                                   :step (continuation-wf-rec-index-step frame)
                                   :span (continuation-wf-rec-index-span frame)))
                            (continuation-wf-rec-index-span frame))
                         (if produced-p
                             (produce produced)
                             (enter next-term next-env))))
                      (t
                       (signal-runtime-error
                        :internal-invariant
                        "unknown continuation frame")))))))))))
