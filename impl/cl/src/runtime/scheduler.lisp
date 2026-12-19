(in-package #:castam)

(defvar *program-arguments* nil)
(defvar *os-world-counter* 0)
(defvar *actor-counter* 0)
(defvar *mailbox-capacity* 1)
(defvar *runtime-context* nil)
(defvar *scheduler* nil)
(defvar *current-task* nil)

(define-condition runtime-error (error)
  ((code :initarg :code :reader runtime-error-code)
   (message :initarg :message :reader runtime-error-message)
   (span :initarg :span :initform nil :reader runtime-error-span)
   (term :initarg :term :initform nil :reader runtime-error-term)
   (value :initarg :value :initform nil :reader runtime-error-value))
  (:report (lambda (condition stream)
             (format stream "Runtime error (~A): ~A"
                     (runtime-error-code condition)
                     (runtime-error-message condition)))))

(defun signal-runtime-error (code message &key span term value)
  (error 'runtime-error
         :code code
         :message message
         :span span
         :term term
         :value value))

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
  span
  (release-p nil))

(defstruct continuation-release
  value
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

(defstruct runtime-queue
  (head nil)
  (tail nil))

(defun runtime-queue-empty-p (queue)
  (null (runtime-queue-head queue)))

(defun runtime-queue-push (queue item)
  (let ((cell (list item)))
    (if (runtime-queue-tail queue)
        (setf (cdr (runtime-queue-tail queue)) cell
              (runtime-queue-tail queue) cell)
        (setf (runtime-queue-head queue) cell
              (runtime-queue-tail queue) cell)))
  item)

(defun runtime-queue-pop (queue)
  (let ((cell (runtime-queue-head queue)))
    (when cell
      (setf (runtime-queue-head queue) (cdr cell))
      (when (null (runtime-queue-head queue))
        (setf (runtime-queue-tail queue) nil)))
    (and cell (car cell))))

(defstruct runtime-task
  id
  control
  env
  (continuation nil)
  value
  (returning nil)
  (status :ready)
  (kind :main)
  actor
  result)

(defstruct runtime-scheduler
  context
  (ready (make-runtime-queue))
  (task-counter 0))

(defun runtime-create-task (scheduler term env &key (kind :main) actor)
  (make-runtime-task
   :id (incf (runtime-scheduler-task-counter scheduler))
   :control term
   :env env
   :kind kind
   :actor actor))

(defun runtime-enqueue-ready (scheduler task)
  (setf (runtime-task-status task) :ready)
  (runtime-queue-push (runtime-scheduler-ready scheduler) task)
  task)

(define-condition runtime-task-suspend (condition)
  ())

(defun suspend-current-task ()
  (let ((task *current-task*))
    (unless task
      (signal-runtime-error :internal-invariant
                            "blocking operation requires an active runtime task"))
    (setf (runtime-task-status task) :blocked
          (runtime-task-returning task) t
          (runtime-task-value task) nil)
    (throw 'runtime-task-suspend nil)))

(defun runtime-wake-task (scheduler task value)
  (unless (eq (runtime-task-status task) :blocked)
    (signal-runtime-error :internal-invariant
                          "attempted to wake a task that is not blocked"))
  (setf (runtime-task-value task) value
        (runtime-task-returning task) t)
  (runtime-enqueue-ready scheduler task))

(defun runtime-task-enter (task term env)
  (setf (runtime-task-control task) term
        (runtime-task-env task) env
        (runtime-task-returning task) nil))

(defun runtime-task-produce (task value)
  (setf (runtime-task-value task) value
        (runtime-task-returning task) t))

(defun release-runtime-value (value)
  (cond
    ((rt-sender-p value)
     (when (fboundp 'runtime-close-channel-sender)
       (runtime-close-channel-sender value))
     nil)
    ((rt-receiver-p value)
     (when (fboundp 'runtime-close-channel-receiver)
       (runtime-close-channel-receiver value))
     nil)
    ((rt-record-p value)
     (dolist (slot (rt-record-slots value))
       (release-runtime-value slot)))
    ((rt-constructor-p value)
     (dolist (slot (rt-constructor-slots value))
       (release-runtime-value slot)))
    ((rt-array-p value)
     (loop for element across (rt-array-elements value)
           do (release-runtime-value element)))
    (t nil)))

(defun complete-runtime-task (task value)
  (setf (runtime-task-status task) :done
        (runtime-task-result task) value)
  (when (eq (runtime-task-kind task) :actor-handler)
    (let ((actor (runtime-task-actor task)))
      (multiple-value-bind (new-state new-io)
          (oracle-unpack-handler-result value (runtime-task-control task))
        (setf (rt-actor-state-state actor) new-state
              (rt-actor-state-io actor) new-io
              (rt-actor-state-busy actor) nil))
      (runtime-actor-drain *scheduler* actor)))
  value)

(defun execute-runtime-task (task)
  (let ((*current-task* task))
    (setf (runtime-task-status task) :running)
    (catch 'runtime-task-suspend
      (loop
        (if (not (runtime-task-returning task))
            (let ((control (runtime-task-control task))
                  (env (runtime-task-env task)))
              (typecase control
                (erased-var
                 (let ((raw (runtime-environment-lookup
                             env (erased-var-index control) control)))
                   (runtime-task-produce
                    task
                    (if (rt-cell-p raw)
                        (runtime-force-cell raw)
                        raw))))
                (erased-global
                 (let ((id (erased-global-id control)))
                   (let ((definition
                           (gethash id
                                    (runtime-context-definitions
                                     *runtime-context*))))
                     (cond
                       (definition
                        (let ((cell (or (gethash id (runtime-context-global-cells
                                                     *runtime-context*))
                                        (let ((new-cell
                                                (make-rt-cell
                                                 :name id
                                                 :state :uninitialized
                                                 :body (erased-definition-body
                                                        definition)
                                                 :program (runtime-context-program
                                                           *runtime-context*)
                                                 :span (erased-global-span
                                                        control))))
                                          (setf (gethash id
                                                         (runtime-context-global-cells
                                                          *runtime-context*))
                                                new-cell)
                                          new-cell))))
                          (runtime-task-produce
                           task (runtime-force-cell cell))))
                       (t
                        (let ((oracle
                                (assoc id
                                       (erased-program-oracles
                                        (runtime-context-program
                                         *runtime-context*))
                                       :test #'string=)))
                          (if oracle
                              (runtime-task-produce
                               task
                               (make-rt-foreign
                                :id id :binding (cdr oracle)))
                              (let ((primitive (lookup-oracle-primitive id)))
                                (if primitive
                                    (runtime-task-produce task primitive)
                                    (signal-runtime-error
                                     :unknown-global
                                     (format nil "unknown runtime global ~S" id)
                                     :span (erased-global-span control)
                                     :term control))))))))))
                (erased-literal
                 (runtime-task-produce task (oracle-literal-value control)))
                (erased-runtime-value
                 (runtime-task-produce
                  task (erased-runtime-value-value control)))
                (erased-lam
                 (runtime-task-produce
                  task
                  (make-rt-closure
                   :params (erased-lam-params control)
                   :body (erased-lam-body control)
                   :env env)))
                (erased-constructor
                 (let ((arguments (erased-constructor-arguments control)))
                   (if (null arguments)
                       (runtime-task-produce
                        task
                        (make-rt-constructor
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
                               (runtime-task-continuation task))
                         (runtime-task-enter task (first arguments) env)))))
                (erased-case
                 (push (make-continuation-case
                        :alternatives (erased-case-alternatives control)
                        :env env
                        :span (erased-case-span control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-case-scrutinee control) env))
                (erased-wf-rec
                 (push (make-continuation-wf-rec-step
                        :index (erased-wf-rec-index control)
                        :env env
                        :span (erased-wf-rec-span control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-wf-rec-step control) env))
                (erased-rec-group
                 (let* ((entries (erased-rec-group-entries control))
                        (group-cells
                          (mapcar
                           (lambda (entry)
                             (make-rt-cell
                              :name (erased-rec-entry-name entry)
                              :state :uninitialized
                              :body (erased-rec-entry-body entry)
                              :program (runtime-context-program *runtime-context*)
                              :span (erased-rec-entry-span entry)))
                           entries))
                        (group-env (append (reverse group-cells) env)))
                   (dolist (cell group-cells)
                     (setf (rt-cell-env cell) group-env))
                   (let ((slots (mapcar #'runtime-force-cell group-cells)))
                     (runtime-task-produce
                      task (make-rt-record :slots slots)))))
                (erased-record-value
                 (let ((entries (erased-record-value-entries control)))
                   (if (null entries)
                       (runtime-task-produce task (make-rt-record :slots nil))
                       (progn
                         (push (make-continuation-record
                                :remaining (rest entries)
                                :evaluated nil
                                :env env
                                :span (erased-record-value-span control))
                               (runtime-task-continuation task))
                         (runtime-task-enter task (first entries) env)))))
                (erased-if
                 (push (make-continuation-if
                        :then (erased-if-then control)
                        :else (erased-if-else control)
                        :env env
                        :span (erased-if-span control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-if-condition control) env))
                (erased-projection
                 (push (make-continuation-projection
                        :slot (erased-projection-slot control)
                        :key (erased-projection-key control)
                        :span (erased-projection-span control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-projection-object control) env))
                (erased-let
                 (push (make-continuation-let
                        :body (erased-let-body control)
                        :env env
                        :span (erased-let-span control)
                        :release-p (erased-let-release-p control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-let-value control) env))
                (erased-release
                 (let ((released
                         (runtime-environment-lookup
                          env (erased-release-index control) control)))
                   (push (make-continuation-release
                          :value released
                          :span (erased-release-span control))
                         (runtime-task-continuation task))
                   (runtime-task-enter task (erased-release-body control) env)))
                (erased-app
                 (push (make-continuation-app-function
                        :arguments (erased-app-arguments control)
                        :env env
                        :span (erased-app-span control))
                       (runtime-task-continuation task))
                 (runtime-task-enter task (erased-app-function control) env))
                (t
                 (signal-runtime-error :invalid-erased-term
                                       "unknown erased term"
                                       :term control))))
            (let ((continuation (runtime-task-continuation task)))
              (if (null continuation)
                  (return (complete-runtime-task
                           task (runtime-task-value task)))
                  (let ((frame (pop (runtime-task-continuation task))))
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
                                  (runtime-task-value task) nil
                                  (continuation-app-function-span frame))
                               (if produced-p
                                   (runtime-task-produce task produced)
                                   (runtime-task-enter task next-term next-env)))
                             (progn
                               (push (make-continuation-app-argument
                                      :function (runtime-task-value task)
                                      :remaining (rest arguments)
                                      :evaluated nil
                                      :env frame-env
                                      :span (continuation-app-function-span
                                             frame))
                                     (runtime-task-continuation task))
                               (runtime-task-enter
                                task (first arguments) frame-env)))))
                      (continuation-app-argument
                       (let* ((frame-env
                               (continuation-app-argument-env frame))
                              (evaluated
                                (append (continuation-app-argument-evaluated
                                         frame)
                                        (list (runtime-task-value task)))))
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
                                     (runtime-task-continuation task))
                               (runtime-task-enter
                                task (first remaining) frame-env))
                             (multiple-value-bind
                                   (next-term next-env produced-p produced)
                                 (runtime-apply-step
                                  (continuation-app-argument-function frame)
                                  evaluated
                                  (continuation-app-argument-span frame))
                               (if produced-p
                                   (runtime-task-produce task produced)
                                   (runtime-task-enter task next-term next-env))))))
                      (continuation-record
                       (let ((frame-env (continuation-record-env frame))
                             (evaluated
                               (append (continuation-record-evaluated frame)
                                       (list (runtime-task-value task)))))
                         (if (continuation-record-remaining frame)
                             (let ((remaining
                                     (continuation-record-remaining frame)))
                               (push (make-continuation-record
                                      :remaining (rest remaining)
                                      :evaluated evaluated
                                      :env frame-env
                                      :span (continuation-record-span frame))
                                     (runtime-task-continuation task))
                               (runtime-task-enter task (first remaining) frame-env))
                             (progn
                               (setf (runtime-task-env task) frame-env)
                               (runtime-task-produce
                                task (make-rt-record
                                      :slots evaluated))))))
                      (continuation-constructor
                       (let ((frame-env
                               (continuation-constructor-env frame))
                             (evaluated
                               (append
                                (continuation-constructor-evaluated frame)
                                (list (runtime-task-value task)))))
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
                                     (runtime-task-continuation task))
                               (runtime-task-enter task (first remaining) frame-env))
                             (progn
                               (setf (runtime-task-env task) frame-env)
                               (runtime-task-produce
                                task
                                (make-rt-constructor
                                 :tag (continuation-constructor-tag frame)
                                 :name (continuation-constructor-name frame)
                                 :unique-id
                                 (continuation-constructor-unique-id frame)
                                 :slots evaluated))))))
                      (continuation-case
                       (let ((scrutinee (runtime-task-value task)))
                         (unless (rt-constructor-p scrutinee)
                           (signal-runtime-error
                            :pattern-match-failure
                            "case scrutinee is not a constructor value"
                            :span (continuation-case-span frame)
                            :value scrutinee))
                         (let ((alternative
                                 (find-if
                                  (lambda (candidate)
                                    (runtime-case-alternative-matches-p
                                     candidate scrutinee))
                                  (continuation-case-alternatives frame))))
                           (unless alternative
                             (signal-runtime-error
                              :pattern-match-failure
                              "case scrutinee did not match any alternative"
                              :span (continuation-case-span frame)
                              :value scrutinee))
                           (let ((slots (rt-constructor-slots scrutinee))
                                 (binders
                                   (erased-case-alternative-binders alternative))
                                 (frame-env (continuation-case-env frame)))
                             (unless (= (length slots) (length binders))
                               (signal-runtime-error
                                :pattern-match-failure
                                "constructor payload does not match case binders"
                                :span (continuation-case-span frame)
                                :value scrutinee))
                             (runtime-task-enter
                              task
                              (erased-case-alternative-body alternative)
                              (append (reverse slots) frame-env))))))
                      (continuation-projection
                       (let ((value (runtime-task-value task)))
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
                           (runtime-task-produce task (nth slot slots)))))
                      (continuation-if
                       (let ((condition
                               (oracle-condition-boolean
                                (runtime-task-value task)
                                :span (continuation-if-span frame))))
                         (runtime-task-enter
                          task
                          (if condition
                              (continuation-if-then frame)
                              (continuation-if-else frame))
                          (continuation-if-env frame))))
                      (continuation-let
                       (let* ((frame-env (continuation-let-env frame))
                              (bound (runtime-task-value task))
                              (new-env (cons bound frame-env)))
                         (when (continuation-let-release-p frame)
                           (push (make-continuation-release
                                  :value bound
                                  :span (continuation-let-span frame))
                                 (runtime-task-continuation task)))
                         (runtime-task-enter
                          task (continuation-let-body frame) new-env)))
                      (continuation-release
                       (release-runtime-value (continuation-release-value frame))
                       (runtime-task-produce task (runtime-task-value task)))
                      (continuation-wf-rec-step
                       (push (make-continuation-wf-rec-index
                              :step (runtime-task-value task)
                              :env (continuation-wf-rec-step-env frame)
                              :span (continuation-wf-rec-step-span frame))
                             (runtime-task-continuation task))
                       (runtime-task-enter
                        task
                        (continuation-wf-rec-step-index frame)
                        (continuation-wf-rec-step-env frame)))
                      (continuation-wf-rec-index
                       (multiple-value-bind
                             (next-term next-env produced-p produced)
                           (runtime-apply-step
                            (continuation-wf-rec-index-step frame)
                            (list (runtime-task-value task)
                                  (make-rt-wf-rec
                                   :step (continuation-wf-rec-index-step frame)
                                   :span (continuation-wf-rec-index-span frame)))
                            (continuation-wf-rec-index-span frame))
                         (if produced-p
                             (runtime-task-produce task produced)
                             (runtime-task-enter task next-term next-env))))
                      (t
                       (signal-runtime-error
                        :internal-invariant
                        "unknown continuation frame")))))))))))

(defun run-scheduler-until (scheduler target)
  (loop
    (when (eq (runtime-task-status target) :done)
      (return (runtime-task-result target)))
    (let ((next (runtime-queue-pop (runtime-scheduler-ready scheduler))))
      (unless next
        (signal-runtime-error
         :scheduler-deadlock
         "all runtime tasks are blocked; no runnable task remains"
         :value target))
      (execute-runtime-task next))))

(defun eval-erased-term-in-scheduler (term program env)
  (let ((*runtime-context* (or *runtime-context* (new-runtime-context program))))
    (if *scheduler*
        (let* ((scheduler *scheduler*)
               (parent *current-task*)
               (task (runtime-create-task scheduler term env :kind :nested)))
          (runtime-enqueue-ready scheduler task)
          (unwind-protect
               (run-scheduler-until scheduler task)
            (setf *current-task* parent)))
        (let* ((scheduler (make-runtime-scheduler :context *runtime-context*))
               (*scheduler* scheduler)
               (task (runtime-create-task scheduler term env :kind :main)))
          (runtime-enqueue-ready scheduler task)
          (run-scheduler-until scheduler task)))))
