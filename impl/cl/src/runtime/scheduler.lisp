(in-package #:castam)

(defvar *mailbox-capacity* 1)

(defstruct runtime-session
  (program-arguments nil)
  (actor-counter 0)
  (os-world-counter 0)
  (ffi-handle-counter 0)
  (random-state (make-random-state t)))

(defparameter *runtime-tail-call-ring-capacity* 4)

(defstruct runtime-stack-frame
  name
  module
  path
  span
  (tail-p nil)
  (elided-tail-count nil))

(defstruct runtime-tail-ring
  (entries (make-array *runtime-tail-call-ring-capacity* :initial-element nil))
  (cursor 0)
  (count 0)
  (total 0))

(defun runtime-tail-ring-push (ring frame)
  (let* ((entries (runtime-tail-ring-entries ring))
         (cap (length entries))
         (pos (runtime-tail-ring-cursor ring)))
    (setf (aref entries pos) frame
          (runtime-tail-ring-cursor ring) (mod (1+ pos) cap)
          (runtime-tail-ring-count ring)
          (min cap (1+ (runtime-tail-ring-count ring))))
    (incf (runtime-tail-ring-total ring))
    ring))

(defun runtime-tail-ring-newest-first (ring)
  (when (and ring (plusp (runtime-tail-ring-count ring)))
    (let* ((entries (runtime-tail-ring-entries ring))
           (cap (length entries))
           (count (runtime-tail-ring-count ring))
           (cursor (runtime-tail-ring-cursor ring))
           (result nil))
      (loop for offset from 1 to count
            do (let ((idx (mod (- cursor offset) cap)))
                 (push (aref entries idx) result)))
      (nreverse result))))

(define-condition runtime-error (error)
  ((code :initarg :code :reader runtime-error-code)
   (message :initarg :message :reader runtime-error-message)
   (span :initarg :span :initform nil :accessor runtime-error-span)
   (term :initarg :term :initform nil :reader runtime-error-term)
   (value :initarg :value :initform nil :reader runtime-error-value)
   (stack-trace :initarg :stack-trace :initform nil :accessor runtime-error-stack-trace)
   (actor-info :initarg :actor-info :initform nil :accessor runtime-error-actor-info)
   (error-path :initarg :error-path :initform nil :accessor runtime-error-path)
   (error-source :initarg :error-source :initform nil :accessor runtime-error-source))
  (:report (lambda (condition stream)
             (format stream "Runtime error (~A): ~A"
                     (runtime-error-code condition)
                     (runtime-error-message condition)))))

(defun signal-runtime-error (code message &key span term value stack-trace actor-info)
  (error 'runtime-error
         :code code
         :message message
         :span (or span (and (span-p term) term))
         :term (if (span-p term) nil term)
         :value value
         :stack-trace stack-trace
         :actor-info actor-info))

(defstruct continuation-call-return
  caller-name
  caller-module
  call-span
  (tail-ring nil))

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
  indices
  env
  span)

(defstruct continuation-wf-rec-indices
  step
  remaining
  evaluated
  env
  span)

(defstruct runtime-context
  program
  definitions
  global-cells
  session)

(defstruct runtime-exec
  context
  scheduler
  current-task)

(defun runtime-exec-session (exec)
  (and exec (runtime-context-session (runtime-exec-context exec))))

(defun new-runtime-context (program &key session)
  (make-runtime-context
   :program program
   :definitions (runtime-definition-table program)
   :global-cells (make-hash-table :test #'equal)
   :session (or session (make-runtime-session))))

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

(defun runtime-force-cell (cell &optional exec)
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
     (let ((value (eval-erased-term-in-scheduler
                   (rt-cell-body cell)
                   (rt-cell-program cell)
                   (rt-cell-env cell)
                   exec
                   (rt-cell-name cell)
                   (rt-cell-span cell))))
       (setf (rt-cell-value cell) value
             (rt-cell-state cell) :ready)
       value))
    (otherwise
     (signal-runtime-error :internal-invariant
                           "runtime cell has an invalid state"))))

(defun runtime-make-constructor (tag name unique-id slots)
  (cond
    ((and (equal unique-id "std:Nat:ctor:Z") (null slots))
     (make-rt-nat-value 0))
    ((and (equal unique-id "std:Nat:ctor:S") (= 1 (length slots)))
     (make-rt-nat-value (1+ (oracle-nat-value (first slots) nil))))
    ((and (equal unique-id "std:Fin:ctor:FZ") (null slots))
     (make-rt-fin-value 0))
    ((and (equal unique-id "std:Fin:ctor:FS") (= 1 (length slots)))
     (make-rt-fin-value (1+ (oracle-fin-index (first slots) nil))))
    (t
     (make-rt-constructor
      :tag tag
      :name name
      :unique-id unique-id
      :slots slots))))

(defun runtime-match-case-scrutinee (alternatives scrutinee span)
  (cond
    ((rt-nat-p scrutinee)
     (let* ((n (rt-nat-value scrutinee))
            (zero-p (zerop n))
            (expected-uid (if zero-p "std:Nat:ctor:Z" "std:Nat:ctor:S"))
            (expected-name (if zero-p "Z" "S"))
            (alternative
              (find-if
               (lambda (candidate)
                 (let ((uid (erased-case-alternative-constructor-unique-id candidate))
                       (tag (erased-case-alternative-tag candidate))
                       (cname (erased-case-alternative-constructor-name candidate)))
                   (or (equal uid expected-uid)
                       (equal tag expected-uid)
                       (and cname (string= cname expected-name)))))
               alternatives)))
       (unless alternative
         (signal-runtime-error
          :pattern-match-failure
          "case scrutinee did not match any alternative"
          :span span
          :value scrutinee))
       (values alternative (if zero-p nil (list (make-rt-nat-value (1- n)))))))
    ((rt-fin-p scrutinee)
     (let* ((n (rt-fin-value scrutinee))
            (zero-p (zerop n))
            (expected-uid (if zero-p "std:Fin:ctor:FZ" "std:Fin:ctor:FS"))
            (expected-name (if zero-p "FZ" "FS"))
            (alternative
              (find-if
               (lambda (candidate)
                 (let ((uid (erased-case-alternative-constructor-unique-id candidate))
                       (tag (erased-case-alternative-tag candidate))
                       (cname (erased-case-alternative-constructor-name candidate)))
                   (or (equal uid expected-uid)
                       (equal tag expected-uid)
                       (and cname (string= cname expected-name)))))
               alternatives)))
       (unless alternative
         (signal-runtime-error
          :pattern-match-failure
          "case scrutinee did not match any alternative"
          :span span
          :value scrutinee))
       (values alternative (if zero-p nil (list (make-rt-fin-value (1- n)))))))
    ((rt-constructor-p scrutinee)
     (let ((alternative
             (find-if
              (lambda (candidate)
                (runtime-case-alternative-matches-p candidate scrutinee))
              alternatives)))
       (unless alternative
         (signal-runtime-error
          :pattern-match-failure
          "case scrutinee did not match any alternative"
          :span span
          :value scrutinee))
       (values alternative (rt-constructor-slots scrutinee))))
    (t
     (signal-runtime-error
      :pattern-match-failure
      "case scrutinee is not a constructor value"
      :span span
      :value scrutinee))))

(defparameter *runtime-std-fast-fns*
  (let ((table (make-hash-table :test #'equal)))
    (flet ((reg (id arity handler)
             (setf (gethash id table)
                   (make-rt-fast-fn :name id :arity arity :handler handler))))
      (reg "std:plus" 2
           (lambda (args term)
             (make-rt-nat-value
              (+ (oracle-nat-value (first args) term)
                 (oracle-nat-value (second args) term)))))
      (reg "std:mulNat" 2
           (lambda (args term)
             (make-rt-nat-value
              (* (oracle-nat-value (first args) term)
                 (oracle-nat-value (second args) term)))))
      (reg "std:eqNat" 2
           (lambda (args term)
             (oracle-rt-boolean
              (= (oracle-nat-value (first args) term)
                 (oracle-nat-value (second args) term)))))
      (reg "std:lessNat" 2
           (lambda (args term)
             (oracle-rt-boolean
              (< (oracle-nat-value (first args) term)
                 (oracle-nat-value (second args) term)))))
      (reg "std:natSub" 2
           (lambda (args term)
             (let ((diff (- (oracle-nat-value (first args) term)
                            (oracle-nat-value (second args) term))))
               (make-rt-nat-value (if (plusp diff) diff 0)))))
      (reg "std:natToInt" 1
           (lambda (args term)
             (make-rt-integer :value (oracle-nat-value (first args) term))))
      (reg "std:finToInt" 2
           (lambda (args term)
             (let ((bound (oracle-nat-value (first args) term)))
               (if (zerop bound)
                   (make-rt-integer :value 0)
                   (make-rt-integer :value (oracle-fin-index (second args) term))))))
      (reg "std:integerToFin" 2
           (lambda (args term)
             (let ((index (oracle-int-argument args 0 term))
                   (bound (oracle-nat-value (second args) term)))
               (if (and (>= index 0) (< index bound))
                   (oracle-rt-maybe-some (make-rt-fin-value index))
                   (oracle-rt-maybe-none)))))
      (reg "std:half" 1
           (lambda (args term)
             (make-rt-nat-value (ash (oracle-nat-value (first args) term) -1))))
      (reg "std:isOdd" 1
           (lambda (args term)
             (oracle-rt-boolean (oddp (oracle-nat-value (first args) term)))))
      (reg "std:pred" 1
           (lambda (args term)
             (let ((n (oracle-nat-value (first args) term)))
               (if (zerop n)
                   (oracle-rt-maybe-none)
                   (oracle-rt-maybe-some (make-rt-nat-value (1- n))))))))
    table))

(defun lookup-runtime-std-fast-fn (id)
  (gethash id *runtime-std-fast-fns*))

(defun runtime-apply-step (function arguments term &optional exec)
  (let ((function (if (rt-cell-p function)
                      (runtime-force-cell function exec)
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
      ((rt-fast-fn-p function)
       (let ((arity (rt-fast-fn-arity function)))
         (unless (= arity (length arguments))
           (signal-runtime-error
            :arity-mismatch
            (format nil "function ~A expects ~D argument~:P, got ~D"
                    (rt-fast-fn-name function) arity (length arguments))
            :term term))
         (values nil nil t
                 (funcall (rt-fast-fn-handler function) arguments term))))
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
                     (apply-oracle-primitive function supplied term exec)))))
      ((rt-foreign-p function)
       (values nil nil t (apply-foreign-oracle function arguments term exec)))
      ((rt-wf-rec-p function)
       (let ((arity (rt-wf-rec-arity function)))
         (unless (= arity (length arguments))
           (signal-runtime-error
            :arity-mismatch
            (format nil "recursive function expects ~D argument~:P, got ~D"
                    arity (length arguments))
            :term term))
         (let ((step (rt-wf-rec-step function)))
           (runtime-apply-step
            step
            (append arguments
                    (list (make-rt-wf-rec :step step
                                          :arity arity
                                          :span (rt-wf-rec-span function)
                                          :name (rt-wf-rec-name function)
                                          :module (rt-wf-rec-module function))))
            term exec))))
      (t
       (signal-runtime-error :not-a-function
                             "attempted to call a non-function value"
                             :term term
                             :value function)))))

(defun runtime-case-alternative-matches-p (alternative constructor)
  (and (equal (erased-case-alternative-tag alternative)
              (rt-constructor-tag constructor))
       (let ((alt-name (erased-case-alternative-constructor-name alternative))
             (ctor-name (rt-constructor-name constructor)))
         (or (null alt-name) (null ctor-name) (string= alt-name ctor-name)))))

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
  result
  (current-fn nil)
  (current-module nil)
  (current-span nil)
  (active-primitive nil)
  (root-tail-ring nil)
  (parent-task nil)
  (parent-call-span nil))

(defstruct runtime-scheduler
  context
  (ready (make-runtime-queue))
  (task-counter 0))

(defun runtime-create-task (scheduler term env
                            &key (kind :main) actor
                              current-fn current-module current-span
                              parent-task parent-call-span)
  (make-runtime-task
   :id (incf (runtime-scheduler-task-counter scheduler))
   :control term
   :env env
   :kind kind
   :actor actor
   :current-fn current-fn
   :current-module current-module
   :current-span current-span
   :parent-task parent-task
   :parent-call-span parent-call-span))

(defun runtime-module-source-entry (program module-name)
  (when (and program module-name)
    (cdr (assoc module-name (erased-program-module-sources program)
                :test #'string=))))

(defun runtime-module-path (program module-name)
  (car (runtime-module-source-entry program module-name)))

(defun runtime-module-source (program module-name)
  (cdr (runtime-module-source-entry program module-name)))

(defun runtime-erased-term-span (term)
  (typecase term
    (erased-var (erased-var-span term))
    (erased-global (erased-global-span term))
    (erased-literal (erased-literal-span term))
    (erased-lam (erased-lam-span term))
    (erased-app (erased-app-span term))
    (erased-record-value (erased-record-value-span term))
    (erased-projection (erased-projection-span term))
    (erased-let (erased-let-span term))
    (erased-release (erased-release-span term))
    (erased-constructor (erased-constructor-span term))
    (erased-case (erased-case-span term))
    (erased-rec-group (erased-rec-group-span term))
    (erased-wf-rec (erased-wf-rec-span term))
    (t nil)))

(defun runtime-append-tail-ring-frames (ring program accumulator)
  (when ring
    (dolist (tf (runtime-tail-ring-newest-first ring))
      (push (make-runtime-stack-frame
             :name (runtime-stack-frame-name tf)
             :module (runtime-stack-frame-module tf)
             :path (runtime-module-path program (runtime-stack-frame-module tf))
             :span (runtime-stack-frame-span tf)
             :tail-p t)
            accumulator))
    (let ((elided (- (runtime-tail-ring-total ring)
                     (runtime-tail-ring-count ring))))
      (when (plusp elided)
        (push (make-runtime-stack-frame :elided-tail-count elided)
              accumulator))))
  accumulator)

(defun runtime-collect-stack-trace (task error-span program)
  (let ((frames nil)
        (cur-task task)
        (cur-span error-span))
    (loop while cur-task
          do (let* ((cur-fn (runtime-task-current-fn cur-task))
                    (cur-mod (runtime-task-current-module cur-task))
                    (active-prim (runtime-task-active-primitive cur-task))
                    (effective-span
                      (or cur-span
                          (runtime-task-current-span cur-task)
                          (runtime-erased-term-span
                           (runtime-task-control cur-task)))))
               (cond
                 (cur-fn
                  (push (make-runtime-stack-frame
                         :name cur-fn
                         :module cur-mod
                         :path (runtime-module-path program cur-mod)
                         :span effective-span)
                        frames))
                 (active-prim
                  (let ((prim-mod (runtime-module-from-id active-prim)))
                    (push (make-runtime-stack-frame
                           :name active-prim
                           :module prim-mod
                           :path (runtime-module-path program prim-mod)
                           :span effective-span)
                          frames))))
               (dolist (frame (runtime-task-continuation cur-task))
                 (when (continuation-call-return-p frame)
                   (setf frames
                         (runtime-append-tail-ring-frames
                          (continuation-call-return-tail-ring frame)
                          program frames))
                   (let ((caller-mod (continuation-call-return-caller-module frame)))
                     (push (make-runtime-stack-frame
                            :name (continuation-call-return-caller-name frame)
                            :module caller-mod
                            :path (runtime-module-path program caller-mod)
                            :span (continuation-call-return-call-span frame))
                           frames))))
               (setf frames
                     (runtime-append-tail-ring-frames
                      (runtime-task-root-tail-ring cur-task)
                      program frames))
               (setf cur-span (runtime-task-parent-call-span cur-task)
                     cur-task (runtime-task-parent-task cur-task))))
    (nreverse frames)))

(defun attach-runtime-error-context (condition task exec)
  (when (null (runtime-error-stack-trace condition))
    (let* ((program (and exec
                         (runtime-exec-context exec)
                         (runtime-context-program (runtime-exec-context exec))))
           (error-span
             (or (runtime-error-span condition)
                 (and (span-p (runtime-error-term condition))
                      (runtime-error-term condition))
                 (runtime-task-current-span task)
                 (runtime-erased-term-span (runtime-task-control task))))
           (frames (runtime-collect-stack-trace task error-span program)))
      (when (and error-span (null (runtime-error-span condition)))
        (setf (runtime-error-span condition) error-span))
      (setf (runtime-error-stack-trace condition) frames)
      (when (and (eq (runtime-task-kind task) :actor-handler)
                 (runtime-task-actor task))
        (let* ((actor (runtime-task-actor task))
               (spawn-mod (rt-actor-state-spawn-module actor)))
          (setf (runtime-error-actor-info condition)
                (list :id (rt-actor-state-id actor)
                      :spawn-span (rt-actor-state-spawn-span actor)
                      :spawn-path (runtime-module-path program spawn-mod)))))
      (let* ((top-frame (find-if (lambda (f)
                                   (null (runtime-stack-frame-elided-tail-count f)))
                                 frames))
             (top-mod (and top-frame (runtime-stack-frame-module top-frame)))
             (mod-path (runtime-module-path program top-mod))
             (mod-source (runtime-module-source program top-mod)))
        (when (and mod-path (null (runtime-error-path condition)))
          (setf (runtime-error-path condition) mod-path))
        (when (and mod-source (null (runtime-error-source condition)))
          (setf (runtime-error-source condition) mod-source))))))

(defun runtime-record-call-transition (task callee-name callee-module call-span)
  (let ((cur-fn (runtime-task-current-fn task))
        (cur-mod (runtime-task-current-module task))
        (cont (runtime-task-continuation task)))
    (cond
      ((null cur-fn)
       (setf (runtime-task-current-fn task) callee-name
             (runtime-task-current-module task) callee-module))
      ((or (null cont) (continuation-call-return-p (first cont)))
       ;; True tail call: do not grow continuation stack; push to fixed ring buffer.
       (let ((ring
               (if (and cont (continuation-call-return-p (first cont)))
                   (or (continuation-call-return-tail-ring (first cont))
                       (setf (continuation-call-return-tail-ring (first cont))
                             (make-runtime-tail-ring)))
                   (or (runtime-task-root-tail-ring task)
                       (setf (runtime-task-root-tail-ring task)
                             (make-runtime-tail-ring))))))
         (runtime-tail-ring-push
          ring
          (make-runtime-stack-frame
           :name cur-fn
           :module cur-mod
           :span call-span
           :tail-p t)))
       (setf (runtime-task-current-fn task) callee-name
             (runtime-task-current-module task) callee-module))
      (t
       ;; Non-tail call: push lightweight return frame to restore caller on return.
       (push (make-continuation-call-return
              :caller-name cur-fn
              :caller-module cur-mod
              :call-span call-span)
             (runtime-task-continuation task))
       (setf (runtime-task-current-fn task) callee-name
             (runtime-task-current-module task) callee-module)))))

(defun runtime-apply-in-task (task function arguments call-span exec
                              &key (wf-entry-p nil))
  (setf (runtime-task-current-span task) call-span)
  (let* ((resolved (if (rt-cell-p function)
                       (runtime-force-cell function exec)
                       function))
         (prim-name (cond
                      ((rt-primitive-p resolved) (rt-primitive-name resolved))
                      ((rt-fast-fn-p resolved) (rt-fast-fn-name resolved))
                      ((rt-foreign-p resolved) (rt-foreign-id resolved))
                      (t nil))))
    (setf (runtime-task-active-primitive task) prim-name)
    (unwind-protect
         (multiple-value-bind (next-term next-env produced-p produced)
             (runtime-apply-step resolved arguments call-span exec)
           (if produced-p
               (runtime-task-produce task produced)
               (progn
                 (cond
                   ((rt-closure-p resolved)
                    (cond
                      ((rt-closure-implicit-wrapper-p resolved) nil)
                      ((and wf-entry-p (rt-closure-wf-step-p resolved))
                       (unless (runtime-task-current-fn task)
                         (setf (runtime-task-current-fn task)
                               (rt-closure-name resolved)
                               (runtime-task-current-module task)
                               (rt-closure-module resolved))))
                      (t
                       (runtime-record-call-transition
                        task
                        (or (rt-closure-name resolved) "<lambda>")
                        (rt-closure-module resolved)
                        call-span))))
                   ((rt-wf-rec-p resolved)
                    (let* ((step (rt-wf-rec-step resolved))
                           (name (or (rt-wf-rec-name resolved)
                                     (and (rt-closure-p step)
                                          (rt-closure-name step))
                                     "<wfRec>"))
                           (mod (or (rt-wf-rec-module resolved)
                                    (and (rt-closure-p step)
                                         (rt-closure-module step)))))
                      (runtime-record-call-transition
                       task name mod call-span))))
                 (runtime-task-enter task next-term next-env))))
      (setf (runtime-task-active-primitive task) nil))))

(defun runtime-enqueue-ready (scheduler task)
  (setf (runtime-task-status task) :ready)
  (runtime-queue-push (runtime-scheduler-ready scheduler) task)
  task)

(define-condition runtime-task-suspend (condition)
  ())

(defun suspend-current-task (task)
  (unless task
    (signal-runtime-error :internal-invariant
                          "blocking operation requires an active runtime task"))
  (setf (runtime-task-status task) :blocked
        (runtime-task-returning task) t
        (runtime-task-value task) nil)
  (throw 'runtime-task-suspend nil))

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

(defun cl-release-runtime-value (value &optional exec)
  (let ((scheduler (and exec (runtime-exec-scheduler exec))))
    (cond
      ((rt-sender-p value)
       (when (fboundp 'runtime-close-channel-sender)
         (runtime-close-channel-sender value scheduler))
       nil)
      ((rt-receiver-p value)
       (when (fboundp 'runtime-close-channel-receiver)
         (runtime-close-channel-receiver value scheduler))
       nil)
      ((rt-reader-p value)
       (when (and (not (rt-reader-standard-p value))
                  (not (rt-reader-closed value)))
         (ignore-errors (close (rt-reader-stream value)))
         (setf (rt-reader-closed value) t))
       nil)
      ((rt-writer-p value)
       (when (and (not (rt-writer-standard-p value))
                  (not (rt-writer-closed value)))
         (ignore-errors (finish-output (rt-writer-stream value)))
         (ignore-errors (close (rt-writer-stream value)))
         (setf (rt-writer-closed value) t))
       nil)
      ((rt-record-p value)
       (dolist (slot (rt-record-slots value))
         (cl-release-runtime-value slot exec)))
      ((rt-constructor-p value)
       (dolist (slot (rt-constructor-slots value))
         (cl-release-runtime-value slot exec)))
      ((rt-array-p value)
       (loop for element across (rt-array-elements value)
             do (cl-release-runtime-value element exec)))
      ((rt-mut-array-p value)
       (loop for element across (rt-mut-array-data value)
             do (cl-release-runtime-value element exec)))
      ((rt-read-slice-p value)
       nil)
      ((rt-mut-slice-p value)
       nil)
      (t nil))))

(defun complete-runtime-task (task value scheduler)
  (setf (runtime-task-status task) :done
        (runtime-task-result task) value)
  (when (eq (runtime-task-kind task) :actor-handler)
    (let ((actor (runtime-task-actor task)))
      (multiple-value-bind (new-state new-io)
          (oracle-unpack-handler-result value (runtime-task-control task))
        (setf (rt-actor-state-state actor) new-state
              (rt-actor-state-io actor) new-io
              (rt-actor-state-busy actor) nil))
      (runtime-actor-drain scheduler actor)))
  value)

(defun runtime-current-scheduler (exec)
  (or (and exec (runtime-exec-scheduler exec))
      (signal-runtime-error :internal-invariant
                            "concurrency primitive requires an active scheduler")))

(defun runtime-choice-result (name tag slots)
  (make-rt-constructor
   :tag tag :name name :unique-id nil :slots slots))

(defun runtime-channel-closed-p (channel)
  (or (rt-channel-tx-closed channel)
      (rt-channel-rx-closed channel)))

(defun runtime-channel-wake-all-waiters (scheduler channel)
  (let ((senders (rt-channel-waiting-senders channel))
        (receivers (rt-channel-waiting-receivers channel)))
    (setf (rt-channel-waiting-senders channel) nil
          (rt-channel-waiting-receivers channel) nil
          (rt-channel-buffer channel) nil)
    (dolist (wait senders)
      (runtime-wake-task
       scheduler (rt-channel-send-wait-task wait)
       (make-rt-record
        :slots (list (runtime-choice-result "Closed" 0 nil)
                     (rt-channel-send-wait-io wait)))))
    (dolist (wait receivers)
      (runtime-wake-task
       scheduler (rt-channel-recv-wait-task wait)
       (make-rt-record
        :slots (list (runtime-choice-result "Closed" 0 nil)
                     (rt-channel-recv-wait-io wait)))))))

(defun runtime-channel-close-tx (channel &optional scheduler)
  (unless (runtime-channel-closed-p channel)
    (setf (rt-channel-tx-closed channel) t)
    (when scheduler
      (runtime-channel-wake-all-waiters scheduler channel)))
  nil)

(defun runtime-channel-close-rx (channel &optional scheduler)
  (unless (runtime-channel-closed-p channel)
    (setf (rt-channel-rx-closed channel) t)
    (when scheduler
      (runtime-channel-wake-all-waiters scheduler channel)))
  nil)

(defun runtime-close-channel-sender (sender &optional scheduler)
  (runtime-channel-close-tx (rt-sender-channel sender) scheduler))

(defun runtime-close-channel-receiver (receiver &optional scheduler)
  (runtime-channel-close-rx (rt-receiver-channel receiver) scheduler))

(defun runtime-channel-send-message (scheduler sender message io &optional task)
  (let ((channel (rt-sender-channel sender)))
    (cond
      ((runtime-channel-closed-p channel)
       (setf (rt-channel-tx-closed channel) t)
       (make-rt-record
        :slots (list (runtime-choice-result "Closed" 0 nil)
                     (make-rt-sender :channel channel)
                     io)))
      ((and (null (rt-channel-buffer channel))
            (rt-channel-waiting-receivers channel))
       (let* ((wait (pop (rt-channel-waiting-receivers channel)))
              (new-receiver (make-rt-receiver :channel channel)))
         (runtime-wake-task
          scheduler (rt-channel-recv-wait-task wait)
          (make-rt-record
           :slots (list (runtime-choice-result "Msg" 1 (list message))
                        new-receiver
                        (rt-channel-recv-wait-io wait))))
         (make-rt-record
          :slots (list (runtime-choice-result "Sent" 1 nil)
                       (make-rt-sender :channel channel)
                       io))))
      ((and (> (rt-channel-capacity channel) 0)
            (< (length (rt-channel-buffer channel))
               (rt-channel-capacity channel)))
       (setf (rt-channel-buffer channel)
             (append (rt-channel-buffer channel) (list message)))
       (make-rt-record
        :slots (list (runtime-choice-result "Sent" 1 nil)
                     (make-rt-sender :channel channel)
                     io)))
      (t
       (let ((wait (make-rt-channel-send-wait
                    :task task
                    :sender sender
                    :message message
                    :io io)))
         (setf (rt-channel-waiting-senders channel)
               (append (rt-channel-waiting-senders channel) (list wait)))
         (suspend-current-task task))))))

(defun runtime-channel-admit-one-sender (scheduler channel)
  (when (and (rt-channel-waiting-senders channel)
             (> (rt-channel-capacity channel) 0)
             (< (length (rt-channel-buffer channel))
                (rt-channel-capacity channel)))
    (let* ((wait (pop (rt-channel-waiting-senders channel)))
           (message (rt-channel-send-wait-message wait)))
      (setf (rt-channel-buffer channel)
            (append (rt-channel-buffer channel) (list message)))
      (runtime-wake-task
       scheduler (rt-channel-send-wait-task wait)
       (make-rt-record
        :slots (list (runtime-choice-result "Sent" 1 nil)
                     (make-rt-sender :channel channel)
                     (rt-channel-send-wait-io wait)))))))

(defun runtime-channel-receive-message (scheduler receiver io &optional task)
  (let ((channel (rt-receiver-channel receiver)))
    (cond
      ((runtime-channel-closed-p channel)
       (setf (rt-channel-rx-closed channel) t)
       (make-rt-record
        :slots (list (runtime-choice-result "Closed" 0 nil)
                     (make-rt-receiver :channel channel)
                     io)))
      ((and (rt-channel-buffer channel)
            (> (rt-channel-capacity channel) 0))
       (let* ((message (pop (rt-channel-buffer channel)))
              (new-receiver (make-rt-receiver :channel channel)))
         (runtime-channel-admit-one-sender scheduler channel)
         (make-rt-record
          :slots (list (runtime-choice-result "Msg" 1 (list message))
                       new-receiver
                       io))))
      ((rt-channel-waiting-senders channel)
       (let* ((wait (pop (rt-channel-waiting-senders channel)))
              (message (rt-channel-send-wait-message wait))
              (new-receiver (make-rt-receiver :channel channel)))
         (runtime-wake-task
          scheduler (rt-channel-send-wait-task wait)
          (make-rt-record
           :slots (list (runtime-choice-result "Sent" 1 nil)
                        (make-rt-sender :channel channel)
                        (rt-channel-send-wait-io wait))))
         (make-rt-record
          :slots (list (runtime-choice-result "Msg" 1 (list message))
                       new-receiver
                       io))))
      (t
       (let ((wait (make-rt-channel-recv-wait
                    :task task
                    :receiver receiver
                    :io io)))
         (setf (rt-channel-waiting-receivers channel)
               (append (rt-channel-waiting-receivers channel) (list wait)))
         (suspend-current-task task))))))

(defun runtime-actor-wake-blocked-senders (scheduler actor)
  (let ((waits (rt-actor-state-waiting-senders actor)))
    (setf (rt-actor-state-waiting-senders actor) nil)
    (dolist (wait waits)
      (runtime-wake-task
       scheduler (rt-actor-send-wait-task wait)
       (make-rt-record
        :slots (list (runtime-choice-result
                      "Closed" 0 (list (rt-actor-send-wait-message wait)))
                     (rt-actor-send-wait-io wait)))))))

(defun runtime-actor-finish (scheduler actor)
  (setf (rt-actor-state-stopped actor) t
        (rt-actor-state-stopping actor) t
        (rt-actor-state-busy actor) nil)
  (runtime-actor-wake-blocked-senders scheduler actor)
  (let ((joiners (rt-actor-state-waiting-joiners actor)))
    (setf (rt-actor-state-waiting-joiners actor) nil)
    (dolist (wait joiners)
      (let ((join (rt-actor-join-wait-join wait)))
        (setf (rt-join-handle-consumed join) t)
        (runtime-wake-task
         scheduler (rt-actor-join-wait-task wait)
         (make-rt-record
          :slots (list (rt-actor-state-state actor)
                       (rt-actor-join-wait-io wait))))))))

(defun runtime-actor-admit-senders (scheduler actor)
  (let ((capacity (rt-actor-state-mailbox-capacity actor)))
    (loop while (and (rt-actor-state-waiting-senders actor)
                     (not (rt-actor-state-stopping actor))
                     (not (rt-actor-state-stopped actor))
                     (< (length (rt-actor-state-mailbox actor)) capacity))
          do (let* ((wait (pop (rt-actor-state-waiting-senders actor)))
                    (message (rt-actor-send-wait-message wait)))
               (setf (rt-actor-state-mailbox actor)
                     (append (rt-actor-state-mailbox actor)
                             (list message)))
               (runtime-wake-task
                scheduler (rt-actor-send-wait-task wait)
                (make-rt-record
                 :slots (list (runtime-choice-result "Sent" 1 nil)
                              (rt-actor-send-wait-io wait))))))))

(defun runtime-actor-handler-term (actor message)
  (make-erased-app
   :function (make-erased-runtime-value
              :value (rt-actor-state-handler actor))
   :arguments (list (make-erased-runtime-value
                     :value (rt-actor-state-state actor))
                    (make-erased-runtime-value :value message)
                    (make-erased-runtime-value
                     :value (rt-actor-state-io actor)))))

(defun runtime-actor-drain (scheduler actor)
  (unless (or (rt-actor-state-busy actor)
              (rt-actor-state-stopped actor))
    (cond
      ((rt-actor-state-mailbox actor)
       (let* ((message (pop (rt-actor-state-mailbox actor)))
              (task (runtime-create-task
                     scheduler
                     (runtime-actor-handler-term actor message)
                     nil
                     :kind :actor-handler
                     :actor actor)))
         (setf (rt-actor-state-busy actor) t)
         (runtime-enqueue-ready scheduler task)
         (runtime-actor-admit-senders scheduler actor)))
      ((rt-actor-state-stopping actor)
       (runtime-actor-finish scheduler actor)))))

(defun runtime-actor-request-stop (scheduler actor)
  (unless (rt-actor-state-stopped actor)
    (setf (rt-actor-state-stopping actor) t)
    (runtime-actor-wake-blocked-senders scheduler actor)
    (runtime-actor-drain scheduler actor)))

(defun runtime-spawn-actor (initial handler &optional session spawn-span spawn-module)
  (let ((actor
          (make-rt-actor-state
           :id (incf (runtime-session-actor-counter
                      (or session (make-runtime-session))))
           :handler handler
           :state initial
           :io (runtime-make-io-witness)
           :spawn-span spawn-span
           :spawn-module spawn-module
           :mailbox-capacity (max 1 *mailbox-capacity*))))
    (make-rt-record
     :slots (list (runtime-make-io-witness)
                  (make-rt-actor-handle :actor actor)
                  (make-rt-join-handle :actor actor)))))

(defun runtime-actor-send (scheduler actor message io &optional task)
  (let ((actor-state (rt-actor-handle-actor actor)))
    (cond
      ((or (rt-actor-state-stopped actor-state)
           (rt-actor-state-stopping actor-state))
       (make-rt-record
        :slots (list (runtime-choice-result "Closed" 0 (list message))
                     io)))
      ((< (length (rt-actor-state-mailbox actor-state))
          (rt-actor-state-mailbox-capacity actor-state))
       (setf (rt-actor-state-mailbox actor-state)
             (append (rt-actor-state-mailbox actor-state) (list message)))
       (runtime-actor-drain scheduler actor-state)
       (make-rt-record
        :slots (list (runtime-choice-result "Sent" 1 nil) io)))
      (t
       (let ((wait (make-rt-actor-send-wait
                    :task task
                    :message message
                    :io io)))
         (setf (rt-actor-state-waiting-senders actor-state)
               (append (rt-actor-state-waiting-senders actor-state)
                       (list wait)))
         (suspend-current-task task))))))

(defun runtime-actor-stop (scheduler actor)
  (runtime-actor-request-stop scheduler (rt-actor-handle-actor actor))
  nil)

(defun runtime-actor-join (scheduler join io term &optional task)
  (when (rt-join-handle-consumed join)
    (signal-runtime-error :invalid-join-token
                          "Join handle has already been consumed"
                          :term term :value join))
  (let ((actor (rt-join-handle-actor join)))
    (if (rt-actor-state-stopped actor)
        (progn
          (setf (rt-join-handle-consumed join) t)
          (make-rt-record
           :slots (list (rt-actor-state-state actor) io)))
        (progn
          (runtime-actor-request-stop scheduler actor)
          (if (rt-actor-state-stopped actor)
              (progn
                (setf (rt-join-handle-consumed join) t)
                (make-rt-record
                 :slots (list (rt-actor-state-state actor) io)))
              (let ((wait (make-rt-actor-join-wait
                           :task task
                           :join join
                           :io io)))
                (setf (rt-actor-state-waiting-joiners actor)
                      (append (rt-actor-state-waiting-joiners actor)
                              (list wait)))
                (suspend-current-task task)))))))

(defun execute-runtime-task (task scheduler)
  (let ((exec (make-runtime-exec
               :context (runtime-scheduler-context scheduler)
               :scheduler scheduler
               :current-task task)))
    (setf (runtime-task-status task) :running)
    (handler-bind
        ((runtime-error
           (lambda (condition)
             (attach-runtime-error-context condition task exec))))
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
                        (runtime-force-cell raw exec)
                        raw))))
                (erased-global
                 (let ((id (erased-global-id control)))
                   (let ((definition
                           (gethash id
                                    (runtime-context-definitions
                                     (runtime-exec-context exec)))))
                     (cond
                       (definition
                        (let ((fast-fn (lookup-runtime-std-fast-fn id)))
                          (if fast-fn
                              (runtime-task-produce task fast-fn)
                              (let ((cell (or (gethash id (runtime-context-global-cells
                                                           (runtime-exec-context exec)))
                                              (let ((new-cell
                                                      (make-rt-cell
                                                       :name id
                                                       :state :uninitialized
                                                       :body (erased-definition-body
                                                              definition)
                                                       :program (runtime-context-program
                                                                 (runtime-exec-context exec))
                                                       :span (erased-global-span
                                                              control))))
                                                (setf (gethash id
                                                               (runtime-context-global-cells
                                                                (runtime-exec-context exec)))
                                                      new-cell)
                                                new-cell))))
                                (runtime-task-produce
                                 task (runtime-force-cell cell exec))))))
                       (t
                        (let ((oracle
                                (assoc id
                                       (erased-program-oracles
                                        (runtime-context-program
                                         (runtime-exec-context exec)))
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
                   :env env
                   :name (erased-lam-name control)
                   :module (erased-lam-module control)
                   :wf-step-p (erased-lam-wf-step-p control)
                   :implicit-wrapper-p (erased-lam-implicit-wrapper-p control))))
                (erased-constructor
                 (let ((arguments (erased-constructor-arguments control)))
                   (if (null arguments)
                       (runtime-task-produce
                        task
                        (runtime-make-constructor
                         (erased-constructor-tag control)
                         (erased-constructor-name control)
                         (erased-constructor-unique-id control)
                         nil))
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
                        :indices (erased-wf-rec-indices control)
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
                              :program (runtime-context-program (runtime-exec-context exec))
                              :span (erased-rec-entry-span entry)))
                           entries))
                        (group-env (append (reverse group-cells) env)))
                   (dolist (cell group-cells)
                     (setf (rt-cell-env cell) group-env))
                   (let ((slots (mapcar (lambda (cell) (runtime-force-cell cell exec)) group-cells)))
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
                           task (runtime-task-value task) scheduler))
                  (let ((frame (pop (runtime-task-continuation task))))
                    (typecase frame
                      (continuation-call-return
                       (setf (runtime-task-current-fn task)
                             (continuation-call-return-caller-name frame)
                             (runtime-task-current-module task)
                             (continuation-call-return-caller-module frame)))
                      (continuation-app-function
                       (let ((arguments
                               (continuation-app-function-arguments frame))
                             (frame-env
                               (continuation-app-function-env frame)))
                         (if (null arguments)
                             (runtime-apply-in-task
                              task (runtime-task-value task) nil
                              (continuation-app-function-span frame) exec)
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
                                (cons (runtime-task-value task)
                                      (continuation-app-argument-evaluated
                                       frame))))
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
                             (runtime-apply-in-task
                              task
                              (continuation-app-argument-function frame)
                              (nreverse evaluated)
                              (continuation-app-argument-span frame) exec))))
                      (continuation-record
                       (let ((frame-env (continuation-record-env frame))
                             (evaluated
                               (cons (runtime-task-value task)
                                     (continuation-record-evaluated frame))))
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
                                      :slots (nreverse evaluated)))))))
                      (continuation-constructor
                       (let ((frame-env
                               (continuation-constructor-env frame))
                             (evaluated
                               (cons (runtime-task-value task)
                                     (continuation-constructor-evaluated
                                      frame))))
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
                                (runtime-make-constructor
                                 (continuation-constructor-tag frame)
                                 (continuation-constructor-name frame)
                                 (continuation-constructor-unique-id frame)
                                 (nreverse evaluated)))))))
                      (continuation-case
                       (let ((scrutinee (runtime-task-value task)))
                         (multiple-value-bind (alternative slots)
                             (runtime-match-case-scrutinee
                              (continuation-case-alternatives frame)
                              scrutinee
                              (continuation-case-span frame))
                           (let ((binders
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
                       (release-runtime-value (continuation-release-value frame) exec)
                       (runtime-task-produce task (runtime-task-value task)))
                      (continuation-wf-rec-step
                       (let ((step-val (runtime-task-value task))
                             (indices (continuation-wf-rec-step-indices frame))
                             (frame-env (continuation-wf-rec-step-env frame))
                             (frame-span (continuation-wf-rec-step-span frame)))
                         (if (null indices)
                             (runtime-apply-in-task
                              task
                              step-val
                              (list (make-rt-wf-rec
                                     :step step-val
                                     :arity 0
                                     :span frame-span
                                     :name (and (rt-closure-p step-val)
                                                (rt-closure-name step-val))
                                     :module (and (rt-closure-p step-val)
                                                  (rt-closure-module step-val))))
                              frame-span exec :wf-entry-p t)
                             (progn
                               (push (make-continuation-wf-rec-indices
                                      :step step-val
                                      :remaining (rest indices)
                                      :evaluated nil
                                      :env frame-env
                                      :span frame-span)
                                     (runtime-task-continuation task))
                               (runtime-task-enter task (first indices) frame-env)))))
                      (continuation-wf-rec-indices
                       (let ((evaluated (cons (runtime-task-value task)
                                              (continuation-wf-rec-indices-evaluated frame)))
                             (remaining (continuation-wf-rec-indices-remaining frame))
                             (step-val (continuation-wf-rec-indices-step frame))
                             (frame-env (continuation-wf-rec-indices-env frame))
                             (frame-span (continuation-wf-rec-indices-span frame)))
                         (if (null remaining)
                             (let ((args (nreverse evaluated)))
                               (runtime-apply-in-task
                                task
                                step-val
                                (append args
                                        (list (make-rt-wf-rec
                                               :step step-val
                                               :arity (length args)
                                               :span frame-span
                                               :name (and (rt-closure-p step-val)
                                                          (rt-closure-name step-val))
                                               :module (and (rt-closure-p step-val)
                                                            (rt-closure-module step-val)))))
                                frame-span exec :wf-entry-p t))
                             (progn
                               (push (make-continuation-wf-rec-indices
                                      :step step-val
                                      :remaining (rest remaining)
                                      :evaluated evaluated
                                      :env frame-env
                                      :span frame-span)
                                     (runtime-task-continuation task))
                               (runtime-task-enter task (first remaining) frame-env)))))
                      (t
                       (signal-runtime-error
                        :internal-invariant
                        "unknown continuation frame"))))))))))))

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
      (execute-runtime-task next scheduler))))

(defun eval-erased-term-in-scheduler (term program env
                                      &optional exec init-name init-span)
  (if (and exec (runtime-exec-scheduler exec))
      (let* ((scheduler (runtime-exec-scheduler exec))
             (parent (runtime-exec-current-task exec))
             (task (runtime-create-task
                    scheduler term env
                    :kind :nested
                    :current-fn init-name
                    :current-module (runtime-module-from-id init-name)
                    :current-span init-span
                    :parent-task parent
                    :parent-call-span init-span)))
        (execute-runtime-task task scheduler)
        (if (eq (runtime-task-status task) :done)
            (runtime-task-result task)
            (run-scheduler-until scheduler task)))
      (let* ((context (or (and exec (runtime-exec-context exec))
                          (new-runtime-context program)))
             (scheduler (make-runtime-scheduler :context context))
             (task (runtime-create-task
                    scheduler term env
                    :kind :main
                    :current-fn init-name
                    :current-module (runtime-module-from-id init-name)
                    :current-span init-span)))
        (execute-runtime-task task scheduler)
        (if (eq (runtime-task-status task) :done)
            (runtime-task-result task)
            (run-scheduler-until scheduler task)))))

(defun eval-erased-term (term program &optional env exec)
  (runtime-eval-term term program env exec))
