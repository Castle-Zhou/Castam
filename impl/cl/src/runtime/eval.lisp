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

(defun runtime-apply-step (function arguments term)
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
                       (rt-closure-env function)))))
    (t
     (signal-runtime-error :not-a-function
                           "attempted to call a non-function value"
                           :term term
                           :value function))))

(defun eval-erased-term (term program &optional env)
  (let ((globals (runtime-definition-table program))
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
               (produce (runtime-environment-lookup
                         env (erased-var-index control) control)))
              (erased-global
               (let ((definition
                       (gethash (erased-global-id control) globals)))
                 (unless definition
                   (signal-runtime-error
                    :unknown-global
                    (format nil "unknown runtime global ~S"
                            (erased-global-id control))
                    :span (erased-global-span control)
                    :term control))
                 (setf control (erased-definition-body definition)
                       env nil
                       returning nil)))
              (erased-literal
               (produce (oracle-literal-value control)))
              (erased-lam
               (produce
                (make-rt-closure
                 :params (erased-lam-params control)
                 :body (erased-lam-body control)
                 :env env)))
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
                           (frame-env (continuation-app-function-env frame)))
                       (if (null arguments)
                           (multiple-value-bind (next-term next-env)
                               (runtime-apply-step value nil
                                                   (continuation-app-function-span
                                                    frame))
                             (enter next-term next-env))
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
                              (append (continuation-app-argument-evaluated frame)
                                      (list value))))
                       (if (continuation-app-argument-remaining frame)
                           (let ((remaining
                                   (continuation-app-argument-remaining frame)))
                             (push (make-continuation-app-argument
                                    :function
                                    (continuation-app-argument-function frame)
                                    :remaining (rest remaining)
                                    :evaluated evaluated
                                    :env frame-env
                                    :span (continuation-app-argument-span frame))
                                   continuation)
                             (enter (first remaining) frame-env))
                           (multiple-value-bind (next-term next-env)
                               (runtime-apply-step
                                (continuation-app-argument-function frame)
                                evaluated
                                (continuation-app-argument-span frame))
                             (enter next-term next-env)))))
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
                    (t
                     (signal-runtime-error
                      :internal-invariant
                      "unknown continuation frame"))))))))))
