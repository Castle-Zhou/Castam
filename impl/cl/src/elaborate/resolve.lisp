(in-package #:castam)

(defstruct diagnostic
  (phase :elaborate)
  code
  message
  span
  expected
  actual
  term
  details)

(define-condition castam-elaboration-error (error)
  ((diagnostic
    :initarg :diagnostic
    :reader castam-elaboration-error-diagnostic))
  (:report (lambda (condition stream)
             (let ((diagnostic
                     (castam-elaboration-error-diagnostic condition)))
               (format stream "~A: ~A"
                       (diagnostic-code diagnostic)
                       (diagnostic-message diagnostic))))))

(defun elaboration-error (code message
                          &key
                            phase
                            span
                            expected
                            actual
                            term
                            details)
  (error 'castam-elaboration-error
         :diagnostic
         (make-diagnostic
          :phase (or phase :elaborate)
          :code code
          :message message
          :span span
          :expected expected
          :actual actual
          :term term
          :details details)))

(defun core-type-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code (core-type-error-code condition)
   :message (core-type-error-message condition)
   :span (core-type-error-span condition)
   :expected (core-type-error-expected condition)
   :actual (core-type-error-actual condition)
   :term (core-type-error-term condition)
   :details (list :reason (core-type-error-reason condition)
                  :id (core-type-error-id condition))))

(defun core-definition-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code :duplicate-definition
   :message (core-definition-error-message condition)
   :details (list :id (core-definition-error-id condition))))

(defun core-eval-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code (core-eval-error-kind condition)
   :message (core-eval-error-message condition)
   :term (core-eval-error-term condition)))

(defun core-syntax-error->diagnostic (condition)
  (make-diagnostic
   :phase :kernel
   :code :core-syntax-error
   :message (core-syntax-error-message condition)))

(defun surface-span (node)
  (when node
    (handler-case
        (slot-value node 'span)
      (error () nil))))

(defparameter *builtin-type-names*
  '(("Int" . "std:Int")
    ("Float" . "std:Float")
    ("String" . "std:String")
    ("Bool" . "std:Bool")
    ("Unit" . "std:Unit")))

(defparameter *builtin-value-names*
  '(("True" . t)
    ("False" . nil)))

(defparameter *reserved-surface-names*
  '("Int" "Float" "String" "Bool" "Unit" "Type" "True" "False"))

(defun reserved-surface-name-p (name)
  (member name *reserved-surface-names* :test #'string=))

(defun lookup-surface-global (names name)
  (cdr (assoc name names :test #'string=)))

(defun elaborate-context-lookup (context name)
  (let ((context (ensure-kernel-context context)))
    (loop for binding in (kernel-context-bindings context)
          for index from 0
          do (when (and (kernel-binding-name binding)
                        (string= (kernel-binding-name binding) name))
               (return-from elaborate-context-lookup
                 (values index binding))))
    (values nil nil)))

(defun surface-free-variable-p (node name &optional bound-names)
  (cond
    ((null node) nil)
    ((surface-variable-p node)
     (and (string= (surface-variable-name node) name)
          (not (member name bound-names :test #'string=))))
    ((surface-application-p node)
     (or (surface-free-variable-p
          (surface-application-function node) name bound-names)
         (some (lambda (argument)
                 (surface-free-variable-p argument name bound-names))
               (surface-application-arguments node))))
    ((surface-projection-p node)
     (surface-free-variable-p
      (surface-projection-object node) name bound-names))
    ((surface-if-p node)
     (or (surface-free-variable-p
          (surface-if-condition node) name bound-names)
         (surface-free-variable-p
          (surface-if-then-branch node) name bound-names)
         (surface-free-variable-p
          (surface-if-else-branch node) name bound-names)))
    ((surface-as-p node)
     (surface-free-variable-p
      (surface-as-expression node) name bound-names))
    ((surface-prefix-p node)
     (surface-free-variable-p
      (surface-prefix-operand node) name bound-names))
    ((surface-infix-p node)
     (or (surface-free-variable-p
          (surface-infix-left node) name bound-names)
         (surface-free-variable-p
          (surface-infix-right node) name bound-names)))
    ((surface-lambda-p node)
     (let ((names
             (loop for parameter in (surface-lambda-parameters node)
                   for pattern
                     = (surface-pattern-parameter-pattern parameter)
                   when (surface-variable-pattern-p pattern)
                     collect (surface-variable-pattern-name pattern)
                   when (surface-wildcard-pattern-p pattern)
                     collect "_")))
       (surface-free-variable-p
        (surface-lambda-body node) name
        (append names bound-names))))
    ((surface-let-p node)
     (let* ((target (surface-let-target node))
            (bindings-node
              (cond
                ((and (eq (surface-let-kind node) :bindings)
                      (surface-combination-p target))
                 target)
                ((and (eq (surface-let-kind node) :open)
                      (surface-open-pattern-p target)
                      (null (surface-open-pattern-name target))
                      (surface-combination-p (surface-let-value node)))
                 (surface-let-value node))
                (t nil))))
       (if bindings-node
           (let ((current-bound bound-names)
                 (found nil))
             (dolist (key (surface-combination-keys bindings-node))
               (when (surface-binding-p key)
                 (when (surface-free-variable-p
                        (surface-binding-value key) name current-bound)
                   (setf found t))
                 (setf current-bound
                       (cons (surface-binding-name key) current-bound))))
             (or found
                 (surface-free-variable-p
                  (surface-let-body node) name current-bound)))
           (or (surface-free-variable-p
                (surface-let-body node) name bound-names)
               (and (surface-let-else-branch node)
                    (surface-free-variable-p
                     (surface-let-else-branch node) name bound-names))))))
    ((surface-combination-p node)
     (some (lambda (key)
             (and (surface-binding-p key)
                  (surface-free-variable-p
                   (surface-binding-value key) name bound-names)))
           (surface-combination-keys node)))
    (t nil)))
