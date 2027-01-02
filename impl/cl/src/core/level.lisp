(in-package #:castam)

(defstruct (sem-level-zero
            (:constructor %make-sem-level-zero ())))

(defparameter *sem-level-zero* (%make-sem-level-zero))

(defun make-sem-level-zero ()
  *sem-level-zero*)

(defstruct (sem-level-succ
            (:constructor make-sem-level-succ (argument)))
  argument)

(defstruct (sem-level-max
            (:constructor make-sem-level-max (left right)))
  left
  right)

(defstruct (sem-level-neutral
            (:constructor make-sem-level-neutral (value)))
  value)

(defstruct (sem-level-omega
            (:constructor %make-sem-level-omega ())))

(defparameter *sem-level-omega* (%make-sem-level-omega))

(defun make-sem-level-omega ()
  *sem-level-omega*)

(defun simplify-sem-level-max (left right)
  (cond
    ((or (sem-level-omega-p left) (sem-level-omega-p right))
     *sem-level-omega*)
    ((sem-level-zero-p left) right)
    ((sem-level-zero-p right) left)
    ((eq left right) left)
    (t
     (let ((lv (%closed-level-value left))
           (rv (%closed-level-value right)))
       (if (and lv rv)
           (if (>= lv rv) left right)
           (make-sem-level-max left right))))))

(defun sem-level-has-omega-p (level)
  (cond
    ((sem-level-omega-p level) t)
    ((sem-level-succ-p level)
     (sem-level-has-omega-p (sem-level-succ-argument level)))
    ((sem-level-max-p level)
     (or (sem-level-has-omega-p (sem-level-max-left level))
         (sem-level-has-omega-p (sem-level-max-right level))))
    (t nil)))

(defstruct compare-context
  (next-level -1)
  (variable-types nil)
  (active-nominal-choices nil))

(defun compare-fresh-variable (context &optional variable-type)
  (let ((level (compare-context-next-level context)))
    (setf (compare-context-next-level context) (1- level))
    (when variable-type
      (push (cons level variable-type) (compare-context-variable-types context)))
    (make-sem-neutral-var level)))

(defun %level-equal-p (left right context)
  (cond
    ((and (sem-level-has-omega-p left) (sem-level-has-omega-p right))
     t)
    ((or (sem-level-has-omega-p left) (sem-level-has-omega-p right))
     nil)
    ((and (sem-level-zero-p left) (sem-level-zero-p right))
     t)
    ((and (sem-level-succ-p left) (sem-level-succ-p right))
     (%level-equal-p (sem-level-succ-argument left)
                     (sem-level-succ-argument right)
                     context))
    ((and (sem-level-max-p left) (sem-level-max-p right))
     (and (%level-equal-p (sem-level-max-left left)
                          (sem-level-max-left right)
                          context)
          (%level-equal-p (sem-level-max-right left)
                          (sem-level-max-right right)
                          context)))
    ((and (sem-level-neutral-p left) (sem-level-neutral-p right))
     (multiple-value-bind (ok reason)
         (%convert-canonical (sem-level-neutral-value left)
                             (sem-level-neutral-value right)
                             context)
       (declare (ignore reason))
       ok))
    (t nil)))

(defun level-equal-p (left right &optional context)
  (let ((context (or context (make-compare-context))))
    (%level-equal-p left right context)))

(defun %closed-level-value (level)
  (cond
    ((sem-level-zero-p level) 0)
    ((sem-level-succ-p level)
     (let ((argument (%closed-level-value
                      (sem-level-succ-argument level))))
       (and argument (1+ argument))))
    ((sem-level-max-p level)
     (let ((left (%closed-level-value (sem-level-max-left level)))
           (right (%closed-level-value (sem-level-max-right level))))
       (and left right (max left right))))
    (t nil)))

(defun %level-leq-open (left right context)
  (cond
    ((sem-level-has-omega-p right)
     :yes)
    ((sem-level-has-omega-p left)
     :no)
    ((%level-equal-p left right context)
     :yes)
    ((sem-level-zero-p left)
     :yes)
    ((sem-level-max-p left)
     (let ((left-part (%level-leq (sem-level-max-left left)
                                  right
                                  context))
           (right-part (%level-leq (sem-level-max-right left)
                                   right
                                   context)))
       (cond
         ((and (eq left-part :yes) (eq right-part :yes)) :yes)
         ((or (eq left-part :no) (eq right-part :no)) :no)
         (t :unknown))))
    ((and (sem-level-succ-p left)
          (sem-level-max-p (sem-level-succ-argument left)))
     (let ((inner (sem-level-succ-argument left)))
       (%level-leq
        (make-sem-level-max
         (make-sem-level-succ (sem-level-max-left inner))
         (make-sem-level-succ (sem-level-max-right inner)))
        right
        context)))
    ((and (sem-level-succ-p right)
          (sem-level-max-p (sem-level-succ-argument right)))
     (let ((inner (sem-level-succ-argument right)))
       (%level-leq
        left
        (make-sem-level-max
         (make-sem-level-succ (sem-level-max-left inner))
         (make-sem-level-succ (sem-level-max-right inner)))
        context)))
    ((and (sem-level-succ-p left) (sem-level-succ-p right))
     (%level-leq (sem-level-succ-argument left)
                 (sem-level-succ-argument right)
                 context))
    ((sem-level-max-p right)
     (let ((left-branch (%level-leq left
                                    (sem-level-max-left right)
                                    context))
           (right-branch (%level-leq left
                                     (sem-level-max-right right)
                                     context)))
       (cond
         ((or (eq left-branch :yes) (eq right-branch :yes)) :yes)
         ((and (eq left-branch :no) (eq right-branch :no)) :no)
         (t :unknown))))
    ((sem-level-succ-p right)
     (%level-leq left (sem-level-succ-argument right) context))
    (t :unknown)))

(defun %level-leq (left right context)
  (let ((left-value (%closed-level-value left))
        (right-value (%closed-level-value right)))
    (if (and left-value right-value)
        (if (<= left-value right-value) :yes :no)
        (%level-leq-open left right context))))

(defun level-leq (left right)
  (let ((context (make-compare-context)))
    (%level-leq left right context)))

(defun semantic-value->level (value)
  (cond
    ((or (sem-level-zero-p value)
         (sem-level-succ-p value)
         (sem-level-max-p value)
         (sem-level-neutral-p value)
         (sem-level-omega-p value))
     value)
    ((sem-neutral-p value)
     (let ((head (sem-neutral-head value))
           (spine (sem-neutral-spine value)))
       (cond
         ((and (eq (sem-neutral-head-kind head) :global)
               (equal (sem-neutral-head-value head) "std:Z")
               (null spine))
          (make-sem-level-zero))
         ((and (eq (sem-neutral-head-kind head) :global)
               (equal (sem-neutral-head-value head) "std:S")
               (= (length spine) 1)
               (sem-neutral-app-p (first spine))
               (= (length (sem-neutral-app-arguments (first spine))) 1))
          (make-sem-level-succ
           (semantic-value->level
            (first (sem-neutral-app-arguments (first spine))))))
         ((and (eq (sem-neutral-head-kind head) :global)
               (equal (sem-neutral-head-value head) "std:levelMax")
               (= (length spine) 1)
               (sem-neutral-app-p (first spine))
               (= (length (sem-neutral-app-arguments (first spine))) 2))
          (let ((arguments (sem-neutral-app-arguments (first spine))))
            (make-sem-level-max
             (semantic-value->level (first arguments))
             (semantic-value->level (second arguments)))))
         (t
          (make-sem-level-neutral value)))))
    ((sem-constructor-p value)
     (let ((unique-id (sem-constructor-unique-id value))
           (arguments (sem-constructor-arguments value)))
       (cond
         ((and (equal unique-id "std:Nat:ctor:Z")
               (null arguments))
          (make-sem-level-zero))
         ((and (equal unique-id "std:Nat:ctor:S")
               (= 1 (length arguments)))
          (make-sem-level-succ
           (semantic-value->level (first arguments))))
         (t
          (make-sem-level-neutral value)))))
    ((sem-literal-p value)
     (make-sem-level-neutral value))
    (t
     (make-sem-level-neutral value))))

(defun level->core-at (level depth)
  (cond
    ((sem-level-zero-p level)
     (make-core-global :id "std:Z"))
    ((sem-level-succ-p level)
     (make-core-app-group
      :function (make-core-global :id "std:S")
      :arguments (list (level->core-at (sem-level-succ-argument level)
                                       depth))))
    ((sem-level-max-p level)
     (make-core-app-group
      :function (make-core-global :id "std:levelMax")
      :arguments (list (level->core-at (sem-level-max-left level) depth)
                       (level->core-at (sem-level-max-right level) depth))))
    ((sem-level-neutral-p level)
     (readback-value (sem-level-neutral-value level) depth))
    (t
     (error 'core-eval-error
            :kind :invalid-level
            :message "invalid semantic level"))))

(defun level->core (level)
  (level->core-at level 0))

(defun eval-level (term env global-env)
  (semantic-value->level (eval-core term env global-env)))
