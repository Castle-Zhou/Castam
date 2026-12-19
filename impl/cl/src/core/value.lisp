(in-package #:castam)

(defparameter *bool-type-id* "std:Bool")
(defparameter *true-constructor-name* "True")
(defparameter *false-constructor-name* "False")
(defparameter *true-constructor-unique-id* "std:True")
(defparameter *false-constructor-unique-id* "std:False")
(defparameter *refl-constructor-name* "Refl")
(defparameter *refl-constructor-unique-id* "std:Refl")
(defparameter *acc-intro-constructor-name* "AccIntro")
(defparameter *acc-intro-constructor-unique-id* "std:AccIntro")

(define-condition core-eval-error (error)
  ((kind :initarg :kind :reader core-eval-error-kind)
   (message :initarg :message :reader core-eval-error-message)
   (term :initarg :term :initform nil :reader core-eval-error-term))
  (:report (lambda (condition stream)
             (format stream "~A: ~A"
                     (core-eval-error-kind condition)
                     (core-eval-error-message condition)))))

(defstruct sem-universe
  level
  term
  span)

(defstruct sem-pi-group
  term
  env
  global-env
  span)

(defstruct sem-record-type
  term
  env
  global-env
  span)

(defstruct sem-choice-type
  term
  env
  global-env
  nominal-id
  source-global-id
  source-args
  span)

(defstruct sem-newtype-type
  term
  env
  global-env
  nominal-id
  underlying
  source-global-id
  source-args
  span)

(defstruct sem-multiplicity-type
  multiplicity
  type
  term
  span)

(defun unwrap-semantic-multiplicity (value)
  (loop while (sem-multiplicity-type-p value)
        do (setf value (sem-multiplicity-type-type value)))
  value)

(defun semantic-outer-multiplicity (value)
  (let ((value (force-semantic-value value)))
    (if (sem-multiplicity-type-p value)
        (sem-multiplicity-type-multiplicity value)
        :default)))

(defun unwrap-semantic-newtype (value)
  (loop while (sem-newtype-type-p value)
        do (setf value (sem-newtype-type-underlying value)))
  value)

(defstruct sem-constructor
  owner
  owner-term
  name
  unique-id
  arguments
  term
  span)

(defstruct sem-blocked-case
  term
  scrutinee
  env
  global-env
  span)

(defstruct sem-cell
  name
  (state :uninitialized)
  body
  env
  global-env
  value
  span)

(defstruct sem-lam-group
  binders
  body
  env
  global-env
  span)

(defstruct sem-record-entry
  name
  value
  span)

(defstruct sem-record-value
  entries
  term
  span)

(defstruct sem-literal
  kind
  value
  span)

(defstruct sem-blocked-if
  condition
  then
  else
  span)

(defstruct sem-neutral-head
  kind
  value)

(defstruct sem-neutral-app
  arguments)

(defstruct sem-neutral-projection
  key)

(defstruct sem-neutral
  head
  spine
  global-env)

(defun make-sem-neutral-var (level)
  (make-sem-neutral
   :head (make-sem-neutral-head :kind :var :value level)
   :spine nil))

(defun make-sem-neutral-global (id &optional global-env)
  (make-sem-neutral
   :head (make-sem-neutral-head :kind :global :value id)
   :spine nil
   :global-env global-env))

(defun semantic-env-lookup (env index)
  (unless (and (integerp index)
               (>= index 0)
               (< index (length env)))
    (error 'core-eval-error
           :kind :env-index-out-of-range
           :message (format nil "semantic environment index ~S is out of range"
                            index)))
  (nth index env))

(defun semantic-env-extend (env values)
  (append (reverse values) env))

(defun semantic-env-for-neutrals (levels)
  (mapcar #'make-sem-neutral-var levels))

(defstruct meta-cell
  id
  depth
  type-core
  type-semantic
  (status :unsolved)
  solution-core
  solution-value
  context
  global-env
  span
  reason)

(defstruct sem-meta
  cell
  arguments
  term
  span)

(defstruct sem-equal-type
  type
  left
  right
  term
  span)

(defstruct sem-refl
  type
  value
  term
  span)

(defstruct sem-blocked-rewrite
  motive
  proof
  value
  term
  span)

(defstruct sem-acc-type
  type
  relation
  index
  term
  span)

(defstruct sem-acc-intro
  type
  relation
  index
  below
  term
  span)

(defstruct sem-blocked-wf-rec
  evidence
  step
  index
  term
  span)

(defstruct sem-wf-rec-closure
  below
  step
  span)
