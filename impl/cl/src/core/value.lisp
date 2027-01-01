(in-package #:castam)

(defparameter *bool-type-id* "std:Bool")
(defparameter *equal-type-id* "std:Equal")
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

(declaim (ftype function print-sem-compact))

(defstruct sem-type-source
  global-id
  groups
  (projections nil)
  expandable-p
  kind
  inner
  span)

(defstruct sem-universe
  level
  term
  source
  span)

(defstruct (sem-pi-group (:print-function print-sem-compact))
  term
  env
  global-env
  source
  span)

(defstruct (sem-record-type (:print-function print-sem-compact))
  term
  env
  global-env
  source
  span)

(defstruct (sem-choice-type (:print-function print-sem-compact))
  term
  env
  global-env
  nominal-id
  source
  span)

(defstruct (sem-newtype-type (:print-function print-sem-compact))
  term
  env
  global-env
  nominal-id
  underlying
  source
  span)

(defstruct sem-multiplicity-type
  multiplicity
  type
  term
  source
  span)

(defun unwrap-semantic-multiplicity (value)
  (loop while (sem-multiplicity-type-p value)
        do (setf value (sem-multiplicity-type-type value)))
  value)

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

(defstruct (sem-blocked-case (:print-function print-sem-compact))
  term
  scrutinee
  env
  global-env
  span)

(defstruct (sem-cell (:print-function print-sem-compact))
  name
  (state :uninitialized)
  body
  env
  global-env
  value
  (source-global-id nil)
  (source-definition nil)
  span)

(defstruct (sem-lam-group (:print-function print-sem-compact))
  binders
  body
  env
  global-env
  source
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

(defstruct sem-neutral-head
  kind
  value)

(defstruct sem-neutral-app
  arguments)

(defstruct sem-neutral-projection
  key)

(defstruct (sem-neutral (:print-function print-sem-compact))
  head
  spine
  global-env
  source)

(defvar *synthetic-level-counter* 100000000)

(defun allocate-synthetic-levels (count)
  "Reserve COUNT disjoint fresh synthetic de Bruijn levels and return the base level."
  (let ((base *synthetic-level-counter*))
    (incf *synthetic-level-counter* (max 1 count))
    base))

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
  (let ((cell (and (integerp index)
                   (>= index 0)
                   (nthcdr index env))))
    (unless (consp cell)
      (error 'core-eval-error
             :kind :env-index-out-of-range
             :message (format nil "semantic environment index ~S is out of range"
                              index)))
    (car cell)))

(defun semantic-env-extend (env values)
  (revappend values env))

(defun case-branch-env (base-env index-values payload-values)
  (revappend payload-values (revappend index-values base-env)))

(defun case-branch-fresh-values (base-level index-count payload-count)
  (values
   (loop for j from 0 below index-count
         collect (make-sem-neutral-var (+ base-level j)))
   (loop for j from 0 below payload-count
         collect (make-sem-neutral-var
                  (+ base-level index-count j)))))

(defun semantic-env-for-neutrals (levels)
  (mapcar #'make-sem-neutral-var levels))

(defstruct (meta-cell (:print-function print-sem-compact))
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

(defvar *meta-cell-id-sequence* 0)

(defun allocate-meta-cell-id ()
  (incf *meta-cell-id-sequence*))

(defun meta-cell-same-p (left right)
  (and left right
       (eql (meta-cell-id left) (meta-cell-id right))))

(defun meta-cell-solved-p (cell)
  (eq (meta-cell-status cell) :solved))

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
  source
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
  types
  relation
  indices
  term
  source
  span)

(defstruct sem-acc-intro
  types
  relation
  indices
  below
  term
  span)

(defstruct sem-blocked-wf-rec
  evidence
  step
  indices
  term
  span)

(defstruct sem-wf-rec-closure
  below
  step
  (arity 1)
  types
  relation
  indices
  span)

(defun semantic-type-source (value)
  (typecase value
    (sem-universe (sem-universe-source value))
    (sem-pi-group (sem-pi-group-source value))
    (sem-record-type (sem-record-type-source value))
    (sem-choice-type (sem-choice-type-source value))
    (sem-newtype-type (sem-newtype-type-source value))
    (sem-multiplicity-type (sem-multiplicity-type-source value))
    (sem-equal-type (sem-equal-type-source value))
    (sem-acc-type (sem-acc-type-source value))
    (sem-lam-group (sem-lam-group-source value))
    (sem-neutral (sem-neutral-source value))
    (t nil)))

(defun (setf semantic-type-source) (source value)
  (typecase value
    (sem-universe (setf (sem-universe-source value) source))
    (sem-pi-group (setf (sem-pi-group-source value) source))
    (sem-record-type (setf (sem-record-type-source value) source))
    (sem-choice-type (setf (sem-choice-type-source value) source))
    (sem-newtype-type (setf (sem-newtype-type-source value) source))
    (sem-multiplicity-type (setf (sem-multiplicity-type-source value) source))
    (sem-equal-type (setf (sem-equal-type-source value) source))
    (sem-acc-type (setf (sem-acc-type-source value) source))
    (sem-lam-group (setf (sem-lam-group-source value) source))
    (sem-neutral (setf (sem-neutral-source value) source))
    (t source))
  source)

(defun semantic-type-copy-with-source (value source)
  (let ((copy (typecase value
                (sem-universe (copy-sem-universe value))
                (sem-pi-group (copy-sem-pi-group value))
                (sem-record-type (copy-sem-record-type value))
                (sem-choice-type (copy-sem-choice-type value))
                (sem-newtype-type (copy-sem-newtype-type value))
                (sem-multiplicity-type (copy-sem-multiplicity-type value))
                (sem-equal-type (copy-sem-equal-type value))
                (sem-acc-type (copy-sem-acc-type value))
                (sem-lam-group (copy-sem-lam-group value))
                (sem-neutral (copy-sem-neutral value))
                (t nil))))
    (when copy
      (setf (semantic-type-source copy) source))
    (or copy value)))

(defun semantic-type-origin (value)
  (let ((source (semantic-type-source value)))
    (loop for current = source then (sem-type-source-inner current)
          while (and current (sem-type-source-inner current))
          finally (return current))))

(defun sem-type-source-all-arguments (source)
  (loop for node = source then (sem-type-source-inner node)
        while node
        append (loop for group in (sem-type-source-groups node)
                     append group)))

(defun semantic-type-source-arguments (value)
  (let ((source (semantic-type-source value)))
    (if source (sem-type-source-all-arguments source) nil)))

(defun semantic-type-origin-args (value)
  (let ((origin (semantic-type-origin value)))
    (if origin
        (loop for group in (sem-type-source-groups origin)
              append group)
        nil)))

(defun sem-type-source-append-group (source group)
  (when source
    (make-sem-type-source
     :global-id (sem-type-source-global-id source)
     :groups (append (sem-type-source-groups source) (list group))
     :projections (sem-type-source-projections source)
     :expandable-p (sem-type-source-expandable-p source)
     :kind (sem-type-source-kind source)
     :inner (sem-type-source-append-group
             (sem-type-source-inner source) group)
     :span (sem-type-source-span source))))

(defun semantic-type-append-source-arguments (value arguments)
  (let ((source (semantic-type-source value)))
    (if source
        (semantic-type-copy-with-source
         value
         (sem-type-source-append-group source arguments))
        value)))

(defun semantic-type-source-capable-p (value)
  (typecase value
    ((or sem-universe sem-pi-group sem-record-type sem-choice-type
         sem-newtype-type sem-multiplicity-type sem-equal-type
         sem-acc-type sem-lam-group sem-neutral)
     t)
    (t nil)))

(defun semantic-definition-result-type-p (value)
  (typecase value
    ((or sem-universe sem-pi-group sem-record-type sem-choice-type
         sem-newtype-type sem-multiplicity-type sem-equal-type
         sem-acc-type)
     t)
    (t nil)))

(defun semantic-type-attach-source
    (value global-id groups expandable-p &key kind projections span)
  (if (semantic-type-source-capable-p value)
      (let ((source (semantic-type-source value)))
        (semantic-type-copy-with-source
         value
         (make-sem-type-source
          :global-id global-id
          :groups groups
          :projections projections
          :expandable-p expandable-p
          :kind kind
          :inner source
          :span span)))
      value))

(defun sem-type-source-map-groups (source fn)
  (when source
    (make-sem-type-source
     :global-id (sem-type-source-global-id source)
     :groups (mapcar (lambda (group)
                       (mapcar fn group))
                     (sem-type-source-groups source))
     :projections (sem-type-source-projections source)
     :expandable-p (sem-type-source-expandable-p source)
     :kind (sem-type-source-kind source)
     :inner (sem-type-source-map-groups (sem-type-source-inner source) fn)
     :span (sem-type-source-span source))))

(defun semantic-type-map-source-arguments (value fn)
  (let ((source (semantic-type-source value)))
    (if source
        (semantic-type-copy-with-source
         value
         (sem-type-source-map-groups source fn))
        value)))

(defun sem-choice-type-source-global-id (value)
  (let ((origin (semantic-type-origin value)))
    (and origin (sem-type-source-global-id origin))))

(defun sem-choice-type-source-args (value)
  (semantic-type-origin-args value))

(defun sem-newtype-type-source-global-id (value)
  (let ((origin (semantic-type-origin value)))
    (and origin (sem-type-source-global-id origin))))

(defun sem-newtype-type-source-args (value)
  (semantic-type-origin-args value))

(defun print-sem-compact (object stream depth)
  (declare (ignore depth))
  (print-unreadable-object (object stream :type t :identity t)
    (typecase object
      (sem-neutral
       (let ((head (sem-neutral-head object)))
         (when head
           (format stream "~S ~S"
                   (sem-neutral-head-kind head)
                   (sem-neutral-head-value head)))))
      (sem-cell
       (format stream "~S ~S"
               (sem-cell-name object)
               (sem-cell-state object)))
      (meta-cell
       (format stream "?~A ~S"
               (meta-cell-id object)
               (meta-cell-status object)))
      (sem-choice-type
       (when (sem-choice-type-nominal-id object)
         (format stream "~S" (sem-choice-type-nominal-id object))))
      (sem-newtype-type
       (when (sem-newtype-type-nominal-id object)
         (format stream "~S" (sem-newtype-type-nominal-id object)))))))
