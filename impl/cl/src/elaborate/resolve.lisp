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
  (list (cons "Int" "std:Int")
        (cons "Float" "std:Float")
        (cons "String" "std:String")
        (cons "Bool" *bool-type-id*)
        (cons "Nat" "std:Nat")
        (cons "Void" "std:Void")
        (cons "Unit" "std:Unit")
        (cons "IO" "std:IO")
        (cons "World" "std:World")
        (cons "OSState" "std:OSState")
        (cons "Maybe" "std:Maybe")))

(defparameter *builtin-value-names* nil)

(defparameter *builtin-oracle-names*
  '(("eqInt" . "std:eqInt")
    ("ltInt" . "std:ltInt")
    ("addInt" . "std:addInt")
    ("mulInt" . "std:mulInt")
    ("negInt" . "std:negInt")
    ("divInt" . "std:divInt")
    ("eqFloat" . "std:eqFloat")
    ("ltFloat" . "std:ltFloat")
    ("addFloat" . "std:addFloat")
    ("mulFloat" . "std:mulFloat")
    ("negFloat" . "std:negFloat")
    ("divFloat" . "std:divFloat")
    ("floatFromInt" . "std:floatFromInt")
    ("eqString" . "std:eqString")
    ("ltString" . "std:ltString")
    ("concatString" . "std:concatString")
    ("eqBool" . "std:eqBool")
    ("showInt" . "std:showInt")
    ("showFloat" . "std:showFloat")
    ("showBool" . "std:showBool")
    ("os.print" . "std:os.print")
    ("os.readLine" . "std:os.readLine")
    ("os.randomInt" . "std:os.randomInt")
    ("os.start" . "std:os.start")
    ("os.exit" . "std:os.exit")
    ("os.exitFailure" . "std:os.exitFailure")))

(defparameter *reserved-surface-names*
  (list "Int" "Float" "String" "Bool" "Nat" "Void" "Unit" "IO" "World"
        "OSState" "Type"
        *true-constructor-name* *false-constructor-name*
        "Z" "S" "Equal" *refl-constructor-name* "rewrite"
        "Acc" *acc-intro-constructor-name* "wfRec"))

(defstruct unique-constructor-entry
  name
  choice-id
  unique-id)

(defun initial-unique-constructors ()
  (list (make-unique-constructor-entry
         :name *true-constructor-name*
         :choice-id *bool-type-id*
         :unique-id *true-constructor-unique-id*)
        (make-unique-constructor-entry
         :name *false-constructor-name*
         :choice-id *bool-type-id*
         :unique-id *false-constructor-unique-id*)
        (make-unique-constructor-entry
         :name "Z" :choice-id "std:Nat" :unique-id "std:Nat:ctor:Z")
        (make-unique-constructor-entry
         :name "S" :choice-id "std:Nat" :unique-id "std:Nat:ctor:S")))

(defstruct module-interface
  name
  path
  export-core
  export-type
  (exports nil)
  (interfaces nil)
  (instances nil)
  (unique-constructors nil)
  (namespaces nil)
  (ffi-manifest nil))

(defun module-fail (code message &key span details)
  (error 'castam-elaboration-error
         :diagnostic
         (make-diagnostic
          :phase :module
          :code code
          :message message
          :span span
          :details details)))

(defparameter *prelude-effect-oracle-names*
  '("spawn" "actorSend" "actorStop" "actorJoin"
    "channel" "channelSend" "channelRecv"))

(defparameter *prelude-unrestricted-oracle-names*
  '("Actor"))

(defstruct elaboration-state
  module-name
  (global-env nil)
  (module-imports nil)
  (names nil)
  (definitions nil)
  (pattern-counter 0)
  (choice-counter 0)
  (meta-counter 0)
  (metavariables nil)
  (constraints nil)
  (constraint-counter 0)
  (meta-level-counter 1000000)
  (interfaces nil)
  (instances nil)
  (impl-imports nil)
  (instance-counter 0)
  (namespaces nil)
  (unique-constructors (initial-unique-constructors)))

(defun lookup-unique-constructor (state name)
  (find name (elaboration-state-unique-constructors state)
        :key #'unique-constructor-entry-name
        :test #'string=))

(defun register-unique-constructor (state name choice-id unique-id)
  (when (lookup-unique-constructor state name)
    (elaborate-fail :duplicate-constructor
                    (format nil
                            "duplicate global unique constructor ~S"
                            name)
                    nil
                    :details (list :name name)))
  (push (make-unique-constructor-entry
         :name name :choice-id choice-id :unique-id unique-id)
        (elaboration-state-unique-constructors state))
  (lookup-unique-constructor state name))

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

(defun surface-pattern-bound-names (pattern)
  (cond
    ((null pattern)
     nil)
    ((surface-variable-pattern-p pattern)
     (list (surface-variable-pattern-name pattern)))
    ((surface-wildcard-pattern-p pattern)
     nil)
    ((surface-constructor-pattern-p pattern)
     (mapcan #'surface-pattern-bound-names
             (surface-constructor-pattern-arguments pattern)))
    ((surface-named-pattern-p pattern)
     (cons (surface-named-pattern-name pattern)
           (surface-pattern-bound-names
            (surface-named-pattern-pattern pattern))))
    ((surface-record-pattern-p pattern)
     (mapcan (lambda (entry)
               (surface-pattern-bound-names
                (surface-record-pattern-entry-pattern entry)))
             (surface-record-pattern-entries pattern)))
    ((surface-open-pattern-p pattern)
     (let ((name (surface-open-pattern-name pattern)))
       (when name
         (list name))))
    (t nil)))
