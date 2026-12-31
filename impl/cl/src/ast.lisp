(in-package #:castam)

;;; expressions and structures

;; the ctm file
(defstruct surface-program
  items
  span
  documentation)

;; parser recovery placeholder
(defstruct surface-error
  message
  span)

;; conbination structure
(defstruct surface-combination
  keys
  span)

;; record spread update expression: { ...base, k = v }
(defstruct surface-record-update
  base
  updates
  span)

;; combination type expression
(defstruct surface-combination-type
  keys
  span)

;; newtype
(defstruct surface-newtype
  type
  span)

;; combination key projection
(defstruct surface-projection
  object
  key
  key-span
  span)

;; simple conbination's binding
(defstruct surface-binding
  name
  annotation
  value
  recursive-p
  span
  documentation)

;; conbination's key's signature
(defstruct surface-signature
  name
  annotation
  span
  documentation)

;; multiplicity
(defstruct surface-multiplicity
  kind
  type
  span)

;; total
(defstruct surface-total
  type
  span)

;; choice type definition
(defstruct surface-choice
  constructors
  span)

;; choice type constructor
(defstruct surface-constructor
  name
  payload-types
  (payload-names nil)
  (payload-name-spans nil)
  (proof-types nil)
  unique-p
  span
  documentation)

;; literal
(defstruct surface-literal
  kind
  lexeme
  value
  span)

;; variable name
(defstruct surface-variable
  name
  span)

;; function type expression
(defstruct surface-function-type
  implicit-parameters
  implicit-constraints
  parameters
  result
  span)

;; lambda function
(defstruct surface-lambda
  implicit-parameters
  implicit-constraints
  parameters
  result-annotation
  body
  span
  grouped-body-p)

;; underline function(section)
(defstruct surface-section
  body
  span)

;; function's parameter
(defstruct surface-parameter
  name
  annotation
  span)

(defstruct surface-pattern-parameter
  pattern
  annotation
  span)

;; function's application
(defstruct surface-application
  function
  arguments
  span)

;; sequential equality rewrite block
(defstruct surface-rewrite-block
  steps
  final
  span)

(defun surface-rewrite-block-items (node)
  (append (surface-rewrite-block-steps node)
          (list (surface-rewrite-block-final node))))

;; function's implicit application
(defstruct surface-implicit-application
  function
  arguments
  span)

;; prefix operators
(defstruct surface-prefix
  operator
  operator-span
  operand
  span)

;; infix operators
(defstruct surface-infix
  operator
  operator-span
  left
  right
  span)

;; as expression
(defstruct surface-as
  expression
  type
  span)

;; if-then-else expressions
(defstruct surface-if
  condition
  then-branch
  else-branch
  span)

;; array/sequence literal
(defstruct surface-sequence
  elements
  (tail nil)
  span)

;;; patterns

;; variable pattern
(defstruct surface-variable-pattern
  name
  span)

;; wildcard pattern
(defstruct surface-wildcard-pattern
  span)

;; constructor pattern
(defstruct surface-constructor-pattern
  name
  arguments
  (proof-arguments nil)
  span)

;; named pattern
(defstruct surface-named-pattern
  name
  pattern
  span)

;; record pattern entry
(defstruct surface-record-pattern-entry
  key
  pattern
  span)

;; record pattern
(defstruct surface-record-pattern
  entries
  span)

;; open pattern
(defstruct surface-open-pattern
  name
  span)

;; literal pattern: 'a', "let", 0, -1
(defstruct surface-literal-pattern
  kind
  value
  lexeme
  span)

;; range pattern: 'a'..'z', 0..9, ..1, 2..
(defstruct surface-range-pattern
  kind
  start
  end
  span)

;; or-pattern: p1 | p2 | ...
(defstruct surface-or-pattern
  alternatives
  span)

;; list/vect pattern: @[], @[a, b], @[a, ...rest]
(defstruct surface-list-pattern
  elements
  (tail nil)
  span)

;; pattern binding
(defstruct surface-pattern-binding
  pattern
  value
  span
  documentation)

;;; branches

;; branches
(defstruct surface-branches
  branches
  span
  block-p)

;; match expression
(defstruct surface-match
  scrutinees
  branches
  span)

;; do block token name
(defstruct surface-do-token
  name
  span)

;; do block
(defstruct surface-do
  tokens
  body
  span)

;; let expression
(defstruct surface-let
  pattern
  (type-annotation nil)
  value
  else-branch
  body
  span
  threaded-p
  else-handler-p)

;; where expression
(defstruct surface-where
  kind
  target
  body
  span)

;; hole
(defstruct surface-hole
  name
  span)

;; impossible branch
(defstruct surface-impossible
  span)

;;; modules

;; interface expression
(defstruct surface-interface
  parameters
  constraints
  body
  span)

;; impl expression
(defstruct surface-impl
  implicit-parameters
  implicit-constraints
  body
  span)

;; instance binding
(defstruct surface-instance-binding
  head
  implementation
  span
  documentation)

;; mutual definition block
(defstruct surface-mutual
  items
  span)
;; import expression
(defstruct surface-import
  path
  span
  documentation)

;; import impl declaration
(defstruct surface-import-impl
  path
  span
  documentation)

;; oracle declaration (`Name: Type = oracle` or separated `Name = oracle`)
(defstruct surface-oracle
  name
  annotation
  (separated-p nil)
  span
  documentation)

;; export declaration
(defstruct surface-export
  value
  span
  documentation)

;; export impl re-export declaration (`export impl "path"`)
(defstruct surface-export-impl
  path
  span
  documentation)

;; top-level proof clause inside proof fnName = { ... }
(defstruct surface-proof-clause
  kind
  label-span
  result-name
  result-name-span
  proposition
  value
  span)

;; top-level proof block: proof fnName = { ... } [where { ... }]
(defstruct surface-proof-block
  target-name
  target-span
  clauses
  where-items
  span
  documentation)

;;; debugger

(defun surface-ast->s-expression (node)
  "convert a surface ast node to s-expression list"
  (etypecase node
    (surface-program
     `(:program
       ,@(mapcar #'surface-ast->s-expression
                 (surface-program-items node))))
    (surface-error
     `(:error ,(surface-error-message node)))
    (surface-combination
     `(:combination
       ,@(mapcar #'surface-ast->s-expression
                 (surface-combination-keys node))))
    (surface-record-update
     `(:record-update
       ,(surface-ast->s-expression
         (surface-record-update-base node))
       ,(mapcar #'surface-ast->s-expression
                (surface-record-update-updates node))))
    (surface-combination-type
     `(:combination-type
       ,@(mapcar #'surface-ast->s-expression
                 (surface-combination-type-keys node))))
    (surface-newtype
     `(:newtype
       ,(surface-ast->s-expression
         (surface-newtype-type node))))
    (surface-projection
     `(:projection
       ,(surface-ast->s-expression
         (surface-projection-object node))
       ,(surface-projection-key node)))
    (surface-binding
     `(,(if (surface-binding-recursive-p node)
            :recursive-binding
            :binding)
       ,(surface-binding-name node)
       ,(when (surface-binding-annotation node)
          (surface-ast->s-expression
           (surface-binding-annotation node)))
       ,(surface-ast->s-expression
         (surface-binding-value node))))
    (surface-signature
     `(:signature
       ,(surface-signature-name node)
       ,(surface-ast->s-expression
         (surface-signature-annotation node))))
    (surface-multiplicity
     `(:multiplicity
       ,(surface-multiplicity-kind node)
       ,(surface-ast->s-expression
         (surface-multiplicity-type node))))
    (surface-total
     `(:total
       ,(surface-ast->s-expression
         (surface-total-type node))))
    (surface-choice
     `(:choice
       ,@(mapcar #'surface-ast->s-expression
                 (surface-choice-constructors node))))
    (surface-constructor
     `(,(if (surface-constructor-unique-p node)
            :unique-constructor
            :constructor)
       ,(surface-constructor-name node)
       ,@(mapcar #'surface-ast->s-expression
                 (surface-constructor-payload-types node))
       ,@(when (surface-constructor-proof-types node)
           (list (cons :proof
                       (mapcar #'surface-ast->s-expression
                               (surface-constructor-proof-types node)))))))
    (surface-literal
     `(:literal
       ,(surface-literal-kind node)
       ,(surface-literal-lexeme node)))
    (surface-variable
     `(:variable
       ,(surface-variable-name node)))
    (surface-function-type
     `(:function-type
       ,(mapcar #'surface-ast->s-expression
                (surface-function-type-implicit-parameters node))
       ,(mapcar #'surface-ast->s-expression
                (surface-function-type-implicit-constraints node))
       ,(mapcar #'surface-ast->s-expression
                (surface-function-type-parameters node))
       ,(surface-ast->s-expression
         (surface-function-type-result node))))
    (surface-lambda
     `(:lambda
          ,(mapcar #'surface-ast->s-expression
            (surface-lambda-implicit-parameters node))
        ,(mapcar #'surface-ast->s-expression
                 (surface-lambda-implicit-constraints node))
        ,(mapcar #'surface-ast->s-expression
                 (surface-lambda-parameters node))
        ,(when (surface-lambda-result-annotation node)
           (surface-ast->s-expression
            (surface-lambda-result-annotation node)))
        ,(surface-ast->s-expression
          (surface-lambda-body node))))
    (surface-section
     `(:section
       ,(surface-ast->s-expression
         (surface-section-body node))))
    (surface-parameter
     `(:parameter
       ,(surface-parameter-name node)
       ,(when (surface-parameter-annotation node)
          (surface-ast->s-expression
           (surface-parameter-annotation node)))))
    (surface-pattern-parameter
     `(:pattern-parameter
       ,(surface-ast->s-expression
         (surface-pattern-parameter-pattern node))
       ,(when (surface-pattern-parameter-annotation node)
          (surface-ast->s-expression
           (surface-pattern-parameter-annotation node)))))
    (surface-application
     `(:application
       ,(surface-ast->s-expression
         (surface-application-function node))
       ,@(mapcar #'surface-ast->s-expression
                 (surface-application-arguments node))))
    (surface-rewrite-block
     `(:rewrite-block
       ,@(mapcar #'surface-ast->s-expression
                 (surface-rewrite-block-items node))))
    (surface-implicit-application
     `(:implicit-application
       ,(surface-ast->s-expression
         (surface-implicit-application-function node))
       ,@(mapcar #'surface-ast->s-expression
                 (surface-implicit-application-arguments node))))
    (surface-prefix
     `(:prefix
       ,(surface-prefix-operator node)
       ,(surface-ast->s-expression
         (surface-prefix-operand node))))
    (surface-infix
     `(:infix
       ,(surface-infix-operator node)
       ,(surface-ast->s-expression
         (surface-infix-left node))
       ,(surface-ast->s-expression
         (surface-infix-right node))))
    (surface-as
     `(:as
       ,(surface-ast->s-expression
         (surface-as-expression node))
       ,(surface-ast->s-expression
         (surface-as-type node))))
    (surface-if
     `(:if
       ,(surface-ast->s-expression
         (surface-if-condition node))
       ,(surface-ast->s-expression
         (surface-if-then-branch node))
       ,(surface-ast->s-expression
         (surface-if-else-branch node))))
    (surface-sequence
     `(:sequence
       ,@(mapcar #'surface-ast->s-expression
                 (surface-sequence-elements node))
       ,@(when (surface-sequence-tail node)
           (list (list :tail
                       (surface-ast->s-expression
                        (surface-sequence-tail node)))))))
    ;; pattern
    (surface-variable-pattern
     `(:variable-pattern ,(surface-variable-pattern-name node)))
    (surface-wildcard-pattern
     '(:wildcard-pattern))
    (surface-literal-pattern
     `(:literal-pattern
       ,(surface-literal-pattern-kind node)
       ,(surface-literal-pattern-lexeme node)))
    (surface-range-pattern
     `(:range-pattern
       ,(surface-range-pattern-kind node)
       ,(when (surface-range-pattern-start node)
          (surface-ast->s-expression (surface-range-pattern-start node)))
       ,(when (surface-range-pattern-end node)
          (surface-ast->s-expression (surface-range-pattern-end node)))))
    (surface-or-pattern
     `(:or-pattern
       ,@(mapcar #'surface-ast->s-expression
                 (surface-or-pattern-alternatives node))))
    (surface-list-pattern
     `(:list-pattern
       ,@(mapcar #'surface-ast->s-expression
                 (surface-list-pattern-elements node))
       ,@(when (surface-list-pattern-tail node)
           (list (list :tail
                       (surface-ast->s-expression
                        (surface-list-pattern-tail node)))))))
    (surface-constructor-pattern
     `(:constructor-pattern
       ,(surface-constructor-pattern-name node)
       ,@(mapcar #'surface-ast->s-expression
                 (surface-constructor-pattern-arguments node))
       ,@(when (surface-constructor-pattern-proof-arguments node)
           (list (cons :proof
                       (mapcar #'surface-ast->s-expression
                               (surface-constructor-pattern-proof-arguments node)))))))
    (surface-named-pattern
     `(:named-pattern
       ,(surface-named-pattern-name node)
       ,(surface-ast->s-expression
         (surface-named-pattern-pattern node))))
    (surface-record-pattern
     `(:record-pattern
       ,@(mapcar #'surface-ast->s-expression
                 (surface-record-pattern-entries node))))
    (surface-record-pattern-entry
     `(:record-pattern-entry
       ,(surface-record-pattern-entry-key node)
       ,(surface-ast->s-expression
         (surface-record-pattern-entry-pattern node))))
    (surface-open-pattern
     `(:open-pattern ,(surface-open-pattern-name node)))
    (surface-pattern-binding
     `(:pattern-binding
       ,(surface-ast->s-expression
         (surface-pattern-binding-pattern node))
       ,(surface-ast->s-expression
         (surface-pattern-binding-value node))))
    ;; branches
    (surface-branches
     `(:branches
       ,@(mapcar #'surface-ast->s-expression
                 (surface-branches-branches node))))
    (surface-match
     `(:match
       ,(mapcar #'surface-ast->s-expression
                (surface-match-scrutinees node))
       ,(mapcar #'surface-ast->s-expression
                (surface-match-branches node))))
    (surface-do
     `(:do
       ,(mapcar (lambda (token)
                  `(:token ,(surface-do-token-name token)))
                (surface-do-tokens node))
       ,(surface-ast->s-expression (surface-do-body node))))
    (surface-let
     (let ((tag (if (surface-let-threaded-p node) :let! :let))
           (pattern (surface-ast->s-expression (surface-let-pattern node)))
           (annotation (surface-let-type-annotation node))
           (value (when (surface-let-value node)
                    (surface-ast->s-expression (surface-let-value node))))
           (else (when (surface-let-else-branch node)
                   (if (surface-let-else-handler-p node)
                       `(:else! ,(surface-ast->s-expression
                                  (surface-let-else-branch node)))
                       (surface-ast->s-expression
                        (surface-let-else-branch node)))))
           (body (surface-ast->s-expression (surface-let-body node))))
       (if annotation
           `(,tag ,pattern (:annotation ,(surface-ast->s-expression annotation))
                  ,value ,else ,body)
           `(,tag ,pattern ,value ,else ,body))))
    (surface-where
     `(:where ,(surface-where-kind node)
       ,(surface-ast->s-expression (surface-where-target node))
       ,(surface-ast->s-expression (surface-where-body node))))
    (surface-hole
     (if (surface-hole-name node)
         `(:hole ,(surface-hole-name node))
         '(:hole)))
    (surface-impossible
     '(:impossible))
    ;; modules
    (surface-interface
     `(:interface
       ,(mapcar #'surface-ast->s-expression
                (surface-interface-parameters node))
       ,(mapcar #'surface-ast->s-expression
                (surface-interface-constraints node))
       ,(surface-ast->s-expression (surface-interface-body node))))
    (surface-impl
     `(:impl
       ,(mapcar #'surface-ast->s-expression
                (surface-impl-implicit-parameters node))
       ,(mapcar #'surface-ast->s-expression
                (surface-impl-implicit-constraints node))
       ,(surface-ast->s-expression (surface-impl-body node))))
    (surface-instance-binding
     `(:instance-binding
       ,(surface-ast->s-expression (surface-instance-binding-head node))
       ,(surface-ast->s-expression
         (surface-instance-binding-implementation node))))
    (surface-mutual
     `(:mutual
       ,@(mapcar #'surface-ast->s-expression
                 (surface-mutual-items node))))
    (surface-import
     `(:import ,(surface-import-path node)))
    (surface-import-impl
     `(:import-impl ,(surface-import-impl-path node)))
    (surface-oracle
     `(:oracle
       ,(surface-oracle-name node)
       ,(when (surface-oracle-annotation node)
          (surface-ast->s-expression (surface-oracle-annotation node)))))
    (surface-export
     `(:export
       ,(surface-ast->s-expression (surface-export-value node))))
    (surface-export-impl
     `(:export-impl ,(surface-export-impl-path node)))
    (surface-proof-clause
     `(:proof-clause
       ,(surface-proof-clause-kind node)
       ,@(when (surface-proof-clause-result-name node)
           (list :result (surface-proof-clause-result-name node)))
       ,@(when (surface-proof-clause-proposition node)
           (list (surface-ast->s-expression
                  (surface-proof-clause-proposition node))))
       ,@(when (surface-proof-clause-value node)
           (list := (surface-ast->s-expression
                     (surface-proof-clause-value node))))))
    (surface-proof-block
     `(:proof-block
       ,(surface-proof-block-target-name node)
       ,(mapcar #'surface-ast->s-expression
                (surface-proof-block-clauses node))
       ,@(when (surface-proof-block-where-items node)
           (list (cons :where
                       (mapcar #'surface-ast->s-expression
                               (surface-proof-block-where-items node)))))))
    ))
