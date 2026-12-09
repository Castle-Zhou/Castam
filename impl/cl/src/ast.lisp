(in-package #:castam)

(defstruct span
  start-line
  start-column
  end-line
  end-column)

;;; expressions and structures

;; the ctm file
(defstruct surface-program
  items
  span)

;; conbination structure
(defstruct surface-combination
  fields
  span)

;; combination type expression
(defstruct surface-combination-type
  fields
  span)

;; newtype
(defstruct surface-newtype
  type
  span)

;; combination key projection
(defstruct surface-projection
  object
  key
  span)

;; simple conbination's binding
(defstruct surface-binding
  name
  annotation
  value
  recursive-p
  span)

;; conbination's key's signature
(defstruct surface-signature
  name
  annotation
  span)

;; multiplicity
(defstruct surface-multiplicity
  kind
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
  unique-p
  span)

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
  parameters
  result
  span)

;; lambda function
(defstruct surface-lambda
  implicit-parameters
  parameters
  result-annotation
  body
  span)

;; underline function(section)
(defstruct surface-section
  body
  span)

;; function's parameter
(defstruct surface-parameter
  name
  annotation
  constraints
  span)

;; function's application
(defstruct surface-application
  function
  arguments
  span)

;; function's implicit application
(defstruct surface-implicit-application
  function
  arguments
  span)

;; prefix operators
(defstruct surface-prefix
  operator
  operand
  span)

;; infix operators
(defstruct surface-infix
  operator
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
  span)

;;; patterns

;; surface-variable-pattern
;; surface-wildcard-pattern
;; surface-constructor-pattern
;; surface-record-pattern
;; surface-named-pattern
;; surface-open-pattern

;;; branches

;; surface-branches
;; surface-let
;; surface-where
;; surface-hole
;; surface-impossible

;;; modules

;; surface-interface
;; surface-impl
;; surface-namespace
;; surface-mutual
;; surface-import
;; surface-import-impl
;; surface-export
;; surface-export-impl
