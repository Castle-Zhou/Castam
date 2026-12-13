(in-package #:castam)

(defstruct core-var
  index
  span)

(defstruct core-global
  id
  span)

(defstruct core-universe
  level
  span)

(defstruct core-binder
  name
  type
  (multiplicity :default)
  (visibility :explicit)
  (relevance :runtime)
  span)

(defstruct core-field
  name
  type
  span)

(defstruct core-pi-group
  binders
  result
  total-p
  span)

(defstruct core-lam-group
  binders
  body
  span)

(defstruct core-app-group
  function
  arguments
  span)

(defstruct core-record-type
  fields
  span)

(defstruct core-record-entry
  name
  value
  span)

(defstruct core-record-value
  entries
  span)

(defstruct core-projection
  object
  key
  span)

(defstruct core-let
  binder
  value
  body
  span)

(define-condition core-syntax-error (error)
  ((message :initarg :message :reader core-syntax-error-message))
  (:report (lambda (condition stream)
             (write-string (core-syntax-error-message condition) stream))))
