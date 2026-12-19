(in-package #:castam)

(defstruct rt-integer
  value)

(defstruct rt-float
  value)

(defstruct rt-string
  value)

(defstruct rt-boolean
  value)

(defstruct rt-record
  slots)

(defstruct rt-array
  (elements #()))

(defstruct rt-seed
  state)

(defstruct rt-closure
  params
  body
  env)

(defstruct rt-constructor
  tag
  name
  unique-id
  slots)

(defstruct rt-cell
  name
  (state :uninitialized)
  body
  env
  program
  value
  span)

(defstruct rt-primitive
  name
  arity
  (arguments nil))

(defstruct rt-foreign
  id
  binding)

(defstruct rt-wf-rec
  step
  span)

(defstruct rt-io-witness)

(defstruct rt-handle
  token
  representation
  state
  exit-code)
