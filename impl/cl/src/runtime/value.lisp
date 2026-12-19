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

(defstruct rt-actor-state
  id
  handler
  state
  io
  (stopped nil))

(defstruct rt-actor-handle
  actor)

(defstruct rt-join-handle
  actor
  (consumed nil))

(defstruct rt-channel
  capacity
  (buffer nil)
  (tx-closed nil)
  (rx-closed nil))

(defstruct rt-sender
  channel)

(defstruct rt-receiver
  channel)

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
