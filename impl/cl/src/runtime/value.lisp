(in-package #:castam)

(defstruct rt-integer
  value)

(defstruct rt-float
  value)

(defstruct rt-string
  value)

(defstruct rt-char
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
  (spawn-span nil)
  (spawn-module nil)
  (stopped nil)
  (stopping nil)
  (mailbox nil)
  (mailbox-capacity 1)
  (busy nil)
  (waiting-senders nil)
  (waiting-joiners nil))

(defstruct rt-actor-send-wait
  task
  message
  io)

(defstruct rt-actor-join-wait
  task
  join
  io)

(defstruct rt-actor-handle
  actor)

(defstruct rt-join-handle
  actor
  (consumed nil))

(defstruct rt-channel
  capacity
  (buffer nil)
  (tx-closed nil)
  (rx-closed nil)
  (waiting-senders nil)
  (waiting-receivers nil))

(defstruct rt-channel-send-wait
  task
  sender
  message
  io)

(defstruct rt-channel-recv-wait
  task
  receiver
  io)

(defstruct rt-sender
  channel)

(defstruct rt-receiver
  channel)

(defstruct rt-closure
  params
  body
  env
  (name nil)
  (module nil)
  (wf-step-p nil)
  (implicit-wrapper-p nil))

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
  (arity 1)
  span
  (name nil)
  (module nil))

(defstruct rt-io-witness)

(defstruct rt-handle
  token
  representation
  state
  exit-code)

(defstruct rt-reader
  stream
  (standard-p nil)
  (closed nil))

(defstruct rt-writer
  stream
  (standard-p nil)
  (closed nil))
