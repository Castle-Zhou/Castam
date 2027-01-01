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

(defstruct rt-mut-array
  (data #()))

(defstruct rt-read-slice
  (data #()))

(defstruct rt-mut-slice
  (data #())
  (offset 0)
  (len 0))

(defstruct rt-simd
  kind
  (lanes #()))

(defstruct rt-mask
  (width 0)
  (bits 0))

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

(defstruct rt-atomic-bool
  (value nil))

(defstruct rt-atomic-u64
  (value 0))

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

(defstruct rt-nat
  (value 0))

(defstruct rt-fin
  (value 0))

(defparameter *rt-nat-cache-limit* 1024)

(defparameter *rt-nat-cache*
  (let ((vec (make-array 1024)))
    (dotimes (i 1024 vec)
      (setf (aref vec i) (make-rt-nat :value i)))))

(defparameter *rt-fin-cache*
  (let ((vec (make-array 1024)))
    (dotimes (i 1024 vec)
      (setf (aref vec i) (make-rt-fin :value i)))))

(defun make-rt-nat-value (n)
  (if (and (integerp n) (<= 0 n) (< n *rt-nat-cache-limit*))
      (aref *rt-nat-cache* n)
      (make-rt-nat :value n)))

(defun make-rt-fin-value (n)
  (if (and (integerp n) (<= 0 n) (< n *rt-nat-cache-limit*))
      (aref *rt-fin-cache* n)
      (make-rt-fin :value n)))

(defstruct rt-fast-fn
  name
  arity
  handler)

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
