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

(defstruct rt-closure
  params
  body
  env)
