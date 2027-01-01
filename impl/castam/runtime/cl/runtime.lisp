(defpackage #:cir-prog
  (:use #:cl))

(defpackage #:cir-rt
  (:use #:cl)
  (:export
   ;; Constants and dynamic state
   #:+unit+
   #:+empty-slots+
   #:+io+
   #:+none+
   #:+nil+
   #:*semantics-versions*
   #:*string-semantics*
   #:*float-semantics*
   #:*seed-semantics*
   #:*cli-args*
   #:*override-cli-args*
   #:*exit-code*
   #:*in-test-mode*
   #:*oracle-dispatch-table*
   ;; Error condition
   #:cir-runtime-error
   #:cir-runtime-error-message
   ;; Core runtime structs and accessors
   #:cir-array
   #:make-cir-array
   #:cir-array-p
   #:cir-array-data
   #:cir-mut-array
   #:make-cir-mut-array
   #:cir-mut-array-p
   #:cir-mut-array-data
   #:cir-read-slice
   #:make-cir-read-slice
   #:cir-read-slice-p
   #:cir-read-slice-data
   #:cir-mut-slice
   #:make-cir-mut-slice
   #:cir-mut-slice-p
   #:cir-mut-slice-data
   #:cir-mut-slice-offset
   #:cir-mut-slice-len
   #:cir-simd
   #:make-cir-simd
   #:cir-simd-p
   #:cir-simd-kind
   #:cir-simd-lanes
   #:cir-mask
   #:make-cir-mask
   #:cir-mask-p
   #:cir-mask-width
   #:cir-mask-bits
   #:cir-ctor
   #:make-ctor
   #:cir-ctor-p
   #:ctor-tag
   #:ctor-name
   #:ctor-unique-id
   #:ctor-slots
   #:cir-seed
   #:make-cir-seed
   #:cir-seed-p
   #:cir-seed-state
   #:cir-world
   #:make-cir-world
   #:cir-world-p
   #:cir-world-state
   #:cir-io
   #:make-cir-io
   #:cir-io-p
   #:cir-reader
   #:make-cir-reader
   #:cir-reader-p
   #:cir-reader-stream
   #:cir-reader-standard-p
   #:cir-reader-closed-p
   #:cir-writer
   #:make-cir-writer
   #:cir-writer-p
   #:cir-writer-stream
   #:cir-writer-standard-p
   #:cir-writer-closed-p
   #:cir-atomic-bool
   #:make-cir-atomic-bool
   #:cir-atomic-bool-p
   #:cir-atomic-bool-value
   #:cir-atomic-u64
   #:make-cir-atomic-u64
   #:cir-atomic-u64-p
   #:cir-atomic-u64-value
   #:cir-global-cell
   #:make-global-cell
   #:cir-global-cell-p
   #:force-global
   ;; Runtime helpers
   #:bits->float
   #:codes->string
   #:ctor-matches-p
   #:release
   #:match-failure
   #:runtime-error
   #:unsupported-foreign
   #:format-value
   #:default-cli-args
   #:run-entry
   #:call-oracle
   #:make-oracle-closure
   ;; Pure oracles (356)
   #:op-vec16u8Splat #:op-vec16u8FromArray #:op-vec16u8LoadRead
   #:op-vec16u8LaneAt #:op-vec16u8WithLane
   #:op-vec16u8CmpEq #:op-vec16u8CmpLt
   #:op-vec16u8BitAnd #:op-vec16u8BitOr #:op-vec16u8BitXor #:op-vec16u8Select
   #:op-mask16ToBitmask #:op-mask16Any #:op-mask16All
   #:op-vec4f32Splat #:op-vec4f32From4 #:op-vec4f32LaneAt #:op-vec4f32WithLane
   #:op-vec4f32Add #:op-vec4f32Sub #:op-vec4f32Mul #:op-vec4f32Div
   #:op-vec4f32Sqrt #:op-vec4f32Abs #:op-vec4f32Neg
   #:op-vec4f32Min #:op-vec4f32Max #:op-vec4f32Fma #:op-vec4f32ReduceAdd
   #:op-vec4f32CmpEq #:op-vec4f32CmpLt #:op-vec4f32CmpLe #:op-vec4f32Select
   #:op-mask4ToBitmask #:op-mask4Any #:op-mask4All
   #:op-vec2f64Splat #:op-vec2f64From2 #:op-vec2f64LaneAt #:op-vec2f64WithLane
   #:op-vec2f64Add #:op-vec2f64Sub #:op-vec2f64Mul #:op-vec2f64Div
   #:op-vec2f64Sqrt #:op-vec2f64Abs #:op-vec2f64Neg
   #:op-vec2f64Min #:op-vec2f64Max #:op-vec2f64Fma #:op-vec2f64ReduceAdd
   #:op-vec2f64CmpEq #:op-vec2f64CmpLt #:op-vec2f64CmpLe #:op-vec2f64Select
   #:op-mask2ToBitmask #:op-mask2Any #:op-mask2All
   #:op-vec4i32Splat #:op-vec4i32From4 #:op-vec4i32LaneAt #:op-vec4i32WithLane
   #:op-vec4i32Add #:op-vec4i32Sub #:op-vec4i32Mul
   #:op-vec4i32BitAnd #:op-vec4i32BitOr #:op-vec4i32BitXor
   #:op-vec4i32CmpEq #:op-vec4i32CmpLt #:op-vec4i32Select #:op-vec4i32ReduceAdd
   #:op-vec4u32Splat #:op-vec4u32From4 #:op-vec4u32LaneAt #:op-vec4u32WithLane
   #:op-vec4u32Add #:op-vec4u32Sub #:op-vec4u32Mul
   #:op-vec4u32BitAnd #:op-vec4u32BitOr #:op-vec4u32BitXor
   #:op-vec4u32CmpEq #:op-vec4u32CmpLt #:op-vec4u32Select #:op-vec4u32ReduceAdd
   #:op-bitAndInt8 #:op-bitOrInt8 #:op-bitXorInt8 #:op-bitNotInt8
   #:op-shlInt8 #:op-shrInt8 #:op-sarInt8 #:op-rotlInt8 #:op-rotrInt8
   #:op-popcountInt8 #:op-clzInt8 #:op-ctzInt8
   #:op-bitAndInt16 #:op-bitOrInt16 #:op-bitXorInt16 #:op-bitNotInt16
   #:op-shlInt16 #:op-shrInt16 #:op-sarInt16 #:op-rotlInt16 #:op-rotrInt16
   #:op-popcountInt16 #:op-clzInt16 #:op-ctzInt16
   #:op-bitAndInt32 #:op-bitOrInt32 #:op-bitXorInt32 #:op-bitNotInt32
   #:op-shlInt32 #:op-shrInt32 #:op-sarInt32 #:op-rotlInt32 #:op-rotrInt32
   #:op-popcountInt32 #:op-clzInt32 #:op-ctzInt32
   #:op-bitAndInt64 #:op-bitOrInt64 #:op-bitXorInt64 #:op-bitNotInt64
   #:op-shlInt64 #:op-shrInt64 #:op-sarInt64 #:op-rotlInt64 #:op-rotrInt64
   #:op-popcountInt64 #:op-clzInt64 #:op-ctzInt64
   #:op-bitAndUInt8 #:op-bitOrUInt8 #:op-bitXorUInt8 #:op-bitNotUInt8
   #:op-shlUInt8 #:op-shrUInt8 #:op-rotlUInt8 #:op-rotrUInt8
   #:op-popcountUInt8 #:op-clzUInt8 #:op-ctzUInt8
   #:op-bitAndUInt16 #:op-bitOrUInt16 #:op-bitXorUInt16 #:op-bitNotUInt16
   #:op-shlUInt16 #:op-shrUInt16 #:op-rotlUInt16 #:op-rotrUInt16
   #:op-popcountUInt16 #:op-clzUInt16 #:op-ctzUInt16
   #:op-bitAndUInt32 #:op-bitOrUInt32 #:op-bitXorUInt32 #:op-bitNotUInt32
   #:op-shlUInt32 #:op-shrUInt32 #:op-rotlUInt32 #:op-rotrUInt32
   #:op-popcountUInt32 #:op-clzUInt32 #:op-ctzUInt32
   #:op-bitAndUInt64 #:op-bitOrUInt64 #:op-bitXorUInt64 #:op-bitNotUInt64
   #:op-shlUInt64 #:op-shrUInt64 #:op-rotlUInt64 #:op-rotrUInt64
   #:op-popcountUInt64 #:op-clzUInt64 #:op-ctzUInt64
   #:op-uint64ToFin #:op-natToFin #:op-prefetchArray
   #:op-mutArrayNew #:op-mutArrayThaw #:op-mutArrayFreeze #:op-mutArrayDispose
   #:op-mutArrayGet #:op-mutArraySet #:op-mutArraySwap
   #:op-mutArrayCopyFromArray #:op-mutArrayCopyFromSlice
   #:op-readSliceAt #:op-mutArrayWithReadView #:op-prefetchRead
   #:op-mutSliceGet #:op-mutSliceSet #:op-mutSliceSwap
   #:op-eqInt
   #:op-ltInt
   #:op-addInt
   #:op-mulInt
   #:op-negInt
   #:op-divInt
   #:op-modInt
   #:op-showInt
   #:op-eqFloat
   #:op-ltFloat
   #:op-addFloat
   #:op-mulFloat
   #:op-negFloat
   #:op-divFloat
   #:op-showFloat
   #:op-eqFloat32
   #:op-ltFloat32
   #:op-addFloat32
   #:op-mulFloat32
   #:op-negFloat32
   #:op-divFloat32
   #:op-showFloat32
   #:op-eqInt8
   #:op-ltInt8
   #:op-addInt8
   #:op-mulInt8
   #:op-negInt8
   #:op-divInt8
   #:op-modInt8
   #:op-showInt8
   #:op-eqInt16
   #:op-ltInt16
   #:op-addInt16
   #:op-mulInt16
   #:op-negInt16
   #:op-divInt16
   #:op-modInt16
   #:op-showInt16
   #:op-eqInt32
   #:op-ltInt32
   #:op-addInt32
   #:op-mulInt32
   #:op-negInt32
   #:op-divInt32
   #:op-modInt32
   #:op-showInt32
   #:op-eqInt64
   #:op-ltInt64
   #:op-addInt64
   #:op-mulInt64
   #:op-negInt64
   #:op-divInt64
   #:op-modInt64
   #:op-showInt64
   #:op-eqUInt8
   #:op-ltUInt8
   #:op-addUInt8
   #:op-mulUInt8
   #:op-negUInt8
   #:op-divUInt8
   #:op-modUInt8
   #:op-showUInt8
   #:op-eqUInt16
   #:op-ltUInt16
   #:op-addUInt16
   #:op-mulUInt16
   #:op-negUInt16
   #:op-divUInt16
   #:op-modUInt16
   #:op-showUInt16
   #:op-eqUInt32
   #:op-ltUInt32
   #:op-addUInt32
   #:op-mulUInt32
   #:op-negUInt32
   #:op-divUInt32
   #:op-modUInt32
   #:op-showUInt32
   #:op-eqUInt64
   #:op-ltUInt64
   #:op-addUInt64
   #:op-mulUInt64
   #:op-negUInt64
   #:op-divUInt64
   #:op-modUInt64
   #:op-showUInt64
   #:op-floatFromInt
   #:op-float32FromInt
   #:op-float32ToFloat
   #:op-floatToFloat32
   #:op-int8ToInt
   #:op-intToInt8
   #:op-int16ToInt
   #:op-intToInt16
   #:op-int32ToInt
   #:op-intToInt32
   #:op-int64ToInt
   #:op-intToInt64
   #:op-uint8ToInt
   #:op-intToUInt8
   #:op-uint16ToInt
   #:op-intToUInt16
   #:op-uint32ToInt
   #:op-intToUInt32
   #:op-uint64ToInt
   #:op-intToUInt64
   #:op-eqString
   #:op-ltString
   #:op-concatString
   #:op-formatFloatFixed
   #:op-eqChar
   #:op-ltChar
   #:op-showChar
   #:op-intParse
   #:op-floatParse
   #:op-floatFloor
   #:op-floatCeil
   #:op-floatRound
   #:op-floatToBits
   #:op-bitsToFloat
   #:op-seedFromInt
   #:op-seedNext
   #:op-arrayFromVect
   #:op-arrayToVect
   #:op-arrayAt
   #:op-arrayModify
   #:op-arraySlice
   #:op-stringLength
   #:op-stringCharAt
   #:op-stringToChars
   #:op-stringFromChars
   #:op-stringSubstring
   #:op-stringLines
   #:op-stringWords
   #:op-stringSplit
   #:op-stringJoin
   #:op-stringTrim
   #:op-stringStartsWith
   #:op-stringEndsWith
   #:op-stringToUpper
   #:op-stringToLower
   #:op-stringContains
   #:op-charIsDigit
   #:op-charIsAlpha
   #:op-charIsSpace
   #:op-charToUpper
   #:op-charToLower
   #:op-charToInt
   #:op-charFromInt
   #:op-decPositive
   #:op-intMeasure
   #:op-intMeasureStep
   #:op-plus
   #:op-mulNat
   #:op-eqNat
   #:op-lessNat
   #:op-natSub
   #:op-natToInt
   #:op-finToInt
   #:op-integerToFin
   #:op-half
   #:op-isOdd
   #:op-pred
   ;; Sequential effect oracles (45)
   #:op-mutArrayWithReadViewIO
   #:op-parJoin
   #:op-parSplit
   #:op-parForBlocks
   #:op-atomicBoolNew
   #:op-atomicBoolLoad
   #:op-atomicBoolStore
   #:op-atomicBoolCompareExchange
   #:op-atomicU64New
   #:op-atomicU64Load
   #:op-atomicU64Store
   #:op-atomicU64FetchAdd
   #:op-atomicU64FetchSub
   #:op-atomicU64CompareExchange
   #:op-osStart
   #:op-osPrint
   #:op-osPrintLine
   #:op-osPrintErr
   #:op-osPrintLineErr
   #:op-osReadLine
   #:op-osRandomInt
   #:op-osExit
   #:op-osExitWithCode
   #:op-osExitFailure
   #:op-osStdin
   #:op-osStdout
   #:op-osStderr
   #:op-osOpenRead
   #:op-osOpenWrite
   #:op-osOpenAppend
   #:op-osReadFile
   #:op-osWriteFile
   #:op-osAppendFile
   #:op-osExists
   #:op-osListDir
   #:op-osGetEnv
   #:op-osCurrentTimeMillis
   #:op-readerReadLine
   #:op-readerReadAll
   #:op-readerReadAllLines
   #:op-readerClose
   #:op-writerWriteString
   #:op-writerWriteLine
   #:op-writerFlush
   #:op-writerClose
   ;; Concurrency oracles (7)
   #:op-spawn
   #:op-actorSend
   #:op-actorStop
   #:op-actorJoin
   #:op-channel
   #:op-channelSend
   #:op-channelRecv))

(in-package #:cir-rt)

(define-condition cir-runtime-error (error)
  ((message :initarg :message :reader cir-runtime-error-message))
  (:report (lambda (condition stream)
             (write-string (cir-runtime-error-message condition) stream))))

(defun runtime-error (message)
  (error 'cir-runtime-error :message message))

(defun match-failure ()
  (runtime-error "non-exhaustive case match"))

(defun unsupported-foreign (ffi-id)
  (runtime-error (concatenate 'string "unsupported foreign call: " ffi-id)))

;; Versioned semantics parameters matching impl/cl/src/core/oracle-specs.lisp
(defparameter *semantics-versions*
  (list
   (cons :string
         (list :version :string-code-point-v1
               :index-unit :code-point
               :whitespace-char-codes (list 32 9 10 13)
               :line-separator-code 10
               :lines-strip-cr nil))
   (cons :float
         (list :version :ieee-binary64-v1
               :display-nan "NaN"
               :display-pos-inf "Infinity"
               :display-neg-inf "-Infinity"
               :fixed-format-control "~F"
               :format-kind :round-trip-fixed
               :parse-kind :exact-rational-round-nearest-even
               :parse-overflow :none
               :parse-underflow :subnormal-or-signed-zero
               :non-finite-round-error :invalid-argument))
   (cons :seed-prng
         (list :version :splitmix64-v1
               :mask #xFFFFFFFFFFFFFFFF
               :gamma #x9E3779B97F4A7C15
               :mult1 #xBF58476D1CE4E5B9
               :mult2 #x94D049BB133111EB
               :shift1 30
               :shift2 27
               :shift3 31
               :result-mode :unsigned64))
   (cons :io-random
         (list :version :effect-random-v1
               :interval :closed
               :relation-to-seed :independent-effect))
   (cons :bits
         (list :version :bits-v1
               :shift-oob :zero
               :sar-oob :sign-extend
               :rotate-mod-width t
               :clz-zero :width
               :ctz-zero :width))
   (cons :simd
         (list :version :simd-v1
               :width-bits 128
               :fma-rounding :single-round-nearest-even
               :min-max-kind :ieee-754-2019-min-max-num
               :reduce-add-order :balanced-tree
               :int32-overflow :wrapping))))

(defparameter *string-semantics* (cdr (assoc :string *semantics-versions* :test #'eq)))
(defparameter *float-semantics* (cdr (assoc :float *semantics-versions* :test #'eq)))
(defparameter *seed-semantics* (cdr (assoc :seed-prng *semantics-versions* :test #'eq)))

(defvar *cli-args* nil)
(defvar *override-cli-args* :unbound)
(defvar *exit-code* 0)
(defvar *in-test-mode* nil)
(defvar *rt-random-state* (make-random-state t))
(defvar *oracle-dispatch-table* (make-hash-table :test #'equal))

(defmacro define-rt-constant (name value-form)
  `(defvar ,name ,value-form))

(define-rt-constant +empty-slots+ (make-array 0))
(define-rt-constant +unit+ +empty-slots+)

(defstruct cir-array
  (data +empty-slots+ :type simple-vector))

(defstruct cir-mut-array
  (data +empty-slots+ :type simple-vector))

(defstruct cir-read-slice
  (data +empty-slots+ :type simple-vector))

(defstruct cir-mut-slice
  (data +empty-slots+ :type simple-vector)
  (offset 0 :type fixnum)
  (len 0 :type fixnum))

(defstruct cir-simd
  kind
  (lanes +empty-slots+ :type simple-vector))

(defstruct cir-mask
  (width 0 :type fixnum)
  (bits 0 :type fixnum))

(defstruct (cir-ctor
            (:constructor make-ctor (tag name unique-id slots))
            (:conc-name ctor-)
            (:predicate cir-ctor-p))
  tag
  name
  unique-id
  (slots +empty-slots+ :type simple-vector))

(declaim (inline make-ctor ctor-tag ctor-slots))

(defstruct cir-seed
  (state 0 :type integer))

(defstruct cir-world
  (state :ready :type keyword))

(defstruct cir-io)

(defstruct cir-reader
  stream
  (standard-p nil)
  (closed-p nil))

(defstruct cir-writer
  stream
  (standard-p nil)
  (closed-p nil))

(defstruct cir-atomic-bool
  (value nil))

(defstruct cir-atomic-u64
  (value 0 :type integer))

(defstruct (cir-global-cell
            (:constructor make-global-cell (name init-fn))
            (:conc-name global-cell-)
            (:predicate cir-global-cell-p))
  name
  init-fn
  (state :uninitialized :type keyword)
  (value nil))

(defun force-global-slow (cell)
  (ecase (global-cell-state cell)
    (:ready (global-cell-value cell))
    (:evaluating
     (runtime-error (format nil "cyclic global initialization: ~A"
                            (global-cell-name cell))))
    (:uninitialized
     (setf (global-cell-state cell) :evaluating)
     (let ((completed nil))
       (unwind-protect
            (let ((result (funcall (global-cell-init-fn cell))))
              (setf (global-cell-value cell) result
                    (global-cell-state cell) :ready
                    completed t)
              result)
         (unless completed
           (setf (global-cell-state cell) :uninitialized)))))))

(declaim (inline force-global))
(defun force-global (cell)
  (if (eq (global-cell-state cell) :ready)
      (global-cell-value cell)
      (force-global-slow cell)))

(define-rt-constant +io+ (make-cir-io))
(define-rt-constant +none+ (make-ctor 0 "None" nil +empty-slots+))
(define-rt-constant +nil+ (make-ctor 1 "Nil" nil +empty-slots+))
(define-rt-constant +eof+ (make-ctor 0 "Eof" nil +empty-slots+))
(define-rt-constant +vect-nil+ (make-ctor nil "Nil" nil +empty-slots+))
(define-rt-constant +yes-dec+ (make-ctor 1 "Yes" nil (vector +unit+)))
(define-rt-constant +no-dec+ (make-ctor 0 "No" nil (vector +unit+)))

;; Internal ADT constructors and converters

(defun rt-some (value)
  (make-ctor 1 "Some" nil (vector value)))

(defun rt-ok (value)
  (make-ctor 1 "Ok" nil (vector value)))

(defun rt-err (err)
  (make-ctor 0 "Err" nil (vector err)))

(defun rt-cons (head tail)
  (make-ctor 0 "Cons" nil (vector head tail)))

(defun rt-list-from-cl (items)
  (let ((acc +nil+))
    (dolist (item (reverse items) acc)
      (setf acc (rt-cons item acc)))))

(defun cl-list-from-rt (value op-id)
  (let ((items nil)
        (current value))
    (loop
      (unless (cir-ctor-p current)
        (runtime-error (format nil "expected List argument in ~A" op-id)))
      (let ((tag (ctor-tag current))
            (name (ctor-name current))
            (slots (ctor-slots current)))
        (cond
          ((or (and name (string= name "Nil")) (equal tag 1))
           (unless (zerop (length slots))
             (runtime-error (format nil "malformed List Nil in ~A" op-id)))
           (return (nreverse items)))
          ((or (and name (string= name "Cons")) (equal tag 0))
           (unless (= 2 (length slots))
             (runtime-error (format nil "malformed List Cons in ~A" op-id)))
           (push (svref slots 0) items)
           (setf current (svref slots 1)))
          (t
           (runtime-error (format nil "expected List argument in ~A" op-id))))))))

(defun rt-vect-from-vector (vec)
  (let ((tail +vect-nil+))
    (loop for index from (1- (length vec)) downto 0
          do (setf tail (make-ctor nil "Cons" nil (vector (svref vec index) tail))))
    tail))

(defun vector-from-rt-vect (value)
  (let ((items nil)
        (current value))
    (loop
      (unless (cir-ctor-p current)
        (runtime-error "expected Vect value"))
      (let ((name (ctor-name current))
            (slots (ctor-slots current)))
        (cond
          ((and name (string= name "Nil"))
           (unless (zerop (length slots))
             (runtime-error "malformed Vect Nil"))
           (return (coerce (nreverse items) 'simple-vector)))
          ((and name (string= name "Cons"))
           (unless (= 2 (length slots))
             (runtime-error "malformed Vect Cons"))
           (push (svref slots 0) items)
           (setf current (svref slots 1)))
          (t
           (runtime-error "expected Vect value")))))))

(defun rt-io-error (io-name message)
  (let ((tag (position io-name
                       '("InvalidPath" "IoFailure" "NotFound" "PermissionDenied")
                       :test #'string=)))
    (unless tag
      (runtime-error (format nil "unknown IOError constructor: ~A" io-name)))
    (make-ctor tag io-name nil (vector message))))

(defun rt-io-error-from-pr (err)
  (rt-io-error (getf err :io-name) (getf err :message)))

(defun rt-unit-result (err)
  (if err
      (rt-err (rt-io-error-from-pr err))
      (rt-ok +unit+)))

(defun rt-readline-from-stream (stream)
  (multiple-value-bind (value err) (pr:read-line-from stream)
    (cond
      (err (make-ctor 1 "Failed" nil (vector (rt-io-error-from-pr err))))
      ((eq value :eof) +eof+)
      (t (make-ctor 2 "Line" nil (vector value))))))

;; Literal, matching, release, and formatting helpers

(defun bits->float (bits)
  (multiple-value-bind (value err) (pr:bits-to-float bits)
    (when err
      (runtime-error (or (getf err :message) "bitsToFloat failed")))
    value))

(defun codes->string (codes)
  (let* ((len (length codes))
         (str (make-string len :element-type 'character)))
    (loop for code in codes
          for index from 0
          do (setf (schar str index) (code-char code)))
    str))

(defun ctor-matches-p (scrutinee tag name unique-id)
  (when (cir-ctor-p scrutinee)
    (let ((scrutinee-uid (ctor-unique-id scrutinee)))
      (or (and unique-id scrutinee-uid (equal unique-id scrutinee-uid))
          (and (equal tag (ctor-tag scrutinee))
               (or (null name)
                   (null (ctor-name scrutinee))
                   (string= name (ctor-name scrutinee))))))))

(defun release (value)
  (cond
    ((cir-reader-p value)
     (when (and (not (cir-reader-standard-p value))
                (not (cir-reader-closed-p value)))
       (ignore-errors (close (cir-reader-stream value)))
       (setf (cir-reader-closed-p value) t))
     nil)
    ((cir-writer-p value)
     (when (and (not (cir-writer-standard-p value))
                (not (cir-writer-closed-p value)))
       (ignore-errors (finish-output (cir-writer-stream value)))
       (ignore-errors (close (cir-writer-stream value)))
       (setf (cir-writer-closed-p value) t))
     nil)
    ((simple-vector-p value)
     (loop for slot across value do (release slot))
     nil)
    ((cir-ctor-p value)
     (loop for slot across (ctor-slots value) do (release slot))
     nil)
    ((cir-array-p value)
     (loop for element across (cir-array-data value) do (release element))
     nil)
    ((cir-mut-array-p value)
     (loop for element across (cir-mut-array-data value) do (release element))
     nil)
    ((cir-read-slice-p value)
     nil)
    (t nil)))

(defun format-escaped-string (string)
  (with-output-to-string (stream)
    (write-char #\" stream)
    (loop for character across string
          do (case character
               (#\" (write-string "\\\"" stream))
               (#\\ (write-string "\\\\" stream))
               (#\NewLine (write-string "\\n" stream))
               (#\Return (write-string "\\r" stream))
               (#\Tab (write-string "\\t" stream))
               (#\Null (write-string "\\0" stream))
               (otherwise (write-char character stream))))
    (write-char #\" stream)))

(defun format-escaped-char (character)
  (with-output-to-string (stream)
    (write-char #\' stream)
    (case character
      (#\' (write-string "\\'" stream))
      (#\\ (write-string "\\\\" stream))
      (#\NewLine (write-string "\\n" stream))
      (#\Return (write-string "\\r" stream))
      (#\Tab (write-string "\\t" stream))
      (#\Null (write-string "\\0" stream))
      (otherwise (write-char character stream)))
    (write-char #\' stream)))

(defun extract-list-elements (value)
  (let ((current value)
        (elements nil)
        (count 0))
    (loop
      (unless (cir-ctor-p current)
        (return (values nil nil)))
      (let ((name (ctor-name current))
            (slots (ctor-slots current)))
        (cond
          ((and name (string= name "Nil") (zerop (length slots)))
           (return (values (nreverse elements) t)))
          ((and name (string= name "Cons") (= 2 (length slots)))
           ;; Cap matches impl/cl/src/runtime/oracle.lisp list formatting guard
           (when (>= count 100000)
             (return (values nil nil)))
           (incf count)
           (push (svref slots 0) elements)
           (setf current (svref slots 1)))
          (t
           (return (values nil nil))))))))

(defun format-value (value)
  (typecase value
    (integer (format nil "~D" value))
    (float (pr:format-float value *float-semantics*))
    (string (format-escaped-string value))
    (character (format-escaped-char value))
    (null "False")
    ((eql t) "True")
    (simple-vector
     (format nil "{~{~A~^, ~}}" (map 'list #'format-value value)))
    (cir-array
     (format nil "[~{~A~^, ~}]"
             (map 'list #'format-value (cir-array-data value))))
    (cir-mut-array "#<mut-array>")
    (cir-read-slice "#<read-slice>")
    (cir-mut-slice "#<mut-slice>")
    (cir-simd
     (ecase (cir-simd-kind value)
       (:vec16u8 "#<vec16u8>")
       (:vec4f32 "#<vec4f32>")
       (:vec2f64 "#<vec2f64>")
       (:vec4i32 "#<vec4i32>")
       (:vec4u32 "#<vec4u32>")))
    (cir-mask (format nil "#<mask~D>" (cir-mask-width value)))
    (cir-ctor
     (let ((unique-id (ctor-unique-id value))
           (name (ctor-name value))
           (slots (ctor-slots value)))
       (cond
         ((equal unique-id "std:True") "True")
         ((equal unique-id "std:False") "False")
         (t
          (multiple-value-bind (elements ok) (extract-list-elements value)
            (cond
              (ok (format nil "[~{~A~^, ~}]" (mapcar #'format-value elements)))
              ((zerop (length slots)) (or name (princ-to-string (ctor-tag value))))
              (t (format nil "~A(~{~A~^, ~})"
                         (or name (ctor-tag value))
                         (map 'list #'format-value slots)))))))))
    (cir-seed (format nil "#<seed ~D>" (cir-seed-state value)))
    (cir-io "#<io>")
    (cir-reader "#<reader>")
    (cir-writer "#<writer>")
    (cir-atomic-bool "#<atomic-bool>")
    (cir-atomic-u64 "#<atomic-u64>")
    (cir-world "#<handle>")
    (function "#<function>")
    (t (runtime-error (format nil "cannot format unknown runtime value: ~S" value)))))

;; Entry point and dynamic oracle dispatch

(defun default-cli-args ()
  (if (eq *override-cli-args* :unbound)
      (rest sb-ext:*posix-argv*)
      *override-cli-args*))

(defun run-entry (entry-fn entry-kind args)
  (let ((exit-code 0))
    (handler-case
        (ecase entry-kind
          (:osworld
           (let ((*cli-args* args)
                 (*exit-code* 0))
             (funcall entry-fn (make-cir-world :state :ready))
             (finish-output *standard-output*)
             (finish-output *error-output*)
             (setf exit-code *exit-code*)))
          ((:zero nil)
           (let ((result (funcall entry-fn)))
             (write-string (format-value result) *standard-output*)
             (terpri *standard-output*)
             (finish-output *standard-output*)
             (finish-output *error-output*)
             (setf exit-code 0))))
      (cir-runtime-error (condition)
        (when *in-test-mode*
          (error condition))
        (format *error-output* "~A~%" (cir-runtime-error-message condition))
        (finish-output *error-output*)
        (setf exit-code 1))
      (error (condition)
        (when *in-test-mode*
          (error condition))
        (format *error-output* "~A~%" condition)
        (finish-output *error-output*)
        (setf exit-code 1)))
    (if *in-test-mode*
        exit-code
        (sb-ext:exit :code exit-code))))

(defun call-oracle (id args)
  (let ((fn (gethash id *oracle-dispatch-table*)))
    (unless fn
      (runtime-error (format nil "unknown oracle: ~A" id)))
    (apply fn args)))

;; Wraps an oracle stub closure so 0-arg erased type/implicit applications
;; return the oracle unchanged and partial applications accumulate arguments,
;; matching impl/cl's rt-primitive semantics
(defun make-oracle-closure (fn arity)
  (labels ((wrap (supplied)
             (let ((self nil))
               (setf self
                     (lambda (&rest args)
                       (if (null args)
                           self
                           (let* ((all (if (null supplied)
                                           args
                                           (append supplied args)))
                                  (len (length all)))
                             (cond
                               ((< len arity) (wrap all))
                               ((= len arity) (apply fn all))
                               (t (runtime-error
                                   (format nil "oracle expects ~D argument~:P, got ~D"
                                           arity len))))))))
               self)))
    (if (<= arity 0)
        fn
        (wrap nil))))

;; Primitive-runtime bridge helpers (table lookup happens once at load time)

(defun fetch-pr-fn (id)
  (let ((entry (gethash id pr:*primitive-runtime-ops*)))
    (unless entry
      (error "missing primitive-runtime op: ~A" id))
    (pr:primitive-op-fn entry)))

(defun check-pr-err (err id)
  (when err
    (runtime-error (or (getf err :message)
                       (format nil "primitive error in ~A" id)))))

(defun wrap-pr-maybe (value)
  (if (eq (first value) :some)
      (rt-some (second value))
      +none+))

(defun wrap-pr-maybe-array (value)
  (if (eq (first value) :some)
      (rt-some (make-cir-array :data (second value)))
      +none+))

(defmacro register-oracle (id fn-name)
  `(setf (gethash ,id *oracle-dispatch-table*) #',fn-name))

(defmacro define-pr-op (fn-name id (&rest params)
                        &key domain check-err (wrap :none) arg-forms)
  (let* ((fn-var (intern (format nil "*PR-~A*" (symbol-name fn-name)) :cir-rt))
         (sem-form (ecase domain
                     (:float '*float-semantics*)
                     (:string '*string-semantics*)
                     (:seed-prng '*seed-semantics*)
                     ((nil) nil)))
         (call-args (or arg-forms params))
         (result-form (ecase wrap
                        (:none 'val)
                        (:bool '(not (null val)))
                        (:maybe '(wrap-pr-maybe val))
                        (:char-list '(rt-list-from-cl val))
                        (:string-list '(rt-list-from-cl val))
                        (:seed '(make-cir-seed :state val))
                        (:seed-next '(vector (first val)
                                      (make-cir-seed :state (second val))))
                        (:array '(make-cir-array :data val))
                        (:maybe-array '(wrap-pr-maybe-array val))
                        (:vec16u8 '(make-cir-simd :kind :vec16u8 :lanes val))
                        (:maybe-vec16u8 '(if (eq (first val) :some)
                                             (rt-some (make-cir-simd :kind :vec16u8 :lanes (second val)))
                                             +none+))
                        (:mask16 '(make-cir-mask :width 16 :bits val))
                        (:vec4f32 '(make-cir-simd :kind :vec4f32 :lanes val))
                        (:mask4 '(make-cir-mask :width 4 :bits val))
                        (:vec2f64 '(make-cir-simd :kind :vec2f64 :lanes val))
                        (:mask2 '(make-cir-mask :width 2 :bits val))
                        (:vec4i32 '(make-cir-simd :kind :vec4i32 :lanes val))
                        (:vec4u32 '(make-cir-simd :kind :vec4u32 :lanes val)))))
    `(progn
       (defvar ,fn-var (fetch-pr-fn ,id))
       (defun ,fn-name ,params
         (multiple-value-bind (val err)
             (funcall (the function ,fn-var) (list ,@call-args) ,sem-form)
           ,(if check-err
                `(check-pr-err err ,id)
                `(declare (ignore err)))
           ,result-form))
       (register-oracle ,id ,fn-name))))

;; Hot-path inline pure oracles

(declaim (inline op-addInt op-mulInt op-negInt op-eqInt op-ltInt
                 op-plus op-mulNat op-natSub op-eqNat op-lessNat
                 op-natToInt op-finToInt op-half op-isOdd op-intMeasure
                 op-eqChar op-ltChar op-eqString op-ltString
                 op-concatString op-stringLength))

(defun op-addInt (a b) (+ a b))
(defun op-mulInt (a b) (* a b))
(defun op-negInt (a) (- a))
(defun op-eqInt (a b) (not (null (= a b))))
(defun op-ltInt (a b) (not (null (< a b))))
(defun op-plus (a b) (+ a b))
(defun op-mulNat (a b) (* a b))
(defun op-natSub (a b) (let ((diff (- a b))) (if (> diff 0) diff 0)))
(defun op-eqNat (a b) (not (null (= a b))))
(defun op-lessNat (a b) (not (null (< a b))))
(defun op-natToInt (n) n)
(defun op-finToInt (bound fi) (if (zerop bound) 0 fi))
(defun op-half (n) (truncate n 2))
(defun op-isOdd (n) (oddp n))
(defun op-intMeasure (n) (if (> n 0) n 0))
(defun op-eqChar (a b) (not (null (char= a b))))
(defun op-ltChar (a b) (not (null (char< a b))))
(defun op-eqString (a b) (not (null (string= a b))))
(defun op-ltString (a b) (not (null (string< a b))))
(defun op-concatString (a b) (concatenate 'string a b))
(defun op-stringLength (s) (length s))

(register-oracle "std:addInt" op-addInt)
(register-oracle "std:mulInt" op-mulInt)
(register-oracle "std:negInt" op-negInt)
(register-oracle "std:eqInt" op-eqInt)
(register-oracle "std:ltInt" op-ltInt)
(register-oracle "std:plus" op-plus)
(register-oracle "std:mulNat" op-mulNat)
(register-oracle "std:natSub" op-natSub)
(register-oracle "std:eqNat" op-eqNat)
(register-oracle "std:lessNat" op-lessNat)
(register-oracle "std:natToInt" op-natToInt)
(register-oracle "std:finToInt" op-finToInt)
(register-oracle "std:half" op-half)
(register-oracle "std:isOdd" op-isOdd)
(register-oracle "std:intMeasure" op-intMeasure)
(register-oracle "std:eqChar" op-eqChar)
(register-oracle "std:ltChar" op-ltChar)
(register-oracle "std:eqString" op-eqString)
(register-oracle "std:ltString" op-ltString)
(register-oracle "std:concatString" op-concatString)
(register-oracle "std:stringLength" op-stringLength)

;; Remaining integer, float, and fixed-width numeric oracles

(define-pr-op op-divInt "std:divInt" (a b) :check-err t)
(define-pr-op op-modInt "std:modInt" (a b) :check-err t)
(define-pr-op op-showInt "std:showInt" (a))

(defmacro define-float-family (suffix)
  (let ((op-eq (intern (format nil "OP-EQ~A" (string-upcase suffix)) :cir-rt))
        (op-lt (intern (format nil "OP-LT~A" (string-upcase suffix)) :cir-rt))
        (op-add (intern (format nil "OP-ADD~A" (string-upcase suffix)) :cir-rt))
        (op-mul (intern (format nil "OP-MUL~A" (string-upcase suffix)) :cir-rt))
        (op-neg (intern (format nil "OP-NEG~A" (string-upcase suffix)) :cir-rt))
        (op-div (intern (format nil "OP-DIV~A" (string-upcase suffix)) :cir-rt))
        (op-show (intern (format nil "OP-SHOW~A" (string-upcase suffix)) :cir-rt)))
    `(progn
       (define-pr-op ,op-eq ,(format nil "std:eq~A" suffix) (a b) :domain :float :wrap :bool)
       (define-pr-op ,op-lt ,(format nil "std:lt~A" suffix) (a b) :domain :float :wrap :bool)
       (define-pr-op ,op-add ,(format nil "std:add~A" suffix) (a b) :domain :float)
       (define-pr-op ,op-mul ,(format nil "std:mul~A" suffix) (a b) :domain :float)
       (define-pr-op ,op-neg ,(format nil "std:neg~A" suffix) (a) :domain :float)
       (define-pr-op ,op-div ,(format nil "std:div~A" suffix) (a b) :domain :float)
       (define-pr-op ,op-show ,(format nil "std:show~A" suffix) (a) :domain :float))))

(define-float-family "Float")
(define-float-family "Float32")

(defmacro define-fixed-int-family (suffix &key signed)
  (let ((upper (string-upcase suffix))
        (lower (string-downcase suffix)))
    `(progn
       (define-pr-op ,(intern (format nil "OP-EQ~A" upper) :cir-rt)
           ,(format nil "std:eq~A" suffix) (a b) :wrap :bool)
       (define-pr-op ,(intern (format nil "OP-LT~A" upper) :cir-rt)
           ,(format nil "std:lt~A" suffix) (a b) :wrap :bool)
       (define-pr-op ,(intern (format nil "OP-ADD~A" upper) :cir-rt)
           ,(format nil "std:add~A" suffix) (a b))
       (define-pr-op ,(intern (format nil "OP-MUL~A" upper) :cir-rt)
           ,(format nil "std:mul~A" suffix) (a b))
       (define-pr-op ,(intern (format nil "OP-NEG~A" upper) :cir-rt)
           ,(format nil "std:neg~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-DIV~A" upper) :cir-rt)
           ,(format nil "std:div~A" suffix) (a b) :check-err t)
       (define-pr-op ,(intern (format nil "OP-MOD~A" upper) :cir-rt)
           ,(format nil "std:mod~A" suffix) (a b) :check-err t)
       (define-pr-op ,(intern (format nil "OP-SHOW~A" upper) :cir-rt)
           ,(format nil "std:show~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-~ATOINT" upper) :cir-rt)
           ,(format nil "std:~AToInt" lower) (a))
       (define-pr-op ,(intern (format nil "OP-INTTO~A" upper) :cir-rt)
           ,(format nil "std:intTo~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-BITAND~A" upper) :cir-rt)
           ,(format nil "std:bitAnd~A" suffix) (a b))
       (define-pr-op ,(intern (format nil "OP-BITOR~A" upper) :cir-rt)
           ,(format nil "std:bitOr~A" suffix) (a b))
       (define-pr-op ,(intern (format nil "OP-BITXOR~A" upper) :cir-rt)
           ,(format nil "std:bitXor~A" suffix) (a b))
       (define-pr-op ,(intern (format nil "OP-BITNOT~A" upper) :cir-rt)
           ,(format nil "std:bitNot~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-SHL~A" upper) :cir-rt)
           ,(format nil "std:shl~A" suffix) (a k))
       (define-pr-op ,(intern (format nil "OP-SHR~A" upper) :cir-rt)
           ,(format nil "std:shr~A" suffix) (a k))
       (define-pr-op ,(intern (format nil "OP-ROTL~A" upper) :cir-rt)
           ,(format nil "std:rotl~A" suffix) (a k))
       (define-pr-op ,(intern (format nil "OP-ROTR~A" upper) :cir-rt)
           ,(format nil "std:rotr~A" suffix) (a k))
       (define-pr-op ,(intern (format nil "OP-POPCOUNT~A" upper) :cir-rt)
           ,(format nil "std:popcount~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-CLZ~A" upper) :cir-rt)
           ,(format nil "std:clz~A" suffix) (a))
       (define-pr-op ,(intern (format nil "OP-CTZ~A" upper) :cir-rt)
           ,(format nil "std:ctz~A" suffix) (a))
       ,@(when signed
           `((define-pr-op ,(intern (format nil "OP-SAR~A" upper) :cir-rt)
                 ,(format nil "std:sar~A" suffix) (a k)))))))

(define-fixed-int-family "Int8" :signed t)
(define-fixed-int-family "Int16" :signed t)
(define-fixed-int-family "Int32" :signed t)
(define-fixed-int-family "Int64" :signed t)
(define-fixed-int-family "UInt8")
(define-fixed-int-family "UInt16")
(define-fixed-int-family "UInt32")
(define-fixed-int-family "UInt64")

(define-pr-op op-floatFromInt "std:floatFromInt" (a))
(define-pr-op op-float32FromInt "std:float32FromInt" (a))
(define-pr-op op-float32ToFloat "std:float32ToFloat" (a))
(define-pr-op op-floatToFloat32 "std:floatToFloat32" (a))

;; Parsing, rounding, formatting, bitcasts, char, string, array, and seed oracles

(define-pr-op op-formatFloatFixed "std:formatFloatFixed" (f digits) :domain :float)
(define-pr-op op-showChar "std:showChar" (c))
(define-pr-op op-intParse "std:intParse" (s) :wrap :maybe)
(define-pr-op op-floatParse "std:floatParse" (s) :domain :float :wrap :maybe)
(define-pr-op op-floatFloor "std:floatFloor" (f) :domain :float :check-err t)
(define-pr-op op-floatCeil "std:floatCeil" (f) :domain :float :check-err t)
(define-pr-op op-floatRound "std:floatRound" (f) :domain :float :check-err t)
(define-pr-op op-floatToBits "std:floatToBits" (f) :domain :float :check-err t)

(defun op-bitsToFloat (bits)
  (bits->float bits))
(register-oracle "std:bitsToFloat" op-bitsToFloat)

(define-pr-op op-seedFromInt "std:seedFromInt" (n) :domain :seed-prng :wrap :seed)
(define-pr-op op-seedNext "std:seedNext" (seed)
  :domain :seed-prng
  :wrap :seed-next
  :arg-forms ((cir-seed-state seed)))

(defun op-arrayFromVect (vect)
  (make-cir-array :data (vector-from-rt-vect vect)))
(register-oracle "std:arrayFromVect" op-arrayFromVect)

(defun op-arrayToVect (arr)
  (rt-vect-from-vector (cir-array-data arr)))
(register-oracle "std:arrayToVect" op-arrayToVect)

(define-pr-op op-arrayAt "std:arrayAt" (arr idx)
  :check-err t
  :arg-forms ((cir-array-data arr) idx))
(define-pr-op op-arrayModify "std:arrayModify" (arr idx val)
  :check-err t
  :wrap :array
  :arg-forms ((cir-array-data arr) idx val))
(define-pr-op op-arraySlice "std:arraySlice" (bound arr start count)
  :wrap :maybe-array
  :arg-forms (bound (cir-array-data arr) start count))

(define-pr-op op-stringCharAt "std:stringCharAt" (s idx) :wrap :maybe)
(define-pr-op op-stringToChars "std:stringToChars" (s) :wrap :char-list)
(define-pr-op op-stringFromChars "std:stringFromChars" (chars)
  :arg-forms ((cl-list-from-rt chars "std:stringFromChars")))
(define-pr-op op-stringSubstring "std:stringSubstring" (s start count))
(define-pr-op op-stringLines "std:stringLines" (s) :domain :string :wrap :string-list)
(define-pr-op op-stringWords "std:stringWords" (s) :domain :string :wrap :string-list)
(define-pr-op op-stringSplit "std:stringSplit" (s sep) :wrap :string-list)
(define-pr-op op-stringJoin "std:stringJoin" (parts sep)
  :arg-forms ((cl-list-from-rt parts "std:stringJoin") sep))
(define-pr-op op-stringTrim "std:stringTrim" (s) :domain :string)
(define-pr-op op-stringStartsWith "std:stringStartsWith" (s prefix) :wrap :bool)
(define-pr-op op-stringEndsWith "std:stringEndsWith" (s suffix) :wrap :bool)
(define-pr-op op-stringToUpper "std:stringToUpper" (s))
(define-pr-op op-stringToLower "std:stringToLower" (s))
(define-pr-op op-stringContains "std:stringContains" (s needle) :wrap :bool)

(define-pr-op op-charIsDigit "std:charIsDigit" (c) :wrap :bool)
(define-pr-op op-charIsAlpha "std:charIsAlpha" (c) :wrap :bool)
(define-pr-op op-charIsSpace "std:charIsSpace" (c) :domain :string :wrap :bool)
(define-pr-op op-charToUpper "std:charToUpper" (c))
(define-pr-op op-charToLower "std:charToLower" (c))
(define-pr-op op-charToInt "std:charToInt" (c))
(define-pr-op op-charFromInt "std:charFromInt" (code) :wrap :maybe)

(defun op-decPositive (n)
  (if (plusp n) +yes-dec+ +no-dec+))
(register-oracle "std:decPositive" op-decPositive)

(defun op-intMeasureStep (n)
  (declare (ignore n))
  +unit+)
(register-oracle "std:intMeasureStep" op-intMeasureStep)

(defun op-integerToFin (idx bound)
  (if (and (>= idx 0) (< idx bound))
      (rt-some idx)
      +none+))
(register-oracle "std:integerToFin" op-integerToFin)

(defun op-uint64ToFin (idx bound)
  (let ((u (logand idx #xFFFFFFFFFFFFFFFF)))
    (if (< u bound)
        (rt-some u)
        +none+)))
(register-oracle "std:uint64ToFin" op-uint64ToFin)

(defun op-natToFin (idx bound)
  (if (and (>= idx 0) (< idx bound))
      (rt-some idx)
      +none+))
(register-oracle "std:natToFin" op-natToFin)

(defun op-prefetchArray (arr idx)
  (declare (ignore arr idx))
  +unit+)
(register-oracle "std:prefetchArray" op-prefetchArray)

(defun require-mut-array (value op-id)
  (unless (cir-mut-array-p value)
    (runtime-error (format nil "expected MutArray in ~A" op-id)))
  value)

(defun require-read-slice (value op-id)
  (unless (cir-read-slice-p value)
    (runtime-error (format nil "expected ReadSlice in ~A" op-id)))
  value)

(defun op-mutArrayNew (n init)
  (unless (and (integerp n) (>= n 0))
    (runtime-error "mutArrayNew requires a non-negative length"))
  (make-cir-mut-array :data (make-array n :initial-element init)))
(register-oracle "std:mutArrayNew" op-mutArrayNew)

(defun op-mutArrayThaw (arr)
  (unless (cir-array-p arr)
    (runtime-error "expected Array in std:mutArrayThaw"))
  (make-cir-mut-array :data (copy-seq (cir-array-data arr))))
(register-oracle "std:mutArrayThaw" op-mutArrayThaw)

(defun op-mutArrayFreeze (marr)
  (require-mut-array marr "std:mutArrayFreeze")
  (make-cir-array :data (cir-mut-array-data marr)))
(register-oracle "std:mutArrayFreeze" op-mutArrayFreeze)

(defun op-mutArrayDispose (marr)
  (require-mut-array marr "std:mutArrayDispose")
  (release marr)
  +unit+)
(register-oracle "std:mutArrayDispose" op-mutArrayDispose)

(defun op-mutArrayGet (marr idx)
  (require-mut-array marr "std:mutArrayGet")
  (let ((data (cir-mut-array-data marr)))
    (unless (and (integerp idx) (>= idx 0) (< idx (length data)))
      (runtime-error "array index is out of bounds"))
    (vector (svref data idx) marr)))
(register-oracle "std:mutArrayGet" op-mutArrayGet)

(defun op-mutArraySet (marr idx val)
  (require-mut-array marr "std:mutArraySet")
  (let ((data (cir-mut-array-data marr)))
    (unless (and (integerp idx) (>= idx 0) (< idx (length data)))
      (runtime-error "array index is out of bounds"))
    (setf (svref data idx) val)
    marr))
(register-oracle "std:mutArraySet" op-mutArraySet)

(defun op-mutArraySwap (marr idx val)
  (require-mut-array marr "std:mutArraySwap")
  (let ((data (cir-mut-array-data marr)))
    (unless (and (integerp idx) (>= idx 0) (< idx (length data)))
      (runtime-error "array index is out of bounds"))
    (let ((old (svref data idx)))
      (setf (svref data idx) val)
      (vector old marr))))
(register-oracle "std:mutArraySwap" op-mutArraySwap)

(defun op-mutArrayCopyFromArray (dst dst-off src src-off len)
  (require-mut-array dst "std:mutArrayCopyFromArray")
  (unless (cir-array-p src)
    (runtime-error "expected Array in std:mutArrayCopyFromArray"))
  (let* ((dst-data (cir-mut-array-data dst))
         (src-data (cir-array-data src))
         (ok (and (integerp dst-off) (>= dst-off 0)
                  (integerp src-off) (>= src-off 0)
                  (integerp len) (>= len 0)
                  (<= (+ dst-off len) (length dst-data))
                  (<= (+ src-off len) (length src-data)))))
    (when ok
      (replace dst-data src-data
               :start1 dst-off :end1 (+ dst-off len)
               :start2 src-off :end2 (+ src-off len)))
    (vector (not (null ok)) dst)))
(register-oracle "std:mutArrayCopyFromArray" op-mutArrayCopyFromArray)

(defun op-mutArrayCopyFromSlice (dst dst-off src src-off len)
  (require-mut-array dst "std:mutArrayCopyFromSlice")
  (require-read-slice src "std:mutArrayCopyFromSlice")
  (let* ((dst-data (cir-mut-array-data dst))
         (src-data (cir-read-slice-data src))
         (ok (and (integerp dst-off) (>= dst-off 0)
                  (integerp src-off) (>= src-off 0)
                  (integerp len) (>= len 0)
                  (<= (+ dst-off len) (length dst-data))
                  (<= (+ src-off len) (length src-data)))))
    (when ok
      (replace dst-data src-data
               :start1 dst-off :end1 (+ dst-off len)
               :start2 src-off :end2 (+ src-off len)))
    (vector (not (null ok)) dst)))
(register-oracle "std:mutArrayCopyFromSlice" op-mutArrayCopyFromSlice)

(defun op-readSliceAt (slice idx)
  (require-read-slice slice "std:readSliceAt")
  (let ((data (cir-read-slice-data slice)))
    (unless (and (integerp idx) (>= idx 0) (< idx (length data)))
      (runtime-error "array index is out of bounds"))
    (svref data idx)))
(register-oracle "std:readSliceAt" op-readSliceAt)

(defun op-prefetchRead (slice idx)
  (declare (ignore idx))
  (require-read-slice slice "std:prefetchRead")
  +unit+)
(register-oracle "std:prefetchRead" op-prefetchRead)

(defun op-mutArrayWithReadView (marr fn)
  (require-mut-array marr "std:mutArrayWithReadView")
  (let* ((slice (make-cir-read-slice :data (cir-mut-array-data marr)))
         (res (funcall fn slice)))
    (vector res marr)))
(register-oracle "std:mutArrayWithReadView" op-mutArrayWithReadView)

(defun require-mut-slice (value op-id)
  (unless (cir-mut-slice-p value)
    (runtime-error (format nil "expected MutSlice in ~A" op-id)))
  value)

(defun op-mutSliceGet (slice idx)
  (require-mut-slice slice "std:mutSliceGet")
  (let ((data (cir-mut-slice-data slice))
        (offset (cir-mut-slice-offset slice))
        (len (cir-mut-slice-len slice)))
    (unless (and (integerp idx) (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
      (runtime-error "slice index is out of bounds"))
    (vector (svref data (+ offset idx)) slice)))
(register-oracle "std:mutSliceGet" op-mutSliceGet)

(defun op-mutSliceSet (slice idx val)
  (require-mut-slice slice "std:mutSliceSet")
  (let ((data (cir-mut-slice-data slice))
        (offset (cir-mut-slice-offset slice))
        (len (cir-mut-slice-len slice)))
    (unless (and (integerp idx) (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
      (runtime-error "slice index is out of bounds"))
    (setf (svref data (+ offset idx)) val)
    slice))
(register-oracle "std:mutSliceSet" op-mutSliceSet)

(defun op-mutSliceSwap (slice idx val)
  (require-mut-slice slice "std:mutSliceSwap")
  (let ((data (cir-mut-slice-data slice))
        (offset (cir-mut-slice-offset slice))
        (len (cir-mut-slice-len slice)))
    (unless (and (integerp idx) (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
      (runtime-error "slice index is out of bounds"))
    (let ((old (svref data (+ offset idx))))
      (setf (svref data (+ offset idx)) val)
      (vector old slice))))
(register-oracle "std:mutSliceSwap" op-mutSliceSwap)

(defun op-pred (n)
  (if (zerop n)
      +none+
      (rt-some (1- n))))
(register-oracle "std:pred" op-pred)

;; 128-bit portable SIMD oracles (:simd-v1)

(defun require-simd (value expected-kind op-id)
  (unless (and (cir-simd-p value) (eq (cir-simd-kind value) expected-kind))
    (runtime-error (format nil "expected ~A in ~A" expected-kind op-id)))
  (cir-simd-lanes value))

(defun require-mask (value expected-width op-id)
  (unless (and (cir-mask-p value) (= (cir-mask-width value) expected-width))
    (runtime-error (format nil "expected Mask~D in ~A" expected-width op-id)))
  (cir-mask-bits value))

(define-pr-op op-vec16u8Splat "std:vec16u8Splat" (x) :wrap :vec16u8)
(define-pr-op op-vec16u8FromArray "std:vec16u8FromArray" (arr)
  :check-err t :wrap :vec16u8
  :arg-forms ((progn
                (unless (cir-array-p arr)
                  (runtime-error "expected Array in std:vec16u8FromArray"))
                (cir-array-data arr))))
(define-pr-op op-vec16u8LoadRead "std:vec16u8LoadRead" (slice off)
  :wrap :maybe-vec16u8
  :arg-forms ((cir-read-slice-data (require-read-slice slice "std:vec16u8LoadRead")) off))
(define-pr-op op-vec16u8LaneAt "std:vec16u8LaneAt" (v idx)
  :check-err t
  :arg-forms ((require-simd v :vec16u8 "std:vec16u8LaneAt") idx))
(define-pr-op op-vec16u8WithLane "std:vec16u8WithLane" (v idx val)
  :check-err t :wrap :vec16u8
  :arg-forms ((require-simd v :vec16u8 "std:vec16u8WithLane") idx val))
(define-pr-op op-vec16u8CmpEq "std:vec16u8CmpEq" (a b)
  :wrap :mask16
  :arg-forms ((require-simd a :vec16u8 "std:vec16u8CmpEq")
              (require-simd b :vec16u8 "std:vec16u8CmpEq")))
(define-pr-op op-vec16u8CmpLt "std:vec16u8CmpLt" (a b)
  :wrap :mask16
  :arg-forms ((require-simd a :vec16u8 "std:vec16u8CmpLt")
              (require-simd b :vec16u8 "std:vec16u8CmpLt")))
(define-pr-op op-vec16u8BitAnd "std:vec16u8BitAnd" (a b)
  :wrap :vec16u8
  :arg-forms ((require-simd a :vec16u8 "std:vec16u8BitAnd")
              (require-simd b :vec16u8 "std:vec16u8BitAnd")))
(define-pr-op op-vec16u8BitOr "std:vec16u8BitOr" (a b)
  :wrap :vec16u8
  :arg-forms ((require-simd a :vec16u8 "std:vec16u8BitOr")
              (require-simd b :vec16u8 "std:vec16u8BitOr")))
(define-pr-op op-vec16u8BitXor "std:vec16u8BitXor" (a b)
  :wrap :vec16u8
  :arg-forms ((require-simd a :vec16u8 "std:vec16u8BitXor")
              (require-simd b :vec16u8 "std:vec16u8BitXor")))
(define-pr-op op-vec16u8Select "std:vec16u8Select" (m a b)
  :wrap :vec16u8
  :arg-forms ((require-mask m 16 "std:vec16u8Select")
              (require-simd a :vec16u8 "std:vec16u8Select")
              (require-simd b :vec16u8 "std:vec16u8Select")))
(define-pr-op op-mask16ToBitmask "std:mask16ToBitmask" (m)
  :arg-forms ((require-mask m 16 "std:mask16ToBitmask")))
(define-pr-op op-mask16Any "std:mask16Any" (m)
  :wrap :bool
  :arg-forms ((require-mask m 16 "std:mask16Any")))
(define-pr-op op-mask16All "std:mask16All" (m)
  :wrap :bool
  :arg-forms ((require-mask m 16 "std:mask16All")))

(define-pr-op op-vec4f32Splat "std:vec4f32Splat" (x) :wrap :vec4f32)
(define-pr-op op-vec4f32From4 "std:vec4f32From4" (a b c d) :wrap :vec4f32)
(define-pr-op op-vec4f32LaneAt "std:vec4f32LaneAt" (v idx)
  :check-err t
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32LaneAt") idx))
(define-pr-op op-vec4f32WithLane "std:vec4f32WithLane" (v idx val)
  :check-err t :wrap :vec4f32
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32WithLane") idx val))
(define-pr-op op-vec4f32Add "std:vec4f32Add" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Add")
              (require-simd b :vec4f32 "std:vec4f32Add")))
(define-pr-op op-vec4f32Sub "std:vec4f32Sub" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Sub")
              (require-simd b :vec4f32 "std:vec4f32Sub")))
(define-pr-op op-vec4f32Mul "std:vec4f32Mul" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Mul")
              (require-simd b :vec4f32 "std:vec4f32Mul")))
(define-pr-op op-vec4f32Div "std:vec4f32Div" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Div")
              (require-simd b :vec4f32 "std:vec4f32Div")))
(define-pr-op op-vec4f32Sqrt "std:vec4f32Sqrt" (v)
  :wrap :vec4f32
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32Sqrt")))
(define-pr-op op-vec4f32Abs "std:vec4f32Abs" (v)
  :wrap :vec4f32
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32Abs")))
(define-pr-op op-vec4f32Neg "std:vec4f32Neg" (v)
  :wrap :vec4f32
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32Neg")))
(define-pr-op op-vec4f32Min "std:vec4f32Min" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Min")
              (require-simd b :vec4f32 "std:vec4f32Min")))
(define-pr-op op-vec4f32Max "std:vec4f32Max" (a b)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Max")
              (require-simd b :vec4f32 "std:vec4f32Max")))
(define-pr-op op-vec4f32Fma "std:vec4f32Fma" (a b c)
  :wrap :vec4f32
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32Fma")
              (require-simd b :vec4f32 "std:vec4f32Fma")
              (require-simd c :vec4f32 "std:vec4f32Fma")))
(define-pr-op op-vec4f32ReduceAdd "std:vec4f32ReduceAdd" (v)
  :arg-forms ((require-simd v :vec4f32 "std:vec4f32ReduceAdd")))
(define-pr-op op-vec4f32CmpEq "std:vec4f32CmpEq" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32CmpEq")
              (require-simd b :vec4f32 "std:vec4f32CmpEq")))
(define-pr-op op-vec4f32CmpLt "std:vec4f32CmpLt" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32CmpLt")
              (require-simd b :vec4f32 "std:vec4f32CmpLt")))
(define-pr-op op-vec4f32CmpLe "std:vec4f32CmpLe" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4f32 "std:vec4f32CmpLe")
              (require-simd b :vec4f32 "std:vec4f32CmpLe")))
(define-pr-op op-vec4f32Select "std:vec4f32Select" (m a b)
  :wrap :vec4f32
  :arg-forms ((require-mask m 4 "std:vec4f32Select")
              (require-simd a :vec4f32 "std:vec4f32Select")
              (require-simd b :vec4f32 "std:vec4f32Select")))
(define-pr-op op-mask4ToBitmask "std:mask4ToBitmask" (m)
  :arg-forms ((require-mask m 4 "std:mask4ToBitmask")))
(define-pr-op op-mask4Any "std:mask4Any" (m)
  :wrap :bool
  :arg-forms ((require-mask m 4 "std:mask4Any")))
(define-pr-op op-mask4All "std:mask4All" (m)
  :wrap :bool
  :arg-forms ((require-mask m 4 "std:mask4All")))

(define-pr-op op-vec2f64Splat "std:vec2f64Splat" (x) :wrap :vec2f64)
(define-pr-op op-vec2f64From2 "std:vec2f64From2" (a b) :wrap :vec2f64)
(define-pr-op op-vec2f64LaneAt "std:vec2f64LaneAt" (v idx)
  :check-err t
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64LaneAt") idx))
(define-pr-op op-vec2f64WithLane "std:vec2f64WithLane" (v idx val)
  :check-err t :wrap :vec2f64
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64WithLane") idx val))
(define-pr-op op-vec2f64Add "std:vec2f64Add" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Add")
              (require-simd b :vec2f64 "std:vec2f64Add")))
(define-pr-op op-vec2f64Sub "std:vec2f64Sub" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Sub")
              (require-simd b :vec2f64 "std:vec2f64Sub")))
(define-pr-op op-vec2f64Mul "std:vec2f64Mul" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Mul")
              (require-simd b :vec2f64 "std:vec2f64Mul")))
(define-pr-op op-vec2f64Div "std:vec2f64Div" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Div")
              (require-simd b :vec2f64 "std:vec2f64Div")))
(define-pr-op op-vec2f64Sqrt "std:vec2f64Sqrt" (v)
  :wrap :vec2f64
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64Sqrt")))
(define-pr-op op-vec2f64Abs "std:vec2f64Abs" (v)
  :wrap :vec2f64
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64Abs")))
(define-pr-op op-vec2f64Neg "std:vec2f64Neg" (v)
  :wrap :vec2f64
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64Neg")))
(define-pr-op op-vec2f64Min "std:vec2f64Min" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Min")
              (require-simd b :vec2f64 "std:vec2f64Min")))
(define-pr-op op-vec2f64Max "std:vec2f64Max" (a b)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Max")
              (require-simd b :vec2f64 "std:vec2f64Max")))
(define-pr-op op-vec2f64Fma "std:vec2f64Fma" (a b c)
  :wrap :vec2f64
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64Fma")
              (require-simd b :vec2f64 "std:vec2f64Fma")
              (require-simd c :vec2f64 "std:vec2f64Fma")))
(define-pr-op op-vec2f64ReduceAdd "std:vec2f64ReduceAdd" (v)
  :arg-forms ((require-simd v :vec2f64 "std:vec2f64ReduceAdd")))
(define-pr-op op-vec2f64CmpEq "std:vec2f64CmpEq" (a b)
  :wrap :mask2
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64CmpEq")
              (require-simd b :vec2f64 "std:vec2f64CmpEq")))
(define-pr-op op-vec2f64CmpLt "std:vec2f64CmpLt" (a b)
  :wrap :mask2
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64CmpLt")
              (require-simd b :vec2f64 "std:vec2f64CmpLt")))
(define-pr-op op-vec2f64CmpLe "std:vec2f64CmpLe" (a b)
  :wrap :mask2
  :arg-forms ((require-simd a :vec2f64 "std:vec2f64CmpLe")
              (require-simd b :vec2f64 "std:vec2f64CmpLe")))
(define-pr-op op-vec2f64Select "std:vec2f64Select" (m a b)
  :wrap :vec2f64
  :arg-forms ((require-mask m 2 "std:vec2f64Select")
              (require-simd a :vec2f64 "std:vec2f64Select")
              (require-simd b :vec2f64 "std:vec2f64Select")))
(define-pr-op op-mask2ToBitmask "std:mask2ToBitmask" (m)
  :arg-forms ((require-mask m 2 "std:mask2ToBitmask")))
(define-pr-op op-mask2Any "std:mask2Any" (m)
  :wrap :bool
  :arg-forms ((require-mask m 2 "std:mask2Any")))
(define-pr-op op-mask2All "std:mask2All" (m)
  :wrap :bool
  :arg-forms ((require-mask m 2 "std:mask2All")))

(define-pr-op op-vec4i32Splat "std:vec4i32Splat" (x) :wrap :vec4i32)
(define-pr-op op-vec4i32From4 "std:vec4i32From4" (a b c d) :wrap :vec4i32)
(define-pr-op op-vec4i32LaneAt "std:vec4i32LaneAt" (v idx)
  :check-err t
  :arg-forms ((require-simd v :vec4i32 "std:vec4i32LaneAt") idx))
(define-pr-op op-vec4i32WithLane "std:vec4i32WithLane" (v idx val)
  :check-err t :wrap :vec4i32
  :arg-forms ((require-simd v :vec4i32 "std:vec4i32WithLane") idx val))
(define-pr-op op-vec4i32Add "std:vec4i32Add" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32Add")
              (require-simd b :vec4i32 "std:vec4i32Add")))
(define-pr-op op-vec4i32Sub "std:vec4i32Sub" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32Sub")
              (require-simd b :vec4i32 "std:vec4i32Sub")))
(define-pr-op op-vec4i32Mul "std:vec4i32Mul" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32Mul")
              (require-simd b :vec4i32 "std:vec4i32Mul")))
(define-pr-op op-vec4i32BitAnd "std:vec4i32BitAnd" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32BitAnd")
              (require-simd b :vec4i32 "std:vec4i32BitAnd")))
(define-pr-op op-vec4i32BitOr "std:vec4i32BitOr" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32BitOr")
              (require-simd b :vec4i32 "std:vec4i32BitOr")))
(define-pr-op op-vec4i32BitXor "std:vec4i32BitXor" (a b)
  :wrap :vec4i32
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32BitXor")
              (require-simd b :vec4i32 "std:vec4i32BitXor")))
(define-pr-op op-vec4i32CmpEq "std:vec4i32CmpEq" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32CmpEq")
              (require-simd b :vec4i32 "std:vec4i32CmpEq")))
(define-pr-op op-vec4i32CmpLt "std:vec4i32CmpLt" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4i32 "std:vec4i32CmpLt")
              (require-simd b :vec4i32 "std:vec4i32CmpLt")))
(define-pr-op op-vec4i32Select "std:vec4i32Select" (m a b)
  :wrap :vec4i32
  :arg-forms ((require-mask m 4 "std:vec4i32Select")
              (require-simd a :vec4i32 "std:vec4i32Select")
              (require-simd b :vec4i32 "std:vec4i32Select")))
(define-pr-op op-vec4i32ReduceAdd "std:vec4i32ReduceAdd" (v)
  :arg-forms ((require-simd v :vec4i32 "std:vec4i32ReduceAdd")))

(define-pr-op op-vec4u32Splat "std:vec4u32Splat" (x) :wrap :vec4u32)
(define-pr-op op-vec4u32From4 "std:vec4u32From4" (a b c d) :wrap :vec4u32)
(define-pr-op op-vec4u32LaneAt "std:vec4u32LaneAt" (v idx)
  :check-err t
  :arg-forms ((require-simd v :vec4u32 "std:vec4u32LaneAt") idx))
(define-pr-op op-vec4u32WithLane "std:vec4u32WithLane" (v idx val)
  :check-err t :wrap :vec4u32
  :arg-forms ((require-simd v :vec4u32 "std:vec4u32WithLane") idx val))
(define-pr-op op-vec4u32Add "std:vec4u32Add" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32Add")
              (require-simd b :vec4u32 "std:vec4u32Add")))
(define-pr-op op-vec4u32Sub "std:vec4u32Sub" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32Sub")
              (require-simd b :vec4u32 "std:vec4u32Sub")))
(define-pr-op op-vec4u32Mul "std:vec4u32Mul" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32Mul")
              (require-simd b :vec4u32 "std:vec4u32Mul")))
(define-pr-op op-vec4u32BitAnd "std:vec4u32BitAnd" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32BitAnd")
              (require-simd b :vec4u32 "std:vec4u32BitAnd")))
(define-pr-op op-vec4u32BitOr "std:vec4u32BitOr" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32BitOr")
              (require-simd b :vec4u32 "std:vec4u32BitOr")))
(define-pr-op op-vec4u32BitXor "std:vec4u32BitXor" (a b)
  :wrap :vec4u32
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32BitXor")
              (require-simd b :vec4u32 "std:vec4u32BitXor")))
(define-pr-op op-vec4u32CmpEq "std:vec4u32CmpEq" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32CmpEq")
              (require-simd b :vec4u32 "std:vec4u32CmpEq")))
(define-pr-op op-vec4u32CmpLt "std:vec4u32CmpLt" (a b)
  :wrap :mask4
  :arg-forms ((require-simd a :vec4u32 "std:vec4u32CmpLt")
              (require-simd b :vec4u32 "std:vec4u32CmpLt")))
(define-pr-op op-vec4u32Select "std:vec4u32Select" (m a b)
  :wrap :vec4u32
  :arg-forms ((require-mask m 4 "std:vec4u32Select")
              (require-simd a :vec4u32 "std:vec4u32Select")
              (require-simd b :vec4u32 "std:vec4u32Select")))
(define-pr-op op-vec4u32ReduceAdd "std:vec4u32ReduceAdd" (v)
  :arg-forms ((require-simd v :vec4u32 "std:vec4u32ReduceAdd")))

;; Effect validation helpers

(defun require-io (value)
  (unless (cir-io-p value)
    (runtime-error "expected IO token"))
  value)

(defun require-world (value expected-state)
  (unless (and (cir-world-p value)
               (eq (cir-world-state value) expected-state))
    (runtime-error (format nil "expected OSWorld in state ~S" expected-state)))
  value)

(defun require-open-reader (value)
  (unless (cir-reader-p value)
    (runtime-error "expected Reader handle"))
  (when (cir-reader-closed-p value)
    (runtime-error "use after release"))
  value)

(defun require-open-writer (value)
  (unless (cir-writer-p value)
    (runtime-error "expected Writer handle"))
  (when (cir-writer-closed-p value)
    (runtime-error "use after release"))
  value)

;; Sequential effect oracles (32)

(defun op-mutArrayWithReadViewIO (marr fn io)
  (require-mut-array marr "std:mutArrayWithReadViewIO")
  (require-io io)
  (let* ((slice (make-cir-read-slice :data (cir-mut-array-data marr)))
         (cb-res (funcall fn slice io)))
    (unless (and (simple-vector-p cb-res) (= 2 (length cb-res)))
      (runtime-error "mutArrayWithReadViewIO callback must return { result, io } record"))
    (vector (svref cb-res 0) marr (svref cb-res 1))))
(register-oracle "std:mutArrayWithReadViewIO" op-mutArrayWithReadViewIO)

(defun op-parJoin (left-fn right-fn io)
  (require-io io)
  (let* ((left-val (funcall left-fn))
         (right-val (funcall right-fn)))
    (vector left-val right-val io)))
(register-oracle "std:parJoin" op-parJoin)

(defun op-parSplit (n m marr left-fn right-fn io)
  (require-mut-array marr "std:parSplit")
  (require-io io)
  (let ((data (cir-mut-array-data marr)))
    (unless (and (integerp n) (>= n 0)
                 (integerp m) (>= m 0)
                 (= (+ n m) (length data)))
      (runtime-error "parSplit lengths do not match MutArray length"))
    (let* ((slice1 (make-cir-mut-slice :data data :offset 0 :len n))
           (slice2 (make-cir-mut-slice :data data :offset n :len m))
           (rec1 (funcall left-fn slice1))
           (rec2 (funcall right-fn slice2)))
      (unless (and (simple-vector-p rec1) (= 2 (length rec1)))
        (runtime-error "parSplit left callback must return { result, slice } record"))
      (unless (and (simple-vector-p rec2) (= 2 (length rec2)))
        (runtime-error "parSplit right callback must return { result, slice } record"))
      (vector marr (svref rec1 0) (svref rec2 0) io))))
(register-oracle "std:parSplit" op-parSplit)

(defun op-parForBlocks (num-blocks init-fn step-fn io)
  (require-io io)
  (unless (and (integerp num-blocks) (>= num-blocks 0))
    (runtime-error "expected non-negative Nat in std:parForBlocks"))
  (if (zerop num-blocks)
      (vector +nil+ io)
      (let ((acc (funcall init-fn)))
        (dotimes (i num-blocks)
          (setf acc (funcall step-fn acc i)))
        (vector (rt-cons acc +nil+) io))))
(register-oracle "std:parForBlocks" op-parForBlocks)

(defun op-osStart (world)
  (require-world world :ready)
  (vector (make-cir-world :state :running)
          +io+
          (rt-list-from-cl *cli-args*)))
(register-oracle "std:osStart" op-osStart)

(defun op-osPrint (text io)
  (require-io io)
  (pr:write-and-flush text *standard-output* nil)
  (vector +unit+ io))
(register-oracle "std:osPrint" op-osPrint)

(defun op-osPrintLine (text io)
  (require-io io)
  (pr:write-and-flush text *standard-output* t)
  (vector +unit+ io))
(register-oracle "std:osPrintLine" op-osPrintLine)

(defun op-osPrintErr (text io)
  (require-io io)
  (pr:write-and-flush text *error-output* nil)
  (vector +unit+ io))
(register-oracle "std:osPrintErr" op-osPrintErr)

(defun op-osPrintLineErr (text io)
  (require-io io)
  (pr:write-and-flush text *error-output* t)
  (vector +unit+ io))
(register-oracle "std:osPrintLineErr" op-osPrintLineErr)

(defun op-osReadLine (io)
  (require-io io)
  (vector (rt-readline-from-stream *standard-input*) io))
(register-oracle "std:osReadLine" op-osReadLine)

(defun op-osRandomInt (lo hi io)
  (require-io io)
  (multiple-value-bind (value err) (pr:random-int-in-range lo hi *rt-random-state*)
    (check-pr-err err "std:osRandomInt")
    (vector value io)))
(register-oracle "std:osRandomInt" op-osRandomInt)

(defun op-osExit (world io)
  (require-world world :running)
  (require-io io)
  (setf *exit-code* 0)
  (make-cir-world :state :done))
(register-oracle "std:osExit" op-osExit)

(defun op-osExitWithCode (world code io)
  (require-world world :running)
  (require-io io)
  (check-pr-err (pr:exit-code-error :exit code) "std:osExitWithCode")
  (setf *exit-code* code)
  (make-cir-world :state :done))
(register-oracle "std:osExitWithCode" op-osExitWithCode)

(defun op-osExitFailure (world code io)
  (require-world world :running)
  (require-io io)
  (check-pr-err (pr:exit-code-error :exit-failure code) "std:osExitFailure")
  (setf *exit-code* code)
  (make-cir-world :state :done))
(register-oracle "std:osExitFailure" op-osExitFailure)

(defun op-osStdin (io)
  (require-io io)
  (vector (make-cir-reader :stream *standard-input* :standard-p t :closed-p nil) io))
(register-oracle "std:osStdin" op-osStdin)

(defun op-osStdout (io)
  (require-io io)
  (vector (make-cir-writer :stream *standard-output* :standard-p t :closed-p nil) io))
(register-oracle "std:osStdout" op-osStdout)

(defun op-osStderr (io)
  (require-io io)
  (vector (make-cir-writer :stream *error-output* :standard-p t :closed-p nil) io))
(register-oracle "std:osStderr" op-osStderr)

(defun op-osOpenRead (path io)
  (require-io io)
  (multiple-value-bind (stream err) (pr:open-reader path)
    (vector (if err
                (make-ctor 0 "OpenReaderFailed" nil (vector (rt-io-error-from-pr err)))
                (make-ctor 1 "OpenedReader" nil
                           (vector (make-cir-reader :stream stream))))
            io)))
(register-oracle "std:osOpenRead" op-osOpenRead)

(defun op-osOpenWrite (path io)
  (require-io io)
  (multiple-value-bind (stream err) (pr:open-writer path nil)
    (vector (if err
                (make-ctor 0 "OpenWriterFailed" nil (vector (rt-io-error-from-pr err)))
                (make-ctor 1 "OpenedWriter" nil
                           (vector (make-cir-writer :stream stream))))
            io)))
(register-oracle "std:osOpenWrite" op-osOpenWrite)

(defun op-osOpenAppend (path io)
  (require-io io)
  (multiple-value-bind (stream err) (pr:open-writer path t)
    (vector (if err
                (make-ctor 0 "OpenWriterFailed" nil (vector (rt-io-error-from-pr err)))
                (make-ctor 1 "OpenedWriter" nil
                           (vector (make-cir-writer :stream stream))))
            io)))
(register-oracle "std:osOpenAppend" op-osOpenAppend)

(defun op-osReadFile (path io)
  (require-io io)
  (multiple-value-bind (text err) (pr:read-file-string path)
    (vector (if err (rt-err (rt-io-error-from-pr err)) (rt-ok text)) io)))
(register-oracle "std:osReadFile" op-osReadFile)

(defun op-osWriteFile (path content io)
  (require-io io)
  (multiple-value-bind (value err) (pr:write-file-string path content nil)
    (declare (ignore value))
    (vector (rt-unit-result err) io)))
(register-oracle "std:osWriteFile" op-osWriteFile)

(defun op-osAppendFile (path content io)
  (require-io io)
  (multiple-value-bind (value err) (pr:write-file-string path content t)
    (declare (ignore value))
    (vector (rt-unit-result err) io)))
(register-oracle "std:osAppendFile" op-osAppendFile)

(defun op-osExists (path io)
  (require-io io)
  (multiple-value-bind (exists err) (pr:path-exists-p path)
    (vector (if err (rt-err (rt-io-error-from-pr err)) (rt-ok exists)) io)))
(register-oracle "std:osExists" op-osExists)

(defun op-osListDir (path io)
  (require-io io)
  (multiple-value-bind (names err) (pr:list-directory-names path)
    (vector (if err
                (rt-err (rt-io-error-from-pr err))
                (rt-ok (rt-list-from-cl names)))
            io)))
(register-oracle "std:osListDir" op-osListDir)

(defun op-osGetEnv (name io)
  (require-io io)
  (multiple-value-bind (value ok) (pr:get-env name)
    (vector (if ok (rt-some value) +none+) io)))
(register-oracle "std:osGetEnv" op-osGetEnv)

(defun op-osCurrentTimeMillis (io)
  (require-io io)
  (vector (pr:current-time-millis) io))
(register-oracle "std:osCurrentTimeMillis" op-osCurrentTimeMillis)

(defun op-readerReadLine (reader io)
  (require-open-reader reader)
  (require-io io)
  (vector (rt-readline-from-stream (cir-reader-stream reader)) reader io))
(register-oracle "std:readerReadLine" op-readerReadLine)

(defun op-readerReadAll (reader io)
  (require-open-reader reader)
  (require-io io)
  (multiple-value-bind (text err) (pr:read-all-from (cir-reader-stream reader))
    (vector (if err (rt-err (rt-io-error-from-pr err)) (rt-ok text)) reader io)))
(register-oracle "std:readerReadAll" op-readerReadAll)

(defun op-readerReadAllLines (reader io)
  (require-open-reader reader)
  (require-io io)
  (multiple-value-bind (lines err)
      (pr:read-all-lines-from (cir-reader-stream reader))
    (vector (if err
                (rt-err (rt-io-error-from-pr err))
                (rt-ok (rt-list-from-cl lines)))
            reader io)))
(register-oracle "std:readerReadAllLines" op-readerReadAllLines)

(defun op-readerClose (reader io)
  (require-open-reader reader)
  (require-io io)
  (multiple-value-bind (closed err)
      (pr:close-reader-stream (cir-reader-stream reader)
                              (cir-reader-standard-p reader)
                              (cir-reader-closed-p reader))
    (setf (cir-reader-closed-p reader) closed)
    (vector (rt-unit-result err) io)))
(register-oracle "std:readerClose" op-readerClose)

(defun op-writerWriteString (writer text io)
  (require-open-writer writer)
  (require-io io)
  (multiple-value-bind (value err)
      (pr:write-string-to text (cir-writer-stream writer) nil)
    (declare (ignore value))
    (vector (rt-unit-result err) writer io)))
(register-oracle "std:writerWriteString" op-writerWriteString)

(defun op-writerWriteLine (writer text io)
  (require-open-writer writer)
  (require-io io)
  (multiple-value-bind (value err)
      (pr:write-string-to text (cir-writer-stream writer) t)
    (declare (ignore value))
    (vector (rt-unit-result err) writer io)))
(register-oracle "std:writerWriteLine" op-writerWriteLine)

(defun op-writerFlush (writer io)
  (require-open-writer writer)
  (require-io io)
  (multiple-value-bind (value err)
      (pr:flush-stream (cir-writer-stream writer))
    (declare (ignore value))
    (vector (rt-unit-result err) writer io)))
(register-oracle "std:writerFlush" op-writerFlush)

(defun op-writerClose (writer io)
  (require-open-writer writer)
  (require-io io)
  (multiple-value-bind (closed err)
      (pr:close-writer-stream (cir-writer-stream writer)
                              (cir-writer-standard-p writer)
                              (cir-writer-closed-p writer))
    (setf (cir-writer-closed-p writer) closed)
    (vector (rt-unit-result err) io)))
(register-oracle "std:writerClose" op-writerClose)

;; Atomic oracles (10, sequential semantics in CL runtime)

(defun require-atomic-bool (value op-id)
  (unless (cir-atomic-bool-p value)
    (runtime-error (format nil "expected AtomicBool handle in ~A" op-id)))
  value)

(defun require-atomic-u64 (value op-id)
  (unless (cir-atomic-u64-p value)
    (runtime-error (format nil "expected AtomicU64 handle in ~A" op-id)))
  value)

(defun require-bool-value (value op-id)
  (unless (typep value 'boolean)
    (runtime-error (format nil "expected Bool argument in ~A" op-id)))
  (not (null value)))

(defun require-u64-value (value op-id)
  (unless (integerp value)
    (runtime-error (format nil "expected UInt64 argument in ~A" op-id)))
  (logand value #xFFFFFFFFFFFFFFFF))

(defun require-memory-order (value op-id)
  (unless (and (cir-ctor-p value)
               (zerop (length (ctor-slots value))))
    (runtime-error (format nil "expected MemoryOrder argument in ~A" op-id)))
  (let ((tag (ctor-tag value))
        (name (ctor-name value)))
    (cond
      ((and (eql tag 0) (or (null name) (string= name "AcqRel"))) :acq-rel)
      ((and (eql tag 1) (or (null name) (string= name "Relaxed"))) :relaxed)
      ((and (eql tag 2) (or (null name) (string= name "SeqCst"))) :seq-cst)
      (t
       (runtime-error (format nil "expected MemoryOrder argument in ~A" op-id))))))

(defun op-atomicBoolNew (init io)
  (let ((b (require-bool-value init "std:atomicBoolNew")))
    (require-io io)
    (vector (make-cir-atomic-bool :value b) io)))
(register-oracle "std:atomicBoolNew" op-atomicBoolNew)

(defun op-atomicBoolLoad (cell order io)
  (require-atomic-bool cell "std:atomicBoolLoad")
  (require-memory-order order "std:atomicBoolLoad")
  (require-io io)
  (vector (not (null (cir-atomic-bool-value cell))) io))
(register-oracle "std:atomicBoolLoad" op-atomicBoolLoad)

(defun op-atomicBoolStore (cell value order io)
  (require-atomic-bool cell "std:atomicBoolStore")
  (let ((b (require-bool-value value "std:atomicBoolStore")))
    (require-memory-order order "std:atomicBoolStore")
    (require-io io)
    (setf (cir-atomic-bool-value cell) b)
    io))
(register-oracle "std:atomicBoolStore" op-atomicBoolStore)

(defun op-atomicBoolCompareExchange (cell expected desired order io)
  (require-atomic-bool cell "std:atomicBoolCompareExchange")
  (let ((exp (require-bool-value expected "std:atomicBoolCompareExchange"))
        (des (require-bool-value desired "std:atomicBoolCompareExchange")))
    (require-memory-order order "std:atomicBoolCompareExchange")
    (require-io io)
    (let* ((cur (not (null (cir-atomic-bool-value cell))))
           (ok (eq cur exp)))
      (when ok
        (setf (cir-atomic-bool-value cell) des))
      (vector ok cur io))))
(register-oracle "std:atomicBoolCompareExchange" op-atomicBoolCompareExchange)

(defun op-atomicU64New (init io)
  (let ((v (require-u64-value init "std:atomicU64New")))
    (require-io io)
    (vector (make-cir-atomic-u64 :value v) io)))
(register-oracle "std:atomicU64New" op-atomicU64New)

(defun op-atomicU64Load (cell order io)
  (require-atomic-u64 cell "std:atomicU64Load")
  (require-memory-order order "std:atomicU64Load")
  (require-io io)
  (vector (cir-atomic-u64-value cell) io))
(register-oracle "std:atomicU64Load" op-atomicU64Load)

(defun op-atomicU64Store (cell value order io)
  (require-atomic-u64 cell "std:atomicU64Store")
  (let ((v (require-u64-value value "std:atomicU64Store")))
    (require-memory-order order "std:atomicU64Store")
    (require-io io)
    (setf (cir-atomic-u64-value cell) v)
    io))
(register-oracle "std:atomicU64Store" op-atomicU64Store)

(defun op-atomicU64FetchAdd (cell delta order io)
  (require-atomic-u64 cell "std:atomicU64FetchAdd")
  (let ((d (require-u64-value delta "std:atomicU64FetchAdd")))
    (require-memory-order order "std:atomicU64FetchAdd")
    (require-io io)
    (let ((prev (cir-atomic-u64-value cell)))
      (setf (cir-atomic-u64-value cell)
            (logand (+ prev d) #xFFFFFFFFFFFFFFFF))
      (vector prev io))))
(register-oracle "std:atomicU64FetchAdd" op-atomicU64FetchAdd)

(defun op-atomicU64FetchSub (cell delta order io)
  (require-atomic-u64 cell "std:atomicU64FetchSub")
  (let ((d (require-u64-value delta "std:atomicU64FetchSub")))
    (require-memory-order order "std:atomicU64FetchSub")
    (require-io io)
    (let ((prev (cir-atomic-u64-value cell)))
      (setf (cir-atomic-u64-value cell)
            (logand (- prev d) #xFFFFFFFFFFFFFFFF))
      (vector prev io))))
(register-oracle "std:atomicU64FetchSub" op-atomicU64FetchSub)

(defun op-atomicU64CompareExchange (cell expected desired order io)
  (require-atomic-u64 cell "std:atomicU64CompareExchange")
  (let ((exp (require-u64-value expected "std:atomicU64CompareExchange"))
        (des (require-u64-value desired "std:atomicU64CompareExchange")))
    (require-memory-order order "std:atomicU64CompareExchange")
    (require-io io)
    (let* ((cur (cir-atomic-u64-value cell))
           (ok (= cur exp)))
      (when ok
        (setf (cir-atomic-u64-value cell) des))
      (vector ok cur io))))
(register-oracle "std:atomicU64CompareExchange" op-atomicU64CompareExchange)

;; Concurrency oracles (7, intentionally unsupported in the sequential runtime)

(defmacro define-unsupported-concurrency-oracle (fn-name id)
  `(progn
     (defun ,fn-name (&rest args)
       (declare (ignore args))
       (runtime-error ,(concatenate 'string "unsupported concurrency oracle: " id)))
     (register-oracle ,id ,fn-name)))

(define-unsupported-concurrency-oracle op-spawn "std:spawn")
(define-unsupported-concurrency-oracle op-actorSend "std:actorSend")
(define-unsupported-concurrency-oracle op-actorStop "std:actorStop")
(define-unsupported-concurrency-oracle op-actorJoin "std:actorJoin")
(define-unsupported-concurrency-oracle op-channel "std:channel")
(define-unsupported-concurrency-oracle op-channelSend "std:channelSend")
(define-unsupported-concurrency-oracle op-channelRecv "std:channelRecv")
