(in-package #:castam)

;; Non-numeric builtin primitive type surface names. Numeric names and aliases
;; come from *builtin-numeric-types* and *builtin-type-aliases* in builtins.lisp.
(defparameter *builtin-extra-type-name-pairs*
  (list (cons "String" "std:String")
        (cons "Char" "std:Char")
        (cons "Bool" *bool-type-id*)
        (cons "Nat" "std:Nat")
        (cons "Void" "std:Void")
        (cons "Unit" "std:Unit")
        (cons "IO" "std:IO")
        (cons "World" "std:World")
        (cons "TypeUniverse" "std:TypeUniverse")
        (cons "Equal" *equal-type-id*)))

(defun builtin-primitive-type-name-alist ()
  (append (builtin-type-name-alist) *builtin-extra-type-name-pairs*))

;; Versioned oracle semantics table. Runtime handlers read parameters from here
;; so host-specific choices are pinned in one versioned place.
;; Position unit conventions that pair with these entries:
;; - String runtime indices: 0-based Unicode code point index; stringLength
;;   counts code points. Source `span` columns are 1-based code point columns
;;   (1-based lines). LSP wire `character` is 0-based UTF-16 code unit, converted
;;   explicitly by the LSP layer.
(defparameter *oracle-semantics-versions*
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

(defun oracle-semantics-entry (domain)
  (cdr (assoc domain *oracle-semantics-versions* :test #'eq)))

(defun oracle-semantics-option (domain key)
  (getf (oracle-semantics-entry domain) key))

(defstruct oracle-spec
  id
  purity
  total-p
  unrestricted-p
  runtime-handler-p
  kind
  semantics-domain)

(defparameter *prelude-opaque-oracle-names*
  '("Reader" "Writer" "Array" "MutArray" "ReadSlice" "MutSlice"
    "Seed" "Actor" "Join" "Sender" "Receiver" "AtomicBool" "AtomicU64"
    "Positive"
    "Vec16u8" "Mask16" "Vec4f32" "Mask4" "Vec2f64" "Mask2" "Vec4i32" "Vec4u32"))

(defparameter *prelude-simd-oracle-names*
  '("vec16u8Splat" "vec16u8FromArray" "vec16u8LoadRead"
    "vec16u8LaneAt" "vec16u8WithLane"
    "vec16u8CmpEq" "vec16u8CmpLt"
    "vec16u8BitAnd" "vec16u8BitOr" "vec16u8BitXor" "vec16u8Select"
    "mask16ToBitmask" "mask16Any" "mask16All"
    "vec4f32Splat" "vec4f32From4" "vec4f32LaneAt" "vec4f32WithLane"
    "vec4f32Add" "vec4f32Sub" "vec4f32Mul" "vec4f32Div"
    "vec4f32Sqrt" "vec4f32Abs" "vec4f32Neg"
    "vec4f32Min" "vec4f32Max" "vec4f32Fma" "vec4f32ReduceAdd"
    "vec4f32CmpEq" "vec4f32CmpLt" "vec4f32CmpLe" "vec4f32Select"
    "mask4ToBitmask" "mask4Any" "mask4All"
    "vec2f64Splat" "vec2f64From2" "vec2f64LaneAt" "vec2f64WithLane"
    "vec2f64Add" "vec2f64Sub" "vec2f64Mul" "vec2f64Div"
    "vec2f64Sqrt" "vec2f64Abs" "vec2f64Neg"
    "vec2f64Min" "vec2f64Max" "vec2f64Fma" "vec2f64ReduceAdd"
    "vec2f64CmpEq" "vec2f64CmpLt" "vec2f64CmpLe" "vec2f64Select"
    "mask2ToBitmask" "mask2Any" "mask2All"
    "vec4i32Splat" "vec4i32From4" "vec4i32LaneAt" "vec4i32WithLane"
    "vec4i32Add" "vec4i32Sub" "vec4i32Mul"
    "vec4i32BitAnd" "vec4i32BitOr" "vec4i32BitXor"
    "vec4i32CmpEq" "vec4i32CmpLt" "vec4i32Select" "vec4i32ReduceAdd"
    "vec4u32Splat" "vec4u32From4" "vec4u32LaneAt" "vec4u32WithLane"
    "vec4u32Add" "vec4u32Sub" "vec4u32Mul"
    "vec4u32BitAnd" "vec4u32BitOr" "vec4u32BitXor"
    "vec4u32CmpEq" "vec4u32CmpLt" "vec4u32Select" "vec4u32ReduceAdd"))

(defparameter *prelude-effect-oracle-qualified-names*
  '("osPrint" "osReadLine" "osRandomInt" "osStart"
    "osExit" "osExitWithCode" "osExitFailure"
    "osStdin" "osStdout" "osStderr"
    "osOpenRead" "osOpenWrite" "osOpenAppend"
    "osReadFile" "osWriteFile" "osAppendFile"
    "osExists" "osListDir" "osGetEnv"
    "osCurrentTimeMillis" "osPrintErr" "osPrintLine" "osPrintLineErr"
    "readerReadLine" "readerReadAll" "readerReadAllLines" "readerClose"
    "writerWriteString" "writerWriteLine" "writerFlush" "writerClose"
    "spawn" "actorSend" "actorStop" "actorJoin"
    "channel" "channelSend" "channelRecv"
    "atomicBoolNew" "atomicBoolLoad" "atomicBoolStore"
    "atomicBoolCompareExchange"
    "atomicU64New" "atomicU64Load" "atomicU64Store"
    "atomicU64FetchAdd" "atomicU64FetchSub" "atomicU64CompareExchange"
    "mutArrayWithReadViewIO"
    "parJoin" "parSplit" "parForBlocks"))

(defparameter *prelude-pure-function-oracle-names*
  (append
   '("eqString" "ltString" "concatString" "formatFloatFixed"
     "eqChar" "ltChar" "showChar"
     "intParse"
     "floatParse" "floatFloor" "floatCeil" "floatRound"
     "floatToBits" "bitsToFloat"
     "seedFromInt" "seedNext"
     "arrayFromVect" "arrayToVect" "arrayAt" "arrayModify" "arraySlice"
     "uint64ToFin" "natToFin" "prefetchArray"
     "mutArrayNew" "mutArrayThaw" "mutArrayFreeze" "mutArrayDispose"
     "mutArrayGet" "mutArraySet" "mutArraySwap"
     "mutArrayCopyFromArray" "mutArrayCopyFromSlice"
     "readSliceAt" "mutArrayWithReadView" "prefetchRead"
     "mutSliceGet" "mutSliceSet" "mutSliceSwap"
     "stringLength" "stringCharAt" "stringToChars" "stringFromChars"
     "stringSubstring" "stringLines" "stringWords" "stringSplit"
     "stringJoin" "stringTrim" "stringStartsWith" "stringEndsWith"
     "stringToUpper" "stringToLower" "stringContains"
     "charIsDigit" "charIsAlpha" "charIsSpace" "charToUpper" "charToLower"
     "charToInt" "charFromInt"
     "decPositive" "intMeasure" "intMeasureStep")
   *prelude-simd-oracle-names*))

(defun prelude-oracle-semantics-domain (qualified-name)
  (cond
    ((member qualified-name
             '("stringLength" "stringCharAt" "stringToChars" "stringFromChars"
               "stringSubstring" "stringLines" "stringWords" "stringSplit"
               "stringJoin" "stringTrim" "stringStartsWith" "stringEndsWith"
               "stringToUpper" "stringToLower" "stringContains")
             :test #'string=)
     :string)
    ((member qualified-name
             '("floatParse" "floatFloor" "floatCeil" "floatRound"
               "floatToBits" "bitsToFloat"
               "formatFloatFixed")
             :test #'string=)
     :float)
    ((member qualified-name
             '("seedFromInt" "seedNext")
             :test #'string=)
     :seed-prng)
    ((member qualified-name *prelude-simd-oracle-names* :test #'string=)
     :simd)
    ((string= qualified-name "osRandomInt") :io-random)
    (t nil)))

(defun build-builtin-oracle-specs ()
  (let ((prelude-specs
          (append
           (mapcar (lambda (name)
                     (make-oracle-spec
                      :id (concatenate 'string "std:" name)
                      :purity :pure
                      :total-p t
                      :unrestricted-p (not (null (member name
                                                         '("Actor" "ReadSlice"
                                                           "AtomicBool" "AtomicU64"
                                                           "Vec16u8" "Mask16"
                                                           "Vec4f32" "Mask4"
                                                           "Vec2f64" "Mask2"
                                                           "Vec4i32" "Vec4u32")
                                                         :test #'string=)))
                      :runtime-handler-p nil
                      :kind :prelude-opaque
                      :semantics-domain nil))
                   *prelude-opaque-oracle-names*)
           (mapcar (lambda (name)
                     (make-oracle-spec
                      :id (concatenate 'string "std:" name)
                      :purity :effect
                      :total-p nil
                      :unrestricted-p nil
                      :runtime-handler-p t
                      :kind :prelude-function
                      :semantics-domain (prelude-oracle-semantics-domain name)))
                   *prelude-effect-oracle-qualified-names*)
           (mapcar (lambda (name)
                     (make-oracle-spec
                      :id (concatenate 'string "std:" name)
                      :purity :pure
                      :total-p t
                      :unrestricted-p nil
                      :runtime-handler-p t
                      :kind :prelude-function
                      :semantics-domain (prelude-oracle-semantics-domain name)))
                   *prelude-pure-function-oracle-names*)))
        (numeric-specs
          (mapcar (lambda (descriptor)
                    (make-oracle-spec
                     :id (getf descriptor :id)
                     :purity :pure
                     :total-p (builtin-operator-total-p descriptor)
                     :unrestricted-p nil
                     :runtime-handler-p t
                     :kind :numeric-operator
                     :semantics-domain
                     (let ((td (and (getf descriptor :type-id)
                                    (builtin-numeric-type-descriptor-by-id
                                     (getf descriptor :type-id)))))
                       (cond
                         ((and td (eq (getf td :kind) :float)) :float)
                         ((member (getf descriptor :op) *builtin-bitwise-ops*
                                  :test #'eq)
                          :bits)
                         (t nil)))))
                  (builtin-core-operator-descriptors))))
    (append prelude-specs numeric-specs)))

(defparameter *builtin-oracle-specs* (build-builtin-oracle-specs))

(defun lookup-builtin-oracle-spec (id)
  (find id *builtin-oracle-specs* :key #'oracle-spec-id :test #'string=))
