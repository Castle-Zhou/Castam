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
               :ctz-zero :width))))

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
  '("Reader" "Writer" "Array" "MutArray" "ReadSlice" "Seed" "Actor" "Join"
    "Sender" "Receiver" "Positive"))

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
    "mutArrayWithReadViewIO"))

(defparameter *prelude-pure-function-oracle-names*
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
    "stringLength" "stringCharAt" "stringToChars" "stringFromChars"
    "stringSubstring" "stringLines" "stringWords" "stringSplit"
    "stringJoin" "stringTrim" "stringStartsWith" "stringEndsWith"
    "stringToUpper" "stringToLower" "stringContains"
    "charIsDigit" "charIsAlpha" "charIsSpace" "charToUpper" "charToLower"
    "charToInt" "charFromInt"
    "decPositive" "intMeasure" "intMeasureStep"))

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
                      :unrestricted-p (not (null (member name '("Actor" "ReadSlice")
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
