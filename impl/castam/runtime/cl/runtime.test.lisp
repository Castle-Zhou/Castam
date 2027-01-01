(defpackage #:cir-rt-test
  (:use #:cl))

(in-package #:cir-rt-test)

(defparameter *passed-checks* 0)
(defparameter *failed-checks* nil)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (incf *passed-checks*)
           (push (format nil "FAIL: ~A" ,label) *failed-checks*))
     (error (c)
       (push (format nil "ERROR: ~A (~A)" ,label c) *failed-checks*))))

(defmacro check-equal (label expected actual)
  `(let ((exp ,expected)
         (act ,actual))
     (check ,label
            (if (equal exp act)
                t
                (progn
                  (format *error-output* "  ~A: expected ~S, got ~S~%" ,label exp act)
                  nil)))))

(defmacro check-rt-error (label expected-substring form)
  `(let ((ok nil))
     (handler-case
         (progn ,form)
       (error (c)
         (let ((rt-err-type (find-symbol "CIR-RUNTIME-ERROR" :cir-rt))
               (msg (princ-to-string c)))
           (cond
             ((not (typep c rt-err-type))
              (format *error-output* "  ~A: expected cir-runtime-error, got ~S (~A)~%"
                      ,label (type-of c) msg))
             ((and ,expected-substring
                   (not (search ,expected-substring msg)))
              (format *error-output* "  ~A: expected message containing ~S, got ~S~%"
                      ,label ,expected-substring msg))
             (t
              (setf ok t))))))
     (check ,label ok)))

(defun rt-sym (name)
  (let ((sym (find-symbol name :cir-rt)))
    (unless sym
      (error "missing symbol CIR-RT:~A" name))
    sym))

(defun rt-call (name &rest args)
  (apply (symbol-function (rt-sym name)) args))

(defun rt-val (name)
  (symbol-value (rt-sym name)))

(defun resolve-paths ()
  (let* ((test-file (or *load-truename* *compile-file-truename*
                        (error "runtime.test.lisp must be loaded from disk")))
         (runtime-dir (make-pathname :name nil :type nil :defaults test-file))
         (runtime-file (merge-pathnames "runtime.lisp" runtime-dir))
         (repo-root (truename (merge-pathnames "../../../.." runtime-dir)))
         (primitive-file (merge-pathnames "impl/cl/src/runtime/primitive-runtime.lisp"
                                          repo-root)))
    (values primitive-file runtime-file)))

(defun load-runtime-cleanly ()
  (multiple-value-bind (primitive-file runtime-file) (resolve-paths)
    (load primitive-file :verbose nil :print nil)
    (let* ((fasl-path (format nil "/tmp/cir-rt-compile-~D-~D.fasl"
                              (get-universal-time)
                              (sb-posix:getpid)))
           (warnings nil))
      (unwind-protect
           (progn
             (handler-bind
                 ((warning (lambda (w)
                             (push (princ-to-string w) warnings)
                             (muffle-warning w))))
               (multiple-value-bind (output-path warnings-p failure-p)
                   (compile-file runtime-file
                                 :output-file fasl-path
                                 :verbose nil
                                 :print nil)
                 (check "compile-file produced fasl" (not (null output-path)))
                 (check "compile-file zero warnings-p" (not warnings-p))
                 (check "compile-file zero failure-p" (not failure-p))))
             (when warnings
               (dolist (w (nreverse warnings))
                 (format *error-output* "  COMPILE WARNING: ~A~%" w)))
             (check "compile-file zero captured warnings" (null warnings))
             (load fasl-path :verbose nil :print nil))
        (when (probe-file fasl-path)
          (ignore-errors (delete-file fasl-path)))))))

(defparameter *pure-oracle-ids*
  (append
   '("std:eqInt" "std:ltInt" "std:addInt" "std:mulInt" "std:negInt"
     "std:divInt" "std:modInt" "std:showInt"
     "std:eqFloat" "std:ltFloat" "std:addFloat" "std:mulFloat" "std:negFloat"
     "std:divFloat" "std:showFloat"
     "std:eqFloat32" "std:ltFloat32" "std:addFloat32" "std:mulFloat32"
     "std:negFloat32" "std:divFloat32" "std:showFloat32"
     "std:eqInt8" "std:ltInt8" "std:addInt8" "std:mulInt8" "std:negInt8"
     "std:divInt8" "std:modInt8" "std:showInt8"
     "std:eqInt16" "std:ltInt16" "std:addInt16" "std:mulInt16" "std:negInt16"
     "std:divInt16" "std:modInt16" "std:showInt16"
     "std:eqInt32" "std:ltInt32" "std:addInt32" "std:mulInt32" "std:negInt32"
     "std:divInt32" "std:modInt32" "std:showInt32"
     "std:eqInt64" "std:ltInt64" "std:addInt64" "std:mulInt64" "std:negInt64"
     "std:divInt64" "std:modInt64" "std:showInt64"
     "std:eqUInt8" "std:ltUInt8" "std:addUInt8" "std:mulUInt8" "std:negUInt8"
     "std:divUInt8" "std:modUInt8" "std:showUInt8"
     "std:eqUInt16" "std:ltUInt16" "std:addUInt16" "std:mulUInt16" "std:negUInt16"
     "std:divUInt16" "std:modUInt16" "std:showUInt16"
     "std:eqUInt32" "std:ltUInt32" "std:addUInt32" "std:mulUInt32" "std:negUInt32"
     "std:divUInt32" "std:modUInt32" "std:showUInt32"
     "std:eqUInt64" "std:ltUInt64" "std:addUInt64" "std:mulUInt64" "std:negUInt64"
     "std:divUInt64" "std:modUInt64" "std:showUInt64"
     "std:floatFromInt" "std:float32FromInt" "std:float32ToFloat" "std:floatToFloat32"
     "std:int8ToInt" "std:intToInt8" "std:int16ToInt" "std:intToInt16"
     "std:int32ToInt" "std:intToInt32" "std:int64ToInt" "std:intToInt64"
     "std:uint8ToInt" "std:intToUInt8" "std:uint16ToInt" "std:intToUInt16"
     "std:uint32ToInt" "std:intToUInt32" "std:uint64ToInt" "std:intToUInt64"
     "std:eqString" "std:ltString" "std:concatString" "std:formatFloatFixed"
     "std:eqChar" "std:ltChar" "std:showChar"
     "std:intParse" "std:floatParse" "std:floatFloor" "std:floatCeil"
     "std:floatRound" "std:floatToBits" "std:bitsToFloat"
     "std:seedFromInt" "std:seedNext"
     "std:arrayFromVect" "std:arrayToVect" "std:arrayAt" "std:arrayModify"
     "std:arraySlice" "std:uint64ToFin" "std:natToFin" "std:prefetchArray"
     "std:mutArrayNew" "std:mutArrayThaw" "std:mutArrayFreeze" "std:mutArrayDispose"
     "std:mutArrayGet" "std:mutArraySet" "std:mutArraySwap"
     "std:mutArrayCopyFromArray" "std:mutArrayCopyFromSlice"
     "std:readSliceAt" "std:mutArrayWithReadView" "std:prefetchRead"
     "std:mutSliceGet" "std:mutSliceSet" "std:mutSliceSwap"
     "std:stringLength" "std:stringCharAt" "std:stringToChars" "std:stringFromChars"
     "std:stringSubstring" "std:stringLines" "std:stringWords" "std:stringSplit"
     "std:stringJoin" "std:stringTrim" "std:stringStartsWith" "std:stringEndsWith"
     "std:stringToUpper" "std:stringToLower" "std:stringContains"
     "std:charIsDigit" "std:charIsAlpha" "std:charIsSpace"
     "std:charToUpper" "std:charToLower" "std:charToInt" "std:charFromInt"
     "std:decPositive" "std:intMeasure" "std:intMeasureStep"
     "std:plus" "std:mulNat" "std:eqNat" "std:lessNat" "std:natSub"
     "std:natToInt" "std:finToInt" "std:integerToFin"
     "std:half" "std:isOdd" "std:pred")
   (loop for suffix in '("Int8" "Int16" "Int32" "Int64"
                         "UInt8" "UInt16" "UInt32" "UInt64")
         append (loop for prefix in '("bitAnd" "bitOr" "bitXor" "bitNot"
                                      "shl" "shr" "rotl" "rotr"
                                      "popcount" "clz" "ctz")
                      collect (format nil "std:~A~A" prefix suffix)))
   '("std:sarInt8" "std:sarInt16" "std:sarInt32" "std:sarInt64")
   '("std:vec16u8Splat" "std:vec16u8FromArray" "std:vec16u8LoadRead"
     "std:vec16u8LaneAt" "std:vec16u8WithLane"
     "std:vec16u8CmpEq" "std:vec16u8CmpLt"
     "std:vec16u8BitAnd" "std:vec16u8BitOr" "std:vec16u8BitXor" "std:vec16u8Select"
     "std:mask16ToBitmask" "std:mask16Any" "std:mask16All"
     "std:vec4f32Splat" "std:vec4f32From4" "std:vec4f32LaneAt" "std:vec4f32WithLane"
     "std:vec4f32Add" "std:vec4f32Sub" "std:vec4f32Mul" "std:vec4f32Div"
     "std:vec4f32Sqrt" "std:vec4f32Abs" "std:vec4f32Neg"
     "std:vec4f32Min" "std:vec4f32Max" "std:vec4f32Fma" "std:vec4f32ReduceAdd"
     "std:vec4f32CmpEq" "std:vec4f32CmpLt" "std:vec4f32CmpLe" "std:vec4f32Select"
     "std:mask4ToBitmask" "std:mask4Any" "std:mask4All"
     "std:vec2f64Splat" "std:vec2f64From2" "std:vec2f64LaneAt" "std:vec2f64WithLane"
     "std:vec2f64Add" "std:vec2f64Sub" "std:vec2f64Mul" "std:vec2f64Div"
     "std:vec2f64Sqrt" "std:vec2f64Abs" "std:vec2f64Neg"
     "std:vec2f64Min" "std:vec2f64Max" "std:vec2f64Fma" "std:vec2f64ReduceAdd"
     "std:vec2f64CmpEq" "std:vec2f64CmpLt" "std:vec2f64CmpLe" "std:vec2f64Select"
     "std:mask2ToBitmask" "std:mask2Any" "std:mask2All"
     "std:vec4i32Splat" "std:vec4i32From4" "std:vec4i32LaneAt" "std:vec4i32WithLane"
     "std:vec4i32Add" "std:vec4i32Sub" "std:vec4i32Mul"
     "std:vec4i32BitAnd" "std:vec4i32BitOr" "std:vec4i32BitXor"
     "std:vec4i32CmpEq" "std:vec4i32CmpLt" "std:vec4i32Select" "std:vec4i32ReduceAdd"
     "std:vec4u32Splat" "std:vec4u32From4" "std:vec4u32LaneAt" "std:vec4u32WithLane"
     "std:vec4u32Add" "std:vec4u32Sub" "std:vec4u32Mul"
     "std:vec4u32BitAnd" "std:vec4u32BitOr" "std:vec4u32BitXor"
     "std:vec4u32CmpEq" "std:vec4u32CmpLt" "std:vec4u32Select" "std:vec4u32ReduceAdd")))

(defparameter *effect-oracle-ids*
  '("std:osStart" "std:osPrint" "std:osPrintLine" "std:osPrintErr"
    "std:osPrintLineErr" "std:osReadLine" "std:osRandomInt"
    "std:osExit" "std:osExitWithCode" "std:osExitFailure"
    "std:osStdin" "std:osStdout" "std:osStderr"
    "std:osOpenRead" "std:osOpenWrite" "std:osOpenAppend"
    "std:osReadFile" "std:osWriteFile" "std:osAppendFile"
    "std:osExists" "std:osListDir" "std:osGetEnv" "std:osCurrentTimeMillis"
    "std:readerReadLine" "std:readerReadAll" "std:readerReadAllLines"
    "std:readerClose" "std:writerWriteString" "std:writerWriteLine"
    "std:writerFlush" "std:writerClose"
    "std:spawn" "std:actorSend" "std:actorStop" "std:actorJoin"
    "std:channel" "std:channelSend" "std:channelRecv"
    "std:atomicBoolNew" "std:atomicBoolLoad" "std:atomicBoolStore"
    "std:atomicBoolCompareExchange"
    "std:atomicU64New" "std:atomicU64Load" "std:atomicU64Store"
    "std:atomicU64FetchAdd" "std:atomicU64FetchSub" "std:atomicU64CompareExchange"
    "std:mutArrayWithReadViewIO"
    "std:parJoin" "std:parSplit" "std:parForBlocks"))

(defparameter *concurrency-oracle-ids*
  '("std:spawn" "std:actorSend" "std:actorStop" "std:actorJoin"
    "std:channel" "std:channelSend" "std:channelRecv"))

(defun make-rt-list (items)
  (let ((acc (rt-val "+NIL+")))
    (dolist (item (reverse items) acc)
      (setf acc (rt-call "MAKE-CTOR" 0 "Cons" nil (vector item acc))))))

(defun rt-list->cl (val)
  (let ((out nil)
        (cur val))
    (loop
      (let ((name (rt-call "CTOR-NAME" cur))
            (slots (rt-call "CTOR-SLOTS" cur)))
        (cond
          ((and (string= name "Nil") (zerop (length slots)))
           (return (nreverse out)))
          ((and (string= name "Cons") (= 2 (length slots)))
           (push (aref slots 0) out)
           (setf cur (aref slots 1)))
          (t
           (error "malformed List value: ~S" cur)))))))

(defun make-rt-vect (items)
  (let ((acc (rt-call "MAKE-CTOR" nil "Nil" nil (rt-val "+EMPTY-SLOTS+"))))
    (dolist (item (reverse items) acc)
      (setf acc (rt-call "MAKE-CTOR" nil "Cons" nil (vector item acc))))))

(defun test-packages-and-oracle-coverage ()
  (check "cir-prog package exists" (not (null (find-package :cir-prog))))
  (check "cir-rt package exists" (not (null (find-package :cir-rt))))
  (check-equal "pure oracle inventory count" 359 (length *pure-oracle-ids*))
  (check-equal "effect oracle inventory count" 52 (length *effect-oracle-ids*))
  (let ((all-ids (append *pure-oracle-ids* *effect-oracle-ids*))
        (table (symbol-value (rt-sym "*ORACLE-DISPATCH-TABLE*"))))
    (check-equal "total oracle inventory count" 411 (length all-ids))
    (check-equal "dispatch table exact count" 411 (hash-table-count table))
    (dolist (id all-ids)
      (let* ((suffix (subseq id 4))
             (sym-name (string-upcase (concatenate 'string "OP-" suffix))))
        (multiple-value-bind (sym status) (find-symbol sym-name :cir-rt)
          (check (format nil "oracle exported ~A" sym-name)
                 (and sym (eq status :external) (fboundp sym))))
        (check (format nil "oracle registered in dispatch ~A" id)
               (not (null (gethash id table)))))))
  (check-rt-error "unknown oracle via call-oracle" "unknown oracle"
                  (rt-call "CALL-ORACLE" "std:doesNotExist" nil)))

(defun test-format-value ()
  (let* ((nan (rt-call "BITS->FLOAT" #x7FF8000000000000))
         (pinf (rt-call "BITS->FLOAT" #x7FF0000000000000))
         (ninf (rt-call "BITS->FLOAT" #xFFF0000000000000))
         (neg0 (rt-call "BITS->FLOAT" #x8000000000000000))
         (sample-str (coerce (list #\a #\" #\\ #\Newline #\Return #\Tab #\Null)
                             'string))
         (ok2 (rt-call "MAKE-CTOR" 1 "Ok" nil (vector 2)))
         (true-ctor (rt-call "MAKE-CTOR" "std:True" "True" "std:True" (rt-val "+EMPTY-SLOTS+")))
         (false-ctor (rt-call "MAKE-CTOR" "std:False" "False" "std:False" (rt-val "+EMPTY-SLOTS+")))
         (arr (rt-call "MAKE-CIR-ARRAY" :data (vector 1 2)))
         (seed (rt-call "MAKE-CIR-SEED" :state 42))
         (rdr (rt-call "MAKE-CIR-READER" :stream *standard-input* :standard-p t :closed-p nil))
         (wtr (rt-call "MAKE-CIR-WRITER" :stream *standard-output* :standard-p t :closed-p nil))
         (ab (rt-call "MAKE-CIR-ATOMIC-BOOL" :value nil))
         (au (rt-call "MAKE-CIR-ATOMIC-U64" :value 0))
         (ms (rt-call "MAKE-CIR-MUT-SLICE" :data (vector 1 2) :offset 0 :len 2))
         (world (rt-call "MAKE-CIR-WORLD" :state :ready)))
    (check-equal "format integer 0" "0" (rt-call "FORMAT-VALUE" 0))
    (check-equal "format integer -17" "-17" (rt-call "FORMAT-VALUE" -17))
    (check-equal "format float -0.0" "-0.0" (rt-call "FORMAT-VALUE" neg0))
    (check-equal "format float NaN" "NaN" (rt-call "FORMAT-VALUE" nan))
    (check-equal "format float +Inf" "Infinity" (rt-call "FORMAT-VALUE" pinf))
    (check-equal "format float -Inf" "-Infinity" (rt-call "FORMAT-VALUE" ninf))
    (check-equal "format string escapes" "\"a\\\"\\\\\\n\\r\\t\\0\""
                 (rt-call "FORMAT-VALUE" sample-str))
    (check-equal "format char a" "'a'" (rt-call "FORMAT-VALUE" #\a))
    (check-equal "format char quote" "'\\''" (rt-call "FORMAT-VALUE" #\'))
    (check-equal "format char backslash" "'\\\\'" (rt-call "FORMAT-VALUE" #\\))
    (check-equal "format char newline" "'\\n'" (rt-call "FORMAT-VALUE" #\Newline))
    (check-equal "format char return" "'\\r'" (rt-call "FORMAT-VALUE" #\Return))
    (check-equal "format char tab" "'\\t'" (rt-call "FORMAT-VALUE" #\Tab))
    (check-equal "format char null" "'\\0'" (rt-call "FORMAT-VALUE" #\Null))
    (check-equal "format t" "True" (rt-call "FORMAT-VALUE" t))
    (check-equal "format nil" "False" (rt-call "FORMAT-VALUE" nil))
    (check-equal "format +unit+" "{}" (rt-call "FORMAT-VALUE" (rt-val "+UNIT+")))
    (check-equal "format record" "{1, True}" (rt-call "FORMAT-VALUE" (vector 1 t)))
    (check-equal "format cir-array" "[1, 2]" (rt-call "FORMAT-VALUE" arr))
    (check-equal "format empty list" "[]" (rt-call "FORMAT-VALUE" (rt-val "+NIL+")))
    (check-equal "format list" "[0, 1, 2]" (rt-call "FORMAT-VALUE" (make-rt-list '(0 1 2))))
    (check-equal "format None" "None" (rt-call "FORMAT-VALUE" (rt-val "+NONE+")))
    (check-equal "format Ok(2)" "Ok(2)" (rt-call "FORMAT-VALUE" ok2))
    (check-equal "format ctor std:True" "True" (rt-call "FORMAT-VALUE" true-ctor))
    (check-equal "format ctor std:False" "False" (rt-call "FORMAT-VALUE" false-ctor))
    (check-equal "format seed" "#<seed 42>" (rt-call "FORMAT-VALUE" seed))
    (check-equal "format io" "#<io>" (rt-call "FORMAT-VALUE" (rt-val "+IO+")))
    (check-equal "format reader" "#<reader>" (rt-call "FORMAT-VALUE" rdr))
    (check-equal "format writer" "#<writer>" (rt-call "FORMAT-VALUE" wtr))
    (check-equal "format atomic-bool" "#<atomic-bool>" (rt-call "FORMAT-VALUE" ab))
    (check-equal "format atomic-u64" "#<atomic-u64>" (rt-call "FORMAT-VALUE" au))
    (check-equal "format mut-slice" "#<mut-slice>" (rt-call "FORMAT-VALUE" ms))
    (check-equal "format world" "#<handle>" (rt-call "FORMAT-VALUE" world))
    (check-equal "format function" "#<function>" (rt-call "FORMAT-VALUE" #'identity))))

(defun test-bits-codes-ctor-global ()
  (let ((neg0 (rt-call "BITS->FLOAT" #x8000000000000000))
        (nan (rt-call "BITS->FLOAT" #x7FF8000000000000))
        (pinf (rt-call "BITS->FLOAT" #x7FF0000000000000))
        (ninf (rt-call "BITS->FLOAT" #xFFF0000000000000))
        (pi-bits (rt-call "OP-FLOATTOBITS" 3.14d0))
        (subnormal (rt-call "BITS->FLOAT" 1)))
    (check "bits->float -0.0 sign" (and (zerop neg0) (minusp (float-sign neg0))))
    (check "bits->float NaN" (sb-ext:float-nan-p nan))
    (check "bits->float +Inf" (and (sb-ext:float-infinity-p pinf) (plusp pinf)))
    (check "bits->float -Inf" (and (sb-ext:float-infinity-p ninf) (minusp ninf)))
    (check-equal "bits->float 3.14 roundtrip" 3.14d0 (rt-call "BITS->FLOAT" pi-bits))
    (check "bits->float subnormal > 0" (and (> subnormal 0.0d0) (< subnormal least-positive-normalized-double-float)))
    (check-rt-error "bits->float negative" "bitsToFloat" (rt-call "BITS->FLOAT" -1))
    (check-rt-error "bits->float >= 2^64" "bitsToFloat" (rt-call "BITS->FLOAT" (ash 1 64))))
  (let* ((codes (list #x4E2D #x6587 10 13 9 0 34 92))
         (s (rt-call "CODES->STRING" codes)))
    (check "codes->string simple-string-p" (simple-string-p s))
    (check-equal "codes->string code points" codes (map 'list #'char-code s)))
  (let ((c-uid (rt-call "MAKE-CTOR" 7 "X" "pkg:X" (rt-val "+EMPTY-SLOTS+")))
        (c-tag (rt-call "MAKE-CTOR" 1 "Some" nil (vector 5)))
        (c-vect (rt-call "MAKE-CTOR" nil "Nil" nil (rt-val "+EMPTY-SLOTS+"))))
    (check "ctor-matches-p unique-id" (rt-call "CTOR-MATCHES-P" c-uid 99 "Other" "pkg:X"))
    (check "ctor-matches-p tag+name" (rt-call "CTOR-MATCHES-P" c-tag 1 "Some" nil))
    (check "ctor-matches-p tag+nil-name" (rt-call "CTOR-MATCHES-P" c-tag 1 nil nil))
    (check "ctor-matches-p wrong name" (not (rt-call "CTOR-MATCHES-P" c-tag 1 "None" nil)))
    (check "ctor-matches-p vect nil tag" (rt-call "CTOR-MATCHES-P" c-vect nil "Nil" nil))
    (check "ctor-matches-p non-ctor" (not (rt-call "CTOR-MATCHES-P" 42 42 nil nil))))
  (let* ((count 0)
         (cell (rt-call "MAKE-GLOBAL-CELL" "memo" (lambda () (incf count) 123))))
    (check-equal "force-global 1st" 123 (rt-call "FORCE-GLOBAL" cell))
    (check-equal "force-global 2nd" 123 (rt-call "FORCE-GLOBAL" cell))
    (check-equal "force-global 3rd" 123 (rt-call "FORCE-GLOBAL" cell))
    (check-equal "force-global single init" 1 count))
  (let ((cyclic nil))
    (setf cyclic (rt-call "MAKE-GLOBAL-CELL" "cyc" (lambda () (rt-call "FORCE-GLOBAL" cyclic))))
    (check-rt-error "force-global cycle detection" "cyclic"
                    (rt-call "FORCE-GLOBAL" cyclic)))
  (let ((inner-caught-cyc nil))
    (setf inner-caught-cyc
          (rt-call "MAKE-GLOBAL-CELL" "inner-caught-cyc"
                   (lambda ()
                     (handler-case (error "inner")
                       (error () nil))
                     (rt-call "FORCE-GLOBAL" inner-caught-cyc))))
    (check-rt-error "force-global cycle detection after handled error" "cyclic"
                    (rt-call "FORCE-GLOBAL" inner-caught-cyc)))
  (let ((attempts 0)
        (flaky nil))
    (setf flaky (rt-call "MAKE-GLOBAL-CELL" "flaky"
                         (lambda ()
                           (incf attempts)
                           (if (= attempts 1)
                               (rt-call "RUNTIME-ERROR" "boom")
                               :ok))))
    (check-rt-error "force-global init error propagates" "boom"
                    (rt-call "FORCE-GLOBAL" flaky))
    (check-equal "force-global retries after error" :ok (rt-call "FORCE-GLOBAL" flaky)))
  (let ((throws 0)
        (aborted nil))
    (setf aborted (rt-call "MAKE-GLOBAL-CELL" "aborted"
                           (lambda ()
                             (incf throws)
                             (if (= throws 1)
                                 (throw 'init-abort :aborted)
                                 :recovered))))
    (check-equal "force-global non-local throw propagates" :aborted
                 (catch 'init-abort (rt-call "FORCE-GLOBAL" aborted)))
    (check-equal "force-global retries after non-local exit" :recovered
                 (rt-call "FORCE-GLOBAL" aborted))))

(defun test-pure-oracles ()
  (check-equal "addInt" 10 (rt-call "OP-ADDINT" 3 7))
  (check-equal "mulInt" 21 (rt-call "OP-MULINT" 3 7))
  (check-equal "negInt" -5 (rt-call "OP-NEGINT" 5))
  (check-equal "eqInt t" t (rt-call "OP-EQINT" 5 5))
  (check-equal "eqInt nil" nil (rt-call "OP-EQINT" 5 6))
  (check-equal "ltInt t" t (rt-call "OP-LTINT" 4 6))
  (check-equal "divInt" -3 (rt-call "OP-DIVINT" -7 2))
  (check-equal "modInt" -1 (rt-call "OP-MODINT" -7 2))
  (check-equal "showInt" "-42" (rt-call "OP-SHOWINT" -42))
  (check-rt-error "divInt by zero" "division by zero" (rt-call "OP-DIVINT" 5 0))
  (check-rt-error "modInt by zero" "modulo by zero" (rt-call "OP-MODINT" 5 0))
  (let ((p-ok (rt-call "OP-INTPARSE" "-99"))
        (p-bad (rt-call "OP-INTPARSE" "12x")))
    (check-equal "intParse Some tag" 1 (rt-call "CTOR-TAG" p-ok))
    (check-equal "intParse Some val" -99 (aref (rt-call "CTOR-SLOTS" p-ok) 0))
    (check-equal "intParse None tag" 0 (rt-call "CTOR-TAG" p-bad)))
  (check-equal "addInt8 wrap" -128 (rt-call "OP-ADDINT8" 127 1))
  (check-equal "intToInt8 wrap" -1 (rt-call "OP-INTTOINT8" 255))
  (check-equal "int8ToInt" -1 (rt-call "OP-INT8TOINT" 255))
  (check-equal "addUInt8 wrap" 0 (rt-call "OP-ADDUINT8" 255 1))
  (check-equal "intToUInt8 wrap" 255 (rt-call "OP-INTTOUINT8" -1))
  (check-equal "addInt64 wrap" (- (ash 1 63)) (rt-call "OP-ADDINT64" (1- (ash 1 63)) 1))
  (check-equal "addUInt64 wrap" 0 (rt-call "OP-ADDUINT64" (1- (ash 1 64)) 1))
  (check-rt-error "divInt8 by zero" "division by zero" (rt-call "OP-DIVINT8" 1 0))
  (check-rt-error "modUInt64 by zero" "modulo by zero" (rt-call "OP-MODUINT64" 1 0))
  (check-equal "call-oracle addInt" 9 (rt-call "CALL-ORACLE" "std:addInt" '(4 5)))
  (check-equal "floatFromInt" 3.0d0 (rt-call "OP-FLOATFROMINT" 3))
  (check-equal "float32FromInt" 3.0f0 (rt-call "OP-FLOAT32FROMINT" 3))
  (check-equal "addFloat32" 3.5f0 (rt-call "OP-ADDFLOAT32" 1.5f0 2.0f0))
  (let ((rounded (rt-call "OP-ADDFLOAT32" 1.0d0 1.0d-8)))
    (check "addFloat32 returns single-float" (typep rounded 'single-float))
    (check-equal "addFloat32 rounds to single-float" 1.0f0 rounded))
  (check-equal "floatToFloat32" 1.5f0 (rt-call "OP-FLOATTOFLOAT32" 1.5d0))
  (check-equal "float32ToFloat" 1.5d0 (rt-call "OP-FLOAT32TOFLOAT" 1.5f0))
  (check-equal "formatFloatFixed" "3.14" (rt-call "OP-FORMATFLOATFIXED" 3.14159d0 2))
  (check-equal "formatFloatFixed -0.0" "-0.00"
               (rt-call "OP-FORMATFLOATFIXED" (rt-call "BITS->FLOAT" #x8000000000000000) 2))
  (check-equal "formatFloatFixed NaN" "NaN"
               (rt-call "OP-FORMATFLOATFIXED" (rt-call "BITS->FLOAT" #x7FF8000000000000) 2))
  (check-equal "floatFloor" 3 (rt-call "OP-FLOATFLOOR" 3.9d0))
  (check-equal "floatCeil" 4 (rt-call "OP-FLOATCEIL" 3.1d0))
  (check-equal "floatRound" 4 (rt-call "OP-FLOATROUND" 3.6d0))
  (check-rt-error "floatFloor NaN" "finite Float"
                  (rt-call "OP-FLOATFLOOR" (rt-call "BITS->FLOAT" #x7FF8000000000000)))
  (check-rt-error "floatCeil +Inf" "finite Float"
                  (rt-call "OP-FLOATCEIL" (rt-call "BITS->FLOAT" #x7FF0000000000000)))
  (check-rt-error "floatRound -Inf" "finite Float"
                  (rt-call "OP-FLOATROUND" (rt-call "BITS->FLOAT" #xFFF0000000000000)))
  (check-equal "eqFloat NaN" nil
               (let ((nan (rt-call "BITS->FLOAT" #x7FF8000000000000)))
                 (rt-call "OP-EQFLOAT" nan nan)))
  (let ((fp (rt-call "OP-FLOATPARSE" "2.5")))
    (check-equal "floatParse Some" 2.5d0 (aref (rt-call "CTOR-SLOTS" fp) 0)))
  (check-equal "eqChar" t (rt-call "OP-EQCHAR" #\a #\a))
  (check-equal "ltChar" t (rt-call "OP-LTCHAR" #\a #\b))
  (check-equal "showChar" "z" (rt-call "OP-SHOWCHAR" #\z))
  (check-equal "charIsDigit" t (rt-call "OP-CHARISDIGIT" #\7))
  (check-equal "charIsAlpha" t (rt-call "OP-CHARISALPHA" #\A))
  (check-equal "charIsSpace" t (rt-call "OP-CHARISSPACE" #\Tab))
  (check-equal "charToUpper" #\A (rt-call "OP-CHARTOUPPER" #\a))
  (check-equal "charToLower" #\a (rt-call "OP-CHARTOLOWER" #\A))
  (check-equal "charToInt" 65 (rt-call "OP-CHARTOINT" #\A))
  (check-equal "charFromInt Some" #\A (aref (rt-call "CTOR-SLOTS" (rt-call "OP-CHARFROMINT" 65)) 0))
  (check-equal "charFromInt surrogate None" 0 (rt-call "CTOR-TAG" (rt-call "OP-CHARFROMINT" #xD800)))
  (check-equal "eqString" t (rt-call "OP-EQSTRING" "hi" "hi"))
  (check-equal "ltString" t (rt-call "OP-LTSTRING" "a" "b"))
  (check-equal "concatString" "foobar" (rt-call "OP-CONCATSTRING" "foo" "bar"))
  (check-equal "stringLength" 2 (rt-call "OP-STRINGLENGTH" "中文"))
  (check-equal "stringCharAt Some" #\文 (aref (rt-call "CTOR-SLOTS" (rt-call "OP-STRINGCHARAT" "中文" 1)) 0))
  (check-equal "stringCharAt None" 0 (rt-call "CTOR-TAG" (rt-call "OP-STRINGCHARAT" "中文" 2)))
  (check-equal "stringToChars/FromChars" "ab"
               (rt-call "OP-STRINGFROMCHARS" (rt-call "OP-STRINGTOCHARS" "ab")))
  (check-equal "stringSubstring" "bc" (rt-call "OP-STRINGSUBSTRING" "abcd" 1 2))
  (check-equal "stringLines" '("a" "b") (rt-list->cl (rt-call "OP-STRINGLINES" (format nil "a~%b"))))
  (check-equal "stringWords" '("a" "b") (rt-list->cl (rt-call "OP-STRINGWORDS" "  a  b ")))
  (check-equal "stringSplit" '("a" "b" "c") (rt-list->cl (rt-call "OP-STRINGSPLIT" "a,b,c" ",")))
  (check-equal "stringJoin" "a-b-c" (rt-call "OP-STRINGJOIN" (make-rt-list '("a" "b" "c")) "-"))
  (check-equal "stringTrim" "hi" (rt-call "OP-STRINGTRIM" "  hi "))
  (check-equal "stringStartsWith" t (rt-call "OP-STRINGSTARTSWITH" "hello" "he"))
  (check-equal "stringEndsWith" t (rt-call "OP-STRINGENDSWITH" "hello" "lo"))
  (check-equal "stringToUpper" "HI" (rt-call "OP-STRINGTOUPPER" "hi"))
  (check-equal "stringToLower" "hi" (rt-call "OP-STRINGTOLOWER" "HI"))
  (check-equal "stringContains" t (rt-call "OP-STRINGCONTAINS" "hello" "ell"))
  (check-equal "plus" 7 (rt-call "OP-PLUS" 3 4))
  (check-equal "mulNat" 12 (rt-call "OP-MULNAT" 3 4))
  (check-equal "eqNat" t (rt-call "OP-EQNAT" 4 4))
  (check-equal "lessNat" t (rt-call "OP-LESSNAT" 3 4))
  (check-equal "natSub clamp" 0 (rt-call "OP-NATSUB" 2 5))
  (check-equal "natSub normal" 3 (rt-call "OP-NATSUB" 5 2))
  (check-equal "natToInt" 9 (rt-call "OP-NATTOINT" 9))
  (check-equal "finToInt" 2 (rt-call "OP-FINTOINT" 5 2))
  (check-equal "integerToFin Some" 2 (aref (rt-call "CTOR-SLOTS" (rt-call "OP-INTEGERTOFIN" 2 5)) 0))
  (check-equal "integerToFin None" 0 (rt-call "CTOR-TAG" (rt-call "OP-INTEGERTOFIN" 5 5)))
  (check-equal "uint64ToFin Some" 2 (aref (rt-call "CTOR-SLOTS" (rt-call "OP-UINT64TOFIN" 2 5)) 0))
  (check-equal "uint64ToFin None" 0 (rt-call "CTOR-TAG" (rt-call "OP-UINT64TOFIN" 5 5)))
  (check-equal "uint64ToFin big bound" (1- (ash 1 64))
               (aref (rt-call "CTOR-SLOTS" (rt-call "OP-UINT64TOFIN" (1- (ash 1 64)) (ash 1 65))) 0))
  (check-equal "natToFin Some" 3 (aref (rt-call "CTOR-SLOTS" (rt-call "OP-NATTOFIN" 3 5)) 0))
  (check-equal "natToFin None" 0 (rt-call "CTOR-TAG" (rt-call "OP-NATTOFIN" 5 5)))
  (check-equal "bitAndUInt8" #xA0 (rt-call "OP-BITANDUINT8" #xF0 #xAA))
  (check-equal "bitNotInt8" -1 (rt-call "OP-BITNOTINT8" 0))
  (check-equal "shlUInt8 OOB" 0 (rt-call "OP-SHLUINT8" 1 8))
  (check-equal "shrInt8 logical" 127 (rt-call "OP-SHRINT8" -1 1))
  (check-equal "sarInt8 neg" -64 (rt-call "OP-SARINT8" -128 1))
  (check-equal "sarInt8 OOB neg" -1 (rt-call "OP-SARINT8" -128 8))
  (check-equal "sarInt8 OOB pos" 0 (rt-call "OP-SARINT8" 127 100))
  (check-equal "rotlUInt8" 3 (rt-call "OP-ROTLUINT8" #x81 1))
  (check-equal "rotrUInt8" #xC0 (rt-call "OP-ROTRUINT8" #x81 1))
  (check-equal "popcountInt8 -1" 8 (rt-call "OP-POPCOUNTINT8" -1))
  (check-equal "clzUInt8 0" 8 (rt-call "OP-CLZUINT8" 0))
  (check-equal "ctzUInt8 0" 8 (rt-call "OP-CTZUINT8" 0))
  (check-equal "clzUInt64 0" 64 (rt-call "OP-CLZUINT64" 0))
  (check-equal "ctzUInt64 0" 64 (rt-call "OP-CTZUINT64" 0))
  (check "prefetchArray unit"
         (eq (rt-val "+UNIT+")
             (rt-call "OP-PREFETCHARRAY" (rt-call "MAKE-CIR-ARRAY" :data (vector 1 2)) 1)))
  (check-equal "half" 3 (rt-call "OP-HALF" 7))
  (check-equal "isOdd t" t (rt-call "OP-ISODD" 7))
  (check-equal "isOdd nil" nil (rt-call "OP-ISODD" 8))
  (check-equal "pred 0" 0 (rt-call "CTOR-TAG" (rt-call "OP-PRED" 0)))
  (check-equal "pred 3" 2 (aref (rt-call "CTOR-SLOTS" (rt-call "OP-PRED" 3)) 0))
  (check-equal "intMeasure pos" 5 (rt-call "OP-INTMEASURE" 5))
  (check-equal "intMeasure neg" 0 (rt-call "OP-INTMEASURE" -5))
  (check "intMeasureStep unit" (eq (rt-val "+UNIT+") (rt-call "OP-INTMEASURESTEP" 5)))
  (let ((yes (rt-call "OP-DECPOSITIVE" 3))
        (no (rt-call "OP-DECPOSITIVE" 0)))
    (check-equal "decPositive Yes tag" 1 (rt-call "CTOR-TAG" yes))
    (check-equal "decPositive Yes arity" 1 (length (rt-call "CTOR-SLOTS" yes)))
    (check "decPositive Yes unit slot" (eq (rt-val "+UNIT+") (aref (rt-call "CTOR-SLOTS" yes) 0)))
    (check-equal "decPositive No tag" 0 (rt-call "CTOR-TAG" no))
    (check-equal "decPositive No arity" 1 (length (rt-call "CTOR-SLOTS" no)))
    (check "decPositive No unit slot" (eq (rt-val "+UNIT+") (aref (rt-call "CTOR-SLOTS" no) 0))))
  (let* ((arr (rt-call "OP-ARRAYFROMVECT" (make-rt-vect '(10 20 30))))
         (arr2 (rt-call "OP-ARRAYMODIFY" arr 1 99))
         (slice-ok (rt-call "OP-ARRAYSLICE" 3 arr2 1 2))
         (slice-bad (rt-call "OP-ARRAYSLICE" 3 arr2 2 2))
         (vect (rt-call "OP-ARRAYTOVECT" arr2)))
    (check-equal "arrayAt" 20 (rt-call "OP-ARRAYAT" arr 1))
    (check-equal "arrayModify immutable orig" 20 (rt-call "OP-ARRAYAT" arr 1))
    (check-equal "arrayModify updated" 99 (rt-call "OP-ARRAYAT" arr2 1))
    (check-equal "arraySlice Some" "[99, 30]" (rt-call "FORMAT-VALUE" (aref (rt-call "CTOR-SLOTS" slice-ok) 0)))
    (check-equal "arraySlice None" 0 (rt-call "CTOR-TAG" slice-bad))
    (check-equal "arrayToVect Cons" "Cons" (rt-call "CTOR-NAME" vect))
    (check-equal "arrayToVect head" 10 (aref (rt-call "CTOR-SLOTS" vect) 0))
    (check-rt-error "arrayAt OOB" "out of bounds" (rt-call "OP-ARRAYAT" arr 3))
    (check-rt-error "arrayModify OOB" "out of bounds" (rt-call "OP-ARRAYMODIFY" arr 3 1)))
  (let* ((m0 (rt-call "OP-MUTARRAYNEW" 3 "init"))
         (m1 (rt-call "OP-MUTARRAYSET" m0 1 "mid"))
         (g1 (rt-call "OP-MUTARRAYGET" m1 1))
         (sw (rt-call "OP-MUTARRAYSWAP" (aref g1 1) 0 "head"))
         (src-arr (rt-call "OP-ARRAYFROMVECT" (make-rt-vect '("x" "y"))))
         (cp-ok (rt-call "OP-MUTARRAYCOPYFROMARRAY" (aref sw 1) 1 src-arr 0 2))
         (cp-oob (rt-call "OP-MUTARRAYCOPYFROMARRAY" (aref cp-ok 1) 2 src-arr 0 2))
         (vw (rt-call "OP-MUTARRAYWITHREADVIEW"
                      (aref cp-oob 1)
                      (lambda (sl)
                        (rt-call "OP-PREFETCHREAD" sl 0)
                        (let* ((d0 (rt-call "OP-MUTARRAYNEW" 2 "-"))
                               (d1 (rt-call "OP-MUTARRAYCOPYFROMSLICE" d0 0 sl 1 2))
                               (df (rt-call "OP-MUTARRAYFREEZE" (aref d1 1))))
                          (list (rt-call "OP-READSLICEAT" sl 0)
                                (aref d1 0)
                                (rt-call "FORMAT-VALUE" df))))))
         (vw-io (rt-call "OP-MUTARRAYWITHREADVIEWIO"
                         (aref vw 1)
                         (lambda (sl io)
                           (vector (rt-call "OP-READSLICEAT" sl 2) io))
                         (rt-val "+IO+")))
         (frozen (rt-call "OP-MUTARRAYFREEZE" (aref vw-io 1)))
         (thawed (rt-call "OP-MUTARRAYTHAW" frozen)))
    (check-equal "mutArray format" "#<mut-array>" (rt-call "FORMAT-VALUE" thawed))
    (check-equal "mutArrayGet" "mid" (aref g1 0))
    (check-equal "mutArraySwap old" "init" (aref sw 0))
    (check-equal "mutArrayCopyFromArray ok" t (aref cp-ok 0))
    (check-equal "mutArrayCopyFromArray oob" nil (aref cp-oob 0))
    (check-equal "withReadView result" '("head" t "[\"x\", \"y\"]") (aref vw 0))
    (check-equal "withReadViewIO result" "y" (aref vw-io 0))
    (check-equal "mutArrayFreeze result" "[\"head\", \"x\", \"y\"]" (rt-call "FORMAT-VALUE" frozen))
    (check "mutArrayDispose unit" (eq (rt-val "+UNIT+") (rt-call "OP-MUTARRAYDISPOSE" thawed))))
  (let* ((v16a (rt-call "OP-VEC16U8SPLAT" 7))
         (v16b (rt-call "OP-VEC16U8WITHLANE" v16a 3 99))
         (m16 (rt-call "OP-VEC16U8CMPEQ" v16a v16b))
         (m18 (rt-call "OP-MUTARRAYNEW" 18 7))
         (m18b (rt-call "OP-MUTARRAYSET" m18 2 99))
         (lr-res (rt-call "OP-MUTARRAYWITHREADVIEW"
                          m18b
                          (lambda (sl)
                            (let ((ok (rt-call "OP-VEC16U8LOADREAD" sl 1))
                                  (oob (rt-call "OP-VEC16U8LOADREAD" sl 3)))
                              (list (rt-call "OP-VEC16U8LANEAT"
                                             (aref (rt-call "CTOR-SLOTS" ok) 0) 1)
                                    (rt-call "CTOR-NAME" oob))))))
         (eps (/ 1.0f0 8388608.0f0))
         (fma32 (rt-call "OP-VEC4F32FMA"
                         (rt-call "OP-VEC4F32SPLAT" (+ 1.0f0 eps))
                         (rt-call "OP-VEC4F32SPLAT" (- 1.0f0 eps))
                         (rt-call "OP-VEC4F32SPLAT" -1.0f0)))
         (nan32 (coerce (rt-call "BITS->FLOAT" #x7FF8000000000000) 'single-float))
         (vmin (rt-call "OP-VEC4F32MIN"
                        (rt-call "OP-VEC4F32FROM4" nan32 -0.0f0 1.0f0 2.0f0)
                        (rt-call "OP-VEC4F32FROM4" 5.0f0 0.0f0 3.0f0 1.0f0)))
         (red32 (rt-call "OP-VEC4F32REDUCEADD"
                         (rt-call "OP-VEC4F32FROM4" 16777216.0f0 1.0f0 1.0f0 1.0f0)))
         (iv (rt-call "OP-VEC4I32ADD"
                      (rt-call "OP-VEC4I32FROM4" 2147483647 -2147483648 -1 10)
                      (rt-call "OP-VEC4I32FROM4" 1 -1 1 20)))
         (uv (rt-call "OP-VEC4U32SUB"
                      (rt-call "OP-VEC4U32FROM4" 0 10 20 30)
                      (rt-call "OP-VEC4U32FROM4" 1 5 20 1))))
    (check-equal "vec16u8 format" "#<vec16u8>" (rt-call "FORMAT-VALUE" v16a))
    (check-equal "mask16 format" "#<mask16>" (rt-call "FORMAT-VALUE" m16))
    (check-equal "mask16 bitmask" #xFFF7 (rt-call "OP-MASK16TOBITMASK" m16))
    (check-equal "vec16u8LoadRead" '(99 "None") (aref lr-res 0))
    (check-equal "vec4f32Fma cancellation" (- (* eps eps))
                 (rt-call "OP-VEC4F32LANEAT" fma32 0))
    (check-equal "vec4f32Min NaN" 5.0f0 (rt-call "OP-VEC4F32LANEAT" vmin 0))
    (check "vec4f32Min -0.0" (minusp (float-sign (rt-call "OP-VEC4F32LANEAT" vmin 1))))
    (check-equal "vec4f32ReduceAdd balanced" 16777218.0f0 red32)
    (check-equal "vec4i32Add wrap" -2147483648 (rt-call "OP-VEC4I32LANEAT" iv 0))
    (check-equal "vec4u32Sub wrap" 4294967295 (rt-call "OP-VEC4U32LANEAT" uv 0)))
  (let* ((s0 (rt-call "OP-SEEDFROMINT" 12345))
         (r1 (rt-call "OP-SEEDNEXT" s0))
         (r2 (rt-call "OP-SEEDNEXT" s0))
         (r3 (rt-call "OP-SEEDNEXT" (aref r1 1))))
    (check-equal "seedNext deterministic value" (aref r1 0) (aref r2 0))
    (check "seedNext advances state" (/= (rt-call "CIR-SEED-STATE" s0)
                                         (rt-call "CIR-SEED-STATE" (aref r1 1))))
    (check "seedNext next value integer" (integerp (aref r3 0))))
  (check-rt-error "match-failure" "non-exhaustive" (rt-call "MATCH-FAILURE"))
  (check-rt-error "unsupported-foreign" "unsupported foreign call: lib:fn"
                  (rt-call "UNSUPPORTED-FOREIGN" "lib:fn")))

(defun test-effect-oracles-and-lifecycle ()
  (let* ((cli-args '("one" "two"))
         (override-sym (rt-sym "*OVERRIDE-CLI-ARGS*"))
         (cli-sym (rt-sym "*CLI-ARGS*"))
         (exit-sym (rt-sym "*EXIT-CODE*"))
         (test-mode-sym (rt-sym "*IN-TEST-MODE*")))
    (progv (list override-sym) (list cli-args)
      (check-equal "default-cli-args override" cli-args (rt-call "DEFAULT-CLI-ARGS")))
    (progv (list override-sym) (list nil)
      (check-equal "default-cli-args empty override" nil (rt-call "DEFAULT-CLI-ARGS")))
    (progv (list cli-sym exit-sym) (list cli-args 0)
      (let* ((w0 (rt-call "MAKE-CIR-WORLD" :state :ready))
             (start-rec (rt-call "OP-OSSTART" w0))
             (w1 (aref start-rec 0))
             (io (aref start-rec 1))
             (args-val (aref start-rec 2)))
        (check-equal "osStart world state" :running (rt-call "CIR-WORLD-STATE" w1))
        (check "osStart io witness" (rt-call "CIR-IO-P" io))
        (check-equal "osStart args" cli-args (rt-list->cl args-val))
        (let ((out-str (with-output-to-string (*standard-output*)
                         (rt-call "OP-OSPRINT" "hi " io)
                         (rt-call "OP-OSPRINTLINE" "there" io)))
              (err-str (with-output-to-string (*error-output*)
                         (rt-call "OP-OSPRINTERR" "e1 " io)
                         (rt-call "OP-OSPRINTLINEERR" "e2" io))))
          (check-equal "osPrint/osPrintLine" (format nil "hi there~%") out-str)
          (check-equal "osPrintErr/osPrintLineErr" (format nil "e1 e2~%") err-str))
        (with-input-from-string (*standard-input* (format nil "alpha~%"))
          (let* ((r1 (aref (rt-call "OP-OSREADLINE" io) 0))
                 (r2 (aref (rt-call "OP-OSREADLINE" io) 0)))
            (check-equal "osReadLine Line tag" 2 (rt-call "CTOR-TAG" r1))
            (check-equal "osReadLine Line text" "alpha" (aref (rt-call "CTOR-SLOTS" r1) 0))
            (check-equal "osReadLine Eof tag" 0 (rt-call "CTOR-TAG" r2))))
        (let ((env-path (aref (rt-call "OP-OSGETENV" "PATH" io) 0))
              (env-miss (aref (rt-call "OP-OSGETENV" "CASTAM_MISSING_ENV_XYZ_123" io) 0))
              (now-ms (aref (rt-call "OP-OSCURRENTTIMEMILLIS" io) 0))
              (rnd (aref (rt-call "OP-OSRANDOMINT" 5 10 io) 0)))
          (check-equal "osGetEnv PATH Some" 1 (rt-call "CTOR-TAG" env-path))
          (check-equal "osGetEnv missing None" 0 (rt-call "CTOR-TAG" env-miss))
          (check "osCurrentTimeMillis positive" (and (integerp now-ms) (> now-ms 0)))
          (check "osRandomInt closed range" (and (integerp rnd) (<= 5 rnd 10)))
          (check-rt-error "osRandomInt inverted range" "lower bound"
                          (rt-call "OP-OSRANDOMINT" 10 5 io)))
        (let* ((stdin-r (aref (rt-call "OP-OSSTDIN" io) 0))
               (stdout-w (aref (rt-call "OP-OSSTDOUT" io) 0))
               (stderr-w (aref (rt-call "OP-OSSTDERR" io) 0)))
          (rt-call "RELEASE" stdin-r)
          (rt-call "RELEASE" stdout-w)
          (rt-call "RELEASE" stderr-w)
          (check "release standard reader noop" (not (rt-call "CIR-READER-CLOSED-P" stdin-r)))
          (check "release standard writer noop" (not (rt-call "CIR-WRITER-CLOSED-P" stdout-w)))
          (check "release standard stderr noop" (not (rt-call "CIR-WRITER-CLOSED-P" stderr-w))))
        (let* ((base-dir (format nil "/tmp/cir-rt-test-~D-~D"
                                 (get-universal-time) (sb-posix:getpid)))
               (file-path (format nil "~A/sample.txt" base-dir))
               (stream-path (format nil "~A/stream.txt" base-dir)))
          (unwind-protect
               (progn
                 (ensure-directories-exist (concatenate 'string base-dir "/"))
                 (let ((wres (aref (rt-call "OP-OSWRITEFILE" file-path "hello" io) 0)))
                   (check-equal "osWriteFile Ok" 1 (rt-call "CTOR-TAG" wres)))
                 (let ((ares (aref (rt-call "OP-OSAPPENDFILE" file-path " world" io) 0)))
                   (check-equal "osAppendFile Ok" 1 (rt-call "CTOR-TAG" ares)))
                 (let ((rres (aref (rt-call "OP-OSREADFILE" file-path io) 0)))
                   (check-equal "osReadFile Ok" 1 (rt-call "CTOR-TAG" rres))
                   (check-equal "osReadFile text" "hello world" (aref (rt-call "CTOR-SLOTS" rres) 0)))
                 (let ((eres (aref (rt-call "OP-OSEXISTS" file-path io) 0)))
                   (check-equal "osExists Ok" 1 (rt-call "CTOR-TAG" eres))
                   (check-equal "osExists true" t (aref (rt-call "CTOR-SLOTS" eres) 0)))
                 (let ((lres (aref (rt-call "OP-OSLISTDIR" base-dir io) 0)))
                   (check-equal "osListDir Ok" 1 (rt-call "CTOR-TAG" lres))
                   (check-equal "osListDir names" '("sample.txt")
                                (rt-list->cl (aref (rt-call "CTOR-SLOTS" lres) 0))))
                 (let ((miss (aref (rt-call "OP-OSREADFILE" (format nil "~A/nope.txt" base-dir) io) 0)))
                   (check-equal "osReadFile missing Err" 0 (rt-call "CTOR-TAG" miss))
                   (check-equal "osReadFile missing NotFound" 2
                                (rt-call "CTOR-TAG" (aref (rt-call "CTOR-SLOTS" miss) 0))))
                 (let* ((ow (aref (rt-call "OP-OSOPENWRITE" stream-path io) 0))
                        (w (aref (rt-call "CTOR-SLOTS" ow) 0)))
                   (check-equal "osOpenWrite OpenedWriter" 1 (rt-call "CTOR-TAG" ow))
                   (check-equal "writerWriteString Ok" 1
                                (rt-call "CTOR-TAG" (aref (rt-call "OP-WRITERWRITESTRING" w "line" io) 0)))
                   (check-equal "writerWriteLine Ok" 1
                                (rt-call "CTOR-TAG" (aref (rt-call "OP-WRITERWRITELINE" w "1" io) 0)))
                   (check-equal "writerFlush Ok" 1
                                (rt-call "CTOR-TAG" (aref (rt-call "OP-WRITERFLUSH" w io) 0)))
                   (check-equal "writerClose Ok" 1
                                (rt-call "CTOR-TAG" (aref (rt-call "OP-WRITERCLOSE" w io) 0)))
                   (check-rt-error "writerWriteString after close" "use after release"
                                   (rt-call "OP-WRITERWRITESTRING" w "x" io)))
                 (let* ((oa (aref (rt-call "OP-OSOPENAPPEND" stream-path io) 0))
                        (w (aref (rt-call "CTOR-SLOTS" oa) 0)))
                   (check-equal "osOpenAppend OpenedWriter" 1 (rt-call "CTOR-TAG" oa))
                   (rt-call "OP-WRITERWRITELINE" w "line2" io)
                   (rt-call "OP-WRITERCLOSE" w io))
                 (let* ((or1 (aref (rt-call "OP-OSOPENREAD" stream-path io) 0))
                        (r1 (aref (rt-call "CTOR-SLOTS" or1) 0)))
                   (check-equal "osOpenRead OpenedReader" 1 (rt-call "CTOR-TAG" or1))
                   (let ((l1 (aref (rt-call "OP-READERREADLINE" r1 io) 0))
                         (l2 (aref (rt-call "OP-READERREADLINE" r1 io) 0))
                         (l3 (aref (rt-call "OP-READERREADLINE" r1 io) 0)))
                     (check-equal "readerReadLine 1" "line1" (aref (rt-call "CTOR-SLOTS" l1) 0))
                     (check-equal "readerReadLine 2" "line2" (aref (rt-call "CTOR-SLOTS" l2) 0))
                     (check-equal "readerReadLine eof" 0 (rt-call "CTOR-TAG" l3)))
                   (check-equal "readerClose Ok" 1
                                (rt-call "CTOR-TAG" (aref (rt-call "OP-READERCLOSE" r1 io) 0)))
                   (check-rt-error "readerReadLine after close" "use after release"
                                   (rt-call "OP-READERREADLINE" r1 io)))
                 (let* ((or2 (aref (rt-call "OP-OSOPENREAD" stream-path io) 0))
                        (r2 (aref (rt-call "CTOR-SLOTS" or2) 0)))
                   (check-equal "readerReadAll" (format nil "line1~%line2~%")
                                (aref (rt-call "CTOR-SLOTS" (aref (rt-call "OP-READERREADALL" r2 io) 0)) 0))
                   (rt-call "RELEASE" (vector (rt-call "MAKE-CIR-ARRAY" :data (vector r2))))
                   (rt-call "RELEASE" r2)
                   (check "release marks reader closed" (rt-call "CIR-READER-CLOSED-P" r2))
                   (check-rt-error "readerReadLine after release" "use after release"
                                   (rt-call "OP-READERREADLINE" r2 io)))
                 (let* ((or3 (aref (rt-call "OP-OSOPENREAD" stream-path io) 0))
                        (r3 (aref (rt-call "CTOR-SLOTS" or3) 0)))
                   (check-equal "readerReadAllLines" '("line1" "line2")
                                (rt-list->cl
                                 (aref (rt-call "CTOR-SLOTS" (aref (rt-call "OP-READERREADALLLINES" r3 io) 0)) 0)))
                   (rt-call "RELEASE" r3)))
            (dolist (p (list file-path stream-path))
              (when (probe-file p)
                (ignore-errors (delete-file p))))
            (ignore-errors (sb-posix:rmdir base-dir))))
        (let ((done0 (rt-call "OP-OSEXIT" w1 io)))
          (check-equal "osExit done" :done (rt-call "CIR-WORLD-STATE" done0))
          (check-equal "osExit code" 0 (symbol-value exit-sym)))
        (let ((done42 (rt-call "OP-OSEXITWITHCODE" w1 42 io)))
          (check-equal "osExitWithCode done" :done (rt-call "CIR-WORLD-STATE" done42))
          (check-equal "osExitWithCode code" 42 (symbol-value exit-sym)))
        (check-rt-error "osExitWithCode -1" "0 and 255"
                        (rt-call "OP-OSEXITWITHCODE" w1 -1 io))
        (check-rt-error "osExitWithCode 256" "0 and 255"
                        (rt-call "OP-OSEXITWITHCODE" w1 256 io))
        (let ((done7 (rt-call "OP-OSEXITFAILURE" w1 7 io)))
          (check-equal "osExitFailure done" :done (rt-call "CIR-WORLD-STATE" done7))
          (check-equal "osExitFailure code" 7 (symbol-value exit-sym)))
        (check-rt-error "osExitFailure 0" "1 and 255"
                        (rt-call "OP-OSEXITFAILURE" w1 0 io))
        (check-rt-error "osExitFailure 256" "1 and 255"
                        (rt-call "OP-OSEXITFAILURE" w1 256 io))))
    (progv (list test-mode-sym) (list t)
      (let ((out (with-output-to-string (*standard-output*)
                   (check-equal "run-entry :zero exit 0" 0
                                (rt-call "RUN-ENTRY" (lambda () 42) :zero nil)))))
        (check-equal "run-entry :zero prints value" (format nil "42~%") out))
      (check-equal "run-entry :osworld exit 9" 9
                   (rt-call "RUN-ENTRY"
                            (lambda (w)
                              (let* ((s (rt-call "OP-OSSTART" w))
                                     (w1 (aref s 0))
                                     (io (aref s 1)))
                                (rt-call "OP-OSEXITWITHCODE" w1 9 io)))
                            :osworld '("a")))
      (check-rt-error "run-entry re-signals in test mode" "boom"
                      (rt-call "RUN-ENTRY" (lambda () (rt-call "RUNTIME-ERROR" "boom")) :zero nil)))
    (dolist (id *concurrency-oracle-ids*)
      (let* ((suffix (subseq id 4))
             (sym-name (string-upcase (concatenate 'string "OP-" suffix)))
             (expected (concatenate 'string "unsupported concurrency oracle: " id)))
        (check-rt-error (format nil "concurrency oracle ~A" id) expected
                        (apply (symbol-function (rt-sym sym-name)) nil))))
    (let* ((oc (rt-call "MAKE-ORACLE-CLOSURE" (lambda (a b) (+ a b)) 2))
           (oc0 (funcall oc))
           (oc1 (funcall oc 10)))
      (check-equal "oracle closure 0-arg returns self" oc oc0)
      (check-equal "oracle closure partial 0-arg returns self" oc1 (funcall oc1))
      (check-equal "oracle closure full call" 30 (funcall oc 10 20))
      (check-equal "oracle closure partial then finish" 30 (funcall oc1 20))
      (check-rt-error "oracle closure over-application" "oracle expects 2 arguments, got 3"
                      (funcall oc 1 2 3)))
    (let* ((io (rt-val "+IO+"))
           (mo-acqrel (rt-call "MAKE-CTOR" 0 "AcqRel" nil (rt-val "+EMPTY-SLOTS+")))
           (mo-relaxed (rt-call "MAKE-CTOR" 1 "Relaxed" nil (rt-val "+EMPTY-SLOTS+")))
           (mo-seqcst (rt-call "MAKE-CTOR" 2 "SeqCst" nil (rt-val "+EMPTY-SLOTS+")))
           (mo-bad (rt-call "MAKE-CTOR" 9 "Bad" nil (rt-val "+EMPTY-SLOTS+")))
           (ab-rec (rt-call "OP-ATOMICBOOLNEW" nil io))
           (ab (aref ab-rec 0))
           (ab-l0 (rt-call "OP-ATOMICBOOLLOAD" ab mo-relaxed io))
           (ab-s1 (rt-call "OP-ATOMICBOOLSTORE" ab t mo-acqrel io))
           (ab-l1 (rt-call "OP-ATOMICBOOLLOAD" ab mo-seqcst ab-s1))
           (ab-cas-miss (rt-call "OP-ATOMICBOOLCOMPAREEXCHANGE" ab nil nil mo-acqrel io))
           (ab-cas-hit (rt-call "OP-ATOMICBOOLCOMPAREEXCHANGE" ab t nil mo-seqcst io))
           (ab-l2 (rt-call "OP-ATOMICBOOLLOAD" ab mo-acqrel io))
           (max-u64 (1- (ash 1 64)))
           (au-rec (rt-call "OP-ATOMICU64NEW" max-u64 io))
           (au (aref au-rec 0))
           (au-l0 (rt-call "OP-ATOMICU64LOAD" au mo-acqrel io))
           (au-fa (rt-call "OP-ATOMICU64FETCHADD" au 3 mo-relaxed io))
           (au-l1 (rt-call "OP-ATOMICU64LOAD" au mo-seqcst io))
           (au-fs (rt-call "OP-ATOMICU64FETCHSUB" au 5 mo-acqrel io))
           (au-l2 (rt-call "OP-ATOMICU64LOAD" au mo-relaxed io))
           (au-cas-miss (rt-call "OP-ATOMICU64COMPAREEXCHANGE" au 0 42 mo-acqrel io))
           (au-cas-hit (rt-call "OP-ATOMICU64COMPAREEXCHANGE" au (- max-u64 2) 99 mo-seqcst io))
           (au-st (rt-call "OP-ATOMICU64STORE" au 12345 mo-acqrel io))
           (au-l3 (rt-call "OP-ATOMICU64LOAD" au mo-acqrel au-st)))
      (check-equal "atomicBool initial False" nil (aref ab-l0 0))
      (check "atomicBoolStore returns io" (eq io ab-s1))
      (check-equal "atomicBool load True" t (aref ab-l1 0))
      (check-equal "atomicBool CAS miss ok" nil (aref ab-cas-miss 0))
      (check-equal "atomicBool CAS miss current" t (aref ab-cas-miss 1))
      (check-equal "atomicBool CAS hit ok" t (aref ab-cas-hit 0))
      (check-equal "atomicBool CAS hit current" t (aref ab-cas-hit 1))
      (check-equal "atomicBool after CAS" nil (aref ab-l2 0))
      (check-equal "atomicU64 initial max" max-u64 (aref au-l0 0))
      (check-equal "atomicU64 fetchAdd prev" max-u64 (aref au-fa 0))
      (check-equal "atomicU64 fetchAdd wrap" 2 (aref au-l1 0))
      (check-equal "atomicU64 fetchSub prev" 2 (aref au-fs 0))
      (check-equal "atomicU64 fetchSub wrap" (- max-u64 2) (aref au-l2 0))
      (check-equal "atomicU64 CAS miss ok" nil (aref au-cas-miss 0))
      (check-equal "atomicU64 CAS miss current" (- max-u64 2) (aref au-cas-miss 1))
      (check-equal "atomicU64 CAS hit ok" t (aref au-cas-hit 0))
      (check-equal "atomicU64 CAS hit current" (- max-u64 2) (aref au-cas-hit 1))
      (check-equal "atomicU64 store/load" 12345 (aref au-l3 0))
      (check-rt-error "atomicBool invalid MemoryOrder" "MemoryOrder"
                      (rt-call "OP-ATOMICBOOLLOAD" ab mo-bad io)))
    ;; std:par sequential operations
    (let* ((io (rt-val "+IO+"))
           (jr (rt-call "OP-PARJOIN" (lambda () 11) (lambda () 31) io))
           (m0 (rt-call "OP-MUTARRAYNEW" 4 "init"))
           (sr (rt-call "OP-PARSPLIT" 2 2 m0
                        (lambda (s)
                          (let* ((s1 (rt-call "OP-MUTSLICESET" s 0 "a"))
                                 (s2 (rt-call "OP-MUTSLICESET" s1 1 "b"))
                                 (g (rt-call "OP-MUTSLICEGET" s2 1)))
                            (vector (aref g 0) (aref g 1))))
                        (lambda (s)
                          (let* ((s1 (rt-call "OP-MUTSLICESET" s 0 "c"))
                                 (sw (rt-call "OP-MUTSLICESWAP" s1 1 "d")))
                            (vector (aref sw 0) (aref sw 1))))
                        io))
           (frozen (rt-call "OP-MUTARRAYFREEZE" (aref sr 0)))
           (init-called nil)
           (zf (rt-call "OP-PARFORBLOCKS" 0
                        (lambda () (setf init-called t) 0)
                        (lambda (acc blk) (+ acc blk))
                        io))
           (pf (rt-call "OP-PARFORBLOCKS" 6
                        (lambda () 0)
                        (lambda (acc blk) (+ acc blk 1))
                        io)))
      (check-equal "parJoin left" 11 (aref jr 0))
      (check-equal "parJoin right" 31 (aref jr 1))
      (check-equal "parSplit left result" "b" (aref sr 1))
      (check-equal "parSplit right swap old" "init" (aref sr 2))
      (check-equal "parSplit frozen array" "[\"a\", \"b\", \"c\", \"d\"]"
                   (rt-call "FORMAT-VALUE" frozen))
      (check-equal "parForBlocks 0 does not call initWorker" nil init-called)
      (check-equal "parForBlocks 0 returns Nil" nil (rt-list->cl (aref zf 0)))
      (check-equal "parForBlocks 6 returns sum 21" '(21) (rt-list->cl (aref pf 0))))))

(defun run-all ()
  (load-runtime-cleanly)
  (test-packages-and-oracle-coverage)
  (test-format-value)
  (test-bits-codes-ctor-global)
  (test-pure-oracles)
  (test-effect-oracles-and-lifecycle)
  (if *failed-checks*
      (progn
        (dolist (msg (nreverse *failed-checks*))
          (format *error-output* "~A~%" msg))
        (format *error-output* "FAILED: ~D passed, ~D failed~%"
                *passed-checks* (length *failed-checks*))
        (sb-ext:exit :code 1))
      (progn
        (format t "PASS: ~D checks passed~%" *passed-checks*)
        (sb-ext:exit :code 0))))

(run-all)
