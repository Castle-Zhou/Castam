(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-posix)
  (defpackage #:castam-primitive-runtime
    (:nicknames #:pr)
    (:use #:cl)
    (:export #:call-with-float-traps-masked
             #:wrap-fixed-integer
             #:int-to-nat-count
             #:positive-int-p
             #:parse-int
             #:parse-float
             #:format-float
             #:format-fixed-float
             #:float-round
             #:float-to-bits
             #:bits-to-float
             #:numeric-op
             #:bitwise-op
             #:conversion-op
             #:seed-from-int
             #:seed-next
             #:str-eq
             #:str-lt
             #:str-concat
             #:str-length
             #:str-char-at
             #:str-to-chars
             #:str-from-chars
             #:str-substring
             #:str-lines
             #:str-words
             #:str-split
             #:str-join
             #:str-trim
             #:str-starts-with
             #:str-ends-with
             #:str-to-upper
             #:str-to-lower
             #:str-contains
             #:chr-eq
             #:chr-lt
             #:chr-is-digit
             #:chr-is-alpha
             #:chr-is-space
             #:chr-to-upper
             #:chr-to-lower
             #:chr-to-int
             #:chr-from-int
             #:chr-show
             #:vec-at
             #:vec-modify
             #:vec-slice
             #:simd-float-sqrt
             #:simd-float-abs
             #:simd-float-neg
             #:simd-float-min
             #:simd-float-max
             #:simd-float-fma
             #:simd-float-cmp
             #:io-error-info
             #:parse-path
             #:strip-line-cr
             #:read-line-from
             #:read-all-from
             #:read-all-lines-from
             #:write-string-to
             #:write-and-flush
             #:flush-stream
             #:open-reader
             #:open-writer
             #:close-reader-stream
             #:close-writer-stream
             #:read-file-string
             #:write-file-string
             #:path-exists-p
             #:list-directory-names
             #:get-env
             #:current-time-millis
             #:random-int-in-range
             #:exit-code-error
             #:primitive-op
             #:primitive-op-p
             #:primitive-op-id
             #:primitive-op-fn
             #:primitive-op-arity
             #:primitive-op-semantics-domain
             #:*primitive-runtime-ops*
             #:primitive-runtime-call)))

(in-package #:castam-primitive-runtime)

(defun call-with-float-traps-masked (function)
  (sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :underflow)
    (funcall function)))

(defun wrap-fixed-integer (value bits signed)
  (if bits
      (let* ((modulus (ash 1 bits))
             (unsigned (mod value modulus)))
        (if (and signed (>= unsigned (ash 1 (1- bits))))
            (- unsigned modulus)
            unsigned))
      value))

(defun int-to-nat-count (value)
  (if (plusp value) value 0))

(defun positive-int-p (value)
  (plusp value))

(defun float-type-for-bits (bits)
  (if (eql bits 32) 'single-float 'double-float))

(defun call-with-numeric-traps (kind function)
  (if (eq kind :float)
      (call-with-float-traps-masked function)
      (funcall function)))

(defun format-float (value params)
  (cond
    ((sb-ext:float-nan-p value) (getf params :display-nan))
    ((sb-ext:float-infinity-p value)
     (if (minusp value)
         (getf params :display-neg-inf)
         (getf params :display-pos-inf)))
    (t
     (let ((*read-default-float-format*
             (if (typep value 'single-float) 'single-float 'double-float)))
       (format nil (getf params :fixed-format-control)
               value)))))

(defun format-fixed-float (value digits params)
  (let ((value (coerce value 'double-float)))
    (cond
      ((sb-ext:float-nan-p value)
       (getf params :display-nan))
      ((sb-ext:float-infinity-p value)
       (if (minusp value)
           (getf params :display-neg-inf)
           (getf params :display-pos-inf)))
      (t
       (let* ((negative (or (< value 0)
                            (and (zerop value)
                                 (minusp (float-sign value)))))
              (magnitude (abs (rational value)))
              (scale (expt 10 digits))
              (scaled (round (* magnitude scale)))
              (integer-part (truncate scaled scale))
              (fraction-part (mod scaled scale)))
         (if (zerop digits)
             (format nil "~A~D" (if negative "-" "") integer-part)
             (format nil "~A~D.~v,'0D"
                     (if negative "-" "")
                     integer-part digits fraction-part)))))))

(defun parse-int (string)
  (let ((length (length string)))
    (when (zerop length)
      (return-from parse-int (values nil nil)))
    (let ((start 0)
          (sign 1))
      (cond
        ((char= (char string 0) #\-)
         (setf sign -1 start 1))
        ((char= (char string 0) #\+)
         (setf start 1)))
      (when (>= start length)
        (return-from parse-int (values nil nil)))
      (let ((value 0))
        (loop for index from start below length
              do (let ((digit (digit-char-p (char string index) 10)))
                   (unless digit
                     (return-from parse-int (values nil nil)))
                   (setf value (+ (* value 10) digit))))
        (values (* sign value) t)))))

(defun parse-float (string)
  (let ((length (length string))
        (index 0)
        (negative nil)
        (mantissa 0)
        (digit-count 0)
        (fraction-digits 0)
        (exponent 0)
        (exponent-sign 1))
    (when (zerop length)
      (return-from parse-float (values nil nil)))
    (let ((first-char (char string 0)))
      (cond
        ((char= first-char #\-)
         (setf negative t index 1))
        ((char= first-char #\+)
         (setf index 1))))
    (loop while (and (< index length)
                     (digit-char-p (char string index) 10))
          do (setf mantissa (+ (* mantissa 10)
                               (digit-char-p (char string index) 10)))
             (incf digit-count)
             (incf index))
    (when (and (< index length) (char= (char string index) #\.))
      (incf index)
      (loop while (and (< index length)
                       (digit-char-p (char string index) 10))
            do (setf mantissa (+ (* mantissa 10)
                                 (digit-char-p (char string index) 10)))
               (incf digit-count)
               (incf fraction-digits)
               (incf index)))
    (when (zerop digit-count)
      (return-from parse-float (values nil nil)))
    (when (and (< index length)
               (or (char= (char string index) #\e)
                   (char= (char string index) #\E)))
      (incf index)
      (when (and (< index length)
                 (or (char= (char string index) #\-)
                     (char= (char string index) #\+)))
        (when (char= (char string index) #\-)
          (setf exponent-sign -1))
        (incf index))
      (let ((exponent-digits 0))
        (loop while (and (< index length)
                         (digit-char-p (char string index) 10))
              do (when (< exponent 100000)
                   (setf exponent (+ (* exponent 10)
                                     (digit-char-p (char string index) 10))))
                 (incf exponent-digits)
                 (incf index))
        (when (zerop exponent-digits)
          (return-from parse-float (values nil nil)))))
    (unless (= index length)
      (return-from parse-float (values nil nil)))
    (let* ((signed-exp (* exponent-sign exponent))
           (magnitude-order (+ signed-exp (- fraction-digits) digit-count))
           (signed-zero (if negative -0.0d0 0.0d0)))
      (cond
        ((zerop mantissa) (values signed-zero t))
        ((> magnitude-order 310) (values nil nil))
        ((< magnitude-order -340) (values signed-zero t))
        (t
         (let* ((scale (+ signed-exp (- fraction-digits)))
                (rational-value
                  (if (minusp scale)
                      (/ mantissa (expt 10 (- scale)))
                      (* mantissa (expt 10 scale))))
                (signed-rational (if negative (- rational-value) rational-value)))
           (handler-case
               (let ((result
                       (call-with-float-traps-masked
                        (lambda () (coerce signed-rational 'double-float)))))
                 (if (or (sb-ext:float-infinity-p result)
                         (sb-ext:float-nan-p result))
                     (values nil nil)
                     (values result t)))
             (arithmetic-error () (values nil nil)))))))))

(defun float-round (value round-kind params)
  (if (or (sb-ext:float-nan-p value) (sb-ext:float-infinity-p value))
      (values nil
              (list :code (getf params :non-finite-round-error)
                    :message "floatFloor, floatCeil, and floatRound require a finite Float"))
      (values (call-with-float-traps-masked
               (lambda ()
                 (ecase round-kind
                   (:floor (floor value))
                   (:ceil (ceiling value))
                   (:round (round value)))))
              nil)))

(defun float-to-bits (value)
  (let ((double (coerce value 'double-float)))
    (ldb (byte 64 0) (sb-kernel:double-float-bits double))))

(defun bits-to-float (bits)
  (if (and (integerp bits) (<= 0 bits) (< bits (ash 1 64)))
      (let ((hi (if (logbitp 63 bits)
                    (- (ash bits -32) (ash 1 32))
                    (ash bits -32)))
            (lo (ldb (byte 32 0) bits)))
        (values (sb-kernel:make-double-float hi lo) nil))
      (values nil
              (list :code :out-of-range
                    :message "bitsToFloat requires an integer in [0, 2^64 - 1]"))))

(defun numeric-op (op kind args params)
  (ecase op
    (:eq
     (values (call-with-numeric-traps
              kind (lambda () (= (first args) (second args))))
             nil))
    (:lt
     (values (call-with-numeric-traps
              kind (lambda () (< (first args) (second args))))
             nil))
    (:add
     (values (call-with-numeric-traps
              kind (lambda () (+ (first args) (second args))))
             nil))
    (:mul
     (values (call-with-numeric-traps
              kind (lambda () (* (first args) (second args))))
             nil))
    (:neg
     (values (call-with-numeric-traps kind (lambda () (- (first args)))) nil))
    (:div
     (let ((left (first args))
           (right (second args)))
       (if (eq kind :integer)
           (if (zerop right)
               (values nil
                       '(:code :division-by-zero
                         :message "integer division by zero"))
               (values (truncate left right) nil))
           (values (call-with-float-traps-masked (lambda () (/ left right)))
                   nil))))
    (:mod
     (let ((left (first args))
           (right (second args)))
       (if (zerop right)
           (values nil
                   '(:code :division-by-zero
                     :message "integer modulo by zero"))
           (values (rem left right) nil))))
    (:show
     (let ((value (first args)))
       (if (eq kind :integer)
           (values (format nil "~D" value) nil)
           (values (format-float value params) nil))))))

(defun bitwise-op (op args bits signed)
  (let* ((mask (1- (ash 1 bits)))
         (low-a (logand (first args) mask)))
    (ecase op
      (:bit-and
       (wrap-fixed-integer (logand low-a (logand (second args) mask)) bits signed))
      (:bit-or
       (wrap-fixed-integer (logior low-a (logand (second args) mask)) bits signed))
      (:bit-xor
       (wrap-fixed-integer (logxor low-a (logand (second args) mask)) bits signed))
      (:bit-not
       (wrap-fixed-integer (logand (lognot low-a) mask) bits signed))
      (:shl
       (let ((k (logand (second args) #xFFFFFFFF)))
         (if (>= k bits)
             0
             (wrap-fixed-integer (logand (ash low-a k) mask) bits signed))))
      (:shr
       (let ((k (logand (second args) #xFFFFFFFF)))
         (if (>= k bits)
             0
             (wrap-fixed-integer (ash low-a (- k)) bits signed))))
      (:sar
       (let ((sx (wrap-fixed-integer (first args) bits t))
             (k (logand (second args) #xFFFFFFFF)))
         (if (>= k bits)
             (if (minusp sx) -1 0)
             (ash sx (- k)))))
      (:rotl
       (let ((r (mod (logand (second args) #xFFFFFFFF) bits)))
         (if (zerop r)
             (wrap-fixed-integer low-a bits signed)
             (wrap-fixed-integer
              (logand (logior (ash low-a r) (ash low-a (- r bits))) mask)
              bits signed))))
      (:rotr
       (let ((r (mod (logand (second args) #xFFFFFFFF) bits)))
         (if (zerop r)
             (wrap-fixed-integer low-a bits signed)
             (wrap-fixed-integer
              (logand (logior (ash low-a (- r)) (ash low-a (- bits r))) mask)
              bits signed))))
      (:popcount
       (logcount low-a))
      (:clz
       (if (zerop low-a)
           bits
           (- bits (integer-length low-a))))
      (:ctz
       (if (zerop low-a)
           bits
           (1- (integer-length (logand low-a (- low-a)))))))))

(defun conversion-op (op value source-bits target-bits target-signed)
  (ecase op
    (:int-to-float
     (coerce value (float-type-for-bits target-bits)))
    (:float-to-float
     (coerce (coerce value (float-type-for-bits source-bits))
             (float-type-for-bits target-bits)))
    ((:fixed-to-int :int-to-fixed)
     (wrap-fixed-integer value target-bits target-signed))))

(defun seed-from-int (value params)
  (logand value (getf params :mask)))

(defun seed-next (state params)
  (let* ((mask (getf params :mask))
         (s1 (getf params :shift1))
         (s2 (getf params :shift2))
         (s3 (getf params :shift3))
         (state (logand (+ state (getf params :gamma)) mask))
         (z (logand (* (logxor state (ash state (- s1)))
                       (getf params :mult1))
                    mask))
         (z (logand (* (logxor z (ash z (- s2)))
                       (getf params :mult2))
                    mask))
         (value (logand (logxor z (ash z (- s3))) mask)))
    (values state value)))

(defun str-eq (a b)
  (not (null (string= a b))))

(defun str-lt (a b)
  (not (null (string< a b))))

(defun str-concat (a b)
  (concatenate 'string a b))

(defun str-length (string)
  (length string))

(defun str-char-at (string index)
  (if (and (>= index 0) (< index (length string)))
      (values (char string index) t)
      (values nil nil)))

(defun str-to-chars (string)
  (loop for character across string collect character))

(defun str-from-chars (characters)
  (coerce characters 'string))

(defun str-substring (string start count)
  (let* ((string-length (length string))
         (end (min string-length (+ start count))))
    (if (>= start string-length)
        ""
        (subseq string start (max start end)))))

(defun str-whitespace-p (character params)
  (member (char-code character)
          (getf params :whitespace-char-codes)))

(defun str-lines (string params)
  (let ((parts nil)
        (start 0)
        (separator (code-char (getf params :line-separator-code)))
        (length (length string)))
    (loop for index from 0 below length
          when (char= (char string index) separator)
            do (push (subseq string start index) parts)
               (setf start (1+ index)))
    (push (subseq string start length) parts)
    (nreverse parts)))

(defun str-words (string params)
  (let ((parts nil)
        (start nil)
        (length (length string)))
    (loop for index from 0 below length
          do (let ((character (char string index)))
               (if (str-whitespace-p character params)
                   (when start
                     (push (subseq string start index) parts)
                     (setf start nil))
                   (unless start
                     (setf start index)))))
    (when start
      (push (subseq string start length) parts))
    (nreverse parts)))

(defun str-split (string separator)
  (if (zerop (length separator))
      (loop for character across string
            collect (string character))
      (let ((parts nil)
            (start 0)
            (separator-length (length separator)))
        (loop
          (let ((position (search separator string
                                  :start2 start :test #'char=)))
            (if position
                (progn
                  (push (subseq string start position) parts)
                  (setf start (+ position separator-length)))
                (progn
                  (push (subseq string start (length string)) parts)
                  (return (nreverse parts)))))))))

(defun str-join (parts separator)
  (with-output-to-string (output)
    (loop for part in parts
          for first = t then nil
          do (unless first (write-string separator output))
             (write-string part output))))

(defun str-trim (string params)
  (let ((start 0)
        (end (length string)))
    (loop while (and (< start end)
                     (str-whitespace-p (char string start) params))
          do (incf start))
    (loop while (and (> end start)
                     (str-whitespace-p (char string (1- end)) params))
          do (decf end))
    (subseq string start end)))

(defun str-starts-with (string prefix)
  (not (null (and (<= (length prefix) (length string))
                  (string= prefix string :end2 (length prefix))))))

(defun str-ends-with (string suffix)
  (let ((suffix-length (length suffix)))
    (not (null (and (<= suffix-length (length string))
                    (string= suffix string
                             :start2 (- (length string) suffix-length)))))))

(defun str-to-upper (string)
  (string-upcase string))

(defun str-to-lower (string)
  (string-downcase string))

(defun str-contains (string needle)
  (not (null (search needle string :test #'char=))))

(defun chr-eq (a b)
  (not (null (char= a b))))

(defun chr-lt (a b)
  (not (null (char< a b))))

(defun chr-is-digit (character)
  (not (null (digit-char-p character))))

(defun chr-is-alpha (character)
  (not (null (alpha-char-p character))))

(defun chr-is-space (character params)
  (not (null (str-whitespace-p character params))))

(defun chr-to-upper (character)
  (char-upcase character))

(defun chr-to-lower (character)
  (char-downcase character))

(defun chr-to-int (character)
  (char-code character))

(defun chr-from-int (code)
  (if (and (>= code 0)
           (<= code #x10FFFF)
           (not (<= #xD800 code #xDFFF)))
      (values (code-char code) t)
      (values nil nil)))

(defun chr-show (character)
  (string character))

(defun vec-at (vector index)
  (if (and (>= index 0) (< index (length vector)))
      (values (aref vector index) t)
      (values nil nil)))

(defun vec-modify (vector index new-element)
  (if (and (>= index 0) (< index (length vector)))
      (let ((copy (copy-seq vector)))
        (setf (aref copy index) new-element)
        (values copy t))
      (values nil nil)))

(defun vec-slice (length-bound vector start count)
  (if (and (>= start 0)
           (>= count 0)
           (<= (+ start count) length-bound)
           (<= (+ start count) (length vector)))
      (values (subseq vector start (+ start count)) t)
      (values nil nil)))

(defun simd-float-zero (bits &optional negative)
  (if (eql bits 32)
      (if negative -0.0f0 0.0f0)
      (if negative -0.0d0 0.0d0)))

(defun simd-float-nan (bits)
  (if (eql bits 32)
      (sb-kernel:make-single-float #x7FC00000)
      (sb-kernel:make-double-float #x7FF80000 0)))

(defun simd-coerce-float (value bits)
  (coerce value (float-type-for-bits bits)))

(defun simd-float-sqrt (value bits)
  (let* ((ftype (float-type-for-bits bits))
         (x (coerce value ftype)))
    (call-with-float-traps-masked
     (lambda ()
       (cond
         ((sb-ext:float-nan-p x) x)
         ((zerop x) x)
         ((< x 0) (simd-float-nan bits))
         ((sb-ext:float-infinity-p x) x)
         (t (coerce (sqrt x) ftype)))))))

(defun simd-float-abs (value bits)
  (let* ((ftype (float-type-for-bits bits))
         (x (coerce value ftype)))
    (call-with-float-traps-masked
     (lambda ()
       (cond
         ((sb-ext:float-nan-p x) x)
         ((zerop x) (simd-float-zero bits nil))
         (t (coerce (abs x) ftype)))))))

(defun simd-float-neg (value bits)
  (let ((x (simd-coerce-float value bits)))
    (call-with-float-traps-masked (lambda () (- x)))))

(defun simd-float-min (a b bits)
  (let ((fa (simd-coerce-float a bits))
        (fb (simd-coerce-float b bits)))
    (call-with-float-traps-masked
     (lambda ()
       (cond
         ((sb-ext:float-nan-p fa) fb)
         ((sb-ext:float-nan-p fb) fa)
         ((and (zerop fa) (zerop fb))
          (if (or (minusp (float-sign fa)) (minusp (float-sign fb)))
              (simd-float-zero bits t)
              (simd-float-zero bits nil)))
         ((< fa fb) fa)
         (t fb))))))

(defun simd-float-max (a b bits)
  (let ((fa (simd-coerce-float a bits))
        (fb (simd-coerce-float b bits)))
    (call-with-float-traps-masked
     (lambda ()
       (cond
         ((sb-ext:float-nan-p fa) fb)
         ((sb-ext:float-nan-p fb) fa)
         ((and (zerop fa) (zerop fb))
          (if (and (minusp (float-sign fa)) (minusp (float-sign fb)))
              (simd-float-zero bits t)
              (simd-float-zero bits nil)))
         ((> fa fb) fa)
         (t fb))))))

(defun simd-float-fma (a b c bits)
  (let* ((ftype (float-type-for-bits bits))
         (fa (coerce a ftype))
         (fb (coerce b ftype))
         (fc (coerce c ftype)))
    (call-with-float-traps-masked
     (lambda ()
       (cond
         ((or (sb-ext:float-nan-p fa)
              (sb-ext:float-nan-p fb)
              (sb-ext:float-nan-p fc))
          (coerce (+ (* fa fb) fc) ftype))
         ((or (sb-ext:float-infinity-p fa)
              (sb-ext:float-infinity-p fb))
          (coerce (+ (* fa fb) fc) ftype))
         ((sb-ext:float-infinity-p fc)
          fc)
         (t
          (let ((exact (+ (* (rational fa) (rational fb)) (rational fc))))
            (if (zerop exact)
                (let ((prod-neg (not (eq (minusp (float-sign fa))
                                         (minusp (float-sign fb)))))
                      (c-neg (minusp (float-sign fc))))
                  (if (and (or (zerop fa) (zerop fb))
                           (zerop fc)
                           prod-neg
                           c-neg)
                      (simd-float-zero bits t)
                      (simd-float-zero bits nil)))
                (let ((res (coerce exact ftype)))
                  (if (and (zerop res) (minusp exact))
                      (simd-float-zero bits t)
                      res))))))))))

(defun simd-float-cmp (op a b bits)
  (let ((fa (simd-coerce-float a bits))
        (fb (simd-coerce-float b bits)))
    (call-with-float-traps-masked
     (lambda ()
       (and (not (sb-ext:float-nan-p fa))
            (not (sb-ext:float-nan-p fb))
            (ecase op
              (:eq (= fa fb))
              (:lt (< fa fb))
              (:le (<= fa fb))))))))

(defun simd-map1 (v width fn)
  (let ((out (make-array width)))
    (dotimes (i width out)
      (setf (svref out i) (funcall fn (svref v i))))))

(defun simd-map2 (a b width fn)
  (let ((out (make-array width)))
    (dotimes (i width out)
      (setf (svref out i) (funcall fn (svref a i) (svref b i))))))

(defun simd-map3 (a b c width fn)
  (let ((out (make-array width)))
    (dotimes (i width out)
      (setf (svref out i) (funcall fn (svref a i) (svref b i) (svref c i))))))

(defun simd-cmp-mask (a b width pred)
  (let ((bits 0))
    (dotimes (i width bits)
      (when (funcall pred (svref a i) (svref b i))
        (setf bits (logior bits (ash 1 i)))))))

(defun simd-select (mask a b width)
  (let ((out (make-array width)))
    (dotimes (i width out)
      (setf (svref out i)
            (if (logbitp i mask) (svref a i) (svref b i))))))

(defun simd-with-lane (v idx val width)
  (if (and (integerp idx) (>= idx 0) (< idx width))
      (let ((out (copy-seq v)))
        (setf (svref out idx) val)
        (values out nil))
      (values nil (list :code :array-index-out-of-range
                        :message "SIMD lane index is out of bounds"
                        :value idx))))

(defun simd-lane-at (v idx width)
  (if (and (integerp idx) (>= idx 0) (< idx width))
      (values (svref v idx) nil)
      (values nil (list :code :array-index-out-of-range
                        :message "SIMD lane index is out of bounds"
                        :value idx))))

(defun io-error-info (condition)
  (let ((message (princ-to-string condition)))
    (cond
      ((typep condition 'sb-ext:file-does-not-exist)
       (list :code :io-not-found :io-name "NotFound" :message message))
      ((search "permission denied" message :test #'char-equal)
       (list :code :io-permission-denied :io-name "PermissionDenied" :message message))
      (t
       (list :code :io-failure :io-name "IoFailure" :message message)))))

(defun invalid-path-info (message)
  (list :code :io-invalid-path :io-name "InvalidPath" :message message))

(defun parse-path (path)
  (cond
    ((zerop (length path))
     (values nil (invalid-path-info "empty path")))
    ((find (code-char 0) path)
     (values nil (invalid-path-info "path contains NUL")))
    (t
     (handler-case
         (values (parse-namestring path) nil)
       (error (condition)
         (values nil (invalid-path-info (princ-to-string condition))))))))

(defun strip-line-cr (line)
  (if (and (plusp (length line))
           (char= (char line (1- (length line))) #\Return))
      (subseq line 0 (1- (length line)))
      line))

(defun read-line-from (stream)
  (handler-case
      (let ((line (read-line stream nil nil)))
        (if (null line)
            (values :eof nil)
            (values (strip-line-cr line) nil)))
    (error (condition)
      (values nil (io-error-info condition)))))

(defun read-all-string* (stream)
  (let ((eof (make-symbol "EOF")))
    (with-output-to-string (out)
      (loop for character = (read-char stream nil eof)
            until (eq character eof)
            do (write-char character out)))))

(defun read-all-from (stream)
  (handler-case
      (values (read-all-string* stream) nil)
    (error (condition)
      (values nil (io-error-info condition)))))

(defun read-all-lines-from (stream)
  (handler-case
      (let ((lines nil))
        (loop for line = (read-line stream nil nil)
              while line
              do (push (strip-line-cr line) lines))
        (values (nreverse lines) nil))
    (error (condition)
      (values nil (io-error-info condition)))))

(defun write-string-to (text stream newline-p)
  (handler-case
      (progn
        (write-string text stream)
        (when newline-p (write-char #\Newline stream))
        (values nil nil))
    (error (condition)
      (values nil (io-error-info condition)))))

(defun write-and-flush (text stream newline-p)
  (write-string text stream)
  (when newline-p (write-char #\Newline stream))
  (finish-output stream))

(defun flush-stream (stream)
  (handler-case
      (progn (finish-output stream) (values nil nil))
    (error (condition)
      (values nil (io-error-info condition)))))

(defun open-reader (path)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (values (open pathname
                          :direction :input
                          :external-format :utf-8)
                    nil)
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun open-writer (path append-p)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (values (open pathname
                          :direction :output
                          :if-exists (if append-p :append :supersede)
                          :if-does-not-exist :create
                          :external-format :utf-8)
                    nil)
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun close-reader-stream (stream standard-p closed-p)
  (if standard-p
      (values t nil)
      (handler-case
          (progn
            (unless closed-p (close stream))
            (values t nil))
        (error (condition)
          (values t (io-error-info condition))))))

(defun close-writer-stream (stream standard-p closed-p)
  (if standard-p
      (values t nil)
      (handler-case
          (progn
            (unless closed-p
              (finish-output stream)
              (close stream))
            (values t nil))
        (error (condition)
          (ignore-errors
            (unless closed-p (close stream)))
          (values t (io-error-info condition))))))

(defun read-file-string (path)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (let ((stream (open pathname
                                :direction :input
                                :external-format :utf-8)))
              (unwind-protect
                   (values (read-all-string* stream) nil)
                (ignore-errors (close stream))))
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun write-file-string (path content append-p)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (let ((stream
                    (open pathname
                          :direction :output
                          :if-exists (if append-p :append :supersede)
                          :if-does-not-exist :create
                          :external-format :utf-8)))
              (unwind-protect
                   (progn
                     (write-string content stream)
                     (finish-output stream)
                     (values nil nil))
                (ignore-errors (close stream))))
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun path-exists-p (path)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (values (not (null (probe-file pathname))) nil)
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun directory-entry-name (pathname)
  (let ((name (file-namestring pathname)))
    (if (and name (plusp (length name)))
        name
        (let ((directory (pathname-directory pathname)))
          (and directory (car (last directory)))))))

(defun list-directory-names (path)
  (multiple-value-bind (pathname err) (parse-path path)
    (if err
        (values nil err)
        (handler-case
            (cond
              ((not (uiop:directory-exists-p pathname))
               (values nil
                       (if (probe-file pathname)
                           (invalid-path-info path)
                           (list :code :io-not-found
                                 :io-name "NotFound"
                                 :message path))))
              (t
               (let* ((directory (uiop:ensure-directory-pathname pathname))
                      (entries
                        (directory
                         (make-pathname
                          :name :wild :type :wild
                          :defaults directory)))
                      (names
                        (sort
                         (remove-if
                          (lambda (name)
                            (or (null name)
                                (string= name ".")
                                (string= name "..")))
                          (mapcar #'directory-entry-name entries))
                         #'string<)))
                 (values names nil))))
          (error (condition)
            (values nil (io-error-info condition)))))))

(defun get-env (name)
  (let ((value (uiop:getenv name)))
    (if value
        (values value t)
        (values nil nil))))

(defun current-time-millis ()
  (multiple-value-bind (seconds microseconds)
      (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

(defun random-int-in-range (lo hi random-state)
  (if (> lo hi)
      (values nil
              '(:code :invalid-argument
                :message "randomInt lower bound exceeds upper bound"))
      (values (+ lo (random (1+ (- hi lo)) random-state)) nil)))

(defun exit-code-error (kind code)
  (ecase kind
    (:exit
     (unless (<= 0 code 255)
       (list :code :invalid-argument
             :message "exitWithCode requires an exit code between 0 and 255"
             :value code)))
    (:exit-failure
     (unless (<= 1 code 255)
       (list :code :invalid-argument
             :message "exitFailure requires an exit code between 1 and 255"
             :value code)))))

(defstruct primitive-op
  (id nil :type string)
  fn
  (arity 0 :type integer)
  (semantics-domain nil))

(defparameter *pr-numeric-types*
  (list
   '(:suffix "Int" :kind :integer :bits nil :signed t)
   '(:suffix "Float" :kind :float :bits 64 :signed nil)
   '(:suffix "Float32" :kind :float :bits 32 :signed nil)
   '(:suffix "Int8" :kind :integer :bits 8 :signed t)
   '(:suffix "Int16" :kind :integer :bits 16 :signed t)
   '(:suffix "Int32" :kind :integer :bits 32 :signed t)
   '(:suffix "Int64" :kind :integer :bits 64 :signed t)
   '(:suffix "UInt8" :kind :integer :bits 8 :signed nil)
   '(:suffix "UInt16" :kind :integer :bits 16 :signed nil)
   '(:suffix "UInt32" :kind :integer :bits 32 :signed nil)
   '(:suffix "UInt64" :kind :integer :bits 64 :signed nil)))

(defun pr-register-op (table id arity domain fn)
  (setf (gethash id table)
        (make-primitive-op :id id :fn fn :arity arity
                           :semantics-domain domain)))

(defun build-primitive-runtime-ops ()
  (let ((table (make-hash-table :test #'equal))
        (ops '((:eq :eq "eq" 2)
               (:lt :lt "lt" 2)
               (:add :add "add" 2)
               (:mul :mul "mul" 2)
               (:neg :neg "neg" 1)
               (:div :div "div" 2)
               (:show :show "show" 1))))
    (dolist (type *pr-numeric-types*)
      (let ((kind (getf type :kind))
            (bits (getf type :bits))
            (signed (getf type :signed))
            (suffix (getf type :suffix)))
        (dolist (spec ops)
          (destructuring-bind (op op-tag label arity) spec
            (declare (ignore op-tag))
            (let ((id (format nil "std:~A~A" label suffix))
                  (op op))
              (pr-register-op
               table id arity (and (eq kind :float) :float)
               (lambda (args params)
                 (let* ((coerced (if (eq kind :float)
                                     (mapcar (lambda (x)
                                               (coerce x (float-type-for-bits bits)))
                                             args)
                                     args))
                        (kind-copy kind)
                        (bits-copy bits)
                        (signed-copy signed))
                   (multiple-value-bind (result err)
                       (numeric-op op kind-copy coerced params)
                     (if err
                         (values nil err)
                         (values
                          (cond
                            ((member op '(:eq :lt) :test #'eq) result)
                            ((eq op :show) result)
                            ((eq kind-copy :integer)
                             (wrap-fixed-integer result bits-copy signed-copy))
                            (t (coerce result (float-type-for-bits bits-copy))))
                          nil)))))))))
        (when (eq kind :integer)
          (let ((id (format nil "std:mod~A" suffix)))
            (pr-register-op
             table id 2 nil
             (lambda (args params)
               (declare (ignore params))
               (multiple-value-bind (result err)
                   (numeric-op :mod :integer args nil)
                 (if err
                     (values nil err)
                     (values (wrap-fixed-integer result bits signed) nil)))))))))
    (let ((bit-ops '((:bit-and "bitAnd" 2)
                     (:bit-or "bitOr" 2)
                     (:bit-xor "bitXor" 2)
                     (:bit-not "bitNot" 1)
                     (:shl "shl" 2)
                     (:shr "shr" 2)
                     (:rotl "rotl" 2)
                     (:rotr "rotr" 2)
                     (:popcount "popcount" 1)
                     (:clz "clz" 1)
                     (:ctz "ctz" 1))))
      (dolist (type *pr-numeric-types*)
        (let ((kind (getf type :kind))
              (bits (getf type :bits))
              (signed (getf type :signed))
              (suffix (getf type :suffix)))
          (when (and (eq kind :integer) bits)
            (dolist (spec bit-ops)
              (destructuring-bind (op label arity) spec
                (let ((id (format nil "std:~A~A" label suffix))
                      (op-copy op)
                      (b bits)
                      (s signed))
                  (pr-register-op
                   table id arity :bits
                   (lambda (args params)
                     (declare (ignore params))
                     (values (bitwise-op op-copy args b s) nil))))))
            (when signed
              (let ((id (format nil "std:sar~A" suffix))
                    (b bits))
                (pr-register-op
                 table id 2 :bits
                 (lambda (args params)
                   (declare (ignore params))
                   (values (bitwise-op :sar args b t) nil)))))))))
    (pr-register-op table "std:floatFromInt" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (conversion-op :int-to-float (first args) nil 64 nil) nil)))
    (pr-register-op table "std:float32FromInt" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (conversion-op :int-to-float (first args) nil 32 nil) nil)))
    (pr-register-op table "std:float32ToFloat" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (conversion-op :float-to-float (first args) 32 64 nil) nil)))
    (pr-register-op table "std:floatToFloat32" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (conversion-op :float-to-float (first args) 64 32 nil) nil)))
    (dolist (type *pr-numeric-types*)
      (let ((kind (getf type :kind))
            (bits (getf type :bits))
            (signed (getf type :signed))
            (name (getf type :suffix)))
        (when (and (eq kind :integer) bits)
          (let ((lower (string-downcase name)))
            (pr-register-op
             table (format nil "std:~AToInt" lower) 1 nil
             (let ((b bits) (s signed))
               (lambda (args params)
                 (declare (ignore params))
                 (values (conversion-op :fixed-to-int (first args) b b s) nil))))
            (pr-register-op
             table (format nil "std:intTo~A" name) 1 nil
             (let ((b bits) (s signed))
               (lambda (args params)
                 (declare (ignore params))
                 (values (conversion-op :int-to-fixed (first args) nil b s) nil))))))))
    (pr-register-op table "std:eqString" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-eq (first args) (second args)) nil)))
    (pr-register-op table "std:ltString" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-lt (first args) (second args)) nil)))
    (pr-register-op table "std:concatString" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-concat (first args) (second args)) nil)))
    (pr-register-op table "std:formatFloatFixed" 2 :float
                    (lambda (args params)
                      (values (format-fixed-float (first args) (second args) params) nil)))
    (pr-register-op table "std:eqChar" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-eq (first args) (second args)) nil)))
    (pr-register-op table "std:ltChar" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-lt (first args) (second args)) nil)))
    (pr-register-op table "std:showChar" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-show (first args)) nil)))
    (pr-register-op table "std:intParse" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (value ok) (parse-int (first args))
                        (values (if ok (list :some value) '(:none)) nil))))
    (pr-register-op table "std:floatParse" 1 :float
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (value ok) (parse-float (first args))
                        (values (if ok (list :some value) '(:none)) nil))))
    (dolist (spec '((:floor "std:floatFloor") (:ceil "std:floatCeil") (:round "std:floatRound")))
      (destructuring-bind (kind id) spec
        (pr-register-op table id 1 :float
                        (let ((k kind))
                          (lambda (args params)
                            (float-round (first args) k params))))))
    (pr-register-op table "std:floatToBits" 1 :float
                    (lambda (args params)
                      (declare (ignore params))
                      (values (float-to-bits (first args)) nil)))
    (pr-register-op table "std:bitsToFloat" 1 :float
                    (lambda (args params)
                      (declare (ignore params))
                      (bits-to-float (first args))))
    (pr-register-op table "std:seedFromInt" 1 :seed-prng
                    (lambda (args params)
                      (values (seed-from-int (first args) params) nil)))
    (pr-register-op table "std:seedNext" 1 :seed-prng
                    (lambda (args params)
                      (multiple-value-bind (next-state value) (seed-next (first args) params)
                        (values (list value next-state) nil))))
    (pr-register-op table "std:stringLength" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-length (first args)) nil)))
    (pr-register-op table "std:stringCharAt" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (char ok) (str-char-at (first args) (second args))
                        (values (if ok (list :some char) '(:none)) nil))))
    (pr-register-op table "std:stringToChars" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-to-chars (first args)) nil)))
    (pr-register-op table "std:stringFromChars" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-from-chars (first args)) nil)))
    (pr-register-op table "std:stringSubstring" 3 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-substring (first args) (second args) (third args)) nil)))
    (pr-register-op table "std:stringLines" 1 :string
                    (lambda (args params)
                      (values (str-lines (first args) params) nil)))
    (pr-register-op table "std:stringWords" 1 :string
                    (lambda (args params)
                      (values (str-words (first args) params) nil)))
    (pr-register-op table "std:stringSplit" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-split (first args) (second args)) nil)))
    (pr-register-op table "std:stringJoin" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-join (first args) (second args)) nil)))
    (pr-register-op table "std:stringTrim" 1 :string
                    (lambda (args params)
                      (values (str-trim (first args) params) nil)))
    (pr-register-op table "std:stringStartsWith" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-starts-with (first args) (second args)) nil)))
    (pr-register-op table "std:stringEndsWith" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-ends-with (first args) (second args)) nil)))
    (pr-register-op table "std:stringToUpper" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-to-upper (first args)) nil)))
    (pr-register-op table "std:stringToLower" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-to-lower (first args)) nil)))
    (pr-register-op table "std:stringContains" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (str-contains (first args) (second args)) nil)))
    (pr-register-op table "std:charIsDigit" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-is-digit (first args)) nil)))
    (pr-register-op table "std:charIsAlpha" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-is-alpha (first args)) nil)))
    (pr-register-op table "std:charIsSpace" 1 :string
                    (lambda (args params)
                      (values (chr-is-space (first args) params) nil)))
    (pr-register-op table "std:charToUpper" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-to-upper (first args)) nil)))
    (pr-register-op table "std:charToLower" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-to-lower (first args)) nil)))
    (pr-register-op table "std:charToInt" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (chr-to-int (first args)) nil)))
    (pr-register-op table "std:charFromInt" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (char ok) (chr-from-int (first args))
                        (values (if ok (list :some char) '(:none)) nil))))
    (pr-register-op table "std:arrayAt" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (element ok) (vec-at (first args) (second args))
                        (if ok
                            (values element nil)
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value (second args)))))))
    (pr-register-op table "std:arrayModify" 3 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (modified ok)
                          (vec-modify (first args) (second args) (third args))
                        (if ok
                            (values modified nil)
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value (second args)))))))
    (pr-register-op table "std:arraySlice" 4 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (slice ok)
                          (vec-slice (first args) (second args) (third args) (fourth args))
                        (values (if ok (list :some slice) '(:none)) nil))))
    (pr-register-op table "std:uint64ToFin" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((u (logand (first args) #xFFFFFFFFFFFFFFFF))
                            (bound (second args)))
                        (values (if (< u bound) (list :some u) '(:none)) nil))))
    (pr-register-op table "std:natToFin" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((idx (first args))
                            (bound (second args)))
                        (values (if (and (>= idx 0) (< idx bound))
                                    (list :some idx)
                                    '(:none))
                                nil))))
    (pr-register-op table "std:prefetchArray" 2 nil
                    (lambda (args params)
                      (declare (ignore args params))
                      (values nil nil)))
    (pr-register-op table "std:mutArrayNew" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((n (first args))
                            (init (second args)))
                        (if (and (integerp n) (>= n 0))
                            (values (make-array n :initial-element init) nil)
                            (values nil
                                    (list :code :invalid-argument
                                          :message "mutArrayNew requires a non-negative length"
                                          :value n))))))
    (pr-register-op table "std:mutArrayThaw" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (copy-seq (first args)) nil)))
    (pr-register-op table "std:mutArrayFreeze" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (copy-seq (first args)) nil)))
    (pr-register-op table "std:mutArrayDispose" 1 nil
                    (lambda (args params)
                      (declare (ignore args params))
                      (values nil nil)))
    (pr-register-op table "std:mutArrayGet" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (element ok)
                          (vec-at (first args) (second args))
                        (if ok
                            (values element nil)
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value (second args)))))))
    (pr-register-op table "std:mutArraySet" 3 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((vec (first args))
                            (idx (second args))
                            (val (third args)))
                        (if (and (>= idx 0) (< idx (length vec)))
                            (progn
                              (setf (aref vec idx) val)
                              (values vec nil))
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value idx))))))
    (pr-register-op table "std:mutArraySwap" 3 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((vec (first args))
                            (idx (second args))
                            (val (third args)))
                        (if (and (>= idx 0) (< idx (length vec)))
                            (let ((old (aref vec idx)))
                              (setf (aref vec idx) val)
                              (values (list old vec) nil))
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value idx))))))
    (flet ((copy-range-op (args params)
             (declare (ignore params))
             (let ((dst (nth 0 args))
                   (dst-off (nth 1 args))
                   (src (nth 2 args))
                   (src-off (nth 3 args))
                   (len (nth 4 args)))
               (if (and (>= dst-off 0)
                        (>= src-off 0)
                        (>= len 0)
                        (<= (+ dst-off len) (length dst))
                        (<= (+ src-off len) (length src)))
                   (progn
                     (replace dst src
                              :start1 dst-off :end1 (+ dst-off len)
                              :start2 src-off :end2 (+ src-off len))
                     (values t nil))
                   (values nil nil)))))
      (pr-register-op table "std:mutArrayCopyFromArray" 5 nil #'copy-range-op)
      (pr-register-op table "std:mutArrayCopyFromSlice" 5 nil #'copy-range-op))
    (pr-register-op table "std:readSliceAt" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (multiple-value-bind (element ok)
                          (vec-at (first args) (second args))
                        (if ok
                            (values element nil)
                            (values nil
                                    (list :code :array-index-out-of-range
                                          :message "array index is out of bounds"
                                          :value (second args)))))))
    (pr-register-op table "std:mutArrayWithReadView" 2 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (funcall (second args) (first args)) nil)))
    (pr-register-op table "std:mutArrayWithReadViewIO" 3 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (funcall (second args) (first args) (third args)) nil)))
    (pr-register-op table "std:prefetchRead" 2 nil
                    (lambda (args params)
                      (declare (ignore args params))
                      (values nil nil)))
    (pr-register-op table "std:intMeasure" 1 nil
                    (lambda (args params)
                      (declare (ignore params))
                      (values (int-to-nat-count (first args)) nil)))
    ;; 128-bit portable SIMD oracles (:simd-v1)
    (pr-register-op table "std:vec16u8Splat" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (make-array 16 :initial-element (logand (first args) #xFF)) nil)))
    (pr-register-op table "std:vec16u8FromArray" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((src (first args)))
                        (if (= (length src) 16)
                            (let ((out (make-array 16)))
                              (dotimes (i 16)
                                (setf (svref out i) (logand (aref src i) #xFF)))
                              (values out nil))
                            (values nil (list :code :invalid-argument
                                              :message "vec16u8FromArray requires length 16"))))))
    (pr-register-op table "std:vec16u8LoadRead" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((src (first args))
                            (off (second args)))
                        (if (and (integerp off) (>= off 0) (<= (+ off 16) (length src)))
                            (let ((out (make-array 16)))
                              (dotimes (i 16)
                                (setf (svref out i) (logand (aref src (+ off i)) #xFF)))
                              (values (list :some out) nil))
                            (values '(:none) nil)))))
    (pr-register-op table "std:vec16u8LaneAt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-lane-at (first args) (second args) 16)))
    (pr-register-op table "std:vec16u8WithLane" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-with-lane (first args) (second args)
                                      (logand (third args) #xFF) 16)))
    (pr-register-op table "std:vec16u8CmpEq" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 16 #'=) nil)))
    (pr-register-op table "std:vec16u8CmpLt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 16 #'<) nil)))
    (pr-register-op table "std:vec16u8BitAnd" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 16
                                         (lambda (a b) (logand a b #xFF)))
                              nil)))
    (pr-register-op table "std:vec16u8BitOr" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 16
                                         (lambda (a b) (logand (logior a b) #xFF)))
                              nil)))
    (pr-register-op table "std:vec16u8BitXor" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 16
                                         (lambda (a b) (logand (logxor a b) #xFF)))
                              nil)))
    (pr-register-op table "std:vec16u8Select" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-select (first args) (second args) (third args) 16) nil)))
    (pr-register-op table "std:mask16ToBitmask" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (logand (first args) #xFFFF) nil)))
    (pr-register-op table "std:mask16Any" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (not (zerop (logand (first args) #xFFFF))) nil)))
    (pr-register-op table "std:mask16All" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (= (logand (first args) #xFFFF) #xFFFF) nil)))
    ;; Vec4f32 + Mask4
    (pr-register-op table "std:vec4f32Splat" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (make-array 4 :initial-element (simd-coerce-float (first args) 32)) nil)))
    (pr-register-op table "std:vec4f32From4" 4 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (vector (simd-coerce-float (nth 0 args) 32)
                                      (simd-coerce-float (nth 1 args) 32)
                                      (simd-coerce-float (nth 2 args) 32)
                                      (simd-coerce-float (nth 3 args) 32))
                              nil)))
    (pr-register-op table "std:vec4f32LaneAt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-lane-at (first args) (second args) 4)))
    (pr-register-op table "std:vec4f32WithLane" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-with-lane (first args) (second args)
                                      (simd-coerce-float (third args) 32) 4)))
    (pr-register-op table "std:vec4f32Add" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (+ a b)))))
                              nil)))
    (pr-register-op table "std:vec4f32Sub" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (- a b)))))
                              nil)))
    (pr-register-op table "std:vec4f32Mul" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (* a b)))))
                              nil)))
    (pr-register-op table "std:vec4f32Div" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (/ a b)))))
                              nil)))
    (pr-register-op table "std:vec4f32Sqrt" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 4 (lambda (x) (simd-float-sqrt x 32))) nil)))
    (pr-register-op table "std:vec4f32Abs" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 4 (lambda (x) (simd-float-abs x 32))) nil)))
    (pr-register-op table "std:vec4f32Neg" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 4 (lambda (x) (simd-float-neg x 32))) nil)))
    (pr-register-op table "std:vec4f32Min" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (simd-float-min a b 32)))
                              nil)))
    (pr-register-op table "std:vec4f32Max" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (simd-float-max a b 32)))
                              nil)))
    (pr-register-op table "std:vec4f32Fma" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map3 (first args) (second args) (third args) 4
                                         (lambda (a b c) (simd-float-fma a b c 32)))
                              nil)))
    (pr-register-op table "std:vec4f32ReduceAdd" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((v (first args)))
                        (values (call-with-float-traps-masked
                                 (lambda ()
                                   (+ (+ (svref v 0) (svref v 1))
                                      (+ (svref v 2) (svref v 3)))))
                                nil))))
    (pr-register-op table "std:vec4f32CmpEq" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4
                                             (lambda (a b) (simd-float-cmp :eq a b 32)))
                              nil)))
    (pr-register-op table "std:vec4f32CmpLt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4
                                             (lambda (a b) (simd-float-cmp :lt a b 32)))
                              nil)))
    (pr-register-op table "std:vec4f32CmpLe" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4
                                             (lambda (a b) (simd-float-cmp :le a b 32)))
                              nil)))
    (pr-register-op table "std:vec4f32Select" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-select (first args) (second args) (third args) 4) nil)))
    (pr-register-op table "std:mask4ToBitmask" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (logand (first args) #xF) nil)))
    (pr-register-op table "std:mask4Any" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (not (zerop (logand (first args) #xF))) nil)))
    (pr-register-op table "std:mask4All" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (= (logand (first args) #xF) #xF) nil)))
    ;; Vec2f64 + Mask2
    (pr-register-op table "std:vec2f64Splat" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (make-array 2 :initial-element (simd-coerce-float (first args) 64)) nil)))
    (pr-register-op table "std:vec2f64From2" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (vector (simd-coerce-float (nth 0 args) 64)
                                      (simd-coerce-float (nth 1 args) 64))
                              nil)))
    (pr-register-op table "std:vec2f64LaneAt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-lane-at (first args) (second args) 2)))
    (pr-register-op table "std:vec2f64WithLane" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-with-lane (first args) (second args)
                                      (simd-coerce-float (third args) 64) 2)))
    (pr-register-op table "std:vec2f64Add" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (+ a b)))))
                              nil)))
    (pr-register-op table "std:vec2f64Sub" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (- a b)))))
                              nil)))
    (pr-register-op table "std:vec2f64Mul" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (* a b)))))
                              nil)))
    (pr-register-op table "std:vec2f64Div" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b)
                                           (call-with-float-traps-masked (lambda () (/ a b)))))
                              nil)))
    (pr-register-op table "std:vec2f64Sqrt" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 2 (lambda (x) (simd-float-sqrt x 64))) nil)))
    (pr-register-op table "std:vec2f64Abs" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 2 (lambda (x) (simd-float-abs x 64))) nil)))
    (pr-register-op table "std:vec2f64Neg" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map1 (first args) 2 (lambda (x) (simd-float-neg x 64))) nil)))
    (pr-register-op table "std:vec2f64Min" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b) (simd-float-min a b 64)))
                              nil)))
    (pr-register-op table "std:vec2f64Max" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 2
                                         (lambda (a b) (simd-float-max a b 64)))
                              nil)))
    (pr-register-op table "std:vec2f64Fma" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map3 (first args) (second args) (third args) 2
                                         (lambda (a b c) (simd-float-fma a b c 64)))
                              nil)))
    (pr-register-op table "std:vec2f64ReduceAdd" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let ((v (first args)))
                        (values (call-with-float-traps-masked
                                 (lambda () (+ (svref v 0) (svref v 1))))
                                nil))))
    (pr-register-op table "std:vec2f64CmpEq" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 2
                                             (lambda (a b) (simd-float-cmp :eq a b 64)))
                              nil)))
    (pr-register-op table "std:vec2f64CmpLt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 2
                                             (lambda (a b) (simd-float-cmp :lt a b 64)))
                              nil)))
    (pr-register-op table "std:vec2f64CmpLe" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 2
                                             (lambda (a b) (simd-float-cmp :le a b 64)))
                              nil)))
    (pr-register-op table "std:vec2f64Select" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-select (first args) (second args) (third args) 2) nil)))
    (pr-register-op table "std:mask2ToBitmask" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (logand (first args) #x3) nil)))
    (pr-register-op table "std:mask2Any" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (not (zerop (logand (first args) #x3))) nil)))
    (pr-register-op table "std:mask2All" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (= (logand (first args) #x3) #x3) nil)))
    ;; Vec4i32
    (pr-register-op table "std:vec4i32Splat" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (make-array 4 :initial-element (wrap-fixed-integer (first args) 32 t)) nil)))
    (pr-register-op table "std:vec4i32From4" 4 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (vector (wrap-fixed-integer (nth 0 args) 32 t)
                                      (wrap-fixed-integer (nth 1 args) 32 t)
                                      (wrap-fixed-integer (nth 2 args) 32 t)
                                      (wrap-fixed-integer (nth 3 args) 32 t))
                              nil)))
    (pr-register-op table "std:vec4i32LaneAt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-lane-at (first args) (second args) 4)))
    (pr-register-op table "std:vec4i32WithLane" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-with-lane (first args) (second args)
                                      (wrap-fixed-integer (third args) 32 t) 4)))
    (pr-register-op table "std:vec4i32Add" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (wrap-fixed-integer (+ a b) 32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32Sub" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (wrap-fixed-integer (- a b) 32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32Mul" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (wrap-fixed-integer (* a b) 32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32BitAnd" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (wrap-fixed-integer
                                            (logand (logand a #xFFFFFFFF) (logand b #xFFFFFFFF))
                                            32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32BitOr" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (wrap-fixed-integer
                                            (logior (logand a #xFFFFFFFF) (logand b #xFFFFFFFF))
                                            32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32BitXor" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b)
                                           (wrap-fixed-integer
                                            (logxor (logand a #xFFFFFFFF) (logand b #xFFFFFFFF))
                                            32 t)))
                              nil)))
    (pr-register-op table "std:vec4i32CmpEq" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4 #'=) nil)))
    (pr-register-op table "std:vec4i32CmpLt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4 #'<) nil)))
    (pr-register-op table "std:vec4i32Select" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-select (first args) (second args) (third args) 4) nil)))
    (pr-register-op table "std:vec4i32ReduceAdd" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let* ((v (first args))
                             (s01 (wrap-fixed-integer (+ (svref v 0) (svref v 1)) 32 t))
                             (s23 (wrap-fixed-integer (+ (svref v 2) (svref v 3)) 32 t)))
                        (values (wrap-fixed-integer (+ s01 s23) 32 t) nil))))
    ;; Vec4u32
    (pr-register-op table "std:vec4u32Splat" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (make-array 4 :initial-element (logand (first args) #xFFFFFFFF)) nil)))
    (pr-register-op table "std:vec4u32From4" 4 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (vector (logand (nth 0 args) #xFFFFFFFF)
                                      (logand (nth 1 args) #xFFFFFFFF)
                                      (logand (nth 2 args) #xFFFFFFFF)
                                      (logand (nth 3 args) #xFFFFFFFF))
                              nil)))
    (pr-register-op table "std:vec4u32LaneAt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-lane-at (first args) (second args) 4)))
    (pr-register-op table "std:vec4u32WithLane" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (simd-with-lane (first args) (second args)
                                      (logand (third args) #xFFFFFFFF) 4)))
    (pr-register-op table "std:vec4u32Add" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand (+ a b) #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32Sub" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand (- a b) #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32Mul" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand (* a b) #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32BitAnd" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand a b #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32BitOr" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand (logior a b) #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32BitXor" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-map2 (first args) (second args) 4
                                         (lambda (a b) (logand (logxor a b) #xFFFFFFFF)))
                              nil)))
    (pr-register-op table "std:vec4u32CmpEq" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4 #'=) nil)))
    (pr-register-op table "std:vec4u32CmpLt" 2 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-cmp-mask (first args) (second args) 4 #'<) nil)))
    (pr-register-op table "std:vec4u32Select" 3 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (values (simd-select (first args) (second args) (third args) 4) nil)))
    (pr-register-op table "std:vec4u32ReduceAdd" 1 :simd
                    (lambda (args params)
                      (declare (ignore params))
                      (let* ((v (first args))
                             (s01 (logand (+ (svref v 0) (svref v 1)) #xFFFFFFFF))
                             (s23 (logand (+ (svref v 2) (svref v 3)) #xFFFFFFFF)))
                        (values (logand (+ s01 s23) #xFFFFFFFF) nil))))
    table))

(defparameter *primitive-runtime-ops* (build-primitive-runtime-ops))

(defun primitive-runtime-call (id native-args &optional semantics-entries)
  (let ((entry (gethash id *primitive-runtime-ops*)))
    (cond
      ((null entry)
       (values nil (list :code :unknown-primitive
                         :message (format nil "unknown primitive ~A" id))))
      ((/= (length native-args) (primitive-op-arity entry))
       (values nil (list :code :arity-mismatch
                         :message "primitive argument count mismatch"
                         :value id)))
      (t
       (let ((params (cdr (assoc (primitive-op-semantics-domain entry)
                                 semantics-entries))))
         (funcall (primitive-op-fn entry) native-args params))))))
