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
             #:numeric-op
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
             #:vec-slice)))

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
                    :message "Float.floor, Float.ceil, and Float.round require a finite Float"))
      (values (call-with-float-traps-masked
               (lambda ()
                 (ecase round-kind
                   (:floor (floor value))
                   (:ceil (ceiling value))
                   (:round (round value)))))
              nil)))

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

(defun str-substring (start count string)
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

(defun str-join (separator parts)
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

(defun vec-slice (length-bound start count vector)
  (if (and (>= start 0)
           (>= count 0)
           (<= (+ start count) length-bound)
           (<= (+ start count) (length vector)))
      (values (subseq vector start (+ start count)) t)
      (values nil nil)))
