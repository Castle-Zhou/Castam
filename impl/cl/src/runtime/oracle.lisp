(in-package #:castam)

(defparameter *oracle-runtime-handlers* (make-hash-table :test #'equal))

(defstruct oracle-handler
  (arity nil)
  fn)

(declaim (ftype (function (t t t t) t) cl-apply-prelude-oracle-body))
(declaim (ftype (function (function) t) builtin-float-operation))

(defun cl-boolean-constructor (value)
  (make-rt-constructor
   :tag (if value
            *true-constructor-unique-id*
            *false-constructor-unique-id*)
   :name (if value
             *true-constructor-name*
             *false-constructor-name*)
   :unique-id (if value
                  *true-constructor-unique-id*
                  *false-constructor-unique-id*)
   :slots nil))

(defun cl-literal-value (literal)
  (let ((kind (erased-literal-kind literal))
        (value (erased-literal-value literal)))
    (case kind
      (:integer
       (unless (integerp value)
         (signal-runtime-error :invalid-erased-term
                               "integer literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-integer :value value))
      (:float
       (unless (floatp value)
         (signal-runtime-error :invalid-erased-term
                               "float literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-float :value value))
      (:string
       (unless (stringp value)
         (signal-runtime-error :invalid-erased-term
                               "string literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-string :value value))
      (:character
       (unless (characterp value)
         (signal-runtime-error :invalid-erased-term
                               "character literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-char :value value))
      (otherwise
       (signal-runtime-error :invalid-erased-term
                             (format nil "unknown literal kind ~S" kind)
                             :span (erased-literal-span literal)
                             :term literal)))))

(defun cl-condition-boolean (value &key span term)
  (if (rt-constructor-p value)
      (let ((unique-id (rt-constructor-unique-id value)))
        (cond
          ((equal unique-id *true-constructor-unique-id*) t)
          ((equal unique-id *false-constructor-unique-id*) nil)
          (t (signal-runtime-error
              :not-a-boolean
              "conditional expression requires a standard Boolean value"
              :span span
              :term term
              :value value))))
      (signal-runtime-error :not-a-boolean
                            "conditional expression requires a Boolean value"
                            :span span
                            :term term
                            :value value)))

(defun oracle-format-string (string)
  (with-output-to-string (stream)
    (write-char #\" stream)
    (loop for character across string
          do (case character
               (#\" (write-string "\\\"" stream))
               (#\\ (write-string "\\\\" stream))
               (#\NewLine (write-string "\\n" stream))
               (#\Tab (write-string "\\t" stream))
               (otherwise (write-char character stream))))
    (write-char #\" stream)))

(defun oracle-format-character (character)
  (format-character-literal character))

(defun rt-nat-integer (value)
  (when (rt-constructor-p value)
    (let ((unique-id (rt-constructor-unique-id value))
          (slots (rt-constructor-slots value)))
      (cond
        ((equal unique-id "std:Nat:ctor:Z") 0)
        ((and (equal unique-id "std:Nat:ctor:S")
              (= 1 (length slots)))
         (let ((inner (rt-nat-integer (first slots))))
           (and inner (1+ inner))))
        (t nil)))))

(defun rt-fin-integer (value)
  (when (rt-constructor-p value)
    (let ((name (rt-constructor-name value))
          (slots (rt-constructor-slots value)))
      (cond
        ((and (string= name "FZ") (null slots)) 0)
        ((and (string= name "FS") (= 1 (length slots)))
         (let ((inner (rt-fin-integer (first slots))))
           (and inner (1+ inner))))
        (t nil)))))

(defun rt-list-elements (value)
  (let ((current value)
        (elements nil)
        (count 0))
    (loop
      (unless (rt-constructor-p current)
        (return (values nil nil)))
      (let ((name (rt-constructor-name current))
            (slots (rt-constructor-slots current)))
        (cond
          ((and (string= name "Nil") (null slots))
           (return (values (nreverse elements) t)))
          ((and (string= name "Cons") (= 2 (length slots)))
           (when (>= count 100000)
             (return (values nil nil)))
           (incf count)
           (push (first slots) elements)
           (setf current (second slots)))
          (t (return (values nil nil))))))))

(defun oracle-format-float-value (value)
  (cond
    ((sb-ext:float-nan-p value) (oracle-semantics-option :float :display-nan))
    ((sb-ext:float-infinity-p value)
     (if (minusp value)
         (oracle-semantics-option :float :display-neg-inf)
         (oracle-semantics-option :float :display-pos-inf)))
    (t
     (let ((*read-default-float-format*
             (if (typep value 'single-float) 'single-float 'double-float)))
       (format nil (oracle-semantics-option :float :fixed-format-control)
               value)))))

(defun cl-format-value (value)
  (typecase value
    (rt-integer
     (format nil "~D" (rt-integer-value value)))
    (rt-float
     (oracle-format-float-value (rt-float-value value)))
    (rt-string
     (oracle-format-string (rt-string-value value)))
    (rt-char
     (oracle-format-character (rt-char-value value)))
    (rt-record
     (format nil "{~{~A~^, ~}}"
             (mapcar #'cl-format-value (rt-record-slots value))))
    (rt-array
     (format nil "[~{~A~^, ~}]"
             (mapcar #'cl-format-value
                     (coerce (rt-array-elements value) 'list))))
    (rt-seed
     (format nil "#<seed ~D>" (rt-seed-state value)))
    (rt-actor-handle
     (format nil "#<actor ~D>" (rt-actor-state-id (rt-actor-handle-actor value))))
    (rt-join-handle
     (format nil "#<join ~D>" (rt-actor-state-id (rt-join-handle-actor value))))
    (rt-sender
     "#<sender>")
    (rt-receiver
     "#<receiver>")
    (rt-constructor
     (let ((nat-value (rt-nat-integer value)))
       (cond
         (nat-value
          (format nil "~D" nat-value))
         (t
          (let ((fin-value (rt-fin-integer value)))
            (cond
              (fin-value
               (format nil "~D" fin-value))
              (t
               (let ((unique-id (rt-constructor-unique-id value))
                     (name (rt-constructor-name value))
                     (slots (rt-constructor-slots value)))
                 (cond
                   ((equal unique-id *true-constructor-unique-id*)
                    *true-constructor-name*)
                   ((equal unique-id *false-constructor-unique-id*)
                    *false-constructor-name*)
                   (t
                    (multiple-value-bind (elements ok)
                        (rt-list-elements value)
                      (cond
                        (ok
                         (format nil "[~{~A~^, ~}]"
                                 (mapcar #'cl-format-value elements)))
                        ((null slots) name)
                        (t (format nil "~A(~{~A~^, ~})"
                                   name
                                   (mapcar #'cl-format-value
                                           slots)))))))))))))))
    (rt-closure
     "#<function>")
    (rt-wf-rec
     "#<function>")
    (rt-primitive
     "#<primitive>")
    (rt-foreign
     (format nil "#<foreign ~A>" (rt-foreign-id value)))
    (rt-io-witness
     "#<io>")
    (rt-handle
     (format nil "#<handle ~A>" (or (rt-handle-token value) "?")))
    (rt-reader
     "#<reader>")
    (rt-writer
     "#<writer>")
    (t
     (signal-runtime-error :invalid-runtime-value
                           "cannot format unknown runtime value"
                           :value value))))

(defun core-signature-runtime-binder-count (term)
  (if (core-pi-group-p term)
      (+ (count :runtime (core-pi-group-binders term)
                :key #'core-binder-relevance)
         (core-signature-runtime-binder-count
          (core-pi-group-result term)))
      0))

(defun prelude-oracle-environment ()
  (elaboration-state-snapshot-global-env
   (prelude-snapshot-state
    (prelude-snapshot-for-source *prelude-source*))))

(defun ensure-oracle-handler-arity (id entry)
  (or (oracle-handler-arity entry)
      (let* ((definition (lookup-core-definition (prelude-oracle-environment) id))
             (arity (and definition
                         (core-signature-runtime-binder-count
                          (core-definition-signature definition)))))
        (unless arity
          (error "oracle handler ~S has no signature in prelude environment" id))
        (setf (oracle-handler-arity entry) arity)
        arity)))

(defun cl-resolve-primitive (id)
  (let ((entry (gethash id *oracle-runtime-handlers*)))
    (when entry
      (make-rt-primitive
       :name id
       :arity (ensure-oracle-handler-arity id entry)))))

(defun validate-oracle-inventory ()
  (let* ((env (prelude-oracle-environment))
         (base-ids (mapcar #'car (standard-core-environment)))
         (prelude-oracle-ids
           (sort
            (loop for (id . definition) in env
                  when (and (eq (core-definition-kind definition) :oracle)
                            (not (member id base-ids :test #'string=)))
                    collect id)
            #'string<))
         (prelude-specs
           (remove-if (lambda (spec)
                        (eq (oracle-spec-kind spec) :numeric-operator))
                      *builtin-oracle-specs*))
         (expected-spec-ids
           (sort (mapcar #'oracle-spec-id prelude-specs) #'string<))
         (errors nil))
    (unless (equal prelude-oracle-ids expected-spec-ids)
      (push (list :prelude-oracle-set-mismatch prelude-oracle-ids expected-spec-ids)
            errors))
    (dolist (spec prelude-specs)
      (let* ((id (oracle-spec-id spec))
             (definition (lookup-core-definition env id)))
        (when definition
          (unless (eq (not (null (core-definition-pure-p definition)))
                      (eq (oracle-spec-purity spec) :pure))
            (push (list :purity-mismatch id) errors))
          (unless (eq (not (null (core-definition-total-p definition)))
                      (not (null (oracle-spec-total-p spec))))
            (push (list :total-mismatch id) errors))
          (unless (eq (not (null (core-definition-unrestricted-p definition)))
                      (not (null (oracle-spec-unrestricted-p spec))))
            (push (list :unrestricted-mismatch id) errors))
          (when (eq (oracle-spec-kind spec) :prelude-function)
            (let* ((signature (core-definition-signature definition))
                   (effect-signature-p
                     (or (core-term-contains-global-p signature "std:IO")
                         (core-term-contains-global-p signature "std:World")
                         (core-term-contains-global-p signature "std:OSWorld"))))
              (unless (eq (not (null effect-signature-p))
                          (eq (oracle-spec-purity spec) :effect))
                (push (list :effect-signature-mismatch id) errors)))))))
    (let* ((expected-handler-ids
             (sort (mapcar #'oracle-spec-id
                           (remove-if-not #'oracle-spec-runtime-handler-p
                                          *builtin-oracle-specs*))
                   #'string<))
           (actual-handler-ids
             (let (keys)
               (maphash (lambda (k v) (declare (ignore v)) (push k keys))
                        *oracle-runtime-handlers*)
               (sort keys #'string<))))
      (unless (equal expected-handler-ids actual-handler-ids)
        (push (list :handler-table-keys-mismatch actual-handler-ids expected-handler-ids)
              errors))
      (dolist (id actual-handler-ids)
        (let ((entry (gethash id *oracle-runtime-handlers*)))
          (handler-case
              (let ((arity (ensure-oracle-handler-arity id entry)))
                (unless (and (integerp arity) (>= arity 0))
                  (push (list :invalid-handler-arity id arity) errors)))
            (error (condition)
              (push (list :arity-resolution-error id (princ-to-string condition))
                    errors))))))
    (nreverse errors)))

(defun oracle-require-kind (value predicate code term)
  (unless (funcall predicate value)
    (signal-runtime-error code
                          "oracle primitive received an argument of the wrong type"
                          :term term
                          :value value))
  value)

(defun oracle-int-argument (arguments index term)
  (rt-integer-value
   (oracle-require-kind (nth index arguments) #'rt-integer-p
                        :invalid-argument term)))

(defun oracle-float-argument (arguments index term)
  (rt-float-value
   (oracle-require-kind (nth index arguments) #'rt-float-p
                        :invalid-argument term)))

(defun oracle-string-argument (arguments index term)
  (rt-string-value
   (oracle-require-kind (nth index arguments) #'rt-string-p
                        :invalid-argument term)))

(defun oracle-bool-argument (arguments index term)
  (let ((value (nth index arguments)))
    (cond
      ((rt-constructor-p value)
       (cond
         ((equal (rt-constructor-unique-id value)
                 *true-constructor-unique-id*)
          t)
         ((equal (rt-constructor-unique-id value)
                 *false-constructor-unique-id*)
          nil)
         (t
          (signal-runtime-error
           :invalid-argument
           "oracle primitive received a non-Boolean constructor"
           :term term
           :value value))))
      (t
       (signal-runtime-error
        :invalid-argument
        "oracle primitive received an argument of the wrong type"
        :term term
        :value value)))))

(defun oracle-rt-boolean (value)
  (oracle-boolean-constructor value))

(defun oracle-require-handle (value state term)
  (unless (and (rt-handle-p value)
               (eq (rt-handle-representation value) :os-world)
               (eq (rt-handle-state value) state))
    (signal-runtime-error
     :invalid-osworld-token
     (format nil "expected OSWorld token in state ~S" state)
     :term term
     :value value))
  value)

(defun oracle-require-io (value term)
  (unless (rt-io-witness-p value)
    (signal-runtime-error
     :invalid-io-token
     "expected affine IO witness"
     :term term
     :value value))
  value)

(defun oracle-require-arguments-count (arguments count term)
  (unless (= (length arguments) count)
    (signal-runtime-error
     :arity-mismatch
     (format nil "expected ~D argument~:P, got ~D"
             count (length arguments))
     :term term))
  arguments)

(defun oracle-nat-value (value term)
  (unless (rt-constructor-p value)
    (signal-runtime-error :invalid-argument
                          "expected a Nat value"
                          :term term :value value))
  (cond
    ((string= (rt-constructor-name value) "Z") 0)
    ((string= (rt-constructor-name value) "S")
     (let ((slots (rt-constructor-slots value)))
       (unless (= 1 (length slots))
         (signal-runtime-error :invalid-argument
                               "Nat successor payload is malformed"
                               :term term :value value))
       (1+ (oracle-nat-value (first slots) term))))
    (t
     (signal-runtime-error :invalid-argument
                           "expected a Nat value"
                           :term term :value value))))

(defun oracle-rt-nat (value)
  (if (zerop value)
      (make-rt-constructor
       :tag "std:Nat:ctor:Z"
       :name "Z"
       :unique-id "std:Nat:ctor:Z"
       :slots nil)
      (make-rt-constructor
       :tag "std:Nat:ctor:S"
       :name "S"
       :unique-id "std:Nat:ctor:S"
       :slots (list (oracle-rt-nat (1- value))))))

(defun oracle-fin-index (value term)
  (unless (rt-constructor-p value)
    (signal-runtime-error :invalid-argument
                          "expected a Fin value"
                          :term term :value value))
  (cond
    ((string= (rt-constructor-name value) "FZ") 0)
    ((string= (rt-constructor-name value) "FS")
     (let ((slots (rt-constructor-slots value)))
       (unless (= 1 (length slots))
         (signal-runtime-error :invalid-argument
                               "Fin successor payload is malformed"
                               :term term :value value))
       (1+ (oracle-fin-index (first slots) term))))
    (t
     (signal-runtime-error :invalid-argument
                           "expected a Fin value"
                           :term term :value value))))

(defun oracle-parse-integer-string (string)
  (let ((length (length string)))
    (when (zerop length)
      (return-from oracle-parse-integer-string (values nil nil)))
    (let ((start 0)
          (sign 1))
      (cond
        ((char= (char string 0) #\-)
         (setf sign -1 start 1))
        ((char= (char string 0) #\+)
         (setf start 1)))
      (when (>= start length)
        (return-from oracle-parse-integer-string (values nil nil)))
      (let ((value 0))
        (loop for index from start below length
              do (let ((digit (digit-char-p (char string index) 10)))
                   (unless digit
                     (return-from oracle-parse-integer-string
                       (values nil nil)))
                   (setf value (+ (* value 10) digit))))
        (values t (* sign value))))))

(defun oracle-parse-float-string (string)
  (let ((length (length string))
        (index 0)
        (negative nil)
        (mantissa 0)
        (digit-count 0)
        (fraction-digits 0)
        (exponent 0)
        (exponent-sign 1))
    (when (zerop length)
      (return-from oracle-parse-float-string (values nil nil)))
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
      (return-from oracle-parse-float-string (values nil nil)))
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
          (return-from oracle-parse-float-string (values nil nil)))))
    (unless (= index length)
      (return-from oracle-parse-float-string (values nil nil)))
    (let* ((signed-exp (* exponent-sign exponent))
           (magnitude-order (+ signed-exp (- fraction-digits) digit-count))
           (signed-zero (if negative -0.0d0 0.0d0)))
      (cond
        ((zerop mantissa) (values t signed-zero))
        ((> magnitude-order 310) (values nil nil))
        ((< magnitude-order -340) (values t signed-zero))
        (t
         (let* ((scale (+ signed-exp (- fraction-digits)))
                (rational-value
                  (if (minusp scale)
                      (/ mantissa (expt 10 (- scale)))
                      (* mantissa (expt 10 scale))))
                (signed-rational (if negative (- rational-value) rational-value)))
           (handler-case
               (let ((result
                       (builtin-float-operation
                        (lambda ()
                          (coerce signed-rational 'double-float)))))
                 (if (or (sb-ext:float-infinity-p result)
                         (sb-ext:float-nan-p result))
                     (values nil nil)
                     (values t result)))
             (arithmetic-error () (values nil nil)))))))))

(defun oracle-rt-maybe-none ()
  (make-rt-constructor
   :tag 0 :name "None" :unique-id nil :slots nil))

(defun oracle-rt-maybe-some (value)
  (make-rt-constructor
   :tag 1 :name "Some" :unique-id nil :slots (list value)))

(defun oracle-rt-io-error (name message)
  (let ((tag (position name
                       '("InvalidPath" "IoFailure" "NotFound" "PermissionDenied")
                       :test #'string=)))
    (unless tag
      (error "unknown IOError constructor ~S" name))
    (make-rt-constructor
     :tag tag :name name :unique-id nil
     :slots (list (make-rt-string :value message)))))

(defun oracle-rt-readline-eof ()
  (make-rt-constructor
   :tag 0 :name "Eof" :unique-id nil :slots nil))

(defun oracle-rt-readline-failed (io-error)
  (make-rt-constructor
   :tag 1 :name "Failed" :unique-id nil :slots (list io-error)))

(defun oracle-rt-readline-line (line)
  (make-rt-constructor
   :tag 2 :name "Line" :unique-id nil
   :slots (list (make-rt-string :value line))))

(defparameter *oracle-seed-mask*
  (oracle-semantics-option :seed-prng :mask))

(defun oracle-seed-next-state (state)
  (let* ((mask (oracle-semantics-option :seed-prng :mask))
         (s1 (oracle-semantics-option :seed-prng :shift1))
         (s2 (oracle-semantics-option :seed-prng :shift2))
         (s3 (oracle-semantics-option :seed-prng :shift3))
         (state (logand (+ state (oracle-semantics-option :seed-prng :gamma))
                        mask))
         (z (logand (* (logxor state (ash state (- s1)))
                       (oracle-semantics-option :seed-prng :mult1))
                    mask))
         (z (logand (* (logxor z (ash z (- s2)))
                       (oracle-semantics-option :seed-prng :mult2))
                    mask))
         (value (logand (logxor z (ash z (- s3))) mask)))
    (values state value)))

(defun oracle-finite-float-round (value operation term)
  (when (or (sb-ext:float-nan-p value) (sb-ext:float-infinity-p value))
    (signal-runtime-error
     (oracle-semantics-option :float :non-finite-round-error)
     "Float.floor, Float.ceil, and Float.round require a finite Float"
     :term term))
  (builtin-float-operation (lambda () (funcall operation value))))

(defun oracle-invoke-runtime-function (function arguments term &optional exec)
  (unless (runtime-exec-context exec)
    (signal-runtime-error :internal-invariant
                          "runtime function invocation requires an active runtime context"
                          :term term))
  (eval-erased-term
   (make-erased-app
    :function (make-erased-runtime-value :value function)
    :arguments (mapcar (lambda (argument)
                         (make-erased-runtime-value :value argument))
                       arguments)
    :span term)
   (runtime-context-program (runtime-exec-context exec))
   nil exec))

(defun oracle-unpack-handler-result (value term)
  (unless (and (rt-record-p value)
               (= 2 (length (rt-record-slots value))))
    (signal-runtime-error :invalid-argument
                          "actor handler must return a state/io record"
                          :term term :value value))
  (let ((slots (rt-record-slots value)))
    (values (first slots) (second slots))))

(defun oracle-require-actor-handle (value term)
  (unless (and (rt-actor-handle-p value)
               (rt-actor-state-p (rt-actor-handle-actor value)))
    (signal-runtime-error :invalid-argument
                          "expected an Actor handle"
                          :term term :value value))
  value)

(defun oracle-require-join-handle (value term)
  (unless (rt-join-handle-p value)
    (signal-runtime-error :invalid-argument
                          "expected a Join handle"
                          :term term :value value))
  value)

(defun oracle-require-sender (value term)
  (unless (and (rt-sender-p value)
               (rt-channel-p (rt-sender-channel value)))
    (signal-runtime-error :invalid-argument
                          "expected a Sender endpoint"
                          :term term :value value))
  value)

(defun oracle-require-receiver (value term)
  (unless (and (rt-receiver-p value)
               (rt-channel-p (rt-receiver-channel value)))
    (signal-runtime-error :invalid-argument
                          "expected a Receiver endpoint"
                          :term term :value value))
  value)

(defun oracle-rt-choice-result (name tag &optional slots)
  (make-rt-constructor
   :tag tag :name name :unique-id nil :slots slots))

(defun oracle-require-seed (value term)
  (unless (rt-seed-p value)
    (signal-runtime-error :invalid-argument
                          "expected a Seed value"
                          :term term :value value))
  value)

(defun oracle-require-array (value term)
  (unless (rt-array-p value)
    (signal-runtime-error :invalid-argument
                          "expected an Array value"
                          :term term :value value))
  value)

(defun oracle-vect-elements (value term)
  (labels ((walk (current collected)
             (unless (rt-constructor-p current)
               (signal-runtime-error :invalid-argument
                                     "expected a Vect value"
                                     :term term :value value))
             (cond
               ((string= (rt-constructor-name current) "Nil")
                (coerce (nreverse collected) 'simple-vector))
               ((string= (rt-constructor-name current) "Cons")
                (let ((slots (rt-constructor-slots current)))
                  (unless (= 2 (length slots))
                    (signal-runtime-error :invalid-argument
                                          "Vect constructor payload is malformed"
                                          :term term :value current))
                  (walk (second slots) (cons (first slots) collected))))
               (t
                (signal-runtime-error :invalid-argument
                                      "expected a Vect value"
                                      :term term :value current)))))
    (walk value nil)))

(defun oracle-rt-vect (elements)
  (let ((tail (make-rt-constructor
               :tag nil :name "Nil" :unique-id nil :slots nil)))
    (loop for index from (1- (length elements)) downto 0
          do (setf tail
                   (make-rt-constructor
                    :tag nil :name "Cons" :unique-id nil
                    :slots (list (aref elements index) tail))))
    tail))

(defun oracle-string-list-values (value term)
  (labels ((walk (current collected)
             (unless (rt-constructor-p current)
               (signal-runtime-error :invalid-argument
                                     "expected a List of strings"
                                     :term term :value value))
             (cond
               ((string= (rt-constructor-name current) "Nil")
                (nreverse collected))
               ((string= (rt-constructor-name current) "Cons")
                (let ((slots (rt-constructor-slots current)))
                  (unless (and (= 2 (length slots))
                               (rt-string-p (first slots)))
                    (signal-runtime-error
                     :invalid-argument
                     "expected a List of strings"
                     :term term :value current))
                  (walk (second slots)
                        (cons (rt-string-value (first slots)) collected))))
               (t
                (signal-runtime-error :invalid-argument
                                      "expected a List of strings"
                                      :term term :value current)))))
    (walk value nil)))

(defun oracle-split-lines (string)
  (let ((parts nil)
        (start 0)
        (separator (code-char (oracle-semantics-option :string :line-separator-code)))
        (length (length string)))
    (loop for index from 0 below length
          when (char= (char string index) separator)
            do (push (subseq string start index) parts)
               (setf start (1+ index)))
    (push (subseq string start length) parts)
    (nreverse parts)))

(defun oracle-split-words (string)
  (let ((parts nil)
        (start nil)
        (length (length string)))
    (loop for index from 0 below length
          do (let ((character (char string index)))
               (if (oracle-whitespace-character-p character)
                   (when start
                     (push (subseq string start index) parts)
                     (setf start nil))
                   (unless start
                     (setf start index)))))
    (when start
      (push (subseq string start length) parts))
    (nreverse parts)))

(defun oracle-whitespace-character-p (character)
  (member (char-code character)
          (oracle-semantics-option :string :whitespace-char-codes)))

(defun oracle-split-string (string separator)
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

(defun oracle-trim-string (string)
  (let ((start 0)
        (end (length string)))
    (loop while (and (< start end)
                     (oracle-whitespace-character-p (char string start)))
          do (incf start))
    (loop while (and (> end start)
                     (oracle-whitespace-character-p (char string (1- end))))
          do (decf end))
    (subseq string start end)))

(defun oracle-string-ends-with-p (string suffix)
  (let ((suffix-length (length suffix)))
    (and (<= suffix-length (length string))
         (string= suffix string
                  :start2 (- (length string) suffix-length)))))

(defun oracle-char-argument (arguments index term)
  (rt-char-value
   (oracle-require-kind (nth index arguments) #'rt-char-p
                        :invalid-argument term)))

(defun oracle-list-from-chars (characters)
  (let ((result
          (make-rt-constructor
           :tag 1
           :name "Nil"
           :unique-id nil
           :slots nil)))
    (dolist (character (reverse characters) result)
      (setf result
            (make-rt-constructor
             :tag 0
             :name "Cons"
             :unique-id nil
             :slots (list (make-rt-char :value character) result))))))

(defun oracle-char-list-values (value term)
  (labels ((walk (current collected)
             (unless (rt-constructor-p current)
               (signal-runtime-error :invalid-argument
                                     "expected a List of characters"
                                     :term term :value value))
             (cond
               ((string= (rt-constructor-name current) "Nil")
                (nreverse collected))
               ((string= (rt-constructor-name current) "Cons")
                (let ((slots (rt-constructor-slots current)))
                  (unless (and (= 2 (length slots))
                               (rt-char-p (first slots)))
                    (signal-runtime-error
                     :invalid-argument
                     "expected a List of characters"
                     :term term :value current))
                  (walk (second slots)
                        (cons (rt-char-value (first slots)) collected))))
               (t
                (signal-runtime-error :invalid-argument
                                      "expected a List of characters"
                                      :term term :value current)))))
    (walk value nil)))

(defun oracle-rt-fin (index depth term)
  (cond
    ((<= depth 0)
     (signal-runtime-error :invalid-argument
                           "Fin index is out of bounds"
                           :term term :value index))
    ((zerop index)
     (make-rt-constructor
      :tag 1 :name "FZ" :unique-id nil :slots nil))
    (t
     (make-rt-constructor
      :tag 0 :name "FS" :unique-id nil
      :slots (list (oracle-rt-fin (1- index) (1- depth) term))))))

(defun oracle-list-from-values (values)
  (let ((result
          (make-rt-constructor
           :tag 1
           :name "Nil"
           :unique-id nil
           :slots nil)))
    (loop for index from (1- (length values)) downto 0
          do (setf result
                   (make-rt-constructor
                    :tag 0
                    :name "Cons"
                    :unique-id nil
                    :slots (list (aref values index) result))))
    result))

(defun oracle-list-from-strings (strings)
  (let ((result
          (make-rt-constructor
           :tag 1
           :name "Nil"
           :unique-id nil
           :slots nil)))
    (dolist (string (reverse strings) result)
      (setf result
            (make-rt-constructor
             :tag 0
             :name "Cons"
             :unique-id nil
             :slots (list (make-rt-string :value string) result))))))

(defun cl-make-io-witness ()
  (make-rt-io-witness))

(defun cl-make-osworld-handle (state &key exit-code token exec)
  (let ((session (runtime-exec-session exec)))
    (make-rt-handle
     :token (or token
                (format nil "os-world-~D"
                        (if session
                            (incf (runtime-session-os-world-counter session))
                            0)))
     :representation :os-world
     :state state
     :exit-code exit-code)))

(defun oracle-next-osworld-handle (state &optional exit-code exec)
  (runtime-make-osworld-handle state :exit-code exit-code :exec exec))

(defun oracle-os-argument (arguments index term)
  (let ((value (nth index arguments)))
    (cond
      ((rt-io-witness-p value) value)
      ((rt-integer-p value) (rt-integer-value value))
      ((rt-string-p value) (rt-string-value value))
      (t value))))

(defun builtin-float-operation (operation)
  (sb-int:with-float-traps-masked
      (:divide-by-zero :invalid :overflow :underflow)
    (funcall operation)))

(defun builtin-numeric-operation (kind operation)
  (if (eq kind :float)
      (builtin-float-operation operation)
      (funcall operation)))

(defun builtin-numeric-argument (arguments index descriptor term)
  (ecase (getf descriptor :kind)
    (:integer (oracle-int-argument arguments index term))
    (:float
     (let ((value (oracle-float-argument arguments index term)))
       (if (eql (getf descriptor :bits) 32)
           (coerce value 'single-float)
           (coerce value 'double-float))))))

(defun builtin-numeric-result (value descriptor)
  (ecase (getf descriptor :kind)
    (:integer
     (let ((bits (getf descriptor :bits)))
       (make-rt-integer
        :value (if bits
                   (builtin-fixed-integer-wrap
                    value bits (getf descriptor :signed))
                   value))))
    (:float
     (make-rt-float
      :value (if (eql (getf descriptor :bits) 32)
                 (coerce value 'single-float)
                 (coerce value 'double-float))))))

(defun builtin-numeric-operator-handler (type-descriptor op)
  (let ((kind (getf type-descriptor :kind)))
    (ecase op
      (:eq
       (lambda (arguments term)
         (oracle-rt-boolean
          (builtin-numeric-operation
           kind
           (lambda ()
             (= (builtin-numeric-argument arguments 0 type-descriptor term)
                (builtin-numeric-argument arguments 1 type-descriptor term)))))))
      (:lt
       (lambda (arguments term)
         (oracle-rt-boolean
          (builtin-numeric-operation
           kind
           (lambda ()
             (< (builtin-numeric-argument arguments 0 type-descriptor term)
                (builtin-numeric-argument arguments 1 type-descriptor term)))))))
      (:add
       (lambda (arguments term)
         (builtin-numeric-result
          (builtin-numeric-operation
           kind
           (lambda ()
             (+ (builtin-numeric-argument arguments 0 type-descriptor term)
                (builtin-numeric-argument arguments 1 type-descriptor term))))
          type-descriptor)))
      (:mul
       (lambda (arguments term)
         (builtin-numeric-result
          (builtin-numeric-operation
           kind
           (lambda ()
             (* (builtin-numeric-argument arguments 0 type-descriptor term)
                (builtin-numeric-argument arguments 1 type-descriptor term))))
          type-descriptor)))
      (:neg
       (lambda (arguments term)
         (builtin-numeric-result
          (builtin-numeric-operation
           kind
           (lambda ()
             (- (builtin-numeric-argument arguments 0 type-descriptor term))))
          type-descriptor)))
      (:div
       (lambda (arguments term)
         (let ((left (builtin-numeric-argument arguments 0 type-descriptor term))
               (right (builtin-numeric-argument arguments 1 type-descriptor term)))
           (if (eq kind :integer)
               (progn
                 (when (zerop right)
                   (signal-runtime-error
                    :division-by-zero
                    "integer division by zero"
                    :term term))
                 (builtin-numeric-result
                  (truncate left right)
                  type-descriptor))
               (builtin-numeric-result
                (builtin-float-operation (lambda () (/ left right)))
                type-descriptor)))))
      (:mod
       (lambda (arguments term)
         (let ((left (builtin-numeric-argument arguments 0 type-descriptor term))
               (right (builtin-numeric-argument arguments 1 type-descriptor term)))
           (when (zerop right)
             (signal-runtime-error
              :division-by-zero
              "integer modulo by zero"
              :term term))
           (builtin-numeric-result (rem left right) type-descriptor))))
      (:show
       (lambda (arguments term)
         (let ((value (builtin-numeric-argument arguments 0 type-descriptor term)))
           (make-rt-string
            :value (if (eq kind :integer)
                       (format nil "~D" value)
                       (oracle-format-float-value value)))))))))

(defun builtin-conversion-handler (descriptor)
  (let ((op (getf descriptor :op))
        (target
          (builtin-numeric-type-descriptor-by-id (getf descriptor :type-id)))
        (source
          (let ((arg-types (getf descriptor :arg-types)))
            (and arg-types
                 (builtin-numeric-type-descriptor-by-id
                  (first arg-types))))))
    (ecase op
      (:int-to-float
       (lambda (arguments term)
         (builtin-numeric-result
          (oracle-int-argument arguments 0 term)
          target)))
      (:float-to-float
       (lambda (arguments term)
         (let ((raw (oracle-float-argument arguments 0 term)))
           (builtin-numeric-result
            (if (eql (getf source :bits) 32)
                (coerce raw 'single-float)
                (coerce raw 'double-float))
            target))))
      (:fixed-to-int
       (lambda (arguments term)
         (let* ((raw (oracle-int-argument arguments 0 term))
                (value
                  (builtin-fixed-integer-wrap
                   raw (getf target :bits) (getf target :signed))))
           (make-rt-integer :value value))))
      (:int-to-fixed
       (lambda (arguments term)
         (builtin-numeric-result
          (oracle-int-argument arguments 0 term)
          target))))))

(defun oracle-format-fixed-float (value digits term)
  (let ((value (coerce value 'double-float)))
    (cond
      ((sb-ext:float-nan-p value) (oracle-semantics-option :float :display-nan))
      ((sb-ext:float-infinity-p value)
       (if (minusp value)
           (oracle-semantics-option :float :display-neg-inf)
           (oracle-semantics-option :float :display-pos-inf)))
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

(defun builtin-extra-operator-handler (descriptor)
  (case (getf descriptor :op)
    (:eq-string
     (lambda (arguments term)
       (oracle-rt-boolean
        (string= (oracle-string-argument arguments 0 term)
                 (oracle-string-argument arguments 1 term)))))
    (:lt-string
     (lambda (arguments term)
       (oracle-rt-boolean
        (string< (oracle-string-argument arguments 0 term)
                 (oracle-string-argument arguments 1 term)))))
    (:concat-string
     (lambda (arguments term)
       (make-rt-string
        :value (concatenate
                'string
                (oracle-string-argument arguments 0 term)
                (oracle-string-argument arguments 1 term)))))
    (:format-float-fixed
     (lambda (arguments term)
       (let ((value (oracle-float-argument arguments 0 term))
             (digits (oracle-nat-value (nth 1 arguments) term)))
         (make-rt-string
          :value (oracle-format-fixed-float value digits term)))))
    (:eq-char
     (lambda (arguments term)
       (oracle-rt-boolean
        (char= (oracle-char-argument arguments 0 term)
               (oracle-char-argument arguments 1 term)))))
    (:lt-char
     (lambda (arguments term)
       (oracle-rt-boolean
        (char< (oracle-char-argument arguments 0 term)
               (oracle-char-argument arguments 1 term)))))
    (:show-char
     (lambda (arguments term)
       (make-rt-string
        :value (string (oracle-char-argument arguments 0 term)))))
    (otherwise
     (error "unknown builtin operator handler ~S" (getf descriptor :op)))))

(defun wrap-runtime-handler-fn (inner)
  (lambda (arguments term exec)
    (declare (ignore exec))
    (funcall inner arguments term)))

(defun initialize-oracle-runtime-handlers ()
  (clrhash *oracle-runtime-handlers*)
  (dolist (descriptor (builtin-core-operator-descriptors))
    (let* ((op (getf descriptor :op))
           (type-descriptor
             (and (getf descriptor :type-id)
                  (builtin-numeric-type-descriptor-by-id
                   (getf descriptor :type-id))))
           (handler
             (if (member op '(:eq :lt :add :mul :neg :div :mod :show) :test #'eq)
                 (builtin-numeric-operator-handler type-descriptor op)
                 (builtin-conversion-handler descriptor))))
      (setf (gethash (getf descriptor :id) *oracle-runtime-handlers*)
            (make-oracle-handler
             :arity nil
             :fn (wrap-runtime-handler-fn handler)))))
  (dolist (descriptor *builtin-extra-operator-descriptors*)
    (setf (gethash (getf descriptor :id) *oracle-runtime-handlers*)
          (make-oracle-handler
           :arity nil
           :fn (wrap-runtime-handler-fn
                (builtin-extra-operator-handler descriptor)))))
  (let ((extra-ids
          (mapcar (lambda (d) (getf d :id)) *builtin-extra-operator-descriptors*)))
    (dolist (spec *builtin-oracle-specs*)
      (when (and (eq (oracle-spec-kind spec) :prelude-function)
                 (not (member (oracle-spec-id spec) extra-ids :test #'string=)))
        (let ((id (oracle-spec-id spec)))
          (setf (gethash id *oracle-runtime-handlers*)
                (make-oracle-handler
                 :arity nil
                 :fn (lambda (arguments term exec)
                       (cl-apply-prelude-oracle-body id arguments term exec)))))))))

(initialize-oracle-runtime-handlers)

(defun oracle-require-reader (value term)
  (unless (and (rt-reader-p value)
               (not (rt-reader-closed value)))
    (signal-runtime-error
     :invalid-argument
     "expected an open Reader"
     :term term :value value))
  value)

(defun oracle-require-writer (value term)
  (unless (and (rt-writer-p value)
               (not (rt-writer-closed value)))
    (signal-runtime-error
     :invalid-argument
     "expected an open Writer"
     :term term :value value))
  value)

(defun oracle-rt-result-ok (value)
  (oracle-rt-choice-result "Ok" 1 (list value)))

(defun oracle-rt-result-err (io-error)
  (oracle-rt-choice-result "Err" 0 (list io-error)))

(defun oracle-rt-unit-value ()
  (make-rt-record :slots nil))

(defun oracle-io-error-from-condition (condition)
  (let ((message (princ-to-string condition)))
    (cond
      ((typep condition 'sb-ext:file-does-not-exist)
       (oracle-rt-io-error "NotFound" message))
      ((search "permission denied" message :test #'char-equal)
       (oracle-rt-io-error "PermissionDenied" message))
      (t
       (oracle-rt-io-error "IoFailure" message)))))

(defun oracle-parse-pathname (path)
  (cond
    ((zerop (length path))
     (values nil (oracle-rt-io-error "InvalidPath" "empty path")))
    ((find (code-char 0) path)
     (values nil (oracle-rt-io-error "InvalidPath" "path contains NUL")))
    (t
     (handler-case
         (values (parse-namestring path) nil)
       (error (condition)
         (values nil
                 (oracle-rt-io-error
                  "InvalidPath" (princ-to-string condition))))))))

(defun oracle-strip-line-cr (line)
  (if (and (plusp (length line))
           (char= (char line (1- (length line))) #\Return))
      (subseq line 0 (1- (length line)))
      line))

(defun oracle-read-line-result (stream)
  (handler-case
      (let ((line (read-line stream nil nil)))
        (if (null line)
            (oracle-rt-readline-eof)
            (oracle-rt-readline-line (oracle-strip-line-cr line))))
    (error (condition)
      (oracle-rt-readline-failed
       (oracle-io-error-from-condition condition)))))

(defun oracle-read-all-string (stream)
  (let ((eof (make-symbol "EOF")))
    (with-output-to-string (out)
      (loop for character = (read-char stream nil eof)
            until (eq character eof)
            do (write-char character out)))))

(defun oracle-open-reader-stream (pathname)
  (make-rt-reader
   :stream (open pathname
                 :direction :input
                 :external-format :utf-8)))

(defun oracle-open-writer-stream (pathname append-p)
  (make-rt-writer
   :stream (open pathname
                 :direction :output
                 :if-exists (if append-p :append :supersede)
                 :if-does-not-exist :create
                 :external-format :utf-8)))

(defun oracle-rt-open-reader-opened (reader)
  (oracle-rt-choice-result "OpenedReader" 1 (list reader)))

(defun oracle-rt-open-reader-failed (io-error)
  (oracle-rt-choice-result "OpenReaderFailed" 0 (list io-error)))

(defun oracle-rt-open-writer-opened (writer)
  (oracle-rt-choice-result "OpenedWriter" 1 (list writer)))

(defun oracle-rt-open-writer-failed (io-error)
  (oracle-rt-choice-result "OpenWriterFailed" 0 (list io-error)))

(defun oracle-open-reader-result (path)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-open-reader-failed error)
        (handler-case
            (oracle-rt-open-reader-opened
             (oracle-open-reader-stream pathname))
          (error (condition)
            (oracle-rt-open-reader-failed
             (oracle-io-error-from-condition condition)))))))

(defun oracle-open-writer-result (path append-p)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-open-writer-failed error)
        (handler-case
            (oracle-rt-open-writer-opened
             (oracle-open-writer-stream pathname append-p))
          (error (condition)
            (oracle-rt-open-writer-failed
             (oracle-io-error-from-condition condition)))))))

(defun oracle-close-reader-result (reader)
  (if (rt-reader-standard-p reader)
      (progn
        (setf (rt-reader-closed reader) t)
        (oracle-rt-result-ok (oracle-rt-unit-value)))
      (handler-case
          (progn
            (unless (rt-reader-closed reader)
              (close (rt-reader-stream reader))
              (setf (rt-reader-closed reader) t))
            (oracle-rt-result-ok (oracle-rt-unit-value)))
        (error (condition)
          (setf (rt-reader-closed reader) t)
          (oracle-rt-result-err
           (oracle-io-error-from-condition condition))))))

(defun oracle-close-writer-result (writer)
  (if (rt-writer-standard-p writer)
      (progn
        (setf (rt-writer-closed writer) t)
        (oracle-rt-result-ok (oracle-rt-unit-value)))
      (handler-case
          (progn
            (unless (rt-writer-closed writer)
              (finish-output (rt-writer-stream writer))
              (close (rt-writer-stream writer))
              (setf (rt-writer-closed writer) t))
            (oracle-rt-result-ok (oracle-rt-unit-value)))
        (error (condition)
          (ignore-errors
            (unless (rt-writer-closed writer)
              (close (rt-writer-stream writer))))
          (setf (rt-writer-closed writer) t)
          (oracle-rt-result-err
           (oracle-io-error-from-condition condition))))))

(defun oracle-read-all-result (reader)
  (handler-case
      (oracle-rt-result-ok
       (make-rt-string
        :value (oracle-read-all-string (rt-reader-stream reader))))
    (error (condition)
      (oracle-rt-result-err
       (oracle-io-error-from-condition condition)))))

(defun oracle-read-all-lines-result (reader)
  (handler-case
      (let ((stream (rt-reader-stream reader))
            (lines nil))
        (loop for line = (read-line stream nil nil)
              while line
              do (push (oracle-strip-line-cr line) lines))
        (oracle-rt-result-ok
         (oracle-list-from-strings (nreverse lines))))
    (error (condition)
      (oracle-rt-result-err
       (oracle-io-error-from-condition condition)))))

(defun oracle-write-string-result (text writer)
  (handler-case
      (progn
        (write-string text (rt-writer-stream writer))
        (oracle-rt-result-ok (oracle-rt-unit-value)))
    (error (condition)
      (oracle-rt-result-err
       (oracle-io-error-from-condition condition)))))

(defun oracle-write-line-result (text writer)
  (handler-case
      (progn
        (write-string text (rt-writer-stream writer))
        (write-char #\Newline (rt-writer-stream writer))
        (oracle-rt-result-ok (oracle-rt-unit-value)))
    (error (condition)
      (oracle-rt-result-err
       (oracle-io-error-from-condition condition)))))

(defun oracle-flush-writer-result (writer)
  (handler-case
      (progn
        (finish-output (rt-writer-stream writer))
        (oracle-rt-result-ok (oracle-rt-unit-value)))
    (error (condition)
      (oracle-rt-result-err
       (oracle-io-error-from-condition condition)))))

(defun oracle-read-file-result (path)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-result-err error)
        (handler-case
            (let ((stream (open pathname
                                :direction :input
                                :external-format :utf-8)))
              (unwind-protect
                   (oracle-rt-result-ok
                    (make-rt-string
                     :value (oracle-read-all-string stream)))
                (ignore-errors (close stream))))
          (error (condition)
            (oracle-rt-result-err
             (oracle-io-error-from-condition condition)))))))

(defun oracle-write-file-result (path content append-p)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-result-err error)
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
                     (oracle-rt-result-ok (oracle-rt-unit-value)))
                (ignore-errors (close stream))))
          (error (condition)
            (oracle-rt-result-err
             (oracle-io-error-from-condition condition)))))))

(defun oracle-exists-result (path)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-result-err error)
        (handler-case
            (oracle-rt-result-ok
             (oracle-rt-boolean
              (not (null (probe-file pathname)))))
          (error (condition)
            (oracle-rt-result-err
             (oracle-io-error-from-condition condition)))))))

(defun oracle-directory-entry-name (pathname)
  (let ((name (file-namestring pathname)))
    (if (and name (plusp (length name)))
        name
        (let ((directory (pathname-directory pathname)))
          (and directory (car (last directory)))))))

(defun oracle-list-dir-result (path)
  (multiple-value-bind (pathname error) (oracle-parse-pathname path)
    (if error
        (oracle-rt-result-err error)
        (handler-case
            (cond
              ((not (uiop:directory-exists-p pathname))
               (oracle-rt-result-err
                (oracle-rt-io-error
                 (if (probe-file pathname) "InvalidPath" "NotFound")
                 path)))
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
                          (mapcar #'oracle-directory-entry-name entries))
                         #'string<)))
                 (oracle-rt-result-ok
                  (oracle-list-from-strings names)))))
          (error (condition)
            (oracle-rt-result-err
             (oracle-io-error-from-condition condition)))))))

(defun oracle-get-env-result (name)
  (let ((value (uiop:getenv name)))
    (if value
        (oracle-rt-maybe-some (make-rt-string :value value))
        (oracle-rt-maybe-none))))

(defun oracle-current-time-millis ()
  (multiple-value-bind (seconds microseconds)
      (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

(defun cl-apply-stream-oracle (name arguments term)
  (cond
    ((string= name "std:Reader.readLine")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-line-result (rt-reader-stream reader))))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:Reader.readAll")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-all-result reader)))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:Reader.readAllLines")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-all-lines-result reader)))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:Reader.close")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-close-reader-result reader)))
       (values t
               (make-rt-record :slots (list result io)))))
    ((string= name "std:Writer.writeString")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((text (oracle-string-argument arguments 0 term))
            (writer (oracle-require-writer (nth 1 arguments) term))
            (io (oracle-require-io (nth 2 arguments) term))
            (result (oracle-write-string-result text writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:Writer.writeLine")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((text (oracle-string-argument arguments 0 term))
            (writer (oracle-require-writer (nth 1 arguments) term))
            (io (oracle-require-io (nth 2 arguments) term))
            (result (oracle-write-line-result text writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:Writer.flush")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((writer (oracle-require-writer (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-flush-writer-result writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:Writer.close")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((writer (oracle-require-writer (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-close-writer-result writer)))
       (values t
               (make-rt-record :slots (list result io)))))
    ((string= name "std:osStdin")
     (oracle-require-arguments-count arguments 1 term)
     (let ((io (oracle-require-io (nth 0 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (make-rt-reader
                              :stream *standard-input*
                              :standard-p t)
                             io)))))
    ((string= name "std:osStdout")
     (oracle-require-arguments-count arguments 1 term)
     (let ((io (oracle-require-io (nth 0 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (make-rt-writer
                              :stream *standard-output*
                              :standard-p t)
                             io)))))
    ((string= name "std:osStderr")
     (oracle-require-arguments-count arguments 1 term)
     (let ((io (oracle-require-io (nth 0 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (make-rt-writer
                              :stream *error-output*
                              :standard-p t)
                             io)))))
    ((string= name "std:osOpenRead")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-open-reader-result path) io)))))
    ((string= name "std:osOpenWrite")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-open-writer-result path nil) io)))))
    ((string= name "std:osOpenAppend")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-open-writer-result path t) io)))))
    ((string= name "std:osReadFile")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-read-file-result path) io)))))
    ((string= name "std:osWriteFile")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (content (oracle-string-argument arguments 1 term))
            (io (oracle-require-io (nth 2 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-write-file-result
                              path content nil)
                             io)))))
    ((string= name "std:osAppendFile")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (content (oracle-string-argument arguments 1 term))
            (io (oracle-require-io (nth 2 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-write-file-result
                              path content t)
                             io)))))
    ((string= name "std:osExists")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-exists-result path) io)))))
    ((string= name "std:osListDir")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((path (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-list-dir-result path) io)))))
    ((string= name "std:osGetEnv")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((name (oracle-string-argument arguments 0 term))
            (io (oracle-require-io (nth 1 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (oracle-get-env-result name) io)))))
    ((string= name "std:osCurrentTimeMillis")
     (oracle-require-arguments-count arguments 1 term)
     (let ((io (oracle-require-io (nth 0 arguments) term)))
       (values t
               (make-rt-record
                :slots (list (make-rt-integer
                              :value (oracle-current-time-millis))
                             io)))))
    ((string= name "std:osPrintErr")
     (oracle-require-arguments-count arguments 2 term)
     (let ((text (oracle-string-argument arguments 0 term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (write-string text *error-output*)
       (finish-output *error-output*)
       (values t io)))
    ((string= name "std:osPrintLine")
     (oracle-require-arguments-count arguments 2 term)
     (let ((text (oracle-string-argument arguments 0 term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (write-string text *standard-output*)
       (write-char #\Newline *standard-output*)
       (finish-output *standard-output*)
       (values t io)))
    ((string= name "std:osPrintLineErr")
     (oracle-require-arguments-count arguments 2 term)
     (let ((text (oracle-string-argument arguments 0 term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (write-string text *error-output*)
       (write-char #\Newline *error-output*)
       (finish-output *error-output*)
       (values t io)))
    (t
     (values nil nil))))

(defun cl-apply-prelude-oracle-body (name arguments term exec)
  (let ((exec exec)
        (term term))
    (multiple-value-bind (handled result)
        (cl-apply-stream-oracle name arguments term)
      (when handled
        (return-from cl-apply-prelude-oracle-body result)))
    (cond
      ((string= name "std:String.length")
       (oracle-rt-nat
        (length (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.charAt")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((index (oracle-nat-value (nth 0 arguments) term))
              (string (oracle-string-argument arguments 1 term)))
         (if (and (>= index 0) (< index (length string)))
             (oracle-rt-maybe-some
              (make-rt-char :value (char string index)))
             (oracle-rt-maybe-none))))
      ((string= name "std:String.toChars")
       (oracle-require-arguments-count arguments 1 term)
       (let ((string (oracle-string-argument arguments 0 term)))
         (oracle-list-from-chars
          (loop for character across string
                collect character))))
      ((string= name "std:String.fromChars")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-string
        :value (format nil "~{~A~}"
                       (oracle-char-list-values (nth 0 arguments) term))))
      ((string= name "std:String.substring")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((start (oracle-nat-value (nth 0 arguments) term))
              (length-value (oracle-nat-value (nth 1 arguments) term))
              (string (oracle-string-argument arguments 2 term))
              (string-length (length string))
              (end (min string-length (+ start length-value))))
         (make-rt-string
          :value (if (>= start string-length)
                     ""
                     (subseq string start (max start end))))))
      ((string= name "std:String.lines")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-list-from-strings
        (oracle-split-lines (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.words")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-list-from-strings
        (oracle-split-words (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.split")
       (oracle-require-arguments-count arguments 2 term)
       (oracle-list-from-strings
        (oracle-split-string
         (oracle-string-argument arguments 0 term)
         (oracle-string-argument arguments 1 term))))
      ((string= name "std:String.join")
       (oracle-require-arguments-count arguments 2 term)
       (let ((separator (oracle-string-argument arguments 0 term))
             (parts (oracle-string-list-values (nth 1 arguments) term)))
         (make-rt-string
          :value
          (with-output-to-string (output)
            (loop for part in parts
                  for first = t then nil
                  do (unless first (write-string separator output))
                     (write-string part output))))))
      ((string= name "std:String.trim")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-string
        :value (oracle-trim-string
                (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.startsWith")
       (oracle-require-arguments-count arguments 2 term)
       (let ((string (oracle-string-argument arguments 0 term))
             (prefix (oracle-string-argument arguments 1 term)))
         (oracle-rt-boolean
          (and (<= (length prefix) (length string))
               (string= prefix string :end2 (length prefix))))))
      ((string= name "std:String.endsWith")
       (oracle-require-arguments-count arguments 2 term)
       (oracle-rt-boolean
        (oracle-string-ends-with-p
         (oracle-string-argument arguments 0 term)
         (oracle-string-argument arguments 1 term))))
      ((string= name "std:String.toUpper")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-string
        :value (string-upcase
                (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.toLower")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-string
        :value (string-downcase
                (oracle-string-argument arguments 0 term))))
      ((string= name "std:String.contains")
       (oracle-require-arguments-count arguments 2 term)
       (oracle-rt-boolean
        (not (null (search (oracle-string-argument arguments 1 term)
                           (oracle-string-argument arguments 0 term)
                           :test #'char=)))))
      ((string= name "std:Char.isDigit")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-rt-boolean
        (not (null (digit-char-p (oracle-char-argument arguments 0 term))))))
      ((string= name "std:Char.isAlpha")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-rt-boolean
        (alpha-char-p (oracle-char-argument arguments 0 term))))
      ((string= name "std:Char.isSpace")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-rt-boolean
        (oracle-whitespace-character-p
         (oracle-char-argument arguments 0 term))))
      ((string= name "std:Char.toUpper")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-char
        :value (char-upcase (oracle-char-argument arguments 0 term))))
      ((string= name "std:Char.toLower")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-char
        :value (char-downcase (oracle-char-argument arguments 0 term))))
      ((string= name "std:lengthVect")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-rt-nat
        (length (oracle-vect-elements (nth 0 arguments) term))))
      ((string= name "std:headVect")
       (oracle-require-arguments-count arguments 1 term)
       (let ((elements (oracle-vect-elements (nth 0 arguments) term)))
         (if (plusp (length elements))
             (oracle-rt-maybe-some (aref elements 0))
             (oracle-rt-maybe-none))))
      ((string= name "std:toListVect")
       (oracle-require-arguments-count arguments 1 term)
       (oracle-list-from-values
        (oracle-vect-elements (nth 0 arguments) term)))
      ((string= name "std:appendVect")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((left (oracle-vect-elements (nth 0 arguments) term))
              (right (oracle-vect-elements (nth 1 arguments) term))
              (combined (make-array (+ (length left) (length right)))))
         (replace combined left)
         (replace combined right :start1 (length left))
         (oracle-rt-vect combined)))
      ((string= name "std:tailVect")
       (oracle-require-arguments-count arguments 1 term)
       (let* ((elements (oracle-vect-elements (nth 0 arguments) term))
              (tail-elements (subseq elements 1)))
         (oracle-rt-vect tail-elements)))
      ((string= name "std:mapVect")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((function (nth 0 arguments))
              (elements (oracle-vect-elements (nth 1 arguments) term))
              (mapped (make-array (length elements))))
         (loop for index below (length elements)
               do (setf (aref mapped index)
                        (oracle-invoke-runtime-function
                         function (list (aref elements index)) term exec)))
         (oracle-rt-vect mapped)))
      ((string= name "std:zipWithVect")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((function (nth 0 arguments))
              (left (oracle-vect-elements (nth 1 arguments) term))
              (right (oracle-vect-elements (nth 2 arguments) term))
              (count (min (length left) (length right)))
              (mapped (make-array count)))
         (loop for index below count
               do (setf (aref mapped index)
                        (oracle-invoke-runtime-function
                         function
                         (list (aref left index) (aref right index))
                         term exec)))
         (oracle-rt-vect mapped)))
      ((string= name "std:decPositive")
       (oracle-require-arguments-count arguments 1 term)
       (let ((value (oracle-int-argument arguments 0 term)))
         (if (plusp value)
             (oracle-rt-choice-result
              "Yes" 1 (list (make-rt-record :slots nil)))
             (oracle-rt-choice-result
              "No" 0 (list (make-rt-record :slots nil))))))
      ((string= name "std:intMeasure")
       (oracle-require-arguments-count arguments 1 term)
       (let ((value (oracle-int-argument arguments 0 term)))
         (oracle-rt-nat (if (plusp value) value 0))))
      ((string= name "std:intMeasureStep")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-record :slots nil))
      ((string= name "std:osPrint")
       (oracle-require-arguments-count arguments 2 term)
       (let ((string (oracle-string-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term)))
         (write-string string *standard-output*)
         (finish-output *standard-output*)
         io))
      ((string= name "std:osReadLine")
       (oracle-require-arguments-count arguments 1 term)
       (let ((io (oracle-require-io (nth 0 arguments) term)))
         (make-rt-record
          :slots (list (oracle-read-line-result *standard-input*) io))))
      ((string= name "std:osRandomInt")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((lo (oracle-int-argument arguments 0 term))
              (hi (oracle-int-argument arguments 1 term))
              (io (oracle-require-io (nth 2 arguments) term)))
         (when (> lo hi)
           (signal-runtime-error :invalid-argument
                                 "randomInt lower bound exceeds upper bound"
                                 :term term))
         (make-rt-record
          :slots (list (make-rt-integer
                        :value (+ lo (random (1+ (- hi lo))
                                              (if (runtime-exec-session exec)
                                                  (runtime-session-random-state
                                                   (runtime-exec-session exec))
                                                  *random-state*))))
                       io))))
      ((string= name "std:osStart")
       (oracle-require-arguments-count arguments 1 term)
       (let ((world (oracle-require-handle (nth 0 arguments) :ready term)))
         (declare (ignore world))
         (make-rt-record
          :slots (list (oracle-next-osworld-handle :running nil exec)
                       (runtime-make-io-witness)
                       (oracle-list-from-strings
                        (if (runtime-exec-session exec)
                            (runtime-session-program-arguments
                             (runtime-exec-session exec))
                            nil))))))
      ((string= name "std:osExit")
       (oracle-require-arguments-count arguments 2 term)
       (let ((io (oracle-require-io (nth 0 arguments) term))
             (world (oracle-require-handle (nth 1 arguments)
                                           :running term)))
         (declare (ignore io world))
         (oracle-next-osworld-handle :done 0 exec)))
      ((string= name "std:osExitWithCode")
       (oracle-require-arguments-count arguments 3 term)
       (let ((code (oracle-int-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term))
             (world (oracle-require-handle (nth 2 arguments)
                                           :running term)))
         (declare (ignore io world))
         (unless (<= 0 code 255)
           (signal-runtime-error
            :invalid-argument
            "exitWithCode requires an exit code between 0 and 255"
            :term term :value code))
         (oracle-next-osworld-handle :done code exec)))
      ((string= name "std:osExitFailure")
       (oracle-require-arguments-count arguments 3 term)
       (let ((code (oracle-int-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term))
             (world (oracle-require-handle (nth 2 arguments)
                                           :running term)))
         (declare (ignore io world))
         (unless (<= 1 code 255)
           (signal-runtime-error
            :invalid-argument
            "exitFailure requires an exit code between 1 and 255"
            :term term :value code))
         (oracle-next-osworld-handle :done code exec)))
      ((string= name "std:Array.fromVect")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-array
        :elements (oracle-vect-elements (nth 0 arguments) term)))
      ((string= name "std:Array.toVect")
       (oracle-require-arguments-count arguments 1 term)
       (let* ((array (oracle-require-array (nth 0 arguments) term)))
         (oracle-rt-vect (rt-array-elements array))))
      ((string= name "std:Array.at")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((index (oracle-fin-index (nth 0 arguments) term))
              (array (oracle-require-array (nth 1 arguments) term))
              (elements (rt-array-elements array)))
         (unless (and (>= index 0) (< index (length elements)))
           (signal-runtime-error :array-index-out-of-range
                                 "array index is out of bounds"
                                 :term term :value index))
         (aref elements index)))
      ((string= name "std:Array.modify")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((index (oracle-fin-index (nth 0 arguments) term))
              (replacement (nth 1 arguments))
              (array (oracle-require-array (nth 2 arguments) term))
              (elements (copy-seq (rt-array-elements array))))
         (unless (and (>= index 0) (< index (length elements)))
           (signal-runtime-error :array-index-out-of-range
                                 "array index is out of bounds"
                                 :term term :value index))
         (setf (aref elements index) replacement)
         (make-rt-array :elements elements)))
      ((string= name "std:Array.slice")
       (oracle-require-arguments-count arguments 4 term)
       (let* ((length-value (oracle-nat-value (nth 0 arguments) term))
              (start (oracle-fin-index (nth 1 arguments) term))
              (count (oracle-nat-value (nth 2 arguments) term))
              (array (oracle-require-array (nth 3 arguments) term))
              (elements (rt-array-elements array)))
         (if (and (>= start 0)
                  (>= count 0)
                  (<= (+ start count) length-value)
                  (<= (+ start count) (length elements)))
             (oracle-rt-maybe-some
              (make-rt-array
               :elements (subseq elements start (+ start count))))
             (oracle-rt-maybe-none))))
      ((string= name "std:Int.parse")
       (oracle-require-arguments-count arguments 1 term)
       (let ((string (oracle-string-argument arguments 0 term)))
         (multiple-value-bind (ok value)
             (oracle-parse-integer-string string)
           (if ok
               (oracle-rt-maybe-some (make-rt-integer :value value))
               (oracle-rt-maybe-none)))))
      ((string= name "std:Float.parse")
       (oracle-require-arguments-count arguments 1 term)
       (let ((string (oracle-string-argument arguments 0 term)))
         (multiple-value-bind (ok value)
             (oracle-parse-float-string string)
           (if ok
               (oracle-rt-maybe-some (make-rt-float :value value))
               (oracle-rt-maybe-none)))))
      ((string= name "std:Float.floor")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-integer
        :value (oracle-finite-float-round (oracle-float-argument arguments 0 term)
                                          #'floor term)))
      ((string= name "std:Float.ceil")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-integer
        :value (oracle-finite-float-round (oracle-float-argument arguments 0 term)
                                          #'ceiling term)))
      ((string= name "std:Float.round")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-integer
        :value (oracle-finite-float-round (oracle-float-argument arguments 0 term)
                                          #'round term)))
      ((string= name "std:Char.toInt")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-integer
        :value (char-code (oracle-char-argument arguments 0 term))))
      ((string= name "std:Char.fromInt")
       (oracle-require-arguments-count arguments 1 term)
       (let ((code (oracle-int-argument arguments 0 term)))
         (if (and (>= code 0)
                  (<= code #x10FFFF)
                  (not (<= #xD800 code #xDFFF)))
             (oracle-rt-maybe-some
              (make-rt-char :value (code-char code)))
             (oracle-rt-maybe-none))))
      ((string= name "std:Seed.fromInt")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-seed
        :state (logand (oracle-int-argument arguments 0 term)
                       *oracle-seed-mask*)))
      ((string= name "std:Seed.next")
       (oracle-require-arguments-count arguments 1 term)
       (let* ((seed (oracle-require-seed (nth 0 arguments) term))
              (state (rt-seed-state seed)))
         (multiple-value-bind (next-state value)
             (oracle-seed-next-state state)
           (make-rt-record
            :slots (list (make-rt-integer :value value)
                         (make-rt-seed :state next-state))))))
      ((string= name "std:spawn")
       (oracle-require-arguments-count arguments 3 term)
       (let ((io (oracle-require-io (nth 0 arguments) term))
             (initial-state (nth 1 arguments))
             (handler (nth 2 arguments)))
         (declare (ignore io))
         (runtime-spawn-actor initial-state handler (runtime-exec-session exec))))
      ((string= name "std:actorSend")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((actor (oracle-require-actor-handle (nth 0 arguments) term))
              (message (nth 1 arguments))
              (io (oracle-require-io (nth 2 arguments) term)))
         (runtime-actor-send (runtime-current-scheduler exec) actor message io
                             (and exec (runtime-exec-current-task exec)))))
      ((string= name "std:actorStop")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((actor (oracle-require-actor-handle (nth 0 arguments) term))
              (io (oracle-require-io (nth 1 arguments) term)))
         (runtime-actor-stop (runtime-current-scheduler exec) actor)
         io))
      ((string= name "std:actorJoin")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((join (oracle-require-join-handle (nth 0 arguments) term))
              (io (oracle-require-io (nth 1 arguments) term)))
         (runtime-actor-join (runtime-current-scheduler exec) join io term
                             (and exec (runtime-exec-current-task exec)))))
      ((string= name "std:channel")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((capacity (oracle-nat-value (nth 0 arguments) term))
              (io (oracle-require-io (nth 1 arguments) term))
              (channel (make-rt-channel :capacity capacity)))
         (declare (ignore io))
         (make-rt-record
          :slots (list (make-rt-sender :channel channel)
                       (make-rt-receiver :channel channel)
                       (runtime-make-io-witness)))))
      ((string= name "std:channelSend")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((io (oracle-require-io (nth 0 arguments) term))
              (sender (oracle-require-sender (nth 1 arguments) term))
              (message (nth 2 arguments)))
         (runtime-channel-send-message
          (runtime-current-scheduler exec) sender message io
          (and exec (runtime-exec-current-task exec)))))
      ((string= name "std:channelRecv")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((io (oracle-require-io (nth 0 arguments) term))
              (receiver (oracle-require-receiver (nth 1 arguments) term)))
         (runtime-channel-receive-message
          (runtime-current-scheduler exec) receiver io
          (and exec (runtime-exec-current-task exec)))))
      (t
       (signal-runtime-error :unknown-global
                             (format nil "unknown oracle primitive ~S" name)
                             :term term)))))

(defun cl-apply-oracle-primitive (primitive arguments term &optional exec)
  (let* ((name (rt-primitive-name primitive))
         (entry (gethash name *oracle-runtime-handlers*)))
    (unless entry
      (signal-runtime-error :unknown-global
                            (format nil "unknown oracle primitive ~S" name)
                            :term term))
    (let ((arity (rt-primitive-arity primitive)))
      (unless (= arity (length arguments))
        (signal-runtime-error
         :arity-mismatch
         (format nil "oracle primitive ~A expects ~D argument~:P, got ~D"
                 name arity (length arguments))
         :term term)))
    (funcall (oracle-handler-fn entry) arguments term exec)))

(defun cl-values-equal-p (left right)
  (cond
    ((and (rt-integer-p left) (rt-integer-p right))
     (= (rt-integer-value left) (rt-integer-value right)))
    ((and (rt-float-p left) (rt-float-p right))
     (= (rt-float-value left) (rt-float-value right)))
    ((and (rt-string-p left) (rt-string-p right))
     (string= (rt-string-value left) (rt-string-value right)))
    ((and (rt-char-p left) (rt-char-p right))
     (char= (rt-char-value left) (rt-char-value right)))
    ((and (rt-record-p left) (rt-record-p right))
     (let ((left-slots (rt-record-slots left))
           (right-slots (rt-record-slots right)))
       (and (= (length left-slots) (length right-slots))
            (every #'cl-values-equal-p left-slots right-slots))))
    ((and (rt-constructor-p left) (rt-constructor-p right))
     (let ((left-slots (rt-constructor-slots left))
           (right-slots (rt-constructor-slots right)))
       (and (equal (rt-constructor-tag left)
                   (rt-constructor-tag right))
            (equal (rt-constructor-name left)
                   (rt-constructor-name right))
            (equal (rt-constructor-unique-id left)
                   (rt-constructor-unique-id right))
            (= (length left-slots) (length right-slots))
            (every #'cl-values-equal-p left-slots right-slots))))
    ((and (rt-array-p left) (rt-array-p right))
     (let ((left-elements (rt-array-elements left))
           (right-elements (rt-array-elements right)))
       (and (= (length left-elements) (length right-elements))
            (loop for index from 0 below (length left-elements)
                  always (cl-values-equal-p
                          (aref left-elements index)
                          (aref right-elements index))))))
    ((and (rt-seed-p left) (rt-seed-p right))
     (= (rt-seed-state left) (rt-seed-state right)))
    ((and (rt-io-witness-p left) (rt-io-witness-p right))
     t)
    ((and (rt-handle-p left) (rt-handle-p right))
     (equal (rt-handle-token left) (rt-handle-token right)))
    (t nil)))

(defvar *foreign-effect-adapters* (make-hash-table :test #'equal))

(defun cl-register-foreign-effect-adapter (library symbol function)
  (setf (gethash (list library symbol) *foreign-effect-adapters*)
        function)
  function)

(defun cl-lookup-foreign-effect-adapter (library symbol)
  (gethash (list library symbol) *foreign-effect-adapters*))

(defun foreign-runtime-token-kind (value)
  (cond
    ((rt-io-witness-p value) "IO")
    ((and (rt-handle-p value)
          (eq (rt-handle-representation value) :os-world))
     "World")
    (t nil)))

(defun foreign-actual-token-args (arguments)
  (loop for value in arguments
        for index from 0
        for kind = (foreign-runtime-token-kind value)
        when kind collect (cons index kind)))

(defun foreign-coerced-raw-value (value)
  (cond
    ((rt-float-p value) (rt-float-value value))
    ((rt-integer-p value) (rt-integer-value value))
    ((rt-string-p value) (rt-string-value value))
    ((and (rt-constructor-p value)
          (or (equal (rt-constructor-unique-id value)
                     *true-constructor-unique-id*)
              (equal (rt-constructor-unique-id value)
                     *false-constructor-unique-id*)))
     (oracle-condition-boolean value))
    (t value)))

(defparameter *ffi-integer-descriptors*
  '(("i8" . (8 . t))
    ("i16" . (16 . t))
    ("i32" . (32 . t))
    ("i64" . (64 . t))
    ("u8" . (8 . nil))
    ("u16" . (16 . nil))
    ("u32" . (32 . nil))
    ("u64" . (64 . nil))))

(defun ffi-integer-descriptor-info (descriptor)
  (cdr (assoc descriptor *ffi-integer-descriptors* :test #'string=)))

(defun foreign-integer-coerce-argument (value descriptor term)
  (let ((info (ffi-integer-descriptor-info descriptor)))
    (unless (rt-integer-p value)
      (signal-runtime-error :invalid-argument
                            "expected integer argument"
                            :term term :value value))
    (let ((number (rt-integer-value value)))
      (multiple-value-bind (minimum maximum)
          (builtin-fixed-integer-range (car info) (cdr info))
        (unless (<= minimum number maximum)
          (signal-runtime-error
           :ffi-value-out-of-range
           (format nil "integer ~D is outside FFI descriptor ~S range"
                   number descriptor)
           :term term :value value)))
      (make-rt-integer :value number))))

(defun foreign-integer-wrap-result (value descriptor term)
  (let ((info (ffi-integer-descriptor-info descriptor)))
    (unless (integerp value)
      (signal-runtime-error :foreign-call-failed
                            (format nil "FFI result is not an integer for ~S"
                                    descriptor)
                            :term term :value value))
    (multiple-value-bind (minimum maximum)
        (builtin-fixed-integer-range (car info) (cdr info))
      (unless (<= minimum value maximum)
        (signal-runtime-error
         :ffi-value-out-of-range
         (format nil "FFI result ~D is outside descriptor ~S range"
                 value descriptor)
         :term term :value value)))
    (make-rt-integer :value value)))

(defun foreign-descriptor-coerce-argument (value descriptor term)
  (cond
    ((and (consp descriptor)
          (eq (first descriptor) :handle))
     (let ((type-name (second descriptor)))
       (unless (and (rt-handle-p value)
                    (equal (rt-handle-representation value) type-name)
                    (not (eq (rt-handle-state value) :closed)))
         (signal-runtime-error
          :ffi-handle-mismatch
          (format nil "expected opaque handle of type ~A" type-name)
          :term term :value value))
       (list :handle type-name :token (rt-handle-token value))))
    ((string= descriptor "f64")
     (make-rt-float
      :value (coerce (oracle-int-like-or-float value term) 'double-float)))
    ((string= descriptor "f32")
     (make-rt-float
      :value (coerce (oracle-int-like-or-float value term) 'single-float)))
    ((ffi-integer-descriptor-info descriptor)
     (foreign-integer-coerce-argument value descriptor term))
    ((string= descriptor "bool")
     (oracle-rt-boolean (oracle-condition-boolean value :term term)))
    ((member descriptor '("utf8-string" "utf8string" "string") :test #'string=)
     (make-rt-string
      :value (if (rt-string-p value)
                 (rt-string-value value)
                 (signal-runtime-error :invalid-argument
                                       "expected string argument"
                                       :term term :value value))))
    (t
     (signal-runtime-error :invalid-argument
                           (format nil "unsupported FFI descriptor ~S" descriptor)
                           :term term))))

(defun oracle-int-like-or-float (value term)
  (cond
    ((rt-float-p value) (rt-float-value value))
    ((rt-integer-p value) (rt-integer-value value))
    (t (signal-runtime-error :invalid-argument
                             "expected floating-point argument"
                             :term term :value value))))

(defun foreign-descriptor-wrap-result (value descriptor &optional session)
  (cond
    ((and (consp descriptor)
          (eq (first descriptor) :handle))
     (let ((type-name (second descriptor)))
       (if (and (rt-handle-p value)
                (equal (rt-handle-representation value) type-name))
           value
           (make-rt-handle
            :token (cond
                     ((rt-string-p value) (rt-string-value value))
                     ((stringp value) value)
                     (t (format nil "ffi-handle-~D"
                                (if session
                                    (incf (runtime-session-ffi-handle-counter session))
                                    0))))
            :representation type-name
            :state :live))))
    ((string= descriptor "f64")
     (make-rt-float :value (coerce value 'double-float)))
    ((string= descriptor "f32")
     (make-rt-float :value (coerce value 'single-float)))
    ((ffi-integer-descriptor-info descriptor)
     (foreign-integer-wrap-result value descriptor nil))
    ((string= descriptor "bool") (oracle-rt-boolean value))
    ((member descriptor '("utf8-string" "utf8string" "string") :test #'string=)
     (make-rt-string :value value))
    ((string= descriptor "unit") (make-rt-record :slots nil))
    (t (signal-runtime-error :invalid-argument
                             (format nil "unsupported FFI result descriptor ~S"
                                     descriptor)))))

(defun foreign-c-host-function (symbol)
  (cond
    ((string= symbol "sin") #'sin)
    ((string= symbol "cos") #'cos)
    ((string= symbol "tan") #'tan)
    ((string= symbol "sqrt") #'sqrt)
    ((string= symbol "pow") #'expt)
    ((string= symbol "fabs") #'abs)
    ((string= symbol "floor") #'floor)
    ((string= symbol "ceil") #'ceiling)
    ((string= symbol "exp") #'exp)
    ((string= symbol "log") #'log)
    (t nil)))

(defun foreign-token-argument (arguments token-args kind term)
  (let ((entry (find kind token-args :key #'cdr :test #'string=)))
    (unless entry
      (signal-runtime-error
       :ffi-effect-token-mismatch
       (format nil "effect FFI result requires a ~A token that was not supplied"
               kind)
       :term term))
    (nth (car entry) arguments)))

(defun foreign-effect-wrap-result
    (raw layout result-descriptor arguments token-args term &optional session)
  (let ((kind (if layout (getf layout :kind) :value)))
    (case kind
      (:token
       (foreign-token-argument arguments token-args
                               (getf layout :token-kind) term))
      (:record
       (let ((fields (getf layout :fields))
             (slots nil)
             (value-count 0))
         (dolist (field fields)
           (case (first field)
             (:token
              (push (foreign-token-argument
                     arguments token-args (second field) term)
                    slots))
             (:value
              (incf value-count)
              (when (> value-count 1)
                (signal-runtime-error
                 :ffi-effect-token-mismatch
                 "effect FFI record result has multiple value fields"
                 :term term))
              (push (foreign-descriptor-wrap-result
                     raw result-descriptor session)
                    slots))
             (otherwise
              (signal-runtime-error
               :internal-invariant
               "unknown effect FFI result field layout"
               :term term))))
         (make-rt-record :slots (nreverse slots))))
      (:value
       (foreign-descriptor-wrap-result raw result-descriptor session))
      (otherwise
       (signal-runtime-error :internal-invariant
                             "unknown effect FFI result layout"
                             :term term)))))

(defun apply-pure-foreign-oracle (foreign binding arguments term &optional exec)
  (let ((descriptors (getf binding :args))
        (result-descriptor (getf binding :result))
        (symbol (getf binding :symbol)))
    (when (foreign-actual-token-args arguments)
      (signal-runtime-error
       :ffi-effect-token-mismatch
       (format nil "pure FFI oracle ~S cannot receive effect tokens"
               (rt-foreign-id foreign))
       :term term))
    (unless (= (length arguments) (length descriptors))
      (signal-runtime-error
       :arity-mismatch
       (format nil "FFI oracle ~S expects ~D argument~:P, got ~D"
               (rt-foreign-id foreign) (length descriptors)
               (length arguments))
       :term term))
    (let* ((host (foreign-c-host-function symbol))
           (coerced
             (mapcar (lambda (value descriptor)
                       (foreign-descriptor-coerce-argument
                        value descriptor term))
                     arguments descriptors)))
      (unless host
        (signal-runtime-error
         :unknown-foreign-symbol
         (format nil "no host implementation for foreign symbol ~S" symbol)
         :term term))
      (let ((raw-arguments
              (mapcar #'foreign-coerced-raw-value coerced)))
        (handler-case
            (foreign-descriptor-wrap-result
             (apply host raw-arguments) result-descriptor (runtime-exec-session exec))
          (runtime-error (condition) (error condition))
          (error (condition)
            (signal-runtime-error :foreign-call-failed
                                  (format nil "foreign call ~S failed: ~A"
                                          symbol condition)
                                  :term term)))))))

(defun apply-effect-foreign-oracle (foreign binding arguments term &optional exec)
  (let* ((id (rt-foreign-id foreign))
         (descriptors (getf binding :args))
         (result-descriptor (getf binding :result))
         (library (getf binding :library))
         (symbol (getf binding :symbol))
         (expected-token-args (getf binding :token-args))
         (layout (getf binding :result-layout))
         (actual-token-args (foreign-actual-token-args arguments)))
    (unless (equal actual-token-args expected-token-args)
      (signal-runtime-error
       :ffi-effect-token-mismatch
       (format nil
               "effect FFI oracle ~S effect tokens do not match its declaration"
               id)
       :term term
       :value (list :expected expected-token-args
                    :actual actual-token-args)))
    (let ((non-token-arguments
            (remove-if #'foreign-runtime-token-kind arguments)))
      (unless (= (length non-token-arguments) (length descriptors))
        (signal-runtime-error
         :ffi-effect-token-mismatch
         (format nil
                 "effect FFI oracle ~S expects ~D marshalled argument~:P, got ~D"
                 id (length descriptors) (length non-token-arguments))
         :term term))
      (let ((adapter (foreign-effect-adapter library symbol)))
        (unless adapter
          (signal-runtime-error
           :missing-effect-adapter
           (format nil "no host effect adapter for ~S in library ~S"
                   symbol library)
           :term term
           :value (list :library library :symbol symbol)))
        (let* ((coerced
                 (mapcar (lambda (value descriptor)
                           (foreign-descriptor-coerce-argument
                            value descriptor term))
                         non-token-arguments descriptors))
               (raw-arguments
                 (mapcar #'foreign-coerced-raw-value coerced))
               (raw
                 (handler-case
                     (apply adapter raw-arguments)
                   (runtime-error (condition) (error condition))
                   (error (condition)
                     (signal-runtime-error
                      :foreign-call-failed
                      (format nil "effect FFI call ~S (~A) failed: ~A"
                              symbol library condition)
                      :term term)))))
          (foreign-effect-wrap-result
           raw layout result-descriptor arguments expected-token-args term
           (runtime-exec-session exec)))))))

(defun cl-apply-foreign-oracle (foreign arguments term &optional exec)
  (let* ((binding (rt-foreign-binding foreign))
         (purity (getf binding :purity)))
    (cond
      ((equal purity "pure")
       (apply-pure-foreign-oracle foreign binding arguments term exec))
      ((equal purity "effect")
       (apply-effect-foreign-oracle foreign binding arguments term exec))
      (t
       (signal-runtime-error
        :invalid-argument
        (format nil "FFI oracle ~S has unsupported purity ~S"
                (rt-foreign-id foreign) purity)
        :term term)))))

(setf *cl-runtime-backend*
      (make-runtime-backend
       :name :cl
       :resolve-primitive #'cl-resolve-primitive
       :invoke-primitive #'cl-apply-oracle-primitive
       :invoke-foreign #'cl-apply-foreign-oracle
       :register-foreign-adapter #'cl-register-foreign-effect-adapter
       :lookup-foreign-adapter #'cl-lookup-foreign-effect-adapter
       :literal-value #'cl-literal-value
       :boolean-constructor #'cl-boolean-constructor
       :condition-boolean #'cl-condition-boolean
       :format-value #'cl-format-value
       :values-equal-p #'cl-values-equal-p
       :release-value #'cl-release-runtime-value
       :make-io-witness #'cl-make-io-witness
       :make-osworld-handle #'cl-make-osworld-handle
       :eval-term #'eval-erased-term-in-scheduler))
