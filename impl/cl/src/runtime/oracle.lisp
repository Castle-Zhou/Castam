(in-package #:castam)

(defparameter *oracle-runtime-handlers* (make-hash-table :test #'equal))

(defstruct oracle-handler
  (arity nil)
  fn)

(declaim (ftype (function (t t t t) t) cl-apply-prelude-oracle-body))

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
      (:nat
       (unless (and (integerp value) (>= value 0))
         (signal-runtime-error :invalid-erased-term
                               "nat literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-nat-value value))
      (:fin
       (unless (and (integerp value) (>= value 0))
         (signal-runtime-error :invalid-erased-term
                               "fin literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-fin-value value))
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
               (#\Return (write-string "\\r" stream))
               (#\Tab (write-string "\\t" stream))
               (#\Null (write-string "\\0" stream))
               (otherwise (write-char character stream))))
    (write-char #\" stream)))

(defun oracle-format-character (character)
  (format-character-literal character))

(defun rt-nat-integer (value)
  (cond
    ((rt-nat-p value) (rt-nat-value value))
    ((rt-constructor-p value)
     (let ((unique-id (rt-constructor-unique-id value))
           (slots (rt-constructor-slots value)))
       (cond
         ((equal unique-id "std:Nat:ctor:Z") 0)
         ((and (equal unique-id "std:Nat:ctor:S")
               (= 1 (length slots)))
          (let ((inner (rt-nat-integer (first slots))))
            (and inner (1+ inner))))
         (t nil))))
    (t nil)))

(defun rt-fin-integer (value)
  (cond
    ((rt-fin-p value) (rt-fin-value value))
    ((rt-constructor-p value)
     (let ((unique-id (rt-constructor-unique-id value))
           (name (rt-constructor-name value))
           (slots (rt-constructor-slots value)))
       (cond
         ((and (or (equal unique-id "std:Fin:ctor:FZ")
                   (and (null unique-id) (string= name "FZ")))
               (null slots))
          0)
         ((and (or (equal unique-id "std:Fin:ctor:FS")
                   (and (null unique-id) (string= name "FS")))
               (= 1 (length slots)))
          (let ((inner (rt-fin-integer (first slots))))
            (and inner (1+ inner))))
         (t nil))))
    (t nil)))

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
  (pr:format-float value (oracle-semantics-entry :float)))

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
    (rt-mut-array
     "#<mut-array>")
    (rt-read-slice
     "#<read-slice>")
    (rt-mut-slice
     "#<mut-slice>")
    (rt-simd
     (ecase (rt-simd-kind value)
       (:vec16u8 "#<vec16u8>")
       (:vec4f32 "#<vec4f32>")
       (:vec2f64 "#<vec2f64>")
       (:vec4i32 "#<vec4i32>")
       (:vec4u32 "#<vec4u32>")))
    (rt-mask
     (format nil "#<mask~D>" (rt-mask-width value)))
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
    (rt-atomic-bool
     "#<atomic-bool>")
    (rt-atomic-u64
     "#<atomic-u64>")
    (rt-nat
     (format nil "~D" (rt-nat-value value)))
    (rt-fin
     (format nil "~D" (rt-fin-value value)))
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
    (rt-fast-fn
     "#<function>")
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
      (+ (count-if (lambda (binder)
                     (not (eq (core-binder-multiplicity binder) :erased)))
                   (core-pi-group-binders term))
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

(defun oracle-pr-runtime-result (value err term)
  (when err
    (signal-runtime-error (getf err :code)
                          (getf err :message)
                          :term term
                          :value (getf err :value)))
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
  (when (rt-nat-p value)
    (return-from oracle-nat-value (rt-nat-value value)))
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
  (make-rt-nat-value value))

(defun oracle-fin-index (value term)
  (when (rt-fin-p value)
    (return-from oracle-fin-index (rt-fin-value value)))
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

(defun oracle-parse-float-string (string)
  (multiple-value-bind (value ok) (pr:parse-float string)
    (values ok value)))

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

(defun oracle-require-atomic-bool (value term)
  (unless (rt-atomic-bool-p value)
    (signal-runtime-error :invalid-argument
                          "expected an AtomicBool handle"
                          :term term :value value))
  value)

(defun oracle-require-atomic-u64 (value term)
  (unless (rt-atomic-u64-p value)
    (signal-runtime-error :invalid-argument
                          "expected an AtomicU64 handle"
                          :term term :value value))
  value)

(defun oracle-require-memory-order (value term)
  (unless (and (rt-constructor-p value)
               (null (rt-constructor-slots value)))
    (signal-runtime-error :invalid-argument
                          "expected a MemoryOrder value"
                          :term term :value value))
  (let ((tag (rt-constructor-tag value))
        (name (rt-constructor-name value)))
    (cond
      ((and (eql tag 0) (or (null name) (string= name "AcqRel"))) :acq-rel)
      ((and (eql tag 1) (or (null name) (string= name "Relaxed"))) :relaxed)
      ((and (eql tag 2) (or (null name) (string= name "SeqCst"))) :seq-cst)
      ((and (null tag) (string= name "AcqRel")) :acq-rel)
      ((and (null tag) (string= name "Relaxed")) :relaxed)
      ((and (null tag) (string= name "SeqCst")) :seq-cst)
      (t
       (signal-runtime-error :invalid-argument
                             "expected a MemoryOrder value"
                             :term term :value value)))))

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

(defun oracle-require-mut-array (value term)
  (unless (rt-mut-array-p value)
    (signal-runtime-error :invalid-argument
                          "expected a MutArray value"
                          :term term :value value))
  value)

(defun oracle-require-read-slice (value term)
  (unless (rt-read-slice-p value)
    (signal-runtime-error :invalid-argument
                          "expected a ReadSlice value"
                          :term term :value value))
  value)

(defun oracle-require-mut-slice (value term)
  (unless (rt-mut-slice-p value)
    (signal-runtime-error :invalid-argument
                          "expected a MutSlice value"
                          :term term :value value))
  value)

(defun oracle-require-simd (value expected-kind term)
  (unless (and (rt-simd-p value)
               (eq (rt-simd-kind value) expected-kind))
    (signal-runtime-error :invalid-argument
                          (format nil "expected a ~A value" expected-kind)
                          :term term :value value))
  (rt-simd-lanes value))

(defun oracle-require-mask (value expected-width term)
  (unless (and (rt-mask-p value)
               (= (rt-mask-width value) expected-width))
    (signal-runtime-error :invalid-argument
                          (format nil "expected a Mask~D value" expected-width)
                          :term term :value value))
  (rt-mask-bits value))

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

(defun builtin-numeric-argument (arguments index descriptor term)
  (ecase (getf descriptor :kind)
    (:integer (oracle-int-argument arguments index term))
    (:float
     (let ((value (oracle-float-argument arguments index term)))
       (if (eql (getf descriptor :bits) 32)
           (coerce value 'single-float)
           (coerce value 'double-float))))))

(defun oracle-call-primitive (id native-args term)
  (multiple-value-bind (value err)
      (pr:primitive-runtime-call id native-args *oracle-semantics-versions*)
    (oracle-pr-runtime-result value err term)))

(defun oracle-unbox-primitive-arg (spec arguments index term)
  (let* ((arg-index (if (consp spec) (car spec) index))
         (kind (if (consp spec) (cdr spec) spec)))
    (ecase kind
      (:int (oracle-int-argument arguments arg-index term))
      (:float (oracle-float-argument arguments arg-index term))
      (:string (oracle-string-argument arguments arg-index term))
      (:char (oracle-char-argument arguments arg-index term))
      (:nat (oracle-nat-value (nth arg-index arguments) term))
      (:fin (oracle-fin-index (nth arg-index arguments) term))
      (:char-list (oracle-char-list-values (nth arg-index arguments) term))
      (:string-list (oracle-string-list-values (nth arg-index arguments) term))
      (:seed (rt-seed-state (oracle-require-seed (nth arg-index arguments) term)))
      (:array-elements
       (rt-array-elements (oracle-require-array (nth arg-index arguments) term)))
      (:vec16u8 (oracle-require-simd (nth arg-index arguments) :vec16u8 term))
      (:mask16 (oracle-require-mask (nth arg-index arguments) 16 term))
      (:vec4f32 (oracle-require-simd (nth arg-index arguments) :vec4f32 term))
      (:mask4 (oracle-require-mask (nth arg-index arguments) 4 term))
      (:vec2f64 (oracle-require-simd (nth arg-index arguments) :vec2f64 term))
      (:mask2 (oracle-require-mask (nth arg-index arguments) 2 term))
      (:vec4i32 (oracle-require-simd (nth arg-index arguments) :vec4i32 term))
      (:vec4u32 (oracle-require-simd (nth arg-index arguments) :vec4u32 term))
      (:raw (nth arg-index arguments)))))

(defun oracle-box-primitive-result (kind value)
  (ecase kind
    (:bool (oracle-rt-boolean value))
    (:int (make-rt-integer :value value))
    (:float (make-rt-float :value value))
    (:string (make-rt-string :value value))
    (:char (make-rt-char :value value))
    (:nat (oracle-rt-nat value))
    (:char-list (oracle-list-from-chars value))
    (:string-list (oracle-list-from-strings value))
    (:seed (make-rt-seed :state value))
    (:seed-next
     (make-rt-record
      :slots (list (make-rt-integer :value (first value))
                   (make-rt-seed :state (second value)))))
    (:array (make-rt-array :elements value))
    (:vec16u8 (make-rt-simd :kind :vec16u8 :lanes value))
    (:mask16 (make-rt-mask :width 16 :bits value))
    (:vec4f32 (make-rt-simd :kind :vec4f32 :lanes value))
    (:mask4 (make-rt-mask :width 4 :bits value))
    (:vec2f64 (make-rt-simd :kind :vec2f64 :lanes value))
    (:mask2 (make-rt-mask :width 2 :bits value))
    (:vec4i32 (make-rt-simd :kind :vec4i32 :lanes value))
    (:vec4u32 (make-rt-simd :kind :vec4u32 :lanes value))
    (:unit (make-rt-record :slots nil))
    (:raw value)
    (:maybe-fin
     (if (eq (first value) :some)
         (oracle-rt-maybe-some (make-rt-fin-value (second value)))
         (oracle-rt-maybe-none)))
    (:maybe-int
     (if (eq (first value) :some)
         (oracle-rt-maybe-some (make-rt-integer :value (second value)))
         (oracle-rt-maybe-none)))
    (:maybe-float
     (if (eq (first value) :some)
         (oracle-rt-maybe-some (make-rt-float :value (second value)))
         (oracle-rt-maybe-none)))
    (:maybe-char
     (if (eq (first value) :some)
         (oracle-rt-maybe-some (make-rt-char :value (second value)))
         (oracle-rt-maybe-none)))
    (:maybe-array
     (if (eq (first value) :some)
         (oracle-rt-maybe-some (make-rt-array :elements (second value)))
         (oracle-rt-maybe-none)))))

(defun oracle-primitive-bridge-handler (id arg-specs result-kind)
  (lambda (arguments term)
    (let ((native-args
            (loop for spec in arg-specs
                  for index from 0
                  collect (oracle-unbox-primitive-arg spec arguments index term))))
      (oracle-box-primitive-result
       result-kind
       (oracle-call-primitive id native-args term)))))

(defparameter *oracle-pure-primitive-bridges*
  '(("std:eqString" (:string :string) :bool)
    ("std:ltString" (:string :string) :bool)
    ("std:concatString" (:string :string) :string)
    ("std:formatFloatFixed" (:float :nat) :string)
    ("std:eqChar" (:char :char) :bool)
    ("std:ltChar" (:char :char) :bool)
    ("std:showChar" (:char) :string)
    ("std:stringLength" (:string) :nat)
    ("std:stringCharAt" (:string :nat) :maybe-char)
    ("std:stringToChars" (:string) :char-list)
    ("std:stringFromChars" (:char-list) :string)
    ("std:stringSubstring" (:string :nat :nat) :string)
    ("std:stringLines" (:string) :string-list)
    ("std:stringWords" (:string) :string-list)
    ("std:stringSplit" (:string :string) :string-list)
    ("std:stringJoin" (:string-list :string) :string)
    ("std:stringTrim" (:string) :string)
    ("std:stringStartsWith" (:string :string) :bool)
    ("std:stringEndsWith" (:string :string) :bool)
    ("std:stringToUpper" (:string) :string)
    ("std:stringToLower" (:string) :string)
    ("std:stringContains" (:string :string) :bool)
    ("std:charIsDigit" (:char) :bool)
    ("std:charIsAlpha" (:char) :bool)
    ("std:charIsSpace" (:char) :bool)
    ("std:charToUpper" (:char) :char)
    ("std:charToLower" (:char) :char)
    ("std:charToInt" (:char) :int)
    ("std:charFromInt" (:int) :maybe-char)
    ("std:intParse" (:string) :maybe-int)
    ("std:floatParse" (:string) :maybe-float)
    ("std:floatFloor" (:float) :int)
    ("std:floatCeil" (:float) :int)
    ("std:floatRound" (:float) :int)
    ("std:floatToBits" (:float) :int)
    ("std:bitsToFloat" (:int) :float)
    ("std:seedFromInt" (:int) :seed)
    ("std:seedNext" (:seed) :seed-next)
    ("std:arrayAt" (:array-elements :fin) :raw)
    ("std:arrayModify" (:array-elements :fin :raw) :array)
    ("std:arraySlice" (:nat :array-elements :fin :nat) :maybe-array)
    ("std:uint64ToFin" (:int :nat) :maybe-fin)
    ("std:natToFin" (:nat :nat) :maybe-fin)
    ("std:prefetchArray" (:array-elements :fin) :unit)
    ("std:intMeasure" (:int) :nat)
    ("std:vec16u8Splat" (:int) :vec16u8)
    ("std:vec16u8LaneAt" (:vec16u8 :fin) :int)
    ("std:vec16u8WithLane" (:vec16u8 :fin :int) :vec16u8)
    ("std:vec16u8CmpEq" (:vec16u8 :vec16u8) :mask16)
    ("std:vec16u8CmpLt" (:vec16u8 :vec16u8) :mask16)
    ("std:vec16u8BitAnd" (:vec16u8 :vec16u8) :vec16u8)
    ("std:vec16u8BitOr" (:vec16u8 :vec16u8) :vec16u8)
    ("std:vec16u8BitXor" (:vec16u8 :vec16u8) :vec16u8)
    ("std:vec16u8Select" (:mask16 :vec16u8 :vec16u8) :vec16u8)
    ("std:mask16ToBitmask" (:mask16) :int)
    ("std:mask16Any" (:mask16) :bool)
    ("std:mask16All" (:mask16) :bool)
    ("std:vec4f32Splat" (:float) :vec4f32)
    ("std:vec4f32From4" (:float :float :float :float) :vec4f32)
    ("std:vec4f32LaneAt" (:vec4f32 :fin) :float)
    ("std:vec4f32WithLane" (:vec4f32 :fin :float) :vec4f32)
    ("std:vec4f32Add" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Sub" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Mul" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Div" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Sqrt" (:vec4f32) :vec4f32)
    ("std:vec4f32Abs" (:vec4f32) :vec4f32)
    ("std:vec4f32Neg" (:vec4f32) :vec4f32)
    ("std:vec4f32Min" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Max" (:vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32Fma" (:vec4f32 :vec4f32 :vec4f32) :vec4f32)
    ("std:vec4f32ReduceAdd" (:vec4f32) :float)
    ("std:vec4f32CmpEq" (:vec4f32 :vec4f32) :mask4)
    ("std:vec4f32CmpLt" (:vec4f32 :vec4f32) :mask4)
    ("std:vec4f32CmpLe" (:vec4f32 :vec4f32) :mask4)
    ("std:vec4f32Select" (:mask4 :vec4f32 :vec4f32) :vec4f32)
    ("std:mask4ToBitmask" (:mask4) :int)
    ("std:mask4Any" (:mask4) :bool)
    ("std:mask4All" (:mask4) :bool)
    ("std:vec2f64Splat" (:float) :vec2f64)
    ("std:vec2f64From2" (:float :float) :vec2f64)
    ("std:vec2f64LaneAt" (:vec2f64 :fin) :float)
    ("std:vec2f64WithLane" (:vec2f64 :fin :float) :vec2f64)
    ("std:vec2f64Add" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Sub" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Mul" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Div" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Sqrt" (:vec2f64) :vec2f64)
    ("std:vec2f64Abs" (:vec2f64) :vec2f64)
    ("std:vec2f64Neg" (:vec2f64) :vec2f64)
    ("std:vec2f64Min" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Max" (:vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64Fma" (:vec2f64 :vec2f64 :vec2f64) :vec2f64)
    ("std:vec2f64ReduceAdd" (:vec2f64) :float)
    ("std:vec2f64CmpEq" (:vec2f64 :vec2f64) :mask2)
    ("std:vec2f64CmpLt" (:vec2f64 :vec2f64) :mask2)
    ("std:vec2f64CmpLe" (:vec2f64 :vec2f64) :mask2)
    ("std:vec2f64Select" (:mask2 :vec2f64 :vec2f64) :vec2f64)
    ("std:mask2ToBitmask" (:mask2) :int)
    ("std:mask2Any" (:mask2) :bool)
    ("std:mask2All" (:mask2) :bool)
    ("std:vec4i32Splat" (:int) :vec4i32)
    ("std:vec4i32From4" (:int :int :int :int) :vec4i32)
    ("std:vec4i32LaneAt" (:vec4i32 :fin) :int)
    ("std:vec4i32WithLane" (:vec4i32 :fin :int) :vec4i32)
    ("std:vec4i32Add" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32Sub" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32Mul" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32BitAnd" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32BitOr" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32BitXor" (:vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32CmpEq" (:vec4i32 :vec4i32) :mask4)
    ("std:vec4i32CmpLt" (:vec4i32 :vec4i32) :mask4)
    ("std:vec4i32Select" (:mask4 :vec4i32 :vec4i32) :vec4i32)
    ("std:vec4i32ReduceAdd" (:vec4i32) :int)
    ("std:vec4u32Splat" (:int) :vec4u32)
    ("std:vec4u32From4" (:int :int :int :int) :vec4u32)
    ("std:vec4u32LaneAt" (:vec4u32 :fin) :int)
    ("std:vec4u32WithLane" (:vec4u32 :fin :int) :vec4u32)
    ("std:vec4u32Add" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32Sub" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32Mul" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32BitAnd" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32BitOr" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32BitXor" (:vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32CmpEq" (:vec4u32 :vec4u32) :mask4)
    ("std:vec4u32CmpLt" (:vec4u32 :vec4u32) :mask4)
    ("std:vec4u32Select" (:mask4 :vec4u32 :vec4u32) :vec4u32)
    ("std:vec4u32ReduceAdd" (:vec4u32) :int)))

(defun builtin-numeric-operator-handler (id type-descriptor op)
  (let ((kind (getf type-descriptor :kind))
        (arg-count (if (member op '(:neg :show) :test #'eq) 1 2)))
    (lambda (arguments term)
      (let* ((args (loop for i below arg-count
                         collect (builtin-numeric-argument
                                  arguments i type-descriptor term)))
             (value (oracle-call-primitive id args term)))
        (ecase op
          ((:eq :lt) (oracle-rt-boolean value))
          (:show (make-rt-string :value value))
          ((:add :mul :neg :div :mod)
           (if (eq kind :float)
               (make-rt-float :value value)
               (make-rt-integer :value value))))))))

(defun builtin-bitwise-operator-handler (descriptor)
  (let* ((id (getf descriptor :id))
         (arg-specs (make-list (length (getf descriptor :arg-types))
                               :initial-element :int)))
    (oracle-primitive-bridge-handler id arg-specs :int)))

(defun builtin-conversion-handler (descriptor)
  (let* ((id (getf descriptor :id))
         (op (getf descriptor :op))
         (arg-kind (if (eq op :float-to-float) :float :int))
         (result-kind (if (member op '(:int-to-float :float-to-float) :test #'eq)
                          :float
                          :int)))
    (oracle-primitive-bridge-handler id (list arg-kind) result-kind)))

(defun wrap-runtime-handler-fn (inner)
  (lambda (arguments term exec)
    (declare (ignore exec))
    (funcall inner arguments term)))

(defun initialize-oracle-runtime-handlers ()
  (clrhash *oracle-runtime-handlers*)
  (dolist (descriptor (builtin-core-operator-descriptors))
    (let* ((id (getf descriptor :id))
           (op (getf descriptor :op))
           (type-descriptor
             (and (getf descriptor :type-id)
                  (builtin-numeric-type-descriptor-by-id
                   (getf descriptor :type-id))))
           (handler
             (cond
               ((member op '(:eq :lt :add :mul :neg :div :mod :show) :test #'eq)
                (builtin-numeric-operator-handler id type-descriptor op))
               ((member op *builtin-bitwise-ops* :test #'eq)
                (builtin-bitwise-operator-handler descriptor))
               (t
                (builtin-conversion-handler descriptor)))))
      (setf (gethash id *oracle-runtime-handlers*)
            (make-oracle-handler
             :arity nil
             :fn (wrap-runtime-handler-fn handler)))))
  (dolist (spec *oracle-pure-primitive-bridges*)
    (destructuring-bind (id arg-specs result-kind) spec
      (setf (gethash id *oracle-runtime-handlers*)
            (make-oracle-handler
             :arity nil
             :fn (wrap-runtime-handler-fn
                  (oracle-primitive-bridge-handler
                   id arg-specs result-kind))))))
  (dolist (spec *builtin-oracle-specs*)
    (when (and (eq (oracle-spec-kind spec) :prelude-function)
               (null (gethash (oracle-spec-id spec) *oracle-runtime-handlers*)))
      (let ((id (oracle-spec-id spec)))
        (setf (gethash id *oracle-runtime-handlers*)
              (make-oracle-handler
               :arity nil
               :fn (lambda (arguments term exec)
                     (cl-apply-prelude-oracle-body id arguments term exec))))))))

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

(defun oracle-pr-io-error (err)
  (oracle-rt-io-error (getf err :io-name) (getf err :message)))

(defun oracle-pr-unit-result (err)
  (if err
      (oracle-rt-result-err (oracle-pr-io-error err))
      (oracle-rt-result-ok (oracle-rt-unit-value))))

(defun oracle-rt-open-reader-opened (reader)
  (oracle-rt-choice-result "OpenedReader" 1 (list reader)))

(defun oracle-rt-open-reader-failed (io-error)
  (oracle-rt-choice-result "OpenReaderFailed" 0 (list io-error)))

(defun oracle-rt-open-writer-opened (writer)
  (oracle-rt-choice-result "OpenedWriter" 1 (list writer)))

(defun oracle-rt-open-writer-failed (io-error)
  (oracle-rt-choice-result "OpenWriterFailed" 0 (list io-error)))

(defun oracle-read-line-result (stream)
  (multiple-value-bind (value err) (pr:read-line-from stream)
    (cond
      (err (oracle-rt-readline-failed (oracle-pr-io-error err)))
      ((eq value :eof) (oracle-rt-readline-eof))
      (t (oracle-rt-readline-line value)))))

(defun oracle-open-reader-result (path)
  (multiple-value-bind (stream err) (pr:open-reader path)
    (if err
        (oracle-rt-open-reader-failed (oracle-pr-io-error err))
        (oracle-rt-open-reader-opened (make-rt-reader :stream stream)))))

(defun oracle-open-writer-result (path append-p)
  (multiple-value-bind (stream err) (pr:open-writer path append-p)
    (if err
        (oracle-rt-open-writer-failed (oracle-pr-io-error err))
        (oracle-rt-open-writer-opened (make-rt-writer :stream stream)))))

(defun oracle-close-reader-result (reader)
  (multiple-value-bind (closed err)
      (pr:close-reader-stream (rt-reader-stream reader)
                              (rt-reader-standard-p reader)
                              (rt-reader-closed reader))
    (setf (rt-reader-closed reader) closed)
    (oracle-pr-unit-result err)))

(defun oracle-close-writer-result (writer)
  (multiple-value-bind (closed err)
      (pr:close-writer-stream (rt-writer-stream writer)
                              (rt-writer-standard-p writer)
                              (rt-writer-closed writer))
    (setf (rt-writer-closed writer) closed)
    (oracle-pr-unit-result err)))

(defun oracle-read-all-result (reader)
  (multiple-value-bind (text err)
      (pr:read-all-from (rt-reader-stream reader))
    (if err
        (oracle-rt-result-err (oracle-pr-io-error err))
        (oracle-rt-result-ok (make-rt-string :value text)))))

(defun oracle-read-all-lines-result (reader)
  (multiple-value-bind (lines err)
      (pr:read-all-lines-from (rt-reader-stream reader))
    (if err
        (oracle-rt-result-err (oracle-pr-io-error err))
        (oracle-rt-result-ok (oracle-list-from-strings lines)))))

(defun oracle-write-string-result (text writer)
  (multiple-value-bind (value err)
      (pr:write-string-to text (rt-writer-stream writer) nil)
    (declare (ignore value))
    (oracle-pr-unit-result err)))

(defun oracle-write-line-result (text writer)
  (multiple-value-bind (value err)
      (pr:write-string-to text (rt-writer-stream writer) t)
    (declare (ignore value))
    (oracle-pr-unit-result err)))

(defun oracle-flush-writer-result (writer)
  (multiple-value-bind (value err)
      (pr:flush-stream (rt-writer-stream writer))
    (declare (ignore value))
    (oracle-pr-unit-result err)))

(defun oracle-read-file-result (path)
  (multiple-value-bind (text err) (pr:read-file-string path)
    (if err
        (oracle-rt-result-err (oracle-pr-io-error err))
        (oracle-rt-result-ok (make-rt-string :value text)))))

(defun oracle-write-file-result (path content append-p)
  (multiple-value-bind (value err)
      (pr:write-file-string path content append-p)
    (declare (ignore value))
    (oracle-pr-unit-result err)))

(defun oracle-exists-result (path)
  (multiple-value-bind (exists err) (pr:path-exists-p path)
    (if err
        (oracle-rt-result-err (oracle-pr-io-error err))
        (oracle-rt-result-ok (oracle-rt-boolean exists)))))

(defun oracle-list-dir-result (path)
  (multiple-value-bind (names err) (pr:list-directory-names path)
    (if err
        (oracle-rt-result-err (oracle-pr-io-error err))
        (oracle-rt-result-ok (oracle-list-from-strings names)))))

(defun oracle-get-env-result (name)
  (multiple-value-bind (value ok) (pr:get-env name)
    (if ok
        (oracle-rt-maybe-some (make-rt-string :value value))
        (oracle-rt-maybe-none))))

(defun oracle-current-time-millis ()
  (pr:current-time-millis))

(defun cl-apply-stream-oracle (name arguments term)
  (cond
    ((string= name "std:readerReadLine")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-line-result (rt-reader-stream reader))))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:readerReadAll")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-all-result reader)))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:readerReadAllLines")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-read-all-lines-result reader)))
       (values t
               (make-rt-record
                :slots (list result reader io)))))
    ((string= name "std:readerClose")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((reader (oracle-require-reader (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-close-reader-result reader)))
       (values t
               (make-rt-record :slots (list result io)))))
    ((string= name "std:writerWriteString")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((writer (oracle-require-writer (nth 0 arguments) term))
            (text (oracle-string-argument arguments 1 term))
            (io (oracle-require-io (nth 2 arguments) term))
            (result (oracle-write-string-result text writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:writerWriteLine")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((writer (oracle-require-writer (nth 0 arguments) term))
            (text (oracle-string-argument arguments 1 term))
            (io (oracle-require-io (nth 2 arguments) term))
            (result (oracle-write-line-result text writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:writerFlush")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((writer (oracle-require-writer (nth 0 arguments) term))
            (io (oracle-require-io (nth 1 arguments) term))
            (result (oracle-flush-writer-result writer)))
       (values t
               (make-rt-record
                :slots (list result writer io)))))
    ((string= name "std:writerClose")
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
       (pr:write-and-flush text *error-output* nil)
       (values t (make-rt-record
                  :slots (list (make-rt-record :slots nil) io)))))
    ((string= name "std:osPrintLine")
     (oracle-require-arguments-count arguments 2 term)
     (let ((text (oracle-string-argument arguments 0 term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (pr:write-and-flush text *standard-output* t)
       (values t (make-rt-record
                  :slots (list (make-rt-record :slots nil) io)))))
    ((string= name "std:osPrintLineErr")
     (oracle-require-arguments-count arguments 2 term)
     (let ((text (oracle-string-argument arguments 0 term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (pr:write-and-flush text *error-output* t)
       (values t (make-rt-record
                  :slots (list (make-rt-record :slots nil) io)))))
    (t
     (values nil nil))))

(defun cl-apply-mut-array-oracle (name arguments term exec)
  (cond
    ((string= name "std:mutArrayNew")
     (oracle-require-arguments-count arguments 2 term)
     (let ((n (oracle-nat-value (nth 0 arguments) term))
           (init (nth 1 arguments)))
       (values t (make-rt-mut-array
                  :data (make-array n :initial-element init)))))
    ((string= name "std:mutArrayThaw")
     (oracle-require-arguments-count arguments 1 term)
     (let ((arr (oracle-require-array (nth 0 arguments) term)))
       (values t (make-rt-mut-array
                  :data (copy-seq (rt-array-elements arr))))))
    ((string= name "std:mutArrayFreeze")
     (oracle-require-arguments-count arguments 1 term)
     (let ((marr (oracle-require-mut-array (nth 0 arguments) term)))
       (values t (make-rt-array :elements (rt-mut-array-data marr)))))
    ((string= name "std:mutArrayDispose")
     (oracle-require-arguments-count arguments 1 term)
     (let ((marr (oracle-require-mut-array (nth 0 arguments) term)))
       (cl-release-runtime-value marr exec)
       (values t (make-rt-record :slots nil))))
    ((string= name "std:mutArrayGet")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((marr (oracle-require-mut-array (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (data (rt-mut-array-data marr)))
       (unless (and (>= idx 0) (< idx (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "array index is out of bounds"
                               :term term :value idx))
       (values t (make-rt-record :slots (list (aref data idx) marr)))))
    ((string= name "std:mutArraySet")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((marr (oracle-require-mut-array (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (val (nth 2 arguments))
            (data (rt-mut-array-data marr)))
       (unless (and (>= idx 0) (< idx (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "array index is out of bounds"
                               :term term :value idx))
       (setf (aref data idx) val)
       (values t marr)))
    ((string= name "std:mutArraySwap")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((marr (oracle-require-mut-array (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (val (nth 2 arguments))
            (data (rt-mut-array-data marr)))
       (unless (and (>= idx 0) (< idx (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "array index is out of bounds"
                               :term term :value idx))
       (let ((old (aref data idx)))
         (setf (aref data idx) val)
         (values t (make-rt-record :slots (list old marr))))))
    ((string= name "std:mutArrayCopyFromArray")
     (oracle-require-arguments-count arguments 5 term)
     (let* ((dst (oracle-require-mut-array (nth 0 arguments) term))
            (dst-off (oracle-nat-value (nth 1 arguments) term))
            (src (oracle-require-array (nth 2 arguments) term))
            (src-off (oracle-nat-value (nth 3 arguments) term))
            (len (oracle-nat-value (nth 4 arguments) term))
            (dst-data (rt-mut-array-data dst))
            (src-data (rt-array-elements src))
            (ok (and (<= (+ dst-off len) (length dst-data))
                     (<= (+ src-off len) (length src-data)))))
       (when ok
         (replace dst-data src-data
                  :start1 dst-off :end1 (+ dst-off len)
                  :start2 src-off :end2 (+ src-off len)))
       (values t (make-rt-record :slots (list (oracle-rt-boolean ok) dst)))))
    ((string= name "std:mutArrayCopyFromSlice")
     (oracle-require-arguments-count arguments 5 term)
     (let* ((dst (oracle-require-mut-array (nth 0 arguments) term))
            (dst-off (oracle-nat-value (nth 1 arguments) term))
            (src (oracle-require-read-slice (nth 2 arguments) term))
            (src-off (oracle-nat-value (nth 3 arguments) term))
            (len (oracle-nat-value (nth 4 arguments) term))
            (dst-data (rt-mut-array-data dst))
            (src-data (rt-read-slice-data src))
            (ok (and (<= (+ dst-off len) (length dst-data))
                     (<= (+ src-off len) (length src-data)))))
       (when ok
         (replace dst-data src-data
                  :start1 dst-off :end1 (+ dst-off len)
                  :start2 src-off :end2 (+ src-off len)))
       (values t (make-rt-record :slots (list (oracle-rt-boolean ok) dst)))))
    ((string= name "std:readSliceAt")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((slice (oracle-require-read-slice (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (data (rt-read-slice-data slice)))
       (unless (and (>= idx 0) (< idx (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "array index is out of bounds"
                               :term term :value idx))
       (values t (aref data idx))))
    ((string= name "std:prefetchRead")
     (oracle-require-arguments-count arguments 2 term)
     (oracle-require-read-slice (nth 0 arguments) term)
     (oracle-fin-index (nth 1 arguments) term)
     (values t (make-rt-record :slots nil)))
    ((string= name "std:mutArrayWithReadView")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((marr (oracle-require-mut-array (nth 0 arguments) term))
            (fn (nth 1 arguments))
            (slice (make-rt-read-slice :data (rt-mut-array-data marr)))
            (call-term (make-erased-app
                        :function (make-erased-runtime-value :value fn)
                        :arguments (list (make-erased-runtime-value :value slice))))
            (program (and exec
                          (runtime-exec-context exec)
                          (runtime-context-program (runtime-exec-context exec))))
            (result (eval-erased-term-in-scheduler
                     call-term program nil exec
                     "std:mutArrayWithReadView"
                     (if (span-p term) term nil))))
       (values t (make-rt-record :slots (list result marr)))))
    ((string= name "std:mutArrayWithReadViewIO")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((marr (oracle-require-mut-array (nth 0 arguments) term))
            (fn (nth 1 arguments))
            (io (oracle-require-io (nth 2 arguments) term))
            (slice (make-rt-read-slice :data (rt-mut-array-data marr)))
            (call-term (make-erased-app
                        :function (make-erased-runtime-value :value fn)
                        :arguments (list (make-erased-runtime-value :value slice)
                                         (make-erased-runtime-value :value io))))
            (program (and exec
                          (runtime-exec-context exec)
                          (runtime-context-program (runtime-exec-context exec))))
            (cb-res (eval-erased-term-in-scheduler
                     call-term program nil exec
                     "std:mutArrayWithReadViewIO"
                     (if (span-p term) term nil))))
       (unless (and (rt-record-p cb-res)
                    (= 2 (length (rt-record-slots cb-res))))
         (signal-runtime-error
          :invalid-argument
          "mutArrayWithReadViewIO callback must return a { result, io } record"
          :term term :value cb-res))
       (let ((slots (rt-record-slots cb-res)))
         (values t (make-rt-record :slots (list (first slots) marr (second slots)))))))
    ((string= name "std:vec16u8FromArray")
     (oracle-require-arguments-count arguments 1 term)
     (let* ((arr (oracle-require-array (nth 0 arguments) term))
            (elems (rt-array-elements arr)))
       (unless (= (length elems) 16)
         (signal-runtime-error :invalid-argument
                               "vec16u8FromArray requires an Array of length 16"
                               :term term :value arr))
       (let ((lanes (make-array 16)))
         (dotimes (i 16)
           (let ((el (aref elems i)))
             (unless (rt-integer-p el)
               (signal-runtime-error :invalid-argument
                                     "vec16u8FromArray requires UInt8 elements"
                                     :term term :value el))
             (setf (svref lanes i) (logand (rt-integer-value el) #xFF))))
         (values t (make-rt-simd :kind :vec16u8 :lanes lanes)))))
    ((string= name "std:vec16u8LoadRead")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((slice (oracle-require-read-slice (nth 0 arguments) term))
            (off (oracle-nat-value (nth 1 arguments) term))
            (data (rt-read-slice-data slice)))
       (if (<= (+ off 16) (length data))
           (let ((lanes (make-array 16)))
             (dotimes (i 16)
               (let ((el (aref data (+ off i))))
                 (unless (rt-integer-p el)
                   (signal-runtime-error :invalid-argument
                                         "vec16u8LoadRead requires UInt8 elements"
                                         :term term :value el))
                 (setf (svref lanes i) (logand (rt-integer-value el) #xFF))))
             (values t (oracle-rt-maybe-some
                        (make-rt-simd :kind :vec16u8 :lanes lanes))))
           (values t (oracle-rt-maybe-none)))))
    (t
     (values nil nil))))

(defun cl-apply-atomic-oracle (name arguments term)
  (cond
    ((string= name "std:atomicBoolNew")
     (oracle-require-arguments-count arguments 2 term)
     (let ((init (oracle-condition-boolean (nth 0 arguments) :term term))
           (io (oracle-require-io (nth 1 arguments) term)))
       (values t (make-rt-record
                  :slots (list (make-rt-atomic-bool :value (not (null init)))
                               io)))))
    ((string= name "std:atomicBoolLoad")
     (oracle-require-arguments-count arguments 3 term)
     (let ((cell (oracle-require-atomic-bool (nth 0 arguments) term))
           (io (oracle-require-io (nth 2 arguments) term)))
       (oracle-require-memory-order (nth 1 arguments) term)
       (values t (make-rt-record
                  :slots (list (oracle-rt-boolean (rt-atomic-bool-value cell))
                               io)))))
    ((string= name "std:atomicBoolStore")
     (oracle-require-arguments-count arguments 4 term)
     (let ((cell (oracle-require-atomic-bool (nth 0 arguments) term))
           (val (oracle-condition-boolean (nth 1 arguments) :term term))
           (io (oracle-require-io (nth 3 arguments) term)))
       (oracle-require-memory-order (nth 2 arguments) term)
       (setf (rt-atomic-bool-value cell) (not (null val)))
       (values t io)))
    ((string= name "std:atomicBoolCompareExchange")
     (oracle-require-arguments-count arguments 5 term)
     (let* ((cell (oracle-require-atomic-bool (nth 0 arguments) term))
            (expected (not (null (oracle-condition-boolean (nth 1 arguments) :term term))))
            (desired (not (null (oracle-condition-boolean (nth 2 arguments) :term term))))
            (io (oracle-require-io (nth 4 arguments) term)))
       (oracle-require-memory-order (nth 3 arguments) term)
       (let* ((current (not (null (rt-atomic-bool-value cell))))
              (ok (eq current expected)))
         (when ok
           (setf (rt-atomic-bool-value cell) desired))
         (values t (make-rt-record
                    :slots (list (oracle-rt-boolean ok)
                                 (oracle-rt-boolean current)
                                 io))))))
    ((string= name "std:atomicU64New")
     (oracle-require-arguments-count arguments 2 term)
     (let ((init (logand (oracle-int-argument arguments 0 term)
                         #xFFFFFFFFFFFFFFFF))
           (io (oracle-require-io (nth 1 arguments) term)))
       (values t (make-rt-record
                  :slots (list (make-rt-atomic-u64 :value init)
                               io)))))
    ((string= name "std:atomicU64Load")
     (oracle-require-arguments-count arguments 3 term)
     (let ((cell (oracle-require-atomic-u64 (nth 0 arguments) term))
           (io (oracle-require-io (nth 2 arguments) term)))
       (oracle-require-memory-order (nth 1 arguments) term)
       (values t (make-rt-record
                  :slots (list (make-rt-integer :value (rt-atomic-u64-value cell))
                               io)))))
    ((string= name "std:atomicU64Store")
     (oracle-require-arguments-count arguments 4 term)
     (let ((cell (oracle-require-atomic-u64 (nth 0 arguments) term))
           (val (logand (oracle-int-argument arguments 1 term)
                        #xFFFFFFFFFFFFFFFF))
           (io (oracle-require-io (nth 3 arguments) term)))
       (oracle-require-memory-order (nth 2 arguments) term)
       (setf (rt-atomic-u64-value cell) val)
       (values t io)))
    ((string= name "std:atomicU64FetchAdd")
     (oracle-require-arguments-count arguments 4 term)
     (let* ((cell (oracle-require-atomic-u64 (nth 0 arguments) term))
            (delta (logand (oracle-int-argument arguments 1 term)
                           #xFFFFFFFFFFFFFFFF))
            (io (oracle-require-io (nth 3 arguments) term)))
       (oracle-require-memory-order (nth 2 arguments) term)
       (let ((prev (rt-atomic-u64-value cell)))
         (setf (rt-atomic-u64-value cell)
               (logand (+ prev delta) #xFFFFFFFFFFFFFFFF))
         (values t (make-rt-record
                    :slots (list (make-rt-integer :value prev) io))))))
    ((string= name "std:atomicU64FetchSub")
     (oracle-require-arguments-count arguments 4 term)
     (let* ((cell (oracle-require-atomic-u64 (nth 0 arguments) term))
            (delta (logand (oracle-int-argument arguments 1 term)
                           #xFFFFFFFFFFFFFFFF))
            (io (oracle-require-io (nth 3 arguments) term)))
       (oracle-require-memory-order (nth 2 arguments) term)
       (let ((prev (rt-atomic-u64-value cell)))
         (setf (rt-atomic-u64-value cell)
               (logand (- prev delta) #xFFFFFFFFFFFFFFFF))
         (values t (make-rt-record
                    :slots (list (make-rt-integer :value prev) io))))))
    ((string= name "std:atomicU64CompareExchange")
     (oracle-require-arguments-count arguments 5 term)
     (let* ((cell (oracle-require-atomic-u64 (nth 0 arguments) term))
            (expected (logand (oracle-int-argument arguments 1 term)
                              #xFFFFFFFFFFFFFFFF))
            (desired (logand (oracle-int-argument arguments 2 term)
                             #xFFFFFFFFFFFFFFFF))
            (io (oracle-require-io (nth 4 arguments) term)))
       (oracle-require-memory-order (nth 3 arguments) term)
       (let* ((current (rt-atomic-u64-value cell))
              (ok (= current expected)))
         (when ok
           (setf (rt-atomic-u64-value cell) desired))
         (values t (make-rt-record
                    :slots (list (oracle-rt-boolean ok)
                                 (make-rt-integer :value current)
                                 io))))))
    (t
     (values nil nil))))

(defun oracle-call-closure-in-scheduler (fn args name term exec)
  (let ((call-term (make-erased-app
                    :function (make-erased-runtime-value :value fn)
                    :arguments (mapcar (lambda (arg)
                                         (make-erased-runtime-value :value arg))
                                       args)))
        (program (and exec
                      (runtime-exec-context exec)
                      (runtime-context-program (runtime-exec-context exec)))))
    (eval-erased-term-in-scheduler
     call-term program nil exec name
     (if (span-p term) term nil))))

(defun cl-apply-par-oracle (name arguments term exec)
  (cond
    ((string= name "std:mutSliceGet")
     (oracle-require-arguments-count arguments 2 term)
     (let* ((slice (oracle-require-mut-slice (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (offset (rt-mut-slice-offset slice))
            (len (rt-mut-slice-len slice))
            (data (rt-mut-slice-data slice)))
       (unless (and (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "slice index is out of bounds"
                               :term term :value idx))
       (values t (make-rt-record :slots (list (aref data (+ offset idx)) slice)))))
    ((string= name "std:mutSliceSet")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((slice (oracle-require-mut-slice (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (val (nth 2 arguments))
            (offset (rt-mut-slice-offset slice))
            (len (rt-mut-slice-len slice))
            (data (rt-mut-slice-data slice)))
       (unless (and (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "slice index is out of bounds"
                               :term term :value idx))
       (setf (aref data (+ offset idx)) val)
       (values t slice)))
    ((string= name "std:mutSliceSwap")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((slice (oracle-require-mut-slice (nth 0 arguments) term))
            (idx (oracle-fin-index (nth 1 arguments) term))
            (val (nth 2 arguments))
            (offset (rt-mut-slice-offset slice))
            (len (rt-mut-slice-len slice))
            (data (rt-mut-slice-data slice)))
       (unless (and (>= idx 0) (< idx len) (< (+ offset idx) (length data)))
         (signal-runtime-error :array-index-out-of-range
                               "slice index is out of bounds"
                               :term term :value idx))
       (let ((old (aref data (+ offset idx))))
         (setf (aref data (+ offset idx)) val)
         (values t (make-rt-record :slots (list old slice))))))
    ((string= name "std:parJoin")
     (oracle-require-arguments-count arguments 3 term)
     (let* ((left-fn (nth 0 arguments))
            (right-fn (nth 1 arguments))
            (io (oracle-require-io (nth 2 arguments) term))
            (left-val (oracle-call-closure-in-scheduler
                       left-fn nil "std:parJoin" term exec))
            (right-val (oracle-call-closure-in-scheduler
                        right-fn nil "std:parJoin" term exec)))
       (values t (make-rt-record :slots (list left-val right-val io)))))
    ((string= name "std:parSplit")
     (oracle-require-arguments-count arguments 6 term)
     (let* ((n (oracle-nat-value (nth 0 arguments) term))
            (m (oracle-nat-value (nth 1 arguments) term))
            (marr (oracle-require-mut-array (nth 2 arguments) term))
            (left-fn (nth 3 arguments))
            (right-fn (nth 4 arguments))
            (io (oracle-require-io (nth 5 arguments) term))
            (data (rt-mut-array-data marr)))
       (unless (= (+ n m) (length data))
         (signal-runtime-error :invalid-argument
                               "parSplit lengths do not match MutArray length"
                               :term term :value (+ n m)))
       (let* ((slice1 (make-rt-mut-slice :data data :offset 0 :len n))
              (slice2 (make-rt-mut-slice :data data :offset n :len m))
              (rec1 (oracle-call-closure-in-scheduler
                     left-fn (list slice1) "std:parSplit" term exec))
              (rec2 (oracle-call-closure-in-scheduler
                     right-fn (list slice2) "std:parSplit" term exec)))
         (unless (and (rt-record-p rec1)
                      (= 2 (length (rt-record-slots rec1))))
           (signal-runtime-error
            :invalid-argument
            "parSplit left callback must return a { result, slice } record"
            :term term :value rec1))
         (unless (and (rt-record-p rec2)
                      (= 2 (length (rt-record-slots rec2))))
           (signal-runtime-error
            :invalid-argument
            "parSplit right callback must return a { result, slice } record"
            :term term :value rec2))
         (values t (make-rt-record
                    :slots (list marr
                                 (first (rt-record-slots rec1))
                                 (first (rt-record-slots rec2))
                                 io))))))
    ((string= name "std:parForBlocks")
     (oracle-require-arguments-count arguments 4 term)
     (let* ((num-blocks (oracle-nat-value (nth 0 arguments) term))
            (init-fn (nth 1 arguments))
            (step-fn (nth 2 arguments))
            (io (oracle-require-io (nth 3 arguments) term))
            (nil-val (make-rt-constructor
                      :tag 1 :name "Nil" :unique-id nil :slots nil)))
       (if (zerop num-blocks)
           (values t (make-rt-record :slots (list nil-val io)))
           (let ((acc (oracle-call-closure-in-scheduler
                       init-fn nil "std:parForBlocks" term exec)))
             (dotimes (i num-blocks)
               (setf acc (oracle-call-closure-in-scheduler
                          step-fn (list acc (make-rt-fin-value i))
                          "std:parForBlocks" term exec)))
             (let ((workers (make-rt-constructor
                             :tag 0 :name "Cons" :unique-id nil
                             :slots (list acc nil-val))))
               (values t (make-rt-record :slots (list workers io))))))))
    (t
     (values nil nil))))

(defun cl-apply-prelude-oracle-body (name arguments term exec)
  (let ((exec exec)
        (term term))
    (multiple-value-bind (handled result)
        (cl-apply-stream-oracle name arguments term)
      (when handled
        (return-from cl-apply-prelude-oracle-body result)))
    (multiple-value-bind (handled result)
        (cl-apply-mut-array-oracle name arguments term exec)
      (when handled
        (return-from cl-apply-prelude-oracle-body result)))
    (multiple-value-bind (handled result)
        (cl-apply-atomic-oracle name arguments term)
      (when handled
        (return-from cl-apply-prelude-oracle-body result)))
    (multiple-value-bind (handled result)
        (cl-apply-par-oracle name arguments term exec)
      (when handled
        (return-from cl-apply-prelude-oracle-body result)))
    (cond
      ((string= name "std:decPositive")
       (oracle-require-arguments-count arguments 1 term)
       (let ((value (oracle-int-argument arguments 0 term)))
         (if (plusp value)
             (oracle-rt-choice-result
              "Yes" 1 (list (make-rt-record :slots nil)))
             (oracle-rt-choice-result
              "No" 0 (list (make-rt-record :slots nil))))))
      ((string= name "std:intMeasureStep")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-record :slots nil))
      ((string= name "std:osPrint")
       (oracle-require-arguments-count arguments 2 term)
       (let ((string (oracle-string-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term)))
         (pr:write-and-flush string *standard-output* nil)
         (make-rt-record
          :slots (list (make-rt-record :slots nil) io))))
      ((string= name "std:osReadLine")
       (oracle-require-arguments-count arguments 1 term)
       (let ((io (oracle-require-io (nth 0 arguments) term)))
         (make-rt-record
          :slots (list (oracle-read-line-result *standard-input*) io))))
      ((string= name "std:osRandomInt")
       (oracle-require-arguments-count arguments 3 term)
       (let* ((lo (oracle-int-argument arguments 0 term))
              (hi (oracle-int-argument arguments 1 term))
              (io (oracle-require-io (nth 2 arguments) term))
              (random-state (if (runtime-exec-session exec)
                                (runtime-session-random-state
                                 (runtime-exec-session exec))
                                *random-state*)))
         (multiple-value-bind (value err)
             (pr:random-int-in-range lo hi random-state)
           (make-rt-record
            :slots (list (make-rt-integer
                          :value (oracle-pr-runtime-result value err term))
                         io)))))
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
       (let ((world (oracle-require-handle (nth 0 arguments)
                                           :running term))
             (io (oracle-require-io (nth 1 arguments) term)))
         (declare (ignore io world))
         (oracle-next-osworld-handle :done 0 exec)))
      ((string= name "std:osExitWithCode")
       (oracle-require-arguments-count arguments 3 term)
       (let ((world (oracle-require-handle (nth 0 arguments)
                                           :running term))
             (code (oracle-int-argument arguments 1 term))
             (io (oracle-require-io (nth 2 arguments) term)))
         (declare (ignore io world))
         (oracle-pr-runtime-result code (pr:exit-code-error :exit code) term)
         (oracle-next-osworld-handle :done code exec)))
      ((string= name "std:osExitFailure")
       (oracle-require-arguments-count arguments 3 term)
       (let ((world (oracle-require-handle (nth 0 arguments)
                                           :running term))
             (code (oracle-int-argument arguments 1 term))
             (io (oracle-require-io (nth 2 arguments) term)))
         (declare (ignore io world))
         (oracle-pr-runtime-result
          code (pr:exit-code-error :exit-failure code) term)
         (oracle-next-osworld-handle :done code exec)))
      ((string= name "std:arrayFromVect")
       (oracle-require-arguments-count arguments 1 term)
       (make-rt-array
        :elements (oracle-vect-elements (nth 0 arguments) term)))
      ((string= name "std:arrayToVect")
       (oracle-require-arguments-count arguments 1 term)
       (let* ((array (oracle-require-array (nth 0 arguments) term)))
         (oracle-rt-vect (rt-array-elements array))))
      ((string= name "std:spawn")
       (oracle-require-arguments-count arguments 3 term)
       (let ((initial-state (nth 0 arguments))
             (handler (nth 1 arguments))
             (io (oracle-require-io (nth 2 arguments) term))
             (current-task (and exec (runtime-exec-current-task exec))))
         (declare (ignore io))
         (runtime-spawn-actor
          initial-state handler (runtime-exec-session exec)
          (if (span-p term) term nil)
          (and current-task
               (runtime-task-current-module current-task)))))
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
       (let* ((sender (oracle-require-sender (nth 0 arguments) term))
              (message (nth 1 arguments))
              (io (oracle-require-io (nth 2 arguments) term)))
         (runtime-channel-send-message
          (runtime-current-scheduler exec) sender message io
          (and exec (runtime-exec-current-task exec)))))
      ((string= name "std:channelRecv")
       (oracle-require-arguments-count arguments 2 term)
       (let* ((receiver (oracle-require-receiver (nth 0 arguments) term))
              (io (oracle-require-io (nth 1 arguments) term)))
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
    ((and (rt-nat-p left) (rt-nat-p right))
     (= (rt-nat-value left) (rt-nat-value right)))
    ((and (rt-fin-p left) (rt-fin-p right))
     (= (rt-fin-value left) (rt-fin-value right)))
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
    ((and (rt-simd-p left) (rt-simd-p right))
     (and (eq (rt-simd-kind left) (rt-simd-kind right))
          (let ((l (rt-simd-lanes left))
                (r (rt-simd-lanes right)))
            (and (= (length l) (length r))
                 (loop for i below (length l)
                       always (= (svref l i) (svref r i)))))))
    ((and (rt-mask-p left) (rt-mask-p right))
     (and (= (rt-mask-width left) (rt-mask-width right))
          (= (rt-mask-bits left) (rt-mask-bits right))))
    ((and (rt-atomic-bool-p left) (rt-atomic-bool-p right))
     (eq left right))
    ((and (rt-atomic-u64-p left) (rt-atomic-u64-p right))
     (eq left right))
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
  (loop for td in *builtin-numeric-types*
        for desc = (getf td :ffi-descriptor)
        when (and desc (eq (getf td :kind) :integer))
          collect (cons desc (cons (getf td :bits) (getf td :signed)))))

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
