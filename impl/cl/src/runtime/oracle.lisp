(in-package #:castam)

(defvar *program-arguments* nil)
(defvar *os-world-counter* 0)

(define-condition runtime-error (error)
  ((code :initarg :code :reader runtime-error-code)
   (message :initarg :message :reader runtime-error-message)
   (span :initarg :span :initform nil :reader runtime-error-span)
   (term :initarg :term :initform nil :reader runtime-error-term)
   (value :initarg :value :initform nil :reader runtime-error-value))
  (:report (lambda (condition stream)
             (format stream "Runtime error (~A): ~A"
                     (runtime-error-code condition)
                     (runtime-error-message condition)))))

(defun signal-runtime-error (code message &key span term value)
  (error 'runtime-error
         :code code
         :message message
         :span span
         :term term
         :value value))

(defun oracle-literal-value (literal)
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
      (:boolean
       (unless (or (eq value t) (eq value nil))
         (signal-runtime-error :invalid-erased-term
                               "boolean literal is malformed"
                               :span (erased-literal-span literal)
                               :term literal))
       (make-rt-boolean :value value))
      (otherwise
       (signal-runtime-error :invalid-erased-term
                             (format nil "unknown literal kind ~S" kind)
                             :span (erased-literal-span literal)
                             :term literal)))))

(defun oracle-condition-boolean (value &key span term)
  (cond
    ((rt-boolean-p value)
     (rt-boolean-value value))
    ((rt-constructor-p value)
     (let ((unique-id (rt-constructor-unique-id value)))
       (cond
         ((equal unique-id *true-constructor-unique-id*) t)
         ((equal unique-id *false-constructor-unique-id*) nil)
         (t (signal-runtime-error
             :not-a-boolean
             "conditional expression requires a standard Boolean value"
             :span span
             :term term
             :value value)))))
    (t
     (signal-runtime-error :not-a-boolean
                           "conditional expression requires a Boolean value"
                           :span span
                           :term term
                           :value value))))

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

(defun oracle-format-value (value)
  (typecase value
    (rt-integer
     (format nil "~D" (rt-integer-value value)))
    (rt-float
     (let ((*read-default-float-format* 'double-float))
       (format nil "~F" (rt-float-value value))))
    (rt-string
     (oracle-format-string (rt-string-value value)))
    (rt-boolean
     (if (rt-boolean-value value)
         *true-constructor-name*
         *false-constructor-name*))
    (rt-record
     (format nil "{~{~A~^, ~}}"
             (mapcar #'oracle-format-value (rt-record-slots value))))
    (rt-constructor
     (let ((unique-id (rt-constructor-unique-id value))
           (name (rt-constructor-name value))
           (slots (rt-constructor-slots value)))
       (cond
         ((equal unique-id *true-constructor-unique-id*)
          *true-constructor-name*)
         ((equal unique-id *false-constructor-unique-id*)
          *false-constructor-name*)
         ((null slots) name)
         (t (format nil "~A(~{~A~^, ~})"
                    name
                    (mapcar #'oracle-format-value slots))))))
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
    (t
     (signal-runtime-error :invalid-runtime-value
                           "cannot format unknown runtime value"
                           :value value))))

(defparameter *oracle-primitive-arities*
  '(("std:eqInt" . 2)
    ("std:ltInt" . 2)
    ("std:addInt" . 2)
    ("std:mulInt" . 2)
    ("std:negInt" . 1)
    ("std:divInt" . 2)
    ("std:eqFloat" . 2)
    ("std:ltFloat" . 2)
    ("std:addFloat" . 2)
    ("std:mulFloat" . 2)
    ("std:negFloat" . 1)
    ("std:divFloat" . 2)
    ("std:floatFromInt" . 1)
    ("std:eqString" . 2)
    ("std:ltString" . 2)
    ("std:concatString" . 2)
    ("std:eqBool" . 2)
    ("std:os.print" . 2)
    ("std:os.readLine" . 1)
    ("std:os.randomInt" . 3)
    ("std:os.start" . 1)
    ("std:os.exit" . 2)
    ("std:os.exitFailure" . 3)))

(defun lookup-oracle-primitive (id)
  (let ((entry (assoc id *oracle-primitive-arities* :test #'string=)))
    (when entry
      (make-rt-primitive :name id :arity (cdr entry)))))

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
      ((rt-boolean-p value)
       (rt-boolean-value value))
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
  (if value
      (make-rt-constructor
       :tag *true-constructor-unique-id*
       :name *true-constructor-name*
       :unique-id *true-constructor-unique-id*
       :slots nil)
      (make-rt-constructor
       :tag *false-constructor-unique-id*
       :name *false-constructor-name*
       :unique-id *false-constructor-unique-id*
       :slots nil)))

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

(defun oracle-next-osworld-handle (state &optional exit-code)
  (make-rt-handle
   :token (format nil "os-world-~D" (incf *os-world-counter*))
   :representation :os-world
   :state state
   :exit-code exit-code))

(defun oracle-os-argument (arguments index term)
  (let ((value (nth index arguments)))
    (cond
      ((rt-io-witness-p value) value)
      ((rt-integer-p value) (rt-integer-value value))
      ((rt-string-p value) (rt-string-value value))
      (t value))))

(defun apply-oracle-primitive (primitive arguments term)
  (let ((name (rt-primitive-name primitive))
        (arity (rt-primitive-arity primitive)))
    (unless (= arity (length arguments))
      (signal-runtime-error
       :arity-mismatch
       (format nil "oracle primitive ~A expects ~D argument~:P, got ~D"
               name arity (length arguments))
       :term term))
    (cond
      ((string= name "std:eqInt")
       (oracle-rt-boolean
        (= (oracle-int-argument arguments 0 term)
           (oracle-int-argument arguments 1 term))))
      ((string= name "std:ltInt")
       (oracle-rt-boolean
        (< (oracle-int-argument arguments 0 term)
           (oracle-int-argument arguments 1 term))))
      ((string= name "std:addInt")
       (make-rt-integer
        :value (+ (oracle-int-argument arguments 0 term)
                  (oracle-int-argument arguments 1 term))))
      ((string= name "std:mulInt")
       (make-rt-integer
        :value (* (oracle-int-argument arguments 0 term)
                  (oracle-int-argument arguments 1 term))))
      ((string= name "std:negInt")
       (make-rt-integer
        :value (- (oracle-int-argument arguments 0 term))))
      ((string= name "std:divInt")
       (let ((left (oracle-int-argument arguments 0 term))
             (right (oracle-int-argument arguments 1 term)))
         (when (zerop right)
           (signal-runtime-error :division-by-zero
                                 "integer division by zero"
                                 :term term))
         (make-rt-integer :value (truncate left right))))
      ((string= name "std:eqFloat")
       (oracle-rt-boolean
        (= (oracle-float-argument arguments 0 term)
           (oracle-float-argument arguments 1 term))))
      ((string= name "std:ltFloat")
       (oracle-rt-boolean
        (< (oracle-float-argument arguments 0 term)
           (oracle-float-argument arguments 1 term))))
      ((string= name "std:addFloat")
       (make-rt-float
        :value (+ (oracle-float-argument arguments 0 term)
                  (oracle-float-argument arguments 1 term))))
      ((string= name "std:mulFloat")
       (make-rt-float
        :value (* (oracle-float-argument arguments 0 term)
                  (oracle-float-argument arguments 1 term))))
      ((string= name "std:negFloat")
       (make-rt-float
        :value (- (oracle-float-argument arguments 0 term))))
      ((string= name "std:divFloat")
       (let ((left (oracle-float-argument arguments 0 term))
             (right (oracle-float-argument arguments 1 term)))
         (when (zerop right)
           (signal-runtime-error :division-by-zero
                                 "float division by zero"
                                 :term term))
         (make-rt-float :value (/ left right))))
      ((string= name "std:floatFromInt")
       (make-rt-float
        :value (coerce (oracle-int-argument arguments 0 term)
                       'double-float)))
      ((string= name "std:eqString")
       (oracle-rt-boolean
        (string= (oracle-string-argument arguments 0 term)
                 (oracle-string-argument arguments 1 term))))
      ((string= name "std:ltString")
       (oracle-rt-boolean
        (string< (oracle-string-argument arguments 0 term)
                 (oracle-string-argument arguments 1 term))))
      ((string= name "std:concatString")
       (make-rt-string
        :value (concatenate
                'string
                (oracle-string-argument arguments 0 term)
                (oracle-string-argument arguments 1 term))))
      ((string= name "std:eqBool")
       (oracle-rt-boolean
        (eq (oracle-bool-argument arguments 0 term)
            (oracle-bool-argument arguments 1 term))))
      ((string= name "std:os.print")
       (oracle-require-arguments-count arguments 2 term)
       (let ((string (oracle-string-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term)))
         (write-string string *standard-output*)
         (finish-output *standard-output*)
         io))
      ((string= name "std:os.readLine")
       (oracle-require-arguments-count arguments 1 term)
       (let ((io (oracle-require-io (nth 0 arguments) term)))
         (make-rt-record
          :slots (list (make-rt-string
                        :value (or (read-line *standard-input* nil "")
                                   ""))
                       io))))
      ((string= name "std:os.randomInt")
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
                        :value (+ lo (random (1+ (- hi lo)))))
                       io))))
      ((string= name "std:os.start")
       (oracle-require-arguments-count arguments 1 term)
       (let ((world (oracle-require-handle (nth 0 arguments) :ready term)))
         (declare (ignore world))
         (make-rt-record
          :slots (list (oracle-next-osworld-handle :running)
                       (make-rt-io-witness)
                       (oracle-list-from-strings *program-arguments*)))))
      ((string= name "std:os.exit")
       (oracle-require-arguments-count arguments 2 term)
       (let ((io (oracle-require-io (nth 0 arguments) term))
             (world (oracle-require-handle (nth 1 arguments)
                                           :running term)))
         (declare (ignore io world))
         (oracle-next-osworld-handle :done 0)))
      ((string= name "std:os.exitFailure")
       (oracle-require-arguments-count arguments 3 term)
       (let ((code (oracle-int-argument arguments 0 term))
             (io (oracle-require-io (nth 1 arguments) term))
             (world (oracle-require-handle (nth 2 arguments)
                                           :running term)))
         (declare (ignore io world))
         (oracle-next-osworld-handle :done code)))
      (t
       (signal-runtime-error :unknown-global
                             (format nil "unknown oracle primitive ~S" name)
                             :term term)))))

(defun oracle-primitive-equal (left right)
  (cond
    ((and (rt-integer-p left) (rt-integer-p right))
     (= (rt-integer-value left) (rt-integer-value right)))
    ((and (rt-float-p left) (rt-float-p right))
     (= (rt-float-value left) (rt-float-value right)))
    ((and (rt-string-p left) (rt-string-p right))
     (string= (rt-string-value left) (rt-string-value right)))
    ((and (rt-boolean-p left) (rt-boolean-p right))
     (eq (rt-boolean-value left) (rt-boolean-value right)))
    ((and (rt-record-p left) (rt-record-p right))
     (let ((left-slots (rt-record-slots left))
           (right-slots (rt-record-slots right)))
       (and (= (length left-slots) (length right-slots))
            (every #'oracle-primitive-equal left-slots right-slots))))
    ((and (rt-io-witness-p left) (rt-io-witness-p right))
     t)
    ((and (rt-handle-p left) (rt-handle-p right))
     (equal (rt-handle-token left) (rt-handle-token right)))
    (t nil)))

(defun foreign-descriptor-coerce-argument (value descriptor term)
  (cond
    ((string= descriptor "f64")
     (make-rt-float
      :value (coerce (oracle-int-like-or-float value term) 'double-float)))
    ((string= descriptor "i64")
     (make-rt-integer
      :value (if (rt-integer-p value)
                 (rt-integer-value value)
                 (signal-runtime-error :invalid-argument
                                       "expected integer argument"
                                       :term term :value value))))
    ((string= descriptor "bool")
     (oracle-rt-boolean (oracle-condition-boolean value :term term)))
    ((member descriptor '("utf8-string" "string") :test #'string=)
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

(defun foreign-descriptor-wrap-result (value descriptor)
  (cond
    ((string= descriptor "f64") (make-rt-float :value (coerce value 'double-float)))
    ((string= descriptor "i64") (make-rt-integer :value value))
    ((string= descriptor "bool") (oracle-rt-boolean value))
    ((member descriptor '("utf8-string" "string") :test #'string=)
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

(defun apply-foreign-oracle (foreign arguments term)
  (let* ((binding (rt-foreign-binding foreign))
         (purity (getf binding :purity))
         (descriptors (getf binding :args))
         (result-descriptor (getf binding :result))
         (symbol (getf binding :symbol)))
    (unless (string= purity "pure")
      (signal-runtime-error
       :unsupported-effect-ffi
       (format nil "effect FFI oracle ~S requires a native runtime adapter"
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
              (mapcar (lambda (value)
                        (cond ((rt-float-p value) (rt-float-value value))
                              ((rt-integer-p value) (rt-integer-value value))
                              ((rt-string-p value) (rt-string-value value))
                              (t value)))
                      coerced)))
        (handler-case
            (foreign-descriptor-wrap-result
             (apply host raw-arguments) result-descriptor)
          (runtime-error (condition) (error condition))
          (error (condition)
            (signal-runtime-error :foreign-call-failed
                                  (format nil "foreign call ~S failed: ~A"
                                          symbol condition)
                                  :term term)))))))
