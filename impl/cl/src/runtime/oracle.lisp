(in-package #:castam)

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
         ((equal unique-id "std:True") t)
         ((equal unique-id "std:False") nil)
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
     (if (rt-boolean-value value) "True" "False"))
    (rt-record
     (format nil "{~{~A~^, ~}}"
             (mapcar #'oracle-format-value (rt-record-slots value))))
    (rt-constructor
     (let ((unique-id (rt-constructor-unique-id value))
           (name (rt-constructor-name value))
           (slots (rt-constructor-slots value)))
       (cond
         ((equal unique-id "std:True") "True")
         ((equal unique-id "std:False") "False")
         ((null slots) name)
         (t (format nil "~A(~{~A~^, ~})"
                    name
                    (mapcar #'oracle-format-value slots))))))
    (rt-closure
     "#<function>")
    (t
     (signal-runtime-error :invalid-runtime-value
                           "cannot format unknown runtime value"
                           :value value))))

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
    (t nil)))
