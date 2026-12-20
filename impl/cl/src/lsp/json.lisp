(in-package #:castam)

(defstruct json-object
  (members nil))

(defstruct json-array
  (items nil))

(defun json-object-get (object key &optional (default nil))
  (let ((entry (assoc key (json-object-members object) :test #'string=)))
    (if entry (cdr entry) default)))

(define-condition json-parse-error (error)
  ((message
    :initarg :message
    :reader json-parse-error-message)
   (position
    :initarg :position
    :reader json-parse-error-position))
  (:report
   (lambda (condition stream)
     (format stream "JSON parse error at ~D: ~A"
             (json-parse-error-position condition)
             (json-parse-error-message condition)))))

(defstruct json-cursor
  source
  length
  (index 0))

(defun json-fail (cursor message)
  (error 'json-parse-error
         :message message
         :position (json-cursor-index cursor)))

(defun json-peek (cursor &optional (offset 0))
  (let ((index (+ (json-cursor-index cursor) offset)))
    (when (< index (json-cursor-length cursor))
      (char (json-cursor-source cursor) index))))

(defun json-advance (cursor)
  (let ((character (json-peek cursor)))
    (when character
      (incf (json-cursor-index cursor)))
    character))

(defun json-skip-whitespace (cursor)
  (loop for character = (json-peek cursor)
        while (and character
                   (member character '(#\Space #\Tab #\NewLine #\Return)))
        do (json-advance cursor)))

(defun json-hex-digit-value (character)
  (cond
    ((and character (char<= #\0 character #\9))
     (- (char-code character) (char-code #\0)))
    ((and character (char<= #\a character #\f))
     (+ 10 (- (char-code character) (char-code #\a))))
    ((and character (char<= #\A character #\F))
     (+ 10 (- (char-code character) (char-code #\A))))
    (t nil)))

(defun json-parse-hex4 (cursor)
  (let ((value 0))
    (dotimes (index 4 value)
      (let ((digit (json-hex-digit-value (json-advance cursor))))
        (unless digit
          (json-fail cursor "invalid \\u escape"))
        (setf value (+ (* value 16) digit))))))

(defun json-parse-unicode-escape (cursor)
  (let ((first (json-parse-hex4 cursor)))
    (cond
      ((<= #xD800 first #xDBFF)
       (unless (and (eql (json-peek cursor) #\\)
                    (eql (json-peek cursor 1) #\u))
         (json-fail cursor "lone high surrogate in \\u escape"))
       (json-advance cursor)
       (json-advance cursor)
       (let ((second (json-parse-hex4 cursor)))
         (unless (<= #xDC00 second #xDFFF)
           (json-fail cursor "invalid low surrogate in \\u escape"))
         (code-char (+ #x10000
                       (logior (ash (- first #xD800) 10)
                               (- second #xDC00))))))
      ((<= #xDC00 first #xDFFF)
       (json-fail cursor "lone low surrogate in \\u escape"))
      (t (code-char first)))))

(defun json-parse-string-value (cursor)
  (json-advance cursor)
  (let ((output (make-string-output-stream)))
    (loop
      (let ((character (json-advance cursor)))
        (unless character
          (json-fail cursor "unterminated string"))
        (cond
          ((char= character #\")
           (return (get-output-stream-string output)))
          ((char= character #\\)
           (let ((escape (json-advance cursor)))
             (unless escape
               (json-fail cursor "unterminated escape"))
             (case escape
               (#\" (write-char #\" output))
               (#\\ (write-char #\\ output))
               (#\/ (write-char #\/ output))
               (#\b (write-char #\Backspace output))
               (#\f (write-char #\Page output))
               (#\n (write-char #\NewLine output))
               (#\r (write-char #\Return output))
               (#\t (write-char #\Tab output))
               (#\u (write-char (json-parse-unicode-escape cursor)
                                output))
               (otherwise (json-fail cursor "invalid escape sequence")))))
          ((< (char-code character) #x20)
           (json-fail cursor "unescaped control character in string"))
          (t (write-char character output)))))))

(defun json-parse-literal (cursor literal value)
  (loop for expected across literal
        for actual = (json-advance cursor)
        unless (eql expected actual)
          do (json-fail cursor
                        (format nil "invalid literal, expected ~S" literal)))
  value)

(defun json-parse-number (cursor)
  (let ((start (json-cursor-index cursor))
        (float-p nil))
    (when (eql (json-peek cursor) #\-)
      (json-advance cursor))
    (let ((first (json-peek cursor)))
      (cond
        ((eql first #\0)
         (json-advance cursor)
         (when (and (json-peek cursor)
                    (digit-char-p (json-peek cursor)))
           (json-fail cursor "leading zero in number")))
        ((and first (digit-char-p first))
         (loop while (and (json-peek cursor)
                          (digit-char-p (json-peek cursor)))
               do (json-advance cursor)))
        (t (json-fail cursor "invalid number"))))
    (when (eql (json-peek cursor) #\.)
      (setf float-p t)
      (json-advance cursor)
      (unless (and (json-peek cursor)
                   (digit-char-p (json-peek cursor)))
        (json-fail cursor "missing fraction digits"))
      (loop while (and (json-peek cursor)
                       (digit-char-p (json-peek cursor)))
            do (json-advance cursor)))
    (when (member (json-peek cursor) '(#\e #\E))
      (setf float-p t)
      (json-advance cursor)
      (when (member (json-peek cursor) '(#\+ #\-))
        (json-advance cursor))
      (unless (and (json-peek cursor)
                   (digit-char-p (json-peek cursor)))
        (json-fail cursor "missing exponent digits"))
      (loop while (and (json-peek cursor)
                       (digit-char-p (json-peek cursor)))
            do (json-advance cursor)))
    (let ((text (subseq (json-cursor-source cursor)
                        start (json-cursor-index cursor))))
      (if float-p
          (let ((*read-eval* nil)
                (*read-default-float-format* 'double-float))
            (multiple-value-bind (value position)
                (read-from-string text)
              (unless (= position (length text))
                (json-fail cursor "invalid number"))
              value))
          (parse-integer text)))))

(defun json-parse-value (cursor)
  (json-skip-whitespace cursor)
  (let ((character (json-peek cursor)))
    (cond
      ((null character)
       (json-fail cursor "expected JSON value"))
      ((char= character #\{)
       (json-parse-object cursor))
      ((char= character #\[)
       (json-parse-array cursor))
      ((char= character #\")
       (json-parse-string-value cursor))
      ((char= character #\t)
       (json-parse-literal cursor "true" :true))
      ((char= character #\f)
       (json-parse-literal cursor "false" :false))
      ((char= character #\n)
       (json-parse-literal cursor "null" :null))
      ((or (char= character #\-)
           (digit-char-p character))
       (json-parse-number cursor))
      (t (json-fail cursor "unexpected character")))))

(defun json-parse-object (cursor)
  (json-advance cursor)
  (json-skip-whitespace cursor)
  (let ((members nil))
    (if (eql (json-peek cursor) #\})
        (json-advance cursor)
        (loop
          (json-skip-whitespace cursor)
          (unless (eql (json-peek cursor) #\")
            (json-fail cursor "expected object key string"))
          (let ((key (json-parse-string-value cursor)))
            (json-skip-whitespace cursor)
            (unless (eql (json-advance cursor) #\:)
              (json-fail cursor "expected ':' after object key"))
            (let ((value (json-parse-value cursor)))
              (push (cons key value) members)))
          (json-skip-whitespace cursor)
          (let ((separator (json-advance cursor)))
            (cond
              ((null separator)
               (json-fail cursor "unterminated object"))
              ((char= separator #\})
               (return))
              ((char= separator #\,)
               (json-skip-whitespace cursor))
              (t (json-fail cursor "expected ',' or '}' in object"))))))
    (make-json-object :members (nreverse members))))

(defun json-parse-array (cursor)
  (json-advance cursor)
  (json-skip-whitespace cursor)
  (let ((items nil))
    (if (eql (json-peek cursor) #\])
        (json-advance cursor)
        (loop
          (push (json-parse-value cursor) items)
          (json-skip-whitespace cursor)
          (let ((separator (json-advance cursor)))
            (cond
              ((null separator)
               (json-fail cursor "unterminated array"))
              ((char= separator #\])
               (return))
              ((char= separator #\,)
               (json-skip-whitespace cursor))
              (t (json-fail cursor "expected ',' or ']' in array"))))))
    (make-json-array :items (nreverse items))))

(defun json-parse-string (string)
  (check-type string string)
  (let ((cursor (make-json-cursor :source string
                                  :length (length string))))
    (let ((value (json-parse-value cursor)))
      (json-skip-whitespace cursor)
      (when (json-peek cursor)
        (json-fail cursor "trailing characters after JSON value"))
      value)))

(defun json-write-string (string stream)
  (write-char #\" stream)
  (loop for character across string
        for code = (char-code character)
        do (cond
             ((char= character #\") (write-string "\\\"" stream))
             ((char= character #\\) (write-string "\\\\" stream))
             ((char= character #\Backspace)
              (write-string "\\b" stream))
             ((char= character #\Page) (write-string "\\f" stream))
             ((char= character #\NewLine)
              (write-string "\\n" stream))
             ((char= character #\Return)
              (write-string "\\r" stream))
             ((char= character #\Tab) (write-string "\\t" stream))
             ((< code #x20)
              (format stream "\\u~4,'0X" code))
             (t (write-char character stream))))
  (write-char #\" stream))

(defun json-write-number (number stream)
  (cond
    ((integerp number)
     (write-string (write-to-string number) stream))
    ((floatp number)
     (let ((text (string-downcase (write-to-string number))))
       (setf text (substitute #\e #\d text))
       (write-string text stream)))
    (t
     (error "cannot serialize JSON number ~S" number))))

(defun json-write-value (value stream)
  (cond
    ((eq value :null) (write-string "null" stream))
    ((eq value :true) (write-string "true" stream))
    ((eq value :false) (write-string "false" stream))
    ((stringp value) (json-write-string value stream))
    ((numberp value) (json-write-number value stream))
    ((json-array-p value)
     (write-char #\[ stream)
     (let ((first-p t))
       (dolist (item (json-array-items value))
         (unless first-p (write-char #\, stream))
         (setf first-p nil)
         (json-write-value item stream)))
     (write-char #\] stream))
    ((json-object-p value)
     (write-char #\{ stream)
     (let ((first-p t))
       (dolist (member (json-object-members value))
         (unless first-p (write-char #\, stream))
         (setf first-p nil)
         (json-write-string (car member) stream)
         (write-char #\: stream)
         (json-write-value (cdr member) stream)))
     (write-char #\} stream))
    (t
     (error "cannot serialize value as JSON: ~S" value))))

(defun json-stringify (value)
  (with-output-to-string (stream)
    (json-write-value value stream)))
