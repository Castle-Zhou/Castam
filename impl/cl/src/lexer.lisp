(in-package #:castam)

(defstruct token
  kind
  lexeme
  value
  line
  column)

;; a struct records the index it read.
(defstruct scanner
  source
  length
  (index 0)
  (line 1)
  (column 1)
  (doc-comments nil)
  (comments nil))

(define-condition lexer-error (error)
  ((message
    :initarg :message
    :reader lexer-error-message)
   (line
    :initarg :line
    :reader lexer-error-line)
   (column
    :initarg :column
    :reader lexer-error-column))
  (:report
   (lambda (condition stream)
     (format stream "Lex error at ~D:~D: ~A"
             (lexer-error-line condition)
             (lexer-error-column condition)
             (lexer-error-message condition)))))

(defun signal-lexer-error (scanner message)
  "signal a lex error in scanner's pos with message"
  (error 'lexer-error
         :message message
         :line (scanner-line scanner)
         :column (scanner-column scanner)))

;;; char's utility fn

(defun format-character-literal (character)
  "format character in Castam character literal syntax"
  (with-output-to-string (stream)
    (write-char #\' stream)
    (case character
      (#\' (write-string "\\'" stream))
      (#\\ (write-string "\\\\" stream))
      (#\NewLine (write-string "\\n" stream))
      (#\Return (write-string "\\r" stream))
      (#\Tab (write-string "\\t" stream))
      (#\Null (write-string "\\0" stream))
      (otherwise (write-char character stream)))
    (write-char #\' stream)))

(defun ascii-letter-p (ch)
  "check if ch is a ascii letter"
  (and ch
       (or (char<= #\A ch #\Z)
           (char<= #\a ch #\z))))

(defun identifier-start-p (ch)
  "check if ch is a valid identifier start char"
  (or (ascii-letter-p ch)
      (and ch (char= ch #\_))))

(defun identifier-char-p (ch)
  "check if ch is a valid identifier char"
  (or (identifier-start-p ch)
      (and ch (char<= #\0 ch #\9))))

(defun whitespace-char-p (ch)
  "check if ch is a whitespace"
  (and ch (member ch '(#\Space #\Tab #\NewLine #\Return #\Page))))

(defun lexer-peek (scanner &optional (offset 0))
  "peek current char of scanner with offset"
  (let ((index (+ (scanner-index scanner) offset)))
    (when (< index (scanner-length scanner))
      (char (scanner-source scanner) index))))

(defun lexer-consume (scanner)
  "consume current char of scanner and update it"
  (let ((ch (lexer-peek scanner)))
    (when ch
      (incf (scanner-index scanner))
      (cond
        ((char= ch #\NewLine)
         (incf (scanner-line scanner))
         (setf (scanner-column scanner) 1))
        ((char= ch #\Return)
         (let ((next (lexer-peek scanner)))
           (unless (and next (char= next #\NewLine))
             (incf (scanner-line scanner))
             (setf (scanner-column scanner) 1))))
        (t
         (incf (scanner-column scanner)))))
    ch))

(defun scan-block-comment (scanner)
  "consume a block comment; return its doc kind (:doc-comment, :module-doc-comment, or nil) and content"
  (let* ((start-line (scanner-line scanner))
         (start-column (scanner-column scanner))
         (third (lexer-peek scanner 2))
         (fourth (lexer-peek scanner 3))
         (doc-kind
           (cond
             ((and third (char= third #\*)
                   (not (and fourth (char= fourth #\/))))
              :doc-comment)
             ((and third (char= third #\!))
              :module-doc-comment)
             (t nil))))
    (lexer-consume scanner)
    (lexer-consume scanner)
    (when doc-kind
      (lexer-consume scanner))
    (let ((content-start (scanner-index scanner)))
      (loop
        (let ((ch (lexer-peek scanner)))
          (when (null ch)
            (signal-lexer-error scanner "unterminated block comment"))
          (let ((next (lexer-peek scanner 1)))
            (when (and (char= ch #\*) next (char= next #\/))
              (let ((content-end (scanner-index scanner)))
                (lexer-consume scanner)
                (lexer-consume scanner)
                (return-from scan-block-comment
                  (values doc-kind
                          (subseq (scanner-source scanner)
                                  content-start content-end)
                          start-line start-column
                          (scanner-line scanner)
                          (scanner-column scanner))))))
          (lexer-consume scanner))))))

(defun skip-trivia (scanner)
  "skip the whitespace or comments of scanner"
  (loop
    (let ((ch (lexer-peek scanner)))
      (cond
        ((null ch) ; eof
         (return))
        ((whitespace-char-p ch)
         (lexer-consume scanner))
        ((and (char= ch #\/) ; try find comment
              (let ((next (lexer-peek scanner 1)))
                (and next (char= next #\/))))
         (let ((start-index (scanner-index scanner))
               (start-line (scanner-line scanner))
               (start-column (scanner-column scanner)))
           (lexer-consume scanner)
           (lexer-consume scanner)
           (loop for current = (lexer-peek scanner) ; ignore comment
                 while (and current
                            (not (char= current #\NewLine))
                            (not (char= current #\Return)))
                 do (lexer-consume scanner))
           (push (list :kind :line-comment
                       :lexeme (subseq (scanner-source scanner)
                                       start-index (scanner-index scanner))
                       :start-line start-line
                       :start-column start-column
                       :end-line (scanner-line scanner)
                       :end-column (scanner-column scanner))
                 (scanner-comments scanner))))
        ((and (char= ch #\/)
              (let ((next (lexer-peek scanner 1)))
                (and next (char= next #\*))))
         (let ((start-index (scanner-index scanner))
               (start-line (scanner-line scanner))
               (start-column (scanner-column scanner)))
           (multiple-value-bind (doc-kind content comment-start-line
                                  comment-start-column end-line end-column)
               (scan-block-comment scanner)
             (push (list :kind (or doc-kind :block-comment)
                         :lexeme (subseq (scanner-source scanner)
                                         start-index (scanner-index scanner))
                         :start-line start-line
                         :start-column start-column
                         :end-line end-line
                         :end-column end-column)
                   (scanner-comments scanner))
             (when doc-kind
               (push (list :kind doc-kind
                           :content content
                           :start-line comment-start-line
                           :start-column comment-start-column
                           :end-line end-line
                           :end-column end-column)
                     (scanner-doc-comments scanner))))))
        (t
         (return))))))

;;; scan ops
;;; the scan operators return a multi value
;;; (kind lexeme value)

(defun scan-identifier (scanner)
  "move scanner through an identifier"
  (let ((start (scanner-index scanner)))
    (loop while (identifier-char-p (lexer-peek scanner))
          do (lexer-consume scanner))
    (values :identifier
            (subseq (scanner-source scanner) start (scanner-index scanner))
            nil)))

(defun scan-number (scanner)
  "move scanner through a number"
  (let ((start (scanner-index scanner))
        (kind :integer))
    (loop while (let ((ch (lexer-peek scanner)))
                  (and ch (digit-char-p ch)))
          do (lexer-consume scanner))
    (let ((curr (lexer-peek scanner))
          (next (lexer-peek scanner 1)))
      (when (and curr (char= curr #\.)
                 (not (and next (char= next #\.))))
        (setf kind :float)
        (lexer-consume scanner)
        (loop while (let ((ch (lexer-peek scanner)))
                      (and ch (digit-char-p ch)))
              do (lexer-consume scanner))))
    (values kind
            (subseq (scanner-source scanner) start (scanner-index scanner))
            nil)))

(defun scan-escape-character (scanner context)
  "consume an escape sequence and return its character"
  (let ((curr (lexer-peek scanner)))
    (unless curr
      (signal-lexer-error scanner "unterminated escape sequence"))
    (when (or (char= curr #\NewLine)
              (char= curr #\Return))
      (signal-lexer-error scanner
                          (format nil "newline in ~A" context)))
    (let ((result
            (case curr
              ((#\" #\\ #\') curr)
              (#\n #\NewLine)
              (#\r #\Return)
              (#\t #\Tab)
              (#\0 #\Null)
              (otherwise
               (signal-lexer-error scanner
                                   (format nil
                                           "unknown escape sequence \\~C" curr))))))
      (lexer-consume scanner)
      result)))

(defun scan-string (scanner)
  "move scanner through a string"
  (let ((start (scanner-index scanner))
        (output (make-string-output-stream)))
    (lexer-consume scanner)
    (loop
      (let ((ch (lexer-peek scanner)))
        (cond
          ((null ch) ; eof
           (signal-lexer-error scanner "unterminated string literal"))
          ((or (char= ch #\NewLine) ; \n
               (char= ch #\Return)) ; \r
           (signal-lexer-error scanner "newline in string literal"))
          ((char= ch #\")
           (lexer-consume scanner)
           (return))
          ((char= ch #\\)
           (lexer-consume scanner)
           (write-char (scan-escape-character scanner "string literal") output))
          (t
           (write-char ch output)
           (lexer-consume scanner)))))
    (values :string
            (subseq (scanner-source scanner)
                    start
                    (scanner-index scanner))
            (get-output-stream-string output))))

(defun scan-character (scanner)
  "move scanner through a character literal"
  (let ((start (scanner-index scanner))
        (value nil))
    (lexer-consume scanner)
    (let ((ch (lexer-peek scanner)))
      (cond
        ((null ch)
         (signal-lexer-error scanner "unterminated character literal"))
        ((or (char= ch #\NewLine)
             (char= ch #\Return))
         (signal-lexer-error scanner "newline in character literal"))
        ((char= ch #\')
         (signal-lexer-error scanner "empty character literal"))
        ((char= ch #\\)
         (lexer-consume scanner)
         (setf value (scan-escape-character scanner "character literal")))
        (t
         (setf value ch)
         (lexer-consume scanner))))
    (let ((closing (lexer-peek scanner)))
      (cond
        ((null closing)
         (signal-lexer-error scanner "unterminated character literal"))
        ((or (char= closing #\NewLine)
             (char= closing #\Return))
         (signal-lexer-error scanner "newline in character literal"))
        ((char= closing #\')
         (lexer-consume scanner)
         (values :character
                 (subseq (scanner-source scanner)
                         start
                         (scanner-index scanner))
                 value))
        (t
         (signal-lexer-error
          scanner
          "character literal must contain exactly one character"))))))

(defparameter *punctuators*
  (sort
   (list "..." ".." "->" "<-" "=>" "|>" "<|" "==" "!=" "<=" ">=" "&&" "||"
         "+" "-" "*" "/" "%" "=" ":" "<" ">" "!" "&" "|" "."
         "," "(" ")" "{" "}" "[" "]" "@" "`" "?")
   #'>
   :key #'length))

(defun scanner-prefix-p (scanner string)
  "check if the prefix of the scanner is given string"
  (loop for i below (length string)
        always (let ((ch (lexer-peek scanner i)))
                 (and ch
                      (char= ch (char string i))))))

(defun match-punctuator (scanner)
  "check if the scanner can match the punctuator greedly and return it"
  (loop for punctuator in *punctuators*
        when (scanner-prefix-p scanner punctuator)
          return punctuator))

(defun scan-punctuator (scanner)
  "move scanner through a punctuator"
  (let ((lexeme (match-punctuator scanner)))
    (if lexeme
        (progn
          (loop repeat (length lexeme)
                do (lexer-consume scanner))
          (values :punctuator lexeme nil))
        (signal-lexer-error
         scanner
         (format nil "unexpected character ~A"
                 (format-character-literal (lexer-peek scanner)))))))

(defun scan-token (scanner)
  "move scanner through a token"
  (let ((ch (lexer-peek scanner)))
    (cond
      ((identifier-start-p ch)
       (scan-identifier scanner))
      ((and ch (digit-char-p ch))
       (scan-number scanner))
      ((and ch (char= ch #\"))
       (scan-string scanner))
      ((and ch (char= ch #\'))
       (scan-character scanner))
      (t
       (scan-punctuator scanner)))))

(defun tokenize-with-doc-comments (source)
  (check-type source string)
  (let ((scanner (make-scanner
                  :source source
                  :length (length source)))
        (tokens '()))
    (loop
      (skip-trivia scanner)
      (let ((line (scanner-line scanner))
            (column (scanner-column scanner)))
        (if (null (lexer-peek scanner))
            (progn
              (push (make-token :kind :eof
                                :lexeme ""
                                :value nil
                                :line line
                                :column column)
                    tokens)
              (return))
            (multiple-value-bind (kind lexeme value)
                (scan-token scanner)
              (push (make-token :kind kind
                                :lexeme lexeme
                                :value value
                                :line line
                                :column column)
                    tokens)))))
    (values (coerce (nreverse tokens) 'vector)
            (nreverse (scanner-doc-comments scanner)))))

(defun tokenize (source)
  (values (tokenize-with-doc-comments source)))

(defun tokenize-for-format (source)
  (check-type source string)
  (let ((scanner (make-scanner
                  :source source
                  :length (length source)))
        (tokens '()))
    (loop
      (skip-trivia scanner)
      (let ((line (scanner-line scanner))
            (column (scanner-column scanner)))
        (if (null (lexer-peek scanner))
            (progn
              (push (make-token :kind :eof
                                :lexeme ""
                                :value nil
                                :line line
                                :column column)
                    tokens)
              (return))
            (multiple-value-bind (kind lexeme value)
                (scan-token scanner)
              (push (make-token :kind kind
                                :lexeme lexeme
                                :value value
                                :line line
                                :column column)
                    tokens)))))
    (values (coerce (nreverse tokens) 'vector)
            (nreverse (scanner-comments scanner)))))

(defun tokenize-recovering (source)
  "tokenize source, collecting lexer errors and skipping invalid input"
  (check-type source string)
  (let ((scanner (make-scanner
                  :source source
                  :length (length source)))
        (tokens '())
        (errors '()))
    (loop
      (let ((before (scanner-index scanner)))
        (handler-case
            (skip-trivia scanner)
          (lexer-error (condition)
            (push condition errors)
            (when (= before (scanner-index scanner))
              (lexer-consume scanner)))))
      (let ((line (scanner-line scanner))
            (column (scanner-column scanner)))
        (if (null (lexer-peek scanner))
            (progn
              (push (make-token :kind :eof
                                :lexeme ""
                                :value nil
                                :line line
                                :column column)
                    tokens)
              (return))
            (let ((before (scanner-index scanner)))
              (handler-case
                  (multiple-value-bind (kind lexeme value)
                      (scan-token scanner)
                    (push (make-token :kind kind
                                      :lexeme lexeme
                                      :value value
                                      :line line
                                      :column column)
                          tokens))
                (lexer-error (condition)
                  (push condition errors)
                  (when (= before (scanner-index scanner))
                    (lexer-consume scanner))))))))
    (values (coerce (nreverse tokens) 'vector)
            (nreverse (scanner-doc-comments scanner))
            (nreverse errors))))
