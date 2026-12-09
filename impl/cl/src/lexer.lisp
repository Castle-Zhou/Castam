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
  (column 1))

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
         (lexer-consume scanner)
         (lexer-consume scanner)
         (loop for current = (lexer-peek scanner) ; ignore comment
               while (and current
                          (not (char= current #\NewLine))
                          (not (char= current #\Return)))
               do (lexer-consume scanner)))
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
    (let ((curr (lexer-peek scanner)))
      (when (and curr (char= curr #\.))
        (setf kind :float)
        (lexer-consume scanner)
        (loop while (let ((ch (lexer-peek scanner)))
                      (and ch (digit-char-p ch)))
              do (lexer-consume scanner))))
    (values kind
            (subseq (scanner-source scanner) start (scanner-index scanner))
            nil)))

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
           (let ((curr (lexer-peek scanner)))
             (unless curr
               (signal-lexer-error scanner "unterminated escape sequence"))
             (when (or (char= curr #\NewLine)
                       (char= curr #\Return))
               (signal-lexer-error scanner "newline in string literal"))
             (case curr
               ((#\" #\\) (write-char curr output))
               (#\n (write-char #\NewLine  output))
               (#\t (write-char #\Tab      output))
               (otherwise
                (signal-lexer-error scanner
                                    (format nil
                                            "unknown escape sequence \\~C" curr))))
             (lexer-consume scanner)))
          (t
           (write-char ch output)
           (lexer-consume scanner)))))
    (values :string
            (subseq (scanner-source scanner)
                    start
                    (scanner-index scanner))
            (get-output-stream-string output))))

(defparameter *punctuators*
  (sort
   (list "->" "<-" "=>" "|>" "<|" "==" "!=" "<=" ">=" "&&" "||"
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
         (format nil "unexpected character ~S" (lexer-peek scanner))))))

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
      (t
       (scan-punctuator scanner)))))

(defun tokenize (source)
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
    (coerce (nreverse tokens) 'vector)))
