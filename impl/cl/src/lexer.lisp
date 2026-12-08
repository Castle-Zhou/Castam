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

(define-condition lex-error (error)
  ((message
    :initarg :message
    :reader lex-error-message)
   (line
    :initarg :line
    :reader lex-error-line)
   (column
    :initarg :column
    :reader lex-error-column))
  (:report
   (lambda (condition stream)
     (format stream "Lex error at ~D:~D: ~A"
             (lex-error-line condition)
             (lex-error-column condition)
             (lex-error-message condition)))))

(defun signal-lex-error (scanner message)
  "signal a lex error in scanner's pos with message"
  (error 'lex-error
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

(defun scanner-char (scanner &optional (offset 0))
  "peek current char of scanner with offset"
  (let ((index (+ (scanner-index scanner) offset)))
    (when (< index (scanner-length scanner))
      (char (scanner-source scanner) index))))

(defun advance (scanner)
  "consume current char of scanner and update it"
  (let ((ch (scanner-char scanner)))
    (when ch
      (incf (scanner-index scanner))
      (cond
        ((char= ch #\NewLine)
         (incf (scanner-line scanner))
         (setf (scanner-column scanner) 1))
        ((char= ch #\Return)
         (let ((next (scanner-char scanner)))
           (unless (and next (char= next #\NewLine))
             (incf (scanner-line scanner))
             (setf (scanner-column scanner) 1))))
        (t
         (incf (scanner-column scanner)))))
    ch))

(defun skip-trivia (scanner)
  "skip the whitespace or comments of scanner"
  (loop
    (let ((ch (scanner-char scanner)))
      (cond
        ((null ch) ; eof
         (return))
        ((whitespace-char-p ch)
         (advance scanner))
        ((and (char= ch #\/) ; try find comment
              (let ((next (scanner-char scanner 1)))
                (and next (char= next #\/))))
         (advance scanner)
         (advance scanner)
         (loop for current = (scanner-char scanner) ; ignore comment
               while (and current
                          (not (char= current #\NewLine))
                          (not (char= current #\Return)))
               do (advance scanner)))
        (t
         (return))))))

;;; scan ops
;;; the scan operators return a multi value
;;; (kind lexeme value)

(defun scan-identifier (scanner)
  "move scanner through an identifier"
  (let ((start (scanner-index scanner)))
    (loop while (identifier-char-p (scanner-char scanner))
          do (advance scanner))
    (values :identifier
            (subseq (scanner-source scanner) start (scanner-index scanner))
            nil)))

(defun scan-number (scanner)
  "move scanner through a number"
  (let ((start (scanner-index scanner))
        (kind :integer))
    (loop while (let ((ch (scanner-char scanner)))
                  (and ch (digit-char-p ch)))
          do (advance scanner))
    (let ((curr (scanner-char scanner)))
      (when (and curr (char= curr #\.))
        (setf kind :float)
        (advance scanner)
        (loop while (let ((ch (scanner-char scanner)))
                      (and ch (digit-char-p ch)))
              do (advance scanner))))
    (values kind
            (subseq (scanner-source scanner) start (scanner-index scanner))
            nil)))

(defun scan-string (scanner)
  "move scanner through a string"
  (let ((start (scanner-index scanner))
        (output (make-string-output-stream)))
    (advance scanner)
    (loop
      (let ((ch (scanner-char scanner)))
        (cond
          ((null ch) ; eof
           (signal-lex-error scanner "unterminated string literal"))
          ((or (char= ch #\NewLine) ; \n
               (char= ch #\Return)) ; \r
           (signal-lex-error scanner "newline in string literal"))
          ((char= ch #\")
           (advance scanner)
           (return))
          ((char= ch #\\)
           (advance scanner)
           (let ((curr (scanner-char scanner)))
             (unless curr
               (signal-lex-error scanner "unterminated escape sequence"))
             (when (or (char= curr #\NewLine)
                       (char= curr #\Return))
               (signal-lex-error scanner "newline in string literal"))
             (case curr
               ((#\" #\\) (write-char curr output))
               (#\n (write-char #\NewLine  output))
               (#\t (write-char #\Tab      output))
               (otherwise
                (signal-lex-error scanner
                                  (format nil
                                          "unknown escape sequence \\~C" curr))))
             (advance scanner)))
          (t
           (write-char ch output)
           (advance scanner)))))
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
        always (let ((ch (scanner-char scanner i)))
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
                do (advance scanner))
          (values :punctuator lexeme nil))
        (signal-lex-error
         scanner
         (format nil "unexpected character ~S" (scanner-char scanner))))))

(defun scan-token (scanner)
  "move scanner through a token"
  (let ((ch (scanner-char scanner)))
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
        (if (null (scanner-char scanner))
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
