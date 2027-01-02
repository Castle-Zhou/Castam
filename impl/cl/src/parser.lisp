(in-package #:castam)

(defstruct parser
           tokens
           (index 0))

(define-condition parser-error (error)
                  ((message
                    :initarg :message
                    :reader parser-error-message)
                   (token
                    :initarg :token
                    :reader parser-error-token))
                  (:report
                   (lambda (condition stream)
                     (let ((token (parser-error-token condition)))
                       (format stream "Parse error at ~D:~D: ~A"
                               (token-line token)
                               (token-column token)
                               (parser-error-message condition))))))

(defun signal-parser-error (parser message)
  "signal a parser error at the current token with message"
  (error 'parser-error
         :message message
         :token (parser-peek parser)))

(defun parser-peek (parser &optional (offset 0))
  "peek current token"
  (aref (parser-tokens parser)
        (+ (parser-index parser) offset)))

(defun parser-consume (parser)
  "consume a token"
  (let ((token (parser-peek parser)))
    (unless (parser-eof-p parser)
      (incf (parser-index parser)))
    token))

;;; span's utility fn

(defun token-immediately-follows-p (left-token right-token)
  "check whether right-token is adjacent to left-token on the same line"
  (and (= (token-line left-token) (token-line right-token))
       (= (token-column right-token)
          (+ (token-column left-token)
             (length (token-lexeme left-token))))))

(defun span-between (start-token end-token)
  "get the span between start-token and end-token"
  (make-span
   :start-line (token-line start-token)
   :start-column (token-column start-token)
   :end-line (token-line end-token)
   :end-column (+ (token-column end-token)
                  (length (token-lexeme end-token)))))

(defun token-span (token)
  "get the span of the token"
  (span-between token token))

;;; priority or bindpower

;; priority of infix operators
;; (op . (l-power r-power))
(defparameter *infix-priority*
              '(("||" . (25 26))
                ("&&" . (30 31))
                ("|>" . (15 16))
                ("==" . (40 41))
                ("!=" . (40 41))
                ("<=" . (40 41))
                (">" . (40 41))
                (">=" . (40 41))
                ("<" . (40 41))
                ("+" . (50 51))
                ("-" . (50 51))
                ("*" . (60 61))
                ("/" . (60 61))
                ("%" . (60 61))))

(defparameter *infix-terminators* '())
(defparameter *disallow-branches-p* nil)

(defconstant +branches-priority+ 5)
(defconstant +where-priority+ 8)
(defconstant +lambda-priority+ 10)
(defconstant +function-type-priority+ 20)
(defconstant +postfix-priority+ 80)
(defconstant +prefix-priority+ 70)
(defconstant +as-priority+ 70)

;; rules of postfix forms
;; (token . (priority parse-fn))
(defparameter *postfix-rules*
              `(("(" . (,+postfix-priority+ parse-application))
                ("." . (,+postfix-priority+ parse-projection))
                ("as" . (,+as-priority+ parse-as))
                ("where" . (,+where-priority+ parse-where))))

(defun infix-priority (token)
  "get the priority of the punctuator token, returns (l-power r-power)"
  (unless (member (token-lexeme token) *infix-terminators*
                  :test #'string=)
    (when (eq (token-kind token) :punctuator)
      (cdr (assoc (token-lexeme token)
                  *infix-priority*
                  :test #'string=)))))

(defun postfix-rule (token)
  "get the postfix rule of the token"
  (cdr (assoc (token-lexeme token)
              *postfix-rules*
              :test #'string=)))

;;; utility fn

(defun parser-eof-p (parser)
  "check if the current token is eof"
  (let ((token (parser-peek parser)))
    (eq (token-kind token) :eof)))

(defun token-punctuator-p (token lexeme)
  "check if the token is punctuator `lexeme'"
  (and (eq (token-kind token) :punctuator)
       (string= (token-lexeme token) lexeme)))

(defun parser-punctuator-p (parser lexeme)
  "check if the current token is punctuator `lexeme'"
  (token-punctuator-p (parser-peek parser) lexeme))

(defun parser-expect-punctuator (parser lexeme)
  "consume punctuator `lexeme' or else throw error"
  (if (parser-punctuator-p parser lexeme)
    (parser-consume parser)
    (signal-parser-error
     parser
     (format nil
             "expected ~S, got ~S"
             lexeme
             (token-lexeme (parser-peek parser))))))

(defparameter *surface-keywords*
  '("affine" "as" "choice" "decide" "do" "else" "erase" "export"
    "if" "impl" "import" "impossible" "in" "interface"
    "let" "linear" "match" "mutual" "newtype" "oracle" "proof" "rewrite"
    "then" "total" "where"))

(defun surface-keyword-name-p (name)
  (and (member name *surface-keywords* :test #'string=) t))

(defun parser-keyword-p (parser lexeme)
  "check if the current token is keyword identifier `lexeme'"
  (let ((token (parser-peek parser)))
    (and (eq (token-kind token) :identifier)
         (string= (token-lexeme token) lexeme))))

(defun parser-expect-keyword (parser lexeme)
  "consume keyword `lexeme' or else throw error"
  (if (parser-keyword-p parser lexeme)
    (parser-consume parser)
    (signal-parser-error
     parser
     (format nil
             "expected ~S, got ~S"
             lexeme
             (token-lexeme (parser-peek parser))))))

;;; parenthesis

(defun parse-record-pattern-field-name (parser)
  "parse the field name on the right side of a record pattern entry"
  (let ((field-token (parser-peek parser)))
    (unless (eq (token-kind field-token) :identifier)
      (signal-parser-error
       parser
       (format nil
               "expected a record field name after '=', got ~S; record pattern entries use 'pattern = field'"
               (token-lexeme field-token))))
    (parser-consume parser)
    (token-lexeme field-token)))

(defun parse-record-pattern-entry (parser)
  "parse a record pattern entry"
  (let ((start-token (parser-peek parser))
        (kind (token-kind (parser-peek parser))))
    (cond
      ((or (parser-punctuator-p parser "@")
           (parser-keyword-p parser "_")
           (pattern-literal-or-range-start-p parser))
       (let ((pattern (parse-pattern parser)))
         (parser-expect-punctuator parser "=")
         (let ((field (parse-record-pattern-field-name parser)))
           (make-surface-record-pattern-entry
            :key field
            :pattern pattern
            :span (span-between start-token (parser-peek parser -1))))))
      ((and (eq kind :identifier)
            (token-punctuator-p (parser-peek parser 1) "@"))
       (let ((checkpoint (parser-index parser)))
         (let ((named
                 (handler-case
                     (let ((candidate (parse-named-pattern parser)))
                       (if (parser-punctuator-p parser "=")
                           candidate
                           (progn (setf (parser-index parser) checkpoint) nil)))
                   (parser-error ()
                     (setf (parser-index parser) checkpoint)
                     nil))))
           (if named
               (progn
                 (parser-expect-punctuator parser "=")
                 (let ((field (parse-record-pattern-field-name parser)))
                   (make-surface-record-pattern-entry
                    :key field
                    :pattern named
                    :span (span-between start-token (parser-peek parser -1)))))
               (let ((name-token (parser-consume parser)))
                 (parser-expect-punctuator parser "@")
                 (let ((key-token (parser-peek parser)))
                   (unless (eq (token-kind key-token) :identifier)
                     (signal-parser-error
                      parser
                      "expected a key after '@'"))
                   (parser-consume parser)
                   (make-surface-record-pattern-entry
                    :key (token-lexeme key-token)
                    :pattern (make-variable-pattern
                              (token-lexeme name-token)
                              (token-span name-token))
                    :span (span-between start-token key-token))))))))
      ((and (eq kind :identifier)
            (token-punctuator-p (parser-peek parser 1) "="))
       (let ((pattern-token (parser-consume parser)))
         (parser-expect-punctuator parser "=")
         (let ((field (parse-record-pattern-field-name parser)))
           (make-surface-record-pattern-entry
            :key field
            :pattern (make-variable-pattern
                      (token-lexeme pattern-token)
                      (token-span pattern-token))
            :span (span-between start-token (parser-peek parser -1))))))
      ((eq kind :identifier)
       (parser-consume parser)
       (make-surface-record-pattern-entry
        :key (token-lexeme start-token)
        :pattern (make-variable-pattern
                  (token-lexeme start-token)
                  (token-span start-token))
        :span (token-span start-token)))
      (t
       (signal-parser-error
        parser
        (format nil "expected a record pattern entry, got ~S"
                (token-lexeme start-token)))))))

(defun parse-record-pattern (parser &optional (at-p t))
  "parse a record pattern with an optional leading at sign"
  (let ((start-token (if at-p
                       (parser-expect-punctuator parser "@")
                       (parser-peek parser)))
        (entries '()))
    (parser-expect-punctuator parser "{")
    (unless (parser-punctuator-p parser "}")
      (loop
       (push (parse-record-pattern-entry parser) entries)
       (if (parser-punctuator-p parser ",")
         (parser-consume parser)
         (return))))
    (let ((end-token (parser-expect-punctuator parser "}")))
      (make-surface-record-pattern
       :entries (nreverse entries)
       :span (span-between start-token end-token)))))

(defvar *pattern-nested-constructor-p* nil)

(defun parse-constructor-pattern (parser &optional (at-p t))
  "parse a constructor pattern with an optional leading at sign"
  (let* ((start-token (if at-p
                        (parser-expect-punctuator parser "@")
                        (parser-peek parser)))
         (name-token (parser-peek parser)))
    (unless (eq (token-kind name-token) :identifier)
      (signal-parser-error
       parser
       (format nil "expected a constructor name, got ~S"
               (token-lexeme name-token))))
    (parser-consume parser)
    (let ((arguments '())
          (proof-arguments '())
          (*pattern-nested-constructor-p* t))
      (when (parser-punctuator-p parser "(")
        (parser-consume parser)
        (when (parser-punctuator-p parser ")")
          (signal-parser-error
           parser
           "constructor pattern arguments must not be empty"))
        (loop
         (push (parse-pattern parser) arguments)
         (if (parser-punctuator-p parser ",")
           (parser-consume parser)
           (return)))
        (parser-expect-punctuator parser ")"))
      (when (parser-keyword-p parser "proof")
        (parser-consume parser)
        (parser-expect-punctuator parser "{")
        (when (parser-punctuator-p parser "}")
          (signal-parser-error
           parser
           "constructor proof pattern must not be empty"))
        (loop until (parser-punctuator-p parser "}")
              do (push (parse-pattern parser) proof-arguments)
                 (if (parser-punctuator-p parser ",")
                     (parser-consume parser)
                     (return)))
        (parser-expect-punctuator parser "}"))
      (make-surface-constructor-pattern
       :name (token-lexeme name-token)
       :arguments (nreverse arguments)
       :proof-arguments (nreverse proof-arguments)
       :span (span-between start-token (parser-peek parser -1))))))

(defun pattern-literal-or-range-start-p (parser)
  "return true if the next token(s) start a literal or range pattern"
  (let* ((tok (parser-peek parser))
         (kind (token-kind tok)))
    (or (member kind '(:character :string :integer :float))
        (parser-punctuator-p parser "..")
        (and (parser-punctuator-p parser "-")
             (member (token-kind (parser-peek parser 1)) '(:integer :float))))))

(defun parse-pattern-literal (parser)
  "parse a scalar literal pattern ('a', \"str\", 42, -1)"
  (let* ((tok (parser-peek parser))
         (kind (token-kind tok)))
    (cond
      ((eq kind :character)
       (parser-consume parser)
       (make-surface-literal-pattern
        :kind :character
        :value (token-value tok)
        :lexeme (token-lexeme tok)
        :span (token-span tok)))
      ((eq kind :string)
       (parser-consume parser)
       (make-surface-literal-pattern
        :kind :string
        :value (token-value tok)
        :lexeme (token-lexeme tok)
        :span (token-span tok)))
      ((eq kind :integer)
       (parser-consume parser)
       (make-surface-literal-pattern
        :kind :integer
        :value (parse-integer (token-lexeme tok))
        :lexeme (token-lexeme tok)
        :span (token-span tok)))
      ((eq kind :float)
       (signal-parser-error
        parser
        "floating-point literals are not allowed in patterns"))
      ((parser-punctuator-p parser "-")
       (let ((minus-tok (parser-consume parser))
             (num-tok (parser-peek parser)))
         (cond
           ((eq (token-kind num-tok) :integer)
            (parser-consume parser)
            (make-surface-literal-pattern
             :kind :integer
             :value (- (parse-integer (token-lexeme num-tok)))
             :lexeme (concatenate 'string "-" (token-lexeme num-tok))
             :span (span-between minus-tok num-tok)))
           ((eq (token-kind num-tok) :float)
            (signal-parser-error
             parser
             "floating-point literals are not allowed in patterns"))
           (t
            (signal-parser-error
             parser
             (format nil "expected an integer literal after '-' in pattern, got ~S"
                     (token-lexeme num-tok)))))))
      (t
       (signal-parser-error
        parser
        (format nil "expected a literal pattern, got ~S"
                (token-lexeme tok)))))))

(defun parse-pattern-literal-or-range (parser)
  "parse a literal pattern or a range pattern (lo..hi, ..hi, lo..)"
  (let ((start-tok (parser-peek parser)))
    (if (parser-punctuator-p parser "..")
        (let* ((dots-tok (parser-consume parser))
               (end-lit (parse-pattern-literal parser)))
          (unless (member (surface-literal-pattern-kind end-lit)
                          '(:character :integer))
            (signal-parser-error
             parser
             "range patterns only support character and integer literals"))
          (make-surface-range-pattern
           :kind (surface-literal-pattern-kind end-lit)
           :start nil
           :end end-lit
           :span (span-between dots-tok (parser-peek parser -1))))
        (let ((start-lit (parse-pattern-literal parser)))
          (if (parser-punctuator-p parser "..")
              (progn
                (unless (member (surface-literal-pattern-kind start-lit)
                                '(:character :integer))
                  (signal-parser-error
                   parser
                   "range patterns only support character and integer literals"))
                (let ((dots-tok (parser-consume parser)))
                  (if (and (pattern-literal-or-range-start-p parser)
                           (not (parser-punctuator-p parser "..")))
                      (let ((end-lit (parse-pattern-literal parser)))
                        (unless (eq (surface-literal-pattern-kind start-lit)
                                    (surface-literal-pattern-kind end-lit))
                          (signal-parser-error
                           parser
                           "range pattern bounds must have the same literal kind"))
                        (make-surface-range-pattern
                         :kind (surface-literal-pattern-kind start-lit)
                         :start start-lit
                         :end end-lit
                         :span (span-between start-tok (parser-peek parser -1))))
                      (make-surface-range-pattern
                       :kind (surface-literal-pattern-kind start-lit)
                       :start start-lit
                       :end nil
                       :span (span-between start-tok dots-tok)))))
              start-lit)))))

(defun parse-list-pattern (parser &optional (require-at-p t))
  "parse a list/vect pattern: @[], @[a, b], @[a, ...rest]"
  (let ((start-token (if require-at-p
                         (parser-expect-punctuator parser "@")
                         (parser-peek parser)))
        (elements '())
        (tail nil))
    (parser-expect-punctuator parser "[")
    (let ((*pattern-nested-constructor-p* t))
      (unless (parser-punctuator-p parser "]")
        (loop
          (cond
            ((parser-punctuator-p parser "...")
             (parser-consume parser)
             (setf tail (parse-pattern parser))
             (when (parser-punctuator-p parser ",")
               (parser-consume parser)
               (unless (parser-punctuator-p parser "]")
                 (signal-parser-error
                  parser
                  "rest pattern '...tail' must be the last element of a list pattern")))
             (return))
            (t
             (push (parse-pattern parser) elements)
             (if (parser-punctuator-p parser ",")
                 (progn
                   (parser-consume parser)
                   (when (parser-punctuator-p parser "]")
                     (return)))
                 (return)))))))
    (let ((end-token (parser-expect-punctuator parser "]")))
      (make-surface-list-pattern
       :elements (nreverse elements)
       :tail tail
       :span (span-between start-token end-token)))))

(defun parse-named-pattern (parser)
  "parse a named pattern: name @ pat or name @ (p1 | p2)"
  (let ((name-token (parser-consume parser)))
    (parser-expect-punctuator parser "@")
    (let ((pattern
            (cond
              ((parser-punctuator-p parser "(")
               (parser-consume parser)
               (let ((inner (parse-pattern parser)))
                 (parser-expect-punctuator parser ")")
                 inner))
              ((parser-punctuator-p parser "{")
               (parse-record-pattern parser nil))
              ((parser-punctuator-p parser "[")
               (parse-list-pattern parser nil))
              ((pattern-literal-or-range-start-p parser)
               (parse-pattern-literal-or-range parser))
              (t
               (parse-constructor-pattern parser nil)))))
      (make-surface-named-pattern
       :name (token-lexeme name-token)
       :pattern pattern
       :span (span-between name-token (parser-peek parser -1))))))

(defun parse-pattern-or (parser allow-open-p)
  "parse an or-pattern `p1 | p2 | ...` or a single primary pattern"
  (let* ((start-tok (parser-peek parser))
         (first (parse-pattern-primary parser allow-open-p)))
    (if (parser-punctuator-p parser "|")
        (let ((alts (list first)))
          (loop while (parser-punctuator-p parser "|")
                do (parser-consume parser)
                   (push (parse-pattern-primary parser nil) alts))
          (let ((ordered (nreverse alts)))
            (make-surface-or-pattern
             :alternatives ordered
             :span (span-between start-tok (parser-peek parser -1)))))
        first)))

(defun parse-pattern (parser &key allow-open-p allow-annotation-p)
  "parse a pattern, optionally allowing open patterns or `pattern: Type` annotations"
  (let ((pattern (parse-pattern-or parser allow-open-p)))
    (if (and allow-annotation-p (parser-punctuator-p parser ":"))
        (progn
          (parser-consume parser)
          (values pattern (parse-expression parser)))
        (values pattern nil))))

(defun parse-pattern-primary (parser allow-open-p)
  "parse the leading pattern form"
  (let ((token (parser-peek parser)))
    (cond
     ((parser-punctuator-p parser "@")
      (cond
        ((token-punctuator-p (parser-peek parser 1) "{")
         (parse-record-pattern parser))
        ((token-punctuator-p (parser-peek parser 1) "[")
         (parse-list-pattern parser))
        ((eq (token-kind (parser-peek parser 1)) :identifier)
         (parse-constructor-pattern parser))
        (allow-open-p
         (let ((start-token (parser-consume parser)))
           (make-surface-open-pattern
            :name nil
            :span (token-span start-token))))
        (t
         (signal-parser-error
          parser
          "open pattern is only allowed in binding position"))))
     ((and (eq (token-kind token) :identifier)
           (token-punctuator-p (parser-peek parser 1) "@"))
      (if (and allow-open-p
               (token-punctuator-p (parser-peek parser 2) "="))
        (let ((name-token (parser-consume parser)))
          (parser-expect-punctuator parser "@")
          (make-surface-open-pattern
           :name (token-lexeme name-token)
           :span (span-between name-token (parser-peek parser -1))))
        (parse-named-pattern parser)))
     ((pattern-literal-or-range-start-p parser)
      (parse-pattern-literal-or-range parser))
     ((parser-punctuator-p parser "(")
      (parser-consume parser)
      (let ((inner (parse-pattern parser)))
        (parser-expect-punctuator parser ")")
        inner))
     ((parser-keyword-p parser "_")
      (parser-consume parser)
      (make-surface-wildcard-pattern :span (token-span token)))
     ((eq (token-kind token) :identifier)
      (if (and *pattern-nested-constructor-p*
               (or (token-punctuator-p (parser-peek parser 1) "(")
                   (and (plusp (length (token-lexeme token)))
                        (upper-case-p (char (token-lexeme token) 0))
                        (let ((next (parser-peek parser 1)))
                          (and (eq (token-kind next) :identifier)
                               (string= (token-lexeme next) "proof"))))))
          (parse-constructor-pattern parser nil)
          (let ((lexeme (token-lexeme token)))
            (parser-consume parser)
            (if (and *pattern-nested-constructor-p*
                     (plusp (length lexeme))
                     (upper-case-p (char lexeme 0)))
                (make-surface-constructor-pattern
                 :name lexeme
                 :arguments nil
                 :span (token-span token))
                (make-surface-variable-pattern
                 :name lexeme
                 :span (token-span token))))))
     (t
      (signal-parser-error
       parser
       (format nil "expected a pattern, got ~S"
               (token-lexeme token)))))))

(defun parse-pattern-parameter (parser &key allow-open-p)
  "parse one pattern parameter with an optional type annotation"
  (let ((start-token (parser-peek parser)))
    (multiple-value-bind (pattern annotation)
        (parse-pattern parser
                       :allow-open-p allow-open-p
                       :allow-annotation-p t)
      (make-surface-pattern-parameter
       :pattern pattern
       :annotation annotation
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-pattern-parameter-list (parser &key allow-open-p)
  "parse a parenthesized comma-separated pattern parameter list"
  (parser-expect-punctuator parser "(")
  (let ((parameters '()))
    (unless (parser-punctuator-p parser ")")
      (loop
        (push (parse-pattern-parameter parser :allow-open-p allow-open-p)
              parameters)
        (if (parser-punctuator-p parser ",")
            (parser-consume parser)
            (return))))
    (parser-expect-punctuator parser ")")
    (nreverse parameters)))

(defun try-parse-pattern-parameter-list (parser &key allow-open-p)
  "attempt to parse pattern parameters, restoring the parser on failure"
  (let ((checkpoint (parser-index parser)))
    (handler-case
        (values (parse-pattern-parameter-list
                 parser :allow-open-p allow-open-p)
                t)
      (parser-error ()
        (setf (parser-index parser) checkpoint)
        (values nil nil)))))

(defun parse-grouped-expression (parser)
  "parse a single grouped expression"
  (parser-expect-punctuator parser "(")
  (let* ((*disallow-branches-p* nil)
         (expression (parse-expression parser)))
    (parser-expect-punctuator parser ")")
    expression))

(defun parse-lambda-from-parameters (parser parameters start-token
                                     implicit-parameters implicit-constraints
                                     result-annotation)
  "parse a lambda body after already parsed pattern parameters"
  (parser-expect-punctuator parser "=>")
  (let ((body (parse-expression parser (1+ +branches-priority+))))
    (make-surface-lambda
     :implicit-parameters implicit-parameters
     :implicit-constraints implicit-constraints
     :parameters parameters
     :result-annotation result-annotation
     :body body
     :span (span-between start-token (parser-peek parser -1)))))

(defun make-function-type-from-pattern-parameters
    (parser parameters result start-token
     implicit-parameters implicit-constraints)
  "convert pattern parameters into strict function type parameters"
  (let ((surface-parameters
          (mapcar
           (lambda (parameter)
             (let ((pattern (surface-pattern-parameter-pattern parameter))
                   (annotation
                     (surface-pattern-parameter-annotation parameter))
                   (span (surface-pattern-parameter-span parameter)))
               (unless (surface-variable-pattern-p pattern)
                 (signal-parser-error
                  parser
                  "patterns are not allowed in function type parameters"))
               (if annotation
                   (make-surface-parameter
                    :name (surface-variable-pattern-name pattern)
                    :annotation annotation
                    :span span)
                   (make-surface-parameter
                    :name nil
                    :annotation
                    (make-surface-variable
                     :name (surface-variable-pattern-name pattern)
                     :span (surface-variable-pattern-span pattern))
                    :span span))))
           parameters)))
    (make-surface-function-type
     :implicit-parameters implicit-parameters
     :implicit-constraints implicit-constraints
     :parameters surface-parameters
     :result result
     :span (span-between start-token (parser-peek parser -1)))))

(defun parse-arrow-form-after-parameters
    (parser parameters start-token implicit-parameters implicit-constraints)
  "parse a lambda or function type after a parsed pattern parameter list"
  (cond
    ((parser-punctuator-p parser "=>")
     (parse-lambda-from-parameters
      parser parameters start-token
      implicit-parameters implicit-constraints nil))
    ((parser-punctuator-p parser "->")
     (parser-consume parser)
     (let ((result (parse-expression parser +function-type-priority+)))
       (if (parser-punctuator-p parser "=>")
           (parse-lambda-from-parameters
            parser parameters start-token
            implicit-parameters implicit-constraints result)
           (make-function-type-from-pattern-parameters
            parser parameters result start-token
            implicit-parameters implicit-constraints))))
    (t nil)))

(defun try-parse-strict-function-type (parser start-token checkpoint)
  (setf (parser-index parser) checkpoint)
  (handler-case
      (let ((parameters (parse-function-type-parameter-list parser)))
        (if (parser-punctuator-p parser "->")
            (progn
              (parser-consume parser)
              (let ((result
                      (parse-expression parser +function-type-priority+)))
                (make-surface-function-type
                 :implicit-parameters nil
                 :implicit-constraints nil
                 :parameters parameters
                 :result result
                 :span (span-between start-token
                                     (parser-peek parser -1)))))
            (progn
              (setf (parser-index parser) checkpoint)
              nil)))
    (parser-error ()
      (setf (parser-index parser) checkpoint)
      nil)))

(defun parse-parenthesized-expression-or-lambda (parser)
  "parse a grouped expression, pattern lambda, or function type"
  (let ((start-token (parser-peek parser))
        (checkpoint (parser-index parser)))
    (multiple-value-bind (parameters success)
        (try-parse-pattern-parameter-list parser :allow-open-p nil)
      (if success
          (let ((node
                  (parse-arrow-form-after-parameters
                   parser parameters start-token nil nil)))
            (if node
                node
                (progn
                  (setf (parser-index parser) checkpoint)
                  (parse-grouped-expression parser))))
          (or (try-parse-strict-function-type
               parser start-token checkpoint)
              (progn
                (setf (parser-index parser) checkpoint)
                (parse-grouped-expression parser)))))))

;;; implicit parameter sequence

(defun parse-implicit-parameter (parser)
  "parse one implicit parameter with an optional annotation"
  (let ((start-token (parser-peek parser)))
    (multiple-value-bind (pattern annotation)
        (parse-pattern parser :allow-annotation-p t)
      (make-surface-pattern-parameter
       :pattern pattern
       :annotation annotation
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-implicit-list (parser)
  "parse implicit parameters and list-level constraints"
  (let ((start-token (parser-expect-punctuator parser "<"))
        (parameters '())
        (constraints '())
        (*infix-terminators* (cons ">" *infix-terminators*)))
    (declare (ignore start-token))
    (when (parser-punctuator-p parser ">")
      (signal-parser-error parser "implicit parameter list must not be empty"))
    (loop
     (push (parse-implicit-parameter parser) parameters)
     (if (parser-punctuator-p parser ",")
       (parser-consume parser)
       (return)))
    (when (parser-punctuator-p parser "|")
      (parser-consume parser)
      (loop
       (push (parse-expression parser) constraints)
       (if (parser-punctuator-p parser "&")
         (parser-consume parser)
         (return))))
    (parser-expect-punctuator parser ">")
    (values (nreverse parameters) (nreverse constraints))))

(defun parse-function-type-parameter (parser)
  "parse one strict function type parameter entry"
  (let ((start-token (parser-peek parser)))
    (cond
      ((and (eq (token-kind start-token) :identifier)
            (token-punctuator-p (parser-peek parser 1) ":"))
       (let ((name-token (parser-consume parser)))
         (parser-expect-punctuator parser ":")
         (let ((annotation (parse-expression parser)))
           (make-surface-parameter
            :name (token-lexeme name-token)
            :annotation annotation
            :span (span-between start-token (parser-peek parser -1))))))
      (t
       (let ((annotation (parse-expression parser)))
         (make-surface-parameter
          :name nil
          :annotation annotation
          :span (span-between start-token (parser-peek parser -1))))))))

(defun parse-function-type-parameter-list (parser)
  "parse a parenthesized strict function type parameter list"
  (parser-expect-punctuator parser "(")
  (let ((parameters '()))
    (unless (parser-punctuator-p parser ")")
      (loop
        (push (parse-function-type-parameter parser) parameters)
        (if (parser-punctuator-p parser ",")
            (parser-consume parser)
            (return))))
    (parser-expect-punctuator parser ")")
    (nreverse parameters)))

(defun parse-function-heading (parser)
  "parse implicit parameters and their function heading"
  (let ((start-token (parser-peek parser)))
    (multiple-value-bind (parameters constraints)
        (parse-implicit-list parser)
      (unless (parser-punctuator-p parser "(")
        (signal-parser-error parser "expected '(' after implicit parameters"))
      (let ((checkpoint (parser-index parser))
            (parameters-parsed-p nil))
        (handler-case
            (multiple-value-bind (pattern-parameters success)
                (try-parse-pattern-parameter-list parser :allow-open-p nil)
              (if success
                  (let ((node (progn
                                (setf parameters-parsed-p t)
                                (parse-arrow-form-after-parameters
                                 parser pattern-parameters start-token
                                 parameters constraints))))
                    (unless node
                      (signal-parser-error
                       parser
                       "implicit function heading requires '=>' or '->'"))
                    node)
                  (progn
                    (setf (parser-index parser) checkpoint)
                    (let ((surface-parameters
                            (parse-function-type-parameter-list parser)))
                      (parser-expect-punctuator parser "->")
                      (let ((result
                              (parse-expression parser +function-type-priority+)))
                        (make-surface-function-type
                         :implicit-parameters parameters
                         :implicit-constraints constraints
                         :parameters surface-parameters
                         :result result
                         :span (span-between start-token
                                             (parser-peek parser -1))))))))
          (parser-error (condition)
            (when parameters-parsed-p
              (error condition))
            (setf (parser-index parser) checkpoint)
            (when (parser-punctuator-p parser "(")
              (let ((body (parse-grouped-expression parser)))
                (return-from parse-function-heading
                  (make-surface-lambda
                   :implicit-parameters parameters
                   :implicit-constraints constraints
                   :parameters nil
                   :result-annotation nil
                   :body body
                   :span (span-between start-token
                                       (parser-peek parser -1))
                   :grouped-body-p t))))
            (signal-parser-error
             parser
             "implicit function heading requires '=>' or '->'")))))))

;;; function application

(defun parse-branches (parser left start-token)
  "parse ordered lambda branches"
  (let ((branches
         (cond
          ((surface-lambda-p left)
           (list left))
          ((surface-branches-p left)
           (surface-branches-branches left))
          (t
           (signal-parser-error parser "branches must start with a lambda")))))
    (parser-expect-punctuator parser "<|")
    (let ((right (parse-expression parser +branches-priority+)))
      (cond
       ((surface-lambda-p right)
        (make-surface-branches
         :branches (append branches (list right))
         :span (span-between start-token (parser-peek parser -1))))
       ((surface-branches-p right)
        (make-surface-branches
         :branches (append branches (surface-branches-branches right))
         :span (span-between start-token (parser-peek parser -1))))
       (t
        (signal-parser-error parser "each branch must be a lambda"))))))

(defun parse-implicit-application (parser left start-token)
  "parse an implicit application after its function expression"
  (parser-expect-punctuator parser "<")
  (when (parser-punctuator-p parser ">")
    (signal-parser-error parser "implicit argument list must not be empty"))
  (let ((arguments '())
        (*infix-terminators* (cons ">" *infix-terminators*)))
    (loop
     (push (parse-expression parser) arguments)
     (if (parser-punctuator-p parser ",")
       (parser-consume parser)
       (return)))
    (let ((end-token (parser-expect-punctuator parser ">")))
      (make-surface-implicit-application
       :function left
       :arguments (nreverse arguments)
       :span (span-between start-token end-token)))))

(defun try-parse-implicit-application (parser left start-token)
  "try an implicit application followed by a call, or restore the parser"
  (let ((checkpoint (parser-index parser)))
    (handler-case
        (let ((node (parse-implicit-application parser left start-token)))
          (if (parser-punctuator-p parser "(")
            node
            (progn
              (setf (parser-index parser) checkpoint)
              nil)))
      (parser-error ()
                    (setf (parser-index parser) checkpoint)
                    nil))))

(defun parse-application (parser left start-token)
  "parse a function application after its function expression"
  (parser-expect-punctuator parser "(")
  (let ((arguments '())
        (*disallow-branches-p* nil))
    (unless (parser-punctuator-p parser ")")
      (loop
       (push (parse-expression parser) arguments)
       (if (parser-punctuator-p parser ",")
         (parser-consume parser)
         (return))))

    (let ((end-token (parser-expect-punctuator parser ")")))
      (make-surface-application
       :function left
       :arguments (nreverse arguments)
       :span (span-between start-token end-token)))))

;;; lambda

(defun parse-function-arrow (parser left start-token)
  "parse a function type after an unparenthesized parameter type"
  (let ((parameter
          (make-surface-parameter
           :name nil
           :annotation left
           :span (span-between start-token (parser-peek parser -1)))))
    (parser-expect-punctuator parser "->")
    (let ((result (parse-expression parser +function-type-priority+)))
      (make-surface-function-type
       :implicit-parameters nil
       :implicit-constraints nil
       :parameters (list parameter)
       :result result
       :span (span-between start-token (parser-peek parser -1))))))

(defun make-variable-pattern (name span)
  "convert a name into a variable or wildcard pattern"
  (if (string= name "_")
    (make-surface-wildcard-pattern :span span)
    (make-surface-variable-pattern :name name :span span)))

(defun make-lambda-variable-parameter (name annotation span)
  "make a lambda parameter from a name and optional annotation"
  (make-surface-pattern-parameter
   :pattern (make-variable-pattern name span)
   :annotation annotation
   :span span))

(defun lambda-parameters (parser left)
  "convert a lambda pre-arrow expression into pattern parameters"
  (cond
   ((surface-variable-p left)
    (list (make-lambda-variable-parameter
           (surface-variable-name left)
           nil
           (surface-variable-span left))))
   ((surface-function-type-p left)
    (mapcar
     (lambda (parameter)
       (cond
        ((surface-parameter-name parameter)
         (make-lambda-variable-parameter
          (surface-parameter-name parameter)
          (surface-parameter-annotation parameter)
          (surface-parameter-span parameter)))
        ((surface-variable-p (surface-parameter-annotation parameter))
         (make-lambda-variable-parameter
          (surface-variable-name
           (surface-parameter-annotation parameter))
          nil
          (surface-parameter-span parameter)))
        (t
         (signal-parser-error
          parser
          "lambda parameters must be identifiers or patterns"))))
     (surface-function-type-parameters left)))
   (t
    (signal-parser-error parser "invalid lambda parameter list"))))

(defun parse-lambda (parser left start-token &optional implicit-parameters implicit-constraints result-annotation)
  "parse a lambda after an unparenthesized parameter expression"
  (let* ((parameters (lambda-parameters parser left))
         (result-annotation (if (surface-function-type-p left)
                              (surface-function-type-result left)
                              result-annotation)))
    (when (surface-function-type-p left)
      (setf implicit-parameters
            (surface-function-type-implicit-parameters left)
            implicit-constraints
            (surface-function-type-implicit-constraints left)))
    (parse-lambda-from-parameters
     parser parameters start-token
     implicit-parameters implicit-constraints result-annotation)))

(defun parse-section (parser)
  "parse a section lambda expression"
  (let ((start-token (parser-expect-punctuator parser "`")))
    (let ((body (parse-expression parser)))
      (let ((end-token (parser-expect-punctuator parser "`")))
        (make-surface-section
         :body body
         :span (span-between start-token
                             end-token))))))

;;; choice type

(defun parse-constructor (parser)
  "parse a constructor of choice type"
  (let ((start-token (parser-peek parser))
        (unique-p (when (parser-keyword-p parser "newtype")
                    (parser-consume parser)
                    t))
        (name-token (parser-peek parser)))
    (unless (eq (token-kind name-token) :identifier)
      (signal-parser-error
       parser
       (format nil
               "expected a constructor name, got ~S"
               (token-lexeme name-token))))
    (when (parser-keyword-p parser "newtype")
      (signal-parser-error
       parser
       "expected a constructor name after 'newtype'"))
    (parser-consume parser)
    (let ((payload-types '())
          (payload-names '())
          (payload-name-spans '())
          (proof-types '()))
      (when (parser-punctuator-p parser "(")
        (parser-consume parser)
        (when (parser-punctuator-p parser ")")
          (signal-parser-error
           parser
           "payload of the constructor must not be empty"))
        (loop until (parser-punctuator-p parser ")")
              do (if (and (eq (token-kind (parser-peek parser)) :identifier)
                          (not (surface-keyword-name-p
                                (token-lexeme (parser-peek parser))))
                          (token-punctuator-p (parser-peek parser 1) ":"))
                     (let ((param-token (parser-consume parser)))
                       (parser-expect-punctuator parser ":")
                       (push (token-lexeme param-token) payload-names)
                       (push (token-span param-token) payload-name-spans)
                       (push (parse-expression parser) payload-types))
                     (progn
                       (push nil payload-names)
                       (push nil payload-name-spans)
                       (push (parse-expression parser) payload-types)))
                 (if (parser-punctuator-p parser ",")
                     (parser-consume parser)
                     (return)))
        (parser-expect-punctuator parser ")"))
      (when (parser-keyword-p parser "proof")
        (parser-consume parser)
        (parser-expect-punctuator parser "{")
        (when (parser-punctuator-p parser "}")
          (signal-parser-error
           parser
           "constructor proof block must not be empty"))
        (loop until (parser-punctuator-p parser "}")
              do (push (parse-expression parser) proof-types)
                 (when (parser-punctuator-p parser "=")
                   (signal-parser-error
                    parser
                    "constructor proof declaration cannot have an explicit proof term"))
                 (if (parser-punctuator-p parser ",")
                     (parser-consume parser)
                     (return)))
        (parser-expect-punctuator parser "}"))
      (make-surface-constructor
       :name (token-lexeme name-token)
       :payload-types (nreverse payload-types)
       :payload-names (nreverse payload-names)
       :payload-name-spans (nreverse payload-name-spans)
       :proof-types (nreverse proof-types)
       :unique-p unique-p
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defvar *parser-recovering-errors* nil
  "When non-NIL during recovering parse, holds a cons cell whose CAR collects nested parser errors.")

(defun parser-record-recovery-error (condition)
  (when *parser-recovering-errors*
    (push condition (car *parser-recovering-errors*))))

(defun recover-brace-item (parser item-start error-line)
  "Advance PARSER past a malformed entry inside a brace-delimited block without consuming the enclosing '}'."
  (let* ((tokens (parser-tokens parser))
         (depth (bracket-depth-between tokens item-start (parser-index parser))))
    (when (and (= item-start (parser-index parser))
               (not (parser-eof-p parser))
               (not (parser-punctuator-p parser "}")))
      (let ((delta (token-bracket-delta (parser-peek parser))))
        (setf depth (max 0 (+ depth delta))))
      (parser-consume parser))
    (loop
      (when (parser-eof-p parser)
        (return))
      (let ((tok (parser-peek parser)))
        (when (<= depth 0)
          (cond
            ((parser-punctuator-p parser "}")
             (return))
            ((parser-punctuator-p parser ",")
             (parser-consume parser)
             (return))
            ((and (> (parser-index parser) item-start)
                  (> (token-line tok) error-line)
                  (or (parser-keyword-p parser "impl")
                      (token-starts-module-item-p tokens (parser-index parser))))
             (return))))
        (let ((next-depth (+ depth (token-bracket-delta tok))))
          (when (< next-depth 0)
            (return))
          (setf depth next-depth)
          (parser-consume parser))))))

(defun parser-consume-closing-brace (parser)
  "Consume '}' or record a recovery error at EOF when recovering."
  (if (and *parser-recovering-errors* (parser-eof-p parser))
      (let ((tok (parser-peek parser)))
        (parser-record-recovery-error
         (make-condition 'parser-error
                         :message "expected \"}\", got end of file"
                         :token tok))
        tok)
      (parser-expect-punctuator parser "}")))

(defun parse-choice (parser)
  "parse a choice type define expression"
  (let ((start-token (parser-peek parser))
        (constructors '())
        (*infix-terminators* (remove ">" *infix-terminators*
                                     :test #'string= :count 1)))
    (parser-consume parser)
    (parser-expect-punctuator parser "{")
    (loop
      until (or (parser-punctuator-p parser "}")
                (and *parser-recovering-errors* (parser-eof-p parser)))
      do (if *parser-recovering-errors*
             (let ((item-start (parser-index parser)))
               (handler-case
                   (progn
                     (push (parse-constructor parser) constructors)
                     (when (parser-punctuator-p parser ",")
                       (parser-consume parser)))
                 (parser-error (condition)
                   (parser-record-recovery-error condition)
                   (recover-brace-item
                    parser item-start
                    (token-line (parser-error-token condition))))))
             (progn
               (push (parse-constructor parser) constructors)
               (when (parser-punctuator-p parser ",")
                 (parser-consume parser)))))
    (parser-consume-closing-brace parser)
    (make-surface-choice
     :constructors (nreverse constructors)
     :span (span-between start-token
                         (parser-peek parser -1)))))

;;; record type

(defun parse-combination (parser)
  "parse combination, record spread update, or combination type expression"
  (let ((start-token (parser-expect-punctuator parser "{"))
        (items '())
        (*disallow-branches-p* nil)
        (*infix-terminators* (remove ">" *infix-terminators*
                                     :test #'string= :count 1)))
    (when (parser-punctuator-p parser "...")
      (parser-consume parser)
      (let ((base (parse-expression parser))
            (updates '())
            (seen '()))
        (when (parser-punctuator-p parser ",")
          (parser-consume parser))
        (loop until (or (parser-punctuator-p parser "}")
                        (and *parser-recovering-errors* (parser-eof-p parser)))
              do (if *parser-recovering-errors*
                     (let ((item-start (parser-index parser)))
                       (handler-case
                           (progn
                             (when (parser-punctuator-p parser "...")
                               (signal-parser-error
                                parser
                                "record spread supports only one leading '...base' entry"))
                             (let ((item (parse-item parser)))
                               (unless (surface-binding-p item)
                                 (signal-parser-error
                                  parser
                                  "record spread update entries must be 'key = value' bindings"))
                               (when (surface-binding-recursive-p item)
                                 (signal-parser-error
                                  parser
                                  "record spread update entries cannot use '<-'"))
                               (when (surface-binding-annotation item)
                                 (signal-parser-error
                                  parser
                                  "record spread update entries cannot have type annotations"))
                               (let ((name (surface-binding-name item)))
                                 (when (member name seen :test #'string=)
                                   (signal-parser-error
                                    parser
                                    (format nil "duplicate record update field ~S" name)))
                                 (push name seen)
                                 (push item updates)))
                             (when (parser-punctuator-p parser ",")
                               (parser-consume parser)))
                         (parser-error (condition)
                           (parser-record-recovery-error condition)
                           (recover-brace-item
                            parser item-start
                            (token-line (parser-error-token condition))))))
                     (progn
                       (when (parser-punctuator-p parser "...")
                         (signal-parser-error
                          parser
                          "record spread supports only one leading '...base' entry"))
                       (let ((item (parse-item parser)))
                         (unless (surface-binding-p item)
                           (signal-parser-error
                            parser
                            "record spread update entries must be 'key = value' bindings"))
                         (when (surface-binding-recursive-p item)
                           (signal-parser-error
                            parser
                            "record spread update entries cannot use '<-'"))
                         (when (surface-binding-annotation item)
                           (signal-parser-error
                            parser
                            "record spread update entries cannot have type annotations"))
                         (let ((name (surface-binding-name item)))
                           (when (member name seen :test #'string=)
                             (signal-parser-error
                              parser
                              (format nil "duplicate record update field ~S" name)))
                           (push name seen)
                           (push item updates)))
                       (when (parser-punctuator-p parser ",")
                         (parser-consume parser)))))
        (let ((end-token (parser-consume-closing-brace parser)))
          (return-from parse-combination
            (make-surface-record-update
             :base base
             :updates (nreverse updates)
             :span (span-between start-token end-token))))))
    (loop until (or (parser-punctuator-p parser "}")
                    (and *parser-recovering-errors* (parser-eof-p parser)))
          do (if *parser-recovering-errors*
                 (let ((item-start (parser-index parser)))
                   (handler-case
                       (progn
                         (when (parser-punctuator-p parser "...")
                           (signal-parser-error
                            parser
                            "record spread '...base' must appear first in a record literal"))
                         (push (parse-item parser) items)
                         (when (parser-punctuator-p parser ",")
                           (parser-consume parser)))
                     (parser-error (condition)
                       (parser-record-recovery-error condition)
                       (recover-brace-item
                        parser item-start
                        (token-line (parser-error-token condition))))))
                 (progn
                   (when (parser-punctuator-p parser "...")
                     (signal-parser-error
                      parser
                      "record spread '...base' must appear first in a record literal"))
                   (push (parse-item parser) items)
                   (when (parser-punctuator-p parser ",")
                     (parser-consume parser)))))
    (let ((end-token (parser-consume-closing-brace parser))
          (items (nreverse items)))
      (if (and items
               (every #'surface-signature-p items))
        (make-surface-combination-type
         :keys items
         :span (span-between start-token
                             end-token))
        (make-surface-combination
         :keys items
         :span (span-between start-token
                             end-token))))))

(defun parse-newtype (parser)
  "parse a newtype expression"
  (let ((start-token (parser-consume parser)))
    (let ((type (parse-expression parser +postfix-priority+)))
      (make-surface-newtype
       :type type
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-total (parser)
  "parse a total function type expression"
  (let ((start-token (parser-consume parser)))
    (let ((type (parse-expression parser +postfix-priority+)))
      (make-surface-total
       :type type
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-as (parser left start-token)
  "parse an as expression after its expression"
  (parser-consume parser)
  (let ((type (parse-expression parser (1+ +as-priority+))))
    (make-surface-as
     :expression left
     :type type
     :span (span-between start-token
                         (parser-peek parser -1)))))

(defun parse-projection (parser left start-token)
  "parse a key's projection after the combination"
  (parser-expect-punctuator parser ".")
  (let ((key-token (parser-peek parser)))
    (unless (eq (token-kind key-token) :identifier)
      (signal-parser-error
       parser
       (format nil
               "expected a key after '.', got ~S"
               (token-lexeme key-token))))
    (parser-consume parser)
    (make-surface-projection
     :object left
     :key (token-lexeme key-token)
     :key-span (token-span key-token)
     :span (span-between start-token key-token))))

(defun parse-expression-raw (source)
  "parse a source string into a surface expression"
  (let ((parser (make-parser :tokens (tokenize source))))
    (let ((expression (parse-expression parser)))
      (unless (parser-eof-p parser)
        (signal-parser-error
         parser
         (format nil
                 "unexpected token ~S"
                 (token-lexeme (parser-peek parser)))))
      expression)))

;;; sequence literal

(defun parse-sequence (parser)
  "parse a sequence literal `[a, b]` or list/vect spread `[a, b, ...rest]`"
  (let ((start-token (parser-expect-punctuator parser "["))
        (elements '())
        (tail nil)
        (*disallow-branches-p* nil)
        (*infix-terminators* (remove ">" *infix-terminators*
                                     :test #'string= :count 1)))
    (unless (parser-punctuator-p parser "]")
      (loop
        (cond
          ((parser-punctuator-p parser "...")
           (parser-consume parser)
           (setf tail (parse-expression parser))
           (when (parser-punctuator-p parser ",")
             (parser-consume parser)
             (unless (parser-punctuator-p parser "]")
               (signal-parser-error
                parser
                "spread element '...tail' must be the last element of a sequence")))
           (return))
          (t
           (push (parse-expression parser) elements)
           (if (parser-punctuator-p parser ",")
               (progn
                 (parser-consume parser)
                 (when (parser-punctuator-p parser "]")
                   (return)))
               (return))))))

    (let ((end-token (parser-expect-punctuator parser "]")))
      (make-surface-sequence
       :elements (nreverse elements)
       :tail tail
       :span (span-between start-token end-token)))))

;;; basic expression

(defun parse-mutual (parser)
  "parse a mutual definition block"
  (let ((start-token (parser-expect-keyword parser "mutual"))
        (items '()))
    (parser-expect-punctuator parser "{")
    (loop until (or (parser-punctuator-p parser "}")
                    (and *parser-recovering-errors* (parser-eof-p parser)))
          do (if *parser-recovering-errors*
                 (let ((item-start (parser-index parser)))
                   (handler-case
                       (progn
                         (cond
                           ((parser-keyword-p parser "proof")
                            (signal-parser-error
                             parser
                             "proof blocks are not allowed inside mutual blocks; place proof after the mutual block"))
                           ((parser-keyword-p parser "impl")
                            (push (parse-instance-binding parser) items))
                           (t
                            (push (parse-item parser) items)))
                         (when (parser-punctuator-p parser ",")
                           (parser-consume parser)))
                     (parser-error (condition)
                       (parser-record-recovery-error condition)
                       (recover-brace-item
                        parser item-start
                        (token-line (parser-error-token condition))))))
                 (progn
                   (cond
                     ((parser-keyword-p parser "proof")
                      (signal-parser-error
                       parser
                       "proof blocks are not allowed inside mutual blocks; place proof after the mutual block"))
                     ((parser-keyword-p parser "impl")
                      (push (parse-instance-binding parser) items))
                     (t
                      (push (parse-item parser) items)))
                   (when (parser-punctuator-p parser ",")
                     (parser-consume parser)))))
    (parser-consume-closing-brace parser)
    (make-surface-mutual
     :items (nreverse items)
     :span (span-between start-token (parser-peek parser -1)))))

(defun parse-interface-heading (parser)
  "parse interface parameters and list-level constraints"
  (let ((entries '())
        (constraints '()))
    (parser-expect-punctuator parser "(")
    (unless (parser-punctuator-p parser ")")
      (loop
       (push (parse-function-type-parameter parser) entries)
       (if (parser-punctuator-p parser ",")
         (parser-consume parser)
         (return))))
    (when (parser-punctuator-p parser "|")
      (parser-consume parser)
      (loop
       (push (parse-expression parser) constraints)
       (if (parser-punctuator-p parser "&")
         (parser-consume parser)
         (return))))
    (parser-expect-punctuator parser ")")
    (values (nreverse entries)
            (nreverse constraints))))

(defun parse-interface (parser)
  "parse an interface expression"
  (let ((start-token (parser-expect-keyword parser "interface")))
    (multiple-value-bind (parameters constraints)
                         (parse-interface-heading parser)
                         (parser-expect-punctuator parser "=>")
                         (let ((body (parse-combination parser)))
                           (make-surface-interface
                            :parameters parameters
                            :constraints constraints
                            :body body
                            :span (span-between start-token (parser-peek parser -1)))))))

(defun parse-let (parser &optional (min-binding-power 0))
  "parse a let expression"
  (declare (ignore min-binding-power))
  (let* ((start-token (parser-expect-keyword parser "let"))
         (threaded-p
           (when (and (parser-punctuator-p parser "!")
                      (token-immediately-follows-p
                       start-token (parser-peek parser)))
             (parser-consume parser)
             t)))
    (multiple-value-bind (pattern type-annotation)
        (parse-pattern parser :allow-open-p t :allow-annotation-p t)
      (parser-expect-punctuator parser "=")
      (let* ((value (let ((*disallow-branches-p* nil))
                      (parse-expression parser)))
             (else-token
               (when (parser-keyword-p parser "else")
                 (parser-consume parser)))
             (else-handler-p
               (when (and else-token
                          (parser-punctuator-p parser "!")
                          (token-immediately-follows-p
                           else-token (parser-peek parser)))
                 (parser-consume parser)
                 t))
             (else-branch
               (when else-token
                 (if (and else-handler-p
                          (parser-punctuator-p parser "{"))
                     (let ((block-start (parser-peek parser)))
                       (multiple-value-bind (branches end-token)
                           (parse-branch-block parser block-start)
                         (make-surface-branches
                          :branches branches
                          :span (span-between block-start end-token)
                          :block-p t)))
                     (let ((*disallow-branches-p* nil))
                       (parse-expression parser))))))
        (parser-expect-keyword parser "in")
        (let ((body (parse-expression parser (1+ +where-priority+))))
          (make-surface-let
           :pattern pattern
           :type-annotation type-annotation
           :value value
           :else-branch else-branch
           :else-handler-p else-handler-p
           :body body
           :span (span-between start-token (parser-peek parser -1))
           :threaded-p threaded-p))))))

(defun parse-rewrite-block (parser)
  "parse a sequential rewrite block after the rewrite keyword"
  (let ((start-token (parser-expect-keyword parser "rewrite"))
        (items '()))
    (parser-expect-punctuator parser "{")
    (loop until (parser-punctuator-p parser "}")
          do (push (parse-expression parser) items)
          (when (parser-punctuator-p parser ",")
            (parser-consume parser)))
    (let* ((end-token (parser-expect-punctuator parser "}"))
           (items (nreverse items)))
      (unless (>= (length items) 2)
        (error 'parser-error
               :message
               "rewrite block expects at least one proof and a final expression"
               :token start-token))
      (make-surface-rewrite-block
       :steps (butlast items)
       :final (car (last items))
       :span (span-between start-token end-token)))))

(defun parse-bare-pattern-lambda (parser)
  "parse an unparenthesized single-pattern lambda"
  (let* ((start-token (parser-peek parser))
         (pattern (parse-pattern parser :allow-open-p t))
         (param (make-surface-pattern-parameter
                 :pattern pattern
                 :span (surface-span pattern))))
    (parse-lambda-from-parameters parser (list param) start-token nil nil nil)))

(defun try-parse-bare-pattern-lambda (parser)
  "try parsing a bare single-pattern lambda (e.g. `'n' => ...`, `..1 => ...`, `'a' | 'b' => ...`);
restore parser position and return NIL if not followed by `=>`."
  (let ((checkpoint (parser-index parser))
        (start-token (parser-peek parser)))
    (let ((pattern
            (handler-case
                (let ((candidate (parse-pattern parser :allow-open-p t)))
                  (if (parser-punctuator-p parser "=>")
                      candidate
                      (progn
                        (setf (parser-index parser) checkpoint)
                        nil)))
              (parser-error ()
                (setf (parser-index parser) checkpoint)
                nil))))
      (when pattern
        (let ((param (make-surface-pattern-parameter
                      :pattern pattern
                      :span (surface-span pattern))))
          (parse-lambda-from-parameters parser (list param) start-token nil nil nil))))))

(defun parse-branch-block-entry (parser)
  "parse a single branch entry inside match { ... } or else! { ... }"
  (let ((start-token (parser-peek parser)))
    (cond
      ((parser-punctuator-p parser "(")
       (let ((parameters (parse-pattern-parameter-list parser :allow-open-p t)))
         (parser-expect-punctuator parser "=>")
         (let ((*disallow-branches-p* t))
           (let ((body (parse-expression parser)))
             (make-surface-lambda
              :parameters parameters
              :body body
              :span (span-between start-token (parser-peek parser -1)))))))
      (t
       (let* ((pattern (parse-pattern parser :allow-open-p t))
              (param (make-surface-pattern-parameter
                      :pattern pattern
                      :span (surface-span pattern))))
         (parser-expect-punctuator parser "=>")
         (let ((*disallow-branches-p* t))
           (let ((body (parse-expression parser)))
             (make-surface-lambda
              :parameters (list param)
              :body body
              :span (span-between start-token (parser-peek parser -1))))))))))

(defun parse-branch-block (parser start-token)
  "parse a brace-delimited comma-separated branch block { pat => body, ... }"
  (declare (ignore start-token))
  (parser-expect-punctuator parser "{")
  (let ((branches '()))
    (loop until (parser-punctuator-p parser "}")
          do (push (parse-branch-block-entry parser) branches)
             (cond
               ((parser-punctuator-p parser ",")
                (parser-consume parser))
               ((parser-punctuator-p parser "}")
                (return))
               (t
                (signal-parser-error
                 parser
                 (format nil
                         "expected ',' or '}' after branch, got ~S"
                         (token-lexeme (parser-peek parser)))))))
    (let ((end-token (parser-expect-punctuator parser "}")))
      (values (nreverse branches) end-token))))

(defun parse-match (parser)
  "parse a match expression: match (e1, ...) { pat => body, ... }"
  (let ((start-token (parser-expect-keyword parser "match")))
    (parser-expect-punctuator parser "(")
    (let ((scrutinees '()))
      (unless (parser-punctuator-p parser ")")
        (loop
          (let ((*disallow-branches-p* nil))
            (push (parse-expression parser) scrutinees))
          (if (parser-punctuator-p parser ",")
              (progn
                (parser-consume parser)
                (when (parser-punctuator-p parser ")")
                  (return)))
              (return))))
      (when (null scrutinees)
        (signal-parser-error
         parser
         "match expression requires at least one scrutinee"))
      (parser-expect-punctuator parser ")")
      (multiple-value-bind (branches end-token)
          (parse-branch-block parser start-token)
        (make-surface-match
         :scrutinees (nreverse scrutinees)
         :branches branches
         :span (span-between start-token end-token))))))

(defun parse-do (parser)
  "parse a do block"
  (let ((start-token (parser-expect-keyword parser "do")))
    (parser-expect-punctuator parser "(")
    (let ((tokens '()))
      (unless (parser-punctuator-p parser ")")
        (loop
          (let ((name-token (parser-peek parser)))
            (unless (eq (token-kind name-token) :identifier)
              (signal-parser-error
               parser
               (format nil
                       "expected a token name in do header, got ~S"
                       (token-lexeme name-token))))
            (parser-consume parser)
            (push (make-surface-do-token
                   :name (token-lexeme name-token)
                   :span (token-span name-token))
                  tokens)
            (if (parser-punctuator-p parser ",")
                (parser-consume parser)
                (return)))))
      (when (null tokens)
        (signal-parser-error
         parser
         "do block requires at least one token name"))
      (parser-expect-punctuator parser ")")
      (parser-expect-punctuator parser "{")
      (let* ((*disallow-branches-p* nil)
             (body (parse-expression parser))
             (end-token (parser-expect-punctuator parser "}")))
        (make-surface-do
         :tokens (nreverse tokens)
         :body body
         :span (span-between start-token end-token))))))

(defun parse-where (parser left start-token)
  "parse a where expression after its body"
  (parser-expect-keyword parser "where")
  (if (parser-punctuator-p parser "{")
    (let ((target (parse-combination parser)))
      (when (surface-record-update-p target)
        (signal-parser-error
         parser
         "record spread update is not allowed in where"))
      (when (some #'surface-pattern-binding-p
                  (surface-combination-keys target))
        (signal-parser-error
         parser
         "pattern bindings are not allowed in where"))
      (make-surface-where
       :kind :bindings
       :target target
       :body left
       :span (span-between start-token (parser-peek parser -1))))
    (let ((target (parse-expression parser +postfix-priority+)))
      (when (or (surface-pattern-binding-p target)
                (surface-open-pattern-p target))
        (signal-parser-error
         parser
         "pattern matching is not allowed in where"))
      (make-surface-where
       :kind :open
       :target target
       :body left
       :span (span-between start-token (parser-peek parser -1))))))

(defun parse-hole (parser)
  "parse an anonymous or named hole"
  (let* ((token (parser-expect-punctuator parser "?"))
         (next (parser-peek parser))
         (adjacent-identifier-p
           (and (eq (token-kind next) :identifier)
                (= (token-line next) (token-line token))
                (= (token-column next) (+ (token-column token) 1)))))
    (if adjacent-identifier-p
        (let ((name-token (parser-consume parser)))
          (make-surface-hole
           :name (token-lexeme name-token)
           :span (span-between token name-token)))
        (make-surface-hole :name nil :span (token-span token)))))

(defun parse-impossible (parser)
  "parse an impossible branch"
  (let ((token (parser-expect-keyword parser "impossible")))
    (make-surface-impossible :span (token-span token))))

(defun parse-if (parser)
  "parse an if expression"
  (let ((start-token (parser-expect-keyword parser "if")))
    (let ((condition (parse-expression parser)))
      (parser-expect-keyword parser "then")
      (let ((then-branch (parse-expression parser)))
        (parser-expect-keyword parser "else")
        (let ((else-branch (parse-expression parser (1+ +where-priority+))))
          (make-surface-if
           :condition condition
           :then-branch then-branch
           :else-branch else-branch
           :span (span-between start-token
                               (parser-peek parser -1))))))))

(defun parse-multiplicity (parser)
  "parse a multiplicity annotation"
  (let ((start-token (parser-consume parser)))
    (let ((type (parse-expression parser +postfix-priority+)))
      (make-surface-multiplicity
       :kind (token-lexeme start-token)
       :type type
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-prefix-operator (parser)
  "parse a prefix operator and its operand"
  (let ((operator-token (parser-consume parser)))
    (let ((operand
           (parse-expression parser (1+ +prefix-priority+))))
      (make-surface-prefix
       :operator (token-lexeme operator-token)
       :operator-span (token-span operator-token)
       :operand operand
       :span (span-between operator-token
                           (parser-peek parser -1))))))

(defun parse-prefix (parser &optional (min-binding-power 0))
  "parse prefix expression"
  (let ((token (parser-peek parser)))
    (cond
     ((member (token-kind token)
              '(:integer :string :character))
      (or (try-parse-bare-pattern-lambda parser)
          (progn
            (parser-consume parser)
            (make-surface-literal
             :kind (token-kind token)
             :lexeme (token-lexeme token)
             :value (token-value token)
             :span (token-span token)))))
     ((eq (token-kind token) :float)
      (parser-consume parser)
      (make-surface-literal
       :kind :float
       :lexeme (token-lexeme token)
       :value (token-value token)
       :span (token-span token)))
     ((parser-keyword-p parser "choice")
      (parse-choice parser))
     ((parser-keyword-p parser "newtype")
      (parse-newtype parser))
     ((parser-keyword-p parser "if")
      (parse-if parser))
     ((parser-keyword-p parser "total")
      (parse-total parser))
     ((parser-keyword-p parser "let")
      (parse-let parser min-binding-power))
     ((parser-keyword-p parser "do")
      (parse-do parser))
     ((parser-keyword-p parser "match")
      (parse-match parser))
     ((parser-keyword-p parser "rewrite")
      (if (token-punctuator-p (parser-peek parser 1) "{")
          (parse-rewrite-block parser)
          (let ((token (parser-consume parser)))
            (make-surface-variable
             :name "rewrite"
             :span (token-span token)))))
     ((parser-keyword-p parser "decide")
      (let ((token (parser-consume parser)))
        (make-surface-variable
         :name "decide"
         :span (token-span token))))
     ((parser-keyword-p parser "interface")
      (parse-interface parser))
     ((parser-keyword-p parser "mutual")
      (parse-mutual parser))
     ((parser-keyword-p parser "import")
      (parse-import parser))
     ((parser-keyword-p parser "impl")
      (signal-parser-error
       parser
       "'impl' is only allowed as a top-level declaration ('impl Head = { ... }')"))
     ((parser-keyword-p parser "oracle")
      (signal-parser-error
       parser
       "'oracle' is only allowed as the right-hand side of a top-level declaration ('Name: Type = oracle')"))
     ((parser-keyword-p parser "impossible")
      (parse-impossible parser))
     ((or (parser-keyword-p parser "affine")
          (parser-keyword-p parser "linear")
          (parser-keyword-p parser "erase"))
      (parse-multiplicity parser))
     ((eq (token-kind token)
          :identifier)
      (or (and (token-punctuator-p (parser-peek parser 1) "@")
               (try-parse-bare-pattern-lambda parser))
          (progn
            (parser-consume parser)
            (make-surface-variable
             :name (token-lexeme token)
             :span (token-span token)))))
     ((parser-punctuator-p parser "(")
      (parse-parenthesized-expression-or-lambda parser))
     ((or (parser-punctuator-p parser "@")
          (parser-punctuator-p parser ".."))
      (parse-bare-pattern-lambda parser))
     ((parser-punctuator-p parser "<")
      (parse-function-heading parser))
     ((parser-punctuator-p parser "{")
      (parse-combination parser))
     ((parser-punctuator-p parser "[")
      (parse-sequence parser))
     ((parser-punctuator-p parser "`")
      (parse-section parser))
     ((parser-punctuator-p parser "?")
      (parse-hole parser))
     ((parser-punctuator-p parser "-")
      (or (and (eq (token-kind (parser-peek parser 1)) :integer)
               (try-parse-bare-pattern-lambda parser))
          (parse-prefix-operator parser)))
     ((or (parser-punctuator-p parser "!")
          (parser-punctuator-p parser "+"))
      (parse-prefix-operator parser))
     (t
      (signal-parser-error
       parser
       (format nil
               "expected an expression, got ~S"
               (token-lexeme token)))))))

(defun parse-infix-expression (parser left start-token min-binding-power)
  "parse an infix continuation, or return nil when none applies"
  (let* ((operator (parser-peek parser))
         (priority (infix-priority operator)))
    (when priority
      (destructuring-bind (left-power right-power) priority
                          (when (>= left-power min-binding-power)
                            (parser-consume parser)
                            (let ((right (parse-expression parser right-power)))
                              (make-surface-infix
                               :operator (token-lexeme operator)
                               :operator-span (token-span operator)
                               :left left
                               :right right
                               :span (span-between start-token
                                                   (parser-peek parser -1)))))))))

(defun parse-expression-step (parser left start-token min-binding-power)
  "parse one expression continuation and also returns whether parsing should continue"
  (let* ((rule (postfix-rule (parser-peek parser)))
         (implicit-node
          (when (and (parser-punctuator-p parser "<")
                     (>= +postfix-priority+
                         min-binding-power))
            (try-parse-implicit-application
             parser left start-token))))
    (cond
     ((parser-punctuator-p parser "<|")
      (if (or *disallow-branches-p*
              (< +branches-priority+ min-binding-power))
        (values left nil)
        (values (parse-branches parser left start-token) t)))
     ((parser-punctuator-p parser "->")
      (if (< +function-type-priority+ min-binding-power)
        (values left nil)
        (values (parse-function-arrow parser left start-token) t)))
     ((parser-punctuator-p parser "=>")
      (if (< +lambda-priority+ min-binding-power)
        (values left nil)
        (values (parse-lambda parser left start-token) t)))
     (implicit-node
      (values implicit-node t))
     (rule
      (destructuring-bind (priority parse-function) rule
                          (if (< priority min-binding-power)
                            (values left nil)
                            (values (funcall parse-function parser left start-token) t))))
     (t
      (let ((node (parse-infix-expression
                   parser left start-token min-binding-power)))
        (if node
          (values node t)
          (values left nil)))))))

(defun parse-expression (parser &optional (min-binding-power 0))
  "parse an expression with the given minimum binding power"
  (let* ((start-token (parser-peek parser))
         (left (parse-prefix parser min-binding-power)))
    (loop
     (multiple-value-bind (next continue-p)
                          (parse-expression-step parser left start-token min-binding-power)
                          (unless continue-p
                            (return left))
                          (setf left next)))))

;;; top level

(defun parse-import (parser)
  "parse an import expression"
  (let ((start-token (parser-expect-keyword parser "import")))
    (parser-expect-punctuator parser "(")
    (let ((path-token (parser-peek parser)))
      (unless (eq (token-kind path-token) :string)
        (signal-parser-error parser "expected a module path string"))
      (parser-consume parser)
      (let ((end-token (parser-expect-punctuator parser ")")))
        (make-surface-import
         :path (token-value path-token)
         :span (span-between start-token end-token))))))

(defun parse-import-impl (parser)
  "parse an import impl declaration"
  (let ((start-token (parser-expect-keyword parser "import")))
    (parser-expect-keyword parser "impl")
    (let ((path-token (parser-peek parser)))
      (unless (eq (token-kind path-token) :string)
        (signal-parser-error parser "expected a module path string"))
      (parser-consume parser)
      (make-surface-import-impl
       :path (token-value path-token)
       :span (span-between start-token path-token)))))

(defun parse-export-combination (parser)
  "parse a combination used by export"
  (let ((start-token (parser-expect-punctuator parser "{"))
        (items '())
        (*infix-terminators* (remove ">" *infix-terminators*
                                     :test #'string= :count 1)))
    (loop until (parser-punctuator-p parser "}")
          do (cond
              ((pattern-binding-start-p parser)
               (push (parse-pattern-binding parser) items))
              ((and (eq (token-kind (parser-peek parser)) :identifier)
                    (not (token-punctuator-p (parser-peek parser 1) ":"))
                    (not (token-punctuator-p (parser-peek parser 1) "="))
                    (not (token-punctuator-p (parser-peek parser 1) "<-")))
               (let ((name-token (parser-consume parser)))
                 (push (make-surface-binding
                        :name (token-lexeme name-token)
                        :annotation nil
                        :value (make-surface-variable
                                :name (token-lexeme name-token)
                                :span (token-span name-token))
                        :recursive-p nil
                        :span (token-span name-token))
                       items)))
              (t
               (push (parse-item parser) items)))
          (when (parser-punctuator-p parser ",")
            (parser-consume parser)))
    (let ((end-token (parser-expect-punctuator parser "}")))
      (make-surface-combination
       :keys (nreverse items)
       :span (span-between start-token end-token)))))

(defun parse-export (parser)
  "parse an export declaration"
  (let ((start-token (parser-expect-keyword parser "export"))
        (value (if (parser-punctuator-p parser "{")
                 (parse-export-combination parser)
                 (parse-expression parser))))
    (make-surface-export
     :value value
     :span (span-between start-token (parser-peek parser -1)))))

(defun parse-export-impl (parser)
  "parse an export impl re-export declaration"
  (let ((start-token (parser-expect-keyword parser "export")))
    (parser-expect-keyword parser "impl")
    (let ((path-token (parser-peek parser)))
      (unless (eq (token-kind path-token) :string)
        (signal-parser-error parser "expected a module path string"))
      (parser-consume parser)
      (make-surface-export-impl
       :path (token-value path-token)
       :span (span-between start-token path-token)))))

(defun parse-proof-clause (parser)
  "parse a clause inside a top-level proof block"
  (let ((label-token (parser-peek parser)))
    (unless (eq (token-kind label-token) :identifier)
      (signal-parser-error
       parser
       (format nil
               "expected 'ensures', 'acc', or 'decreases' clause in proof block, got ~S"
               (token-lexeme label-token))))
    (let ((label (token-lexeme label-token))
          (label-span (token-span label-token)))
      (cond
        ((string= label "ensures")
         (parser-consume parser)
         (let ((result-name nil)
               (result-name-span nil))
           (when (parser-punctuator-p parser "(")
             (parser-consume parser)
             (let ((name-token (parser-peek parser)))
               (unless (and (eq (token-kind name-token) :identifier)
                            (not (surface-keyword-name-p
                                  (token-lexeme name-token))))
                 (signal-parser-error
                  parser
                  (format nil
                          "expected a result binder name in ensures(...), got ~S"
                          (token-lexeme name-token))))
               (parser-consume parser)
               (setf result-name (token-lexeme name-token)
                     result-name-span (token-span name-token)))
             (parser-expect-punctuator parser ")"))
           (parser-expect-punctuator parser ":")
           (let* ((proposition (parse-expression parser))
                  (value (when (parser-punctuator-p parser "=")
                           (parser-consume parser)
                           (parse-expression parser))))
             (make-surface-proof-clause
              :kind :ensures
              :label-span label-span
              :result-name result-name
              :result-name-span result-name-span
              :proposition proposition
              :value value
              :span (span-between label-token (parser-peek parser -1))))))
        ((or (string= label "acc")
             (string= label "decreases"))
         (parser-consume parser)
         (parser-expect-punctuator parser "=")
         (let ((value (parse-expression parser)))
           (make-surface-proof-clause
            :kind (if (string= label "acc") :acc :decreases)
            :label-span label-span
            :result-name nil
            :result-name-span nil
            :proposition nil
            :value value
            :span (span-between label-token (parser-peek parser -1)))))
        (t
         (signal-parser-error
          parser
          (format nil
                  "expected 'ensures', 'acc', or 'decreases' clause in proof block, got ~S"
                  label)))))))

(defun parse-proof-block (parser)
  "parse a top-level proof fnName = { ... } [where { ... }] block"
  (let* ((start-token (parser-expect-keyword parser "proof"))
         (target-token (parser-peek parser))
         (*disallow-branches-p* nil)
         (*infix-terminators* (remove ">" *infix-terminators*
                                      :test #'string= :count 1)))
    (unless (and (eq (token-kind target-token) :identifier)
                 (not (surface-keyword-name-p (token-lexeme target-token))))
      (signal-parser-error
       parser
       (format nil "expected a function name after 'proof', got ~S"
               (token-lexeme target-token))))
    (parser-consume parser)
    (parser-expect-punctuator parser "=")
    (parser-expect-punctuator parser "{")
    (when (parser-punctuator-p parser "}")
      (signal-parser-error parser "proof block must not be empty"))
    (let ((clauses '())
          (where-items nil))
      (loop until (parser-punctuator-p parser "}")
            do (push (parse-proof-clause parser) clauses)
               (when (parser-punctuator-p parser ",")
                 (parser-consume parser)))
      (parser-expect-punctuator parser "}")
      (when (parser-keyword-p parser "where")
        (parser-consume parser)
        (unless (parser-punctuator-p parser "{")
          (signal-parser-error
           parser
           "proof block where clause expects '{ ... }'"))
        (parser-consume parser)
        (let ((items '()))
          (loop until (parser-punctuator-p parser "}")
                do (push (parse-item parser) items)
                   (when (parser-punctuator-p parser ",")
                     (parser-consume parser)))
          (parser-expect-punctuator parser "}")
          (setf where-items (nreverse items))))
      (make-surface-proof-block
       :target-name (token-lexeme target-token)
       :target-span (token-span target-token)
       :clauses (nreverse clauses)
       :where-items where-items
       :span (span-between start-token (parser-peek parser -1))))))

(defun parse-module-item (parser)
  "parse a top-level module item"
  (cond
   ((parser-keyword-p parser "proof")
    (parse-proof-block parser))
   ((parser-keyword-p parser "impl")
    (parse-instance-binding parser))
   ((parser-keyword-p parser "mutual")
    (parse-mutual parser))
   ((parser-keyword-p parser "import")
    (if (and (eq (token-kind (parser-peek parser 1)) :identifier)
             (string= (token-lexeme (parser-peek parser 1)) "impl"))
        (parse-import-impl parser)
        (parse-import parser)))
   ((parser-keyword-p parser "export")
    (if (and (eq (token-kind (parser-peek parser 1)) :identifier)
             (string= (token-lexeme (parser-peek parser 1)) "impl"))
        (parse-export-impl parser)
        (parse-export parser)))
   (t
    (parse-item parser :allow-oracle-p t))))

(defun parse-pattern-binding (parser)
  "parse a binding with a pattern on its left side"
  (let ((start-token (parser-peek parser))
        (pattern (parse-pattern parser :allow-open-p t)))
    (parser-expect-punctuator parser "=")
    (let ((value (parse-expression parser)))
      (make-surface-pattern-binding
       :pattern pattern
       :value value
       :span (span-between start-token (parser-peek parser -1))))))

(defun pattern-binding-start-p (parser)
  "check whether the current item starts with a pattern"
  (or (parser-punctuator-p parser "@")
      (and (eq (token-kind (parser-peek parser)) :identifier)
           (token-punctuator-p (parser-peek parser 1) "@"))))

(defun parse-instance-binding (parser)
  "parse a top-level impl [<...>] Head = { ... } declaration"
  (let ((start-token (parser-expect-keyword parser "impl")))
    (multiple-value-bind (parameters constraints)
        (if (parser-punctuator-p parser "<")
            (parse-implicit-list parser)
            (values nil nil))
      (let ((head (parse-expression parser)))
        (parser-expect-punctuator parser "=")
        (let ((body (parse-combination parser)))
          (when (surface-record-update-p body)
            (signal-parser-error
             parser
             "record spread update is not allowed in impl block"))
          (let ((end-token (parser-peek parser -1)))
            (make-surface-instance-binding
             :head head
             :implementation (make-surface-impl
                              :implicit-parameters parameters
                              :implicit-constraints constraints
                              :body body
                              :span (span-between start-token end-token))
             :span (span-between start-token end-token))))))))

(defun parse-item (parser &key allow-oracle-p)
  "parse a binding, signature, or (when allow-oracle-p) oracle declaration"
  (cond
   ((pattern-binding-start-p parser)
    (parse-pattern-binding parser))
   (t
    (let ((name-token (parser-peek parser)))
      (unless (eq (token-kind name-token) :identifier)
        (signal-parser-error
         parser
         (format nil
                 "expected a binding name, got ~S"
                 (token-lexeme name-token))))
      (when (parser-keyword-p parser "oracle")
        (signal-parser-error
         parser
         "'oracle' is not a valid binding name; use 'Name: Type = oracle'"))
      (parser-consume parser)
      (let ((annotation (when (parser-punctuator-p parser ":")
                          (parser-consume parser)
                          (parse-expression parser))))
        (cond
         ((or (parser-punctuator-p parser "=")
              (parser-punctuator-p parser "<-"))
          (let ((recursive-p (string= "<-"
                                      (token-lexeme
                                       (parser-peek parser)))))
            (parser-consume parser)
            (if (parser-keyword-p parser "oracle")
                (progn
                  (when recursive-p
                    (signal-parser-error
                     parser
                     "oracle declarations must use '=', not '<-'"))
                  (unless allow-oracle-p
                    (signal-parser-error
                     parser
                     "'= oracle' is only allowed as a top-level declaration"))
                  (parser-consume parser)
                  (make-surface-oracle
                   :name (token-lexeme name-token)
                   :annotation annotation
                   :separated-p (null annotation)
                   :span (span-between name-token
                                       (parser-peek parser -1))))
                (let ((value (parse-expression parser)))
                  (make-surface-binding
                   :name (token-lexeme name-token)
                   :annotation annotation
                   :value value
                   :recursive-p recursive-p
                   :span (span-between name-token
                                       (parser-peek parser -1)))))))
         (annotation
          (make-surface-signature
           :name (token-lexeme name-token)
           :annotation annotation
           :span (span-between name-token
                               (parser-peek parser -1))))
         (t
          (signal-parser-error
           parser
           "expected an annotation, '=' or '<-' after the key name"))))))))

(defun count-leading-spaces (line)
  (let ((len (length line))
        (i 0))
    (loop while (and (< i len)
                     (member (char line i) '(#\Space #\Tab)))
          do (incf i))
    i))

(defun normalize-doc-comment-content (content)
  (let ((lines nil)
        (start 0)
        (index 0)
        (length (length content)))
    (loop while (< index length)
          do (let ((character (char content index)))
               (cond
                 ((char= character #\NewLine)
                  (push (subseq content start index) lines)
                  (incf index)
                  (setf start index))
                 ((char= character #\Return)
                  (push (subseq content start index) lines)
                  (incf index)
                  (when (and (< index length)
                             (char= (char content index) #\NewLine))
                    (incf index))
                  (setf start index))
                 (t (incf index)))))
    (push (subseq content start length) lines)
    (let* ((raw-lines (nreverse lines))
           (tagged
             (loop for line in raw-lines
                   for line-index from 0
                   collect
                   (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
                     (cond
                       ((and (plusp (length trimmed))
                             (char= (char trimmed 0) #\*))
                        (let ((rest (subseq trimmed 1)))
                          (cons :star
                                (string-right-trim
                                 '(#\Space #\Tab)
                                 (if (and (plusp (length rest))
                                          (char= (char rest 0) #\Space))
                                     (subseq rest 1)
                                     rest)))))
                       ((zerop line-index)
                        (cons :star
                              (string-right-trim '(#\Space #\Tab) trimmed)))
                       (t
                        (cons :plain
                              (string-right-trim '(#\Space #\Tab) line)))))))
           (min-plain-indent
             (let ((best nil))
               (dolist (entry tagged)
                 (when (and (eq (car entry) :plain)
                            (plusp (length (cdr entry))))
                   (let ((indent (count-leading-spaces (cdr entry))))
                     (setf best (if best (min best indent) indent)))))
               (or best 0)))
           (normalized
             (mapcar
              (lambda (entry)
                (let ((text (cdr entry)))
                  (if (and (eq (car entry) :plain)
                           (plusp (length text))
                           (> min-plain-indent 0))
                      (subseq text (min min-plain-indent (length text)))
                      text)))
              tagged))
           (start-index 0)
           (end-index (length normalized)))
      (loop while (and (< start-index end-index)
                       (string= "" (nth start-index normalized)))
            do (incf start-index))
      (loop while (and (< start-index end-index)
                       (string= "" (nth (1- end-index) normalized)))
            do (decf end-index))
      (if (>= start-index end-index)
          ""
          (format nil "~{~A~^~%~}"
                  (subseq normalized start-index end-index))))))

(defun set-item-documentation (item documentation)
  (cond
    ((surface-binding-p item)
     (setf (surface-binding-documentation item) documentation))
    ((surface-signature-p item)
     (setf (surface-signature-documentation item) documentation))
    ((surface-pattern-binding-p item)
     (setf (surface-pattern-binding-documentation item) documentation))
    ((surface-instance-binding-p item)
     (setf (surface-instance-binding-documentation item) documentation))
    ((surface-import-p item)
     (setf (surface-import-documentation item) documentation))
    ((surface-import-impl-p item)
     (setf (surface-import-impl-documentation item) documentation))
    ((surface-oracle-p item)
     (setf (surface-oracle-documentation item) documentation))
    ((surface-export-p item)
     (setf (surface-export-documentation item) documentation))
    ((surface-export-impl-p item)
     (setf (surface-export-impl-documentation item) documentation))
    ((surface-proof-block-p item)
     (setf (surface-proof-block-documentation item) documentation))
    ((surface-constructor-p item)
     (setf (surface-constructor-documentation item) documentation)))
  item)

(defun select-adjacent-doc-comments (candidates target-start-line)
  (let ((matched nil)
        (expected-line target-start-line))
    (dolist (doc (reverse candidates))
      (let ((end-line (getf doc :end-line)))
        (if (and end-line (<= (- expected-line end-line) 1))
            (progn
              (push doc matched)
              (setf expected-line (getf doc :start-line)))
            (return))))
    matched))

(defun join-normalized-doc-comments (docs &optional (separator "~%"))
  (let ((parts
          (remove-if
           (lambda (text) (zerop (length text)))
           (mapcar
            (lambda (doc)
              (normalize-doc-comment-content (getf doc :content)))
            docs))))
    (when parts
      (format nil (concatenate 'string "~{~A~^" separator "~}") parts))))

(defun attach-program-documentation (program docs)
  (let* ((module-docs
           (remove-if-not
            (lambda (doc) (eq (getf doc :kind) :module-doc-comment))
            docs))
         (decl-docs
           (remove-if
            (lambda (doc) (eq (getf doc :kind) :module-doc-comment))
            docs))
         (items (surface-program-items program))
         (first-span (and items (surface-span (first items)))))
    (when module-docs
      (let ((leading-module-docs
              (if first-span
                  (remove-if-not
                   (lambda (doc)
                     (pos<=
                      (getf doc :end-line) (getf doc :end-column)
                      (span-start-line first-span)
                      (span-start-column first-span)))
                   module-docs)
                  module-docs)))
        (when leading-module-docs
          (setf (surface-program-documentation program)
                (join-normalized-doc-comments leading-module-docs "~%~%")))))
    (when decl-docs
      (labels ((docs-in-range (min-line min-col max-line max-col)
                 (loop for doc in decl-docs
                       when (and (pos<=
                                  min-line min-col
                                  (getf doc :start-line)
                                  (getf doc :start-column))
                                 (pos<=
                                  (getf doc :end-line)
                                  (getf doc :end-column)
                                  max-line max-col))
                         collect doc))
               (attach-nested (node)
                 (cond
                   ((null node) nil)
                   ((surface-binding-p node)
                    (attach-nested (surface-binding-value node)))
                   ((surface-export-p node)
                    (attach-nested (surface-export-value node)))
                   ((surface-instance-binding-p node)
                    (attach-nested
                     (surface-instance-binding-implementation node)))
                   ((surface-impl-p node)
                    (attach-nested (surface-impl-body node)))
                   ((surface-interface-p node)
                    (attach-nested (surface-interface-body node)))
                   ((surface-newtype-p node)
                    (attach-nested (surface-newtype-type node)))
                   ((surface-lambda-p node)
                    (attach-nested (surface-lambda-body node)))
                   ((surface-choice-p node)
                    (let ((span (surface-choice-span node)))
                      (when span
                        (attach-sequence
                         (surface-choice-constructors node)
                         (span-start-line span)
                         (span-start-column span)))))
                   ((surface-combination-type-p node)
                    (let ((span (surface-combination-type-span node)))
                      (when span
                        (attach-sequence
                         (surface-combination-type-keys node)
                         (span-start-line span)
                         (span-start-column span)))))
                   ((surface-combination-p node)
                    (let ((span (surface-combination-span node)))
                      (when span
                        (attach-sequence
                         (surface-combination-keys node)
                         (span-start-line span)
                         (span-start-column span)))))))
               (attach-sequence (nodes start-line start-col)
                 (let ((prev-line start-line)
                       (prev-col start-col))
                   (dolist (node nodes)
                     (let ((span (surface-span node)))
                       (cond
                         ((surface-mutual-p node)
                          (when span
                            (attach-sequence
                             (surface-mutual-items node)
                             (span-start-line span)
                             (span-start-column span))
                            (setf prev-line (span-end-line span)
                                  prev-col (span-end-column span))))
                         (span
                          (let* ((node-line (span-start-line span))
                                 (node-col (span-start-column span))
                                 (candidates
                                   (docs-in-range prev-line prev-col
                                                  node-line node-col))
                                 (matched
                                   (select-adjacent-doc-comments
                                    candidates node-line)))
                            (when matched
                              (let ((text
                                      (join-normalized-doc-comments matched)))
                                (when text
                                  (set-item-documentation node text))))
                            (attach-nested node)
                            (setf prev-line (span-end-line span)
                                  prev-col (span-end-column span))))))))))
        (attach-sequence items 1 0)))
    program))

(defun parse-program (parser)
  "parse top level bindings and signatures into a surface program"
  (let ((start-token (parser-peek parser))
        (items '()))
    (loop until (parser-eof-p parser)
          do (push (parse-module-item parser) items)
          (when (parser-punctuator-p parser ",")
            (parser-consume parser)))
    (make-surface-program
     :items (nreverse items)
     :span (if items
             (span-between start-token
                           (parser-peek parser -1))
             (token-span start-token)))))

(defun parse-program-raw (source)
  "parse a source string into a surface program"
  (multiple-value-bind (tokens docs)
      (tokenize-with-doc-comments source)
    (attach-program-documentation
     (parse-program (make-parser :tokens tokens))
     docs)))

(defun token-starts-module-item-p (tokens index)
  (when (< index (length tokens))
    (let ((token (aref tokens index)))
      (cond
           ((and (eq (token-kind token) :punctuator)
                 (string= (token-lexeme token) "@"))
            t)
           ((eq (token-kind token) :identifier)
            (let ((lexeme (token-lexeme token))
                  (next (when (< (1+ index) (length tokens))
                          (aref tokens (1+ index)))))
              (or (member lexeme
                          '("proof" "impl" "import" "export" "mutual")
                          :test #'string=)
                  (and next
                       (eq (token-kind next) :punctuator)
                       (member (token-lexeme next)
                               '(":" "=" "<-" "@")
                               :test #'string=)))))
           (t nil)))))

(defun token-bracket-delta (token)
  (if (and (eq (token-kind token) :punctuator)
           (= 1 (length (token-lexeme token))))
      (case (char (token-lexeme token) 0)
        ((#\( #\[ #\{) 1)
        ((#\) #\] #\}) -1)
        (otherwise 0))
      0))

(defun bracket-depth-between (tokens start end)
  (let ((depth 0))
    (loop for index from start below end
          for delta = (token-bracket-delta (aref tokens index))
          do (setf depth (max 0 (+ depth delta))))
    depth))

(defun recover-top-level-parser (parser item-start error-line)
  (let* ((tokens (parser-tokens parser))
         (depth (bracket-depth-between tokens item-start
                                       (parser-index parser))))
    (let ((line-start-index
            (loop for index from item-start
                  below (length tokens)
                  when (= (token-line (aref tokens index))
                          error-line)
                    return index)))
      (when (and line-start-index
                 (> error-line
                    (token-line (aref tokens item-start)))
                 (token-starts-module-item-p tokens line-start-index))
        (setf (parser-index parser) line-start-index)
        (return-from recover-top-level-parser nil)))
    (loop
      (when (parser-eof-p parser)
        (return))
      (let* ((index (parser-index parser))
             (token (parser-peek parser))
             (boundary
               (and (> index item-start)
                    (token-starts-module-item-p tokens index)
                    (or (<= depth 0)
                        (and (= 1 (token-column token))
                             (> (token-line token) error-line))))))
        (when boundary
          (return)))
      (let ((delta (token-bracket-delta (parser-peek parser))))
        (setf depth (max 0 (+ depth delta))))
      (parser-consume parser))))

(defun parse-program-recovering (parser)
  (let ((items '())
        (*parser-recovering-errors* (list nil)))
    (loop until (parser-eof-p parser)
          do (let ((item-start (parser-index parser)))
               (handler-case
                   (progn
                     (push (parse-module-item parser) items)
                     (when (parser-punctuator-p parser ",")
                       (parser-consume parser)))
                 (parser-error (condition)
                   (parser-record-recovery-error condition)
                   (let ((token (parser-error-token condition)))
                     (push (make-surface-error
                            :message (parser-error-message condition)
                            :span (make-span
                                   :start-line (token-line token)
                                   :start-column (token-column token)
                                   :end-line (token-line token)
                                   :end-column (+ (token-column token)
                                                  (max 1 (length
                                                          (token-lexeme token))))))
                           items))
                   (when (= item-start (parser-index parser))
                     (unless (parser-eof-p parser)
                       (parser-consume parser)))
                   (recover-top-level-parser
                    parser item-start
                    (token-line (parser-error-token condition)))))))
    (values (nreverse items) (nreverse (car *parser-recovering-errors*)))))

(defun parse-program-recovering-raw (source)
  "parse source while collecting lexer and parser error conditions"
  (multiple-value-bind (tokens docs lexer-errors)
      (tokenize-recovering source)
    (multiple-value-bind (items parser-errors)
        (parse-program-recovering (make-parser :tokens tokens))
      (let ((program
              (make-surface-program
               :items items
               :span
               (when (plusp (length tokens))
                 (span-between (aref tokens 0)
                               (aref tokens (1- (length tokens))))))))
        (attach-program-documentation program docs)
        (values program docs lexer-errors parser-errors)))))
