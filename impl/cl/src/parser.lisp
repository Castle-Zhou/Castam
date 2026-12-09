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

;; priority of infix operators
;; (op . (l-power r-power))
(defparameter *infix-priority*
  '(("+" . (50 51))
    ("-" . (50 51))
    ("*" . (60 61))
    ("/" . (60 61))
    ("%" . (60 61))))

;; rules of postfix punctuator
;; (punc . (r-power parse-fn))
(defparameter *postfix-rules*
  '(("(" . (80 parse-application))
    ("." . (80 parse-projection))))

(defun infix-priority (token)
  "get the priority of the punctuator token, returns (l-power r-power)"
  (when (eq (token-kind token) :punctuator)
    (cdr (assoc (token-lexeme token)
                *infix-priority*
                :test #'string=))))

(defun postfix-rule (token)
  "get the postfix rule of the punctuator token"
  (when (eq (token-kind token) :punctuator)
    (cdr (assoc (token-lexeme token)
                *postfix-rules*
                :test #'string=))))

(defun parser-eof-p (parser)
  "check if the current token is eof"
  (let ((token (parser-peek parser)))
    (eq (token-kind token) :eof)))

(defun parser-punctuator-p (parser lexeme)
  "check if the current token is punctuator `lexeme'"
  (let ((token (parser-peek parser)))
    (and (eq (token-kind token) :punctuator)
         (string= (token-lexeme token) lexeme))))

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

;;; expression

(defun parse-prefix (parser)
  "parse prefix expression"
  (let ((token (parser-peek parser)))
    (cond
      ((member (token-kind token)
               '(:integer :float :string))
       (parser-consume parser)
       (make-surface-literal
        :kind (token-kind token)
        :lexeme (token-lexeme token)
        :value (token-value token)
        :span (token-span token)))

      ((eq (token-kind token)
           :identifier)
       (parser-consume parser)
       (make-surface-variable
        :name (token-lexeme token)
        :span (token-span token)))

      ((parser-punctuator-p parser "(")
       (parser-consume parser)
       (let ((expression (parse-expression parser)))
         (parser-expect-punctuator parser ")")
         expression))

      (t
       (signal-parser-error
        parser
        (format nil
                "expected an expression, got ~S"
                (token-lexeme token)))))))

(defun parse-expression (parser &optional (min-binding-power 0))
  "parse a ctm expresysion, but the binding power must be greater than given arg"
  (let* ((start-token (parser-peek parser))
         (left (parse-prefix parser)))
    (loop
      (let ((rule (postfix-rule (parser-peek parser))))
        (cond
          (rule
           (destructuring-bind (priority parse-function) rule
             (when (< priority min-binding-power)
               (return left))
             (setf left
                   (funcall parse-function parser left start-token))))
          (t
           (let* ((operator (parser-peek parser))
                  (priority (infix-priority operator)))
             (unless priority
               (return left))

             (destructuring-bind (left-power right-power) priority
               (when (< left-power min-binding-power)
                 (return left))

               (parser-consume parser)

               (let ((right (parse-expression parser right-power)))
                 (setf left (make-surface-infix
                             :operator (token-lexeme operator)
                             :left left
                             :right right
                             :span (span-between start-token
                                                 (parser-peek parser -1)))))))))))))

(defun parse-application (parser left start-token)
  "parse a function application after its function expression"
  (parser-expect-punctuator parser "(")
  (let ((arguments '()))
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

;;; top level

(defun parse-item (parser)
  "parse a binding or a signature"
  (let ((name-token (parser-peek parser)))
    (unless (eq (token-kind name-token) :identifier)
      (signal-parser-error
       parser
       (format nil
               "expected a binding name, got ~S"
               (token-lexeme name-token))))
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
           (let ((value (parse-expression parser)))
             (make-surface-binding
              :name (token-lexeme name-token)
              :annotation annotation
              :value value
              :recursive-p recursive-p
              :span (span-between name-token
                                  (parser-peek parser -1))))))
        (annotation
         (make-surface-signature
          :name (token-lexeme name-token)
          :annotation annotation
          :span (span-between name-token
                              (parser-peek parser -1))))
        (t
         (signal-parser-error
          parser
          "expected an annotation, '=' or '<-' after the key name"))))))

(defun parse-program (parser)
  "parse top level bindings and signatures into a surface program"
  (let ((start-token (parser-peek parser))
        (items '()))
    (loop until (parser-eof-p parser)
          do (push (parse-item parser) items)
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
  (parse-program
   (make-parser :tokens (tokenize source))))
