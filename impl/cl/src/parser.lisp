(in-package #:castam)

(defstruct parser
  tokens
  (index 0))

(defstruct parenthesized-entry
  name
  expression
  annotation
  span)

(defstruct parenthesized
  entries
  span)

(defstruct function-heading
  implicit-parameters
  constraints
  parenthesized
  span)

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

;;; priority or bindpower

;; priority of infix operators
;; (op . (l-power r-power))
(defparameter *infix-priority*
  '(("<" . (40 41))
    ("+" . (50 51))
    ("-" . (50 51))
    ("*" . (60 61))
    ("/" . (60 61))
    ("%" . (60 61))))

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
    ("as" . (,+as-priority+ parse-as))))

(defun infix-priority (token)
  "get the priority of the punctuator token, returns (l-power r-power)"
  (when (eq (token-kind token) :punctuator)
    (cdr (assoc (token-lexeme token)
                *infix-priority*
                :test #'string=))))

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

(defun parse-parenthesized-entry (parser)
  "parse one parenthesized entry without deciding its role"
  (let ((start-token (parser-peek parser)))
    (if (and (eq (token-kind start-token) :identifier)
             (token-punctuator-p (parser-peek parser 1) ":"))
        (let ((name-token (parser-consume parser)))
          (parser-expect-punctuator parser ":")
          (let ((annotation (parse-expression parser)))
            (make-parenthesized-entry
             :name (token-lexeme name-token)
             :expression nil
             :annotation annotation
             :span (span-between start-token
                                 (parser-peek parser -1)))))
        (let ((expression (parse-expression parser)))
          (make-parenthesized-entry
           :name nil
           :expression expression
           :annotation nil
           :span (span-between start-token
                               (parser-peek parser -1)))))))

(defun parse-parenthesized (parser)
  "parse parenthesized entries without deciding their role"
  (let ((start-token (parser-expect-punctuator parser "("))
        (entries '()))
    (unless (parser-punctuator-p parser ")")
      (loop
        (push (parse-parenthesized-entry parser) entries)
        (if (parser-punctuator-p parser ",")
            (parser-consume parser)
            (return))))
    (let ((end-token (parser-expect-punctuator parser ")")))
      (make-parenthesized
       :entries (nreverse entries)
       :span (span-between start-token end-token)))))

(defun resolve-parenthesized (parser node)
  "resolve temporary parenthesized forms unless an arrow follows"
  (cond
    ((function-heading-p node)
     (unless (or (parser-punctuator-p parser "=>")
                 (parser-punctuator-p parser "->"))
       (signal-parser-error
        parser
        "implicit function heading requires '=>' or '->'"))
     node)
    ((not (parenthesized-p node))
     node)
    (t
     (let ((entries (parenthesized-entries node)))
       (cond
         ((or (parser-punctuator-p parser "=>")
              (parser-punctuator-p parser "->"))
          node)
         ((and (= (length entries) 1)
               (null (parenthesized-entry-name (first entries)))
               (null (parenthesized-entry-annotation (first entries))))
          (parenthesized-entry-expression (first entries)))
         (t
          (signal-parser-error
           parser
           "parenthesized entries require '=>' or '->'")))))))

;;; implicit parameter sequence

(defun parse-implicit-parameter (parser)
  "parse one implicit parameter"
  (let ((name-token (parser-peek parser)))
    (unless (eq (token-kind name-token) :identifier)
      (signal-parser-error
       parser
       (format nil "expected an implicit parameter name, got ~S"
               (token-lexeme name-token))))
    (parser-consume parser)
    (let ((annotation
            (when (parser-punctuator-p parser ":")
              (parser-consume parser)
              (parse-expression parser))))
      (make-surface-parameter
       :name (token-lexeme name-token)
       :annotation annotation
       :span (span-between name-token (parser-peek parser -1))))))

(defun parse-function-heading (parser)
  "parse implicit parameters and their parenthesized function heading"
  (let ((start-token (parser-expect-punctuator parser "<"))
        (parameters '())
        (constraints '()))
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
    (unless (parser-punctuator-p parser "(")
      (signal-parser-error parser "expected '(' after implicit parameters"))
    (let ((parenthesized (parse-parenthesized parser)))
      (make-function-heading
       :implicit-parameters (nreverse parameters)
       :constraints (nreverse constraints)
       :parenthesized parenthesized
       :span (span-between start-token (parser-peek parser -1))))))

;;; function application

(defun parse-implicit-application (parser left start-token)
  "parse an implicit application after its function expression"
  (parser-expect-punctuator parser "<")
  (when (parser-punctuator-p parser ">")
    (signal-parser-error parser "implicit argument list must not be empty"))
  (let ((arguments '()))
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

;;; lambda

(defun function-type-parameters (parser left start-token)
  "convert an expression or parenthesized entries into function type parameters"
  (if (parenthesized-p left)
      (mapcar
       (lambda (entry)
         (if (parenthesized-entry-name entry)
             (make-surface-parameter
              :name (parenthesized-entry-name entry)
              :annotation (parenthesized-entry-annotation entry)
              :span (parenthesized-entry-span entry))
             (make-surface-parameter
              :name nil
              :annotation (parenthesized-entry-expression entry)
              :span (parenthesized-entry-span entry))))
       (parenthesized-entries left))
      (list (make-surface-parameter
             :name nil
             :annotation left
             :span (span-between start-token
                                 (parser-peek parser -1))))))

(defun parse-function-arrow (parser left start-token &optional implicit-parameters implicit-constraints)
  "parse a function type after its parameter list"
  (let* ((implicit-parameters
           (or implicit-parameters
               (when (function-heading-p left)
                 (function-heading-implicit-parameters left))))
         (implicit-constraints
           (or implicit-constraints
               (when (function-heading-p left)
                 (function-heading-constraints left))))
         (left (if (function-heading-p left)
                   (function-heading-parenthesized left)
                   left))
         (parameters (function-type-parameters parser left start-token)))
    (parser-expect-punctuator parser "->")
    (let ((result (parse-expression parser +function-type-priority+)))
      (make-surface-function-type
       :implicit-parameters implicit-parameters
       :implicit-constraints implicit-constraints
       :parameters parameters
       :result result
       :span (span-between start-token (parser-peek parser -1))))))

(defun lambda-parameters (parser left)
  "convert an expression or parenthesized entries into lambda parameters"
  (cond
    ((surface-variable-p left)
     (list (make-surface-parameter
            :name (surface-variable-name left)
            :annotation nil
            :span (surface-variable-span left))))
    ((surface-function-type-p left)
     (mapcar
      (lambda (parameter)
        (cond
          ((surface-parameter-name parameter)
           parameter)
          ((surface-variable-p (surface-parameter-annotation parameter))
           (make-surface-parameter
            :name (surface-variable-name
                   (surface-parameter-annotation parameter))
            :annotation nil
            :span (surface-parameter-span parameter)))
          (t
           (signal-parser-error
            parser
            "lambda parameters must be identifiers or annotated identifiers"))))
      (surface-function-type-parameters left)))
    ((parenthesized-p left)
     (mapcar
      (lambda (entry)
        (cond
          ((parenthesized-entry-name entry)
           (make-surface-parameter
            :name (parenthesized-entry-name entry)
            :annotation (parenthesized-entry-annotation entry)
            :span (parenthesized-entry-span entry)))
          ((surface-variable-p (parenthesized-entry-expression entry))
           (let ((expression (parenthesized-entry-expression entry)))
             (make-surface-parameter
              :name (surface-variable-name expression)
              :annotation nil
              :span (surface-variable-span expression))))
          (t
           (signal-parser-error
            parser
            "lambda parameters must be identifiers or annotated identifiers"))))
      (parenthesized-entries left)))
    (t
     (signal-parser-error parser "invalid lambda parameter list"))))

(defun parse-lambda (parser left start-token &optional implicit-parameters implicit-constraints)
  "parse a lambda after its parameter list"
  (let* ((implicit-parameters
           (or implicit-parameters
               (when (function-heading-p left)
                 (function-heading-implicit-parameters left))))
         (implicit-constraints
           (or implicit-constraints
               (when (function-heading-p left)
                 (function-heading-constraints left))))
         (left (if (function-heading-p left)
                   (function-heading-parenthesized left)
                   left))
         (parameters (lambda-parameters parser left))
         (result-annotation (when (surface-function-type-p left)
                              (surface-function-type-result left))))
    (when (surface-function-type-p left)
      (setf implicit-parameters
            (surface-function-type-implicit-parameters left)
            implicit-constraints
            (surface-function-type-implicit-constraints left)))
    (parser-expect-punctuator parser "=>")
    (let ((body (parse-expression parser +lambda-priority+)))
      (make-surface-lambda
       :implicit-parameters implicit-parameters
       :implicit-constraints implicit-constraints
       :parameters parameters
       :result-annotation result-annotation
       :body body
       :span (span-between start-token (parser-peek parser -1))))))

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
    (let ((payload-types '()))
      (when (parser-punctuator-p parser "(")
        (parser-consume parser)
        (when (parser-punctuator-p parser ")")
          (signal-parser-error
           parser
           "payload of the constructor must not be empty"))
        (loop
          (push (parse-expression parser) payload-types)
          (if (parser-punctuator-p parser ",")
              (parser-consume parser)
              (return)))
        (parser-expect-punctuator parser ")"))
      (make-surface-constructor
       :name (token-lexeme name-token)
       :payload-types (nreverse payload-types)
       :unique-p unique-p
       :span (span-between start-token
                           (parser-peek parser -1))))))

(defun parse-choice (parser)
  "parse a choice type define expression"
  (let ((start-token (parser-peek parser))
        (constructors '()))
    (parser-consume parser)
    (parser-expect-punctuator parser "{")
    (loop
      until (parser-punctuator-p parser "}")
      do  (push (parse-constructor parser) constructors)
          (when (parser-punctuator-p parser ",")
            (parser-consume parser)))
    (parser-expect-punctuator parser "}")
    (make-surface-choice
     :constructors (nreverse constructors)
     :span (span-between start-token
                         (parser-peek parser -1)))))

;;; record type

(defun parse-combination (parser)
  "parse combination or its type expression"
  (let ((start-token (parser-expect-punctuator parser "{"))
        (items '()))
    (loop until (parser-punctuator-p parser "}")
          do (push (parse-item parser) items)
             (when (parser-punctuator-p parser ",")
               (parser-consume parser)))
    (let ((end-token (parser-expect-punctuator parser "}"))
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
  "parse a sequence literal"
  (let ((start-token (parser-expect-punctuator parser "["))
        (elements '()))
    (unless (parser-punctuator-p parser "]")
      (loop
        (push (parse-expression parser) elements)
        (if (parser-punctuator-p parser ",")
            (parser-consume parser)
            (return))))

    (let ((end-token (parser-expect-punctuator parser "]")))
      (make-surface-sequence
       :elements (nreverse elements)
       :span (span-between start-token end-token)))))

;;; basic expression

(defun parse-if (parser)
  "parse an if expression"
  (let ((start-token (parser-expect-keyword parser "if")))
    (let ((condition (parse-expression parser)))
      (parser-expect-keyword parser "then")
      (let ((then-branch (parse-expression parser)))
        (parser-expect-keyword parser "else")
        (let ((else-branch (parse-expression parser)))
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
       :operand operand
       :span (span-between operator-token
                           (parser-peek parser -1))))))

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
      ((parser-keyword-p parser "choice")
       (parse-choice parser))
      ((parser-keyword-p parser "newtype")
       (parse-newtype parser))
      ((parser-keyword-p parser "if")
       (parse-if parser))
      ((or (parser-keyword-p parser "affine")
           (parser-keyword-p parser "linear")
           (parser-keyword-p parser "erase"))
       (parse-multiplicity parser))
      ((eq (token-kind token)
           :identifier)
       (parser-consume parser)
       (make-surface-variable
        :name (token-lexeme token)
        :span (token-span token)))
      ((parser-punctuator-p parser "(")
       (parse-parenthesized parser))
      ((parser-punctuator-p parser "<")
       (parse-function-heading parser))
      ((parser-punctuator-p parser "{")
       (parse-combination parser))
      ((parser-punctuator-p parser "[")
       (parse-sequence parser))
      ((parser-punctuator-p parser "`")
       (parse-section parser))
      ((or (parser-punctuator-p parser "-")
           (parser-punctuator-p parser "!")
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
         (left (resolve-parenthesized parser (parse-prefix parser))))
    (loop
      (multiple-value-bind (next continue-p)
          (parse-expression-step parser left start-token min-binding-power)
        (unless continue-p
          (return left))
        (setf left next)))))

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
