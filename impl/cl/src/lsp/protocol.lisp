(in-package #:castam)

(defun lsp-json-object (&rest key-values)
  (make-json-object
   :members
   (loop for (key value) on key-values by #'cddr
         collect (cons key value))))

(defun lsp-json-rpc-result (id result)
  (lsp-json-object "jsonrpc" "2.0" "id" id "result" result))

(defun lsp-json-rpc-error (id code message &optional data)
  (let ((error-object
          (if data
              (lsp-json-object "code" code "message" message "data" data)
              (lsp-json-object "code" code "message" message))))
    (lsp-json-object "jsonrpc" "2.0" "id" id "error" error-object)))

(defun lsp-json-rpc-message-p (message)
  (and (json-object-p message)
       (equal "2.0" (json-object-get message "jsonrpc"))))

(defun lsp-message-id-present-p (message)
  (not (null (assoc "id" (json-object-members message)
                    :test #'string=))))

(defun lsp-request-id (message)
  (let ((entry (assoc "id" (json-object-members message)
                      :test #'string=)))
    (if entry (cdr entry) :null)))

(defun lsp-send (server message)
  (write-lsp-message message (lsp-server-output server)))

(defun lsp-log (server control &rest arguments)
  (when (lsp-server-error-output server)
    (apply #'format (lsp-server-error-output server) control arguments)
    (terpri (lsp-server-error-output server))
    (finish-output (lsp-server-error-output server))))

(defun lsp-range-object (source span)
  (multiple-value-bind (start-line start-character end-line end-character)
      (if span
          (span->lsp-range source span)
          (values 0 0 0 0))
    (lsp-json-object
     "start" (lsp-json-object "line" start-line
                               "character" start-character)
     "end" (lsp-json-object "line" end-line
                             "character" end-character))))

(defun lsp-typed-hole-label (diagnostic)
  (let ((name (getf (diagnostic-details diagnostic) :hole-name)))
    (if (and (stringp name) (plusp (length name)))
        (format nil "?~A" name)
        "?")))

(defun lsp-typed-hole-context-binders (diagnostic)
  (let ((context (getf (diagnostic-details diagnostic) :context)))
    (mapcar (lambda (entry) (getf entry :name)) context)))

(defun lsp-typed-hole-expected-type-string
    (diagnostic module-name &key single-line expand)
  (declare (ignore module-name))
  (let* ((details (diagnostic-details diagnostic))
         (binders (lsp-typed-hole-context-binders diagnostic))
         (target-core (and (not expand) (getf details :target-type)))
         (required-mult (or (getf details :required-multiplicity) :default))
         (expected (diagnostic-expected diagnostic))
         (formatted
           (handler-case
               (let* ((*format-line-width*
                        (if single-line 1000000 *format-line-width*))
                      (*repl-binder-scope* binders)
                      (term
                        (or target-core
                            (when expected
                              (if expand
                                  (readback-value-expanded
                                   expected (length binders))
                                  (readback-value
                                   expected (length binders)))))))
                 (when term
                   (repl-format-doc-string
                    (if expand
                        (repl-core-term-doc term)
                        (repl-annotated-type-doc term required-mult)))))
             (error () nil))))
    (when (and (stringp formatted) (plusp (length formatted)))
      (if single-line
          (collapse-whitespace formatted)
          formatted))))

(defun lsp-diagnostic-severity (diagnostic)
  (if (eq (diagnostic-code diagnostic) :typed-hole)
      4
      1))

(defun lsp-diagnostic-type-mismatch-reason-p (message)
  (and (stringp message)
       (> (length message) 16)
       (string= "type mismatch (" message :end2 15)
       (char= #\) (char message (1- (length message))))))

(defun lsp-diagnostic-value-single-line (value)
  (when (and value (not (integerp value)))
    (let ((rendered
            (handler-case (diagnostic-value-string value)
              (error () nil))))
      (when (and (stringp rendered) (plusp (length rendered)))
        (collapse-whitespace rendered)))))

(defun lsp-diagnostic-display-message (diagnostic &optional module-name)
  (if (eq (diagnostic-code diagnostic) :typed-hole)
      (let* ((name (getf (diagnostic-details diagnostic) :hole-name))
             (expected-text
               (lsp-typed-hole-expected-type-string
                diagnostic module-name :single-line t)))
        (cond
          ((and expected-text (stringp name) (plusp (length name)))
           (format nil "hole ?~A: ~A" name expected-text))
          (expected-text
           (format nil "hole: ~A" expected-text))
          (t
           (diagnostic-message diagnostic))))
      (let ((base (diagnostic-message diagnostic)))
        (if (and (null (diagnostic-expected diagnostic))
                 (null (diagnostic-actual diagnostic)))
            base
            (call-with-diagnostic-display-context
             (lambda ()
               (let* ((*format-line-width* 1000000)
                      (expected
                        (lsp-diagnostic-value-single-line
                         (diagnostic-expected diagnostic)))
                      (actual
                        (lsp-diagnostic-value-single-line
                         (diagnostic-actual diagnostic))))
                 (cond
                   ((lsp-diagnostic-type-mismatch-reason-p base)
                    (cond
                      ((and expected actual)
                       (format nil "type mismatch: expected ~A, got ~A"
                               expected actual))
                      (expected
                       (format nil "type mismatch: expected ~A" expected))
                      (actual
                       (format nil "type mismatch: got ~A" actual))
                      (t base)))
                   ((and expected actual)
                    (format nil "~A (expected ~A, got ~A)"
                            base expected actual))
                   (expected
                    (format nil "~A (expected ~A)" base expected))
                   (actual
                    (format nil "~A (got ~A)" base actual))
                   (t base)))))))))

(defun lsp-diagnostic-object (source diagnostic &optional module-name)
  (let* ((code (diagnostic-code diagnostic))
         (code-string
           (if code
               (string-downcase (symbol-name code))
               "error")))
    (lsp-json-object
     "range" (lsp-range-object source (diagnostic-span diagnostic))
     "severity" (lsp-diagnostic-severity diagnostic)
     "code" code-string
     "source" "castam"
     "message" (lsp-diagnostic-display-message diagnostic module-name))))

(defparameter *lsp-semantic-token-types*
  '("namespace" "type" "class" "enum" "interface" "struct"
    "typeParameter" "parameter" "variable" "property"
    "enumMember" "event" "function" "method" "macro"
    "keyword" "modifier" "comment" "string" "number"
    "operator" "constructor"))

(defparameter *lsp-keywords*
  (copy-list *surface-keywords*))

(defparameter *lsp-operator-lexemes*
  '("..." "->" "<-" "=>" "|>" "<|" "==" "!=" "<=" ">=" "&&" "||"
    "+" "-" "*" "/" "%" "=" "<" ">"))

(defun lsp-token-type-index (name)
  (let ((position (position name *lsp-semantic-token-types*
                            :test #'string=)))
    (or position 8)))

