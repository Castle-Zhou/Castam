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

(defun lsp-diagnostic-object (source diagnostic)
  (let* ((code (diagnostic-code diagnostic))
         (code-string
           (if code
               (string-downcase (symbol-name code))
               "error")))
    (lsp-json-object
     "range" (lsp-range-object source (diagnostic-span diagnostic))
     "severity" 1
     "code" code-string
     "source" "castam"
     "message" (diagnostic-message diagnostic))))

(defun lsp-analyze-document (server document)
  (let* ((source (lsp-document-text document))
         (path (lsp-document-path document))
         (path-string (namestring path))
         (store (lsp-server-source-store server)))
    (let ((*diagnostic-source* source)
          (*diagnostic-path* path-string)
          (*source-store* store))
      (multiple-value-bind (surface parse-diagnostics)
          (parse-source-recovering source)
        (analyze-program-in-project
         surface
         (lsp-document-module-name document)
         (lsp-document-project-root document)
         :source-store store
         :path path-string
         :parse-diagnostics parse-diagnostics)))))

(defun lsp-document-diagnostics (server document)
  (let ((analysis (lsp-analyze-document server document))
        (target-key (source-path-key (lsp-document-path document))))
    (remove-if-not
     (lambda (diagnostic)
       (let ((path (diagnostic-path diagnostic)))
         (and (stringp path)
              (string= target-key (source-path-key path)))))
     (analysis-result-diagnostics analysis))))

(defun lsp-publish-document-diagnostics (server document)
  (let* ((version (lsp-document-version document))
         (diagnostics
           (mapcar
            (lambda (diagnostic)
              (lsp-diagnostic-object
               (lsp-document-text document) diagnostic))
            (lsp-document-diagnostics server document))))
    (when (and (eq document
                   (lsp-document-lookup
                    server (lsp-document-uri document)))
               (= version (lsp-document-version document)))
      (lsp-send
       server
       (lsp-json-object
        "jsonrpc" "2.0"
        "method" "textDocument/publishDiagnostics"
        "params"
        (lsp-json-object
         "uri" (lsp-document-uri document)
         "version" version
         "diagnostics" (make-json-array :items diagnostics)))))))

(defun lsp-publish-empty-diagnostics (server uri)
  (lsp-send
   server
   (lsp-json-object
    "jsonrpc" "2.0"
    "method" "textDocument/publishDiagnostics"
    "params"
    (lsp-json-object
     "uri" uri
     "diagnostics" (make-json-array :items nil)))))

(defun lsp-open-documents (server)
  (let ((documents nil))
    (maphash (lambda (uri document)
               (declare (ignore uri))
               (push document documents))
             (lsp-server-documents server))
    (nreverse documents)))

(defun lsp-publish-all-open-diagnostics (server)
  (dolist (document (lsp-open-documents server))
    (lsp-publish-document-diagnostics server document)))

(defun lsp-text-end-position (text)
  (let ((line 0)
        (line-start 0)
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (cond
                 ((char= character #\NewLine)
                  (incf line)
                  (incf index)
                  (setf line-start index))
                 ((char= character #\Return)
                  (incf index)
                  (when (and (< index length)
                             (char= (char text index) #\NewLine))
                    (incf index))
                  (incf line)
                  (setf line-start index))
                 (t (incf index)))))
    (values line
            (utf16-string-width (subseq text line-start length)))))

(defun lsp-formatting-result (server params)
  (let* ((text-document
           (and (json-object-p params)
                (json-object-get params "textDocument")))
         (uri (and (json-object-p text-document)
                   (json-object-get text-document "uri")))
         (document (and (stringp uri)
                        (lsp-document-lookup server uri))))
    (if (null document)
        (make-json-array :items nil)
        (let ((source (lsp-document-text document))
              (formatted (format-source (lsp-document-text document))))
          (cond
            ((diagnostic-p formatted)
             (make-json-array :items nil))
            ((string= source formatted)
             (make-json-array :items nil))
            (t
             (multiple-value-bind (end-line end-character)
                 (lsp-text-end-position source)
               (make-json-array
                :items
                (list
                 (lsp-json-object
                  "range"
                  (lsp-json-object
                   "start" (lsp-json-object "line" 0 "character" 0)
                   "end" (lsp-json-object
                          "line" end-line
                          "character" end-character))
                  "newText" formatted))))))))))

(defun lsp-symbol-object (name kind source span &optional children selection-span)
  (let ((members
          (list (cons "name" name)
                (cons "kind" kind)
                (cons "range" (lsp-range-object source span))
                (cons "selectionRange"
                      (lsp-range-object source (or selection-span span))))))
    (when children
      (setf members
            (append members
                    (list (cons "children"
                                (make-json-array :items children))))))
    (make-json-object :members members)))

(defun lsp-merge-spans (start-span end-span)
  (make-span
   :start-line (span-start-line start-span)
   :start-column (span-start-column start-span)
   :end-line (span-end-line end-span)
   :end-column (span-end-column end-span)))

(defun lsp-function-type-p (node)
  (cond
    ((surface-function-type-p node) t)
    ((surface-total-p node) (lsp-function-type-p (surface-total-type node)))
    ((surface-multiplicity-p node)
     (lsp-function-type-p (surface-multiplicity-type node)))
    (t nil)))

(defun lsp-binding-symbol-kind (binding annotation)
  (let ((value (surface-binding-value binding)))
    (cond
      ((surface-interface-p value) 11)
      ((surface-choice-p value) 10)
      ((surface-lambda-p value) 12)
      ((surface-branches-p value) 12)
      ((surface-newtype-p value) 23)
      ((or (surface-combination-type-p value)
           (surface-combination-p value))
       23)
      ((or (lsp-function-type-p annotation)
           (lsp-function-type-p value))
       12)
      (t 13))))

(defun lsp-surface-display (node)
  (cond
    ((surface-variable-p node) (surface-variable-name node))
    ((surface-literal-p node) (surface-literal-lexeme node))
    ((surface-projection-p node)
     (format nil "~A.~A"
             (lsp-surface-display (surface-projection-object node))
             (surface-projection-key node)))
    ((surface-application-p node)
     (format nil "~A(~{~A~^, ~})"
             (lsp-surface-display (surface-application-function node))
             (mapcar #'lsp-surface-display
                     (surface-application-arguments node))))
    ((surface-implicit-application-p node)
     (format nil "~A<~{~A~^, ~}>"
             (lsp-surface-display
              (surface-implicit-application-function node))
             (mapcar #'lsp-surface-display
                     (surface-implicit-application-arguments node))))
    ((surface-prefix-p node)
     (format nil "~A~A"
             (surface-prefix-operator node)
             (lsp-surface-display (surface-prefix-operand node))))
    (t "?")))

(defun lsp-constructor-symbols (choice source)
  (mapcar
   (lambda (constructor)
     (lsp-symbol-object
      (surface-constructor-name constructor)
      22 source (surface-constructor-span constructor)))
   (surface-choice-constructors choice)))

(defun lsp-interface-method-symbols (interface source)
  (let ((body (surface-interface-body interface))
        (symbols nil))
    (flet ((add-signature (signature)
             (push (lsp-symbol-object
                    (surface-signature-name signature)
                    6 source (surface-signature-span signature))
                   symbols)))
      (cond
        ((surface-combination-type-p body)
         (dolist (key (surface-combination-type-keys body))
           (cond
             ((surface-signature-p key) (add-signature key))
             ((surface-binding-p key)
              (push (lsp-symbol-object
                     (surface-binding-name key) 6 source
                     (surface-binding-span key))
                    symbols)))))
        ((surface-combination-p body)
         (dolist (key (surface-combination-keys body))
           (cond
             ((surface-signature-p key) (add-signature key))
             ((surface-binding-p key)
              (push (lsp-symbol-object
                     (surface-binding-name key) 6 source
                     (surface-binding-span key))
                    symbols)))))))
    (nreverse symbols)))

(defun lsp-binding-symbol-children (binding source annotation)
  (let ((value (surface-binding-value binding)))
    (cond
      ((surface-choice-p value)
       (lsp-constructor-symbols value source))
      ((surface-interface-p value)
       (lsp-interface-method-symbols value source))
      ((surface-namespace-p value)
       nil)
      (t nil))))

(defun lsp-binding-symbol (binding source &optional signature)
  (let* ((annotation
           (or (surface-binding-annotation binding)
               (when signature
                 (surface-signature-annotation signature))))
         (span
           (if signature
               (lsp-merge-spans (surface-signature-span signature)
                                (surface-binding-span binding))
               (surface-binding-span binding)))
         (selection-span (surface-binding-span binding))
         (kind (lsp-binding-symbol-kind binding annotation))
         (children
           (lsp-binding-symbol-children binding source annotation)))
    (lsp-symbol-object
     (surface-binding-name binding) kind source span children
     selection-span)))

(defun lsp-symbols-for-item (item source)
  (cond
    ((surface-binding-p item)
     (list (lsp-binding-symbol item source)))
    ((surface-signature-p item)
     (list (lsp-symbol-object
            (surface-signature-name item)
            (if (lsp-function-type-p
                 (surface-signature-annotation item))
                12 13)
            source (surface-signature-span item))))
    ((surface-pattern-binding-p item)
     (mapcar
      (lambda (name)
        (lsp-symbol-object name 13 source
                           (surface-pattern-binding-span item)))
      (surface-pattern-bound-names
       (surface-pattern-binding-pattern item))))
    ((surface-instance-binding-p item)
     (list (lsp-symbol-object
            (lsp-surface-display (surface-instance-binding-head item))
            13 source (surface-instance-binding-span item))))
    ((surface-namespace-p item)
     (list (lsp-symbol-object
            (lsp-surface-display (surface-namespace-target item))
            3 source (surface-namespace-span item))))
    ((surface-oracle-p item)
     (list (lsp-symbol-object
            (surface-oracle-name item)
            (if (lsp-function-type-p (surface-oracle-annotation item))
                12 13)
            source (surface-oracle-span item))))
    (t nil)))

(defun lsp-symbols-for-items (items source)
  (let ((result nil)
        (remaining items))
    (loop while remaining
          do (let ((item (pop remaining)))
               (cond
                 ((surface-error-p item) nil)
                 ((surface-signature-p item)
                  (let ((next (first remaining)))
                    (if (and next
                             (surface-binding-p next)
                             (string= (surface-signature-name item)
                                      (surface-binding-name next)))
                        (progn
                          (pop remaining)
                          (push (lsp-binding-symbol next source item)
                                result))
                        (push (lsp-symbol-object
                               (surface-signature-name item)
                               (if (lsp-function-type-p
                                    (surface-signature-annotation item))
                                   12 13)
                               source (surface-signature-span item))
                              result))))
                 ((surface-mutual-p item)
                  (dolist (symbol
                           (lsp-symbols-for-items
                            (surface-mutual-items item) source))
                    (push symbol result)))
                 (t
                  (dolist (symbol (lsp-symbols-for-item item source))
                    (push symbol result))))))
    (nreverse result)))

(defun lsp-document-symbols-result (server params)
  (let* ((text-document
           (and (json-object-p params)
                (json-object-get params "textDocument")))
         (uri (and (json-object-p text-document)
                   (json-object-get text-document "uri")))
         (document (and (stringp uri)
                        (lsp-document-lookup server uri))))
    (if (null document)
        (make-json-array :items nil)
        (let* ((source (lsp-document-text document))
               (*diagnostic-source* source))
          (multiple-value-bind (program diagnostics)
              (parse-source-recovering source)
            (declare (ignore diagnostics))
            (make-json-array
             :items
             (lsp-symbols-for-items
              (surface-program-items program) source)))))))

(defun lsp-initialize-result ()
  (lsp-json-object
   "capabilities"
   (lsp-json-object
    "textDocumentSync" 1
    "documentFormattingProvider" :true
    "documentSymbolProvider" :true)
   "serverInfo"
   (lsp-json-object "name" "castam" "version" "0.1.0")))

(defun lsp-apply-initialize-params (server params)
  (when (json-object-p params)
    (let ((root-uri (json-object-get params "rootUri"))
          (root-path (json-object-get params "rootPath")))
      (cond
        ((stringp root-uri)
         (handler-case
             (setf (lsp-server-root-path server)
                   (uiop:ensure-absolute-pathname
                    (uiop:ensure-pathname
                     (lsp-uri-decode-path root-uri))))
           (lsp-transport-error (condition)
             (lsp-log server "invalid rootUri: ~A" condition))))
        ((stringp root-path)
         (setf (lsp-server-root-path server)
               (uiop:ensure-absolute-pathname
                (uiop:ensure-pathname root-path))))))))

(defun lsp-handle-did-open (server params)
  (when (json-object-p params)
    (let ((text-document (json-object-get params "textDocument")))
      (when (json-object-p text-document)
        (let ((uri (json-object-get text-document "uri"))
              (text (json-object-get text-document "text"))
              (version (json-object-get text-document "version")))
          (when (and (stringp uri) (stringp text))
            (handler-case
                (progn
                  (lsp-document-open server uri text
                                     (if (integerp version) version 0))
                  (lsp-publish-all-open-diagnostics server))
              (lsp-transport-error (condition)
                (lsp-log server "cannot open ~S: ~A" uri condition)))))))))

(defun lsp-handle-did-change (server params)
  (when (json-object-p params)
    (let* ((text-document (json-object-get params "textDocument"))
           (changes (json-object-get params "contentChanges")))
      (when (and (json-object-p text-document)
                 (json-array-p changes))
        (let* ((uri (json-object-get text-document "uri"))
               (version (json-object-get text-document "version"))
               (items (json-array-items changes))
               (last-change (car (last items))))
          (when (and (stringp uri)
                     (json-object-p last-change)
                     (null (assoc "range"
                                  (json-object-members last-change)
                                  :test #'string=)))
            (let ((text (json-object-get last-change "text")))
              (if (stringp text)
                  (progn
                    (lsp-document-change
                     server uri text
                     (if (integerp version) version 0))
                    (lsp-publish-all-open-diagnostics server))
                  (lsp-log server "missing text in didChange for ~S" uri)))))))))

(defun lsp-handle-did-close (server params)
  (when (json-object-p params)
    (let ((text-document (json-object-get params "textDocument")))
      (when (json-object-p text-document)
        (let ((uri (json-object-get text-document "uri")))
          (when (stringp uri)
            (lsp-document-close server uri)
            (lsp-publish-empty-diagnostics server uri)
            (lsp-publish-all-open-diagnostics server)))))))

(defun lsp-handle-message (server message)
  (cond
    ((not (lsp-json-rpc-message-p message))
     (lsp-send server
               (lsp-json-rpc-error
                (if (and (json-object-p message)
                         (lsp-message-id-present-p message))
                    (lsp-request-id message)
                    :null)
                -32600 "Invalid Request")))
    (t
     (let* ((method (json-object-get message "method"))
            (params (json-object-get message "params"))
            (request-p (lsp-message-id-present-p message))
            (id (lsp-request-id message)))
       (cond
         ((not (stringp method))
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-error id -32600 "Invalid Request"))))
         ((string= method "initialize")
          (when request-p
            (lsp-apply-initialize-params server params)
            (lsp-send server
                      (lsp-json-rpc-result id (lsp-initialize-result)))))
         ((string= method "initialized")
          nil)
         ((string= method "shutdown")
          (when request-p
            (setf (lsp-server-shutdown-p server) t)
            (lsp-send server (lsp-json-rpc-result id :null))))
         ((string= method "exit")
          (setf (lsp-server-exit-code server)
                (if (lsp-server-shutdown-p server) 0 1)))
         ((string= method "textDocument/didOpen")
          (lsp-handle-did-open server params))
         ((string= method "textDocument/didChange")
          (lsp-handle-did-change server params))
         ((string= method "textDocument/didClose")
          (lsp-handle-did-close server params))
         ((string= method "textDocument/formatting")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-formatting-result server params)))))
         ((string= method "textDocument/documentSymbol")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-document-symbols-result server params)))))
         (request-p
          (lsp-send server
                    (lsp-json-rpc-error id -32601 "Method not found"))))))))

(defun run-lsp-server (server)
  (loop
    (let ((message
            (handler-case
                (read-lsp-message (lsp-server-input server))
              (json-parse-error (condition)
                (lsp-send server
                          (lsp-json-rpc-error
                           :null -32700
                           (format nil "Parse error: ~A" condition)))
                :skip)
              (lsp-transport-error (condition)
                (lsp-log server "~A" condition)
                (return-from run-lsp-server 1)))))
      (cond
        ((eq message :eof)
         (return-from run-lsp-server
           (or (lsp-server-exit-code server)
               (if (lsp-server-shutdown-p server) 0 1))))
        ((eq message :skip)
         nil)
        (t
         (lsp-handle-message server message)
         (when (lsp-server-exit-code server)
           (return-from run-lsp-server
             (lsp-server-exit-code server))))))))

(defun run-lsp (&key input output error-output root-path)
  (let ((server
          (make-lsp-server
           :input input
           :output output
           :error-output error-output
           :root-path root-path)))
    (run-lsp-server server)))
