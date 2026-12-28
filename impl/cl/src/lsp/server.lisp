(in-package #:castam)

(defun lsp-initialize-result ()
  (lsp-json-object
   "capabilities"
   (lsp-json-object
    "textDocumentSync"
    (lsp-json-object "openClose" :true "change" 2)
    "documentFormattingProvider" :true
    "documentSymbolProvider" :true
    "workspaceSymbolProvider" :true
    "codeActionProvider"
    (lsp-json-object
     "codeActionKinds"
     (make-json-array
      :items
      (list "quickfix" "refactor" "refactor.extract"
            "refactor.inline" "refactor.rewrite"
            "source.organizeImports" "source.fixAll")))
    "inlayHintProvider" :true
    "hoverProvider" :true
    "definitionProvider" :true
    "referencesProvider" :true
    "renameProvider" (lsp-json-object "prepareProvider" :true)
    "signatureHelpProvider"
    (lsp-json-object "triggerCharacters"
                     (make-json-array :items (list "(" ",")))
    "semanticTokensProvider"
    (lsp-json-object
     "legend"
     (lsp-json-object
      "tokenTypes"
      (make-json-array
       :items (copy-list *lsp-semantic-token-types*))
      "tokenModifiers"
      (make-json-array :items nil))
     "full" :true)
    "completionProvider"
    (lsp-json-object "triggerCharacters"
                     (make-json-array :items (list "." "*" "@"))))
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
                (let* ((document
                         (lsp-document-open
                          server uri text
                          (if (integerp version) version 0)))
                       (affected
                         (append
                          (list document)
                          (lsp-document-dependents server document))))
                  (lsp-recheck-documents server affected))
              (lsp-transport-error (condition)
                (lsp-log server "cannot open ~S: ~A" uri condition)))))))))

(defun lsp-change-range-position (range key)
  (let ((position (and (json-object-p range)
                       (json-object-get range key))))
    (when (json-object-p position)
      (let ((line (json-object-get position "line"))
            (character (json-object-get position "character")))
        (when (and (integerp line) (integerp character)
                   (>= line 0) (>= character 0))
          (values line character t))))))

(defun lsp-apply-text-change (source change)
  (let ((text (and (json-object-p change)
                   (json-object-get change "text"))))
    (unless (stringp text)
      (return-from lsp-apply-text-change (values nil nil)))
    (let ((range-entry
            (and (json-object-p change)
                 (assoc "range" (json-object-members change)
                        :test #'string=))))
      (if (null range-entry)
          (values text t)
          (let ((range (cdr range-entry)))
            (unless (json-object-p range)
              (return-from lsp-apply-text-change (values nil nil)))
            (multiple-value-bind (start-line start-character start-valid)
                (lsp-change-range-position range "start")
              (multiple-value-bind (end-line end-character end-valid)
                  (lsp-change-range-position range "end")
                (unless (and start-valid end-valid)
                  (return-from lsp-apply-text-change (values nil nil)))
                (let ((start-index
                        (lsp-position-to-char-index
                         source start-line start-character))
                      (end-index
                        (lsp-position-to-char-index
                         source end-line end-character)))
                  (when (> start-index end-index)
                    (return-from lsp-apply-text-change (values nil nil)))
                  (values
                   (concatenate 'string
                                (subseq source 0 start-index)
                                text
                                (subseq source end-index))
                   t)))))))))

(defun lsp-apply-content-changes (source changes)
  (let ((text source))
    (dolist (change changes)
      (multiple-value-bind (new-text ok)
          (lsp-apply-text-change text change)
        (unless ok
          (return-from lsp-apply-content-changes (values nil nil)))
        (setf text new-text)))
    (values text t)))

(defun lsp-handle-did-change (server params)
  (when (json-object-p params)
    (let* ((text-document (json-object-get params "textDocument"))
           (changes (json-object-get params "contentChanges")))
      (when (and (json-object-p text-document)
                 (json-array-p changes))
        (let* ((uri (json-object-get text-document "uri"))
               (version (json-object-get text-document "version"))
               (document (and (stringp uri)
                              (lsp-document-lookup server uri))))
          (when document
            (multiple-value-bind (text ok)
                (lsp-apply-content-changes
                 (lsp-document-text document)
                 (json-array-items changes))
              (if ok
                  (progn
                    (lsp-document-change
                     server uri text
                     (if (integerp version) version 0))
                    (lsp-mark-document-dirty server uri)
                    (when (<= (lsp-server-debounce-ms server) 0)
                      (lsp-flush-pending-documents server)))
                  (lsp-log server
                           "invalid content changes for ~S" uri)))))))))

(defun lsp-handle-did-close (server params)
  (when (json-object-p params)
    (let ((text-document (json-object-get params "textDocument")))
      (when (json-object-p text-document)
        (let ((uri (json-object-get text-document "uri")))
          (when (stringp uri)
            (let ((document (lsp-document-lookup server uri)))
              (if document
                  (let ((dependents
                          (lsp-document-dependents server document)))
                    (remhash uri
                             (lsp-server-pending-document-uris server))
                    (lsp-document-close server uri)
                    (remhash uri (lsp-server-analyses server))
                    (remhash uri (lsp-server-published-diagnostics server))
                    (lsp-publish-empty-diagnostics server uri)
                    (if dependents
                        (lsp-recheck-documents server dependents)
                        (lsp-rebuild-workspace-from-analyses server)))
                  (lsp-publish-empty-diagnostics server uri)))))))))

(defun lsp-cancel-request (server id)
  (setf (gethash id (lsp-server-cancelled-requests server)) t)
  id)

(defun lsp-handle-cancel-request (server params)
  (when (json-object-p params)
    (let ((entry (assoc "id" (json-object-members params)
                        :test #'string=)))
      (when entry
        (lsp-cancel-request server (cdr entry))))))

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
         ((and request-p
               (gethash id (lsp-server-cancelled-requests server)))
          (remhash id (lsp-server-cancelled-requests server))
          nil)
         ((not (stringp method))
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-error id -32600 "Invalid Request"))))
         ((string= method "$/cancelRequest")
          (lsp-handle-cancel-request server params))
         ((string= method "initialize")
          (when request-p
            (lsp-apply-initialize-params server params)
            (lsp-ensure-virtual-document server)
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
         ((string= method "textDocument/didSave")
          nil)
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
         ((string= method "workspace/symbol")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-workspace-symbols-result server params)))))
         ((string= method "textDocument/inlayHint")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-inlay-hints-result server params)))))
         ((string= method "textDocument/codeAction")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-code-actions-result server params)))))
         ((string= method "textDocument/definition")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-definition-result server params)))))
         ((string= method "textDocument/hover")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-hover-result server params)))))
         ((string= method "textDocument/completion")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-completion-result server params)))))
         ((string= method "textDocument/references")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-references-result server params)))))
         ((string= method "textDocument/prepareRename")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-prepare-rename-result server params)))))
         ((string= method "textDocument/rename")
          (when request-p
            (let* ((new-name
                     (and (json-object-p params)
                          (json-object-get params "newName")))
                   (result (lsp-rename-result server params)))
              (if (and (stringp new-name)
                       (not (lsp-valid-identifier-p new-name)))
                  (lsp-send server
                            (lsp-json-rpc-error
                             id -32602 "Invalid identifier"))
                  (lsp-send server
                            (lsp-json-rpc-result id result))))))
         ((string= method "textDocument/signatureHelp")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-signature-help-result server params)))))
         ((string= method "textDocument/semanticTokens/full")
          (when request-p
            (lsp-send server
                      (lsp-json-rpc-result
                       id (lsp-semantic-tokens-result server params)))))
         (request-p
          (lsp-send server
                    (lsp-json-rpc-error id -32601 "Method not found"))))))))

(defun lsp-enqueue-entry (server entry)
  (sb-thread:with-mutex ((lsp-server-message-lock server))
    (setf (lsp-server-message-queue server)
          (nconc (lsp-server-message-queue server)
                 (list entry)))
    (sb-thread:condition-broadcast
     (lsp-server-message-condition server))))

(defun lsp-start-reader-thread (server)
  (sb-thread:make-thread
   (lambda ()
     (loop
       (handler-case
           (let ((message (read-lsp-message (lsp-server-input server))))
             (if (eq message :eof)
                 (progn
                   (lsp-enqueue-entry server (list :eof))
                   (return))
                 (lsp-enqueue-entry server (list :message message))))
         (json-parse-error (condition)
           (lsp-enqueue-entry
            server
            (list :parse-error
                  (format nil "Parse error: ~A" condition))))
         (lsp-transport-error (condition)
           (lsp-enqueue-entry
            server (list :transport-error condition))
           (return)))))
   :name "castam-lsp-reader"))

(defun lsp-dequeue-entry (server timeout-seconds)
  (sb-thread:with-mutex ((lsp-server-message-lock server))
    (let ((deadline
            (and timeout-seconds
                 (+ (get-internal-real-time)
                    (round (* timeout-seconds
                              internal-time-units-per-second))))))
      (loop
        (when (lsp-server-message-queue server)
          (return (pop (lsp-server-message-queue server))))
        (let ((remaining
                (when deadline
                  (max 0.0
                       (/ (- deadline (get-internal-real-time))
                          (float internal-time-units-per-second))))))
          (when (and remaining (zerop remaining))
            (return :timeout))
          (if remaining
              (sb-thread:condition-wait
               (lsp-server-message-condition server)
               (lsp-server-message-lock server)
               :timeout remaining)
              (sb-thread:condition-wait
               (lsp-server-message-condition server)
               (lsp-server-message-lock server))))))))

(defun lsp-debounce-timeout (server)
  (let ((deadline (lsp-server-debounce-deadline server)))
    (when (and deadline
               (plusp (hash-table-count
                       (lsp-server-pending-document-uris server))))
      (max 0.0
           (/ (- deadline (get-internal-real-time))
              (float internal-time-units-per-second))))))

(defun lsp-message-defers-diagnostic-flush-p (message)
  (let ((method (and (json-object-p message)
                     (json-object-get message "method"))))
    (and (stringp method)
         (member method
                 '("textDocument/didChange"
                   "$/cancelRequest"
                   "textDocument/completion"
                   "textDocument/signatureHelp"
                   "textDocument/semanticTokens/full"
                   "textDocument/inlayHint"
                   "textDocument/codeAction"
                   "textDocument/documentSymbol")
                 :test #'string=))))

(defun lsp-message-needs-silent-analysis-p (message)
  (let ((method (and (json-object-p message)
                     (json-object-get message "method"))))
    (and (stringp method)
         (member method
                 '("textDocument/completion"
                   "textDocument/signatureHelp"
                   "textDocument/semanticTokens/full"
                   "textDocument/inlayHint"
                   "textDocument/codeAction"
                   "textDocument/documentSymbol")
                 :test #'string=))))

(defun run-lsp-server (server)
  (unwind-protect
       (progn
         (lsp-start-reader-thread server)
         (loop
           (let ((entry
                   (lsp-dequeue-entry
                    server (lsp-debounce-timeout server))))
             (cond
               ((eq entry :timeout)
                (lsp-flush-pending-documents server))
               (t
                (case (first entry)
                  (:eof
                   (lsp-flush-pending-documents server)
                   (return-from run-lsp-server
                     (or (lsp-server-exit-code server)
                         (if (lsp-server-shutdown-p server) 0 1))))
                  (:parse-error
                   (lsp-send server
                             (lsp-json-rpc-error
                              :null -32700 (second entry))))
                  (:transport-error
                   (lsp-log server "~A" (second entry))
                   (return-from run-lsp-server 1))
                  (:message
                   (let ((message (second entry)))
                     (cond
                       ((lsp-message-defers-diagnostic-flush-p message)
                        (when (lsp-message-needs-silent-analysis-p message)
                          (lsp-refresh-pending-analyses-silently server)))
                       (t
                        (lsp-flush-pending-documents server)))
                     (lsp-handle-message server message)
                     (when (lsp-server-exit-code server)
                       (return-from run-lsp-server
                         (lsp-server-exit-code server)))))))))))
    (lsp-cleanup-virtual-document server)))

(defun run-lsp (&key input output error-output root-path
                       (debounce-ms *lsp-default-debounce-ms*))
  (let ((server
          (make-lsp-server
           :input input
           :output output
           :error-output error-output
           :root-path root-path
           :debounce-ms debounce-ms)))
    (run-lsp-server server)))
