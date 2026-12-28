(in-package #:castam)

(declaim (special *lsp-keywords*))
(declaim (ftype (function (t) t) lsp-builtin-workspace-entries))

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

(defun lsp-collapse-whitespace (text)
  (let ((output (make-string-output-stream))
        (space-p nil))
    (loop for character across text
          do (if (member character '(#\Space #\Tab #\NewLine #\Return))
                 (unless space-p
                   (write-char #\Space output)
                   (setf space-p t))
                 (progn
                   (write-char character output)
                   (setf space-p nil))))
    (string-trim " " (get-output-stream-string output))))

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
  (let* ((details (diagnostic-details diagnostic))
         (binders (lsp-typed-hole-context-binders diagnostic))
         (target-core (and (not expand) (getf details :target-type)))
         (expected (diagnostic-expected diagnostic))
         (formatted
           (handler-case
               (let* ((*repl-format-module-name* (or module-name "main"))
                      (*format-line-width*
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
                   (repl-format-doc-string (repl-core-term-doc term))))
             (error () nil))))
    (when (and (stringp formatted) (plusp (length formatted)))
      (if single-line
          (lsp-collapse-whitespace formatted)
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
        (lsp-collapse-whitespace rendered)))))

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
               (let* ((*repl-format-module-name* (or module-name "main"))
                      (*format-line-width* 1000000)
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

(defun lsp-virtual-document-semantic-info (server)
  (let ((entries (or (lsp-server-virtual-document-entries server)
                     (lsp-ensure-virtual-document server))))
    (make-semantic-info
     :module-name "builtin"
     :occurrences nil
     :definitions
     (mapcar
      (lambda (entry)
        (make-semantic-definition
         :name (lsp-workspace-entry-name entry)
         :id (lsp-workspace-entry-id entry)
         :kind (lsp-workspace-entry-kind entry)
         :signature (lsp-workspace-entry-signature entry)
         :expansion (lsp-workspace-entry-expansion entry)
         :span (lsp-workspace-entry-span entry)
         :path (lsp-workspace-entry-path entry)
         :documentation (lsp-workspace-entry-documentation entry)))
      entries))))

(defun lsp-analyze-virtual-document (server source path-string)
  (let ((*diagnostic-source* source)
        (*diagnostic-path* path-string))
    (multiple-value-bind (surface parse-diagnostics)
        (parse-source-recovering source)
      (declare (ignore parse-diagnostics))
      (make-analysis-result
       :module-name "builtin"
       :source source
       :path path-string
       :surface surface
       :diagnostics nil
       :semantic-info (lsp-virtual-document-semantic-info server)))))

(defun lsp-declaration-document-path-p (path)
  (when path
    (let* ((name (file-namestring path))
           (length (length name)))
      (and (>= length 6)
           (string= ".d.ctm" name :start2 (- length 6))))))

(defun lsp-ffi-manifest-document-path-p (path)
  (when path
    (let* ((name (file-namestring path))
           (length (length name)))
      (and (>= length 8)
           (string= ".ffi.ctm" name :start2 (- length 8))))))

(defun lsp-restrict-semantic-info-for-path (semantic-info path)
  (when semantic-info
    (let ((path-key (source-path-key path)))
      (flet ((matches-p (candidate)
               (or (null candidate)
                   (string= (source-path-key candidate) path-key))))
        (make-semantic-info
         :module-name (semantic-info-module-name semantic-info)
         :occurrences
         (remove-if-not
          (lambda (occurrence)
            (matches-p (semantic-occurrence-path occurrence)))
          (semantic-info-occurrences semantic-info))
         :definitions
         (remove-if-not
          (lambda (definition)
            (matches-p (semantic-definition-path definition)))
          (semantic-info-definitions semantic-info)))))))

(defun lsp-restrict-analysis-to-document (analysis document)
  (if (analysis-result-p analysis)
      (make-analysis-result
       :module-name (analysis-result-module-name analysis)
       :source (or (analysis-result-source analysis)
                   (lsp-document-text document))
       :path (analysis-result-path analysis)
       :surface (analysis-result-surface analysis)
       :checked-program (analysis-result-checked-program analysis)
       :interface (analysis-result-interface analysis)
       :diagnostics (analysis-result-diagnostics analysis)
       :semantic-info
       (lsp-restrict-semantic-info-for-path
        (analysis-result-semantic-info analysis)
        (lsp-document-path document))
       :workspace-modules (analysis-result-workspace-modules analysis))
      analysis))

(defun lsp-analyze-declaration-document (server document source)
  (let* ((path (lsp-document-path document))
         (path-string (namestring path))
         (*diagnostic-source* source)
         (*diagnostic-path* path-string)
         (*source-store* (lsp-server-source-store server))
         (analysis
           (analyze-project
            (lsp-document-project-root document)
            :module (lsp-document-module-name document)
            :source-store (lsp-server-source-store server)))
         (surface
           (multiple-value-bind (surface parse-diagnostics)
               (parse-source-recovering source)
             (declare (ignore parse-diagnostics))
             surface)))
    (make-analysis-result
     :module-name (analysis-result-module-name analysis)
     :source source
     :path path-string
     :surface surface
     :checked-program (analysis-result-checked-program analysis)
     :interface (analysis-result-interface analysis)
     :diagnostics (analysis-result-diagnostics analysis)
     :semantic-info
     (lsp-restrict-semantic-info-for-path
      (analysis-result-semantic-info analysis)
      path)
     :workspace-modules (analysis-result-workspace-modules analysis))))

(defun lsp-analyze-ffi-manifest-document (server document source)
  (let* ((path (lsp-document-path document))
         (path-string (namestring path))
         (*diagnostic-source* source)
         (*diagnostic-path* path-string)
         (*source-store* (lsp-server-source-store server))
         (analysis
           (analyze-project
            (lsp-document-project-root document)
            :module (lsp-document-module-name document)
            :source-store (lsp-server-source-store server))))
    (make-analysis-result
     :module-name (analysis-result-module-name analysis)
     :source source
     :path path-string
     :surface (make-surface-program :items nil :span nil)
     :checked-program nil
     :interface nil
     :diagnostics (analysis-result-diagnostics analysis)
     :semantic-info
     (make-semantic-info
      :module-name (analysis-result-module-name analysis))
     :workspace-modules (analysis-result-workspace-modules analysis))))

(defun lsp-analyze-source-for-document (server document source)
  (let* ((path (lsp-document-path document))
         (path-string (namestring path))
         (store (lsp-server-source-store server)))
    (cond
      ((lsp-prelude-source-path-p path)
       (let ((*diagnostic-source* source)
             (*diagnostic-path* path-string))
         (analyze-prelude-source source :path path-string)))
      ((lsp-virtual-source-path-p server path)
       (lsp-analyze-virtual-document server source path-string))
      ((lsp-declaration-document-path-p path)
       (lsp-analyze-declaration-document server document source))
      ((lsp-ffi-manifest-document-path-p path)
       (lsp-analyze-ffi-manifest-document server document source))
      (t
       (let ((*diagnostic-source* source)
             (*diagnostic-path* path-string)
             (*source-store* store))
         (multiple-value-bind (surface parse-diagnostics)
             (parse-source-recovering source)
           (lsp-restrict-analysis-to-document
            (analyze-program-in-project
             surface
             (lsp-document-module-name document)
             (lsp-document-project-root document)
             :source-store store
             :path path-string
             :parse-diagnostics parse-diagnostics)
            document)))))))

(defun lsp-analyze-document (server document)
  (lsp-analyze-source-for-document
   server document (lsp-document-text document)))

(defun lsp-analysis-diagnostics-for-document (analysis document)
  (let ((target-key (source-path-key (lsp-document-path document))))
    (remove-if-not
     (lambda (diagnostic)
       (let ((path (diagnostic-path diagnostic)))
         (and (stringp path)
              (string= target-key (source-path-key path)))))
     (analysis-result-diagnostics analysis))))

(defun lsp-document-diagnostics (server document)
  (lsp-analysis-diagnostics-for-document
   (lsp-analyze-document server document) document))

(defparameter *lsp-default-debounce-ms* 500)

(defun lsp-send-document-diagnostics (server document diagnostics)
  (let* ((version (lsp-document-version document))
         (module-name (lsp-document-module-name document))
         (diagnostic-objects
           (mapcar
            (lambda (diagnostic)
              (lsp-diagnostic-object
               (lsp-document-text document) diagnostic module-name))
            diagnostics)))
    (when (and (eq document
                   (lsp-document-lookup
                    server (lsp-document-uri document)))
               (= version (lsp-document-version document)))
      (setf (gethash (lsp-document-uri document)
                     (lsp-server-published-diagnostics server))
            (lsp-diagnostic-identities diagnostics))
      (lsp-send
       server
       (lsp-json-object
        "jsonrpc" "2.0"
        "method" "textDocument/publishDiagnostics"
        "params"
        (lsp-json-object
         "uri" (lsp-document-uri document)
         "version" version
         "diagnostics" (make-json-array :items diagnostic-objects)))))))

(defun lsp-publish-document-diagnostics (server document)
  (lsp-send-document-diagnostics
   server document
   (lsp-document-diagnostics server document)))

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
    (sort documents #'string< :key #'lsp-document-uri)))

(defun lsp-diagnostic-identities (diagnostics)
  (mapcar #'diagnostic-identity-key diagnostics))

(defun lsp-analyze-document-and-update
    (server document &key (publish-diagnostics-p t))
  (let* ((uri (lsp-document-uri document))
         (analysis (lsp-analyze-document server document))
         (new-diagnostics
           (lsp-analysis-diagnostics-for-document analysis document)))
    (setf (gethash uri (lsp-server-analyses server)) analysis)
    (when publish-diagnostics-p
      (multiple-value-bind (old-identities published-p)
          (gethash uri (lsp-server-published-diagnostics server))
        (unless (and published-p
                     (equal old-identities
                            (lsp-diagnostic-identities new-diagnostics)))
          (lsp-send-document-diagnostics server document new-diagnostics))))
    analysis))

(defun lsp-document-dependents (server document)
  (let ((path-key (source-path-key (lsp-document-path document)))
        (module-name (lsp-document-module-name document))
        (uri (lsp-document-uri document))
        (dependents nil))
    (dolist (other (lsp-open-documents server))
      (unless (string= (lsp-document-uri other) uri)
        (let ((analysis
                (gethash (lsp-document-uri other)
                         (lsp-server-analyses server))))
          (when (and analysis
                     (some
                      (lambda (info)
                        (let ((path (workspace-module-info-path info)))
                          (or (and path
                                   (string= (source-path-key path)
                                            path-key))
                              (and (stringp module-name)
                                   (string= (workspace-module-info-name info)
                                            module-name)))))
                      (analysis-result-workspace-modules analysis)))
            (push other dependents)))))
    (nreverse dependents)))

(defun lsp-rebuild-workspace-from-analyses (server)
  (let ((analyses nil))
    (maphash (lambda (uri analysis)
               (declare (ignore uri))
               (push analysis analyses))
             (lsp-server-analyses server))
    (setf (lsp-server-workspace server)
          (lsp-workspace-rebuild
           (sort analyses
                 #'string<
                 :key (lambda (analysis)
                        (let ((path (analysis-result-path analysis)))
                          (if path (namestring path) ""))))
           :fallback-entries (lsp-builtin-workspace-entries server)))))

(defun lsp-recheck-documents (server documents &key (publish-diagnostics-p t))
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (document documents)
      (when (and document
                 (not (gethash (lsp-document-uri document) seen)))
        (setf (gethash (lsp-document-uri document) seen) t)
        (lsp-analyze-document-and-update
         server document :publish-diagnostics-p publish-diagnostics-p))))
  (lsp-rebuild-workspace-from-analyses server))

(defun lsp-refresh-pending-analyses-silently (server)
  (let ((documents nil)
        (pending (lsp-server-pending-document-uris server)))
    (when (plusp (hash-table-count pending))
      (maphash
       (lambda (uri value)
         (declare (ignore value))
         (let ((document (lsp-document-lookup server uri)))
           (when document
             (let ((cached (gethash uri (lsp-server-analyses server))))
               (unless (and cached
                            (string= (analysis-result-source cached)
                                     (lsp-document-text document)))
                 (push document documents))))))
       pending)
      (when documents
        (let ((affected nil)
              (seen (make-hash-table :test #'equal)))
          (dolist (document (sort documents #'string< :key #'lsp-document-uri))
            (unless (gethash (lsp-document-uri document) seen)
              (setf (gethash (lsp-document-uri document) seen) t)
              (push document affected))
            (dolist (dependent
                     (lsp-document-dependents server document))
              (unless (gethash (lsp-document-uri dependent) seen)
                (setf (gethash (lsp-document-uri dependent) seen) t)
                (push dependent affected))))
          (lsp-recheck-documents
           server (nreverse affected) :publish-diagnostics-p nil))))))

(defun lsp-mark-document-dirty (server uri)
  (setf (gethash uri (lsp-server-pending-document-uris server)) t)
  (setf (lsp-server-debounce-deadline server)
        (+ (get-internal-real-time)
           (round (* (/ (lsp-server-debounce-ms server) 1000.0)
                     internal-time-units-per-second)))))

(defun lsp-flush-pending-documents (server)
  (let ((documents nil)
        (pending (lsp-server-pending-document-uris server)))
    (when (plusp (hash-table-count pending))
      (maphash
       (lambda (uri value)
         (declare (ignore value))
         (let ((document (lsp-document-lookup server uri)))
           (when document
             (push document documents))))
       pending)
      (clrhash pending)
      (setf (lsp-server-debounce-deadline server) nil)
      (when documents
        (let ((affected nil)
              (seen (make-hash-table :test #'equal)))
          (dolist (document (sort documents #'string< :key #'lsp-document-uri))
            (unless (gethash (lsp-document-uri document) seen)
              (setf (gethash (lsp-document-uri document) seen) t)
              (push document affected))
            (dolist (dependent
                     (lsp-document-dependents server document))
              (unless (gethash (lsp-document-uri dependent) seen)
                (setf (gethash (lsp-document-uri dependent) seen) t)
                (push dependent affected))))
          (lsp-recheck-documents server (nreverse affected)))))
    (unless (plusp (hash-table-count pending))
      (setf (lsp-server-debounce-deadline server) nil))))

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
      ((surface-newtype-p value) 5)
      ((or (surface-combination-type-p value)
           (surface-combination-p value)
           (surface-record-update-p value))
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
    ((surface-total-p node)
     (format nil "total ~A" (lsp-surface-display (surface-total-type node))))
    ((surface-multiplicity-p node)
     (format nil "~A ~A"
             (surface-multiplicity-kind node)
             (lsp-surface-display (surface-multiplicity-type node))))
    ((surface-parameter-p node)
     (let ((name (surface-parameter-name node))
           (annot (surface-parameter-annotation node)))
       (if (and name (plusp (length name)) annot)
           (format nil "~A: ~A" name (lsp-surface-display annot))
           (if annot (lsp-surface-display annot) (or name "?")))))
    ((surface-function-type-p node)
     (let* ((params (surface-function-type-parameters node))
            (param-strs (mapcar #'lsp-surface-display params))
            (res (lsp-surface-display (surface-function-type-result node))))
       (if (= (length param-strs) 1)
           (let ((p (first params)))
             (if (and (surface-parameter-p p)
                      (surface-parameter-name p)
                      (plusp (length (surface-parameter-name p))))
                 (format nil "(~A) -> ~A" (first param-strs) res)
                 (format nil "~A -> ~A" (first param-strs) res)))
           (format nil "(~{~A~^, ~}) -> ~A" param-strs res))))
    ((surface-combination-type-p node)
     (let ((keys (surface-combination-type-keys node)))
       (if (null keys)
           "{}"
           (format nil "{ ~{~A~^, ~} }"
                   (mapcar (lambda (k)
                             (if (surface-signature-p k)
                                 (format nil "~A: ~A"
                                         (surface-signature-name k)
                                         (lsp-surface-display
                                          (surface-signature-annotation k)))
                                 (lsp-surface-display k)))
                           keys)))))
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
    ((surface-oracle-p item)
     (list (lsp-symbol-object
            (surface-oracle-name item)
            (if (and (surface-oracle-annotation item)
                     (lsp-function-type-p (surface-oracle-annotation item)))
                12 13)
            source (surface-oracle-span item))))
    ((surface-proof-block-p item)
     (list (lsp-symbol-object
            (format nil "proof ~A" (surface-proof-block-target-name item))
            12 source (surface-proof-block-span item))))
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

(defun lsp-position-to-char-column (source line character)
  (let* ((line-start (source-line-start-index source (1+ line))))
    (if (null line-start)
        1
        (let ((line-end (source-line-end-index source line-start))
              (index line-start)
              (width 0)
              (offset 0))
          (loop while (< index line-end)
                do (let* ((char (char source index))
                          (units (if (> (char-code char) #xFFFF) 2 1)))
                     (if (<= (+ width units) character)
                         (progn
                           (incf width units)
                           (incf offset)
                           (incf index))
                         (return))))
          (1+ offset)))))

(defun lsp-position-to-char-index (source line character)
  (let* ((line-start (source-line-start-index source (1+ line)))
         (column (lsp-position-to-char-column source line character)))
    (if line-start
        (min (length source) (+ line-start (1- column)))
        (length source))))

(defun lsp-point-in-span-p (line column span)
  (when span
    (let ((start-line (span-start-line span))
          (start-column (span-start-column span))
          (end-line (span-end-line span))
          (end-column (span-end-column span)))
      (and (or (< start-line line)
               (and (= start-line line)
                    (<= start-column column)))
           (or (< line end-line)
               (and (= line end-line)
                    (<= column end-column)))))))

(defun lsp-point-in-occurrence-span-p (line column span)
  (when span
    (let ((start-line (span-start-line span))
          (start-column (span-start-column span))
          (end-line (span-end-line span))
          (end-column (span-end-column span)))
      (and (or (< start-line line)
               (and (= start-line line)
                    (<= start-column column)))
           (or (< line end-line)
               (and (= line end-line)
                    (<= column end-column)))))))

(defun lsp-span-distance (span)
  (when span
    (+ (* 1000000 (- (span-end-line span)
                     (span-start-line span)))
       (- (span-end-column span)
          (span-start-column span)))))

(defun lsp-occurrence-path-matches-p (occurrence path)
  (or (null path)
      (null (semantic-occurrence-path occurrence))
      (string= (source-path-key (semantic-occurrence-path occurrence))
               (source-path-key path))))

(defun lsp-document-occurrence-at (analysis source line character
                                   &optional path)
  (let* ((column (lsp-position-to-char-column source line character))
         (line1 (1+ line))
         (semantic-info (analysis-result-semantic-info analysis))
         (candidates
           (when semantic-info
             (remove-if-not
              (lambda (occurrence)
                (and (lsp-occurrence-path-matches-p occurrence path)
                     (lsp-point-in-occurrence-span-p
                      line1 column
                      (semantic-occurrence-span occurrence))))
              (semantic-info-occurrences semantic-info)))))
    (first
     (sort candidates
           (lambda (left right)
             (let* ((left-span (semantic-occurrence-span left))
                    (right-span (semantic-occurrence-span right))
                    (left-starts
                      (and left-span
                           (= (span-start-line left-span) line1)
                           (= (span-start-column left-span) column)))
                    (right-starts
                      (and right-span
                           (= (span-start-line right-span) line1)
                           (= (span-start-column right-span) column))))
               (cond
                 ((and left-starts (not right-starts)) t)
                 ((and right-starts (not left-starts)) nil)
                 (t (< (or (lsp-span-distance left-span)
                           most-positive-fixnum)
                       (or (lsp-span-distance right-span)
                           most-positive-fixnum))))))))))

(defun lsp-token-char-p (character)
  (and character
       (or (alphanumericp character)
           (char= character #\_)
           (char= character #\.))))

(defun lsp-trim-token-dots (string)
  (string-trim "." string))

(defun lsp-identifier-under-position (source line character)
  (let* ((index (lsp-position-to-char-index source line character))
         (length (length source))
         (position index))
    (when (and (or (= position length)
                   (not (lsp-token-char-p (char source position))))
               (> position 0)
               (lsp-token-char-p (char source (1- position))))
      (decf position))
    (when (and (< position length)
               (lsp-token-char-p (char source position)))
      (let ((start position)
            (end (1+ position)))
        (loop while (and (> start 0)
                         (lsp-token-char-p (char source (1- start))))
              do (decf start))
        (loop while (and (< end length)
                         (lsp-token-char-p (char source end)))
              do (incf end))
        (lsp-trim-token-dots (subseq source start end))))))

(defun lsp-identifier-prefix-before-position (source line character)
  (let* ((index (lsp-position-to-char-index source line character))
         (start index))
    (loop while (and (> start 0)
                     (lsp-token-char-p (char source (1- start))))
          do (decf start))
    (lsp-trim-token-dots (subseq source start index))))

(defun lsp-entry-source-text (server entry)
  (or (lsp-workspace-entry-source entry)
      (let ((path (lsp-workspace-entry-path entry)))
        (when path
          (multiple-value-bind (source found-p)
              (source-store-overlay-read
               (lsp-server-source-store server) path)
            (if found-p
                source
                (handler-case (read-source-file path)
                  (error () nil))))))))

(defun lsp-location-object (server path source span)
  (when (and path span)
    (let ((source-text
            (or source
                (multiple-value-bind (overlay found-p)
                    (source-store-overlay-read
                     (lsp-server-source-store server) path)
                  (if found-p
                      overlay
                      (handler-case (read-source-file path)
                        (error () nil)))))))
      (when source-text
        (lsp-json-object
         "uri" (lsp-file-uri path)
         "range" (lsp-range-object source-text span))))))

(defun lsp-entry-location-object (server entry)
  (lsp-location-object
   server
   (lsp-workspace-entry-path entry)
   (lsp-entry-source-text server entry)
   (lsp-workspace-entry-span entry)))

(defun lsp-resolve-workspace-entries (index name)
  (or (lsp-workspace-entries index name)
      (let ((dot (position #\. name :from-end t)))
        (when dot
          (lsp-workspace-entries index (subseq name (1+ dot)))))))

(defun lsp-format-semantic-type
    (type module-name &key (multiplicity :default) (expand nil)
                         context-binders (single-line nil))
  (handler-case
      (let* ((*repl-format-module-name* (or module-name "main"))
             (*format-line-width* (if single-line 1000000 *format-line-width*))
             (depth (length context-binders))
             (term (if expand
                       (readback-value-expanded type depth)
                       (readback-value type depth)))
             (*repl-binder-scope* context-binders))
        (repl-format-doc-string
         (repl-annotated-type-doc term multiplicity)))
    (error () nil)))

(defun lsp-format-occurrence-type
    (occurrence module-name &key (expand nil) (single-line nil))
  (when (and occurrence (semantic-occurrence-type occurrence))
    (lsp-format-semantic-type
     (semantic-occurrence-type occurrence)
     module-name
     :multiplicity (semantic-occurrence-multiplicity occurrence)
     :expand expand
     :context-binders
     (semantic-occurrence-context-binders occurrence)
     :single-line single-line)))

(defun lsp-semantic-type-alias-expandable-p (type)
  (let* ((value (and type
                     (handler-case
                         (force-semantic-value type)
                       (error () nil))))
         (source (and value (semantic-type-source value))))
    (and source
         (eq (sem-type-source-kind source) :alias)
         (sem-type-source-expandable-p source))))

(defun lsp-format-core-signature (signature module-name &key constructor-p)
  (handler-case
      (let* ((*repl-format-module-name* (or module-name "main"))
             (text (repl-format-doc-string (repl-core-term-doc signature))))
        (if (and constructor-p
                 (core-pi-group-p signature)
                 (notany (lambda (b)
                           (and (eq (core-binder-visibility b) :explicit)
                                (not (member (core-binder-role b)
                                             '(:dictionary :proof)))))
                         (core-pi-group-binders signature)))
            (let ((marker (search "() -> " text)))
              (if marker
                  (concatenate 'string
                               (subseq text 0 marker)
                               " "
                               (subseq text (+ marker 6)))
                  text))
            text))
    (error () nil)))

(defun lsp-format-global-id (id module-name)
  (handler-case
      (let ((*repl-format-module-name* (or module-name "main")))
        (repl-format-doc-string
         (repl-core-term-doc (make-core-global :id id))))
    (error () nil)))

(defun lsp-semantic-newtype-chain-lines
    (type module-name &optional seen)
  (handler-case
      (let* ((value (unwrap-semantic-multiplicity
                     (force-semantic-value type)))
             (source (semantic-type-source value)))
        (when (and (sem-newtype-type-p value)
                   source
                   (eq (sem-type-source-kind source) :nominal)
                   (stringp (sem-type-source-global-id source)))
          (let ((id (sem-type-source-global-id source)))
            (unless (member id seen :test #'string=)
              (let* ((name (lsp-format-global-id id module-name))
                     (underlying (sem-newtype-type-underlying value))
                     (underlying-text
                       (lsp-format-semantic-type underlying module-name)))
                (when (and name underlying-text)
                  (cons (format nil "~A = newtype ~A" name underlying-text)
                        (lsp-semantic-newtype-chain-lines
                         underlying module-name (cons id seen)))))))))
    (error () nil)))

(defun lsp-core-newtype-chain-lines
    (index name core module-name &optional seen)
  (when (core-newtype-p core)
    (let* ((underlying (core-newtype-underlying core))
           (underlying-text
             (lsp-format-core-signature underlying module-name)))
      (when underlying-text
        (let ((line (format nil "~A = newtype ~A" name underlying-text)))
          (cons
           line
           (when (core-global-p underlying)
             (let* ((id (core-global-id underlying)))
               (unless (member id seen :test #'string=)
                 (let* ((next-entry
                          (first (lsp-workspace-entries-for-id index id)))
                        (next-name
                          (and next-entry
                               (lsp-workspace-entry-name next-entry)))
                        (next-expansion
                          (and next-entry
                               (lsp-workspace-entry-expansion next-entry))))
                   (when (and next-name (core-newtype-p next-expansion))
                     (lsp-core-newtype-chain-lines
                      index next-name next-expansion module-name
                      (cons id seen)))))))))))))

(defun lsp-single-line-display (text)
  (let ((output (make-string-output-stream))
        (space-p nil))
    (loop for character across text
          do (if (member character '(#\Space #\Tab #\NewLine #\Return))
                 (unless space-p
                   (write-char #\Space output)
                   (setf space-p t))
                 (progn
                   (write-char character output)
                   (setf space-p nil))))
    (string-trim " " (get-output-stream-string output))))

(defvar *lsp-virtual-document-counter* 0)

(defun lsp-builtin-declarations ()
  (let ((environment
          (elaboration-state-snapshot-global-env
           (prelude-snapshot-state
            (prelude-snapshot-for-source *prelude-source*))))
        (seen (make-hash-table :test #'equal))
        (types nil)
        (oracles nil))
    (flet ((add-declaration (name id kind)
             (unless (gethash name seen)
               (setf (gethash name seen) t)
               (let* ((definition (lookup-core-definition environment id))
                      (signature
                        (and definition
                             (core-definition-signature definition)))
                      (formatted
                        (and signature
                             (lsp-format-core-signature
                              signature "builtin")))
                      (formatted
                        (and formatted
                             (lsp-single-line-display formatted)))
                      (display
                        (or formatted
                            (cond
                              ((string= name "Type")
                               "TypeUniverse(0)")
                              ((eq kind :builtin-type) "Type")
                              (t "?")))))
                 (list :name name
                       :id id
                       :kind kind
                       :signature signature
                       :display display)))))
      (let ((declaration
              (add-declaration "Type" "std:Type" :builtin-type)))
        (when declaration (push declaration types)))
      (dolist (entry *builtin-type-names*)
        (unless (string= (car entry) "Type")
          (let ((declaration
                  (add-declaration (car entry) (cdr entry)
                                   :builtin-type)))
            (when declaration (push declaration types)))))
      (dolist (entry *builtin-oracle-names*)
        (let ((declaration
                (add-declaration (car entry) (cdr entry) :oracle)))
          (when declaration (push declaration oracles))))
      (append
       (sort types #'string<
             :key (lambda (declaration)
                    (getf declaration :name)))
       (sort oracles #'string<
             :key (lambda (declaration)
                    (getf declaration :name)))))))

(defun lsp-virtual-document-pathname ()
  (let ((directory
          (merge-pathnames
           (format nil "castam-lsp-~D-~D/"
                   (sb-posix:getpid)
                   (incf *lsp-virtual-document-counter*))
           (uiop:temporary-directory))))
    (merge-pathnames "builtins.d.ctm" directory)))

(defun lsp-virtual-declaration-line (declaration)
  (let ((name (getf declaration :name))
        (display (getf declaration :display)))
    (if (eq (getf declaration :kind) :oracle)
        (format nil "~A: ~A = oracle" name display)
        (format nil "~A: ~A" name display))))

(defun lsp-virtual-builtin-source-and-spans (declarations)
  (let* ((header "// Castam builtin declarations (read-only)")
         (declare-lines
           (mapcar #'lsp-virtual-declaration-line declarations))
         (raw-source
           (format nil "~A~%~{~A~%~}" header declare-lines))
         (formatted (format-source raw-source))
         (source (if (stringp formatted) formatted raw-source))
         (spans (make-hash-table :test #'equal)))
    (handler-case
        (multiple-value-bind (program diagnostics)
            (parse-source-recovering source)
          (declare (ignore diagnostics))
          (dolist (item (surface-program-items program))
            (cond
              ((surface-signature-p item)
               (let ((name (surface-signature-name item)))
                 (setf (gethash name spans)
                       (prefix-span (surface-span item)
                                    (length name)))))
              ((surface-oracle-p item)
               (let ((name (surface-oracle-name item)))
                 (setf (gethash name spans)
                       (prefix-span (surface-span item)
                                    (length name))))))))
      (error () nil))
    (if (every (lambda (declaration)
                 (gethash (getf declaration :name) spans))
               declarations)
        (values source spans)
        (let ((fallback-spans (make-hash-table :test #'equal))
              (line 2))
          (dolist (declaration declarations)
            (let ((name (getf declaration :name)))
              (setf (gethash name fallback-spans)
                    (make-span
                     :start-line line
                     :start-column 1
                     :end-line line
                     :end-column (1+ (length name)))))
            (incf line))
          (values (format nil "~A~%~{~A~%~}" header declare-lines)
                  fallback-spans)))))

(defun lsp-ensure-virtual-document (server)
  (or (lsp-server-virtual-document-entries server)
      (let* ((path (lsp-virtual-document-pathname))
             (declarations (lsp-builtin-declarations)))
        (multiple-value-bind (source spans)
            (lsp-virtual-builtin-source-and-spans declarations)
          (let ((entries
                  (mapcar
                   (lambda (declaration)
                     (let ((name (getf declaration :name)))
                       (make-lsp-workspace-entry
                        :name name
                        :id (getf declaration :id)
                        :kind (getf declaration :kind)
                        :signature (getf declaration :signature)
                        :path path
                        :span (gethash name spans)
                        :source source
                        :module-name "builtin")))
                   declarations)))
            (ensure-directories-exist path)
            (with-open-file (stream path
                                    :direction :output
                                    :if-exists :supersede
                                    :if-does-not-exist :create
                                    :external-format :utf-8)
              (write-string source stream))
            (setf (lsp-server-virtual-document-path server) path
                  (lsp-server-virtual-document-source server) source
                  (lsp-server-virtual-document-entries server) entries)
            entries)))))

(defun lsp-builtin-workspace-entries (server)
  (lsp-ensure-virtual-document server))

(defun lsp-cleanup-virtual-document (server)
  (let ((path (lsp-server-virtual-document-path server)))
    (when path
      (ignore-errors (delete-file path))
      (setf (lsp-server-virtual-document-path server) nil
            (lsp-server-virtual-document-source server) nil
            (lsp-server-virtual-document-entries server) nil))))

(defun lsp-workspace-symbol-kind (entry)
  (case (lsp-workspace-entry-kind entry)
    ((:function :recursive-function :oracle) 12)
    (:constructor 22)
    ((:inductive :choice) 10)
    (:interface 11)
    (:method 6)
    (:record-type 23)
    ((:nominal :builtin-type :type) 5)
    (otherwise 13)))

(defun lsp-workspace-symbols-result (server params)
  (let ((query (and (json-object-p params)
                    (json-object-get params "query"))))
    (if (not (stringp query))
        (make-json-array :items nil)
        (let ((index (lsp-server-workspace server))
              (normalized (string-downcase query))
              (items nil))
          (when index
            (dolist (name (lsp-workspace-all-names index))
              (when (search normalized (string-downcase name))
                (let* ((entry (first (lsp-workspace-entries index name)))
                       (location
                         (and entry
                              (lsp-entry-location-object server entry))))
                  (when location
                    (push (lsp-json-object
                           "name" name
                           "kind" (lsp-workspace-symbol-kind entry)
                           "location" location)
                          items))))))
          (make-json-array :items (nreverse items))))))

(defun lsp-params-document-and-position (params)
  (let* ((text-document
           (and (json-object-p params)
                (json-object-get params "textDocument")))
         (position
           (and (json-object-p params)
                (json-object-get params "position")))
         (uri (and (json-object-p text-document)
                   (json-object-get text-document "uri")))
         (line (and (json-object-p position)
                    (json-object-get position "line")))
         (character (and (json-object-p position)
                         (json-object-get position "character"))))
    (values uri line character)))

(defun lsp-definition-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character)))
          :null
          (let* ((source (lsp-document-text document))
                 (analysis
                   (or (gethash uri (lsp-server-analyses server))
                       (lsp-analyze-document server document)))
                 (occurrence
                   (lsp-document-occurrence-at
                    analysis source line character
                    (lsp-document-path document)))
                 (index (lsp-server-workspace server))
                 (locations nil))
            (if occurrence
                (let ((target-kind (semantic-occurrence-target-kind occurrence))
                      (target-id (semantic-occurrence-target-id occurrence))
                      (name (semantic-occurrence-name occurrence))
                      (definition-path
                        (semantic-occurrence-definition-path occurrence))
                      (definition-span
                        (semantic-occurrence-definition-span occurrence)))
                  (cond
                    ((and definition-path definition-span)
                     (let* ((same-p
                              (string=
                               (source-path-key definition-path)
                               (source-path-key
                                (lsp-document-path document))))
                            (location
                              (lsp-location-object
                               server
                               (if same-p
                                   (lsp-document-path document)
                                   (pathname definition-path))
                               (if same-p source nil)
                               definition-span)))
                       (when location (push location locations))))
                    ((eq target-kind :local) nil)
                    (t
                     (when (stringp target-id)
                       (dolist (entry
                                (lsp-workspace-entries-for-id
                                 index target-id))
                         (let ((location
                                 (lsp-entry-location-object server entry)))
                           (when location (push location locations)))))
                     (unless locations
                       (dolist (entry
                                (lsp-resolve-workspace-entries index name))
                         (let ((location
                                 (lsp-entry-location-object server entry)))
                           (when location (push location locations)))))))
                  (setf locations (nreverse locations)))
                (let ((name (lsp-identifier-under-position
                             source line character)))
                  (when name
                    (dolist (entry
                             (lsp-resolve-workspace-entries
                              index name))
                      (let ((location
                              (lsp-entry-location-object server entry)))
                        (when location (push location locations)))))
                  (setf locations (nreverse locations))))
            (if locations
                (make-json-array :items locations)
                :null))))))

(defun lsp-builtin-special-hover-info (target-id)
  (cond
    ((equal target-id "std:Acc")
     (values "<A...>(R: (A..., A...) -> Type, x...: A...) -> Type"
             "Accessibility predicate for well-founded recursion."))
    ((equal target-id *acc-intro-constructor-unique-id*)
     (values "(below: (y..., erase R(y..., x...)) -> Acc(R, y...)) -> Acc(R, x...)"
             "Introduces an accessibility witness Acc(R, x...)."))
    ((equal target-id "std:wfRec")
     (values "(wf: (z...) -> Acc(R, z...), step: (x..., rec) -> B(x...)) -> total ((x...) -> B(x...))"
             "Well-founded recursion over a well-founded relation."))
    ((equal target-id "std:wfRecAcc")
     (values "(ev: Acc(R, x...), step: (x..., rec) -> B(x...), x...) -> B(x...)"
             "Well-founded recursion driven directly by an accessibility proof."))
    (t (values nil nil))))

(defun lsp-typed-hole-diagnostic-at (analysis document source line character)
  (let ((column (lsp-position-to-char-column source line character))
        (line1 (1+ line)))
    (find-if
     (lambda (diagnostic)
       (and (eq (diagnostic-code diagnostic) :typed-hole)
            (lsp-point-in-occurrence-span-p
             line1 column (diagnostic-span diagnostic))))
     (lsp-analysis-diagnostics-for-document analysis document))))

(defun lsp-typed-hole-context-lines (diagnostic module-name)
  (let* ((details (diagnostic-details diagnostic))
         (context (getf details :context))
         (*repl-format-module-name* (or module-name "main"))
         (*repl-binder-scope* (lsp-typed-hole-context-binders diagnostic))
         (lines nil))
    (dolist (entry context (nreverse lines))
      (let ((name (getf entry :name))
            (type-term (getf entry :type))
            (multiplicity (or (getf entry :multiplicity) :default))
            (dictionary-p (getf entry :dictionary-p)))
        (when (and (not dictionary-p)
                   (stringp name)
                   (plusp (length name)))
          (let ((type-text
                  (when type-term
                    (handler-case
                        (repl-format-doc-string
                         (repl-annotated-type-doc type-term multiplicity))
                      (error () nil)))))
            (push (format nil "~A: ~A" name (or type-text "?"))
                  lines)))))))

(defun lsp-typed-hole-constraint-lines (diagnostic module-name)
  (let* ((details (diagnostic-details diagnostic))
         (constraints (getf details :constraints))
         (*repl-format-module-name* (or module-name "main"))
         (*repl-binder-scope* (lsp-typed-hole-context-binders diagnostic))
         (lines nil))
    (dolist (constraint constraints (nreverse lines))
      (let* ((interface (getf constraint :interface))
             (arguments (getf constraint :arguments))
             (rendered
               (mapcar
                (lambda (argument)
                  (handler-case
                      (repl-format-doc-string (repl-core-term-doc argument))
                    (error () "?")))
                arguments)))
        (push (format nil "~A~A"
                      interface
                      (if arguments
                          (format nil "(~{~A~^, ~})" rendered)
                          ""))
              lines)))))

(defun lsp-typed-hole-hover-result (source document diagnostic)
  (let* ((module-name (lsp-document-module-name document))
         (label (lsp-typed-hole-label diagnostic))
         (expected (diagnostic-expected diagnostic))
         (type-text
           (lsp-typed-hole-expected-type-string diagnostic module-name))
         (expanded-type
           (when (and expected (lsp-semantic-type-alias-expandable-p expected))
             (lsp-typed-hole-expected-type-string
              diagnostic module-name :expand t)))
         (newtype-expansion
           (when expected
             (lsp-semantic-newtype-chain-lines expected module-name)))
         (expansion-lines
           (cond
             (newtype-expansion newtype-expansion)
             ((and type-text expanded-type
                   (not (equal type-text expanded-type)))
              (list (format nil "~A: ~A" label expanded-type)))
             (t nil)))
         (context-lines
           (lsp-typed-hole-context-lines diagnostic module-name))
         (constraint-lines
           (lsp-typed-hole-constraint-lines diagnostic module-name))
         (parts nil))
    (if type-text
        (push (format nil "```castam~%~A: ~A~%```" label type-text) parts)
        (push (format nil "`~A` (type unknown)" label) parts))
    (when expansion-lines
      (push (format nil "Expanded:~%```castam~%~{~A~%~}```" expansion-lines)
            parts))
    (when context-lines
      (push (format nil "Context:~%```castam~%~{~A~%~}```" context-lines)
            parts))
    (when constraint-lines
      (push (format nil "Constraints:~%```castam~%~{~A~%~}```" constraint-lines)
            parts))
    (let ((contents
            (lsp-json-object
             "kind" "markdown"
             "value" (format nil "~{~A~%~^~%~}" (nreverse parts))))
          (span (diagnostic-span diagnostic)))
      (if span
          (lsp-json-object
           "contents" contents
           "range" (lsp-range-object source span))
          (lsp-json-object "contents" contents)))))

(defun lsp-lookup-module-doc (index module-path)
  (when (and index (stringp module-path) (plusp (length module-path)))
    (let ((docs-table (lsp-workspace-index-module-docs index)))
      (or (gethash module-path docs-table)
          (let ((trimmed (string-left-trim '(#\. #\/) module-path)))
            (or (gethash trimmed docs-table)
                (maphash
                 (lambda (key value)
                   (when (and (stringp key)
                              (or (string= key module-path)
                                  (and (>= (length key) (length trimmed))
                                       (string= key trimmed
                                                :start1 (- (length key)
                                                           (length trimmed))))))
                     (return-from lsp-lookup-module-doc value)))
                 docs-table)))))))

(defun lsp-hover-module-doc-at-position (analysis index source line character)
  (let* ((surface (and analysis (analysis-result-surface analysis)))
         (items (and surface (surface-program-items surface)))
         (cursor-line (1+ line))
         (cursor-col (lsp-position-to-char-column source line character))
         (identifier (lsp-identifier-under-position source line character)))
    (labels ((span-contains-p (span)
               (and span
                    (or (> cursor-line (span-start-line span))
                        (and (= cursor-line (span-start-line span))
                             (>= cursor-col (span-start-column span))))
                    (or (< cursor-line (span-end-line span))
                        (and (= cursor-line (span-end-line span))
                             (<= cursor-col (span-end-column span)))))))
      (dolist (item items)
        (cond
          ((and (surface-import-p item)
                (span-contains-p (surface-import-span item)))
           (let* ((path (surface-import-path item))
                  (doc (lsp-lookup-module-doc index path)))
             (when doc
               (return-from lsp-hover-module-doc-at-position
                 (values path doc (surface-import-span item))))))
          ((and (surface-binding-p item)
                (surface-import-p (surface-binding-value item)))
           (let* ((import-node (surface-binding-value item))
                  (path (surface-import-path import-node))
                  (alias (surface-binding-name item)))
             (when (or (span-contains-p (surface-import-span import-node))
                       (and identifier (string= identifier alias)))
               (let ((doc (lsp-lookup-module-doc index path)))
                 (when doc
                   (return-from lsp-hover-module-doc-at-position
                     (values (if (and identifier (string= identifier alias))
                                 alias
                                 path)
                             doc
                             (when (span-contains-p
                                    (surface-import-span import-node))
                               (surface-import-span import-node)))))))))))
      (when identifier
        (let ((doc (lsp-lookup-module-doc index identifier)))
          (when doc
            (values identifier doc nil)))))))

(defun lsp-hover-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character)))
          :null
          (let* ((source (lsp-document-text document))
                 (analysis
                   (or (gethash uri (lsp-server-analyses server))
                       (lsp-analyze-document server document)))
                 (hole-diagnostic
                   (lsp-typed-hole-diagnostic-at
                    analysis document source line character)))
            (when hole-diagnostic
              (return-from lsp-hover-result
                (lsp-typed-hole-hover-result source document hole-diagnostic)))
            (let* ((occurrence
                     (lsp-document-occurrence-at
                      analysis source line character
                      (lsp-document-path document)))
                   (index (lsp-server-workspace server))
                   (name nil)
                   (type-text nil)
                   (header-text nil)
                   (expansion-lines nil)
                   (documentation nil)
                   (range-span nil))
            (if occurrence
                (let* ((occurrence-span
                         (semantic-occurrence-span occurrence))
                       (occurrence-details
                         (semantic-occurrence-details occurrence))
                       (occurrence-name
                         (semantic-occurrence-name occurrence))
                       (target-kind
                         (semantic-occurrence-target-kind occurrence))
                       (target-id (semantic-occurrence-target-id occurrence))
                       (entries
                         (and (not (eq target-kind :local))
                              (or (and (stringp target-id)
                                       (lsp-workspace-entries-for-id
                                        index target-id))
                                  (lsp-resolve-workspace-entries
                                   index occurrence-name))))
                       (entry (first entries))
                       (module-name (lsp-document-module-name document))
                       (display-type
                         (lsp-format-occurrence-type occurrence module-name))
                       (expanded-type
                         (when (lsp-semantic-type-alias-expandable-p
                                (semantic-occurrence-type occurrence))
                           (lsp-format-occurrence-type
                            occurrence module-name :expand t)))
                       (occurrence-newtype-expansion
                         (lsp-semantic-newtype-chain-lines
                          (semantic-occurrence-type occurrence) module-name))
                       (entry-expansion-core
                         (when entry
                           (lsp-workspace-entry-expansion entry)))
                       (entry-newtype-expansion
                         (when (and entry entry-expansion-core
                                    (core-newtype-p entry-expansion-core))
                           (lsp-core-newtype-chain-lines
                            index
                            (lsp-workspace-entry-name entry)
                            entry-expansion-core
                            module-name
                            (list (lsp-workspace-entry-id entry)))))
                       (entry-expansion
                         (when (and entry
                                    (lsp-workspace-entry-type-level-p entry)
                                    entry-expansion-core
                                    (not (core-newtype-p
                                          entry-expansion-core)))
                           (lsp-format-core-signature
                            entry-expansion-core module-name))))
                  (multiple-value-bind (special-type special-doc)
                      (lsp-builtin-special-hover-info target-id)
                    (setf name occurrence-name
                          range-span occurrence-span
                          type-text
                          (or display-type
                              (when (and entry
                                         (lsp-workspace-entry-signature entry))
                                (lsp-format-core-signature
                                 (lsp-workspace-entry-signature entry)
                                 module-name
                                 :constructor-p
                                 (eq (lsp-workspace-entry-kind entry)
                                     :constructor)))
                              special-type)
                          expansion-lines
                          (cond
                            (occurrence-newtype-expansion
                             occurrence-newtype-expansion)
                            (entry-newtype-expansion
                             entry-newtype-expansion)
                            ((and display-type expanded-type
                                  (not (equal display-type expanded-type)))
                             (list (format nil "~A: ~A"
                                           occurrence-name expanded-type)))
                            (entry-expansion
                             (list (format nil "~A = ~A"
                                           occurrence-name entry-expansion))))
                          documentation
                          (or (when entry
                                (lsp-workspace-entry-documentation entry))
                              special-doc))))
                (let ((identifier
                        (lsp-identifier-under-position
                         source line character)))
                  (when identifier
                    (let* ((entries
                             (lsp-resolve-workspace-entries
                              index identifier))
                           (entry (first entries)))
                      (when entry
                        (let* ((module-name
                                 (lsp-document-module-name document))
                               (entry-expansion-core
                                 (lsp-workspace-entry-expansion entry))
                               (entry-newtype-expansion
                                 (when (and entry-expansion-core
                                            (core-newtype-p
                                             entry-expansion-core))
                                   (lsp-core-newtype-chain-lines
                                    index
                                    (lsp-workspace-entry-name entry)
                                    entry-expansion-core
                                    module-name
                                    (list (lsp-workspace-entry-id
                                           entry)))))
                               (entry-expansion
                                 (when (and entry
                                            (lsp-workspace-entry-type-level-p
                                             entry)
                                            entry-expansion-core
                                            (not (core-newtype-p
                                                  entry-expansion-core)))
                                   (lsp-format-core-signature
                                    entry-expansion-core module-name)))
                               (sig-core (lsp-workspace-entry-signature entry))
                               (sig-type-expansion-lines
                                 (when (and (null entry-newtype-expansion)
                                            (null entry-expansion)
                                            (core-global-p sig-core))
                                   (let* ((sig-id (core-global-id sig-core))
                                          (sig-entry
                                            (first (lsp-workspace-entries-for-id
                                                    index sig-id)))
                                          (sig-exp
                                            (and sig-entry
                                                 (lsp-workspace-entry-expansion
                                                  sig-entry))))
                                     (cond
                                       ((and sig-exp (core-newtype-p sig-exp))
                                        (lsp-core-newtype-chain-lines
                                         index
                                         (lsp-workspace-entry-name sig-entry)
                                         sig-exp
                                         module-name
                                         (list (lsp-workspace-entry-id
                                                sig-entry))))
                                       ((and sig-entry
                                             (lsp-workspace-entry-type-level-p
                                              sig-entry)
                                             sig-exp)
                                        (let ((expanded
                                                (lsp-format-core-signature
                                                 sig-exp module-name)))
                                          (when expanded
                                            (list (format nil "~A: ~A"
                                                          identifier
                                                          expanded))))))))))
                          (setf name identifier
                                type-text
                                (when sig-core
                                  (lsp-format-core-signature
                                   sig-core
                                   module-name
                                   :constructor-p
                                   (eq (lsp-workspace-entry-kind entry)
                                       :constructor)))
                                expansion-lines
                                (cond
                                  (entry-newtype-expansion
                                   entry-newtype-expansion)
                                  (entry-expansion
                                   (list (format nil "~A = ~A"
                                                 identifier
                                                 entry-expansion)))
                                  (sig-type-expansion-lines
                                   sig-type-expansion-lines))
                                documentation
                                (lsp-workspace-entry-documentation
                                 entry))))))))
            (when (or (null name) (null documentation))
              (multiple-value-bind (mod-name mod-doc mod-span)
                  (lsp-hover-module-doc-at-position
                   analysis index source line character)
                (when mod-doc
                  (unless name
                    (setf name mod-name))
                  (unless range-span
                    (setf range-span mod-span))
                  (unless documentation
                    (setf documentation mod-doc)))))
            (when (and (null occurrence)
                       (let ((identifier
                               (lsp-identifier-under-position
                                source line character)))
                         identifier))
              (multiple-value-bind (m-name m-type m-doc)
                  (lsp-impl-method-hover-info server source line character)
                (when m-name
                  (setf name m-name
                        type-text m-type
                        expansion-lines nil
                        documentation (or m-doc documentation)))))
            (when name
              (let ((iface-entry
                      (first (lsp-resolve-workspace-entries index name))))
                (when (and iface-entry
                           (eq (lsp-workspace-entry-kind iface-entry) :interface))
                  (multiple-value-bind (param-names methods)
                      (lsp-resolve-interface-def server source name)
                    (when methods
                      (let* ((sig-params
                               (when type-text
                                 (let ((arrow (search " -> " type-text)))
                                   (when arrow
                                     (string-trim '(#\Space #\Tab)
                                                  (subseq type-text 0 arrow))))))
                             (params-text
                               (if (and sig-params
                                        (>= (length sig-params) 2)
                                        (char= (char sig-params 0) #\()
                                        (char= (char sig-params (1- (length sig-params))) #\)))
                                   (subseq sig-params 1 (1- (length sig-params)))
                                   (format nil "~{~A~^, ~}"
                                           (remove nil param-names))))
                             (methods-text
                               (format nil "~{~A~^, ~}"
                                       (mapcar (lambda (m)
                                                 (format nil "~A: ~A"
                                                         (first m)
                                                         (or (second m) "?")))
                                               methods))))
                        (setf header-text
                              (format nil "~A = interface (~A) => { ~A }"
                                      name params-text methods-text)
                              expansion-lines nil)))))))
            (if (null name)
                :null
                (let ((parts nil))
                  (cond
                    (header-text
                     (push (format nil "```castam~%~A~%```" header-text) parts))
                    (type-text
                     (push
                      (format nil "```castam~%~A: ~A~%```"
                              name type-text)
                      parts)))
                  (when expansion-lines
                    (push
                     (format nil "Expanded:~%```castam~%~{~A~%~}```"
                             expansion-lines)
                     parts))
                  (unless (or header-text type-text)
                    (push (format nil "`~A`" name) parts))
                  (when (and documentation
                             (plusp (length documentation)))
                    (let ((rendered (render-doc-comment-markdown documentation)))
                      (when (and rendered (plusp (length rendered)))
                        (push rendered parts))))
                  (let ((contents
                          (lsp-json-object
                           "kind" "markdown"
                           "value" (format nil "~{~A~%~^~%~}"
                                           (nreverse parts)))))
                    (if range-span
                        (lsp-json-object
                         "contents" contents
                         "range" (lsp-range-object source range-span))
                        (lsp-json-object "contents" contents)))))))))))

(defun lsp-completion-kind (entry)
  (case (lsp-workspace-entry-kind entry)
    ((:function :recursive-function) 3)
    (:constructor 4)
    ((:inductive :choice) 13)
    (:nominal 7)
    (:interface 8)
    (:method 2)
    (:builtin-type 7)
    (:oracle 3)
    (:record-type 22)
    (otherwise
     (if (let ((signature (lsp-workspace-entry-signature entry)))
           (and signature (core-universe-p signature)))
         22
         6))))

(defun lsp-prefix-match-p (prefix name)
  (or (zerop (length prefix))
      (and (>= (length name) (length prefix))
           (string-equal prefix name :end2 (length prefix)))))

(defstruct lsp-local-binding
  name
  span
  type
  (multiplicity :default))

(defun lsp-local-type-key (name span)
  (list (span-start-line span)
        (span-start-column span)
        name))

(defun lsp-occurrence-type-table (analysis)
  (let ((table (make-hash-table :test #'equal))
        (semantic-info (analysis-result-semantic-info analysis)))
    (when semantic-info
      (dolist (occurrence (semantic-info-occurrences semantic-info))
        (let ((span (semantic-occurrence-span occurrence))
              (name (semantic-occurrence-name occurrence))
              (type (semantic-occurrence-type occurrence)))
          (when (and span name type
                     (eq (semantic-occurrence-target-kind occurrence)
                         :local))
            (let ((key (lsp-local-type-key name span)))
              (unless (gethash key table)
                (setf (gethash key table)
                      (list type
                            (semantic-occurrence-multiplicity occurrence)))))))))
    table))

(defun lsp-make-local-binding (name span type-table)
  (when (and name span)
    (let ((entry (gethash (lsp-local-type-key name span) type-table)))
      (make-lsp-local-binding
       :name name
       :span span
       :type (first entry)
       :multiplicity (if entry (second entry) :default)))))

(defun lsp-pattern-local-bindings (pattern type-table)
  (cond
    ((surface-variable-pattern-p pattern)
     (let ((binding
             (lsp-make-local-binding
              (surface-variable-pattern-name pattern)
              (surface-variable-pattern-span pattern)
              type-table)))
       (if binding (list binding) nil)))
    ((surface-named-pattern-p pattern)
     (let* ((name (surface-named-pattern-name pattern))
            (span (prefix-span (surface-named-pattern-span pattern)
                               (length name)))
            (binding (lsp-make-local-binding name span type-table)))
       (append (if binding (list binding) nil)
               (lsp-pattern-local-bindings
                (surface-named-pattern-pattern pattern) type-table))))
    ((surface-constructor-pattern-p pattern)
     (append
      (loop for argument
            in (surface-constructor-pattern-arguments pattern)
            append (lsp-pattern-local-bindings argument type-table))
      (loop for argument
            in (surface-constructor-pattern-proof-arguments pattern)
            append (lsp-pattern-local-bindings argument type-table))))
    ((surface-record-pattern-p pattern)
     (loop for entry
           in (surface-record-pattern-entries pattern)
           append (lsp-pattern-local-bindings
                   (surface-record-pattern-entry-pattern entry)
                   type-table)))
    ((surface-open-pattern-p pattern)
     (let* ((name (surface-open-pattern-name pattern))
            (span (and name
                       (prefix-span (surface-open-pattern-span pattern)
                                    (length name))))
            (binding (lsp-make-local-binding name span type-table)))
       (if binding (list binding) nil)))
    (t nil)))

(defun lsp-pattern-parameters-local-bindings (parameters type-table)
  (loop for parameter in parameters
        append (lsp-pattern-local-bindings
                (surface-pattern-parameter-pattern parameter)
                type-table)))

(defun lsp-function-type-parameters-local-bindings (parameters type-table)
  (let ((bindings nil))
    (dolist (parameter parameters)
      (let ((name (surface-parameter-name parameter)))
        (when name
          (let ((binding
                  (lsp-make-local-binding
                   name
                   (prefix-span (surface-parameter-span parameter)
                                (length name))
                   type-table)))
            (when binding (push binding bindings))))))
    (nreverse bindings)))

(defun lsp-lambda-local-bindings (lambda type-table)
  (append
   (lsp-pattern-parameters-local-bindings
    (surface-lambda-implicit-parameters lambda) type-table)
   (lsp-pattern-parameters-local-bindings
    (surface-lambda-parameters lambda) type-table)))

(defun lsp-where-binding-local-binding (binding type-table)
  (let* ((name (surface-binding-name binding))
         (span (prefix-span (surface-span binding) (length name))))
    (lsp-make-local-binding name span type-table)))

(declaim (ftype (function (t t t t t) t) lsp-local-env-in-node))

(defun lsp-first-containing-child
    (children env line column type-table)
  (dolist (child children env)
    (when (and child
               (lsp-point-in-span-p line column (surface-span child)))
      (return-from lsp-first-containing-child
        (lsp-local-env-in-node child env line column type-table)))))

(defun lsp-local-env-in-node (node env line column type-table)
  (if (or (null node)
          (not (lsp-point-in-span-p line column (surface-span node))))
      env
      (cond
        ((surface-program-p node)
         (lsp-first-containing-child
          (surface-program-items node) env line column type-table))
        ((surface-binding-p node)
         (let ((value (surface-binding-value node)))
           (if (and value
                    (lsp-point-in-span-p line column (surface-span value)))
               (lsp-local-env-in-node
                value env line column type-table)
               (lsp-first-containing-child
                (list (surface-binding-annotation node))
                env line column type-table))))
        ((surface-signature-p node)
         (lsp-first-containing-child
          (list (surface-signature-annotation node))
          env line column type-table))
        ((surface-pattern-binding-p node)
         (lsp-first-containing-child
          (list (surface-pattern-binding-value node))
          env line column type-table))
        ((surface-lambda-p node)
         (let ((bindings (lsp-lambda-local-bindings node type-table))
               (body (surface-lambda-body node))
               (result (surface-lambda-result-annotation node)))
           (cond
             ((and body
                   (lsp-point-in-span-p line column (surface-span body)))
              (lsp-local-env-in-node
               body (append bindings env) line column type-table))
             ((and result
                   (lsp-point-in-span-p line column (surface-span result)))
              (lsp-local-env-in-node
               result (append bindings env) line column type-table))
             (t env))))
        ((surface-branches-p node)
         (dolist (branch (surface-branches-branches node) env)
           (when (and branch
                      (lsp-point-in-span-p line column
                                           (surface-span branch)))
             (return-from lsp-local-env-in-node
               (lsp-local-env-in-node
                branch env line column type-table)))))
        ((surface-function-type-p node)
         (let ((bindings
                 (append
                  (lsp-pattern-parameters-local-bindings
                   (surface-function-type-implicit-parameters node)
                   type-table)
                  (lsp-function-type-parameters-local-bindings
                   (surface-function-type-parameters node)
                   type-table))))
           (lsp-first-containing-child
            (append
             (mapcar #'surface-pattern-parameter-annotation
                     (surface-function-type-implicit-parameters node))
             (mapcar #'surface-parameter-annotation
                     (surface-function-type-parameters node))
             (list (surface-function-type-result node)))
            (append bindings env) line column type-table)))
        ((surface-do-p node)
         (lsp-first-containing-child
          (list (surface-do-body node))
          env line column type-table))
        ((surface-match-p node)
         (lsp-first-containing-child
          (append (surface-match-scrutinees node)
                  (surface-match-branches node))
          env line column type-table))
        ((surface-rewrite-block-p node)
         (lsp-first-containing-child
          (surface-rewrite-block-items node)
          env line column type-table))
        ((surface-let-p node)
         (let ((value (surface-let-value node))
               (body (surface-let-body node))
               (else-branch (surface-let-else-branch node)))
           (cond
             ((and value
                   (lsp-point-in-span-p line column (surface-span value)))
              (lsp-local-env-in-node
               value env line column type-table))
             ((and body
                   (lsp-point-in-span-p line column (surface-span body)))
              (let ((bindings
                      (lsp-pattern-local-bindings
                       (surface-let-pattern node) type-table)))
                (lsp-local-env-in-node
                 body (append bindings env) line column type-table)))
             ((and else-branch
                   (lsp-point-in-span-p
                    line column (surface-span else-branch)))
              (lsp-local-env-in-node
               else-branch env line column type-table))
             (t env))))
        ((surface-where-p node)
         (let ((body (surface-where-body node)))
           (cond
             ((and body
                   (lsp-point-in-span-p line column (surface-span body)))
              (if (eq (surface-where-kind node) :bindings)
                  (let ((cur env)
                        (target (surface-where-target node)))
                    (dolist (key (surface-combination-keys target) cur)
                      (when (surface-binding-p key)
                        (let ((binding
                                (lsp-where-binding-local-binding
                                 key type-table)))
                          (when binding
                            (setf cur (cons binding cur))))))
                    (lsp-local-env-in-node
                     body cur line column type-table))
                  (lsp-local-env-in-node
                   body env line column type-table)))
             (t
              (if (eq (surface-where-kind node) :bindings)
                  (let ((cur env)
                        (target (surface-where-target node)))
                    (dolist (key (surface-combination-keys target) cur)
                      (when (and (surface-binding-p key)
                                 (surface-binding-value key)
                                 (lsp-point-in-span-p
                                  line column
                                  (surface-span
                                   (surface-binding-value key))))
                        (return-from lsp-local-env-in-node
                          (lsp-local-env-in-node
                           (surface-binding-value key)
                           cur line column type-table)))
                      (when (surface-binding-p key)
                        (let ((binding
                                (lsp-where-binding-local-binding
                                 key type-table)))
                          (when binding
                            (setf cur (cons binding cur)))))))
                  (lsp-first-containing-child
                   (list (surface-where-target node))
                   env line column type-table))))))
        ((surface-if-p node)
         (lsp-first-containing-child
          (list (surface-if-condition node)
                (surface-if-then-branch node)
                (surface-if-else-branch node))
          env line column type-table))
        ((surface-application-p node)
         (lsp-first-containing-child
          (cons (surface-application-function node)
                (surface-application-arguments node))
          env line column type-table))
        ((surface-implicit-application-p node)
         (lsp-first-containing-child
          (cons (surface-implicit-application-function node)
                (surface-implicit-application-arguments node))
          env line column type-table))
        ((surface-infix-p node)
         (lsp-first-containing-child
          (list (surface-infix-left node) (surface-infix-right node))
          env line column type-table))
        ((surface-prefix-p node)
         (lsp-first-containing-child
          (list (surface-prefix-operand node))
          env line column type-table))
        ((surface-as-p node)
         (lsp-first-containing-child
          (list (surface-as-expression node) (surface-as-type node))
          env line column type-table))
        ((surface-projection-p node)
         (lsp-first-containing-child
          (list (surface-projection-object node))
          env line column type-table))
        ((surface-sequence-p node)
         (lsp-first-containing-child
          (surface-sequence-elements node)
          env line column type-table))
        ((surface-combination-p node)
         (lsp-first-containing-child
          (surface-combination-keys node)
          env line column type-table))
        ((surface-record-update-p node)
         (lsp-first-containing-child
          (cons (surface-record-update-base node)
                (surface-record-update-updates node))
          env line column type-table))
        ((surface-combination-type-p node)
         (lsp-first-containing-child
          (mapcar #'surface-signature-annotation
                  (surface-combination-type-keys node))
          env line column type-table))
        ((surface-newtype-p node)
         (lsp-first-containing-child
          (list (surface-newtype-type node))
          env line column type-table))
        ((surface-multiplicity-p node)
         (lsp-first-containing-child
          (list (surface-multiplicity-type node))
          env line column type-table))
        ((surface-total-p node)
         (lsp-first-containing-child
          (list (surface-total-type node))
          env line column type-table))
        ((surface-choice-p node)
         (lsp-first-containing-child
          (loop for constructor in (surface-choice-constructors node)
                append (append (surface-constructor-payload-types constructor)
                               (surface-constructor-proof-types constructor)))
          env line column type-table))
        ((surface-section-p node)
         (lsp-first-containing-child
          (list (surface-section-body node))
          env line column type-table))
        ((surface-interface-p node)
         (lsp-first-containing-child
          (list (surface-interface-body node))
          env line column type-table))
        ((surface-impl-p node)
         (lsp-first-containing-child
          (list (surface-impl-body node))
          env line column type-table))
        ((surface-instance-binding-p node)
         (lsp-first-containing-child
          (list (surface-instance-binding-implementation node))
          env line column type-table))
        ((surface-mutual-p node)
         (lsp-first-containing-child
          (surface-mutual-items node)
          env line column type-table))
        (t env))))

(defun lsp-local-bindings-at (analysis source line character)
  (when (and analysis source (integerp line) (integerp character))
    (let* ((type-table (lsp-occurrence-type-table analysis))
           (surface (analysis-result-surface analysis))
           (line1 (1+ line))
           (column (lsp-position-to-char-column source line character)))
      (when surface
        (lsp-local-env-in-node
         surface nil line1 column type-table)))))

(defun lsp-member-identifier-char-p (character)
  (and character
       (or (alphanumericp character)
           (char= character #\_))))

(defun lsp-member-completion-context (source line character)
  (when (and (integerp line) (integerp character))
    (let* ((index (lsp-position-to-char-index source line character))
           (prefix-start index))
      (loop while (and (> prefix-start 0)
                       (lsp-member-identifier-char-p
                        (char source (1- prefix-start))))
            do (decf prefix-start))
      (when (and (> prefix-start 0)
                 (char= (char source (1- prefix-start)) #\.))
        (let* ((receiver-end (1- prefix-start))
               (receiver-start receiver-end))
          (loop while (and (> receiver-start 0)
                           (lsp-token-char-p
                            (char source (1- receiver-start))))
                do (decf receiver-start))
          (loop while (and (< receiver-start receiver-end)
                           (char= (char source receiver-start) #\.))
                do (incf receiver-start))
          (let ((receiver (subseq source receiver-start receiver-end))
                (prefix (subseq source prefix-start index))
                (token-end index))
            (loop while (and (< token-end (length source))
                             (lsp-member-identifier-char-p
                              (char source token-end)))
                  do (incf token-end))
            (when (and (plusp (length receiver))
                       (lsp-member-identifier-char-p (char receiver 0)))
              (values receiver prefix t receiver-end token-end))))))))

(defun lsp-record-fields-from-core-type (type &optional index visited)
  (cond
    ((null type) nil)
    ((core-record-type-p type)
     (core-record-type-fields type))
    ((core-newtype-p type)
     (lsp-record-fields-from-core-type
      (core-newtype-underlying type) index visited))
    ((core-multiplicity-p type)
     (lsp-record-fields-from-core-type
      (core-multiplicity-type type) index visited))
    ((and index (core-global-p type))
     (let ((id (core-global-id type)))
       (unless (member id visited :test #'string=)
         (loop for entry in (lsp-workspace-entries-for-id index id)
               for expansion = (lsp-workspace-entry-expansion entry)
               for fields = (when expansion
                              (lsp-record-fields-from-core-type
                               expansion index (cons id visited)))
               when fields return fields))))
    (t nil)))

(defun lsp-record-fields-from-semantic-type (type)
  (let ((unwrapped
          (handler-case
              (unwrap-semantic-newtype
               (unwrap-semantic-multiplicity (force-semantic-value type)))
            (error () nil))))
    (when (and unwrapped (sem-record-type-p unwrapped))
      (core-record-type-fields
       (sem-record-type-term unwrapped)))))

(defun lsp-record-fields-for-receiver
    (server analysis receiver &optional local-bindings)
  (let* ((index (lsp-server-workspace server))
         (dot (position #\. receiver :from-end t)))
    (if dot
        (let* ((base (subseq receiver 0 dot))
               (field-name (subseq receiver (1+ dot)))
               (base-fields (lsp-record-fields-for-receiver
                             server analysis base local-bindings))
               (field (find field-name base-fields
                            :key #'core-field-name
                            :test #'string=)))
          (when field
            (lsp-record-fields-from-core-type
             (core-field-type field) index)))
        (let ((local (find receiver local-bindings
                           :key #'lsp-local-binding-name
                           :test #'string=)))
          (if local
              (when (lsp-local-binding-type local)
                (lsp-record-fields-from-semantic-type
                 (lsp-local-binding-type local)))
              (or (let ((entries
                          (lsp-resolve-workspace-entries index receiver)))
                    (loop for entry in entries
                          for fields =
                            (lsp-record-fields-from-core-type
                             (lsp-workspace-entry-signature entry) index)
                          when fields return fields))
                  (let* ((semantic-info
                           (analysis-result-semantic-info analysis))
                         (occurrences
                           (when semantic-info
                             (semantic-info-occurrences semantic-info)))
                         (fields nil))
                    (dolist (occurrence occurrences)
                      (when (and
                             (string=
                              (semantic-occurrence-name occurrence)
                              receiver)
                             (semantic-occurrence-type occurrence))
                        (let ((candidate
                                (lsp-record-fields-from-semantic-type
                                 (semantic-occurrence-type occurrence))))
                          (when candidate
                            (setf fields candidate)))))
                    fields)))))))

(defun lsp-member-completion-items
    (server document analysis receiver prefix &optional local-bindings)
  (let ((fields (lsp-record-fields-for-receiver
                 server analysis receiver local-bindings))
        (module-name (lsp-document-module-name document))
        (items nil))
    (dolist (field fields)
      (let ((name (core-field-name field)))
        (when (lsp-prefix-match-p prefix name)
          (let ((detail
                  (lsp-format-core-signature
                   (core-field-type field) module-name)))
            (push (make-json-object
                   :members
                   (append
                    (list (cons "label" name)
                          (cons "kind" 5))
                    (when detail
                      (list (cons "detail" detail)))))
                  items)))))
    (make-json-array :items (nreverse items))))

(defun lsp-builtin-choice-constructor-names (term)
  (cond
    ((core-choice-p term)
     (mapcar #'core-constructor-spec-name
             (core-choice-constructors term)))
    ((core-lam-group-p term)
     (lsp-builtin-choice-constructor-names
      (core-lam-group-body term)))
    (t nil)))

(defun lsp-builtin-constructor-names ()
  (let ((names nil))
    (dolist (entry (standard-core-environment))
      (let ((definition (cdr entry)))
        (when (member (core-definition-kind definition)
                      '(:inductive :nominal))
          (dolist (name (lsp-builtin-choice-constructor-names
                         (core-definition-body definition)))
            (when (and name
                       (not (member name names :test #'string=)))
              (push name names))))))
    (sort names #'string<)))

(defun lsp-module-path-completion-context (source line character)
  (when (and (stringp source) (integerp line) (integerp character))
    (let* ((cursor (lsp-position-to-char-index source line character))
           (line-start (or (and cursor (plusp cursor)
                                (let ((nl (position #\Newline source
                                                    :end cursor :from-end t)))
                                  (if nl (1+ nl) 0)))
                           0))
           (prefix (when cursor (subseq source line-start cursor))))
      (when prefix
        (let ((in-string nil)
              (quote-start nil)
              (escaped nil))
          (loop for i from 0 below (length prefix)
                for ch = (char prefix i)
                do (cond
                     (escaped (setf escaped nil))
                     ((and in-string (char= ch #\\))
                      (setf escaped t))
                     ((char= ch #\")
                      (if in-string
                          (setf in-string nil quote-start nil)
                          (setf in-string t quote-start i)))))
          (when (and in-string quote-start)
            (let* ((before
                     (string-right-trim '(#\Space #\Tab)
                                        (subseq prefix 0 quote-start)))
                   (len (length before))
                   (matches-import
                     (and (>= len 7)
                          (string= "import(" before :start2 (- len 7))
                          (or (= len 7)
                              (not (lsp-member-identifier-char-p
                                    (char before (- len 8)))))))
                   (matches-impl
                     (or (and (>= len 11)
                              (string= "import impl" before
                                       :start2 (- len 11))
                              (or (= len 11)
                                  (not (lsp-member-identifier-char-p
                                        (char before (- len 12))))))
                         (and (>= len 11)
                              (string= "export impl" before
                                       :start2 (- len 11))
                              (or (= len 11)
                                  (not (lsp-member-identifier-char-p
                                        (char before (- len 12)))))))))
              (when (or matches-import matches-impl)
                (values (subseq prefix (1+ quote-start)) t)))))))))

(defun lsp-doc-line-at (source line-index)
  (let ((lines (doc-split-lines source)))
    (when (and (>= line-index 0) (< line-index (length lines)))
      (nth line-index lines))))

(defun lsp-doc-blank-line (source line-index)
  "Replace LINE-INDEX (0-based) in SOURCE with spaces so unclosed /** does not break parsing."
  (let ((lines (doc-split-lines source)))
    (when (and (>= line-index 0) (< line-index (length lines)))
      (setf (nth line-index lines) ""))
    (format nil "~{~A~^~%~}" lines)))

(defun lsp-doc-extract-function-type-params (type-node)
  "Return (values params returns-p) where params is a list of (name-or-nil . index)."
  (let ((current type-node)
        (params nil)
        (index 0)
        (found-fn-p nil))
    (loop while (surface-total-p current)
          do (setf current (surface-total-type current)))
    (loop while (surface-function-type-p current)
          do (setf found-fn-p t)
             (dolist (p (surface-function-type-implicit-parameters current))
               (let ((pname (cond
                              ((surface-parameter-p p) (surface-parameter-name p))
                              ((surface-variable-pattern-p p) (surface-variable-pattern-name p))
                              ((surface-pattern-parameter-p p)
                               (let ((pat (surface-pattern-parameter-pattern p)))
                                 (when (surface-variable-pattern-p pat)
                                   (surface-variable-pattern-name pat))))
                              (t nil))))
                 (push (cons pname index) params)
                 (incf index)))
             (dolist (p (surface-function-type-parameters current))
               (let ((pname (cond
                              ((surface-parameter-p p) (surface-parameter-name p))
                              (t nil))))
                 (push (cons pname index) params)
                 (incf index)))
             (setf current (surface-function-type-result current))
             (loop while (surface-total-p current)
                   do (setf current (surface-total-type current))))
    (values (nreverse params) found-fn-p)))

(defun lsp-doc-extract-lambda-params (lambda-node)
  (let ((current lambda-node)
        (params nil)
        (index 0)
        (found-fn-p nil))
    (loop while (surface-lambda-p current)
          do (setf found-fn-p t)
             (dolist (p (surface-lambda-implicit-parameters current))
               (let ((pname (when (surface-variable-pattern-p p)
                              (surface-variable-pattern-name p))))
                 (push (cons pname index) params)
                 (incf index)))
             (dolist (p (surface-lambda-parameters current))
               (let ((pname (cond
                              ((surface-variable-pattern-p p)
                               (surface-variable-pattern-name p))
                              ((surface-pattern-parameter-p p)
                               (let ((pat (surface-pattern-parameter-pattern p)))
                                 (when (surface-variable-pattern-p pat)
                                   (surface-variable-pattern-name pat))))
                              (t nil))))
                 (push (cons pname index) params)
                 (incf index)))
             (setf current (surface-lambda-body current)))
    (values (nreverse params) found-fn-p)))

(defun lsp-doc-find-target-on-line (program target-line-1based)
  (labels ((visit (node)
             (when node
               (let ((span (surface-node-span node)))
                 (when (and span (= (span-start-line span) target-line-1based)
                            (not (surface-mutual-p node)))
                   (return-from lsp-doc-find-target-on-line node)))
               (cond
                 ((surface-mutual-p node)
                  (dolist (item (surface-mutual-items node)) (visit item)))
                 ((surface-binding-p node)
                  (visit (surface-binding-value node)))
                 ((surface-export-p node)
                  (visit (surface-export-value node)))
                 ((surface-interface-p node)
                  (visit (surface-interface-body node)))
                 ((surface-newtype-p node)
                  (visit (surface-newtype-type node)))
                 ((surface-lambda-p node)
                  (visit (surface-lambda-body node)))
                 ((surface-choice-p node)
                  (dolist (ctor (surface-choice-constructors node))
                    (visit ctor)))
                 ((surface-combination-type-p node)
                  (dolist (k (surface-combination-type-keys node))
                    (visit k)))
                 ((surface-combination-p node)
                  (dolist (k (surface-combination-keys node))
                    (visit k)))))))
    (dolist (item (surface-program-items program))
      (visit item))
    nil))

(defun lsp-doc-skeleton-for-target (target)
  (let ((param-lines nil)
        (has-returns-p nil))
    (cond
      ((surface-signature-p target)
       (multiple-value-bind (params fn-p)
           (lsp-doc-extract-function-type-params
            (surface-signature-annotation target))
         (setf has-returns-p fn-p)
         (dolist (entry params)
           (let ((name (car entry))
                 (idx (cdr entry)))
             (push (if (and name (plusp (length name)))
                       (format nil " * @param ~A " name)
                       (format nil " * @param ~D " idx))
                   param-lines)))))
      ((surface-binding-p target)
       (multiple-value-bind (params fn-p)
           (if (surface-binding-annotation target)
               (lsp-doc-extract-function-type-params
                (surface-binding-annotation target))
               (lsp-doc-extract-lambda-params
                (surface-binding-value target)))
         (setf has-returns-p fn-p)
         (dolist (entry params)
           (let ((name (car entry))
                 (idx (cdr entry)))
             (push (if (and name (plusp (length name)))
                       (format nil " * @param ~A " name)
                       (format nil " * @param ~D " idx))
                   param-lines)))))
      ((surface-oracle-p target)
       (multiple-value-bind (params fn-p)
           (lsp-doc-extract-function-type-params
            (surface-oracle-annotation target))
         (setf has-returns-p fn-p)
         (dolist (entry params)
           (let ((name (car entry))
                 (idx (cdr entry)))
             (push (if (and name (plusp (length name)))
                       (format nil " * @param ~A " name)
                       (format nil " * @param ~D " idx))
                   param-lines)))))
      ((surface-constructor-p target)
       (let ((payloads (surface-constructor-payload-types target))
             (names (surface-constructor-payload-names target)))
         (loop for i from 0 below (length payloads)
               for pname = (and (< i (length names)) (nth i names))
               do (push (if (and pname (plusp (length pname)))
                            (format nil " * @param ~A " pname)
                            (format nil " * @param ~D " i))
                        param-lines)))))
    (let ((body-lines (list "/**" " * ")))
      (setf body-lines (append body-lines (nreverse param-lines)))
      (when has-returns-p
        (setf body-lines (append body-lines (list " * @returns "))))
      (setf body-lines (append body-lines (list " */")))
      (format nil "~{~A~^~%~}" body-lines))))

(defun lsp-doc-inside-doc-comment-p (source line character)
  (let* ((offset (lsp-position-to-char-index source line character))
         (open-doc (search "/**" source :end2 offset :from-end t))
         (open-mod (search "/*!" source :end2 offset :from-end t))
         (open (cond
                 ((and open-doc open-mod) (max open-doc open-mod))
                 (open-doc open-doc)
                 (open-mod open-mod)
                 (t nil))))
    (when open
      (let ((close (search "*/" source :start2 (+ open 3) :end2 offset)))
        (null close)))))

(defun lsp-doc-comment-completion-result (source line character)
  (let* ((line-text (or (lsp-doc-line-at source line) ""))
         (col (min (length line-text)
                   (max 0 (1- (lsp-position-to-char-column
                               source line character)))))
         (before (subseq line-text 0 col))
         (after (subseq line-text col))
         (trimmed-before (string-left-trim '(#\Space #\Tab) before))
         (trimmed-after (string-trim '(#\Space #\Tab) after)))
    (cond
      ;; Case 1: typing /** (optionally auto-closed to /** */)
      ((and (string= trimmed-before "/**")
            (or (string= trimmed-after "")
                (string= trimmed-after "*/")))
       (let* ((indent-len (- (length before) (length trimmed-before)))
              (cleaned (lsp-doc-blank-line source line))
              (program (multiple-value-bind (prog docs lex-errs parse-errs)
                           (parse-program-recovering-raw cleaned)
                         (declare (ignore docs lex-errs parse-errs))
                         prog))
              (target (and program
                           (lsp-doc-find-target-on-line program (+ line 2))))
              (new-text (lsp-doc-skeleton-for-target target))
              (replace-end (if (string= trimmed-after "*/")
                               (length line-text)
                               col))
              (start-utf16 (utf16-string-width (subseq line-text 0 indent-len)))
              (end-utf16 (utf16-string-width (subseq line-text 0 replace-end))))
         (make-json-array
          :items
          (list
           (lsp-json-object
            "label" "/** ... */"
            "kind" 1
            "detail" "Castam doc comment"
            "insertTextFormat" 1
            "textEdit"
            (lsp-json-object
             "range"
             (lsp-json-object
              "start" (lsp-json-object "line" line "character" start-utf16)
              "end" (lsp-json-object "line" line "character" end-utf16))
             "newText" new-text))))))
      ;; Case 2: typing @tag inside /** ... */ or /*! ... */
      ((lsp-doc-inside-doc-comment-p source line character)
       (let ((at-pos (position #\@ before :from-end t)))
         (when at-pos
           (let ((prefix (subseq before (1+ at-pos)))
                 (before-at (string-trim '(#\Space #\Tab)
                                         (subseq before 0 at-pos))))
             (when (and (or (string= before-at "")
                            (string= before-at "*")
                            (string= before-at "/**")
                            (string= before-at "/*!"))
                        (every (lambda (ch)
                                 (or (alphanumericp ch) (char= ch #\-)))
                               prefix))
               (let* ((start-utf16 (utf16-string-width (subseq line-text 0 at-pos)))
                      (end-utf16 (utf16-string-width (subseq line-text 0 col)))
                      (items
                        (loop for tag in *doc-comment-known-tags*
                              when (lsp-prefix-match-p prefix tag)
                                collect
                                (lsp-json-object
                                 "label" (format nil "@~A" tag)
                                 "kind" 14
                                 "insertTextFormat" 1
                                 "textEdit"
                                 (lsp-json-object
                                  "range"
                                  (lsp-json-object
                                   "start" (lsp-json-object
                                            "line" line
                                            "character" start-utf16)
                                   "end" (lsp-json-object
                                          "line" line
                                          "character" end-utf16))
                                  "newText" (format nil "@~A " tag))))))
                 (make-json-array :items items)))))))
      (t nil))))

(defun lsp-record-brace-context (source line character)
  "If cursor is at a field-key position inside a record literal '{ ... }',
return (values open-brace-index prefix used-field-names)."
  (let* ((cursor (lsp-position-to-char-index source line character))
         (depth 0)
         (open-brace nil)
         (in-string nil)
         (escaped nil))
    (loop for i from (1- cursor) downto 0
          for ch = (char source i)
          do (cond
               (escaped (setf escaped nil))
               ((and in-string (char= ch #\\)) (setf escaped t))
               ((char= ch #\") (setf in-string (not in-string)))
               (in-string nil)
               ((char= ch #\}) (incf depth))
               ((char= ch #\{)
                (if (zerop depth)
                    (progn (setf open-brace i) (return))
                    (decf depth)))))
    (when open-brace
      ;; Examine text from open-brace+1 to cursor to see if we're in key position
      (let* ((segment (subseq source (1+ open-brace) cursor))
             (seg-len (length segment))
             (entry-start 0)
             (brace-depth 0)
             (paren-depth 0)
             (bracket-depth 0)
             (used-names nil)
             (in-str nil)
             (esc nil))
        (flet ((record-entry (text)
                 (let* ((trimmed (string-left-trim '(#\Space #\Tab #\NewLine #\Return) text))
                        (eq-pos (position #\= trimmed)))
                   (when eq-pos
                     (let ((name (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                              (subseq trimmed 0 eq-pos))))
                       (when (and (plusp (length name))
                                  (every #'lsp-member-identifier-char-p name))
                         (push name used-names)))))))
          (loop for i from 0 below seg-len
                for ch = (char segment i)
                do (cond
                     (esc (setf esc nil))
                     ((and in-str (char= ch #\\)) (setf esc t))
                     ((char= ch #\") (setf in-str (not in-str)))
                     (in-str nil)
                     ((char= ch #\{) (incf brace-depth))
                     ((char= ch #\}) (when (plusp brace-depth) (decf brace-depth)))
                     ((char= ch #\() (incf paren-depth))
                     ((char= ch #\)) (when (plusp paren-depth) (decf paren-depth)))
                     ((char= ch #\[) (incf bracket-depth))
                     ((char= ch #\]) (when (plusp bracket-depth) (decf bracket-depth)))
                     ((and (char= ch #\,)
                           (zerop brace-depth)
                           (zerop paren-depth)
                           (zerop bracket-depth))
                      (record-entry (subseq segment entry-start i))
                      (setf entry-start (1+ i))))))
        (let* ((tail (subseq segment entry-start))
               (trimmed-tail (string-left-trim '(#\Space #\Tab #\NewLine #\Return) tail)))
          (when (and (zerop brace-depth)
                     (zerop paren-depth)
                     (zerop bracket-depth)
                     (every #'lsp-member-identifier-char-p trimmed-tail))
            (values open-brace trimmed-tail used-names)))))))

(defun lsp-surface-extract-record-fields (node all-bindings &optional visited)
  (cond
    ((null node) nil)
    ((surface-combination-type-p node)
     (loop for key in (surface-combination-type-keys node)
           when (surface-signature-p key)
             collect
             (let* ((fname (surface-signature-name key))
                    (annot (surface-signature-annotation key))
                    (detail (and annot (lsp-surface-display annot)))
                    (doc (surface-signature-documentation key)))
               (list fname detail doc))))
    ((surface-newtype-p node)
     (lsp-surface-extract-record-fields
      (surface-newtype-type node) all-bindings visited))
    ((surface-variable-p node)
     (let ((target-name (surface-variable-name node)))
       (unless (member target-name visited :test #'string=)
         (let ((target (cdr (assoc target-name all-bindings :test #'string=))))
           (when target
             (lsp-surface-extract-record-fields
              target all-bindings (cons target-name visited)))))))
    (t nil)))

(defun lsp-collect-surface-type-bindings (program)
  (let ((bindings nil))
    (labels ((visit (node)
               (when node
                 (cond
                   ((surface-mutual-p node)
                    (dolist (item (surface-mutual-items node))
                      (visit item)))
                   ((surface-binding-p node)
                    (let ((name (surface-binding-name node)))
                      (when (and name (plusp (length name)))
                        (push (cons name (surface-binding-value node))
                              bindings))))))))
      (when program
        (dolist (item (surface-program-items program))
          (visit item))))
    bindings))

(defun lsp-surface-record-fields-for-name (source type-name &optional skip-line)
  (when (and (stringp type-name) (plusp (length type-name)))
    (let* ((cleaned (if (integerp skip-line)
                        (lsp-doc-blank-line source skip-line)
                        source))
           (program (handler-case
                        (multiple-value-bind (p docs le pe)
                            (parse-program-recovering-raw cleaned)
                          (declare (ignore docs le pe))
                          p)
                      (error () nil)))
           (bindings (lsp-collect-surface-type-bindings program))
           (target (cdr (assoc type-name bindings :test #'string=))))
      (when target
        (lsp-surface-extract-record-fields target bindings (list type-name))))))

(defun lsp-record-expected-fields-before-brace (server document source open-brace &optional cursor-line)
  "Extract expected record field descriptors (list of (name detail doc)) for a '{' at OPEN-BRACE."
  (let* ((before (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                    (subseq source 0 open-brace)))
         (blen (length before)))
    (when (and (plusp blen)
               (char= (char before (1- blen)) #\=))
      (let* ((lhs-end (1- blen))
             (lhs-before-eq
               (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                  (subseq before 0 lhs-end)))
             (colon-pos nil)
             (brace-depth 0)
             (paren-depth 0))
        ;; Find the top-level ':' for the enclosing binding's annotation
        (loop for i from (1- (length lhs-before-eq)) downto 0
              for ch = (char lhs-before-eq i)
              do (cond
                   ((char= ch #\}) (incf brace-depth))
                   ((char= ch #\{) (when (plusp brace-depth) (decf brace-depth)))
                   ((char= ch #\)) (incf paren-depth))
                   ((char= ch #\() (when (plusp paren-depth) (decf paren-depth)))
                   ((and (char= ch #\NewLine)
                         (zerop brace-depth)
                         (zerop paren-depth))
                    (return))
                   ((and (char= ch #\:)
                         (zerop brace-depth)
                         (zerop paren-depth))
                    (setf colon-pos i)
                    (return))))
        (let ((type-text
                (when colon-pos
                  (string-trim '(#\Space #\Tab #\NewLine #\Return)
                               (subseq lhs-before-eq (1+ colon-pos))))))
          (cond
            ;; Inline record type annotation: a: { xxx: Int, yyy: Int } = { ... }
            ((and type-text
                  (>= (length type-text) 2)
                  (char= (char type-text 0) #\{))
             (let* ((probe (format nil "__t = ~A" type-text))
                    (prog (handler-case
                              (multiple-value-bind (p docs le pe)
                                  (parse-program-recovering-raw probe)
                                (declare (ignore docs le pe))
                                p)
                            (error () nil)))
                    (item (and prog (first (surface-program-items prog))))
                    (rec (and (surface-binding-p item)
                              (surface-binding-value item))))
               (lsp-surface-extract-record-fields rec nil nil)))
            ;; Named record type or newtype: a: RecordEntry = { ... } or separated signature
            (t
             (let* ((index (lsp-server-workspace server))
                    (module-name (lsp-document-module-name document))
                    (lookup-name
                      (or (and type-text (plusp (length type-text)) type-text)
                          (let ((bname (string-trim
                                        '(#\Space #\Tab #\NewLine #\Return)
                                        lhs-before-eq)))
                            (when (and (plusp (length bname))
                                       (every #'lsp-member-identifier-char-p bname))
                              bname))))
                    (surface-fields
                      (and lookup-name
                           (lsp-surface-record-fields-for-name
                            source lookup-name cursor-line)))
                    (entries (and (null surface-fields)
                                  lookup-name
                                  (lsp-resolve-workspace-entries index lookup-name)))
                    (entry (first entries))
                    (fields
                      (when entry
                        (or (lsp-record-fields-from-core-type
                             (lsp-workspace-entry-expansion entry) index)
                            (lsp-record-fields-from-core-type
                             (lsp-workspace-entry-signature entry) index)))))
               (or surface-fields
                   (when fields
                     (loop for field in fields
                           collect
                           (list (core-field-name field)
                                 (lsp-format-core-signature
                                  (core-field-type field) module-name)
                                 nil))))))))))))

(defun lsp-record-field-completion-result (server document source line character)
  (multiple-value-bind (open-brace prefix used-names)
      (lsp-record-brace-context source line character)
    (when open-brace
      (let ((fields (lsp-record-expected-fields-before-brace
                     server document source open-brace line)))
        (when fields
          (let ((items nil))
            (dolist (field fields)
              (let ((name (first field))
                    (detail (second field))
                    (doc (third field)))
                (when (and (not (member name used-names :test #'string=))
                           (lsp-prefix-match-p prefix name))
                  (let ((members (list (cons "label" name)
                                       (cons "kind" 5))))
                    (when detail
                      (setf members
                            (append members (list (cons "detail" detail)))))
                    (when (and doc (plusp (length doc)))
                      (let ((rendered (render-doc-comment-markdown doc)))
                        (when (and rendered (plusp (length rendered)))
                          (setf members
                                (append members
                                        (list (cons "documentation"
                                                    (lsp-json-object
                                                     "kind" "markdown"
                                                     "value" rendered))))))))
                    (push (make-json-object :members members) items)))))
            (when items
              (make-json-array :items (nreverse items)))))))))

(defun lsp-format-surface-constructor-detail (ctor owner-name)
  (let* ((payloads (surface-constructor-payload-types ctor))
         (names (surface-constructor-payload-names ctor)))
    (if payloads
        (format nil "(~{~A~^, ~}) -> ~A"
                (loop for i from 0 below (length payloads)
                      for payload = (nth i payloads)
                      for pname = (and (< i (length names)) (nth i names))
                      for type-text = (lsp-surface-display payload)
                      collect (if (and (stringp pname) (plusp (length pname)))
                                  (format nil "~A: ~A" pname type-text)
                                  type-text))
                owner-name)
        owner-name)))

(defun lsp-surface-extract-choice-constructors
    (node type-name all-bindings &optional visited)
  (cond
    ((null node) nil)
    ((surface-choice-p node)
     (loop for ctor in (surface-choice-constructors node)
           collect
           (list (surface-constructor-name ctor)
                 (lsp-format-surface-constructor-detail ctor type-name)
                 (surface-constructor-documentation ctor))))
    ((surface-newtype-p node)
     (lsp-surface-extract-choice-constructors
      (surface-newtype-type node) type-name all-bindings visited))
    ((surface-variable-p node)
     (let ((target-name (surface-variable-name node)))
       (unless (member target-name visited :test #'string=)
         (let ((target (cdr (assoc target-name all-bindings :test #'string=))))
           (when target
             (lsp-surface-extract-choice-constructors
              target type-name all-bindings (cons target-name visited)))))))
    (t nil)))

(defun lsp-choice-constructors-from-core-type (type type-name &optional index visited)
  (cond
    ((null type) nil)
    ((core-choice-p type)
     (loop for spec in (core-choice-constructors type)
           collect
           (list (core-constructor-spec-name spec)
                 type-name
                 nil)))
    ((core-newtype-p type)
     (lsp-choice-constructors-from-core-type
      (core-newtype-underlying type) type-name index visited))
    ((core-lam-group-p type)
     (lsp-choice-constructors-from-core-type
      (core-lam-group-body type) type-name index visited))
    ((and index (core-global-p type))
     (let ((id (core-global-id type)))
       (unless (member id visited :test #'string=)
         (loop for entry in (lsp-workspace-entries-for-id index id)
               for expansion = (lsp-workspace-entry-expansion entry)
               for ctors = (when expansion
                             (lsp-choice-constructors-from-core-type
                              expansion type-name index (cons id visited)))
               when ctors return ctors))))
    (t nil)))

(defun lsp-surface-choice-constructors-for-name (source type-name &optional skip-line)
  (when (and (stringp type-name) (plusp (length type-name)))
    (let* ((cleaned (if (integerp skip-line)
                        (lsp-doc-blank-line source skip-line)
                        source))
           (program (handler-case
                        (multiple-value-bind (p docs le pe)
                            (parse-program-recovering-raw cleaned)
                          (declare (ignore docs le pe))
                          p)
                      (error () nil)))
           (bindings (lsp-collect-surface-type-bindings program))
           (target (cdr (assoc type-name bindings :test #'string=))))
      (when target
        (lsp-surface-extract-choice-constructors
         target type-name bindings (list type-name))))))

(defun lsp-expected-type-name-at-value-position (server document source line character)
  "If cursor is right after '=' (binding or record field value), return expected type name."
  (let* ((cursor (lsp-position-to-char-index source line character))
         (prefix-start cursor))
    (loop while (and (plusp prefix-start)
                     (lsp-member-identifier-char-p (char source (1- prefix-start))))
          do (decf prefix-start))
    (let* ((before-prefix (string-right-trim '(#\Space #\Tab)
                                             (subseq source 0 prefix-start)))
           (blen (length before-prefix)))
      (when (and (plusp blen)
                 (char= (char before-prefix (1- blen)) #\=)
                 (not (and (>= blen 2)
                           (member (char before-prefix (- blen 2))
                                   '(#\= #\! #\< #\>)))))
        (let* ((lhs (string-right-trim '(#\Space #\Tab)
                                       (subseq before-prefix 0 (1- blen))))
               (line-start (1+ (or (position #\NewLine lhs :from-end t) -1)))
               (same-line-lhs (subseq lhs line-start))
               ;; Case 1: record field assignment `{ ..., relevance = Runt }`
               (brace-pos (position #\{ same-line-lhs :from-end t))
               (comma-pos (position #\, same-line-lhs :from-end t)))
          (cond
            ((or brace-pos comma-pos)
             (let* ((sep (cond
                           ((and brace-pos comma-pos) (max brace-pos comma-pos))
                           (brace-pos brace-pos)
                           (t comma-pos)))
                    (field-name (string-trim '(#\Space #\Tab)
                                             (subseq same-line-lhs (1+ sep))))
                    (open-brace
                      (let ((depth 0)
                            (found nil))
                        (loop for i from (1- prefix-start) downto 0
                              for ch = (char source i)
                              do (cond
                                   ((char= ch #\}) (incf depth))
                                   ((char= ch #\{)
                                    (if (zerop depth)
                                        (progn (setf found i) (return))
                                        (decf depth)))))
                        found)))
               (when (and open-brace
                          (plusp (length field-name))
                          (every #'lsp-member-identifier-char-p field-name))
                 (let* ((fields (lsp-record-expected-fields-before-brace
                                 server document source open-brace line))
                        (matched (find field-name fields
                                       :key #'first :test #'string=)))
                   (when matched
                     (second matched))))))
            ;; Case 2: annotated binding `x: Relevance = Runt`
            (t
             (let ((colon-pos (position #\: same-line-lhs :from-end t)))
               (when colon-pos
                 (let ((type-name (string-trim '(#\Space #\Tab)
                                               (subseq same-line-lhs (1+ colon-pos)))))
                   (when (and (plusp (length type-name))
                              (every #'lsp-member-identifier-char-p type-name))
                     type-name)))))))))))

(defun lsp-expected-choice-constructors-at (server document source line character)
  (let ((type-name (lsp-expected-type-name-at-value-position
                    server document source line character)))
    (when type-name
      (let* ((surface-ctors
               (lsp-surface-choice-constructors-for-name source type-name line))
             (index (lsp-server-workspace server)))
        (or surface-ctors
            (let ((entry (first (lsp-resolve-workspace-entries index type-name))))
              (when entry
                (lsp-choice-constructors-from-core-type
                 (lsp-workspace-entry-expansion entry) type-name index))))))))

(defun lsp-in-scope-choice-constructors-as
    (source cursor-line-0based)
  "Collect (ctor-name owner-name detail doc) for non-unique choice constructors
in scope at CURSOR-LINE-0BASED (respecting mutual vs sequential top-level order)."
  (let* ((cursor-line (1+ cursor-line-0based))
         (cleaned (lsp-doc-blank-line source cursor-line-0based))
         (program (handler-case
                      (multiple-value-bind (p docs le pe)
                          (parse-program-recovering-raw cleaned)
                        (declare (ignore docs le pe))
                        p)
                    (error () nil)))
         (results nil))
    (labels ((collect-from-choice (owner-name choice-node)
               (dolist (ctor (surface-choice-constructors choice-node))
                 (unless (surface-constructor-unique-p ctor)
                   (let* ((cname (surface-constructor-name ctor))
                          (detail (lsp-format-surface-constructor-detail
                                   ctor owner-name))
                          (doc (surface-constructor-documentation ctor)))
                     (push (list cname owner-name detail doc) results)))))
             (unwrap-choice (node)
               (cond
                 ((surface-choice-p node) node)
                 ((surface-newtype-p node) (unwrap-choice (surface-newtype-type node)))
                 (t nil)))
             (span-contains-line-p (span)
               (and span
                    (<= (span-start-line span) cursor-line)
                    (<= cursor-line (span-end-line span)))))
      (when program
        (dolist (item (surface-program-items program))
          (cond
            ((surface-mutual-p item)
             (let ((span (surface-mutual-span item)))
               (when (or (span-contains-line-p span)
                         (and span (< (span-end-line span) cursor-line)))
                 (dolist (member (surface-mutual-items item))
                   (when (surface-binding-p member)
                     (let ((choice (unwrap-choice (surface-binding-value member))))
                       (when choice
                         (collect-from-choice
                          (surface-binding-name member) choice))))))))
            ((surface-binding-p item)
             (let ((span (surface-binding-span item)))
               (when (and span (< (span-start-line span) cursor-line))
                 (let ((choice (unwrap-choice (surface-binding-value item))))
                   (when choice
                     (collect-from-choice
                      (surface-binding-name item) choice))))))))))
    (nreverse results)))

(defun lsp-split-top-level-args (text)
  (let ((parts nil)
        (start 0)
        (paren 0)
        (brace 0)
        (bracket 0)
        (len (length text)))
    (loop for i from 0 below len
          for ch = (char text i)
          do (cond
               ((char= ch #\() (incf paren))
               ((char= ch #\)) (when (plusp paren) (decf paren)))
               ((char= ch #\{) (incf brace))
               ((char= ch #\}) (when (plusp brace) (decf brace)))
               ((char= ch #\[) (incf bracket))
               ((char= ch #\]) (when (plusp bracket) (decf bracket)))
               ((and (char= ch #\,)
                     (zerop paren) (zerop brace) (zerop bracket))
                (push (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                   (subseq text start i))
                      parts)
                (setf start (1+ i)))))
    (let ((tail (string-trim '(#\Space #\Tab #\NewLine #\Return)
                             (subseq text start len))))
      (when (plusp (length tail))
        (push tail parts)))
    (nreverse parts)))

(defun lsp-impl-header-before-brace (source open-brace)
  "If '{' at OPEN-BRACE opens an `impl Name(args...) = { ... }` body,
return (values iface-name type-arg-strings)."
  (let* ((before (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                    (subseq source 0 open-brace)))
         (blen (length before)))
    (when (and (plusp blen)
               (char= (char before (1- blen)) #\=))
      (let* ((lhs (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                     (subseq before 0 (1- blen))))
             (line-start (1+ (or (position #\NewLine lhs :from-end t) -1)))
             (header (string-left-trim '(#\Space #\Tab) (subseq lhs line-start))))
        (when (and (>= (length header) 5)
                   (string= "impl " header :end2 5))
          (let* ((after-impl (string-left-trim '(#\Space #\Tab) (subseq header 5)))
                 (name-end 0)
                 (alen (length after-impl)))
            ;; Skip optional implicit header `<...>`
            (when (and (plusp alen) (char= (char after-impl 0) #\<))
              (let ((close-angle (position #\> after-impl)))
                (when close-angle
                  (setf after-impl (string-left-trim '(#\Space #\Tab)
                                                     (subseq after-impl (1+ close-angle))))
                  (setf alen (length after-impl)))))
            (loop while (and (< name-end alen)
                             (lsp-member-identifier-char-p (char after-impl name-end)))
                  do (incf name-end))
            (when (plusp name-end)
              (let* ((iface-name (subseq after-impl 0 name-end))
                     (rest (string-left-trim '(#\Space #\Tab)
                                             (subseq after-impl name-end)))
                     (args (when (and (plusp (length rest))
                                      (char= (char rest 0) #\())
                             (let ((depth 0)
                                   (close nil))
                               (loop for i from 0 below (length rest)
                                     for ch = (char rest i)
                                     do (cond
                                          ((char= ch #\() (incf depth))
                                          ((char= ch #\))
                                           (decf depth)
                                           (when (zerop depth)
                                             (setf close i)
                                             (return)))))
                               (when close
                                 (lsp-split-top-level-args
                                  (subseq rest 1 close)))))))
                (values iface-name args)))))))))

(defun lsp-substitute-type-params (text param-map)
  "Replace whole-word identifier occurrences in TEXT using PARAM-MAP alist."
  (if (or (null text) (null param-map))
      text
      (with-output-to-string (out)
        (let ((i 0)
              (len (length text)))
          (loop while (< i len)
                for ch = (char text i)
                do (if (lsp-member-identifier-char-p ch)
                       (let ((start i))
                         (loop while (and (< i len)
                                          (lsp-member-identifier-char-p (char text i)))
                               do (incf i))
                         (let* ((word (subseq text start i))
                                (replacement (cdr (assoc word param-map :test #'string=))))
                           (write-string (or replacement word) out)))
                       (progn
                         (write-char ch out)
                         (incf i))))))))

(defun lsp-surface-interface-def-for-name (source iface-name &optional skip-line)
  "Return (values param-names methods) for interface IFACE-NAME in SOURCE."
  (when (and (stringp iface-name) (plusp (length iface-name)))
    (let* ((cleaned (if (integerp skip-line)
                        (lsp-doc-blank-line source skip-line)
                        source))
           (program (handler-case
                        (multiple-value-bind (p docs le pe)
                            (parse-program-recovering-raw cleaned)
                          (declare (ignore docs le pe))
                          p)
                      (error () nil)))
           (bindings (lsp-collect-surface-type-bindings program))
           (target (cdr (assoc iface-name bindings :test #'string=))))
      (when (surface-interface-p target)
        (let ((param-names
                (loop for p in (surface-interface-parameters target)
                      collect (cond
                                ((surface-parameter-p p) (surface-parameter-name p))
                                ((surface-variable-pattern-p p) (surface-variable-pattern-name p))
                                (t nil))))
              (methods
                (lsp-surface-extract-record-fields
                 (surface-interface-body target) bindings (list iface-name))))
          (values param-names methods))))))

(defun lsp-resolve-interface-def (server source iface-name &optional skip-line)
  "Resolve (values param-names methods) for IFACE-NAME from SOURCE or workspace."
  (multiple-value-bind (param-names methods)
      (lsp-surface-interface-def-for-name source iface-name skip-line)
    (if methods
        (values param-names methods)
        (let* ((index (lsp-server-workspace server))
               (entry (first (lsp-resolve-workspace-entries index iface-name)))
               (entry-source (and entry (lsp-entry-source-text server entry))))
          (when entry-source
            (lsp-surface-interface-def-for-name entry-source iface-name))))))

(defun lsp-impl-method-hover-info (server source line character)
  "If cursor is on a method name inside `impl I(Args) = { ... }`,
return (values method-name instantiated-type doc)."
  (let* ((identifier (lsp-identifier-under-position source line character))
         (cursor (lsp-position-to-char-index source line character))
         (depth 0)
         (open-brace nil))
    (when identifier
      (loop for i from (1- cursor) downto 0
            for ch = (char source i)
            do (cond
                 ((char= ch #\}) (incf depth))
                 ((char= ch #\{)
                  (if (zerop depth)
                      (progn (setf open-brace i) (return))
                      (decf depth)))))
      (when open-brace
        (multiple-value-bind (iface-name type-args)
            (lsp-impl-header-before-brace source open-brace)
          (when iface-name
            (multiple-value-bind (param-names methods)
                (lsp-resolve-interface-def server source iface-name line)
              (let ((matched (find identifier methods :key #'first :test #'string=)))
                (when matched
                  (let* ((param-map
                           (loop for pname in param-names
                                 for arg in type-args
                                 when (and pname (plusp (length pname))
                                           arg (plusp (length arg)))
                                   collect (cons pname arg)))
                         (inst-type
                           (lsp-substitute-type-params (second matched) param-map)))
                    (values identifier inst-type (third matched))))))))))))

(defun lsp-impl-method-completion-result (server document source line character)
  (declare (ignore document))
  (multiple-value-bind (open-brace prefix used-names)
      (lsp-record-brace-context source line character)
    (when open-brace
      (multiple-value-bind (iface-name type-args)
          (lsp-impl-header-before-brace source open-brace)
        (when iface-name
          (multiple-value-bind (param-names methods)
              (lsp-resolve-interface-def server source iface-name line)
            (when methods
              (let ((param-map
                      (loop for pname in param-names
                            for arg in type-args
                            when (and pname (plusp (length pname))
                                      arg (plusp (length arg)))
                              collect (cons pname arg)))
                    (items nil))
                (dolist (m methods)
                  (let ((name (first m))
                        (detail (lsp-substitute-type-params (second m) param-map))
                        (doc (third m)))
                    (when (and (not (member name used-names :test #'string=))
                               (lsp-prefix-match-p prefix name))
                      (let ((members (list (cons "label" name)
                                           (cons "kind" 2)
                                           (cons "sortText" (format nil "0-~A" name)))))
                        (when detail
                          (setf members
                                (append members (list (cons "detail" detail)))))
                        (when (and doc (plusp (length doc)))
                          (let ((rendered (render-doc-comment-markdown doc)))
                            (when (and rendered (plusp (length rendered)))
                              (setf members
                                    (append members
                                            (list (cons "documentation"
                                                        (lsp-json-object
                                                         "kind" "markdown"
                                                         "value" rendered))))))))
                        (push (make-json-object :members members) items)))))
                (when items
                  (make-json-array :items (nreverse items)))))))))))

(defun lsp-first-param-type-name (type-text)
  "Extract the base type name of the first parameter from a function type string
such as 'Multiplicity -> String' or '(Multiplicity, Int) -> String'."
  (when (and (stringp type-text) (plusp (length type-text)))
    (let* ((trimmed (string-left-trim '(#\Space #\Tab) type-text))
           (first-part
             (if (char= (char trimmed 0) #\()
                 (let ((comma (position #\, trimmed))
                       (close (position #\) trimmed)))
                   (subseq trimmed 1 (cond
                                       ((and comma close) (min comma close))
                                       (comma comma)
                                       (close close)
                                       (t (length trimmed)))))
                 (let ((arrow (search "->" trimmed)))
                   (if arrow (subseq trimmed 0 arrow) trimmed))))
           (colon (position #\: first-part))
           (type-only (string-trim '(#\Space #\Tab)
                                   (if colon (subseq first-part (1+ colon)) first-part)))
           (end 0)
           (len (length type-only)))
      (loop while (and (< end len)
                       (lsp-member-identifier-char-p (char type-only end)))
            do (incf end))
      (when (plusp end)
        (subseq type-only 0 end)))))

(defun lsp-pattern-at-completion-result (server document source line character)
  "If cursor is right after '@' (e.g. 'show = @Def', '<| @', 'match (x) { @'),
return constructor completion items for the expected or in-scope choice types."
  (declare (ignore document))
  (let* ((cursor (lsp-position-to-char-index source line character))
         (prefix-start cursor))
    (loop while (and (plusp prefix-start)
                     (lsp-member-identifier-char-p (char source (1- prefix-start))))
          do (decf prefix-start))
    (when (and (plusp prefix-start)
               (char= (char source (1- prefix-start)) #\@)
               (not (lsp-doc-inside-doc-comment-p source line character)))
      (let* ((prefix (subseq source prefix-start cursor))
             (expected-type-name nil))
        ;; Try resolving enclosing `impl I(T) = { method = ... }` first param type
        (let ((depth 0)
              (open-brace nil))
          (loop for i from (1- prefix-start) downto 0
                for ch = (char source i)
                do (cond
                     ((char= ch #\}) (incf depth))
                     ((char= ch #\{)
                      (if (zerop depth)
                          (progn (setf open-brace i) (return))
                          (decf depth)))))
          (when open-brace
            (multiple-value-bind (iface-name type-args)
                (lsp-impl-header-before-brace source open-brace)
              (when iface-name
                ;; Find the method name being defined (`method = ...`), ignoring `=>`, `==`, etc.
                (let* ((seg (subseq source (1+ open-brace) (1- prefix-start)))
                       (seg-len (length seg))
                       (eq-pos
                         (loop for i from (1- seg-len) downto 0
                               when (and (char= (char seg i) #\=)
                                         (not (and (< (1+ i) seg-len)
                                                   (member (char seg (1+ i)) '(#\> #\=))))
                                         (not (and (plusp i)
                                                   (member (char seg (1- i)) '(#\= #\! #\< #\>)))))
                                 return i)))
                  (when eq-pos
                    (let* ((before-eq (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                                         (subseq seg 0 eq-pos)))
                           (name-end (length before-eq))
                           (name-start name-end))
                      (loop while (and (plusp name-start)
                                       (lsp-member-identifier-char-p
                                        (char before-eq (1- name-start))))
                            do (decf name-start))
                      (let ((method-name (subseq before-eq name-start name-end)))
                        (multiple-value-bind (param-names methods)
                            (lsp-resolve-interface-def server source iface-name line)
                          (let ((matched (find method-name methods
                                               :key #'first :test #'string=)))
                            (when matched
                              (let* ((param-map
                                       (loop for pname in param-names
                                             for arg in type-args
                                             when (and pname (plusp (length pname))
                                                       arg (plusp (length arg)))
                                               collect (cons pname arg)))
                                     (inst-type
                                       (lsp-substitute-type-params
                                        (second matched) param-map)))
                                (setf expected-type-name
                                      (lsp-first-param-type-name inst-type))))))))))))))
        (let* ((ctors
                 (if expected-type-name
                     (lsp-surface-choice-constructors-for-name
                      source expected-type-name line)
                     (loop for entry in (lsp-in-scope-choice-constructors-as
                                         source line)
                           collect (list (first entry) (third entry) (fourth entry)))))
               (items nil)
               (seen (make-hash-table :test #'equal)))
          (dolist (ctor ctors)
            (let ((cname (first ctor))
                  (detail (second ctor))
                  (doc (third ctor)))
              (when (and (not (gethash cname seen))
                         (lsp-prefix-match-p prefix cname))
                (setf (gethash cname seen) t)
                (let ((members (list (cons "label" cname)
                                     (cons "kind" 4)
                                     (cons "sortText" (format nil "0-~A" cname)))))
                  (when detail
                    (setf members (append members (list (cons "detail" detail)))))
                  (when (and doc (plusp (length doc)))
                    (let ((rendered (render-doc-comment-markdown doc)))
                      (when (and rendered (plusp (length rendered)))
                        (setf members
                              (append members
                                      (list (cons "documentation"
                                                  (lsp-json-object
                                                   "kind" "markdown"
                                                   "value" rendered))))))))
                  (push (make-json-object :members members) items)))))
          (when items
            (make-json-array :items (nreverse items))))))))

(defun lsp-completion-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (null document)
          (make-json-array :items nil)
          (let ((source (lsp-document-text document)))
            (let ((doc-completion
                    (and (integerp line) (integerp character)
                         (lsp-doc-comment-completion-result
                          source line character))))
              (when doc-completion
                (return-from lsp-completion-result doc-completion)))
            (let ((pattern-completion
                    (and (integerp line) (integerp character)
                         (lsp-pattern-at-completion-result
                          server document source line character))))
              (when pattern-completion
                (return-from lsp-completion-result pattern-completion)))
            (let ((impl-method-completion
                    (and (integerp line) (integerp character)
                         (lsp-impl-method-completion-result
                          server document source line character))))
              (when impl-method-completion
                (return-from lsp-completion-result
                  impl-method-completion)))
            (let ((record-field-completion
                    (and (integerp line) (integerp character)
                         (lsp-record-field-completion-result
                          server document source line character))))
              (when record-field-completion
                (return-from lsp-completion-result
                  record-field-completion)))
            (multiple-value-bind (module-prefix module-path-p)
                (lsp-module-path-completion-context source line character)
              (when module-path-p
                (let* ((modules
                         (lsp-collect-available-module-names
                          (lsp-document-project-root document)))
                       (items nil))
                  (dolist (module modules)
                    (when (lsp-prefix-match-p module-prefix module)
                      (push (make-json-object
                             :members (list (cons "label" module)
                                            (cons "kind" 9)
                                            (cons "detail" "module")))
                            items)))
                  (return-from lsp-completion-result
                    (make-json-array :items (nreverse items))))))
            (multiple-value-bind
                  (receiver member-prefix member-p dot-index token-end)
                (lsp-member-completion-context source line character)
              (if member-p
                  (let* ((probe-source
                           (concatenate
                            'string
                            (subseq source 0 dot-index)
                            (subseq source token-end)))
                         (probe-analysis
                           (lsp-analyze-source-for-document
                            server document probe-source))
                         (probe-cursor-source
                           (subseq probe-source 0 dot-index))
                         (local-bindings
                           (multiple-value-bind (probe-line probe-character)
                               (lsp-text-end-position probe-cursor-source)
                             (lsp-local-bindings-at
                              probe-analysis probe-source
                              probe-line probe-character))))
                    (lsp-member-completion-items
                     server document probe-analysis receiver member-prefix
                     local-bindings))
                  (let* ((prefix
                           (if (and (integerp line) (integerp character))
                               (lsp-identifier-prefix-before-position
                                source line character)
                               ""))
                         (analysis
                           (or (gethash uri (lsp-server-analyses server))
                               (lsp-analyze-document server document)))
                         (local-bindings
                           (lsp-local-bindings-at
                            analysis source line character))
                         (module-name
                           (lsp-document-module-name document))
                         (index (lsp-server-workspace server))
                         (names (lsp-workspace-all-names index))
                         (seen (make-hash-table :test #'equal))
                         (candidates nil))
                    (labels ((add-candidate
                                 (name kind &key detail documentation sort-text
                                                 filter-text insert-text)
                               (let ((match-key (or filter-text name)))
                                 (when (and (not (gethash name seen))
                                            (lsp-prefix-match-p prefix match-key))
                                   (setf (gethash name seen) t)
                                   (let ((members
                                           (list (cons "label" name)
                                                 (cons "kind" kind))))
                                     (when sort-text
                                       (setf members
                                             (append members
                                                     (list
                                                      (cons "sortText" sort-text)))))
                                     (when filter-text
                                       (setf members
                                             (append members
                                                     (list
                                                      (cons "filterText" filter-text)))))
                                     (when insert-text
                                       (setf members
                                             (append members
                                                     (list
                                                      (cons "insertText" insert-text)
                                                      (cons "insertTextFormat" 1)))))
                                     (when detail
                                       (setf members
                                             (append members
                                                     (list
                                                      (cons "detail" detail)))))
                                     (when (and documentation
                                                (plusp (length documentation)))
                                       (let ((rendered
                                               (render-doc-comment-markdown
                                                documentation)))
                                         (when (and rendered
                                                    (plusp (length rendered)))
                                           (setf members
                                                 (append
                                                  members
                                                  (list
                                                   (cons "documentation"
                                                         (lsp-json-object
                                                          "kind" "markdown"
                                                          "value" rendered)))))))
                                       (when (doc-comment-deprecated-p
                                              documentation)
                                         (setf members
                                               (append
                                                members
                                                (list
                                                 (cons "tags"
                                                       (make-json-array
                                                        :items (list 1))))))))
                                     (push (cons name
                                                 (make-json-object
                                                  :members members))
                                           candidates))))))
                      (let ((expected-ctors
                              (and (integerp line) (integerp character)
                                   (lsp-expected-choice-constructors-at
                                    server document source line character))))
                        (dolist (ctor-entry expected-ctors)
                          (add-candidate
                           (first ctor-entry)
                           4
                           :detail (second ctor-entry)
                           :documentation (third ctor-entry)
                           :sort-text (format nil "0-~A" (first ctor-entry))))
                        (when (and (null expected-ctors)
                                   (integerp line)
                                   (plusp (length prefix)))
                          (dolist (ctor-entry
                                   (lsp-in-scope-choice-constructors-as
                                    source line))
                            (let* ((cname (first ctor-entry))
                                   (owner (second ctor-entry))
                                   (label (format nil "~A as ~A" cname owner)))
                              (add-candidate
                               label
                               4
                               :detail (third ctor-entry)
                               :documentation (fourth ctor-entry)
                               :filter-text cname
                               :insert-text label
                               :sort-text (format nil "1-~A-~A" cname owner))))))
                      (dolist (binding local-bindings)
                        (let ((type (lsp-local-binding-type binding)))
                          (add-candidate
                           (lsp-local-binding-name binding)
                           6
                           :detail (when type
                                     (lsp-format-semantic-type
                                      type module-name
                                      :multiplicity
                                      (lsp-local-binding-multiplicity
                                       binding))))))
                      (dolist (name names)
                        (let* ((entries
                                 (lsp-workspace-entries index name))
                               (entry (first entries))
                               (signature
                                 (when (and entry
                                            (lsp-workspace-entry-signature
                                             entry))
                                   (lsp-format-core-signature
                                    (lsp-workspace-entry-signature entry)
                                    (lsp-document-module-name document))))
                               (documentation
                                 (when entry
                                   (lsp-workspace-entry-documentation
                                    entry))))
                          (add-candidate
                           name
                           (if entry (lsp-completion-kind entry) 6)
                           :detail signature
                           :documentation documentation)))
                      (dolist (keyword *lsp-keywords*)
                        (add-candidate keyword 14))
                      (dolist (builtin *builtin-type-names*)
                        (add-candidate (car builtin) 7
                                       :detail "builtin type"))
                      (dolist
                          (constructor (lsp-builtin-constructor-names))
                        (add-candidate constructor 4
                                       :detail "builtin constructor")))
                    (make-json-array
                     :items
                     (mapcar #'cdr
                             (sort candidates #'string<
                                   :key #'car)))))))))))

(defun lsp-source-for-path (server path)
  (or (let ((uri (handler-case (lsp-file-uri path)
                   (error () nil))))
        (when (stringp uri)
          (let ((document (lsp-document-lookup server uri)))
            (when document
              (lsp-document-text document)))))
      (multiple-value-bind (source found-p)
          (source-store-overlay-read
           (lsp-server-source-store server) path)
        (if found-p
            source
            (handler-case (read-source-file path)
              (error () nil))))))

(defun lsp-span-key (span)
  (list (span-start-line span)
        (span-start-column span)
        (span-end-line span)
        (span-end-column span)))

(defun lsp-occurrence-definition-key (occurrence)
  (let ((path (semantic-occurrence-definition-path occurrence))
        (span (semantic-occurrence-definition-span occurrence)))
    (when (and path span)
      (list (source-path-key path) (lsp-span-key span)))))

(defun lsp-entry-name-span (entry)
  (let ((span (lsp-workspace-entry-span entry))
        (name (lsp-workspace-entry-name entry)))
    (if (and span (stringp name) (plusp (length name))
             (or (null (span-end-line span))
                 (> (span-end-line span) (span-start-line span))
                 (> (- (span-end-column span) (span-start-column span))
                    (length name))))
        (prefix-span span (length name))
        span)))

(defun lsp-entry->occurrence (entry)
  (let ((kind (lsp-workspace-entry-kind entry))
        (name-span (lsp-entry-name-span entry)))
    (make-semantic-occurrence
     :name (lsp-workspace-entry-name entry)
     :span name-span
     :path (lsp-workspace-entry-path entry)
     :target-kind
     (cond
       ((eq kind :constructor) :constructor)
       ((eq kind :field) :field)
       (t :global))
     :target-id (lsp-workspace-entry-id entry)
     :type nil
     :definition-path (lsp-workspace-entry-path entry)
     :definition-span name-span)))

(defun lsp-target-at-position (server analysis source line character
                               &optional path)
  (or (lsp-document-occurrence-at analysis source line character path)
      (let* ((name (lsp-identifier-under-position source line character))
             (index (lsp-server-workspace server))
             (entries (and name
                           (lsp-resolve-workspace-entries index name))))
        (when entries
          (lsp-entry->occurrence (first entries))))))

(defun lsp-occurrence-matches-p (candidate target)
  (let ((candidate-key (lsp-occurrence-definition-key candidate))
        (target-key (lsp-occurrence-definition-key target)))
    (if (and candidate-key target-key)
        (equal candidate-key target-key)
        (and (eq (semantic-occurrence-target-kind candidate)
                 (semantic-occurrence-target-kind target))
             (equal (semantic-occurrence-target-id candidate)
                    (semantic-occurrence-target-id target))
             (equal (semantic-occurrence-name candidate)
                    (semantic-occurrence-name target))))))

(defun lsp-occurrence-sources (server)
  (let ((by-path (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (positions nil))
    (flet ((add (occurrence fallback-path fallback-source)
             (let* ((path (or (semantic-occurrence-path occurrence)
                              fallback-path))
                    (span (semantic-occurrence-span occurrence))
                    (key (list (and path (source-path-key path))
                               (when span (lsp-span-key span))
                               (semantic-occurrence-name occurrence)
                               (semantic-occurrence-target-id occurrence))))
               (when (and path (not (gethash key seen)))
                 (setf (gethash key seen) t)
                 (let* ((path-key (source-path-key path))
                        (entry (gethash path-key by-path)))
                   (unless entry
                     (setf entry
                           (list :path path
                                 :source
                                 (or (lsp-source-for-path server path)
                                     fallback-source)
                                 :occurrences nil))
                     (setf (gethash path-key by-path) entry)
                     (push entry positions))
                   (push occurrence (getf entry :occurrences)))))))
      (let ((analyses nil))
        (maphash (lambda (uri analysis) (push (cons uri analysis) analyses))
                 (lsp-server-analyses server))
        (dolist (pair (sort analyses #'string< :key (lambda (entry) (princ-to-string (car entry)))))
          (let ((uri (car pair))
                (analysis (cdr pair)))
            (let ((document (lsp-document-lookup server uri)))
              (when document
                (let ((info (analysis-result-semantic-info analysis))
                      (fallback-path (lsp-document-path document))
                      (fallback-source (lsp-document-text document)))
                  (when info
                    (dolist (occurrence (semantic-info-occurrences info))
                      (add occurrence fallback-path fallback-source)))))))))
      (when (lsp-server-workspace server)
        (let ((modules nil))
          (maphash (lambda (name info) (push (cons name info) modules))
                   (lsp-workspace-index-modules (lsp-server-workspace server)))
          (dolist (pair (sort modules #'string< :key (lambda (entry) (princ-to-string (car entry)))))
            (let ((info (cdr pair)))
              (let ((path (workspace-module-info-path info))
                    (source (workspace-module-info-source info))
                    (semantic-info
                      (workspace-module-info-semantic-info info)))
                (when semantic-info
                  (dolist (occurrence (semantic-info-occurrences semantic-info))
                    (add occurrence path source)))))))))
    (mapcar
     (lambda (entry)
       (setf (getf entry :occurrences)
             (nreverse (getf entry :occurrences)))
       entry)
     (nreverse positions))))

(defun lsp-target-occurrence-records (server target include-declaration)
  (let ((records nil)
        (seen (make-hash-table :test #'equal))
        (index (lsp-server-workspace server)))
    (labels ((add-record (path source span)
               (when (and path span)
                 (let ((key (cons (source-path-key path)
                                  (lsp-span-key span))))
                   (unless (gethash key seen)
                     (setf (gethash key seen) t)
                     (push (list :path path
                                 :source source
                                 :span span)
                           records))))))
      (dolist (source (lsp-occurrence-sources server))
        (dolist (occurrence (getf source :occurrences))
          (when (lsp-occurrence-matches-p occurrence target)
            (add-record (getf source :path)
                        (getf source :source)
                        (semantic-occurrence-span occurrence)))))
      (when include-declaration
        (let ((definition-key (lsp-occurrence-definition-key target)))
          (when definition-key
            (let* ((path (semantic-occurrence-definition-path target))
                   (span (semantic-occurrence-definition-span target)))
              (add-record path (lsp-source-for-path server path) span)))
          (unless (eq (semantic-occurrence-target-kind target) :local)
            (let* ((target-id (semantic-occurrence-target-id target))
                   (name (semantic-occurrence-name target))
                   (entries
                     (or (and (stringp target-id)
                              (lsp-workspace-entries-for-id
                               index target-id))
                         (lsp-resolve-workspace-entries index name))))
              (dolist (entry entries)
                (add-record
                 (lsp-workspace-entry-path entry)
                 (lsp-entry-source-text server entry)
                 (lsp-entry-name-span entry)))))))
      (nreverse records))))

(defun lsp-record-location-object (server record)
  (let ((source (or (getf record :source)
                    (lsp-source-for-path server (getf record :path)))))
    (lsp-location-object server (getf record :path) source
                         (getf record :span))))

(defun lsp-references-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character)))
          :null
          (let* ((source (lsp-document-text document))
                 (analysis
                   (or (gethash uri (lsp-server-analyses server))
                       (lsp-analyze-document server document)))
                 (occurrence
                   (lsp-target-at-position
                    server analysis source line character
                    (lsp-document-path document))))
            (if (or (null occurrence)
                    (eq (semantic-occurrence-target-kind occurrence)
                        :literal))
                :null
                (let* ((context (and (json-object-p params)
                                     (json-object-get params "context")))
                       (include-declaration
                         (not (and (json-object-p context)
                                   (eq :false
                                       (json-object-get
                                        context "includeDeclaration")))))
                       (records
                         (lsp-target-occurrence-records
                          server occurrence include-declaration))
                       (locations
                         (remove nil
                                 (mapcar
                                  (lambda (record)
                                    (lsp-record-location-object
                                     server record))
                                  records))))
                  (if locations
                      (make-json-array :items locations)
                      :null))))))))

(defun lsp-prepare-rename-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character)))
          :null
          (let* ((source (lsp-document-text document))
                 (analysis
                   (or (gethash uri (lsp-server-analyses server))
                       (lsp-analyze-document server document)))
                 (occurrence
                   (lsp-target-at-position
                    server analysis source line character
                    (lsp-document-path document))))
            (if (or (null occurrence)
                    (eq (semantic-occurrence-target-kind occurrence)
                        :literal))
                :null
                (let ((span (semantic-occurrence-span occurrence)))
                  (if span
                      (lsp-json-object
                       "range" (lsp-range-object source span)
                       "placeholder"
                       (semantic-occurrence-name occurrence))
                      :null))))))))

(defun lsp-valid-identifier-p (string)
  (and (stringp string)
       (plusp (length string))
       (let ((first (char string 0)))
         (or (alpha-char-p first)
             (char= first #\_)))
       (loop for character across string
             always (or (alphanumericp character)
                        (char= character #\_)))))

(defun lsp-rename-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri)))
          (new-name (and (json-object-p params)
                         (json-object-get params "newName"))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character))
              (not (lsp-valid-identifier-p new-name)))
          :null
          (let* ((source (lsp-document-text document))
                 (analysis
                   (or (gethash uri (lsp-server-analyses server))
                       (lsp-analyze-document server document)))
                 (occurrence
                   (lsp-target-at-position
                    server analysis source line character
                    (lsp-document-path document))))
            (if (or (null occurrence)
                    (eq (semantic-occurrence-target-kind occurrence)
                        :literal))
                :null
                (let ((records
                        (lsp-target-occurrence-records
                         server occurrence t))
                      (changes nil))
                  (dolist (record records)
                    (let* ((path (getf record :path))
                           (uri-key (lsp-file-uri path))
                           (source-text
                             (or (getf record :source)
                                 (lsp-source-for-path server path)))
                           (range
                             (and source-text
                                  (lsp-range-object
                                   source-text (getf record :span)))))
                      (when range
                        (let ((entry
                                (assoc uri-key changes
                                       :test #'string=)))
                          (unless entry
                            (setf entry (cons uri-key nil)
                                  changes (cons entry changes)))
                          (setf (cdr entry)
                                (cons
                                 (lsp-json-object
                                  "range" range
                                  "newText" new-name)
                                 (cdr entry)))))))
                  (lsp-json-object
                   "changes"
                   (make-json-object
                    :members
                    (mapcar
                     (lambda (entry)
                       (cons (car entry)
                             (make-json-array
                              :items (nreverse (cdr entry)))))
                     (nreverse changes)))))))))))

(defun lsp-call-context-at-position (source line character)
  (let* ((cursor-line (1+ line))
         (cursor-column
           (lsp-position-to-char-column source line character))
         (cursor-index
           (lsp-position-to-char-index source line character))
         (stack nil)
         (previous-token nil)
         (prev-prev-token nil)
         (prev-prev-prev-token nil))
    (multiple-value-bind (tokens docs errors)
        (tokenize-recovering source)
      (declare (ignore docs errors))
      (loop for token across tokens
            do (let ((token-line (token-line token))
                     (token-column (token-column token))
                     (lexeme (token-lexeme token)))
                 (when (or (< token-line cursor-line)
                           (and (= token-line cursor-line)
                                (<= token-column cursor-column)
                                (<= (+ (source-line-start-index
                                        source token-line)
                                       (1- token-column)
                                       (length lexeme))
                                    cursor-index)))
                   (cond
                     ((and (eq (token-kind token) :punctuator)
                           (string= lexeme "("))
                      (let ((callee
                              (when (and previous-token
                                         (eq (token-kind previous-token)
                                             :identifier))
                                (if (and prev-prev-token
                                         (eq (token-kind prev-prev-token)
                                             :punctuator)
                                         (string= (token-lexeme prev-prev-token)
                                                  ".")
                                         prev-prev-prev-token
                                         (eq (token-kind prev-prev-prev-token)
                                             :identifier))
                                    (format nil "~A.~A"
                                            (token-lexeme prev-prev-prev-token)
                                            (token-lexeme previous-token))
                                    (token-lexeme previous-token)))))
                        (push (cons callee 0) stack)))
                     ((and (eq (token-kind token) :punctuator)
                           (string= lexeme ","))
                      (when stack
                        (incf (cdr (car stack)))))
                     ((and (eq (token-kind token) :punctuator)
                           (string= lexeme ")"))
                      (when stack
                        (pop stack))))
                   (setf prev-prev-prev-token prev-prev-token
                         prev-prev-token previous-token
                         previous-token token)))))
    (let ((frame (first stack)))
      (when frame
        (values (car frame) (cdr frame))))))

(defun lsp-binder-user-name (binder)
  (let ((name (core-binder-name binder)))
    (when (and (stringp name)
               (plusp (length name))
               (not (char= (char name 0) #\$)))
      name)))

(defun lsp-signature-help-parameters
    (signature module-name &key documentation constructor-p)
  "Return a list of (label . doc-text) pairs for the active explicit parameter group."
  (let ((parsed-doc (and documentation (parse-doc-comment documentation)))
        (current signature)
        (param-index 0)
        (explicit-entries nil))
    (loop while (core-pi-group-p current)
          do (dolist (binder (core-pi-group-binders current))
               (unless (member (core-binder-role binder)
                               '(:dictionary :proof))
                 (if (eq (core-binder-visibility binder) :explicit)
                     (progn
                       (push (cons binder param-index) explicit-entries)
                       (incf param-index))
                     (unless constructor-p
                       (incf param-index)))))
             (if explicit-entries
                 (return)
                 (setf current (core-pi-group-result current))))
    (loop for (binder . index) in (nreverse explicit-entries)
          collect
          (let* ((user-name (lsp-binder-user-name binder))
                 (type-text
                   (lsp-format-core-signature
                    (core-binder-type binder) module-name)))
            (multiple-value-bind (param-doc doc-display-name)
                (doc-comment-resolve-param parsed-doc user-name index)
              (let* ((display-name (or user-name doc-display-name))
                     (label
                       (if (and display-name (plusp (length display-name)))
                           (if type-text
                               (format nil "~A: ~A" display-name type-text)
                               display-name)
                           (or type-text "?"))))
                (cons label param-doc)))))))

(defun lsp-resolve-signature-entry (index callee)
  (let* ((entries (lsp-resolve-workspace-entries index callee))
         (match (find-if
                 (lambda (candidate)
                   (let ((signature
                           (lsp-workspace-entry-signature candidate)))
                     (and signature (core-pi-group-p signature))))
                 entries)))
    (or match
        (let ((dot (position #\. callee :from-end t)))
          (when dot
            (let ((short-name (subseq callee (1+ dot))))
              (find-if
               (lambda (candidate)
                 (let ((signature
                         (lsp-workspace-entry-signature candidate)))
                   (and signature (core-pi-group-p signature))))
               (lsp-resolve-workspace-entries index short-name))))))))

(defun lsp-signature-help-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (or (null document)
              (not (integerp line))
              (not (integerp character)))
          :null
          (let ((source (lsp-document-text document)))
            (multiple-value-bind (callee active-parameter)
                (lsp-call-context-at-position source line character)
              (if (null callee)
                  :null
                  (let* ((index (lsp-server-workspace server))
                         (entry (lsp-resolve-signature-entry index callee)))
                    (if (null entry)
                        :null
                        (let* ((signature
                                 (lsp-workspace-entry-signature entry))
                               (module-name
                                 (lsp-document-module-name document))
                               (raw-doc
                                 (lsp-workspace-entry-documentation entry))
                               (constructor-p
                                 (eq (lsp-workspace-entry-kind entry)
                                     :constructor))
                               (parameters
                                 (lsp-signature-help-parameters
                                  signature module-name
                                  :documentation raw-doc
                                  :constructor-p constructor-p))
                               (label
                                 (or (lsp-format-core-signature
                                      signature module-name)
                                     callee))
                               (summary-doc
                                 (and raw-doc
                                      (doc-comment-summary-text raw-doc)))
                               (active
                                 (if parameters
                                     (max 0
                                          (min active-parameter
                                               (1- (length parameters))))
                                     0))
                               (sig-members
                                 (list
                                  (cons "label"
                                        (format nil "~A: ~A" callee label))
                                  (cons "parameters"
                                        (make-json-array
                                         :items
                                         (mapcar
                                          (lambda (param-entry)
                                            (let ((param-label (car param-entry))
                                                  (param-doc (cdr param-entry)))
                                              (if (and param-doc
                                                       (plusp (length param-doc)))
                                                  (lsp-json-object
                                                   "label" param-label
                                                   "documentation"
                                                   (lsp-json-object
                                                    "kind" "markdown"
                                                    "value" param-doc))
                                                  (lsp-json-object
                                                   "label" param-label))))
                                          parameters))))))
                          (when (and summary-doc (plusp (length summary-doc)))
                            (setf sig-members
                                  (append
                                   sig-members
                                   (list
                                    (cons "documentation"
                                          (lsp-json-object
                                           "kind" "markdown"
                                           "value" summary-doc))))))
                          (lsp-json-object
                           "signatures"
                           (make-json-array
                            :items
                            (list (make-json-object :members sig-members)))
                           "activeSignature" 0
                           "activeParameter" active)))))))))))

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

(defun lsp-position<= (line1 character1 line2 character2)
  (or (< line1 line2)
      (and (= line1 line2)
           (<= character1 character2))))

(defun lsp-span-equal-p (left right)
  (and left right
       (= (span-start-line left) (span-start-line right))
       (= (span-start-column left) (span-start-column right))
       (= (span-end-line left) (span-end-line right))
       (= (span-end-column left) (span-end-column right))))

(defun lsp-inlay-declaration-occurrence-p (occurrence)
  (let ((details (semantic-occurrence-details occurrence))
        (span (semantic-occurrence-span occurrence))
        (definition-span (semantic-occurrence-definition-span occurrence)))
    (and span
         (semantic-occurrence-type occurrence)
         (or (and (listp details)
                  (or (getf details :parameter-p)
                      (getf details :local-binding-p)))
             (and (eq (semantic-occurrence-target-kind occurrence) :local)
                  (stringp (semantic-occurrence-target-id occurrence))
                  (lsp-span-equal-p span definition-span))))))

(defun lsp-span-end-lsp-position (source span)
  (multiple-value-bind (start-line start-character end-line end-character)
      (span->lsp-range source span)
    (declare (ignore start-line start-character))
    (values end-line end-character)))

(defun lsp-binding-annotated-p (source span)
  (multiple-value-bind (end-line end-character)
      (lsp-span-end-lsp-position source span)
    (let ((index (lsp-position-to-char-index
                  source end-line end-character)))
      (loop while (and (< index (length source))
                       (member (char source index) '(#\Space #\Tab)))
            do (incf index))
      (and (< index (length source))
           (char= (char source index) #\:)))))

(defun lsp-inlay-single-line (text)
  (let ((output (make-string-output-stream))
        (space-p nil))
    (loop for character across text
          do (if (member character '(#\Space #\Tab #\NewLine #\Return))
                 (unless space-p
                   (write-char #\Space output)
                   (setf space-p t))
                 (progn
                   (write-char character output)
                   (setf space-p nil))))
    (string-trim " " (get-output-stream-string output))))

(defun lsp-request-range (params)
  (let* ((range (and (json-object-p params)
                     (json-object-get params "range")))
         (start (and (json-object-p range)
                     (json-object-get range "start")))
         (end (and (json-object-p range)
                   (json-object-get range "end"))))
    (when (and (json-object-p start) (json-object-p end))
      (let ((start-line (json-object-get start "line"))
            (start-character (json-object-get start "character"))
            (end-line (json-object-get end "line"))
            (end-character (json-object-get end "character")))
        (when (and (integerp start-line)
                   (integerp start-character)
                   (integerp end-line)
                   (integerp end-character)
                   (>= start-line 0)
                   (>= start-character 0)
                   (>= end-line 0)
                   (>= end-character 0)
                   (lsp-position<= start-line start-character
                                   end-line end-character))
          (values start-line start-character
                  end-line end-character t))))))

(defun lsp-inlay-hints-result (server params)
  (multiple-value-bind
        (start-line start-character end-line end-character valid-p)
      (lsp-request-range params)
    (if (not valid-p)
        (make-json-array :items nil)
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
                     (analysis
                       (or (gethash uri (lsp-server-analyses server))
                           (lsp-analyze-document server document)))
                     (semantic-info
                       (analysis-result-semantic-info analysis))
                     (occurrences
                       (when semantic-info
                         (semantic-info-occurrences semantic-info)))
                     (module-name (lsp-document-module-name document))
                     (seen (make-hash-table :test #'equal))
                     (items nil))
                (dolist (occurrence occurrences)
                  (when (lsp-inlay-declaration-occurrence-p occurrence)
                    (let ((span (semantic-occurrence-span occurrence)))
                      (multiple-value-bind (hint-line hint-character)
                          (lsp-span-end-lsp-position source span)
                        (when (and
                               (lsp-position<= start-line start-character
                                               hint-line hint-character)
                               (lsp-position<= hint-line hint-character
                                               end-line end-character)
                               (not (lsp-binding-annotated-p source span)))
                          (let* ((type
                                   (lsp-format-occurrence-type
                                    occurrence module-name :single-line t))
                                 (type-text
                                   (and type
                                        (lsp-inlay-single-line type))))
                            (when (and type-text
                                       (plusp (length type-text)))
                              (let ((key (list hint-line hint-character
                                               type-text)))
                                (unless (gethash key seen)
                                  (setf (gethash key seen) t)
                                  (push
                                   (list
                                    hint-line hint-character
                                    (lsp-json-object
                                     "position"
                                     (lsp-json-object
                                      "line" hint-line
                                      "character" hint-character)
                                     "label" (format nil ": ~A" type-text)
                                     "kind" 1
                                     "paddingLeft" :false
                                     "paddingRight" :false))
                                   items))))))))))
                (dolist (diagnostic
                         (lsp-analysis-diagnostics-for-document
                          analysis document))
                  (when (eq (diagnostic-code diagnostic) :typed-hole)
                    (let ((span (diagnostic-span diagnostic)))
                      (when span
                        (multiple-value-bind (hint-line hint-character)
                            (lsp-span-end-lsp-position source span)
                          (when (and
                                 (lsp-position<= start-line start-character
                                                 hint-line hint-character)
                                 (lsp-position<= hint-line hint-character
                                                 end-line end-character))
                            (let ((type-text
                                    (lsp-typed-hole-expected-type-string
                                     diagnostic module-name :single-line t)))
                              (when (and type-text (plusp (length type-text)))
                                (let ((key (list hint-line hint-character
                                                 type-text)))
                                  (unless (gethash key seen)
                                    (setf (gethash key seen) t)
                                    (push
                                     (list
                                      hint-line hint-character
                                      (lsp-json-object
                                       "position"
                                       (lsp-json-object
                                        "line" hint-line
                                        "character" hint-character)
                                       "label" (format nil ": ~A" type-text)
                                       "kind" 1
                                       "paddingLeft" :false
                                       "paddingRight" :false))
                                     items)))))))))))
                (make-json-array
                 :items
                 (mapcar
                  #'third
                  (sort items
                        (lambda (left right)
                          (let ((left-line (first left))
                                (right-line (first right)))
                            (if (= left-line right-line)
                                (< (second left) (second right))
                                (< left-line right-line)))))))))))))

(defun lsp-ranges-overlap-p
    (left-start-line left-start-character left-end-line left-end-character
     right-start-line right-start-character right-end-line right-end-character)
  (and (lsp-position<= left-start-line left-start-character
                       right-end-line right-end-character)
       (lsp-position<= right-start-line right-start-character
                       left-end-line left-end-character)))

(defun lsp-span-overlaps-range-p
    (source span start-line start-character end-line end-character)
  (when span
    (multiple-value-bind
          (span-start-line span-start-character
           span-end-line span-end-character)
        (span->lsp-range source span)
      (lsp-ranges-overlap-p
       span-start-line span-start-character
       span-end-line span-end-character
       start-line start-character end-line end-character))))

(defun lsp-span-source-text (source span)
  (multiple-value-bind (start-line start-character end-line end-character)
      (span->lsp-range source span)
    (let ((start (lsp-position-to-char-index
                  source start-line start-character))
          (end (lsp-position-to-char-index
                source end-line end-character)))
      (subseq source (min start end) (max start end)))))

(defun lsp-surface-child-nodes (node)
  (cond
    ((surface-program-p node)
     (surface-program-items node))
    ((surface-binding-p node)
     (list (surface-binding-value node)
           (surface-binding-annotation node)))
    ((surface-signature-p node)
     (list (surface-signature-annotation node)))
    ((surface-pattern-binding-p node)
     (list (surface-pattern-binding-value node)))
    ((surface-lambda-p node)
     (append
      (list (surface-lambda-result-annotation node)
            (surface-lambda-body node))
      (loop for parameter in (surface-lambda-implicit-parameters node)
            append (list (surface-pattern-parameter-pattern parameter)
                         (surface-pattern-parameter-annotation parameter)))
      (loop for parameter in (surface-lambda-parameters node)
            append (list (surface-pattern-parameter-pattern parameter)
                         (surface-pattern-parameter-annotation parameter)))))
    ((surface-branches-p node)
     (surface-branches-branches node))
    ((surface-function-type-p node)
     (append
      (loop for parameter
            in (surface-function-type-implicit-parameters node)
            append (list (surface-pattern-parameter-pattern parameter)
                         (surface-pattern-parameter-annotation parameter)))
      (loop for parameter in (surface-function-type-parameters node)
            append (list (surface-parameter-annotation parameter)))
      (list (surface-function-type-result node))))
    ((surface-pattern-parameter-p node)
     (list (surface-pattern-parameter-annotation node)))
    ((surface-parameter-p node)
     (list (surface-parameter-annotation node)))
    ((surface-application-p node)
     (cons (surface-application-function node)
           (surface-application-arguments node)))
    ((surface-implicit-application-p node)
     (cons (surface-implicit-application-function node)
           (surface-implicit-application-arguments node)))
    ((surface-projection-p node)
     (list (surface-projection-object node)))
    ((surface-prefix-p node)
     (list (surface-prefix-operand node)))
    ((surface-infix-p node)
     (list (surface-infix-left node) (surface-infix-right node)))
    ((surface-as-p node)
     (list (surface-as-expression node) (surface-as-type node)))
    ((surface-if-p node)
     (list (surface-if-condition node)
           (surface-if-then-branch node)
           (surface-if-else-branch node)))
    ((surface-sequence-p node)
     (surface-sequence-elements node))
    ((surface-do-p node)
     (list (surface-do-body node)))
    ((surface-match-p node)
     (append (surface-match-scrutinees node)
             (surface-match-branches node)))
    ((surface-rewrite-block-p node)
     (surface-rewrite-block-items node))
    ((surface-let-p node)
     (list (surface-let-value node)
           (surface-let-else-branch node)
           (surface-let-body node)))
    ((surface-where-p node)
     (list (surface-where-target node) (surface-where-body node)))
    ((surface-multiplicity-p node)
     (list (surface-multiplicity-type node)))
    ((surface-total-p node)
     (list (surface-total-type node)))
    ((surface-section-p node)
     (list (surface-section-body node)))
    ((surface-combination-p node)
     (surface-combination-keys node))
    ((surface-record-update-p node)
     (cons (surface-record-update-base node)
           (surface-record-update-updates node)))
    ((surface-combination-type-p node)
     (surface-combination-type-keys node))
    ((surface-newtype-p node)
     (list (surface-newtype-type node)))
    ((surface-choice-p node)
     (loop for constructor in (surface-choice-constructors node)
           append (append (surface-constructor-payload-types constructor)
                          (surface-constructor-proof-types constructor))))
    ((surface-constructor-p node)
     (append (surface-constructor-payload-types node)
             (surface-constructor-proof-types node)))
    ((surface-interface-p node)
     (list (surface-interface-body node)))
    ((surface-impl-p node)
     (list (surface-impl-body node)))
    ((surface-instance-binding-p node)
     (list (surface-instance-binding-implementation node)))
    ((surface-mutual-p node)
     (surface-mutual-items node))
    ((surface-proof-clause-p node)
     (remove nil
             (list (surface-proof-clause-proposition node)
                   (surface-proof-clause-value node))))
    ((surface-proof-block-p node)
     (append (surface-proof-block-clauses node)
             (surface-proof-block-where-items node)))
    (t nil)))

(defun lsp-collect-nested-as-nodes
    (node source start-line start-character end-line end-character)
  (let ((results nil))
    (labels ((walk (current)
               (when (and current
                          (lsp-span-overlaps-range-p
                           source (surface-span current)
                           start-line start-character
                           end-line end-character))
                 (when (and (surface-as-p current)
                            (surface-as-p
                             (surface-as-expression current)))
                   (push current results))
                 (dolist (child (lsp-surface-child-nodes current))
                   (walk child)))))
      (walk node)
      (nreverse results))))

(defun lsp-as-base-needs-parens-p (node)
  (not (or (surface-variable-p node)
           (surface-literal-p node)
           (surface-application-p node)
           (surface-implicit-application-p node)
           (surface-projection-p node)
           (surface-sequence-p node)
           (surface-combination-p node)
           (surface-record-update-p node))))

(defun lsp-merge-as-new-text (source outer)
  (let* ((inner (surface-as-expression outer))
         (base (surface-as-expression inner))
         (target (surface-as-type outer))
         (base-text (lsp-span-source-text source (surface-span base)))
         (target-text (lsp-span-source-text source (surface-span target))))
    (if (lsp-as-base-needs-parens-p base)
        (format nil "(~A) as ~A" base-text target-text)
        (format nil "~A as ~A" base-text target-text))))

(defun lsp-code-action-kind-allowed-p (kind only)
  (or (null only)
      (some (lambda (requested)
              (or (string= kind requested)
                  (and (> (length kind) (length requested))
                       (string= requested kind :end2 (length requested))
                       (char= (char kind (length requested)) #\.))))
            only)))

(defun lsp-code-action-only-kinds (params)
  (let* ((context (and (json-object-p params)
                       (json-object-get params "context")))
         (only (and (json-object-p context)
                    (json-object-get context "only"))))
    (when (json-array-p only)
      (remove-if-not #'stringp (json-array-items only)))))

(defun lsp-action-spec (title kind uri edits &key diagnostic preferred-p)
  (list :title title
        :kind kind
        :uri uri
        :edits edits
        :diagnostic diagnostic
        :preferred-p preferred-p))

(defun lsp-action-spec->json (spec source &optional module-name)
  (let* ((uri (getf spec :uri))
         (edits (getf spec :edits))
         (changes
           (make-json-object
            :members
            (list
             (cons uri
                   (make-json-array
                    :items
                    (mapcar
                     (lambda (edit)
                       (lsp-json-object
                        "range" (lsp-range-object source (car edit))
                        "newText" (cdr edit)))
                     edits))))))
         (members
           (append
            (list (cons "title" (getf spec :title))
                  (cons "kind" (getf spec :kind))
                  (cons "edit"
                        (lsp-json-object "changes" changes)))
            (when (getf spec :diagnostic)
              (list (cons "diagnostics"
                          (make-json-array
                           :items
                           (list (lsp-diagnostic-object
                                  source (getf spec :diagnostic)
                                  module-name))))))
            (when (getf spec :preferred-p)
              (list (cons "isPreferred" :true))))))
    (make-json-object :members members)))

(defun lsp-index->source-position (source index)
  (let ((line 1)
        (column 1))
    (loop for position from 0 below (min index (length source))
          for character = (char source position)
          do (cond
               ((char= character #\NewLine)
                (incf line)
                (setf column 1))
               ((char= character #\Return) nil)
               (t (incf column))))
    (values line column)))

(defun lsp-zero-span-at-index (source index)
  (multiple-value-bind (line column)
      (lsp-index->source-position source index)
    (make-span :start-line line :start-column column
               :end-line line :end-column column)))

(defun lsp-span-start-index (source span)
  (multiple-value-bind (line character end-line end-character)
      (span->lsp-range source span)
    (declare (ignore end-line end-character))
    (lsp-position-to-char-index source line character)))

(defun lsp-span-end-index (source span)
  (multiple-value-bind (line character end-line end-character)
      (span->lsp-range source span)
    (declare (ignore line character))
    (lsp-position-to-char-index source end-line end-character)))

(defun lsp-closing-brace-index (source span)
  (let ((index (min (1- (length source))
                    (1- (lsp-span-end-index source span)))))
    (loop while (and (>= index 0)
                     (not (char= (char source index) #\})))
          do (decf index))
    (when (>= index 0) index)))

(defun lsp-collect-surface-nodes
    (node source start-line start-character end-line end-character predicate)
  (let ((results nil))
    (labels ((walk (current)
               (when (and current
                          (lsp-span-overlaps-range-p
                           source (surface-span current)
                           start-line start-character
                           end-line end-character))
                 (when (and predicate (funcall predicate current))
                   (push current results))
                 (dolist (child (lsp-surface-child-nodes current))
                   (walk child)))))
      (walk node)
      (nreverse results))))

(defun lsp-unique-local-name (analysis base)
  (let ((used (make-hash-table :test #'equal)))
    (let ((info (analysis-result-semantic-info analysis)))
      (when info
        (dolist (occurrence (semantic-info-occurrences info))
          (let ((name (semantic-occurrence-name occurrence)))
            (when (stringp name)
              (setf (gethash name used) t))))))
    (let ((index 0))
      (loop
        (let ((candidate
                (if (zerop index)
                    base
                    (format nil "~A~D" base index))))
          (unless (gethash candidate used)
            (return candidate))
          (incf index))))))

(defun lsp-action-specs-for-insertion
    (title kind uri source span text &key diagnostic preferred-p)
  (lsp-action-spec
   title kind uri
   (list (cons (lsp-zero-span-at-index
                source (lsp-span-end-index source span))
               text))
   :diagnostic diagnostic
   :preferred-p preferred-p))

(defun lsp-diagnostic-suggestions (diagnostic)
  (let ((suggestions
          (getf (diagnostic-details diagnostic) :suggestions)))
    (when (listp suggestions)
      suggestions)))

(defun lsp-unknown-name-quickfix-specs
    (server document analysis source uri diagnostic)
  (let ((name (getf (diagnostic-details diagnostic) :name))
        (specs nil))
    (loop for suggestion in (lsp-diagnostic-suggestions diagnostic)
          for index from 0
          do (when (stringp suggestion)
               (push
                (lsp-action-spec
                 (format nil "Replace with ~S" suggestion)
                 "quickfix" uri
                 (list (cons (diagnostic-span diagnostic) suggestion))
                 :diagnostic diagnostic
                 :preferred-p (zerop index))
                specs)))
    (when (stringp name)
      (let ((index (lsp-server-workspace server))
            (current (lsp-document-module-name document))
            (matches nil))
        (when index
          (maphash
           (lambda (module-name info)
             (let ((interface (workspace-module-info-interface info)))
               (when (and interface
                          (not (string= module-name current))
                          (not (string= module-name "std"))
                          (assoc name
                                 (module-interface-exports interface)
                                 :test #'string=))
                 (push module-name matches))))
           (lsp-workspace-index-modules index)))
        (when (= 1 (length matches))
          (let* ((module-name (first matches))
                 (insert-index
                   (let* ((program (analysis-result-surface analysis))
                          (imports
                            (when (and program
                                       (surface-program-p program))
                              (remove-if-not
                               #'surface-import-p
                               (surface-program-items program)))))
                     (if imports
                         (lsp-span-end-index
                          source
                          (surface-span
                           (car (last imports))))
                         0)))
                 (text
                   (if (zerop insert-index)
                       (format nil "import(~S)~%" module-name)
                       (format nil "~%import(~S)" module-name))))
            (push
             (lsp-action-spec
              (format nil "Import ~S from ~S" name module-name)
              "quickfix" uri
              (list (cons (lsp-zero-span-at-index
                           source insert-index)
                          text))
              :diagnostic diagnostic)
             specs)))))
    (nreverse specs)))

(defun lsp-flattened-program-items (program)
  (when (and program (surface-program-p program))
    (let ((result nil))
      (labels ((collect (items)
                 (dolist (item items)
                   (if (surface-mutual-p item)
                       (collect (surface-mutual-items item))
                       (push item result)))))
        (collect (surface-program-items program)))
      (nreverse result))))

(defun lsp-line-leading-indent (source index)
  (let* ((line-start (1+ (or (position #\NewLine source :end index :from-end t) -1)))
         (end line-start)
         (len (length source)))
    (loop while (and (< end len)
                     (member (char source end) '(#\Space #\Tab)))
          do (incf end))
    (subseq source line-start end)))

(defun lsp-brace-insert-entries-edit (source body-span brace-index existing-p names)
  "Build a (span . text) edit inserting `name = ?` entries before BRACE-INDEX,
preserving multiline formatting and indentation."
  (let* ((multiline-p
           (and body-span
                (> (span-end-line body-span)
                   (span-start-line body-span))))
         (close-line-start
           (1+ (or (position #\NewLine source :end brace-index :from-end t) -1)))
         (before-close (subseq source close-line-start brace-index))
         (close-indent
           (if (every (lambda (ch) (member ch '(#\Space #\Tab))) before-close)
               before-close
               ""))
         (member-indent (concatenate 'string close-indent "  "))
         (open-brace-index (and body-span (lsp-span-start-index source body-span))))
    (cond
      ((and multiline-p (not existing-p) open-brace-index
            (< open-brace-index brace-index))
       (multiple-value-bind (sl sc)
           (lsp-index->source-position source (1+ open-brace-index))
         (multiple-value-bind (el ec)
             (lsp-index->source-position source brace-index)
           (cons (make-span :start-line sl :start-column sc
                            :end-line el :end-column ec)
                 (format nil "~%~{~A~A = ?~^,~%~}~%~A"
                         (loop for n in names
                               collect member-indent
                               collect n)
                         close-indent)))))
      (multiline-p
       (let* ((prefix (if (string= before-close close-indent)
                          ""
                          (format nil "~%")))
              (text (format nil ",~A~{~A~A = ?~^,~%~}~%~A"
                            prefix
                            (loop for n in names
                                  collect member-indent
                                  collect n)
                            close-indent)))
         (cons (lsp-zero-span-at-index source brace-index) text)))
      (t
       (let* ((entry-text (format nil "~{~A = ?~^, ~}" names))
              (text (if existing-p
                        (format nil ", ~A " entry-text)
                        (format nil " ~A " entry-text))))
         (cons (lsp-zero-span-at-index source brace-index) text))))))

(defun lsp-missing-definition-quickfix-specs
    (analysis source uri diagnostic)
  (let* ((name (getf (diagnostic-details diagnostic) :name))
         (program (analysis-result-surface analysis))
         (signature
           (when (and (stringp name) program
                      (surface-program-p program))
             (find-if
              (lambda (item)
                (and (surface-signature-p item)
                     (string= (surface-signature-name item) name)))
              (lsp-flattened-program-items program)))))
    (when (and name signature)
      (let* ((sig-end (lsp-span-end-index source (surface-span signature)))
             (sig-indent (lsp-line-leading-indent
                          source
                          (lsp-span-start-index source (surface-span signature)))))
        (list
         (lsp-action-spec
          (format nil "Add definition for ~S" name)
          "quickfix" uri
          (list
           (cons
            (lsp-zero-span-at-index source sig-end)
            (format nil "~%~A~A = ?" sig-indent name)))
          :diagnostic diagnostic))))))

(defun lsp-non-exhaustive-quickfix-specs
    (analysis source uri diagnostic)
  (let* ((program (analysis-result-surface analysis))
         (span (diagnostic-span diagnostic)))
    (when (and program span)
      (multiple-value-bind
            (start-line start-character end-line end-character)
          (span->lsp-range source span)
        (let ((let-node
                (find-if
                 #'surface-let-p
                 (lsp-collect-surface-nodes
                  program source start-line start-character
                  end-line end-character #'surface-let-p))))
          (when let-node
            (let ((value (surface-let-value let-node)))
              (when value
                (list
                 (lsp-action-specs-for-insertion
                  "Add else branch" "quickfix" uri source
                  (surface-span value) " else ?"
                  :diagnostic diagnostic))))))))))

(defun lsp-missing-method-quickfix-specs
    (analysis source uri diagnostic)
  (let* ((program (analysis-result-surface analysis))
         (span (diagnostic-span diagnostic))
         (methods (getf (diagnostic-details diagnostic) :methods)))
    (when (and program span methods)
      (multiple-value-bind
            (start-line start-character end-line end-character)
          (span->lsp-range source span)
        (let ((impl-node
                (find-if
                 #'surface-impl-p
                 (lsp-collect-surface-nodes
                  program source start-line start-character
                  end-line end-character #'surface-impl-p))))
          (when impl-node
            (let* ((body (surface-impl-body impl-node))
                   (brace-index
                     (and (surface-combination-p body)
                          (lsp-closing-brace-index
                           source (surface-span body))))
                   (existing
                     (and (surface-combination-p body)
                          (surface-combination-keys body))))
              (when brace-index
                (list
                 (lsp-action-spec
                  (format nil "Add ~D missing method~:P"
                          (length methods))
                  "quickfix" uri
                  (list (lsp-brace-insert-entries-edit
                         source (surface-span body) brace-index
                         (not (null existing)) methods))
                  :diagnostic diagnostic))))))))))

(defun lsp-record-field-quickfix-specs
    (analysis source uri diagnostic)
  (let ((expected (diagnostic-expected diagnostic))
        (program (analysis-result-surface analysis))
        (span (diagnostic-span diagnostic)))
    (when (and expected (sem-record-type-p expected)
               program span)
      (multiple-value-bind
            (start-line start-character end-line end-character)
          (span->lsp-range source span)
        (let* ((node
                 (find-if
                  #'surface-combination-p
                  (lsp-collect-surface-nodes
                   program source start-line start-character
                   end-line end-character #'surface-combination-p)))
               (existing
                 (mapcar #'surface-binding-name
                         (remove-if-not #'surface-binding-p
                                        (surface-combination-keys node))))
               (expected-fields
                 (mapcar #'core-field-name
                         (core-record-type-fields
                          (sem-record-type-term expected))))
               (missing
                 (remove-if
                  (lambda (name)
                    (member name existing :test #'string=))
                  expected-fields))
               (brace-index
                 (and node
                      (lsp-closing-brace-index
                       source (surface-span node)))))
          (when (and brace-index missing)
            (list
             (lsp-action-spec
              (format nil "Add missing field~P: ~{~A~^, ~}"
                      (length missing) missing)
              "quickfix" uri
              (list (lsp-brace-insert-entries-edit
                     source (surface-span node) brace-index
                     (not (null existing)) missing))
              :diagnostic diagnostic))))))))

(defun lsp-typed-hole-quickfix-specs
    (analysis source uri diagnostic)
  (declare (ignore analysis))
  (let ((expected (diagnostic-expected diagnostic))
        (span (diagnostic-span diagnostic)))
    (when expected
      (let ((expected
              (unwrap-semantic-newtype
               (force-semantic-value expected))))
        (when (sem-choice-type-p expected)
          (let ((specs (sem-choice-constructor-specs expected)))
            (when (= 1 (length specs))
              (let* ((spec (first specs))
                     (name (core-constructor-spec-name spec))
                     (payload-count
                       (length (core-constructor-spec-payload-types spec)))
                     (text
                       (if (zerop payload-count)
                           name
                           (format nil "~A(~{~A~^, ~})"
                                   name
                                   (make-list payload-count
                                              :initial-element "?")))))
                (list
                 (lsp-action-spec
                  (format nil "Fill typed hole with ~A" name)
                  "quickfix" uri
                  (list (cons span text))
                  :diagnostic diagnostic))))))))))

(defun lsp-collect-directory-module-names (root lib-prefix &key exclude-names)
  (let ((names nil))
    (labels ((walk (directory prefix)
               (when (uiop:directory-exists-p directory)
                 (dolist (file (uiop:directory-files directory))
                   (let* ((name (file-namestring file))
                          (name-length (length name))
                          (base
                            (cond
                              ((and (>= name-length 8)
                                    (string= ".ffi.ctm" name
                                             :start2 (- name-length 8)))
                               nil)
                              ((and (>= name-length 6)
                                    (string= ".d.ctm" name
                                             :start2 (- name-length 6)))
                               (subseq name 0 (- name-length 6)))
                              ((and (>= name-length 4)
                                    (string= ".ctm" name
                                             :start2 (- name-length 4)))
                               (subseq name 0 (- name-length 4)))
                              (t nil))))
                     (when base
                       (let* ((rel (concatenate 'string prefix base))
                              (full (if lib-prefix
                                        (format nil "~A:~A" lib-prefix rel)
                                        rel)))
                         (unless (member rel exclude-names :test #'string=)
                           (pushnew full names :test #'string=))))))
                 (dolist (subdirectory (uiop:subdirectories directory))
                   (let ((name (car (last (pathname-directory subdirectory)))))
                     (when (and (stringp name)
                                (plusp (length name))
                                (not (char= (char name 0) #\.)))
                       (walk subdirectory
                             (concatenate 'string prefix name "/"))))))))
      (when root
        (walk (uiop:ensure-directory-pathname root) "")))
    names))

(defun lsp-collect-project-module-names (root)
  (sort (lsp-collect-directory-module-names root nil) #'string<))

(defun lsp-collect-available-module-names (root)
  (let ((names nil))
    (dolist (name (lsp-collect-directory-module-names
                   (builtin-std-library-root) "std"
                   :exclude-names '("prelude")))
      (pushnew name names :test #'string=))
    (when root
      (let ((config (ignore-errors (load-project-config root))))
        (if (project-config-p config)
            (progn
              (dolist (name (lsp-collect-directory-module-names
                             (project-config-root config) nil))
                (pushnew name names :test #'string=))
              (dolist (entry (project-config-lib-table config))
                (dolist (name (lsp-collect-directory-module-names
                               (cdr entry) (car entry)))
                  (pushnew name names :test #'string=))))
            (dolist (name (lsp-collect-directory-module-names root nil))
              (pushnew name names :test #'string=)))))
    (sort names #'string<)))

(defun lsp-module-path-quickfix-specs
    (document analysis source uri diagnostic)
  (let* ((path (getf (diagnostic-details diagnostic) :path))
         (program (analysis-result-surface analysis))
         (span (diagnostic-span diagnostic))
         (modules
           (lsp-collect-available-module-names
            (lsp-document-project-root document)))
         (best nil))
    (when (and (stringp path) modules)
      (let* ((distance-limit
               (name-suggestion-distance-limit path))
             (scored
               (loop for module in modules
                     for distance = (name-edit-distance path module)
                     when (<= distance distance-limit)
                       collect (list distance module))))
        (when scored
          (setf best
                (second
                 (first (sort scored
                              (lambda (left right)
                                (or (< (first left) (first right))
                                    (and (= (first left) (first right))
                                         (string< (second left)
                                                  (second right))))))))))))
    (when best
      (multiple-value-bind
            (start-line start-character end-line end-character)
          (span->lsp-range source span)
        (let ((import-node
                (find-if
                 (lambda (node)
                   (or (surface-import-p node)
                       (surface-import-impl-p node)))
                 (lsp-collect-surface-nodes
                  program source start-line start-character
                  end-line end-character
                  (lambda (node)
                    (or (surface-import-p node)
                        (surface-import-impl-p node)))))))
          (when import-node
            (let ((text
                    (if (surface-import-p import-node)
                        (format nil "import(~S)" best)
                        (format nil "import impl ~S" best))))
              (list
               (lsp-action-spec
                (format nil "Change module path to ~S" best)
                "quickfix" uri
                (list (cons (surface-span import-node) text))
                :diagnostic diagnostic)))))))))

(defun lsp-merge-as-refactor-specs
    (analysis source uri only start-line start-character
     end-line end-character)
  (when (lsp-code-action-kind-allowed-p "refactor" only)
    (let ((surface (analysis-result-surface analysis))
          (seen (make-hash-table :test #'equal))
          (specs nil))
      (when surface
        (dolist (outer (lsp-collect-nested-as-nodes
                        surface source
                        start-line start-character
                        end-line end-character))
          (let ((span (surface-span outer)))
            (when span
              (let ((key (list (span-start-line span)
                               (span-start-column span)
                               (span-end-line span)
                               (span-end-column span))))
                (unless (gethash key seen)
                  (setf (gethash key seen) t)
                  (push
                   (lsp-action-spec
                    "Merge nested as conversions"
                    "refactor" uri
                    (list (cons span
                                (lsp-merge-as-new-text source outer))))
                   specs)))))))
      (nreverse specs))))

;;; Refactor actions

(defun lsp-expression-node-p (node)
  (or (surface-variable-p node)
      (surface-literal-p node)
      (surface-application-p node)
      (surface-implicit-application-p node)
      (surface-projection-p node)
      (surface-prefix-p node)
      (surface-infix-p node)
      (surface-as-p node)
      (surface-if-p node)
      (surface-sequence-p node)
      (surface-do-p node)
      (surface-match-p node)
      (surface-rewrite-block-p node)
      (surface-let-p node)
      (surface-where-p node)
      (surface-lambda-p node)
      (surface-branches-p node)
      (surface-combination-p node)
      (surface-record-update-p node)
      (surface-hole-p node)
      (surface-section-p node)
      (surface-impossible-p node)))

(defun lsp-expression-child-nodes (node)
  (cond
    ((surface-lambda-p node)
     (remove nil (list (surface-lambda-body node))))
    ((surface-application-p node)
     (remove nil (cons (surface-application-function node)
                       (surface-application-arguments node))))
    ((surface-implicit-application-p node)
     (remove nil (cons (surface-implicit-application-function node)
                       (surface-implicit-application-arguments node))))
    ((surface-projection-p node)
     (remove nil (list (surface-projection-object node))))
    ((surface-prefix-p node)
     (remove nil (list (surface-prefix-operand node))))
    ((surface-infix-p node)
     (remove nil (list (surface-infix-left node)
                       (surface-infix-right node))))
    ((surface-as-p node)
     (remove nil (list (surface-as-expression node))))
    ((surface-if-p node)
     (remove nil (list (surface-if-condition node)
                       (surface-if-then-branch node)
                       (surface-if-else-branch node))))
    ((surface-sequence-p node)
     (remove nil (surface-sequence-elements node)))
    ((surface-do-p node)
     (remove nil (list (surface-do-body node))))
    ((surface-match-p node)
     (remove nil (append (surface-match-scrutinees node)
                         (surface-match-branches node))))
    ((surface-rewrite-block-p node)
     (surface-rewrite-block-items node))
    ((surface-let-p node)
     (remove nil (list (surface-let-value node)
                       (surface-let-else-branch node)
                       (surface-let-body node))))
    ((surface-where-p node)
     (remove nil
             (append (when (eq (surface-where-kind node) :open)
                       (list (surface-where-target node)))
                     (list (surface-where-body node)))))
    ((surface-branches-p node)
     (remove nil (surface-branches-branches node)))
    ((surface-section-p node)
     (remove nil (list (surface-section-body node))))
    ((surface-combination-p node)
     (loop for key in (surface-combination-keys node)
           when (surface-binding-p key)
             collect (surface-binding-value key)
           when (surface-pattern-binding-p key)
             collect (surface-pattern-binding-value key)))
    ((surface-record-update-p node)
     (cons (surface-record-update-base node)
           (loop for binding in (surface-record-update-updates node)
                 when (surface-binding-p binding)
                   collect (surface-binding-value binding))))
    (t nil)))

(defun lsp-walk-program-expression-roots (program function)
  (labels ((walk-item (item)
             (cond
               ((surface-binding-p item)
                (funcall function (surface-binding-value item)))
               ((surface-pattern-binding-p item)
                (funcall function (surface-pattern-binding-value item)))
               ((surface-mutual-p item)
                (dolist (child (surface-mutual-items item))
                  (walk-item child)))
               ((surface-impl-p item)
                (funcall function (surface-impl-body item)))
               ((surface-instance-binding-p item)
                (funcall function (surface-instance-binding-implementation item)))
               (t nil))))
    (when program
      (dolist (item (surface-program-items program))
        (walk-item item)))))

(defun lsp-expression-index (program)
  (let ((nodes nil)
        (parents (make-hash-table :test #'eq)))
    (labels ((walk (node parent)
               (when (and node (lsp-expression-node-p node))
                 (setf (gethash node parents) parent)
                 (push node nodes)
                 (dolist (child (lsp-expression-child-nodes node))
                   (walk child node)))))
      (lsp-walk-program-expression-roots
       program (lambda (root) (walk root nil))))
    (values (nreverse nodes) parents)))

(defun lsp-span-char-length (source span)
  (when span
    (- (lsp-span-end-index source span)
       (lsp-span-start-index source span))))

(defun lsp-node-contains-indices-p (node source start-index end-index)
  (let ((span (surface-span node)))
    (and span
         (<= (lsp-span-start-index source span) start-index)
         (<= end-index (lsp-span-end-index source span)))))

(defun lsp-selection-index-range
    (source start-line start-character end-line end-character)
  (let ((start-index
          (lsp-position-to-char-index source start-line start-character))
        (end-index
          (lsp-position-to-char-index source end-line end-character)))
    (values (min start-index end-index)
            (max start-index end-index))))

(defun lsp-smallest-expression-containing-range
    (nodes source start-index end-index)
  (let ((best nil)
        (best-size nil))
    (dolist (node nodes)
      (when (lsp-node-contains-indices-p
             node source start-index end-index)
        (let ((size (lsp-span-char-length source (surface-span node))))
          (when (or (null best) (< size best-size))
            (setf best node
                  best-size size)))))
    best))

(defun lsp-occurrence-at-exact-span (analysis span)
  (let ((semantic-info (analysis-result-semantic-info analysis)))
    (when (and semantic-info span)
      (find-if (lambda (occurrence)
                 (lsp-span-equal-p
                  (semantic-occurrence-span occurrence) span))
               (semantic-info-occurrences semantic-info)))))

(defun lsp-span-source-text-safe (source span)
  (when span
    (handler-case (lsp-span-source-text source span)
      (error () nil))))

(defun lsp-type-expression-needs-parens-p (node)
  (or (surface-function-type-p node)
      (surface-multiplicity-p node)
      (surface-total-p node)
      (surface-newtype-p node)))

(defun lsp-atomic-value-node-p (node)
  (or (surface-variable-p node)
      (surface-literal-p node)
      (surface-application-p node)
      (surface-implicit-application-p node)
      (surface-projection-p node)
      (surface-sequence-p node)
      (surface-combination-p node)
      (surface-record-update-p node)))

(defun lsp-value-text-for-inline (source node)
  (let ((text (lsp-span-source-text-safe source (surface-span node))))
    (if (and text (not (lsp-atomic-value-node-p node)))
        (format nil "(~A)" text)
        text)))

(defun lsp-local-usage-occurrences
    (analysis name declaration-span definition-span)
  (let ((semantic-info (analysis-result-semantic-info analysis))
        (result nil))
    (when semantic-info
      (dolist (occurrence (semantic-info-occurrences semantic-info))
        (when (and (eq (semantic-occurrence-target-kind occurrence) :local)
                   (string= (semantic-occurrence-name occurrence) name)
                   (integerp (semantic-occurrence-target-id occurrence))
                   (semantic-occurrence-definition-span occurrence)
                   (lsp-span-equal-p
                    (semantic-occurrence-definition-span occurrence)
                    definition-span)
                   (not (lsp-span-equal-p
                         (semantic-occurrence-span occurrence)
                         declaration-span)))
          (push occurrence result))))
    (nreverse result)))

(defun lsp-occurrences-inside-span (analysis span)
  (let ((semantic-info (analysis-result-semantic-info analysis))
        (result nil))
    (when (and semantic-info span)
      (dolist (occurrence (semantic-info-occurrences semantic-info))
        (when (span-contained-p (semantic-occurrence-span occurrence) span)
          (push occurrence result))))
    (nreverse result)))

(defun lsp-occurrence-free-names-in-span (analysis span)
  (let ((names nil))
    (dolist (occurrence (lsp-occurrences-inside-span analysis span))
      (let ((target-kind (semantic-occurrence-target-kind occurrence))
            (name (semantic-occurrence-name occurrence)))
        (when (and (stringp name)
                   (member target-kind
                           '(:local :global :oracle :method
                             :constructor :type :field))
                   (not (and (semantic-occurrence-definition-span occurrence)
                             (span-contained-p
                              (semantic-occurrence-definition-span occurrence)
                              span))))
          (pushnew name names :test #'string=))))
    names))

(defun lsp-declaration-occurrence-in-body-p
    (analysis body-span before-index source name)
  (some
   (lambda (occurrence)
     (let ((details (semantic-occurrence-details occurrence))
           (occurrence-span (semantic-occurrence-span occurrence)))
       (and (string= (semantic-occurrence-name occurrence) name)
            (eq (semantic-occurrence-target-kind occurrence) :local)
            (listp details)
            (or (getf details :parameter-p)
                (getf details :local-binding-p))
            (span-contained-p occurrence-span body-span)
            (< (lsp-span-start-index source occurrence-span)
               before-index))))
   (let ((semantic-info (analysis-result-semantic-info analysis)))
     (when semantic-info
       (semantic-info-occurrences semantic-info)))))

(defun lsp-usage-path-strict-p (body usage-span)
  (labels ((strict (node)
             (when node
               (cond
                 ((lsp-span-equal-p (surface-span node) usage-span)
                  t)
                 ((not (span-contained-p usage-span (surface-span node)))
                  nil)
                 ((or (surface-application-p node)
                      (surface-implicit-application-p node)
                      (surface-projection-p node)
                      (surface-prefix-p node)
                      (surface-infix-p node)
                      (surface-as-p node)
                      (surface-sequence-p node)
                      (surface-combination-p node)
                      (surface-record-update-p node)
                      (surface-rewrite-block-p node))
                  (some #'strict
                        (lsp-expression-child-nodes node)))
                 (t nil)))))
    (strict body)))

(defun lsp-value-capture-safe-p
    (analysis source value-span body-span usage-span)
  (let ((free-names
          (lsp-occurrence-free-names-in-span analysis value-span))
        (usage-start
          (lsp-span-start-index source usage-span)))
    (every
     (lambda (name)
       (not (lsp-declaration-occurrence-in-body-p
             analysis body-span usage-start source name)))
     free-names)))

(defun lsp-collect-expression-nodes-from-analysis (analysis)
  (let ((program (analysis-result-surface analysis)))
    (when program
      (multiple-value-bind (nodes parents)
          (lsp-expression-index program)
        (declare (ignore parents))
        nodes))))

(defun lsp-annotate-parameter-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((nodes (lsp-collect-expression-nodes-from-analysis analysis))
        (module-name (analysis-result-module-name analysis))
        (specs nil))
    (dolist (node nodes)
      (when (surface-lambda-p node)
        (dolist (parameter (surface-lambda-parameters node))
          (let ((pattern (surface-pattern-parameter-pattern parameter))
                (annotation (surface-pattern-parameter-annotation parameter)))
            (when (and (surface-variable-pattern-p pattern)
                       (null annotation)
                       (lsp-span-overlaps-range-p
                        source (surface-variable-pattern-span pattern)
                        start-line start-character end-line end-character))
              (let* ((span (surface-variable-pattern-span pattern))
                     (occurrence (lsp-occurrence-at-exact-span analysis span))
                     (type-text
                       (lsp-format-occurrence-type occurrence module-name))
                     (type-text (and type-text
                                     (lsp-inlay-single-line type-text))))
                (when (and type-text (plusp (length type-text)))
                  (push
                   (lsp-action-specs-for-insertion
                    (format nil "Annotate parameter ~S"
                            (surface-variable-pattern-name pattern))
                    "refactor" uri source span
                    (format nil ": ~A" type-text))
                   specs))))))))
    (nreverse specs)))

(defun lsp-top-level-item-names (program)
  (let ((names nil))
    (when program
      (dolist (item (lsp-flattened-program-items program))
        (cond
          ((surface-binding-p item)
           (pushnew (surface-binding-name item) names :test #'string=))
          ((surface-signature-p item)
           (pushnew (surface-signature-name item) names :test #'string=))
          ((surface-oracle-p item)
           (pushnew (surface-oracle-name item) names :test #'string=)))))
    names))

(defun lsp-add-signature-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let* ((program (analysis-result-surface analysis))
         (items (when program (lsp-flattened-program-items program)))
         (module-name (analysis-result-module-name analysis))
         (semantic-info (analysis-result-semantic-info analysis))
         (definitions (when semantic-info
                        (semantic-info-definitions semantic-info)))
         (existing-names
           (let ((names nil))
             (dolist (item items)
               (cond
                 ((surface-signature-p item)
                  (pushnew (surface-signature-name item)
                           names :test #'string=))
                 ((and (surface-binding-p item)
                       (surface-binding-annotation item))
                  (pushnew (surface-binding-name item)
                           names :test #'string=))))
             names))
         (specs nil))
    (dolist (item items)
      (when (and (surface-binding-p item)
                 (null (surface-binding-annotation item))
                 (not (member (surface-binding-name item)
                              existing-names :test #'string=))
                 (lsp-span-overlaps-range-p
                  source (surface-span item)
                  start-line start-character end-line end-character))
        (let* ((name (surface-binding-name item))
               (definition
                 (find-if
                  (lambda (candidate)
                    (and (string= (semantic-definition-name candidate) name)
                         (lsp-span-equal-p
                          (semantic-definition-span candidate)
                          (surface-span item))
                         (member (semantic-definition-kind candidate)
                                 '(:alias :function
                                   :recursive-function :oracle))))
                  definitions))
               (signature (and definition
                               (semantic-definition-signature definition)))
               (signature-text
                 (and signature
                      (lsp-format-core-signature
                       signature module-name)))
               (signature-text
                 (and signature-text
                      (lsp-inlay-single-line signature-text))))
          (when (and signature-text
                     (plusp (length signature-text)))
            (let* ((span (surface-span item))
                   (line-start
                     (source-line-start-index
                      source (span-start-line span))))
              (when line-start
                (push
                 (lsp-action-spec
                  (format nil "Add type signature for ~S" name)
                  "refactor" uri
                  (list
                   (cons (lsp-zero-span-at-index source line-start)
                         (format nil "~A: ~A~%" name signature-text))))
                 specs)))))))
    (nreverse specs)))

(defun lsp-choice-constructor-specs-for-type (type)
  (let ((value
          (handler-case (force-semantic-value type)
            (error () nil))))
    (when value
      (let ((value (unwrap-semantic-newtype
                    (unwrap-semantic-multiplicity value))))
        (when (sem-choice-type-p value)
          (sem-choice-constructor-specs value))))))

(defun lsp-parameter-occurrence-used-in-span-p
    (analysis parameter-occurrence span)
  (let ((semantic-info (analysis-result-semantic-info analysis)))
    (when semantic-info
      (some
       (lambda (occurrence)
         (and (eq (semantic-occurrence-target-kind occurrence) :local)
              (integerp (semantic-occurrence-target-id occurrence))
              (string= (semantic-occurrence-name occurrence)
                       (semantic-occurrence-name parameter-occurrence))
              (semantic-occurrence-definition-span occurrence)
              (lsp-span-equal-p
               (semantic-occurrence-definition-span occurrence)
               (semantic-occurrence-definition-span
                parameter-occurrence))
              (span-contained-p
               (semantic-occurrence-span occurrence) span)))
       (semantic-info-occurrences semantic-info)))))

(defun lsp-case-split-pattern-text (spec)
  (let ((name (core-constructor-spec-name spec))
        (payload-count
          (length (core-constructor-spec-payload-types spec))))
    (if (zerop payload-count)
        (format nil "(@~A)" name)
        (format nil "(@~A(~{~A~^, ~}))"
                name
                (make-list payload-count :initial-element "_")))))

(defun lsp-case-split-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((nodes (lsp-collect-expression-nodes-from-analysis analysis))
        (specs nil))
    (dolist (node nodes)
      (when (and (surface-lambda-p node)
                 (null (surface-lambda-implicit-parameters node))
                 (null (surface-lambda-implicit-constraints node))
                 (null (surface-lambda-result-annotation node))
                 (= 1 (length (surface-lambda-parameters node))))
        (let* ((parameter (first (surface-lambda-parameters node)))
               (pattern (surface-pattern-parameter-pattern parameter)))
          (when (and (surface-variable-pattern-p pattern)
                     (lsp-span-overlaps-range-p
                      source (surface-variable-pattern-span pattern)
                      start-line start-character
                      end-line end-character))
            (let* ((occurrence
                     (lsp-occurrence-at-exact-span
                      analysis (surface-variable-pattern-span pattern)))
                   (constructor-specs
                     (and occurrence
                          (semantic-occurrence-type occurrence)
                          (lsp-choice-constructor-specs-for-type
                           (semantic-occurrence-type occurrence)))))
              (when constructor-specs
                (let* ((body (surface-lambda-body node))
                       (body-span (surface-span body))
                       (used-p
                         (lsp-parameter-occurrence-used-in-span-p
                          analysis occurrence body-span))
                       (body-text
                         (if used-p
                             "?"
                             (or (lsp-span-source-text-safe source body-span)
                                 "?")))
                       (patterns
                         (mapcar #'lsp-case-split-pattern-text
                                 constructor-specs))
                       (text
                         (with-output-to-string (out)
                           (loop for branch-pattern in patterns
                                 for index from 0
                                 do (when (plusp index)
                                      (write-string "<| " out))
                                    (format out "~A => ~A"
                                            branch-pattern body-text)
                                    (unless (= index
                                               (1- (length patterns)))
                                      (terpri out))))))
                  (push
                   (lsp-action-spec
                    (format nil "Case split on ~S"
                            (surface-variable-pattern-name pattern))
                    "refactor" uri
                    (list (cons (surface-span node) text)))
                   specs))))))))
    (nreverse specs)))

(defun lsp-extract-let-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((program (analysis-result-surface analysis)))
    (when program
      (multiple-value-bind (start-index end-index)
          (lsp-selection-index-range
           source start-line start-character end-line end-character)
        (multiple-value-bind (nodes parents)
            (lsp-expression-index program)
          (let* ((candidate
                   (lsp-smallest-expression-containing-range
                    nodes source start-index end-index))
                 (parent (and candidate (gethash candidate parents))))
            (when (and parent
                       (not (or (surface-lambda-p parent)
                                (surface-let-p parent)
                                (surface-where-p parent)
                                (surface-branches-p parent)
                                (surface-match-p parent)
                                (surface-combination-p parent)
                                (surface-record-update-p parent))))
              (let* ((name (lsp-unique-local-name analysis "extracted"))
                     (source-span (surface-span candidate))
                     (candidate-text
                       (lsp-span-source-text-safe source source-span))
                     (candidate-start
                       (lsp-span-start-index source source-span))
                     (candidate-end
                       (lsp-span-end-index source source-span))
                     (parent-span (surface-span parent))
                     (parent-start
                       (lsp-span-start-index source parent-span))
                     (parent-end
                       (lsp-span-end-index source parent-span))
                     (parent-text
                       (format nil "~A~A~A"
                               (subseq source parent-start candidate-start)
                               name
                               (subseq source candidate-end parent-end)))
                     (let-text
                       (format nil "(let ~A = ~A in ~A)"
                               name candidate-text parent-text))
                     (where-text
                       (format nil "(~A where { ~A = ~A })"
                               parent-text name candidate-text)))
                (list
                 (lsp-action-spec
                  "Extract expression to let binding"
                  "refactor.extract" uri
                  (list (cons parent-span let-text)))
                 (lsp-action-spec
                  "Extract expression to where binding"
                  "refactor.extract" uri
                  (list (cons parent-span where-text))))))))))))

(defun lsp-inline-binding-spec
    (analysis source uri name name-span declaration-span definition-span
     value body replace-span)
  (let* ((declaration (lsp-occurrence-at-exact-span analysis name-span))
         (usages
           (and declaration definition-span
                (lsp-local-usage-occurrences
                 analysis name declaration-span definition-span)))
         (body-span (surface-span body))
         (usages
           (remove-if-not
            (lambda (occurrence)
              (span-contained-p (semantic-occurrence-span occurrence)
                                body-span))
            usages)))
    (when (and declaration definition-span
               (= 1 (length usages))
               (lsp-usage-path-strict-p
                body (semantic-occurrence-span (first usages)))
               (lsp-value-capture-safe-p
                analysis source (surface-span value) body-span
                (semantic-occurrence-span (first usages))))
      (let* ((usage-span (semantic-occurrence-span (first usages)))
             (value-text (lsp-value-text-for-inline source value))
             (body-start (lsp-span-start-index source body-span))
             (body-end (lsp-span-end-index source body-span))
             (usage-start (lsp-span-start-index source usage-span))
             (usage-end (lsp-span-end-index source usage-span))
             (new-body
               (format nil "~A~A~A"
                       (subseq source body-start usage-start)
                       value-text
                       (subseq source usage-end body-end))))
        (list
         (lsp-action-spec
          (format nil "Inline binding ~S" name)
          "refactor.inline" uri
          (list (cons replace-span new-body))))))))

(defun lsp-inline-let-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((specs nil))
    (dolist (node (lsp-collect-expression-nodes-from-analysis analysis))
      (cond
        ((and (surface-let-p node)
              (null (surface-let-else-branch node))
              (surface-variable-pattern-p (surface-let-pattern node)))
         (let* ((pattern (surface-let-pattern node))
                (pattern-span (surface-variable-pattern-span pattern)))
           (when (lsp-span-overlaps-range-p
                  source pattern-span
                  start-line start-character end-line end-character)
             (let ((spec
                     (lsp-inline-binding-spec
                      analysis source uri
                      (surface-variable-pattern-name pattern)
                      pattern-span pattern-span pattern-span
                      (surface-let-value node)
                      (surface-let-body node)
                      (surface-span node))))
               (when spec
                 (setf specs (append specs spec)))))))
        ((surface-where-p node)
         (when (eq (surface-where-kind node) :bindings)
           (let ((target (surface-where-target node)))
             (when (and (surface-combination-p target)
                        (= 1 (length (surface-combination-keys target)))
                        (surface-binding-p
                         (first (surface-combination-keys target))))
               (let* ((binding (first (surface-combination-keys target)))
                      (name (surface-binding-name binding))
                      (name-span (prefix-span (surface-span binding)
                                              (length name))))
                 (when (and (null (surface-binding-annotation binding))
                            (not (surface-binding-recursive-p binding))
                            (lsp-span-overlaps-range-p
                             source name-span
                             start-line start-character
                             end-line end-character))
                   (let ((spec
                           (lsp-inline-binding-spec
                            analysis source uri name name-span
                            name-span (surface-span binding)
                            (surface-binding-value binding)
                            (surface-where-body node)
                            (surface-span node))))
                     (when spec
                       (setf specs (append specs spec))))))))))))
    specs))

(defun lsp-unique-global-name (analysis base)
  (let ((used (make-hash-table :test #'equal)))
    (let ((semantic-info (analysis-result-semantic-info analysis)))
      (when semantic-info
        (dolist (occurrence (semantic-info-occurrences semantic-info))
          (let ((name (semantic-occurrence-name occurrence)))
            (when (stringp name)
              (setf (gethash name used) t))))
        (dolist (definition (semantic-info-definitions semantic-info))
          (let ((name (semantic-definition-name definition)))
            (when (stringp name)
              (setf (gethash name used) t))))))
    (dolist (name (lsp-top-level-item-names
                   (analysis-result-surface analysis)))
      (setf (gethash name used) t))
    (let ((index 0))
      (loop
        (let ((candidate
                (if (zerop index)
                    base
                    (format nil "~A~D" base index))))
          (unless (gethash candidate used)
            (return candidate))
          (incf index))))))

(defun lsp-lambda-free-local-p (analysis lambda-span)
  (let ((semantic-info (analysis-result-semantic-info analysis)))
    (when semantic-info
      (some
       (lambda (occurrence)
         (and (eq (semantic-occurrence-target-kind occurrence) :local)
              (semantic-occurrence-definition-span occurrence)
              (not (span-contained-p
                    (semantic-occurrence-definition-span occurrence)
                    lambda-span))
              (span-contained-p (semantic-occurrence-span occurrence)
                                lambda-span)))
       (semantic-info-occurrences semantic-info)))))

(defun lsp-extract-lambda-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((program (analysis-result-surface analysis)))
    (when program
      (multiple-value-bind (start-index end-index)
          (lsp-selection-index-range
           source start-line start-character end-line end-character)
        (let* ((nodes (lsp-collect-expression-nodes-from-analysis analysis))
               (items (surface-program-items program))
               (export-item
                 (find-if
                  (lambda (item)
                    (or (surface-export-p item)
                        (surface-export-impl-p item)))
                  items))
               (specs nil))
          (dolist (node nodes)
            (when (and (surface-lambda-p node)
                       (>= (length (surface-lambda-parameters node)) 1)
                       (null (surface-lambda-implicit-parameters node))
                       (null (surface-lambda-implicit-constraints node))
                       (null (surface-lambda-result-annotation node))
                       (lsp-node-contains-indices-p
                        node source start-index end-index))
              (let ((parameters (surface-lambda-parameters node)))
                (when (and
                       (every
                        (lambda (parameter)
                          (and (surface-variable-pattern-p
                                (surface-pattern-parameter-pattern
                                 parameter))
                               (surface-pattern-parameter-annotation
                                parameter)))
                        parameters)
                       (not (lsp-lambda-free-local-p
                             analysis (surface-span node))))
                  (let* ((name
                           (lsp-unique-global-name analysis "extracted"))
                         (lambda-text
                           (lsp-span-source-text-safe
                            source (surface-span node)))
                         (insert-index
                           (if export-item
                               (or (source-line-start-index
                                    source
                                    (span-start-line
                                     (surface-span export-item)))
                                   0)
                               (length source)))
                         (prefix
                           (if export-item
                               ""
                               (if (and (plusp (length source))
                                        (not (char= (char source (1- (length source)))
                                                    #\NewLine)))
                                   (string #\NewLine)
                                   "")))
                         (insert-text
                           (format nil "~A~A = ~A~%~%"
                                   prefix name lambda-text)))
                    (push
                     (lsp-action-spec
                      (format nil "Extract lambda to top-level function ~S"
                              name)
                      "refactor.extract" uri
                      (list
                       (cons (lsp-zero-span-at-index
                              source insert-index)
                             insert-text)
                       (cons (surface-span node) name)))
                     specs))))))
          (nreverse specs))))))

(defun lsp-pipe-needs-parens-p (parent)
  (and parent
       (or (surface-application-p parent)
           (surface-implicit-application-p parent)
           (surface-infix-p parent)
           (surface-prefix-p parent)
           (surface-projection-p parent)
           (surface-as-p parent)
           (surface-section-p parent)
           (surface-combination-p parent)
           (surface-record-update-p parent))))

(defun lsp-pipeline-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((program (analysis-result-surface analysis)))
    (when program
      (multiple-value-bind (nodes parents)
          (lsp-expression-index program)
        (let ((specs nil))
          (dolist (node nodes)
            (when (lsp-span-overlaps-range-p
                   source (surface-span node)
                   start-line start-character end-line end-character)
              (cond
                ((and (surface-infix-p node)
                      (string= (surface-infix-operator node) "|>"))
                 (let* ((left (surface-infix-left node))
                        (right (surface-infix-right node))
                        (left-text
                          (lsp-span-source-text-safe
                           source (surface-span left)))
                        (right-text
                          (lsp-span-source-text-safe
                           source (surface-span right)))
                        (function-text
                          (if (or (surface-variable-p right)
                                  (surface-application-p right)
                                  (surface-implicit-application-p right)
                                  (surface-projection-p right))
                              right-text
                              (format nil "(~A)" right-text)))
                        (text
                          (format nil "~A(~A)"
                                  function-text left-text)))
                   (push
                    (lsp-action-spec
                     "Convert pipeline to curried application"
                     "refactor.rewrite" uri
                     (list (cons (surface-span node) text)))
                    specs)))
                ((and (surface-application-p node)
                      (= 1 (length (surface-application-arguments node)))
                      (surface-application-p
                       (surface-application-function node)))
                 (let* ((function (surface-application-function node))
                        (argument (first
                                   (surface-application-arguments node)))
                        (argument-text
                          (lsp-span-source-text-safe
                           source (surface-span argument)))
                        (function-text
                          (lsp-span-source-text-safe
                           source (surface-span function)))
                        (parent (gethash node parents))
                        (text
                          (if (lsp-pipe-needs-parens-p parent)
                              (format nil "(~A |> ~A)"
                                      argument-text function-text)
                              (format nil "~A |> ~A"
                                      argument-text function-text))))
                   (push
                    (lsp-action-spec
                     "Convert curried application to pipeline"
                     "refactor.rewrite" uri
                     (list (cons (surface-span node) text)))
                    specs))))))
          (nreverse specs))))))

(defun lsp-newtype-helper-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let* ((program (analysis-result-surface analysis))
         (items (when program (lsp-flattened-program-items program)))
         (existing-names (lsp-top-level-item-names program))
         (semantic-info (analysis-result-semantic-info analysis))
         (definitions (when semantic-info
                        (semantic-info-definitions semantic-info)))
         (specs nil))
    (dolist (item items)
      (when (and (surface-binding-p item)
                 (surface-newtype-p (surface-binding-value item))
                 (null (surface-binding-annotation item))
                 (lsp-span-overlaps-range-p
                  source (surface-span item)
                  start-line start-character end-line end-character))
        (let* ((name (surface-binding-name item))
               (newtype (surface-binding-value item))
               (underlying (surface-newtype-type newtype))
               (underlying-text
                 (lsp-span-source-text-safe
                  source (surface-span underlying)))
               (wrap-name (format nil "wrap~A" name))
               (unwrap-name (format nil "unwrap~A" name))
               (collision
                 (or (member wrap-name existing-names :test #'string=)
                     (member unwrap-name existing-names :test #'string=)
                     (some (lambda (definition)
                             (member
                              (semantic-definition-name definition)
                              (list wrap-name unwrap-name)
                              :test #'string=))
                           definitions))))
          (when (and underlying-text (not collision))
            (let ((wrap-type-name
                    (if (lsp-type-expression-needs-parens-p underlying)
                        (format nil "(~A)" underlying-text)
                        underlying-text))
                  (unwrap-result-type
                    (if (lsp-type-expression-needs-parens-p underlying)
                        (format nil "(~A)" underlying-text)
                        underlying-text)))
              (let* ((text
                       (with-output-to-string (out)
                         (format out "~%~%~A: ~A -> ~A = value => value as ~A~%~A: ~A -> ~A = value => value as ~A"
                                 wrap-name wrap-type-name name name
                                 unwrap-name name unwrap-result-type
                                 unwrap-result-type)))
                     (insert-index
                       (lsp-span-end-index
                        source (surface-span item))))
                (push
                 (lsp-action-spec
                  (format nil "Generate newtype helpers for ~A" name)
                  "refactor" uri
                  (list (cons (lsp-zero-span-at-index
                               source insert-index)
                              text)))
                 specs)))))))
    (nreverse specs)))

;;; Source actions

(defun lsp-whitespace-string-p (string)
  (every (lambda (character)
           (member character '(#\Space #\Tab #\NewLine #\Return)))
         string))

(defun lsp-module-interface-simple-p (interface)
  (and interface
       (null (module-interface-instances interface))
       (null (module-interface-interfaces interface))
       (null (module-interface-unique-constructors interface))
       (null (module-interface-ensures-contracts interface))))

(defun lsp-import-unused-p (index module-name interface analysis)
  (let ((semantic-info (analysis-result-semantic-info analysis))
        (used-ids (make-hash-table :test #'equal))
        (used-names (make-hash-table :test #'equal))
        (other-export-names (make-hash-table :test #'equal)))
    (when semantic-info
      (dolist (occurrence (semantic-info-occurrences semantic-info))
        (let ((id (semantic-occurrence-target-id occurrence))
              (name (semantic-occurrence-name occurrence))
              (kind (semantic-occurrence-target-kind occurrence)))
          (when (and (stringp id) (plusp (length id)))
            (setf (gethash id used-ids) t))
          (when (and (stringp name)
                     (member kind
                             '(:global :type :oracle :method
                               :constructor :field)))
            (setf (gethash name used-names) t)))))
    (when index
      (maphash
       (lambda (name info)
         (when (and (not (string= name module-name))
                    (not (string= name "std")))
           (let ((other-interface
                   (workspace-module-info-interface info)))
             (when other-interface
               (dolist (export (module-interface-exports other-interface))
                 (when (stringp (car export))
                   (setf (gethash (car export)
                                  other-export-names)
                         t)))))))
       (lsp-workspace-index-modules index)))
    (let ((exports (module-interface-exports interface)))
      (and (not (some (lambda (export)
                        (let ((name (car export))
                              (id (cdr export)))
                          (or (and (stringp id)
                                   (gethash id used-ids))
                              (and (stringp name)
                                   (gethash name used-names))
                              (and (stringp name)
                                   (gethash name other-export-names)))))
                      exports))
           t))))

(defun lsp-organize-imports-action-spec
    (server document analysis source uri)
  (declare (ignore document))
  (let* ((program (analysis-result-surface analysis))
         (items (when program (surface-program-items program)))
         (imports (remove-if-not #'surface-import-p items))
         (index (lsp-server-workspace server)))
    (when (and imports items)
      (let* ((first-import (first imports))
             (last-import (car (last imports)))
             (first-index (position first-import items :test #'eq))
             (last-index (position last-import items :test #'eq))
             (block-items (subseq items first-index (1+ last-index)))
             (block-ok
               (and (every #'surface-import-p block-items)
                    (loop for left in block-items
                          for right in (cdr block-items)
                          for left-end = (lsp-span-end-index
                                          source (surface-span left))
                          for right-start = (lsp-span-start-index
                                            source (surface-span right))
                          always (and left-end right-start
                                      (<= left-end right-start)
                                      (lsp-whitespace-string-p
                                       (subseq source
                                               left-end right-start)))))))
        (when block-ok
          (let ((seen (make-hash-table :test #'equal))
                (kept nil)
                (changed-p nil))
            (dolist (import imports)
              (let* ((path (surface-import-path import))
                     (duplicate (gethash path seen))
                     (module-info
                       (and index
                            (gethash path
                                     (lsp-workspace-index-modules index))))
                     (interface
                       (and module-info
                            (workspace-module-info-interface module-info)))
                     (unused
                       (and module-info
                            (lsp-module-interface-simple-p interface)
                            (lsp-import-unused-p
                             index path interface analysis))))
                (unless duplicate
                  (setf (gethash path seen) t))
                (cond
                  (duplicate
                   (setf changed-p t))
                  (unused
                   (setf changed-p t))
                  (t
                   (push path kept)))))
            (setf kept (nreverse kept))
            (let* ((sorted
                     (sort (copy-list kept) #'string<))
                   (sorted-changed-p
                     (not (equal sorted kept))))
              (when (or changed-p sorted-changed-p)
                (let* ((first-span (surface-span first-import))
                       (last-span (surface-span last-import))
                       (block-span
                         (make-span
                          :start-line (span-start-line first-span)
                          :start-column (span-start-column first-span)
                          :end-line (span-end-line last-span)
                          :end-column (span-end-column last-span)))
                       (new-text
                         (with-output-to-string (out)
                           (loop for path in sorted
                                 for position from 0
                                 do (when (plusp position)
                                      (terpri out))
                                    (format out "import(~S)" path)))))
                  (lsp-action-spec
                   "Organize imports"
                   "source.organizeImports" uri
                   (list (cons block-span new-text))))))))))))

(defun lsp-fix-all-action-spec
    (server document analysis source uri)
  (let ((edits nil))
    (dolist (diagnostic
             (lsp-analysis-diagnostics-for-document analysis document))
      (dolist (spec (lsp-quickfix-specs-for-diagnostic
                     server document analysis source uri diagnostic))
        (dolist (edit (getf spec :edits))
          (setf edits (append edits (list edit))))))
    (let* ((scored
             (loop for edit in edits
                   for index from 0
                   collect (list (lsp-span-start-index source (car edit))
                                 (lsp-span-end-index source (car edit))
                                 index
                                 edit)))
           (sorted
             (sort scored
                   (lambda (left right)
                     (cond
                       ((/= (first left) (first right))
                        (< (first left) (first right)))
                       ((/= (second left) (second right))
                        (< (second left) (second right)))
                       (t
                        (< (third left) (third right)))))))
           (accepted nil)
           (last-start nil)
           (last-end nil))
      (dolist (entry sorted)
        (let ((start (first entry))
              (end (second entry))
              (edit (fourth entry)))
          (when (and start end
                     (or (null last-end)
                         (not (or (< start last-end)
                                  (and (= start last-end)
                                       (or (= last-start last-end)
                                           (= start end)))))))
            (push edit accepted)
            (setf last-start start
                  last-end end))))
      (setf accepted (nreverse accepted))
      (when accepted
        (lsp-action-spec
         "Fix all quick fixes"
         "source.fixAll" uri
         accepted)))))

(defun lsp-source-action-specs (server document analysis source uri)
  (remove-if
   #'null
   (list
    (lsp-organize-imports-action-spec
     server document analysis source uri)
    (lsp-fix-all-action-spec
     server document analysis source uri))))

(defun lsp-diagnostic-definition-name (diagnostic)
  (let ((id (getf (diagnostic-details diagnostic) :id)))
    (when (stringp id)
      (let ((colon (position #\: id :from-end t)))
        (if colon (subseq id (1+ colon)) id)))))

(defun lsp-missing-total-quickfix-specs
    (analysis source uri diagnostic)
  (let* ((name (lsp-diagnostic-definition-name diagnostic))
         (program (analysis-result-surface analysis)))
    (when (and name program (surface-program-p program))
      (flet ((item-annotation (item)
               (cond
                 ((surface-signature-p item)
                  (when (string= name (surface-signature-name item))
                    (surface-signature-annotation item)))
                 ((surface-binding-p item)
                  (when (string= name (surface-binding-name item))
                    (surface-binding-annotation item)))
                 (t nil))))
        (let ((annotation
                (some #'item-annotation
                      (lsp-flattened-program-items program))))
          (when (and annotation
                     (not (surface-total-p annotation))
                     (surface-span annotation))
            (let* ((span (surface-span annotation))
                   (start (lsp-span-start-index source span))
                   (end (lsp-span-end-index source span))
                   (text (subseq source start end)))
              (list
               (lsp-action-spec
                (format nil "Annotate ~S as total" name)
                "quickfix" uri
                (list (cons span
                            (format nil "total (~A)" text)))
                :diagnostic diagnostic)))))))))

(defun lsp-quickfix-specs-for-diagnostic
    (server document analysis source uri diagnostic)
  (case (diagnostic-code diagnostic)
    (:unknown-name
     (lsp-unknown-name-quickfix-specs
      server document analysis source uri diagnostic))
    (:missing-definition
     (lsp-missing-definition-quickfix-specs
      analysis source uri diagnostic))
    (:non-exhaustive-pattern
     (lsp-non-exhaustive-quickfix-specs
      analysis source uri diagnostic))
    (:missing-method
     (lsp-missing-method-quickfix-specs
      analysis source uri diagnostic))
    (:record-field-mismatch
     (lsp-record-field-quickfix-specs
      analysis source uri diagnostic))
    (:module-not-found
     (lsp-module-path-quickfix-specs
      document analysis source uri diagnostic))
    (:typed-hole
     (lsp-typed-hole-quickfix-specs
      analysis source uri diagnostic))
    (:non-total-in-type
     (lsp-missing-total-quickfix-specs
      analysis source uri diagnostic))
    (otherwise nil)))

(defun lsp-collect-quickfix-specs
    (server document analysis source uri only start-line start-character
     end-line end-character)
  (when (lsp-code-action-kind-allowed-p "quickfix" only)
    (let ((specs nil))
      (dolist (diagnostic
               (lsp-analysis-diagnostics-for-document analysis document))
        (when (lsp-span-overlaps-range-p
               source (diagnostic-span diagnostic)
               start-line start-character end-line end-character)
          (dolist (spec (lsp-quickfix-specs-for-diagnostic
                         server document analysis source uri diagnostic))
            (when (lsp-code-action-kind-allowed-p
                   (getf spec :kind) only)
              (push spec specs)))))
      (nreverse specs))))

(defun lsp-code-actions-result (server params)
  (let* ((text-document (and (json-object-p params)
                             (json-object-get params "textDocument")))
         (uri (and (json-object-p text-document)
                   (json-object-get text-document "uri")))
         (document (and (stringp uri)
                        (lsp-document-lookup server uri))))
    (if (null document)
        (make-json-array :items nil)
        (multiple-value-bind
              (start-line start-character end-line end-character valid-p)
            (lsp-request-range params)
          (if (not valid-p)
              (make-json-array :items nil)
              (let* ((source (lsp-document-text document))
                     (analysis
                       (or (gethash uri (lsp-server-analyses server))
                           (lsp-analyze-document server document)))
                     (only (lsp-code-action-only-kinds params))
                     (specs
                       (remove-if-not
                        (lambda (spec)
                          (lsp-code-action-kind-allowed-p
                           (getf spec :kind) only))
                        (append
                         (lsp-collect-quickfix-specs
                          server document analysis source uri only
                          start-line start-character end-line end-character)
                         (lsp-merge-as-refactor-specs
                          analysis source uri only
                          start-line start-character
                          end-line end-character)
                         (lsp-annotate-parameter-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-add-signature-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-case-split-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-extract-let-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-inline-let-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-extract-lambda-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-pipeline-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-newtype-helper-refactor-specs
                          analysis source uri
                          start-line start-character
                          end-line end-character)
                         (lsp-source-action-specs
                          server document analysis source uri)))))
                (make-json-array
                 :items
                 (mapcar (lambda (spec)
                           (lsp-action-spec->json
                            spec source (lsp-document-module-name document)))
                         specs))))))))

(defun lsp-occurrence-span-key (span)
  (when span
    (list (span-start-line span) (span-start-column span)
          (span-end-line span) (span-end-column span))))

(defun lsp-workspace-entry-type-level-p (entry)
  (let ((signature (lsp-workspace-entry-signature entry)))
    (or (core-universe-p signature)
        (and (core-pi-group-p signature)
             (core-type-level-result-p signature)))))

(defun lsp-workspace-entry-token-type-index (entry)
  (cond
    ((null entry)
     (lsp-token-type-index "variable"))
    ((eq (lsp-workspace-entry-kind entry) :constructor)
     (lsp-token-type-index "constructor"))
    ((lsp-workspace-entry-type-level-p entry)
     (lsp-token-type-index "type"))
    ((and (core-pi-group-p (lsp-workspace-entry-signature entry))
          (not (lsp-workspace-entry-type-level-p entry)))
     (lsp-token-type-index "function"))
    (t
     (case (lsp-workspace-entry-kind entry)
       ((:inductive :nominal :choice :record-type :builtin-type)
        (lsp-token-type-index "type"))
       (:interface (lsp-token-type-index "interface"))
       (:method (lsp-token-type-index "method"))
       ((:function :recursive-function :oracle)
        (lsp-token-type-index "function"))
       (otherwise (lsp-token-type-index "variable"))))))

(defun lsp-occurrence-semantic-token-type
    (server occurrence &optional local-declaration-kinds)
  (let* ((kind (semantic-occurrence-target-kind occurrence))
         (target-id (semantic-occurrence-target-id occurrence))
         (details (semantic-occurrence-details occurrence))
         (local-parameter-p
           (and (eq kind :local)
                local-declaration-kinds
                (eq (gethash
                     (lsp-occurrence-span-key
                      (semantic-occurrence-definition-span occurrence))
                     local-declaration-kinds)
                    :parameter))))
    (cond
      ((and (listp details) (getf details :parameter-p))
       (lsp-token-type-index "parameter"))
      (local-parameter-p
       (lsp-token-type-index "parameter"))
      (t
       (case kind
         (:local (lsp-token-type-index "variable"))
         (:field (lsp-token-type-index "property"))
         (:constructor (lsp-token-type-index "constructor"))
         (:method (lsp-token-type-index "method"))
         (:type (lsp-token-type-index "type"))
         (:oracle (lsp-token-type-index "function"))
         (:global
          (let* ((index (lsp-server-workspace server))
                 (entry
                   (and (stringp target-id)
                        (first (lsp-workspace-entries-for-id
                                index target-id)))))
            (lsp-workspace-entry-token-type-index entry)))
         (otherwise (lsp-token-type-index "variable")))))))

(defun lsp-workspace-token-type-index (server name)
  (let* ((index (lsp-server-workspace server))
         (entries (and index
                       (lsp-resolve-workspace-entries index name)))
         (entry (first entries)))
    (lsp-workspace-entry-token-type-index entry)))

(defun lsp-char-column-to-utf16 (source line column)
  (let ((line-start (source-line-start-index source line)))
    (if line-start
        (utf16-substring-width source line-start
                               (+ line-start (max 0 (1- column))))
        (max 0 (1- column)))))

(defun lsp-semantic-tokens-result (server params)
  (let* ((text-document
           (and (json-object-p params)
                (json-object-get params "textDocument")))
         (uri (and (json-object-p text-document)
                   (json-object-get text-document "uri")))
         (document (and (stringp uri)
                        (lsp-document-lookup server uri))))
    (if (null document)
        (lsp-json-object "data" (make-json-array :items nil))
        (let* ((source (lsp-document-text document))
               (analysis
                 (or (gethash uri (lsp-server-analyses server))
                     (lsp-analyze-document server document)))
               (semantic-info (analysis-result-semantic-info analysis))
               (occurrences (when semantic-info
                              (semantic-info-occurrences semantic-info)))
               (occurrence-map (make-hash-table :test #'equal))
               (local-declaration-kinds (make-hash-table :test #'equal))
               (data nil)
               (previous-line 0)
               (previous-character 0))
          (dolist (occurrence occurrences)
            (let ((span (semantic-occurrence-span occurrence))
                  (details (semantic-occurrence-details occurrence)))
              (when span
                (setf (gethash
                       (list (span-start-line span)
                             (span-start-column span))
                       occurrence-map)
                      occurrence)
                (when (and (listp details)
                           (or (getf details :parameter-p)
                               (getf details :local-binding-p)))
                  (let ((declaration-kind
                          (if (getf details :parameter-p)
                              :parameter
                              :local-binding))
                        (definition-span
                          (semantic-occurrence-definition-span occurrence)))
                    (setf (gethash (lsp-occurrence-span-key span)
                                   local-declaration-kinds)
                          declaration-kind)
                    (when definition-span
                      (setf (gethash
                             (lsp-occurrence-span-key definition-span)
                             local-declaration-kinds)
                            declaration-kind)))))))
          (multiple-value-bind (tokens docs errors)
              (tokenize-recovering source)
            (declare (ignore docs errors))
            (loop for token across tokens
                  do (let ((kind (token-kind token))
                           (lexeme (token-lexeme token)))
                       (when (and (not (eq kind :eof))
                                  (plusp (length lexeme))
                                  (not (find #\NewLine lexeme))
                                  (not (find #\Return lexeme)))
                         (let* ((line (token-line token))
                                (column (token-column token))
                                (type-index
                                  (cond
                                    ((member kind '(:string :character))
                                     nil)
                                    ((member kind '(:integer :float))
                                     (lsp-token-type-index "number"))
                                    ((eq kind :identifier)
                                     (let ((occurrence
                                             (gethash (list line column)
                                                      occurrence-map)))
                                       (cond
                                         (occurrence
                                          (lsp-occurrence-semantic-token-type
                                           server occurrence
                                           local-declaration-kinds))
                                         ((member lexeme *lsp-keywords*
                                                  :test #'string=)
                                          (lsp-token-type-index "keyword"))
                                         ((assoc lexeme *builtin-type-names*
                                                 :test #'string=)
                                          (lsp-token-type-index "type"))
                                         ((string= lexeme "Acc")
                                          (lsp-token-type-index "type"))
                                         ((member lexeme '("wfRec" "wfRecAcc")
                                                  :test #'string=)
                                          (lsp-token-type-index "function"))
                                         ((string= lexeme *acc-intro-constructor-name*)
                                          (lsp-token-type-index "constructor"))
                                         (t (lsp-workspace-token-type-index
                                             server lexeme)))))
                                    ((eq kind :punctuator)
                                     (if (member lexeme
                                                 *lsp-operator-lexemes*
                                                 :test #'string=)
                                         (lsp-token-type-index "operator")
                                         nil))
                                    (t nil))))
                           (when type-index
                             (let* ((line0 (1- line))
                                    (character
                                      (lsp-char-column-to-utf16
                                       source line column))
                                    (length (utf16-string-width lexeme))
                                    (delta-line (- line0 previous-line))
                                    (delta-character
                                      (if (zerop delta-line)
                                          (- character previous-character)
                                          character)))
                               (push delta-line data)
                               (push delta-character data)
                               (push length data)
                               (push type-index data)
                               (push 0 data)
                               (setf previous-line line0
                                     previous-character character))))))))
          (lsp-json-object
           "data"
           (make-json-array :items (nreverse data)))))))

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
