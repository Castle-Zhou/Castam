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

(defun lsp-send-document-diagnostics (server document diagnostics)
  (let* ((version (lsp-document-version document))
         (diagnostic-objects
           (mapcar
            (lambda (diagnostic)
              (lsp-diagnostic-object
               (lsp-document-text document) diagnostic))
            diagnostics)))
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
    (nreverse documents)))

(defun lsp-publish-all-open-diagnostics (server)
  (let ((analyses nil))
    (dolist (document (lsp-open-documents server))
      (let* ((uri (lsp-document-uri document))
             (analysis (lsp-analyze-document server document))
             (diagnostics
               (lsp-analysis-diagnostics-for-document analysis document)))
        (setf (gethash uri (lsp-server-analyses server)) analysis)
        (push analysis analyses)
        (lsp-send-document-diagnostics server document diagnostics)))
    (setf (lsp-server-workspace server)
          (lsp-workspace-rebuild (nreverse analyses)))))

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

(defun lsp-span-distance (span)
  (when span
    (+ (* 1000000 (- (span-end-line span)
                     (span-start-line span)))
       (- (span-end-column span)
          (span-start-column span)))))

(defun lsp-document-occurrence-at (analysis source line character)
  (let* ((column (lsp-position-to-char-column source line character))
         (line1 (1+ line))
         (semantic-info (analysis-result-semantic-info analysis))
         (candidates
           (when semantic-info
             (remove-if-not
              (lambda (occurrence)
                (lsp-point-in-span-p
                 line1 column (semantic-occurrence-span occurrence)))
              (semantic-info-occurrences semantic-info)))))
    (first
     (sort candidates #'<
           :key (lambda (occurrence)
                  (or (lsp-span-distance
                       (semantic-occurrence-span occurrence))
                      most-positive-fixnum))))))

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

(defun lsp-format-semantic-type (type module-name)
  (handler-case
      (let ((*repl-format-module-name* (or module-name "main")))
        (repl-format-doc-string
         (repl-core-term-doc (readback-value type 0))))
    (error () nil)))

(defun lsp-format-core-signature (signature module-name)
  (handler-case
      (let ((*repl-format-module-name* (or module-name "main")))
        (repl-format-doc-string (repl-core-term-doc signature)))
    (error () nil)))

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
                    analysis source line character))
                 (index (lsp-server-workspace server))
                 (locations nil))
            (if occurrence
                (let ((target-kind (semantic-occurrence-target-kind occurrence))
                      (target-id (semantic-occurrence-target-id occurrence))
                      (name (semantic-occurrence-name occurrence)))
                  (cond
                    ((eq target-kind :local)
                     (let ((path (semantic-occurrence-definition-path
                                  occurrence))
                           (span (semantic-occurrence-definition-span
                                  occurrence)))
                       (when (and path span)
                         (let* ((same-p
                                  (string=
                                   (source-path-key path)
                                   (source-path-key
                                    (lsp-document-path document))))
                                (location
                                  (lsp-location-object
                                   server
                                   (if same-p
                                       (lsp-document-path document)
                                       (pathname path))
                                   (if same-p source nil)
                                   span)))
                           (when location (push location locations))))))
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
                 (occurrence
                   (lsp-document-occurrence-at
                    analysis source line character))
                 (index (lsp-server-workspace server))
                 (name nil)
                 (type-text nil)
                 (documentation nil))
            (if occurrence
                (let* ((occurrence-name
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
                       (entry (first entries)))
                  (setf name occurrence-name
                        type-text
                        (or (lsp-format-semantic-type
                             (semantic-occurrence-type occurrence)
                             (lsp-document-module-name document))
                            (when (and entry
                                       (lsp-workspace-entry-signature entry))
                              (lsp-format-core-signature
                               (lsp-workspace-entry-signature entry)
                               (lsp-document-module-name document))))
                        documentation
                        (when entry
                          (lsp-workspace-entry-documentation entry))))
                (let ((identifier
                        (lsp-identifier-under-position
                         source line character)))
                  (when identifier
                    (let* ((entries
                             (lsp-resolve-workspace-entries
                              index identifier))
                           (entry (first entries)))
                      (setf name identifier
                            type-text
                            (when (and entry
                                       (lsp-workspace-entry-signature
                                        entry))
                              (lsp-format-core-signature
                               (lsp-workspace-entry-signature entry)
                               (lsp-document-module-name document)))
                            documentation
                            (when entry
                              (lsp-workspace-entry-documentation
                               entry)))))))
            (if (null name)
                :null
                (let ((parts nil))
                  (when type-text
                    (push
                     (format nil "```castam~%~A: ~A~%```"
                             name type-text)
                     parts))
                  (unless type-text
                    (push (format nil "`~A`" name) parts))
                  (when (and documentation
                             (plusp (length documentation)))
                    (push documentation parts))
                  (lsp-json-object
                   "contents"
                   (lsp-json-object
                    "kind" "markdown"
                    "value" (format nil "~{~A~%~^~%~}" (nreverse parts)))))))))))

(defun lsp-completion-kind (entry)
  (case (lsp-workspace-entry-kind entry)
    ((:function :recursive-function) 3)
    (:constructor 4)
    ((:inductive :nominal) 13)
    (:interface 8)
    (otherwise 6)))

(defun lsp-completion-result (server params)
  (multiple-value-bind (uri line character)
      (lsp-params-document-and-position params)
    (let ((document (and (stringp uri)
                         (lsp-document-lookup server uri))))
      (if (null document)
          (make-json-array :items nil)
          (let* ((source (lsp-document-text document))
                 (prefix
                   (if (and (integerp line) (integerp character))
                       (lsp-identifier-prefix-before-position
                        source line character)
                       ""))
                 (index (lsp-server-workspace server))
                 (names (lsp-workspace-all-names index))
                 (items nil))
            (dolist (name names)
              (when (or (zerop (length prefix))
                        (and (>= (length name) (length prefix))
                             (string-equal prefix name
                                           :end2 (length prefix))))
                (let* ((entries (lsp-workspace-entries index name))
                       (entry (first entries))
                       (signature
                         (when (and entry
                                    (lsp-workspace-entry-signature entry))
                           (lsp-format-core-signature
                            (lsp-workspace-entry-signature entry)
                            (lsp-document-module-name document))))
                       (members
                         (list (cons "label" name)
                               (cons "kind"
                                     (if entry
                                         (lsp-completion-kind entry)
                                         6)))))
                  (when signature
                    (setf members
                          (append members
                                  (list (cons "detail" signature)))))
                  (when (and entry
                             (lsp-workspace-entry-documentation entry)
                             (plusp (length
                                     (lsp-workspace-entry-documentation
                                      entry))))
                    (setf members
                          (append
                           members
                           (list
                            (cons "documentation"
                                  (lsp-workspace-entry-documentation
                                   entry))))))
                  (push (make-json-object :members members) items))))
            (make-json-array :items (nreverse items)))))))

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

(defun lsp-entry->occurrence (entry)
  (let ((kind (lsp-workspace-entry-kind entry)))
    (make-semantic-occurrence
     :name (lsp-workspace-entry-name entry)
     :span (lsp-workspace-entry-span entry)
     :target-kind
     (cond
       ((eq kind :constructor) :constructor)
       ((eq kind :field) :field)
       (t :global))
     :target-id (lsp-workspace-entry-id entry)
     :type nil
     :definition-path (lsp-workspace-entry-path entry)
     :definition-span (lsp-workspace-entry-span entry))))

(defun lsp-target-at-position (server analysis source line character)
  (or (lsp-document-occurrence-at analysis source line character)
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
  (let ((sources nil)
        (seen (make-hash-table :test #'equal)))
    (maphash
     (lambda (uri analysis)
       (let ((document (lsp-document-lookup server uri)))
         (when document
           (let ((path (lsp-document-path document)))
             (push (list :path path
                         :source (lsp-document-text document)
                         :occurrences
                         (let ((info (analysis-result-semantic-info
                                      analysis)))
                           (when info
                             (semantic-info-occurrences info))))
                   sources)
             (setf (gethash (source-path-key path) seen) t)))))
     (lsp-server-analyses server))
    (when (lsp-server-workspace server)
      (maphash
       (lambda (name info)
         (declare (ignore name))
         (let ((path (workspace-module-info-path info)))
           (when (and path
                      (not (gethash (source-path-key path) seen)))
             (let ((semantic-info
                     (workspace-module-info-semantic-info info)))
               (when semantic-info
                 (push (list :path path
                             :source (workspace-module-info-source info)
                             :occurrences
                             (semantic-info-occurrences semantic-info))
                       sources)
                 (setf (gethash (source-path-key path) seen) t))))))
       (lsp-workspace-index-modules (lsp-server-workspace server))))
    (nreverse sources)))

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
          (if definition-key
              (let* ((path (semantic-occurrence-definition-path target))
                     (span (semantic-occurrence-definition-span target)))
                (add-record path (lsp-source-for-path server path) span))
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
                   (lsp-workspace-entry-span entry)))))))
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
                    server analysis source line character)))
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
                    server analysis source line character)))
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
                    server analysis source line character)))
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
         (previous-token nil))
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
                                (token-lexeme previous-token))))
                        (push (cons callee 0) stack)))
                     ((and (eq (token-kind token) :punctuator)
                           (string= lexeme ","))
                      (when stack
                        (incf (cdr (car stack)))))
                     ((and (eq (token-kind token) :punctuator)
                           (string= lexeme ")"))
                      (when stack
                        (pop stack))))
                   (setf previous-token token)))))
    (let ((frame (first stack)))
      (when frame
        (values (car frame) (cdr frame))))))

(defun lsp-signature-help-parameters (signature module-name)
  (when (core-pi-group-p signature)
    (loop for binder in (core-pi-group-binders signature)
          when (and (eq (core-binder-visibility binder) :explicit)
                    (not (member (core-binder-role binder)
                                 '(:dictionary :proof))))
            collect
            (let* ((name (core-binder-name binder))
                   (type-text
                     (lsp-format-core-signature
                      (core-binder-type binder) module-name)))
              (if (and name (plusp (length name)))
                  (if type-text
                      (format nil "~A: ~A" name type-text)
                      name)
                  (or type-text "?"))))))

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
                         (entries
                           (lsp-resolve-workspace-entries index callee))
                         (entry
                           (find-if
                            (lambda (candidate)
                              (let ((signature
                                      (lsp-workspace-entry-signature
                                       candidate)))
                                (and signature
                                     (core-pi-group-p signature))))
                            entries)))
                    (if (null entry)
                        :null
                        (let* ((signature
                                 (lsp-workspace-entry-signature entry))
                               (module-name
                                 (lsp-document-module-name document))
                               (parameters
                                 (lsp-signature-help-parameters
                                  signature module-name))
                               (label
                                 (or (lsp-format-core-signature
                                      signature module-name)
                                     callee))
                               (active
                                 (if parameters
                                     (max 0
                                          (min active-parameter
                                               (1- (length parameters))))
                                     0)))
                          (lsp-json-object
                           "signatures"
                           (make-json-array
                            :items
                            (list
                             (lsp-json-object
                              "label"
                              (format nil "~A: ~A" callee label)
                              "parameters"
                              (make-json-array
                               :items
                               (mapcar
                                (lambda (parameter)
                                  (lsp-json-object
                                   "label" parameter))
                                parameters)))))
                           "activeSignature" 0
                           "activeParameter" active)))))))))))

(defparameter *lsp-semantic-token-types*
  '("namespace" "type" "class" "enum" "interface" "struct"
    "typeParameter" "parameter" "variable" "property"
    "enumMember" "event" "function" "method" "macro"
    "keyword" "modifier" "comment" "string" "number"
    "operator" "constructor"))

(defparameter *lsp-keywords*
  '("import" "importImpl" "export" "exportImpl" "oracle"
    "interface" "impl" "choice" "newtype" "total" "mutual"
    "where" "let" "in" "if" "then" "else" "affine" "linear"
    "erase" "as" "module"))

(defparameter *lsp-operator-lexemes*
  '("->" "<-" "=>" "|>" "<|" "==" "!=" "<=" ">=" "&&" "||"
    "+" "-" "*" "/" "%" "=" "<" ">"))

(defun lsp-token-type-index (name)
  (let ((position (position name *lsp-semantic-token-types*
                            :test #'string=)))
    (or position 8)))

(defun lsp-occurrence-semantic-token-type (server occurrence)
  (let ((kind (semantic-occurrence-target-kind occurrence))
        (target-id (semantic-occurrence-target-id occurrence)))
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
         (if entry
             (case (lsp-workspace-entry-kind entry)
               (:constructor (lsp-token-type-index "constructor"))
               ((:inductive :nominal) (lsp-token-type-index "type"))
               (:interface (lsp-token-type-index "interface"))
               ((:function :recursive-function)
                (lsp-token-type-index "function"))
               (otherwise (lsp-token-type-index "variable")))
             (lsp-token-type-index "variable"))))
      (otherwise (lsp-token-type-index "variable")))))

(defun lsp-workspace-token-type-index (server name)
  (let* ((index (lsp-server-workspace server))
         (entries (and index
                       (lsp-resolve-workspace-entries index name)))
         (entry (first entries)))
    (if entry
        (case (lsp-workspace-entry-kind entry)
          (:constructor (lsp-token-type-index "constructor"))
          ((:inductive :nominal) (lsp-token-type-index "type"))
          (:interface (lsp-token-type-index "interface"))
          ((:function :recursive-function)
           (lsp-token-type-index "function"))
          (otherwise (lsp-token-type-index "variable")))
        (lsp-token-type-index "variable"))))

(defun lsp-char-column-to-utf16 (source line column)
  (let ((line-start (source-line-start-index source line)))
    (if line-start
        (utf16-string-width
         (subseq source line-start
                 (+ line-start (max 0 (1- column)))))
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
               (data nil)
               (previous-line 0)
               (previous-character 0))
          (dolist (occurrence occurrences)
            (let ((span (semantic-occurrence-span occurrence)))
              (when span
                (setf (gethash
                       (list (span-start-line span)
                             (span-start-column span))
                       occurrence-map)
                      occurrence))))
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
                                     (lsp-token-type-index "string"))
                                    ((member kind '(:integer :float))
                                     (lsp-token-type-index "number"))
                                    ((eq kind :identifier)
                                     (let ((occurrence
                                             (gethash (list line column)
                                                      occurrence-map)))
                                       (cond
                                         (occurrence
                                          (lsp-occurrence-semantic-token-type
                                           server occurrence))
                                         ((member lexeme *lsp-keywords*
                                                  :test #'string=)
                                          (lsp-token-type-index "keyword"))
                                         ((assoc lexeme *builtin-type-names*
                                                 :test #'string=)
                                          (lsp-token-type-index "type"))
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
    "textDocumentSync" 1
    "documentFormattingProvider" :true
    "documentSymbolProvider" :true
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
                     (make-json-array :items (list "."))))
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
