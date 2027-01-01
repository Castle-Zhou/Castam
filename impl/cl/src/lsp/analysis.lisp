(in-package #:castam)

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
      ((lsp-primitive-source-path-p path)
       (let ((*diagnostic-source* source)
             (*diagnostic-path* path-string))
         (analyze-prelude-source source
                                 :path path-string
                                 :module-name "std:primitive")))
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
                     (span-contains-point-p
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

(defun lsp-index-in-string-or-comment-p (source index)
  (let ((len (length source))
        (i 0)
        (state :code)
        (block-depth 0))
    (loop while (and (< i index) (< i len))
          do (let ((ch (char source i))
                   (next (when (< (1+ i) len) (char source (1+ i)))))
               (ecase state
                 (:code
                  (cond
                    ((char= ch #\")
                     (setf state :string)
                     (incf i))
                    ((char= ch #\')
                     (setf state :char)
                     (incf i))
                    ((and (char= ch #\/) (eql next #\/))
                     (setf state :line-comment)
                     (incf i 2))
                    ((and (char= ch #\/) (eql next #\*))
                     (setf state :block-comment
                           block-depth 1)
                     (incf i 2))
                    (t
                     (incf i))))
                 (:string
                  (cond
                    ((char= ch #\\)
                     (incf i 2))
                    ((char= ch #\")
                     (setf state :code)
                     (incf i))
                    (t
                     (incf i))))
                 (:char
                  (cond
                    ((char= ch #\\)
                     (incf i 2))
                    ((char= ch #\')
                     (setf state :code)
                     (incf i))
                    (t
                     (incf i))))
                 (:line-comment
                  (if (char= ch #\Newline)
                      (setf state :code))
                  (incf i))
                 (:block-comment
                  (cond
                    ((and (char= ch #\/) (eql next #\*))
                     (incf block-depth)
                     (incf i 2))
                    ((and (char= ch #\*) (eql next #\/))
                     (decf block-depth)
                     (when (<= block-depth 0)
                       (setf state :code
                             block-depth 0))
                     (incf i 2))
                    (t
                     (incf i)))))))
    (not (eq state :code))))

(defun lsp-identifier-under-position (source line character)
  (let* ((index (lsp-position-to-char-index source line character))
         (length (length source))
         (position index))
    (when (lsp-index-in-string-or-comment-p source index)
      (return-from lsp-identifier-under-position nil))
    (when (and (or (= position length)
                   (not (lsp-token-char-p (char source position))))
               (> position 0)
               (lsp-token-char-p (char source (1- position))))
      (decf position))
    (when (and (< position length)
               (not (lsp-index-in-string-or-comment-p source position))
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

(defun lsp-definition-name-span (definition)
  (or (semantic-definition-name-span definition)
      (let ((span (semantic-definition-span definition))
            (name (semantic-definition-name definition)))
        (if (and span (stringp name) (plusp (length name))
                 (or (null (span-end-line span))
                     (> (span-end-line span) (span-start-line span))
                     (> (- (span-end-column span) (span-start-column span))
                        (length name))))
            (prefix-span span (length name))
            span))))

(defun lsp-document-definition-at (analysis source line character
                                   &optional path)
  (let* ((column (lsp-position-to-char-column source line character))
         (line1 (1+ line))
         (semantic-info (and analysis
                             (analysis-result-semantic-info analysis)))
         (definitions (and semantic-info
                           (semantic-info-definitions semantic-info)))
         (matches nil))
    (dolist (def definitions)
      (let ((def-path (semantic-definition-path def))
            (name-span (lsp-definition-name-span def)))
        (when (and name-span
                   (or (null path)
                       (null def-path)
                       (lsp-source-path-equal-p def-path path))
                   (span-contains-point-p line1 column name-span))
          (push def matches))))
    (when matches
      (let* ((best (or (find-if (lambda (d)
                                  (not (eq (semantic-definition-kind d) :signature)))
                                matches)
                       (first matches)))
             (hit-span (lsp-definition-name-span best))
             (resolved
               (if (and (eq (semantic-definition-kind best) :signature)
                        (stringp (semantic-definition-name best)))
                   (or (find-if (lambda (d)
                                  (and (not (eq (semantic-definition-kind d) :signature))
                                       (string= (semantic-definition-name d)
                                                (semantic-definition-name best))))
                                definitions)
                       best)
                   best)))
        (values resolved hit-span)))))

(defun lsp-document-visible-module-names (analysis &optional document)
  (let ((names (list "std" "builtin")))
    (flet ((add (name)
             (when (and (stringp name) (plusp (length name)))
               (pushnew name names :test #'string=))))
      (when (lsp-document-p document)
        (add (lsp-document-module-name document)))
      (when analysis
        (add (analysis-result-module-name analysis))
        (dolist (info (analysis-result-workspace-modules analysis))
          (add (workspace-module-info-name info)))
        (let ((surface (analysis-result-surface analysis)))
          (when (and surface (surface-program-p surface))
            (dolist (item (surface-program-items surface))
              (cond
                ((surface-import-p item)
                 (add (surface-import-path item)))
                ((surface-import-impl-p item)
                 (add (surface-import-impl-path item)))
                ((and (surface-binding-p item)
                      (surface-import-p (surface-binding-value item)))
                 (add (surface-import-path (surface-binding-value item))))
                ((and (surface-pattern-binding-p item)
                      (surface-import-p (surface-pattern-binding-value item)))
                 (add (surface-import-path
                       (surface-pattern-binding-value item))))))))))
    names))

(defun lsp-resolve-scoped-workspace-entries (index analysis document name)
  (when (and index name)
    (let* ((raw (lsp-resolve-workspace-entries index name))
           (doc-path (cond
                       ((lsp-document-p document) (lsp-document-path document))
                       ((or (pathnamep document) (stringp document)) document)
                       (analysis (analysis-result-path analysis))
                       (t nil)))
           (doc-module (cond
                         ((lsp-document-p document)
                          (lsp-document-module-name document))
                         (analysis (analysis-result-module-name analysis))
                         (t nil)))
           (visible (lsp-document-visible-module-names analysis document))
           (own nil)
           (imported nil)
           (prelude nil))
      (dolist (entry raw)
        (let ((entry-path (lsp-workspace-entry-path entry))
              (entry-module (lsp-workspace-entry-module-name entry)))
          (cond
            ((or (and doc-path entry-path
                      (lsp-source-path-equal-p doc-path entry-path))
                 (and doc-module entry-module
                      (string= doc-module entry-module)))
             (push entry own))
            ((and entry-module
                  (member entry-module '("std" "builtin") :test #'string=))
             (push entry prelude))
            ((and entry-module
                  (member entry-module visible :test #'string=))
             (push entry imported)))))
      (append (nreverse own) (nreverse imported) (nreverse prelude)))))

(defun lsp-format-semantic-type
    (type module-name &key (multiplicity :default) (expand nil)
                         context-binders (single-line nil))
  (declare (ignore module-name))
  (handler-case
      (let* ((*format-line-width* (if single-line 1000000 *format-line-width*))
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
  (declare (ignore module-name))
  (handler-case
      (let* ((text (repl-format-doc-string (repl-core-term-doc signature))))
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
  (declare (ignore module-name))
  (handler-case
      (repl-format-doc-string
       (repl-core-term-doc (make-core-global :id id)))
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

(defvar *lsp-virtual-document-counter* 0)

(defun lsp-builtin-declarations ()
  (let ((environment
          (elaboration-state-snapshot-global-env
           (prelude-snapshot-state
            (prelude-snapshot-for-source *prelude-source*))))
        (seen (make-hash-table :test #'equal))
        (types nil))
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
                             (collapse-whitespace formatted)))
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
      (sort types #'string<
            :key (lambda (declaration)
                   (getf declaration :name))))))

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

(defun lsp-workspace-entry-type-level-p (entry)
  (let ((signature (lsp-workspace-entry-signature entry)))
    (or (core-universe-p signature)
        (and (core-pi-group-p signature)
             (core-type-level-result-p signature)))))

