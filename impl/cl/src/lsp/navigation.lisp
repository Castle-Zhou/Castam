(in-package #:castam)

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
                                (lsp-resolve-scoped-workspace-entries
                                 index analysis document name))
                         (let ((location
                                 (lsp-entry-location-object server entry)))
                           (when location (push location locations)))))))
                  (setf locations (nreverse locations)))
                (let* ((local-def
                         (lsp-document-definition-at
                          analysis source line character
                          (lsp-document-path document)))
                       (name (or (and local-def
                                      (semantic-definition-name local-def))
                                 (lsp-identifier-under-position
                                  source line character)))
                       (entries
                         (when name
                           (lsp-resolve-scoped-workspace-entries
                            index analysis document name))))
                  (cond
                    (entries
                     (dolist (entry entries)
                       (let ((location
                               (lsp-entry-location-object server entry)))
                         (when location (push location locations)))))
                    (local-def
                     (let ((location
                             (lsp-location-object
                              server
                              (or (and (semantic-definition-path local-def)
                                       (pathname (semantic-definition-path local-def)))
                                  (lsp-document-path document))
                              source
                              (semantic-definition-span local-def))))
                       (when location (push location locations)))))
                  (setf locations (nreverse locations))))
            (if locations
                (make-json-array :items locations)
                :null))))))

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

(defun lsp-occurrence-definition-key (occurrence)
  (let ((path (semantic-occurrence-definition-path occurrence))
        (span (semantic-occurrence-definition-span occurrence)))
    (when (and path span)
      (list (source-path-key path) (span-key span)))))

(defun lsp-entry-name-span (entry)
  (or (lsp-workspace-entry-name-span entry)
      (let ((span (lsp-workspace-entry-span entry))
            (name (lsp-workspace-entry-name entry)))
        (if (and span (stringp name) (plusp (length name))
                 (or (null (span-end-line span))
                     (> (span-end-line span) (span-start-line span))
                     (> (- (span-end-column span) (span-start-column span))
                        (length name))))
            (prefix-span span (length name))
            span))))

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

(defun lsp-definition->occurrence (definition fallback-path &optional hit-span)
  (let ((kind (semantic-definition-kind definition))
        (name-span (lsp-definition-name-span definition))
        (path (or (semantic-definition-path definition) fallback-path)))
    (make-semantic-occurrence
     :name (semantic-definition-name definition)
     :span (or hit-span name-span)
     :path path
     :target-kind
     (cond
       ((eq kind :constructor) :constructor)
       ((eq kind :field) :field)
       (t :global))
     :target-id (semantic-definition-id definition)
     :type nil
     :definition-path path
     :definition-span name-span)))

(defun lsp-target-at-position (server analysis source line character
                               &optional path)
  (or (lsp-document-occurrence-at analysis source line character path)
      (multiple-value-bind (local-def hit-span)
          (lsp-document-definition-at analysis source line character path)
        (when local-def
          (lsp-definition->occurrence local-def path hit-span)))
      (let* ((name (lsp-identifier-under-position source line character))
             (index (lsp-server-workspace server))
             (entries (and name
                           (lsp-resolve-scoped-workspace-entries
                            index analysis path name))))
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
                               (when span (span-key span))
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
                                  (span-key span))))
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

