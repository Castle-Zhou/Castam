(in-package #:castam)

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

(defun lsp-semantic-type-token-type-index (occurrence default-token-type)
  (let ((sem-type
          (and (semantic-occurrence-type occurrence)
               (handler-case
                   (let ((v (force-semantic-value
                             (semantic-occurrence-type occurrence))))
                     (loop while (sem-multiplicity-type-p v)
                           do (setf v (force-semantic-value
                                       (sem-multiplicity-type-type v))))
                     v)
                 (error () nil)))))
    (cond
      ((sem-universe-p sem-type)
       (lsp-token-type-index "type"))
      ((sem-pi-group-p sem-type)
       (if (core-type-level-result-p
            (sem-pi-group-term sem-type))
           (lsp-token-type-index "type")
           (lsp-token-type-index "function")))
      (t (lsp-token-type-index default-token-type)))))

(defun lsp-occurrence-semantic-token-type
    (server occurrence &optional local-declaration-kinds)
  (let* ((kind (semantic-occurrence-target-kind occurrence))
         (target-id (semantic-occurrence-target-id occurrence))
         (details (semantic-occurrence-details occurrence))
         (local-parameter-p
           (and (eq kind :local)
                local-declaration-kinds
                (eq (gethash
                     (span-key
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
         (:local (lsp-semantic-type-token-type-index occurrence "variable"))
         (:field (lsp-semantic-type-token-type-index occurrence "property"))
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
                (lsp-workspace-entry-token-type-index entry)
                (lsp-semantic-type-token-type-index occurrence "variable"))))
         (otherwise (lsp-token-type-index "variable")))))))

(defun lsp-definition-token-type-index (definition)
  (let* ((kind (semantic-definition-kind definition))
         (signature (semantic-definition-signature definition))
         (type-level-p
           (or (core-universe-p signature)
               (and (core-pi-group-p signature)
                    (core-type-level-result-p signature)))))
    (cond
      ((eq kind :constructor)
       (lsp-token-type-index "constructor"))
      (type-level-p
       (lsp-token-type-index "type"))
      ((and (core-pi-group-p signature) (not type-level-p))
       (lsp-token-type-index "function"))
      (t
       (case kind
         ((:inductive :nominal :choice :record-type :builtin-type)
          (lsp-token-type-index "type"))
         (:interface (lsp-token-type-index "interface"))
         (:method (lsp-token-type-index "method"))
         ((:function :recursive-function :oracle)
          (lsp-token-type-index "function"))
         (otherwise (lsp-token-type-index "variable")))))))

(defun lsp-workspace-token-type-index (server analysis document name)
  (let* ((index (lsp-server-workspace server))
         (entries (and index
                       (lsp-resolve-scoped-workspace-entries
                        index analysis document name)))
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
               (definitions (when semantic-info
                              (semantic-info-definitions semantic-info)))
               (occurrence-map (make-hash-table :test #'equal))
               (definition-map (make-hash-table :test #'equal))
               (definitions-by-name (make-hash-table :test #'equal))
               (local-declaration-kinds (make-hash-table :test #'equal))
               (data nil)
               (previous-line 0)
               (previous-character 0))
          (dolist (definition definitions)
            (let ((name (semantic-definition-name definition))
                  (def-path (semantic-definition-path definition)))
              (when (and (stringp name)
                         (not (eq (semantic-definition-kind definition) :signature))
                         (or (null def-path)
                             (lsp-source-path-equal-p
                              def-path (lsp-document-path document))))
                (setf (gethash name definitions-by-name) definition))))
          (dolist (definition definitions)
            (let ((name-span (lsp-definition-name-span definition))
                  (def-path (semantic-definition-path definition)))
              (when (and name-span
                         (or (null def-path)
                             (lsp-source-path-equal-p
                              def-path (lsp-document-path document))))
                (let* ((resolved
                         (if (and (eq (semantic-definition-kind definition)
                                      :signature)
                                  (stringp (semantic-definition-name definition)))
                             (or (gethash (semantic-definition-name definition)
                                          definitions-by-name)
                                 definition)
                             definition))
                       (key (list (span-start-line name-span)
                                  (span-start-column name-span)))
                       (existing (gethash key definition-map)))
                  (when (or (null existing)
                            (eq (semantic-definition-kind existing) :signature))
                    (setf (gethash key definition-map) resolved))))))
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
                    (setf (gethash (span-key span)
                                   local-declaration-kinds)
                          declaration-kind)
                    (when definition-span
                      (setf (gethash
                             (span-key definition-span)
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
                                                      occurrence-map))
                                           (definition
                                             (gethash (list line column)
                                                      definition-map)))
                                       (cond
                                         (occurrence
                                          (lsp-occurrence-semantic-token-type
                                           server occurrence
                                           local-declaration-kinds))
                                         (definition
                                          (lsp-definition-token-type-index
                                           definition))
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
                                             server analysis document lexeme)))))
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

