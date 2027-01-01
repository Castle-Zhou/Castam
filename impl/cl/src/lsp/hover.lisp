(in-package #:castam)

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
            (span-contains-point-p
             line1 column (diagnostic-span diagnostic))))
     (lsp-analysis-diagnostics-for-document analysis document))))

(defun lsp-typed-hole-context-lines (diagnostic module-name)
  (declare (ignore module-name))
  (let* ((details (diagnostic-details diagnostic))
         (context (getf details :context))
         (*repl-binder-scope* (lsp-typed-hole-context-binders diagnostic))
         (lines nil))
    (dolist (entry context (nreverse lines))
      (let ((name (getf entry :name))
            (type-term (getf entry :type))
            (multiplicity (or (getf entry :multiplicity) :default))
            (usage-status (getf entry :usage-status))
            (dictionary-p (getf entry :dictionary-p)))
        (when (and (not dictionary-p)
                   (stringp name)
                   (plusp (length name))
                   (not (char= (char name 0) #\$)))
          (let ((type-text
                  (when type-term
                    (handler-case
                        (repl-format-doc-string
                         (repl-annotated-type-doc type-term multiplicity))
                      (error () nil))))
                (status-suffix
                  (case usage-status
                    (:consumed " (consumed)")
                    (:must-use " (must use)")
                    (otherwise ""))))
            (push (format nil "~A: ~A~A" name (or type-text "?") status-suffix)
                  lines)))))))

(defun lsp-typed-hole-constraint-lines (diagnostic module-name)
  (declare (ignore module-name))
  (let* ((details (diagnostic-details diagnostic))
         (constraints (getf details :constraints))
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
                                  (lsp-resolve-scoped-workspace-entries
                                   index analysis document occurrence-name))))
                       (entry (first entries))
                       (module-name (lsp-document-module-name document))
                       (display-type
                         (lsp-format-occurrence-type occurrence module-name))
                       (original-type
                         (getf (semantic-occurrence-details occurrence)
                               :original-type))
                       (original-type-text
                         (when original-type
                           (lsp-format-semantic-type
                            original-type
                            module-name
                            :multiplicity
                            (semantic-occurrence-multiplicity occurrence)
                            :context-binders
                            (semantic-occurrence-context-binders occurrence))))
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
                            ((and original-type-text
                                  (not (equal display-type original-type-text)))
                             (list (format nil "~A: ~A"
                                           occurrence-name original-type-text)))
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
                (multiple-value-bind (local-def local-def-hit-span)
                    (lsp-document-definition-at
                     analysis source line character
                     (lsp-document-path document))
                  (let ((identifier
                          (or (and local-def
                                   (semantic-definition-name local-def))
                              (lsp-identifier-under-position
                               source line character))))
                  (when identifier
                    (let* ((module-name
                             (lsp-document-module-name document))
                           (entries
                             (or (and local-def
                                      (stringp (semantic-definition-id local-def))
                                      (lsp-workspace-entries-for-id
                                       index (semantic-definition-id local-def)))
                                 (lsp-resolve-scoped-workspace-entries
                                  index analysis document identifier)))
                           (entry (first entries)))
                      (cond
                        (entry
                         (let* ((entry-expansion-core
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
                                 range-span (or local-def-hit-span
                                                (when local-def
                                                  (lsp-definition-name-span local-def)))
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
                                  entry))))
                        (local-def
                         (let ((sig-core (semantic-definition-signature local-def)))
                           (setf name identifier
                                 range-span (or local-def-hit-span
                                                (lsp-definition-name-span local-def))
                                 type-text
                                 (when sig-core
                                   (lsp-format-core-signature
                                    sig-core module-name
                                    :constructor-p
                                    (eq (semantic-definition-kind local-def)
                                        :constructor)))
                                 documentation
                                 (semantic-definition-documentation
                                  local-def))))))))))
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
                      (first (lsp-resolve-scoped-workspace-entries
                              index analysis document name))))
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

