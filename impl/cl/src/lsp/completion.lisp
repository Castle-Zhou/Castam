(in-package #:castam)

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
    ((surface-list-pattern-p pattern)
     (append
      (loop for el in (surface-list-pattern-elements pattern)
            append (lsp-pattern-local-bindings el type-table))
      (when (surface-list-pattern-tail pattern)
        (lsp-pattern-local-bindings
         (surface-list-pattern-tail pattern) type-table))))
    ((surface-or-pattern-p pattern)
     (when (surface-or-pattern-alternatives pattern)
       (lsp-pattern-local-bindings
        (first (surface-or-pattern-alternatives pattern)) type-table)))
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
               (span-contains-point-p line column (surface-span child)))
      (return-from lsp-first-containing-child
        (lsp-local-env-in-node child env line column type-table)))))

(defun lsp-local-env-in-node (node env line column type-table)
  (if (or (null node)
          (not (span-contains-point-p line column (surface-span node))))
      env
      (cond
        ((surface-program-p node)
         (lsp-first-containing-child
          (surface-program-items node) env line column type-table))
        ((surface-binding-p node)
         (let ((value (surface-binding-value node)))
           (if (and value
                    (span-contains-point-p line column (surface-span value)))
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
                   (span-contains-point-p line column (surface-span body)))
              (lsp-local-env-in-node
               body (append bindings env) line column type-table))
             ((and result
                   (span-contains-point-p line column (surface-span result)))
              (lsp-local-env-in-node
               result (append bindings env) line column type-table))
             (t env))))
        ((surface-branches-p node)
         (dolist (branch (surface-branches-branches node) env)
           (when (and branch
                      (span-contains-point-p line column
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
         (let ((annotation (surface-let-type-annotation node))
               (value (surface-let-value node))
               (body (surface-let-body node))
               (else-branch (surface-let-else-branch node)))
           (cond
             ((and annotation
                   (span-contains-point-p line column (surface-span annotation)))
              (lsp-local-env-in-node
               annotation env line column type-table))
             ((and value
                   (span-contains-point-p line column (surface-span value)))
              (lsp-local-env-in-node
               value env line column type-table))
             ((and body
                   (span-contains-point-p line column (surface-span body)))
              (let ((bindings
                      (lsp-pattern-local-bindings
                       (surface-let-pattern node) type-table)))
                (lsp-local-env-in-node
                 body (append bindings env) line column type-table)))
             ((and else-branch
                   (span-contains-point-p
                    line column (surface-span else-branch)))
              (lsp-local-env-in-node
               else-branch env line column type-table))
             (t env))))
        ((surface-where-p node)
         (let ((body (surface-where-body node)))
           (cond
             ((and body
                   (span-contains-point-p line column (surface-span body)))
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
                                 (span-contains-point-p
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
          (append (surface-sequence-elements node)
                  (when (surface-sequence-tail node)
                    (list (surface-sequence-tail node))))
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
  (let ((lines (split-lines source)))
    (when (and (>= line-index 0) (< line-index (length lines)))
      (nth line-index lines))))

(defun lsp-doc-blank-line (source line-index)
  "Replace LINE-INDEX (0-based) in SOURCE with spaces so unclosed /** does not break parsing."
  (let ((lines (split-lines source)))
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
               (let ((span (surface-span node)))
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
             (spread-base nil)
             (in-str nil)
             (esc nil))
        (flet ((record-entry (text)
                 (let* ((trimmed (string-left-trim '(#\Space #\Tab #\NewLine #\Return) text))
                        (eq-pos (position #\= trimmed)))
                   (cond
                     ((and (null spread-base)
                           (>= (length trimmed) 3)
                           (string= "..." trimmed :end2 3))
                      (let ((base (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                               (subseq trimmed 3))))
                        (when (plusp (length base))
                          (setf spread-base base))))
                     (eq-pos
                      (let ((name (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                               (subseq trimmed 0 eq-pos))))
                        (when (and (plusp (length name))
                                   (every #'lsp-member-identifier-char-p name))
                          (push name used-names))))))))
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
            (values open-brace trimmed-tail used-names spread-base)))))))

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

(defun lsp-strip-type-modifiers (type-text)
  (let ((s (string-trim '(#\Space #\Tab #\NewLine #\Return) (or type-text ""))))
    (loop
      (let ((changed nil))
        (dolist (prefix '("affine " "linear " "erase " "total "))
          (when (and (>= (length s) (length prefix))
                     (string= prefix s :end2 (length prefix)))
            (setf s (string-left-trim '(#\Space #\Tab) (subseq s (length prefix)))
                  changed t)))
        (when (and (>= (length s) 2)
                   (char= (char s 0) #\()
                   (char= (char s (1- (length s))) #\)))
          (let ((depth 0)
                (wraps-all t))
            (loop for i from 0 below (1- (length s))
                  for ch = (char s i)
                  do (cond ((char= ch #\() (incf depth))
                           ((char= ch #\)) (decf depth)))
                     (when (zerop depth)
                       (setf wraps-all nil)
                       (return)))
            (when wraps-all
              (setf s (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                   (subseq s 1 (1- (length s))))
                    changed t))))
        (unless changed (return s))))))

(defun lsp-record-fields-for-type-text
    (server document source type-text &optional cursor-line)
  (let ((clean (lsp-strip-type-modifiers type-text)))
    (when (plusp (length clean))
      (cond
        ((char= (char clean 0) #\{)
         (let* ((probe (format nil "__t = ~A" clean))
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
        (t
         (let* ((index (lsp-server-workspace server))
                (module-name (lsp-document-module-name document))
                (surface-fields
                  (lsp-surface-record-fields-for-name
                   source clean cursor-line)))
           (or surface-fields
               (let* ((entries (lsp-resolve-workspace-entries index clean))
                      (entry (first entries))
                      (fields
                        (when entry
                          (or (lsp-record-fields-from-core-type
                               (lsp-workspace-entry-expansion entry) index)
                              (lsp-record-fields-from-core-type
                               (lsp-workspace-entry-signature entry) index)))))
                 (when fields
                   (loop for field in fields
                         collect (list (core-field-name field)
                                       (lsp-format-core-signature
                                        (core-field-type field) module-name)
                                       nil)))))))))))

(defun lsp-token-char-start (source token)
  (let ((line-start (source-line-start-index source (token-line token))))
    (when line-start
      (min (length source) (+ line-start (max 0 (1- (token-column token))))))))

(defun lsp-token-char-end (source token)
  (let ((start (lsp-token-char-start source token)))
    (when start
      (min (length source) (+ start (length (token-lexeme token)))))))

(defun lsp-surface-function-param-type-text (source fn-name param-index cursor-line)
  (when (and (stringp fn-name) (plusp (length fn-name))
             (integerp param-index) (>= param-index 0))
    (let* ((cleaned (if (integerp cursor-line)
                        (lsp-doc-blank-line source cursor-line)
                        source))
           (program (handler-case
                        (multiple-value-bind (p docs le pe)
                            (parse-program-recovering-raw cleaned)
                          (declare (ignore docs le pe))
                          p)
                      (error () nil)))
           (annotation nil))
      (labels ((visit (item)
                 (cond
                   ((surface-mutual-p item)
                    (dolist (child (surface-mutual-items item))
                      (visit child)))
                   ((and (surface-signature-p item)
                         (string= (surface-signature-name item) fn-name))
                    (setf annotation (surface-signature-annotation item)))
                   ((and (surface-binding-p item)
                         (string= (surface-binding-name item) fn-name)
                         (surface-binding-annotation item))
                    (setf annotation (surface-binding-annotation item))))))
        (when program
          (dolist (item (surface-program-items program))
            (visit item))))
      (loop while (or (surface-total-p annotation)
                      (surface-multiplicity-p annotation))
            do (setf annotation
                     (if (surface-total-p annotation)
                         (surface-total-type annotation)
                         (surface-multiplicity-type annotation))))
      (when (surface-function-type-p annotation)
        (let* ((params (surface-function-type-parameters annotation))
               (param (and (< param-index (length params))
                           (nth param-index params))))
          (when (and param (surface-parameter-annotation param))
            (lsp-surface-display (surface-parameter-annotation param))))))))

(defun lsp-surface-type-annotation-for-ident (source open-brace ident cursor-line)
  (let ((prefix-src (subseq source 0 open-brace)))
    (multiple-value-bind (raw-tokens docs errors)
        (tokenize-recovering prefix-src)
      (declare (ignore docs errors))
      (let* ((tokens (coerce
                      (loop for tok across raw-tokens
                            unless (eq (token-kind tok) :eof)
                              collect tok)
                      'vector))
             (n (length tokens)))
        ;; Pass 1: Look backwards outside closed sibling `{ ... }` blocks for `ident : <Type>`
        (let ((brace-depth 0))
          (loop for i from (1- n) downto 0
                for tok = (aref tokens i)
                for kind = (token-kind tok)
                for lex = (token-lexeme tok)
                do (cond
                     ((and (eq kind :punctuator) (string= lex "}"))
                      (incf brace-depth))
                     ((and (eq kind :punctuator) (string= lex "{"))
                      (when (plusp brace-depth) (decf brace-depth)))
                     ((and (zerop brace-depth)
                           (eq kind :identifier)
                           (string= lex ident)
                           (< (1+ i) n)
                           (eq (token-kind (aref tokens (1+ i))) :punctuator)
                           (string= (token-lexeme (aref tokens (1+ i))) ":")
                           (or (zerop i)
                               (not (and (eq (token-kind (aref tokens (1- i)))
                                             :punctuator)
                                         (string= (token-lexeme (aref tokens (1- i)))
                                                  ".")))))
                      (let ((t-start-idx (+ i 2))
                            (p-depth 0)
                            (b-depth 0)
                            (k-depth 0)
                            (a-depth 0)
                            (t-end-idx nil))
                        (when (< t-start-idx n)
                          (loop for j from t-start-idx below n
                                for jtok = (aref tokens j)
                                for jkind = (token-kind jtok)
                                for jlex = (token-lexeme jtok)
                                do (cond
                                     ((and (zerop p-depth) (zerop b-depth)
                                           (zerop k-depth) (zerop a-depth)
                                           (or (and (eq jkind :punctuator)
                                                    (member jlex '("," ")" "=" "=>" "}" ";")
                                                            :test #'string=))
                                               (and (eq jkind :identifier)
                                                    (string= jlex "in"))))
                                      (return))
                                     ((and (eq jkind :punctuator) (string= jlex "("))
                                      (incf p-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex ")"))
                                      (decf p-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex "{"))
                                      (incf b-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex "}"))
                                      (decf b-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex "["))
                                      (incf k-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex "]"))
                                      (decf k-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex "<"))
                                      (incf a-depth) (setf t-end-idx j))
                                     ((and (eq jkind :punctuator) (string= jlex ">"))
                                      (when (plusp a-depth) (decf a-depth))
                                      (setf t-end-idx j))
                                     (t (setf t-end-idx j))))
                          (when t-end-idx
                            (let ((c-start (lsp-token-char-start
                                            prefix-src (aref tokens t-start-idx)))
                                  (c-end (lsp-token-char-end
                                          prefix-src (aref tokens t-end-idx))))
                              (when (and c-start c-end (< c-start c-end))
                                (return-from lsp-surface-type-annotation-for-ident
                                  (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                               (subseq prefix-src c-start c-end))))))))))))
        ;; Pass 2: Unannotated lambda parameter on `fnName = (p0, ident, ...) =>`
        ;;         resolved via `fnName`'s separated/inline function signature
        (let ((brace-depth 0))
          (loop for i from (1- n) downto 0
                for tok = (aref tokens i)
                for kind = (token-kind tok)
                for lex = (token-lexeme tok)
                do (cond
                     ((and (eq kind :punctuator) (string= lex "}"))
                      (incf brace-depth))
                     ((and (eq kind :punctuator) (string= lex "{"))
                      (when (plusp brace-depth) (decf brace-depth)))
                     ((and (zerop brace-depth)
                           (eq kind :punctuator)
                           (string= lex "=>")
                           (plusp i))
                      (let ((param-index nil)
                            (before-params-idx nil))
                        (cond
                          ((and (eq (token-kind (aref tokens (1- i))) :identifier)
                                (string= (token-lexeme (aref tokens (1- i))) ident))
                           (setf param-index 0
                                 before-params-idx (- i 2)))
                          ((and (eq (token-kind (aref tokens (1- i))) :punctuator)
                                (string= (token-lexeme (aref tokens (1- i))) ")"))
                           (let ((p-depth 1)
                                 (open-p nil))
                             (loop for j from (- i 2) downto 0
                                   for jtok = (aref tokens j)
                                   do (cond
                                        ((and (eq (token-kind jtok) :punctuator)
                                              (string= (token-lexeme jtok) ")"))
                                         (incf p-depth))
                                        ((and (eq (token-kind jtok) :punctuator)
                                              (string= (token-lexeme jtok) "("))
                                         (decf p-depth)
                                         (when (zerop p-depth)
                                           (setf open-p j)
                                           (return)))))
                             (when open-p
                               (let ((cur-param 0)
                                     (inner-depth 0))
                                 (loop for j from (1+ open-p) below (1- i)
                                       for jtok = (aref tokens j)
                                       for jkind = (token-kind jtok)
                                       for jlex = (token-lexeme jtok)
                                       do (cond
                                            ((and (eq jkind :punctuator)
                                                  (member jlex '("(" "{" "[") :test #'string=))
                                             (incf inner-depth))
                                            ((and (eq jkind :punctuator)
                                                  (member jlex '(")" "}" "]") :test #'string=))
                                             (when (plusp inner-depth) (decf inner-depth)))
                                            ((and (zerop inner-depth)
                                                  (eq jkind :punctuator)
                                                  (string= jlex ","))
                                             (incf cur-param))
                                            ((and (zerop inner-depth)
                                                  (eq jkind :identifier)
                                                  (string= jlex ident)
                                                  (or (= j (1+ open-p))
                                                      (and (eq (token-kind (aref tokens (1- j)))
                                                               :punctuator)
                                                           (string= (token-lexeme (aref tokens (1- j)))
                                                                    ","))))
                                             (setf param-index cur-param
                                                   before-params-idx (1- open-p))
                                             (return)))))))))
                        (when (and param-index before-params-idx (>= before-params-idx 1)
                                   (eq (token-kind (aref tokens before-params-idx)) :punctuator)
                                   (member (token-lexeme (aref tokens before-params-idx))
                                           '("=" "<-") :test #'string=))
                          ;; Walk past optional `: <Type>` before `=` to find binding name
                          (let* ((lhs-idx (1- before-params-idx))
                                 (fn-name
                                   (when (and (>= lhs-idx 0)
                                              (eq (token-kind (aref tokens lhs-idx)) :identifier))
                                     (token-lexeme (aref tokens lhs-idx)))))
                            (when fn-name
                              (let ((ptype (lsp-surface-function-param-type-text
                                            source fn-name param-index cursor-line)))
                                (when ptype
                                  (return-from lsp-surface-type-annotation-for-ident
                                    ptype)))))))))))))))

(defun lsp-split-dotted-name (text)
  (let ((parts nil)
        (start 0)
        (len (length text)))
    (loop for i from 0 to len
          when (or (= i len) (char= (char text i) #\.))
            do (let ((part (string-trim '(#\Space #\Tab) (subseq text start i))))
                 (when (plusp (length part))
                   (push part parts)))
               (setf start (1+ i)))
    (nreverse parts)))

(defun lsp-find-closing-brace-or-line-end (source open-brace)
  (let ((len (length source))
        (depth 0)
        (in-str nil)
        (esc nil))
    (loop for i from open-brace below len
          for ch = (char source i)
          do (cond
               (esc (setf esc nil))
               ((and in-str (char= ch #\\)) (setf esc t))
               ((char= ch #\") (setf in-str (not in-str)))
               (in-str nil)
               ((char= ch #\{) (incf depth))
               ((char= ch #\})
                (decf depth)
                (when (zerop depth)
                  (return (1+ i)))))
          finally (return (or (position #\NewLine source :start open-brace) len)))))

(defun lsp-record-fields-for-spread-base
    (server document source open-brace spread-base cursor-line)
  (let* ((parts (lsp-split-dotted-name spread-base))
         (root (first parts))
         (rest-parts (rest parts))
         (module-name (lsp-document-module-name document)))
    (when root
      ;; 1. Try surface annotation / function signature resolution (works even on incomplete `if`/`match`)
      (let* ((root-type
               (lsp-surface-type-annotation-for-ident
                source open-brace root cursor-line))
             (fields
               (when root-type
                 (lsp-record-fields-for-type-text
                  server document source root-type cursor-line))))
        (when fields
          (let ((cur-fields fields))
            (dolist (field-name rest-parts)
              (let ((found (find field-name cur-fields
                                 :key #'first :test #'string=)))
                (setf cur-fields
                      (when (and found (second found))
                        (lsp-record-fields-for-type-text
                         server document source (second found) cursor-line)))))
            (when cur-fields
              (return-from lsp-record-fields-for-spread-base cur-fields)))))
      ;; 2. Semantic probe fallback: replace `{ ...spread-base, ... }` with `spread-base`
      ;;    so unannotated `let` bindings and inferred locals elaborate cleanly
      (let* ((close-end (lsp-find-closing-brace-or-line-end source open-brace))
             (probe-source
               (concatenate 'string
                            (subseq source 0 open-brace)
                            spread-base
                            (subseq source close-end)))
             (probe-analysis
               (handler-case
                   (lsp-analyze-source-for-document server document probe-source)
                 (error () nil)))
             (local-bindings
               (when probe-analysis
                 (multiple-value-bind (probe-line probe-character)
                     (lsp-text-end-position (subseq probe-source 0 open-brace))
                   (lsp-local-bindings-at
                    probe-analysis probe-source probe-line probe-character))))
             (core-fields
               (when probe-analysis
                 (lsp-record-fields-for-receiver
                  server probe-analysis spread-base local-bindings))))
        (when core-fields
          (loop for field in core-fields
                collect (list (core-field-name field)
                              (lsp-format-core-signature
                               (core-field-type field) module-name)
                              nil)))))))

(defun lsp-record-field-completion-result (server document source line character)
  (multiple-value-bind (open-brace prefix used-names spread-base)
      (lsp-record-brace-context source line character)
    (when open-brace
      (let ((fields
              (or (lsp-record-expected-fields-before-brace
                   server document source open-brace line)
                  (when spread-base
                    (lsp-record-fields-for-spread-base
                     server document source open-brace spread-base line)))))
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
    ((surface-lambda-p node)
     (lsp-surface-extract-choice-constructors
      (surface-lambda-body node) type-name all-bindings visited))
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

(defun lsp-function-param-type-name (type-text &optional (param-index 0))
  "Extract the base type name of parameter PARAM-INDEX from a function type string
such as 'Sexpr -> String', '(Sexpr, Maybe(Int)) -> String', or '<A: Type>(List(A)) -> Int'."
  (when (and (stringp type-text) (plusp (length type-text))
             (integerp param-index) (>= param-index 0))
    (let* ((trimmed (lsp-strip-type-modifiers type-text))
           (len (length trimmed))
           (pos 0))
      ;; Skip leading `<...>` implicit parameter group(s)
      (loop while (and (< pos len) (char= (char trimmed pos) #\<))
            do (let ((depth 0))
                 (loop while (< pos len)
                       for ch = (char trimmed pos)
                       do (cond
                            ((char= ch #\<) (incf depth))
                            ((char= ch #\>)
                             (decf depth)
                             (incf pos)
                             (when (zerop depth) (return))))
                          (incf pos))
                 (loop while (and (< pos len)
                                  (member (char trimmed pos)
                                          '(#\Space #\Tab #\NewLine #\Return)))
                       do (incf pos))))
      (let* ((rest (subseq trimmed pos))
             (rlen (length rest))
             (p 0) (b 0) (k 0) (a 0)
             (arrow-pos nil))
        (loop for i from 0 below (1- rlen)
              for ch = (char rest i)
              do (cond
                   ((char= ch #\() (incf p))
                   ((char= ch #\)) (when (plusp p) (decf p)))
                   ((char= ch #\{) (incf b))
                   ((char= ch #\}) (when (plusp b) (decf b)))
                   ((char= ch #\[) (incf k))
                   ((char= ch #\]) (when (plusp k) (decf k)))
                   ((char= ch #\<) (incf a))
                   ((char= ch #\>) (when (plusp a) (decf a)))
                   ((and (zerop p) (zerop b) (zerop k) (zerop a)
                         (char= ch #\-) (char= (char rest (1+ i)) #\>))
                    (setf arrow-pos i)
                    (return))))
        (when arrow-pos
          (let* ((lhs (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                   (subseq rest 0 arrow-pos)))
                 (llen (length lhs))
                 (param-text
                   (cond
                     ((and (>= llen 2)
                           (char= (char lhs 0) #\()
                           (char= (char lhs (1- llen)) #\)))
                      (let ((parts (lsp-split-top-level-args
                                    (subseq lhs 1 (1- llen)))))
                        (and (< param-index (length parts))
                             (nth param-index parts))))
                     ((zerop param-index) lhs)
                     (t nil))))
            (when (and param-text (plusp (length param-text)))
              ;; Strip optional `name:` parameter label at top level
              (let ((colon-pos nil)
                    (cp 0) (cb 0) (ck 0) (ca 0))
                (loop for i from 0 below (length param-text)
                      for ch = (char param-text i)
                      do (cond
                           ((char= ch #\() (incf cp))
                           ((char= ch #\)) (when (plusp cp) (decf cp)))
                           ((char= ch #\{) (incf cb))
                           ((char= ch #\}) (when (plusp cb) (decf cb)))
                           ((char= ch #\[) (incf ck))
                           ((char= ch #\]) (when (plusp ck) (decf ck)))
                           ((char= ch #\<) (incf ca))
                           ((char= ch #\>) (when (plusp ca) (decf ca)))
                           ((and (zerop cp) (zerop cb) (zerop ck) (zerop ca)
                                 (char= ch #\:))
                            (setf colon-pos i)
                            (return))))
                (lsp-extract-leading-type-name
                 (if colon-pos
                     (subseq param-text (1+ colon-pos))
                     param-text))))))))))

(defun lsp-resolve-choice-constructors-for-type
    (server document source type-name &optional skip-line)
  (declare (ignore document))
  (when (and (stringp type-name) (plusp (length type-name)))
    (or (lsp-surface-choice-constructors-for-name source type-name skip-line)
        (let* ((index (lsp-server-workspace server))
               (entries (and index (lsp-resolve-workspace-entries index type-name)))
               (entry (first entries)))
          (or (when entry
                (or (lsp-choice-constructors-from-core-type
                     (lsp-workspace-entry-expansion entry) type-name index)
                    (let ((entry-source (lsp-entry-source-text server entry)))
                      (when entry-source
                        (lsp-surface-choice-constructors-for-name
                         entry-source type-name)))))
              (let* ((snapshot (prelude-snapshot-for-source *prelude-source*))
                     (env (and snapshot
                               (elaboration-state-snapshot-global-env
                                (prelude-snapshot-state snapshot))))
                     (def (and env (lookup-core-definition
                                    env (format nil "std:~A" type-name)))))
                (when (and def (core-definition-body def))
                  (lsp-choice-constructors-from-core-type
                   (core-definition-body def) type-name index))))))))

(defun lsp-match-scrutinees-before-brace (source open-brace)
  "If '{' at OPEN-BRACE opens a `match (e1, ...) { ... }` block,
return the list of scrutinee expression strings."
  (let* ((before (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                    (subseq source 0 open-brace)))
         (blen (length before)))
    (when (and (plusp blen)
               (char= (char before (1- blen)) #\)))
      (let ((depth 0)
            (open-p nil)
            (in-str nil)
            (in-chr nil))
        (loop for i from (1- blen) downto 0
              for ch = (char before i)
              do (cond
                   ((and (or in-str in-chr) (plusp i)
                         (char= (char before (1- i)) #\\))
                    nil)
                   ((and (not in-chr) (char= ch #\"))
                    (setf in-str (not in-str)))
                   ((and (not in-str) (char= ch #\'))
                    (setf in-chr (not in-chr)))
                   ((or in-str in-chr) nil)
                   ((char= ch #\)) (incf depth))
                   ((char= ch #\()
                    (decf depth)
                    (when (zerop depth)
                      (setf open-p i)
                      (return)))))
        (when open-p
          (let* ((head (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                          (subseq before 0 open-p)))
                 (hlen (length head)))
            (when (and (>= hlen 5)
                       (string= "match" head :start2 (- hlen 5))
                       (or (= hlen 5)
                           (not (lsp-member-identifier-char-p
                                 (char head (- hlen 6))))))
              (lsp-split-top-level-args
               (subseq before (1+ open-p) (1- blen))))))))))

(defun lsp-extract-leading-type-name (type-text)
  (let* ((clean (lsp-strip-type-modifiers type-text))
         (len (length clean))
         (end 0))
    (loop while (and (< end len)
                     (lsp-member-identifier-char-p (char clean end)))
          do (incf end))
    (when (plusp end)
      (subseq clean 0 end))))

(defun lsp-resolve-expr-base-type-name
    (server document source open-brace expr-text cursor-line)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\NewLine #\Return)
                               (or expr-text "")))
         (parts (lsp-split-dotted-name trimmed)))
    (when (and parts
               (every (lambda (p)
                        (and (plusp (length p))
                             (every #'lsp-member-identifier-char-p p)))
                      parts))
      (let* ((root (first parts))
             (rest-parts (rest parts))
             (cur-type
               (or (lsp-surface-type-annotation-for-ident
                    source open-brace root cursor-line)
                   (let* ((index (lsp-server-workspace server))
                          (entry (first (lsp-resolve-workspace-entries index root)))
                          (sig (and entry (lsp-workspace-entry-signature entry))))
                     (when sig
                       (lsp-format-core-signature
                        sig (lsp-document-module-name document)))))))
        (when cur-type
          (dolist (fname rest-parts)
            (let* ((fields (lsp-record-fields-for-type-text
                            server document source cur-type cursor-line))
                   (found (find fname fields :key #'first :test #'string=)))
              (setf cur-type (and found (second found)))))
          (when cur-type
            (lsp-extract-leading-type-name cur-type)))))))

(defun lsp-extract-pattern-binder-names (tokens start end)
  (let ((names nil)
        (i start))
    (loop while (< i end)
          for tok = (aref tokens i)
          for kind = (token-kind tok)
          for lex = (token-lexeme tok)
          do (cond
               ;; Skip type annotation after ':'
               ((and (eq kind :punctuator) (string= lex ":"))
                (incf i)
                (let ((p 0) (b 0) (k 0) (a 0))
                  (loop while (< i end)
                        for jtok = (aref tokens i)
                        for jk = (token-kind jtok)
                        for jl = (token-lexeme jtok)
                        do (cond
                             ((and (zerop p) (zerop b) (zerop k) (zerop a)
                                   (eq jk :punctuator)
                                   (member jl '("," ")" "=" "=>" "}") :test #'string=))
                              (return))
                             ((and (eq jk :punctuator) (string= jl "(")) (incf p))
                             ((and (eq jk :punctuator) (string= jl ")")) (when (plusp p) (decf p)))
                             ((and (eq jk :punctuator) (string= jl "{")) (incf b))
                             ((and (eq jk :punctuator) (string= jl "}")) (when (plusp b) (decf b)))
                             ((and (eq jk :punctuator) (string= jl "[")) (incf k))
                             ((and (eq jk :punctuator) (string= jl "]")) (when (plusp k) (decf k)))
                             ((and (eq jk :punctuator) (string= jl "<")) (incf a))
                             ((and (eq jk :punctuator) (string= jl ">")) (when (plusp a) (decf a))))
                           (incf i))))
               ;; Skip constructor name right after '@'
               ((and (eq kind :punctuator) (string= lex "@"))
                (incf i)
                (when (and (< i end)
                           (eq (token-kind (aref tokens i)) :identifier))
                  (incf i)))
               ;; Record pattern rename `var = field`: skip `field` after `=`
               ((and (eq kind :punctuator) (string= lex "="))
                (incf i)
                (when (and (< i end)
                           (eq (token-kind (aref tokens i)) :identifier))
                  (incf i)))
               ((and (eq kind :identifier)
                     (not (string= lex "_"))
                     (not (member lex *lsp-keywords* :test #'string=)))
                (pushnew lex names :test #'string=)
                (incf i))
               (t (incf i))))
    (nreverse names)))

(defun lsp-surface-local-names-at (source line character)
  "Syntax-tolerant token scan collecting enclosing lambda/match/let local names
before CURSOR, even when the enclosing definition has a parse error."
  (when (and (stringp source) (integerp line) (integerp character))
    (let* ((cursor (lsp-position-to-char-index source line character))
           (prefix-src (subseq source 0 cursor)))
      (multiple-value-bind (raw-tokens docs errors)
          (tokenize-recovering prefix-src)
        (declare (ignore docs errors))
        (let* ((tokens (coerce
                        (loop for tok across raw-tokens
                              unless (eq (token-kind tok) :eof)
                                collect tok)
                        'vector))
               (n (length tokens))
               (names nil)
               (brace-depth 0)
               (paren-depth 0)
               (bracket-depth 0)
               (skip-sibling-branch-p nil))
          (flet ((add-name (nm)
                   (when (and (stringp nm) (plusp (length nm))
                              (not (string= nm "_"))
                              (not (member nm *lsp-keywords* :test #'string=)))
                     (pushnew nm names :test #'string=))))
            (loop for i from (1- n) downto 0
                  for tok = (aref tokens i)
                  for kind = (token-kind tok)
                  for lex = (token-lexeme tok)
                  do (cond
                       ((and (eq kind :punctuator) (string= lex "}"))
                        (incf brace-depth))
                       ((and (eq kind :punctuator) (string= lex "{"))
                        (if (plusp brace-depth)
                            (decf brace-depth)
                            (setf skip-sibling-branch-p nil)))
                       ((and (eq kind :punctuator) (string= lex ")"))
                        (incf paren-depth))
                       ((and (eq kind :punctuator) (string= lex "("))
                        (if (plusp paren-depth)
                            (decf paren-depth)
                            (setf skip-sibling-branch-p nil)))
                       ((and (eq kind :punctuator) (string= lex "]"))
                        (incf bracket-depth))
                       ((and (eq kind :punctuator) (string= lex "["))
                        (if (plusp bracket-depth)
                            (decf bracket-depth)
                            (setf skip-sibling-branch-p nil)))
                       ((and (zerop brace-depth)
                             (zerop paren-depth)
                             (zerop bracket-depth))
                        (cond
                          ;; Sibling branch/field separator inside enclosing `{ ... }` or `<|` chain
                          ((and (eq kind :punctuator)
                                (member lex '("," "<|") :test #'string=))
                           (setf skip-sibling-branch-p t))
                          ;; Enclosing lambda or match branch `... =>`
                          ((and (not skip-sibling-branch-p)
                                (eq kind :punctuator)
                                (string= lex "=>")
                                (plusp i))
                           (let ((prev (aref tokens (1- i))))
                             (cond
                               ((and (eq (token-kind prev) :identifier)
                                     (not (and (>= i 2)
                                               (eq (token-kind (aref tokens (- i 2))) :punctuator)
                                               (string= (token-lexeme (aref tokens (- i 2))) "@"))))
                                (add-name (token-lexeme prev)))
                               ((and (eq (token-kind prev) :punctuator)
                                     (string= (token-lexeme prev) ")"))
                                (let ((p 1) (open-p nil))
                                  (loop for j from (- i 2) downto 0
                                        for jtok = (aref tokens j)
                                        do (cond
                                             ((and (eq (token-kind jtok) :punctuator)
                                                   (string= (token-lexeme jtok) ")"))
                                              (incf p))
                                             ((and (eq (token-kind jtok) :punctuator)
                                                   (string= (token-lexeme jtok) "("))
                                              (decf p)
                                              (when (zerop p)
                                                (setf open-p j)
                                                (return)))))
                                  (when open-p
                                    (dolist (nm (lsp-extract-pattern-binder-names
                                                 tokens (1+ open-p) (1- i)))
                                      (add-name nm))))))))
                          ;; Completed `let <pat> = ... in` before cursor
                          ((and (not skip-sibling-branch-p)
                                (eq kind :identifier)
                                (string= lex "in"))
                           (let ((let-idx nil)
                                 (eq-idx nil)
                                 (ld 0) (bd 0) (pd 0))
                             (loop for j from (1- i) downto 0
                                   for jtok = (aref tokens j)
                                   for jk = (token-kind jtok)
                                   for jl = (token-lexeme jtok)
                                   do (cond
                                        ((and (eq jk :punctuator) (string= jl "}")) (incf bd))
                                        ((and (eq jk :punctuator) (string= jl "{"))
                                         (if (plusp bd) (decf bd) (return)))
                                        ((and (eq jk :punctuator) (string= jl ")")) (incf pd))
                                        ((and (eq jk :punctuator) (string= jl "("))
                                         (if (plusp pd) (decf pd) (return)))
                                        ((and (zerop bd) (zerop pd) (eq jk :identifier) (string= jl "in"))
                                         (incf ld))
                                        ((and (zerop bd) (zerop pd) (eq jk :identifier) (string= jl "let"))
                                         (if (plusp ld)
                                             (decf ld)
                                             (progn (setf let-idx j) (return))))))
                             (when let-idx
                               (let ((p 0) (b 0))
                                 (loop for j from (1+ let-idx) below i
                                       for jtok = (aref tokens j)
                                       for jk = (token-kind jtok)
                                       for jl = (token-lexeme jtok)
                                       do (cond
                                            ((and (eq jk :punctuator) (string= jl "(")) (incf p))
                                            ((and (eq jk :punctuator) (string= jl ")")) (when (plusp p) (decf p)))
                                            ((and (eq jk :punctuator) (string= jl "{")) (incf b))
                                            ((and (eq jk :punctuator) (string= jl "}")) (when (plusp b) (decf b)))
                                            ((and (zerop p) (zerop b)
                                                  (eq jk :punctuator)
                                                  (string= jl "="))
                                             (setf eq-idx j)
                                             (return)))))
                               (when eq-idx
                                 (let ((pat-start (if (and (< (1+ let-idx) eq-idx)
                                                           (eq (token-kind (aref tokens (1+ let-idx))) :punctuator)
                                                           (string= (token-lexeme (aref tokens (1+ let-idx))) "!"))
                                                      (+ let-idx 2)
                                                      (1+ let-idx))))
                                   (dolist (nm (lsp-extract-pattern-binder-names
                                                tokens pat-start eq-idx))
                                     (add-name nm)))))))
                          ;; Stop at column-1 top-level item header so previous definitions don't leak
                          ((and (= (token-column tok) 1)
                                (eq kind :identifier)
                                (or (member lex '("impl" "export" "import" "mutual")
                                            :test #'string=)
                                    (and (< (1+ i) n)
                                         (eq (token-kind (aref tokens (1+ i))) :punctuator)
                                         (member (token-lexeme (aref tokens (1+ i)))
                                                 '("=" "<-" ":") :test #'string=))))
                           (return))))))
          (nreverse names)))))))

(defun lsp-surface-in-scope-bindings-at (source line character)
  "Collect (name kind detail doc) for top-level/mutual bindings in scope at
(LINE, CHARACTER), including recursive `<-` self-bindings and `mutual` siblings
even when their bodies fail elaboration or parsing."
  (when (and (stringp source) (integerp line) (integerp character))
    (let* ((cursor-line (1+ line))
           (cursor (lsp-position-to-char-index source line character))
           (program (handler-case
                        (multiple-value-bind (p docs le pe)
                            (parse-program-recovering-raw source)
                          (declare (ignore docs le pe))
                          p)
                      (error () nil)))
           (sig-map (make-hash-table :test #'equal))
           (results nil)
           (seen (make-hash-table :test #'equal)))
      (labels ((register-sig (sig)
                 (setf (gethash (surface-signature-name sig) sig-map)
                       (cons (surface-signature-annotation sig)
                             (surface-signature-documentation sig))))
               (unwrap-ann (ann)
                 (loop while (or (surface-total-p ann)
                                 (surface-multiplicity-p ann))
                       do (setf ann (if (surface-total-p ann)
                                        (surface-total-type ann)
                                        (surface-multiplicity-type ann))))
                 ann)
               (binding-kind (ann val)
                 (cond
                   ((or (surface-choice-p val)
                        (surface-combination-type-p val)
                        (surface-interface-p val)
                        (surface-newtype-p val))
                    7)
                   ((or (surface-function-type-p (unwrap-ann ann))
                        (surface-lambda-p val)
                        (surface-branches-p val))
                    3)
                   (t 6)))
               (add-binding (binding)
                 (let ((name (surface-binding-name binding)))
                   (when (and (stringp name) (plusp (length name))
                              (not (gethash name seen)))
                     (setf (gethash name seen) t)
                     (let* ((sig-entry (gethash name sig-map))
                            (ann (or (surface-binding-annotation binding)
                                     (car sig-entry)))
                            (doc (or (surface-binding-documentation binding)
                                     (cdr sig-entry)))
                            (detail (when ann (lsp-surface-display ann)))
                            (kind (binding-kind ann (surface-binding-value binding))))
                       (push (list name kind detail doc) results))))))
        (when program
          ;; Pass 1: collect separated signatures
          (dolist (item (surface-program-items program))
            (cond
              ((surface-signature-p item) (register-sig item))
              ((surface-mutual-p item)
               (dolist (child (surface-mutual-items item))
                 (when (surface-signature-p child)
                   (register-sig child))))))
          ;; Pass 2: collect in-scope bindings (earlier, recursive self, or mutual siblings)
          (dolist (item (surface-program-items program))
            (cond
              ((surface-binding-p item)
               (let ((span (surface-binding-span item)))
                 (when (and span
                            (or (< (span-end-line span) cursor-line)
                                (and (<= (span-start-line span) cursor-line)
                                     (<= cursor-line (span-end-line span))
                                     (surface-binding-recursive-p item))))
                   (add-binding item))))
              ((surface-mutual-p item)
               (let ((span (surface-mutual-span item)))
                 (when (and span (<= (span-start-line span) cursor-line))
                   (dolist (child (surface-mutual-items item))
                     (when (surface-binding-p child)
                       (add-binding child)))))))))
        ;; Pass 3: token fallback when the enclosing recursive `<-` binding has a parse error
        (let ((prefix-src (subseq source 0 cursor)))
          (multiple-value-bind (raw-tokens docs errors)
              (tokenize-recovering prefix-src)
            (declare (ignore docs errors))
            (let* ((tokens (coerce
                            (loop for tok across raw-tokens
                                  unless (eq (token-kind tok) :eof)
                                    collect tok)
                            'vector))
                   (n (length tokens))
                   (bd 0) (pd 0) (kd 0))
              (loop for i from (1- n) downto 0
                    for tok = (aref tokens i)
                    for kind = (token-kind tok)
                    for lex = (token-lexeme tok)
                    do (cond
                         ((and (eq kind :punctuator) (string= lex "}")) (incf bd))
                         ((and (eq kind :punctuator) (string= lex "{"))
                          (when (plusp bd) (decf bd)))
                         ((and (eq kind :punctuator) (string= lex ")")) (incf pd))
                         ((and (eq kind :punctuator) (string= lex "("))
                          (when (plusp pd) (decf pd)))
                         ((and (eq kind :punctuator) (string= lex "]")) (incf kd))
                         ((and (eq kind :punctuator) (string= lex "["))
                          (when (plusp kd) (decf kd)))
                         ((and (zerop bd) (zerop pd) (zerop kd)
                               (= (token-column tok) 1)
                               (eq kind :identifier)
                               (< (1+ i) n))
                          (let ((next (aref tokens (1+ i))))
                            (cond
                              ;; `fnName <- ...`
                              ((and (eq (token-kind next) :punctuator)
                                    (string= (token-lexeme next) "<-"))
                               (unless (gethash lex seen)
                                 (setf (gethash lex seen) t)
                                 (let* ((sig-entry (gethash lex sig-map))
                                        (detail (when (car sig-entry)
                                                  (lsp-surface-display (car sig-entry))))
                                        (doc (cdr sig-entry)))
                                   (push (list lex 3 detail doc) results)))
                               (return))
                              ;; `fnName: <Type> <- ...` (inline signature + `<-`)
                              ((and (eq (token-kind next) :punctuator)
                                    (string= (token-lexeme next) ":"))
                               (let ((arrow-idx nil)
                                     (ep 0) (eb 0) (ek 0) (ea 0))
                                 (loop for j from (+ i 2) below n
                                       for jtok = (aref tokens j)
                                       for jk = (token-kind jtok)
                                       for jl = (token-lexeme jtok)
                                       do (cond
                                            ((and (eq jk :punctuator) (string= jl "(")) (incf ep))
                                            ((and (eq jk :punctuator) (string= jl ")")) (when (plusp ep) (decf ep)))
                                            ((and (eq jk :punctuator) (string= jl "{")) (incf eb))
                                            ((and (eq jk :punctuator) (string= jl "}")) (when (plusp eb) (decf eb)))
                                            ((and (eq jk :punctuator) (string= jl "[")) (incf ek))
                                            ((and (eq jk :punctuator) (string= jl "]")) (when (plusp ek) (decf ek)))
                                            ((and (eq jk :punctuator) (string= jl "<")) (incf ea))
                                            ((and (eq jk :punctuator) (string= jl ">")) (when (plusp ea) (decf ea)))
                                            ((and (zerop ep) (zerop eb) (zerop ek) (zerop ea)
                                                  (eq jk :punctuator)
                                                  (member jl '("<-" "=") :test #'string=))
                                             (when (string= jl "<-")
                                               (setf arrow-idx j))
                                             (return))))
                                 (when (and arrow-idx (not (gethash lex seen)))
                                   (setf (gethash lex seen) t)
                                   (let* ((t-start (lsp-token-char-end prefix-src next))
                                          (t-end (lsp-token-char-start prefix-src (aref tokens arrow-idx)))
                                          (detail (when (and t-start t-end (< t-start t-end))
                                                    (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                                                 (subseq prefix-src t-start t-end)))))
                                     (push (list lex 3 detail nil) results))))
                               (return))
                              ;; Non-recursive `fnName = ...` — stop without adding self
                              ((and (eq (token-kind next) :punctuator)
                                    (string= (token-lexeme next) "="))
                               (return))))))))))
        (nreverse results)))))

(defun lsp-pattern-tuple-context (source at-index)
  "Determine whether '@' at AT-INDEX sits directly in a pattern, inside a tuple
pattern `(p0, @)`, or inside a nested constructor payload `@Ctor(p0, @)`.
Returns (values kind ctor-name param-index anchor-index)."
  (let ((pd 0) (bd 0) (kd 0)
        (commas 0)
        (in-str nil) (in-chr nil))
    (loop for i from (1- at-index) downto 0
          for ch = (char source i)
          do (cond
               ((and (or in-str in-chr) (plusp i)
                     (char= (char source (1- i)) #\\))
                nil)
               ((and (not in-chr) (char= ch #\"))
                (setf in-str (not in-str)))
               ((and (not in-str) (char= ch #\'))
                (setf in-chr (not in-chr)))
               ((or in-str in-chr) nil)
               ((char= ch #\)) (incf pd))
               ((char= ch #\}) (incf bd))
               ((char= ch #\]) (incf kd))
               ((char= ch #\()
                (if (plusp pd)
                    (decf pd)
                    ;; Found enclosing unclosed '(' — check if `@Ctor(`
                    (let* ((before (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                                      (subseq source 0 i)))
                           (end (length before))
                           (start end))
                      (loop while (and (plusp start)
                                       (lsp-member-identifier-char-p
                                        (char before (1- start))))
                            do (decf start))
                      (if (and (< start end) (plusp start)
                               (char= (char before (1- start)) #\@))
                          (return-from lsp-pattern-tuple-context
                            (values :ctor (subseq before start end) commas i))
                          (return-from lsp-pattern-tuple-context
                            (values :tuple nil commas i))))))
               ((char= ch #\{)
                (if (plusp bd)
                    (decf bd)
                    (return-from lsp-pattern-tuple-context
                      (values :direct nil 0 at-index))))
               ((char= ch #\[)
                (if (plusp kd)
                    (decf kd)
                    (return-from lsp-pattern-tuple-context
                      (values :direct nil 0 at-index))))
               ((and (zerop pd) (zerop bd) (zerop kd))
                (cond
                  ((char= ch #\,) (incf commas))
                  ((or (char= ch #\;)
                       (char= ch #\=)
                       (and (char= ch #\|) (plusp i)
                            (char= (char source (1- i)) #\<))
                       (and (char= ch #\>) (plusp i)
                            (member (char source (1- i)) '(#\= #\|)))
                       (and (char= ch #\-) (plusp i)
                            (char= (char source (1- i)) #\<)))
                   (return-from lsp-pattern-tuple-context
                     (values :direct nil 0 at-index)))))))
    (values :direct nil 0 at-index)))

(defun lsp-else-bang-scrutinee-before-brace (source open-brace)
  "If '{' at OPEN-BRACE opens `let! <pat> = <expr> else! { ... }`,
return the `<expr>` scrutinee string."
  (let* ((before (string-right-trim '(#\Space #\Tab #\NewLine #\Return)
                                    (subseq source 0 open-brace)))
         (blen (length before)))
    (when (and (>= blen 5)
               (string= "else!" before :start2 (- blen 5))
               (or (= blen 5)
                   (not (lsp-member-identifier-char-p (char before (- blen 6))))))
      (let ((prefix-src (subseq before 0 (- blen 5))))
        (multiple-value-bind (raw-tokens docs errors)
            (tokenize-recovering prefix-src)
          (declare (ignore docs errors))
          (let* ((tokens (coerce
                          (loop for tok across raw-tokens
                                unless (eq (token-kind tok) :eof)
                                  collect tok)
                          'vector))
                 (n (length tokens))
                 (bd 0) (pd 0) (kd 0) (ld 0))
            (loop for i from (1- n) downto 0
                  for tok = (aref tokens i)
                  for kind = (token-kind tok)
                  for lex = (token-lexeme tok)
                  do (cond
                       ((and (eq kind :punctuator) (string= lex "}")) (incf bd))
                       ((and (eq kind :punctuator) (string= lex "{"))
                        (if (plusp bd) (decf bd) (return nil)))
                       ((and (eq kind :punctuator) (string= lex ")")) (incf pd))
                       ((and (eq kind :punctuator) (string= lex "("))
                        (if (plusp pd) (decf pd) (return nil)))
                       ((and (eq kind :punctuator) (string= lex "]")) (incf kd))
                       ((and (eq kind :punctuator) (string= lex "["))
                        (if (plusp kd) (decf kd) (return nil)))
                       ((and (zerop bd) (zerop pd) (zerop kd))
                        (cond
                          ((and (eq kind :identifier) (string= lex "in"))
                           (incf ld))
                          ((and (eq kind :identifier) (string= lex "let"))
                           (if (plusp ld) (decf ld) (return nil)))
                          ((and (zerop ld)
                                (eq kind :punctuator)
                                (string= lex "="))
                           (let ((eq-end (lsp-token-char-end prefix-src tok)))
                             (when eq-end
                               (return (string-trim
                                        '(#\Space #\Tab #\NewLine #\Return)
                                        (subseq prefix-src eq-end))))))))))))))))

(defun lsp-pipeline-scrutinee-before (source anchor)
  "If pattern position at ANCHOR is the target of `<expr> |> ...`, return `<expr>`."
  (let ((prefix-src (subseq source 0 anchor)))
    (multiple-value-bind (raw-tokens docs errors)
        (tokenize-recovering prefix-src)
      (declare (ignore docs errors))
      (let* ((tokens (coerce
                      (loop for tok across raw-tokens
                            unless (eq (token-kind tok) :eof)
                              collect tok)
                      'vector))
             (n (length tokens))
             (bd 0) (pd 0) (kd 0) (ld 0))
        (loop for i from (1- n) downto 0
              for tok = (aref tokens i)
              for kind = (token-kind tok)
              for lex = (token-lexeme tok)
              do (cond
                   ((and (eq kind :punctuator) (string= lex "}")) (incf bd))
                   ((and (eq kind :punctuator) (string= lex "{"))
                    (if (plusp bd) (decf bd) (return nil)))
                   ((and (eq kind :punctuator) (string= lex ")")) (incf pd))
                   ((and (eq kind :punctuator) (string= lex "("))
                    (when (plusp pd) (decf pd)))
                   ((and (eq kind :punctuator) (string= lex "]")) (incf kd))
                   ((and (eq kind :punctuator) (string= lex "["))
                    (if (plusp kd) (decf kd) (return nil)))
                   ((and (zerop bd) (zerop pd) (zerop kd))
                    (cond
                      ((and (eq kind :identifier) (string= lex "in"))
                       (incf ld))
                      ((and (eq kind :identifier) (string= lex "let"))
                       (if (plusp ld) (decf ld) (return nil)))
                      ((and (zerop ld)
                            (eq kind :punctuator)
                            (member lex '("=" "<-") :test #'string=))
                       (return nil))
                      ((and (zerop ld)
                            (eq kind :punctuator)
                            (string= lex "|>")
                            (plusp i))
                       (let* ((pipe-start (lsp-token-char-start prefix-src tok))
                              (expr-start 0)
                              (epd 0) (ebd 0) (ekd 0))
                         (loop for j from (1- i) downto 0
                               for jtok = (aref tokens j)
                               for jk = (token-kind jtok)
                               for jl = (token-lexeme jtok)
                               do (cond
                                    ((and (eq jk :punctuator) (string= jl ")")) (incf epd))
                                    ((and (eq jk :punctuator) (string= jl "("))
                                     (if (plusp epd)
                                         (decf epd)
                                         (progn
                                           (setf expr-start (lsp-token-char-end prefix-src jtok))
                                           (return))))
                                    ((and (eq jk :punctuator) (string= jl "}")) (incf ebd))
                                    ((and (eq jk :punctuator) (string= jl "{"))
                                     (if (plusp ebd)
                                         (decf ebd)
                                         (progn
                                           (setf expr-start (lsp-token-char-end prefix-src jtok))
                                           (return))))
                                    ((and (eq jk :punctuator) (string= jl "]")) (incf ekd))
                                    ((and (eq jk :punctuator) (string= jl "["))
                                     (if (plusp ekd)
                                         (decf ekd)
                                         (progn
                                           (setf expr-start (lsp-token-char-end prefix-src jtok))
                                           (return))))
                                    ((and (zerop epd) (zerop ebd) (zerop ekd)
                                          (or (and (eq jk :punctuator)
                                                   (member jl '("=>" "=" "<-" "," ";" "|>" "<|")
                                                           :test #'string=))
                                              (and (eq jk :identifier)
                                                   (member jl '("in" "then" "else")
                                                           :test #'string=))))
                                     (setf expr-start (lsp-token-char-end prefix-src jtok))
                                     (return))))
                         (when (and pipe-start (< expr-start pipe-start))
                           (return (string-trim '(#\Space #\Tab #\NewLine #\Return)
                                                (subseq prefix-src expr-start pipe-start))))))))))))))

(defun lsp-binding-pattern-type-before (source anchor param-index line)
  "Resolve parameter PARAM-INDEX's base type name from the enclosing top-level or
local binding header (`fn <- ... <| @`, `fn: T = @`, `let f: T = @`)."
  (let ((prefix-src (subseq source 0 anchor)))
    (multiple-value-bind (raw-tokens docs errors)
        (tokenize-recovering prefix-src)
      (declare (ignore docs errors))
      (let* ((tokens (coerce
                      (loop for tok across raw-tokens
                            unless (eq (token-kind tok) :eof)
                              collect tok)
                      'vector))
             (n (length tokens))
             (bd 0) (pd 0) (kd 0) (ld 0))
        (loop for i from (1- n) downto 0
              for tok = (aref tokens i)
              for kind = (token-kind tok)
              for lex = (token-lexeme tok)
              do (cond
                   ((and (eq kind :punctuator) (string= lex "}")) (incf bd))
                   ((and (eq kind :punctuator) (string= lex "{"))
                    (if (plusp bd) (decf bd) (return nil)))
                   ((and (eq kind :punctuator) (string= lex ")")) (incf pd))
                   ((and (eq kind :punctuator) (string= lex "("))
                    (if (plusp pd) (decf pd) (return nil)))
                   ((and (eq kind :punctuator) (string= lex "]")) (incf kd))
                   ((and (eq kind :punctuator) (string= lex "["))
                    (if (plusp kd) (decf kd) (return nil)))
                   ((and (zerop bd) (zerop pd) (zerop kd))
                    (cond
                      ((and (eq kind :identifier) (string= lex "in"))
                       (incf ld))
                      ((and (eq kind :identifier) (string= lex "let"))
                       (if (plusp ld) (decf ld) (return nil)))
                      ((and (zerop ld)
                            (eq kind :punctuator)
                            (member lex '("=" "<-") :test #'string=)
                            (plusp i))
                       ;; Inspect LHS right before `=` or `<-`
                       (let* ((eq-start (lsp-token-char-start prefix-src tok))
                              (colon-idx nil)
                              (lpd 0) (lbd 0) (lkd 0) (lad 0))
                         (loop for j from (1- i) downto 0
                               for jtok = (aref tokens j)
                               for jk = (token-kind jtok)
                               for jl = (token-lexeme jtok)
                               do (cond
                                    ((and (eq jk :punctuator) (string= jl ")")) (incf lpd))
                                    ((and (eq jk :punctuator) (string= jl "("))
                                     (if (plusp lpd) (decf lpd) (return)))
                                    ((and (eq jk :punctuator) (string= jl "}")) (incf lbd))
                                    ((and (eq jk :punctuator) (string= jl "{"))
                                     (if (plusp lbd) (decf lbd) (return)))
                                    ((and (eq jk :punctuator) (string= jl "]")) (incf lkd))
                                    ((and (eq jk :punctuator) (string= jl "["))
                                     (if (plusp lkd) (decf lkd) (return)))
                                    ((and (eq jk :punctuator) (string= jl ">")) (incf lad))
                                    ((and (eq jk :punctuator) (string= jl "<"))
                                     (when (plusp lad) (decf lad)))
                                    ((and (zerop lpd) (zerop lbd) (zerop lkd) (zerop lad))
                                     (cond
                                       ((and (eq jk :punctuator) (string= jl ":"))
                                        (setf colon-idx j)
                                        (return))
                                       ((or (and (eq jk :punctuator)
                                                 (member jl '("=" "<-" "=>" ";" ",")
                                                         :test #'string=))
                                            (and (eq jk :identifier)
                                                 (member jl '("let" "in" "impl" "export" "import" "mutual")
                                                         :test #'string=)))
                                        (return))))))
                         (if colon-idx
                             ;; Inline signature: `name: <Type> (= | <-) ...`
                             (let ((t-start (lsp-token-char-end
                                             prefix-src (aref tokens colon-idx))))
                               (when (and t-start eq-start (< t-start eq-start))
                                 (return (lsp-function-param-type-name
                                          (subseq prefix-src t-start eq-start)
                                          param-index))))
                             ;; Separated signature: `fnName (= | <-) ...`
                             (let ((prev (aref tokens (1- i))))
                               (when (eq (token-kind prev) :identifier)
                                 (let ((ptype (lsp-surface-function-param-type-text
                                               source (token-lexeme prev)
                                               param-index line)))
                                   (when ptype
                                     (return (lsp-extract-leading-type-name ptype)))))))))))))))))

(defun lsp-expected-pattern-type-name-at (server document source at-index line)
  "Resolve the expected choice type name for a pattern `@` at AT-INDEX across
`match (...) { ... }`, `else! { ... }`, `impl ... = { ... }`, `expr |> ...`,
and top-level/local `=` / `<-` / `<|` bindings (including inside `mutual { ... }`)."
  (multiple-value-bind (pat-kind outer-ctor param-index pat-anchor)
      (lsp-pattern-tuple-context source at-index)
    (declare (ignore outer-ctor))
    (when (eq pat-kind :ctor)
      (return-from lsp-expected-pattern-type-name-at nil))
    ;; Find innermost enclosing `{` before PAT-ANCHOR
    (let ((depth 0)
          (open-brace nil))
      (loop for i from (1- pat-anchor) downto 0
            for ch = (char source i)
            do (cond
                 ((char= ch #\}) (incf depth))
                 ((char= ch #\{)
                  (if (zerop depth)
                      (progn (setf open-brace i) (return))
                      (decf depth)))))
      ;; 1. Braced branch/impl contexts own the pattern exclusively (never fall through)
      (when open-brace
        (let ((scrutinees (lsp-match-scrutinees-before-brace source open-brace)))
          (when scrutinees
            (let ((scrutinee (nth (min param-index (1- (length scrutinees)))
                                  scrutinees)))
              (return-from lsp-expected-pattern-type-name-at
                (lsp-resolve-expr-base-type-name
                 server document source open-brace scrutinee line)))))
        (let ((else-scrutinee (lsp-else-bang-scrutinee-before-brace source open-brace)))
          (when else-scrutinee
            (return-from lsp-expected-pattern-type-name-at
              (lsp-resolve-expr-base-type-name
               server document source open-brace else-scrutinee line))))
        (multiple-value-bind (iface-name type-args)
            (lsp-impl-header-before-brace source open-brace)
          (when iface-name
            (let* ((seg (subseq source (1+ open-brace) pat-anchor))
                   (seg-len (length seg))
                   (eq-pos
                     (loop for i from (1- seg-len) downto 0
                           when (and (char= (char seg i) #\=)
                                     (not (and (< (1+ i) seg-len)
                                               (member (char seg (1+ i)) '(#\> #\=))))
                                     (not (and (plusp i)
                                               (member (char seg (1- i)) '(#\= #\! #\< #\>)))))
                             return i)))
              (return-from lsp-expected-pattern-type-name-at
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
                              (lsp-function-param-type-name inst-type param-index)))))))))))))
      ;; 2. Non-braced (or `mutual { ... }`) pattern contexts:
      ;;    (a) Pipeline `expr |> ...`
      (let ((pipe-scrutinee (lsp-pipeline-scrutinee-before source pat-anchor)))
        (when pipe-scrutinee
          (return-from lsp-expected-pattern-type-name-at
            (lsp-resolve-expr-base-type-name
             server document source pat-anchor pipe-scrutinee line))))
      ;;    (b) Top-level or local binding `fn <- ... <| @`, `fn: T = @`, `let f: T = @`
      (lsp-binding-pattern-type-before source pat-anchor param-index line))))

(defun lsp-pattern-at-completion-result (server document source line character)
  "If cursor is right after '@' (e.g. 'show = @Def', '<| @', 'match (x) { @'),
return constructor completion items for the expected or in-scope choice types."
  (let* ((cursor (lsp-position-to-char-index source line character))
         (prefix-start cursor))
    (loop while (and (plusp prefix-start)
                     (lsp-member-identifier-char-p (char source (1- prefix-start))))
          do (decf prefix-start))
    (when (and (plusp prefix-start)
               (char= (char source (1- prefix-start)) #\@)
               (not (lsp-doc-inside-doc-comment-p source line character)))
      (let* ((prefix (subseq source prefix-start cursor))
             (expected-type-name
               (lsp-expected-pattern-type-name-at
                server document source (1- prefix-start) line))
             (ctors
               (if expected-type-name
                   (lsp-resolve-choice-constructors-for-type
                    server document source expected-type-name line)
                   (append
                    (loop for entry in (lsp-in-scope-choice-constructors-as
                                        source line)
                          collect (list (first entry) (third entry) (fourth entry)))
                    (loop for cname in (lsp-builtin-constructor-names)
                          collect (list cname "builtin" nil)))))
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
            (make-json-array :items (nreverse items)))))))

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
                        (let ((bname (lsp-local-binding-name binding))
                              (type (lsp-local-binding-type binding)))
                          (add-candidate
                           bname
                           6
                           :sort-text (format nil "0-~A" bname)
                           :detail (when type
                                     (lsp-format-semantic-type
                                      type module-name
                                      :multiplicity
                                      (lsp-local-binding-multiplicity
                                       binding))))))
                      (dolist (local-name
                               (lsp-surface-local-names-at
                                source line character))
                        (add-candidate
                         local-name
                         6
                         :sort-text (format nil "0-~A" local-name)))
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
                      (dolist (binding-entry
                               (lsp-surface-in-scope-bindings-at
                                source line character))
                        (add-candidate
                         (first binding-entry)
                         (second binding-entry)
                         :detail (third binding-entry)
                         :documentation (fourth binding-entry)))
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

