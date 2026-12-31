(in-package #:castam)

(defun lsp-ranges-overlap-p
    (left-start-line left-start-character left-end-line left-end-character
     right-start-line right-start-character right-end-line right-end-character)
  (and (pos<= left-start-line left-start-character
                       right-end-line right-end-character)
       (pos<= right-start-line right-start-character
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
     (append (surface-sequence-elements node)
             (when (surface-sequence-tail node)
               (list (surface-sequence-tail node)))))
    ((surface-do-p node)
     (list (surface-do-body node)))
    ((surface-match-p node)
     (append (surface-match-scrutinees node)
             (surface-match-branches node)))
    ((surface-rewrite-block-p node)
     (surface-rewrite-block-items node))
    ((surface-let-p node)
     (list (surface-let-type-annotation node)
           (surface-let-value node)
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

(defun lsp-missing-branches-title (patterns)
  (if (= 1 (length patterns))
      "Add missing branch"
      (format nil "Add ~D missing branches" (length patterns))))

(defun lsp-brace-insert-branches-edit (source body-span brace-index existing-p patterns)
  "Build a (span . text) edit inserting `pattern => ?` branches before BRACE-INDEX,
preserving multiline formatting, trailing commas, and indentation."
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
         (branch-indent (concatenate 'string close-indent "  "))
         (open-brace-index
           (when (and body-span brace-index)
             (let ((start (lsp-span-start-index source body-span)))
               (when (and start (<= start brace-index))
                 (position #\{ source :start start :end brace-index :from-end t))))))
    (cond
      ((and multiline-p (not existing-p) open-brace-index
            (< open-brace-index brace-index))
       (multiple-value-bind (sl sc)
           (lsp-index->source-position source (1+ open-brace-index))
         (multiple-value-bind (el ec)
             (lsp-index->source-position source brace-index)
           (cons (make-span :start-line sl :start-column sc
                            :end-line el :end-column ec)
                 (format nil "~%~{~A~A => ?~^,~%~}~%~A"
                         (loop for pat in patterns
                               collect branch-indent
                               collect pat)
                         close-indent)))))
      (existing-p
       (let* ((last-non-ws
                (loop for idx from (1- brace-index) downto 0
                      unless (member (char source idx)
                                     '(#\Space #\Tab #\NewLine #\Return))
                        return idx))
              (insert-index (if last-non-ws (1+ last-non-ws) brace-index))
              (has-comma-p (and last-non-ws (char= (char source last-non-ws) #\,)))
              (comma (if has-comma-p "" ",")))
         (if multiline-p
             (cons (lsp-zero-span-at-index source insert-index)
                   (format nil "~A~%~{~A~A => ?~^,~%~}"
                           comma
                           (loop for pat in patterns
                                 collect branch-indent
                                 collect pat)))
             (cons (lsp-zero-span-at-index source insert-index)
                   (format nil "~A ~{~A => ?~^, ~}" comma patterns)))))
      (t
       (cons (lsp-zero-span-at-index source brace-index)
             (format nil " ~{~A => ?~^, ~} " patterns))))))

(defun lsp-branch-list-insert-branches-edit (source target-span patterns)
  "Build a (span . text) edit appending `<| pattern => ?` branches after TARGET-SPAN."
  (let* ((end-index (lsp-span-end-index source target-span))
         (multiline-p (> (span-end-line target-span)
                         (span-start-line target-span))))
    (when end-index
      (if multiline-p
          (let* ((last-line-start
                   (1+ (or (position #\NewLine source :end end-index :from-end t) -1)))
                 (indent (lsp-line-leading-indent source last-line-start)))
            (cons (lsp-zero-span-at-index source end-index)
                  (format nil "~%~{~A<| ~A => ?~^~%~}"
                          (loop for pat in patterns
                                collect indent
                                collect pat))))
          (cons (lsp-zero-span-at-index source end-index)
                (format nil "~{ <| ~A => ?~}" patterns))))))

(defun lsp-let-else-branches-text (source let-span patterns)
  (if (= 1 (length patterns))
      (format nil " else! ~A => ?" (first patterns))
      (let* ((start-index (and let-span (lsp-span-start-index source let-span)))
             (indent (if start-index
                         (lsp-line-leading-indent source start-index)
                         ""))
             (branch-indent (concatenate 'string indent "  ")))
        (format nil " else! {~%~{~A~A => ?~^,~%~}~%~A}"
                (loop for pat in patterns
                      collect branch-indent
                      collect pat)
                indent))))

(defun lsp-find-exact-or-smallest-node (nodes span)
  (or (find-if (lambda (node)
                 (let ((node-span (surface-span node)))
                   (and node-span (span-equal-p node-span span))))
               nodes)
      (first (sort (copy-list nodes)
                   (lambda (a b)
                     (let ((sa (surface-span a))
                           (sb (surface-span b)))
                       (and sa sb (span-contained-p sa sb))))))))

(defun lsp-non-exhaustive-quickfix-specs
    (analysis source uri diagnostic)
  (let* ((program (analysis-result-surface analysis))
         (span (diagnostic-span diagnostic))
         (missing-patterns (getf (diagnostic-details diagnostic) :missing-patterns)))
    (when (and program span)
      (multiple-value-bind
            (start-line start-character end-line end-character)
          (span->lsp-range source span)
        (let* ((candidates
                 (lsp-collect-surface-nodes
                  program source start-line start-character
                  end-line end-character
                  (lambda (node)
                    (or (surface-match-p node)
                        (surface-branches-p node)
                        (surface-lambda-p node)
                        (surface-let-p node)))))
               (target (lsp-find-exact-or-smallest-node candidates span)))
          (cond
            ((and (surface-match-p target) missing-patterns)
             (let* ((match-span (surface-span target))
                    (brace-index (lsp-closing-brace-index source match-span)))
               (when brace-index
                 (list
                  (lsp-action-spec
                   (lsp-missing-branches-title missing-patterns)
                   "quickfix" uri
                   (list (lsp-brace-insert-branches-edit
                          source match-span brace-index
                          (not (null (surface-match-branches target)))
                          missing-patterns))
                   :diagnostic diagnostic)))))
            ((and (surface-branches-p target) missing-patterns)
             (let ((branches-span (surface-span target)))
               (if (surface-branches-block-p target)
                   (let ((brace-index (lsp-closing-brace-index source branches-span)))
                     (when brace-index
                       (list
                        (lsp-action-spec
                         (lsp-missing-branches-title missing-patterns)
                         "quickfix" uri
                         (list (lsp-brace-insert-branches-edit
                                source branches-span brace-index
                                (not (null (surface-branches-branches target)))
                                missing-patterns))
                         :diagnostic diagnostic))))
                   (let ((edit (lsp-branch-list-insert-branches-edit
                                source branches-span missing-patterns)))
                     (when edit
                       (list
                        (lsp-action-spec
                         (lsp-missing-branches-title missing-patterns)
                         "quickfix" uri
                         (list edit)
                         :diagnostic diagnostic)))))))
            ((and (surface-lambda-p target) missing-patterns)
             (let ((edit (lsp-branch-list-insert-branches-edit
                          source (surface-span target) missing-patterns)))
               (when edit
                 (list
                  (lsp-action-spec
                   (lsp-missing-branches-title missing-patterns)
                   "quickfix" uri
                   (list edit)
                   :diagnostic diagnostic)))))
            ((surface-let-p target)
             (let ((value (surface-let-value target)))
               (when value
                 (let ((actions
                         (list
                          (lsp-action-specs-for-insertion
                           "Add else branch" "quickfix" uri source
                           (surface-span value) " else ?"
                           :diagnostic diagnostic))))
                   (when missing-patterns
                     (setf actions
                           (append
                            actions
                            (list
                             (lsp-action-specs-for-insertion
                              "Add else! branches" "quickfix" uri source
                              (surface-span value)
                              (lsp-let-else-branches-text
                               source (surface-span target) missing-patterns)
                              :diagnostic diagnostic)))))
                   actions))))))))))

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

(defun lsp-hole-fresh-name (base used-names)
  (let ((candidate (if (and (stringp base)
                            (plusp (length base))
                            (not (char= (char base 0) #\$)))
                       base
                       "x")))
    (if (not (member candidate used-names :test #'string=))
        candidate
        (loop for index from 1
              for next = (format nil "~A~D" candidate index)
              unless (member next used-names :test #'string=)
                return next))))

(defun lsp-hole-lambda-intro-text (pi-type used-names)
  (let ((current pi-type))
    (loop while (and (sem-pi-group-p current)
                     (pi-group-implicit-p current))
          do (let* ((binders (core-pi-group-binders (sem-pi-group-term current)))
                    (base (allocate-synthetic-levels (length binders)))
                    (fresh (loop for i from 0 below (length binders)
                                 collect (make-sem-neutral-var (+ base i)))))
               (setf current
                     (force-semantic-value
                      (instantiate-pi-result current fresh)))))
    (when (sem-pi-group-p current)
      (let* ((binders (core-pi-group-binders (sem-pi-group-term current)))
             (seen (copy-list used-names))
             (param-names
               (loop for binder in binders
                     collect (let ((name (lsp-hole-fresh-name
                                          (core-binder-name binder) seen)))
                               (push name seen)
                               name))))
        (cond
          ((null param-names) "() => ?")
          ((= 1 (length param-names))
           (format nil "~A => ?" (first param-names)))
          (t
           (format nil "(~{~A~^, ~}) => ?" param-names)))))))

(defun lsp-hole-case-split-text (var-name choice-type source span used-names)
  (let* ((specs (sem-choice-constructor-specs choice-type))
         (start-index (and source span (lsp-span-start-index source span)))
         (indent (if start-index
                     (lsp-line-leading-indent source start-index)
                     ""))
         (branch-indent (concatenate 'string indent "  ")))
    (when specs
      (with-output-to-string (out)
        (format out "match (~A) {~%" var-name)
        (loop for spec in specs
              for idx from 0
              for cname = (core-constructor-spec-name spec)
              for payload-types = (core-constructor-spec-payload-types spec)
              for payload-names = (core-constructor-spec-payload-names spec)
              for count = (length payload-types)
              do (write-string branch-indent out)
                 (if (zerop count)
                     (format out "@~A => ?" cname)
                     (let ((seen (copy-list used-names))
                           (args nil))
                       (loop for j from 0 below count
                             for hint = (nth j payload-names)
                             do (let ((pname (lsp-hole-fresh-name
                                              (or hint (format nil "x~D" j))
                                              seen)))
                                  (push pname seen)
                                  (push pname args)))
                       (format out "@~A(~{~A~^, ~}) => ?"
                               cname (nreverse args))))
                 (when (< idx (1- (length specs)))
                   (write-char #\, out))
                 (terpri out))
        (format out "~A}" indent)))))

(defun lsp-typed-hole-quickfix-specs
    (analysis source uri diagnostic)
  (declare (ignore analysis))
  (let* ((raw-expected (diagnostic-expected diagnostic))
         (span (diagnostic-span diagnostic))
         (details (diagnostic-details diagnostic))
         (context-entries (getf details :context))
         (required-mult (or (getf details :required-multiplicity) :default)))
    (when (and raw-expected span)
      (let* ((forced-expected (force-semantic-value raw-expected))
             (expected
               (unwrap-semantic-newtype
                (unwrap-semantic-multiplicity forced-expected)))
             (used-names
               (loop for entry in context-entries
                     for name = (getf entry :name)
                     when (stringp name)
                       collect name))
             (actions nil))
        ;; 1. Compatible local variables in context (respecting multiplicity & consumption)
        (dolist (entry context-entries)
          (let ((name (getf entry :name))
                (mult (or (getf entry :multiplicity) :default))
                (usage-status (getf entry :usage-status))
                (dict-p (getf entry :dictionary-p))
                (sem-type (getf entry :semantic-type)))
            (when (and (stringp name)
                       (plusp (length name))
                       (not (char= (char name 0) #\$))
                       (not dict-p)
                       (not (eq usage-status :consumed))
                       sem-type
                       (multiplicity-compatible-p mult required-mult))
              (let ((compat
                      (handler-case
                          (nth-value 0
                                     (type-compatible
                                      (force-semantic-value sem-type)
                                      forced-expected))
                        (error () :no))))
                (when (eq compat :yes)
                  (push (lsp-action-spec
                         (format nil "Fill typed hole with ~A" name)
                         "quickfix" uri
                         (list (cons span name))
                         :diagnostic diagnostic)
                        actions))))))
        ;; 2. Lambda introduction when expected type is a PiGroup
        (when (sem-pi-group-p expected)
          (let ((lambda-text (lsp-hole-lambda-intro-text expected used-names)))
            (when lambda-text
              (push (lsp-action-spec
                     "Introduce lambda"
                     "quickfix" uri
                     (list (cons span lambda-text))
                     :diagnostic diagnostic)
                    actions))))
        ;; 3. Record literal skeleton when expected type is a RecordType
        (when (sem-record-type-p expected)
          (let* ((fields (core-record-type-fields (sem-record-type-term expected)))
                 (text (if (null fields)
                           "{}"
                           (format nil "{ ~{~A = ?~^, ~} }"
                                   (mapcar #'core-field-name fields)))))
            (push (lsp-action-spec
                   "Fill typed hole with record literal"
                   "quickfix" uri
                   (list (cons span text))
                   :diagnostic diagnostic)
                  actions)))
        ;; 4. Choice constructors (all constructors, single or multi)
        (when (sem-choice-type-p expected)
          (dolist (spec (sem-choice-constructor-specs expected))
            (let* ((name (core-constructor-spec-name spec))
                   (payload-count
                     (length (core-constructor-spec-payload-types spec)))
                   (text
                     (if (zerop payload-count)
                         name
                         (format nil "~A(~{~A~^, ~})"
                                 name
                                 (make-list payload-count :initial-element "?")))))
              (push (lsp-action-spec
                     (format nil "Fill typed hole with ~A" name)
                     "quickfix" uri
                     (list (cons span text))
                     :diagnostic diagnostic)
                    actions))))
        ;; 5. Case split on available non-erased choice-typed local variables in context
        (dolist (entry context-entries)
          (let ((name (getf entry :name))
                (mult (getf entry :multiplicity))
                (usage-status (getf entry :usage-status))
                (dict-p (getf entry :dictionary-p))
                (sem-type (getf entry :semantic-type)))
            (when (and (stringp name)
                       (plusp (length name))
                       (not (char= (char name 0) #\$))
                       (not dict-p)
                       (not (eq mult :erased))
                       (not (eq usage-status :consumed))
                       sem-type)
              (let ((unwrapped
                      (handler-case
                          (unwrap-semantic-newtype
                           (unwrap-semantic-multiplicity
                            (force-semantic-value sem-type)))
                        (error () nil))))
                (when (and (sem-choice-type-p unwrapped)
                           (sem-choice-constructor-specs unwrapped))
                  (let ((split-text
                          (lsp-hole-case-split-text
                           name unwrapped source span used-names)))
                    (when split-text
                      (push (lsp-action-spec
                             (format nil "Case split on ~A" name)
                             "quickfix" uri
                             (list (cons span split-text))
                             :diagnostic diagnostic)
                            actions))))))))
        (nreverse actions)))))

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
      (surface-impl-p node)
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
     (remove nil (list (surface-let-type-annotation node)
                       (surface-let-value node)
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
    ((surface-impl-p node)
     (remove nil (list (surface-impl-body node))))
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
                (walk-item (surface-instance-binding-implementation item)))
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
                 (span-equal-p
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
                   (span-equal-p
                    (semantic-occurrence-definition-span occurrence)
                    definition-span)
                   (not (span-equal-p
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
                 ((span-equal-p (surface-span node) usage-span)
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
                                     (collapse-whitespace type-text))))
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
                         (span-equal-p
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
                      (collapse-whitespace signature-text))))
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
              (span-equal-p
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
              (null (surface-let-type-annotation node))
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

(defun lsp-pattern-bound-names (pattern)
  (cond
    ((null pattern) nil)
    ((surface-pattern-parameter-p pattern)
     (lsp-pattern-bound-names (surface-pattern-parameter-pattern pattern)))
    ((surface-variable-pattern-p pattern)
     (list (surface-variable-pattern-name pattern)))
    ((surface-constructor-pattern-p pattern)
     (append
      (loop for arg in (surface-constructor-pattern-arguments pattern)
            append (lsp-pattern-bound-names arg))
      (loop for arg in (surface-constructor-pattern-proof-arguments pattern)
            append (lsp-pattern-bound-names arg))))
    ((surface-named-pattern-p pattern)
     (cons (surface-named-pattern-name pattern)
           (lsp-pattern-bound-names (surface-named-pattern-pattern pattern))))
    ((surface-record-pattern-p pattern)
     (loop for entry in (surface-record-pattern-entries pattern)
           append (lsp-pattern-bound-names
                   (surface-record-pattern-entry-pattern entry))))
    ((surface-list-pattern-p pattern)
     (append
      (loop for el in (surface-list-pattern-elements pattern)
            append (lsp-pattern-bound-names el))
      (when (surface-list-pattern-tail pattern)
        (lsp-pattern-bound-names (surface-list-pattern-tail pattern)))))
    ((surface-or-pattern-p pattern)
     (when (surface-or-pattern-alternatives pattern)
       (lsp-pattern-bound-names
        (first (surface-or-pattern-alternatives pattern)))))
    ((surface-open-pattern-p pattern)
     (when (surface-open-pattern-name pattern)
       (list (surface-open-pattern-name pattern))))
    (t nil)))

(defun lsp-remove-bound-names (names bound)
  (if (null bound)
      names
      (remove-if (lambda (name) (member name bound :test #'string=))
                 names)))

(defun lsp-surface-names-free-in-node-p (names node)
  (when (and names node)
    (cond
      ((surface-variable-p node)
       (not (null (member (surface-variable-name node) names :test #'string=))))
      ((surface-lambda-p node)
       (let* ((bound
                (append
                 (loop for p in (surface-lambda-implicit-parameters node)
                       append (lsp-pattern-bound-names p))
                 (loop for p in (surface-lambda-parameters node)
                       append (lsp-pattern-bound-names p))))
              (remaining (lsp-remove-bound-names names bound)))
         (lsp-surface-names-free-in-node-p
          remaining (surface-lambda-body node))))
      ((surface-let-p node)
       (or (lsp-surface-names-free-in-node-p
            names (surface-let-type-annotation node))
           (lsp-surface-names-free-in-node-p names (surface-let-value node))
           (lsp-surface-names-free-in-node-p
            names (surface-let-else-branch node))
           (let ((remaining
                   (lsp-remove-bound-names
                    names (lsp-pattern-bound-names (surface-let-pattern node)))))
             (lsp-surface-names-free-in-node-p
              remaining (surface-let-body node)))))
      ((surface-where-p node)
       (if (eq (surface-where-kind node) :bindings)
           (let* ((target (surface-where-target node))
                  (keys (when (surface-combination-p target)
                          (surface-combination-keys target)))
                  (bound
                    (loop for key in keys
                          when (surface-binding-p key)
                            collect (surface-binding-name key)
                          when (surface-pattern-binding-p key)
                            append (lsp-pattern-bound-names
                                    (surface-pattern-binding-pattern key))))
                  (remaining (lsp-remove-bound-names names bound)))
             (or (some (lambda (key)
                         (cond
                           ((surface-binding-p key)
                            (lsp-surface-names-free-in-node-p
                             names (surface-binding-value key)))
                           ((surface-pattern-binding-p key)
                            (lsp-surface-names-free-in-node-p
                             names (surface-pattern-binding-value key)))
                           (t nil)))
                       keys)
                 (lsp-surface-names-free-in-node-p
                  remaining (surface-where-body node))))
           (or (lsp-surface-names-free-in-node-p
                names (surface-where-target node))
               (lsp-surface-names-free-in-node-p
                names (surface-where-body node)))))
      ((surface-do-p node)
       (let* ((bound (mapcar #'surface-do-token-name (surface-do-tokens node)))
              (remaining (lsp-remove-bound-names names bound)))
         (lsp-surface-names-free-in-node-p remaining (surface-do-body node))))
      (t
       (some (lambda (child)
               (lsp-surface-names-free-in-node-p names child))
             (lsp-expression-child-nodes node))))))

(defun lsp-reindent-multiline-text (text target-indent orig-indent)
  (let ((lines (split-lines text))
        (strip-limit (length orig-indent)))
    (if (null (rest lines))
        text
        (with-output-to-string (out)
          (write-string (first lines) out)
          (dolist (line (rest lines))
            (terpri out)
            (let ((trimmed (string-trim '(#\Space #\Tab) line)))
              (when (plusp (length trimmed))
                (let ((idx 0)
                      (len (length line)))
                  (loop while (and (< idx len)
                                   (< idx strip-limit)
                                   (member (char line idx) '(#\Space #\Tab)))
                        do (incf idx))
                  (write-string target-indent out)
                  (write-string (subseq line idx) out)))))))))

(defun lsp-string-parenthesized-p (text)
  (let ((trimmed (string-trim '(#\Space #\Tab #\NewLine #\Return) text)))
    (and (>= (length trimmed) 2)
         (char= (char trimmed 0) #\()
         (char= (char trimmed (1- (length trimmed))) #\)))))

(defun lsp-branch-text-for-chain (source branch target-indent)
  (let* ((branch-span (surface-span branch))
         (branch-start (lsp-span-start-index source branch-span))
         (branch-end (lsp-span-end-index source branch-span))
         (orig-indent (lsp-line-leading-indent source branch-start))
         (body (surface-lambda-body branch))
         (body-span (and body (surface-span body)))
         (raw
           (if (and body-span
                    (or (surface-where-p body)
                        (surface-branches-p body)))
               (let* ((body-start (lsp-span-start-index source body-span))
                      (body-end (lsp-span-end-index source body-span))
                      (body-text (subseq source body-start body-end)))
                 (if (lsp-string-parenthesized-p body-text)
                     (subseq source branch-start branch-end)
                     (concatenate 'string
                                  (subseq source branch-start body-start)
                                  "("
                                  body-text
                                  ")"
                                  (subseq source body-end branch-end))))
               (subseq source branch-start branch-end))))
    (lsp-reindent-multiline-text raw target-indent orig-indent)))

(defun lsp-format-branches-chain (source branches indent &key inline-first-p)
  (with-output-to-string (out)
    (loop for branch in branches
          for idx from 0
          for text = (lsp-branch-text-for-chain source branch indent)
          do (cond
               ((zerop idx)
                (unless inline-first-p
                  (write-string indent out))
                (write-string text out))
               (t
                (terpri out)
                (write-string indent out)
                (write-string "<| " out)
                (write-string text out))))))

(defun lsp-source-wrapped-in-parens-p (source span)
  (let* ((len (length source))
         (left (1- (lsp-span-start-index source span)))
         (right (lsp-span-end-index source span)))
    (loop while (and (>= left 0)
                     (member (char source left)
                             '(#\Space #\Tab #\NewLine #\Return)))
          do (decf left))
    (loop while (and (< right len)
                     (member (char source right)
                             '(#\Space #\Tab #\NewLine #\Return)))
          do (incf right))
    (and (>= left 0)
         (< right len)
         (char= (char source left) #\()
         (char= (char source right) #\)))))

(defun lsp-binding-rhs-eq-index (source span)
  (let* ((start (lsp-span-start-index source span))
         (line-start
           (1+ (or (position #\NewLine source :end start :from-end t) -1)))
         (prefix (subseq source line-start start))
         (trimmed (string-right-trim '(#\Space #\Tab) prefix))
         (tlen (length trimmed)))
    (when (plusp tlen)
      (let ((last-ch (char trimmed (1- tlen)))
            (prev-ch (when (>= tlen 2) (char trimmed (- tlen 2)))))
        (cond
          ((and (char= last-ch #\=)
                (not (and prev-ch
                          (member prev-ch '(#\= #\! #\< #\>)))))
           (+ line-start tlen))
          ((and (char= last-ch #\-)
                prev-ch
                (char= prev-ch #\<))
           (+ line-start tlen))
          (t nil))))))

(defun lsp-span-starts-own-line-p (source span)
  (let* ((start (lsp-span-start-index source span))
         (line-start
           (1+ (or (position #\NewLine source :end start :from-end t) -1))))
    (every (lambda (ch) (member ch '(#\Space #\Tab)))
           (subseq source line-start start))))

(defun lsp-branches-needs-parens-p (node parent)
  (cond
    ((null parent) nil)
    ((surface-combination-p parent) nil)
    ((surface-sequence-p parent) nil)
    ((surface-record-update-p parent)
     (eq node (surface-record-update-base parent)))
    ((surface-application-p parent)
     (eq node (surface-application-function parent)))
    ((surface-let-p parent)
     (not (eq node (surface-let-value parent))))
    ((surface-if-p parent)
     (eq node (surface-if-else-branch parent)))
    (t t)))

(defun lsp-scrutinee-needs-pipe-parens-p (node)
  (or (surface-branches-p node)
      (surface-where-p node)
      (surface-lambda-p node)
      (surface-if-p node)
      (surface-let-p node)))

(defun lsp-lambda-match-eta-reducible-p (lambda-node match-node)
  (and (surface-lambda-p lambda-node)
       (eq (surface-lambda-body lambda-node) match-node)
       (null (surface-lambda-implicit-parameters lambda-node))
       (null (surface-lambda-implicit-constraints lambda-node))
       (null (surface-lambda-result-annotation lambda-node))
       (not (surface-lambda-grouped-body-p lambda-node))
       (let ((params (surface-lambda-parameters lambda-node))
             (scrutinees (surface-match-scrutinees match-node)))
         (and (plusp (length params))
              (= (length params) (length scrutinees))
              (every (lambda (param)
                       (and (null (surface-pattern-parameter-annotation param))
                            (surface-variable-pattern-p
                             (surface-pattern-parameter-pattern param))))
                     params)
              (let ((param-names
                      (mapcar (lambda (param)
                                (surface-variable-pattern-name
                                 (surface-pattern-parameter-pattern param)))
                              params)))
                (and (= (length param-names)
                        (length (remove-duplicates param-names :test #'string=)))
                     (every (lambda (name scrutinee)
                              (and (surface-variable-p scrutinee)
                                   (string= name (surface-variable-name scrutinee))))
                            param-names scrutinees)
                     (not (some (lambda (branch)
                                  (lsp-surface-names-free-in-node-p
                                   param-names branch))
                                (surface-match-branches match-node)))))))))

(defun lsp-smallest-matching-node (nodes source start-line start-character
                                   end-line end-character predicate)
  (let ((best nil)
        (best-size nil))
    (dolist (node nodes best)
      (when (and (funcall predicate node)
                 (lsp-span-overlaps-range-p
                  source (surface-span node)
                  start-line start-character end-line end-character))
        (let ((size (lsp-span-char-length source (surface-span node))))
          (when (and size (or (null best) (< size best-size)))
            (setf best node
                  best-size size)))))))

(defun lsp-match-to-branches-spec
    (nodes parents source uri start-line start-character end-line end-character)
  (let* ((match-node
           (or (lsp-smallest-matching-node
                nodes source start-line start-character end-line end-character
                #'surface-match-p)
               (let ((lam (lsp-smallest-matching-node
                           nodes source start-line start-character
                           end-line end-character
                           (lambda (node)
                             (and (surface-lambda-p node)
                                  (surface-match-p (surface-lambda-body node)))))))
                 (when lam (surface-lambda-body lam))))))
    (when (and match-node (surface-match-branches match-node))
      (let ((parent (gethash match-node parents)))
        (cond
          ((lsp-lambda-match-eta-reducible-p parent match-node)
           (let* ((grandparent (gethash parent parents))
                  (branches (surface-match-branches match-node))
                  (parent-span (surface-span parent))
                  (parent-start (lsp-span-start-index source parent-span))
                  (parent-end (lsp-span-end-index source parent-span))
                  (base-indent (lsp-line-leading-indent source parent-start))
                  (multi-p (> (length branches) 1))
                  (needs-parens
                    (and multi-p
                         (lsp-branches-needs-parens-p parent grandparent)
                         (not (lsp-source-wrapped-in-parens-p source parent-span))))
                  (eq-index
                    (and multi-p
                         (not needs-parens)
                         (lsp-binding-rhs-eq-index source parent-span))))
             (multiple-value-bind (edit-span new-text)
                 (cond
                   (needs-parens
                    (let ((branch-indent (concatenate 'string base-indent "  ")))
                      (values parent-span
                              (format nil "(~%~A~%~A)"
                                      (lsp-format-branches-chain
                                       source branches branch-indent
                                       :inline-first-p nil)
                                      base-indent))))
                   (eq-index
                    (let ((branch-indent (concatenate 'string base-indent "  ")))
                      (multiple-value-bind (sl sc)
                          (lsp-index->source-position source eq-index)
                        (multiple-value-bind (el ec)
                            (lsp-index->source-position source parent-end)
                          (values
                           (make-span :start-line sl :start-column sc
                                      :end-line el :end-column ec)
                           (format nil "~%~A"
                                   (lsp-format-branches-chain
                                    source branches branch-indent
                                    :inline-first-p nil)))))))
                   (multi-p
                    (let ((branch-indent
                            (if (lsp-span-starts-own-line-p source parent-span)
                                base-indent
                                (concatenate 'string base-indent "  "))))
                      (values parent-span
                              (lsp-format-branches-chain
                               source branches branch-indent
                               :inline-first-p t))))
                   (t
                    (values parent-span
                            (lsp-branch-text-for-chain
                             source (first branches) base-indent))))
               (lsp-action-spec
                "Convert match to pattern branches (<|)"
                "refactor.rewrite" uri
                (list (cons edit-span new-text))))))
          ((= 1 (length (surface-match-scrutinees match-node)))
           (let* ((scrutinee (first (surface-match-scrutinees match-node)))
                  (scrutinee-text
                    (lsp-span-source-text-safe source (surface-span scrutinee))))
             (when scrutinee-text
               (let* ((lhs-text
                        (if (lsp-scrutinee-needs-pipe-parens-p scrutinee)
                            (format nil "(~A)" scrutinee-text)
                            scrutinee-text))
                      (match-span (surface-span match-node))
                      (base-indent
                        (lsp-line-leading-indent
                         source (lsp-span-start-index source match-span)))
                      (branch-indent (concatenate 'string base-indent "  "))
                      (branches-text
                        (lsp-format-branches-chain
                         source (surface-match-branches match-node) branch-indent
                         :inline-first-p nil))
                      (pipe-text
                        (format nil "~A |> (~%~A~%~A)"
                                lhs-text branches-text base-indent))
                      (final-text
                        (if (and (lsp-pipe-needs-parens-p parent)
                                 (not (lsp-source-wrapped-in-parens-p
                                       source match-span)))
                            (format nil "(~A)" pipe-text)
                            pipe-text)))
                 (lsp-action-spec
                  "Convert match to pipeline branches (|> <|)"
                  "refactor.rewrite" uri
                  (list (cons match-span final-text))))))))))))

(defun lsp-format-match-block (source scrutinees-text branches base-indent)
  (let ((branch-indent (concatenate 'string base-indent "  "))
        (count (length branches)))
    (with-output-to-string (out)
      (format out "match (~A) {~%" scrutinees-text)
      (loop for branch in branches
            for idx from 0
            for branch-span = (surface-span branch)
            for orig-indent = (lsp-line-leading-indent
                               source (lsp-span-start-index source branch-span))
            for raw = (lsp-span-source-text-safe source branch-span)
            for text = (lsp-reindent-multiline-text raw branch-indent orig-indent)
            do (write-string branch-indent out)
               (write-string text out)
               (when (< idx (1- count))
                 (write-char #\, out))
               (terpri out))
      (format out "~A}" base-indent))))

(defun lsp-format-else-block (source branches base-indent)
  (let ((branch-indent (concatenate 'string base-indent "  "))
        (count (length branches)))
    (with-output-to-string (out)
      (format out "{~%")
      (loop for branch in branches
            for idx from 0
            for branch-span = (surface-span branch)
            for orig-indent = (lsp-line-leading-indent
                               source (lsp-span-start-index source branch-span))
            for raw = (lsp-span-source-text-safe source branch-span)
            for text = (lsp-reindent-multiline-text raw branch-indent orig-indent)
            do (write-string branch-indent out)
               (write-string text out)
               (when (< idx (1- count))
                 (write-char #\, out))
               (terpri out))
      (format out "~A}" base-indent))))

(defun lsp-else-handler-branches-spec
    (nodes parents source uri start-line start-character end-line end-character)
  (let ((handler-node
          (lsp-smallest-matching-node
           nodes source start-line start-character end-line end-character
           (lambda (node)
             (let ((parent (gethash node parents)))
               (and (surface-let-p parent)
                    (surface-let-else-handler-p parent)
                    (eq (surface-let-else-branch parent) node)
                    (or (surface-branches-p node)
                        (and (surface-lambda-p node)
                             (null (surface-lambda-implicit-parameters node))
                             (null (surface-lambda-implicit-constraints node))
                             (= 1 (length (surface-lambda-parameters node)))))))))))
    (when handler-node
      (let* ((parent (gethash handler-node parents))
             (handler-span (surface-span handler-node))
             (let-span (surface-span parent))
             (base-indent
               (lsp-line-leading-indent
                source (lsp-span-start-index source let-span))))
        (cond
          ((and (surface-branches-p handler-node)
                (surface-branches-block-p handler-node)
                (surface-branches-branches handler-node))
           (let* ((branches (surface-branches-branches handler-node))
                  (branch-indent (concatenate 'string base-indent "  "))
                  (new-text
                    (if (= 1 (length branches))
                        (lsp-branch-text-for-chain source (first branches) base-indent)
                        (lsp-format-branches-chain
                         source branches branch-indent :inline-first-p t))))
             (lsp-action-spec
              "Convert else! block to pattern branches (<|)"
              "refactor.rewrite" uri
              (list (cons handler-span new-text)))))
          (t
           (let ((branches
                   (if (surface-branches-p handler-node)
                       (surface-branches-branches handler-node)
                       (list handler-node))))
             (when branches
               (lsp-action-spec
                "Convert else! branches to block ({ ... })"
                "refactor.rewrite" uri
                (list (cons handler-span
                            (lsp-format-else-block
                             source branches base-indent))))))))))))

(defun lsp-branches-to-match-spec
    (analysis nodes parents source uri start-line start-character
     end-line end-character)
  (let ((branches-node
          (lsp-smallest-matching-node
           nodes source start-line start-character end-line end-character
           (lambda (node)
             (and (surface-branches-p node)
                  (not (surface-branches-block-p node)))))))
    (when (and branches-node (surface-branches-branches branches-node))
      (let* ((branches (surface-branches-branches branches-node))
             (parent (gethash branches-node parents)))
        (unless (and (surface-let-p parent)
                     (surface-let-else-handler-p parent)
                     (eq (surface-let-else-branch parent) branches-node))
          (cond
          ((and (surface-infix-p parent)
                (string= (surface-infix-operator parent) "|>")
                (eq (surface-infix-right parent) branches-node))
           (let* ((scrutinee (surface-infix-left parent))
                  (scrutinee-text
                    (lsp-span-source-text-safe source (surface-span scrutinee)))
                  (parent-span (surface-span parent)))
             (when (and scrutinee-text parent-span)
               (let ((base-indent
                       (lsp-line-leading-indent
                        source (lsp-span-start-index source parent-span))))
                 (lsp-action-spec
                  "Convert pattern branches to match"
                  "refactor.rewrite" uri
                  (list (cons parent-span
                              (lsp-format-match-block
                               source scrutinee-text branches base-indent))))))))
          ((every (lambda (branch)
                    (and (surface-lambda-p branch)
                         (null (surface-lambda-implicit-parameters branch))
                         (null (surface-lambda-implicit-constraints branch))
                         (null (surface-lambda-result-annotation branch))
                         (not (surface-lambda-grouped-body-p branch))))
                  branches)
           (let ((arity (reduce #'max branches
                                :key (lambda (b)
                                       (length (surface-lambda-parameters b)))
                                :initial-value 0)))
             (when (and (plusp arity)
                        (every (lambda (b)
                                 (let ((ps (surface-lambda-parameters b)))
                                   (or (= arity (length ps))
                                       (and (= 1 (length ps))
                                            (surface-wildcard-pattern-p
                                             (surface-pattern-parameter-pattern
                                              (first ps)))))))
                               branches))
               (let* ((param-names
                        (if (= 1 arity)
                            (list (lsp-unique-local-name analysis "x"))
                            (loop for i from 0 below arity
                                  collect (lsp-unique-local-name
                                           analysis
                                           (format nil "x~D" i)))))
                      (branches-span (surface-span branches-node))
                      (base-indent
                        (lsp-line-leading-indent
                         source (lsp-span-start-index source branches-span)))
                      (params-header
                        (if (= 1 arity)
                            (first param-names)
                            (format nil "(~{~A~^, ~})" param-names)))
                      (scrutinees-text
                        (format nil "~{~A~^, ~}" param-names))
                      (match-text
                        (lsp-format-match-block
                         source scrutinees-text branches base-indent))
                      (full-text
                        (format nil "~A => ~A" params-header match-text)))
                 (lsp-action-spec
                  "Convert pattern branches to match"
                  "refactor.rewrite" uri
                  (list (cons branches-span full-text)))))))))))))

(defun lsp-match-branches-refactor-specs
    (analysis source uri start-line start-character end-line end-character)
  (let ((program (analysis-result-surface analysis)))
    (when program
      (multiple-value-bind (nodes parents)
          (lsp-expression-index program)
        (remove-if
         #'null
         (list
          (lsp-match-to-branches-spec
           nodes parents source uri
           start-line start-character end-line end-character)
          (lsp-branches-to-match-spec
           analysis nodes parents source uri
           start-line start-character end-line end-character)
          (lsp-else-handler-branches-spec
           nodes parents source uri
           start-line start-character end-line end-character)))))))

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
                         (lsp-match-branches-refactor-specs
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

