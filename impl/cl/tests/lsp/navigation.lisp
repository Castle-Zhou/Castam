(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun lsp-test-position-of (source needle)
  (let* ((index (search needle source))
         (before (subseq source 0 index))
         (line (count #\NewLine before))
         (line-start (1+ (or (position #\NewLine before :from-end t) -1)))
         (character (- index line-start)))
    (castam::lsp-json-object "line" line "character" character)))

(defun lsp-test-completion-items (source line character)
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" line "character" character)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (completion-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal)))
             (values
              (castam::json-array-items
               (castam::json-object-get
                completion-response "result"))
              error-output)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-module-interface-cache
  (let* ((root (cli-temp-directory))
         (main-source "import(\"util\")
main: () -> Int = () => double(21)")
         (util-source "double: Int -> Int = x => x * 2
export { double }"))
    (unwind-protect
         (progn
           (cli-write-file root "util.ctm" util-source)
           (multiple-value-bind (program parse-diagnostics)
               (castam::parse-source-recovering main-source)
             (declare (ignore parse-diagnostics))
             (let ((castam::*module-analysis-cache*
                     (make-hash-table :test #'equal))
                   (castam::*module-analysis-cache-hits* 0)
                   (castam::*module-analysis-cache-misses* 0))
               (let ((castam::*diagnostic-source* main-source))
                 (let ((first
                         (castam::analyze-program-in-project
                          program "main" root
                          :path (namestring
                                 (merge-pathnames "main.ctm" root)))))
                   (is (null (castam:analysis-result-diagnostics first)))
                   (is (= 1 castam::*module-analysis-cache-misses*))
                   (is (= 0 castam::*module-analysis-cache-hits*)))
                 (let ((second
                         (castam::analyze-program-in-project
                          program "main" root
                          :path (namestring
                                 (merge-pathnames "main.ctm" root)))))
                   (is (null (castam:analysis-result-diagnostics second)))
                   (is (= 1 castam::*module-analysis-cache-misses*))
                   (is (= 1 castam::*module-analysis-cache-hits*))))
               (cli-write-file
                root "util.ctm"
                "double: Int -> String = x => \"bad\"
export { double }")
               (let ((castam::*diagnostic-source* main-source))
                 (let ((third
                         (castam::analyze-program-in-project
                          program "main" root
                          :path (namestring
                                 (merge-pathnames "main.ctm" root)))))
                   (is (= 2 castam::*module-analysis-cache-misses*))
                   (is (plusp (length
                               (castam:analysis-result-diagnostics third)))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-workspace-references-and-rename
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "value: Int = 1
twice: Int -> Int = x => x + x
main: () -> Int = () => twice(value)"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/references"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "value")
                 "context" (castam::lsp-json-object
                            "includeDeclaration" :true)))
               (lsp-test-request
                2 "textDocument/prepareRename"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "value")))
               (lsp-test-request
                3 "textDocument/rename"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "value")
                 "newName" "amount"))
               (lsp-test-request
                4 "textDocument/rename"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "x + x")
                 "newName" "y"))
               (lsp-test-request
                5 "textDocument/rename"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "value")
                 "newName" "1bad"))
               (lsp-test-request 6 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (by-id
                    (lambda (id)
                      (find id responses
                            :key (lambda (message)
                                   (castam::json-object-get message "id"))
                            :test #'equal)))
                  (references
                    (castam::json-array-items
                     (castam::json-object-get
                      (funcall by-id 1) "result")))
                  (prepare
                    (castam::json-object-get
                     (funcall by-id 2) "result"))
                  (global-edit
                    (castam::json-object-get
                     (funcall by-id 3) "result"))
                  (local-edit
                    (castam::json-object-get
                     (funcall by-id 4) "result"))
                  (invalid-response
                    (funcall by-id 5)))
             (is (= 2 (length references)))
             (is (equal "value"
                        (castam::json-object-get prepare "placeholder")))
             (let ((changes
                     (castam::json-object-get global-edit "changes")))
               (is (not (null changes)))
               (is (= 2 (length
                         (castam::json-array-items
                          (cdr (assoc uri
                                      (castam::json-object-members changes)
                                      :test #'string=)))))))
             (let ((changes
                     (castam::json-object-get local-edit "changes")))
               (is (not (null changes)))
               (is (= 3 (length
                         (castam::json-array-items
                          (cdr (assoc uri
                                      (castam::json-object-members changes)
                                      :test #'string=)))))))
             (is (= -32602
                    (castam::json-object-get
                     (castam::json-object-get invalid-response "error")
                     "code")))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-signature-help-and-semantic-tokens
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "add: (Int, Int) -> Int = (a, b) => a + b
one: Int = 1
two: Int = 2
main: () -> Int = () => add(one, two)"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/signatureHelp"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "two)")))
               (lsp-test-request
                2 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)))
               (lsp-test-request
                4 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "1")))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (by-id
                    (lambda (id)
                      (find id responses
                            :key (lambda (message)
                                   (castam::json-object-get message "id"))
                            :test #'equal))))
             (let* ((signature-result
                      (castam::json-object-get
                       (funcall by-id 1) "result"))
                    (signatures
                      (castam::json-array-items
                       (castam::json-object-get
                        signature-result "signatures")))
                    (signature (first signatures))
                    (parameters
                      (castam::json-array-items
                       (castam::json-object-get
                        signature "parameters"))))
               (is (= 1 (length signatures)))
               (is (search "add" (castam::json-object-get
                                  signature "label")))
               (is (= 2 (length parameters)))
               (is (= 1 (castam::json-object-get
                         signature-result "activeParameter"))))
             (let* ((tokens-result
                      (castam::json-object-get
                       (funcall by-id 2) "result"))
                    (data (castam::json-array-items
                           (castam::json-object-get
                            tokens-result "data")))
                    (line 0)
                    (character 0)
                    (decoded nil))
               (is (zerop (mod (length data) 5)))
               (loop while data
                     do (let* ((delta-line (pop data))
                               (delta-character (pop data))
                               (length (pop data))
                               (type-index (pop data))
                               (modifiers (pop data)))
                          (declare (ignore modifiers))
                          (setf line (+ line delta-line)
                                character
                                (if (zerop delta-line)
                                    (+ character delta-character)
                                    delta-character))
                          (push (list line character length type-index)
                                decoded)))
               (let ((decoded (nreverse decoded))
                     (function-type
                       (position "function"
                                 castam::*lsp-semantic-token-types*
                                 :test #'string=))
                     (number-type
                       (position "number"
                                 castam::*lsp-semantic-token-types*
                                 :test #'string=))
                     (operator-type
                       (position "operator"
                                 castam::*lsp-semantic-token-types*
                                 :test #'string=)))
                 (is (find-if (lambda (token)
                                (and (= 0 (first token))
                                     (= 0 (second token))
                                     (= function-type (fourth token))))
                              decoded))
                 (is (find-if (lambda (token)
                                (= number-type (fourth token)))
                              decoded))
                 (is (find-if (lambda (token)
                                (= operator-type (fourth token)))
                              decoded))))
             (let* ((hover-result
                      (castam::json-object-get
                       (funcall by-id 4) "result"))
                    (hover-value
                      (castam::json-object-get
                       (castam::json-object-get hover-result "contents")
                       "value")))
               (is (search "1" hover-value))
               (is (search "Int" hover-value)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-semantic-tokens-parameter-binders
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "f: <A: Type, n: erase Nat>(A) -> A
f = <A, n>(x) => x"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (token-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (tokens-result
                    (castam::json-object-get token-response "result"))
                  (data
                    (castam::json-array-items
                     (castam::json-object-get tokens-result "data")))
                  (line 0)
                  (character 0)
                  (decoded nil))
             (loop while data
                   do (let* ((delta-line (pop data))
                             (delta-character (pop data))
                             (length (pop data))
                             (type-index (pop data))
                             (modifiers (pop data)))
                        (declare (ignore modifiers))
                        (setf line (+ line delta-line)
                              character
                              (if (zerop delta-line)
                                  (+ character delta-character)
                                  delta-character))
                        (push (list line character length type-index)
                              decoded)))
             (let ((parameter-type
                     (position "parameter"
                               castam::*lsp-semantic-token-types*
                               :test #'string=))
                   (decoded (nreverse decoded)))
               (dolist (position '((0 4) (0 13) (0 27) (0 33) (1 5) (1 8) (1 11) (1 17)))
                 (let ((token
                         (find-if
                          (lambda (token)
                            (and (= (first token) (first position))
                                 (= (second token) (second position))))
                          decoded)))
                   (is (not (null token)))
                   (when token
                     (is (= parameter-type (fourth token)))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-semantic-tokens-follow-bindings-types-and-strings
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Tally = { count: Int }
f: Tally -> Int = value =>
  let sum = value.count in
  sum
text: String = \"a\\n\""))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (token-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (tokens-result
                    (castam::json-object-get token-response "result"))
                  (data
                    (castam::json-array-items
                     (castam::json-object-get tokens-result "data")))
                  (line 0)
                  (character 0)
                  (decoded nil))
             (loop while data
                   do (let* ((delta-line (pop data))
                             (delta-character (pop data))
                             (length (pop data))
                             (type-index (pop data))
                             (modifiers (pop data)))
                        (declare (ignore modifiers))
                        (setf line (+ line delta-line)
                              character
                              (if (zerop delta-line)
                                  (+ character delta-character)
                                  delta-character))
                        (push (list line character length type-index)
                              decoded)))
             (let ((decoded (nreverse decoded))
                   (type-index
                     (position "type"
                               castam::*lsp-semantic-token-types*
                               :test #'string=))
                   (parameter-index
                     (position "parameter"
                               castam::*lsp-semantic-token-types*
                               :test #'string=))
                   (variable-index
                     (position "variable"
                               castam::*lsp-semantic-token-types*
                               :test #'string=))
                   (string-index
                     (position "string"
                               castam::*lsp-semantic-token-types*
                               :test #'string=)))
               (flet ((token-type-at (target-line target-column)
                        (let ((token
                                (find-if
                                 (lambda (token)
                                   (and (= (first token) target-line)
                                        (= (second token) target-column)))
                                 decoded)))
                          (and token (fourth token)))))
                 (is (= type-index (token-type-at 0 0)))
                 (is (= type-index (token-type-at 1 3)))
                 (is (= parameter-index (token-type-at 1 18)))
                 (is (= parameter-index (token-type-at 2 12)))
                 (is (= variable-index (token-type-at 2 6)))
                 (is (= variable-index (token-type-at 3 2)))
                 (is (not (find-if
                           (lambda (token)
                             (= string-index (fourth token)))
                           decoded)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-completion-kinds-and-keywords
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Matrix = (n: Nat, m: Nat, A: erase Type) => newtype Vect(n, Vect(m, A))
Point = { x: Int, y: String }
Color = choice { Red, Green }
Box <- (A: Type) => choice { Empty, Full(A) }
main: () -> Int = () => 1"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 4 "character" 0)))
               (lsp-test-request
                2 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 4 "character" 0)
                 "context" (castam::lsp-json-object
                            "triggerKind" 1)))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (completion-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (items
                    (castam::json-array-items
                     (castam::json-object-get
                      completion-response "result")))
                  (by-label (make-hash-table :test #'equal)))
             (dolist (item items)
               (setf (gethash (castam::json-object-get item "label")
                              by-label)
                     (castam::json-object-get item "kind")))
             (is (= 14 (gethash "newtype" by-label)))
             (is (= 7 (gethash "Nat" by-label)))
             (is (= 7 (gethash "Matrix" by-label)))
             (is (= 22 (gethash "Point" by-label)))
             (is (= 13 (gethash "Color" by-label)))
             (is (= 4 (gethash "Red" by-label)))
             (is (= 4 (gethash "Full" by-label)))
             (is (= 4 (gethash "Cons" by-label)))
             (is (= 4 (gethash "Some" by-label)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-completion-interface-methods
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "sh = \"value\""))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 2)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (completion-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (items
                    (castam::json-array-items
                     (castam::json-object-get
                      completion-response "result")))
                  (by-label (make-hash-table :test #'equal)))
             (dolist (item items)
               (setf (gethash (castam::json-object-get item "label")
                              by-label)
                     item))
             (let ((show-item (gethash "show" by-label))
                   (show-interface (gethash "Show" by-label)))
               (is (not (null show-item)))
               (is (not (null show-interface)))
               (when show-item
                 (is (= 2 (castam::json-object-get show-item "kind")))
                 (is (search "<A: Type>(A) -> String"
                             (castam::json-object-get show-item "detail"))))
               (when show-interface
                 (is (= 8 (castam::json-object-get
                           show-interface "kind")))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-completion-record-members
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "main: OSWorld(Ready) -> OSWorld(Done)
main = w =>
  os."))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 2 "character" 5)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (completion-response
                    (find 1 responses
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (items
                    (castam::json-array-items
                     (castam::json-object-get
                      completion-response "result")))
                  (by-label (make-hash-table :test #'equal)))
             (is (= 25 (length items)))
             (dolist (item items)
               (setf (gethash (castam::json-object-get item "label")
                              by-label)
                     (castam::json-object-get item "kind")))
             (dolist (label '("print" "readLine" "randomInt" "start"
                              "exit" "exitWithCode" "exitFailure"
                              "stdin" "stdout" "stderr"
                              "openRead" "openWrite" "openAppend"
                              "readFile" "writeFile" "appendFile"
                              "exists" "listDir" "getEnv"
                              "currentTimeMillis" "printErr"
                              "println" "printlnErr" "reader" "writer"))
               (is (= 5 (gethash label by-label))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-local-completion-and-bindings
  (let* ((source "double: Int -> Int = x => x * 2
main: Int -> Int = double =>
  let y = double + 1 in
  y where { z = double }")
         (analysis (castam::analyze-source source)))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (let ((occurrences
            (castam::semantic-info-occurrences
             (castam::analysis-result-semantic-info analysis))))
      (dolist (name '("y" "z"))
        (is (find-if
             (lambda (occurrence)
               (and (string= (castam::semantic-occurrence-name occurrence)
                             name)
                    (getf (castam::semantic-occurrence-details occurrence)
                          :local-binding-p)
                    (castam::semantic-occurrence-type occurrence)))
             occurrences))))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items source 3 2)
      (is (equal "" error-output))
      (let ((by-label (make-hash-table :test #'equal)))
        (dolist (item items)
          (setf (gethash (castam::json-object-get item "label")
                         by-label)
                item))
        (dolist (label '("double" "y" "z"))
          (let ((item (gethash label by-label)))
            (is (not (null item)))
            (when item
              (is (= 6 (castam::json-object-get item "kind")))
              (is (equal "Int"
                         (castam::json-object-get item "detail"))))))
        (is (null (gethash "x" by-label))))))
  (let* ((line "  let @{ alpha, beta } = { alpha = 1, beta = 2 } in alpha")
         (source (format nil "main = () =>~%~A" line)))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items
         source 1 (+ (search "in " line) 3))
      (is (equal "" error-output))
      (let ((by-label (make-hash-table :test #'equal)))
        (dolist (item items)
          (setf (gethash (castam::json-object-get item "label")
                         by-label)
                item))
        (dolist (label '("alpha" "beta"))
          (let ((item (gethash label by-label)))
            (is (not (null item)))
            (when item
              (is (= 6 (castam::json-object-get item "kind")))
              (is (equal "Int"
                         (castam::json-object-get item "detail"))))))))))

(test lsp-local-record-member-completion
  (let* ((let-line "  let r = { alpha = 1, beta = \"x\" } in r.")
         (let-source (format nil "main = () =>~%~A" let-line)))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items let-source 1 (length let-line))
      (is (equal "" error-output))
      (is (= 2 (length items)))
      (let ((by-label (make-hash-table :test #'equal)))
        (dolist (item items)
          (setf (gethash (castam::json-object-get item "label")
                         by-label)
                (castam::json-object-get item "kind")))
        (is (= 5 (gethash "alpha" by-label)))
        (is (= 5 (gethash "beta" by-label))))))
  (let* ((param-source "Point = { alpha: Int, beta: String }
main: (Point) -> Int = p =>
  p."))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items param-source 2 4)
      (is (equal "" error-output))
      (is (= 2 (length items)))
      (let ((labels
              (mapcar (lambda (item)
                        (castam::json-object-get item "label"))
                      items)))
        (is (member "alpha" labels :test #'string=))
        (is (member "beta" labels :test #'string=)))))
  (let* ((shadow-line "  let x = { gamma = 2 } in x.")
         (shadow-source
           (format nil
                   "main = () =>~%  let x = { alpha = 1 } in~%~A"
                   shadow-line)))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items shadow-source 2 (length shadow-line))
      (is (equal "" error-output))
      (is (= 1 (length items)))
      (when items
        (is (string=
             "gamma"
             (castam::json-object-get (first items) "label")))))))

(test lsp-builtin-virtual-declarations
  (let* ((server (castam::make-lsp-server))
         (entries (castam::lsp-ensure-virtual-document server))
         (path (castam::lsp-server-virtual-document-path server))
         (source (castam::lsp-server-virtual-document-source server)))
    (unwind-protect
         (progn
           (is (probe-file path))
           (is (search "Int:" source))
           (multiple-value-bind (program diagnostics)
               (castam::parse-source-recovering source)
             (is (null diagnostics))
             (is (find "Int"
                       (castam::surface-program-items program)
                       :key (lambda (item)
                              (when (castam::surface-signature-p item)
                                (castam::surface-signature-name item)))
                       :test #'string=)))
           (dolist (name '("Int" "Type"))
             (let ((entry
                     (find name entries
                           :key #'castam::lsp-workspace-entry-name
                           :test #'string=)))
               (is (not (null entry)))
               (when entry
                 (is (not (null
                           (castam::lsp-workspace-entry-span entry))))
                 (is (equal "builtin"
                            (castam::lsp-workspace-entry-module-name
                             entry)))))))
      (castam::lsp-cleanup-virtual-document server)
      (is (not (probe-file path))))))

(test lsp-builtin-definition-jumps-to-virtual-document
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "main: () -> Maybe(Int) = () => None"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "Maybe")))
               (lsp-test-request
                2 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "Int")))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let ((responses
                   (remove-if
                    (lambda (message)
                      (equal "textDocument/publishDiagnostics"
                             (castam::json-object-get message "method")))
                    messages)))
             (dolist (entry '((1 "primitive.ctm") (2 "builtins.d.ctm")))
               (let* ((id (first entry))
                      (expected-file (second entry))
                      (response
                        (find id responses
                              :key (lambda (message)
                                     (castam::json-object-get
                                      message "id"))
                              :test #'equal))
                      (locations
                        (castam::json-array-items
                         (castam::json-object-get response "result")))
                      (location (first locations)))
                 (is (= 1 (length locations)))
                 (is (search expected-file
                             (castam::json-object-get location "uri")))
                 (let* ((range
                          (castam::json-object-get location "range"))
                        (start
                          (castam::json-object-get range "start")))
                   (is (plusp
                        (castam::json-object-get start "line"))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-workspace-symbol-query
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "foo: Int -> Int = x => x
Color = choice { Red, Blue }
Point = { a: Int }"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-request
                1 "initialize"
                (castam::lsp-json-object
                 "rootUri"
                 (castam::lsp-file-uri (namestring root))))
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                2 "workspace/symbol"
                (castam::lsp-json-object "query" "Point"))
               (lsp-test-request
                3 "workspace/symbol"
                (castam::lsp-json-object "query" "red"))
               (lsp-test-request
                4 "workspace/symbol"
                (castam::lsp-json-object "query" "foo"))
               (lsp-test-request 5 "workspace/symbol"
                                 (castam::lsp-json-object "query" ""))
               (lsp-test-request 6 "workspace/symbol" :null)
               (lsp-test-request 7 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages)))
             (labels ((result-for (id)
                        (find id responses
                              :key (lambda (message)
                                     (castam::json-object-get
                                      message "id"))
                              :test #'equal)))
               (let* ((initialize
                        (castam::json-object-get
                         (result-for 1) "result"))
                      (capabilities
                        (castam::json-object-get
                         initialize "capabilities")))
                 (is (eq :true
                         (castam::json-object-get
                          capabilities "workspaceSymbolProvider"))))
               (let* ((items
                        (castam::json-array-items
                         (castam::json-object-get
                          (result-for 2) "result")))
                      (item (first items)))
                 (is (= 1 (length items)))
                 (is (equal "Point"
                            (castam::json-object-get item "name")))
                 (is (= 23 (castam::json-object-get item "kind")))
                 (is (search "main.ctm"
                             (castam::json-object-get
                              (castam::json-object-get item "location")
                              "uri"))))
               (let* ((items
                        (castam::json-array-items
                         (castam::json-object-get
                          (result-for 3) "result")))
                      (item
                        (find-if
                         (lambda (item)
                           (equal "Red"
                                  (castam::json-object-get item "name")))
                         items)))
                 (is (not (null item)))
                 (when item
                   (is (= 22 (castam::json-object-get item "kind")))))
               (let* ((items
                        (castam::json-array-items
                         (castam::json-object-get
                          (result-for 4) "result")))
                      (item (first items)))
                 (is (= 1 (length items)))
                 (is (equal "foo"
                            (castam::json-object-get item "name")))
                 (is (= 12 (castam::json-object-get item "kind"))))
               (is (plusp
                    (length
                     (castam::json-array-items
                      (castam::json-object-get
                       (result-for 5) "result")))))
               (is (null
                    (castam::json-array-items
                     (castam::json-object-get
                      (result-for 6) "result")))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-incremental-document-recheck
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (util-file (merge-pathnames "util.ctm" root))
         (main-file (merge-pathnames "main.ctm" root))
         (other-file (merge-pathnames "other.ctm" root))
         (util-uri (castam::lsp-file-uri util-file))
         (main-uri (castam::lsp-file-uri main-file))
         (other-uri (castam::lsp-file-uri other-file))
         (util-v1 "double: Int -> Int = x => x * 2
export { double }")
         (main-v1 "import(\"util\")
main: () -> Int = () => double(21)")
         (other-v1 "value: Int = 1")
         (util-v2 "double: String -> String = x => x
export { double }")
         (other-v2 "value: Int = \"bad\""))
    (unwind-protect
         (progn
           (cli-write-file root "util.ctm" util-v1)
           (cli-write-file root "main.ctm" main-v1)
           (cli-write-file root "other.ctm" other-v1)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" util-uri "version" 1 "text" util-v1)))
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" main-uri "version" 1 "text" main-v1)))
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" other-uri "version" 1 "text" other-v1)))
                 (lsp-test-notification
                  "textDocument/didChange"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" util-uri "version" 2)
                   "contentChanges"
                   (castam::make-json-array
                    :items
                    (list (castam::lsp-json-object
                           "text" util-v2)))))
                 (lsp-test-notification
                  "textDocument/didChange"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" other-uri "version" 2)
                   "contentChanges"
                   (castam::make-json-array
                    :items
                    (list (castam::lsp-json-object
                           "text" other-v2)))))
                 (lsp-test-request 1 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let ((notifications
                     (lsp-test-messages-with-method
                      messages "textDocument/publishDiagnostics"))
                   (seen nil))
               (dolist (notification notifications)
                 (let* ((params
                          (castam::json-object-get
                           notification "params"))
                        (uri (castam::json-object-get params "uri"))
                        (version
                          (castam::json-object-get params "version"))
                        (diagnostics
                          (castam::json-array-items
                           (castam::json-object-get
                            params "diagnostics"))))
                   (push (list uri version (length diagnostics))
                         seen)))
               (setf seen (nreverse seen))
               (labels ((count-uri (uri)
                          (count-if
                           (lambda (entry)
                             (equal (first entry) uri))
                           seen))
                        (published-version-p (uri version)
                          (find-if
                           (lambda (entry)
                             (and (equal (first entry) uri)
                                  (= (second entry) version)))
                           seen)))
                 ;; 打开三份文档各发布一次
                 (is (published-version-p util-uri 1))
                 (is (published-version-p main-uri 1))
                 (is (published-version-p other-uri 1))
                 ;; util 签名变化后依赖它的 main 重查并报告新诊断，
                 ;; util 自身诊断未变不重复发布
                 (is (not (published-version-p util-uri 2)))
                 (is (find-if
                      (lambda (entry)
                        (and (equal (first entry) main-uri)
                             (plusp (third entry))))
                      seen))
                 ;; other 独立变化只影响自己
                 (is (published-version-p other-uri 2))
                 (is (= 1 (count-uri util-uri)))
                 (is (= 2 (count-uri main-uri)))
                 (is (= 2 (count-uri other-uri)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-debounce-document-changes
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server
                  :root-path root :debounce-ms 1000))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" "x: Int = 1")))
               (lsp-test-notification
                "textDocument/didChange"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 2)
                 "contentChanges"
                 (castam::make-json-array
                  :items
                  (list (castam::lsp-json-object
                         "text" "x: Int = 2")))))
               (lsp-test-notification
                "textDocument/didChange"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 3)
                 "contentChanges"
                 (castam::make-json-array
                  :items
                  (list (castam::lsp-json-object
                         "text" "x: Int = \"bad\"")))))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((notifications
                    (lsp-test-messages-with-method
                     messages "textDocument/publishDiagnostics"))
                  (versions
                    (mapcar
                     (lambda (notification)
                       (castam::json-object-get
                        (castam::json-object-get notification "params")
                        "version"))
                     notifications)))
             (is (equal '(1 3) versions))
             (let* ((last-params
                      (castam::json-object-get
                       (car (last notifications)) "params"))
                    (diagnostics
                      (castam::json-array-items
                       (castam::json-object-get
                        last-params "diagnostics"))))
               (is (= 1 (length diagnostics))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-debounce-flushes-before-request
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server
                  :root-path root :debounce-ms 1000))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" "x: Int = 1")))
               (lsp-test-notification
                "textDocument/didChange"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 2)
                 "contentChanges"
                 (castam::make-json-array
                  :items
                  (list (castam::lsp-json-object
                         "text" "x: Int = \"bad\"")))))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 0)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((notifications
                    (lsp-test-messages-with-method
                     messages "textDocument/publishDiagnostics"))
                  (versions
                    (mapcar
                     (lambda (notification)
                       (castam::json-object-get
                        (castam::json-object-get notification "params")
                        "version"))
                     notifications))
                  (publish-position
                    (position-if
                     (lambda (message)
                       (and (equal "textDocument/publishDiagnostics"
                                   (castam::json-object-get
                                    message "method"))
                            (= 2 (castam::json-object-get
                                  (castam::json-object-get
                                   message "params")
                                  "version"))))
                     messages))
                  (hover-position
                    (position-if
                     (lambda (message)
                       (equal 1 (castam::json-object-get message "id")))
                     messages)))
             (is (equal '(1 2) versions))
             (is (not (null publish-position)))
             (is (not (null hover-position)))
             (when (and publish-position hover-position)
               (is (< publish-position hover-position)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-inlay-hints
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "inc: Int -> Int = x =>
  let y = x + 1 in
  y where { z = x }
annotated = (x: Int) => x"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 0 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 4 "character" 0))))
               (lsp-test-request
                2 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 1 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 1 "character" 30))))
               (lsp-test-request
                3 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 4 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (result-for
                    (lambda (id)
                      (castam::json-array-items
                       (castam::json-object-get
                        (find id responses
                              :key (lambda (message)
                                     (castam::json-object-get
                                      message "id"))
                              :test #'equal)
                        "result"))))
                  (hints (funcall result-for 1))
                  (filtered (funcall result-for 2))
                  (missing-range (funcall result-for 3)))
             (is (= 3 (length hints)))
             (is (equal '(0 1 2)
                        (mapcar
                         (lambda (hint)
                           (castam::json-object-get
                            (castam::json-object-get hint "position")
                            "line"))
                         hints)))
             (dolist (hint hints)
               (is (equal ": Int"
                          (castam::json-object-get hint "label")))
               (is (= 1 (castam::json-object-get hint "kind"))))
             (is (= 1 (length filtered)))
             (when filtered
               (is (equal ": Int"
                          (castam::json-object-get
                           (first filtered) "label")))
               (is (= 1 (castam::json-object-get
                         (castam::json-object-get
                          (first filtered) "position")
                         "line"))))
             (is (null missing-range))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-type-display-preserves-aliases
  (let* ((source "f: affine OSWorld(Ready) -> Int = w0 => 1")
         (analysis (castam::analyze-source source))
         (occurrence
           (find-if
            (lambda (entry)
              (string= "w0" (castam::semantic-occurrence-name entry)))
            (castam::semantic-info-occurrences
             (castam::analysis-result-semantic-info analysis))))
         (formatted
           (castam::lsp-format-occurrence-type occurrence "main"))
         (expanded
           (castam::lsp-format-occurrence-type
            occurrence "main" :expand t)))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (is (equal "affine OSWorld(Ready)" formatted))
    (is (equal "affine World(OSState)(Ready)" expanded)))
  (let* ((source "g: OSState -> Int = state => 1")
         (analysis (castam::analyze-source source))
         (occurrence
           (find-if
            (lambda (entry)
              (string= "state" (castam::semantic-occurrence-name entry)))
            (castam::semantic-info-occurrences
             (castam::analysis-result-semantic-info analysis))))
         (formatted
           (castam::lsp-format-occurrence-type occurrence "main")))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (is (equal "OSState" formatted)))
  (let* ((source "Tally = { count: Int }
Fn = Int -> Int
main: Tally -> Fn -> Int = tally => f => 1")
         (analysis (castam::analyze-source source))
         (occurrences
           (castam::semantic-info-occurrences
            (castam::analysis-result-semantic-info analysis)))
         (formatted-for
           (lambda (name)
             (let ((occurrence
                     (find-if
                      (lambda (entry)
                        (and (string= name
                                      (castam::semantic-occurrence-name entry))
                             (getf (castam::semantic-occurrence-details entry)
                                   :parameter-p)))
                      occurrences)))
               (and occurrence
                    (castam::lsp-format-occurrence-type occurrence "main"))))))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (is (equal "Tally" (funcall formatted-for "tally")))
    (is (equal "Fn" (funcall formatted-for "f"))))
  (let* ((source "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  os.exit(w1, io0)")
         (analysis (castam::analyze-source source))
         (occurrences
           (castam::semantic-info-occurrences
            (castam::analysis-result-semantic-info analysis)))
         (formatted-for
           (lambda (name)
             (let ((occurrence
                     (find-if
                      (lambda (entry)
                        (and (string= name
                                      (castam::semantic-occurrence-name entry))
                             (getf (castam::semantic-occurrence-details entry)
                                   :local-binding-p)))
                      occurrences)))
               (and occurrence
                    (castam::lsp-format-occurrence-type occurrence "main"))))))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (is (equal "affine OSWorld(Running)" (funcall formatted-for "w1")))
    (is (equal "affine IO" (funcall formatted-for "io0"))))
  (let* ((source "PIN = newtype String
MaybeInt = Maybe(Int)
main: PIN -> MaybeInt -> Int = pin => m => 1")
         (analysis (castam::analyze-source source))
         (occurrences
           (castam::semantic-info-occurrences
            (castam::analysis-result-semantic-info analysis)))
         (occurrence-for
           (lambda (name)
             (find-if
              (lambda (entry)
                (and (string= name (castam::semantic-occurrence-name entry))
                     (getf (castam::semantic-occurrence-details entry)
                           :parameter-p)))
              occurrences))))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (let ((pin (funcall occurrence-for "pin"))
          (maybe (funcall occurrence-for "m")))
      (is (equal "PIN"
                 (castam::lsp-format-occurrence-type pin "main")))
      (is (equal (list "PIN = newtype String")
                 (castam::lsp-semantic-newtype-chain-lines
                  (castam::semantic-occurrence-type pin) "main")))
      (is (equal "MaybeInt"
                 (castam::lsp-format-occurrence-type maybe "main")))
      (is (equal "Maybe(Int)"
                 (castam::lsp-format-occurrence-type
                  maybe "main" :expand t))))))

(test lsp-type-display-shortens-imported-module-names
  (is (equal "Tree" (castam::repl-shorten-global-id "std:tree-zipper:Tree")))
  (is (equal "fromTree"
             (castam::repl-shorten-global-id "std:tree-zipper:fromTree")))
  (is (equal "intParse" (castam::repl-shorten-global-id "std:intParse")))
  (is (equal "Tree" (castam::repl-shorten-global-id "main:Tree")))
  (let* ((root (cli-temp-directory))
         (file (merge-pathnames "main.ctm" root))
         (source "import(\"util\")
edit: Tree(Int) -> Tree(Int)
edit = tree => tree"))
    (unwind-protect
         (progn
           (cli-write-file root "util.ctm"
                           "Tree: (A: Type) -> Type
Tree = (A: Type) => newtype { value: A }
export { Tree }")
           (multiple-value-bind (program parse-diagnostics)
               (castam::parse-source-recovering source)
             (declare (ignore parse-diagnostics))
             (let* ((castam::*diagnostic-source* source)
                    (analysis
                      (castam::analyze-program-in-project
                       program "main" root
                       :path (namestring file)))
                    (occurrence
                      (find-if
                       (lambda (entry)
                         (and (string= "tree"
                                       (castam::semantic-occurrence-name entry))
                              (getf (castam::semantic-occurrence-details entry)
                                    :parameter-p)))
                       (castam::semantic-info-occurrences
                        (castam::analysis-result-semantic-info analysis)))))
               (is (null (castam::analysis-result-diagnostics analysis)))
               (is (not (null occurrence)))
               (is (equal "Tree(Int)"
                          (castam::lsp-format-occurrence-type
                           occurrence "main"))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-constructor-occurrences-in-branches-have-types
  (let* ((source "f: Maybe(Int) -> Maybe(Int) = value =>
  value |> (
    (@Some(n)) => Some(n)
    <| (@None) => None
  )")
         (analysis (castam::analyze-source source))
         (occurrences
           (remove-if-not
            (lambda (occurrence)
              (member (castam::semantic-occurrence-name occurrence)
                      '("Some" "None") :test #'string=))
            (castam::semantic-info-occurrences
             (castam::analysis-result-semantic-info analysis)))))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (is (= 4 (length occurrences)))
    (dolist (occurrence occurrences)
      (is (eq :constructor
              (castam::semantic-occurrence-target-kind occurrence)))
      (if (string= "Some" (castam::semantic-occurrence-name occurrence))
          (progn
            (is (equal "Int -> Maybe(Int)"
                       (castam::lsp-format-occurrence-type
                        occurrence "main")))
            (is (equal "Int -> Maybe(Int)"
                       (castam::lsp-format-occurrence-type
                        occurrence "main" :expand t))))
          (progn
            (is (equal "Maybe(Int)"
                       (castam::lsp-format-occurrence-type
                        occurrence "main")))
            (is (equal "choice { Some(Int), None }"
                       (castam::lsp-format-occurrence-type
                        occurrence "main" :expand t))))))))

(test lsp-code-actions
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "PIN = newtype String
PIN2 = newtype PIN
main: () -> PIN2 = () => \"abc\" as PIN as PIN2
bad: Int = let value = 1 in valu"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-request
                1 "initialize"
                (castam::lsp-json-object
                 "rootUri"
                 (castam::lsp-file-uri (namestring root))))
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                2 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 3 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 3 "character" 50))
                 "context"
                 (castam::lsp-json-object
                  "only"
                  (castam::make-json-array
                   :items (list "quickfix")))))
               (lsp-test-request
                3 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 2 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 2 "character" 60))
                 "context"
                 (castam::lsp-json-object
                  "only"
                  (castam::make-json-array
                   :items (list "refactor")))))
               (lsp-test-request
                4 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 2 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 2 "character" 60))
                 "context"
                 (castam::lsp-json-object
                  "only"
                  (castam::make-json-array
                   :items (list "quickfix")))))
               (lsp-test-request
                5 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "range"
                 (castam::lsp-json-object
                  "start" (castam::lsp-json-object
                           "line" 3 "character" 0)
                  "end" (castam::lsp-json-object
                         "line" 3 "character" 50))
                 "context"
                 (castam::lsp-json-object
                  "only"
                  (castam::make-json-array
                   :items (list "refactor")))))
               (lsp-test-request 6 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (result-for
                    (lambda (id)
                      (castam::json-array-items
                       (castam::json-object-get
                        (find id responses
                              :key (lambda (message)
                                     (castam::json-object-get
                                      message "id"))
                              :test #'equal)
                        "result"))))
                  (first-edit
                    (lambda (action)
                      (let* ((edit (castam::json-object-get action "edit"))
                             (changes
                               (castam::json-object-get edit "changes"))
                             (edits
                               (cdr (assoc uri
                                           (castam::json-object-members
                                            changes)
                                           :test #'string=))))
                        (first (castam::json-array-items edits))))))
             (let* ((quickfixes (funcall result-for 2))
                    (quickfix (first quickfixes)))
               (is (= 1 (length quickfixes)))
               (is (equal "quickfix"
                          (castam::json-object-get quickfix "kind")))
               (is (equal "Replace with \"value\""
                          (castam::json-object-get quickfix "title")))
               (let ((edit (funcall first-edit quickfix)))
                 (is (equal "value"
                            (castam::json-object-get edit "newText")))
                 (is (= 3 (castam::json-object-get
                           (castam::json-object-get
                            (castam::json-object-get edit "range")
                            "start")
                           "line")))))
             (let* ((refactors (funcall result-for 3))
                    (refactor (first refactors)))
               (is (= 1 (length refactors)))
               (is (equal "refactor"
                          (castam::json-object-get refactor "kind")))
               (is (equal "Merge nested as conversions"
                          (castam::json-object-get refactor "title")))
               (let ((edit (funcall first-edit refactor)))
                 (is (equal "\"abc\" as PIN2"
                            (castam::json-object-get edit "newText")))))
             (is (null (funcall result-for 4)))
             (is (null (funcall result-for 5)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-workspace-definition-hover-and-completion
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (util-file (merge-pathnames "util.ctm" root))
         (main-file (merge-pathnames "main.ctm" root))
         (util-uri (castam::lsp-file-uri util-file))
         (main-uri (castam::lsp-file-uri main-file))
         (main-source "import(\"util\")
main: () -> List(Int) = () => Cons(double(21), Nil)")
         (util-source "/** double value */
double: Int -> Int = x => x * 2
export { double }"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-request
                1 "initialize"
                (castam::lsp-json-object
                 "rootUri" (castam::lsp-file-uri (namestring root))))
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" util-uri
                  "version" 1
                  "text" util-source)))
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" main-uri
                  "version" 1
                  "text" main-source)))
               (lsp-test-request
                2 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" main-uri)
                 "position" (lsp-test-position-of main-source "double")))
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" main-uri)
                 "position" (lsp-test-position-of main-source "double")))
               (lsp-test-request
                4 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" main-uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 0)))
               (lsp-test-request
                5 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" main-uri)
                 "position" (lsp-test-position-of main-source "List")))
               (lsp-test-request 6 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((responses
                    (remove-if
                     (lambda (message)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get message "method")))
                     messages))
                  (by-id
                    (lambda (id)
                      (find id responses
                            :key (lambda (message)
                                   (castam::json-object-get message "id"))
                            :test #'equal))))
             (let* ((definition-result
                      (castam::json-object-get
                       (funcall by-id 2) "result"))
                    (locations (castam::json-array-items definition-result))
                    (location (first locations)))
               (is (= 1 (length locations)))
               (is (equal util-uri
                          (castam::json-object-get location "uri")))
               (let ((start (castam::json-object-get
                             (castam::json-object-get location "range")
                             "start")))
                 (is (= 1 (castam::json-object-get start "line")))))
             (let* ((hover-result
                      (castam::json-object-get
                       (funcall by-id 3) "result"))
                    (value (castam::json-object-get
                            (castam::json-object-get
                             hover-result "contents")
                            "value")))
               (is (search "double" value))
               (is (search "Int" value))
               (is (search "double value" value)))
             (let* ((completion-result
                      (castam::json-object-get
                       (funcall by-id 4) "result"))
                    (labels
                      (mapcar
                       (lambda (item)
                         (castam::json-object-get item "label"))
                       (castam::json-array-items completion-result))))
               (is (member "double" labels :test #'string=))
               (is (member "List" labels :test #'string=)))
             (let* ((prelude-result
                      (castam::json-object-get
                       (funcall by-id 5) "result"))
                    (locations (castam::json-array-items prelude-result)))
               (is (plusp (length locations)))
               (is (search "primitive.ctm"
                           (castam::json-object-get
                            (first locations) "uri"))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))


(defun lsp-test-source-position (source needle &optional (offset 0))
  (let* ((index (+ (search needle source) offset))
         (before (subseq source 0 index))
         (line (count #\NewLine before))
         (line-start (1+ (or (position #\NewLine before :from-end t) -1))))
    (values line (- index line-start))))

(defun lsp-test-code-action-request
    (id uri line start-character end-line end-character only)
  (lsp-test-request
   id "textDocument/codeAction"
   (castam::lsp-json-object
    "textDocument" (castam::lsp-json-object "uri" uri)
    "range"
    (castam::lsp-json-object
     "start" (castam::lsp-json-object
              "line" line "character" start-character)
     "end" (castam::lsp-json-object
            "line" end-line "character" end-character))
    "context"
    (castam::lsp-json-object
     "only"
     (castam::make-json-array
      :items (if (listp only) only (list only)))))))

(defun lsp-test-code-action-source-request
    (id uri source start-needle end-needle only
     &optional (start-offset 0) (end-offset 0))
  (multiple-value-bind (start-line start-character)
      (lsp-test-source-position source start-needle start-offset)
    (multiple-value-bind (end-line end-character)
        (lsp-test-source-position source end-needle end-offset)
      (lsp-test-code-action-request
       id uri start-line start-character end-line end-character only))))

(defun lsp-test-code-action-result (messages id)
  (let* ((response
           (find id messages
                 :key (lambda (message)
                        (castam::json-object-get message "id"))
                 :test #'equal))
         (result (castam::json-object-get response "result")))
    (and (castam::json-array-p result)
         (castam::json-array-items result))))

(defun lsp-test-code-action-edits (action uri)
  (let* ((edit (castam::json-object-get action "edit"))
         (changes (castam::json-object-get edit "changes"))
         (edits (cdr (assoc uri
                            (castam::json-object-members changes)
                            :test #'string=))))
    (mapcar
     (lambda (item)
       (list (castam::json-object-get item "newText")
             (castam::json-object-get
              (castam::json-object-get item "range") "start")
             (castam::json-object-get
              (castam::json-object-get item "range") "end")))
     (castam::json-array-items edits))))

(defun lsp-test-action-by-title (actions needle)
  (find-if
   (lambda (action)
     (let ((title (castam::json-object-get action "title")))
       (and (stringp title) (search needle title))))
   actions))

(defun lsp-test-open-message (uri source)
  (lsp-test-notification
   "textDocument/didOpen"
   (castam::lsp-json-object
    "textDocument"
    (castam::lsp-json-object
     "uri" uri "version" 1 "text" source))))

(defun lsp-test-initialize-request (root)
  (lsp-test-request
   100 "initialize"
   (castam::lsp-json-object
    "rootUri" (castam::lsp-file-uri (namestring root)))))

(test lsp-code-actions-quickfix-details
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "foo: Int -> Int
LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = {}
LocalMaybe = choice { Some(Int), None }
partial: Int = let @Some(n) = (Some(1) as LocalMaybe) in n
Color = choice { Red }
c: Color = ?
point: { x: Int, y: Int } = { x = 1 }"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request 1 uri 0 0 0 20 "quickfix")
               (lsp-test-code-action-request 2 uri 2 0 2 40 "quickfix")
               (lsp-test-code-action-request 3 uri 4 0 4 60 "quickfix")
               (lsp-test-code-action-request 4 uri 6 0 6 20 "quickfix")
               (lsp-test-code-action-request 5 uri 7 0 7 40 "quickfix")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title
                           actions "Add definition")))
             (is (= 1 (length actions)))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "foo = ?" (first (first edits))))
               (is (= 0 (castam::json-object-get
                         (second (first edits)) "line")))))
           (let* ((actions (lsp-test-code-action-result messages 2))
                  (action (lsp-test-action-by-title
                           actions "missing method")))
             (is (= 1 (length actions)))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "size = ?" (first (first edits))))
               (is (= 2 (castam::json-object-get
                         (second (first edits)) "line")))))
           (let* ((actions (lsp-test-code-action-result messages 3))
                  (action (lsp-test-action-by-title
                           actions "Add else branch"))
                  (branches-action (lsp-test-action-by-title
                                    actions "Add else! branches")))
             (is (= 2 (length actions)))
             (is (not (null action)))
             (is (not (null branches-action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (equal " else ?" (first (first edits)))))
             (let ((edits (lsp-test-code-action-edits branches-action uri)))
               (is (= 1 (length edits)))
               (is (search "else!" (first (first edits))))
               (is (search "=> ?" (first (first edits))))))
           (let* ((actions (lsp-test-code-action-result messages 4))
                  (action (lsp-test-action-by-title
                           actions "Fill typed hole")))
             (is (= 1 (length actions)))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (equal "Red" (first (first edits))))))
           (let* ((actions (lsp-test-code-action-result messages 5))
                  (action (lsp-test-action-by-title
                           actions "Add missing field")))
             (is (= 1 (length actions)))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "y = ?" (first (first edits)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-non-exhaustive-branches
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Role = choice { NoneRole, Dict(String), Proof }
f: Role -> String =
  @NoneRole => \"none\"
  <| @Dict(id) => id

g: Role -> Int = r =>
  match (r) {
    @NoneRole => 0
  }

h: Role -> Int = r =>
  let @NoneRole = r else! {
    @Dict(_) => 1
  } in 0

k: Role -> Int = r =>
  let @NoneRole = r in 0"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request 2 uri 2 2 3 20 "quickfix")
               (lsp-test-code-action-request 3 uri 6 2 8 3 "quickfix")
               (lsp-test-code-action-request 4 uri 11 26 13 3 "quickfix")
               (lsp-test-code-action-request 5 uri 16 2 16 24 "quickfix")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           ;; <| branch list missing Proof
           (let* ((actions (lsp-test-code-action-result messages 2))
                  (action (lsp-test-action-by-title actions "Add missing branch")))
             (is (not (null action)))
             (is (equal "quickfix" (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "<| @Proof => ?" (first (first edits))))))
           ;; match missing Dict and Proof
           (let* ((actions (lsp-test-code-action-result messages 3))
                  (action (lsp-test-action-by-title actions "Add 2 missing branches")))
             (is (not (null action)))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "@Dict(_) => ?" (first (first edits))))
               (is (search "@Proof => ?" (first (first edits))))))
           ;; let ... else! { ... } missing Proof
           (let* ((actions (lsp-test-code-action-result messages 4))
                  (action (lsp-test-action-by-title actions "Add missing branch")))
             (is (not (null action)))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "@Proof => ?" (first (first edits))))))
           ;; let without else missing Dict and Proof
           (let* ((actions (lsp-test-code-action-result messages 5))
                  (else-action (lsp-test-action-by-title actions "Add else branch"))
                  (branches-action (lsp-test-action-by-title actions "Add else! branches")))
             (is (not (null else-action)))
             (is (not (null branches-action)))
             (let ((edits (lsp-test-code-action-edits branches-action uri)))
               (is (= 1 (length edits)))
               (is (search "else! {" (first (first edits))))
               (is (search "@Dict(_) => ?" (first (first edits))))
               (is (search "@Proof => ?" (first (first edits)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-else-handler-block-branches-roundtrip
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Role = choice { NoneRole, Dict(String), Proof }
f: Role -> Int = r =>
  let @NoneRole = r else! {
    @Dict(_) => 1,
    @Proof => 2
  } in 0

g: Role -> Int = r =>
  let @NoneRole = r else! @Dict(_) => 1 <| @Proof => 2 in 0

h: Maybe(Int) -> Int = m =>
  let @Some(x) = m else! @None => 0 in x"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request 2 uri 2 26 5 3 "refactor.rewrite")
               (lsp-test-code-action-request 3 uri 8 26 8 54 "refactor.rewrite")
               (lsp-test-code-action-request 4 uri 11 25 11 35 "refactor.rewrite")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           ;; else! { ... } -> <|
           (let* ((actions (lsp-test-code-action-result messages 2))
                  (action (lsp-test-action-by-title
                           actions "Convert else! block to pattern branches")))
             (is (not (null action)))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "@Dict(_) => 1" (first (first edits))))
               (is (search "<| @Proof => 2" (first (first edits))))))
           ;; else! <| -> { ... } (and no generic match action)
           (let* ((actions (lsp-test-code-action-result messages 3))
                  (action (lsp-test-action-by-title
                           actions "Convert else! branches to block"))
                  (generic (lsp-test-action-by-title
                            actions "Convert pattern branches to match")))
             (is (not (null action)))
             (is (null generic))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "{" (first (first edits))))
               (is (search "@Dict(_) => 1," (first (first edits))))
               (is (search "@Proof => 2" (first (first edits))))))
           ;; single-branch else! @None => 0 -> { ... }
           (let* ((actions (lsp-test-code-action-result messages 4))
                  (action (lsp-test-action-by-title
                           actions "Convert else! branches to block")))
             (is (not (null action)))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (search "{" (first (first edits))))
               (is (search "@None => 0" (first (first edits)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-module-path-and-unknown-import
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (main-file (merge-pathnames "main.ctm" root))
         (main-uri (castam::lsp-file-uri main-file))
         (source "import(\"utilx\")
main: Int = 1"))
    (cli-write-file root "util.ctm" "double: Int -> Int = x => x * 2
export { double }")
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message main-uri source)
               (lsp-test-code-action-request 1 main-uri 0 0 0 20 "quickfix")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title
                           actions "Change module path")))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action main-uri)))
               (is (= 1 (length edits)))
               (is (equal "import(\"util\")" (first (first edits))))
               (is (= 0 (castam::json-object-get
                         (second (first edits)) "line"))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (util-file (merge-pathnames "util.ctm" root))
         (main-file (merge-pathnames "main.ctm" root))
         (util-uri (castam::lsp-file-uri util-file))
         (main-uri (castam::lsp-file-uri main-file))
         (util-source "double: Int -> Int = x => x * 2
export { double }")
         (main-source "main: Int = double(21)"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message util-uri util-source)
               (lsp-test-open-message main-uri main-source)
               (lsp-test-code-action-request 1 main-uri 0 0 0 22 "quickfix")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title
                           actions "Import \"double\"")))
             (is (= 1 (length actions)))
             (is (not (null action)))
             (is (equal "quickfix"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action main-uri)))
               (is (= 1 (length edits)))
               (is (equal (format nil "import(~S)~%" "util")
                          (first (first edits)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-refactors
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Name = newtype String
id: Int -> Int = (x) => x
anon = (y: Int) => y + 1
data: Type -> Type
data <- (A: Type) => choice { Some(A), None }
matchData: data(Int) -> Int = x => 1
main: Int = 1 + (2 * 3)
inlineable: Int = let value = 41 + 1 in value + 1
whereInline: Int = base where { base = 41 + 1 }
plus2: Int -> Int -> Int = a => b => a + b
piped: Int = 1 |> plus2(2)
curried: Int = (plus2(2))(1)"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-source-request
                1 uri source "(x) =>" "(x) =>" '("refactor") 1 1)
               (lsp-test-code-action-source-request
                2 uri source "anon = (y" "anon = (y" '("refactor"))
               (lsp-test-code-action-source-request
                3 uri source "x => 1" "x => 1" '("refactor"))
               (lsp-test-code-action-source-request
                4 uri source "2 * 3" "2 * 3" '("refactor.extract") 0 5)
               (lsp-test-code-action-source-request
                5 uri source "let value =" "let value ="
                '("refactor.inline") 4 4)
               (lsp-test-code-action-source-request
                6 uri source "base = 41" "base = 41" '("refactor.inline"))
               (lsp-test-code-action-source-request
                7 uri source "(y: Int) => y + 1" "(y: Int) => y + 1"
                '("refactor.extract") 0 (length "(y: Int) => y + 1"))
               (lsp-test-code-action-source-request
                8 uri source "1 |> plus2(2)" "1 |> plus2(2)"
                '("refactor.rewrite"))
               (lsp-test-code-action-source-request
                9 uri source "(plus2(2))(1)" "(plus2(2))(1)"
                '("refactor.rewrite"))
               (lsp-test-code-action-source-request
                10 uri source "Name = newtype" "Name = newtype"
                '("refactor"))
               (lsp-test-code-action-source-request
                11 uri source "2 * 3" "2 * 3" '("refactor.inline") 0 5)
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title
                           actions "Annotate parameter")))
             (is (= 1 (length actions)))
             (is (equal "refactor"
                        (castam::json-object-get action "kind")))
             (is (equal ": Int"
                        (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 2))
                  (action (lsp-test-action-by-title
                           actions "Add type signature")))
             (is (= 1 (length actions)))
             (is (equal "refactor"
                        (castam::json-object-get action "kind")))
             (is (search "anon:"
                         (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 3))
                  (action (lsp-test-action-by-title actions "Case split on")))
             (is (not (null action)))
             (is (equal "refactor"
                        (castam::json-object-get action "kind")))
             (is (search "(@Some(_)) => 1"
                         (first (first (lsp-test-code-action-edits action uri)))))
             (is (search "<| (@None) => 1"
                         (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 4))
                  (let-action (lsp-test-action-by-title actions "to let binding"))
                  (where-action
                    (lsp-test-action-by-title actions "to where binding")))
             (is (= 2 (length actions)))
             (is (equal "refactor.extract"
                        (castam::json-object-get let-action "kind")))
             (is (search "let extracted = 2 * 3"
                         (first (first (lsp-test-code-action-edits
                                        let-action uri)))))
             (is (search "where { extracted = 2 * 3 }"
                         (first (first (lsp-test-code-action-edits
                                        where-action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 5))
                  (action (lsp-test-action-by-title actions "Inline binding")))
             (is (= 1 (length actions)))
             (is (equal "refactor.inline"
                        (castam::json-object-get action "kind")))
             (is (equal "(41 + 1) + 1"
                        (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 6))
                  (action (lsp-test-action-by-title actions "Inline binding")))
             (is (= 1 (length actions)))
             (is (equal "(41 + 1)"
                        (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 7))
                  (action (lsp-test-action-by-title actions "Extract lambda")))
             (is (= 1 (length actions)))
             (is (equal "refactor.extract"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 2 (length edits)))
               (is (some (lambda (edit)
                           (search "extracted = (y: Int) => y + 1"
                                   (first edit)))
                         edits))
               (is (some (lambda (edit)
                           (equal "extracted" (first edit)))
                         edits))))
           (let* ((actions (lsp-test-code-action-result messages 8))
                  (action (lsp-test-action-by-title
                           actions "Convert pipeline")))
             (is (= 1 (length actions)))
             (is (equal "refactor.rewrite"
                        (castam::json-object-get action "kind")))
             (is (equal "plus2(2)(1)"
                        (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 9))
                  (action (lsp-test-action-by-title
                           actions "Convert curried application")))
             (is (= 1 (length actions)))
             (is (equal "refactor.rewrite"
                        (castam::json-object-get action "kind")))
             (is (equal "1 |> plus2(2)"
                        (first (first (lsp-test-code-action-edits action uri))))))
           (let* ((actions (lsp-test-code-action-result messages 10))
                  (action (lsp-test-action-by-title
                           actions "Generate newtype helpers")))
             (is (= 1 (length actions)))
             (is (equal "refactor"
                        (castam::json-object-get action "kind")))
             (let ((new-text
                     (first (first (lsp-test-code-action-edits action uri)))))
               (is (search "wrapName: String -> Name" new-text))
               (is (search "unwrapName: Name -> String" new-text))))
           (is (null (lsp-test-code-action-result messages 11))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-source
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "import(\"util\")
import(\"alpha\")
import(\"beta\")
main: Int = double(21) + triple(1)"))
    (cli-write-file root "util.ctm" "double: Int -> Int = x => x * 2
export { double }")
    (cli-write-file root "alpha.ctm" "unused: Int = 1
export { unused }")
    (cli-write-file root "beta.ctm" "triple: Int -> Int = x => x * 3
export { triple }")
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request
                1 uri 0 0 0 0 "source.organizeImports")
               (lsp-test-code-action-request
                2 uri 0 0 0 0 "source.fixAll")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title actions "Organize imports")))
             (is (= 1 (length actions)))
             (is (equal "source.organizeImports"
                        (castam::json-object-get action "kind")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 1 (length edits)))
               (is (equal (format nil "import(~S)~%import(~S)"
                                  "beta" "util")
                          (first (first edits))))
               (is (= 0 (castam::json-object-get
                         (second (first edits)) "line")))))
           (is (null (lsp-test-code-action-result messages 2))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "// keep this comment
import(\"util\")
// between imports
import(\"beta\")
main: Int = double(21) + triple(1)"))
    (cli-write-file root "util.ctm" "double: Int -> Int = x => x * 2
export { double }")
    (cli-write-file root "beta.ctm" "triple: Int -> Int = x => x * 3
export { triple }")
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request
                1 uri 2 0 2 0 "source.organizeImports")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (is (null (lsp-test-code-action-result messages 1))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "value: Int = 1
values: Int = 2
first: Int = valu
second: Int = valuess"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request 1 uri 0 0 0 0 "source.fixAll")
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (first actions)))
             (is (= 1 (length actions)))
             (is (equal "source.fixAll"
                        (castam::json-object-get action "kind")))
             (is (equal "Fix all quick fixes"
                        (castam::json-object-get action "title")))
             (let ((edits (lsp-test-code-action-edits action uri)))
               (is (= 2 (length edits)))
               (is (equal "value" (first (first edits))))
               (is (equal "values" (first (second edits)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))


(test lsp-code-actions-pipeline-branch-match
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int = x => x |> (
    (@Some(value)) => value
    <| (@None) => 0
  )"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-source-request
                1 uri source "x |> (" "x |> (" '("refactor.rewrite"))
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title
                           actions "Convert pipeline")))
             (is (= 1 (length actions)))
             (is (equal "refactor.rewrite"
                        (castam::json-object-get action "kind")))
             (let* ((edits (lsp-test-code-action-edits action uri))
                    (new-text (first (first edits)))
                    (start (second (first edits)))
                    (end (third (first edits)))
                    (start-index
                      (castam::lsp-position-to-char-index
                       source
                       (castam::json-object-get start "line")
                       (castam::json-object-get start "character")))
                    (end-index
                      (castam::lsp-position-to-char-index
                       source
                       (castam::json-object-get end "line")
                       (castam::json-object-get end "character")))
                    (converted
                      (concatenate 'string
                                   (subseq source 0 start-index)
                                   new-text
                                   (subseq source end-index)))
                    (analysis
                      (castam:analyze-source
                       converted :module-name "main"
                       :path "/tmp/main.ctm")))
               (is (search "((@Some(value)) => value" new-text))
               (is (search ")(x)" new-text))
               (is (null (castam::analysis-result-diagnostics analysis))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-prelude-document-analysis
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (prelude-path (castam::prelude-source-pathname))
         (uri (castam::lsp-file-uri prelude-path))
         (source (castam::read-prelude-source)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "Vect(n, A)")))
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((notifications
                    (lsp-test-messages-with-method
                     messages "textDocument/publishDiagnostics"))
                  (published
                    (find-if
                     (lambda (notification)
                       (let ((params
                               (castam::json-object-get
                                notification "params")))
                         (equal uri
                                (castam::json-object-get params "uri"))))
                     notifications)))
             (is (not (null published)))
             (is (= 0 (length
                       (castam::json-array-items
                        (castam::json-object-get
                         (castam::json-object-get published "params")
                         "diagnostics"))))))
           (let* ((response
                    (find 1 messages
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (hover (castam::json-object-get response "result")))
             (is (not (null hover)))
             (is (search "Vect"
                         (castam::json-object-get
                          (castam::json-object-get hover "contents")
                          "value")))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))


(test lsp-virtual-document-analysis
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root)))
    (castam::lsp-ensure-virtual-document server)
    (let* ((uri (castam::lsp-file-uri
                 (castam::lsp-server-virtual-document-path server)))
           (source (castam::lsp-server-virtual-document-source server)))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (lsp-test-position-of source "Int:")))
                 (lsp-test-request 999 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((notifications
                      (lsp-test-messages-with-method
                       messages "textDocument/publishDiagnostics"))
                    (published
                      (find-if
                       (lambda (notification)
                         (let ((params
                                 (castam::json-object-get
                                  notification "params")))
                           (equal uri
                                  (castam::json-object-get params "uri"))))
                       notifications)))
               (is (not (null published)))
               (is (= 0 (length
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get published "params")
                           "diagnostics"))))))
             (let* ((response
                      (find 1 messages
                            :key (lambda (message)
                                   (castam::json-object-get message "id"))
                            :test #'equal))
                    (hover (castam::json-object-get response "result")))
               (is (not (null hover)))
               (is (search "Int"
                           (castam::json-object-get
                            (castam::json-object-get hover "contents")
                            "value")))))
        (castam::lsp-cleanup-virtual-document server)
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))


(defun lsp-test-response-by-id (messages id)
  (find id messages
        :key (lambda (message)
               (castam::json-object-get message "id"))
        :test #'equal))

(defun lsp-test-published-diagnostics (messages uri)
  (let* ((notifications
           (lsp-test-messages-with-method
            messages "textDocument/publishDiagnostics"))
         (published
           (find-if
            (lambda (notification)
              (let ((params
                      (castam::json-object-get notification "params")))
                (equal uri (castam::json-object-get params "uri"))))
            notifications)))
    (values
     (not (null published))
     (and published
          (castam::json-array-items
           (castam::json-object-get
            (castam::json-object-get published "params")
            "diagnostics"))))))

(test lsp-declaration-file-analysis-and-rename
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (decl-file (merge-pathnames "shape.d.ctm" root))
         (impl-file (merge-pathnames "shape.ctm" root))
         (decl-uri (castam::lsp-file-uri decl-file))
         (impl-uri (castam::lsp-file-uri impl-file))
         (decl-source
           "Shape = choice { Circle(Int), Rect(Int, Int) }
area: (Shape) -> Int
label: (Shape) -> String")
         (impl-source
           "area = (@Circle(r)) => r * r
  <| (@Rect(w, h)) => w * h
label = (@Circle(r)) => \"circle\"
  <| (@Rect(w, h)) => \"rect\"
export { Shape, area, label }"))
    (cli-write-file root "shape.d.ctm" decl-source)
    (cli-write-file root "shape.ctm" impl-source)
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message decl-uri decl-source)
               (lsp-test-open-message impl-uri impl-source)
               (lsp-test-request
                1 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "Shape =")))
               (lsp-test-request
                2 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "area:")))
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "Shape)")))
               (lsp-test-request
                4 "textDocument/references"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "area:")
                 "context" (castam::lsp-json-object
                            "includeDeclaration" :true)))
               (lsp-test-request
                5 "textDocument/rename"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "area:")
                 "newName" "size"))
               (lsp-test-request 6 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (multiple-value-bind (published diagnostics)
               (lsp-test-published-diagnostics messages decl-uri)
             (is (not (null published)))
             (is (= 0 (length diagnostics))))
           (let* ((response (lsp-test-response-by-id messages 1))
                  (locations
                    (castam::json-array-items
                     (castam::json-object-get response "result"))))
             (is (plusp (length locations)))
             (is (some (lambda (location)
                         (search "shape.d.ctm"
                                 (castam::json-object-get location "uri")))
                       locations)))
           (let* ((response (lsp-test-response-by-id messages 2))
                  (locations
                    (castam::json-array-items
                     (castam::json-object-get response "result"))))
             (is (some (lambda (location)
                         (search "shape.d.ctm"
                                 (castam::json-object-get location "uri")))
                       locations))
             (is (some (lambda (location)
                         (search "shape.ctm"
                                 (castam::json-object-get location "uri")))
                       locations)))
           (let* ((response (lsp-test-response-by-id messages 3))
                  (hover (castam::json-object-get response "result"))
                  (value
                    (and hover
                         (castam::json-object-get
                          (castam::json-object-get hover "contents")
                          "value"))))
             (is (not (null hover)))
             (when value
               (is (search "Shape" value))))
           (let* ((response (lsp-test-response-by-id messages 4))
                  (locations
                    (castam::json-array-items
                     (castam::json-object-get response "result"))))
             (is (some (lambda (location)
                         (search "shape.d.ctm"
                                 (castam::json-object-get location "uri")))
                       locations))
             (is (some (lambda (location)
                         (search "shape.ctm"
                                 (castam::json-object-get location "uri")))
                       locations)))
           (let* ((response (lsp-test-response-by-id messages 5))
                  (edit (castam::json-object-get response "result"))
                  (changes (and edit
                                (castam::json-object-get edit "changes")))
                  (members (and changes
                                (castam::json-object-members changes))))
             (is (not (null changes)))
             (let ((decl-delta
                     (and members
                          (cdr (assoc decl-uri members :test #'string=))))
                   (impl-delta
                     (and members
                          (cdr (assoc impl-uri members :test #'string=)))))
               (is (plusp (length (castam::json-array-items decl-delta))))
               (is (plusp (length (castam::json-array-items impl-delta)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-declaration-file-diagnostics
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (decl-file (merge-pathnames "bad.d.ctm" root))
         (decl-uri (castam::lsp-file-uri decl-file))
         (decl-source
           "f: (Int) -> Int
x: Int = 1
g: (Int) -> Int")
         (impl-source
           "g = x => x
export { g }"))
    (cli-write-file root "bad.d.ctm" decl-source)
    (cli-write-file root "bad.ctm" impl-source)
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message decl-uri decl-source)
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (multiple-value-bind (published diagnostics)
               (lsp-test-published-diagnostics messages decl-uri)
             (is (not (null published)))
             (let ((codes
                     (mapcar
                      (lambda (diagnostic)
                        (castam::json-object-get diagnostic "code"))
                      diagnostics)))
               (is (member "invalid-declaration" codes :test #'string=))
               (is (member "missing-definition" codes :test #'string=)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-standalone-declaration-module-analysis
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (decl-file (merge-pathnames "types.d.ctm" root))
         (decl-uri (castam::lsp-file-uri decl-file))
         (decl-source
           "Color = choice { Red, Blue }
export { Color }"))
    (cli-write-file root "types.d.ctm" decl-source)
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message decl-uri decl-source)
               (lsp-test-request
                1 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" decl-uri)
                 "position" (lsp-test-position-of decl-source "Color =")))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (multiple-value-bind (published diagnostics)
               (lsp-test-published-diagnostics messages decl-uri)
             (is (not (null published)))
             (is (= 0 (length diagnostics))))
           (let* ((response (lsp-test-response-by-id messages 1))
                  (locations
                    (castam::json-array-items
                     (castam::json-object-get response "result"))))
             (is (plusp (length locations)))
             (is (some (lambda (location)
                         (search "types.d.ctm"
                                 (castam::json-object-get location "uri")))
                       locations))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-declaration-change-refreshes-dependents
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (decl-file (merge-pathnames "lib.d.ctm" root))
         (impl-file (merge-pathnames "lib.ctm" root))
         (main-file (merge-pathnames "main.ctm" root))
         (decl-uri (castam::lsp-file-uri decl-file))
         (impl-uri (castam::lsp-file-uri impl-file))
         (main-uri (castam::lsp-file-uri main-file))
         (decl-source "f: (Int) -> Int")
         (changed-source "f: (String) -> Int")
         (impl-source "f = x => x + 1
export { f }")
         (main-source "import(\"lib\")
main: () -> Int = () => f(1)"))
    (cli-write-file root "lib.d.ctm" decl-source)
    (cli-write-file root "lib.ctm" impl-source)
    (cli-write-file root "main.ctm" main-source)
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message main-uri main-source)
               (lsp-test-open-message impl-uri impl-source)
               (lsp-test-open-message decl-uri decl-source)
               (lsp-test-notification
                "textDocument/didChange"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" decl-uri "version" 2)
                 "contentChanges"
                 (castam::make-json-array
                  :items
                  (list (castam::lsp-json-object
                         "text" changed-source)))))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((notifications
                    (lsp-test-messages-with-method
                     messages "textDocument/publishDiagnostics"))
                  (published
                    (remove-if-not
                     (lambda (notification)
                       (let ((params
                               (castam::json-object-get
                                notification "params")))
                         (equal impl-uri
                                (castam::json-object-get params "uri"))))
                     notifications))
                  (last-published (first (last published)))
                  (diagnostics
                    (and last-published
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get
                            last-published "params")
                           "diagnostics")))))
             (is (not (null last-published)))
             (is (plusp (length diagnostics)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-stale-virtual-document-path-analysis
  (let* ((root (cli-temp-directory))
         (stale-root
           (merge-pathnames
            (format nil "castam-lsp-~D-~D/"
                    (get-universal-time) (random 1000000))
            root))
         (virtual-file (merge-pathnames "builtins.d.ctm" stale-root))
         (server (castam::make-lsp-server :root-path stale-root))
         (uri (castam::lsp-file-uri virtual-file))
         (source "Int: Type
String: Type"))
    (ensure-directories-exist virtual-file)
    (cli-write-file stale-root "builtins.d.ctm" source)
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "String:")))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (multiple-value-bind (published diagnostics)
               (lsp-test-published-diagnostics messages uri)
             (is (not (null published)))
             (is (= 0 (length diagnostics))))
           (let* ((response (lsp-test-response-by-id messages 1))
                  (locations
                    (castam::json-array-items
                     (castam::json-object-get response "result"))))
             (is (plusp (length locations)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-code-actions-missing-total
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source
           "loop: Nat -> Nat
loop <- (n) => loop(n)
badUse: Vect(loop(0), Int) -> Int
badUse = _ => 0"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-initialize-request root)
               (lsp-test-open-message uri source)
               (lsp-test-code-action-request
                1 uri 2 0 2 40 "quickfix")
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action
                    (lsp-test-action-by-title actions "Annotate")))
             (is (not (null action)))
             (when action
               (is (equal "quickfix"
                          (castam::json-object-get action "kind")))
               (let ((edits (lsp-test-code-action-edits action uri)))
                 (is (= 1 (length edits)))
                 (is (equal "total (Nat -> Nat)"
                            (first (first edits))))
                 (is (= 0 (castam::json-object-get
                           (second (first edits)) "line")))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-do-block-local-completion-and-hover
  (let* ((source "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! line = os.readLine(io) in
    os.print(\"x\", io)
  }")
         (analysis (castam::analyze-source source)))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (let ((occurrences
            (castam::semantic-info-occurrences
             (castam::analysis-result-semantic-info analysis))))
      (dolist (name '("io" "line"))
        (is (find-if
             (lambda (occurrence)
               (and (string= (castam::semantic-occurrence-name
                              occurrence)
                             name)
                    (castam::semantic-occurrence-type occurrence)))
             occurrences))))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items source 3 4)
      (is (equal "" error-output))
      (let ((labels
              (mapcar (lambda (item)
                        (castam::json-object-get item "label"))
                      items)))
        (is (member "io" labels :test #'string=))
        (is (member "line" labels :test #'string=)))))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! line = os.readLine(io) in
    os.print(\"x\", io)
  }"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "line = os.readLine")))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((response
                    (find 1 messages
                          :key (lambda (message)
                                 (castam::json-object-get message "id"))
                          :test #'equal))
                  (hover (castam::json-object-get response "result")))
             (is (not (null hover)))
             (is (search "ReadLine"
                         (castam::json-object-get
                          (castam::json-object-get hover "contents")
                          "value")))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-expands-aliases-and-newtypes
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Tally = { count: Int }
PIN = newtype String
PIN2 = newtype PIN
main: affine OSWorld(Ready) -> Tally -> PIN -> PIN2 -> Int =
  w0 => tally => pin => pin2 => 1"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "w0 =>")))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "tally =>")))
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "pin =>")))
               (lsp-test-request
                4 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "Tally =")))
               (lsp-test-request
                5 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "pin2 =>")))
               (lsp-test-request
                6 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "PIN2 =")))
               (lsp-test-request 7 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (flet ((hover-text (id)
                    (let* ((response
                             (find id messages
                                   :key (lambda (message)
                                          (castam::json-object-get
                                           message "id"))
                                   :test #'equal))
                           (hover (and response
                                       (castam::json-object-get
                                        response "result"))))
                      (and hover
                           (castam::json-object-get
                            (castam::json-object-get hover "contents")
                            "value")))))
             (let ((w0-hover (hover-text 1))
                   (tally-hover (hover-text 2))
                   (pin-hover (hover-text 3))
                   (alias-hover (hover-text 4))
                   (pin2-hover (hover-text 5))
                   (pin2-def-hover (hover-text 6)))
               (is (not (null w0-hover)))
               (is (not (null tally-hover)))
               (is (not (null pin-hover)))
               (is (not (null alias-hover)))
               (is (not (null pin2-hover)))
               (is (not (null pin2-def-hover)))
               (when w0-hover
                 (is (search "w0: affine OSWorld(Ready)" w0-hover))
                 (is (search "Expanded:" w0-hover))
                 (is (search "w0: affine World(OSState)(Ready)"
                             w0-hover)))
               (when tally-hover
                 (is (search "tally: Tally" tally-hover))
                 (is (search "tally: { count: Int }" tally-hover)))
               (when pin-hover
                 (is (search "pin: PIN" pin-hover))
                 (is (search "Expanded:" pin-hover))
                 (is (search "PIN = newtype String" pin-hover)))
               (when alias-hover
                 (is (search "Tally = { count: Int }"
                             alias-hover)))
               (when pin2-hover
                 (is (search "pin2: PIN2" pin2-hover))
                 (is (search "PIN2 = newtype PIN" pin2-hover))
                 (is (search "PIN = newtype String" pin2-hover)))
               (when pin2-def-hover
                 (is (search "PIN2 = newtype PIN" pin2-def-hover))
                 (is (search "PIN = newtype String" pin2-def-hover))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-avoids-core-s-expressions-and-function-body-expansions
  (let* ((lam
           (castam::make-core-lam-group
            :binders
            (list (castam::make-core-binder
                   :name "x"
                   :type (castam::make-core-global :id "std:Int")
                   :multiplicity :default
                   :visibility :explicit))
            :body (castam::make-core-var :index 0)))
         (root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "applyOne: (Int -> Int) -> Int
applyOne = fn => fn(1)
computed: Int
computed = applyOne((x: Int) => x + 1)
Alias: (A: Type) -> Type
Alias = (A: Type) => Maybe(A)"))
    (is (equal "(x: Int) => x"
               (castam::repl-format-doc-string
                (castam::repl-core-term-doc lam))))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "computed =")))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "Alias =")))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (flet ((hover-value (id)
                    (let* ((response (lsp-test-response-by-id messages id))
                           (hover (and response
                                       (castam::json-object-get
                                        response "result"))))
                      (and hover
                           (castam::json-object-get
                            (castam::json-object-get hover "contents")
                            "value")))))
             (let ((computed-hover (hover-value 1))
                   (alias-hover (hover-value 2)))
               (is (not (null computed-hover)))
               (is (not (null alias-hover)))
               (when computed-hover
                 (is (search "computed: Int" computed-hover))
                 (is (not (search "Expanded:" computed-hover)))
                 (is (not (search "LAM-GROUP" computed-hover))))
               (when alias-hover
                 (is (search "Alias:" alias-hover))
                 (is (not (search "LAM-GROUP" alias-hover)))
                 (is (not (search ":BINDER" alias-hover)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-function-alias-token-and-named-pattern-hover
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "idOf: (Int -> Int) -> Int -> Int
idOf = f => f
mkId = idOf((x: Int) => x + 1)
f: Nat -> Int
f = n => n |> (
  (@Z) => 0
  <| (whole @ S(k)) => k
)")
         (mkid-pos (lsp-test-position-of source "mkId"))
         (s-pos (lsp-test-position-of source "S(k)"))
         (whole-pos (lsp-test-position-of source "whole @ S")))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" whole-pos))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((tok-response (lsp-test-response-by-id messages 1))
                  (tok-result (castam::json-object-get tok-response "result"))
                  (data (castam::json-array-items
                         (castam::json-object-get tok-result "data")))
                  (line 0)
                  (character 0)
                  (mkid-type nil)
                  (s-type nil))
             (loop for i from 0 below (length data) by 5 do
               (let ((dl (elt data i))
                     (dc (elt data (+ i 1)))
                     (ti (elt data (+ i 3))))
                 (if (zerop dl)
                     (incf character dc)
                     (progn (incf line dl) (setf character dc)))
                 (when (and (= line
                               (castam::json-object-get mkid-pos "line"))
                            (= character
                               (castam::json-object-get mkid-pos "character")))
                   (setf mkid-type ti))
                 (when (and (= line
                               (castam::json-object-get s-pos "line"))
                            (= character
                               (castam::json-object-get s-pos "character")))
                   (setf s-type ti))))
             (is (eql mkid-type (castam::lsp-token-type-index "function")))
             (is (eql s-type (castam::lsp-token-type-index "constructor"))))
           (let* ((hover-response (lsp-test-response-by-id messages 2))
                  (hover (and hover-response
                              (castam::json-object-get hover-response "result")))
                  (text (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value"))))
             (is (not (null text)))
             (when text
               (is (search "whole: Nat" text))
               (is (not (search "Expanded:" text)))
               (is (not (search "choice {" text))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-named-pattern-hint-and-hover-use-name-span
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "f: Nat -> Int
f = n => n |> (
  (@Z) => 0
  <| (whole @ S(k)) => k
)")
         (whole-pos (lsp-test-position-of source "whole @ S"))
         (line (castam::json-object-get whole-pos "line"))
         (start-char (castam::json-object-get whole-pos "character"))
         (range
           (castam::lsp-json-object
            "start" (castam::lsp-json-object "line" 0 "character" 0)
            "end" (castam::lsp-json-object "line" 10 "character" 0))))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" whole-pos))
               (lsp-test-request
                2 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" range))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((h-response (lsp-test-response-by-id messages 1))
                  (hover (and h-response
                              (castam::json-object-get h-response "result")))
                  (hover-range
                    (and hover (castam::json-object-get hover "range")))
                  (h-start (and hover-range
                                (castam::json-object-get hover-range "start")))
                  (h-end (and hover-range
                              (castam::json-object-get hover-range "end"))))
             (is (not (null h-start)))
             (when h-start
               (is (= (castam::json-object-get h-start "line") line))
               (is (= (castam::json-object-get h-start "character") start-char))
               (is (= (castam::json-object-get h-end "line") line))
               (is (= (castam::json-object-get h-end "character")
                      (+ start-char 5)))))
           (let* ((i-response (lsp-test-response-by-id messages 2))
                  (hints (and i-response
                              (castam::json-array-items
                               (castam::json-object-get i-response "result"))))
                  (nat-chars nil))
             (dolist (hint hints)
               (let ((label (castam::json-object-get hint "label"))
                     (pos (castam::json-object-get hint "position")))
                 (when (and label
                            (string= label ": Nat")
                            pos
                            (= (castam::json-object-get pos "line") line))
                   (push (castam::json-object-get pos "character")
                         nat-chars))))
             (is (member (+ start-char 5) nat-chars))
             (is (not (member (+ start-char 12) nat-chars)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-desugared-operators
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "lessTest: (Int, Int) -> Bool = (alpha, beta) => alpha < beta
addTest: (Int, Int) -> Int = (gamma, delta) => gamma + delta
negTest: Int -> Int = epsilon => -epsilon
eqTest: (Int, Int) -> Bool = (zeta, eta) => zeta == eta"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "alpha < beta" 6)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "alpha < beta" 8)))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "gamma + delta" 6)))
                 (lsp-test-request
                  4 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "-epsilon" 0)))
                 (lsp-test-request
                  5 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "-epsilon" 1)))
                 (lsp-test-request
                  6 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "zeta == eta" 5)))
                 (lsp-test-request
                  7 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "zeta == eta" 8)))
                 (lsp-test-request 8 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (flet ((hover-text (id)
                      (let* ((response (lsp-test-response-by-id messages id))
                             (hover (and response
                                         (castam::json-object-get
                                          response "result"))))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let ((less-hover (hover-text 1))
                     (beta-hover (hover-text 2))
                     (add-hover (hover-text 3))
                     (neg-hover (hover-text 4))
                     (epsilon-hover (hover-text 5))
                     (eq-hover (hover-text 6))
                     (eta-hover (hover-text 7)))
                 (is (not (null less-hover)))
                 (is (search "less:" less-hover))
                 (is (not (null beta-hover)))
                 (is (search "beta: Int" beta-hover))
                 (is (not (search "less" beta-hover)))
                 (is (not (null add-hover)))
                 (is (search "add:" add-hover))
                 (is (not (null neg-hover)))
                 (is (search "neg:" neg-hover))
                 (is (not (null epsilon-hover)))
                 (is (search "epsilon: Int" epsilon-hover))
                 (is (not (search "neg" epsilon-hover)))
                 (is (not (null eq-hover)))
                 (is (search "eq:" eq-hover))
                 (is (not (null eta-hover)))
                 (is (search "eta: Int" eta-hover))
                 (is (not (search "eq" eta-hover))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-hover-branch-pattern-binders
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "MaybeInt = choice { Some(Int), None }
Box = choice { Full(MaybeInt), Empty }
f: Box -> Int = b => b |> (
    (@Empty) => 0
    <| (@Full(@Some(n))) => n
    <| (@Full(@None)) => 1
  )"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "@Full(@Some(n))" 12)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "=> n" 3)))
                 (lsp-test-request 3 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (flet ((hover-text (id)
                      (let* ((response (lsp-test-response-by-id messages id))
                             (hover (and response
                                         (castam::json-object-get
                                          response "result"))))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let ((binder-hover (hover-text 1))
                     (usage-hover (hover-text 2)))
                 (is (not (null binder-hover)))
                 (is (search "n: Int" binder-hover))
                 (is (not (null usage-hover)))
                 (is (search "n: Int" usage-hover)))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-hover-skips-keywords-and-wildcards
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Choice = choice { Box(Int), Empty }
f: affine IO -> Choice -> affine IO = io => c => c |> (
    (@Box(_)) => io
    <| (@Empty) => io
  )"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "affine IO -> Choice" 0)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "(@Box(_))" 6)))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "io =>" 0)))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (flet ((hover-result (id)
                      (castam::json-object-get
                       (lsp-test-response-by-id messages id)
                       "result")))
               (is (eq :null (hover-result 1)))
               (is (eq :null (hover-result 2)))
               (let* ((response (hover-result 3))
                      (hover-text
                        (and response
                             (castam::json-object-get
                              (castam::json-object-get response "contents")
                              "value"))))
                 (is (not (null response)))
                 (is (search "io: affine IO" hover-text)))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-operator-hover-specialization-and-definition
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "addTest: (Int, Int) -> Int = (a, b) => a + b
lessTest: (Int, Int) -> Bool = (a, b) => a < b"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "a + b" 2)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "a < b" 2)))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "a < b" 3)))
                 (lsp-test-request
                  4 "textDocument/definition"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "a < b" 2)))
                 (lsp-test-request
                  5 "textDocument/definition"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "a < b" 3)))
                 (lsp-test-request 6 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (labels ((result (id)
                        (castam::json-object-get
                         (lsp-test-response-by-id messages id)
                         "result"))
                      (hover-value (id)
                      (let ((hover (result id)))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let* ((add-hover (hover-value 1))
                      (less-hover (hover-value 2))
                      (less-edge-hover (hover-value 3))
                      (less-response (result 2))
                      (less-hover-range
                        (castam::json-object-get less-response "range"))
                      (less-definition (result 4))
                      (less-edge-definition (result 5))
                      (less-position
                        (lsp-test-position-of source "a < b"))
                      (expected-line
                        (castam::json-object-get less-position "line"))
                      (expected-character
                        (+ 2 (castam::json-object-get
                              less-position "character")))
                      (prelude-source (castam::read-prelude-source))
                      (prelude-lines
                        (uiop:split-string prelude-source
                                           :separator '(#\Newline)))
                      (impl-line
                        (position-if
                         (lambda (line)
                           (search "less = (x, y) => Prim.ltInt(x, y)" line))
                         prelude-lines))
                      (impl-character
                        (search "less" (nth impl-line prelude-lines))))
                 (is (search "add: (Int, Int) -> Int" add-hover))
                 (is (search "less: (Int, Int) -> Bool" less-hover))
                 (is (search "less: (Int, Int) -> Bool"
                             less-edge-hover))
                 (is (not (null less-hover-range)))
                 (when less-hover-range
                   (let ((start (castam::json-object-get
                                 less-hover-range "start"))
                         (end (castam::json-object-get
                               less-hover-range "end")))
                     (is (= expected-line
                            (castam::json-object-get start "line")))
                     (is (= expected-character
                            (castam::json-object-get start "character")))
                     (is (= (1+ expected-character)
                            (castam::json-object-get end "character")))))
                 (dolist (definition
                          (list less-definition less-edge-definition))
                   (is (not (null definition)))
                   (when definition
                     (let* ((location
                              (first (castam::json-array-items definition)))
                            (range
                              (castam::json-object-get location "range"))
                            (start
                              (castam::json-object-get range "start")))
                       (is (string=
                            (castam::lsp-file-uri
                             (castam::prelude-source-pathname))
                            (castam::json-object-get location "uri")))
                       (is (= impl-line
                              (castam::json-object-get start "line")))
                       (is (= impl-character
                              (castam::json-object-get
                               start "character")))))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-hover-flat-prelude-oracle-and-record
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "pin = { answer = 41, double = (x: Int) => x * 2 }
useParse: String -> Maybe(Int) = s => intParse(s)
main: () -> Int = () => pin.answer + pin.double(1)"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "intParse(s)" 0)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "pin.answer + pin.double" 0)))
                 (lsp-test-request 3 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (labels ((hover-value (id)
                        (let* ((response
                                 (lsp-test-response-by-id messages id))
                               (hover (and response
                                           (castam::json-object-get
                                            response "result"))))
                          (and hover
                               (castam::json-object-get
                                (castam::json-object-get hover "contents")
                                "value")))))
               (let ((parse-hover (hover-value 1))
                     (pin-hover (hover-value 2)))
                 (is (not (null parse-hover)))
                 (is (null (search "namespace " parse-hover)))
                 (is (search "intParse: String -> Maybe(Int)" parse-hover))
                 (is (not (null pin-hover)))
                 (is (null (search "namespace " pin-hover)))
                 (is (search "pin: { answer: Int, double: (x: Int) -> Int }"
                             pin-hover)))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-builtin-equal-hover-and-definition
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (local-line "f: (Int) -> Int = (Equal) => Equal")
         (source (format nil "p: Equal(1, 1) = Refl~%q: Equal<Int>(1, 1) = Refl~%~A~%" local-line)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-request
                1 "initialize"
                (castam::lsp-json-object
                 "rootUri" (castam::lsp-file-uri (namestring root))))
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri "version" 1 "text" source)))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 0 "character" 4)))
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 1 "character" 4)))
               (lsp-test-request
                4 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 0 "character" 4)))
               (lsp-test-request
                5 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 2
                             "character" (search "Equal" local-line :start2 18))))))
           (declare (ignore code error-output))
           (flet ((response-result (id)
                    (let ((resp (find id messages
                                      :key (lambda (m)
                                             (castam::json-object-get m "id")))))
                      (and resp (castam::json-object-get resp "result"))))
                  (hover-value (result)
                    (when (and result (not (eq result :null)))
                      (castam::json-object-get
                       (castam::json-object-get result "contents")
                       "value"))))
             (let ((implicit-hover (hover-value (response-result 2)))
                   (explicit-hover (hover-value (response-result 3)))
                   (definition (response-result 4))
                   (local-hover (hover-value (response-result 5))))
               (is (and implicit-hover
                        (search "Equal: <A: Type>" implicit-hover)))
               (is (and explicit-hover
                        (search "Equal: <A: Type>" explicit-hover)))
               (is (and definition (not (eq definition :null))))
               (when (and definition
                          (typep definition 'castam::json-array)
                          (plusp (length (castam::json-array-items definition))))
                 (is (search "builtins.d.ctm"
                             (castam::json-object-get
                              (first (castam::json-array-items definition))
                              "uri"))))
               (is (and local-hover
                        (search "Int" local-hover)
                        (not (search "<A: Type>" local-hover)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-rewrite-block-hover-and-diagnostics
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (uri (castam::lsp-file-uri (merge-pathnames "main.ctm" root)))
         (source "plusCommBlock: (n: Nat, m: Nat) -> Equal(plus(n, m), plus(m, n))
plusCommBlock <-
  (@Z, b) => sym(plusZRight(b))
  <| (@S(k), m) =>
    rewrite {
      plusComm(k, m),
      plusS(m, k),
      Refl
    }
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "m),")))
               (lsp-test-request 999 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (multiple-value-bind (published diagnostics)
               (lsp-test-published-diagnostics messages uri)
             (is (not (null published)))
             (is (= 0 (length diagnostics))))
           (let* ((response (lsp-test-response-by-id messages 1))
                  (hover (and response
                              (castam::json-object-get response "result"))))
             (is (not (null hover)))
             (is (search "Nat"
                         (castam::json-object-get
                          (castam::json-object-get hover "contents")
                          "value"))))
           (is (member "rewrite" castam::*lsp-keywords* :test #'string=)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-generic-constructor-types
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Deque = (A: Type) => choice { MkDeque(List(A)) }
dequeItems: <A: Type>(Deque(A)) -> List(A)
dequeItems <- <A: Type>(
  (@MkDeque(xs)) => xs
)
f: <A: Type>(A) -> Maybe({ value: A, next: List(A) }) = <A>(x) =>
  Some({ value = x, next = Nil })"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "choice { MkDeque" 9)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "@MkDeque" 1)))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "Some({ value = x" 0)))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (flet ((hover-value (id)
                      (let* ((response
                               (lsp-test-response-by-id messages id))
                             (hover (and response
                                         (castam::json-object-get
                                          response "result"))))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let ((definition-hover (hover-value 1))
                     (usage-hover (hover-value 2))
                     (some-hover (hover-value 3)))
                 (is (search "MkDeque: <A: Type>(List(A)) -> Deque(A)"
                             definition-hover))
                 (is (search "MkDeque: List(A) -> Deque(A)"
                             usage-hover))
                 (is (search "Some: { value: A, next: List(A) } -> Maybe({ value: A, next: List(A) })"
                             some-hover)))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-pattern-and-acc-type-display-preserves-names
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "checkEq: (xs: List(Nat), ys: List(Nat)) -> Dec(Equal(xs, ys))
checkEq <-
  (@Nil, @Nil) => Yes(Refl)
  <| (@Nil, @Cons(b, bs)) => No(p => noNilCons(p))
  <| (@Cons(a, rest), @Nil) => No(p => noConsNil(p))
  <| (@Cons(a, rest), @Cons(b, bs)) =>
    decEq(a, b) |> (
      (@Yes(p)) =>
        checkEq(rest, bs) |> (
          (@Yes(q)) => Yes(listConsCong(p, q))
          <| (@No(c)) => No(r => c(listEqTail(r)))
        )
      <| (@No(c)) => No(r => c(listEqHead(r)))
    )

accStep: (y: Nat, k: Nat, h: Acc(Less, plus(y, k))) -> Acc(Less, y)
accStep <-
  (y, @Z, h) => rewrite(sym(plusZRight(y)), h)
  <| (y, @S(k), h) =>
    rewrite(plusS(y, k), h) |> (
      (@AccIntro(below)) => below(y, { k = k, proof = Refl })
    )

unfoldCheck: <A: Type, R: (A, A) -> Type, B: A -> Type>(
  wf: (z: A) -> Acc(R, z),
  step: (x: A, rec: (y: A, erase R(y, x)) -> B(y)) -> B(x),
  x: A,
  ev: Acc(R, x)
) -> Equal(wfRecAcc(ev, step, x), step(x, (y, p) => wfRec(wf, step)(y)))
unfoldCheck = <A: Type, R: (A, A) -> Type, B: A -> Type>(wf, step, x, ev) =>
  ev |> ((@AccIntro(below)) => Refl)
")
         (range (castam::lsp-json-object
                 "start" (castam::lsp-json-object "line" 0 "character" 0)
                 "end" (castam::lsp-json-object "line" 40 "character" 0))))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object
                "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/inlayHint"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "range" range))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "(@AccIntro(below)) => below" 11)))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "(@AccIntro(below)) => Refl" 11)))
                 (lsp-test-request
                  4 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "unfoldCheck = <A:" 0)))
                 (lsp-test-request 5 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((hints-response (lsp-test-response-by-id messages 1))
                    (hints (castam::json-array-items
                            (castam::json-object-get hints-response "result")))
                    (labels (mapcar (lambda (hint)
                                      (castam::json-object-get hint "label"))
                                    hints)))
               (is (plusp (length labels)))
               (dolist (label labels)
                 (is (not (search "_0" label)))
                 (is (not (search "_1" label)))
                 (is (not (search "_2" label)))
                 (is (not (search "_3" label)))
                 (is (not (search "_9" label)))
                 (is (not (search "Acc( (" label))))
               (is (member ": Equal(rest, bs) -> Void" labels :test #'string=))
               (is (member ": Equal(Cons(a, rest), Cons(b, bs))"
                           labels :test #'string=))
               (is (member ": Acc(Less, plus(y, 0))" labels :test #'string=))
               (is (member ": Acc(Less, plus(y, S(k)))" labels :test #'string=)))
             (labels ((hover-value (id)
                        (let* ((response
                                 (lsp-test-response-by-id messages id))
                               (hover (and response
                                           (castam::json-object-get
                                            response "result"))))
                          (and hover
                               (castam::json-object-get
                                (castam::json-object-get hover "contents")
                                "value")))))
               (let ((acc-below (hover-value 2))
                     (unfold-below (hover-value 3))
                     (unfold-fn (hover-value 4)))
                 (is (and acc-below
                          (search "Less(y0, S(plus(y, k)))" acc-below)
                          (search "Acc(Less, y0)" acc-below)
                          (not (search "_0" acc-below))
                          (not (search "_1" acc-below))))
                 (is (and unfold-below
                          (search "(y: A, erase R(y, x)) ->" unfold-below)
                          (search "Acc(R, y)" unfold-below)
                          (not (search "_0" unfold-below))
                          (not (search "_1" unfold-below))))
                 (is (and unfold-fn
                          (not (search "_0" unfold-fn)))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-semantic-tokens-branch-parameters-and-acc-builtins
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "accStep: (y: Nat, k: Nat, h: Acc(Less, plus(y, k))) -> Acc(Less, y)
accStep <-
  (y, @Z, h) => rewrite(sym(plusZRight(y)), h)
  <| (y, @S(k), h) =>
    rewrite(plusS(y, k), h) |> (
      (@AccIntro(below)) => below(y, { k = k, proof = Refl })
    )

idWf: (n: Nat) -> Nat
idWf = wfRec(wfNatLess, (x, rec) => let tmp = x in tmp)
"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (list line character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (let ((p (at "Acc(Less, plus" 0)))
                                (castam::lsp-json-object
                                 "line" (first p) "character" (second p)))))
                 (lsp-test-request
                  3 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (let ((p (at "wfRec(wfNatLess" 0)))
                                (castam::lsp-json-object
                                 "line" (first p) "character" (second p)))))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (multiple-value-bind (published diagnostics)
                 (lsp-test-published-diagnostics messages uri)
               (is (not (null published)))
               (is (= 0 (length diagnostics))))
             (let* ((tok-response (lsp-test-response-by-id messages 1))
                    (data (castam::json-array-items
                           (castam::json-object-get
                            (castam::json-object-get tok-response "result")
                            "data")))
                    (line 0)
                    (character 0)
                    (decoded nil))
               (loop for i from 0 below (length data) by 5 do
                 (let ((dl (elt data i))
                       (dc (elt data (+ i 1)))
                       (len (elt data (+ i 2)))
                       (ti (elt data (+ i 3))))
                   (if (zerop dl)
                       (incf character dc)
                       (progn (incf line dl) (setf character dc)))
                   (push (list line character len ti) decoded)))
               (setf decoded (nreverse decoded))
               (flet ((token-type-at (pos)
                        (let ((tok (find-if
                                    (lambda (entry)
                                      (and (= (first entry) (first pos))
                                           (= (second entry) (second pos))))
                                    decoded)))
                          (and tok (fourth tok)))))
                 (let ((type-idx (castam::lsp-token-type-index "type"))
                       (param-idx (castam::lsp-token-type-index "parameter"))
                       (var-idx (castam::lsp-token-type-index "variable"))
                       (ctor-idx (castam::lsp-token-type-index "constructor"))
                       (fn-idx (castam::lsp-token-type-index "function")))
                   (is (eql type-idx (token-type-at (at "Acc(Less, plus" 0))))
                   (is (eql type-idx (token-type-at (at "Acc(Less, y)" 0))))
                   (is (eql ctor-idx (token-type-at (at "@AccIntro(below)" 1))))
                   (is (eql fn-idx (token-type-at (at "wfRec(wfNatLess" 0))))
                   (is (eql param-idx (token-type-at (at "(y, @Z, h)" 1))))
                   (is (eql param-idx (token-type-at (at "(y, @Z, h)" 8))))
                   (is (eql param-idx (token-type-at (at "(y, @S(k), h)" 1))))
                   (is (eql param-idx (token-type-at (at "(y, @S(k), h)" 7))))
                   (is (eql param-idx (token-type-at (at "(y, @S(k), h)" 11))))
                   (is (eql param-idx (token-type-at (at "(@AccIntro(below))" 11))))
                   (is (eql param-idx (token-type-at (at "below(y," 0))))
                   (is (eql param-idx (token-type-at (at "below(y," 6))))
                   (is (eql var-idx (token-type-at (at "let tmp = x" 4))))
                   (is (eql var-idx (token-type-at (at "in tmp)" 3)))))))
             (flet ((hover-value (id)
                      (let* ((response (lsp-test-response-by-id messages id))
                             (hover (and response
                                         (castam::json-object-get
                                          response "result"))))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let ((acc-hover (hover-value 2))
                     (wfrec-hover (hover-value 3)))
                 (is (and acc-hover (search "Acc:" acc-hover)))
                 (is (and wfrec-hover (search "wfRec:" wfrec-hover))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-record-spread-update-navigation
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Box = { width: Int, height: Int }
seed: Int = 10
update: Box -> Box = base => { ...base, width = seed }
"))
    (flet ((at (needle offset)
             (let* ((position (lsp-test-position-of source needle))
                    (line (castam::json-object-get position "line"))
                    (character
                      (+ (castam::json-object-get position "character")
                         offset)))
               (castam::lsp-json-object "line" line "character" character))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "...base," 3)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "width = seed" 0)))
                 (lsp-test-request
                  3 "textDocument/completion"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (at "= seed" 2)))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (multiple-value-bind (published diagnostics)
                 (lsp-test-published-diagnostics messages uri)
               (is (not (null published)))
               (is (= 0 (length diagnostics))))
             (flet ((hover-value (id)
                      (let* ((response (lsp-test-response-by-id messages id))
                             (hover (and response
                                         (castam::json-object-get
                                          response "result"))))
                        (and hover
                             (castam::json-object-get
                              (castam::json-object-get hover "contents")
                              "value")))))
               (let ((base-hover (hover-value 1))
                     (field-hover (hover-value 2))
                     (completion-response
                       (lsp-test-response-by-id messages 3)))
                 (is (and base-hover (search "base" base-hover)))
                 (is (and field-hover (search "width" field-hover)))
                 (let ((items
                         (castam::json-array-items
                          (castam::json-object-get
                           completion-response "result"))))
                   (is (find "seed" items
                             :key (lambda (item)
                                    (castam::json-object-get item "label"))
                             :test #'equal))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-prelude-oracle-definition-and-semantic-tokens
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "toNat: Int -> Nat
toNat = intMeasure

useReader: affine Reader -> affine Reader
useReader = r => r
"))
    (labels ((decode-tokens (data)
               (let ((line 0)
                     (col 0)
                     (result nil))
                 (loop for rest on data by (lambda (xs) (nthcdr 5 xs))
                       while (>= (length rest) 5)
                       do (let ((dl (first rest))
                                (dc (second rest))
                                (len (third rest))
                                (kind (fourth rest)))
                            (incf line dl)
                            (setf col (if (zerop dl) (+ col dc) dc))
                            (push (list line col len kind) result)))
                 (nreverse result))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/definition"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (lsp-test-position-of source "intMeasure")))
                 (lsp-test-request
                  2 "textDocument/definition"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (lsp-test-position-of source "Reader ->")))
                 (lsp-test-request
                  3 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (dolist (id '(1 2))
               (let* ((response (lsp-test-response-by-id messages id))
                      (result (and response
                                   (castam::json-object-get response "result")))
                      (locations (and (castam::json-array-p result)
                                      (castam::json-array-items result)))
                      (location (first locations)))
                 (is (= 1 (length locations)))
                 (is (and location
                          (search "primitive.ctm"
                                  (castam::json-object-get location "uri"))))))
             (let* ((response (lsp-test-response-by-id messages 3))
                    (data (castam::json-array-items
                           (castam::json-object-get
                            (castam::json-object-get response "result")
                            "data")))
                    (tokens (decode-tokens data))
                    (floor-tok (find-if (lambda (tok)
                                          (and (= (first tok) 1)
                                               (= (second tok) 8)
                                               (= (third tok) 10)))
                                        tokens))
                    (reader-tok (find-if (lambda (tok)
                                           (and (= (first tok) 3)
                                                (= (second tok) 18)
                                                (= (third tok) 6)))
                                         tokens)))
               (is (not (null floor-tok)))
               (when floor-tok
                 (is (= (castam::lsp-token-type-index "function")
                        (fourth floor-tok))))
               (is (not (null reader-tok)))
               (when reader-tok
                 (is (= (castam::lsp-token-type-index "type")
                        (fourth reader-tok))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-interface-parameter-semantic-tokens
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "MyOrd = interface (A: Type | Eq(A)) => { cmp: (A, A) -> Bool }
"))
    (labels ((decode-tokens (data)
               (let ((line 0)
                     (col 0)
                     (result nil))
                 (loop for rest on data by (lambda (xs) (nthcdr 5 xs))
                       while (>= (length rest) 5)
                       do (let ((dl (first rest))
                                (dc (second rest))
                                (len (third rest))
                                (kind (fourth rest)))
                            (incf line dl)
                            (setf col (if (zerop dl) (+ col dc) dc))
                            (push (list line col len kind) result)))
                 (nreverse result))))
      (unwind-protect
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)))
                 (lsp-test-request 2 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((response (lsp-test-response-by-id messages 1))
                    (data (castam::json-array-items
                           (castam::json-object-get
                            (castam::json-object-get response "result")
                            "data")))
                    (tokens (decode-tokens data))
                    (param-index (castam::lsp-token-type-index "parameter"))
                    (a-tokens
                      (remove-if-not
                       (lambda (tok)
                         (and (= (first tok) 0)
                              (= (third tok) 1)
                              (string= "A"
                                       (subseq source (second tok)
                                               (+ (second tok) (third tok))))))
                       tokens)))
               (is (= 4 (length a-tokens)))
               (dolist (tok a-tokens)
                 (is (= param-index (fourth tok))))))
        (uiop:delete-directory-tree root :validate t
                                    :if-does-not-exist :ignore)))))

(test lsp-match-local-completion-and-hover
  (let* ((source "sumMaybe: Maybe(Int) -> Int
sumMaybe = m =>
  match (m) {
    @Some(value) => value + 1,
    @None => 0
  }")
         (analysis (castam::analyze-source source)))
    (is (null (castam::analysis-result-diagnostics analysis)))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items source 3 20)
      (is (equal "" error-output))
      (let ((labels
              (mapcar (lambda (item)
                        (castam::json-object-get item "label"))
                      items)))
        (is (member "value" labels :test #'string=))
        (is (member "m" labels :test #'string=))))
    (is (null (castam::lsp-extract-let-refactor-specs
               analysis source "file:///tmp/main.ctm" 3 4 3 29)))))

(test lsp-typed-hole-hint-hover-and-inlay-hints
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w => ?"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "?")))
               (lsp-test-request
                2 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object
                                   "line" 0 "character" 0)
                          "end" (castam::lsp-json-object
                                 "line" 3 "character" 0))))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((publish
                    (find "textDocument/publishDiagnostics" messages
                          :key (lambda (message)
                                 (castam::json-object-get message "method"))
                          :test #'equal))
                  (diagnostics
                    (and publish
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get publish "params")
                           "diagnostics"))))
                  (hole-diag (first diagnostics))
                  (hover-response (lsp-test-response-by-id messages 1))
                  (hover-result
                    (and hover-response
                         (castam::json-object-get hover-response "result")))
                  (hover-text
                    (and (castam::json-object-p hover-result)
                         (castam::json-object-get
                          (castam::json-object-get hover-result "contents")
                          "value")))
                  (inlay-response (lsp-test-response-by-id messages 2))
                  (inlay-items
                    (and inlay-response
                         (castam::json-array-items
                          (castam::json-object-get inlay-response "result"))))
                  (inlay-labels
                    (mapcar (lambda (item)
                              (castam::json-object-get item "label"))
                            inlay-items)))
             (is (= 1 (length diagnostics)))
             (when hole-diag
               (is (equal "typed-hole"
                          (castam::json-object-get hole-diag "code")))
               (is (= 4 (castam::json-object-get hole-diag "severity")))
               (is (equal "hole: affine OSWorld(Done)"
                          (castam::json-object-get hole-diag "message"))))
             (is (not (null hover-text)))
             (when hover-text
               (is (search "?: affine OSWorld(Done)" hover-text))
               (is (search "w: affine OSWorld(Ready)" hover-text)))
             (is (member ": affine OSWorld(Done)" inlay-labels :test #'equal))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "named.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "f: Int -> String = x => ?next"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "?next")))
               (lsp-test-request
                2 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object
                                   "line" 0 "character" 0)
                          "end" (castam::lsp-json-object
                                 "line" 1 "character" 0))))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((publish
                    (find "textDocument/publishDiagnostics" messages
                          :key (lambda (message)
                                 (castam::json-object-get message "method"))
                          :test #'equal))
                  (diagnostics
                    (and publish
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get publish "params")
                           "diagnostics"))))
                  (hole-diag (first diagnostics))
                  (hover-response (lsp-test-response-by-id messages 1))
                  (hover-result
                    (and hover-response
                         (castam::json-object-get hover-response "result")))
                  (hover-text
                    (and (castam::json-object-p hover-result)
                         (castam::json-object-get
                          (castam::json-object-get hover-result "contents")
                          "value")))
                  (inlay-response (lsp-test-response-by-id messages 2))
                  (inlay-items
                    (and inlay-response
                         (castam::json-array-items
                          (castam::json-object-get inlay-response "result"))))
                  (inlay-labels
                    (mapcar (lambda (item)
                              (castam::json-object-get item "label"))
                            inlay-items)))
             (is (= 1 (length diagnostics)))
             (when hole-diag
               (is (= 4 (castam::json-object-get hole-diag "severity")))
               (is (equal "hole ?next: String"
                          (castam::json-object-get hole-diag "message"))))
             (is (not (null hover-text)))
             (when hover-text
               (is (search "?next: String" hover-text))
               (is (search "x: Int" hover-text)))
             (is (member ": String" inlay-labels :test #'equal))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(defun lsp-test-typed-hole-actions (source)
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (pos (lsp-test-position-of source "?"))
         (line (castam::json-object-get pos "line"))
         (ch (castam::json-object-get pos "character")))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri "version" 1 "text" source)))
               (lsp-test-request
                1 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object "line" line "character" ch)
                          "end" (castam::lsp-json-object "line" line "character" (1+ ch)))
                 "context" (castam::lsp-json-object
                            "only" (castam::make-json-array :items (list "quickfix")))))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((resp (lsp-test-response-by-id messages 1))
                  (items (and resp
                              (castam::json-array-items
                               (castam::json-object-get resp "result")))))
             (mapcar
              (lambda (action)
                (let* ((title (castam::json-object-get action "title"))
                       (edit (castam::json-object-get action "edit"))
                       (changes (and edit (castam::json-object-get edit "changes")))
                       (edits (and changes
                                   (castam::json-array-items
                                    (castam::json-object-get changes uri))))
                       (new-text (and edits
                                      (castam::json-object-get (first edits) "newText"))))
                  (cons title new-text)))
              items)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test lsp-typed-hole-type-driven-code-actions
  ;; 1. Compatible local variable fill (skips incompatible String and erased params)
  (let ((actions (lsp-test-typed-hole-actions
                  "f: (n: Int, s: String, e: erase Int) -> Int = (n, s, e) => ?")))
    (is (equal "n" (cdr (assoc "Fill typed hole with n" actions :test #'equal))))
    (is (null (assoc "Fill typed hole with s" actions :test #'equal)))
    (is (null (assoc "Fill typed hole with e" actions :test #'equal))))
  ;; 2. Lambda introduction
  (let ((actions (lsp-test-typed-hole-actions
                  "f: (a: Int, b: Bool) -> Int = ?")))
    (is (equal "(a, b) => ?"
               (cdr (assoc "Introduce lambda" actions :test #'equal)))))
  ;; 3. Record literal skeleton
  (let ((actions (lsp-test-typed-hole-actions
                  "R = { a: Int, b: String }
r: R = ?")))
    (is (equal "{ a = ?, b = ? }"
               (cdr (assoc "Fill typed hole with record literal" actions :test #'equal)))))
  ;; 4. Multi-constructor choice fill
  (let ((actions (lsp-test-typed-hole-actions
                  "Color = choice { Red, Rgb(Int, Int, Int) }
c: Color = ?")))
    (is (equal "Red" (cdr (assoc "Fill typed hole with Red" actions :test #'equal))))
    (is (equal "Rgb(?, ?, ?)" (cdr (assoc "Fill typed hole with Rgb" actions :test #'equal)))))
  ;; 5. Case split on choice variable in context
  (let* ((actions (lsp-test-typed-hole-actions
                   "f: Maybe(Int) -> Int = m => ?"))
         (split (cdr (assoc "Case split on m" actions :test #'equal))))
    (is (stringp split))
    (when (stringp split)
      (is (search "match (m)" split))
      (is (search "@Some" split))
      (is (search "@None" split))
      ;; Generated match expression must parse cleanly
      (is (castam::surface-match-p (castam::parse-expression-raw split))))))

(defun lsp-test-typed-hole-hover (source)
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri "version" 1 "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (lsp-test-position-of source "?")))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((resp (lsp-test-response-by-id messages 1))
                  (res (and resp (castam::json-object-get resp "result"))))
             (and (castam::json-object-p res)
                  (castam::json-object-get
                   (castam::json-object-get res "contents")
                   "value"))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test lsp-typed-hole-multiplicity-hover-and-actions
  ;; 1. Erase target shows erase Int and allows filling with erase variable
  (let* ((src "f: (x: erase Int) -> erase Int = x => ?")
         (hover (lsp-test-typed-hole-hover src))
         (actions (lsp-test-typed-hole-actions src)))
    (is (search "?: erase Int" hover))
    (is (equal "x" (cdr (assoc "Fill typed hole with x" actions :test #'equal)))))
  ;; 2. Linear variable in default target shows (must use) and is NOT offered as fill
  (let* ((src "f: (x: linear Int) -> Int = x => ?")
         (hover (lsp-test-typed-hole-hover src))
         (actions (lsp-test-typed-hole-actions src)))
    (is (search "x: linear Int (must use)" hover))
    (is (null (assoc "Fill typed hole with x" actions :test #'equal))))
  ;; 3. Linear variable in linear target shows ?: linear Int and IS offered as fill
  (let* ((src "f: (x: linear Int) -> linear Int = x => ?")
         (hover (lsp-test-typed-hole-hover src))
         (actions (lsp-test-typed-hole-actions src)))
    (is (search "?: linear Int" hover))
    (is (search "x: linear Int (must use)" hover))
    (is (equal "x" (cdr (assoc "Fill typed hole with x" actions :test #'equal)))))
  ;; 4. Consumed affine variable shows (consumed) and is excluded from fill & case split
  (let* ((src "f: (x: affine Int) -> affine Int = x => let y = x + 1 in ?")
         (hover (lsp-test-typed-hole-hover src))
         (actions (lsp-test-typed-hole-actions src)))
    (is (search "x: affine Int (consumed)" hover))
    (is (null (assoc "Fill typed hole with x" actions :test #'equal))))
  (let* ((src "f: (m: affine Maybe(Int)) -> Int = m => let k = match (m) { @Some(n) => n, @None => 0 } in ?")
         (actions (lsp-test-typed-hole-actions src)))
    (is (null (assoc "Case split on m" actions :test #'equal)))))

(test lsp-member-completion-os-in-incomplete-let
  (dolist (line '("  let { _ = args } = os."
                  "  let @{ _ = args } = os."))
    (let ((source
            (format nil
                    "main: affine OSWorld(Ready) -> affine OSWorld(Done)~%main = w =>~%~A"
                    line)))
      (multiple-value-bind (items error-output)
          (lsp-test-completion-items source 2 (length line))
        (is (equal "" error-output))
        (let ((labels
                (mapcar (lambda (item)
                          (castam::json-object-get item "label"))
                        items)))
          (is (= 25 (length items)))
          (dolist (expected '("start" "exit" "println" "writer" "reader"))
            (is (member expected labels :test #'string=)))))))
  (let* ((line "  let { _ = args } = os.writer.")
         (source
           (format nil
                   "main: affine OSWorld(Ready) -> affine OSWorld(Done)~%main = w =>~%~A"
                   line)))
    (multiple-value-bind (items error-output)
        (lsp-test-completion-items source 2 (length line))
      (is (equal "" error-output))
      (let ((labels
              (mapcar (lambda (item)
                        (castam::json-object-get item "label"))
                      items)))
        (is (= 4 (length items)))
        (dolist (expected '("writeString" "writeLine" "flush" "close"))
          (is (member expected labels :test #'string=)))))))

(test lsp-type-mismatch-diagnostic-includes-expected-and-actual
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w =>
  let @{ io, world, _ = args } = os.start(w) in
  do (io) {
    os.exit(io, world)
  }"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((publish
                    (find "textDocument/publishDiagnostics" messages
                          :key (lambda (message)
                                 (castam::json-object-get message "method"))
                          :test #'equal))
                  (diagnostics
                    (and publish
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get publish "params")
                           "diagnostics"))))
                  (mismatch
                    (find "type-mismatch" diagnostics
                          :key (lambda (diag)
                                 (castam::json-object-get diag "code"))
                          :test #'equal))
                  (message (and mismatch
                                (castam::json-object-get mismatch "message"))))
             (is (not (null mismatch)))
             (is (equal "type mismatch: expected OSWorld(Running), got IO"
                        message))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "other.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "badCall = () => 1(2)
badSeq: List(Int) = [1, \"a\"]"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((publish
                    (find "textDocument/publishDiagnostics" messages
                          :key (lambda (message)
                                 (castam::json-object-get message "method"))
                          :test #'equal))
                  (diagnostics
                    (and publish
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get publish "params")
                           "diagnostics"))))
                  (messages-list
                    (mapcar (lambda (diag)
                              (castam::json-object-get diag "message"))
                            diagnostics)))
             (is (some (lambda (msg) (search "got Int" msg)) messages-list))
             (is (some (lambda (msg)
                         (and (search "expected Int" msg)
                              (search "got String" msg)))
                       messages-list))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-debounce-defers-diagnostics-across-typing-requests
  (is (>= castam::*lsp-default-debounce-ms* 400))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server
                  :root-path root :debounce-ms 1000))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" "x: Int = 1")))
               (lsp-test-notification
                "textDocument/didChange"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 2)
                 "contentChanges"
                 (castam::make-json-array
                  :items
                  (list (castam::lsp-json-object
                         "text" "x: Int = \"bad\"")))))
               (lsp-test-request
                1 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               (lsp-test-request
                2 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object
                                   "line" 0 "character" 0)
                          "end" (castam::lsp-json-object
                                 "line" 1 "character" 0))))
               (lsp-test-request
                3 "textDocument/codeAction"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object
                                   "line" 0 "character" 0)
                          "end" (castam::lsp-json-object
                                 "line" 0 "character" 10))
                 "context" (castam::lsp-json-object
                            "diagnostics"
                            (castam::make-json-array :items nil))))
               (lsp-test-request
                4 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 1)))
               (lsp-test-request
                5 "textDocument/documentSymbol"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 6 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let ((publish-v2-position
                   (position-if
                    (lambda (message)
                      (and (equal "textDocument/publishDiagnostics"
                                  (castam::json-object-get message "method"))
                           (= 2 (castam::json-object-get
                                 (castam::json-object-get message "params")
                                 "version"))))
                    messages)))
             (is (not (null publish-v2-position)))
             (dolist (req-id '(1 2 3 4 5))
               (let ((resp-pos
                       (position-if
                        (lambda (message)
                          (equal req-id
                                 (castam::json-object-get message "id")))
                        messages)))
                 (is (not (null resp-pos)))
                 (when (and publish-v2-position resp-pos)
                   (is (< resp-pos publish-v2-position)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-toplevel-mutual-symbols-hover-definition-and-holes
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         ;; Line 0: mutual {
         ;; Line 1:   /** A binder record */
         ;; Line 2:   Binder = { ty: CoreTerm }
         ;; Line 3:   CoreTerm <- choice { Leaf(Int), Pi(List(Binder)) }
         ;; Line 4:   even: total (Nat -> Bool)
         ;; Line 5:   even <- (@Z) => True <| (@S(k)) => odd(k)
         ;; Line 6:   odd: total (Nat -> Bool)
         ;; Line 7:   odd <- (@Z) => False <| (@S(k)) => even(k)
         ;; Line 8:   impl Eq(Binder) = { eq = (a, b) => True }
         ;; Line 9:   holeFn: Int -> Int
         ;; Line 10:  holeFn <- x => ?
         ;; Line 11: }
         (source "mutual {
  /** A binder record */
  Binder = { ty: CoreTerm }
  CoreTerm <- choice { Leaf(Int), Pi(List(Binder)) }
  even: total (Nat -> Bool)
  even <- (@Z) => True <| (@S(k)) => odd(k)
  odd: total (Nat -> Bool)
  odd <- (@Z) => False <| (@S(k)) => even(k)
  impl Eq(Binder) = { eq = (a, b) => True }
  holeFn: Int -> Int
  holeFn <- x => ?
}
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/documentSymbol"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               ;; Hover on Binder (line 2, char 3)
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 2 "character" 3)))
               ;; Hover on ? (line 10, char 17)
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 10 "character" 17)))
               ;; Go-to-definition on CoreTerm inside Binder (line 2, char 18)
               (lsp-test-request
                4 "textDocument/definition"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 2 "character" 18)))
               ;; Inlay hints across document
               (lsp-test-request
                5 "textDocument/inlayHint"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "range" (castam::lsp-json-object
                          "start" (castam::lsp-json-object "line" 0 "character" 0)
                          "end" (castam::lsp-json-object "line" 12 "character" 0))))
               ;; Semantic tokens across document
               (lsp-test-request
                6 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               ;; Completion inside impl Eq(Binder) body (line 8, char 37 -> right before True, empty prefix)
               (lsp-test-request
                7 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object "line" 8 "character" 37)))
               (lsp-test-request 8 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((diag-msg
                    (find-if
                     (lambda (m)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get m "method")))
                     messages))
                  (diags
                    (and diag-msg
                         (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get diag-msg "params")
                           "diagnostics"))))
                  (responses
                    (remove-if
                     (lambda (m)
                       (equal "textDocument/publishDiagnostics"
                              (castam::json-object-get m "method")))
                     messages)))
             (labels ((result-for (id)
                        (let ((resp (find id responses
                                          :key (lambda (m) (castam::json-object-get m "id"))
                                          :test #'equal)))
                          (and resp (castam::json-object-get resp "result")))))
               ;; Diagnostics: only the typed hole Hint (severity = 4)
               (is (= 1 (length diags)))
               (when diags
                 (is (= 4 (castam::json-object-get (first diags) "severity"))))
               ;; Document symbols include Binder, CoreTerm, even, odd, Eq(Binder), holeFn
               (let* ((syms (castam::json-array-items (result-for 1)))
                      (names (mapcar (lambda (s) (castam::json-object-get s "name")) syms)))
                 (is (member "Binder" names :test #'string=))
                 (is (member "CoreTerm" names :test #'string=))
                 (is (member "even" names :test #'string=))
                 (is (member "odd" names :test #'string=))
                 (is (member "Eq(Binder)" names :test #'string=))
                 (is (member "holeFn" names :test #'string=)))
               ;; Hover on Binder includes doc comment
               (let* ((hover (result-for 2))
                      (contents (and (castam::json-object-p hover)
                                     (castam::json-object-get hover "contents")))
                      (value (and (castam::json-object-p contents)
                                  (castam::json-object-get contents "value"))))
                 (is (stringp value))
                 (when (stringp value)
                   (is (search "A binder record" value))))
               ;; Hover on ? shows goal Int and context x: Int
               (let* ((hover (result-for 3))
                      (contents (and (castam::json-object-p hover)
                                     (castam::json-object-get hover "contents")))
                      (value (and (castam::json-object-p contents)
                                  (castam::json-object-get contents "value"))))
                 (is (stringp value))
                 (when (stringp value)
                   (is (search "Int" value))
                   (is (search "x: Int" value))))
               ;; Definition of CoreTerm inside Binder jumps to line 3
               (let* ((locs (castam::json-array-items (result-for 4)))
                      (def (first locs))
                      (range (and (castam::json-object-p def)
                                  (castam::json-object-get def "range")))
                      (start (and (castam::json-object-p range)
                                  (castam::json-object-get range "start"))))
                 (is (not (null start)))
                 (when start
                   (is (= 3 (castam::json-object-get start "line")))))
               ;; Inlay hints include typed hole hint
               (let* ((hints (castam::json-array-items (result-for 5)))
                      (labels (mapcar (lambda (h) (castam::json-object-get h "label")) hints)))
                 (is (some (lambda (lbl) (and (stringp lbl) (search "Int" lbl))) labels)))
               ;; Semantic tokens non-empty
               (let* ((toks (result-for 6))
                      (data (and (castam::json-object-p toks)
                                 (castam::json-array-items
                                  (castam::json-object-get toks "data")))))
                 (is (plusp (length data))))
               ;; Completion inside impl Eq(Binder) includes local params a, b and mutual symbol CoreTerm
               (let* ((items (castam::json-array-items (result-for 7)))
                      (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
                 (is (member "a" labels :test #'string=))
                 (is (member "b" labels :test #'string=))
                 (is (member "CoreTerm" labels :test #'string=))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-semantic-tokens-inferred-unique-constructor-application
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "r = {
  x = S(Z),
  y = S(S(Z))
}
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/semanticTokens/full"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((resp (find 1 messages
                              :key (lambda (m) (castam::json-object-get m "id"))
                              :test #'equal))
                  (data (castam::json-array-items
                         (castam::json-object-get
                          (castam::json-object-get resp "result") "data")))
                  (ctor-idx (castam::lsp-token-type-index "constructor"))
                  (line 0)
                  (col 0)
                  (s-tokens nil))
             (loop for (dl dc len tid mod) on data by (lambda (l) (nthcdr 5 l))
                   do (incf line dl)
                      (setf col (if (zerop dl) (+ col dc) dc))
                      (let* ((ls (castam::source-line-start-index source (1+ line)))
                             (txt (subseq source (+ ls col) (+ ls col len))))
                        (when (or (string= txt "S") (string= txt "Z"))
                          (push (list (1+ line) col txt tid) s-tokens))))
             ;; All 3 S occurrences and both Z occurrences must have constructor token type
             (is (= 5 (length s-tokens)))
             (dolist (tok s-tokens)
               (is (= ctor-idx (fourth tok))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-structured-doc-signature-help-hover-and-deprecated
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "/*!
 * @file Doc test module
 * @module main
 */

MyList <- (A: Type) => choice {
  /** Empty list */
  MyNil,
  /**
   * Non-empty node
   * @param 0(car) First element
   * @param 1(cdr) Remaining tail
   */
  MyCons(A, MyList(A))
}

/**
 * Combines two integers
 * @description
 * Adds both operands together.
 * @param 0(lhs) Left operand
 * @param 1(rhs) Right operand
 * @returns Sum of both operands
 * @time-complexity O(1)
 * @space-complexity O(1)
 * @deprecated Use plus instead
 */
addPair: (Int, Int) -> Int
addPair = (a, b) => a + b

sample = addPair(1, 2)
node = MyCons(1, MyNil)
head = match (node) {
  @MyCons(h, t) => h,
  @MyNil => 0
}
"))
    (unwind-protect
         (multiple-value-bind (sig-line sig-col)
             (lsp-test-source-position source "addPair(1, 2)" (length "addPair(1, "))
           (multiple-value-bind (ctor-line ctor-col)
               (lsp-test-source-position source "MyCons(1, MyNil)" (length "MyCons(1, "))
             (multiple-value-bind (pat-line pat-col)
                 (lsp-test-source-position source "@MyCons(h, t)" (length "@MyCons("))
               (multiple-value-bind (hover-line hover-col)
                   (lsp-test-source-position source "sample = addPair" (length "sample = "))
                 (multiple-value-bind (code messages error-output)
                     (lsp-test-run-server
                      server
                      (list
                       (lsp-test-notification
                        "textDocument/didOpen"
                        (castam::lsp-json-object
                         "textDocument"
                         (castam::lsp-json-object
                          "uri" uri
                          "version" 1
                          "text" source)))
                       (lsp-test-request
                        1 "textDocument/signatureHelp"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" sig-line "character" sig-col)))
                       (lsp-test-request
                        2 "textDocument/signatureHelp"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" ctor-line "character" ctor-col)))
                       (lsp-test-request
                        3 "textDocument/signatureHelp"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" pat-line "character" pat-col)))
                       (lsp-test-request
                        4 "textDocument/hover"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" hover-line "character" hover-col)))
                       (lsp-test-request
                        5 "textDocument/completion"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" hover-line
                                     "character" (+ hover-col 3))))
                       (lsp-test-request 6 "shutdown")
                       (lsp-test-notification "exit")))
                   (declare (ignore code))
                   (is (equal "" error-output))
                   (flet ((by-id (id)
                            (find id messages
                                  :key (lambda (m)
                                         (castam::json-object-get m "id"))
                                  :test #'equal)))
                     ;; 1. Function signatureHelp with 0(lhs), 1(rhs)
                     (let* ((res (castam::json-object-get (by-id 1) "result"))
                            (sig (first (castam::json-array-items
                                         (castam::json-object-get res "signatures"))))
                            (params (castam::json-array-items
                                     (castam::json-object-get sig "parameters")))
                            (p0 (first params))
                            (p1 (second params)))
                       (is (= 1 (castam::json-object-get res "activeParameter")))
                       (is (search "lhs: Int" (castam::json-object-get p0 "label")))
                       (is (equal "Left operand"
                                  (castam::json-object-get
                                   (castam::json-object-get p0 "documentation")
                                   "value")))
                       (is (search "rhs: Int" (castam::json-object-get p1 "label")))
                       (is (equal "Right operand"
                                  (castam::json-object-get
                                   (castam::json-object-get p1 "documentation")
                                   "value"))))
                     ;; 2. Constructor call signatureHelp with 0(car), 1(cdr)
                     (let* ((res (castam::json-object-get (by-id 2) "result"))
                            (sig (first (castam::json-array-items
                                         (castam::json-object-get res "signatures"))))
                            (params (castam::json-array-items
                                     (castam::json-object-get sig "parameters")))
                            (p0 (first params))
                            (p1 (second params)))
                       (is (= 1 (castam::json-object-get res "activeParameter")))
                       (is (search "car:" (castam::json-object-get p0 "label")))
                       (is (equal "First element"
                                  (castam::json-object-get
                                   (castam::json-object-get p0 "documentation")
                                   "value")))
                       (is (search "cdr:" (castam::json-object-get p1 "label")))
                       (is (equal "Remaining tail"
                                  (castam::json-object-get
                                   (castam::json-object-get p1 "documentation")
                                   "value"))))
                     ;; 3. Pattern-match constructor signatureHelp
                     (let* ((res (castam::json-object-get (by-id 3) "result"))
                            (sig (first (castam::json-array-items
                                         (castam::json-object-get res "signatures"))))
                            (params (castam::json-array-items
                                     (castam::json-object-get sig "parameters"))))
                       (is (= 0 (castam::json-object-get res "activeParameter")))
                       (is (search "car:" (castam::json-object-get (first params) "label"))))
                     ;; 4. Hover inherits separated signature doc and renders structured Markdown
                     (let* ((res (castam::json-object-get (by-id 4) "result"))
                            (val (castam::json-object-get
                                  (castam::json-object-get res "contents")
                                  "value")))
                       (is (search "Combines two integers" val))
                       (is (search "**Deprecated**: Use plus instead" val))
                       (is (search "`lhs` — Left operand" val))
                       (is (search "**Returns**: Sum of both operands" val))
                       (is (search "**Time Complexity**: O(1)" val)))
                     ;; 5. Completion marks @deprecated item with tag 1
                     (let* ((res (castam::json-object-get (by-id 5) "result"))
                            (item (find "addPair"
                                        (castam::json-array-items res)
                                        :key (lambda (x)
                                               (castam::json-object-get x "label"))
                                        :test #'equal))
                            (tags (and item
                                       (castam::json-object-get item "tags"))))
                       (is (not (null item)))
                       (is (equal '(1)
                                  (and tags
                                       (castam::json-array-items tags)))))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-doc-comment-plain-text-skeleton-and-tag-completion
  ;; 1. Typing /** above a function signature produces plain-text skeleton (no $1 tabstops)
  (let* ((source "/** */
mapPair: <A: Type>(List(A), A -> A) -> List(A)
")
         (items (lsp-test-completion-items source 0 3))
         (first-item (first items))
         (text-edit (and first-item
                         (castam::json-object-get first-item "textEdit")))
         (new-text (and text-edit
                        (castam::json-object-get text-edit "newText"))))
    (is (= 1 (length items)))
    (is (equal "/** ... */" (castam::json-object-get first-item "label")))
    (is (= 1 (castam::json-object-get first-item "insertTextFormat")))
    (is (stringp new-text))
    (is (null (search "$1" new-text)))
    (is (search "@param A " new-text))
    (is (search "@param 1 " new-text))
    (is (search "@param 2 " new-text))
    (is (search "@returns " new-text)))
  ;; 2. Typing /** above a choice constructor produces @param 0 / @param 1 without @returns
  (let* ((source "MyList <- (A: Type) => choice {
  /**
  MyCons(A, MyList(A))
}
")
         (items (lsp-test-completion-items source 1 5))
         (new-text (castam::json-object-get
                    (castam::json-object-get (first items) "textEdit")
                    "newText")))
    (is (= 1 (castam::json-object-get (first items) "insertTextFormat")))
    (is (search " * @param 0 " new-text))
    (is (search " * @param 1 " new-text))
    (is (null (search "   * @param 0 " new-text)))
    (is (null (search "@returns" new-text))))
  ;; 3. Typing @t inside a doc comment completes @time-complexity and @todo
  (let* ((source "/**
 * Summary
 * @t
 */
x = 1
")
         (items (lsp-test-completion-items source 2 5))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label"))
                         items)))
    (is (member "@time-complexity" labels :test #'string=))
    (is (member "@todo" labels :test #'string=))))

(test lsp-hover-nullary-constructor-has-no-empty-arrow
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "Relevance = choice { Runtime, Erased }
MyList <- (A: Type) => choice { MyNil, MyCons(A, MyList(A)) }
"))
    (unwind-protect
         (multiple-value-bind (rt-line rt-col)
             (lsp-test-source-position source "Runtime")
           (multiple-value-bind (nil-line nil-col)
               (lsp-test-source-position source "MyNil")
             (multiple-value-bind (code messages error-output)
                 (lsp-test-run-server
                  server
                  (list
                   (lsp-test-notification
                    "textDocument/didOpen"
                    (castam::lsp-json-object
                     "textDocument"
                     (castam::lsp-json-object
                      "uri" uri
                      "version" 1
                      "text" source)))
                   (lsp-test-request
                    1 "textDocument/hover"
                    (castam::lsp-json-object
                     "textDocument" (castam::lsp-json-object "uri" uri)
                     "position" (castam::lsp-json-object
                                 "line" rt-line "character" rt-col)))
                   (lsp-test-request
                    2 "textDocument/hover"
                    (castam::lsp-json-object
                     "textDocument" (castam::lsp-json-object "uri" uri)
                     "position" (castam::lsp-json-object
                                 "line" nil-line "character" nil-col)))
                   (lsp-test-request 3 "shutdown")
                   (lsp-test-notification "exit")))
               (declare (ignore code))
               (is (equal "" error-output))
               (flet ((hover-val (id)
                        (let ((msg (find id messages
                                         :key (lambda (m)
                                                (castam::json-object-get m "id"))
                                         :test #'equal)))
                          (castam::json-object-get
                           (castam::json-object-get
                            (castam::json-object-get msg "result")
                            "contents")
                           "value"))))
                 (let ((rt-val (hover-val 1))
                       (nil-val (hover-val 2)))
                   (is (search "Runtime: Relevance" rt-val))
                   (is (null (search "() ->" rt-val)))
                   (is (search "MyNil: <A: Type> MyList(A)" nil-val))
                   (is (null (search "() ->" nil-val))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-record-literal-field-completion-and-hover
  ;; 1. Field completion inside { xx } returns xxx with kind 5 (Field) and detail Int
  (let* ((source "a: { xxx: Int, yyy: Int } = { xx }")
         (items (lsp-test-completion-items source 0 32))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "xxx" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "Int" (castam::json-object-get first-item "detail"))))
  ;; 2. After assigning xxx, completion for yy returns yyy with kind 5
  (let* ((source "a: { xxx: Int, yyy: Int } = { xxx = 1, yy }")
         (items (lsp-test-completion-items source 0 41))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "yyy" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "Int" (castam::json-object-get first-item "detail"))))
  ;; 3. Hover on xxx and yyy works in both record type annotation and record literal value
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "a: { xxx: Int, yyy: Int } = { xxx = 1, yyy = 2 }
"))
    (unwind-protect
         (multiple-value-bind (t-xxx-l t-xxx-c)
             (lsp-test-source-position source "xxx: Int")
           (multiple-value-bind (t-yyy-l t-yyy-c)
               (lsp-test-source-position source "yyy: Int")
             (multiple-value-bind (v-xxx-l v-xxx-c)
                 (lsp-test-source-position source "xxx = 1")
               (multiple-value-bind (v-yyy-l v-yyy-c)
                   (lsp-test-source-position source "yyy = 2")
                 (multiple-value-bind (code messages error-output)
                     (lsp-test-run-server
                      server
                      (list
                       (lsp-test-notification
                        "textDocument/didOpen"
                        (castam::lsp-json-object
                         "textDocument"
                         (castam::lsp-json-object
                          "uri" uri
                          "version" 1
                          "text" source)))
                       (lsp-test-request
                        1 "textDocument/hover"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" t-xxx-l "character" t-xxx-c)))
                       (lsp-test-request
                        2 "textDocument/hover"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" t-yyy-l "character" t-yyy-c)))
                       (lsp-test-request
                        3 "textDocument/hover"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" v-xxx-l "character" v-xxx-c)))
                       (lsp-test-request
                        4 "textDocument/hover"
                        (castam::lsp-json-object
                         "textDocument" (castam::lsp-json-object "uri" uri)
                         "position" (castam::lsp-json-object
                                     "line" v-yyy-l "character" v-yyy-c)))
                       (lsp-test-request 5 "shutdown")
                       (lsp-test-notification "exit")))
                   (declare (ignore code))
                   (is (equal "" error-output))
                   (flet ((hover-val (id)
                            (let ((msg (find id messages
                                             :key (lambda (m)
                                                    (castam::json-object-get m "id"))
                                             :test #'equal)))
                              (castam::json-object-get
                               (castam::json-object-get
                                (castam::json-object-get msg "result")
                                "contents")
                               "value"))))
                     (is (search "xxx: Int" (hover-val 1)))
                     (is (search "yyy: Int" (hover-val 2)))
                     (is (search "xxx: Int" (hover-val 3)))
                     (is (search "yyy: Int" (hover-val 4)))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-named-and-newtype-record-literal-field-completion
  ;; Named record type inside mutual block with parse error on the value line
  (let* ((source "mutual {
  RecordEntry = { name: String, value: Int }
  rec: RecordEntry = { nam }
}
")
         (items (lsp-test-completion-items source 2 26))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "name" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "String" (castam::json-object-get first-item "detail"))))
  ;; Newtype-wrapped record type still gets field completion in LSP
  (let* ((source "User = newtype { username: String, age: Int }
u: User = { user }
")
         (items (lsp-test-completion-items source 1 16))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "username" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "String" (castam::json-object-get first-item "detail")))))

(test lsp-expected-choice-constructor-completion
  ;; 1. Annotated binding inside mutual block suggests Runtime (kind 4)
  (let* ((source "mutual {
  Relevance = choice { Runtime, Erased }
  x: Relevance = Runt
}
")
         (items (lsp-test-completion-items source 2 21))
         (item (find "Runtime" items
                     :key (lambda (x) (castam::json-object-get x "label"))
                     :test #'equal)))
    (is (not (null item)))
    (is (= 4 (castam::json-object-get item "kind")))
    (is (equal "Relevance" (castam::json-object-get item "detail"))))
  ;; 2. Record field assignment whose field type is a choice suggests Runtime
  (let* ((source "mutual {
  Relevance = choice { Runtime, Erased }
  Binder = { name: String, relevance: Relevance }
  b: Binder = { name = \"a\", relevance = Runt }
}
")
         (items (lsp-test-completion-items source 3 44))
         (item (find "Runtime" items
                     :key (lambda (x) (castam::json-object-get x "label"))
                     :test #'equal)))
    (is (not (null item)))
    (is (= 4 (castam::json-object-get item "kind")))
    (is (equal "Relevance" (castam::json-object-get item "detail"))))
  ;; 3. Newtype-wrapped choice still gets constructor completion
  (let* ((source "MyRel = newtype choice { Runtime, Erased }
x: MyRel = Runt
")
         (items (lsp-test-completion-items source 1 15))
         (item (find "Runtime" items
                     :key (lambda (x) (castam::json-object-get x "label"))
                     :test #'equal)))
    (is (not (null item)))
    (is (= 4 (castam::json-object-get item "kind")))
    (is (equal "MyRel" (castam::json-object-get item "detail")))))

(test lsp-untyped-constructor-as-completion
  ;; 1. Inside mutual block without expected type, Erased suggests both as-qualified variants
  (let* ((source "mutual {
  Multiplicity = choice { Default, Affine, Linear, Erased }
  Relevance = choice { Runtime, Erased }
  x = Eras
}
")
         (items (lsp-test-completion-items source 3 10))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "Erased as Multiplicity" labels :test #'string=))
    (is (member "Erased as Relevance" labels :test #'string=)))
  ;; 2. Outside mutual, only types defined BEFORE the current line are suggested
  (let* ((source "Multiplicity = choice { Default, Erased }
x = Eras
Relevance = choice { Runtime, Erased }
")
         (items (lsp-test-completion-items source 1 8))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "Erased as Multiplicity" labels :test #'string=))
    (is (not (member "Erased as Relevance" labels :test #'string=))))
  ;; 3. When expected type IS present, plain Erased is suggested (not Erased as Relevance)
  (let* ((source "Relevance = choice { Runtime, Erased }
x: Relevance = Eras
")
         (items (lsp-test-completion-items source 1 19))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "Erased" labels :test #'string=))
    (is (not (member "Erased as Relevance" labels :test #'string=)))))

(test lsp-hover-value-binding-expands-alias-and-newtype-signature
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "At = choice { A }
Bt = choice { A }
Nt = newtype choice { A }
x = A as At
y = A as Bt
z = A as Nt
"))
    (unwind-protect
         (multiple-value-bind (y-l y-c)
             (lsp-test-source-position source "y = A as Bt")
           (multiple-value-bind (z-l z-c)
               (lsp-test-source-position source "z = A as Nt")
             (multiple-value-bind (code messages error-output)
                 (lsp-test-run-server
                  server
                  (list
                   (lsp-test-notification
                    "textDocument/didOpen"
                    (castam::lsp-json-object
                     "textDocument"
                     (castam::lsp-json-object
                      "uri" uri
                      "version" 1
                      "text" source)))
                   (lsp-test-request
                    1 "textDocument/hover"
                    (castam::lsp-json-object
                     "textDocument" (castam::lsp-json-object "uri" uri)
                     "position" (castam::lsp-json-object
                                 "line" y-l "character" y-c)))
                   (lsp-test-request
                    2 "textDocument/hover"
                    (castam::lsp-json-object
                     "textDocument" (castam::lsp-json-object "uri" uri)
                     "position" (castam::lsp-json-object
                                 "line" z-l "character" z-c)))
                   (lsp-test-request 3 "shutdown")
                   (lsp-test-notification "exit")))
               (declare (ignore code))
               (is (equal "" error-output))
               (flet ((hover-val (id)
                        (let ((msg (find id messages
                                         :key (lambda (m)
                                                (castam::json-object-get m "id"))
                                         :test #'equal)))
                          (castam::json-object-get
                           (castam::json-object-get
                            (castam::json-object-get msg "result")
                            "contents")
                           "value"))))
                 (let ((y-val (hover-val 1))
                       (z-val (hover-val 2)))
                   (is (search "y: Bt" y-val))
                   (is (search "Expanded:" y-val))
                   (is (search "y: choice { A }" y-val))
                   (is (search "z: Nt" z-val))
                   (is (null (search "Expanded:" z-val))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-rename-toplevel-record-only-replaces-name
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "mutual {
  Field = {
    name: String,
    ty: Int
  }

  CoreTerm = choice {
    RecordType(List(Field))
  }
}
"))
    (unwind-protect
         (multiple-value-bind (def-l def-c)
             (lsp-test-source-position source "Field = {")
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" uri
                    "version" 1
                    "text" source)))
                 (lsp-test-request
                  1 "textDocument/prepareRename"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (castam::lsp-json-object
                               "line" def-l "character" def-c)))
                 (lsp-test-request
                  2 "textDocument/rename"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (castam::lsp-json-object
                               "line" def-l "character" def-c)
                   "newName" "RecordField"))
                 (lsp-test-request 3 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (flet ((by-id (id)
                      (find id messages
                            :key (lambda (m) (castam::json-object-get m "id"))
                            :test #'equal)))
               ;; prepareRename range must cover only "Field" (5 chars, single line)
               (let* ((prep (castam::json-object-get (by-id 1) "result"))
                      (range (castam::json-object-get prep "range"))
                      (start (castam::json-object-get range "start"))
                      (end (castam::json-object-get range "end")))
                 (is (= def-l (castam::json-object-get start "line")))
                 (is (= def-l (castam::json-object-get end "line")))
                 (is (= 5 (- (castam::json-object-get end "character")
                             (castam::json-object-get start "character")))))
               ;; Every rename edit must be a single-line 5-char replacement of "Field"
               (let* ((res (castam::json-object-get (by-id 2) "result"))
                      (changes (castam::json-object-get res "changes"))
                      (edits (castam::json-array-items
                              (castam::json-object-get changes uri))))
                 (is (= 2 (length edits)))
                 (dolist (edit edits)
                   (let* ((range (castam::json-object-get edit "range"))
                          (start (castam::json-object-get range "start"))
                          (end (castam::json-object-get range "end")))
                     (is (= (castam::json-object-get start "line")
                            (castam::json-object-get end "line")))
                     (is (= 5 (- (castam::json-object-get end "character")
                                 (castam::json-object-get start "character"))))
                     (is (equal "RecordField"
                                (castam::json-object-get edit "newText")))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-impl-missing-method-completion
  ;; Prelude interface Show inside impl block suggests show (kind 2)
  (let* ((source "Multiplicity = choice { Default, Affine }
impl Show(Multiplicity) = {
  s
}
")
         (items (lsp-test-completion-items source 2 3))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "show" (castam::json-object-get first-item "label")))
    (is (= 2 (castam::json-object-get first-item "kind")))
    (is (equal "Multiplicity -> String" (castam::json-object-get first-item "detail"))))
  ;; Local interface suggests only unimplemented methods
  (let* ((source "MyPair = interface (A: Type) => {
  firstOf: A -> Int,
  secondOf: A -> Int
}
impl MyPair(Int) = {
  firstOf = x => x,
  s
}
")
         (items (lsp-test-completion-items source 6 3))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "secondOf" (castam::json-object-get first-item "label")))
    (is (= 2 (castam::json-object-get first-item "kind")))))

(test lsp-impl-method-hover-instantiates-incomplete-method
  (let* ((root (cli-temp-directory))
         (main-path (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri main-path))
         (server (castam::make-lsp-server :root-path root))
         (source "mutual {
  Multiplicity = choice { Default, Affine }
  impl Show(Multiplicity) = {
    show =
  }
}
"))
    (unwind-protect
         (multiple-value-bind (l c)
             (lsp-test-source-position source "show =")
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" uri
                    "version" 1
                    "text" source)))
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (castam::lsp-json-object
                               "line" l "character" c)))
                 (lsp-test-request 2 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((msg (find 1 messages
                               :key (lambda (m) (castam::json-object-get m "id"))
                               :test #'equal))
                    (val (castam::json-object-get
                          (castam::json-object-get
                           (castam::json-object-get msg "result")
                           "contents")
                          "value")))
               (is (search "show: Multiplicity -> String" val)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-pattern-at-constructor-completion-in-impl
  (let* ((source "mutual {
  Multiplicity = choice { Default, Affine, Linear, Erased }
  Other = choice { Foo, Bar }
  impl Show(Multiplicity) = {
    show =
      @Default => \"default\"
      <| @Affine => \"affine\"
      <| @Linear => \"linear\"
      <| @
  }
}
")
         (items (lsp-test-completion-items source 8 10))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 4 (length labels)))
    (is (member "Default" labels :test #'string=))
    (is (member "Affine" labels :test #'string=))
    (is (member "Linear" labels :test #'string=))
    (is (member "Erased" labels :test #'string=))
    (is (not (member "Foo" labels :test #'string=)))))

(test lsp-constructor-named-payloads-in-hover-and-completion
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Term <- choice {
  Var(index: Nat),
  PairTerm(left: Term, right: Int)
}

mk: Term = PairTerm(Var(0), 1)
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               ;; Hover on PairTerm usage (line 5, char 12)
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 5 "character" 12)))
               ;; Hover on Var usage (line 5, char 21)
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 5 "character" 21)))
               ;; Completion on constructor prefix
               (lsp-test-request
                3 "textDocument/completion"
                (castam::lsp-json-object
                 "textDocument" (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 5 "character" 12)))
               (lsp-test-request 4 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (flet ((response-result (id)
                    (castam::json-object-get
                     (find id messages
                           :key (lambda (m)
                                  (castam::json-object-get m "id"))
                           :test #'equal)
                     "result")))
             (let ((pair-hover
                     (castam::json-object-get
                      (castam::json-object-get (response-result 1) "contents")
                      "value"))
                   (var-hover
                     (castam::json-object-get
                      (castam::json-object-get (response-result 2) "contents")
                      "value"))
                   (comp-items
                     (castam::json-array-items (response-result 3))))
               (is (search "left: Term" pair-hover))
               (is (search "right: Int" pair-hover))
               (is (search "index: Nat" var-hover))
               (let ((pair-item
                       (find "PairTerm" comp-items
                             :key (lambda (item)
                                    (castam::json-object-get item "label"))
                             :test #'string=)))
                 (is (not (null pair-item)))
                 (let ((detail (castam::json-object-get pair-item "detail")))
                   (is (search "left: Term" detail))
                   (is (search "right: Int" detail)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(defun lsp-test-apply-action-edits (source action uri)
  (let* ((edits (lsp-test-code-action-edits action uri))
         (indexed
           (mapcar
            (lambda (edit)
              (let* ((new-text (first edit))
                     (start (second edit))
                     (end (third edit))
                     (s-idx (castam::lsp-position-to-char-index
                             source
                             (castam::json-object-get start "line")
                             (castam::json-object-get start "character")))
                     (e-idx (castam::lsp-position-to-char-index
                             source
                             (castam::json-object-get end "line")
                             (castam::json-object-get end "character"))))
                (list s-idx e-idx new-text)))
            edits))
         (sorted (sort (copy-list indexed) #'> :key #'first))
         (result source))
    (dolist (item sorted result)
      (setf result
            (concatenate 'string
                         (subseq result 0 (first item))
                         (third item)
                         (subseq result (second item)))))))

(defun lsp-test-refactor-action-apply (source needle title-needle &optional (offset 0))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-open-message uri source)
               (lsp-test-code-action-source-request
                1 uri source needle needle "refactor" offset offset)
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((actions (lsp-test-code-action-result messages 1))
                  (action (lsp-test-action-by-title actions title-needle)))
             (values action
                     (when action
                       (lsp-test-apply-action-edits source action uri))
                     actions)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-match-to-branches-refactor
  ;; 1. Inside mutual + impl Show(...) with typed holes (exact editor scenario)
  (let ((source "mutual {
  CoreTerm = choice {
    Var(index: Nat),
    Global(id: String)
  }

  impl Show(CoreTerm) = {
    show = x => match (x) {
      @Var(index) => ?,
      @Global(id) => ?
    }
  }
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "(x)" "Convert match to pattern branches" 1)
      (is (not (null action)))
      (when action
        (is (equal "refactor.rewrite" (castam::json-object-get action "kind")))
        (is (search "show =
      @Var(index) => ?
      <| @Global(id) => ?" updated))
        (is (null (search "match (x)" updated)))
        ;; Resulting source parses cleanly with zero parse errors
        (multiple-value-bind (prog diags)
            (castam::parse-source-recovering updated)
          (is (castam::surface-program-p prog))
          (is (null diags))))))
  ;; 2. Cursor on outer lambda parameter x => also triggers and typechecks cleanly
  (let ((source "Color = choice { Red, Blue }
name: Color -> String = x => match (x) {
  @Red => \"red\",
  @Blue => \"blue\"
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "x => match" "Convert match to pattern branches" 0)
      (is (not (null action)))
      (when updated
        (is (search "name: Color -> String =
  @Red => \"red\"
  <| @Blue => \"blue\"" updated))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 3. Multi-argument (a, b) => match (a, b) { ... }
  (let ((source "and2: (Bool, Bool) -> Bool = (a, b) => match (a, b) {
  (@True, @True) => True,
  _ => False
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "match (a, b)" "Convert match to pattern branches" 0)
      (is (not (null action)))
      (when updated
        (is (search "(@True, @True) => True" updated))
        (is (search "<| _ => False" updated))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 4. Branch body with `where` (precedence < 10) gets parenthesized safely
  (let ((source "Color = choice { Red, Blue }
code: Color -> Int = c => match (c) {
  @Red => k where { k = 1 },
  @Blue => 2
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "match (c)" "Convert match to pattern branches" 0)
      (is (not (null action)))
      (when updated
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 5. Free variable safety: x used in a branch body must NOT drop `x =>`
  (let ((source "keep: Maybe(Int) -> Int = x => 1
f: Maybe(Int) -> Int = x => match (x) {
  @Some(v) => keep(x) + v,
  @None => 0
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "match (x)" "Convert match to" 0)
      (is (not (null action)))
      (when updated
        (is (search "x => x |> (" updated))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 6. Standalone match (expr) converts to `expr |> (... <| ...)`
  (let ((source "Color = choice { Red, Blue }
pick: () -> Color = () => Red
val: Int = match (pick()) {
  @Red => 1,
  @Blue => 2
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "match (pick())" "Convert match to" 0)
      (is (not (null action)))
      (when updated
        (is (search "pick() |> (" updated))
        (is (search "<| @Blue => 2" updated))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 7. Inside `let ... in x => match (x) { ... }`, wraps `<|` in parens
  (let ((source "Color = choice { Red, Blue }
fn: Color -> Int = let k = 1 in x => match (x) {
  @Red => k,
  @Blue => 2
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "match (x)" "Convert match to pattern branches" 0)
      (is (not (null action)))
      (when updated
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis))))))))

(test lsp-branches-to-match-refactor
  ;; 1. Standalone <| branches inside impl -> `x => match (x) { ... }`
  (let ((source "Color = choice { Red, Blue }
impl Show(Color) = {
  show =
    @Red => \"red\"
    <| @Blue => \"blue\"
}
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "@Red" "Convert pattern branches to match" 0)
      (is (not (null action)))
      (when updated
        (is (search "match (" updated))
        (is (null (search "<|" updated)))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 2. Pipeline `c |> (b1 <| b2)` -> `match (c) { b1, b2 }`
  (let ((source "Color = choice { Red, Blue }
code: Color -> Int = c => c |> (
  @Red => 1
  <| @Blue => 2
)
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "@Red" "Convert pattern branches to match" 0)
      (is (not (null action)))
      (when updated
        (is (search "match (c) {" updated))
        (is (null (search "|>" updated)))
        (is (null (search "<|" updated)))
        (let ((analysis (castam::analyze-source updated)))
          (is (null (castam::analysis-result-diagnostics analysis)))))))
  ;; 3. Must NOT trigger on `let x = ... else! { ... }` block branches
  (let ((source "f: Maybe(Int) -> Int = m =>
  let @Some(n) = m else! {
    @None => 0
  } in
  n
"))
    (multiple-value-bind (action updated)
        (lsp-test-refactor-action-apply
         source "@None" "Convert pattern branches to match" 0)
      (declare (ignore updated))
      (is (null action)))))

(defun lsp-test-decode-semantic-tokens (data)
  (let ((tokens nil)
        (line 0)
        (char 0))
    (loop for tail on data by (lambda (x) (nthcdr 5 x))
          while (>= (length tail) 5)
          do (let ((dl (first tail))
                   (dc (second tail))
                   (len (third tail))
                   (type-idx (fourth tail)))
               (incf line dl)
               (setf char (if (zerop dl) (+ char dc) dc))
               (push (list line char len type-idx) tokens)))
    (nreverse tokens)))

(test lsp-stdlib-document-analysis-and-scoped-hover-isolation
  ;; 1. Opening stdlib/format.ctm alongside an unrelated file defining Str(String)
  ;;    must analyze cleanly with zero diagnostics, never leak Sexpr into Str hover
  ;;    or semantic tokens, and highlight stdlib functions as "function".
  (let* ((repo-root (uiop:ensure-directory-pathname
                     (asdf:system-relative-pathname "castam" "../../")))
         (format-path (merge-pathnames "stdlib/format.ctm" repo-root))
         (format-uri (castam::lsp-file-uri format-path))
         (format-source (castam::read-source-file format-path))
         (tmp-dir (cli-temp-directory))
         (sexpr-path (merge-pathnames "sexpr.ctm" tmp-dir))
         (sexpr-uri (castam::lsp-file-uri sexpr-path))
         (sexpr-source "Sexpr = choice { Str(String), Sym(String) }
export { Sexpr }
")
         (server (castam::make-lsp-server :root-path repo-root)))
    (unwind-protect
         (progn
           (cli-write-file tmp-dir "sexpr.ctm" sexpr-source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-initialize-request repo-root)
                 (lsp-test-open-message sexpr-uri sexpr-source)
                 (lsp-test-open-message format-uri format-source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" format-uri)
                   "position" (castam::lsp-json-object "line" 1 "character" 0)))
                 (lsp-test-request
                  2 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" format-uri)))
                 (lsp-test-request
                  3 "textDocument/definition"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" format-uri)
                   "position" (castam::lsp-json-object "line" 1 "character" 0)))
                 (lsp-test-request 4 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             ;; Zero diagnostics on stdlib/format.ctm (no :internal-module error)
             (let ((analysis (gethash format-uri
                                      (castam::lsp-server-analyses server))))
               (is (not (null analysis)))
               (is (null (castam::analysis-result-diagnostics analysis))))
             ;; Hover on `Str = import("std:string")` must NOT leak `Sexpr`
             (let* ((resp (lsp-test-response-by-id messages 1))
                    (res (and resp (castam::json-object-get resp "result")))
                    (val (and (castam::json-object-p res)
                              (castam::json-object-get
                               (castam::json-object-get res "contents")
                               "value"))))
               (is (stringp val))
               (when (stringp val)
                 (is (null (search "Sexpr" val)))
                 (is (search "charAt" val))))
             ;; Semantic tokens: `Str` must NOT be constructor; `digitChar` MUST be function
             (let* ((resp (lsp-test-response-by-id messages 2))
                    (res (and resp (castam::json-object-get resp "result")))
                    (data (and (castam::json-object-p res)
                               (castam::json-array-items
                                (castam::json-object-get res "data"))))
                    (decoded (lsp-test-decode-semantic-tokens data))
                    (ctor-idx (castam::lsp-token-type-index "constructor"))
                    (fn-idx (castam::lsp-token-type-index "function"))
                    (str-def-tok (find-if (lambda (tok)
                                            (and (= (first tok) 1)
                                                 (= (second tok) 0)))
                                          decoded))
                    (digit-sig-tok (find-if (lambda (tok)
                                              (and (= (first tok) 3)
                                                   (= (second tok) 0)))
                                            decoded))
                    (digit-def-tok (find-if (lambda (tok)
                                              (and (= (first tok) 4)
                                                   (= (second tok) 0)))
                                            decoded)))
               (is (not (null str-def-tok)))
               (when str-def-tok
                 (is (/= ctor-idx (fourth str-def-tok))))
               (is (not (null digit-sig-tok)))
               (when digit-sig-tok
                 (is (= fn-idx (fourth digit-sig-tok))))
               (is (not (null digit-def-tok)))
               (when digit-def-tok
                 (is (= fn-idx (fourth digit-def-tok)))))
             ;; Definition on `Str` in stdlib/format.ctm must NOT jump to sexpr.ctm
             (let* ((resp (lsp-test-response-by-id messages 3))
                    (res (and resp (castam::json-object-get resp "result"))))
               (when (castam::json-array-p res)
                 (dolist (loc (castam::json-array-items res))
                   (is (null (search "sexpr.ctm"
                                     (castam::json-object-get loc "uri")))))))))
      (uiop:delete-directory-tree tmp-dir :validate t
                                  :if-does-not-exist :ignore)))
  ;; 2. Unimported file's symbols must never leak into another user document's hover/tokens
  ;;    (even when z.ctm sorts alphabetically after b.ctm in the workspace index)
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (z-path (merge-pathnames "z.ctm" root))
         (b-path (merge-pathnames "b.ctm" root))
         (z-uri (castam::lsp-file-uri z-path))
         (b-uri (castam::lsp-file-uri b-path))
         (z-source "Sexpr = choice { Str(String) }
export { Sexpr }
")
         (b-source "Str = import(\"std:string\")
len: String -> Nat = s => Str.length(s)
"))
    (unwind-protect
         (progn
           (cli-write-file root "z.ctm" z-source)
           (cli-write-file root "b.ctm" b-source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-initialize-request root)
                 (lsp-test-open-message b-uri b-source)
                 (lsp-test-open-message z-uri z-source)
                 (lsp-test-request
                  1 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" b-uri)
                   "position" (castam::lsp-json-object "line" 0 "character" 0)))
                 (lsp-test-request
                  2 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" b-uri)))
                 (lsp-test-request 3 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((resp (lsp-test-response-by-id messages 1))
                    (res (and resp (castam::json-object-get resp "result")))
                    (val (and (castam::json-object-p res)
                              (castam::json-object-get
                               (castam::json-object-get res "contents")
                               "value"))))
               (is (stringp val))
               (when (stringp val)
                 (is (null (search "Sexpr" val)))
                 (is (search "length" val))))
             (let* ((resp (lsp-test-response-by-id messages 2))
                    (res (and resp (castam::json-object-get resp "result")))
                    (data (and (castam::json-object-p res)
                               (castam::json-array-items
                                (castam::json-object-get res "data"))))
                    (decoded (lsp-test-decode-semantic-tokens data))
                    (ctor-idx (castam::lsp-token-type-index "constructor"))
                    (str-tok (find-if (lambda (tok)
                                        (and (= (first tok) 0)
                                             (= (second tok) 0)))
                                      decoded)))
               (is (not (null str-tok)))
               (when str-tok
                 (is (/= ctor-idx (fourth str-tok)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  ;; 3. Top-level destructured import `@{ join } = import("std:string")` must highlight
  ;;    both the binding site and call site of `join` as "function" and support hover.
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "@{ join } = import(\"std:string\")
f: List(String) -> String = xs => join(xs, \" \")
"))
    (unwind-protect
         (progn
           (cli-write-file root "main.ctm" source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-initialize-request root)
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)))
                 (lsp-test-request
                  2 "textDocument/hover"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)
                   "position" (castam::lsp-json-object "line" 0 "character" 3)))
                 (lsp-test-request 3 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((resp (lsp-test-response-by-id messages 1))
                    (res (and resp (castam::json-object-get resp "result")))
                    (data (and (castam::json-object-p res)
                               (castam::json-array-items
                                (castam::json-object-get res "data"))))
                    (decoded (lsp-test-decode-semantic-tokens data))
                    (fn-idx (castam::lsp-token-type-index "function"))
                    (def-tok (find-if (lambda (tok)
                                        (and (= (first tok) 0)
                                             (= (second tok) 3)))
                                      decoded))
                    (use-tok (find-if (lambda (tok)
                                        (and (= (first tok) 1)
                                             (= (second tok) 34)))
                                      decoded)))
               (is (not (null def-tok)))
               (when def-tok
                 (is (= fn-idx (fourth def-tok))))
               (is (not (null use-tok)))
               (when use-tok
                 (is (= fn-idx (fourth use-tok)))))
             (let* ((resp (lsp-test-response-by-id messages 2))
                    (res (and resp (castam::json-object-get resp "result")))
                    (val (and (castam::json-object-p res)
                              (castam::json-object-get
                               (castam::json-object-get res "contents")
                               "value"))))
               (is (stringp val))
               (when (stringp val)
                 (is (search "join: (List(String), String) -> String" val))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-where-open-and-field-function-semantic-tokens
  ;; Functions opened via `where Mod` or projected via `Mod.fn` should be highlighted as "function".
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "Str = import(\"std:string\")
f: List(String) -> String = xs => join(xs, \" \") where Str
g: List(String) -> String = xs => Str.join(xs, \" \")
"))
    (unwind-protect
         (progn
           (cli-write-file root "main.ctm" source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-initialize-request root)
                 (lsp-test-open-message uri source)
                 (lsp-test-request
                  1 "textDocument/semanticTokens/full"
                  (castam::lsp-json-object
                   "textDocument" (castam::lsp-json-object "uri" uri)))
                 (lsp-test-request 2 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((resp (lsp-test-response-by-id messages 1))
                    (res (and resp (castam::json-object-get resp "result")))
                    (data (and (castam::json-object-p res)
                               (castam::json-array-items
                                (castam::json-object-get res "data"))))
                    (decoded (lsp-test-decode-semantic-tokens data))
                    (fn-idx (castam::lsp-token-type-index "function"))
                    (where-tok (find-if (lambda (tok)
                                          (and (= (first tok) 1)
                                               (= (second tok) 34)))
                                        decoded))
                    (proj-tok (find-if (lambda (tok)
                                         (and (= (first tok) 2)
                                              (= (second tok) 38)))
                                       decoded)))
               (is (not (null where-tok)))
               (when where-tok
                 (is (= fn-idx (fourth where-tok))))
               (is (not (null proj-tok)))
               (when proj-tok
                 (is (= fn-idx (fourth proj-tok)))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-record-spread-update-field-completion
  ;; 1. Exact screenshot scenario: half-typed `if ... then { ...lexer, line }`
  ;;    with no `else`, no return type annotation, and annotated lambda param
  (let* ((source "LexState = { source: String, index: Nat, line: Nat, col: Nat }
advance = (c: Char, lexer: LexState) =>
  if (c == '\\n') then
    { ...lexer, line }
")
         (items (lsp-test-completion-items source 3 20))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "line" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "Nat" (castam::json-object-get first-item "detail"))))
  ;; 2. Empty prefix after comma lists remaining fields and excludes already-assigned ones
  (let* ((source "LexState = { line: Nat, col: Nat, index: Nat }
advance = (lexer: LexState) =>
  { ...lexer, line = 1,  }
")
         (items (lsp-test-completion-items source 2 24))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "col" labels :test #'string=))
    (is (member "index" labels :test #'string=))
    (is (not (member "line" labels :test #'string=))))
  ;; 3. Unannotated lambda parameter resolved via separated function signature
  ;;    and does NOT get confused by an earlier unrelated record containing `lexer`
  (let* ((source "Other = { wrong: Int }
Unrelated = { lexer: Other }
LexState = { line: Nat, col: Nat }
advance: (Char, LexState) -> LexState
advance = (c, lexer) =>
  if (c == '\\n') then
    { ...lexer, co }
")
         (items (lsp-test-completion-items source 6 18))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "col" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))
    (is (equal "Nat" (castam::json-object-get first-item "detail"))))
  ;; 4. Dotted spread base `{ ...ctx.lexer, li }`
  (let* ((source "LexState = { line: Nat, col: Nat }
Ctx = { lexer: LexState }
step = (ctx: Ctx) =>
  { ...ctx.lexer, li }
")
         (items (lsp-test-completion-items source 3 20))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "line" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind"))))
  ;; 5. Unannotated let binding inferred via semantic probe
  (let* ((source "LexState = { line: Nat, col: Nat }
init: LexState = { line = 1, col = 1 }
step: () -> LexState = () =>
  let s = init in
  { ...s, co }
")
         (items (lsp-test-completion-items source 4 12))
         (first-item (first items)))
    (is (= 1 (length items)))
    (is (equal "col" (castam::json-object-get first-item "label")))
    (is (= 5 (castam::json-object-get first-item "kind")))))

(test lsp-empty-match-non-exhaustive-and-quickfix
  ;; Exact editor scenario: empty multiline `match (lexer.chars) {\n\n}`
  ;; must report :non-exhaustive-pattern (no parse error, no missing definition)
  ;; and offer Quick Fix inserting all missing branches cleanly inside `{ ... }`.
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "LexState = { chars: List(Char) }

skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces = lexer =>
  match (lexer.chars) {

  }

export { LexState }
"))
    (unwind-protect
         (progn
           (cli-write-file root "main.ctm" source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-initialize-request root)
                 (lsp-test-open-message uri source)
                 (lsp-test-code-action-source-request
                  1 uri source "match (lexer.chars)" "match (lexer.chars)" "quickfix")
                 (lsp-test-request 2 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((analysis (gethash uri (castam::lsp-server-analyses server)))
                    (diags (castam:analysis-result-diagnostics analysis)))
               (is (= 1 (length diags)))
               (is (eq :non-exhaustive-pattern
                       (castam:diagnostic-code (first diags)))))
             (let* ((actions (lsp-test-code-action-result messages 1))
                    (action (lsp-test-action-by-title actions "missing branch")))
               (is (not (null action)))
               (when action
                 (let ((updated (lsp-test-apply-action-edits source action uri)))
                   (is (search "match (lexer.chars) {" updated))
                   (is (search "@Nil => ?" updated))
                   (is (search "@Cons(" updated))
                   (multiple-value-bind (prog parse-diags)
                       (castam::parse-source-recovering updated)
                     (is (castam::surface-program-p prog))
                     (is (null parse-diags))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-incomplete-let-local-completion-and-match-at-completion
  ;; 1. Exact screenshot 1: unfinished `let next = lexerAdvance(c, { ...lexer })`
  ;;    (missing `in`) must still suggest local `lexer`, `c`, `rest` and NOT `next`.
  (let* ((source "LexState = { chars: List(Char), line: Nat, col: Nat }
lexerAdvance = (c: Char, lexer: LexState) => lexer
skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces = lexer =>
  match (lexer.chars) {
    @Nil => lexer,
    @Cons(c, rest) =>
      let next = lexerAdvance(c, { ...lexer })
  }
")
         (items (lsp-test-completion-items source 7 43))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "lexer" labels :test #'string=))
    (is (not (member "next" labels :test #'string=))))
  (let* ((source "LexState = { chars: List(Char), line: Nat, col: Nat }
lexerAdvance = (c: Char, lexer: LexState) => lexer
skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces = lexer =>
  match (lexer.chars) {
    @Nil => lexer,
    @Cons(c, rest) =>
      let next = lexerAdvance(c, { ...lexer, chars = res })
  }
")
         (items (lsp-test-completion-items source 7 56))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "rest" labels :test #'string=))
    (is (not (member "next" labels :test #'string=))))
  ;; Sibling match branch binder must NOT leak into subsequent branch
  (let* ((source "Sexpr = choice { Sym(String), Str(String) }
f: Sexpr -> String
f = x =>
  match (x) {
    @Sym(staleName) => staleName,
    @Str(liveName) =>
      let y = st
  }
")
         (items (lsp-test-completion-items source 6 16))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (not (member "staleName" labels :test #'string=))))
  ;; 2. Exact screenshot 2: `@` inside `match (lexer.chars) { @ }` must resolve
  ;;    `lexer.chars : List(Char)` and suggest ONLY `Nil` and `Cons` (not unrelated `Sexpr`).
  (let* ((source "Sexpr = choice { Sym(String), Str(String) }
LexState = { chars: List(Char), line: Nat, col: Nat }
skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces = lexer =>
  match (lexer.chars) {
    @
  }
")
         (items (lsp-test-completion-items source 5 5))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Nil" labels :test #'string=))
    (is (member "Cons" labels :test #'string=))
    (is (not (member "Sym" labels :test #'string=))))
  ;; 3. `@` inside `match (m) { @ }` with annotated param `m: Maybe(Int)` suggests Some & None
  (let* ((source "f = (m: Maybe(Int)) =>
  match (m) {
    @
  }
")
         (items (lsp-test-completion-items source 2 5))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Some" labels :test #'string=))
    (is (member "None" labels :test #'string=))))

(test lsp-pattern-at-completion-all-contexts
  ;; 1. Top-level `<|` function (first branch & subsequent `<|` branch, including `let ... in` in prior branch)
  (let* ((source "Token = choice { TokA, TokB }
Sexpr = choice { Sym(String), Str(String), SList(List(Sexpr)) }
showSexpr: Sexpr -> String
showSexpr <-
  @Sym(s) => let y = s in y
  <| @
")
         (items (lsp-test-completion-items source 5 6))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 3 (length labels)))
    (is (member "Sym" labels :test #'string=))
    (is (member "Str" labels :test #'string=))
    (is (member "SList" labels :test #'string=))
    (is (not (member "TokA" labels :test #'string=))))
  ;; 2. First branch right after `<-` and single-line inline signature `fn: T = @`
  (let* ((source "Token = choice { TokA, TokB }
Sexpr = choice { Sym(String), Str(String) }
showSexpr: Sexpr -> String <- @
")
         (items (lsp-test-completion-items source 2 31))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Sym" labels :test #'string=))
    (is (member "Str" labels :test #'string=)))
  ;; 3. Multi-param `<|` function tuple pattern resolves second parameter type
  (let* ((source "Token = choice { TokA, TokB }
Sexpr = choice { Sym(String), Str(String) }
combine: (Sexpr, Maybe(Int)) -> String
combine <-
  (@Sym(s), @)
")
         (items (lsp-test-completion-items source 4 13))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Some" labels :test #'string=))
    (is (member "None" labels :test #'string=)))
  ;; 4. `let! ... = expr else! { @ }` resolves scrutinee expression `expr`
  (let* ((source "Token = choice { TokA, TokB }
f = (m: Maybe(Int)) =>
  let! @Some(x) = m else! {
    @
  } in x
")
         (items (lsp-test-completion-items source 3 5))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Some" labels :test #'string=))
    (is (member "None" labels :test #'string=)))
  ;; 5. Pipeline `expr |> (@)` resolves piped expression `expr`
  (let* ((source "Token = choice { TokA, TokB }
f = (m: Maybe(Int)) =>
  m |> (@)
")
         (items (lsp-test-completion-items source 2 9))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Some" labels :test #'string=))
    (is (member "None" labels :test #'string=)))
  ;; 6. `<|` function inside `mutual { ... }` still resolves its signature
  (let* ((source "Token = choice { TokA, TokB }
Sexpr = choice { Sym(String), Str(String) }
mutual {
  showSexpr: Sexpr -> String
  showSexpr <-
    @
}
")
         (items (lsp-test-completion-items source 5 5))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (= 2 (length labels)))
    (is (member "Sym" labels :test #'string=))
    (is (member "Str" labels :test #'string=))))

(test lsp-recursive-binding-self-completion
  ;; 1. Exact screenshot: recursive `<-` function with an elaboration error in its body
  ;;    must still suggest itself (`skipWhiteSpaces`) with its signature.
  (let* ((source "LexState = { chars: List(Char), line: Nat, col: Nat }
lexerAdvance = (c: Char, lexer: LexState) => lexer
skipLineComment: LexState -> LexState
skipLineComment <- lexer => lexer
skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces <- lexer =>
  match (lexer.chars) {
    @Nil => lexer,
    @Cons(c, rest) =>
      if c == ' ' then
        skipWhiteSpaces(lexerAdvance(c, lexer))
      else if c == ';' then
        skilexerAdvance(c, lexer)
      else
        ?
  }
")
         (items (lsp-test-completion-items source 12 11))
         (item (find "skipWhiteSpaces" items
                     :key (lambda (it) (castam::json-object-get it "label"))
                     :test #'string=)))
    (is (not (null item)))
    (when item
      (is (equal "LexState -> LexState"
                 (castam::json-object-get item "detail")))))
  ;; 2. Recursive `<-` function with a parse error (unfinished `let`) still suggests itself
  (let* ((source "LexState = { chars: List(Char), line: Nat, col: Nat }
skipWhiteSpaces: LexState -> LexState
skipWhiteSpaces <- lexer =>
  let x = ski
")
         (items (lsp-test-completion-items source 3 13))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "skipWhiteSpaces" labels :test #'string=)))
  ;; 3. Non-recursive `=` function must NOT suggest itself inside its own body
  (let* ((source "nonRecHelper: Int -> Int
nonRecHelper = x => nonRec
")
         (items (lsp-test-completion-items source 1 26))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (not (member "nonRecHelper" labels :test #'string=))))
  ;; 4. `mutual { ... }` bindings suggest siblings even when body has an error
  (let* ((source "mutual {
  evenHelper: Int -> Bool
  evenHelper = n => oddH
  oddHelper: Int -> Bool
  oddHelper = n => evenHelper(n)
}
")
         (items (lsp-test-completion-items source 2 24))
         (labels (mapcar (lambda (it) (castam::json-object-get it "label")) items)))
    (is (member "oddHelper" labels :test #'string=))))

(test lsp-hover-on-signature-uses-signature-range
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "prefixSumLoop: Int ->
  Int
prefixSumLoop <- n =>
  if n <= 0 then 0 else prefixSumLoop(n - 1)
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 4)))
               (lsp-test-request
                2 "textDocument/prepareRename"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 4)))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((hover-resp
                    (find 1 messages
                          :key (lambda (m) (castam::json-object-get m "id"))
                          :test #'equal))
                  (hover-result (castam::json-object-get hover-resp "result"))
                  (hover-range (castam::json-object-get hover-result "range"))
                  (hover-start (castam::json-object-get hover-range "start"))
                  (rename-resp
                    (find 2 messages
                          :key (lambda (m) (castam::json-object-get m "id"))
                          :test #'equal))
                  (rename-result (castam::json-object-get rename-resp "result"))
                  (rename-range (castam::json-object-get rename-result "range"))
                  (rename-start (castam::json-object-get rename-range "start")))
             (is (not (null hover-result)))
             (is (= 0 (castam::json-object-get hover-start "line")))
             (is (not (null rename-result)))
             (is (= 0 (castam::json-object-get rename-start "line")))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-generic-call-shows-instantiated-and-expanded
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "id: <A: Type>(A) -> A = <A>(x) => x
nums: List(Int) = [1, 2]
xs: List(String) = map(nums, x => show(x))
n: Int = id<Int>(42)
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 2 "character" 20)))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 3 "character" 10)))
               (lsp-test-request 3 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let* ((map-resp
                    (find 1 messages
                          :key (lambda (m) (castam::json-object-get m "id"))
                          :test #'equal))
                  (map-val
                    (castam::json-object-get
                     (castam::json-object-get
                      (castam::json-object-get map-resp "result")
                      "contents")
                     "value"))
                  (id-resp
                    (find 2 messages
                          :key (lambda (m) (castam::json-object-get m "id"))
                          :test #'equal))
                  (id-val
                    (castam::json-object-get
                     (castam::json-object-get
                      (castam::json-object-get id-resp "result")
                      "contents")
                     "value")))
             (is (stringp map-val))
             (is (search "map: (List(Int), Int -> String) -> List(String)" map-val))
             (is (search "Expanded:" map-val))
             (is (search "<A: Type, B: Type>" map-val))
             (is (stringp id-val))
             (is (search "id: Int -> Int" id-val))
             (is (search "Expanded:" id-val))
             (is (search "id: <A: Type>(A) -> A" id-val))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-hover-ignores-string-and-comment-literals
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "// map in line comment
/* map in block comment */
f: String -> Int = s =>
  match (s) {
    \"std:map\" => 1,
    _ => 0
  }
"))
    (unwind-protect
         (multiple-value-bind (code messages error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-notification
                "textDocument/didOpen"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object
                  "uri" uri
                  "version" 1
                  "text" source)))
               (lsp-test-request
                1 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 4)))
               (lsp-test-request
                2 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 1 "character" 4)))
               (lsp-test-request
                3 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 4 "character" 10)))
               (lsp-test-request 4 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (dolist (id '(1 2 3))
             (let* ((resp (find id messages
                                :key (lambda (m) (castam::json-object-get m "id"))
                                :test #'equal))
                    (res (castam::json-object-get resp "result")))
               (is (eq :null res)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  ;; Duplicate outer multiplicity on linear PiGroup binder must not print "linear linear"
  (let* ((linear-fn (castam::make-core-pi-group
                     :binders (list (castam::make-core-binder
                                     :name "x"
                                     :type (castam::make-core-global :id "std:Int")
                                     :multiplicity :default
                                     :visibility :explicit))
                     :result (castam::make-core-global :id "std:Int")
                     :multiplicity :linear
                     :result-multiplicity :default))
         (formatted (castam::repl-format-doc-string
                     (castam::repl-annotated-type-doc linear-fn :linear))))
    (is (not (search "linear linear" formatted)))
    (is (search "linear (" formatted))))
