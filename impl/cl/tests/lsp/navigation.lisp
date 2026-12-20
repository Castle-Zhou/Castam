(in-package #:castam-tests)

(defun lsp-test-position-of (source needle)
  (let* ((index (search needle source))
         (before (subseq source 0 index))
         (line (count #\NewLine before))
         (line-start (1+ (or (position #\NewLine before :from-end t) -1)))
         (character (- index line-start)))
    (castam::lsp-json-object "line" line "character" character)))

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
               (is (search "prelude.ctm"
                           (castam::json-object-get
                            (first locations) "uri"))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))
