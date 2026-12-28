(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun lsp-test-request (id method &optional params)
  (castam::lsp-json-object
   "jsonrpc" "2.0"
   "id" id
   "method" method
   "params" (or params :null)))

(defun lsp-test-notification (method &optional params)
  (castam::lsp-json-object
   "jsonrpc" "2.0"
   "method" method
   "params" (or params :null)))

(defun lsp-test-run-server (server messages)
  (let* ((root (cli-temp-directory))
         (input-path (merge-pathnames "input.bin" root))
         (output-path (merge-pathnames "output.bin" root))
         (error-stream (make-string-output-stream))
         (code nil)
         (responses nil))
    (unwind-protect
         (progn
           (with-open-file (stream input-path
                                   :direction :output
                                   :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
             (dolist (message messages)
               (if (stringp message)
                   (write-sequence
                    (lsp-test-encode-frame-text message) stream)
                   (castam::write-lsp-message message stream))))
           (with-open-file (input input-path
                                 :direction :input
                                 :element-type '(unsigned-byte 8))
             (with-open-file (output output-path
                                     :direction :output
                                     :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
               (setf (castam::lsp-server-input server) input
                     (castam::lsp-server-output server) output
                     (castam::lsp-server-error-output server) error-stream)
               (setf code (castam::run-lsp-server server))))
           (with-open-file (input output-path
                                 :direction :input
                                 :element-type '(unsigned-byte 8))
             (loop for message = (castam::read-lsp-message input)
                   until (eq message :eof)
                   do (push message responses)))
           (values code (nreverse responses)
                   (get-output-stream-string error-stream)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(defun lsp-test-messages-with-method (messages method)
  (remove-if-not
   (lambda (message)
     (and (castam::json-object-p message)
          (equal method (castam::json-object-get message "method"))))
   messages))

(test lsp-server-publishes-diagnostics-and-clears
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "src/main.ctm" root))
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
                  "text" "x: Int = \"bad\"
y: Bool = 1")))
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
                         "text" "x: Int = 1")))))
               (lsp-test-notification
                "textDocument/didClose"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let ((notifications
                   (lsp-test-messages-with-method
                    messages "textDocument/publishDiagnostics")))
             (is (= 3 (length notifications)))
             (let* ((first-params
                      (castam::json-object-get
                       (first notifications) "params"))
                    (first-diagnostics
                      (castam::json-array-items
                       (castam::json-object-get
                        first-params "diagnostics")))
                    (second-params
                      (castam::json-object-get
                       (second notifications) "params"))
                    (third-params
                      (castam::json-object-get
                       (third notifications) "params")))
               (is (equal uri (castam::json-object-get first-params "uri")))
               (is (= 1 (castam::json-object-get first-params "version")))
               (is (= 2 (length first-diagnostics)))
               (let ((diagnostic (first first-diagnostics)))
                 (is (equal "castam"
                            (castam::json-object-get diagnostic "source")))
                 (is (equal "type-mismatch"
                            (castam::json-object-get diagnostic "code")))
                 (let* ((range (castam::json-object-get diagnostic "range"))
                        (start (castam::json-object-get range "start")))
                   (is (= 0 (castam::json-object-get start "line")))
                   (is (= 9 (castam::json-object-get start "character")))))
               (is (= 2 (castam::json-object-get second-params "version")))
               (is (null (castam::json-array-items
                          (castam::json-object-get
                           second-params "diagnostics"))))
               (is (equal uri (castam::json-object-get third-params "uri")))
               (is (null (castam::json-array-items
                          (castam::json-object-get
                           third-params "diagnostics")))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-formatting
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "a: Int = 1
b=2"))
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
               (lsp-test-request 1 "textDocument/formatting"
                                 (castam::lsp-json-object
                                  "textDocument"
                                  (castam::lsp-json-object "uri" uri)))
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
                  (list (castam::lsp-json-object "text" "x = ")))))
               (lsp-test-request 2 "textDocument/formatting"
                                 (castam::lsp-json-object
                                  "textDocument"
                                  (castam::lsp-json-object "uri" uri)))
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
             (is (= 3 (length responses)))
             (let* ((first-result
                      (castam::json-object-get
                       (first responses) "result"))
                    (edits (castam::json-array-items first-result))
                    (edit (first edits)))
               (is (= 1 (length edits)))
               (is (equal (castam:format-source source)
                          (castam::json-object-get edit "newText")))
               (let ((range (castam::json-object-get edit "range")))
                 (let ((start (castam::json-object-get range "start"))
                       (end (castam::json-object-get range "end")))
                   (is (= 0 (castam::json-object-get start "line")))
                   (is (= 0 (castam::json-object-get start "character")))
                   (is (= 1 (castam::json-object-get end "line")))
                   (is (= 3 (castam::json-object-get end "character"))))))
             (let ((second-result
                     (castam::json-object-get
                      (second responses) "result")))
               (is (null (castam::json-array-items second-result))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-document-symbols
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (source "/** doc */
Eq = interface (A: Type) => {
  eq: (A, A) -> Bool
}

Color = choice { Red, Green, Blue }

double: Int -> Int
double = x => x * 2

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
               (lsp-test-request 1 "textDocument/documentSymbol"
                                 (castam::lsp-json-object
                                  "textDocument"
                                  (castam::lsp-json-object "uri" uri)))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let ((responses
                   (remove-if
                    (lambda (message)
                      (equal "textDocument/publishDiagnostics"
                             (castam::json-object-get message "method")))
                    messages)))
             (let* ((result
                      (castam::json-object-get
                       (first responses) "result"))
                    (symbols (castam::json-array-items result))
                    (names (mapcar
                            (lambda (symbol)
                              (castam::json-object-get symbol "name"))
                            symbols)))
               (is (equal '("Eq" "Color" "double" "main") names))
               (let* ((eq-symbol (first symbols))
                      (eq-children
                        (castam::json-array-items
                         (castam::json-object-get eq-symbol "children")))
                      (color-symbol (second symbols))
                      (color-children
                        (castam::json-array-items
                         (castam::json-object-get color-symbol "children")))
                      (double-symbol (third symbols)))
                 (is (= 11 (castam::json-object-get eq-symbol "kind")))
                 (is (= 1 (length eq-children)))
                 (is (equal "eq"
                            (castam::json-object-get
                             (first eq-children) "name")))
                 (is (= 6 (castam::json-object-get
                           (first eq-children) "kind")))
                 (is (= 10 (castam::json-object-get color-symbol "kind")))
                 (is (equal '("Red" "Green" "Blue")
                            (mapcar
                             (lambda (symbol)
                               (castam::json-object-get symbol "name"))
                             color-children)))
                 (is (= 12 (castam::json-object-get double-symbol "kind")))
                 (let ((range (castam::json-object-get double-symbol "range"))
                       (selection
                         (castam::json-object-get
                          double-symbol "selectionRange")))
                   (is (> (castam::json-object-get
                           (castam::json-object-get range "end") "line")
                          (castam::json-object-get
                           (castam::json-object-get range "start") "line")))
                   (is (= (castam::json-object-get
                           (castam::json-object-get range "end") "line")
                          (castam::json-object-get
                           (castam::json-object-get selection "end") "line"))))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-cancel-request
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
                  "text" "x: Int = 1")))
               (lsp-test-notification
                "$/cancelRequest"
                (castam::lsp-json-object "id" 4))
               (lsp-test-request
                4 "textDocument/hover"
                (castam::lsp-json-object
                 "textDocument"
                 (castam::lsp-json-object "uri" uri)
                 "position" (castam::lsp-json-object
                             "line" 0 "character" 0)))
               (lsp-test-request 5 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore code))
           (is (equal "" error-output))
           (let ((responses
                   (remove-if
                    (lambda (message)
                      (equal "textDocument/publishDiagnostics"
                             (castam::json-object-get message "method")))
                    messages)))
             (is (= 1 (length responses)))
             (is (= 5 (castam::json-object-get
                       (first responses) "id")))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-lifecycle
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server))
         (root-uri (castam::lsp-file-uri (namestring root))))
    (unwind-protect
         (multiple-value-bind (code responses error-output)
             (lsp-test-run-server
              server
              (list
               (lsp-test-request
                1 "initialize"
                (castam::lsp-json-object "rootUri" root-uri))
               (lsp-test-notification "initialized" (castam::lsp-json-object))
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (is (= 0 code))
           (is (equal "" error-output))
           (is (= 2 (length responses)))
           (let ((initialize-response (first responses))
                 (shutdown-response (second responses)))
             (is (= 1 (castam::json-object-get initialize-response "id")))
             (let ((capabilities
                     (castam::json-object-get
                      (castam::json-object-get
                       initialize-response "result")
                      "capabilities")))
               (let ((sync
                       (castam::json-object-get
                        capabilities "textDocumentSync")))
                 (is (eq :true (castam::json-object-get sync "openClose")))
                 (is (= 2 (castam::json-object-get sync "change"))))
               (is (eq :true (castam::json-object-get
                              capabilities
                              "documentFormattingProvider")))
               (is (eq :true (castam::json-object-get
                              capabilities
                              "documentSymbolProvider")))
               (is (eq :true (castam::json-object-get
                              capabilities
                              "inlayHintProvider")))
               (let ((code-actions
                       (castam::json-object-get
                        capabilities "codeActionProvider")))
                 (is (not (null code-actions)))
                 (is (member "quickfix"
                             (castam::json-array-items
                              (castam::json-object-get
                               code-actions "codeActionKinds"))
                             :test #'string=))
                 (is (member "refactor"
                             (castam::json-array-items
                              (castam::json-object-get
                               code-actions "codeActionKinds"))
                             :test #'string=))
                 (dolist (kind '("refactor.extract"
                                 "refactor.inline"
                                 "refactor.rewrite"
                                 "source.organizeImports"
                                 "source.fixAll"))
                   (is (member kind
                               (castam::json-array-items
                                (castam::json-object-get
                                 code-actions "codeActionKinds"))
                               :test #'string=)))))
             (is (= 2 (castam::json-object-get shutdown-response "id")))
             (is (eq :null (castam::json-object-get
                            shutdown-response "result"))))
           (is (castam::lsp-server-shutdown-p server))
           (is (equal (uiop:ensure-absolute-pathname
                       (uiop:ensure-pathname (namestring root)))
                      (castam::lsp-server-root-path server))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-errors-and-exit-code
  (let ((server (castam::make-lsp-server)))
    (multiple-value-bind (code responses error-output)
        (lsp-test-run-server
         server
         (list
          (lsp-test-request 1 "initialize" (castam::lsp-json-object))
          "{\"jsonrpc\":"
          (castam::lsp-json-object "foo" "bar")
          (lsp-test-request 2 "unknown/method")
          (lsp-test-request 3 "shutdown")
          (lsp-test-notification "exit")))
      (is (= 0 code))
      (is (equal "" error-output))
      (is (= 5 (length responses)))
      (let ((parse-error (second responses))
            (invalid-request (third responses))
            (unknown-method (fourth responses)))
        (is (eq :null (castam::json-object-get parse-error "id")))
        (is (= -32700 (castam::json-object-get
                       (castam::json-object-get parse-error "error")
                       "code")))
        (is (eq :null (castam::json-object-get invalid-request "id")))
        (is (= -32600 (castam::json-object-get
                       (castam::json-object-get invalid-request "error")
                       "code")))
        (is (= 2 (castam::json-object-get unknown-method "id")))
        (is (= -32601 (castam::json-object-get
                       (castam::json-object-get unknown-method "error")
                       "code"))))))
  (let ((server (castam::make-lsp-server)))
    (multiple-value-bind (code responses error-output)
        (lsp-test-run-server
         server
         (list (lsp-test-notification "exit")))
      (declare (ignore responses))
      (is (= 1 code))
      (is (equal "" error-output)))))

(test lsp-server-full-text-sync
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code responses error-output)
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
                  "uri" uri
                  "languageId" "castam"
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
               (lsp-test-request 2 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore responses))
           (is (= 0 code))
           (is (equal "" error-output))
           (let ((document (castam::lsp-document-lookup server uri)))
             (is (not (null document)))
             (is (= 2 (castam::lsp-document-version document)))
             (is (equal "x: Int = 2" (castam::lsp-document-text document)))
             (is (equal "src/main"
                        (castam::lsp-document-module-name document)))
             (multiple-value-bind (source found-p)
                 (castam::source-store-overlay-read
                  (castam::lsp-server-source-store server) file)
               (is (not (null found-p)))
               (is (equal "x: Int = 2" source)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-incremental-text-sync
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code responses error-output)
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
                  "text" (format nil "abc~%def~%x = \"😀\""))))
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
                  (list
                   (castam::lsp-json-object
                    "range"
                    (castam::lsp-json-object
                     "start" (castam::lsp-json-object
                              "line" 0 "character" 0)
                     "end" (castam::lsp-json-object
                            "line" 0 "character" 1))
                    "text" "A")
                   (castam::lsp-json-object
                    "range"
                    (castam::lsp-json-object
                     "start" (castam::lsp-json-object
                              "line" 1 "character" 0)
                     "end" (castam::lsp-json-object
                            "line" 1 "character" 2))
                    "text" "XY")
                   (castam::lsp-json-object
                    "range"
                    (castam::lsp-json-object
                     "start" (castam::lsp-json-object
                              "line" 2 "character" 5)
                     "end" (castam::lsp-json-object
                            "line" 2 "character" 7))
                    "text" "😀😀")))))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore responses))
           (is (= 0 code))
           (is (equal "" error-output))
           (let ((document (castam::lsp-document-lookup server uri)))
             (is (not (null document)))
             (is (= 2 (castam::lsp-document-version document)))
             (is (equal (format nil "Abc~%XYf~%x = \"😀😀\"")
                        (castam::lsp-document-text document)))
             (multiple-value-bind (source found-p)
                 (castam::source-store-overlay-read
                  (castam::lsp-server-source-store server) file)
               (is (not (null found-p)))
               (is (equal (format nil "Abc~%XYf~%x = \"😀😀\"")
                          source)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server :root-path root))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (multiple-value-bind (code responses error-output)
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
                  (list
                   (castam::lsp-json-object
                    "range"
                    (castam::lsp-json-object
                     "start" (castam::lsp-json-object
                              "line" 0 "character" 5)
                     "end" (castam::lsp-json-object
                            "line" 0 "character" 2))
                    "text" "bad")))))
               (lsp-test-request 1 "shutdown")
               (lsp-test-notification "exit")))
           (declare (ignore responses))
           (is (= 0 code))
           (is (search "invalid content changes" error-output))
           (let ((document (castam::lsp-document-lookup server uri)))
             (is (= 1 (castam::lsp-document-version document)))
             (is (equal "x: Int = 1"
                        (castam::lsp-document-text document)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-ffi-manifest-and-relative-import
  (let* ((root (cli-temp-directory))
         (example (merge-pathnames "examples/ffi/math/" root))
         (main-file (merge-pathnames "main.ctm" example))
         (ffi-file (merge-pathnames "math.ffi.ctm" example))
         (main-uri (castam::lsp-file-uri main-file))
         (ffi-uri (castam::lsp-file-uri ffi-file))
         (server (castam::make-lsp-server :root-path root))
         (main-source
           "import(\"math\")

main: () -> Float = () => sqrt(16.0)")
         (ffi-source
           "target = \"native\"
libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [] }
]
cSqrt = oracle {
  library = \"libm\",
  symbol = \"sqrt\",
  abi = \"c\",
  purity = \"pure\",
  args = [\"f64\"],
  result = \"f64\",
  failure = \"none\"
}")
         (bad-ffi-source
           "target = \"native\"
libraries = [
  { id = \"libm\", name = \"m\", mode = \"dynamic\", search = [1] }
]
cSqrt = oracle {
  library = \"libm\",
  symbol = \"sqrt\",
  abi = \"c\",
  purity = \"pure\",
  args = [\"f64\"],
  result = \"f64\",
  failure = \"none\"
}"))
    (unwind-protect
         (progn
           (cli-write-file example "math.ctm"
                           "sqrt: Float -> Float = x => cSqrt(x)
export { sqrt }")
           (cli-write-file example "math.d.ctm"
                           "cSqrt: Float -> Float = oracle")
           (cli-write-file example "math.ffi.ctm" ffi-source)
           (multiple-value-bind (code messages error-output)
               (lsp-test-run-server
                server
                (list
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" main-uri
                    "version" 1
                    "text" main-source)))
                 (lsp-test-notification
                  "textDocument/didOpen"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" ffi-uri
                    "version" 1
                    "text" ffi-source)))
                 (lsp-test-notification
                  "textDocument/didChange"
                  (castam::lsp-json-object
                   "textDocument"
                   (castam::lsp-json-object
                    "uri" ffi-uri
                    "version" 2)
                   "contentChanges"
                   (castam::make-json-array
                    :items
                    (list (castam::lsp-json-object
                           "text" bad-ffi-source)))))
                 (lsp-test-request 1 "shutdown")
                 (lsp-test-notification "exit")))
             (declare (ignore code))
             (is (equal "" error-output))
             (let* ((notifications
                      (lsp-test-messages-with-method
                       messages "textDocument/publishDiagnostics"))
                    (main-params
                      (castam::json-object-get
                       (find main-uri notifications
                             :key (lambda (message)
                                    (castam::json-object-get
                                     (castam::json-object-get
                                      message "params")
                                     "uri"))
                             :test #'equal)
                       "params"))
                    (ffi-notifications
                      (remove-if-not
                       (lambda (message)
                         (equal ffi-uri
                                (castam::json-object-get
                                 (castam::json-object-get
                                  message "params")
                                 "uri")))
                       notifications)))
               (is (= 3 (length notifications)))
               (is (null (castam::json-array-items
                          (castam::json-object-get
                           main-params "diagnostics"))))
               (is (= 2 (length ffi-notifications)))
               (is (null (castam::json-array-items
                          (castam::json-object-get
                           (castam::json-object-get
                            (first ffi-notifications) "params")
                           "diagnostics"))))
               (let* ((last-params
                        (castam::json-object-get
                         (second ffi-notifications) "params"))
                      (diagnostics
                        (castam::json-array-items
                         (castam::json-object-get
                          last-params "diagnostics"))))
                 (is (= 2 (castam::json-object-get last-params "version")))
                 (is (= 1 (length diagnostics)))
                 (is (equal "parse-error"
                            (castam::json-object-get
                             (first diagnostics) "code")))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-server-did-close-and-invalid-range
  (let* ((root (cli-temp-directory))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (progn
           (let ((server (castam::make-lsp-server :root-path root)))
             (multiple-value-bind (code responses error-output)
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
                             "range" (castam::lsp-json-object)
                             "text" "ignored")))))
                   (lsp-test-request 1 "shutdown")
                   (lsp-test-notification "exit")))
               (declare (ignore responses))
               (is (= 0 code))
               (is (search "invalid content changes" error-output))
               (let ((document (castam::lsp-document-lookup server uri)))
                 (is (not (null document)))
                 (is (= 1 (castam::lsp-document-version document)))
                 (is (equal "x: Int = 1"
                            (castam::lsp-document-text document))))))
           (let ((server (castam::make-lsp-server :root-path root)))
             (multiple-value-bind (code responses error-output)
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
                    "textDocument/didClose"
                    (castam::lsp-json-object
                     "textDocument"
                     (castam::lsp-json-object "uri" uri)))
                   (lsp-test-request 2 "shutdown")
                   (lsp-test-notification "exit")))
               (declare (ignore responses))
               (is (= 0 code))
               (is (equal "" error-output))
               (is (null (castam::lsp-document-lookup server uri)))
               (multiple-value-bind (source found-p)
                   (castam::source-store-overlay-read
                    (castam::lsp-server-source-store server) file)
                 (declare (ignore source))
                 (is (null found-p))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-module-path-completion-and-std-quickfix
  (let* ((root (cli-temp-directory))
         (file (merge-pathnames "main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (server (castam::make-lsp-server :root-path root)))
    (unwind-protect
         (progn
           (cli-write-file root "project.ctm"
                           "export {
  name = \"app\",
  root = \".\",
  lib = [{ name = \"json\", path = \"vendor/json\" }],
  main = \"main.ctm\",
  entry = \"main\"
}")
           (cli-write-file root "vendor/json/parser.ctm"
                           "ok: Int = 1
export { ok }")
           (let* ((source "import(\"std:")
                  (document (castam::lsp-document-open server uri source 1))
                  (result
                    (castam::lsp-completion-result
                     server
                     (castam::lsp-json-object
                      "textDocument" (castam::lsp-json-object "uri" uri)
                      "position" (castam::lsp-json-object "line" 0 "character" 12))))
                  (labels
                    (mapcar (lambda (item)
                              (castam::json-object-get item "label"))
                            (castam::json-array-items result))))
             (declare (ignore document))
             (is (member "std:map" labels :test #'string=))
             (is (not (member "std:prelude" labels :test #'string=))))
           (let* ((source "import(\"json:")
                  (document (castam::lsp-document-open server uri source 2))
                  (result
                    (castam::lsp-completion-result
                     server
                     (castam::lsp-json-object
                      "textDocument" (castam::lsp-json-object "uri" uri)
                      "position" (castam::lsp-json-object "line" 0 "character" 13))))
                  (labels
                    (mapcar (lambda (item)
                              (castam::json-object-get item "label"))
                            (castam::json-array-items result))))
             (declare (ignore document))
             (is (member "json:parser" labels :test #'string=)))
           (multiple-value-bind (prefix matched-p)
               (castam::lsp-module-path-completion-context "reimport(\"std:" 0 14)
             (declare (ignore prefix))
             (is (null matched-p)))
           (multiple-value-bind (prefix matched-p)
               (castam::lsp-module-path-completion-context "my_import(\"std:" 0 15)
             (declare (ignore prefix))
             (is (null matched-p)))
           (multiple-value-bind (prefix matched-p)
               (castam::lsp-module-path-completion-context "x = import(\"std:" 0 16)
             (is (equal "std:" prefix))
             (is-true matched-p))
           (let* ((update-node (castam::make-surface-record-update
                                :base (castam::make-surface-variable :name "base"))))
             (is (not (castam::lsp-as-base-needs-parens-p update-node)))
             (is (castam::lsp-atomic-value-node-p update-node)))
           (let* ((source "import(\"std/map\")
main: () -> Int = () => 1")
                  (document (castam::lsp-document-open server uri source 3))
                  (analysis (castam::lsp-analyze-document server document))
                  (diag (first (castam::analysis-result-diagnostics analysis)))
                  (specs (when diag
                           (castam::lsp-module-path-quickfix-specs
                            document analysis source uri diag))))
             (is (not (null diag)))
             (is (eq :module-not-found (castam::diagnostic-code diag)))
             (is (some (lambda (spec)
                         (search "std:map" (getf spec :title)))
                       specs))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-record-field-quickfix-tolerates-non-binding-entries
  ;; Bug #11: lsp-record-field-quickfix-specs does not crash when record has non-binding entries
  (let* ((source "R = { a: Int, b: Int }
x: R = { a: Int, a = 1 }")
         (program (castam:parse-program-raw source))
         (env (castam::standard-core-environment))
         (int (castam::make-core-global :id "std:Int"))
         (expected (castam::eval-core
                    (castam::make-core-record-type
                     :fields (list (castam::make-core-field :name "a" :type int)
                                   (castam::make-core-field :name "b" :type int)))
                    nil env))
         (rec-span (castam::make-span :start-line 2 :start-column 8
                                      :end-line 2 :end-column 25))
         (diag (castam::make-diagnostic
                :phase :elaborate
                :code :missing-record-field
                :message "missing record field"
                :span rec-span
                :expected expected))
         (analysis (castam::make-analysis-result
                    :module-name "main"
                    :source source
                    :surface program
                    :diagnostics (list diag)))
         (specs (castam::lsp-record-field-quickfix-specs
                 analysis source "file:///test.ctm" diag)))
    (is (= 1 (length specs)))
    (is (search "b" (getf (first specs) :title)))))
