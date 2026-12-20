(in-package #:castam-tests)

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
               (is (= 1 (castam::json-object-get
                         capabilities "textDocumentSync"))))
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

(test lsp-server-did-close-and-range-ignored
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
               (is (equal "" error-output))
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
