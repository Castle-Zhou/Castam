(in-package #:castam-tests)

(test lsp-cli-help-and-protocol-streams
  (multiple-value-bind (code output error-output)
      (cli-run-command (list "--help"))
    (is (= 0 code))
    (is (search "castam lsp" output))
    (is (equal "" error-output)))
  (multiple-value-bind (code output error-output)
      (cli-run-command (list "lsp" "extra"))
    (is (= 2 code))
    (is (equal "" output))
    (is (search "lsp does not accept arguments" error-output)))
  (let* ((root (cli-temp-directory))
         (input-path (merge-pathnames "input.bin" root))
         (output-path (merge-pathnames "output.bin" root))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file))
         (code nil)
         (responses nil))
    (unwind-protect
         (progn
           (with-open-file (stream input-path
                                   :direction :output
                                   :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
             (dolist (message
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
                          "text" "main: () -> Int = () => 1")))
                       (lsp-test-request 2 "shutdown")
                       (lsp-test-notification "exit")))
               (castam::write-lsp-message message stream)))
           (with-open-file (input input-path
                                 :direction :input
                                 :element-type '(unsigned-byte 8))
             (with-open-file (output output-path
                                     :direction :output
                                     :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
               (let ((stdout (make-string-output-stream))
                     (stderr (make-string-output-stream)))
                 (setf code
                       (castam::run-cli
                        (list "lsp")
                        :output stdout
                        :error-output stderr
                        :lsp-input input
                        :lsp-output output))
                 (is (equal "" (get-output-stream-string stdout)))
                 (is (equal "" (get-output-stream-string stderr))))))
           (is (= 0 code))
           (with-open-file (input output-path
                                 :direction :input
                                 :element-type '(unsigned-byte 8))
             (loop for message = (castam::read-lsp-message input)
                   until (eq message :eof)
                   do (push message responses)))
           (setf responses (nreverse responses))
           (is (= 2 (length responses)))
           (is (= 1 (castam::json-object-get (first responses) "id")))
           (is (= 2 (castam::json-object-get (second responses) "id")))
           (is (eq :null (castam::json-object-get
                          (second responses) "result"))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))
