(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun lsp-test-write-binary-file (path octets)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :supersede
                          :element-type '(unsigned-byte 8))
    (write-sequence octets stream))
  path)

(defun lsp-test-read-binary-file (path)
  (with-open-file (stream path
                          :direction :input
                          :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun lsp-test-encode-frame-text (text)
  (let ((octets (castam::lsp-utf8-encode text)))
    (concatenate
     '(vector (unsigned-byte 8))
     (castam::lsp-utf8-encode
      (format nil "Content-Length: ~D~C~C~C~C"
              (length octets) #\Return #\NewLine #\Return #\NewLine))
     octets)))

(test lsp-transport-roundtrip-with-utf8
  (let* ((root (cli-temp-directory))
         (path (merge-pathnames "frames.bin" root))
         (first-message
           (castam::make-json-object
            :members
            (list (cons "jsonrpc" "2.0")
                  (cons "message" "你好 😀"))))
         (second-message
           (castam::make-json-object
            :members
            (list (cons "jsonrpc" "2.0")
                  (cons "method" "shutdown")))))
    (unwind-protect
         (progn
           (with-open-file (stream path
                                   :direction :output
                                   :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
             (castam::write-lsp-message first-message stream)
             (castam::write-lsp-message second-message stream))
           (let* ((bytes (lsp-test-read-binary-file path))
                  (body-json (castam::json-stringify first-message))
                  (body-octets (castam::lsp-utf8-encode body-json))
                  (header-end
                    (search
                     (castam::lsp-utf8-encode
                      (format nil "~C~C~C~C"
                              #\Return #\NewLine #\Return #\NewLine))
                     bytes)))
             (is (integerp header-end))
             (is (search (format nil "Content-Length: ~D"
                                 (length body-octets))
                         (map 'string #'code-char
                              (subseq bytes 0 header-end)))))
           (with-open-file (stream path
                                   :direction :input
                                   :element-type '(unsigned-byte 8))
             (let ((read-first (castam::read-lsp-message stream))
                   (read-second (castam::read-lsp-message stream)))
               (is (equal "你好 😀"
                          (castam::json-object-get read-first "message")))
               (is (equal "shutdown"
                          (castam::json-object-get
                           read-second "method")))
               (is (eq :eof (castam::read-lsp-message stream))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test lsp-transport-errors
  (let* ((root (cli-temp-directory))
         (missing (merge-pathnames "missing.bin" root))
         (malformed (merge-pathnames "malformed.bin" root))
         (bad-header (merge-pathnames "bad-header.bin" root)))
    (unwind-protect
         (progn
           (lsp-test-write-binary-file
            missing
            (castam::lsp-utf8-encode
             (format nil "Content-Type: application/json~C~C~C~C{}"
                     #\Return #\NewLine #\Return #\NewLine)))
           (with-open-file (stream missing
                                   :direction :input
                                   :element-type '(unsigned-byte 8))
             (signals castam::lsp-transport-error
               (castam::read-lsp-message stream)))
           (lsp-test-write-binary-file
            malformed
            (lsp-test-encode-frame-text "{\"a\":"))
           (with-open-file (stream malformed
                                   :direction :input
                                   :element-type '(unsigned-byte 8))
             (signals castam::json-parse-error
               (castam::read-lsp-message stream)))
           (lsp-test-write-binary-file
            bad-header
            (castam::lsp-utf8-encode
             (format nil "Not A Header~C~C~C~C{}"
                     #\Return #\NewLine #\Return #\NewLine)))
           (with-open-file (stream bad-header
                                   :direction :input
                                   :element-type '(unsigned-byte 8))
             (signals castam::lsp-transport-error
               (castam::read-lsp-message stream))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))
