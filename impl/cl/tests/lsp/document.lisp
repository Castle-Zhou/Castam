(in-package #:castam-tests)

(test lsp-uri-and-path-conversion
  (let* ((path (uiop:ensure-absolute-pathname
                (uiop:ensure-pathname "/tmp/castam lsp/文件.ctm")))
         (uri (castam::lsp-file-uri path)))
    (is (and (>= (length uri) 7)
             (string= "file://" uri :end2 7)))
    (is (equal "/tmp/castam lsp/文件.ctm"
               (castam::lsp-uri-decode-path uri)))
    (is (equal "/tmp/a b"
               (castam::lsp-uri-decode-path "file:///tmp/a%20b")))
    (is (equal "/tmp/😀"
               (castam::lsp-uri-decode-path
                "file:///tmp/%F0%9F%98%80")))
    (signals castam::lsp-transport-error
      (castam::lsp-uri-decode-path "http://example.com/a"))))

(test lsp-document-store-and-overlay
  (let* ((root (cli-temp-directory))
         (server (castam::make-lsp-server))
         (file (merge-pathnames "src/main.ctm" root))
         (uri (castam::lsp-file-uri file)))
    (unwind-protect
         (progn
           (setf (castam::lsp-server-root-path server) root)
           (let ((document
                   (castam::lsp-document-open server uri "x = 1" 1)))
             (is (equal "src/main" (castam::lsp-document-module-name document)))
             (is (= 1 (castam::lsp-document-version document)))
             (is (equal "x = 1" (castam::lsp-document-text document)))
             (multiple-value-bind (source found-p)
                 (castam::source-store-overlay-read
                  (castam::lsp-server-source-store server)
                  (castam::lsp-document-path document))
               (is (not (null found-p)))
               (is (equal "x = 1" source))))
           (let ((changed
                   (castam::lsp-document-change server uri "x = 2" 2)))
             (is (= 2 (castam::lsp-document-version changed)))
             (is (equal "x = 2" (castam::lsp-document-text changed)))
             (multiple-value-bind (source found-p)
                 (castam::source-store-overlay-read
                  (castam::lsp-server-source-store server)
                  (castam::lsp-document-path changed))
               (is (not (null found-p)))
               (is (equal "x = 2" source))))
           (let ((closed (castam::lsp-document-close server uri)))
             (is (not (null closed)))
             (is (null (castam::lsp-document-lookup server uri)))
             (multiple-value-bind (source found-p)
                 (castam::source-store-overlay-read
                  (castam::lsp-server-source-store server)
                  file)
               (declare (ignore source))
               (is (not found-p)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))
