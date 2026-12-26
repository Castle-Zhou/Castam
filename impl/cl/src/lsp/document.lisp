(in-package #:castam)

(defstruct lsp-document
  uri
  path
  module-name
  project-root
  version
  text)

(defstruct lsp-server
  input
  output
  error-output
  (source-store (make-source-store))
  (documents (make-hash-table :test #'equal))
  (analyses (make-hash-table :test #'equal))
  (published-diagnostics (make-hash-table :test #'equal))
  (workspace nil)
  (cancelled-requests (make-hash-table :test #'equal))
  root-path
  (shutdown-p nil)
  (exit-code nil)
  virtual-document-path
  virtual-document-source
  virtual-document-entries
  (debounce-ms 0)
  (pending-document-uris (make-hash-table :test #'equal))
  debounce-deadline
  (message-queue nil)
  (message-lock (sb-thread:make-mutex :name "castam-lsp-message-lock"))
  (message-condition (sb-thread:make-waitqueue
                      :name "castam-lsp-message-condition")))

(defun lsp-hex-digit (character)
  (cond
    ((digit-char-p character 16) (digit-char-p character 16))
    (t nil)))

(defun lsp-percent-decode (string)
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0)))
    (labels ((push-byte (byte)
               (vector-push-extend byte octets))
             (push-character (character)
               (loop for byte across (lsp-utf8-encode
                                      (string character))
                     do (push-byte byte))))
      (let ((index 0)
            (length (length string)))
        (loop while (< index length)
              do (let ((character (char string index)))
                   (if (and (char= character #\%)
                            (< (+ index 2) length)
                            (lsp-hex-digit (char string (1+ index)))
                            (lsp-hex-digit (char string (+ index 2))))
                       (progn
                         (push-byte
                          (+ (* 16 (lsp-hex-digit
                                    (char string (1+ index))))
                             (lsp-hex-digit
                              (char string (+ index 2)))))
                         (incf index 3))
                       (progn
                         (push-character character)
                         (incf index)))))))
    (lsp-utf8-decode octets)))

(defun lsp-uri-decode-path (uri)
  (unless (and (>= (length uri) 7)
               (string= "file://" uri :end2 7))
    (error 'lsp-transport-error
           :message (format nil "unsupported URI ~S" uri)))
  (let* ((remainder (subseq uri 7))
         (path (if (and (>= (length remainder) 9)
                        (string= "localhost" remainder :end2 9))
                   (subseq remainder 9)
                   remainder)))
    (unless (and (plusp (length path))
                 (char= (char path 0) #\/))
      (error 'lsp-transport-error
             :message (format nil "unsupported file URI ~S" uri)))
    (lsp-percent-decode path)))

(defun lsp-file-uri (path)
  (let* ((absolute (uiop:native-namestring
                    (uiop:ensure-absolute-pathname
                     (uiop:ensure-pathname path))))
         (normalized (substitute #\/ #\\ absolute))
         (output (make-string-output-stream)))
    (loop for character across normalized
          do (let ((code (char-code character)))
               (if (or (char<= #\A character #\Z)
                       (char<= #\a character #\z)
                       (digit-char-p character)
                       (member character '(#\/ #\- #\. #\_ #\~)))
                   (write-char character output)
                   (loop for byte across (lsp-utf8-encode (string character))
                         do (format output "%~2,'0X" byte)))))
    (concatenate 'string "file://" (get-output-stream-string output))))

(defun lsp-directory-pathname (path)
  (let ((pathname (uiop:ensure-absolute-pathname
                   (uiop:ensure-pathname path))))
    (uiop:pathname-directory-pathname pathname)))

(defun lsp-path-within-root-p (path root)
  (let ((path-string (uiop:native-namestring
                      (uiop:ensure-absolute-pathname
                       (uiop:ensure-pathname path))))
        (root-string (uiop:native-namestring
                      (uiop:ensure-directory-pathname
                       (uiop:ensure-absolute-pathname
                        (uiop:ensure-pathname root))))))
    (and (>= (length path-string) (length root-string))
         (string= root-string path-string
                  :end2 (length root-string)))))

(defun lsp-module-name-for-path (path root)
  (let* ((pathname (uiop:ensure-absolute-pathname
                    (uiop:ensure-pathname path)))
         (name (uiop:native-namestring pathname))
         (base (if (and root (lsp-path-within-root-p pathname root))
                   (let ((root-name
                           (uiop:native-namestring
                            (uiop:ensure-directory-pathname
                             (uiop:ensure-absolute-pathname
                              (uiop:ensure-pathname root))))))
                     (subseq name (length root-name)))
                   (file-namestring pathname)))
         (normalized (substitute #\/ #\\ base)))
    (cond
      ((and (>= (length normalized) 8)
            (string= ".ffi.ctm" normalized
                     :start2 (- (length normalized) 8)))
       (subseq normalized 0 (- (length normalized) 8)))
      ((and (>= (length normalized) 6)
            (string= ".d.ctm" normalized
                     :start2 (- (length normalized) 6)))
       (subseq normalized 0 (- (length normalized) 6)))
      ((and (>= (length normalized) 4)
            (string= ".ctm" normalized
                     :start2 (- (length normalized) 4)))
       (subseq normalized 0 (- (length normalized) 4)))
      (t normalized))))

(defun lsp-nearest-project-directory (path)
  (let ((current (uiop:ensure-directory-pathname
                  (lsp-directory-pathname path))))
    (loop
      (when (probe-file (merge-pathnames "project.ctm" current))
        (return current))
      (let ((parent (uiop:pathname-parent-directory-pathname current)))
        (when (or (null parent)
                  (string= (namestring parent) (namestring current)))
          (return nil))
        (setf current parent)))))

(defun lsp-document-root-for-path (server path)
  (or (lsp-nearest-project-directory path)
      (lsp-server-root-path server)
      (lsp-directory-pathname path)))

(defun lsp-source-path-equal-p (left right)
  (and left right
       (handler-case
           (or (string= (source-path-key left)
                        (source-path-key right))
               (string= (source-path-key (truename left))
                        (source-path-key (truename right))))
         (error () nil))))

(defun lsp-prelude-source-path-p (path)
  (and path
       (lsp-source-path-equal-p path (prelude-source-pathname))))

(defun lsp-virtual-document-directory-name-p (name)
  (and (stringp name)
       (let ((prefix "castam-lsp-"))
         (and (> (length name) (length prefix))
              (string= prefix name :end2 (length prefix))
              (loop for index from (length prefix) below (length name)
                    for character = (char name index)
                    always (or (digit-char-p character)
                               (char= character #\-)))))))

(defun lsp-virtual-document-path-pattern-p (path)
  (when path
    (let* ((name (file-namestring path))
           (directory (pathname-directory
                       (uiop:ensure-absolute-pathname
                        (uiop:ensure-pathname path))))
           (parent (car (last directory))))
      (and (member name '("builtins.d.ctm" "builtins.ctm")
                   :test #'string=)
           (lsp-virtual-document-directory-name-p parent)))))

(defun lsp-virtual-source-path-p (server path)
  (let ((virtual-path (lsp-server-virtual-document-path server)))
    (and path
         (or (and virtual-path
                  (lsp-source-path-equal-p path virtual-path))
             (lsp-virtual-document-path-pattern-p path)))))

(defun lsp-make-document (server uri text version)
  (let* ((path-string (lsp-uri-decode-path uri))
         (path (uiop:ensure-absolute-pathname
                (uiop:ensure-pathname path-string)))
         (project-root (lsp-document-root-for-path server path))
         (module-name
           (cond
             ((lsp-prelude-source-path-p path) "std")
             ((lsp-virtual-source-path-p server path) "builtin")
             (t (lsp-module-name-for-path path project-root)))))
    (make-lsp-document
     :uri uri
     :path path
     :module-name module-name
     :project-root project-root
     :version version
     :text text)))

(defun lsp-document-lookup (server uri)
  (gethash uri (lsp-server-documents server)))

(defun lsp-document-open (server uri text version)
  (let ((document (lsp-make-document server uri text version)))
    (setf (gethash uri (lsp-server-documents server)) document)
    (source-store-put (lsp-server-source-store server)
                      (lsp-document-path document)
                      text)
    document))

(defun lsp-document-change (server uri text version)
  (let ((document (lsp-document-lookup server uri)))
    (unless document
      (return-from lsp-document-change nil))
    (setf (lsp-document-text document) text
          (lsp-document-version document) version)
    (source-store-put (lsp-server-source-store server)
                      (lsp-document-path document)
                      text)
    document))

(defun lsp-document-close (server uri)
  (let ((document (lsp-document-lookup server uri)))
    (when document
      (remhash uri (lsp-server-documents server))
      (source-store-remove (lsp-server-source-store server)
                           (lsp-document-path document))
      document)))
