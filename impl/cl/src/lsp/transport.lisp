(in-package #:castam)

(define-condition lsp-transport-error (error)
  ((message
    :initarg :message
    :reader lsp-transport-error-message))
  (:report
   (lambda (condition stream)
     (format stream "LSP transport error: ~A"
             (lsp-transport-error-message condition)))))

(defun lsp-utf8-encode (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun lsp-utf8-decode (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun lsp-read-byte (stream)
  (let ((byte (read-byte stream nil :eof)))
    (if (eq byte :eof) nil byte)))

(defun lsp-read-header-line (stream)
  (let ((bytes nil)
        (saw-byte-p nil))
    (loop
      (let ((byte (lsp-read-byte stream)))
        (cond
          ((null byte)
           (when saw-byte-p
             (error 'lsp-transport-error
                    :message "unexpected end of stream in headers"))
           (return-from lsp-read-header-line nil))
          (t
           (setf saw-byte-p t)
           (when (= byte 10)
             (return))
           (push byte bytes)))))
    (let ((octets (coerce (nreverse bytes) '(vector (unsigned-byte 8)))))
      (when (and (plusp (length octets))
                 (= 13 (aref octets (1- (length octets)))))
        (setf octets (subseq octets 0 (1- (length octets)))))
      (map 'string #'code-char octets))))

(defun lsp-split-header (line)
  (let ((colon (position #\: line)))
    (unless colon
      (error 'lsp-transport-error
             :message (format nil "malformed header line ~S" line)))
    (values (string-downcase
             (string-trim '(#\Space #\Tab) (subseq line 0 colon)))
            (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))

(defun lsp-parse-content-length (value)
  (let ((length (handler-case
                    (parse-integer value)
                  (error ()
                    (error 'lsp-transport-error
                           :message
                           (format nil "invalid Content-Length ~S"
                                   value))))))
    (when (minusp length)
      (error 'lsp-transport-error
             :message (format nil "negative Content-Length ~S" value)))
    length))

(defun lsp-read-frame-body (stream length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (index length)
      (let ((byte (lsp-read-byte stream)))
        (unless byte
          (error 'lsp-transport-error
                 :message "unexpected end of stream in message body"))
        (setf (aref octets index) byte)))
    (lsp-utf8-decode octets)))

(defun read-lsp-message (stream)
  (let ((first-line (lsp-read-header-line stream)))
    (when (null first-line)
      (return-from read-lsp-message :eof))
    (let ((headers (list (multiple-value-list
                          (lsp-split-header first-line)))))
      (loop
        (let ((line (lsp-read-header-line stream)))
          (when (null line)
            (error 'lsp-transport-error
                   :message "unexpected end of stream before header end"))
          (when (zerop (length line))
            (return))
          (push (multiple-value-list (lsp-split-header line)) headers)))
      (let ((content-length
              (cdr (assoc "content-length" headers :test #'string=))))
        (unless content-length
          (error 'lsp-transport-error
                 :message "missing Content-Length header"))
        (let* ((length (lsp-parse-content-length (first content-length)))
               (body (lsp-read-frame-body stream length)))
          (json-parse-string body))))))

(defun write-lsp-message (message stream)
  (let* ((body (json-stringify message))
         (octets (lsp-utf8-encode body))
         (header (format nil "Content-Length: ~D~C~C~C~C"
                         (length octets) #\Return #\NewLine
                         #\Return #\NewLine)))
    (write-sequence (lsp-utf8-encode header) stream)
    (write-sequence octets stream)
    (finish-output stream))
  message)
