(in-package #:castam)

(defun lsp-inlay-declaration-occurrence-p (occurrence)
  (let ((details (semantic-occurrence-details occurrence))
        (span (semantic-occurrence-span occurrence))
        (definition-span (semantic-occurrence-definition-span occurrence)))
    (and span
         (semantic-occurrence-type occurrence)
         (or (and (listp details)
                  (or (getf details :parameter-p)
                      (getf details :local-binding-p)))
             (and (eq (semantic-occurrence-target-kind occurrence) :local)
                  (stringp (semantic-occurrence-target-id occurrence))
                  (span-equal-p span definition-span))))))

(defun lsp-span-end-lsp-position (source span)
  (multiple-value-bind (start-line start-character end-line end-character)
      (span->lsp-range source span)
    (declare (ignore start-line start-character))
    (values end-line end-character)))

(defun lsp-binding-annotated-p (source span)
  (multiple-value-bind (end-line end-character)
      (lsp-span-end-lsp-position source span)
    (let ((index (lsp-position-to-char-index
                  source end-line end-character)))
      (loop while (and (< index (length source))
                       (member (char source index) '(#\Space #\Tab)))
            do (incf index))
      (and (< index (length source))
           (char= (char source index) #\:)))))

(defun lsp-request-range (params)
  (let* ((range (and (json-object-p params)
                     (json-object-get params "range")))
         (start (and (json-object-p range)
                     (json-object-get range "start")))
         (end (and (json-object-p range)
                   (json-object-get range "end"))))
    (when (and (json-object-p start) (json-object-p end))
      (let ((start-line (json-object-get start "line"))
            (start-character (json-object-get start "character"))
            (end-line (json-object-get end "line"))
            (end-character (json-object-get end "character")))
        (when (and (integerp start-line)
                   (integerp start-character)
                   (integerp end-line)
                   (integerp end-character)
                   (>= start-line 0)
                   (>= start-character 0)
                   (>= end-line 0)
                   (>= end-character 0)
                   (pos<= start-line start-character
                                   end-line end-character))
          (values start-line start-character
                  end-line end-character t))))))

(defun lsp-inlay-hints-result (server params)
  (multiple-value-bind
        (start-line start-character end-line end-character valid-p)
      (lsp-request-range params)
    (if (not valid-p)
        (make-json-array :items nil)
        (let* ((text-document
                 (and (json-object-p params)
                      (json-object-get params "textDocument")))
               (uri (and (json-object-p text-document)
                         (json-object-get text-document "uri")))
               (document (and (stringp uri)
                              (lsp-document-lookup server uri))))
          (if (null document)
              (make-json-array :items nil)
              (let* ((source (lsp-document-text document))
                     (analysis
                       (or (gethash uri (lsp-server-analyses server))
                           (lsp-analyze-document server document)))
                     (semantic-info
                       (analysis-result-semantic-info analysis))
                     (occurrences
                       (when semantic-info
                         (semantic-info-occurrences semantic-info)))
                     (module-name (lsp-document-module-name document))
                     (seen (make-hash-table :test #'equal))
                     (items nil))
                (dolist (occurrence occurrences)
                  (when (lsp-inlay-declaration-occurrence-p occurrence)
                    (let ((span (semantic-occurrence-span occurrence)))
                      (multiple-value-bind (hint-line hint-character)
                          (lsp-span-end-lsp-position source span)
                        (when (and
                               (pos<= start-line start-character
                                               hint-line hint-character)
                               (pos<= hint-line hint-character
                                               end-line end-character)
                               (not (lsp-binding-annotated-p source span)))
                          (let* ((type
                                   (lsp-format-occurrence-type
                                    occurrence module-name :single-line t))
                                 (type-text
                                   (and type
                                        (collapse-whitespace type))))
                            (when (and type-text
                                       (plusp (length type-text)))
                              (let ((key (list hint-line hint-character
                                               type-text)))
                                (unless (gethash key seen)
                                  (setf (gethash key seen) t)
                                  (push
                                   (list
                                    hint-line hint-character
                                    (lsp-json-object
                                     "position"
                                     (lsp-json-object
                                      "line" hint-line
                                      "character" hint-character)
                                     "label" (format nil ": ~A" type-text)
                                     "kind" 1
                                     "paddingLeft" :false
                                     "paddingRight" :false))
                                   items))))))))))
                (dolist (diagnostic
                         (lsp-analysis-diagnostics-for-document
                          analysis document))
                  (when (eq (diagnostic-code diagnostic) :typed-hole)
                    (let ((span (diagnostic-span diagnostic)))
                      (when span
                        (multiple-value-bind (hint-line hint-character)
                            (lsp-span-end-lsp-position source span)
                          (when (and
                                 (pos<= start-line start-character
                                                 hint-line hint-character)
                                 (pos<= hint-line hint-character
                                                 end-line end-character))
                            (let ((type-text
                                    (lsp-typed-hole-expected-type-string
                                     diagnostic module-name :single-line t)))
                              (when (and type-text (plusp (length type-text)))
                                (let ((key (list hint-line hint-character
                                                 type-text)))
                                  (unless (gethash key seen)
                                    (setf (gethash key seen) t)
                                    (push
                                     (list
                                      hint-line hint-character
                                      (lsp-json-object
                                       "position"
                                       (lsp-json-object
                                        "line" hint-line
                                        "character" hint-character)
                                       "label" (format nil ": ~A" type-text)
                                       "kind" 1
                                       "paddingLeft" :false
                                       "paddingRight" :false))
                                     items)))))))))))
                (make-json-array
                 :items
                 (mapcar
                  #'third
                  (sort items
                        (lambda (left right)
                          (let ((left-line (first left))
                                (right-line (first right)))
                            (if (= left-line right-line)
                                (< (second left) (second right))
                                (< left-line right-line)))))))))))))

