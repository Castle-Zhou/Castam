(in-package #:castam-tests)

(in-suite castam-integration-tests)

;; Dual-implementation conformance contract:
;; - accept: succeeds iff checking produces no diagnostic; an optional `status`
;;   key must equal "ok" after normalization.
;; - reject: requires `code`; compares normalized code and (when present)
;;   normalized `phase` only. Messages, spans, and host condition text are never
;;   compared. Normalization strips leading ':' and downcases.
;; - eval: compares `oracle-format-value` output against `value`, or the
;;   OSWorld exit code against `exit-code`.

(defun conformance-root ()
  (asdf:system-relative-pathname "castam" "../../tests/conformance/"))

(defun conformance-trim (string)
  (string-trim '(#\Space #\Tab #\Return) string))

(defun parse-conformance-expected (path)
  (let ((entries nil))
    (with-open-file (input path :direction :input :external-format :utf-8)
      (loop for line = (read-line input nil nil)
            while line
            do (let ((trimmed (conformance-trim line)))
                 (unless (or (zerop (length trimmed))
                             (char= (char trimmed 0) #\#))
                   (let ((separator (position #\= trimmed)))
                     (unless separator
                       (error "malformed conformance expectation line: ~S" line))
                     (let ((key (string-downcase
                                 (conformance-trim
                                  (subseq trimmed 0 separator))))
                           (value (conformance-trim
                                   (subseq trimmed (1+ separator)))))
                       (push (cons key value) entries)))))))
    (nreverse entries)))

(defun conformance-option (expected key &optional default)
  (let ((entry (assoc key expected :test #'string=)))
    (if entry (cdr entry) default)))

(defun conformance-read-file (path)
  (with-open-file (input path :direction :input :external-format :utf-8)
    (let ((content (make-string (file-length input))))
      (read-sequence content input)
      content)))

(defun conformance-make-project (source)
  (let* ((root
           (merge-pathnames
            (format nil "castam-conformance-~D-~D/"
                    (get-universal-time) (random 1000000))
            (uiop:temporary-directory)))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    (with-open-file (output (merge-pathnames "main.ctm" directory)
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    directory))

(defun conformance-run-project (source expected thunk)
  (let ((directory (conformance-make-project source)))
    (unwind-protect
         (funcall thunk directory)
      (uiop:delete-directory-tree
       directory :validate t :if-does-not-exist :ignore))))

(defun conformance-check-result (result)
  (if (castam:diagnostic-p result)
      (format nil "unexpected diagnostic ~A: ~A"
              (castam:diagnostic-code result)
              (castam:diagnostic-message result))
      nil))

(defun conformance-normalize-code (value)
  (string-downcase (string-left-trim ":" (string value))))

(defun conformance-format-value (value)
  (castam::oracle-format-value value))

(defun conformance-runtime-exit-code (value)
  (when (and (castam::rt-handle-p value)
             (eq (castam::rt-handle-state value) :done))
    (castam::rt-handle-exit-code value)))

(defun conformance-run-eval-case (category source expected)
  (let* ((mode (conformance-option expected "mode" "source"))
         (entry (conformance-option expected "entry" "main"))
         (expected-exit-code (conformance-option expected "exit-code"))
         (expected-value (conformance-option expected "value")))
    (flet ((check-result (result)
             (let ((diagnostic-error (conformance-check-result result)))
               (if diagnostic-error
                   diagnostic-error
                   (if expected-exit-code
                       (let ((actual-exit-code
                               (conformance-runtime-exit-code result)))
                         (if (and actual-exit-code
                                  (equal (princ-to-string actual-exit-code)
                                         expected-exit-code))
                             nil
                             (format nil
                                     "expected OSWorld exit code ~A, got ~S"
                                     expected-exit-code result)))
                       (progn
                         (unless expected-value
                           (return-from check-result
                             "expected file needs value or exit-code"))
                         (let ((actual
                                 (handler-case
                                     (conformance-format-value result)
                                   (error (condition)
                                     (format nil "<format-error: ~A>" condition)))))
                           (if (string= actual expected-value)
                               nil
                               (format nil "expected value ~S, got ~S"
                                       expected-value actual)))))))))
      (if (string= mode "project")
          (conformance-run-project
           source expected
           (lambda (directory)
             (check-result
              (castam:run-project directory :module "main" :entry entry))))
          (check-result
           (castam:run-source source :entry entry))))))

(defun conformance-run-accept-case (category source expected)
  (let ((status (conformance-option expected "status"))
        (mode (conformance-option expected "mode" "source")))
    (when (and status
               (not (string= (conformance-normalize-code status) "ok")))
      (return-from conformance-run-accept-case
        (format nil "unsupported accept expectation status ~S" status)))
    (if (string= mode "project")
        (conformance-run-project
         source expected
         (lambda (directory)
           (conformance-check-result
            (castam:check-project directory :module "main"))))
        (conformance-check-result (castam:check-source source)))))

(defun conformance-run-reject-case (category source expected)
  (let* ((mode (conformance-option expected "mode" "source"))
         (execution (conformance-option expected "execution" "check"))
         (expected-phase
           (let ((phase (conformance-option expected "phase")))
             (when phase (conformance-normalize-code phase))))
         (expected-code
           (let ((code (conformance-option expected "code")))
             (when code (conformance-normalize-code code))))
         (entry (conformance-option expected "entry" "main")))
    (unless expected-code
      (return-from conformance-run-reject-case
        "reject expectation needs code"))
    (let* ((result
             (cond
               ((string= execution "run")
                (if (string= mode "project")
                    (conformance-run-project
                     source expected
                     (lambda (directory)
                       (castam:run-project directory
                                           :module "main" :entry entry)))
                    (castam:run-source source :entry entry)))
               ((string= mode "project")
                (conformance-run-project
                 source expected
                 (lambda (directory)
                   (castam:check-project directory :module "main"))))
               (t (castam:check-source source)))))
      (if (not (castam:diagnostic-p result))
          (format nil "expected diagnostic ~A, but case passed"
                  expected-code)
          (let ((actual-code
                  (conformance-normalize-code (castam:diagnostic-code result)))
                (actual-phase
                  (conformance-normalize-code (castam:diagnostic-phase result))))
            (cond
              ((not (string= actual-code expected-code))
               (format nil "expected diagnostic code ~S, got ~S (~A)"
                       expected-code actual-code
                       (castam:diagnostic-message result)))
              ((and expected-phase
                    (not (string= actual-phase expected-phase)))
               (format nil "expected diagnostic phase ~S, got ~S"
                       expected-phase actual-phase))
              (t nil)))))))

(defun conformance-run-case (category source-file expected)
  (let* ((source (conformance-read-file source-file))
         (outcome
           (handler-case
               (cond
                 ((string= category "accept")
                  (conformance-run-accept-case "accept" source expected))
                 ((string= category "eval")
                  (conformance-run-eval-case "eval" source expected))
                 ((string= category "reject")
                  (conformance-run-reject-case "reject" source expected))
                 (t (format nil "unknown conformance category ~S" category)))
             (error (condition)
               (format nil "unexpected error: ~A" condition)))))
    outcome))

(test conformance-suite
  (let ((root (conformance-root))
        (failures nil)
        (count 0))
    (dolist (category '("accept" "eval" "reject"))
      (let* ((directory (merge-pathnames (format nil "~A/" category) root))
             (files (sort (uiop:directory-files directory "*.ctm")
                          #'string< :key #'namestring)))
        (dolist (source-file files)
          (incf count)
          (let* ((expected-file
                   (make-pathname :type "expected" :defaults source-file))
                 (label (format nil "~A/~A" category
                                (file-namestring source-file))))
            (if (not (probe-file expected-file))
                (push (format nil "~A: missing .expected file" label)
                      failures)
                (let* ((expected
                         (handler-case
                             (parse-conformance-expected expected-file)
                           (error (condition)
                             (format nil "<error: ~A>" condition))))
                       (failure
                         (if (stringp expected)
                             expected
                             (conformance-run-case
                              category source-file expected))))
                  (when failure
                    (push (format nil "~A: ~A" label failure)
                          failures))))))))
    (when failures
      (format t "~&Conformance failures: ~{~%  ~A~}~%"
              (nreverse failures)))
    (is (> count 0))
    (is (null failures))))
