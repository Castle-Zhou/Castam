(in-package #:castam)

(defun cli-json-escape (string)
  (with-output-to-string (output)
    (loop for character across string
          do (case character
               (#\" (write-string "\\\"" output))
               (#\\ (write-string "\\\\" output))
               (#\NewLine (write-string "\\n" output))
               (#\Return (write-string "\\r" output))
               (#\Tab (write-string "\\t" output))
               (otherwise (write-char character output))))))

(defun diagnostic-json-string (diagnostic)
  (let* ((span (diagnostic-span diagnostic))
         (span-json
           (if span
               (format nil
                       "\"span\":{\"start-line\":~D,\"start-column\":~D,\"end-line\":~D,\"end-column\":~D}"
                       (span-start-line span)
                       (span-start-column span)
                       (span-end-line span)
                       (span-end-column span))
               "\"span\":null")))
    (format nil
            "{\"phase\":\"~(~A~)\",\"code\":\"~(~A~)\",\"message\":\"~A\",~A}"
            (diagnostic-phase diagnostic)
            (diagnostic-code diagnostic)
            (cli-json-escape (or (diagnostic-message diagnostic) ""))
            span-json)))

(defun cli-write-diagnostic (diagnostic stream)
  (write-line (diagnostic-json-string diagnostic) stream)
  (finish-output stream))

(defun cli-usage (stream)
  (write-line "Usage:" stream)
  (write-line "  castam run [project-root | file.ctm] [--module NAME] [--entry NAME] [-- ARGS...]" stream)
  (write-line "  castam test [project-root | file.ctm] [--module NAME]" stream)
  (write-line "  castam repl [project-root] [--module NAME]" stream)
  (write-line "  castam --help" stream)
  (finish-output stream))

(defun cli-parse-run-options (arguments)
  (let ((root nil)
        (module nil)
        (entry nil)
        (program-args nil)
        (index 0))
    (loop while (< index (length arguments))
          do (let ((argument (nth index arguments)))
               (cond
                 ((string= argument "--")
                  (setf program-args (subseq arguments (1+ index)))
                  (setf index (length arguments)))
                 ((string= argument "--module")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-run-options
                      (values nil nil nil nil "missing value for --module")))
                  (setf module (nth index arguments))
                  (incf index))
                 ((string= argument "--entry")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-run-options
                      (values nil nil nil nil "missing value for --entry")))
                  (setf entry (nth index arguments))
                  (incf index))
                 ((and (plusp (length argument))
                       (char= (char argument 0) #\-))
                  (return-from cli-parse-run-options
                    (values nil nil nil nil
                            (format nil "unknown option ~S" argument))))
                 ((null root)
                  (setf root argument)
                  (incf index))
                 (t
                  (return-from cli-parse-run-options
                    (values nil nil nil nil
                            (format nil "unexpected argument ~S" argument)))))))
    (values (or root ".") module entry program-args nil)))

(defun cli-parse-repl-options (arguments)
  (let ((root nil)
        (module nil)
        (index 0))
    (loop while (< index (length arguments))
          do (let ((argument (nth index arguments)))
               (cond
                 ((string= argument "--module")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-repl-options
                      (values nil nil "missing value for --module")))
                  (setf module (nth index arguments))
                  (incf index))
                 ((and (plusp (length argument))
                       (char= (char argument 0) #\-))
                  (return-from cli-parse-repl-options
                    (values nil nil
                            (format nil "unknown option ~S" argument))))
                 ((null root)
                  (setf root argument)
                  (incf index))
                 (t
                  (return-from cli-parse-repl-options
                    (values nil nil
                            (format nil "unexpected argument ~S" argument)))))))
    (values (or root ".") module nil)))

(defun cli-entry-file-p (argument)
  (let ((length (length argument)))
    (or (and (>= length 4)
             (string= ".ctm" argument :start2 (- length 4)))
        (let ((probe (probe-file argument)))
          (and probe (not (uiop:directory-exists-p probe)))))))

(defun cli-run-result-code (result output error-output)
  (cond
    ((diagnostic-p result)
     (cli-write-diagnostic result error-output)
     1)
    ((rt-handle-p result)
     (if (eq (rt-handle-state result) :done)
         (or (rt-handle-exit-code result) 0)
         1))
    (t
     (write-line (oracle-format-value result) output)
     (finish-output output)
     0)))

(defun cli-check-result-code (result output error-output)
  (if (diagnostic-p result)
      (progn
        (cli-write-diagnostic result error-output)
        1)
      (progn
        (write-line "ok" output)
        (finish-output output)
        0)))

(defun run-cli-command (command arguments &key (output *standard-output*)
                                              (error-output *error-output*))
  (let ((*standard-output* output)
        (*error-output* error-output))
    (cond
      ((member command '("--help" "-h" "help") :test #'string=)
       (cli-usage output)
       0)
      ((string= command "run")
       (multiple-value-bind (root module entry program-args error)
           (cli-parse-run-options arguments)
         (when error
           (write-line error error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (if (cli-entry-file-p root)
             (progn
               (when module
                 (write-line "--module cannot be used with an entry file"
                             error-output)
                 (finish-output error-output)
                 (return-from run-cli-command 2))
               (cli-run-result-code
                (run-file root :entry entry :args program-args)
                output error-output))
             (cli-run-result-code
              (run-project root
                           :module module
                           :entry entry
                           :args program-args)
              output error-output))))
      ((string= command "repl")
       (multiple-value-bind (root module error)
           (cli-parse-repl-options arguments)
         (when error
           (write-line error error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (run-repl :input *standard-input*
                   :output output
                   :error-output error-output
                   :prompt-p t
                   :project-root root
                   :module-name (or module "main"))))
      ((string= command "test")
       (let ((root nil)
             (module nil)
             (index 0))
         (loop while (< index (length arguments))
               do (let ((argument (nth index arguments)))
                    (cond
                      ((string= argument "--module")
                       (incf index)
                       (unless (< index (length arguments))
                         (write-line "missing value for --module" error-output)
                         (finish-output error-output)
                         (return-from run-cli-command 2))
                       (setf module (nth index arguments))
                       (incf index))
                      ((null root)
                       (setf root argument)
                       (incf index))
                      (t
                       (write-line (format nil "unexpected argument ~S" argument)
                                   error-output)
                       (finish-output error-output)
                       (return-from run-cli-command 2)))))
         (let ((root (or root ".")))
           (if (cli-entry-file-p root)
               (progn
                 (when module
                   (write-line "--module cannot be used with an entry file"
                               error-output)
                   (finish-output error-output)
                   (return-from run-cli-command 2))
                 (cli-check-result-code (check-file root)
                                        output error-output))
               (cli-check-result-code (check-project root :module module)
                                      output error-output)))))
      (t
       (write-line (format nil "unknown command ~S" command) error-output)
       (cli-usage error-output)
       2))))

(defun run-cli (arguments &key (output *standard-output*)
                              (error-output *error-output*))
  (if (null arguments)
      (progn (cli-usage output) 2)
      (run-cli-command (first arguments) (rest arguments)
                       :output output :error-output error-output)))

(defun main ()
  (uiop:quit
   (run-cli (uiop:command-line-arguments))))
