(in-package #:castam)

(defun cli-write-diagnostic (diagnostic stream)
  (write-diagnostic-report diagnostic stream))

(defun cli-usage (stream)
  (write-line "Usage:" stream)
  (write-line "  castam run [project-root | file.ctm] [--module NAME] [--entry NAME] [-- ARGS...]" stream)
  (write-line "  castam check [project-root | file.ctm] [--module NAME]" stream)
  (write-line "  castam export-erased [project-root | file.ctm] [--module NAME] [--entry NAME] [--out FILE]" stream)
  (write-line "  castam test [project-root | file.test.ctm] [--filter SUBSTRING]" stream)
  (write-line "  castam repl [project-root] [--module NAME]" stream)
  (write-line "  castam fmt [--check] <file.ctm | directory>..." stream)
  (write-line "  castam lsp [--stdio]" stream)
  (write-line "  castam --help" stream)
  (finish-output stream))

(defun cli-formatable-file-p (pathname)
  (let* ((name (file-namestring pathname))
         (length (length name)))
    (and (>= length 4)
         (string= ".ctm" name :start2 (- length 4))
         (not (and (>= length 8)
                   (string= ".ffi.ctm" name :start2 (- length 8)))))))

(defun cli-collect-format-files (paths error-output)
  (let ((files nil)
        (ok t))
    (dolist (path paths)
      (let ((probe (probe-file path)))
        (cond
          ((null probe)
           (write-line (format nil "path not found: ~A" path) error-output)
           (setf ok nil))
          ((uiop:directory-exists-p probe)
           (labels ((walk (directory)
                      (dolist (entry (uiop:directory-files directory))
                        (when (cli-formatable-file-p entry)
                          (push (namestring entry) files)))
                      (dolist (subdirectory (uiop:subdirectories directory))
                        (let ((name (file-namestring subdirectory)))
                          (unless (and (plusp (length name))
                                       (char= (char name 0) #\.))
                            (walk subdirectory))))))
             (walk probe)))
          ((cli-formatable-file-p probe)
           (push (namestring probe) files))
          (t
           (write-line (format nil "cannot format file: ~A" path) error-output)
           (setf ok nil)))))
    (values (sort (remove-duplicates files :test #'string=) #'string<)
            ok)))

(defun cli-read-file-string (path)
  (with-open-file (input path
                         :direction :input
                         :external-format :utf-8)
    (let ((output (make-string-output-stream)))
      (loop for character = (read-char input nil nil)
            while character
            do (write-char character output))
      (get-output-stream-string output))))

(defun cli-write-file-string (path string)
  (with-open-file (output path
                          :direction :output
                          :if-exists :supersede
                          :external-format :utf-8)
    (write-string string output)))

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

(defun cli-parse-export-erased-options (arguments)
  (let ((root nil)
        (module nil)
        (entry nil)
        (out nil)
        (index 0))
    (loop while (< index (length arguments))
          do (let ((argument (nth index arguments)))
               (cond
                 ((string= argument "--module")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-export-erased-options
                      (values nil nil nil nil "missing value for --module")))
                  (setf module (nth index arguments))
                  (incf index))
                 ((string= argument "--entry")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-export-erased-options
                      (values nil nil nil nil "missing value for --entry")))
                  (setf entry (nth index arguments))
                  (incf index))
                 ((string= argument "--out")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-export-erased-options
                      (values nil nil nil nil "missing value for --out")))
                  (setf out (nth index arguments))
                  (incf index))
                 ((and (plusp (length argument))
                       (char= (char argument 0) #\-))
                  (return-from cli-parse-export-erased-options
                    (values nil nil nil nil
                            (format nil "unknown option ~S" argument))))
                 ((null root)
                  (setf root argument)
                  (incf index))
                 (t
                  (return-from cli-parse-export-erased-options
                    (values nil nil nil nil
                            (format nil "unexpected argument ~S" argument)))))))
    (values (or root ".") module entry out nil)))

(defun cli-export-erased (root module entry out output error-output)
  (let ((result
          (call-capturing-diagnostic
           (lambda ()
             (if (cli-entry-file-p root)
                 (multiple-value-bind (context diagnostic)
                     (resolve-entry-file-context root)
                   (if diagnostic
                       diagnostic
                       (multiple-value-bind (checked interface)
                           (check-project-internal
                            (getf context :root)
                            (getf context :module)
                            (getf context :search-roots))
                         (if (diagnostic-p checked)
                             checked
                             (let* ((manifest-entry (getf context :entry))
                                    (has-export
                                      (not (null
                                            (module-interface-export-core
                                             interface))))
                                    (effective-entry
                                      (or entry
                                          manifest-entry
                                          (unless has-export "main")))
                                    (canonical-module
                                      (if interface
                                          (module-interface-name interface)
                                          (getf context :module)))
                                    (entry-id
                                      (when effective-entry
                                        (format nil "~A:~A"
                                                canonical-module
                                                effective-entry))))
                               (list :checked checked :entry entry-id))))))
                 (multiple-value-bind (config effective-module effective-roots
                                              diagnostic)
                     (resolve-project-check-arguments root module nil)
                   (if diagnostic
                       diagnostic
                       (multiple-value-bind (checked interface)
                           (check-project-internal
                            (project-config-root config)
                            effective-module effective-roots)
                         (if (diagnostic-p checked)
                             checked
                             (let* ((effective-entry
                                      (or entry
                                          (project-config-entry config)
                                          (unless (project-config-manifest-p config)
                                            "main")))
                                    (canonical-module
                                      (if interface
                                          (module-interface-name interface)
                                          effective-module))
                                    (entry-id
                                      (when effective-entry
                                        (format nil "~A:~A"
                                                canonical-module
                                                effective-entry))))
                               (list :checked checked :entry entry-id)))))))))))
    (cond
      ((diagnostic-p result)
       (cli-write-diagnostic result error-output)
       1)
      (t
       (let ((checked (getf result :checked))
             (entry-id (getf result :entry)))
         (if out
             (export-erased-program-to-file checked out :entry entry-id)
             (progn
               (write-string
                (export-erased-program-to-string checked :entry entry-id)
                output)
               (finish-output output)))
         0)))))

(defun cli-run-result-code (result output error-output)
  (cond
    ((diagnostic-p result)
     (cli-write-diagnostic result error-output)
     (if (eq (diagnostic-phase result) :runtime)
         70
         1))
    ((rt-handle-p result)
     (if (eq (rt-handle-state result) :done)
         (or (rt-handle-exit-code result) 0)
         1))
    (t
     (write-line (oracle-format-value result) output)
     (finish-output output)
     0)))

(defun cli-check-result-code (result output error-output)
  (cond
    ((analysis-result-p result)
     (let ((diagnostics (analysis-result-diagnostics result)))
       (if diagnostics
           (progn
             (call-with-diagnostic-display-context
              (lambda ()
                (dolist (diagnostic diagnostics)
                  (cli-write-diagnostic diagnostic error-output))))
             1)
           (progn
             (write-line "ok" output)
             (finish-output output)
             0))))
    ((diagnostic-p result)
     (cli-write-diagnostic result error-output)
     1)
    (t
     (write-line "ok" output)
     (finish-output output)
     0)))

(defun run-cli-command (command arguments &key (output *standard-output*)
                                              (error-output *error-output*)
                                              lsp-input lsp-output)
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
      ((string= command "test")
       (run-test-command arguments
                         :output output
                         :error-output error-output))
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
      ((string= command "check")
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
                 (cli-check-result-code (analyze-file root)
                                        output error-output))
               (cli-check-result-code (analyze-project root :module module)
                                      output error-output)))))
      ((string= command "export-erased")
       (multiple-value-bind (root module entry out error)
           (cli-parse-export-erased-options arguments)
         (when error
           (write-line error error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (when (and (cli-entry-file-p root) module)
           (write-line "--module cannot be used with an entry file"
                       error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (cli-export-erased root module entry out output error-output)))
      ((string= command "lsp")
       (unless (every (lambda (argument)
                        (string= argument "--stdio"))
                      arguments)
         (write-line "lsp does not accept arguments" error-output)
         (finish-output error-output)
         (return-from run-cli-command 2))
       (let* ((provided-p (and lsp-input lsp-output))
              (input (or lsp-input
                         (sb-sys:make-fd-stream
                          0 :input t
                            :element-type '(unsigned-byte 8)
                            :buffering :full)))
              (protocol-output
                (or lsp-output
                    (sb-sys:make-fd-stream
                     1 :output t
                       :element-type '(unsigned-byte 8)
                       :buffering :full))))
         (unwind-protect
              (run-lsp :input input
                       :output protocol-output
                       :error-output error-output)
           (unless provided-p
             (ignore-errors (finish-output protocol-output))
             (ignore-errors (close input))
             (ignore-errors (close protocol-output))))))
      ((string= command "fmt")
       (let ((check-p nil)
             (paths nil)
             (parse-error nil))
         (dolist (argument arguments)
           (cond
             ((string= argument "--check")
              (setf check-p t))
             ((and (plusp (length argument))
                   (char= (char argument 0) #\-))
              (setf parse-error (format nil "unknown option ~S" argument)))
             (t
              (push argument paths))))
         (when parse-error
           (write-line parse-error error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (when (null paths)
           (write-line "fmt requires at least one path" error-output)
           (finish-output error-output)
           (return-from run-cli-command 2))
         (multiple-value-bind (files ok)
             (cli-collect-format-files (nreverse paths) error-output)
           (let ((status (if ok 0 1)))
             (dolist (file files)
               (handler-case
                   (let* ((source (cli-read-file-string file))
                          (result (format-source source)))
                     (cond
                       ((diagnostic-p result)
                        (write-diagnostic-report result error-output)
                        (setf status 1))
                       ((string= source result)
                        nil)
                       (check-p
                        (write-line file output)
                        (setf status 1))
                       (t
                        (cli-write-file-string file result))))
                 (error (condition)
                   (write-line (format nil "cannot format ~A: ~A" file condition)
                               error-output)
                   (setf status 1))))
             (finish-output output)
             (finish-output error-output)
             status))))
      (t
       (write-line (format nil "unknown command ~S" command) error-output)
       (cli-usage error-output)
       2))))

(defun run-cli (arguments &key (output *standard-output*)
                              (error-output *error-output*)
                              lsp-input lsp-output)
  (if (null arguments)
      (progn (cli-usage output) 2)
      (run-cli-command (first arguments) (rest arguments)
                       :output output :error-output error-output
                       :lsp-input lsp-input :lsp-output lsp-output)))

(defun main ()
  (uiop:quit
   (run-cli (uiop:command-line-arguments))))
