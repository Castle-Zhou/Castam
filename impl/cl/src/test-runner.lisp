(in-package #:castam)

(defun cli-parse-test-options (arguments)
  (let ((target nil)
        (filter nil)
        (index 0))
    (loop while (< index (length arguments))
          do (let ((argument (nth index arguments)))
               (cond
                 ((string= argument "--filter")
                  (incf index)
                  (unless (< index (length arguments))
                    (return-from cli-parse-test-options
                      (values nil nil "missing value for --filter")))
                  (setf filter (nth index arguments))
                  (incf index))
                 ((and (plusp (length argument))
                       (char= (char argument 0) #\-))
                  (return-from cli-parse-test-options
                    (values nil nil
                            (format nil "unknown option ~S" argument))))
                 ((null target)
                  (setf target argument)
                  (incf index))
                 (t
                  (return-from cli-parse-test-options
                    (values nil nil
                            (format nil "unexpected argument ~S" argument)))))))
    (values (or target ".") filter nil)))

(defun test-directory-entry-name (pathname)
  (let ((directory (pathname-directory pathname)))
    (and directory (car (last directory)))))

(defun test-skipped-directory-p (pathname)
  (let ((name (test-directory-entry-name pathname)))
    (and (stringp name)
         (or (and (plusp (length name))
                  (char= (char name 0) #\.))
             (member name '("dist" "node_modules" "_build")
                     :test #'string=)))))

(defun test-file-pathname-p (pathname)
  (let* ((name (file-namestring pathname))
         (length (length name)))
    (and (stringp name)
         (> length 9)
         (string= ".test.ctm" name :start2 (- length 9)))))

(defun discover-test-files (target)
  (let ((probe (probe-file target)))
    (cond
      ((null probe) nil)
      ((uiop:directory-exists-p probe)
       (let ((files nil)
             (visited (make-hash-table :test #'equal)))
         (labels ((walk (directory)
                    (let ((key (namestring (truename directory))))
                      (unless (gethash key visited)
                        (setf (gethash key visited) t)
                        (dolist (entry (uiop:directory-files directory))
                          (when (test-file-pathname-p entry)
                            (push (namestring (truename entry)) files)))
                        (dolist (subdirectory (uiop:subdirectories directory))
                          (unless (test-skipped-directory-p subdirectory)
                            (walk subdirectory)))))))
           (walk probe))
         (sort (remove-duplicates files :test #'string=) #'string<)))
      (t
       (list (namestring (truename probe)))))))

(defun find-nearest-project-directory (path)
  (let* ((absolute (uiop:ensure-absolute-pathname (uiop:ensure-pathname path)))
         (current (uiop:ensure-directory-pathname
                   (uiop:pathname-directory-pathname absolute))))
    (loop
      (when (probe-file (merge-pathnames "project.ctm" current))
        (return current))
      (let ((parent (uiop:pathname-parent-directory-pathname current)))
        (when (or (null parent)
                  (string= (namestring parent) (namestring current)))
          (return nil))
        (setf current parent)))))

(defun resolve-test-file-context (file scan-root)
  (let* ((file-path (truename (pathname file)))
         (project-dir (find-nearest-project-directory file-path)))
    (cond
      (project-dir
       (let ((config (load-project-config project-dir)))
         (cond
           ((diagnostic-p config)
            (values nil nil nil config))
           ((and (project-config-manifest-p config)
                 (entry-file-within-root-p file-path (project-config-root config)))
            (let ((root (project-config-root config)))
              (values root
                      (entry-file-module-name file-path root)
                      (project-config-library-context config)
                      nil)))
           ((entry-file-within-root-p file-path project-dir)
            (let* ((root (root-directory-string project-dir))
                   (lib-ctx (make-library-context
                             :canonical-lib-id nil
                             :manifest-name (when (project-config-manifest-p config)
                                              (project-config-name config))
                             :root-dir root
                             :lib-table (project-config-lib-table config)
                             :root-project-dir root
                             :context-cache (make-hash-table :test #'equal))))
              (values root
                      (entry-file-module-name file-path root)
                      lib-ctx
                      nil)))
           (t
            (let ((ctx (bare-entry-file-context file-path)))
              (values (getf ctx :root)
                      (getf ctx :module)
                      (getf ctx :search-roots)
                      nil))))))
      ((and scan-root (entry-file-within-root-p file-path scan-root))
       (let* ((root (root-directory-string scan-root))
              (lib-ctx (make-library-context
                        :canonical-lib-id nil
                        :manifest-name nil
                        :root-dir root
                        :lib-table nil
                        :root-project-dir root
                        :context-cache (make-hash-table :test #'equal))))
         (values root
                 (entry-file-module-name file-path root)
                 lib-ctx
                 nil)))
      (t
       (let ((ctx (bare-entry-file-context file-path)))
         (values (getf ctx :root)
                 (getf ctx :module)
                 (getf ctx :search-roots)
                 nil))))))

(defun test-expected-list-type (global-env)
  (let ((list-def (lookup-core-definition global-env "std:List"))
        (test-def (lookup-core-definition global-env "std:test:Test")))
    (unless (and list-def test-def)
      (return-from test-expected-list-type nil))
    (eval-core
     (make-core-app-group
      :function (make-core-global :id "std:List")
      :arguments (list (make-core-global :id "std:test:Test")))
     nil global-env)))

(defun resolve-tests-export (checked interface module-name file-path)
  (let* ((global-env (checked-program-global-env checked))
         (export-id (format nil "~A:$export" module-name))
         (export-def (lookup-core-definition global-env export-id)))
    (unless export-def
      (return-from resolve-tests-export
        (values nil nil
                (make-diagnostic
                 :phase :driver
                 :code :missing-tests-export
                 :path file-path
                 :message (format nil "test file ~S has no export; expected export { tests }"
                                  file-path)
                 :details (list :module module-name)))))
    (let ((export-type (eval-core (core-definition-signature export-def)
                                  nil global-env)))
      (multiple-value-bind (declared-type tests-term diagnostic)
          (cond
            ((sem-record-type-p export-type)
             (resolve-entry-target checked module-name "tests"))
            ((and interface
                  (assoc "tests" (module-interface-exports interface)
                         :test #'string=))
             (values export-type (make-erased-global :id export-id) nil))
            (t
             (values nil nil
                     (make-diagnostic
                      :phase :driver
                      :code :missing-tests-export
                      :path file-path
                      :message (format nil "test file ~S must export \"tests\""
                                       file-path)
                      :details (list :module module-name)))))
        (when diagnostic
          (unless (diagnostic-path diagnostic)
            (setf (diagnostic-path diagnostic) file-path))
          (return-from resolve-tests-export (values nil nil diagnostic)))
        (let ((expected-type (test-expected-list-type global-env)))
          (unless expected-type
            (return-from resolve-tests-export
              (values nil nil
                      (make-diagnostic
                       :phase :driver
                       :code :invalid-tests-export
                       :path file-path
                       :message "exported \"tests\" must have type List(Test) from std:test (did you forget import(\"std:test\")?)"
                       :details (list :module module-name)))))
          (multiple-value-bind (ok reason)
              (convert-type declared-type expected-type)
            (declare (ignore reason))
            (unless ok
              (return-from resolve-tests-export
                (values nil nil
                        (make-diagnostic
                         :phase :driver
                         :code :invalid-tests-export
                         :path file-path
                         :message "exported \"tests\" must have type List(std:test:Test)"
                         :expected expected-type
                         :actual declared-type
                         :details (list :module module-name))))))
          (values declared-type tests-term nil))))))

(defun test-track-primitive-resources (prim-name value tracker seen)
  (when (member prim-name
                '("std:osOpenRead" "std:osOpenWrite" "std:osOpenAppend"
                  "std:channel" "std:spawn")
                :test #'string=)
    (labels ((walk (node)
               (when (and node (not (gethash node seen)))
                 (setf (gethash node seen) t)
                 (cond
                   ((rt-reader-p node)
                    (unless (rt-reader-standard-p node)
                      (push node (car tracker))))
                   ((rt-writer-p node)
                    (unless (rt-writer-standard-p node)
                      (push node (car tracker))))
                   ((rt-sender-p node)
                    (push node (car tracker)))
                   ((rt-receiver-p node)
                    (push node (car tracker)))
                   ((rt-actor-handle-p node)
                    (push node (car tracker)))
                   ((rt-record-p node)
                    (dolist (slot (rt-record-slots node))
                      (walk slot)))
                   ((rt-constructor-p node)
                    (dolist (slot (rt-constructor-slots node))
                      (walk slot)))
                   ((rt-array-p node)
                    (loop for elem across (rt-array-elements node)
                          do (walk elem)))))))
      (walk value))))

(defun test-release-tracked-resource (resource)
  (cond
    ((rt-reader-p resource)
     (when (and (not (rt-reader-standard-p resource))
                (not (rt-reader-closed resource)))
       (ignore-errors (close (rt-reader-stream resource)))
       (setf (rt-reader-closed resource) t)))
    ((rt-writer-p resource)
     (when (and (not (rt-writer-standard-p resource))
                (not (rt-writer-closed resource)))
       (ignore-errors (finish-output (rt-writer-stream resource)))
       (ignore-errors (close (rt-writer-stream resource)))
       (setf (rt-writer-closed resource) t)))
    ((rt-sender-p resource)
     (let ((channel (rt-sender-channel resource)))
       (runtime-channel-close-tx channel nil)
       (setf (rt-channel-waiting-senders channel) nil
             (rt-channel-waiting-receivers channel) nil
             (rt-channel-buffer channel) nil)))
    ((rt-receiver-p resource)
     (let ((channel (rt-receiver-channel resource)))
       (runtime-channel-close-rx channel nil)
       (setf (rt-channel-waiting-senders channel) nil
             (rt-channel-waiting-receivers channel) nil
             (rt-channel-buffer channel) nil)))
    ((rt-actor-handle-p resource)
     (let ((actor (rt-actor-handle-actor resource)))
       (setf (rt-actor-state-stopped actor) t
             (rt-actor-state-stopping actor) t
             (rt-actor-state-busy actor) nil
             (rt-actor-state-mailbox actor) nil
             (rt-actor-state-waiting-senders actor) nil
             (rt-actor-state-waiting-joiners actor) nil)))))

(defun test-clear-scheduler (scheduler)
  (let ((queue (runtime-scheduler-ready scheduler)))
    (setf (runtime-queue-head queue) nil
          (runtime-queue-tail queue) nil)))

(defun test-eval-isolated (term erased-program)
  (let* ((session (make-runtime-session))
         (context (new-runtime-context erased-program :session session))
         (scheduler (make-runtime-scheduler :context context))
         (exec (make-runtime-exec :context context
                                  :scheduler scheduler
                                  :current-task nil))
         (base-backend (current-runtime-backend))
         (base-invoke (runtime-backend-invoke-primitive base-backend))
         (proxy (copy-runtime-backend base-backend))
         (tracker (list nil))
         (seen (make-hash-table :test #'eq)))
    (setf (runtime-backend-invoke-primitive proxy)
          (lambda (primitive arguments call-term &optional active-exec)
            (let ((value (funcall base-invoke primitive arguments call-term active-exec)))
              (test-track-primitive-resources
               (rt-primitive-name primitive) value tracker seen)
              value)))
    (let ((*runtime-backend* proxy))
      (unwind-protect
           (handler-case
               (values (eval-erased-term term erased-program nil exec) nil)
             (erasure-error (condition)
               (values nil (erasure-error->diagnostic condition)))
             (runtime-error (condition)
               (values nil (runtime-error->diagnostic condition))))
        (dolist (resource (car tracker))
          (test-release-tracked-resource resource))
        (test-clear-scheduler scheduler)))))

(defun test-join-path (prefix name)
  (if prefix
      (format nil "~{~A~^ > ~}" (append prefix (list name)))
      name))

(defun test-invalid-tree-diagnostic (file-path message &optional value)
  (make-diagnostic
   :phase :runtime
   :code :invalid-test-tree
   :path file-path
   :message message
   :details (when value (list :value value))))

(defun test-constructor-matches-p (node expected-name expected-uid)
  (and (string= (rt-constructor-name node) expected-name)
       (let ((uid (rt-constructor-unique-id node)))
         (or (null uid) (equal uid expected-uid)))))

(defun test-expand-tree (list-value file-path)
  (let ((cases nil))
    (labels ((walk-list (value prefix)
               (multiple-value-bind (elements ok)
                   (rt-list-elements value)
                 (unless ok
                   (return-from test-expand-tree
                     (values nil
                             (test-invalid-tree-diagnostic
                              file-path "expected a List(Test) value" value))))
                 (dolist (element elements)
                   (walk-test element prefix))))
             (walk-test (node prefix)
               (unless (rt-constructor-p node)
                 (return-from test-expand-tree
                   (values nil
                           (test-invalid-tree-diagnostic
                            file-path "expected a std:test:Test constructor" node))))
               (let ((name (rt-constructor-name node))
                     (uid (rt-constructor-unique-id node))
                     (slots (rt-constructor-slots node)))
                 (cond
                   ((and (test-constructor-matches-p
                          node "Suite" "std:test:Test:ctor:Suite")
                         (= 2 (length slots))
                         (rt-string-p (first slots)))
                    (walk-list (second slots)
                               (append prefix (list (rt-string-value (first slots))))))
                   ((and (test-constructor-matches-p
                          node "Group" "std:test:Test:ctor:Group")
                         (= 1 (length slots)))
                    (walk-list (first slots) prefix))
                   ((and (test-constructor-matches-p
                          node "PureCase" "std:test:Test:ctor:PureCase")
                         (= 2 (length slots))
                         (rt-string-p (first slots)))
                    (push (list :kind :pure
                                :path (test-join-path prefix (rt-string-value (first slots)))
                                :closure (second slots))
                          cases))
                   ((and (test-constructor-matches-p
                          node "IOCase" "std:test:Test:ctor:IOCase")
                         (= 2 (length slots))
                         (rt-string-p (first slots)))
                    (push (list :kind :io
                                :path (test-join-path prefix (rt-string-value (first slots)))
                                :closure (second slots))
                          cases))
                   ((and (test-constructor-matches-p
                          node "Skipped" "std:test:Test:ctor:Skipped")
                         (= 1 (length slots))
                         (rt-string-p (first slots)))
                    (push (list :kind :skip
                                :path (test-join-path prefix (rt-string-value (first slots))))
                          cases))
                   (t
                    (return-from test-expand-tree
                      (values nil
                              (test-invalid-tree-diagnostic
                               file-path
                               (format nil "unexpected Test constructor ~S (~S)"
                                       name uid)
                               node))))))))
      (walk-list list-value nil))
    (values (nreverse cases) nil)))

(defun test-decode-result (value file-path)
  (unless (rt-constructor-p value)
    (return-from test-decode-result
      (values nil nil
              (make-diagnostic
               :phase :runtime
               :code :invalid-test-result
               :path file-path
               :message "expected a std:test:TestResult constructor"))))
  (let ((name (rt-constructor-name value))
        (uid (rt-constructor-unique-id value))
        (slots (rt-constructor-slots value)))
    (cond
      ((and (test-constructor-matches-p
             value "Pass" "std:test:TestResult:ctor:Pass")
            (null slots))
       (values :pass nil nil))
      ((and (test-constructor-matches-p
             value "Fail" "std:test:TestResult:ctor:Fail")
            (= 1 (length slots)))
       (handler-case
           (values :fail (oracle-string-list-values (first slots) nil) nil)
         (runtime-error (condition)
           (values nil nil (runtime-error->diagnostic condition)))))
      (t
       (values nil nil
               (make-diagnostic
                :phase :runtime
                :code :invalid-test-result
                :path file-path
                :message (format nil "unexpected TestResult constructor ~S (~S)"
                                 name uid)))))))

(defun test-split-lines (text)
  (let ((lines nil)
        (start 0)
        (length (length text)))
    (loop for index from 0 below length
          when (char= (char text index) #\Newline)
            do (let ((end (if (and (> index start)
                                   (char= (char text (1- index)) #\Return))
                              (1- index)
                              index)))
                 (push (subseq text start end) lines)
                 (setf start (1+ index))))
    (let ((end (if (and (> length start)
                        (char= (char text (1- length)) #\Return))
                   (1- length)
                   length)))
      (push (subseq text start end) lines))
    (nreverse lines)))

(defun test-write-indented-text (text stream)
  (dolist (line (test-split-lines text))
    (format stream "      ~A~%" line)))

(defun test-write-indented-diagnostic (diagnostic stream)
  (let* ((rendered (with-output-to-string (buffer)
                     (call-with-diagnostic-display-context
                      (lambda ()
                        (write-diagnostic-report diagnostic buffer)))))
         (lines (test-split-lines rendered)))
    (when (and lines (string= "" (car (last lines))))
      (setf lines (butlast lines)))
    (dolist (line lines)
      (format stream "      ~A~%" line))))

(defun test-run-case (test-case erased-program file-path output)
  (let ((kind (getf test-case :kind))
        (path (getf test-case :path)))
    (when (eq kind :skip)
      (format output "SKIP  ~A~%" path)
      (return-from test-run-case :skip))
    (let* ((closure (getf test-case :closure))
           (arguments (if (eq kind :io)
                          (list (make-erased-runtime-value
                                 :value (runtime-make-io-witness)))
                          nil))
           (app (make-erased-app
                 :function (make-erased-runtime-value :value closure)
                 :arguments arguments)))
      (multiple-value-bind (raw-result diagnostic)
          (test-eval-isolated app erased-program)
        (when diagnostic
          (format output "ERROR ~A~%" path)
          (test-write-indented-diagnostic diagnostic output)
          (return-from test-run-case :error))
        (let ((result-value raw-result))
          (when (eq kind :io)
            (unless (and (rt-record-p raw-result)
                         (= 2 (length (rt-record-slots raw-result)))
                         (rt-io-witness-p (second (rt-record-slots raw-result))))
              (format output "ERROR ~A~%" path)
              (test-write-indented-diagnostic
               (make-diagnostic
                :phase :runtime
                :code :invalid-io-token
                :path file-path
                :message "testIO case must return { result: TestResult, io: affine IO }")
               output)
              (return-from test-run-case :error))
            (setf result-value (first (rt-record-slots raw-result))))
          (multiple-value-bind (status messages decode-diag)
              (test-decode-result result-value file-path)
            (cond
              (decode-diag
               (format output "ERROR ~A~%" path)
               (test-write-indented-diagnostic decode-diag output)
               :error)
              ((eq status :pass)
               (format output "PASS  ~A~%" path)
               :pass)
              (t
               (format output "FAIL  ~A~%" path)
               (dolist (message messages)
                 (test-write-indented-text message output))
               :fail))))))))

(defun test-write-file-diagnostics (diagnostics error-output)
  (call-with-diagnostic-display-context
   (lambda ()
     (dolist (diagnostic diagnostics)
       (write-diagnostic-report diagnostic error-output))))
  (finish-output error-output))

(defun test-run-file (file scan-root filter output error-output)
  (let ((passed 0)
        (failed 0)
        (skipped 0)
        (errors 0))
    (multiple-value-bind (root module-name lib-ctx ctx-diag)
        (resolve-test-file-context file scan-root)
      (when ctx-diag
        (unless (diagnostic-path ctx-diag)
          (setf (diagnostic-path ctx-diag) file))
        (test-write-file-diagnostics (list ctx-diag) error-output)
        (return-from test-run-file (values 0 0 0 0 1)))
      (let ((analysis (analyze-project-internal root module-name lib-ctx)))
        (when (analysis-result-diagnostics analysis)
          (test-write-file-diagnostics
           (analysis-result-diagnostics analysis) error-output)
          (return-from test-run-file (values 0 0 0 0 1)))
        (let ((checked (analysis-result-checked-program analysis))
              (interface (analysis-result-interface analysis))
              (canonical-module (analysis-result-module-name analysis)))
          (multiple-value-bind (declared-type tests-term export-diag)
              (resolve-tests-export checked interface canonical-module file)
            (declare (ignore declared-type))
            (when export-diag
              (test-write-file-diagnostics (list export-diag) error-output)
              (return-from test-run-file (values 0 0 0 0 1)))
            (let ((erased-program nil)
                  (erase-diag nil))
              (multiple-value-bind (module-cache owner-table)
                  (build-module-erased-definition-cache checked)
                (unwind-protect
                     (handler-case
                         (setf erased-program
                               (erase-program checked
                                              :definition-cache module-cache))
                       (erasure-error (condition)
                         (setf erase-diag (erasure-error->diagnostic condition))))
                  (commit-module-erased-definition-cache
                   module-cache owner-table)))
              (when erase-diag
                (unless (diagnostic-path erase-diag)
                  (setf (diagnostic-path erase-diag) file))
                (test-write-file-diagnostics (list erase-diag) error-output)
                (return-from test-run-file (values 0 0 0 0 1)))
              (multiple-value-bind (list-value eval-diag)
                  (test-eval-isolated tests-term erased-program)
                (when eval-diag
                  (unless (diagnostic-path eval-diag)
                    (setf (diagnostic-path eval-diag) file))
                  (test-write-file-diagnostics (list eval-diag) error-output)
                  (return-from test-run-file (values 0 0 0 0 1)))
                (multiple-value-bind (cases tree-diag)
                    (test-expand-tree list-value file)
                  (when tree-diag
                    (test-write-file-diagnostics (list tree-diag) error-output)
                    (return-from test-run-file (values 0 0 0 0 1)))
                  (let ((selected
                          (if filter
                              (remove-if-not
                               (lambda (test-case)
                                 (search filter (getf test-case :path)))
                               cases)
                              cases)))
                    (dolist (test-case selected)
                      (ecase (test-run-case test-case erased-program file output)
                        (:pass (incf passed))
                        (:fail (incf failed))
                        (:skip (incf skipped))
                        (:error (incf errors)))))
                  (values passed failed skipped errors 0))))))))))

(defun run-test-target (target &key filter
                                 (output *standard-output*)
                                 (error-output *error-output*))
  (let ((probe (probe-file target)))
    (unless probe
      (format error-output "path not found: ~A~%" target)
      (finish-output error-output)
      (return-from run-test-target 2))
    (let ((files (discover-test-files target))
          (scan-root (when (uiop:directory-exists-p probe)
                       (truename probe))))
      (unless files
        (format error-output "no *.test.ctm files found: ~A~%" target)
        (finish-output error-output)
        (return-from run-test-target 1))
      (let ((passed 0)
            (failed 0)
            (skipped 0)
            (errors 0)
            (file-errors 0))
        (dolist (file files)
          (multiple-value-bind (p f s e fe)
              (test-run-file file scan-root filter output error-output)
            (incf passed p)
            (incf failed f)
            (incf skipped s)
            (incf errors e)
            (incf file-errors fe)))
        (terpri output)
        (format output "~D passed, ~D failed, ~D skipped~A~%"
                passed failed skipped
                (if (plusp errors)
                    (format nil ", ~D errored" errors)
                    ""))
        (finish-output output)
        (finish-output error-output)
        (if (zerop (+ failed errors file-errors))
            0
            1)))))

(defun run-test-command (arguments &key (output *standard-output*)
                                     (error-output *error-output*))
  (multiple-value-bind (target filter error-message)
      (cli-parse-test-options arguments)
    (when error-message
      (write-line error-message error-output)
      (finish-output error-output)
      (return-from run-test-command 2))
    (run-test-target target
                     :filter filter
                     :output output
                     :error-output error-output)))
