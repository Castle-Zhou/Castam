(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun single-file-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-single-file-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun single-file-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun single-file-diagnostic-code (result)
  (if (castam:diagnostic-p result)
      (castam:diagnostic-code result)
      :ok))

(test single-file-run-main-import-and-export
  (let* ((root (single-file-temp-directory)))
    (unwind-protect
         (progn
           (let ((util (single-file-write-file
                        root "util.ctm"
                        "double: Int -> Int = x => x * 2
export { double }"))
                 (app (single-file-write-file
                       root "app.ctm"
                       "import(\"util\")
main: () -> Int = () => double(21)"))
                 (answer (single-file-write-file
                          root "answer.ctm"
                          "answer: () -> Int = () => 7
export answer"))
                 (entry (single-file-write-file
                         root "entry.ctm"
                         "main: () -> Int = () => 11
export { main }")))
             (declare (ignore util))
             (is (= 42
                    (castam::rt-integer-value
                     (castam:run-file (namestring app)))))
             (is (castam::checked-program-p
                  (castam:check-file (namestring app))))
             (is (= 7
                    (castam::rt-integer-value
                     (castam:run-file (namestring answer)))))
             (is (= 11
                    (castam::rt-integer-value
                     (castam:run-file (namestring entry)
                                      :entry "main"))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test single-file-osworld-and-cli
  (let* ((root (single-file-temp-directory)))
    (unwind-protect
         (let ((hello
                 (single-file-write-file
                  root "hello.ctm"
                  "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, _ = args } = os.start(w0) in
  let @{ io1 = io } = os.print(\"single\", io0) in
  os.exit(w1, io1)")))
           (let ((result nil))
             (let ((output
                     (with-output-to-string (stream)
                       (let ((*standard-output* stream))
                         (setf result
                               (castam:run-file (namestring hello)))))))
               (is (castam::rt-handle-p result))
               (is (eq :done (castam::rt-handle-state result)))
               (is (= 0 (castam::rt-handle-exit-code result)))
               (is (equal "single" output))))
           (let ((output (make-string-output-stream))
                 (error-output (make-string-output-stream)))
             (is (= 0 (castam:run-cli
                       (list "run" (namestring hello))
                       :output output :error-output error-output)))
             (is (equal "single" (get-output-stream-string output)))
             (is (equal "" (get-output-stream-string error-output))))
           (let ((output (make-string-output-stream))
                 (error-output (make-string-output-stream)))
             (is (= 0 (castam:run-cli
                       (list "check" (namestring hello))
                       :output output :error-output error-output)))
             (is (equal (format nil "ok~%")
                        (get-output-stream-string output)))
             (is (equal "" (get-output-stream-string error-output))))
           (let ((output (make-string-output-stream))
                 (error-output (make-string-output-stream)))
             (is (= 2 (castam:run-cli
                       (list "run" (namestring hello) "--module" "other")
                       :output output :error-output error-output)))
             (is (search "--module cannot be used"
                         (get-output-stream-string error-output)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test single-file-project-context-and-entry
  (let* ((root (single-file-temp-directory)))
    (unwind-protect
         (progn
           (single-file-write-file
            root "project.ctm"
            "export { root = \".\", lib = [{ name = \"lib\", path = \"lib\" }], entry = \"run\" }")
           (single-file-write-file
            root "lib/util.ctm"
            "answer: () -> Int = () => 40
export { answer }")
           (single-file-write-file
            root "src/main.ctm"
            "import(\"lib:util\")
run: () -> Int = () => answer() + 2
other: () -> Int = () => 100
export { run, other }")
           (uiop:with-current-directory (root)
             (is (= 42
                    (castam::rt-integer-value
                     (castam:run-file "src/main.ctm"))))
             (is (= 100
                    (castam::rt-integer-value
                     (castam:run-file "src/main.ctm" :entry "other"))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test single-file-errors
  (let* ((root (single-file-temp-directory)))
    (unwind-protect
         (progn
           (let ((missing (merge-pathnames "missing.ctm" root)))
             (is (eq :entry-file-not-found
                     (single-file-diagnostic-code
                      (castam:run-file (namestring missing))))))
           (let ((declaration
                   (single-file-write-file
                    root "math.d.ctm"
                    "sin: (Float) -> Float = oracle")))
             (is (eq :invalid-entry-file
                     (single-file-diagnostic-code
                      (castam:run-file (namestring declaration))))))
           (let ((text (single-file-write-file root "notes.txt" "hello")))
             (is (eq :invalid-entry-file
                     (single-file-diagnostic-code
                      (castam:run-file (namestring text)))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
