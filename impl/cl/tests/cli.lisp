(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun cli-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-cli-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun cli-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun cli-run-command (arguments)
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (values (castam::run-cli arguments
                             :output output
                             :error-output error-output)
            (get-output-stream-string output)
            (get-output-stream-string error-output))))

(test cli-run-and-test
  (let* ((root (cli-temp-directory)))
    (cli-write-file root "main.ctm"
                    "main: () -> Int = () => 42")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "run" (namestring root)))
           (is (= 0 code))
           (is (equal (format nil "42~%") output))
           (is (equal "" error-output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory)))
    (cli-write-file root "main.ctm"
                    "main: () -> Int = () => \"bad\"")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "run" (namestring root)))
           (is (= 1 code))
           (is (equal "" output))
           (is (search "elaborate/type-mismatch" error-output))
           (is (search "type mismatch" error-output))
           (is (search (format nil " |~Cmain: () -> Int = () => \"bad\"~%"
                               #\Tab)
                       error-output))
           (is (search (format nil "  expected: Int~%  actual:   String~%")
                       error-output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory)))
    (cli-write-file root "main.ctm"
                    "main: () -> Int = () => 7")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "check" (namestring root)))
           (is (= 0 code))
           (is (equal (format nil "ok~%") output))
           (is (equal "" error-output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (multiple-value-bind (code output)
      (cli-run-command (list "--help"))
    (is (= 0 code))
    (is (search "Usage:" output))))

(test cli-format-command
  (let* ((root (cli-temp-directory))
         (main (cli-write-file root "main.ctm"
                              "main: () -> Int = () =>   1"))
         (bad (cli-write-file root "bad.ctm" "x = "))
         (sub (cli-write-file root "sub/lib.ctm" "f = (x) => x+1"))
         (ffi (cli-write-file root "sub/lib.ffi.ctm"
                             "target = \"native\"")))
    (unwind-protect
         (progn
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "fmt" "--check" (namestring main)))
             (is (= 1 code))
             (is (search (namestring main) output))
             (is (equal "" error-output)))
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "fmt" (namestring main)))
             (is (= 0 code))
             (is (equal "" output))
             (is (equal "" error-output)))
           (is (equal (format nil "main: () -> Int = () => 1~%")
                      (castam::cli-read-file-string main)))
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "fmt" "--check" (namestring main)))
             (is (= 0 code))
             (is (equal "" output))
             (is (equal "" error-output)))
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "fmt" (namestring root)))
             (is (= 1 code))
             (is (equal "" output))
             (is (search "parse/parse-error" error-output)))
           (is (equal "x = " (castam::cli-read-file-string bad)))
           (is (equal (format nil "f = x => x + 1~%")
                      (castam::cli-read-file-string sub)))
           (is (equal "target = \"native\""
                      (castam::cli-read-file-string ffi))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test cli-world-entry-output-and-arguments
  (let* ((root (cli-temp-directory)))
    (cli-write-file
     root "main.ctm"
     "showArgs: (List(String), affine IO) -> affine IO
showArgs <- (@Nil, io) => io
          <| (@Cons(s, rest), io) => let @{ io } = os.print(s, io) in showArgs(rest, io)
main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let r = os.start(w0) in
  let io1 = showArgs(r.args, r.io) in
  os.exit(r.world, io1)")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command
              (list "run" (namestring root) "--" "a" "b"))
           (is (= 0 code))
           (is (equal "ab" output))
           (is (equal "" error-output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory)))
    (cli-write-file
     root "main.ctm"
     "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  os.exitFailure(w1, 3, io0)")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "run" (namestring root)))
           (is (= 3 code))
           (is (equal "" output))
           (is (equal "" error-output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test cli-runtime-error-exit-code
  (let* ((root (cli-temp-directory)))
    (cli-write-file root "main.ctm"
                    "main: () -> Int = () => 1 / 0")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "run" (namestring root)))
           (is (= 70 code))
           (is (equal "" output))
           (is (search "runtime/division-by-zero" error-output)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore)))
  (let* ((root (cli-temp-directory)))
    (cli-write-file
     root "main.ctm"
     "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  os.exitWithCode(w1, 256, io0)")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "run" (namestring root)))
           (is (= 70 code))
           (is (equal "" output))
           (is (search "runtime/invalid-argument" error-output)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test cli-export-erased-command
  (let* ((root (cli-temp-directory))
         (out-path (merge-pathnames "out.sexpr" root)))
    (cli-write-file root "main.ctm" "main: () -> Int = () => 42")
    (unwind-protect
         (progn
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "export-erased" (namestring root)))
             (is (= 0 code))
             (is (equal "" error-output))
             (is (search "(:erased-program" output))
             (is (search "(:entry \"main:main\")" output)))
           (multiple-value-bind (code output error-output)
               (cli-run-command (list "export-erased" (namestring root)
                                      "--out" (namestring out-path)))
             (is (= 0 code))
             (is (equal "" output))
             (is (equal "" error-output))
             (let ((file-text (castam::cli-read-file-string out-path)))
               (is (search "(:erased-program" file-text))
               (is (search "(:def \"main:main\"" file-text)))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test cli-export-erased-no-duplicate-primitive-export
  (let* ((root (cli-temp-directory))
         (out-path (merge-pathnames "out.sexp" root)))
    (cli-write-file root "main.ctm"
                    "Str = import(\"std:string\")
main: () -> String = () => Str.trim(\" ok \")")
    (unwind-protect
         (multiple-value-bind (code output error-output)
             (cli-run-command (list "export-erased" (namestring root)
                                    "--out" (namestring out-path)))
           (is (= 0 code))
           (is (equal "" output))
           (is (equal "" error-output))
           (let* ((text (castam::cli-read-file-string out-path))
                  (needle "(:def \"std:primitive:$export\"")
                  (first-pos (search needle text)))
             (is (not (null first-pos)))
             (is (null (search needle text :start2 (1+ first-pos))))))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))
