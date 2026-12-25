(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun test-runner-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-test-runner-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun test-runner-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun test-runner-run-cli (arguments)
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (values (castam:run-cli arguments
                            :output output
                            :error-output error-output)
            (get-output-stream-string output)
            (get-output-stream-string error-output))))

(defun test-runner-run-target (target &key filter)
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (values (castam::run-test-target target
                                     :filter filter
                                     :output output
                                     :error-output error-output)
            (get-output-stream-string output)
            (get-output-stream-string error-output))))

(defun test-runner-read-file (path)
  (with-open-file (input path
                         :direction :input
                         :external-format :utf-8)
    (with-output-to-string (out)
      (loop for ch = (read-char input nil nil)
            while ch
            do (write-char ch out)))))

(test test-runner-pure-and-table-driven
  (let ((root (test-runner-temp-directory)))
    (unwind-protect
         (progn
           (test-runner-write-file
            root "project.ctm"
            "export { name = \"demo\", root = \".\" }")
           (test-runner-write-file
            root ".hidden/ignored.test.ctm"
            "import(\"std:test\")
tests: List(Test) = [test(\"hidden\", () => fail(\"should skip dir\"))]
export { tests }")
           (test-runner-write-file
            root "dist/ignored.test.ctm"
            "import(\"std:test\")
tests: List(Test) = [test(\"dist\", () => fail(\"should skip dir\"))]
export { tests }")
           (test-runner-write-file
            root "node_modules/ignored.test.ctm"
            "import(\"std:test\")
tests: List(Test) = [test(\"nm\", () => fail(\"should skip dir\"))]
export { tests }")
           (test-runner-write-file
            root "_build/ignored.test.ctm"
            "import(\"std:test\")
tests: List(Test) = [test(\"build\", () => fail(\"should skip dir\"))]
export { tests }")
           (let ((alpha (test-runner-write-file
                         root "tests/alpha.test.ctm"
                         "import(\"std:test\")
encode: Int -> String = n => if eq(n, 1) then \"I\" else \"??\"
tests: List(Test) = [
  suite(\"roman\", [
    testEach(\"encode\", [1, 2], n => expectEq(encode(n), \"I\")),
    skip(\"large numbers\", () => fail(\"not run\"))
  ])
]
export { tests }"))
                 (beta (test-runner-write-file
                        root "tests/beta.test.ctm"
                        "import(\"std:test\")
tests: List(Test) = [
  test(\"beta passes\", () => expectTrue(True))
]
export { tests }")))
             (let ((discovered (castam::discover-test-files (namestring root))))
               (is (equal (list (namestring (truename alpha))
                                (namestring (truename beta)))
                          discovered)))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-target (namestring root))
               (is (= 1 code))
               (is (equal "" error-output))
               (is (search "PASS  roman > encode [1]" output))
               (is (search "FAIL  roman > encode [2]" output))
               (is (search (format nil "      expected: \"I\"~%      actual:   \"??\"")
                           output))
               (is (search "SKIP  roman > large numbers" output))
               (is (search "PASS  beta passes" output))
               (is (search (format nil "~%2 passed, 1 failed, 1 skipped~%") output)))
             (test-runner-write-file
              root "tests/alpha.test.ctm"
              "import(\"std:test\")
tests: List(Test) = [
  suite(\"roman\", [
    testEach(\"encode\", [1, 2], n => expectTrue(n > 0)),
    skip(\"large numbers\", () => fail(\"not run\"))
  ])
]
export { tests }")
             (multiple-value-bind (code output error-output)
                 (test-runner-run-target (namestring root))
               (is (= 0 code))
               (is (equal "" error-output))
               (is (search "PASS  roman > encode [1]" output))
               (is (search "PASS  roman > encode [2]" output))
               (is (search "SKIP  roman > large numbers" output))
               (is (search "PASS  beta passes" output))
               (is (search (format nil "~%3 passed, 0 failed, 1 skipped~%") output)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test test-runner-single-file-and-filter
  (let ((root (test-runner-temp-directory)))
    (unwind-protect
         (progn
           (test-runner-write-file
            root "project.ctm"
            "export { name = \"calc\", root = \".\" }")
           (test-runner-write-file
            root "src/math.ctm"
            "double: Int -> Int = x => x * 2
export { double }")
           (let ((file-a (test-runner-write-file
                          root "tests/a.test.ctm"
                          "import(\"std:test\")
import(\"src/math\")
tests: List(Test) = [
  suite(\"math\", [
    test(\"alpha double\", () => expectEq(double(2), 4)),
    test(\"other\", () => fail(\"should not run when filtered\"))
  ])
]
export { tests }")))
             (test-runner-write-file
              root "tests/b.test.ctm"
              "import(\"std:test\")
tests: List(Test) = [
  test(\"beta only\", () => fail(\"should not run for single file\"))
]
export { tests }")
             (multiple-value-bind (code output error-output)
                 (test-runner-run-target (namestring file-a) :filter "alpha")
               (is (= 0 code))
               (is (equal "" error-output))
               (is (search "PASS  math > alpha double" output))
               (is (null (search "other" output)))
               (is (null (search "beta only" output)))
               (is (search (format nil "~%1 passed, 0 failed, 0 skipped~%") output)))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-cli
                  (list "test" (namestring file-a) "--filter" "no-such-case"))
               (is (= 0 code))
               (is (equal "" error-output))
               (is (search (format nil "0 passed, 0 failed, 0 skipped~%") output)))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-cli
                  (list "test" (namestring root) "--filter" "alpha"))
               (is (= 0 code))
               (is (equal "" error-output))
               (is (search "PASS  math > alpha double" output))
               (is (null (search "beta only" output)))
               (is (search (format nil "~%1 passed, 0 failed, 0 skipped~%") output)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test test-runner-isolates-pure-and-io-runtime-errors
  (let ((root (test-runner-temp-directory)))
    (unwind-protect
         (let* ((data-path (namestring (merge-pathnames "io-data.txt" root)))
                (leak-path (namestring (merge-pathnames "leaked.txt" root)))
                (file (test-runner-write-file
                       root "errors.test.ctm"
                       (format nil "import(\"std:test\")
boom: Int -> Int = x => x / 0
tests: List(Test) = [
  test(\"pure crash\", () => expectEq(boom(1), 1)),
  test(\"pure after crash\", () => expectEq(1 + 1, 2)),
  testIO(\"io write and read\", io0 =>
    let @{ wres = result, io1 = io } = os.writeFile(~S, \"hello io\", io0) in
    wres |> (
      (@Err(_)) => { result = fail(\"write failed\"), io = io1 }
      <| (@Ok(_)) =>
        let @{ rres = result, io2 = io } = os.readFile(~S, io1) in
        rres |> (
          (@Err(_)) => { result = fail(\"read failed\"), io = io2 }
          <| (@Ok(text)) => { result = expectEq(text, \"hello io\"), io = io2 }
        )
    )
  ),
  testIO(\"io channel deadlock\", io0 =>
    let @{ wopen = result, io1 = io } = os.openWrite(~S, io0) in
    wopen |> (
      (@OpenWriterFailed(_)) => { result = fail(\"open failed\"), io = io1 }
      <| (@OpenedWriter(w)) =>
        let @{ _ = result, w2 = writer, io2 = io } = os.writer.writeString(w, \"flushed\", io1) in
        let @{ tx = tx, rx = rx, io3 = io } = channel<Int>(1, io2) in
        let @{ recv = result, io4 = io } = channelRecv<Int>(rx, io3) in
        recv |> (
          (@Msg(v)) => { result = expectEq(v, 1), io = io4 }
          <| (@Closed) => { result = fail(\"closed\"), io = io4 }
        )
    )
  ),
  testIO(\"io after deadlock\", io0 =>
    let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(1, io0) in
    let @{ sres = result, io2 = io } = channelSend<Int>(tx, 7, io1) in
    sres |> (
      (@Closed) => { result = fail(\"send closed\"), io = io2 }
      <| (@Sent) =>
        let @{ rres = result, io3 = io } = channelRecv<Int>(rx, io2) in
        rres |> (
          (@Closed) => { result = fail(\"recv closed\"), io = io3 }
          <| (@Msg(v)) => { result = expectEq(v, 7), io = io3 }
        )
    )
  )
]
export { tests }"
                               data-path data-path leak-path))))
           (multiple-value-bind (code output error-output)
               (test-runner-run-target (namestring file))
             (is (= 1 code))
             (is (equal "" error-output))
             (is (search "ERROR pure crash" output))
             (is (search "division-by-zero" output))
             (is (search "stack trace:" output))
             (is (search "errors.test:boom" output))
             (is (search "PASS  pure after crash" output))
             (is (search "PASS  io write and read" output))
             (is (search "ERROR io channel deadlock" output))
             (is (search "scheduler-deadlock" output))
             (is (search "PASS  io after deadlock" output))
             (is (search (format nil "~%3 passed, 0 failed, 0 skipped, 2 errored~%")
                         output))
             (is (probe-file leak-path))
             (is (equal "flushed" (test-runner-read-file leak-path)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test test-runner-file-level-and-cli-errors
  (let ((root (test-runner-temp-directory)))
    (unwind-protect
         (progn
           (let ((type-err (test-runner-write-file
                            root "type_err.test.ctm"
                            "import(\"std:test\")
tests: List(Test) = [test(\"bad\", () => 1)]
export { tests }"))
                 (no-export (test-runner-write-file
                             root "no_export.test.ctm"
                             "import(\"std:test\")
tests: List(Test) = []"))
                 (other-export (test-runner-write-file
                                root "other_export.test.ctm"
                                "import(\"std:test\")
helper: Int = 1
export { helper }"))
                 (wrong-type (test-runner-write-file
                              root "wrong_type.test.ctm"
                              "import(\"std:test\")
tests: Int = 1
export { tests }"))
                 (no-std-test (test-runner-write-file
                               root "no_std_test.test.ctm"
                               "Test = choice { Dummy }
tests: List(Test) = []
export { tests }"))
                 (top-crash (test-runner-write-file
                             root "top_crash.test.ctm"
                             "import(\"std:test\")
tests: List(Test) = if eq(1 / 0, 0) then [] else []
export { tests }"))
                 (empty-dir (merge-pathnames "empty/" root)))
             (ensure-directories-exist empty-dir)
             (dolist (file (list type-err no-export other-export
                                 wrong-type no-std-test top-crash))
               (multiple-value-bind (code output error-output)
                   (test-runner-run-target (namestring file))
                 (declare (ignore output))
                 (is (= 1 code))
                 (is (plusp (length error-output)))))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-target (namestring top-crash))
               (declare (ignore output))
               (is (= 1 code))
               (is (search "division-by-zero" error-output)))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-target (namestring empty-dir))
               (declare (ignore output))
               (is (= 1 code))
               (is (plusp (length error-output))))
             (multiple-value-bind (target filter err)
                 (castam::cli-parse-test-options '("--bogus"))
               (declare (ignore target filter))
               (is (stringp err)))
             (multiple-value-bind (code output error-output)
                 (test-runner-run-cli '("--help"))
               (declare (ignore error-output))
               (is (= 0 code))
               (is (search "castam test" output)))
             (dolist (bad-args `(("test" "--bogus")
                                 ("test" "--filter")
                                 ("test" ,(namestring root) "extra")
                                 ("test" "/tmp/castam-nonexistent-test-path-xyz")))
               (multiple-value-bind (code output error-output)
                   (test-runner-run-cli bad-args)
                 (declare (ignore output))
                 (is (= 2 code))
                 (is (plusp (length error-output)))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
