(in-package #:castam-tests)

(defun os-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-os-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun os-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun os-run-world (source)
  (castam:run-source source))

(defun os-run-project-with-output (source)
  (let ((root (os-temp-directory)))
    (unwind-protect
         (progn
           (os-write-file root "main.ctm" source)
           (let* ((result nil)
                  (output
                    (with-output-to-string (stream)
                      (let ((*standard-output* stream))
                        (setf result (castam:run-project root))))))
             (values result output)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun os-world-exit-source (exit-expression)
  (format nil
          "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 @ world, io0 @ io, _ = args } = os.start(w0) in
  ~A"
          exit-expression))

(test os-curried-pipe-and-exit
  (let* ((source
           "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, args } = os.start(w0) in
  let io1 = os.print(io0, \"Hello World\") in
  os.exit(w1, io1)")
         (result nil)
         (output
           (with-output-to-string (stream)
             (let ((*standard-output* stream))
               (setf result (os-run-world source))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal "Hello World" output))
    (is (castam::checked-program-p (castam:check-source source))))
  (let* ((source
           "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, _ = args } = os.start(w0) in
  let io1 = os.print(io0, \"direct\") in
  os.exit(w1, io1)")
         (result nil)
         (output
           (with-output-to-string (stream)
             (let ((*standard-output* stream))
               (setf result (os-run-world source))))))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal "direct" output))))

(test os-exit-with-code-and-exit-failure
  (is (= 0
         (castam::rt-handle-exit-code
          (os-run-world (os-world-exit-source "os.exit(w1, io0)")))))
  (is (= 0
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "os.exitWithCode(w1, 0, io0)")))))
  (is (= 7
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "os.exitWithCode(w1, 7, io0)")))))
  (is (= 3
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "os.exitFailure(w1, 3, io0)")))))
  (is (= 255
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "os.exitWithCode(w1, 255, io0)")))))
  (is (= 255
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "os.exitFailure(w1, 255, io0)")))))
  (dolist (source '("os.exitFailure(w1, 0, io0)"
                    "os.exitFailure(w1, -1, io0)"
                    "os.exitFailure(w1, 256, io0)"
                    "os.exitWithCode(w1, -1, io0)"
                    "os.exitWithCode(w1, 256, io0)"))
    (let ((result (os-run-world (os-world-exit-source source))))
      (is (castam::diagnostic-p result))
      (is (eq :invalid-argument (castam::diagnostic-code result))))))

(test os-foreach-effectful-traversal
  (let* ((source
           "printItem: (Int, affine IO) -> affine IO = (x, io) => os.print(io, show(x))
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let io1 = foreach<List(Int), Int>([1, 2, 3], printItem, io0) in
  os.exit(w1, io1)")
         (result nil)
         (output
           (with-output-to-string (stream)
             (let ((*standard-output* stream))
               (setf result (os-run-world source))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal "123" output))))

(test os-world-alias-and-builtin-access
  (multiple-value-bind (result output)
      (os-run-project-with-output
       "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, args } = os.start(w0) in
  let io1 = os.print(io0, \"from builtins\") in
  os.exit(w1, io1)")
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal "from builtins" output))))

(defun os-apply-primitive (name &rest arguments)
  (castam::apply-oracle-primitive
   (castam::lookup-oracle-primitive name) arguments nil))

(defun os-rt-string (value)
  (castam::make-rt-string :value value))

(defun os-constructor-name (value)
  (and (castam::rt-constructor-p value)
       (castam::rt-constructor-name value)))

(defun os-result-argument (result)
  (when (castam::rt-constructor-p result)
    (first (castam::rt-constructor-slots result))))

(defun os-record-result (record)
  (first (castam::rt-record-slots record)))

(defun os-assert-ok (result)
  (is (equal "Ok" (os-constructor-name result)))
  (os-result-argument result))

(defun os-assert-err (result)
  (is (equal "Err" (os-constructor-name result)))
  (os-result-argument result))

(test os-stream-api-typecheck
  (is (castam::checked-program-p
       (castam:check-source
        "useStreams: affine IO -> affine IO
useStreams = io =>
  let @{ w = writer, io1 = io } = os.stdout(io) in
  let @{ w1 = writer, io2 = io } = os.writer.writeString(w, \"x\", io1) in
  let @{ io3 = io } = os.writer.close(w1, io2) in
  io3")))
  (is (castam::checked-program-p
       (castam:check-source
        "useDoWriter: (affine Writer, affine IO) -> affine IO
useDoWriter = (writer, io) =>
  do (io, writer) {
    let! _ = os.writer.writeString(writer, \"a\", io) in
    let! _ = os.writer.writeLine(writer, \"b\", io) in
    let! _ = os.writer.flush(writer, io) in
    let! _ = os.writer.close(writer, io) in
    os.print(io, \"done\")
  }")))
  (is (castam::checked-program-p
       (castam:check-source
        "useDoReader: (affine Reader, affine IO) -> affine IO
useDoReader = (reader, io) =>
  do (io, reader) {
    let! _ = os.reader.readLine(reader, io) in
    let! _ = os.reader.readAll(reader, io) in
    let! _ = os.reader.readAllLines(reader, io) in
    let! _ = os.reader.close(reader, io) in
    os.print(io, \"done\")
  }"))))

(test os-file-convenience-and-system-oracles
  (let* ((root (os-temp-directory))
         (file (merge-pathnames "data.txt" root))
         (path (namestring file))
         (missing (namestring (merge-pathnames "missing.txt" root)))
         (io (castam::make-rt-io-witness)))
    (unwind-protect
         (progn
           (let* ((record (os-apply-primitive
                           "std:osWriteFile"
                           io
                           (os-rt-string path)
                           (os-rt-string "alpha\n")))
                  (result (os-record-result record))
                  (slots (castam::rt-record-slots record)))
             (is (= 2 (length slots)))
             (is (castam::rt-io-witness-p (second slots)))
             (os-assert-ok result))
           (is (equal "alpha\n" (uiop:read-file-string file)))
           (let* ((record (os-apply-primitive
                           "std:osAppendFile"
                           io
                           (os-rt-string path)
                           (os-rt-string "beta\n")))
                  (result (os-record-result record)))
             (os-assert-ok result))
           (is (equal "alpha\nbeta\n" (uiop:read-file-string file)))
           (let* ((record (os-apply-primitive
                           "std:osReadFile"
                           io
                           (os-rt-string path)))
                  (result (os-record-result record))
                  (value (os-assert-ok result)))
             (is (castam::rt-string-p value))
             (is (equal "alpha\nbeta\n" (castam::rt-string-value value))))
           (let* ((record (os-apply-primitive
                           "std:osExists"
                           io
                           (os-rt-string path)))
                  (result (os-record-result record))
                  (value (os-assert-ok result)))
             (is (equal "True" (os-constructor-name value))))
           (let* ((record (os-apply-primitive
                           "std:osExists"
                           io
                           (os-rt-string missing)))
                  (result (os-record-result record))
                  (value (os-assert-ok result)))
             (is (equal "False" (os-constructor-name value))))
           (let* ((record (os-apply-primitive
                           "std:osListDir"
                           io
                           (os-rt-string (namestring root))))
                  (result (os-record-result record))
                  (value (os-assert-ok result)))
             (multiple-value-bind (entries ok)
                 (castam::rt-list-elements value)
               (is (not (null ok)))
               (is (member "data.txt"
                           (mapcar #'castam::rt-string-value entries)
                           :test #'string=))))
           (let* ((record (os-apply-primitive
                           "std:osGetEnv"
                           io
                           (os-rt-string "CASTAM_TEST_UNSET_ENV")))
                  (result (os-record-result record)))
             (is (equal "None" (os-constructor-name result))))
           (when (uiop:getenv "HOME")
             (let* ((record (os-apply-primitive
                             "std:osGetEnv"
                             io
                             (os-rt-string "HOME")))
                    (result (os-record-result record))
                    (value (os-result-argument result)))
               (is (equal "Some" (os-constructor-name result)))
               (is (equal (uiop:getenv "HOME")
                          (castam::rt-string-value value)))))
           (let* ((record (os-apply-primitive
                           "std:osCurrentTimeMillis"
                           io))
                  (slots (castam::rt-record-slots record)))
             (is (= 2 (length slots)))
             (is (castam::rt-integer-p (first slots)))
             (is (plusp (castam::rt-integer-value (first slots))))
             (is (castam::rt-io-witness-p (second slots))))
           (let ((error-output nil))
             (setf error-output (with-output-to-string (stream)
                                  (let ((*error-output* stream))
                                    (os-apply-primitive
                                     "std:osPrintErr"
                                     io
                                     (os-rt-string "stderr")))))
             (is (equal "stderr" error-output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test os-reader-writer-and-open-errors
  (let* ((root (os-temp-directory))
         (file (merge-pathnames "stream.txt" root))
         (path (namestring file))
         (missing (namestring (merge-pathnames "missing.txt" root)))
         (io (castam::make-rt-io-witness)))
    (unwind-protect
         (progn
           (let* ((record (os-apply-primitive
                           "std:osOpenWrite"
                           io
                           (os-rt-string path)))
                  (open-result (os-record-result record))
                  (writer (os-result-argument open-result)))
             (is (equal "OpenedWriter" (os-constructor-name open-result)))
             (is (castam::rt-writer-p writer))
             (let* ((record (os-apply-primitive
                             "std:writerWriteString"
                             writer (os-rt-string "one") io))
                    (slots (castam::rt-record-slots record))
                    (result (first slots))
                    (writer2 (second slots)))
               (is (= 3 (length slots)))
               (os-assert-ok result)
               (is (castam::rt-writer-p writer2))
               (setf writer writer2))
             (let* ((record (os-apply-primitive
                             "std:writerWriteLine"
                             writer (os-rt-string "") io))
                    (result (os-record-result record))
                    (writer2 (second (castam::rt-record-slots record))))
               (os-assert-ok result)
               (setf writer writer2))
             (let* ((record (os-apply-primitive
                             "std:writerWriteLine"
                             writer (os-rt-string "two") io))
                    (result (os-record-result record))
                    (writer2 (second (castam::rt-record-slots record))))
               (os-assert-ok result)
               (setf writer writer2))
             (let* ((record (os-apply-primitive
                             "std:writerFlush"
                             writer io))
                    (result (os-record-result record))
                    (writer2 (second (castam::rt-record-slots record))))
               (os-assert-ok result)
               (setf writer writer2))
             (let* ((record (os-apply-primitive
                             "std:writerClose"
                             writer io))
                    (slots (castam::rt-record-slots record))
                    (result (first slots)))
               (is (= 2 (length slots)))
               (os-assert-ok result)))
           (is (equal (format nil "one~%two~%")
                      (uiop:read-file-string file)))
           (let* ((record (os-apply-primitive
                           "std:osOpenRead"
                           io
                           (os-rt-string path)))
                  (open-result (os-record-result record))
                  (reader (os-result-argument open-result)))
             (is (equal "OpenedReader" (os-constructor-name open-result)))
             (is (castam::rt-reader-p reader))
             (flet ((read-line-next (reader)
                      (let* ((record (os-apply-primitive
                                      "std:readerReadLine"
                                      reader io))
                             (slots (castam::rt-record-slots record)))
                        (values (first slots)
                                (second slots)))))
               (multiple-value-bind (result reader2)
                   (read-line-next reader)
                 (is (equal "Line" (os-constructor-name result)))
                 (is (equal "one"
                            (castam::rt-string-value
                             (first (castam::rt-constructor-slots result)))))
                 (setf reader reader2)
                 (multiple-value-bind (result reader3)
                     (read-line-next reader)
                   (is (equal "Line" (os-constructor-name result)))
                   (is (equal "two"
                              (castam::rt-string-value
                               (first (castam::rt-constructor-slots result)))))
                   (setf reader reader3)))
               (multiple-value-bind (result reader4)
                   (read-line-next reader)
                 (is (equal "Eof" (os-constructor-name result)))
                 (is (null (castam::rt-constructor-slots result)))
                 (setf reader reader4))
               (let* ((record (os-apply-primitive
                               "std:readerReadAll"
                               reader io))
                      (result (os-record-result record))
                      (reader2 (second (castam::rt-record-slots record)))
                      (value (os-assert-ok result)))
                 (is (equal "" (castam::rt-string-value value)))
                 (setf reader reader2))
               (let* ((record (os-apply-primitive
                               "std:readerClose"
                               reader io))
                      (slots (castam::rt-record-slots record)))
                 (is (= 2 (length slots)))
                 (os-assert-ok (first slots)))))
           (let* ((record (os-apply-primitive
                           "std:osOpenRead"
                           io
                           (os-rt-string missing)))
                  (open-result (os-record-result record))
                  (error-value (os-result-argument open-result)))
             (is (equal "OpenReaderFailed" (os-constructor-name open-result)))
             (is (equal "NotFound" (os-constructor-name error-value))))
           (let* ((record (os-apply-primitive
                           "std:osOpenRead"
                           io
                           (os-rt-string "")))
                  (open-result (os-record-result record))
                  (error-value (os-result-argument open-result)))
             (is (equal "OpenReaderFailed" (os-constructor-name open-result)))
             (is (equal "InvalidPath" (os-constructor-name error-value)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test os-standard-streams
  (let* ((io (castam::make-rt-io-witness))
         (output (make-string-output-stream))
         (error-output (make-string-output-stream))
         (input (make-string-input-stream (format nil "stdin~%")))
         (stdout-write nil)
         (stdout-close nil)
         (stderr-write nil)
         (stderr-close nil)
         (stdin-first nil)
         (stdin-close nil)
         (stdin-second nil))
    (let ((*standard-output* output)
          (*error-output* error-output)
          (*standard-input* input))
      (let* ((record (os-apply-primitive "std:osStdout" io))
             (writer (first (castam::rt-record-slots record))))
        (setf stdout-write
              (os-apply-primitive
               "std:writerWriteString"
               writer (os-rt-string "out") io))
        (setf stdout-close
              (os-apply-primitive
               "std:writerClose"
               (second (castam::rt-record-slots stdout-write))
               io))
        (write-string "!" *standard-output*))
      (let* ((record (os-apply-primitive "std:osStderr" io))
             (writer (first (castam::rt-record-slots record))))
        (setf stderr-write
              (os-apply-primitive
               "std:writerWriteLine"
               writer (os-rt-string "err") io))
        (setf stderr-close
              (os-apply-primitive
               "std:writerClose"
               (second (castam::rt-record-slots stderr-write))
               io)))
      (os-apply-primitive
       "std:osPrintErr" io (os-rt-string "!"))
      (let* ((record (os-apply-primitive "std:osStdin" io))
             (reader (first (castam::rt-record-slots record))))
        (setf stdin-first
              (os-apply-primitive
               "std:readerReadLine" reader io))
        (setf stdin-close
              (os-apply-primitive
               "std:readerClose" reader io)))
      (let* ((record (os-apply-primitive "std:osStdin" io))
             (reader (first (castam::rt-record-slots record))))
        (setf stdin-second
              (os-apply-primitive
               "std:readerReadLine" reader io))))
    (is (equal "out!" (get-output-stream-string output)))
    (os-assert-ok (os-record-result stdout-write))
    (os-assert-ok (os-record-result stdout-close))
    (is (equal (format nil "err~%!")
               (get-output-stream-string error-output)))
    (os-assert-ok (os-record-result stderr-write))
    (os-assert-ok (os-record-result stderr-close))
    (let ((result (os-record-result stdin-first)))
      (is (equal "Line" (os-constructor-name result)))
      (is (equal "stdin"
                 (castam::rt-string-value
                  (first (castam::rt-constructor-slots result))))))
    (os-assert-ok (os-record-result stdin-close))
    (is (equal "Eof"
               (os-constructor-name (os-record-result stdin-second))))))

(test os-do-block-token-threading
  (let* ((root (os-temp-directory))
         (path (namestring (merge-pathnames "do-file.txt" root)))
         (source
           (format nil
                   "render: Result(String, IOError) -> String = r =>
  r |> (
    (@Ok(s)) => s
    <| (@Err(_)) => \"err\"
  )

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 @ world, io, _ = args } = os.start(w0) in
  do (io, w1) {
    let! _ = os.writeFile(io, ~S, \"hello\") in
    let! content = os.readFile(io, ~S) in
    let! _ = os.print(io, render(content)) in
    let! _ = os.print(io, \" done\") in
    os.exit(w1, io)
  }"
                   path path))
         (result nil)
         (output
           (with-output-to-string (stream)
             (let ((*standard-output* stream))
               (setf result (os-run-world source))))))
    (unwind-protect
         (progn
           (is (castam::rt-handle-p result))
           (is (eq :done (castam::rt-handle-state result)))
           (is (= 0 (castam::rt-handle-exit-code result)))
           (is (equal "hello done" output)))
      (uiop:delete-directory-tree root :validate t
                                  :if-does-not-exist :ignore))))

(test os-do-refutable-let-bang
  (let ((source
          "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! @Line(text) = os.readLine(io) else! (
      (@Eof) => os.exit(world, io)
      <| (@Failed(_)) => os.exit(world, io)
    ) in
    let! _ = os.print(io, text) in
    os.exit(world, io)
  }"))
    (let* ((result nil)
           (output
             (with-output-to-string (stream)
               (with-input-from-string (input (format nil "hello~%"))
                 (let ((*standard-input* input)
                       (*standard-output* stream))
                   (setf result (os-run-world source)))))))
      (is (castam::rt-handle-p result))
      (is (eq :done (castam::rt-handle-state result)))
      (is (= 0 (castam::rt-handle-exit-code result)))
      (is (equal "hello" output)))
    (let* ((result nil)
           (output
             (with-output-to-string (stream)
               (with-input-from-string (input "")
                 (let ((*standard-input* input)
                       (*standard-output* stream))
                   (setf result (os-run-world source)))))))
      (is (castam::rt-handle-p result))
      (is (eq :done (castam::rt-handle-state result)))
      (is (= 0 (castam::rt-handle-exit-code result)))
      (is (equal "" output)))))

(test os-explicit-do-rejects-implicit-arg-injection-and-rebinds-tokens
  (let ((diag (castam:check-source
               "main: affine IO -> affine IO
main = io =>
  do (io) {
    let! _ = os.println(\"hi\") in
    io
  }")))
    (is (castam::diagnostic-p diag))
    (is (eq :arity-mismatch (castam::diagnostic-code diag))))
  (let* ((source
           "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! _ = os.println(io, \"hi\") in
    os.exit(world, io)
  }")
         (result nil)
         (output
           (with-output-to-string (stream)
             (let ((*standard-output* stream))
               (setf result (os-run-world source))))))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal (format nil "hi~%") output)))
  (let ((root (os-temp-directory)))
    (unwind-protect
         (let* ((path (namestring (merge-pathnames "explicit.txt" root)))
                (source
                  (format nil
                          "writeLines: (affine Writer, affine IO) ->
  { result: Result(Unit, IOError), io: affine IO }
writeLines = (writer, io) =>
  do (io, writer) {
    let! _ = os.writer.writeLine(writer, \"a\", io) in
    os.writer.close(writer, io)
  }

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! opened = os.openWrite(io, ~S) in
    opened |> (
      (@OpenWriterFailed(_)) => os.exitFailure(world, 1, io)
      <| (@OpenedWriter(writer)) =>
        let @{ io = io } = writeLines(writer, io) in
        os.exit(world, io)
    )
  }"
                          path))
                (result (os-run-world source)))
           (is (castam::rt-handle-p result))
           (is (eq :done (castam::rt-handle-state result)))
           (is (= 0 (castam::rt-handle-exit-code result)))
           (is (equal (format nil "a~%") (uiop:read-file-string path))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((source
           "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  let @{ tx, rx, io } = channel<Int>(io, 2) in
  do (io, world) {
    let! sent = channelSend<Int>(tx, 1, io) in
    sent |> (
      (@Closed) => os.exitFailure(world, 9, io)
      <| (@Sent(_)) =>
        do (io, world) {
          let! received = channelRecv<Int>(rx, io) in
          received |> (
            (@Closed) => os.exitFailure(world, 8, io)
            <| (@Msg(v, _)) => os.exitFailure(world, v, io)
          )
        }
    )
  }")
         (result (os-run-world source)))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 1 (castam::rt-handle-exit-code result)))))
