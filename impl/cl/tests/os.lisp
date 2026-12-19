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
  let @ = { io1 = io0 |> os.print(\"Hello World\") } in
  w1 |> os.exit(io1)")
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
  let io1 = os.print(\"direct\")(io0) in
  os.exit(io1)(w1)")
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
          (os-run-world (os-world-exit-source "w1 |> os.exit(io0)")))))
  (is (= 0
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "w1 |> os.exitWithCode(0, io0)")))))
  (is (= 7
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "w1 |> os.exitWithCode(7, io0)")))))
  (is (= 3
         (castam::rt-handle-exit-code
          (os-run-world
           (os-world-exit-source
            "w1 |> os.exitFailure(3, io0)")))))
  (let ((result
          (os-run-world
           (os-world-exit-source
            "w1 |> os.exitFailure(0, io0)"))))
    (is (castam::diagnostic-p result))
    (is (eq :invalid-argument (castam::diagnostic-code result)))))

(test os-foreach-effectful-traversal
  (let* ((source
           "printItem: (Int) -> affine IO -> affine IO = x => io => os.print(show(x))(io)
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let io1 = foreach<List(Int), Int>(printItem, [1, 2, 3])(io0) in
  os.exit(io1)(w1)")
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
  let @ = { io1 = io0 |> os.print(\"from builtins\") } in
  w1 |> os.exit(io1)")
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 0 (castam::rt-handle-exit-code result)))
    (is (equal "from builtins" output))))
