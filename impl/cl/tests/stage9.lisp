(in-package #:castam-tests)

(defun stage9-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-stage9-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun stage9-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun stage9-format-module (module source &key (import-impl t))
  (let* ((root (stage9-temp-directory))
         (header
           (concatenate 'string
                        (format nil "import(\"~A\")~%" module)
                        (if import-impl
                            (format nil "importImpl \"~A\"~%" module)
                            ""))))
    (stage9-write-file root "main.ctm"
                       (concatenate 'string header source))
    (unwind-protect
         (let ((result (castam:run-project root :module "main")))
           (if (castam::diagnostic-p result)
               (list :diagnostic
                     (castam::diagnostic-code result)
                     (castam::diagnostic-message result))
               (castam::oracle-format-value result)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test stage9-std-set-and-list-core
  (is (equal "S(S(S(Z)))"
             (stage9-format-module
              "std/set"
              "main: () -> Nat = () =>
  let s = fromList<Int>([3, 1, 2, 2, 1]) in
  length(delete<Int>(1, insert<Int>(4, s)))")))
  (is (equal "True"
             (stage9-format-module
              "std/set"
              "main: () -> Bool = () =>
  let s = fromList<Int>([1, 2, 3]) in
  member<Int>(2, intersection<Int>(s, fromList<Int>([2, 3, 5])))")))
  (is (equal "7"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> Int = () =>
  let xs = appendList<Int>([1], [2, 3]) in
  let ys = mapList<Int, Int>((x) => x + 1, reverse<Int>(xs)) in
  foldl<Int, Int>((acc, x) => acc + x, 0, take<Int>(2, ys))")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stage9-std-containers
  (is (equal "42"
             (stage9-format-module
              "std/map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 42, empty<Int, Int>()) in
  let @Some(v) = lookup<Int, Int>(1, m) else 0 in v")))
  (is (equal "20"
             (stage9-format-module
              "std/sequence"
              "main: () -> Int = () =>
  let s = fromList<Int>([10, 20, 30]) in
  let @Some(v) = index<Int>(1, s) else 0 in v")))
  (is (equal "1"
             (stage9-format-module
              "std/queue"
              "main: () -> Int = () =>
  let q = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(q) else 0 in v")))
  (is (equal "2"
             (stage9-format-module
              "std/stack"
              "main: () -> Int = () =>
  let s = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(s) else 0 in v")))
  (is (equal "3"
             (stage9-format-module
              "std/deque"
              "main: () -> Int = () =>
  let d = pushBack<Int>(3, pushFront<Int>(1, empty<Int>())) in
  let @Some(r) = popBack<Int>(d) else 0 in
  r.value")))
  (is (equal "1"
             (stage9-format-module
              "std/heap"
              "main: () -> Int = () =>
  let h = fromList<Int>([3, 1, 2]) in
  let @Some(v) = head<Int>(h) else 0 in v")))
  (is (equal "S(S(Z))"
             (stage9-format-module
              "std/hash-set"
              "main: () -> Nat = () =>
  length(fromList<Int>([1, 2, 2]))")))
  (is (equal "9"
             (stage9-format-module
              "std/hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 9, empty<Int, Int>()) in
  let @Some(v) = lookup<Int, Int>(1, m) else 0 in v")))
  (is (equal "30"
             (stage9-format-module
              "std/zipper"
              "main: () -> Int = () =>
  let z = fromList<Int>(1, [10, 20, 30]) in
  let @Some(z0) = z else 0 in
  let @Some(z1) = right<Int>(z0) else 0 in
  focus<Int>(z1)"))))
