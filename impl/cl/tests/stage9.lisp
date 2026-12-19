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

(defun stage9-format-source (source)
  (let ((value (castam:run-source source)))
    (if (castam::diagnostic-p value)
        (list :diagnostic
              (castam::diagnostic-code value)
              (castam::diagnostic-message value))
        (castam::oracle-format-value value))))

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

(test stage9-namespace-export-and-import
  (is (equal "42"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "types.ctm"
                       "PIN = newtype String
PIN {
  answer: Int = 41
}
export { PIN }")
                      (stage9-write-file
                       root "main.ctm"
                       "import(\"types\")
main: () -> Int = () => (answer where PIN) + PIN.answer - 40")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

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

(test stage9-cli-run-and-test
  (let* ((root (stage9-temp-directory)))
    (stage9-write-file root "main.ctm"
                       "main: () -> Int = () => 42")
    (unwind-protect
         (let ((output (make-string-output-stream))
               (error-output (make-string-output-stream)))
           (is (= 0 (castam::run-cli
                     (list "run" (namestring root))
                     :output output :error-output error-output)))
           (is (equal (format nil "42~%")
                      (get-output-stream-string output)))
           (is (equal "" (get-output-stream-string error-output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((root (stage9-temp-directory)))
    (stage9-write-file root "main.ctm"
                       "main: () -> Int = () => \"bad\"")
    (unwind-protect
         (let ((output (make-string-output-stream))
               (error-output (make-string-output-stream)))
           (is (= 1 (castam::run-cli
                     (list "run" (namestring root))
                     :output output :error-output error-output)))
           (let ((diagnostic (get-output-stream-string error-output)))
             (is (search "\"phase\":\"elaborate\"" diagnostic))
             (is (search "\"code\":\"type-mismatch\"" diagnostic))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let* ((root (stage9-temp-directory)))
    (stage9-write-file root "main.ctm"
                       "main: () -> Int = () => 7")
    (unwind-protect
         (let ((output (make-string-output-stream))
               (error-output (make-string-output-stream)))
           (is (= 0 (castam::run-cli
                     (list "test" (namestring root))
                     :output output :error-output error-output)))
           (is (equal (format nil "ok~%")
                      (get-output-stream-string output))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (is (= 0 (castam::run-cli (list "--help")
                             :output output :error-output error-output)))
    (is (search "Usage:" (get-output-stream-string output)))))

(defun stage9-differences (old-source new-source)
  (let ((old-root (stage9-temp-directory))
        (new-root (stage9-temp-directory)))
    (unwind-protect
         (progn
           (stage9-write-file old-root "main.ctm" old-source)
           (stage9-write-file new-root "main.ctm" new-source)
           (castam:compare-project-interfaces old-root new-root :module "main"))
      (uiop:delete-directory-tree old-root :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree new-root :validate t :if-does-not-exist :ignore))))

(test stage9-interface-compatibility
  (is (null (stage9-differences
             "main: () -> Int = () => 1
export main"
             "main: () -> Int = () => 2
export main")))
  (let ((differences
          (stage9-differences
           "main: () -> Int = () => 1
extra: Int = 2
export { main }"
           "main: () -> Int = () => 1
extra: Int = 2
export { main, extra }")))
    (is (= 1 (length differences)))
    (is (eq :export-added (castam:interface-difference-code (first differences))))
    (is (eq :compatible
            (castam:interface-difference-caller-impact (first differences)))))
  (let ((differences
          (stage9-differences
           "main: () -> Int = () => 1
export { main }"
           "main: () -> Bool = () => True
export { main }")))
    (is (find :signature-changed differences
              :key #'castam:interface-difference-code))
    (is (eq :breaking
            (castam:interface-difference-caller-impact
             (find :signature-changed differences
                   :key #'castam:interface-difference-code))))
    (is (eq :breaking
            (castam:interface-difference-implementer-impact
             (find :signature-changed differences
                   :key #'castam:interface-difference-code)))))
  (let ((differences
          (stage9-differences
           "Color = choice { Red }
export { Color }"
           "Color = choice { Red, Blue }
export { Color }")))
    (is (find :constructor-added differences
              :key #'castam:interface-difference-code))
    (is (eq :breaking
            (castam:interface-difference-caller-impact
             (find :constructor-added differences
                   :key #'castam:interface-difference-code)))))
  (let ((differences
          (stage9-differences
           "Iface = interface (A: Type) => { run: (A) -> Int }
export { Iface }"
           "Iface = interface (A: Type) => { run: total ((A) -> Int) }
export { Iface }")))
    (let ((difference
            (find :interface-total-added differences
                  :key #'castam:interface-difference-code)))
      (is (not (null difference)))
      (is (eq :compatible
              (castam:interface-difference-caller-impact difference)))
      (is (eq :breaking
              (castam:interface-difference-implementer-impact difference)))))
  (let ((differences
          (stage9-differences
           "Iface = interface (A: Type) => { run: total ((A) -> Int) }
export { Iface }"
           "Iface = interface (A: Type) => { run: (A) -> Int }
export { Iface }")))
    (let ((difference
            (find :interface-total-removed differences
                  :key #'castam:interface-difference-code)))
      (is (not (null difference)))
      (is (eq :breaking
              (castam:interface-difference-caller-impact difference)))
      (is (eq :compatible
              (castam:interface-difference-implementer-impact difference)))))
  (let ((differences
          (stage9-differences
           "Iface = interface (A: Type) => { run: (A) -> Int }
export { Iface }"
           "Iface = interface (A: Type) => { run: (A) -> Int, stop: (A) -> Bool }
export { Iface }")))
    (let ((difference
            (find :interface-method-added differences
                  :key #'castam:interface-difference-code)))
      (is (not (null difference)))
      (is (eq :compatible
              (castam:interface-difference-caller-impact difference)))
      (is (eq :breaking
              (castam:interface-difference-implementer-impact difference))))))

(test stage9-string-vect-array-and-fin
  (is (equal "\"b\""
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> String = () =>
  let @Some(c) = String.charAt(1, \"abc\") else \"?\" in
  c as String")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "S(S(S(Z)))"
             (stage9-format-module
              "std/set"
              "main: () -> Nat = () => lengthString(\"abc\")"
              :import-impl nil)))
  (is (equal "S(S(S(Z)))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> Nat = () =>
  let ws = String.words(\"a b c\") in
  lengthList<String>(ws)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "20"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "arr: Array(3, Int) = [10, 20, 30]
main: () -> Int = () =>
  let @Some(i) = integerToFin(1, 3) else 0 in
  Array.at(i, arr)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "[1, 2, 3, 4, 5]"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> Array(5, Int) = () =>
  Array.concat<Int, 2, 3>([1, 2], [3, 4, 5])")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "Some(1)"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "v: Vect(3, Int) = [1, 2, 3]
main: () -> Maybe(Int) = () => headVect(v)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "Cons(7, Cons(7, Nil))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> Vect(2, Int) = () =>
  replicate<Int>(2, 7)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stage9-vect-operations
  (is (equal "Cons(2, Cons(4, Cons(6, Nil)))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(3, Int) = () =>
  mapVect<Int, Int>( (x) => x * 2, v )")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "Cons(2, Cons(3, Nil))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(2, Int) = () =>
  tailVect<Int, 2>(v)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "Cons(11, Cons(22, Nil))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "a: Vect(2, Int) = [1, 2]
b: Vect(2, Int) = [10, 20]
main: () -> Vect(2, Int) = () =>
  zipWithVect<Int, Int, Int>( (x, y) => x + y, a, b )")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stage9-string-roundtrip-and-splitting
  (is (equal "\"abc\""
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> String = () =>
  String.fromChars(String.toChars(\"abc\"))")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "\"bc\""
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> String = () =>
  String.substring(1, 2, \"abcd\")")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "S(S(Z))"
             (let ((root (stage9-temp-directory)))
               (unwind-protect
                    (progn
                      (stage9-write-file
                       root "main.ctm"
                       "main: () -> Nat = () =>
  let ls = String.lines(\"a\\nb\") in
  lengthList<String>(ls)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stage9-high-order-interface-methods
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () => map((x: Int) => x + 1, [1, 2])")))
  (is (equal "Cons(2, Cons(4, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () => map(`_ * 2`, [1, 2])")))
  (is (equal "Some(2)"
             (stage9-format-source
              "main: () -> Maybe(Int) = () => map((x: Int) => x + 1, Some(1) as Maybe(Int))")))
  (is (equal "Cons(1, Cons(1, Cons(2, Cons(2, Nil))))"
             (stage9-format-source
              "main: () -> List(Int) = () => flatMap((x: Int) => [x, x], [1, 2])")))
  (is (equal "Some(2)"
             (stage9-format-source
              "main: () -> Maybe(Int) = () =>
  flatMap((x: Int) => Some(x + 1) as Maybe(Int), Some(1) as Maybe(Int))")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () =>
  zipWith((x: Int, y: Int) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () => map<List, Int, Int>((x) => x + 1, [1, 2])")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () => flatMap<List, Int, Int>((x) => [x], [1, 2])")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () =>
  zipWith<List, Int, Int, Int>((x, y) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-source
              "main: () -> List(Int) = () => ap([`_ + 1`], [1, 2])")))
  (is (equal "Ok(2)"
             (stage9-format-source
              "main: () -> Result(Int, String) = () =>
  map((x: Int) => x + 1, Ok(1) as Result(Int, String))")))
  (is (equal "Err(\"bad\")"
             (stage9-format-source
              "main: () -> Result(Int, String) = () =>
  map((x: Int) => x + 1, Err(\"bad\") as Result(Int, String))")))
  (is (equal "Ok(2)"
             (stage9-format-source
              "main: () -> Result(Int, String) = () =>
  flatMap((x: Int) => Ok(x + 1) as Result(Int, String), Ok(1) as Result(Int, String))")))
  (is (equal "Ok(1)"
             (stage9-format-source
              "main: () -> Result(Int, String) = () => pure(1)")))
  (is (equal "Ok(2)"
             (stage9-format-source
              "main: () -> Result(Int, String) = () =>
  ap(pure((x: Int) => x + 1), pure(1))")))
  (is (equal "Cons(2, Cons(4, Cons(6, Nil)))"
             (stage9-format-source
              "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(3, Int) = () => map((x: Int) => x * 2, v)")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stage9-format-source
              "main: () -> Vect(2, Int) = () =>
  zipWith((x: Int, y: Int) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(1, Cons(1, Nil))"
             (stage9-format-source
              "main: () -> Vect(2, Int) = () => pure(1)")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-source
              "main: () -> Vect(2, Int) = () =>
  ap(pure((x: Int) => x + 1), [1, 2])")))
  (is (eq :no-instance
          (elab-code
           "f: <A: Type>(A) -> A = <A>(x) => map((y: A) => y, x)"))))

(test stage9-string-char-and-show-apis
  (is (equal "Cons(\"a\", Cons(\"b\", Cons(\"c\", Nil)))"
             (stage9-format-source
              "main: () -> List(String) = () => String.split(\"a,b,c\", \",\")")))
  (is (equal "\"a-b-c\""
             (stage9-format-source
              "main: () -> String = () => String.join(\"-\", [\"a\", \"b\", \"c\"])")))
  (is (equal "\"hi\""
             (stage9-format-source
              "main: () -> String = () => String.trim(\"  hi \\t\")")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => String.startsWith(\"foobar\", \"foo\")")))
  (is (equal "False"
             (stage9-format-source
              "main: () -> Bool = () => String.startsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => String.endsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => String.contains(\"foobar\", \"oba\")")))
  (is (equal "\"ABC\""
             (stage9-format-source
              "main: () -> String = () => String.toUpper(\"aBc\")")))
  (is (equal "\"abc\""
             (stage9-format-source
              "main: () -> String = () => String.toLower(\"aBc\")")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => Char.isDigit(\"7\" as Char)")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => Char.isAlpha(\"Z\" as Char)")))
  (is (equal "True"
             (stage9-format-source
              "main: () -> Bool = () => Char.isSpace(\" \" as Char)")))
  (is (equal "\"A\""
             (stage9-format-source
              "main: () -> Char = () => Char.toUpper(\"a\" as Char)")))
  (is (equal "\"a\""
             (stage9-format-source
              "main: () -> Char = () => Char.toLower(\"A\" as Char)")))
  (is (equal "\"42\""
             (stage9-format-source "main: () -> String = () => show(42)")))
  (is (equal "\"True\""
             (stage9-format-source "main: () -> String = () => show(True)")))
  (is (equal "\"abc\""
             (stage9-format-source "main: () -> String = () => show(\"abc\")")))
  (is (equal "\"x\""
             (stage9-format-source
              "main: () -> String = () => show(\"x\" as Char)")))
  (is (equal "20"
             (stage9-format-source
              "v: Vect(3, Int) = [10, 20, 30]
main: () -> Int = () => getSizedVect({ n = 3, vec = v }, 1)"))))

(test stage9-tree-zipper-module
  (is (equal "2"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () => treeValue(TreeZipper.focus(TreeZipper.fromTree(t)))")))
  (is (equal "3"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let @Some(z2) = TreeZipper.right(z1) else 0 in
  treeValue(TreeZipper.focus(z2))")))
  (is (equal "2"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let @Some(z2) = TreeZipper.right(z1) else 0 in
  let @Some(z3) = TreeZipper.up(z2) else 0 in
  treeValue(TreeZipper.focus(z3))")))
  (is (equal "1"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let @Some(z2) = TreeZipper.right(z1) else 0 in
  let @Some(z3) = TreeZipper.left(z2) else 0 in
  treeValue(TreeZipper.focus(z3))")))
  (is (equal "9"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let @Some(z2) = TreeZipper.right(z1) else 0 in
  let updated = TreeZipper.update(node(leaf(), 9, leaf()), z2) in
  treeValue(TreeZipper.focus(updated))")))
  (is (equal "9"
             (stage9-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let updated = TreeZipper.update(node(leaf(), 9, leaf()), z1) in
  let rebuilt = TreeZipper.toTree(updated) in
  let @Some(z2) = TreeZipper.down(TreeZipper.fromTree(rebuilt)) else 0 in
  treeValue(TreeZipper.focus(z2))")))
  (is (equal "7"
             (stage9-format-module
              "std/zipper"
              "main: () -> Int = () =>
  TreeZipper.down(TreeZipper.fromTree(leaf<Int>())) |> ( (@Some(_)) => 0 <| (@None) => 7 )")))
  (is (equal "Cons(10, Cons(99, Cons(30, Nil)))"
             (stage9-format-module
              "std/zipper"
              "main: () -> List(Int) = () =>
  fromList<Int>(1, [10, 20, 30]) |> (
    (@Some(z)) => toList<Int>(update<Int>(99, z))
    <| (@None) => Nil
  )"))))

(test stage9-container-exports-and-instances
  (is (equal "S(S(Z))"
             (stage9-format-module
              "std/set"
              "main: () -> Nat = () =>
  let s = fromList<Int>([1, 2, 3]) in
  length(difference<Int>(s, fromList<Int>([2])))")))
  (is (equal "True"
             (stage9-format-module
              "std/set"
              "main: () -> Bool = () =>
  let s = union<Int>(fromList<Int>([1, 2]), fromList<Int>([2, 3])) in
  member<Int>(3, s) == True")))
  (is (equal "Cons(42, Nil)"
             (stage9-format-module
              "std/map"
              "main: () -> List(Int) = () =>
  let m = insert<Int, Int>(1, 41, empty<Int, Int>()) in
  let m2 = insert<Int, Int>(2, 42, m) in
  let m3 = delete<Int, Int>(1, m2) in
  if member<Int, Int>(1, m3) then Nil else values<Int, Int>(m3)")))
  (is (equal "7"
             (stage9-format-module
              "std/map"
              "d: Dict(Int, Int) = insert<Int, Int>(1, 7, empty<Int, Int>())
main: () -> Int = () =>
  toList<Int, Int>(d) |> ( (@Cons(p, _)) => p.second <| (@Nil) => 0 )")))
  (is (equal "Cons(3, Cons(1, Cons(2, Nil)))"
             (stage9-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = snoc<Int>(cons<Int>(1, empty<Int>()), 2) in
  let s2 = cons<Int>(3, s) in
  toList<Int>(s2)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage9-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let parts = splitAt<Int>(2, s) in
  toList<Int>(parts.left)")))
  (is (equal "Cons(11, Cons(22, Nil))"
             (stage9-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let a = fromList<Int>([1, 2]) in
  let b = fromList<Int>([10, 20]) in
  toList<Int>(Zip.zipWith<Sequence, Int, Int, Int>((x, y) => x + y, a, b))")))
  (is (equal "S(S(Z))"
             (stage9-format-module
              "std/sequence"
              "main: () -> Nat = () =>
  let s = cons<Int>(1, cons<Int>(2, empty<Int>())) in
  length(s)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage9-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = append<Int>(push<Int>(1, empty<Int>()), push<Int>(2, empty<Int>())) in
  toList<Int>(q)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage9-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(2, push<Int>(1, fromList<Int>([0]))) in
  tail<Int>(q) |> ( (@Some(q2)) => toList<Int>(q2) <| (@None) => Nil )")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-module
              "std/deque"
              "main: () -> List(Int) = () =>
  let d = pushBack<Int>(2, pushFront<Int>(1, empty<Int>())) in
  let d2 = pushBack<Int>(3, d) in
  popFront<Int>(d2) |> (
    (@Some(p)) => toList<Int>(append<Int>(p.next, fromList<Int>(Nil)))
    <| (@None) => Nil
  )")))
  (is (equal "2"
             (stage9-format-module
              "std/deque"
              "main: () -> Int = () =>
  let d = pushFront<Int>(1, pushBack<Int>(2, empty<Int>())) in
  popBack<Int>(d) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "Cons(3, Cons(2, Cons(1, Nil)))"
             (stage9-format-module
              "std/stack"
              "main: () -> List(Int) = () =>
  let s = push<Int>(3, push<Int>(2, push<Int>(1, empty<Int>()))) in
  toList<Int>(s)")))
  (is (equal "1"
             (stage9-format-module
              "std/stack"
              "main: () -> Int = () =>
  let s = fromList<Int>([1, 2]) in
  pop<Int>(s) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "1"
             (stage9-format-module
              "std/heap"
              "main: () -> Int = () =>
  let h = merge<Int>(insert<Int>(3, empty<Int>()), insert<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(h) else 0 in
  v")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stage9-format-module
              "std/heap"
              "main: () -> List(Int) = () =>
  let h = fromList<Int>([3, 1, 2]) in
  tail<Int>(h) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )")))
  (is (equal "Cons(3, Cons(2, Nil))"
             (stage9-format-module
              "std/hash-set"
              "main: () -> List(Int) = () =>
  let s = insert<Int>(2, insert<Int>(1, empty<Int>())) in
  let s2 = delete<Int>(1, s) in
  toList<Int>(union<Int>(s2, fromList<Int>([3])))")))
  (is (equal "9"
             (stage9-format-module
              "std/hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 7, empty<Int, Int>()) in
  let m2 = delete<Int, Int>(1, insert<Int, Int>(2, 9, m)) in
  let @Some(v) = lookup<Int, Int>(2, m2) else 0 in
  if member<Int, Int>(1, m2) then 99 else v")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage9-format-module
              "std/hash-map"
              "main: () -> List(Int) = () =>
  let m = fromList<Int, Int>([{ first = 2, second = 20 }, { first = 1, second = 10 }]) in
  keys<Int, Int>(m)")))
  (is (equal "S(S(Z))"
             (stage9-format-module
              "std/hash-map"
              "main: () -> Nat = () =>
  let m = fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]) in
  length(m)")))
  (is (equal "Cons(2, Cons(3, Cons(1, Nil)))"
             (stage9-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let @Some(h) = head<Sequence(Int), Int>(s) else Nil in
  let @Some(t) = tail<Sequence(Int)>(s) else Nil in
  toList<Int>(append<Sequence(Int)>(t, fromList<Int>([h])))")))
  (is (equal "Cons(2, Cons(1, Nil))"
             (stage9-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(h) = Head.head<Queue(Int), Int>(q) else Nil in
  let @Some(t) = Tail.tail<Queue(Int)>(q) else Nil in
  toList<Int>(Append.append<Queue(Int)>(t, push<Int>(h, empty<Int>())))")))
  (is (equal "Cons(99, Cons(10, Cons(20, Nil)))"
             (stage9-format-module
              "std/stack"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([10, 20]) in
  let p = push<Int>(99, s) in
  toList<Int>(append<Int>(p, fromList<Int>(Nil)))"))))

