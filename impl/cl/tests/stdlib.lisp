(in-package #:castam-tests)

(defun stdlib-temp-directory ()
  (let* ((root
           (merge-pathnames
            (format nil "castam-stdlib-~D-~D/"
                    (get-universal-time)
                    (random 1000000))
            #p"/tmp/"))
         (directory (merge-pathnames root #p"/")))
    (ensure-directories-exist directory)
    directory))

(defun stdlib-write-file (root relative source)
  (let ((path (merge-pathnames relative root)))
    (ensure-directories-exist path)
    (with-open-file (output path
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (write-string source output))
    path))

(defun stdlib-format-source (source)
  (let ((value (castam:run-source source)))
    (if (castam::diagnostic-p value)
        (list :diagnostic
              (castam::diagnostic-code value)
              (castam::diagnostic-message value))
        (castam::oracle-format-value value))))

(defun stdlib-format-module (module source &key (import-impl t))
  (let* ((root (stdlib-temp-directory))
         (header
           (concatenate 'string
                        (format nil "import(\"~A\")~%" module)
                        (if import-impl
                            (format nil "importImpl \"~A\"~%" module)
                            ""))))
    (stdlib-write-file root "main.ctm"
                       (concatenate 'string header source))
    (unwind-protect
         (let ((result (castam:run-project root :module "main")))
           (if (castam::diagnostic-p result)
               (list :diagnostic
                     (castam::diagnostic-code result)
                     (castam::diagnostic-message result))
               (castam::oracle-format-value result)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test stdlib-prelude-is-not-an-importable-module
  (let ((result
          (stdlib-format-module
           "std/prelude"
           "main: () -> Int = () => 1")))
    (is (eq :diagnostic (first result)))
    (is (eq :reserved-module-name (second result)))))

(test stdlib-namespace-export-and-import
  (is (equal "42"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "types.ctm"
                       "PIN = newtype String
PIN {
  answer: Int = 41
}
export { PIN }")
                      (stdlib-write-file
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

(test stdlib-std-set-and-list-core
  (is (equal "S(S(S(Z)))"
             (stdlib-format-module
              "std/set"
              "main: () -> Nat = () =>
  let s = fromList<Int>([3, 1, 2, 2, 1]) in
  length(delete<Int>(1, insert<Int>(4, s)))")))
  (is (equal "True"
             (stdlib-format-module
              "std/set"
              "main: () -> Bool = () =>
  let s = fromList<Int>([1, 2, 3]) in
  member<Int>(2, intersection<Int>(s, fromList<Int>([2, 3, 5])))")))
  (is (equal "7"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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

(test stdlib-core-sort
  (is (equal "Cons(1, Cons(2, Cons(3, Cons(3, Cons(5, Cons(7, Cons(9, Nil)))))))"
             (stdlib-format-source
              "main: () -> List(Int) = () => sort<Int>([5, 3, 9, 1, 3, 7, 2])")))
  (is (equal "Cons(\"a\", Cons(\"a\", Cons(\"b\", Cons(\"c\", Nil))))"
             (stdlib-format-source
              "main: () -> List(String) = () => sort<String>([\"b\", \"a\", \"c\", \"a\"])")))
  (is (equal "Cons(9, Cons(7, Cons(5, Cons(3, Cons(3, Cons(2, Cons(1, Nil)))))))"
             (stdlib-format-source
              "main: () -> List(Int) = () => sortBy<Int>((x, y) => x > y, [5, 3, 9, 1, 3, 7, 2])")))
  (is (equal "Cons(2, Cons(1, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  mapList<Pair(Int, Int), Int>((p) => p.first,
    sortOn<Pair(Int, Int), Int>((p) => p.second,
      [{ first = 1, second = 3 }, { first = 2, second = 1 }]))"))))

(test stdlib-std-containers
  (is (equal "42"
             (stdlib-format-module
              "std/map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 42, empty<Int, Int>()) in
  let @Some(v) = lookup<Int, Int>(1, m) else 0 in v")))
  (is (equal "20"
             (stdlib-format-module
              "std/sequence"
              "main: () -> Int = () =>
  let s = fromList<Int>([10, 20, 30]) in
  let @Some(v) = index<Int>(1, s) else 0 in v")))
  (is (equal "1"
             (stdlib-format-module
              "std/queue"
              "main: () -> Int = () =>
  let q = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(q) else 0 in v")))
  (is (equal "2"
             (stdlib-format-module
              "std/stack"
              "main: () -> Int = () =>
  let s = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(s) else 0 in v")))
  (is (equal "3"
             (stdlib-format-module
              "std/deque"
              "main: () -> Int = () =>
  let d = pushBack<Int>(3, pushFront<Int>(1, empty<Int>())) in
  let @Some(r) = popBack<Int>(d) else 0 in
  r.value")))
  (is (equal "1"
             (stdlib-format-module
              "std/heap"
              "main: () -> Int = () =>
  let h = fromList<Int>([3, 1, 2]) in
  let @Some(v) = head<Int>(h) else 0 in v")))
  (is (equal "S(S(Z))"
             (stdlib-format-module
              "std/hash-set"
              "main: () -> Nat = () =>
  length(fromList<Int>([1, 2, 2]))")))
  (is (equal "9"
             (stdlib-format-module
              "std/hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 9, empty<Int, Int>()) in
  let @Some(v) = lookup<Int, Int>(1, m) else 0 in v")))
  (is (equal "30"
             (stdlib-format-module
              "std/zipper"
              "main: () -> Int = () =>
  let z = fromList<Int>(1, [10, 20, 30]) in
  let @Some(z0) = z else 0 in
  let @Some(z1) = right<Int>(z0) else 0 in
  focus<Int>(z1)"))))

(defun stdlib-differences (old-source new-source)
  (let ((old-root (stdlib-temp-directory))
        (new-root (stdlib-temp-directory)))
    (unwind-protect
         (progn
           (stdlib-write-file old-root "main.ctm" old-source)
           (stdlib-write-file new-root "main.ctm" new-source)
           (castam:compare-project-interfaces old-root new-root :module "main"))
      (uiop:delete-directory-tree old-root :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree new-root :validate t :if-does-not-exist :ignore))))

(test stdlib-interface-compatibility
  (is (null (stdlib-differences
             "main: () -> Int = () => 1
export main"
             "main: () -> Int = () => 2
export main")))
  (let ((differences
          (stdlib-differences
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
          (stdlib-differences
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
          (stdlib-differences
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
          (stdlib-differences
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
          (stdlib-differences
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
          (stdlib-differences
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

(test stdlib-string-vect-array-and-fin
  (is (equal "\"b\""
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "main: () -> String = () =>
  let @Some(c) = String.charAt(1, \"abc\") else \"?\" in
  show(c)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "S(S(S(Z)))"
             (stdlib-format-module
              "std/set"
              "main: () -> Nat = () => lengthString(\"abc\")"
              :import-impl nil)))
  (is (equal "S(S(S(Z)))"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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

(test stdlib-vect-operations
  (is (equal "Cons(2, Cons(4, Cons(6, Nil)))"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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

(test stdlib-string-roundtrip-and-splitting
  (is (equal "\"abc\""
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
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

(test stdlib-high-order-interface-methods
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () => map((x: Int) => x + 1, [1, 2])")))
  (is (equal "Cons(2, Cons(4, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () => map(`_ * 2`, [1, 2])")))
  (is (equal "Some(2)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () => map((x: Int) => x + 1, Some(1) as Maybe(Int))")))
  (is (equal "Cons(1, Cons(1, Cons(2, Cons(2, Nil))))"
             (stdlib-format-source
              "main: () -> List(Int) = () => flatMap((x: Int) => [x, x], [1, 2])")))
  (is (equal "Some(2)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () =>
  flatMap((x: Int) => Some(x + 1) as Maybe(Int), Some(1) as Maybe(Int))")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  zipWith((x: Int, y: Int) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () => map<List, Int, Int>((x) => x + 1, [1, 2])")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () => flatMap<List, Int, Int>((x) => [x], [1, 2])")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  zipWith<List, Int, Int, Int>((x, y) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-source
              "main: () -> List(Int) = () => ap([`_ + 1`], [1, 2])")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  map((x: Int) => x + 1, Ok(1) as Result(Int, String))")))
  (is (equal "Err(\"bad\")"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  map((x: Int) => x + 1, Err(\"bad\") as Result(Int, String))")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  flatMap((x: Int) => Ok(x + 1) as Result(Int, String), Ok(1) as Result(Int, String))")))
  (is (equal "Ok(1)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () => pure(1)")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  ap(pure((x: Int) => x + 1), pure(1))")))
  (is (equal "Cons(2, Cons(4, Cons(6, Nil)))"
             (stdlib-format-source
              "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(3, Int) = () => map((x: Int) => x * 2, v)")))
  (is (equal "Cons(4, Cons(6, Nil))"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () =>
  zipWith((x: Int, y: Int) => x + y, [1, 2], [3, 4])")))
  (is (equal "Cons(1, Cons(1, Nil))"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () => pure(1)")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () =>
  ap(pure((x: Int) => x + 1), [1, 2])")))
  (is (eq :no-instance
          (elab-code
           "f: <A: Type>(A) -> A = <A>(x) => map((y: A) => y, x)"))))

(test stdlib-string-char-and-show-apis
  (is (equal "Cons(\"a\", Cons(\"b\", Cons(\"c\", Nil)))"
             (stdlib-format-source
              "main: () -> List(String) = () => String.split(\"a,b,c\", \",\")")))
  (is (equal "\"a-b-c\""
             (stdlib-format-source
              "main: () -> String = () => String.join(\"-\", [\"a\", \"b\", \"c\"])")))
  (is (equal "\"hi\""
             (stdlib-format-source
              "main: () -> String = () => String.trim(\"  hi \\t\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => String.startsWith(\"foobar\", \"foo\")")))
  (is (equal "False"
             (stdlib-format-source
              "main: () -> Bool = () => String.startsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => String.endsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => String.contains(\"foobar\", \"oba\")")))
  (is (equal "\"ABC\""
             (stdlib-format-source
              "main: () -> String = () => String.toUpper(\"aBc\")")))
  (is (equal "\"abc\""
             (stdlib-format-source
              "main: () -> String = () => String.toLower(\"aBc\")")))
  (is (equal "'a'"
             (stdlib-format-source "main: () -> Char = () => 'a'")))
  (is (equal "'\\n'"
             (stdlib-format-source "main: () -> Char = () => '\\n'")))
  (is (equal "Some('b')"
             (stdlib-format-source
              "main: () -> Maybe(Char) = () => String.charAt(1, \"abc\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => Char.isDigit('7')")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => Char.isAlpha('Z')")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => Char.isSpace(' ')")))
  (is (equal "'A'"
             (stdlib-format-source
              "main: () -> Char = () => Char.toUpper('a')")))
  (is (equal "'a'"
             (stdlib-format-source
              "main: () -> Char = () => Char.toLower('A')")))
  (is (equal "\"42\""
             (stdlib-format-source "main: () -> String = () => show(42)")))
  (is (equal "\"True\""
             (stdlib-format-source "main: () -> String = () => show(True)")))
  (is (equal "\"abc\""
             (stdlib-format-source "main: () -> String = () => show(\"abc\")")))
  (is (equal "\"x\""
             (stdlib-format-source
              "main: () -> String = () => show('x')")))
  (is (equal "20"
             (stdlib-format-source
              "v: Vect(3, Int) = [10, 20, 30]
main: () -> Int = () => getSizedVect({ n = 3, vec = v }, 1)"))))

(test stdlib-tree-zipper-module
  (is (equal "2"
             (stdlib-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () => treeValue(TreeZipper.focus(TreeZipper.fromTree(t)))")))
  (is (equal "3"
             (stdlib-format-module
              "std/zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = TreeZipper.fromTree(t) in
  let @Some(z1) = TreeZipper.down(z) else 0 in
  let @Some(z2) = TreeZipper.right(z1) else 0 in
  treeValue(TreeZipper.focus(z2))")))
  (is (equal "2"
             (stdlib-format-module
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
             (stdlib-format-module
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
             (stdlib-format-module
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
             (stdlib-format-module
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
             (stdlib-format-module
              "std/zipper"
              "main: () -> Int = () =>
  TreeZipper.down(TreeZipper.fromTree(leaf<Int>())) |> ( (@Some(_)) => 0 <| (@None) => 7 )")))
  (is (equal "Cons(10, Cons(99, Cons(30, Nil)))"
             (stdlib-format-module
              "std/zipper"
              "main: () -> List(Int) = () =>
  fromList<Int>(1, [10, 20, 30]) |> (
    (@Some(z)) => toList<Int>(update<Int>(99, z))
    <| (@None) => Nil
  )"))))

(test stdlib-container-exports-and-instances
  (is (equal "S(S(Z))"
             (stdlib-format-module
              "std/set"
              "main: () -> Nat = () =>
  let s = fromList<Int>([1, 2, 3]) in
  length(difference<Int>(s, fromList<Int>([2])))")))
  (is (equal "True"
             (stdlib-format-module
              "std/set"
              "main: () -> Bool = () =>
  let s = union<Int>(fromList<Int>([1, 2]), fromList<Int>([2, 3])) in
  member<Int>(3, s) == True")))
  (is (equal "Cons(42, Nil)"
             (stdlib-format-module
              "std/map"
              "main: () -> List(Int) = () =>
  let m = insert<Int, Int>(1, 41, empty<Int, Int>()) in
  let m2 = insert<Int, Int>(2, 42, m) in
  let m3 = delete<Int, Int>(1, m2) in
  if member<Int, Int>(1, m3) then Nil else values<Int, Int>(m3)")))
  (is (equal "7"
             (stdlib-format-module
              "std/map"
              "d: Dict(Int, Int) = insert<Int, Int>(1, 7, empty<Int, Int>())
main: () -> Int = () =>
  toList<Int, Int>(d) |> ( (@Cons(p, _)) => p.second <| (@Nil) => 0 )")))
  (is (equal "Cons(3, Cons(1, Cons(2, Nil)))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = snoc<Int>(cons<Int>(1, empty<Int>()), 2) in
  let s2 = cons<Int>(3, s) in
  toList<Int>(s2)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let parts = splitAt<Int>(2, s) in
  toList<Int>(parts.left)")))
  (is (equal "Cons(11, Cons(22, Nil))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let a = fromList<Int>([1, 2]) in
  let b = fromList<Int>([10, 20]) in
  toList<Int>(Zip.zipWith<Sequence, Int, Int, Int>((x, y) => x + y, a, b))")))
  (is (equal "S(S(Z))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> Nat = () =>
  let s = cons<Int>(1, cons<Int>(2, empty<Int>())) in
  length(s)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = append<Int>(push<Int>(1, empty<Int>()), push<Int>(2, empty<Int>())) in
  toList<Int>(q)")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(2, push<Int>(1, fromList<Int>([0]))) in
  tail<Int>(q) |> ( (@Some(q2)) => toList<Int>(q2) <| (@None) => Nil )")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-module
              "std/deque"
              "main: () -> List(Int) = () =>
  let d = pushBack<Int>(2, pushFront<Int>(1, empty<Int>())) in
  let d2 = pushBack<Int>(3, d) in
  popFront<Int>(d2) |> (
    (@Some(p)) => toList<Int>(append<Int>(p.next, fromList<Int>(Nil)))
    <| (@None) => Nil
  )")))
  (is (equal "2"
             (stdlib-format-module
              "std/deque"
              "main: () -> Int = () =>
  let d = pushFront<Int>(1, pushBack<Int>(2, empty<Int>())) in
  popBack<Int>(d) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "Cons(3, Cons(2, Cons(1, Nil)))"
             (stdlib-format-module
              "std/stack"
              "main: () -> List(Int) = () =>
  let s = push<Int>(3, push<Int>(2, push<Int>(1, empty<Int>()))) in
  toList<Int>(s)")))
  (is (equal "1"
             (stdlib-format-module
              "std/stack"
              "main: () -> Int = () =>
  let s = fromList<Int>([1, 2]) in
  pop<Int>(s) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "1"
             (stdlib-format-module
              "std/heap"
              "main: () -> Int = () =>
  let h = merge<Int>(insert<Int>(3, empty<Int>()), insert<Int>(1, empty<Int>())) in
  let @Some(v) = head<Int>(h) else 0 in
  v")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (stdlib-format-module
              "std/heap"
              "main: () -> List(Int) = () =>
  let h = fromList<Int>([3, 1, 2]) in
  tail<Int>(h) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )")))
  (is (equal "Cons(3, Cons(2, Nil))"
             (stdlib-format-module
              "std/hash-set"
              "main: () -> List(Int) = () =>
  let s = insert<Int>(2, insert<Int>(1, empty<Int>())) in
  let s2 = delete<Int>(1, s) in
  toList<Int>(union<Int>(s2, fromList<Int>([3])))")))
  (is (equal "9"
             (stdlib-format-module
              "std/hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(1, 7, empty<Int, Int>()) in
  let m2 = delete<Int, Int>(1, insert<Int, Int>(2, 9, m)) in
  let @Some(v) = lookup<Int, Int>(2, m2) else 0 in
  if member<Int, Int>(1, m2) then 99 else v")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/hash-map"
              "main: () -> List(Int) = () =>
  let m = fromList<Int, Int>([{ first = 2, second = 20 }, { first = 1, second = 10 }]) in
  keys<Int, Int>(m)")))
  (is (equal "S(S(Z))"
             (stdlib-format-module
              "std/hash-map"
              "main: () -> Nat = () =>
  let m = fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]) in
  length(m)")))
  (is (equal "Cons(2, Cons(3, Cons(1, Nil)))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let @Some(h) = head<Sequence(Int), Int>(s) else Nil in
  let @Some(t) = tail<Sequence(Int)>(s) else Nil in
  toList<Int>(append<Sequence(Int)>(t, fromList<Int>([h])))")))
  (is (equal "Cons(2, Cons(1, Nil))"
             (stdlib-format-module
              "std/queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(2, push<Int>(1, empty<Int>())) in
  let @Some(h) = Head.head<Queue(Int), Int>(q) else Nil in
  let @Some(t) = Tail.tail<Queue(Int)>(q) else Nil in
  toList<Int>(Append.append<Queue(Int)>(t, push<Int>(h, empty<Int>())))")))
  (is (equal "Cons(99, Cons(10, Cons(20, Nil)))"
             (stdlib-format-module
              "std/stack"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([10, 20]) in
  let p = push<Int>(99, s) in
  toList<Int>(append<Int>(p, fromList<Int>(Nil)))"))))



(defun stdlib-listable-source (source)
  (concatenate 'string
               "asList: <T: Type, A: Type | Listable(T, A)>(T) -> List(A)
asList = <T: Type, A: Type | Listable(T, A)>(x) => Listable.toList<T, A>(x)
"
               source))

(test stdlib-listable-core-and-module-instances
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-source
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList([1, 2])"))))
  (is (equal "Cons('a', Cons('b', Nil))"
             (stdlib-format-source
              (stdlib-listable-source
               "main: () -> List(Char) = () => asList(\"ab\")"))))
  (is (equal "Cons(1, Cons(2, Cons(3, Nil)))"
             (stdlib-format-source
              (stdlib-listable-source
               "v: Vect(3, Int) = [1, 2, 3]
main: () -> List(Int) = () => asList(v)"))))
  (is (equal "Cons(4, Cons(5, Nil))"
             (stdlib-format-source
              (stdlib-listable-source
               "v: Vect(2, Int) = [4, 5]
a: Array(2, Int) = Array.fromVect(v)
main: () -> List(Int) = () => asList(a)"))))
  (is (equal "Cons(1, Cons(2, Cons(3, Nil)))"
             (stdlib-format-module
              "std/set"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([3, 1, 2]))"))))
  (is (equal "Cons({\"a\", 2}, Nil)"
             (stdlib-format-module
              "std/map"
              (stdlib-listable-source
               "m: Map(String, Int) = fromList<String, Int>([{ first = \"a\", second = 2 }])
main: () -> List(Pair(String, Int)) = () => asList(m)"))))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/queue"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/deque"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/stack"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stdlib-format-module
              "std/sequence"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "Cons(1, Cons(2, Cons(3, Nil)))"
             (stdlib-format-module
              "std/heap"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([3, 1, 2]))"))))
  (is (equal "Cons(3, Cons(2, Cons(1, Nil)))"
             (stdlib-format-module
              "std/hash-set"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2, 3]))"))))
  (is (equal "Cons({1, \"a\"}, Nil)"
             (stdlib-format-module
              "std/hash-map"
              (stdlib-listable-source
               "m: HashMap(Int, String) = fromList<Int, String>([{ first = 1, second = \"a\" }])
main: () -> List(Pair(Int, String)) = () => asList(m)"))))
  (is (equal "Cons(10, Cons(20, Cons(30, Nil)))"
             (stdlib-format-module
              "std/zipper"
              (stdlib-listable-source
               "main: () -> List(Int) = () =>
  fromList<Int>(1, [10, 20, 30]) |> ( (@Some(z)) => asList(z) <| (@None) => Nil )")))))

(test stdlib-finger-tree
  (is (equal "Cons(0, Cons(1, Cons(2, Cons(3, Cons(4, Cons(6, Nil))))))"
             (stdlib-format-module
              "std/finger-tree"
              "main: () -> List(Int) = () =>
  let t = append<Int>(fromList<Int>([0, 1, 2]), fromList<Int>([3, 4])) in
  let t2 = snoc<Int>(cons<Int>(5, t), 6) in
  tail<Int>(t2) |> ( (@Some(r)) => toList<Int>(r) <| (@None) => Nil )"
              :import-impl nil)))
  (is (equal "Some(30)"
             (stdlib-format-module
              "std/finger-tree"
              "main: () -> Maybe(Int) = () => index<Int>(2, fromList<Int>([10, 20, 30, 40]))"
              :import-impl nil)))
  (is (equal "None"
             (stdlib-format-module
              "std/finger-tree"
              "main: () -> Maybe(Int) = () => index<Int>(4, fromList<Int>([10, 20, 30, 40]))"
              :import-impl nil)))
  (is (equal "S(S(S(S(S(Z)))))"
             (stdlib-format-module
              "std/finger-tree"
              "main: () -> Nat = () =>
  length<Int>(append<Int>(fromList<Int>([1, 2]), fromList<Int>([3, 4, 5])))"
              :import-impl nil)))
  (is (equal "Cons(1, Cons(2, Cons(3, Cons(4, Cons(5, Nil)))))"
             (stdlib-format-module
              "std/finger-tree"
              "main: () -> List(Int) = () =>
  let parts = splitAt<Int>(3, fromList<Int>([1, 2, 3, 4, 5])) in
  appendList<Int>(toList<Int>(parts.left), toList<Int>(parts.right))"
              :import-impl nil))))

(test stdlib-sequence-and-heap-with-fingertree
  (is (equal "3"
             (stdlib-format-module
              "std/sequence"
              "main: () -> Int = () =>
  let s = append<Sequence(Int)>(fromList<Int>([1, 2, 3, 4]), fromList<Int>([5, 6])) in
  index<Int>(2, s) |> ( (@Some(x)) => x <| (@None) => 0 )")))
  (is (equal "Cons(1, Cons(2, Cons(3, Cons(4, Nil))))"
             (stdlib-format-module
              "std/sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3, 4, 5]) in
  let parts = splitAt<Int>(4, s) in
  toList<Int>(parts.left)")))
  (is (equal "Cons(2, Cons(4, Cons(5, Nil)))"
             (stdlib-format-module
              "std/heap"
              "main: () -> List(Int) = () =>
  let h = merge<Int>(fromList<Int>([5, 1]), fromList<Int>([4, 2])) in
  tail<Int>(h) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )"))))

(test stdlib-qualified-core-names
  (is (castam::checked-program-p
       (castam:check-source "main: () -> std.Bool = () => True")))
  (is (equal "Cons(2, Cons(3, Nil))"
             (castam::oracle-format-value
              (castam:run-source
               "main: () -> List(Int) = () =>
  std.mapList<Int, Int>((x) => x + 1, [1, 2])")))))
