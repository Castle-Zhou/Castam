(in-package #:castam-tests)

(in-suite castam-integration-tests)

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

(defun stdlib-format-project (source)
  (let ((root (stdlib-temp-directory)))
    (stdlib-write-file root "main.ctm" source)
    (unwind-protect
         (let ((result (castam:run-project root :module "main")))
           (if (castam::diagnostic-p result)
               (list :diagnostic
                     (castam::diagnostic-code result)
                     (castam::diagnostic-message result))
               (castam::oracle-format-value result)))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun stdlib-check-project (source)
  (let ((root (stdlib-temp-directory)))
    (stdlib-write-file root "main.ctm" source)
    (unwind-protect
         (castam:check-project root :module "main")
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun stdlib-format-module (module source &key (import-impl t))
  (let* ((root (stdlib-temp-directory))
         (header
           (concatenate 'string
                        (format nil "import(\"~A\")~%" module)
                        (if import-impl
                            (format nil "import impl \"~A\"~%" module)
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
           "std:prelude"
           "main: () -> Int = () => 1")))
    (is (eq :diagnostic (first result)))
    (is (eq :reserved-module-name (second result)))))

(test stdlib-new-modules-conflicts-and-min-max
  (is (eq :import-conflict
          (castam::diagnostic-code
           (stdlib-check-project
            "import(\"std:string\")
main: () -> Nat = () => length(\"abc\")"))))
  (is (eq :import-conflict
          (castam::diagnostic-code
           (stdlib-check-project
            "import(\"std:array\")
main: () -> Nat = () => 0"))))
  (is (eq :module-not-found
          (castam::diagnostic-code
           (stdlib-check-project
            "import(\"std:zipper\")
main: () -> Int = () => 0"))))
  (is (equal "3"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Nat = () => Str.length(\"abc\")")))
  (is (equal "[\"a\", \"b\", \"c\"]"
             (stdlib-format-project
              "@{ split } = import(\"std:string\")
main: () -> List(String) = () => split(\"a,b,c\", \",\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () =>
  min(3, 5) == 3 &&
  max(3, 5) == 5 &&
  min(1.0, 2.0) == 1.0 &&
  max(1.0, 2.0) == 2.0 &&
  min(\"alpha\", \"beta\") == \"alpha\" &&
  max(\"alpha\", \"beta\") == \"beta\" &&
  min<Nat>(2, 7) == 2 &&
  max<Nat>(2, 7) == 7")))
  (is (equal "42"
             (stdlib-format-project
              "I = import(\"std:int\")
F = import(\"std:float\")
Ch = import(\"std:char\")
Sd = import(\"std:seed\")
main: () -> Int = () =>
  let @Some(n) = I.parse(\"40\") else 0 in
  let @Some(f) = F.parse(\"2.5\") else 0 in
  let @Some(c) = Ch.fromInt(65) else 0 in
  let s = Sd.next(Sd.fromInt(42)) in
  if Ch.isAlpha(c) && s.result == 13679457532755275413 then n + F.floor(f) else 0"))))

(test stdlib-prelude-no-shadow-and-cache-merge
  (is (eq :duplicate-definition
          (castam::diagnostic-code
           (stdlib-check-project
            "List = Int
main: () -> Int = () => 0"))))
  (is (eq :duplicate-definition
          (castam::diagnostic-code
           (stdlib-check-project
            "contains: (String, String) -> Bool
contains = (a, b) => True
main: () -> Bool = () => contains(\"a\", \"b\")"))))
  (is (eq :duplicate-definition
          (castam::diagnostic-code
           (stdlib-check-project
            "mapList: Int = 1
main: () -> Int = () => mapList"))))
  (clrhash castam::*module-analysis-cache*)
  (is (equal "3"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Nat = () => Str.length(\"abc\")")))
  (is (equal "True"
             (stdlib-format-project
              "Arr = import(\"std:array\")
Str = import(\"std:string\")
xs: Array(1, Int) = Arr.fromVect([10])
ys: Array(2, Int) = Arr.fromVect([20, 30])
joined: Array(3, Int) = Arr.concat(xs, ys)
main: () -> Bool = () =>
  let @Some(v) = Arr.getAt(joined, 2) else False in
  let @Some(idx) = Str.indexOf(\"banana\", \"na\") else False in
  v == 30 &&
  Arr.length(joined) == 3 &&
  Str.contains(\"foobar\", \"oba\") &&
  Str.concat([\"x\", \"y\"]) == \"xy\" &&
  idx == 2"))))

(test stdlib-std-set-and-list-core
  (is (equal "3"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> Nat = () =>
  let s = Set.fromList<Int>([3, 1, 2, 2, 1]) in
  length(Set.delete<Int>(Set.insert<Int>(s, 4), 1))")))
  (is (equal "True"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> Bool = () =>
  let s = Set.fromList<Int>([1, 2, 3]) in
  Set.member<Int>(Set.intersection<Int>(s, Set.fromList<Int>([2, 3, 5])), 2)")))
  (is (equal "7"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "main: () -> Int = () =>
  let xs = appendList<Int>([1], [2, 3]) in
  let ys = mapList<Int, Int>(reverse<Int>(xs), (x) => x + 1) in
  foldl<Int, Int>(take<Int>(ys, 2), 0, (acc, x) => acc + x)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stdlib-core-sort
  (is (equal "[1, 2, 3, 3, 5, 7, 9]"
             (stdlib-format-source
              "main: () -> List(Int) = () => sort<Int>([5, 3, 9, 1, 3, 7, 2])")))
  (is (equal "[\"a\", \"a\", \"b\", \"c\"]"
             (stdlib-format-source
              "main: () -> List(String) = () => sort<String>([\"b\", \"a\", \"c\", \"a\"])")))
  (is (equal "[9, 7, 5, 3, 3, 2, 1]"
             (stdlib-format-source
              "main: () -> List(Int) = () => sortBy<Int>([5, 3, 9, 1, 3, 7, 2], (x, y) => x > y)")))
  (is (equal "[2, 1]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  mapList<Pair(Int, Int), Int>(
    sortOn<Pair(Int, Int), Int>(
      [{ first = 1, second = 3 }, { first = 2, second = 1 }],
      (p) => p.second),
    (p) => p.first)"))))

(test stdlib-std-containers
  (is (equal "42"
             (stdlib-format-module
              "std:map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(empty<Int, Int>(), 1, 42) in
  let @Some(v) = lookup<Int, Int>(m, 1) else 0 in v")))
  (is (equal "20"
             (stdlib-format-module
              "std:sequence"
              "main: () -> Int = () =>
  let s = fromList<Int>([10, 20, 30]) in
  let @Some(v) = index<Int>(s, 1) else 0 in v")))
  (is (equal "1"
             (stdlib-format-module
              "std:queue"
              "main: () -> Int = () =>
  let q = push<Int>(push<Int>(empty<Int>(), 1), 2) in
  let @Some(v) = head<Int>(q) else 0 in v")))
  (is (equal "2"
             (stdlib-format-module
              "std:stack"
              "main: () -> Int = () =>
  let s = push<Int>(push<Int>(empty<Int>(), 1), 2) in
  let @Some(v) = head<Int>(s) else 0 in v")))
  (is (equal "3"
             (stdlib-format-module
              "std:deque"
              "main: () -> Int = () =>
  let d = pushBack<Int>(pushFront<Int>(empty<Int>(), 1), 3) in
  let @Some(r) = popBack<Int>(d) else 0 in
  r.value")))
  (is (equal "1"
             (stdlib-format-module
              "std:heap"
              "main: () -> Int = () =>
  let h = fromList<Int>([3, 1, 2]) in
  let @Some(v) = head<Int>(h) else 0 in v")))
  (is (equal "2"
             (stdlib-format-project
              "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
main: () -> Nat = () =>
  length(HS.fromList<Int>([1, 2, 2]))")))
  (is (equal "9"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(empty<Int, Int>(), 1, 9) in
  let @Some(v) = lookup<Int, Int>(m, 1) else 0 in v")))
  (is (equal "30"
             (stdlib-format-module
              "std:list-zipper"
              "main: () -> Int = () =>
  let z = fromList<Int>([10, 20, 30], 1) in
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
  (is (equal "\"'b'\""
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "Str = import(\"std:string\")
main: () -> String = () =>
  let @Some(c) = Str.charAt(\"abc\", 1) else \"?\" in
  show(c)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "3"
             (stdlib-format-project
              "Set = import(\"std:set\")
main: () -> Nat = () => length(\"abc\")")))
  (is (equal "3"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "Str = import(\"std:string\")
main: () -> Nat = () =>
  let ws = Str.words(\"a b c\") in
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
                       "Arr = import(\"std:array\")
arr: Array(3, Int) = [10, 20, 30]
main: () -> Int = () =>
  let @Some(i) = integerToFin(1, 3) else 0 in
  Arr.at(arr, i)")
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
                       "Arr = import(\"std:array\")
main: () -> Array(5, Int) = () =>
  Arr.concat<Int, 2, 3>([1, 2], [3, 4, 5])")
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
  (is (equal "[7, 7]"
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
  (is (equal "[2, 4, 6]"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(3, Int) = () =>
  mapVect<Int, Int>(v, (x) => x * 2)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "[2, 3]"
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
  (is (equal "[11, 22]"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "a: Vect(2, Int) = [1, 2]
b: Vect(2, Int) = [10, 20]
main: () -> Vect(2, Int) = () =>
  zipWithVect<Int, Int, Int>(a, b, (x, y) => x + y)")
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
                       "Str = import(\"std:string\")
main: () -> String = () =>
  Str.fromChars(Str.toChars(\"abc\"))")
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
                       "Str = import(\"std:string\")
main: () -> String = () =>
  Str.substring(\"abcd\", 1, 2)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
  (is (equal "2"
             (let ((root (stdlib-temp-directory)))
               (unwind-protect
                    (progn
                      (stdlib-write-file
                       root "main.ctm"
                       "Str = import(\"std:string\")
main: () -> Nat = () =>
  let ls = Str.lines(\"a\\nb\") in
  lengthList<String>(ls)")
                      (let ((result (castam:run-project root :module "main")))
                        (if (castam::diagnostic-p result)
                            (list :diagnostic
                                  (castam::diagnostic-code result)
                                  (castam::diagnostic-message result))
                            (castam::oracle-format-value result))))
                 (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(test stdlib-high-order-interface-methods
  (is (equal "[2, 3]"
             (stdlib-format-source
              "main: () -> List(Int) = () => map([1, 2], (x: Int) => x + 1)")))
  (is (equal "[2, 4]"
             (stdlib-format-source
              "main: () -> List(Int) = () => map([1, 2], `_ * 2`)")))
  (is (equal "Some(2)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () => map(Some(1) as Maybe(Int), (x: Int) => x + 1)")))
  (is (equal "[1, 1, 2, 2]"
             (stdlib-format-source
              "main: () -> List(Int) = () => flatMap([1, 2], (x: Int) => [x, x])")))
  (is (equal "Some(2)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () =>
  flatMap(Some(1) as Maybe(Int), (x: Int) => Some(x + 1) as Maybe(Int))")))
  (is (equal "[4, 6]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  zipWith([1, 2], [3, 4], (x: Int, y: Int) => x + y)")))
  (is (equal "[2, 3]"
             (stdlib-format-source
              "main: () -> List(Int) = () => map<List, Int, Int>([1, 2], (x) => x + 1)")))
  (is (equal "[1, 2]"
             (stdlib-format-source
              "main: () -> List(Int) = () => flatMap<List, Int, Int>([1, 2], (x) => [x])")))
  (is (equal "[4, 6]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  zipWith<List, Int, Int, Int>([1, 2], [3, 4], (x, y) => x + y)")))
  (is (equal "[2, 3]"
             (stdlib-format-source
              "main: () -> List(Int) = () => ap([`_ + 1`], [1, 2])")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  map(Ok(1) as Result(Int, String), (x: Int) => x + 1)")))
  (is (equal "Err(\"bad\")"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  map(Err(\"bad\") as Result(Int, String), (x: Int) => x + 1)")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  flatMap(Ok(1) as Result(Int, String), (x: Int) => Ok(x + 1) as Result(Int, String))")))
  (is (equal "Ok(1)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () => pure(1)")))
  (is (equal "Ok(2)"
             (stdlib-format-source
              "main: () -> Result(Int, String) = () =>
  ap(pure((x: Int) => x + 1), pure(1))")))
  (is (equal "[2, 4, 6]"
             (stdlib-format-source
              "v: Vect(3, Int) = [1, 2, 3]
main: () -> Vect(3, Int) = () => map(v, (x: Int) => x * 2)")))
  (is (equal "[4, 6]"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () =>
  zipWith([1, 2], [3, 4], (x: Int, y: Int) => x + y)")))
  (is (equal "[1, 1]"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () => pure(1)")))
  (is (equal "[2, 3]"
             (stdlib-format-source
              "main: () -> Vect(2, Int) = () =>
  ap(pure((x: Int) => x + 1), [1, 2])")))
  (is (eq :no-instance
          (elab-code
           "Box = (A: Type) => choice { MkBox(A) }
f: <A: Type>(Box(A)) -> Box(A) = <A>(x) => map(x, (y: A) => y)"))))

(test stdlib-string-char-and-show-apis
  (is (equal "[\"a\", \"b\", \"c\"]"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> List(String) = () => Str.split(\"a,b,c\", \",\")")))
  (is (equal "\"a-b-c\""
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> String = () => Str.join([\"a\", \"b\", \"c\"], \"-\")")))
  (is (equal "\"hi\""
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> String = () => Str.trim(\"  hi \\t\")")))
  (is (equal "True"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Bool = () => Str.startsWith(\"foobar\", \"foo\")")))
  (is (equal "False"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Bool = () => Str.startsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Bool = () => Str.endsWith(\"foobar\", \"bar\")")))
  (is (equal "True"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Bool = () => Str.contains(\"foobar\", \"oba\")")))
  (is (equal "\"ABC\""
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> String = () => Str.toUpper(\"aBc\")")))
  (is (equal "\"abc\""
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> String = () => Str.toLower(\"aBc\")")))
  (is (equal "'a'"
             (stdlib-format-source "main: () -> Char = () => 'a'")))
  (is (equal "'\\n'"
             (stdlib-format-source "main: () -> Char = () => '\\n'")))
  (is (equal "Some('b')"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> Maybe(Char) = () => Str.charAt(\"abc\", 1)")))
  (is (equal "True"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Bool = () => Ch.isDigit('7')")))
  (is (equal "True"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Bool = () => Ch.isAlpha('Z')")))
  (is (equal "True"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Bool = () => Ch.isSpace(' ')")))
  (is (equal "'A'"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Char = () => Ch.toUpper('a')")))
  (is (equal "'a'"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Char = () => Ch.toLower('A')")))
  (is (equal "\"42\""
             (stdlib-format-source "main: () -> String = () => show(42)")))
  (is (equal "\"True\""
             (stdlib-format-source "main: () -> String = () => show(True)")))
  (is (equal "\"\\\"abc\\\"\""
             (stdlib-format-source "main: () -> String = () => show(\"abc\")")))
  (is (equal "\"'x'\""
             (stdlib-format-source
              "main: () -> String = () => show('x')")))
  (is (equal "20"
             (stdlib-format-source
              "v: Vect(3, Int) = [10, 20, 30]
main: () -> Int = () => getSizedVect({ n = 3, vec = v }, 1)"))))

(test stdlib-show-instances
  (is (equal "True"
             (stdlib-format-project
              "Arr = import(\"std:array\")
Str = import(\"std:string\")
n: Nat = 7
u: Unit = {}
v: Vect(2, Int) = [1, 2]
a: Array(2, Int) = Arr.fromVect(v)
m: Maybe(Int) = None
s: Maybe(Int) = Some(1)
e: IOError = NotFound(\"x\")
line: ReadLine = Failed(e)
r: Result(Int, Int) = Err(3)
okv: Result(Int, Int) = Ok(3)
main: () -> Bool = () =>
  show(n) == \"7\" &&
  show(u) == \"{}\" &&
  show(v) == \"[1, 2]\" &&
  show(a) == \"[1, 2]\" &&
  show([1, 2, 3]) == \"[1, 2, 3]\" &&
  show(s) == \"Some(1)\" &&
  show(m) == \"None\" &&
  show(okv) == \"Ok(3)\" &&
  show(r) == \"Err(3)\" &&
  Str.startsWith(show(e), \"NotFound\") &&
  Str.startsWith(show(line), \"Failed(NotFound\")")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => show(\"a\\nb\") == \"\\\"a\\\\nb\\\"\"")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => show(\"a\\\"b\") == \"\\\"a\\\\\\\"b\\\"\"")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => show('\\n') == \"'\\\\n'\"")))
  (is (equal "\"2\""
             (stdlib-format-source
              "f: Fin(3) = 2
main: () -> String = () => show(f)")))
)

(test stdlib-tree-zipper-module
  (is (equal "2"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () => treeValue(focus(fromTree(t)))")))
  (is (equal "3"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = fromTree(t) in
  let @Some(z1) = down(z) else 0 in
  let @Some(z2) = right(z1) else 0 in
  treeValue(focus(z2))")))
  (is (equal "2"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = fromTree(t) in
  let @Some(z1) = down(z) else 0 in
  let @Some(z2) = right(z1) else 0 in
  let @Some(z3) = up(z2) else 0 in
  treeValue(focus(z3))")))
  (is (equal "1"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = fromTree(t) in
  let @Some(z1) = down(z) else 0 in
  let @Some(z2) = right(z1) else 0 in
  let @Some(z3) = left(z2) else 0 in
  treeValue(focus(z3))")))
  (is (equal "9"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = fromTree(t) in
  let @Some(z1) = down(z) else 0 in
  let @Some(z2) = right(z1) else 0 in
  let updated = update(z2, node(leaf(), 9, leaf())) in
  treeValue(focus(updated))")))
  (is (equal "9"
             (stdlib-format-module
              "std:tree-zipper"
              "treeValue: (Tree(Int)) -> Int = t => t |> ( (@Leaf) => 0 <| (@Node(_, v, _)) => v )
t: Tree(Int) = node(node(leaf(), 1, leaf()), 2, node(leaf(), 3, leaf()))
main: () -> Int = () =>
  let z = fromTree(t) in
  let @Some(z1) = down(z) else 0 in
  let updated = update(z1, node(leaf(), 9, leaf())) in
  let rebuilt = toTree(updated) in
  let @Some(z2) = down(fromTree(rebuilt)) else 0 in
  treeValue(focus(z2))")))
  (is (equal "7"
             (stdlib-format-module
              "std:tree-zipper"
              "main: () -> Int = () =>
  down(fromTree(leaf<Int>())) |> ( (@Some(_)) => 0 <| (@None) => 7 )")))
  (is (equal "[10, 99, 30]"
             (stdlib-format-module
              "std:list-zipper"
              "main: () -> List(Int) = () =>
  fromList<Int>([10, 20, 30], 1) |> (
    (@Some(z)) => toList<Int>(update<Int>(z, 99))
    <| (@None) => Nil
  )"))))

(test stdlib-container-exports-and-instances
  (is (equal "2"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> Nat = () =>
  let s = Set.fromList<Int>([1, 2, 3]) in
  length(Set.difference<Int>(s, Set.fromList<Int>([2])))")))
  (is (equal "True"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> Bool = () =>
  let s = Set.union<Int>(Set.fromList<Int>([1, 2]), Set.fromList<Int>([2, 3])) in
  Set.member<Int>(s, 3) == True")))
  (is (equal "[42]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(Int) = () =>
  let m = insert<Int, Int>(empty<Int, Int>(), 1, 41) in
  let m2 = insert<Int, Int>(m, 2, 42) in
  let m3 = delete<Int, Int>(m2, 1) in
  if member<Int, Int>(m3, 1) then Nil else values<Int, Int>(m3)")))
  (is (equal "7"
             (stdlib-format-module
              "std:map"
              "d: Dict(Int, Int) = insert<Int, Int>(empty<Int, Int>(), 1, 7)
main: () -> Int = () =>
  toList<Int, Int>(d) |> ( (@Cons(p, _)) => p.second <| (@Nil) => 0 )")))
  (is (equal "[3, 1, 2]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Int) = () =>
  let s = snoc<Int>(cons<Int>(empty<Int>(), 1), 2) in
  let s2 = cons<Int>(s, 3) in
  toList<Int>(s2)")))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let parts = splitAt<Int>(s, 2) in
  toList<Int>(parts.left)")))
  (is (equal "[11, 22]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Int) = () =>
  let a = fromList<Int>([1, 2]) in
  let b = fromList<Int>([10, 20]) in
  toList<Int>(Zip.zipWith<Sequence, Int, Int, Int>(a, b, (x, y) => x + y))")))
  (is (equal "2"
             (stdlib-format-module
              "std:sequence"
              "main: () -> Nat = () =>
  let s = cons<Int>(cons<Int>(empty<Int>(), 2), 1) in
  length(s)")))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:queue"
              "main: () -> List(Int) = () =>
  let q = append<Int>(push<Int>(empty<Int>(), 1), push<Int>(empty<Int>(), 2)) in
  toList<Int>(q)")))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(push<Int>(fromList<Int>([0]), 1), 2) in
  tail<Int>(q) |> ( (@Some(q2)) => toList<Int>(q2) <| (@None) => Nil )")))
  (is (equal "[2, 3]"
             (stdlib-format-module
              "std:deque"
              "main: () -> List(Int) = () =>
  let d = pushBack<Int>(pushFront<Int>(empty<Int>(), 1), 2) in
  let d2 = pushBack<Int>(d, 3) in
  popFront<Int>(d2) |> (
    (@Some(p)) => toList<Int>(append<Int>(p.next, fromList<Int>(Nil)))
    <| (@None) => Nil
  )")))
  (is (equal "2"
             (stdlib-format-module
              "std:deque"
              "main: () -> Int = () =>
  let d = pushFront<Int>(pushBack<Int>(empty<Int>(), 2), 1) in
  popBack<Int>(d) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "[3, 2, 1]"
             (stdlib-format-module
              "std:stack"
              "main: () -> List(Int) = () =>
  let s = push<Int>(push<Int>(push<Int>(empty<Int>(), 1), 2), 3) in
  toList<Int>(s)")))
  (is (equal "1"
             (stdlib-format-module
              "std:stack"
              "main: () -> Int = () =>
  let s = fromList<Int>([1, 2]) in
  pop<Int>(s) |> ( (@Some(p)) => p.value <| (@None) => 0 )")))
  (is (equal "1"
             (stdlib-format-module
              "std:heap"
              "main: () -> Int = () =>
  let h = merge<Int>(insert<Int>(empty<Int>(), 3), insert<Int>(empty<Int>(), 1)) in
  let @Some(v) = head<Int>(h) else 0 in
  v")))
  (is (equal "[2, 3]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = fromList<Int>([3, 1, 2]) in
  tail<Int>(h) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )")))
  (is (equal "[3, 2]"
             (stdlib-format-project
              "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
main: () -> List(Int) = () =>
  let s = HS.insert<Int>(HS.insert<Int>(HS.empty<Int>(), 1), 2) in
  let s2 = HS.delete<Int>(s, 1) in
  HS.toList<Int>(HS.union<Int>(s2, HS.fromList<Int>([3])))")))
  (is (equal "9"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> Int = () =>
  let m = insert<Int, Int>(empty<Int, Int>(), 1, 7) in
  let m2 = delete<Int, Int>(insert<Int, Int>(m, 2, 9), 1) in
  let @Some(v) = lookup<Int, Int>(m2, 2) else 0 in
  if member<Int, Int>(m2, 1) then 99 else v")))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> List(Int) = () =>
  let m = fromList<Int, Int>([{ first = 2, second = 20 }, { first = 1, second = 10 }]) in
  sort<Int>(keys<Int, Int>(m))")))
  (is (equal "2"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> Nat = () =>
  let m = fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]) in
  length(m)")))
  (is (equal "[2, 3, 1]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3]) in
  let @Some(h) = head<Sequence(Int), Int>(s) else Nil in
  let @Some(t) = tail<Sequence(Int)>(s) else Nil in
  toList<Int>(append<Sequence(Int)>(t, fromList<Int>([h])))")))
  (is (equal "[2, 1]"
             (stdlib-format-module
              "std:queue"
              "main: () -> List(Int) = () =>
  let q = push<Int>(push<Int>(empty<Int>(), 1), 2) in
  let @Some(h) = Head.head<Queue(Int), Int>(q) else Nil in
  let @Some(t) = Tail.tail<Queue(Int)>(q) else Nil in
  toList<Int>(Append.append<Queue(Int)>(t, push<Int>(empty<Int>(), h)))")))
  (is (equal "[99, 10, 20]"
             (stdlib-format-module
              "std:stack"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([10, 20]) in
  let p = push<Int>(s, 99) in
  toList<Int>(append<Int>(p, fromList<Int>(Nil)))"))))



(test stdlib-heap-comparator-api
  (is (equal "[3, 2, 1]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = fromListBy<Int>((a: Int, b: Int) => a > b, [3, 1, 2]) in
  let h2 = insert<Int>(h, 4) in
  tail<Int>(h2) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )")))
  (is (equal "[2, 1]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = emptyBy<Int>((a: Int, b: Int) => a > b) in
  toList<Int>(insert<Int>(insert<Int>(h, 1), 2))")))
  (is (equal "[2, 1]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = emptyOn<Int, Int>((x: Int) => -x) in
  toList<Int>(insert<Int>(insert<Int>(h, 1), 2))")))
  (is (equal "3"
             (stdlib-format-module
              "std:heap"
              "main: () -> Int = () =>
  let pairs = mapList<Int, Pair(Int, Int)>(
    [1, 2, 3],
    (x: Int) => { first = x, second = 100 - x }
  ) in
  let h = fromListOn<Pair(Int, Int), Int>(
    (p: Pair(Int, Int)) => p.second,
    pairs
  ) in
  head<Pair(Int, Int)>(h) |> ( (@Some(p)) => p.first <| (@None) => 0 )")))
  (is (equal "[10, 20, 30]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = fromListBy<Pair(Int, Int)>(
    (a: Pair(Int, Int), b: Pair(Int, Int)) => a.first < b.first,
    [{ first = 1, second = 10 }, { first = 1, second = 20 }, { first = 2, second = 30 }]
  ) in
  sort<Int>(mapList<Pair(Int, Int), Int>(toList<Pair(Int, Int)>(h), (p: Pair(Int, Int)) => p.second))")))
  (is (equal "[9, 7, 5, 2, 1]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = fromListBy<Int>((a: Int, b: Int) => a > b, [5, 2, 9]) in
  toList<Int>(merge<Int>(h, fromList<Int>([7, 1])))"))))

(test stdlib-custom-order-and-equality
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () =>
  containsBy<Int>([8, 11], (a: Int, b: Int) => a % 2 == b % 2, 3)")))
  (is (equal "[7, 5, 3, 1]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  insertSortedBy<Int>([7, 3, 1], (a: Int, b: Int) => a > b, 5)")))
  (is (equal "[[3, 2, 1], [4, 3, 1], [30], [2, 1]]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(List(Int)) = () =>
  let desc = fromListBy<Int, Int>(
    (a: Int, b: Int) => a > b,
    [{ first = 1, second = 10 }, { first = 3, second = 30 }, { first = 2, second = 20 }]
  ) in
  let m2 = insert<Int, Int>(delete<Int, Int>(desc, 2), 4, 40) in
  let on = fromListOn<Int, Int, Int>(
    (x: Int) => -x,
    [{ first = 1, second = 10 }, { first = 2, second = 20 }]
  ) in
  let @Some(v) = lookup<Int, Int>(m2, 3) else Nil in
  [keys<Int, Int>(desc), keys<Int, Int>(m2), [v], keys<Int, Int>(on)]")))
  (is (equal "[[2, 1], [2, 1]]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(List(Int)) = () =>
  let a = insert<Int, Int>(insert<Int, Int>(emptyBy<Int, Int>((x: Int, y: Int) => x > y), 2, 20), 1, 10) in
  let b = insert<Int, Int>(insert<Int, Int>(emptyOn<Int, Int, Int>((x: Int) => -x), 2, 20), 1, 10) in
  [keys<Int, Int>(a), keys<Int, Int>(b)]")))
  (is (equal "[[3, 2, 1], [4, 2, 1], [5, 4, 2, 1], [4, 1], [2, 1], [3, 2, 1]]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(List(Int)) = () =>
  let desc = Set.fromListBy<Int>((a: Int, b: Int) => a > b, [1, 3, 2]) in
  let d2 = Set.delete<Int>(Set.insert<Int>(desc, 4), 3) in
  let u = Set.union<Int>(d2, Set.fromList<Int>([5, 1])) in
  let i = Set.intersection<Int>(u, Set.fromListBy<Int>((a: Int, b: Int) => a > b, [1, 4, 6])) in
  let d = Set.difference<Int>(u, Set.fromListBy<Int>((a: Int, b: Int) => a > b, [4, 5])) in
  let on = Set.fromListOn<Int, Int>((x: Int) => -x, [1, 2, 3]) in
  [Set.toList<Int>(desc), Set.toList<Int>(d2), Set.toList<Int>(u), Set.toList<Int>(i), Set.toList<Int>(d), Set.toList<Int>(on)]")))
  (is (equal "[[2, 1], [2, 1]]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(List(Int)) = () =>
  let a = Set.insert<Int>(Set.insert<Int>(Set.emptyBy<Int>((x: Int, y: Int) => x > y), 2), 1) in
  let b = Set.insert<Int>(Set.insert<Int>(Set.emptyOn<Int, Int>((x: Int) => -x), 2), 1) in
  [Set.toList<Int>(a), Set.toList<Int>(b)]")))
  (is (equal "[True, True, False]"
             (stdlib-format-module
              "std:hash-map"
              "Str = import(\"std:string\")
same: (String, String) -> Bool = (a, b) => Str.toLower(a) == Str.toLower(b)
hashKey: String -> Int = s => hash(Str.toLower(s))
main: () -> List(Bool) = () =>
  let m = insert<String, Int>(insert<String, Int>(emptyBy<String, Int>(same, hashKey), \"a\", 1), \"B\", 2) in
  let m2 = insert<String, Int>(m, \"A\", 9) in
  let m3 = delete<String, Int>(m2, \"b\") in
  [lookup<String, Int>(m2, \"a\") |> ( (@Some(x)) => x == 9 <| (@None) => False ),
   member<String, Int>(m3, \"a\"),
   member<String, Int>(m3, \"b\")]")))
  (is (equal "True"
             (stdlib-format-module
              "std:hash-map"
              "Str = import(\"std:string\")
same: (String, String) -> Bool = (a, b) => Str.toLower(a) == Str.toLower(b)
hashKey: String -> Int = s => hash(Str.toLower(s))
main: () -> Bool = () =>
  let m = fromListBy<String, Int>(
    same,
    hashKey,
    [{ first = \"B\", second = 2 }, { first = \"b\", second = 3 }]
  ) in
  lookup<String, Int>(m, \"b\") |> ( (@Some(x)) => x == 2 <| (@None) => False )")))
  (is (equal "[True, False, True, False]"
             (stdlib-format-project
              "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
Str = import(\"std:string\")
same: (String, String) -> Bool = (a, b) => Str.toLower(a) == Str.toLower(b)
hashKey: String -> Int = s => hash(Str.toLower(s))
main: () -> List(Bool) = () =>
  let s = HS.fromListBy<String>(same, hashKey, [\"A\", \"a\", \"B\"]) in
  [HS.member<String>(s, \"b\"),
   HS.member<String>(s, \"c\"),
   HS.member<String>(HS.insert<String>(s, \"C\"), \"c\"),
   HS.member<String>(HS.delete<String>(s, \"A\"), \"a\")]"))))

(defun stdlib-listable-source (source)
  (concatenate 'string
               "asList: <T: Type, A: Type | Listable(T, A)>(T) -> List(A)
asList = <T: Type, A: Type | Listable(T, A)>(x) => Listable.toList<T, A>(x)
"
               source))

(test stdlib-listable-core-and-module-instances
  (is (equal "[1, 2]"
             (stdlib-format-source
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList([1, 2])"))))
  (is (equal "['a', 'b']"
             (stdlib-format-source
              (stdlib-listable-source
               "main: () -> List(Char) = () => asList(\"ab\")"))))
  (is (equal "[1, 2, 3]"
             (stdlib-format-source
              (stdlib-listable-source
               "v: Vect(3, Int) = [1, 2, 3]
main: () -> List(Int) = () => asList(v)"))))
  (is (equal "[4, 5]"
             (stdlib-format-project
              (concatenate
               'string
               "Arr = import(\"std:array\")
"
               (stdlib-listable-source
                "v: Vect(2, Int) = [4, 5]
a: Array(2, Int) = Arr.fromVect(v)
main: () -> List(Int) = () => asList(a)")))))
  (is (equal "[1, 2, 3]"
             (stdlib-format-project
              (concatenate
               'string
               "Set = import(\"std:set\")
import impl \"std:set\"
"
               (stdlib-listable-source
                "main: () -> List(Int) = () => asList(Set.fromList<Int>([3, 1, 2]))")))))
  (is (equal "[{\"a\", 2}]"
             (stdlib-format-module
              "std:map"
              (stdlib-listable-source
               "m: Map(String, Int) = fromList<String, Int>([{ first = \"a\", second = 2 }])
main: () -> List(Pair(String, Int)) = () => asList(m)"))))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:queue"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:deque"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:stack"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "[1, 2]"
             (stdlib-format-module
              "std:sequence"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([1, 2]))"))))
  (is (equal "[1, 2, 3]"
             (stdlib-format-module
              "std:heap"
              (stdlib-listable-source
               "main: () -> List(Int) = () => asList(fromList<Int>([3, 1, 2]))"))))
  (is (equal "[3, 2, 1]"
             (stdlib-format-project
              (concatenate
               'string
               "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
"
               (stdlib-listable-source
                "main: () -> List(Int) = () => asList(HS.fromList<Int>([1, 2, 3]))")))))
  (is (equal "[{1, \"a\"}]"
             (stdlib-format-module
              "std:hash-map"
              (stdlib-listable-source
               "m: HashMap(Int, String) = fromList<Int, String>([{ first = 1, second = \"a\" }])
main: () -> List(Pair(Int, String)) = () => asList(m)"))))
  (is (equal "[10, 20, 30]"
             (stdlib-format-module
              "std:list-zipper"
              (stdlib-listable-source
               "main: () -> List(Int) = () =>
  fromList<Int>([10, 20, 30], 1) |> ( (@Some(z)) => asList(z) <| (@None) => Nil )")))))

(test stdlib-finger-tree
  (is (equal "[0, 1, 2, 3, 4, 6]"
             (stdlib-format-module
              "std:finger-tree"
              "main: () -> List(Int) = () =>
  let t = append<Int>(fromList<Int>([0, 1, 2]), fromList<Int>([3, 4])) in
  let t2 = snoc<Int>(cons<Int>(t, 5), 6) in
  tail<Int>(t2) |> ( (@Some(r)) => toList<Int>(r) <| (@None) => Nil )"
              :import-impl nil)))
  (is (equal "Some(30)"
             (stdlib-format-module
              "std:finger-tree"
              "main: () -> Maybe(Int) = () => index<Int>(fromList<Int>([10, 20, 30, 40]), 2)"
              :import-impl nil)))
  (is (equal "None"
             (stdlib-format-module
              "std:finger-tree"
              "main: () -> Maybe(Int) = () => index<Int>(fromList<Int>([10, 20, 30, 40]), 4)"
              :import-impl nil)))
  (is (equal "5"
             (stdlib-format-module
              "std:finger-tree"
              "main: () -> Nat = () =>
  length<Int>(append<Int>(fromList<Int>([1, 2]), fromList<Int>([3, 4, 5])))"
              :import-impl nil)))
  (is (equal "[1, 2, 3, 4, 5]"
             (stdlib-format-module
              "std:finger-tree"
              "main: () -> List(Int) = () =>
  let parts = splitAt<Int>(fromList<Int>([1, 2, 3, 4, 5]), 3) in
  appendList<Int>(toList<Int>(parts.left), toList<Int>(parts.right))"
              :import-impl nil))))

(test stdlib-sequence-and-heap-with-fingertree
  (is (equal "3"
             (stdlib-format-module
              "std:sequence"
              "main: () -> Int = () =>
  let s = append<Sequence(Int)>(fromList<Int>([1, 2, 3, 4]), fromList<Int>([5, 6])) in
  index<Int>(s, 2) |> ( (@Some(x)) => x <| (@None) => 0 )")))
  (is (equal "[1, 2, 3, 4]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Int) = () =>
  let s = fromList<Int>([1, 2, 3, 4, 5]) in
  let parts = splitAt<Int>(s, 4) in
  toList<Int>(parts.left)")))
  (is (equal "[2, 4, 5]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Int) = () =>
  let h = merge<Int>(fromList<Int>([5, 1]), fromList<Int>([4, 2])) in
  tail<Int>(h) |> ( (@Some(t)) => toList<Int>(t) <| (@None) => Nil )"))))

(test stdlib-qualified-core-names
  (is (castam::checked-program-p
       (castam:check-source "main: () -> std.Bool = () => True")))
  (is (equal "[2, 3]"
             (castam::oracle-format-value
              (castam:run-source
               "main: () -> List(Int) = () =>
  std.mapList<Int, Int>([1, 2], (x) => x + 1)")))))

(test stdlib-typeclass-instances
  (is (equal "[True, False, True]"
             (stdlib-format-source
              "main: () -> List(Bool) = () =>
  [[1, 2] == [1, 2], [1] == [2], sort<Bool>([True, False, True]) == [False, True, True]]")))
  (is (equal "[[1], [1, 2], [2]]"
             (stdlib-format-source
              "xs: List(List(Int)) = [[2], [1, 2], [1]]
main: () -> List(List(Int)) = () => sort(xs)")))
  (is (equal "[True, True, True, True, True, True, True, True, False, True, True]"
             (stdlib-format-project
              "Arr = import(\"std:array\")
s: Maybe(Int) = Some(1)
n1: Maybe(Int) = None
n2: Maybe(Int) = None
ok1: Result(Int, String) = Ok(3)
ok2: Result(Int, String) = Ok(3)
er1: Result(Int, String) = Err(\"x\")
er2: Result(Int, String) = Err(\"x\")
p1: Pair(Int, String) = { first = 1, second = \"a\" }
p2: Pair(Int, String) = { first = 1, second = \"a\" }
v1: Vect(2, Int) = [1, 2]
v2: Vect(2, Int) = [1, 2]
arr: Array(2, Int) = Arr.fromVect(v1)
e1: IOError = NotFound(\"x\")
e2: IOError = NotFound(\"y\")
l1: ReadLine = Eof
u: Unit = {}
main: () -> List(Bool) = () =>
  [s == s, n1 == n2, ok1 == ok2, er1 == er2, p1 == p2, v1 == v2, arr == arr, e1 == e1, e1 == e2, l1 == Eof, u == {}]")))
  (is (equal "[1, 2, 3]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(Nat) = () =>
  Set.toList<Nat>(Set.fromList<Nat>([3, 1, 2, 2]))")))
  (is (equal "[1, 2, 3]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(Nat) = () =>
  keys<Nat, Int>(fromList<Nat, Int>([{ first = 2, second = 20 }, { first = 3, second = 30 }, { first = 1, second = 10 }]))")))
  (is (equal "True"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> Bool = () =>
  let m = insert<Nat, Int>(insert<Nat, Int>(empty<Nat, Int>(), 1, 10), 2, 20) in
  lookup<Nat, Int>(m, 2) |> ( (@Some(v)) => v == 20 <| (@None) => False )")))
  (is (equal "True"
             (stdlib-format-module
              "std:hash-map"
              "k: Int8 = 3
main: () -> Bool = () =>
  let m = insert<Int8, Int>(empty<Int8, Int>(), k, 30) in
  member<Int8, Int>(m, k)")))
  (is (equal "True"
             (stdlib-format-module
              "std:hash-map"
              "p: Pair(Int, Int) = { first = 1, second = 2 }
main: () -> Bool = () =>
  let m = insert<Pair(Int, Int), Int>(empty<Pair(Int, Int), Int>(), p, 9) in
  member<Pair(Int, Int)>(m, p)")))
  (is (equal "True"
             (stdlib-format-module
              "std:hash-map"
              "xs: List(Int) = [1, 2, 3]
main: () -> Bool = () =>
  let m = insert<List(Int), Int>(empty<List(Int), Int>(), xs, 5) in
  member<List(Int)>(m, xs)")))
  (is (equal "True"
             (stdlib-format-source
              "p: Pair(Int, String) = { first = 1, second = \"x\" }
main: () -> Bool = () => show(p) == \"{ first = 1, second = \\\"x\\\" }\""))))

(test stdlib-list-helpers
  (is (equal "[Some(20), None]"
             (stdlib-format-source
              "main: () -> List(Maybe(Int)) = () =>
  [getAt<Int>([10, 20, 30], 1), getAt<Int>([10, 20, 30], 5)]")))
  (is (equal "Some(3)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () =>
  find<Int>([1, 2, 3, 4], (x: Int) => x > 2)")))
  (is (equal "Some(2)"
             (stdlib-format-source
              "main: () -> Maybe(Nat) = () =>
  findIndex<Int>([1, 2, 3, 4], (x: Int) => x > 2)")))
  (is (equal "Some(1)"
             (stdlib-format-source
              "main: () -> Maybe(Nat) = () =>
  indexOf<Int>([10, 20, 30], 20)")))
  (is (equal "Some(3)"
             (stdlib-format-source
              "main: () -> Maybe(Int) = () =>
  lastList<Int>([1, 2, 3])")))
  (is (equal "Some([1, 2])"
             (stdlib-format-source
              "main: () -> Maybe(List(Int)) = () =>
  initList<Int>([1, 2, 3])")))
  (is (equal "[[2, 4], [1, 3]]"
             (stdlib-format-source
              "main: () -> List(List(Int)) = () =>
  let p = partition<Int>([1, 2, 3, 4], (x: Int) => x % 2 == 0) in
  [p.matching, p.rest]")))
  (is (equal "[[1, 2], [3, 2]]"
             (stdlib-format-source
              "main: () -> List(List(Int)) = () =>
  let p = span<Int>([1, 2, 3, 2], (x: Int) => x < 3) in
  [p.matching, p.rest]")))
  (is (equal "[[\"1\", \"2\"], [\"a\", \"b\"]]"
             (stdlib-format-source
              "main: () -> List(List(String)) = () =>
  let u = unzip<String, String>(zip<String, String>([\"1\", \"2\"], [\"a\", \"b\"])) in
  [u.first, u.second]")))
  (is (equal "[1, 2]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  filterMap<Int, Int>([10, 11, 20], (x: Int) => if x % 2 == 0 then Some(x / 10) else None)")))
  (is (equal "[[7, 7, 7], [0, 1, 2]]"
             (stdlib-format-source
              "main: () -> List(List(Int)) = () =>
  [replicateList<Int>(3, 7), iterate<Int>(3, 0, (x: Int) => x + 1)]")))
  (is (equal "[Some([1, 9, 3]), None]"
             (stdlib-format-source
              "main: () -> List(Maybe(List(Int))) = () =>
  [updateAt<Int>([1, 2, 3], 1, 9), updateAt<Int>([1, 2, 3], 3, 9)]")))
  (is (equal "[[1, 1], [2, 2, 2], [1]]"
             (stdlib-format-source
              "main: () -> List(List(Int)) = () =>
  groupBy<Int>([1, 1, 2, 2, 2, 1], (a: Int, b: Int) => a == b)")))
  (is (equal "[2, 3, 4]"
             (stdlib-format-source
              "main: () -> List(Int) = () =>
  range(2, 5)"))))

(test stdlib-string-and-numeric-helpers
  (is (equal "[Some(2), Some(4), None]"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> List(Maybe(Nat)) = () =>
  [Str.indexOf(\"banana\", \"na\"), Str.lastIndexOf(\"banana\", \"na\"), Str.indexOf(\"abc\", \"z\")]")))
  (is (equal "[\"a+b+c\", \"ababab\", \"xyz\"]"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> List(String) = () =>
  [Str.replace(\"a-b-c\", \"-\", \"+\"), Str.repeat(\"ab\", 3), Str.concat([\"x\", \"y\", \"z\"])]")))
  (is (equal "[\"007\", \"700\", \"abab7\"]"
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> List(String) = () =>
  [Str.padStart(\"7\", 3, \"0\"), Str.padEnd(\"7\", 3, \"0\"), Str.padStart(\"7\", 5, \"ab\")]")))
  (is (equal "Some(1.5)"
             (stdlib-format-project
              "F = import(\"std:float\")
main: () -> Maybe(Float) = () =>
  F.parse(\"1.5\")")))
  (is (equal "None"
             (stdlib-format-project
              "F = import(\"std:float\")
main: () -> Maybe(Float) = () =>
  F.parse(\"bad\")")))
  (is (equal "[True, True, True, True, True, True, True]"
             (stdlib-format-project
              "F = import(\"std:float\")
nf: Maybe(Float) = None
s1: Maybe(Float) = Some(1.0)
s05: Maybe(Float) = Some(0.5)
s150: Maybe(Float) = Some(150.0)
sneg: Maybe(Float) = Some(-0.25)
main: () -> List(Bool) = () =>
  [F.parse(\"#x10\") == nf,
   F.parse(\"1d3\") == nf,
   F.parse(\"foo\") == nf,
   F.parse(\"1.\") == s1,
   F.parse(\".5\") == s05,
   F.parse(\"1.5e2\") == s150,
   F.parse(\"-2.5e-1\") == sneg]")))
  (is (equal "[65, 97]"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> List(Int) = () =>
  [Ch.toInt('A'), Ch.toInt('a')]")))
  (is (equal "Some('B')"
             (stdlib-format-project
              "Ch = import(\"std:char\")
main: () -> Maybe(Char) = () =>
  Ch.fromInt(66)")))
  (is (equal "[1, 2, 1]"
             (stdlib-format-project
              "F = import(\"std:float\")
x: Float = 1.2
main: () -> List(Int) = () =>
  [F.floor(x), F.ceil(x), F.round(x)]")))
  (is (equal "[3, 3, 5, 8]"
             (stdlib-format-project
              "I = import(\"std:int\")
main: () -> List(Int) = () =>
  [I.abs(-3), min(3, 5), max(3, 5), I.pow(2, 3)]")))
  (is (equal "3"
             (stdlib-format-source
              "main: () -> Int = () =>
  natToInt(3)")))
  (is (equal "4"
             (stdlib-format-project
              "I = import(\"std:int\")
main: () -> Nat = () =>
  I.toNat(4)")))
  (is (equal "True"
             (stdlib-format-project
              "F = import(\"std:float\")
main: () -> Bool = () =>
  F.abs(-1.5) == 1.5 && min(1.0, 2.0) == 1.0 && max(1.0, 2.0) == 2.0")))
  (is (equal "True"
             (stdlib-format-source
              "r: Result(Int, Int) = Err(3)
o: Result(Int, Int) = Ok(4)
main: () -> Bool = () =>
  mapErrResult<Int, Int, Int>(r, (x: Int) => x * 2) == Err(6) &&
  mapErrResult<Int, Int, Int>(o, (x: Int) => x * 2) == Ok(4)"))))

(test stdlib-container-helper-functions
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:queue"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int>()), isEmpty(push<Int>(empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:stack"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int>()), isEmpty(push<Int>(empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:deque"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int>()), isEmpty(pushFront<Int>(empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:sequence"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int>()), isEmpty(cons<Int>(empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:heap"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int>()), isEmpty(insert<Int>(empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int, Int>()), isEmpty(insert<Int, Int>(empty<Int, Int>(), 1, 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(Bool) = () =>
  [Set.isEmpty(Set.empty<Int>()), Set.isEmpty(Set.insert<Int>(Set.empty<Int>(), 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> List(Bool) = () =>
  [isEmpty(empty<Int, Int>()), isEmpty(insert<Int, Int>(empty<Int, Int>(), 1, 1))]")))
  (is (equal "[True, False]"
             (stdlib-format-project
              "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
main: () -> List(Bool) = () =>
  [HS.isEmpty(HS.empty<Int>()), HS.isEmpty(HS.insert<Int>(HS.empty<Int>(), 1))]")))
  (is (equal "[[11, 21], [2]]"
             (stdlib-format-module
              "std:map"
              "main: () -> List(List(Int)) = () =>
  let m = fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]) in
  [values<Int, Int>(mapValues<Int, Int, Int>(m, (v: Int) => v + 1)),
   keys<Int, Int>(filterEntries<Int, Int>(m, (p: Pair(Int, Int)) => p.second > 10))]")))
  (is (equal "[2, 4]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(Int) = () =>
  Set.toList<Int>(Set.filter<Int>(Set.fromList<Int>([1, 2, 3, 4]), (x: Int) => x % 2 == 0))"))))

(test stdlib-extra-helpers
  (is (equal "30"
             (stdlib-format-module
              "std:map"
              "main: () -> Int = () =>
  let m = fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]) in
  foldEntries<Int, Int, Int>(m, 0, (acc: Int, p: Pair(Int, Int)) => acc + p.second)")))
  (is (equal "[2, 4, 6]"
             (stdlib-format-project
              "Set = import(\"std:set\")
import impl \"std:set\"
main: () -> List(Int) = () =>
  Set.toList<Int>(Set.map<Int, Int>(Set.fromList<Int>([3, 1, 2]), (x: Int) => x * 2))")))
  (is (equal "[20]"
             (stdlib-format-module
              "std:hash-map"
              "main: () -> List(Int) = () =>
  sort<Int>(values<Int, Int>(
    filterEntries<Int, Int>(
      fromList<Int, Int>([{ first = 1, second = 10 }, { first = 2, second = 20 }]),
      (p: Pair(Int, Int)) => p.second > 10
    )
  ))")))
  (is (equal "[2, 4]"
             (stdlib-format-project
              "HS = import(\"std:hash-set\")
import impl \"std:hash-set\"
main: () -> List(Int) = () =>
  sort<Int>(HS.toList<Int>(
    HS.filter<Int>(HS.fromList<Int>([1, 2, 3, 4]), (x: Int) => x % 2 == 0)
  ))")))
  (is (equal "4"
             (stdlib-format-source
              "n: Nat = fromInt(4)
main: () -> Nat = () => n"))))

(test oracle-inventory-and-purity-single-source
  (is (null (castam::validate-oracle-inventory)))
  (let* ((env (castam::prelude-oracle-environment))
         (base-ids (mapcar #'car (castam::standard-core-environment))))
    (is (= 224 (count-if (lambda (entry)
                          (and (eq (castam::core-definition-kind (cdr entry))
                                   :oracle)
                               (not (member (car entry) base-ids
                                            :test #'string=))))
                        env))))
  (let ((base (castam::standard-core-environment)))
    (dolist (pair '(("std:divInt" . nil) ("std:modInt" . nil)
                    ("std:divFloat" . t) ("std:addInt" . t)))
      (let ((def (castam::lookup-core-definition base (car pair))))
        (is (eq (not (null (cdr pair)))
                (not (null (castam::core-definition-total-p def)))))))
    (is (eq :non-total-in-type
            (handler-case
                (progn
                  (castam::kernel-check-type-term-globals
                   (castam::make-core-global :id "std:divInt") base)
                  :ok)
              (castam::core-type-error (c)
                (castam::core-type-error-code c))))))
  (dolist (id '("std:osPrintLine" "std:osPrintLineErr" "std:readerReadAllLines"))
    (let ((def (castam::lookup-core-definition (castam::prelude-oracle-environment) id)))
      (is (not (castam::core-definition-pure-p def)))
      (is (not (castam::core-definition-total-p def))))))

(test sunk-pure-oracles-behavior-and-type-reduction
  (is (equal "True" (stdlib-format-source "main: () -> Bool = () => True == True")))
  (is (equal "False" (stdlib-format-source "main: () -> Bool = () => True == False")))
  (is (equal "\"True\"" (stdlib-format-source "main: () -> String = () => show(True)")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => let @Some(_) = integerToFin(0, 3) else False in True")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => let @Some(_) = integerToFin(-1, 3) else True in False")))
  (is (equal "True"
             (stdlib-format-source
              "main: () -> Bool = () => let @Some(_) = integerToFin(3, 3) else True in False")))
  (is (equal "3"
             (stdlib-format-project
              "Arr = import(\"std:array\")
xs: Array(3, Int) = Arr.fromVect([10, 20, 30])
main: () -> Nat = () => Arr.length(xs)")))
  (is (equal "30"
             (stdlib-format-project
              "Arr = import(\"std:array\")
xs: Array(1, Int) = Arr.fromVect([10])
ys: Array(2, Int) = Arr.fromVect([20, 30])
arr = Arr.concat(xs, ys)
main: () -> Int = () => let @Some(x) = Arr.getAt(arr, 2) else 0 in x")))
  (is (equal "True"
             (stdlib-format-project
              "Arr = import(\"std:array\")
xs: Array(3, Int) = Arr.fromVect([10, 20, 30])
main: () -> Bool = () => let @Some(_) = Arr.getAt(xs, 9) else True in False")))
  ;; Pure .ctm functions now reduce at the type level, unlike black-box oracles.
  (is (not (castam::diagnostic-p
            (castam:check-source
             "p: Equal<Bool>(True == True, True) = Refl
main: Int = 0"))))
  (is (not (castam::diagnostic-p
            (castam:check-source
             "p: Equal<String>(show(True), \"True\") = Refl
main: Int = 0")))))

(test lsp-builtin-virtual-type-signature-fixed
  (let ((type-entry
          (find "Type" (castam::lsp-builtin-declarations)
                :key (lambda (entry) (getf entry :name)) :test #'string=)))
    (is (not (null type-entry)))
    (when type-entry
      (is (string= "TypeUniverse(0)" (getf type-entry :display))))))

(test stdlib-test-module-assertions-and-combinators
  ;; 1. Destructuring import of all 16 exports (including expectAll, no prelude conflict)
  (is (equal "True"
             (stdlib-format-project
              "@{
  TestResult,
  Test,
  suite,
  test,
  testIO,
  skip,
  testEach,
  expectEq,
  expectTrue,
  expectFalse,
  expectSome,
  expectNone,
  expectOk,
  expectErr,
  fail,
  expectAll
} = import(\"std:test\")
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
isSuite: Test -> Bool = (@Suite(_, _)) => True <| _ => False
t: Test = suite(\"destructured\", [
  test(\"eq\", () => expectEq(1, 1)),
  test(\"all\", () => expectAll([expectTrue(True), expectFalse(False)]))
])
main: () -> Bool = () =>
  isPass(expectSome(Some(1) as Maybe(Int))) &&
  isPass(expectNone(None as Maybe(Int))) &&
  isPass(expectOk(Ok(1) as Result(Int, String))) &&
  isPass(expectErr(Err(\"e\") as Result(Int, String))) &&
  isPass(expectAll([expectTrue(True)])) &&
  !(isPass(fail(\"boom\"))) &&
  isSuite(t)")))
  ;; Also verify bare import(\"std:test\") works without prelude shadowing/import conflicts
  (is (castam::checked-program-p
       (stdlib-check-project
        "import(\"std:test\")
main: () -> TestResult = () => expectAll([expectTrue(True)])")))
  ;; 2. expectEq pass & exact failure message, including pipe bidirectional Some/None
  (is (equal "True"
             (stdlib-format-project
              "import(\"std:test\")
mSome: Maybe(String) = Some(\"I\")
mNone: Maybe(String) = None
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
failMsgs: TestResult -> List(String) = (@Pass) => [] <| (@Fail(msgs)) => msgs
main: () -> Bool = () =>
  isPass(expectEq(42, 42)) &&
  isPass(expectEq(mSome, Some(\"I\"))) &&
  isPass(expectEq(mNone, None)) &&
  isPass(mSome |> `expectEq(_, Some(\"I\"))`) &&
  isPass(mNone |> `expectEq(_, None)`) &&
  failMsgs(expectEq(2, 1)) == [\"expected: 1\\nactual:   2\"] &&
  failMsgs(expectEq(\"b\", \"a\")) == [\"expected: \\\"a\\\"\\nactual:   \\\"b\\\"\"]")))
  ;; 3. expectTrue / expectFalse / expectSome / expectNone / expectOk / expectErr / fail
  (is (equal "True"
             (stdlib-format-project
              "import(\"std:test\")
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
hasSingleFail: TestResult -> Bool =
  (@Pass) => False
  <| (@Fail(@Cons(_, @Nil))) => True
  <| (@Fail(_)) => False
failMsgs: TestResult -> List(String) = (@Pass) => [] <| (@Fail(msgs)) => msgs
main: () -> Bool = () =>
  isPass(expectTrue(True)) &&
  hasSingleFail(expectTrue(False)) &&
  isPass(expectFalse(False)) &&
  hasSingleFail(expectFalse(True)) &&
  isPass(expectSome(Some(7) as Maybe(Int))) &&
  hasSingleFail(expectSome(None as Maybe(Int))) &&
  isPass(expectNone(None as Maybe(Int))) &&
  hasSingleFail(expectNone(Some(7) as Maybe(Int))) &&
  isPass(expectOk(Ok(10) as Result(Int, String))) &&
  failMsgs(expectOk(Err(\"bad\") as Result(Int, String))) == [\"expected Ok(...), got Err(\\\"bad\\\")\"] &&
  isPass(expectErr(Err(\"bad\") as Result(Int, String))) &&
  failMsgs(expectErr(Ok(10) as Result(Int, String))) == [\"expected Err(...), got Ok(10)\"] &&
  failMsgs(fail(\"custom reason\")) == [\"custom reason\"]")))
  ;; Private helpers collectFailures and testEachLoop must not be exported
  (is (eq :missing-field
          (castam::diagnostic-code
           (stdlib-check-project
            "T = import(\"std:test\")
main: () -> List(String) = () => T.collectFailures([])"))))
  (is (eq :missing-field
          (castam::diagnostic-code
           (stdlib-check-project
            "T = import(\"std:test\")
main: () -> List(T.Test) = () => T.testEachLoop<Int>(\"x\", 1, [], x => T.Pass)"))))
  ;; 4. expectAll passes when all pass, collects all failure messages in order
  (is (equal "True"
             (stdlib-format-project
              "import(\"std:test\")
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
failMsgs: TestResult -> List(String) = (@Pass) => [] <| (@Fail(msgs)) => msgs
main: () -> Bool = () =>
  isPass(expectAll([])) &&
  isPass(expectAll([Pass, expectTrue(True), expectFalse(False)])) &&
  failMsgs(expectAll([Pass, fail(\"first\"), Pass, fail(\"second\"), expectAll([fail(\"third\")])])) == [\"first\", \"second\", \"third\"]")))
  ;; 5. suite / test / testIO / skip / testEach constructors and 1-based testEach numbering
  (is (equal "[\"encode [1]\", \"encode [2]\"]"
             (stdlib-format-project
              "import(\"std:test\")
caseNames: Test -> List(String) = t =>
  t |> (
    (@Group(items)) =>
      mapList<Test, String>(
        items,
        item => item |> ((@PureCase(name, _)) => name <| _ => \"?\")
      )
    <| _ => []
  )
main: () -> List(String) = () =>
  appendList<String>(
    caseNames(testEach<Int>(\"encode\", [10, 20], x => expectEq(x, x))),
    caseNames(testEach<Int>(\"empty\", [], x => expectEq(x, x)))
  )")))
  (is (equal "True"
             (stdlib-format-project
              "import(\"std:test\")
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
runSuite: Test -> Bool = s =>
  s |> (
    (@Suite(sname, items)) =>
      sname == \"core\" &&
      (items |> (
        (@Cons(@PureCase(n1, f1), @Cons(@IOCase(n2, _), @Cons(@Skipped(n3), @Cons(@Group(gs), @Nil))))) =>
          n1 == \"pure\" &&
          isPass(f1()) &&
          n2 == \"io\" &&
          n3 == \"todo\" &&
          (gs |> (
            (@Cons(@PureCase(g1, gf1), @Cons(@PureCase(g2, gf2), @Nil))) =>
              g1 == \"encode [1]\" &&
              isPass(gf1()) &&
              g2 == \"encode [2]\" &&
              !(isPass(gf2()))
            <| _ => False
          ))
        <| _ => False
      ))
    <| _ => False
  )
main: () -> Bool = () =>
  runSuite(
    suite(\"core\", [
      test(\"pure\", () => expectEq(1, 1)),
      testIO(\"io\", io => { result = Pass, io = io }),
      skip(\"todo\", () => fail(\"should not run\")),
      testEach<Int>(\"encode\", [1, 2], x => expectEq(x, 1))
    ])
  )"))))

(test stdlib-data-first-consistency
  ;; 1. Prelude pure functions: data-first bidirectional lambda inference
  (is (equal "[2, 3, 4]"
             (stdlib-format-source
              "main: () -> List(Int) = () => map([1, 2, 3], x => x + 1)")))
  (is (equal "6"
             (stdlib-format-source
              "main: () -> Int = () => foldl([1, 2, 3], 0, (acc, x) => acc + x)")))
  (is (equal "[2, 3]"
             (stdlib-format-source
              "main: () -> List(Int) = () => filter([1, 2, 3], x => x > 1)")))
  (is (equal "42"
             (stdlib-format-source
              "main: () -> Int = () => valueOr(None, 42)")))
  (is (equal "[0, 1, 2, 3]"
             (stdlib-format-source
              "main: () -> List(Int) = () => iterate(4, 0, x => x + 1)")))
  ;; 2. String and Array data-first APIs (including 2-explicit-arg Arr.getAt)
  (is (equal "True"
             (stdlib-format-project
              "Str = import(\"std:string\")
Arr = import(\"std:array\")
arr: Array(3, Int) = [10, 20, 30]
main: () -> Bool = () =>
  let @Some(i) = integerToFin(1, 3) else False in
  let @Some(sl) = Arr.slice(arr, i, 2) else False in
  Str.charAt(\"abc\", 1) == Some('b') &&
  Str.substring(\"abcdef\", 1, 3) == \"bcd\" &&
  Str.join([\"a\", \"b\"], \"-\") == \"a-b\" &&
  Arr.at(arr, i) == 20 &&
  Arr.getAt(arr, 1) == Some(20) &&
  Arr.getAt(Arr.modify(arr, i, 99), 1) == Some(99) &&
  Arr.length(sl) == 2")))
  ;; 3. Container module spot checks (data-first, existing export names preserved)
  (is (equal "True"
             (stdlib-format-project
              "Map = import(\"std:map\")
Set = import(\"std:set\")
HM = import(\"std:hash-map\")
HS = import(\"std:hash-set\")
Q = import(\"std:queue\")
D = import(\"std:deque\")
St = import(\"std:stack\")
H = import(\"std:heap\")
Seq = import(\"std:sequence\")
FT = import(\"std:finger-tree\")
LZ = import(\"std:list-zipper\")
TZ = import(\"std:tree-zipper\")
main: () -> Bool = () =>
  let m = Map.insert(Map.empty<Int, Int>(), 1, 42) in
  let s = Set.insert(Set.insert(Set.empty<Int>(), 1), 2) in
  let sEven = Set.filter(s, x => x % 2 == 0) in
  let sScaled = Set.map(sEven, x => x * 10) in
  let hm = HM.insert(HM.empty<Int, Int>(), 1, 7) in
  let hs = HS.insert(HS.insert(HS.empty<Int>(), 1), 2) in
  let hsEven = HS.filter(hs, x => x % 2 == 0) in
  let q = Q.push(Q.push(Q.empty<Int>(), 1), 2) in
  let d = D.pushFront(D.empty<Int>(), 5) in
  let st = St.push(St.empty<Int>(), 9) in
  let h = H.insert(H.empty<Int>(), 3) in
  let seq = Seq.cons(Seq.cons(Seq.empty<Int>(), 20), 10) in
  let parts = Seq.splitAt(seq, 1) in
  let ft = FT.cons(FT.cons(FT.empty<Int>(), 20), 10) in
  let ftParts = FT.splitAt(ft, 1) in
  let @Some(z) = LZ.fromList([1, 2, 3], 1) else False in
  let z2 = LZ.update(z, 9) in
  let tz = TZ.fromTree(TZ.node(TZ.leaf(), 1, TZ.leaf())) in
  let tz2 = TZ.update(tz, TZ.leaf()) in
  Map.lookup(m, 1) == Some(42) &&
  Set.toList(sScaled) == [20] &&
  HM.lookup(hm, 1) == Some(7) &&
  HS.toList(hsEven) == [2] &&
  Q.head(q) == Some(1) &&
  D.head(d) == Some(5) &&
  St.head(st) == Some(9) &&
  H.head(h) == Some(3) &&
  Seq.index(seq, 0) == Some(10) &&
  Seq.toList(parts.left) == [10] &&
  FT.index(ft, 0) == Some(10) &&
  FT.toList(ftParts.left) == [10] &&
  LZ.toList(z2) == [1, 9, 3] &&
  (TZ.focus(tz2) |> ((@Leaf) => True <| (@Node(_, _, _)) => False))")))
  ;; 4. std:test flat expectEq(actual, expected) with bidirectional Maybe inference
  (is (equal "True"
             (stdlib-format-project
              "import(\"std:test\")
toMaybe: Int -> Maybe(String) = n => if n == 1 then Some(\"ok\") else None
isPass: TestResult -> Bool = (@Pass) => True <| (@Fail(_)) => False
main: () -> Bool = () =>
  isPass(expectEq(Some(\"ok\") as Maybe(String), Some(\"ok\"))) &&
  isPass(expectEq(toMaybe(1), Some(\"ok\"))) &&
  isPass(expectEq(toMaybe(0), None)) &&
  isPass(toMaybe(1) |> `expectEq(_, Some(\"ok\"))`)"))))

(test stdlib-format-structured-options
  ;; 1. Destructuring import of all exact 16 exports
  (is (equal "True"
             (stdlib-format-project
              "@{
  showIntBase,
  showIntHex,
  showIntBinary,
  formatFixed,
  Align,
  Sign,
  IntBase,
  IntOptions,
  FloatOptions,
  TextOptions,
  defaultInt,
  defaultFloat,
  defaultText,
  formatInt,
  formatFloat,
  formatText
} = import(\"std:format\")
iOpts: IntOptions = { ...defaultInt, base = HexUpper, width = 8, fill = '0', prefix = True }
fOpts: FloatOptions = { ...defaultFloat, width = 10, precision = Some(2), align = Left }
tOpts: TextOptions = { ...defaultText, width = 6, align = Center, fill = '-' }
a: Align = Right
s: Sign = Always
b: IntBase = Decimal
main: () -> Bool = () =>
  formatInt(255, iOpts) == \"0X0000FF\" &&
  formatInt(7, { ...defaultInt, base = b, sign = s, align = a }) == \"+7\" &&
  formatFloat(3.14159, fOpts) == \"3.14      \" &&
  formatText(\"hi\", tOpts) == \"--hi--\" &&
  showIntBase(35, 36) == Some(\"z\") &&
  showIntHex(-255) == \"-ff\" &&
  showIntBinary(10) == \"1010\" &&
  formatFixed(-0.0, 2) == \"-0.00\"")))
  ;; 2. Internal helper functions must not be exported
  (dolist (private-name '("digitChar" "digitsAcc" "digits" "padSides"
                          "isZeroRightAlign" "padNumber" "signText"
                          "basePrefix" "baseDigits" "formatFloatRaw"))
    (is (eq :missing-field
            (castam::diagnostic-code
             (stdlib-check-project
              (format nil "Fmt = import(\"std:format\")~%main: () -> Int = () => (let _ = Fmt.~A in 0)"
                      private-name))))))
  ;; 3. Record spread without module prefix or `as` annotation + edge cases
  (is (equal "True"
             (stdlib-format-project
              "Fmt = import(\"std:format\")
main: () -> Bool = () =>
  let nan = 0.0 / 0.0 in
  let inf = 1.0 / 0.0 in
  let ninf = -1.0 / 0.0 in
  Fmt.formatText(\"hi\", { ...Fmt.defaultText, width = 5, align = Center, fill = '-' }) == \"-hi--\" &&
  Fmt.formatText(\"中文\", { ...Fmt.defaultText, width = 5, align = Right, fill = '_' }) == \"___中文\" &&
  Fmt.formatText(\"abcdef\", { ...Fmt.defaultText, width = 3 }) == \"abcdef\" &&
  Fmt.formatInt(-255, { ...Fmt.defaultInt, base = Hex, prefix = True }) == \"-0xff\" &&
  Fmt.formatInt(-42, { ...Fmt.defaultInt, width = 6, fill = '0' }) == \"-00042\" &&
  Fmt.formatInt(255, { ...Fmt.defaultInt, base = HexUpper, width = 8, fill = '0', prefix = True }) == \"0X0000FF\" &&
  Fmt.formatInt(0, { ...Fmt.defaultInt, sign = Always }) == \"+0\" &&
  Fmt.formatInt(-42, { ...Fmt.defaultInt, width = 5, fill = '-' }) == \"---42\" &&
  Fmt.formatInt(-42, { ...Fmt.defaultInt, width = 6, fill = '-', align = Left }) == \"-42---\" &&
  Fmt.formatFloat(3.14159, { ...Fmt.defaultFloat, width = 10, precision = Some(2), align = Left }) == \"3.14      \" &&
  Fmt.formatFloat(-0.0, { ...Fmt.defaultFloat, precision = Some(2) }) == \"-0.00\" &&
  Fmt.formatFloat(3.14, { ...Fmt.defaultFloat, precision = Some(2), width = 7, fill = '0', sign = Always }) == \"+003.14\" &&
  Fmt.formatFloat(-3.14, { ...Fmt.defaultFloat, precision = Some(2), width = 7, fill = '0' }) == \"-003.14\" &&
  Fmt.formatFloat(nan, { ...Fmt.defaultFloat, width = 6, fill = '0', sign = Always }) == \"   NaN\" &&
  Fmt.formatFloat(inf, { ...Fmt.defaultFloat, width = 11, fill = '0', sign = Always }) == \"  +Infinity\" &&
  Fmt.formatFloat(ninf, { ...Fmt.defaultFloat, width = 11, fill = '0' }) == \"  -Infinity\"")))
  ;; 4. Execute tests/stdlib/format.test.ctm via run-test-target
  (let* ((test-path (merge-pathnames "tests/stdlib/format.test.ctm"
                                     (truename (merge-pathnames "../../"
                                                                (asdf:system-source-directory :castam)))))
         (output (make-string-output-stream))
         (error-output (make-string-output-stream))
         (code (castam::run-test-target (namestring test-path)
                                        :output output
                                        :error-output error-output))
         (stdout (get-output-stream-string output))
         (stderr (get-output-stream-string error-output)))
    (is (= 0 code) "Expected format.test.ctm exit code 0, got ~D~%STDOUT:~%~A~%STDERR:~%~A" code stdout stderr)
    (is (search "15 passed, 0 failed, 0 skipped" stdout)
        "Expected zero failures in format.test.ctm:~%~A" stdout)
    (is (equal "" stderr) "Unexpected stderr from format.test.ctm:~%~A" stderr)))

(test stdlib-cli-module
  ;; 1. Destructuring import of all exact 35 exports (aliasing pure/map to avoid prelude clash)
  (is (equal "True"
             (stdlib-format-project
              "@{
  FlagSpec,
  OptionSpec,
  ArgSpec,
  CommandSpec,
  CliError,
  ParseOutcome,
  Parser,
  Subcommand,
  App,
  flag,
  optString,
  reqString,
  manyString,
  optInt,
  reqInt,
  optOption,
  reqOption,
  manyOption,
  arg,
  optArg,
  argWith,
  rest,
  withDefault,
  cliPure = pure,
  cliMap = map,
  apply,
  map2,
  map3,
  map4,
  app,
  subcommand,
  subcommands,
  parse,
  renderHelp,
  renderError
} = import(\"std:cli\")
import impl \"std:cli\"
fSpec: FlagSpec = { long = \"v\", short = Some('v'), help = \"\" }
oSpec: OptionSpec = { long = \"o\", short = None, valueName = \"X\", multiple = False, required = False, help = \"\" }
aSpec: ArgSpec = { name = \"a\", required = True, variadic = False, help = \"\" }
cSpec: CommandSpec = { flags = [fSpec], options = [oSpec], args = [aSpec] }
errVal: CliError = MissingCommand
demo: App(Int) = app(\"demo\", \"Demo app\", cliPure(42))
main: () -> Bool = () =>
  length(cSpec.flags) == 1 &&
  errVal == MissingCommand &&
  (match (parse(demo, [])) {
     @Parsed(n) => n == 42,
     _ => False
   })")))
  ;; 2. Internal helpers and constructors must not be exported
  (dolist (private-name '("wrapParser" "unwrapParser" "wrapSubcommand" "unwrapSubcommand"
                          "wrapApp" "unwrapApp" "emptySpec" "mergeSpecs" "charToString"
                          "parseIntValue" "parseManyValues" "pureParser" "mapParser"
                          "showCliError" "eqCliError" "matchesShort" "findFlagByLong"
                          "findOptionByLong" "findFlagByShort" "findOptionByShort"
                          "hasShortH" "formatArgToken" "formatShortPrefix"
                          "formatEntryRows" "helpEntryForSpec" "optionHelpText"
                          "renderSection" "renderCommandHelp" "renderSubcommandHelp"
                          "emptyRaw" "recordOption" "recordPositional" "finalizeRaw"
                          "scanShortChars" "scanLongToken" "scanTokens" "parseCommand"
                          "SingleApp" "SubcommandApp" "ScanOk" "ScanHelp" "ScanErr"
                          "ShortContinue" "ShortHelp" "ShortErr"))
    (is (eq :missing-field
            (castam::diagnostic-code
             (stdlib-check-project
              (format nil "Cli = import(\"std:cli\")~%main: () -> Int = () => (let _ = Cli.~A in 0)"
                      private-name))))))
  ;; 3. Internal type aliases must not be exported
  (dolist (private-type '("RawParsed" "ExtractRes" "ParserImpl" "SubcommandImpl"
                          "AppImpl" "ScanResult" "ShortResult"))
    (is (not (null (castam::diagnostic-code
                    (stdlib-check-project
                     (format nil "@{ ~A } = import(\"std:cli\")~%main: () -> Int = () => 0"
                             private-type)))))))
  ;; 4. Execute tests/stdlib/cli.test.ctm via run-test-target
  (let* ((test-path (merge-pathnames "tests/stdlib/cli.test.ctm"
                                     (truename (merge-pathnames "../../"
                                                                (asdf:system-source-directory :castam)))))
         (output (make-string-output-stream))
         (error-output (make-string-output-stream))
         (code (castam::run-test-target (namestring test-path)
                                        :output output
                                        :error-output error-output))
         (stdout (get-output-stream-string output))
         (stderr (get-output-stream-string error-output)))
    (is (= 0 code) "Expected cli.test.ctm exit code 0, got ~D~%STDOUT:~%~A~%STDERR:~%~A" code stdout stderr)
    (is (search "12 passed, 0 failed, 0 skipped" stdout)
        "Expected zero failures in cli.test.ctm:~%~A" stdout)
    (is (equal "" stderr) "Unexpected stderr from cli.test.ctm:~%~A" stderr)))
