(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun multiplicity-check (source)
  (castam:check-source source))

(defun multiplicity-code (source)
  (let ((result (multiplicity-check source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun multiplicity-ok (source)
  (let ((result (multiplicity-check source)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    (is (castam::checked-program-p result))
    result))

(defun multiplicity-format (source &key (entry "main"))
  (let ((value (castam:run-source source :entry entry)))
    (when (castam::diagnostic-p value)
      (error "unexpected runtime diagnostic ~A: ~A"
             (castam::diagnostic-code value)
             (castam::diagnostic-message value)))
    (castam::oracle-format-value value)))

(defun multiplicity-erased (source)
  (castam::erase-program (multiplicity-ok source)))

(defun multiplicity-erased-body (source id)
  (let* ((erased (multiplicity-erased source))
         (definition
           (find id (castam::erased-program-definitions erased)
                 :key #'castam::erased-definition-id
                 :test #'string=)))
    (unless definition
      (error "missing erased definition ~S" id))
    (castam::erased-definition-body definition)))

(defun multiplicity-kernel-definition (&key id kind signature body value-multiplicity)
  (castam::make-core-definition
   :id id
   :kind kind
   :signature signature
   :body body
   :total-p t
   :pure-p t
   :value-multiplicity (or value-multiplicity :default)))

(defun multiplicity-check-core (definition)
  (kt-error-code
   (lambda ()
     (castam::check-core-definition (kt-env) definition))))

(defparameter *multiplicity-unrestricted-helper*
  "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
")

(test multiplicity-surface-multiplicity-annotations
  (is (eq :ok
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => x")))
  (is (eq :ok
          (multiplicity-code "f: (x: affine Int) -> Int = x => 1")))
  (is (eq :ok
          (multiplicity-code "f: (x: erase Int) -> erase Int = x => x")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "f: (x: linear Int) -> Int = x => x + 1")))
  (is (eq :ok
          (multiplicity-code "R = { tok: linear Int, n: Int }
f: (r: R) -> linear Int = r => r.tok")))
  (is (eq :ok
          (multiplicity-code "C <- choice { One(linear Int), Pure(Int) }
f: (c: C) -> linear Int = c => c |> ( (@One(x)) => x <| (@Pure(_)) => 0 )")))
  (is (eq :ok
          (multiplicity-code "LinInt = linear Int
f: (x: LinInt) -> LinInt = x => x")))
  (is (eq :invalid-multiplicity
          (multiplicity-code "f: (x: linear affine Int) -> Int = x => 1"))))

(test multiplicity-multiplicity-compatibility
  (is (eq :ok
          (multiplicity-code "f: (x: Int) -> linear Int = x => x")))
  (is (eq :ok
          (multiplicity-code "f: (x: affine Int) -> linear Int = x => x")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "g: (x: Int) -> Int = x => x
f: (x: linear Int) -> linear Int = x => g(x)")))
  (is (eq :multiplicity-conflict
          (multiplicity-code "R = { x: linear Int, y: linear Int }
f: (x: linear Int) -> linear R = x => { x = x, y = x }")))
  (is (eq :linear-unused
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => 1")))
  (is (eq :ok
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => let y = 1 in x")))
  (is (eq :linear-unused
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => let y = x in 1")))
  (is (eq :ok
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => let y = x in y")))
  (is (eq :ok
          (multiplicity-code "R = { x: linear Int, y: Int }
f: (r: R) -> linear Int = r => (x where r)")))
  (is (eq :linear-unused
          (multiplicity-code "R = { x: linear Int, y: Int }
f: (r: R) -> Int = r => (y where r)")))
  (is (eq :multiplicity-conflict
          (multiplicity-code "pair: (a: linear Int, b: linear Int) -> linear { x: linear Int, y: linear Int } = (a, b) => { x = a, y = b }
f: (x: linear Int) -> linear { x: linear Int, y: linear Int } = x => pair(x, x)"))))

(test multiplicity-branching-and-paths
  (is (eq :ok
          (multiplicity-code "f: (b: Bool, x: linear Int) -> linear Int = (b, x) => if b then x else x")))
  (is (eq :linear-unused
          (multiplicity-code "f: (b: Bool, x: linear Int) -> linear Int = (b, x) => if b then x else 1")))
  (is (eq :ok
          (multiplicity-code "f: (b: Bool, x: affine Int) -> linear Int = (b, x) => if b then x else 1")))
  (is (eq :ok
          (multiplicity-code "f: (b: Bool, x: affine Int) -> Int = (b, x) => if b then 1 else 2")))
  (is (eq :ok
          (multiplicity-code "f: (b: Bool, x: affine Int) -> linear Int = (b, x) => if b then x else x")))
  (is (eq :linear-unused
          (multiplicity-code "check: (b: linear Bool) -> Bool = b => if b then True else False
f: (b: Bool, c: linear Bool) -> Bool = (b, c) => b && check(c)")))
  (is (eq :linear-unused
          (multiplicity-code "check: (b: linear Bool) -> Bool = b => if b then True else False
f: (b: Bool, c: linear Bool) -> Bool = (b, c) => b || check(c)")))
  (is (eq :ok
          (multiplicity-code "f: (r: { a: Int, b: Int }) -> Int = r => r.a + r.a")))
  (is (eq :linear-unused
          (multiplicity-code "R = { tok: linear Int, n: Int }
f: (r: R) -> Int = r => r.n")))
  (is (eq :ok
          (multiplicity-code "R = { tok: linear Int, n: Int }
f: (r: R) -> linear Int = r => r.tok")))
  (is (eq :linear-unused
          (multiplicity-code "C <- choice { One(linear Int), Two(linear Int, Int) }
f: (c: C) -> linear Int = c => c |> ( (@One(x)) => x <| (@Two(_, n)) => 0 )")))
  (is (eq :ok
          (multiplicity-code "C <- choice { One(linear Int), Two(linear Int, Int) }
f: (c: C) -> linear Int = c => c |> ( (@One(x)) => x <| (@Two(x, _)) => x )")))
  (is (eq :ok
          (multiplicity-code "C <- choice { One(linear Int), Two(linear Int, Int) }
mk: (x: linear Int) -> linear C = x => One(x)")))
  (is (eq :multiplicity-conflict
          (multiplicity-code "C <- choice { Two(linear Int, linear Int) }
f: (x: linear Int) -> linear C = x => let y = x in Two(y, y)"))))

(test multiplicity-closures-and-functions
  (is (eq :ok
          (multiplicity-code "mk: (x: linear Int) -> linear (() -> linear Int) = x => () => x")))
  (is (eq :ok
          (multiplicity-code "f: (x: linear Int) -> linear Int = x => x
use: (g: linear ((linear Int) -> linear Int)) -> linear Int = g => g(1)")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "takeFn: (f: (Int) -> Int) -> Int = f => f(0)
bad: (x: linear Int) -> Int = x => takeFn((y: Int) => x)")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "id: (x: linear Int) -> linear Int = x => x
g: (y: Int) -> Int = y => y
bad: (x: linear Int) -> Int = x => g(id(x))")))
  (is (eq :ok
          (multiplicity-code "id: (x: linear Int) -> linear Int = x => x
good: (x: linear Int) -> linear Int = x => id(id(x))")))
  (is (eq :linear-unused
          (multiplicity-code "f: (x: linear Int) -> linear (() -> linear Int) = x => () => 1"))))

(test multiplicity-unrestricted-structure
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "Pure = { a: Int, hidden: erase String }
g: (x: Pure) -> Pure = x => useU(x)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "Lin = { a: linear Int }
g: (x: Lin) -> Lin = x => useU(x)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "Aff = { a: affine Int }
g: (x: Aff) -> Aff = x => useU(x)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "C = choice { A(Int), B(String) }
g: (x: C) -> C = x => useU(x)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "C = choice { A(linear Int) }
g: (x: C) -> C = x => useU(x)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "Age = newtype Int
g: (x: Age) -> Age = x => useU(x)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (xs: List(Int)) -> List(Int) = xs => useU(xs)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "f: <A: Type | Unrestricted(A)>(xs: List(A)) -> List(A) = <A>(xs) => useU(xs)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (x: Void) -> Void = x => useU(x)"))))
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (f: (Int) -> Int) -> (Int) -> Int = f => useU(f)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (f: linear ((Int) -> Int)) -> linear ((Int) -> Int) = f => useU(f)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (f: affine ((Int) -> Int)) -> affine ((Int) -> Int) = f => useU(f)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (f: erase ((Int) -> Int)) -> erase ((Int) -> Int) = f => useU(f)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "g: (x: IO) -> IO = x => useU(x)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "M = choice { S }
g: (x: World(M)(S)) -> World(M)(S) = x => useU(x)"))))
  (is (eq :sealed-constraint
          (multiplicity-code "impl Unrestricted(Int) = {}"))))

(test multiplicity-unrestricted-vect-normalization
  (is (eq :ok
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "VecU: (Nat, Type) -> Type
VecU <- (@Z, A) => choice { VNil }
      <| (@S(k), A) => choice { VCons(A, VecU(k, A)) }
g: (xs: VecU(2, Int)) -> VecU(2, Int) = xs => useU(xs)"))))
  (is (eq :no-instance
          (multiplicity-code
           (concatenate 'string
                        *multiplicity-unrestricted-helper*
                        "VecU: (Nat, Type) -> Type
VecU <- (@Z, A) => choice { VNil }
      <| (@S(k), A) => choice { VCons(A, VecU(k, A)) }
g: <n: Nat>(xs: VecU(n, Int)) -> VecU(n, Int) = <n>(xs) => useU(xs)")))))

(test multiplicity-erase-relevance
  (is (eq :erased-value-used-at-runtime
          (multiplicity-code "f: (x: erase Int) -> Int = x => x")))
  (is (eq :erased-value-used-at-runtime
          (multiplicity-code "f: (b: erase Bool) -> Int = b => if b then 1 else 2")))
  (is (eq :erased-value-used-at-runtime
          (multiplicity-code "R = { hidden: erase Int, keep: Int }
bad: R -> Int = r => r.hidden")))
  (is (eq :ok
          (multiplicity-code "f: (x: erase Int) -> erase Int = x => x")))
  (is (eq :ok
          (multiplicity-code "f: (n: erase Nat, x: Int) -> Int = (n, x) => x")))
  (is (eq :erased-value-used-at-runtime
          (multiplicity-code "bad: (n: erase Nat) -> Nat = n => n |> ( (@Z) => Z <| (@S(k)) => k )"))))

(test multiplicity-erasure-layout
  (let* ((body
           (multiplicity-erased-body
            "f: (x: linear Int) -> linear Int = x => x"
            "main:f")))
    (is (castam::erased-lam-p body))
    (is (equal '("x") (castam::erased-lam-params body))))
  (let* ((body
           (multiplicity-erased-body
            "f: (n: erase Int, x: Int) -> Int = (n, x) => x
main: () -> Int = () => f(1, 2)" "main:f"))
         (use
           (multiplicity-erased-body
            "f: (n: erase Int, x: Int) -> Int = (n, x) => x
main: () -> Int = () => f(1, 2)" "main:main")))
    (is (equal '("x") (castam::erased-lam-params body)))
    (let ((app (castam::erased-lam-body use)))
      (is (castam::erased-app-p app))
      (is (= 1 (length (castam::erased-app-arguments app))))
      (is (= 2 (castam::erased-literal-value
               (first (castam::erased-app-arguments app)))))))
  (is (equal "7"
             (multiplicity-format
              "C <- choice { Mk(erase Int, Int) }
get: C -> Int = c => c |> (@Mk(_, x)) => x
main: () -> Int = () => get(Mk(1, 7))")))
  (let* ((source
           "C <- choice { Mk(erase Int, Int) }
mk: C = Mk(1, 2)
get: C -> Int = c => c |> (@Mk(_, x)) => x")
         (mk-body (multiplicity-erased-body source "main:mk"))
         (get-body
           (castam::erased-lam-body
            (multiplicity-erased-body source "main:get"))))
    (is (castam::erased-constructor-p mk-body))
    (is (= 1 (length (castam::erased-constructor-arguments mk-body))))
    (is (= 2 (castam::erased-literal-value
             (first (castam::erased-constructor-arguments mk-body)))))
    (is (castam::erased-case-p get-body))
    (let ((alternative
            (first (castam::erased-case-alternatives get-body))))
      (is (= 1 (length (castam::erased-case-alternative-binders
                        alternative))))))
  (let ((io-body
          (multiplicity-erased-body
           "f: (x: affine IO) -> affine IO = x => x" "main:f"))
        (world-body
          (multiplicity-erased-body
           "M = choice { S }
f: (x: affine World(M)(S)) -> affine World(M)(S) = x => x" "main:f")))
    (is (castam::erased-lam-p io-body))
    (is (equal '("x") (castam::erased-lam-params io-body)))
    (is (castam::erased-lam-p world-body))
    (is (equal '("x") (castam::erased-lam-params world-body))))
  (let ((code
          (handler-case
              (progn
                (castam::erase-infer
                 (castam::make-erase-context)
                 (castam::make-core-multiplicity
                  :kind :linear
                  :type (kt-global "std:Int"))
                 (kt-env))
                nil)
            (castam::erasure-error (condition)
              (castam::erasure-error-code condition)))))
    (is (eq :type-term-in-runtime code)))
  (let* ((program
           (multiplicity-ok "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x"))
         (body
           (multiplicity-erased-body
            "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x"
            "main:useU")))
    (is (castam::erased-lam-p body))
    (is (null (castam::erased-lam-params body))))
  (let* ((env (kt-env))
         (io-def (castam::lookup-core-definition env "std:IO"))
         (world-def (castam::lookup-core-definition env "std:World")))
    (is (eq :io-witness (castam::core-definition-runtime-representation io-def)))
    (is (eq :opaque-handle
            (castam::core-definition-runtime-representation world-def)))
    (let ((witness (castam::make-rt-io-witness))
          (handle (castam::make-rt-handle :token "h1")))
      (is (castam::rt-io-witness-p witness))
      (is (castam::rt-handle-p handle))
      (is (equal "#<io>" (castam::oracle-format-value witness)))
      (is (equal "#<handle h1>" (castam::oracle-format-value handle)))
      (is (castam::oracle-primitive-equal witness
                                          (castam::make-rt-io-witness)))
      (is (castam::oracle-primitive-equal
           handle (castam::make-rt-handle :token "h1"))))))

(test multiplicity-closed-program-erasure-equivalence
  (let* ((source
           "add: (a: Nat, b: Nat) -> Nat
add <- (@Z, b) => b
     <| (@S(k), b) => S(add(k, b))
addZeroProof: (n: Nat) -> Equal(add(n, Z), n)
addZeroProof <- (@Z) => Refl
              <| (@S(k)) => cong(S, addZeroProof(k))
main: () -> Nat = () => add(2, 3)")
         (checked (multiplicity-ok source))
         (erased (castam::erase-program checked))
         (main-def
           (find "main:main"
                 (castam::erased-program-definitions erased)
                 :key #'castam::erased-definition-id
                 :test #'string=))
         (value (castam::eval-erased-term
                 (castam::make-erased-app
                  :function (castam::erased-definition-body main-def)
                  :arguments nil)
                 erased)))
    (is (castam::rt-nat-p value))
    (is (= 5 (castam::rt-nat-value value)))
    (is (equal "5"
               (castam::oracle-format-value value)))
    (is (equal "5"
               (castam::oracle-format-value
                (castam:run-source source))))))

(test multiplicity-kernel-multiplicity-defenses
  (let* ((int (kt-global "std:Int"))
         (lin-binder (kt-binder "x" int :multiplicity :linear))
         (signature
           (castam::make-core-pi-group
            :binders (list lin-binder)
            :result int
            :result-multiplicity :linear
            :total-p nil))
         (duplicate-body
           (castam::make-core-lam-group
            :binders (list lin-binder)
            :body (castam::make-core-record-value
                   :entries
                   (list (castam::make-core-record-entry
                          :name "x" :value (kt-var 0))
                         (castam::make-core-record-entry
                          :name "y" :value (kt-var 0))))))
         (record-type
           (castam::make-core-record-type
            :fields (list (kt-field "x" int :multiplicity :linear)
                          (kt-field "y" int :multiplicity :linear))))
         (signature-pair
           (castam::make-core-pi-group
            :binders (list lin-binder)
            :result record-type
            :result-multiplicity :linear
            :total-p nil)))
    (is (eq :multiplicity-conflict
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:dup" :kind :function
              :signature signature-pair
              :body duplicate-body)))))
  (let* ((int (kt-global "std:Int"))
         (lin-binder (kt-binder "x" int :multiplicity :linear))
         (signature
           (castam::make-core-pi-group
            :binders (list lin-binder)
            :result int
            :result-multiplicity :linear
            :total-p nil))
         (body
           (castam::make-core-lam-group
            :binders (list lin-binder)
            :body (kt-literal :integer 1))))
    (is (eq :linear-unused
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:unused" :kind :function
              :signature signature :body body)))))
  (let* ((int (kt-global "std:Int"))
         (default-pi
           (castam::make-core-pi-group
            :binders (list (kt-binder "x" int))
            :result int
            :result-multiplicity :linear
            :total-p nil))
         (signature
           (castam::make-core-pi-group
            :binders (list (kt-binder "x" int :multiplicity :linear))
            :result int
            :result-multiplicity :linear
            :total-p nil))
         (body
           (castam::make-core-lam-group
            :binders (list (kt-binder "x" int :multiplicity :linear))
            :body (kt-app (kt-global "std:negInt") (list (kt-var 0))))))
    (is (eq :multiplicity-mismatch
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:flow" :kind :function
              :signature signature :body body)))))
  (let* ((bool (kt-global "std:Bool"))
         (int (kt-global "std:Int"))
         (x-binder (kt-binder "x" int :multiplicity :linear))
         (b-binder (kt-binder "b" bool))
         (signature
           (castam::make-core-pi-group
            :binders (list b-binder x-binder)
            :result int
            :result-multiplicity :linear
            :total-p nil))
         (body
           (castam::make-core-lam-group
            :binders (list b-binder x-binder)
            :body (castam::make-core-case
                   :scrutinee (kt-var 1)
                   :scrutinee-type bool
                   :result-type int
                   :motive nil
                   :alternatives
                   (list
                    (castam::make-core-case-alternative
                     :constructor-name "True"
                     :constructor-unique-id "std:True"
                     :binders nil
                     :body (kt-var 0))
                    (castam::make-core-case-alternative
                     :constructor-name "False"
                     :constructor-unique-id "std:False"
                     :binders nil
                     :body (kt-literal :integer 1)))))))
    (is (eq :linear-unused
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:branch" :kind :function
              :signature signature :body body)))))
  (let* ((int (kt-global "std:Int"))
         (x-binder (kt-binder "x" int :multiplicity :linear))
         (closure-type
           (castam::make-core-pi-group
            :binders (list (kt-binder "y" int))
            :result int
            :total-p nil))
         (signature
           (castam::make-core-pi-group
            :binders (list x-binder)
            :result closure-type
            :total-p nil))
         (inner
           (castam::make-core-lam-group
            :binders (list (kt-binder "y" int))
            :body (kt-var 1)))
         (body
           (castam::make-core-lam-group
            :binders (list x-binder)
            :body inner)))
    (is (eq :multiplicity-mismatch
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:closure-capture" :kind :function
              :signature signature :body body)))))
  (let* ((int (kt-global "std:Int"))
         (x-binder (kt-binder "x" int :multiplicity :erased))
         (signature
           (castam::make-core-pi-group
            :binders (list x-binder)
            :result int
            :total-p nil))
         (body
           (castam::make-core-lam-group
            :binders (list x-binder)
            :body (kt-var 0))))
    (is (eq :erased-value-used-at-runtime
            (multiplicity-check-core
             (multiplicity-kernel-definition
              :id "m:erased-runtime" :kind :function
              :signature signature :body body))))))

(test multiplicity-record-spread-update
  (is (eq :ok
          (multiplicity-code "R = { a: affine Int, b: Int }
f: (r: R) -> affine R = r => { ...r, b = 2 }")))
  (is (eq :ok
          (multiplicity-code "R = { a: affine Int, b: affine Int }
f: (r: R) -> affine R = r => { ...r, b = 2 }")))
  (is (eq :ok
          (multiplicity-code "R = { a: affine Int, tok: linear Int }
f: (r: R) -> linear R = r => { ...r, a = 1 }")))
  (is (eq :ok
          (multiplicity-code "R = { tok: linear Int, n: Int }
f: (r: R) -> linear R = r => { ...r, n = 2 }")))
  (is (eq :linear-unused
          (multiplicity-code "R = { tok: linear Int, n: Int }
f: (r: R) -> linear R = r => { ...r, tok = 2 }"))))

(test multiplicity-record-leaf-requirements
  (is (eq :ok
          (multiplicity-code "f: affine IO -> { result: Unit, io: affine IO }
f = io => { result = {}, io = io }")))
  (is (eq :ok
          (multiplicity-code "f: affine IO -> { result: Unit, io: affine IO }
f = io =>
  do (io) {
    let! _ = os.println(\"hi\", io) in
    { result = {}, io = io }
  }")))
  (is (eq :ok
          (multiplicity-code "consume: ({ result: Unit, io: affine IO }) -> affine IO
consume = r => r.io
main: affine IO -> affine IO
main = io => consume({ result = {}, io = io })")))
  (is (eq :ok
          (multiplicity-code "proj: affine IO -> affine IO
proj = io => os.printlnErr(\"hi\", io).io")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "bad: (affine Int) -> Int = x => x")))
  (is (eq :multiplicity-mismatch
          (multiplicity-code "bad: (linear Int) -> { result: Unit, io: affine Int }
bad = x => { result = {}, io = x }"))))

(test multiplicity-non-pi-application-fallback-and-record-level-isolation
  ;; Bug #2: mc-analyze-application returns cleanly when function-term has non-Pi type
  (let* ((env (castam::standard-core-environment))
         (kctx (castam::empty-kernel-context))
         (session (castam::make-mc-session :global-env env :definition-id "m:test"))
         (mc-ctx (castam::make-mc-context :kernel kctx :roots nil :session session))
         (bad-app (castam::make-core-app-group
                   :function (castam::make-core-literal :kind :integer :value 1)
                   :arguments (list (castam::make-core-literal :kind :integer :value 2)))))
    (multiple-value-bind (mult usage)
        (castam::mc-analyze-application mc-ctx bad-app t nil)
      (is (eq :default mult))
      (is (null usage))))
  ;; Bug #3: mc-record-field-type does not collide synthetic field levels with outer level 0
  (let* ((env (castam::standard-core-environment))
         (nat (castam::make-core-global :id "std:Nat"))
         (rec-term
           (castam::make-core-record-type
            :fields
            (list (castam::make-core-field :name "n" :type nat)
                  (castam::make-core-field
                   :name "eq"
                   :type (castam::make-equal-type-application
                          nat
                          (castam::make-core-var :index 0)
                          (castam::make-core-var :index 1))))))
         (outer-var (castam::make-sem-neutral-var 0))
         (rec-val (castam::eval-core rec-term (list outer-var) env))
         (eq-type (castam::mc-record-field-type rec-val 1)))
    (is (castam::sem-equal-type-p eq-type))
    (let ((left-level (castam::kernel-semantic-neutral-var-level
                       (castam::sem-equal-type-left eq-type)))
          (right-level (castam::kernel-semantic-neutral-var-level
                        (castam::sem-equal-type-right eq-type))))
      (is (integerp left-level))
      (is (integerp right-level))
      (is (/= left-level right-level)))))
