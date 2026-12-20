(in-package #:castam-tests)

(defparameter *dependent-library*
  "natToBin: total (Nat -> List(Bool))
natToBin = measureRec(
  n => n,
  (n, rec) =>
    n |> (
      (@Z) => Nil
      <| (@S(Z)) => Cons(True, Nil)
      <| (whole @ S(S(k))) =>
        Cons(
          isOdd(whole),
          rec(half(whole), halfLess(k))
        )
    )
)

append: <A: Type>(n: Nat, m: Nat, Vect(n, A), Vect(m, A)) -> Vect(plus(n, m), A)
append <- <A: Type>(
  (@Z, m, @Nil, lst) => lst
  <| (@S(k), m, @Cons(car, cdr), lst) =>
    Cons(car, append(k, m, cdr, lst))
)

index: <A: Type>(n: Nat, i: Fin(n), vec: Vect(n, A)) -> A
index <- <A: Type>(
  (@S(k), @FZ, @Cons(car, _)) => car
  <| (@S(k), @FS(i), @Cons(_, cdr)) => index(k, i, cdr)
)
")

(defun dependent-program-source (source)
  (concatenate 'string *dependent-library* source))

(defun dependent-check (source)
  (castam:check-source (dependent-program-source source)))

(defun dependent-code (source)
  (let ((result (dependent-check source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun dependent-raw-code (source)
  (let ((result (castam:check-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun dependent-ok (source)
  (let ((result (dependent-check source)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    (is (castam::checked-program-p result))
    result))

(defun dependent-definition (program id)
  (or (find id
            (castam::checked-program-definitions program)
            :key #'castam::core-definition-id
            :test #'string=)
      (find id
            (castam::checked-program-runtime-definitions program)
            :key #'castam::core-definition-id
            :test #'string=)))

(defun dependent-total-p (program id)
  (castam::core-definition-total-p (dependent-definition program id)))

(defun dependent-run (source &key (entry "main"))
  (let ((value (castam:run-source (dependent-program-source source) :entry entry)))
    (when (castam::diagnostic-p value)
      (error "unexpected runtime diagnostic ~A: ~A"
             (castam::diagnostic-code value)
             (castam::diagnostic-message value)))
    value))

(defun dependent-format (source &key (entry "main"))
  (castam::oracle-format-value (dependent-run source :entry entry)))

(test dependent-vect-fin-and-literals
  (is (eq :ok (dependent-code "
vec: Vect(2, Int) = [1, 2]
fin: Fin(3) = 2
")))
  (is (eq :type-mismatch
          (dependent-code "
badVec: Vect(3, Int) = [1, 2]
")))
  (is (eq :fin-literal-out-of-bounds
          (dependent-code "
badFin: Fin(3) = 3
")))
  (is (eq :negative-nat-literal
          (dependent-code "
badNat: Nat = -1
")))
  (is (eq :negative-nat-literal
          (dependent-code "
badFinNeg: Fin(3) = -1
")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (dependent-format "
main: () -> Vect(2, Int) = () => [1, 2]")))
  (is (equal "True"
             (dependent-format "
isZeroFin: Fin(3) -> Bool =
  (@FZ) => True
  <| (@FS(_)) => False
main: () -> Bool = () => isZeroFin(0)")))
  (let ((program (dependent-ok "")))
    (dolist (id '("main:append" "main:index"))
      (is (dependent-total-p program id)))
    (dolist (id '("std:Vect" "std:Fin"))
      (let ((definition
              (find id
                    (castam::checked-program-runtime-definitions program)
                    :key #'castam::core-definition-id
                    :test #'string=)))
        (is (not (null definition)))
        (is (castam::core-definition-total-p definition))))))

(test dependent-dependent-patterns-and-coverage
  (is (equal "5"
             (dependent-format "
main: () -> Int = () =>
  index(5, 4, append(2, 3, [1, 2], [3, 4, 5]))")))
  (is (equal "7"
             (dependent-format "
head: <A: Type>(n: erase Nat, Vect(S(n), A)) -> A
head = <A: Type>(_, @Cons(x, _)) => x
main: () -> Int = () => head(0, [7])")))
  (is (eq :not-total
          (dependent-code "
f: total (Nat -> Nat)
f <- (@Z) => Z
")))
  (is (eq :ok
          (dependent-code "
f: Nat -> Nat
f <- (@Z) => Z
")))
  (let* ((program (dependent-ok "
f: Nat -> Nat
f <- (@Z) => Z
"))
         (definition (dependent-definition program "main:f")))
    (is (not (castam::core-definition-total-p definition)))))

(test dependent-equality-rewrite-and-no-confusion
  (let ((program (dependent-ok "")))
    (dolist (id '("std:plusZLeft" "std:plusZRight" "std:plusS"
                  "std:plusComm" "std:sInjective" "std:noZS" "std:noSZ"
                  "std:halfPlusHalfUp" "std:halfLess" "std:decLess"))
      (is (dependent-total-p program id)))
    (let* ((erased (castam::erase-program program))
           (ids (mapcar #'castam::erased-definition-id
                        (castam::erased-program-definitions erased))))
      (is (not (member "std:plusComm" ids :test #'string=)))
      (is (not (member "std:wfNatLess" ids :test #'string=)))
      (is (not (member "std:halfLess" ids :test #'string=)))
      (is (member "std:plus" ids :test #'string=))))
  (is (eq :type-mismatch
          (dependent-code "
badRefl: Equal(S(Z), Z) = Refl
")))
  (is (eq :type-mismatch
          (dependent-code "
badRefine: (x: Nat, y: Nat, Equal(x, y)) -> Equal(S(x), y)
badRefine = (x, y, @Refl) => Refl
")))
  (is (eq :invalid-impossible
          (dependent-code "
badImpossible: Bool -> Bool = (@True) => impossible
")))
  (is (equal "S(S(S(S(S(Z)))))"
             (dependent-format "
useProof: (a: Nat, b: Nat, erase Equal(plus(a, b), plus(b, a))) -> Nat
useProof = (a, b, _) => plus(a, b)
main: () -> Nat = () => useProof(2, 3, plusComm(2, 3))"))))

(test dependent-positivity-and-totality
  (is (eq :ok
          (dependent-raw-code "
GoodPos <- choice { MkGood(List(GoodPos)) }")))
  (is (eq :non-positive-recursive-type
          (dependent-raw-code "
BadNeg <- choice { MkBad((BadNeg) -> Int) }")))
  (is (eq :non-positive-recursive-type
          (dependent-raw-code "
BadParam <- (A: Type) => choice { MkBad(BadParam(Int)) }")))
  (is (eq :non-positive-recursive-type
          (dependent-raw-code "
UnknownType: (Type) -> Type
UnknownType = (A: Type) => A
BadUnknown <- choice { MkBad(UnknownType(BadUnknown)) }")))
  (is (eq :non-positive-recursive-type
          (dependent-raw-code "
c = mutual {
  A: Type
  A = choice { MkA((A) -> Int) }
}")))
  (is (eq :ok
          (dependent-raw-code "
c = mutual {
  A: Type
  A = choice { MkA(B) }
  B: Type
  B = choice { MkB(A) }
}")))
  (let* ((program (dependent-ok "
loop: Nat -> Nat
loop <- (n) => loop(n)

viaHalf: Nat -> Nat
viaHalf <- (n) => viaHalf(half(n))

c = mutual {
  even: Nat -> Bool
  even <- (@Z) => True
       <| (@S(k)) => odd(k)

  odd: Nat -> Bool
  odd <- (@Z) => False
      <| (@S(k)) => even(k)
}
"))
         (loop-def (dependent-definition program "main:loop"))
         (via-half-def (dependent-definition program "main:viaHalf")))
    (is (not (castam::core-definition-total-p loop-def)))
    (is (not (castam::core-definition-total-p via-half-def)))
    (is (dependent-total-p program "main:c")))
  (is (eq :ok
          (dependent-code "
addT: total (Nat, Nat) -> Nat
addT <- (@Z, b) => b
      <| (@S(a), b) => S(addT(a, b))
")))
  (is (eq :not-total
          (dependent-code "
badT: total (Nat -> Nat)
badT <- (@Z) => Z
")))
  (is (eq :not-total
          (dependent-code "
badT2: total (Nat -> Nat)
badT2 <- (n) => badT2(n)
")))
  (is (eq :not-total
          (dependent-raw-code "
loopType: (Nat) -> Type
loopType <- (n) => loopType(n)")))
  (is (eq :non-total-in-type
          (dependent-code "
loop: Nat -> Nat
loop <- (n) => loop(n)
badUse: Vect(loop(0), Int) -> Int
badUse = _ => 0"))))

(test dependent-total-call-closure-and-type-boundary
  (let ((diagnostic
          (dependent-check "
plusBad: (Nat, Nat) -> Nat
plusBad <- (a, b) => plusBad(a, b)

appendBad: <A: Type>(n: Nat, m: Nat, Vect(n, A), Vect(m, A)) ->
  Vect(plusBad(n, m), A)
appendBad = (n, m, xs, ys) => xs
")))
    (is (eq :non-total-in-type (castam::diagnostic-code diagnostic)))
    (is (search "plusBad" (castam::diagnostic-message diagnostic)))
    (is (search "termination proof"
                (castam::diagnostic-message diagnostic))))
  (is (eq :non-total-in-type
          (dependent-code "
loop: Nat -> Nat
loop <- (n) => loop(n)

via: Nat -> Nat
via = (n) => loop(n)

badUse: Vect(via(0), Int) -> Int
badUse = _ => 0")))
  (is (eq :not-total
          (dependent-code "
loop: Nat -> Nat
loop <- (n) => loop(n)

direct: total (Nat -> Nat)
direct = (n) => loop(n)")))
  (is (eq :not-total
          (dependent-code "
loop: Nat -> Nat
loop <- (n) => loop(n)

via: Nat -> Nat
via = (n) => loop(n)

chain: total (Nat -> Nat)
chain = (n) => via(n)")))
  (is (eq :not-total
          (dependent-code "
loop: Nat -> Nat
loop <- (n) => loop(n)

badType: (n: Nat) -> Type
badType = (n) => Vect(loop(n), Int)")))
  (let* ((program
           (dependent-ok "
loop: Nat -> Nat
loop <- (n) => loop(n)

via: Nat -> Nat
via = (n) => loop(n)
"))
         (via-def (dependent-definition program "main:via")))
    (is (not (castam::core-definition-total-p via-def)))))

(test dependent-acc-wfrec-and-measure-rec
  (is (equal "Nil"
             (dependent-format "main: () -> List(Bool) = () => natToBin(0)")))
  (is (equal "Cons(True, Nil)"
             (dependent-format "main: () -> List(Bool) = () => natToBin(1)")))
  (is (equal "Cons(False, Cons(True, Nil))"
             (dependent-format "main: () -> List(Bool) = () => natToBin(2)")))
  (is (equal "Cons(False, Cons(False, Cons(True, Nil)))"
             (dependent-format "main: () -> List(Bool) = () => natToBin(4)")))
  (let ((program (dependent-ok "")))
    (dolist (id '("std:wfNatLess" "std:wfMeasure" "std:measureRec"
                  "std:wfPred" "main:natToBin" "std:accPullback" "std:accPlus"))
      (is (dependent-total-p program id))))
  (is (equal "S(S(S(Z)))"
             (dependent-format "
countdown: total (Nat -> Nat) =
  wfRec(wfPred, (x: Nat, rec: (y: Nat, erase Equal(S(y), x)) -> Nat) =>
    x |> (
      (@Z) => Z
      <| (@S(k)) => S(rec(k, Refl))
    ))
main: () -> Nat = () => countdown(3)")))
  (let* ((term (castam::make-core-wf-rec
                :evidence (kt-var 0)
                :step (kt-var 1)
                :index (kt-var 2)))
         (value (castam::eval-core
                 term
                 (list (castam::make-sem-neutral-var 0)
                       (castam::make-sem-neutral-var 1)
                       (castam::make-sem-neutral-var 2))
                 (kt-env))))
    (is (castam::sem-blocked-wf-rec-p value))))

(test dependent-kernel-defenses
  (let* ((env (kt-env))
         (nat (kt-global "std:Nat"))
         (ctx (castam::kernel-context-extend
               (kt-ctx) "n" (castam::eval-core nat nil env)))
         (forged (castam::make-core-case
                  :scrutinee (kt-var 0)
                  :scrutinee-type nat
                  :result-type nat
                  :alternatives
                  (list
                   (castam::make-core-case-alternative
                    :constructor-name "Z"
                    :constructor-unique-id "std:Nat:ctor:Z"
                    :binders nil
                    :impossible-p t
                    :body nil)))))
    (is (eq :invalid-impossible-branch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env ctx forged
                (castam::eval-core nat nil env)))))))
  (let* ((env (kt-env))
         (nat (kt-global "std:Nat"))
         (zero (castam::make-core-constructor
                :owner nat :name "Z" :unique-id "std:Nat:ctor:Z"
                :arguments nil))
         (one (castam::make-core-constructor
               :owner nat :name "S" :unique-id "std:Nat:ctor:S"
               :arguments (list zero)))
         (refl (castam::make-core-refl :type nat :value one))
         (equality (castam::make-core-equal
                    :type nat :left zero :right one)))
    (is (eq :type-mismatch
            (kt-error-code
             (lambda ()
               (castam::check-core-term
                env (kt-ctx) refl
                (castam::eval-core equality nil env)))))))
  (let* ((env (kt-env))
         (type-term (kt-universe (kt-global "std:Z")))
         (signature (kt-pi (list (kt-binder "A" type-term))
                           type-term))
         (badp (kt-global "m:badp"))
         (int-term (kt-global "std:Int"))
         (choice (castam::make-core-choice
                  :constructors
                  (list (castam::make-core-constructor-spec
                         :name "Mk"
                         :payload-types
                         (list (kt-app badp (list int-term)))))))
         (body (kt-lam (list (kt-binder "A" type-term))
                       choice))
         (definition (castam::make-core-definition
                      :id "m:badp" :kind :inductive
                      :signature signature :body body
                      :total-p t :pure-p t)))
    (is (eq :non-positive-recursive-type
            (kt-error-code
             (lambda ()
               (castam::check-core-definition env definition)))))))

(test dependent-standard-proof-and-int-measure-api
  (is (equal "True"
             (dependent-format
              "main: () -> Bool = () => decLess(1, 2) |> ( (@Yes(_)) => True <| (@No(_)) => False )")))
  (is (equal "False"
             (dependent-format
              "main: () -> Bool = () => decLess(2, 1) |> ( (@Yes(_)) => True <| (@No(_)) => False )")))
  (is (equal "False"
             (dependent-format
              "main: () -> Bool = () => decLess(2, 2) |> ( (@Yes(_)) => True <| (@No(_)) => False )")))
  (is (equal "S(S(S(Z)))"
             (dependent-format "main: () -> Nat = () => intMeasure(3)")))
  (is (equal "Z"
             (dependent-format "main: () -> Nat = () => intMeasure(0)")))
  (is (equal "Z"
             (dependent-format "main: () -> Nat = () => intMeasure(-2)")))
  (is (equal "True"
             (dependent-format
              "main: () -> Bool = () => decPositive(3) |> ( (@Yes(_)) => True <| (@No(_)) => False )")))
  (is (equal "False"
             (dependent-format
              "main: () -> Bool = () => decPositive(0) |> ( (@Yes(_)) => True <| (@No(_)) => False )")))
  (is (equal "False"
             (dependent-format
              "isPositive: (Int) -> Bool = n =>
  decPositive(n) |> ( (@Yes(_)) => True <| (@No(_)) => False )
main: () -> Bool = () => isPositive(-1)")))
  (is (equal "120"
             (dependent-format
              "factorialTotal: total (Int -> Int)
factorialTotal = measureRec(
  intMeasure,
  (n, rec) =>
    decPositive(n) |> (
      (@No(_)) => 1
      <| (@Yes(p)) =>
        n * rec(n - 1, intMeasureStep(n, p))
    )
)
main: () -> Int = () => factorialTotal(5)")))
  (is (equal "1"
             (dependent-format
              "factorialTotal: total (Int -> Int)
factorialTotal = measureRec(
  intMeasure,
  (n, rec) =>
    decPositive(n) |> (
      (@No(_)) => 1
      <| (@Yes(p)) =>
        n * rec(n - 1, intMeasureStep(n, p))
    )
)
main: () -> Int = () => factorialTotal(-3)")))
  (let ((program (dependent-ok "")))
    (is (dependent-total-p program "std:intMeasure"))
    (is (eq :ok
            (dependent-code
             "factorialTotal: total (Int -> Int)
factorialTotal = measureRec(
  intMeasure,
  (n, rec) =>
    decPositive(n) |> (
      (@No(_)) => 1
      <| (@Yes(p)) =>
        n * rec(n - 1, intMeasureStep(n, p))
    )
)")))))

(test dependent-type-universe-levels
  (is (eq :ok
          (dependent-code
           "idType: (Type) -> TypeUniverse(0) = x => x
idTypeBack: (TypeUniverse(0)) -> Type = x => x
u1: TypeUniverse(1) = Int
u1Type: TypeUniverse(1) = Type")))
  (is (eq :type-mismatch
          (dependent-code "bad: TypeUniverse(0) = Type")))
  (is (eq :type-mismatch
          (dependent-code "bad: TypeUniverse(1) = TypeUniverse(1)")))
  (is (eq :ok
          (dependent-code
           "highId = <T: TypeUniverse(1)>(x: T) => x
a: Int = highId<Int>(42)
b: Type = highId<Type>(Int)
c = highId(42)")))
  (is (eq :ok
          (dependent-code
           "uId = <i: Nat, A: TypeUniverse(i)>(x: A) => x
a: Int = uId<0, Int>(5)
b: Type = uId<1, Type>(Int)")))
  (is (eq :type-mismatch
          (dependent-code
           "f = <T: Type>(x: T) => x
bad = f(f)")))
  (is (eq :type-mismatch
          (dependent-code
           "highId = <T: TypeUniverse(1)>(x: T) => x
bad = highId(Type)"))))
