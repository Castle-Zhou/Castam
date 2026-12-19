(in-package #:castam-tests)

(defparameter *stage5-library*
  "plus: (Nat, Nat) -> Nat
plus <- (@Z, b) => b
         <| (@S(a), b) => S(plus(a, b))

plusZRight: (n: Nat) -> Equal(plus(n, Z), n)
plusZRight <- (@Z) => Refl
               <| (@S(k)) => cong(S, plusZRight(k))

plusS: (a: Nat, b: Nat) -> Equal(plus(a, S(b)), S(plus(a, b)))
plusS <- (@Z, b) => Refl
          <| (@S(k), b) => cong(S, plusS(k, b))

plusSuccRight: (a: Nat, b: Nat) -> Equal(plus(S(a), b), S(plus(a, b)))
plusSuccRight = (a, b) => Refl

sInjective: <k: Nat, j: Nat>(Equal(S(k), S(j))) -> Equal(k, j)
sInjective = <k, j>(@Refl) => Refl

noZS: (n: Nat, Equal(S(n), Z)) -> Void
noZS = (n, p) => p |> (@Refl) => impossible

noSZ: (n: Nat, Equal(Z, S(n))) -> Void
noSZ = (n, p) => p |> (@Refl) => impossible

Less: (Nat, Nat) -> Type
Less = (m, n) => { k: Nat, proof: erase Equal(S(plus(m, k)), n) }

WellFounded: <A: Type>(R: (A, A) -> Type) -> Type
WellFounded = <A: Type>(R) => total ((x: A) -> Acc(R, x))


accPlus: (y: Nat, k: Nat, h: Acc(Less, plus(y, k))) -> Acc(Less, y)
accPlus <- (y, @Z, h) => rewrite(sym(plusZRight(y)), h)
        <| (y, @S(k), h) =>
          rewrite(plusS(y, k), h) |>
            ( (@AccIntro(below)) =>
              below(y, { k = k, proof = Refl }) )

wfNatLess: erase WellFounded(Less)
wfNatLess <- (@Z) => AccIntro((y, p) =>
               p.proof |> ( (@Refl) => impossible ))
          <| (@S(k)) => AccIntro((y, p) =>
               accPlus(y, p.k,
                 rewrite(sym(sInjective(p.proof)), wfNatLess(k))))

accPullback: <A: Type>(f: (A) -> Nat, x: A, h: Acc(Less, f(x))) -> Acc((y: A, z: A) => Less(f(y), f(z)), x)
accPullback <- <A: Type>(
  (f, x, h) => h |> ( (@AccIntro(below)) =>
    AccIntro((y, p) => accPullback(f, y, below(f(y), p))) )
)

MeasureLess: <A: Type>(measure: total ((A) -> Nat), y: A, x: A) -> Type
MeasureLess = <A: Type>(measure, y, x) => Less(measure(y), measure(x))

wfMeasure: <A: Type>(measure: total ((A) -> Nat)) -> erase WellFounded((y: A, x: A) => MeasureLess(measure, y, x))
wfMeasure = <A: Type>(measure) => (x: A) =>
  accPullback(measure, x, wfNatLess(measure(x)))

measureRec: <A: Type, B: (A) -> Type>(
  measure: total ((A) -> Nat),
  step: total ((x: A, rec: (y: A, erase Less(measure(y), measure(x))) -> B(y)) -> B(x))
) -> total ((x: A) -> B(x))
measureRec = <A: Type, B: (A) -> Type>(measure, step) =>
  wfRec(wfMeasure(measure), step)

half: Nat -> Nat
half <- (@Z) => Z
     <| (@S(Z)) => Z
     <| (@S(S(k))) => S(half(k))

not: Bool -> Bool
not <- (@True) => False
    <| (@False) => True

isOdd: Nat -> Bool
isOdd <- (@Z) => False
      <| (@S(k)) => not(isOdd(k))

halfPlusHalfUp: (k: Nat) -> Equal(plus(half(k), half(S(k))), k)
halfPlusHalfUp <- (@Z) => Refl
               <| (@S(Z)) => Refl
               <| (@S(S(j))) =>
                 trans(cong(S, plusS(half(j), half(S(j)))),
                       cong(S, cong(S, halfPlusHalfUp(j))))

halfLess: (k: Nat) -> erase Less(half(S(S(k))), S(S(k)))
halfLess = (n) => { k = half(S(n)), proof = cong(S, cong(S, halfPlusHalfUp(n))) }

natToBin: total (Nat -> List(Bool))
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


plusZLeft: (n: Nat) -> Equal(plus(Z, n), n)
plusZLeft = (n) => Refl

plusComm: (a: Nat, b: Nat) -> Equal(plus(a, b), plus(b, a))
plusComm <- (@Z, b) => sym(plusZRight(b))
         <| (@S(a), b) =>
           trans(cong(S, plusComm(a, b)), sym(plusS(b, a)))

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

(defun stage5-program-source (source)
  (concatenate 'string *stage5-library* source))

(defun stage5-check (source)
  (castam:check-source (stage5-program-source source)))

(defun stage5-code (source)
  (let ((result (stage5-check source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun stage5-raw-code (source)
  (let ((result (castam:check-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun stage5-ok (source)
  (let ((result (stage5-check source)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    (is (castam::checked-program-p result))
    result))

(defun stage5-definition (program id)
  (find id
        (castam::checked-program-definitions program)
        :key #'castam::core-definition-id
        :test #'string=))

(defun stage5-total-p (program id)
  (castam::core-definition-total-p (stage5-definition program id)))

(defun stage5-run (source &key (entry "main"))
  (let ((value (castam:run-source (stage5-program-source source) :entry entry)))
    (when (castam::diagnostic-p value)
      (error "unexpected runtime diagnostic ~A: ~A"
             (castam::diagnostic-code value)
             (castam::diagnostic-message value)))
    value))

(defun stage5-format (source &key (entry "main"))
  (castam::oracle-format-value (stage5-run source :entry entry)))

(test stage5-vect-fin-and-literals
  (is (eq :ok (stage5-code "
vec: Vect(2, Int) = [1, 2]
fin: Fin(3) = 2
")))
  (is (eq :type-mismatch
          (stage5-code "
badVec: Vect(3, Int) = [1, 2]
")))
  (is (eq :fin-literal-out-of-bounds
          (stage5-code "
badFin: Fin(3) = 3
")))
  (is (eq :negative-nat-literal
          (stage5-code "
badNat: Nat = -1
")))
  (is (eq :negative-nat-literal
          (stage5-code "
badFinNeg: Fin(3) = -1
")))
  (is (equal "Cons(1, Cons(2, Nil))"
             (stage5-format "
main: () -> Vect(2, Int) = () => [1, 2]")))
  (is (equal "True"
             (stage5-format "
isZeroFin: Fin(3) -> Bool =
  (@FZ) => True
  <| (@FS(_)) => False
main: () -> Bool = () => isZeroFin(0)")))
  (let ((program (stage5-ok "")))
    (dolist (id '("main:plus" "main:append" "main:index"))
      (is (stage5-total-p program id)))
    (dolist (id '("std:Vect" "std:Fin"))
      (let ((definition
              (find id
                    (castam::checked-program-runtime-definitions program)
                    :key #'castam::core-definition-id
                    :test #'string=)))
        (is (not (null definition)))
        (is (castam::core-definition-total-p definition))))))

(test stage5-dependent-patterns-and-coverage
  (is (equal "5"
             (stage5-format "
main: () -> Int = () =>
  index(5, 4, append(2, 3, [1, 2], [3, 4, 5]))")))
  (is (equal "7"
             (stage5-format "
head: <A: Type>(n: erase Nat, Vect(S(n), A)) -> A
head = <A: Type>(_, @Cons(x, _)) => x
main: () -> Int = () => head(0, [7])")))
  (is (eq :not-total
          (stage5-code "
f: total (Nat -> Nat)
f <- (@Z) => Z
")))
  (is (eq :ok
          (stage5-code "
f: Nat -> Nat
f <- (@Z) => Z
")))
  (let* ((program (stage5-ok "
f: Nat -> Nat
f <- (@Z) => Z
"))
         (definition (stage5-definition program "main:f")))
    (is (not (castam::core-definition-total-p definition)))))

(test stage5-equality-rewrite-and-no-confusion
  (let ((program (stage5-ok "")))
    (dolist (id '("main:plusZLeft" "main:plusZRight" "main:plusS"
                  "main:plusComm" "main:sInjective" "main:noZS" "main:noSZ"
                  "main:halfPlusHalfUp" "main:halfLess"))
      (is (stage5-total-p program id)))
    (let* ((erased (castam::erase-program program))
           (ids (mapcar #'castam::erased-definition-id
                        (castam::erased-program-definitions erased))))
      (is (not (member "main:plusComm" ids :test #'string=)))
      (is (not (member "main:wfNatLess" ids :test #'string=)))
      (is (not (member "main:halfLess" ids :test #'string=)))
      (is (member "main:plus" ids :test #'string=))))
  (is (eq :type-mismatch
          (stage5-code "
badRefl: Equal(S(Z), Z) = Refl
")))
  (is (eq :type-mismatch
          (stage5-code "
badRefine: (x: Nat, y: Nat, Equal(x, y)) -> Equal(S(x), y)
badRefine = (x, y, @Refl) => Refl
")))
  (is (eq :invalid-impossible
          (stage5-code "
badImpossible: Bool -> Bool = (@True) => impossible
")))
  (is (equal "S(S(S(S(S(Z)))))"
             (stage5-format "
useProof: (a: Nat, b: Nat, erase Equal(plus(a, b), plus(b, a))) -> Nat
useProof = (a, b, _) => plus(a, b)
main: () -> Nat = () => useProof(2, 3, plusComm(2, 3))"))))

(test stage5-positivity-and-totality
  (is (eq :ok
          (stage5-raw-code "
GoodPos <- choice { MkGood(List(GoodPos)) }")))
  (is (eq :non-positive-recursive-type
          (stage5-raw-code "
BadNeg <- choice { MkBad((BadNeg) -> Int) }")))
  (is (eq :non-positive-recursive-type
          (stage5-raw-code "
BadParam <- (A: Type) => choice { MkBad(BadParam(Int)) }")))
  (is (eq :non-positive-recursive-type
          (stage5-raw-code "
UnknownType: (Type) -> Type
UnknownType = (A: Type) => A
BadUnknown <- choice { MkBad(UnknownType(BadUnknown)) }")))
  (is (eq :non-positive-recursive-type
          (stage5-raw-code "
c = mutual {
  A: Type
  A = choice { MkA((A) -> Int) }
}")))
  (is (eq :ok
          (stage5-raw-code "
c = mutual {
  A: Type
  A = choice { MkA(B) }
  B: Type
  B = choice { MkB(A) }
}")))
  (let* ((program (stage5-ok "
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
         (loop-def (stage5-definition program "main:loop"))
         (via-half-def (stage5-definition program "main:viaHalf")))
    (is (not (castam::core-definition-total-p loop-def)))
    (is (not (castam::core-definition-total-p via-half-def)))
    (is (stage5-total-p program "main:c")))
  (is (eq :ok
          (stage5-code "
addT: total (Nat, Nat) -> Nat
addT <- (@Z, b) => b
      <| (@S(a), b) => S(addT(a, b))
")))
  (is (eq :not-total
          (stage5-code "
badT: total (Nat -> Nat)
badT <- (@Z) => Z
")))
  (is (eq :not-total
          (stage5-code "
badT2: total (Nat -> Nat)
badT2 <- (n) => badT2(n)
")))
  (is (eq :not-total
          (stage5-raw-code "
loopType: (Nat) -> Type
loopType <- (n) => loopType(n)")))
  (is (eq :non-total-in-type
          (stage5-code "
loop: Nat -> Nat
loop <- (n) => loop(n)
badUse: Vect(loop(0), Int) -> Int
badUse = _ => 0"))))

(test stage5-acc-wfrec-and-measure-rec
  (is (equal "Nil"
             (stage5-format "main: () -> List(Bool) = () => natToBin(0)")))
  (is (equal "Cons(True, Nil)"
             (stage5-format "main: () -> List(Bool) = () => natToBin(1)")))
  (is (equal "Cons(False, Cons(True, Nil))"
             (stage5-format "main: () -> List(Bool) = () => natToBin(2)")))
  (is (equal "Cons(False, Cons(False, Cons(True, Nil)))"
             (stage5-format "main: () -> List(Bool) = () => natToBin(4)")))
  (let ((program (stage5-ok "")))
    (dolist (id '("main:wfNatLess" "main:wfMeasure" "main:measureRec"
                  "main:natToBin" "main:accPullback" "main:accPlus"))
      (is (stage5-total-p program id))))
  (is (equal "S(S(S(Z)))"
             (stage5-format "
Pred = (y: Nat, x: Nat) => Equal(S(y), x)
wfPred: (n: Nat) -> Acc(Pred, n)
wfPred <- (@Z) => AccIntro((y, p) =>
             p |> ( (@Refl) => impossible ))
       <| (@S(k)) => AccIntro((y, p) =>
             rewrite(sym(sInjective(p)), wfPred(k)))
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

(test stage5-kernel-defenses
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
