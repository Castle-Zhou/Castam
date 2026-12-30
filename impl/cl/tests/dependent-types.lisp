(in-package #:castam-tests)

(in-suite castam-unit-tests)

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
  (is (equal "[1, 2]"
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
  (is (eq :non-exhaustive-pattern
          (dependent-code "
f: total (Nat -> Nat)
f <- (@Z) => Z
")))
  (is (eq :non-exhaustive-pattern
          (dependent-code "
f: Nat -> Nat
f <- (@Z) => Z
"))))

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
  (is (equal "5"
             (dependent-format "
useProof: (a: Nat, b: Nat, erase Equal(plus(a, b), plus(b, a))) -> Nat
useProof = (a, b, _) => plus(a, b)
main: () -> Nat = () => useProof(2, 3, plusComm(2, 3))"))))

(test dependent-equality-explicit-type-argument
  (is (eq :ok
          (dependent-code "f: <A: Type>(A, A) -> Type = Equal")))
  (is (eq :ok
          (dependent-code
           "keepRel: (r: (<A: Type>(A, A) -> Type)) -> (<A: Type>(A, A) -> Type) = (r) => r
f: <A: Type>(A, A) -> Type = keepRel(Equal)")))
  (let* ((program (dependent-ok "p: Equal(1, 1) = Refl"))
         (def (dependent-definition program "main:p"))
         (sig (castam::core-definition-signature def))
         (env (castam::checked-program-global-env program))
         (value (castam::eval-core sig nil env))
         (readback (castam::readback-value value 0)))
    (is (castam::core-equal-application-p sig))
    (is (castam::sem-equal-type-p value))
    (is (castam::core-equal-application-p readback))
    (is (equal "Equal(1, 1)"
               (castam::repl-format-doc-string
                (castam::repl-core-term-doc readback)))))
  (is (eq :ok
          (dependent-code "p: Equal<Int>(1, 1) = Refl")))
  (is (eq :ok
          (dependent-code "eqOne: (Int) -> Type = (x) => Equal<Int>(x, 1)")))
  (is (eq :type-mismatch
          (dependent-code "p: Equal<Int>(True, True) = Refl")))
  (is (eq :type-mismatch
          (dependent-code "p: Equal<Int>(1, 2) = Refl")))
  (is (eq :type-mismatch
          (dependent-code "p: Equal(1, 2) = Refl")))
  (is (eq :arity-mismatch
          (dependent-code "p: Equal<Int, Int>(1, 1) = Refl")))
  (is (eq :arity-mismatch
          (dependent-code "p: Equal<Int>(1, 1, 1) = Refl"))))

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
  (is (eq :non-exhaustive-pattern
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

(test dependent-total-diagnostic-details
  (let* ((diagnostic
           (dependent-check "
badT2: total (Nat -> Nat)
badT2 <- (n) => badT2(n)"))
         (details (castam::diagnostic-details diagnostic))
         (call-span (getf details :call-span)))
    (is (eq :not-total (castam::diagnostic-code diagnostic)))
    (is (eq :non-decreasing-recursion (getf details :reason)))
    (is (not (null call-span)))
    (is (equal call-span (castam::diagnostic-span diagnostic)))
    (is (= 0 (getf details :parameter-index)))
    (is (equal "n" (getf details :parameter-name)))
    (is (search "not a strictly smaller"
                (castam::diagnostic-message diagnostic))))
  (let* ((diagnostic
           (dependent-check "
inc: total (Nat -> Nat)
inc <- (@Z) => Z
  <| (@S(k)) => inc(S(k))"))
         (details (castam::diagnostic-details diagnostic)))
    (is (eq :not-total (castam::diagnostic-code diagnostic)))
    (is (eq :non-decreasing-recursion (getf details :reason)))
    (is (= 0 (getf details :parameter-index)))
    (is (null (getf details :parameter-name)))
    (is (member "S" (getf details :constructors) :test #'string=))
    (is (search "under constructor \"S\""
                (castam::diagnostic-message diagnostic))))
  (let* ((diagnostic
           (dependent-check "
loop: Nat -> Nat
loop <- (n) => loop(n)
bad: total (Nat -> Nat)
bad = (n) => loop(n)"))
         (details (castam::diagnostic-details diagnostic)))
    (is (eq :not-total (castam::diagnostic-code diagnostic)))
    (is (eq :external-non-total (getf details :reason)))
    (is (equal "main:loop" (getf details :callee)))
    (is (not (null (getf details :call-span))))
    (is (search "lacks a termination proof"
                (castam::diagnostic-message diagnostic)))))

(defun dependent-global-ids-in-term (term)
  (let ((ids nil))
    (labels ((walk (node)
               (etypecase node
                 (castam::core-var nil)
                 (castam::core-global
                  (pushnew (castam::core-global-id node)
                           ids :test #'string=))
                 (castam::core-universe
                  (walk (castam::core-universe-level node)))
                 (castam::core-pi-group
                  (dolist (binder (castam::core-pi-group-binders node))
                    (walk (castam::core-binder-type binder)))
                  (walk (castam::core-pi-group-result node)))
                 (castam::core-lam-group
                  (dolist (binder (castam::core-lam-group-binders node))
                    (walk (castam::core-binder-type binder)))
                  (walk (castam::core-lam-group-body node)))
                 (castam::core-app-group
                  (walk (castam::core-app-group-function node))
                  (dolist (argument (castam::core-app-group-arguments node))
                    (walk argument)))
                 (castam::core-record-type
                  (dolist (field (castam::core-record-type-fields node))
                    (walk (castam::core-field-type field))))
                 (castam::core-record-value
                  (dolist (entry (castam::core-record-value-entries node))
                    (walk (castam::core-record-entry-value entry))))
                 (castam::core-projection
                  (walk (castam::core-projection-object node)))
                 (castam::core-let
                  (walk (castam::core-binder-type
                         (castam::core-let-binder node)))
                  (walk (castam::core-let-value node))
                  (walk (castam::core-let-body node)))
                 (castam::core-literal nil)
                 (castam::core-constructor-spec
                  (dolist (payload
                           (castam::core-constructor-spec-payload-types node))
                    (walk payload)))
                 (castam::core-choice
                  (dolist (constructor (castam::core-choice-constructors node))
                    (walk constructor)))
                 (castam::core-constructor
                  (walk (castam::core-constructor-owner node))
                  (dolist (argument
                           (castam::core-constructor-arguments node))
                    (walk argument)))
                 (castam::core-case-alternative
                  (dolist (binder
                           (castam::core-case-alternative-binders node))
                    (walk (castam::core-binder-type binder)))
                  (when (castam::core-case-alternative-body node)
                    (walk (castam::core-case-alternative-body node))))
                 (castam::core-case
                  (walk (castam::core-case-scrutinee node))
                  (walk (castam::core-case-scrutinee-type node))
                  (walk (castam::core-case-result-type node))
                  (dolist (alternative
                           (castam::core-case-alternatives node))
                    (walk alternative)))
                 (castam::core-rec-entry
                  (walk (castam::core-rec-entry-type node))
                  (walk (castam::core-rec-entry-body node)))
                 (castam::core-rec-group
                  (dolist (entry (castam::core-rec-group-entries node))
                    (walk entry)))
                 (castam::core-meta nil)
                 (castam::core-newtype
                  (walk (castam::core-newtype-underlying node)))
                 (castam::core-coerce
                  (walk (castam::core-coerce-term node))
                  (walk (castam::core-coerce-type node)))
                 (castam::core-multiplicity
                  (walk (castam::core-multiplicity-type node)))
                 (castam::core-refl
                  (walk (castam::core-refl-type node))
                  (walk (castam::core-refl-value node)))
                 (castam::core-rewrite
                  (walk (castam::core-rewrite-motive node))
                  (walk (castam::core-rewrite-proof node))
                  (walk (castam::core-rewrite-value node)))
                 (castam::core-acc
                  (dolist (ty (castam::core-acc-types node))
                    (walk ty))
                  (walk (castam::core-acc-relation node))
                  (dolist (idx (castam::core-acc-indices node))
                    (walk idx)))
                 (castam::core-acc-intro
                  (dolist (ty (castam::core-acc-intro-types node))
                    (walk ty))
                  (walk (castam::core-acc-intro-relation node))
                  (dolist (idx (castam::core-acc-intro-indices node))
                    (walk idx))
                  (walk (castam::core-acc-intro-below node)))
                 (castam::core-wf-rec
                  (walk (castam::core-wf-rec-evidence node))
                  (walk (castam::core-wf-rec-step node))
                  (dolist (idx (castam::core-wf-rec-indices node))
                    (walk idx))))))
      (walk term))
    ids))

(test dependent-prelude-total-closure
  (let* ((program (dependent-ok ""))
         (environment
           (castam::checked-program-global-env program))
         (definitions
           (castam::checked-program-runtime-definitions program))
         (checked 0)
         (violations nil))
    (dolist (definition definitions)
      (let ((id (castam::core-definition-id definition))
            (kind (castam::core-definition-kind definition))
            (body (castam::core-definition-body definition)))
        (when (and (castam::core-definition-total-p definition)
                   (not (string= id "std:primitive:$export"))
                   (member kind '(:function :recursive-function :alias)))
          (incf checked)
          (let ((ids
                  (remove-duplicates
                   (append
                    (dependent-global-ids-in-term
                     (castam::core-definition-signature definition))
                    (when body
                      (dependent-global-ids-in-term body)))
                   :test #'string=)))
            (dolist (target-id ids)
              (let ((target
                      (castam::lookup-core-definition
                       environment target-id)))
                (when (and target
                           (member
                            (castam::core-definition-kind target)
                            '(:function :recursive-function
                              :alias :type-family :oracle))
                           (or (not (castam::core-definition-total-p target))
                               (not (castam::core-definition-pure-p target))))
                  (push (list id target-id) violations))))))))
    (is (plusp checked))
    (is (null (nreverse violations)))))

(test dependent-acc-wfrec-and-measure-rec
  (is (equal "[]"
             (dependent-format "main: () -> List(Bool) = () => natToBin(0)")))
  (is (equal "[True]"
             (dependent-format "main: () -> List(Bool) = () => natToBin(1)")))
  (is (equal "[False, True]"
             (dependent-format "main: () -> List(Bool) = () => natToBin(2)")))
  (is (equal "[False, False, True]"
             (dependent-format "main: () -> List(Bool) = () => natToBin(4)")))
  (let ((program (dependent-ok "")))
    (dolist (id '("std:wfNatLess" "std:wfMeasure" "std:measureRec"
                  "std:wfPred" "main:natToBin" "std:accPullback" "std:accPlus"))
      (is (dependent-total-p program id))))
  (is (equal "3"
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
                :indices (list (kt-var 2))))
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
         (equality (castam::make-equal-type-application
                    nat zero one)))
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
  (is (equal "3"
             (dependent-format "main: () -> Nat = () => intMeasure(3)")))
  (is (equal "0"
             (dependent-format "main: () -> Nat = () => intMeasure(0)")))
  (is (equal "0"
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
bad = highId(Type)")))
  (is (eq :ok
          (dependent-code
           "swapArrow = <i: Nat, j: Nat, A: TypeUniverse(i), B: TypeUniverse(j)>(flag: Bool) =>
  let @True = flag else (B -> A) in
  (A -> B)")))
  (is (eq :type-mismatch
          (dependent-code
           "uId = <i: Nat, A: TypeUniverse(i)>(x: A) => x
highId = <T: TypeUniverse(1)>(x: T) => x
bad = highId(uId)")))
  (is (eq :type-mismatch
          (dependent-code
           "bad: (y: erase Nat) -> TypeUniverse(S(y))
bad = y => (<i: Nat, A: TypeUniverse(i)>(x: A) -> A)"))))

(test dependent-equal-proof-irrelevance
  (is (eq :ok
          (dependent-code
           "kProof: (n: Nat, p: Equal(n, n)) -> Equal(p, Refl) = (n, p) => Refl")))
  (is (eq :ok
          (dependent-code
           "uipProof: <A: Type, x: A, y: A>(p: Equal(x, y), q: Equal(x, y)) -> Equal(p, q) = (p, q) => Refl")))
  (is (eq :ok
          (dependent-code
           "pathProof: (n: Nat) -> Equal(sym(sym(plusZRight(n))), plusZRight(n)) = n => Refl")))
  (is (eq :ok
          (dependent-code
           "eraseProofEq: (n: Nat, p: erase Equal(plus(n, Z), n), q: erase Equal(plus(n, Z), n)) -> Equal(p, q)
eraseProofEq = (n, p, q) => Refl")))
  (is (eq :ok
          (dependent-code
           "metaChain: (n: Nat) -> Equal(plus(n, Z), n)
metaChain = n => trans(Refl, plusZRight(n))")))
  (is (eq :ok
          (dependent-code
           "localSwap: (n: Nat, P: (Equal(plus(n, Z), n)) -> Type, p: Equal(plus(n, Z), n), q: Equal(plus(n, Z), n), v: P(p)) -> P(q)
localSwap = (n, P, p, q, v) => v")))
  (is (eq :ok
          (dependent-code
           "recordSwap: (n: Nat, P: (Equal(plus(n, Z), n)) -> Type, p: Equal(plus(n, Z), n), q: Equal(plus(n, Z), n), r: { v: P(p) }) -> { v: P(q) }
recordSwap = (n, P, p, q, r) => r")))
  (is (eq :type-mismatch
          (dependent-code "bad: Equal(1, 2) = Refl")))
  (is (eq :type-mismatch
          (dependent-code "bad: (n: Nat, p: Equal(plus(n, Z), n)) -> Equal(n, plus(n, Z)) = (n, p) => Refl"))))

(test dependent-equal-proof-irrelevance-keeps-proof-erasure
  (let* ((program (dependent-ok
                   "pLocal: (n: Nat, p: Equal(n, n)) -> Equal(p, Refl) = (n, p) => Refl"))
         (erased (castam::erase-program program))
         (ids (mapcar #'castam::erased-definition-id
                      (castam::erased-program-definitions erased))))
    (is (not (member "pLocal" ids :test #'string=)))))

(test dependent-rewrite-block
  (let ((program (dependent-ok
                  "plusCommBlock: (n: Nat, m: Nat) -> Equal(plus(n, m), plus(m, n))
plusCommBlock <-
  (@Z, b) => sym(plusZRight(b))
  <| (@S(k), m) => rewrite { plusComm(k, m), plusS(m, k), Refl }

chain3: <A: Type, x: A, y: A, z: A, w: A>(p: Equal(x, y), q: Equal(y, z), r: Equal(z, w)) -> Equal(x, w)
chain3 = (p, q, r) => rewrite { p, q, r, Refl, }

withLet: (n: Nat, m: Nat) -> Equal(plus(n, m), plus(m, n))
withLet <-
  (@Z, b) => sym(plusZRight(b))
  <| (@S(k), m) =>
    let @ = { ih = withLet(k, m), step = plusS(m, k) } in
    rewrite { ih, step, Refl }
"))) 
    (is (dependent-total-p program "main:plusCommBlock")))
  (is (eq :ok
          (dependent-code
           "r: (n: Nat, p: Equal(n, Z)) -> Equal(n, Z) = (n, p) => rewrite { p, Refl }")))
  (is (eq :parse-error (dependent-code "f = rewrite {}")))
  (is (eq :parse-error (dependent-code "f = rewrite { Refl }")))
  (is (eq :duplicate-definition
          (dependent-code "rewrite: (Int) -> Int = (x) => x"))))

(test surface-keywords-cannot-be-bound
  (dolist (keyword castam::*surface-keywords*)
    (is (not (eq :ok (dependent-raw-code
                      (format nil "f: (Int) -> Int = (~A) => ~A" keyword keyword))))
        "parameter binding should reject keyword ~A" keyword)
    (is (not (eq :ok (dependent-raw-code
                      (format nil "main: () -> Int = () => let ~A = 1 in ~A"
                              keyword keyword))))
        "let binding should reject keyword ~A" keyword))
  (is (eq :ok
          (dependent-raw-code "f: (Int) -> Int = (Refl) => Refl"))
      "local shadowing of builtin names remains allowed")
  (is (eq :ok
          (dependent-raw-code "r = { as = 1, let = 2 }
v = r.as + r.let
"))
      "keyword record field keys remain allowed"))

(test dependent-decide-and-deceq
  (dolist (source
           (list
            "lessA: Less(2, 5) = decide(decLess(2, 5))"
            "eqA: Equal<Nat>(2, 2) = decide(decEqNat(2, 2))"
            "viaIface: Equal<Nat>(3, 3) = decide(decEq(3, 3))"
            "viaList: Equal<List(Nat)>([2, 3], [2, 3]) = decide(decEq([2, 3], [2, 3]))"
            "inferred = decide(decLess(1, 3))
checkT: Less(1, 3) = inferred"
            "genUse: (n: Nat, m: Nat) -> Dec(Equal(n, m))
genUse = (n, m) => decEq(n, m)"
            "eqMeth: (n: Nat, m: Nat) -> Dec(Equal(n, m))
eqMeth = (n, m) => decEq(n, m)"
            "SelfEqI = interface (A: Type) => { selfEq: (x: A) -> Equal(x, x) }
impl SelfEqI(Nat) = { selfEq = x => Refl }
tUse: (x: Nat) -> Equal(x, x)
tUse = x => selfEq(x)"
            "forwardDec: (d: Dec(Equal<Nat>(1, 1))) -> Dec(Equal<Nat>(1, 1))
forwardDec = d => d |> ((@Yes(p)) => Yes(p) <| (@No(c)) => No(c))"))
    (is (eq :ok (dependent-raw-code source)))))

(test dependent-decide-diagnostics
  (is (eq :decide-refuted
          (dependent-raw-code "bad: Equal<Nat>(2, 3) = decide(decEqNat(2, 3))")))
  (is (eq :decide-refuted
          (dependent-raw-code "bad: Less(5, 2) = decide(decLess(5, 2))")))
  (is (eq :decide-stuck
          (dependent-raw-code
           "bad: (n: Nat, d: Dec(Less(n, 5))) -> Less(n, 5) = (n, d) => decide(d)")))
  (is (eq :type-mismatch (dependent-raw-code "bad = decide(1)")))
  (is (eq :arity-mismatch (dependent-raw-code "bad = decide()")))
  (is (eq :arity-mismatch
          (dependent-raw-code "bad = decide(decLess(1, 2), decLess(1, 2))")))
  (is (eq :non-total-in-type
          (dependent-raw-code
           "loopDec: (n: Nat) -> Dec(Equal<Nat>(n, n))
loopDec <- n => loopDec(n)
bad: Equal<Nat>(1, 1) = decide(loopDec(1))"))))

(test dependent-acc-irrelevance-wfrec-unfold-and-multi-arg
  ;; 1. Acc definitional proof irrelevance
  (is (eq :ok
          (dependent-code
           "accIrrel: (n: Nat, p: Acc(Less, n), q: Acc(Less, n)) -> Equal(p, q)
accIrrel = (n, p, q) => Refl")))
  ;; 2. wfRecUnfold unfolds symbolic wfRec calls without axioms
  (is (eq :ok
          (dependent-code
           "cdStep: total ((x: Nat, rec: (y: Nat, erase Equal(S(y), x)) -> Nat) -> Nat)
cdStep = (x, rec) =>
  x |> (
    (@Z) => Z
    <| (@S(k)) => S(rec(k, Refl))
  )

cd: total (Nat -> Nat)
cd = wfRec(wfPred, cdStep)

cdUnfold: (n: Nat) -> Equal(cd(n), cdStep(n, (y, p) => cd(y)))
cdUnfold = (n) => wfRecUnfold(wfPred, cdStep, n)

cdSuccEq: (k: Nat) -> Equal(cd(S(k)), S(cd(k)))
cdSuccEq = (k) => Refl")))
  ;; 3. Soundness defense: bad rec return type is rejected
  (is (eq :invalid-wf-rec-step
          (dependent-code
           "BadF: Nat -> Type
BadF = (n) => n |> ((@Z) => Unit <| (@S(_)) => Void)

badStep: (x: Nat, rec: (y: Nat, erase Equal(S(y), x)) -> Void) -> BadF(x)
badStep = (x, rec) =>
  x |> (
    (@Z) => {}
    <| (@S(k)) => rec(k, Refl)
  )

exploit: Void
exploit = wfRec(wfPred, badStep)(S(Z))")))
  ;; 4. Multi-argument Acc and wfRec (2-arg Ackermann with prelude wfLexNat)
  (is (equal "7"
             (dependent-format
              "ack: total ((Nat, Nat) -> Nat)
ack = wfRec(
  wfLexNat,
  (m, n, rec) =>
    m |> (
      (@Z) => S(n)
      <| (@S(m1)) =>
        n |> (
          (@Z) => rec(m1, S(Z), LexLeft(Refl))
          <| (@S(n1)) =>
            rec(m1, rec(S(m1), n1, LexRight(Refl, Refl)), LexLeft(Refl))
        )
    )
)

main: () -> Nat = () => ack(2, 2)"))))

(test dependent-decide-runtime-erasure
  (let ((program (dependent-ok
                  "eqP: Equal<Nat>(2, 2) = decide(decEqNat(2, 2))")))
    (let* ((erased (castam::erase-program program))
           (ids (mapcar #'castam::erased-definition-id
                        (castam::erased-program-definitions erased))))
      (is (not (member "main:eqP" ids :test #'string=)))))
  (is (equal "2"
             (dependent-format
              "yesTag: (d: Dec(Equal<Nat>(2, 2))) -> Bool
yesTag = d => d |> ((@Yes(p)) => True <| (@No(c)) => False)
noTag: (d: Dec(Equal<Nat>(3, 2))) -> Bool
noTag = d => d |> ((@Yes(p)) => False <| (@No(c)) => True)
lessK: (d: Dec(Less(2, 5))) -> Nat
lessK = d => d |> ((@Yes(p)) => p.k <| (@No(c)) => 99)
main: () -> Nat = () => if yesTag(decEq(2, 2)) && noTag(decEq(3, 2)) then lessK(decLess(2, 5)) else 99"))))

(test dependent-constructor-proof-tail-and-proof-goal-solver
  ;; Full Parity view: named runtime payload + fixed-erased proof tail,
  ;; Refl + local-context `let _ = ...` + bare pattern omission + explicit `proof { p }`
  (is (elab-ok "Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}

parity: (n: Nat) -> Parity(n)
parity <-
  (@Z) => Even(Z)
  <| (@S(Z)) => Odd(Z)
  <| (@S(S(k))) =>
    parity(k) |> (
      (@Even(h) proof { p }) =>
        let _ = trans(cong(S, plusS(h, h)), cong(S, cong(S, p))) in
        Even(S(h))
      <| (@Odd(h) proof { p }) =>
        let _ = trans(cong(S, cong(S, plusS(h, h))), cong(S, cong(S, p))) in
        Odd(S(h))
    )

halfOf: Nat -> Nat
halfOf = (n) =>
  parity(n) |> (
    (@Even(h)) => h
    <| (@Odd(h)) => h
  )

// Omitting `proof { ... }` still exposes the hidden proof binder in context for :proof-goal
repack: (n: Nat, p: Parity(n)) -> Parity(n)
repack = (n, p) =>
  p |> (
    (@Even(h)) => Even(h)
    <| (@Odd(h)) => Odd(h)
  )

// Definitional proof irrelevance on constructor proof arguments
evenDirect: Parity(Z) = Even(Z)
evenViaSym: Parity(Z) =
  let p = Refl as Equal(plus(Z, Z), Z) in
  let _ = sym(p) in
  Even(Z)
twoWays: Equal(evenDirect, evenViaSym) = Refl

// Zero-payload constructor with proof + multi-proof constructor
ZeroOrPair: Nat -> Type
ZeroOrPair = (n) => choice {
  IsZero proof { Equal(n, Z) },
  TwoProofs(x: Nat) proof { Equal(x, x), Equal(plus(x, Z), x) }
}

mkZero: ZeroOrPair(Z) = IsZero
mkTwo: (n: Nat) -> ZeroOrPair(n) = n =>
  let _ = plusZRight(n) in
  TwoProofs(n)

extractZero: (z: ZeroOrPair(Z)) -> Equal(Z, Z)
extractZero = z =>
  z |> (
    (@IsZero proof { p }) => p
    <| (@TwoProofs(x) proof { p, _ }) => Refl
  )

checkSix: Equal(halfOf(6), 3) = Refl
checkSeven: Equal(halfOf(7), 3) = Refl
main: () -> Nat = () => halfOf(10)"))
  ;; Unsolvable proof obligation fails with :unsolved-proof-goal
  (let ((diag (elab-diagnostic "Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}
bad: Parity(Z) = Even(S(Z))")))
    (is (not (null diag)))
    (when diag
      (is (eq :unsolved-proof-goal (castam:diagnostic-code diag)))
      (is (search "let _ =" (castam:diagnostic-message diag)))))
  ;; Wrong proof pattern arity fails with :constructor-arity
  (is (eq :constructor-arity
          (elab-code "Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}
bad: (n: Nat, p: Parity(n)) -> Nat = (n, p) =>
  p |> (
    (@Even(h) proof { p1, p2 }) => h
    <| (@Odd(h)) => h
  )")))
  ;; Parser rejects explicit `= ...` inside constructor proof declaration
  (signals castam::parser-error
    (castam:parse-program-raw "Bad = choice { C(x: Nat) proof { Equal(x, x) = Refl } }"))
  ;; Parser rejects empty `proof {}`
  (signals castam::parser-error
    (castam:parse-program-raw "Bad = choice { C(x: Nat) proof {} }"))
  ;; Kernel rejects non-erased proof-binder in core-constructor-spec
  (let* ((bad-pb (castam::make-core-binder
                  :name "$proof0"
                  :type (castam::make-core-global :id "std:Nat")
                  :multiplicity :default
                  :visibility :implicit))
         (bad-spec (castam::make-core-constructor-spec
                    :name "Bad"
                    :payload-types (list (castam::make-core-global :id "std:Nat"))
                    :payload-multiplicities (list :default)
                    :proof-binders (list bad-pb)))
         (bad-choice (castam::make-core-choice :constructors (list bad-spec))))
    (handler-case
        (progn
          (castam::infer-core-term (castam::standard-core-environment)
                                   (castam::empty-kernel-context)
                                   bad-choice)
          (fail "expected kernel to reject non-erased proof binder"))
      (castam::core-type-error (c)
        (is (eq :invalid-multiplicity (castam::core-type-error-code c)))))))

(test dependent-top-level-proof-ensures
  ;; 1. Full reverse + where private lemmas + verification context (direct & let) + runtime eval
  (is (equal "4"
             (dependent-format
              "SameLen: <A: Type>(List(A)) -> Type
SameLen = <A: Type>(orig) => choice {
  MkSameLen(items: List(A)) proof { Equal(length(items), length(orig)) }
}

myRevAcc: <A: Type>(List(A), List(A)) -> List(A)
myRevAcc <- <A: Type>(
  (@Nil, acc) => acc
  <| (@Cons(x, xs), acc) => myRevAcc<A>(xs, Cons(x, acc))
)

myRev: <A: Type>(xs: List(A)) -> List(A)
myRev = <A: Type>(xs) => myRevAcc<A>(xs, Nil)

proof myRev = {
  ensures: Equal(length(result), length(xs)) = revLen
} where {
  revAccLen: <A: Type>(xs: List(A), acc: List(A)) -> Equal(length(myRevAcc<A>(xs, acc)), plus(length(xs), length(acc)))
  revAccLen <- <A: Type>(
    (@Nil, acc) => Refl
    <| (@Cons(x, xs), acc) =>
      trans(revAccLen<A>(xs, Cons(x, acc)), plusS(length(xs), length(acc)))
  )

  revLen: <A: Type>(xs: List(A)) -> Equal(length(myRev<A>(xs)), length(xs))
  revLen = <A: Type>(xs) =>
    trans(revAccLen<A>(xs, Nil), plusZRight(length(xs)))
}

wrapDirect: <A: Type>(xs: List(A)) -> SameLen<A>(xs)
wrapDirect = <A: Type>(xs) => MkSameLen(myRev<A>(xs))

wrapLet: <A: Type>(xs: List(A)) -> SameLen<A>(xs)
wrapLet = <A: Type>(xs) =>
  let ys = myRev<A>(xs) in
  MkSameLen(ys)

main: () -> Nat = () =>
  wrapLet<Int>([1, 2, 3, 4]) |> ((@MkSameLen(items)) => length(items))")))
  ;; 2. Private where lemma does not leak out of proof block
  (is (eq :unknown-name
          (elab-code "inc: (n: Nat) -> Nat
inc = (n) => S(n)
proof inc = {
  ensures: Equal(result, S(n)) = privLemma
} where {
  privLemma: (n: Nat) -> Equal(inc(n), S(n))
  privLemma = (n) => Refl
}
leaked: Equal(inc(Z), S(Z)) = privLemma(Z)")))
  ;; 3. Inline Refl, omitted proof (:proof-goal), ensures (r) rename, multiple proof blocks, and wfRecUnfold
  (is (elab-ok "IsZero: Nat -> Type
IsZero = (n) => choice { MkZero proof { Equal(n, Z) } }

idResult: (result: Nat) -> Nat
idResult = (result) => result

proof idResult = {
  ensures (r): Equal(r, result) = Refl
}

proof idResult = {
  ensures (out): Equal(out, result)
}

cdStep: (x: Nat, rec: (y: Nat, erase Pred(y, x)) -> Nat) -> Nat
cdStep = (x, rec) =>
  x |> (
    (@Z) => Z
    <| (@S(k)) => rec(k, Refl)
  )

countDown: total ((n: Nat) -> Nat)
countDown = (n) => wfRec(wfPred, cdStep)(n)

countDownZero: (n: Nat) -> Equal(countDown(n), Z)
countDownZero <-
  (@Z) => Refl
  <| (@S(k)) => rewrite(wfRecUnfold(wfPred, cdStep, S(k)), countDownZero(k))

proof countDown = {
  ensures: Equal(result, Z) = countDownZero
}

mkZeroFromCd: (n: Nat) -> IsZero(countDown(n))
mkZeroFromCd = (n) => MkZero"))
  ;; 4. Missing explicit signature rejected
  (is (eq :missing-annotation
          (elab-code "inc = (n: Nat) => S(n)
proof inc = { ensures: Equal(result, S(n)) = Refl }")))
  ;; 5. Orphan proof block on prelude function rejected
  (is (eq :orphan-proof-block
          (elab-code "proof plus = { ensures: Equal(result, result) = Refl }")))
  ;; 6. Non-total target rejected
  (is (eq :non-total-proof-target
          (elab-code "spin: (n: Nat) -> Nat
spin <- (n) => spin(n)
proof spin = { ensures: Equal(result, spin(n)) = Refl }")))
  ;; 7. Non-total proof term rejected (soundness defense)
  (is (eq :not-total
          (elab-code "inc: (n: Nat) -> Nat
inc = (n) => S(n)
bogus: (n: Nat) -> Equal(inc(n), Z)
bogus <- (n) => bogus(n)
proof inc = { ensures: Equal(result, Z) = bogus }")))
  ;; 8. Result name collision without rename rejected
  (is (eq :duplicate-binding
          (elab-code "idResult: (result: Nat) -> Nat
idResult = (result) => result
proof idResult = { ensures: Equal(result, result) = Refl }")))
  ;; 9. Unsolvable omitted ensures fails with :unsolved-proof-goal
  (is (eq :unsolved-proof-goal
          (elab-code "inc: (n: Nat) -> Nat
inc = (n) => S(n)
proof inc = { ensures: Equal(result, Z) }")))
  ;; 10. Parser rejects empty proof block and unknown clause label
  (signals castam::parser-error
    (castam:parse-program-raw "proof f = {}"))
  (signals castam::parser-error
    (castam:parse-program-raw "proof f = { requires: Equal(Z, Z) }")))

(test dependent-top-level-proof-acc-and-decreases
  ;; 1. toZero with acc = wfPred + combined ensures in the same proof block
  (is (elab-ok "IsZero: Nat -> Type
IsZero = (n) => choice { MkZero proof { Equal(n, Z) } }

toZero: total ((n: Nat) -> Nat)
toZero <-
  (@Z) => Z
  <| (@S(k)) => toZero(k)

proof toZero = {
  acc = wfPred,
  ensures: Equal(result, Z) = toZeroZero
} where {
  toZeroZero: (n: Nat) -> Equal(toZero(n), Z)
  toZeroZero <-
    (@Z) => Refl
    <| (@S(k)) => toZeroZero(k)
}

mkZeroFromToZero: (n: Nat) -> IsZero(toZero(n))
mkZeroFromToZero = (n) => MkZero"))
  ;; 2. Full Parity view + natToBin with decreases = n => n + runtime eval
  (is (equal "[False, True, True]"
             (dependent-format
              "Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}

parity: (n: Nat) -> Parity(n)
parity <-
  (@Z) => Even(Z)
  <| (@S(Z)) => Odd(Z)
  <| (@S(S(k))) =>
    parity(k) |> (
      (@Even(h) proof { p }) =>
        let _ = trans(cong(S, plusS(h, h)), cong(S, cong(S, p))) in
        Even(S(h))
      <| (@Odd(h) proof { p }) =>
        let _ = trans(cong(S, cong(S, plusS(h, h))), cong(S, cong(S, p))) in
        Odd(S(h))
    )

natToBinView: total (Nat -> List(Bool))
natToBinView <-
  (@Z) => Nil
  <| (@S(Z)) => Cons(True, Nil)
  <| (whole @ S(S(k))) =>
    parity(whole) |> (
      (@Even(h) proof { p }) =>
        let _ = halfLessEven(k, h, p) in
        Cons(False, natToBinView(h))
      <| (@Odd(h) proof { p }) =>
        let _ = halfLessOdd(k, h, p) in
        Cons(True, natToBinView(h))
    )

proof natToBinView = {
  decreases = n => n
}

main: () -> List(Bool) = () => natToBinView(6)")))
  ;; 3. Multi-argument Ackermann with acc = wfLexNat + runtime eval
  (is (equal "7"
             (dependent-format
              "ack: total ((Nat, Nat) -> Nat)
ack <-
  (@Z, n) => S(n)
  <| (@S(m), @Z) =>
    let _ = lexLeft(m, S(m), S(Z), Z, Refl) in
    ack(m, S(Z))
  <| (@S(m), @S(n)) =>
    let _ = lexRight(S(m), n, S(n), Refl) in
    let inner = ack(S(m), n) in
    let _ = lexLeft(m, S(m), inner, S(n), Refl) in
    ack(m, inner)

proof ack = {
  acc = wfLexNat
}

main: () -> Nat = () => ack(2, 2)")))
  ;; 4. Two-argument decreases = (a, b) => plus(a, b) + pre-target where helper
  (is (equal "5"
             (dependent-format
              "sumDown: total ((Nat, Nat) -> Nat)
sumDown <-
  (@Z, @Z) => Z
  <| (@S(a), b) =>
    let _ = { k = Z, proof = cong(S, plusZRight(plus(a, b))) } as Less(plus(a, b), plus(S(a), b)) in
    S(sumDown(a, b))
  <| (@Z, @S(b)) =>
    let _ = { k = Z, proof = cong(S, plusZRight(b)) } as Less(plus(Z, b), plus(Z, S(b))) in
    S(sumDown(Z, b))

proof sumDown = {
  decreases = measureSum
} where {
  measureSum: total ((Nat, Nat) -> Nat)
  measureSum = (a, b) => plus(a, b)
}

main: () -> Nat = () => sumDown(2, 3)")))
  ;; 5. Polymorphic decreases on List(A)
  (is (equal "[1, 3]"
             (dependent-format
              "everyOther: total (<A: Type>(List(A)) -> List(A))
everyOther <- <A: Type>(
  (@Nil) => Nil
  <| (@Cons(x, @Nil)) => Cons(x, Nil)
  <| (@Cons(x, @Cons(_, rest))) =>
    let _ = { k = S(Z), proof = cong(S, plusS(length(rest), Z)) |> (e => trans(e, cong(S, cong(S, plusZRight(length(rest)))))) } as Less(length(rest), S(S(length(rest)))) in
    Cons(x, everyOther<A>(rest))
)

proof everyOther = {
  decreases = xs => length(xs)
}

main: () -> List(Int) = () => everyOther<Int>([1, 2, 3, 4])")))
  ;; 6. Negative: unapplied higher-order escape rejected with :unapplied-recursion
  (is (eq :unapplied-recursion
          (elab-code "badEsc: total (Nat -> List(Nat))
badEsc <-
  (@Z) => Nil
  <| (@S(k)) => map(badEsc(k), (x: Nat) => x)
badEsc2: total (Nat -> Nat)
badEsc2 <-
  (@Z) => Z
  <| (@S(k)) =>
    let f = badEsc2 in
    f(k)
proof badEsc2 = { acc = wfPred }")))
  ;; 7. Negative: misplaced acc/decreases not immediately following <- rejected
  (is (eq :misplaced-termination-clause
          (elab-code "toZero: total (Nat -> Nat)
toZero <-
  (@Z) => Z
  <| (@S(k)) => toZero(k)
spacer: Nat = Z
proof toZero = { acc = wfPred }")))
  ;; 8. Negative: both acc and decreases in same proof block rejected
  (is (eq :duplicate-termination-clause
          (elab-code "toZero: total (Nat -> Nat)
toZero <-
  (@Z) => Z
  <| (@S(k)) => toZero(k)
proof toZero = {
  acc = wfPred,
  decreases = n => n
}")))
  ;; 9. Negative: missing explicit signature rejected
  (is (eq :missing-annotation
          (elab-code "toZero <-
  (@Z) => Z
  <| (@S(k)) => toZero(k)
proof toZero = { acc = wfPred }")))
  ;; 10. Negative: unsolved decrease proof fails with :unsolved-proof-goal
  (let ((diag (elab-diagnostic "badDec: total (Nat -> Nat)
badDec <-
  (@Z) => Z
  <| (@S(k)) => badDec(S(k))
proof badDec = { acc = wfPred }")))
    (is (not (null diag)))
    (when diag
      (is (eq :unsolved-proof-goal (castam:diagnostic-code diag)))
      (is (search "termination relation" (castam:diagnostic-message diag)))))
  ;; 11. Negative: polymorphic recursion changing implicit type arg rejected
  (is (eq :polymorphic-wf-recursion
          (elab-code "badPoly: total (<A: Type>(List(A)) -> Nat)
badPoly <- <A: Type>(
  (@Nil) => Z
  <| (@Cons(_, rest)) => badPoly<List(A)>(Nil)
)
proof badPoly = { decreases = xs => length(xs) }"))))

(test dependent-record-spread-update
  (let ((header "DepRec = { n: Nat, xs: Vect(n, Int), label: String }
base: DepRec = { n = 2, xs = [1, 2], label = \"old\" }
"))
    (is (eq :ok
            (dependent-raw-code
             (concatenate 'string header
                          "relabelled: DepRec = { ...base, label = \"hi\" }"))))
    (is (equal "\"hi\""
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string header
                              "relabelled: DepRec = { ...base, label = \"hi\" }
main: () -> String = () => relabelled.label")))))
    (is (eq :ok
            (dependent-raw-code
             (concatenate 'string header
                          "resized: DepRec = { ...base, xs = [1, 2, 3], n = 3 }"))))
    (is (equal "[1, 2, 3]"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string header
                              "resized: DepRec = { ...base, xs = [1, 2, 3], n = 3 }
main: () -> Vect(3, Int) = () => resized.xs")))))
    (is (eq :type-mismatch
            (dependent-raw-code
             (concatenate 'string header
                          "stale: DepRec = { ...base, n = 3 }"))))))

(test dependent-fin-is-nominal
  ;; Fin(S(k)) is nominal: an unrelated structural choice { FZ, FS(Fin(1)) } must not unify with Fin(2)
  (is (eq :type-mismatch
          (dependent-raw-code
           "FakeFin = choice { FZ, FS(Fin(1)) }
bad: FakeFin -> Fin(2) = x => x")))
  ;; Distinct Fin indices remain incompatible
  (is (eq :type-mismatch
          (dependent-raw-code
           "bad: Fin(1) -> Fin(2) = x => x")))
  ;; Fin literals and pattern matching still work
  (is (equal "1"
             (castam::oracle-format-value
              (castam:run-source
               "f: Fin(3) -> Int = x => match (x) { @FZ => 0, @FS(@FZ) => 1, @FS(@FS(_)) => 2 }
main: () -> Int = () => f(1)")))))

(test totality-mutual-functions-and-impl-methods
  (let* ((env (castam::elaboration-state-snapshot-global-env
               (castam::prelude-snapshot-state
                (castam::prelude-snapshot-for-source castam::*prelude-source*))))
         (nat (castam::make-core-global :id "std:Nat"))
         (bool (castam::make-core-global :id "std:Bool"))
         (int (castam::make-core-global :id "std:Int"))
         (nat->bool (castam::make-core-pi-group
                     :binders (list (castam::make-core-binder :name "n" :type nat))
                     :result bool :total-p t))
         (nat->bool-nontotal (castam::make-core-pi-group
                              :binders (list (castam::make-core-binder :name "n" :type nat))
                              :result bool :total-p nil))
         (true-val (castam::make-core-global :id castam::*true-constructor-unique-id*))
         (false-val (castam::make-core-global :id castam::*false-constructor-unique-id*))
         ;; 1. Mutual even / odd (structurally decreasing -> total)
         (even-def
           (castam::make-core-definition
            :id "m:even" :kind :recursive-function :signature nat->bool :total-p nil :pure-p t
            :body (castam::make-core-lam-group
                   :binders (list (castam::make-core-binder :name "n" :type nat))
                   :body (castam::make-core-case
                          :scrutinee (castam::make-core-var :index 0)
                          :scrutinee-type nat :result-type bool
                          :alternatives
                          (list
                           (castam::make-core-case-alternative
                            :constructor-name "Z" :binders nil :body true-val)
                           (castam::make-core-case-alternative
                            :constructor-name "S"
                            :binders (list (castam::make-core-binder :name "k" :type nat))
                            :body (castam::make-core-app-group
                                   :function (castam::make-core-global :id "m:odd")
                                   :arguments (list (castam::make-core-var :index 0)))))))))
         (odd-def
           (castam::make-core-definition
            :id "m:odd" :kind :recursive-function :signature nat->bool :total-p nil :pure-p t
            :body (castam::make-core-lam-group
                   :binders (list (castam::make-core-binder :name "n" :type nat))
                   :body (castam::make-core-case
                          :scrutinee (castam::make-core-var :index 0)
                          :scrutinee-type nat :result-type bool
                          :alternatives
                          (list
                           (castam::make-core-case-alternative
                            :constructor-name "Z" :binders nil :body false-val)
                           (castam::make-core-case-alternative
                            :constructor-name "S"
                            :binders (list (castam::make-core-binder :name "k" :type nat))
                            :body (castam::make-core-app-group
                                   :function (castam::make-core-global :id "m:even")
                                   :arguments (list (castam::make-core-var :index 0))))))))))
    (let ((results (castam::analyze-mutual-definitions-total
                    (list even-def odd-def) env)))
      (is (eq t (car (gethash "m:even" results))))
      (is (eq t (car (gethash "m:odd" results)))))
    ;; 2. Non-decreasing mutual badA / badB + caller propagation + explicit total failure
    (let* ((bad-a
             (castam::make-core-definition
              :id "m:badA" :kind :recursive-function :signature nat->bool-nontotal
              :total-p nil :pure-p t
              :body (castam::make-core-lam-group
                     :binders (list (castam::make-core-binder :name "n" :type nat))
                     :body (castam::make-core-app-group
                            :function (castam::make-core-global :id "m:badB")
                            :arguments (list (castam::make-core-var :index 0))))))
           (bad-b
             (castam::make-core-definition
              :id "m:badB" :kind :recursive-function :signature nat->bool-nontotal
              :total-p nil :pure-p t
              :body (castam::make-core-lam-group
                     :binders (list (castam::make-core-binder :name "n" :type nat))
                     :body (castam::make-core-app-group
                            :function (castam::make-core-global :id "m:badA")
                            :arguments (list (castam::make-core-var :index 0))))))
           (caller
             (castam::make-core-definition
              :id "m:caller" :kind :function :signature nat->bool-nontotal
              :total-p nil :pure-p t
              :body (castam::make-core-lam-group
                     :binders (list (castam::make-core-binder :name "n" :type nat))
                     :body (castam::make-core-app-group
                            :function (castam::make-core-global :id "m:badA")
                            :arguments (list (castam::make-core-var :index 0))))))
           (results (castam::analyze-mutual-definitions-total
                     (list bad-a bad-b caller) env)))
      (is (null (car (gethash "m:badA" results))))
      (is (null (car (gethash "m:badB" results))))
      (is (null (car (gethash "m:caller" results))))
      (let ((bad-a-total (castam::copy-core-definition bad-a)))
        (setf (castam::core-definition-signature bad-a-total) nat->bool)
        (signals castam::castam-elaboration-error
          (castam::finalize-mutual-definitions-totality
           nil (list bad-a-total bad-b) env))))
    ;; 3. Mutual impl record definitions: structurally decreasing vs non-decreasing
    (let* ((eq-sig-total
             (castam::make-core-record-type
              :fields (list (castam::make-core-field
                             :name "eq"
                             :type (castam::make-core-pi-group
                                    :binders (list (castam::make-core-binder :name "a" :type nat)
                                                   (castam::make-core-binder :name "b" :type nat))
                                    :result bool :total-p t)))))
           (eq-sig-nontotal
             (castam::make-core-record-type
              :fields (list (castam::make-core-field
                             :name "eq"
                             :type (castam::make-core-pi-group
                                    :binders (list (castam::make-core-binder :name "a" :type nat)
                                                   (castam::make-core-binder :name "b" :type nat))
                                    :result bool :total-p nil)))))
           ;; inst1.eq(a, b) calls inst2.eq(a.ty, b.ty) (projection strictly smaller)
           (inst1
             (castam::make-core-definition
              :id "m:$instance1" :kind :alias :signature eq-sig-total :total-p nil :pure-p t
              :body (castam::make-core-record-value
                     :entries
                     (list
                      (castam::make-core-record-entry
                       :name "eq"
                       :value (castam::make-core-lam-group
                               :binders (list (castam::make-core-binder :name "a" :type nat)
                                              (castam::make-core-binder :name "b" :type nat))
                               :body (castam::make-core-app-group
                                      :function (castam::make-core-projection
                                                 :object (castam::make-core-global :id "m:$instance2")
                                                 :key "eq")
                                      :arguments (list (castam::make-core-projection
                                                        :object (castam::make-core-var :index 1)
                                                        :key "ty")
                                                       (castam::make-core-projection
                                                        :object (castam::make-core-var :index 0)
                                                        :key "ty")))))))))
           ;; inst2.eq(x, y) matches S(k) and calls inst1.eq(k, y)
           (inst2
             (castam::make-core-definition
              :id "m:$instance2" :kind :alias :signature eq-sig-total :total-p nil :pure-p t
              :body (castam::make-core-record-value
                     :entries
                     (list
                      (castam::make-core-record-entry
                       :name "eq"
                       :value (castam::make-core-lam-group
                               :binders (list (castam::make-core-binder :name "x" :type nat)
                                              (castam::make-core-binder :name "y" :type nat))
                               :body (castam::make-core-case
                                      :scrutinee (castam::make-core-var :index 1)
                                      :scrutinee-type nat :result-type bool
                                      :alternatives
                                      (list
                                       (castam::make-core-case-alternative
                                        :constructor-name "Z" :binders nil :body true-val)
                                       (castam::make-core-case-alternative
                                        :constructor-name "S"
                                        :binders (list (castam::make-core-binder :name "k" :type nat))
                                        :body (castam::make-core-app-group
                                               :function (castam::make-core-projection
                                                          :object (castam::make-core-global :id "m:$instance1")
                                                          :key "eq")
                                               :arguments (list (castam::make-core-var :index 0)
                                                                (castam::make-core-var :index 1))))))))))))
           ;; non-decreasing cyclic impl pair
           (bad-inst1
             (castam::make-core-definition
              :id "m:$badInst1" :kind :alias :signature eq-sig-nontotal :total-p nil :pure-p t
              :body (castam::make-core-record-value
                     :entries
                     (list
                      (castam::make-core-record-entry
                       :name "eq"
                       :value (castam::make-core-lam-group
                               :binders (list (castam::make-core-binder :name "a" :type int)
                                              (castam::make-core-binder :name "b" :type int))
                               :body (castam::make-core-app-group
                                      :function (castam::make-core-projection
                                                 :object (castam::make-core-global :id "m:$badInst2")
                                                 :key "eq")
                                      :arguments (list (castam::make-core-var :index 1)
                                                       (castam::make-core-var :index 0)))))))))
           (bad-inst2
             (castam::make-core-definition
              :id "m:$badInst2" :kind :alias :signature eq-sig-nontotal :total-p nil :pure-p t
              :body (castam::make-core-record-value
                     :entries
                     (list
                      (castam::make-core-record-entry
                       :name "eq"
                       :value (castam::make-core-lam-group
                               :binders (list (castam::make-core-binder :name "a" :type int)
                                              (castam::make-core-binder :name "b" :type int))
                               :body (castam::make-core-app-group
                                      :function (castam::make-core-projection
                                                 :object (castam::make-core-global :id "m:$badInst1")
                                                 :key "eq")
                                      :arguments (list (castam::make-core-var :index 1)
                                                       (castam::make-core-var :index 0))))))))))
      (let ((good-res (castam::analyze-mutual-definitions-total
                       (list inst1 inst2) env))
            (bad-res (castam::analyze-mutual-definitions-total
                      (list bad-inst1 bad-inst2) env)))
        (is (eq t (car (gethash "m:$instance1" good-res))))
        (is (eq t (car (gethash "m:$instance2" good-res))))
        (is (null (car (gethash "m:$badInst1" bad-res))))
        (is (null (car (gethash "m:$badInst2" bad-res))))
        (is (castam::core-type-requires-total-p eq-sig-total))
        (is (null (castam::core-type-requires-total-p eq-sig-nontotal)))
        (let ((bad-req (castam::copy-core-definition bad-inst1)))
          (setf (castam::core-definition-signature bad-req) eq-sig-total)
          (signals castam::castam-elaboration-error
            (castam::finalize-mutual-definitions-totality
             nil (list bad-req bad-inst2) env)))))))

(test totality-mutual-soundness-fixes
  ;; #1a: External total helper receiving mutual impl dict must NOT prove total
  (let ((res (castam:check-source "
helper: <A: Type | Eq(A)>(A, A) -> Bool = <A>(a, b) => eq(a, b)
mutual {
  T <- choice { Mk(Int) }
  impl Eq(T) = {
    eq = (a, b) => helper(a, b)
  }
}
checkT: total (T, T) -> Bool = (a, b) => eq(a, b)
")))
    (is (typep res 'castam::diagnostic))
    (is (eq :not-total (castam::diagnostic-code res))))
  ;; #1b: Bare method projection passed to higher-order total function must NOT prove total
  (let ((res (castam:check-source "
apply2: <A: Type>((A, A) -> Bool, A, A) -> Bool = <A>(f, a, b) => f(a, b)
mutual {
  T <- choice { Mk(Int) }
  impl Eq(T) = {
    eq = (a, b) => apply2((x, y) => eq(x, y), a, b)
  }
}
checkT: total (T, T) -> Bool = (a, b) => eq(a, b)
")))
    (is (typep res 'castam::diagnostic))
    (is (eq :not-total (castam::diagnostic-code res))))
  ;; #2a: Non-structural external total polymorphic instance must NOT prove mutual impl total
  (let ((res (castam:check-source "
Loop = interface(A: Type) => {
  base: () -> A,
  go: total (A -> Nat)
}
impl <A: Type | Loop(A)> Loop(Maybe(A)) = {
  base = () => None,
  go = _ => go<A>(base<A>())
}
mutual {
  T <- choice { Wrap(Maybe(T)) }
  impl Loop(T) = {
    base = () => Wrap(None),
    go = (@Wrap(m)) => go(m)
  }
}
")))
    (is (typep res 'castam::diagnostic))
    (is (eq :not-total (castam::diagnostic-code res))))
  ;; #2b: Parameterized mutual impl calling through Eq(List(...)) proves total and runs
  (let ((src "
mutual {
  MyBox = (A: Type) => choice { MkBox(A, List(MyNode(A))) }
  MyNode <- (A: Type) => choice { Tip(A), Wrap(MyBox(A)) }

  impl <A: Type | Eq(A)> Eq(MyBox(A)) = {
    eq = (x, y) => match (x, y) {
      (@MkBox(a1, ns1), @MkBox(a2, ns2)) => eq(a1, a2) && eq(ns1, ns2)
    }
  }

  impl <A: Type | Eq(A)> Eq(MyNode(A)) = {
    eq = (x, y) => match (x, y) {
      (@Tip(a), @Tip(b)) => eq(a, b),
      (@Wrap(b1), @Wrap(b2)) => eq(b1, b2),
      _ => False
    }
  }
}

checkNode: total (MyNode(Int), MyNode(Int)) -> Bool = (a, b) => eq(a, b)
main: () -> Bool = () => checkNode(Wrap(MkBox(1, [Tip(2)])), Wrap(MkBox(1, [Tip(2)])))
"))
    (is (castam:checked-program-p (castam:check-source src)))
    (is (equal "True" (castam::oracle-format-value (castam:run-source src)))))
  ;; #3a: Non-total mutual function in :inductive constructor payload rejected
  (let ((res (castam:check-source "
mutual {
  loop: Nat -> Nat
  loop <- n => loop(n)
  T <- choice { Mk(Vect(loop(0), Int)) }
}
")))
    (is (typep res 'castam::diagnostic))
    (is (eq :non-total-in-type (castam::diagnostic-code res))))
  ;; #3b: Non-total mutual function in sibling signature rejected
  (let ((res (castam:check-source "
mutual {
  loop: Nat -> Nat
  loop <- n => loop(n)
  f: Vect(loop(0), Int) -> Int
  f <- x => 0
}
")))
    (is (typep res 'castam::diagnostic))
    (is (eq :non-total-in-type (castam::diagnostic-code res)))))
