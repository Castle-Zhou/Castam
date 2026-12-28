(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun fc-global (id)
  (castam::make-core-global :id id))

(test family-case-schema-extraction-on-vect
  (let* ((ge (castam::prelude-oracle-environment))
         (n-neutral (castam::make-sem-neutral-var 0))
         (vect-core (castam::make-core-app-group
                     :function (fc-global "std:Vect")
                     :arguments (list (castam::make-core-var :index 0)
                                      (fc-global "std:Int"))))
         (vtype (castam::eval-core vect-core (list n-neutral) ge))
         (info (castam::family-case-schemas ge vtype)))
    (is (not (null info)))
    (is (= 2 (length (castam::core-family-info-schemas info))))
    (is (= 2 (length (castam::family-case-all-candidates info))))
    (let* ((nil-plan (castam::family-case-branch-plan info "Nil" nil 10))
           (cons-plan (castam::family-case-branch-plan info "Cons" nil 10))
           (s-n (castam::make-sem-constructor
                 :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                 :owner-term nil :name "S" :unique-id "std:Nat:ctor:S"
                 :arguments (list n-neutral) :term nil :span nil)))
      (is (not (null nil-plan)))
      (is (not (null cons-plan)))
      (is (= 0 (length (castam::core-family-branch-plan-index-binder-types nil-plan))))
      (is (= 1 (length (castam::core-family-branch-plan-index-binder-types cons-plan))))
      (multiple-value-bind (st ctx-subs all-subs idx-vals)
          (castam::family-case-unify-branch cons-plan (list n-neutral) 10)
        (declare (ignore all-subs idx-vals))
        (is (eq :ok st))
        (is (= 1 (length ctx-subs)))
        (is (= 0 (caar ctx-subs))))
      (multiple-value-bind (st ctx-subs all-subs idx-vals)
          (castam::family-case-unify-branch nil-plan (list s-n) 10)
        (declare (ignore ctx-subs all-subs))
        (is (eq :impossible st))
        (is (null idx-vals)))
      (let* ((s-z (castam::make-sem-constructor
                   :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                   :owner-term nil :name "S" :unique-id "std:Nat:ctor:S"
                   :arguments (list (castam::make-sem-constructor
                                     :owner (castam::eval-core (fc-global "std:Nat") nil ge)
                                     :owner-term nil :name "Z" :unique-id "std:Nat:ctor:Z"
                                     :arguments nil :term nil :span nil))
                   :term nil :span nil)))
        (multiple-value-bind (st ctx-subs all-subs idx-vals)
            (castam::family-case-unify-branch cons-plan (list s-z) 10)
          (declare (ignore ctx-subs all-subs))
          (is (eq :ok st))
          (is (= 1 (length idx-vals)))
          (is (castam::sem-constructor-p (first idx-vals)))
          (is (string= "Z" (castam::sem-constructor-name (first idx-vals)))))))))

(defun fc-nat-constructor (name uid &optional args)
  (castam::make-core-constructor
   :owner (fc-global "std:Nat")
   :name name :unique-id uid :arguments (or args nil)))

(test kernel-checks-family-case-core
  (let* ((ge (castam::prelude-oracle-environment))
         (ctx1 (castam::kernel-context-extend
                (castam::empty-kernel-context) "n"
                (castam::kernel-evaluate-type ge (castam::empty-kernel-context)
                                              (fc-global "std:Nat"))))
         (nat-ty (castam::kernel-evaluate-type ge ctx1 (fc-global "std:Nat")))
         (uni-ty (castam::kernel-evaluate-type
                  ge ctx1
                  (castam::make-core-universe
                   :level (fc-global "std:Z"))))
         (ctx2 (castam::kernel-context-extend ctx1 "A" uni-ty))
         (vect-ty-core (castam::make-core-app-group
                        :function (fc-global "std:Vect")
                        :arguments (list (castam::make-core-var :index 1)
                                         (castam::make-core-var :index 0))))
         (vect-ty (castam::kernel-evaluate-type ge ctx2 vect-ty-core))
         (ctx3 (castam::kernel-context-extend ctx2 "xs" vect-ty))
         (info (castam::family-case-schemas ge vect-ty))
         (cons-plan (castam::family-case-branch-plan info "Cons" nil 3))
         (k-binder (kt-binder "$k" (fc-global "std:Nat") :multiplicity :erased))
         (payload-types (castam::family-case-plan-payload-types
                         cons-plan
                         (nth-value 2 (castam::family-case-unify-branch cons-plan (list (castam::make-sem-neutral-var 0)) 3))))
         (x-binder (kt-binder "$x" (castam::readback-value (first payload-types) 4)))
         (rest-binder (kt-binder "$rest" (castam::readback-value (second payload-types) 5)))
         (z-core (fc-nat-constructor "Z" "std:Nat:ctor:Z"))
         (sz-core (fc-nat-constructor "S" "std:Nat:ctor:S" (list z-core)))
         (nil-alt (castam::make-core-case-alternative
                   :constructor-name "Nil" :constructor-unique-id nil
                   :binders nil :index-binders nil :body z-core))
         (cons-alt (castam::make-core-case-alternative
                    :constructor-name "Cons" :constructor-unique-id nil
                    :binders (list x-binder rest-binder)
                    :index-binders (list k-binder)
                    :body sz-core))
         (make-case (lambda (alts)
                      (castam::make-core-case
                       :scrutinee (kt-var 0)
                       :scrutinee-type (castam::readback-value vect-ty 3)
                       :result-type (fc-global "std:Nat")
                       :motive (kt-lam (list (kt-binder "v" (castam::readback-value vect-ty 3))) (fc-global "std:Nat"))
                       :alternatives alts))))
    (is (not (null info)))
    (multiple-value-bind (ok reason)
        (castam::convert-type
         (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt cons-alt)))
         nat-ty)
      (declare (ignore reason))
      (is (eq t ok)))
    ;; 正常分支替换成错误类型体必须被内核拒绝
    (let ((bad-cons (castam::make-core-case-alternative
                     :constructor-name "Cons" :constructor-unique-id nil
                     :binders (list x-binder rest-binder)
                     :index-binders (list k-binder)
                     :body (kt-literal :integer 7))))
      (is (not (null (kt-error-code
                      (lambda ()
                        (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-cons))))))))
    ;; 未知构造子必须被内核拒绝
    (let ((bad-alt (castam::make-core-case-alternative
                    :constructor-name "Bogus" :constructor-unique-id nil
                    :binders nil :index-binders nil :body z-core)))
      (is (eq :unknown-constructor
              (kt-error-code
               (lambda ()
                 (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-alt))))))))
    ;; index-binder 个数不符必须被内核拒绝
    (let ((bad-alt (castam::make-core-case-alternative
                    :constructor-name "Cons" :constructor-unique-id nil
                    :binders (list x-binder rest-binder)
                    :index-binders nil
                    :body sz-core)))
      (is (not (null (kt-error-code
                      (lambda ()
                        (castam::infer-core-term ge ctx3 (funcall make-case (list nil-alt bad-alt))))))))))))

(defun fc-run-format (src)
  (let ((r (castam:run-source src)))
    (if (castam::diagnostic-p r)
        (list :diagnostic (castam::diagnostic-code r) (castam::diagnostic-message r))
        (castam::oracle-format-value r))))

(defun fc-check-code (src)
  (let ((r (castam:check-source src)))
    (and (castam::diagnostic-p r) (castam::diagnostic-code r))))

(test indexed-family-erase-pattern-functions
  (is (equal "0"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%f <- <A: Type, n: erase Nat>(~% (@Nil) => Z~% <| (@Cons(x, rest)) => S(f(rest)))~%main: () -> Nat = () => f(replicate(0, 5))~%"))))
  (is (equal "3"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%f <- <A: Type, n: erase Nat>(~% (@Nil) => Z~% <| (@Cons(x, rest)) => S(f(rest)))~%main: () -> Nat = () => f(replicate(3, 5))~%"))))
  (is (equal "Some(5)"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(n, A)) -> Maybe(A)~%f <- <A: Type, n: erase Nat>(~% (@Nil) => None~% <| (@Cons(x, rest)) => Some(x))~%main: () -> Maybe(Int) = () => f(replicate(3, 5))~%"))))
  (is (equal "1"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(S(n), A)) -> Vect(n, A)~%f <- <A: Type, n: erase Nat>(~% (@Cons(x, rest)) => rest)~%main: () -> Nat = () => lengthVect(f(replicate(2, 7)))~%"))))
  (is (equal "2"
             (fc-run-format
              (format nil "f: total <A: Type, B: Type, n: erase Nat>(A -> B, Vect(n, A)) -> Vect(n, B)~%f <- <A: Type, B: Type, n: erase Nat>(~% (g, @Nil) => Nil~% <| (g, @Cons(x, rest)) => Cons(g(x), f(g, rest)))~%main: () -> Nat = () => lengthVect(f((x) => addInt(x, 1), replicate(2, 7)))~%"))))
  (is (equal "[9, 9]"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(n, A)) -> List(A)~%f <- <A: Type, n: erase Nat>(~% (@Nil) => Nil~% <| (@Cons(x, rest)) => Cons(x, f(rest)))~%main: () -> List(Int) = () => f(replicate(2, 9))~%"))))
  (is (equal "2"
             (fc-run-format
              (format nil "f: total <A: Type, B: Type, C: Type, n: erase Nat>((A, B) -> C, Vect(n, A), Vect(n, B)) -> Vect(n, C)~%f <- <A: Type, B: Type, C: Type, n: erase Nat>(~% (g, @Nil, @Nil) => Nil~% <| (g, @Cons(x, rest), @Cons(y, rest2)) => Cons(g(x, y), f(g, rest, rest2)))~%main: () -> Nat = () => lengthVect(f((a, b) => addInt(a, b), replicate(2, 3), replicate(2, 4)))~%"))))
  (is (equal "5"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat, m: erase Nat>(Vect(n, A), Vect(m, A)) -> Vect(plus(n, m), A)~%f <- <A: Type, n: erase Nat, m: erase Nat>(~% (@Nil, ys) => ys~% <| (@Cons(x, rest), ys) => Cons(x, f(rest, ys)))~%main: () -> Nat = () => lengthVect(f(replicate(2, 1), replicate(3, 2)))~%")))))

(test indexed-family-user-defined-mvect
  (is (equal "4"
             (fc-run-format
              (format nil "MyV: (Nat, Type) -> Type~%MyV <- (@Z, A) => choice { VNil } <| (@S(k), A) => choice { VCons(A, MyV(k, A)) }~%f: total <A: Type, n: erase Nat>(MyV(n, A)) -> Nat~%f <- <A: Type, n: erase Nat>(~% (@VNil) => Z~% <| (@VCons(x, rest)) => S(f(rest)))~%rep: <A: Type>(n: Nat, x: A) -> MyV(n, A)~%rep <- (@Z, x) => VNil <| (@S(k), x) => VCons(x, rep(k, x))~%main: () -> Nat = () => f(rep(4, 1))~%"))))
  (is (equal "2"
             (fc-run-format
              (format nil "MyV: (Nat, Type) -> Type~%MyV <- (@Z, A) => choice { VNil } <| (@S(k), A) => choice { VCons(A, MyV(k, A)) }~%f: total <A: Type, B: Type, n: erase Nat>(A -> B, MyV(n, A)) -> MyV(n, B)~%f <- <A: Type, B: Type, n: erase Nat>(~% (g, @VNil) => VNil~% <| (g, @VCons(x, rest)) => VCons(g(x), f(g, rest)))~%rep: <A: Type>(n: Nat, x: A) -> MyV(n, A)~%rep <- (@Z, x) => VNil <| (@S(k), x) => VCons(x, rep(k, x))~%cnt: total <n: erase Nat>(MyV(n, Int)) -> Nat~%cnt <- <n: erase Nat>(~% (@VNil) => Z~% <| (@VCons(x, rest)) => S(cnt(rest)))~%main: () -> Nat = () => cnt(f((x) => addInt(x, 1), rep(2, 3)))~%")))))

(test indexed-family-negative-and-boundary-cases
  (is (eq :non-exhaustive-pattern
          (fc-check-code
           (format nil "f: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%f <- <A: Type, n: erase Nat>(~% (@Nil) => Z)~%main: () -> Int = () => 0~%"))))
  (is (eq :non-exhaustive-pattern
          (fc-check-code
           (format nil "f: total <n: erase Nat>(Vect(n, Int)) -> Int~%f = <n: erase Nat>(xs) => let @Cons(h, t) = xs in h~%main: () -> Int = () => 0~%"))))
  (is (eq :unknown-constructor
          (fc-check-code
           (format nil "f: <n: erase Nat>(Vect(n, Int)) -> Int~%f = <n: erase Nat>(xs) => let @Bogus(h) = xs else 0 in h~%main: () -> Int = () => 0~%")))))

(test let-pattern-on-indexed-family
  (is (equal "0"
             (fc-run-format
              (format nil "f: <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%f = <A: Type, n: erase Nat>(xs) => let @Cons(x, rest) = xs else Z in S(Z)~%main: () -> Nat = () => f<Int, 0>(Nil)~%"))))
  (is (equal "1"
             (fc-run-format
              (format nil "f: <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%f = <A: Type, n: erase Nat>(xs) => let @Cons(x, rest) = xs else Z in S(Z)~%main: () -> Nat = () => f<Int, 2>(Cons(5, Cons(6, Nil)))~%"))))
  (is (equal "7"
             (fc-run-format
              (format nil "f: total <n: erase Nat>(Vect(n, Int)) -> Int~%f = <n: erase Nat>(xs) => let @Cons(h, _) = xs else 99 in h~%main: () -> Int = () => f<2>(Cons(7, Cons(8, Nil)))~%"))))
  (is (equal "99"
             (fc-run-format
              (format nil "f: total <n: erase Nat>(Vect(n, Int)) -> Int~%f = <n: erase Nat>(xs) => let @Cons(h, _) = xs else 99 in h~%main: () -> Int = () => f<0>(Nil)~%"))))
  (is (equal "42"
             (fc-run-format
              (format nil "f: total <A: Type, n: erase Nat>(Vect(S(n), A)) -> A~%f = <A: Type, n: erase Nat>(xs) => let @Cons(h, t) = xs in h~%main: () -> Int = () => f<Int, 0>(replicate<Int>(1, 42))~%"))))
  (is (equal "42"
             (fc-run-format
              (format nil "f: total <n: erase Nat>(Vect(n, Maybe(Int))) -> Int~%f = <n: erase Nat>(xs) => let @Cons(@Some(v), rest) = xs else 0 in v~%main: () -> Int = () => f<1>(Cons(Some(42), Nil))~%"))))
  (is (equal "31"
             (fc-run-format
              (format nil "MyV: (Nat, Type) -> Type~%MyV <- (@Z, A) => choice { VNil } <| (@S(k), A) => choice { VCons(A, MyV(k, A)) }~%rep: <A: Type>(n: Nat, x: A) -> MyV(n, A)~%rep <- (@Z, x) => VNil <| (@S(k), x) => VCons(x, rep(k, x))~%f: total <n: erase Nat>(MyV(n, Int)) -> Int~%f = <n: erase Nat>(v) => let @VCons(h, t) = v else 0 in h~%main: () -> Int = () => f<2>(rep(2, 31))~%")))))

(test let-pattern-generic-single-constructor-regression
  (is (equal "7"
             (fc-run-format
              (format nil "Box = (A: Type) => choice { BoxV(A) }~%f: <A: Type>(Box(A)) -> A~%f = <A: Type>(b) => let @BoxV(v) = b in v~%main: () -> Int = () => f<Int>(BoxV(7))~%"))))
  (is (null
       (fc-check-code
        (format nil "letHead: total <n: erase Nat>(Vect(n, Int)) -> Maybe(Int)~%letHead = <n: erase Nat>(xs) => let @Cons(h, _) = xs else None in Some(h)~%eqProof: Equal<Maybe(Int)>(letHead<1>(Cons(5, Nil)), Some(5)) = Refl~%main: () -> Int = () => 0~%")))))

(test indexed-family-type-level-reduction
  (is (null
       (fc-check-code
        (format nil "myLen: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat~%myLen <- <A: Type, n: erase Nat>(~% (@Nil) => Z~% <| (@Cons(x, rest)) => S(myLen(rest)))~%eqProof: Equal<Nat>(myLen<Int, 2>(Cons(5, Cons(6, Nil))), S(S(Z))) = Refl~%main: () -> Int = () => 0~%")))))

(defun fc-binder-multiplicity (term binder-name)
  (when (typep term 'castam::core-pi-group)
    (let ((hit (find binder-name (castam::core-pi-group-binders term)
                     :key #'castam::core-binder-name :test #'equal)))
      (or (and hit (castam::core-binder-multiplicity hit))
          (fc-binder-multiplicity (castam::core-pi-group-result term) binder-name)))))

(test v-sunk-pure-functions-inventory-and-signatures
  (is (null (castam::validate-oracle-inventory)))
  (is (= 188 (hash-table-count castam::*oracle-runtime-handlers*)))
  (let* ((ge (castam::prelude-oracle-environment))
         (expected-arities '(("lengthVect" . 1) ("headVect" . 1) ("toListVect" . 1)
                             ("tailVect" . 1) ("mapVect" . 2) ("zipWithVect" . 3)
                             ("appendVect" . 2))))
    (dolist (entry expected-arities)
      (let* ((name (car entry))
             (id (concatenate 'string "std:" name))
             (def (castam::lookup-core-definition ge id)))
        (is (null (gethash id castam::*oracle-runtime-handlers*)))
        (is (not (null def)))
        (is (member (castam::core-definition-kind def) '(:function :recursive-function)))
        (is (eq t (castam::core-definition-total-p def)))
        (is (eq t (castam::core-definition-pure-p def)))
        (is (eq t (castam::core-definition-coverage-complete-p def)))
        (is (= (cdr entry)
               (castam::core-signature-runtime-binder-count
                (castam::core-definition-signature def))))
        (is (eq :erased
                (fc-binder-multiplicity (castam::core-definition-signature def) "n")))))))

(test v-sunk-pure-functions-type-level-reduction
  (dolist (body
           '("eqProof: Equal<Nat>(lengthVect<Int, 2>(Cons(5, Cons(6, Nil))), S(S(Z))) = Refl"
             "eqProof: Equal<Maybe(Int)>(headVect<Int, 1>(Cons(5, Nil)), Some(5)) = Refl"
             "eqProof: Equal<Vect(1, Int)>(tailVect<Int, 1>(Cons(5, Cons(6, Nil))), Cons(6, Nil)) = Refl"
             "eqProof: Equal<List(Int)>(toListVect<Int, 2>(Cons(5, Cons(6, Nil))), Cons(5, Cons(6, Nil))) = Refl"
             "eqProof: Equal<Vect(2, Int)>(appendVect<Int, 1, 1>(Cons(1, Nil), Cons(2, Nil)), Cons(1, Cons(2, Nil))) = Refl"
             "f: Nat -> Nat = (x) => S(x)~%eqProof: Equal<Vect(2, Nat)>(mapVect<Nat, Nat, 2>(Cons(S(Z), Cons(Z, Nil)), f), Cons(S(S(Z)), Cons(S(Z), Nil))) = Refl"
             "eqProof: Equal<Vect(2, Nat)>(zipWithVect<Nat, Nat, Nat, 2>(Cons(S(Z), Cons(Z, Nil)), Cons(S(S(Z)), Cons(S(Z), Nil)), (a, b) => plus(a, b)), Cons(S(S(S(Z))), Cons(S(Z), Nil))) = Refl"))
    (is (null (fc-check-code (format nil "~A~%main: () -> Int = () => 0~%" (format nil body)))))))
