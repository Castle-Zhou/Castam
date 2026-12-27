(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun alpha-list-equal-p (left right predicate)
  (and (= (length left) (length right))
       (every predicate left right)))

(defun alpha-binder-equal-p (left right)
  (and (alpha-term-equal-p (castam::core-binder-type left)
                           (castam::core-binder-type right))
       (equal (castam::core-binder-multiplicity left)
              (castam::core-binder-multiplicity right))
       (equal (castam::core-binder-visibility left)
              (castam::core-binder-visibility right))
       (equal (castam::core-binder-relevance left)
              (castam::core-binder-relevance right))))

(defun alpha-field-equal-p (left right)
  (and (equal (castam::core-field-name left)
              (castam::core-field-name right))
       (alpha-term-equal-p (castam::core-field-type left)
                           (castam::core-field-type right))))

(defun alpha-entry-equal-p (left right)
  (and (equal (castam::core-record-entry-name left)
              (castam::core-record-entry-name right))
       (alpha-term-equal-p (castam::core-record-entry-value left)
                           (castam::core-record-entry-value right))))

(defun alpha-term-equal-p (left right)
  (cond
    ((and (castam::core-var-p left) (castam::core-var-p right))
     (= (castam::core-var-index left)
        (castam::core-var-index right)))
    ((and (castam::core-global-p left) (castam::core-global-p right))
     (equal (castam::core-global-id left)
            (castam::core-global-id right)))
    ((and (castam::core-universe-p left)
          (castam::core-universe-p right))
     (alpha-term-equal-p (castam::core-universe-level left)
                         (castam::core-universe-level right)))
    ((and (castam::core-pi-group-p left)
          (castam::core-pi-group-p right))
     (and (alpha-list-equal-p (castam::core-pi-group-binders left)
                              (castam::core-pi-group-binders right)
                              #'alpha-binder-equal-p)
          (alpha-term-equal-p (castam::core-pi-group-result left)
                              (castam::core-pi-group-result right))
          (equal (castam::core-pi-group-total-p left)
                 (castam::core-pi-group-total-p right))))
    ((and (castam::core-lam-group-p left)
          (castam::core-lam-group-p right))
     (and (alpha-list-equal-p (castam::core-lam-group-binders left)
                              (castam::core-lam-group-binders right)
                              #'alpha-binder-equal-p)
          (alpha-term-equal-p (castam::core-lam-group-body left)
                              (castam::core-lam-group-body right))))
    ((and (castam::core-app-group-p left)
          (castam::core-app-group-p right))
     (and (alpha-term-equal-p (castam::core-app-group-function left)
                              (castam::core-app-group-function right))
          (alpha-list-equal-p (castam::core-app-group-arguments left)
                              (castam::core-app-group-arguments right)
                              #'alpha-term-equal-p)))
    ((and (castam::core-record-type-p left)
          (castam::core-record-type-p right))
     (alpha-list-equal-p (castam::core-record-type-fields left)
                         (castam::core-record-type-fields right)
                         #'alpha-field-equal-p))
    ((and (castam::core-record-value-p left)
          (castam::core-record-value-p right))
     (alpha-list-equal-p (castam::core-record-value-entries left)
                         (castam::core-record-value-entries right)
                         #'alpha-entry-equal-p))
    ((and (castam::core-projection-p left)
          (castam::core-projection-p right))
     (and (alpha-term-equal-p (castam::core-projection-object left)
                              (castam::core-projection-object right))
          (equal (castam::core-projection-key left)
                 (castam::core-projection-key right))))
    ((and (castam::core-let-p left) (castam::core-let-p right))
     (and (alpha-binder-equal-p (castam::core-let-binder left)
                                (castam::core-let-binder right))
          (alpha-term-equal-p (castam::core-let-value left)
                              (castam::core-let-value right))
          (alpha-term-equal-p (castam::core-let-body left)
                              (castam::core-let-body right))))
    (t nil)))

(defun cv-compatible-result (actual expected)
  (multiple-value-list (castam::type-compatible actual expected)))

(defun cv-universe-value (level)
  (castam::make-sem-universe :level level))

(test core-type-compatible-definitionally-equal-types
  (let* ((pi-type (castam::eval-core
                   (cv-pi
                    (list (cv-binder "x" (cv-global-term "std:Nat")))
                    (cv-global-term "std:Nat"))
                   nil nil))
         (record-type (castam::eval-core
                       (cv-record-type
                        (list (cv-field "a" (cv-global-term "std:Nat"))))
                       nil nil))
         (universe-zero (castam::eval-core
                         (cv-universe (cv-level-z)) nil nil))
         (neutral (castam::make-sem-neutral-var 0)))
    (is (equal '(:yes :equal)
               (cv-compatible-result pi-type pi-type)))
    (is (equal '(:yes :equal)
               (cv-compatible-result record-type record-type)))
    (is (equal '(:yes :equal)
               (cv-compatible-result universe-zero universe-zero)))
    (is (equal '(:yes :equal)
               (cv-compatible-result neutral neutral)))))

(test core-type-compatible-universe-level-leq
  (let* ((zero (castam::make-sem-level-zero))
         (one (castam::make-sem-level-succ zero))
         (neutral-a (cv-neutral-level 0))
         (neutral-b (cv-neutral-level 1))
         (u0 (cv-universe-value zero))
         (u1 (cv-universe-value one))
         (un (cv-universe-value neutral-a))
         (un2 (cv-universe-value neutral-b)))
    (is (equal '(:yes :universe-level)
               (cv-compatible-result u0 u1)))
    (is (equal '(:yes :universe-level)
               (cv-compatible-result u0 un)))
    (is (equal '(:no :universe-level)
               (cv-compatible-result u1 u0)))
    (is (equal '(:unknown :blocked-level)
               (cv-compatible-result un un2)))
    (is (equal '(:unknown :blocked-level)
               (cv-compatible-result un u0)))
    (is (equal '(:unknown :blocked-level)
               (cv-compatible-result u1 un)))
    (is (equal '(:yes :equal)
               (cv-compatible-result un un)))))

(test core-type-compatible-total-is-one-directional
  (let* ((plain-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "std:Nat")))
            (cv-global-term "std:Nat")))
         (total-term
           (cv-pi
            (list (cv-binder "x" (cv-global-term "std:Nat")))
            (cv-global-term "std:Nat")
            :total-p t))
         (plain (castam::eval-core plain-term nil nil))
         (total (castam::eval-core total-term nil nil))
         (total-other-result
           (castam::eval-core
            (cv-pi
             (list (cv-binder "x" (cv-global-term "std:Nat")))
             (cv-global-term "std:Bool")
             :total-p t)
            nil nil)))
    (is (equal '(:yes :total-subsumption)
               (cv-compatible-result total plain)))
    (is (equal '(:no :total-direction)
               (cv-compatible-result plain total)))
    (is (equal '(:no :total-direction)
               (cv-compatible-result plain total-other-result)))
    (multiple-value-bind (equal reason)
        (castam::convert-type total plain)
      (is (not equal))
      (is (eq :total-mismatch reason)))
    (multiple-value-bind (kind reason)
        (castam::type-compatible total total-other-result)
      (is (eq :no kind))
      (is (keywordp reason)))))

(test core-type-compatible-rejects-nested-total-and-subtyping
  (let* ((outer-plain
           (castam::eval-core
            (cv-pi
             (list (cv-binder "y" (cv-global-term "std:Nat")))
             (cv-pi
              (list (cv-binder "x" (cv-global-term "std:Nat")))
              (cv-global-term "std:Nat")))
            nil nil))
         (outer-nested-total
           (castam::eval-core
            (cv-pi
             (list (cv-binder "y" (cv-global-term "std:Nat")))
             (cv-pi
              (list (cv-binder "x" (cv-global-term "std:Nat")))
              (cv-global-term "std:Nat")
              :total-p t))
            nil nil))
         (record-plain
           (castam::eval-core
            (cv-record-type
             (list (cv-field "f"
                             (cv-pi
                              (list (cv-binder "x"
                                               (cv-global-term "std:Nat")))
                              (cv-global-term "std:Nat")))))
            nil nil))
         (record-total
           (castam::eval-core
            (cv-record-type
             (list (cv-field "f"
                             (cv-pi
                              (list (cv-binder "x"
                                               (cv-global-term "std:Nat")))
                              (cv-global-term "std:Nat")
                              :total-p t))))
            nil nil))
         (record-one (castam::eval-core
                      (cv-record-type
                       (list (cv-field "a" (cv-global-term "std:Nat"))))
                      nil nil))
         (record-two (castam::eval-core
                      (cv-record-type
                       (list (cv-field "a" (cv-global-term "std:Nat"))
                             (cv-field "b" (cv-global-term "std:Nat"))))
                      nil nil))
         (universe-zero (cv-universe-value
                         (castam::make-sem-level-zero)))
         (pi-zero (castam::eval-core
                   (cv-pi
                    (list (cv-binder "x" (cv-universe (cv-level-z))))
                    (cv-universe (cv-level-z)))
                   nil nil))
         (pi-one (castam::eval-core
                  (cv-pi
                   (list (cv-binder "x"
                                    (cv-universe
                                     (cv-level-s (cv-level-z)))))
                   (cv-universe (cv-level-z)))
                  nil nil)))
    (is (multiple-value-bind (kind reason)
            (castam::type-compatible outer-plain outer-nested-total)
          (and (eq :no kind) (keywordp reason))))
    (is (multiple-value-bind (kind reason)
            (castam::type-compatible record-plain record-total)
          (and (eq :no kind) (keywordp reason))))
    (is (equal '(:no :field-mismatch)
               (cv-compatible-result record-one record-two)))
    (is (equal '(:no :field-mismatch)
               (cv-compatible-result record-two record-one)))
    (is (equal '(:no :type-head-mismatch)
               (cv-compatible-result record-one universe-zero)))
    (is (multiple-value-bind (kind reason)
            (castam::type-compatible pi-zero pi-one)
          (and (eq :no kind) (keywordp reason))))))

(test core-properties-normalization-idempotence
  (let* ((global-env
           (cv-global-env
            (cv-definition
             "user:Alias" :alias
             (cv-app-term (cv-global-term "std:g")
                          (list (cv-global-term "std:a"))))
            (cv-definition
             "user:callF" :function
             (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-app-term (cv-global-term "std:f")
                                  (list (cv-var 0)))))
            (cv-definition
             "user:opaque" :alias
             (cv-app-term (cv-global-term "std:g")
                          (list (cv-global-term "std:a")))
             :pure-p nil)
            (cv-definition
             "user:nontotal" :function
             (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                     (cv-var 0))
             :total-p nil)))
         (redex-type
           (cv-app-term
            (cv-lam (list (cv-binder "z" (cv-global-term "std:Nat")))
                    (cv-var 0))
            (list (cv-global-term "std:Nat"))))
         (terms
           (list
            (cv-global-term "user:Alias")
            (cv-app-term (cv-global-term "user:callF")
                         (list (cv-global-term "std:a")))
            (cv-global-term "user:opaque")
            (cv-global-term "user:nontotal")
            (cv-let (cv-binder "x" (cv-global-term "std:Nat"))
                    (cv-global-term "std:a")
                    (cv-app-term (cv-global-term "std:f")
                                 (list (cv-var 0))))
            (cv-lam (list (cv-binder "x" redex-type))
                    (cv-app-term (cv-global-term "std:f")
                                 (list (cv-var 0))))
            (cv-pi (list (cv-binder "x" redex-type))
                   (cv-app-term
                    (cv-lam (list (cv-binder "w" redex-type))
                            (cv-var 0))
                    (list redex-type)))
            (cv-record-type
             (list (cv-field "a" redex-type)
                   (cv-field "b" (cv-var 0))))
            (cv-record-value
             (list (cv-entry "a" (cv-app-term (cv-global-term "std:f")
                                              (list redex-type)))))
            (cv-projection
             (cv-app-term (cv-global-term "std:r") (list redex-type))
             "a")
            (cv-universe
             (cv-level-max (cv-level-s (cv-level-z)) (cv-level-z))))))
    (dolist (term terms)
      (let* ((once (castam::normalize-core term global-env))
             (twice (castam::normalize-core once global-env)))
        (is (equal (castam::core-term->s-expression once)
                   (castam::core-term->s-expression twice))))))
  (let* ((type-term
           (cv-pi (list (cv-binder "x" (cv-global-term "std:Nat")))
                  (cv-global-term "std:Nat")))
         (term (cv-global-term "user:f"))
         (once (castam::normalize-at type-term term nil))
         (twice (castam::normalize-at type-term once nil)))
    (is (equal (castam::core-term->s-expression once)
               (castam::core-term->s-expression twice)))))

(test core-properties-alpha-renaming-stability
  (let* ((span-a (cv-span 1))
         (span-b (cv-span 2))
         (lambda-a
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")
                                    :multiplicity :linear
                                    :visibility :implicit
                                    :relevance :erased
                                    :span span-a))
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))
                   :span span-a))
         (lambda-b
           (cv-lam (list (cv-binder "renamed" (cv-global-term "std:Nat")
                                    :multiplicity :linear
                                    :visibility :implicit
                                    :relevance :erased
                                    :span span-b))
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))
                   :span span-b))
         (pi-a
           (cv-pi (list (cv-binder "x" (cv-global-term "std:Nat"))
                        (cv-binder "y" (cv-global-term "std:Nat")))
                  (cv-app-term (cv-global-term "std:f")
                               (list (cv-var 1) (cv-var 0)))
                  :total-p t
                  :span span-a))
         (pi-b
           (cv-pi (list (cv-binder "p" (cv-global-term "std:Nat"))
                        (cv-binder "q" (cv-global-term "std:Nat")))
                  (cv-app-term (cv-global-term "std:f")
                               (list (cv-var 1) (cv-var 0)))
                  :total-p t
                  :span span-b))
         (normalized-lambda-a (castam::normalize-core lambda-a nil))
         (normalized-lambda-b (castam::normalize-core lambda-b nil))
         (normalized-pi-a (castam::normalize-core pi-a nil))
         (normalized-pi-b (castam::normalize-core pi-b nil)))
    (is (not (equal (castam::core-term->s-expression normalized-lambda-a)
                    (castam::core-term->s-expression normalized-lambda-b))))
    (is (alpha-term-equal-p normalized-lambda-a normalized-lambda-b))
    (is (alpha-term-equal-p normalized-pi-a normalized-pi-b)))
  (let* ((lambda-a
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                   (cv-var 0)))
         (lambda-different-metadata
           (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")
                                    :multiplicity :affine))
                   (cv-var 0))))
    (is (not (alpha-term-equal-p lambda-a lambda-different-metadata))))
  (let* ((span-a (cv-span 3))
         (span-b (cv-span 4))
         (let-a
           (cv-let (cv-binder "x" (cv-global-term "std:Nat") :span span-a)
                   (cv-global-term "std:a")
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))
                   :span span-a))
         (let-b
           (cv-let (cv-binder "other" (cv-global-term "std:Nat") :span span-b)
                   (cv-global-term "std:a")
                   (cv-app-term (cv-global-term "std:f")
                                (list (cv-var 0)))
                   :span span-b)))
    (is (alpha-term-equal-p (castam::normalize-core let-a nil)
                            (castam::normalize-core let-b nil)))))

(test core-properties-transparent-metadata-delta-stability
  (let* ((body (cv-app-term (cv-global-term "std:g")
                            (list (cv-global-term "std:a"))))
         (cases
           (list
            (list :alias t t
                  '(:app-group (:global "std:g") ((:global "std:a"))))
            (list :alias nil t
                  '(:global "user:blocked"))
            (list :alias t nil
                  '(:global "user:blocked"))
            (list :alias nil nil
                  '(:global "user:blocked")))))
    (dolist (case cases)
      (let* ((kind (first case))
             (pure-p (second case))
             (total-p (third case))
             (expected (fourth case))
             (definition
               (cv-definition "user:blocked" kind body
                              :pure-p pure-p
                              :total-p total-p))
             (global-env (cv-global-env definition))
             (term (cv-global-term "user:blocked"))
             (once (castam::normalize-core term global-env))
             (twice (castam::normalize-core once global-env)))
        (is (equal expected
                   (castam::core-term->s-expression once)))
        (is (equal (castam::core-term->s-expression once)
                   (castam::core-term->s-expression twice))))))
  (let* ((body (cv-lam (list (cv-binder "x" (cv-global-term "std:Nat")))
                       (cv-app-term (cv-global-term "std:g")
                                    (list (cv-var 0)))))
         (application
           (cv-app-term (cv-global-term "user:fn")
                        (list (cv-global-term "std:a"))))
         (expanded-env
           (cv-global-env
            (cv-definition "user:fn" :function body)))
         (blocked-env
           (cv-global-env
            (cv-definition "user:fn" :function body :total-p nil)))
         (expanded (castam::normalize-core application expanded-env))
         (blocked (castam::normalize-core application blocked-env)))
    (is (equal '(:app-group (:global "std:g") ((:global "std:a")))
               (castam::core-term->s-expression expanded)))
    (is (equal '(:app-group (:global "user:fn") ((:global "std:a")))
               (castam::core-term->s-expression blocked)))
    (is (equal (castam::core-term->s-expression expanded)
               (castam::core-term->s-expression
                (castam::normalize-core expanded expanded-env))))
    (is (equal (castam::core-term->s-expression blocked)
               (castam::core-term->s-expression
                (castam::normalize-core blocked blocked-env))))))

(test core-conversion-equal-proof-irrelevance
  (let* ((domain (castam::make-sem-neutral-var 0))
         (p (castam::make-sem-neutral-var 10))
         (q (castam::make-sem-neutral-var 11))
         (proof-type (castam::make-sem-equal-type
                      :type domain :left p :right q)))
    (multiple-value-bind (ok reason)
        (castam::convert-value proof-type p q)
      (declare (ignore reason))
      (is (eq t ok)))
    (let ((other-proof-type (castam::make-sem-equal-type
                             :type domain :left q :right q))
          (different-left (castam::make-sem-equal-type
                           :type domain :left q :right p)))
      (multiple-value-bind (ok reason)
          (castam::convert-type proof-type other-proof-type)
        (is (not ok))
        (is (not (null reason))))
      (multiple-value-bind (ok reason)
          (castam::convert-type proof-type different-left)
        (is (not ok))
        (is (not (null reason)))))))

(test core-conversion-acc-proof-irrelevance
  (let* ((domain (castam::make-sem-neutral-var 0))
         (rel (castam::make-sem-neutral-var 1))
         (x (castam::make-sem-neutral-var 2))
         (y (castam::make-sem-neutral-var 3))
         (p (castam::make-sem-neutral-var 10))
         (q (castam::make-sem-neutral-var 11))
         (step (castam::make-sem-neutral-var 12))
         (other-step (castam::make-sem-neutral-var 13))
         (acc-type (castam::make-sem-acc-type
                    :types (list domain) :relation rel :indices (list x)))
         (other-acc-type (castam::make-sem-acc-type
                          :types (list domain) :relation rel :indices (list y))))
    ;; Any two proofs of the same Acc(R, x) are definitionally equal
    (multiple-value-bind (ok reason)
        (castam::convert-value acc-type p q)
      (declare (ignore reason))
      (is (eq t ok)))
    ;; Different indices produce distinct Acc types
    (multiple-value-bind (ok reason)
        (castam::convert-type acc-type other-acc-type)
      (is (not ok))
      (is (not (null reason))))
    ;; Blocked wf-rec terms differing only in Acc evidence are equal
    (let ((wf1 (castam::make-sem-blocked-wf-rec
                :evidence p :step step :indices (list x)))
          (wf2 (castam::make-sem-blocked-wf-rec
                :evidence q :step step :indices (list x)))
          (wf-diff-idx (castam::make-sem-blocked-wf-rec
                        :evidence p :step step :indices (list y)))
          (wf-diff-step (castam::make-sem-blocked-wf-rec
                         :evidence p :step other-step :indices (list x))))
      (is (eq t (castam::convert-canonical wf1 wf2)))
      (is (not (castam::convert-canonical wf1 wf-diff-idx)))
      (is (not (castam::convert-canonical wf1 wf-diff-step))))))

(test core-conversion-parameterized-nominal-choice
  (let* ((source
           "Box = (A: Type) => newtype choice { Mk(A) }
ImpBox = <A: Type>() => newtype choice { IMk(A) }
Tree <- (A: Type) => newtype choice { Leaf(A), Node(Tree(A), Tree(A)) }
Phantom <- (A: Type) => newtype choice { PDone, PNext(Phantom(A)) }
MyFin: Nat -> Type
MyFin <- @Z => Void <| @S(k) => newtype choice { MFZ, MFS(MyFin(k)) }
main: () -> Int = () => 0
")
         (program (castam:check-source source))
         (genv (castam::checked-program-global-env program))
         (int-t (castam::make-core-global :id "std:Int"))
         (str-t (castam::make-core-global :id "std:String"))
         (nat-t (castam::make-core-global :id "std:Nat"))
         (zero (castam::make-core-constructor
                :owner nat-t :name "Z" :unique-id "std:Nat:ctor:Z" :arguments nil))
         (one (castam::make-core-constructor
               :owner nat-t :name "S" :unique-id "std:Nat:ctor:S" :arguments (list zero)))
         (two (castam::make-core-constructor
               :owner nat-t :name "S" :unique-id "std:Nat:ctor:S" :arguments (list one))))
    (is (castam::checked-program-p program))
    (flet ((eval-app (id &rest args)
             (castam::eval-core
              (castam::make-core-app-group
               :function (castam::make-core-global :id id)
               :arguments args)
              nil genv))
           (eval-imp-app (id arg)
             (castam::eval-core
              (castam::make-core-app-group
               :function (castam::make-core-app-group
                          :function (castam::make-core-global :id id)
                          :arguments (list arg))
               :arguments nil)
              nil genv))
           (strip-source (choice)
             (let ((copy (castam::copy-sem-choice-type choice)))
               (setf (castam::sem-choice-type-source copy) nil)
               copy)))
      ;; std:List (inductive parameterized nominal choice, with and without source)
      (let ((l-int (eval-app "std:List" int-t))
            (l-str (eval-app "std:List" str-t)))
        (is (eq t (castam::convert-type l-int l-int)))
        (is (not (castam::convert-type l-int l-str)))
        (is (eq t (castam::convert-type (strip-source l-int) (strip-source l-int))))
        (is (not (castam::convert-type (strip-source l-int) (strip-source l-str)))))
      ;; Explicit parameterized newtype choice
      (is (eq t (castam::convert-type (eval-app "main:Box" int-t)
                                      (eval-app "main:Box" int-t))))
      (is (not (castam::convert-type (eval-app "main:Box" int-t)
                                     (eval-app "main:Box" str-t))))
      ;; Implicit parameterized newtype choice (no sem-type-source)
      (is (eq t (castam::convert-type (eval-imp-app "main:ImpBox" int-t)
                                      (eval-imp-app "main:ImpBox" int-t))))
      (is (not (castam::convert-type (eval-imp-app "main:ImpBox" int-t)
                                     (eval-imp-app "main:ImpBox" str-t))))
      ;; Recursive nominal choices (with and without source)
      (let ((t-int (eval-app "main:Tree" int-t))
            (t-str (eval-app "main:Tree" str-t))
            (p-int (eval-app "main:Phantom" int-t))
            (p-str (eval-app "main:Phantom" str-t)))
        (is (eq t (castam::convert-type t-int t-int)))
        (is (not (castam::convert-type t-int t-str)))
        (is (eq t (castam::convert-type (strip-source t-int) (strip-source t-int))))
        (is (not (castam::convert-type (strip-source t-int) (strip-source t-str))))
        (is (eq t (castam::convert-type p-int p-int)))
        (is (not (castam::convert-type p-int p-str)))
        (is (eq t (castam::convert-type (strip-source p-int) (strip-source p-int))))
        (is (not (castam::convert-type (strip-source p-int) (strip-source p-str)))))
      ;; Indexed newtype choice family (with and without source)
      (let ((f1 (eval-app "main:MyFin" one))
            (f2 (eval-app "main:MyFin" two)))
        (is (eq t (castam::convert-type f1 f1)))
        (is (not (castam::convert-type f1 f2)))
        (is (eq t (castam::convert-type (strip-source f1) (strip-source f1))))
        (is (not (castam::convert-type (strip-source f1) (strip-source f2)))))
      ;; Zero-parameter recursive nominal choice (std:Nat)
      (let ((nat-v (castam::eval-core nat-t nil genv)))
        (is (eq t (castam::convert-type nat-v nat-v)))
        (is (eq t (castam::convert-type (strip-source nat-v) (strip-source nat-v))))))))
