(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun elab-source (source &key (module-name "main"))
  (castam::elaborate-program
   (parse-program-raw source)
   :module-name module-name))

(defun elab-diagnostic (source &key (module-name "main"))
  (let ((result (elab-source source :module-name module-name)))
    (if (castam::diagnostic-p result)
        result
        (error "expected diagnostic for ~S, got ~S" source result))))

(defun elab-code (source &key (module-name "main"))
  (castam::diagnostic-code
   (elab-diagnostic source :module-name module-name)))

(defvar *elab-ok-prelude-kernel-env-cache* nil)

(defun elab-ok-prelude-kernel-env ()
  (let* ((snapshot (castam::prelude-snapshot-for-source castam::*prelude-source*))
         (entry (assoc snapshot *elab-ok-prelude-kernel-env-cache* :test #'eq)))
    (if entry
        (cdr entry)
        (let* ((checked
                 (castam::check-core-program
                  (castam::standard-core-environment)
                  (castam::prelude-snapshot-definitions snapshot)))
               (env (castam::checked-program-global-env checked)))
          (push (cons snapshot env) *elab-ok-prelude-kernel-env-cache*)
          env))))

(defun elab-ok (source &key (module-name "main"))
  (let ((result (elab-source source :module-name module-name)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    (is (castam::checked-program-p result))
    (let* ((prelude-env (elab-ok-prelude-kernel-env))
           (rechecked
             (castam::check-core-program
              prelude-env
              (castam::checked-program-definitions result))))
      (is (castam::checked-program-p rechecked))
      result)))

(defun elab-definition (program id)
  (find id
        (castam::checked-program-definitions program)
        :key #'castam::core-definition-id
        :test #'string=))

(defun core-contains-form-p (term predicate)
  (when term
    (cond
      ((funcall predicate term) t)
      ((castam::core-lam-group-p term)
       (core-contains-form-p (castam::core-lam-group-body term) predicate))
      ((castam::core-app-group-p term)
       (or (core-contains-form-p
            (castam::core-app-group-function term) predicate)
           (some (lambda (argument)
                   (core-contains-form-p argument predicate))
                 (castam::core-app-group-arguments term))))
      ((castam::core-record-value-p term)
       (some (lambda (entry)
               (core-contains-form-p
                (castam::core-record-entry-value entry) predicate))
             (castam::core-record-value-entries term)))
      ((castam::core-projection-p term)
       (core-contains-form-p
        (castam::core-projection-object term) predicate))
      ((castam::core-let-p term)
       (or (core-contains-form-p
            (castam::core-let-value term) predicate)
           (core-contains-form-p
            (castam::core-let-body term) predicate)))
      (t nil))))

(defun core-form-count (term predicate)
  (cond
    ((null term) 0)
    ((funcall predicate term) 1)
    ((castam::core-lam-group-p term)
     (core-form-count (castam::core-lam-group-body term) predicate))
    ((castam::core-app-group-p term)
     (+ (core-form-count (castam::core-app-group-function term) predicate)
        (reduce #'+ (castam::core-app-group-arguments term)
                :key (lambda (argument)
                       (core-form-count argument predicate))
                :initial-value 0)))
    ((castam::core-record-value-p term)
     (reduce #'+ (castam::core-record-value-entries term)
             :key (lambda (entry)
                    (core-form-count
                     (castam::core-record-entry-value entry) predicate))
             :initial-value 0))
    ((castam::core-projection-p term)
     (core-form-count (castam::core-projection-object term) predicate))
    ((castam::core-let-p term)
     (+ (core-form-count (castam::core-let-value term) predicate)
        (core-form-count (castam::core-let-body term) predicate)))
    (t 0)))

(test elaborate-acceptance-example
  (let* ((source "pairType = { answer: Int, label: String }

makePair: (Int, String) -> pairType =
  (answer, label) => { answer = answer, label = label }

answerOf: pairType -> Int = p => p.answer
pick: Bool -> String = flag =>
  if flag then makePair(42, \"yes\").label else \"no\"

main: () -> String = () => pick(True)")
         (program (elab-ok source)))
    (is (= 5 (length (castam::checked-program-definitions program))))
    (is (elab-definition program "main:pairType"))
    (is (elab-definition program "main:makePair"))
    (is (elab-definition program "main:answerOf"))
    (is (elab-definition program "main:pick"))
    (is (elab-definition program "main:main"))))

(test elaborate-signatures-and-definitions
  (let ((program (elab-ok "answer: Int = 42" :module-name "demo")))
    (let ((definition (elab-definition program "demo:answer")))
      (is (not (null definition)))
      (is (eq :alias (castam::core-definition-kind definition)))))
  (let ((program (elab-ok "answer: Int
answer = 42")))
    (is (not (null (elab-definition program "main:answer")))))
  (let ((program (elab-ok "id: Int -> Int = x => x")))
    (let ((definition (elab-definition program "main:id")))
      (is (eq :function (castam::core-definition-kind definition)))
      (is (castam::core-lam-group-p
           (castam::core-definition-body definition)))))
  (let ((program (elab-ok "typed = (x: Int) => x")))
    (let ((definition (elab-definition program "main:typed")))
      (is (not (null definition)))
      (is (castam::core-lam-group-p
           (castam::core-definition-body definition)))
      (is (castam::core-pi-group-p
           (castam::core-definition-signature definition)))))
  (let ((program (elab-ok "u: Unit = {}")))
    (is (not (null (elab-definition program "main:u")))))
  (let ((program (elab-ok "value: Int = 42 as Int")))
    (let ((definition (elab-definition program "main:value")))
      (is (castam::core-literal-p
           (castam::core-definition-body definition))))))

(test elaborate-functions-arities-and-projection
  (elab-ok "pairType = { answer: Int, label: String }
make: (Int, String) -> pairType = (a, b) => { answer = a, label = b }
answer: pairType -> Int = p => p.answer
main: () -> Int = () => answer(make(7, \"ok\"))")
  (is (eq :arity-mismatch
          (elab-code "f: (Int, Int) -> Int = (a, b) => a
main: Int = f(1)")))
  (is (eq :arity-mismatch
          (elab-code "f: Int -> Int = x => x
main: Int = f(1, 2)")))
  (is (eq :arity-mismatch
          (elab-code "f: () -> Int = () => 1
main: Int = f(1)")))
  (is (eq :type-mismatch
          (elab-code "pairType = { answer: Int, label: String }
p: pairType = { answer = 1, label = \"ok\" }
main: String = p.answer")))
  (is (eq :unknown-name
          (elab-code "main: Int = missing")))
  (is (eq :type-mismatch
          (elab-code "main: Int = \"Castam\""))))

(test elaborate-dependent-functions-and-records
  (let ((program (elab-ok "idDep: (A: Type, x: A) -> A = (A, x) => x")))
    (let* ((definition (elab-definition program "main:idDep"))
           (signature (castam::core-definition-signature definition))
           (binders (castam::core-pi-group-binders signature)))
      (is (= 2 (length binders)))
      (is (eq :erased (castam::core-binder-multiplicity (first binders))))
      (is (eq :default (castam::core-binder-multiplicity (second binders))))))
  (let ((program (elab-ok "dep: { A: Type, x: A } = { A = Int, x = 42 }")))
    (let* ((definition (elab-definition program "main:dep"))
           (record-term (castam::core-definition-signature definition))
           (fields (castam::core-record-type-fields record-term)))
      (is (= 2 (length fields)))
      (is (eq :erased (castam::core-field-multiplicity (first fields))))
      (is (not (null (elab-definition program "main:dep")))))))

(test elaborate-explicit-erase-parameters
  (let* ((program (elab-ok "f: (n: erase Int) -> Int = (n: erase Int) => 7"))
         (definition (elab-definition program "main:f"))
         (signature (castam::core-definition-signature definition))
         (sig-binder (first (castam::core-pi-group-binders signature)))
         (lam-binder (first
                      (castam::core-lam-group-binders
                       (castam::core-definition-body definition)))))
    (is (eq :erased (castam::core-binder-multiplicity sig-binder)))
    (is (eq :erased (castam::core-binder-multiplicity lam-binder)))))

(test elaborate-let-if-logic-and-as
  (elab-ok "main: Int = let @ = { x = 42 } in x")
  (elab-ok "x: Int = 1
main: Int = let @ = { y = x } in y")
  (elab-ok "main: Int = let @ = { x = 1, y = x } in y")
  (let ((program
          (elab-ok "main: Bool -> Bool = b => b && !b")))
    (let ((body (castam::core-lam-group-body
                 (castam::core-definition-body
                  (elab-definition program "main:main")))))
      (is (core-contains-form-p body #'castam::core-case-p))))
  (let ((program
          (elab-ok "main: Bool -> Bool = a => a || False")))
    (let ((body (castam::core-lam-group-body
                 (castam::core-definition-body
                  (elab-definition program "main:main")))))
      (is (core-contains-form-p body #'castam::core-case-p))))
  (let ((program
          (elab-ok "main: Bool -> Bool = b => if b then False else True")))
    (let ((body (castam::core-lam-group-body
                 (castam::core-definition-body
                  (elab-definition program "main:main")))))
      (is (core-contains-form-p body #'castam::core-case-p))))
  (is (eq :branch-type-mismatch
          (elab-code "value = if True then 1 else \"no\"")))
  (elab-ok "main: String = if True then \"yes\" else \"no\"")
  (is (eq :type-mismatch
          (elab-code "main: Bool = if 1 then True else False")))
  (is (eq :type-mismatch
          (elab-code "main: Int = if True then 1 else \"no\"")))
  (is (eq :type-mismatch
          (elab-code "main: Int = True")))
  (is (eq :type-mismatch
          (elab-code "main: Int = 42 as String"))))

(test elaborate-duplicates-and-missing-definitions
  (is (eq :duplicate-definition
          (elab-code "x: Int = 1
x: Int = 2")))
  (is (eq :duplicate-definition
          (elab-code "x: Int
x: Int
x = 1")))
  (is (eq :duplicate-definition
          (elab-code "x: Int = 1
x = 2")))
  (is (eq :duplicate-definition
          (elab-code "x: Int
x: Int = 2")))
  (is (eq :duplicate-binding
          (elab-code "f: (Int, Int) -> Int = (x, x) => x")))
  (is (eq :duplicate-field
          (elab-code "main: Int = let @ = { x = 1, x = 2 } in x")))
  (is (eq :duplicate-binding
          (elab-code "main: Int = let @{ x, x = y } = { x = 1, y = 2 } in x")))
  (is (eq :missing-definition
          (elab-code "answer: Int")))
  (is (eq :cannot-infer-lambda
          (elab-code "f = x => x")))
  (is (eq :unknown-name
          (elab-code "x: Int = y
y: Int = 1"))))

(test elaborate-unsupported-surface-forms
  (signals castam::parser-error
    (elab-code "x = impl {}"))
  (is (eq :missing-signature
          (elab-code "foo = oracle")))
  (is (eq :cannot-infer-lambda
          (elab-code "x = `_`")))
  (is (eq :missing-annotation
          (elab-code "f = <A>(x) => x")))
  (is (eq :missing-definition
          (elab-code "f: <A: Type | Eq(A)>(A) -> A")))
  (is (eq :cannot-infer-empty-sequence
          (elab-code "x = []")))
  (is (eq :unsupported-module
          (elab-code "x = import(\"m\")")))
  (is (castam::checked-program-p (elab-source "export 1")))
  (is (eq :missing-annotation
          (elab-code "x <- 1")))
  (is (eq :missing-definition
          (elab-code "f: total (Int -> Int)")))
  (is (eq :not-a-total-type
          (elab-code "f: total Int = 1")))
  (is (eq :not-a-choice
          (elab-code "f: Int -> Int = (@Some(x)) => x")))
  (is (eq :not-a-choice
          (elab-code "main: Int = let @Some(n) = 1 else 0 in n")))
  (is (eq :not-a-choice
          (elab-code "main: Int = let @Some(n) = 1 in n")))
  (is (eq :not-a-choice
          (elab-code "@Some(x) = 1")))
  (is (not (null (elab-definition
                  (elab-ok "f: Int -> Int = _ => 1")
                  "main:f"))))
  (is (eq :typed-hole
          (elab-code "x: Int = ?")))
  (is (eq :unsupported-impossible
          (elab-code "x: Int = impossible")))
  (is (eq :unknown-name
          (elab-code "x: Int = 1 |> f")))
  (is (eq :invalid-multiplicity
          (elab-code "f: (x: linear linear Int) -> Int = x => 1")))
  (is (eq :type-mismatch
          (elab-code "v: { x: Int, y: Int } = { x = 1, y = \"bad\" }")))
  (is (eq :unknown-name
          (elab-code "v: { x: Int, y: Int } = { x = 1, y = z }")))
  (signals castam::parser-error
    (elab-code "PIN { y: Int = 1 }")))

(test elaborate-where-bindings
  (is (castam::checked-program-p
       (elab-ok "main: Int = x + y where { x = 1, y = 2 }")))
  (is (equal "3"
             (let ((value (castam:run-source
                           "main: () -> Int = () => x + y where { x = 1, y = 2 }")))
               (castam::oracle-format-value value))))
  (is (equal "11"
             (let ((value (castam:run-source
                           "x: Int = 10
main: () -> Int = () => x + 0 where { x = x + 1 }")))
               (castam::oracle-format-value value))))
  (is (equal "3"
             (let ((value (castam:run-source
                           "main: () -> Int = () => y + x where { x = 1, y = x + 1 }")))
               (castam::oracle-format-value value))))
  (is (eq :duplicate-binding
          (elab-code "main: Int = x where { x = 1, x = 2 }")))
  (is (eq :unsupported-recursive-definition
          (elab-code "main: Int = x where { x <- 1 }")))
  (is (eq :unsupported-field-annotation
          (elab-code "main: Int = x where { x: Int = 1 }"))))

(test elaborate-where-open
  (is (equal "26"
             (let ((value (castam:run-source
                           "Person = { name: String, age: Int }
bob: Person = { name = \"Bob\", age = 25 }
inc: (Int) -> Int = n => n + 1
main: () -> Int = () => inc(age) where bob")))
               (castam::oracle-format-value value))))
  (is (equal "25"
             (let ((value (castam:run-source
                           "Person = { name: String, age: Int }
bob: Person = { name = \"Bob\", age = 25 }
main: () -> Int = () => age where bob")))
               (castam::oracle-format-value value))))
  (is (eq :not-a-record
          (elab-code "n: Int = 1
main: Int = 1 where n"))))

(test elaborate-namespace-removed
  (signals castam::parser-error
    (parse-program-raw "PIN = newtype String
namespace PIN = {
  empty: PIN = \"\" as PIN
}")))

(test elaborate-sections
  (is (equal "4"
             (let ((value
                     (castam:run-source
                      "inc: Int -> Int = `_ + 1`
main: () -> Int = () => inc(3)")))
               (castam::oracle-format-value value))))
  (is (equal "9"
             (let ((value
                     (castam:run-source
                      "square: Int -> Int = `_ * _`
main: () -> Int = () => square(3)")))
               (castam::oracle-format-value value))))
  (is (equal "6"
             (let ((value
                     (castam:run-source
                      "apply: ((Int) -> Int, Int) -> Int = (f, x) => f(x)
main: () -> Int = () => apply(`apply(`_ + 1`, _)`, 5)")))
               (castam::oracle-format-value value))))
  (is (equal "4"
             (let ((value
                     (castam:run-source
                      "main: () -> Int = () => (x => x + 1)(3)")))
               (castam::oracle-format-value value))))
  (is (equal "2"
             (let ((value
                     (castam:run-source
                      "main: () -> Int = () => `_ + 1`(1)")))
               (castam::oracle-format-value value))))
  (is (equal "1"
             (let ((value
                     (castam:run-source
                      "main: () -> Int = () => `_`(1)")))
               (castam::oracle-format-value value))))
  (is (equal "3"
             (let ((value
                     (castam:run-source
                      "main: () -> Int = () => ((x, y) => x + y)(1, 2)")))
               (castam::oracle-format-value value))))
  (is (eq :cannot-infer-lambda
          (elab-code "x = `_ + 1`")))
  (is (eq :arity-mismatch
          (elab-code "f: (Int, Int) -> Int = `_`"))))

(test elaborate-diagnostic-details-for-code-actions
  (let ((diagnostic (elab-diagnostic "foo: Int -> Int")))
    (is (eq :missing-definition (castam::diagnostic-code diagnostic)))
    (is (equal "foo"
               (getf (castam::diagnostic-details diagnostic) :name))))
  (let ((diagnostic
          (elab-diagnostic
           "LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = {}")))
    (is (eq :missing-method (castam::diagnostic-code diagnostic)))
    (is (equal "LocalSized"
               (getf (castam::diagnostic-details diagnostic) :interface)))
    (is (equal '("size")
               (getf (castam::diagnostic-details diagnostic) :methods))))
  (let ((diagnostic
          (elab-diagnostic
           "point: { x: Int, y: Int } = { x = 1 }")))
    (is (eq :record-field-mismatch
            (castam::diagnostic-code diagnostic)))
    (is (equal '("x" "y")
               (getf (castam::diagnostic-details diagnostic)
                     :expected-fields)))
    (is (equal '("x")
               (getf (castam::diagnostic-details diagnostic)
                     :actual-fields)))))

(test elaborate-typed-holes
  (let ((diagnostic (elab-diagnostic "x: Int = ?")))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (not (null (getf (castam::diagnostic-details diagnostic)
                         :target-type)))))
  (let ((diagnostic (elab-diagnostic "x = ?")))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (null (getf (castam::diagnostic-details diagnostic)
                    :target-type))))
  (let* ((diagnostic
           (elab-diagnostic "f: (Int) -> Int = x => ?"))
         (details (castam::diagnostic-details diagnostic))
         (context (getf details :context)))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (not (null (getf details :target-type))))
    (is (member "x" context
                :key (lambda (entry) (getf entry :name))
                :test #'string=)))
  (let* ((diagnostic
           (elab-diagnostic "x: List(Int) = map([1, 2, 3], ?)"))
         (target (getf (castam::diagnostic-details diagnostic)
                       :target-type)))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (equal "Int -> Int"
               (castam::render-fmt-doc
                (castam::repl-core-term-doc target) 100000))))
  (let ((diagnostics
          (castam:analysis-result-diagnostics
           (castam:analyze-source
            "x: { a: Int, b: Int } = { a = ?, b = ? }"))))
    (is (= 2 (length diagnostics)))
    (is (every (lambda (diagnostic)
                 (eq :typed-hole (castam::diagnostic-code diagnostic)))
               diagnostics)))
  (let* ((diagnostic (elab-diagnostic "x: Int = ?todo"))
         (details (castam::diagnostic-details diagnostic)))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (equal "todo" (getf details :hole-name)))
    (is (search "?todo"
                (castam::diagnostic-message diagnostic)))))

(test elaborate-typed-hole-infer-readback
  ;; Infer-mode hole whose :hole-type meta is unified downstream reads back its solved type
  (let* ((diagnostic (elab-diagnostic "x = let h = ? in h + 1"))
         (target (getf (castam::diagnostic-details diagnostic) :target-type)))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (not (null target)))
    (when target
      (is (equal "Int"
                 (castam::render-fmt-doc
                  (castam::repl-core-term-doc target) 100000)))))
  (let* ((diagnostic (elab-diagnostic "f: Nat -> Nat = n => n
x = let h = ? in f(h)"))
         (target (getf (castam::diagnostic-details diagnostic) :target-type)))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (not (null target)))
    (when target
      (is (equal "Nat"
                 (castam::render-fmt-doc
                  (castam::repl-core-term-doc target) 100000)))))
  ;; Unconstrained infer-mode hole still reports unknown target type
  (let ((diagnostic (elab-diagnostic "x = ?")))
    (is (eq :typed-hole (castam::diagnostic-code diagnostic)))
    (is (null (getf (castam::diagnostic-details diagnostic) :target-type)))))

(test elaborate-typed-hole-multiplicity-and-usage
  ;; 1. Function result erase multiplicity propagates to hole
  (let* ((diag (elab-diagnostic "f: (x: erase Int) -> erase Int = x => ?"))
         (details (castam::diagnostic-details diag)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :erased (getf details :required-multiplicity))))
  ;; 2. Linear parameter unconsumed before hole is marked :must-use
  (let* ((diag (elab-diagnostic "f: (x: linear Int) -> linear Int = x => ?"))
         (details (castam::diagnostic-details diag))
         (x-entry (find "x" (getf details :context)
                        :key (lambda (e) (getf e :name)) :test #'equal)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :linear (getf details :required-multiplicity)))
    (is (eq :must-use (getf x-entry :usage-status))))
  ;; 3. Affine parameter consumed in let RHS is marked :consumed at body hole
  (let* ((diag (elab-diagnostic "f: (x: affine Int) -> affine Int = x => let y = x + 1 in ?"))
         (details (castam::diagnostic-details diag))
         (x-entry (find "x" (getf details :context)
                        :key (lambda (e) (getf e :name)) :test #'equal)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :affine (getf details :required-multiplicity)))
    (is (eq :consumed (getf x-entry :usage-status))))
  ;; 4. Affine parameter consumed in earlier record field is marked :consumed at later field hole
  (let* ((diag (elab-diagnostic
                "pair: (x: affine Int) -> { a: affine Int, b: affine Int }
pair = x => { a = x, b = ? }"))
         (details (castam::diagnostic-details diag))
         (x-entry (find "x" (getf details :context)
                        :key (lambda (e) (getf e :name)) :test #'equal)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :affine (getf details :required-multiplicity)))
    (is (eq :consumed (getf x-entry :usage-status))))
  ;; 5. Constructor payload erase multiplicity propagates to hole
  (let* ((diag (elab-diagnostic "C = choice { Mk(erase Int, Int) }
c: C = Mk(?, 1)"))
         (details (castam::diagnostic-details diag)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :erased (getf details :required-multiplicity))))
  ;; 6. Application argument linear multiplicity propagates to hole
  (let* ((diag (elab-diagnostic "useLin: (linear Int) -> linear Int = x => x
g: (x: linear Int) -> linear Int = x => useLin(?)"))
         (details (castam::diagnostic-details diag)))
    (is (eq :typed-hole (castam::diagnostic-code diag)))
    (is (eq :linear (getf details :required-multiplicity)))))

(test elaborate-record-value-field-references
  (let* ((program
           (elab-ok "v: { x: Int, y: Int } = { x = 1, y = x }"))
         (definition (elab-definition program "main:v"))
         (body (castam::core-definition-body definition)))
    (is (castam::core-let-p body))
    (is (castam::core-let-p (castam::core-let-body body)))
    (let* ((inner (castam::core-let-body body))
           (record (castam::core-let-body inner))
           (entries (castam::core-record-value-entries record)))
      (is (castam::core-record-value-p record))
      (is (= 2 (length entries)))
      (is (every (lambda (entry)
                   (castam::core-var-p
                    (castam::core-record-entry-value entry)))
                 entries)))
    (is (= 1 (core-form-count
              body
              (lambda (term)
                (and (castam::core-literal-p term)
                     (= 1 (castam::core-literal-value term))))))))
  (let* ((program (elab-ok "v = { x = 1, y = x }"))
         (body (castam::core-definition-body
                (elab-definition program "main:v"))))
    (is (castam::core-let-p body))
    (is (= 1 (core-form-count
              body
              (lambda (term)
                (and (castam::core-literal-p term)
                     (= 1 (castam::core-literal-value term))))))))
  (let* ((program
           (elab-ok "nested = { a = { x = 1 }, b = a.x }
v: Int = nested.b"))
         (body (castam::core-definition-body
                (elab-definition program "main:nested"))))
    (is (castam::core-let-p body))
    (is (= 1 (core-form-count
              body
              (lambda (term)
                (and (castam::core-literal-p term)
                     (= 1 (castam::core-literal-value term))))))))
  (let ((program (elab-ok "main: () -> Int = () => { x = 40, y = x }.y")))
    (is (elab-definition program "main:main")))
  (elab-ok "pair = { x = 1, y = x }
main: () -> Int = () => pair.y")
  (elab-ok "v: { a: { x: Int }, b: Int } = { a = { x = 1 }, b = a.x }
main: () -> Int = () => v.b")
  (let* ((program
           (elab-ok "id: (Int) -> Int = value => value
dep: { A: Type, x: A, y: Int } = { A = Int, x = id(42), y = x }"))
         (body (castam::core-definition-body
                (elab-definition program "main:dep"))))
    (is (castam::core-let-p body))
    (is (castam::core-let-p (castam::core-let-body body)))
    (is (castam::core-let-p
         (castam::core-let-body (castam::core-let-body body))))
    (is (= 1 (core-form-count
              body
              (lambda (term)
                (and (castam::core-literal-p term)
                     (= 42 (castam::core-literal-value term)))))))))

(test elaborate-diagnostics-carry-code-span-and-details
  (let ((diagnostic (elab-diagnostic "x: Int = \"Castam\"")))
    (is (castam::diagnostic-p diagnostic))
    (is (eq :type-mismatch (castam::diagnostic-code diagnostic)))
    (is (stringp (castam::diagnostic-message diagnostic)))
    (is (castam::diagnostic-span diagnostic))
    (is (or (castam::diagnostic-expected diagnostic)
            (castam::diagnostic-actual diagnostic)
            (castam::diagnostic-term diagnostic))))
  (let ((diagnostic (elab-diagnostic "x: Int = unknown")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (castam::diagnostic-span diagnostic))))

(test elaborate-unknown-name-suggestions
  (let ((diagnostic
          (elab-diagnostic
           "main: () -> Int = () => let value = 1 in valu")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (search "did you mean \"value\""
                (castam::diagnostic-message diagnostic)))
    (is (member "value"
                (getf (castam::diagnostic-details diagnostic)
                      :suggestions)
                :test #'string=)))
  (let ((diagnostic
          (elab-diagnostic
           "counter: Int = 1
main: () -> Int = () => countr")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (member "counter"
                (getf (castam::diagnostic-details diagnostic)
                      :suggestions)
                :test #'string=)))
  (let ((diagnostic
          (elab-diagnostic "main: () -> Innt = () => 1")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (member "Int"
                (getf (castam::diagnostic-details diagnostic)
                      :suggestions)
                :test #'string=)))
  (let ((diagnostic
          (elab-diagnostic "main: () -> String = () => shwo(1)")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (member "show"
                (getf (castam::diagnostic-details diagnostic)
                      :suggestions)
                :test #'string=)))
  (let ((diagnostic
          (elab-diagnostic "main: () -> Int = () => zzzzzzzzzzzz")))
    (is (eq :unknown-name (castam::diagnostic-code diagnostic)))
    (is (equal "unknown name \"zzzzzzzzzzzz\""
               (castam::diagnostic-message diagnostic)))
    (is (null (getf (castam::diagnostic-details diagnostic)
                    :suggestions)))))

(test surface-pattern-bound-names-structural
  (flet ((bound-names (source)
           (let ((node (parse-expression-raw source)))
             (castam::surface-pattern-bound-names
              (castam::surface-let-pattern node)))))
    (is (equal '("x") (bound-names "let x = 1 in x")))
    (is (null (bound-names "let _ = 1 in 2")))
    (is (equal '("n") (bound-names "let @Some(n) = value in n")))
    (is (equal '("x" "y")
               (bound-names "let @{ x, @Some(y) = b } = value in x")))
    (is (equal '("a") (bound-names "let @{ a @ x } = value in a")))
    (is (equal '("z") (bound-names "let z@ = record in z")))
    (is (null (bound-names "let @ = record in x")))
    (is (equal '("whole" "x" "y")
               (bound-names "let whole @ { x, y } = record in whole")))))

(defun elaborate-test-type (source)
  (let* ((state (castam::make-elaboration-state
                 :module-name "test"
                 :global-env (castam::standard-core-environment)))
         (core+type
           (multiple-value-list
            (castam::elaborate-surface-type
             state (castam::empty-kernel-context)
             (parse-expression-raw source)))))
    (second core+type)))

(defun let-pattern* (source)
  (castam::surface-let-pattern (parse-expression-raw source)))

(test elaborate-pattern-plan-data
  (let* ((state (castam::make-elaboration-state
                 :module-name "test"
                 :global-env (castam::standard-core-environment)))
         (record-type (elaborate-test-type "{ x: Int, y: Int }"))
         (pattern (let-pattern* "let @{ x, y } = value in x"))
         (plan (castam::elaborate-pattern
                state (castam::empty-kernel-context) pattern record-type))
         (bindings (castam::pattern-plan-bindings plan)))
    (is (castam::pattern-plan-irrefutable-p plan))
    (is (not (castam::pattern-plan-refutable-p plan)))
    (is (equal '("x" "y")
               (mapcar #'castam::pattern-binding-name bindings)))
    (let ((x-core (castam::pattern-binding-core (first bindings)))
          (y-core (castam::pattern-binding-core (second bindings))))
      (is (castam::core-projection-p x-core))
      (is (castam::core-var-p (castam::core-projection-object x-core)))
      (is (string= "x" (castam::core-projection-key x-core)))
      (is (castam::core-projection-p y-core))
      (is (string= "y" (castam::core-projection-key y-core))))
    (is (castam::sem-neutral-p
         (castam::pattern-binding-type (first bindings)))))
  (let* ((state (castam::make-elaboration-state
                 :module-name "test"
                 :global-env (castam::standard-core-environment)))
         (record-type (elaborate-test-type "{ x: Int, y: Int }")))
    (let ((plan (castam::elaborate-pattern
                 state (castam::empty-kernel-context)
                 (let-pattern* "let _ = value in 0") record-type)))
      (is (null (castam::pattern-plan-bindings plan)))
      (is (castam::pattern-plan-irrefutable-p plan)))
    (let ((plan (castam::elaborate-pattern
                 state (castam::empty-kernel-context)
                 (let-pattern* "let whole @ { x, y } = value in whole")
                 record-type)))
      (is (equal '("whole" "x" "y")
                 (mapcar #'castam::pattern-binding-name
                         (castam::pattern-plan-bindings plan))))
      (is (castam::core-var-p
           (castam::pattern-binding-core
            (first (castam::pattern-plan-bindings plan))))))
    (let ((plan (castam::elaborate-pattern
                 state (castam::empty-kernel-context)
                 (let-pattern* "let @ = value in x") record-type)))
      (is (equal '("x" "y")
                 (mapcar #'castam::pattern-binding-name
                         (castam::pattern-plan-bindings plan)))))
    (let ((plan (castam::elaborate-pattern
                 state (castam::empty-kernel-context)
                 (let-pattern* "let z@ = value in z") record-type)))
      (is (equal '("z" "x" "y")
                 (mapcar #'castam::pattern-binding-name
                         (castam::pattern-plan-bindings plan))))))
  (let* ((state (castam::make-elaboration-state
                 :module-name "test"
                 :global-env (castam::standard-core-environment)))
         (dep-type (elaborate-test-type "{ A: Type, x: A }"))
         (plan (castam::elaborate-pattern
                state (castam::empty-kernel-context)
                (let-pattern* "let @{ A, x } = value in x") dep-type))
         (bindings (castam::pattern-plan-bindings plan))
         (x-type (castam::pattern-binding-type (second bindings))))
    (is (equal '("A" "x")
               (mapcar #'castam::pattern-binding-name bindings)))
    (is (castam::sem-neutral-p x-type))
    (is (some (lambda (frame)
                (and (castam::sem-neutral-projection-p frame)
                     (equal "A" (castam::sem-neutral-projection-key frame))))
              (castam::sem-neutral-spine x-type))))
  (let* ((state (castam::make-elaboration-state
                 :module-name "test"
                 :global-env (castam::standard-core-environment)))
         (lambda-node (parse-expression-raw "(@Some(n)) => n"))
         (pattern
           (castam::surface-pattern-parameter-pattern
            (first (castam::surface-lambda-parameters lambda-node))))
         (int-type (elaborate-test-type "Int")))
    (handler-case
        (progn
          (castam::elaborate-pattern
           state (castam::empty-kernel-context) pattern int-type)
          (is nil))
      (castam::castam-elaboration-error (condition)
        (is (eq :unsupported-choice-pattern
                (castam::diagnostic-code
                 (castam::castam-elaboration-error-diagnostic condition))))))))

(test elaborate-pattern-let-bindings
  (elab-ok "main: Int = let x = 1 in x")
  (elab-ok "main: Int = let _ = 1 in 2")
  (elab-ok "main: Int = let @{ y } = { x = 5, y = 6 } in y")
  (elab-ok "main: Int = let whole @ { x, y } = { x = 1, y = 2 } in x")
  (elab-ok "main: Int = let z@ = { a = 1, b = 2 } in z.a")
  (elab-ok "main: Int = let z@ = { a = 1, b = 2 } in b")
  (elab-ok "main: Int = let @ = { a = 1, b = 2 } in b")
  (elab-ok "main: Int = let @{ a @ x } = { x = 7 } in a")
  (elab-ok "main: Int = let @{ @{ a = x } = inner } =
  { inner = { x = 5 } } in a")
  (is (eq :not-a-record
          (elab-code "main: Int = let @ = 1 in 1")))
  (is (eq :not-a-record
          (elab-code "main: Int = let @{ x } = 1 in x")))
  (is (eq :missing-field
          (elab-code "main: Int = let @{ z } = { x = 1 } in z")))
  (is (eq :duplicate-binding
          (elab-code "main: Int = let z@ = { z = 1 } in z")))
  (is (eq :unknown-name
          (elab-code "main: Int = let @{ a @ x } = { x = 7 } in x"))))

(test elaborate-let-else-semantics
  (elab-ok "main: Int = let x = 1 else 2 in x")
  (is (eq :unknown-name
          (elab-code "main: Int = let y = 1 else y in y")))
  (is (eq :branch-type-mismatch
          (elab-code "value = let x = 1 else \"bad\" in x")))
  (is (eq :type-mismatch
          (elab-code "main: Int = let x = 1 else \"bad\" in x")))
  (elab-ok "outer: Int = 5
main: Int = let outer = 1 else outer in outer"))

(test elaborate-top-level-pattern-bindings
  (let ((program
          (elab-ok "@{ x, y } = { x = 1, y = 2 }
main: () -> Int = () => y")))
    (is (= 4 (length (castam::checked-program-definitions program))))
    (let ((hidden (find-if
                   (lambda (definition)
                     (search "$pattern"
                             (castam::core-definition-id definition)))
                   (castam::checked-program-definitions program)))
          (x-definition (elab-definition program "main:x"))
          (y-definition (elab-definition program "main:y")))
      (is (not (null hidden)))
      (is (castam::core-projection-p
           (castam::core-definition-body x-definition)))
      (is (castam::core-projection-p
           (castam::core-definition-body y-definition)))
      (is (string= "x"
                   (castam::core-projection-key
                    (castam::core-definition-body x-definition))))
      (is (string= "y"
                   (castam::core-projection-key
                    (castam::core-definition-body y-definition))))))
  (let ((program (elab-ok "@ = { x = 1, y = 2 }
main: () -> Int = () => x")))
    (is (elab-definition program "main:x"))
    (is (elab-definition program "main:y")))
  (let ((program (elab-ok "z@ = { a = 1, b = 2 }
main: () -> Int = () => z.a")))
    (is (elab-definition program "main:z"))
    (is (elab-definition program "main:a"))
    (is (elab-definition program "main:b")))
  (let* ((program
           (elab-ok "depType = { A: Type, x: A }
@{ A, x } = ({ A = Int, x = 42 } as depType)
main: () -> Int = () => x"))
         (x-definition (elab-definition program "main:x"))
         (signature (castam::core-definition-signature x-definition)))
    (is (castam::core-global-p signature))
    (is (string= "std:Int" (castam::core-global-id signature))))
  (is (eq :duplicate-definition
          (elab-code "x: Int = 1
@{ x, y } = { x = 1, y = 2 }")))
  (is (eq :duplicate-definition
          (elab-code "x: Int = 1
@ = { x = 2, y = 3 }")))
  (is (eq :duplicate-binding
          (elab-code "@{ x, x = y } = { x = 1, y = 2 }")))
  (let ((program
          (elab-ok "@{ @{ a = x } = inner } = { inner = { x = 5 } }
main: () -> Int = () => a")))
    (is (elab-definition program "main:a"))
    (is (null (elab-definition program "main:inner"))))
  (let ((program
          (elab-ok "whole @ { x, y } = { x = 1, y = 2 }
main: () -> Int = () => whole.x")))
    (is (elab-definition program "main:whole"))
    (is (elab-definition program "main:x"))))

(test elaborate-lambda-pattern-parameters
  (let ((program (elab-ok "f = (@{ x, y }: { x: Int, y: Int }) => x")))
    (is (elab-definition program "main:f")))
  (elab-ok "f: ({ x: Int }) -> { x: Int } = (whole @ { x }) => whole")
  (elab-ok "f: ({ x: Int }) -> Int = (@{ x }: { x: Int }) => x")
  (is (eq :duplicate-binding
          (elab-code "f: ({ x: Int, y: Int }) -> Int =
  (@{ x, x = y }) => x")))
  (is (eq :not-a-record
          (elab-code "f: Int -> Int = (@{ x }) => x")))
  (is (eq :not-a-choice
          (elab-code "f: Int -> Int = (@Some(x)) => x"))))

(defun core-global-count (term id)
  (core-form-count
   term
   (lambda (node)
     (and (castam::core-global-p node)
          (string= id (castam::core-global-id node))))))

(test elaborate-pattern-subject-single-evaluation-core
  (let* ((program
           (elab-ok "rec = { x = 1, y = 2 }
use: () -> Int = () => let @{ x, y } = rec in y"))
         (body
           (castam::core-lam-group-body
            (castam::core-definition-body
             (elab-definition program "main:use"))))
         (subject-let body)
         (x-let (castam::core-let-body subject-let))
         (y-let (castam::core-let-body x-let)))
    (is (castam::core-let-p subject-let))
    (is (string= "$pattern-subject"
                 (castam::core-binder-name
                  (castam::core-let-binder subject-let))))
    (is (castam::core-projection-p
         (castam::core-let-value x-let)))
    (is (string= "x"
                 (castam::core-projection-key
                  (castam::core-let-value x-let))))
    (is (castam::core-projection-p
         (castam::core-let-value y-let)))
    (is (string= "y"
                 (castam::core-projection-key
                  (castam::core-let-value y-let))))
    (is (= 1 (core-global-count body "main:rec"))))
  (let* ((program
           (elab-ok "rec = { a = 1 }
use: () -> Int = () => let z@ = rec in z.a"))
         (body
           (castam::core-lam-group-body
            (castam::core-definition-body
             (elab-definition program "main:use")))))
    (is (= 1 (core-global-count body "main:rec"))))
  (let* ((program
           (elab-ok "rec = { a = 1 }
use: () -> Int = () => let @ = rec in a"))
         (body
           (castam::core-lam-group-body
            (castam::core-definition-body
             (elab-definition program "main:use")))))
    (is (= 1 (core-global-count body "main:rec")))))

(test elaborate-pattern-exhaustiveness-diagnostics
  (let ((node (parse-expression-raw "x"))
        (refutable-plan
          (castam::make-pattern-plan
           :bindings nil
           :irrefutable-p nil
           :refutable-p t)))
    (handler-case
        (progn
          (castam::check-pattern-exhaustiveness refutable-plan nil node)
          (is nil))
      (castam::castam-elaboration-error (condition)
        (is (eq :non-exhaustive-pattern
                (castam::diagnostic-code
                 (castam::castam-elaboration-error-diagnostic condition))))))
    (handler-case
        (progn
          (castam::check-pattern-exhaustiveness refutable-plan node node)
          (is nil))
      (castam::castam-elaboration-error (condition)
        (is (eq :unsupported-choice-pattern
                (castam::diagnostic-code
                 (castam::castam-elaboration-error-diagnostic condition))))))))

(test elaborate-choice-newtype-and-constructors
  (let* ((program
           (elab-ok "Color = choice { Red, Green, Blue }
current: Color = Red"))
         (color-def (elab-definition program "main:Color"))
         (body (castam::core-definition-body color-def)))
    (is (castam::core-choice-p body))
    (is (= 3 (length (castam::core-choice-constructors body))))
    (is (null (castam::core-choice-nominal-id body))))
  (let* ((program
           (elab-ok "Color = newtype choice { newtype Red, Green }
red: Color = Red"))
         (color-def (elab-definition program "main:Color"))
         (body (castam::core-definition-body color-def)))
    (is (eq :nominal (castam::core-definition-kind color-def)))
    (is (string= "main:Color" (castam::core-choice-nominal-id body)))
    (is (string= "main:Color:ctor:Red"
                 (castam::core-constructor-spec-unique-id
                  (first (castam::core-choice-constructors body))))))
  (let ((program
          (elab-ok "Box = newtype choice { newtype Wrap(Int) }
make = Wrap(41)")))
    (is (not (null (elab-definition program "main:make")))))
  (elab-ok "x = Some(1)")
  (is (eq :duplicate-constructor
          (elab-code "C = choice { A, A }")))
  (is (eq :duplicate-constructor
          (elab-code "A = newtype choice { newtype C }
B = newtype choice { newtype C }")))
  (is (eq :constructor-arity
          (elab-code "M = choice { Some(Int), None }
x: M = Some(1, 2)")))
  (is (eq :unknown-name
          (elab-code "M = choice { Some(Int), None }
x: M = Other(1)")))
  (is (eq :type-mismatch
          (elab-code "x: Int = Some(1)"))))

(test elaborate-recursive-and-mutual-definitions
  (let* ((program
           (elab-ok "plusLocal: (Nat, Nat) -> Nat
plusLocal <- (@Z, b) => b
           <| (@S(a), b) => S(plusLocal(a, b))"))
         (plus-def (elab-definition program "main:plusLocal")))
    (is (eq :recursive-function
            (castam::core-definition-kind plus-def)))
    (is (castam::core-definition-total-p plus-def)))
  (is (eq :missing-annotation (elab-code "x <- 1")))
  (let* ((program
           (elab-ok "c = mutual {
  even: Nat -> Bool
  even <- (@Z) => True
       <| (@S(k)) => odd(k)

  odd: Nat -> Bool
  odd <- (@Z) => False
      <| (@S(k)) => even(k)
}"))
         (definition (elab-definition program "main:c"))
         (body (castam::core-definition-body definition)))
    (is (castam::core-rec-group-p body))
    (is (= 2 (length (castam::core-rec-group-entries body)))))
  (is (eq :missing-annotation
          (elab-code "c = mutual { f <- x => x }")))
  (is (eq :duplicate-definition
          (elab-code "c = mutual {
  f: Int -> Int
  f <- x => x
  f: Int -> Int
  f <- x => x
}"))))

(test elaborate-constructor-patterns-and-branches
  (let* ((program
           (elab-ok "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int =
  (@Some(x)) => x
  <| (@None) => 0"))
         (definition (elab-definition program "main:f"))
         (body (castam::core-definition-body definition))
         (match (castam::core-lam-group-body body)))
    (is (castam::core-lam-group-p body))
    (is (castam::core-case-p match))
    (is (= 2 (length (castam::core-case-alternatives match)))))
  (let* ((program
           (elab-ok "LocalMaybe = choice { Some(Int), None }
main: () -> Int = () =>
  let @Some(n) = (Some(7) as LocalMaybe) else 0 in n"))
         (definition (elab-definition program "main:main"))
         (body (castam::core-lam-group-body
                (castam::core-definition-body definition)))
         (subject-let body))
    (is (castam::core-let-p subject-let))
    (is (castam::core-case-p (castam::core-let-body subject-let))))
  (let* ((program
           (elab-ok "Wrap = choice { W(Int) }
@W(x) = (W(4) as Wrap)
main: () -> Int = () => x")))
    (is (not (null (elab-definition program "main:x")))))
  (is (eq :non-exhaustive-pattern
          (elab-code "LocalMaybe = choice { Some(Int), None }
main: () -> Int = () => let @Some(n) = (Some(1) as LocalMaybe) in n")))
  (is (eq :non-exhaustive-pattern
          (elab-code "LocalMaybe = choice { Some(Int), None }
@Some(x) = (Some(1) as LocalMaybe)")))
  (is (eq :non-exhaustive-pattern
          (elab-code "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int = (@Some(x)) => x"))))

(test elaborate-prelude-source-file
  (let ((path (castam::prelude-source-pathname)))
    (is (probe-file path))
    (is (string= castam::*prelude-source*
                 (castam::read-prelude-source)))
    (is (castam::surface-program-p
         (parse-program-raw castam::*prelude-source*)))))

(test elaborate-constructor-pattern-subject-single-evaluation
  (let* ((program
           (elab-ok "LocalMaybe = choice { Some(Int), None }
rec: LocalMaybe = Some(3)
use: () -> Int = () => let @Some(x) = rec else 0 in x"))
         (definition (elab-definition program "main:use"))
         (body (castam::core-lam-group-body
                (castam::core-definition-body definition))))
    (is (= 1 (core-global-count body "main:rec")))
    (is (castam::core-let-p body))
    (is (castam::core-case-p (castam::core-let-body body)))))

(test elaborate-branch-first-match-and-fallback-core
  (let* ((program
           (elab-ok "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int =
  (@Some(x)) => x
  <| (@None) => 0"))
         (definition (elab-definition program "main:f"))
         (body (castam::core-lam-group-body
                (castam::core-definition-body definition)))
         (alternatives (castam::core-case-alternatives body)))
    (is (= 2 (length alternatives)))
    (is (string= "Some"
                 (castam::core-case-alternative-constructor-name
                  (first alternatives))))
    (is (string= "None"
                 (castam::core-case-alternative-constructor-name
                  (second alternatives))))))

(test elaborate-branch-match-application-check
  (is (equal "42"
             (let ((value
                     (castam:run-source
                      "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int = x =>
  ((@Some(value)) => value
   <| (@None) => 0)(x)
main: () -> Int = () => f(Some(42) as LocalMaybe)")))
               (castam::oracle-format-value value))))
  (is (equal "0"
             (let ((value
                     (castam:run-source
                      "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int = x =>
  ((@Some(value)) => value
   <| (@None) => 0)(x)
main: () -> Int = () => f(None as LocalMaybe)")))
               (castam::oracle-format-value value)))))

(test elaborate-do-token-threading
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    os.print(\"hi\", io)
  }")
  (elab-ok "main: affine IO -> { result: Int, io: affine IO } = io =>
  do (io) {
    let! x = os.randomInt(1, 10, io) in
    os.randomInt(x, 20, io)
  }")
  (elab-ok "main: affine IO -> { result: Result(Unit, IOError), io: affine IO } = io =>
  do (io) {
    os.writeFile(\"path\", \"content\", io)
  }")
  (elab-ok "run: (affine Reader, affine IO) -> { result: Unit, io: affine IO } = (reader, io) =>
  do (io, reader) {
    let! line = os.reader.readLine(reader, io) in
    os.print(\"x\", io)
  }")
  (elab-ok "run: (affine Reader, affine IO) -> { result: Unit, io: affine IO } = (reader, io) =>
  do (io, reader) {
    let f = os.reader.readLine in
    let! line = f(reader, io) in
    os.print(\"x\", io)
  }")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! _ = os.print(\"a\", io) in
    os.print(\"b\", io)
  }")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    if False then os.print(\"a\", io) else os.print(\"b\", io)
  }")
  (elab-ok "State = newtype Int
stepState: State -> { result: Int, state: State } = s =>
  let n = s as Int in
  { result = n, state = (n + 1) as State }
main: State -> { result: Int, state: State } = state =>
  do (state) {
    let! x = stepState(state) in
    stepState(state)
  }")
  (elab-ok "f: (String, affine IO) -> affine IO = oracle
main: affine IO -> affine IO = io =>
  do (io) {
    f(\"x\", io)
  }")
  (elab-ok "f: (String, affine IO) -> affine IO
f = oracle
main: affine IO -> affine IO = io =>
  do (io) {
    f(\"x\", io)
  }")
  (elab-ok "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! _ = os.print(\"done\", io) in
    os.exit(world, io)
  }"))

(test elaborate-do-diagnostics
  (is (eq :arity-mismatch
          (elab-code "f: (String, Int, affine IO) -> affine IO = oracle
main: affine IO -> affine IO = io =>
  do (io) {
    f(\"x\")
  }")))
  (is (eq :arity-mismatch
          (elab-code "f: (String, affine IO) -> affine IO = oracle
main: affine IO -> affine IO = io =>
  do (io) {
    f(\"x\")
  }")))
  (is (eq :arity-mismatch
          (elab-code "main: affine IO -> affine IO = io =>
  do (io) {
    os.print(\"x\")
  }")))
  (is (eq :arity-mismatch
          (elab-code "main: affine IO -> affine IO = io =>
  do (io) {
    os.reader.readLine(io)
  }")))
  (is (eq :multiplicity-conflict
          (elab-code "run: (affine Reader, affine IO) -> { result: Unit, io: affine IO } = (reader, io) =>
  do (io, reader) {
    let! _ = os.reader.close(reader, io) in
    let! _ = os.reader.close(reader, io) in
    os.print(\"x\", io)
  }")))
  (is (eq :threaded-let-outside-do
          (elab-code "main: () -> Int = () => let! x = 1 in x")))
  (is (eq :non-exhaustive-pattern
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(s) = os.readLine(io) in
    os.print(s, io)
  }")))
  (is (eq :threaded-result-not-record
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! x = 1 in
    os.print(\"x\", io)
  }")))
  (is (eq :threaded-result-not-record
          (elab-code "step: affine IO -> affine IO = oracle
main: affine IO -> affine IO = io =>
  do (io) {
    let! _ = step(io) in
    io
  }")))
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! x = os.print(\"a\", io) in
    os.print(\"b\", io)
  }")
  (is (eq :missing-field
          (elab-code "open: affine IO -> { io: affine IO, count: Int } = oracle
main: affine IO -> { io: affine IO, count: Int } = io =>
  do (io) {
    let! x = open(io) in
    open(io)
  }")))
  (is (eq :unknown-name
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (other) {
    os.print(\"x\", io)
  }")))
  (is (eq :duplicate-binding
          (elab-code "main: affine IO -> affine IO = io =>
  do (io, io) {
    os.print(\"x\", io)
  }"))))

(test elaborate-let-else-handler
  (elab-ok "ResH = choice { newtype HErr(String), newtype HOk(Int) }
main: ResH =
  let @HOk(a) = HOk(1) else! (@HErr(message)) => HErr(message) in
  HOk(a + 1)")
  (elab-ok "ResH2 = choice { newtype H2Err(String), newtype H2Ok(Int) }
main: ResH2 =
  let r = H2Err(\"bad\") in
  let @H2Ok(a) = r else! (@H2Err(message)) => H2Err(message + \"!\") in
  H2Ok(a)")
  (elab-ok "main: Bool = let y = True in let x = False else !y in x")
  (is (eq :non-exhaustive-pattern
          (elab-code "XCov = choice { newtype CA(Int), newtype CB(Int), newtype CC(Int) }
main: Int =
  let @CA(x) = CA(1) else! (@CB(y)) => y in
  x")))
  (is (eq :type-mismatch
          (elab-code "MType = choice { newtype MTSome(Int), newtype MTNone }
main: Int =
  let @MTSome(x) = MTSome(1) else! (@MTNone) => \"bad\" in
  x")))
  ;; List literal/spread and or-patterns in let ... else! exhaustiveness
  (elab-ok "f: List(Int) -> Int
f = xs =>
  let @[] = xs else! @[h, ..._] => h in
  0")
  (elab-ok "g: List(Int) -> Int
g = xs =>
  let @[h, ..._] = xs else! @[] => 0 in
  h")
  (elab-ok "OrCov = choice { newtype OA(Int), newtype OB(Int), newtype OC(Int) }
h: OrCov -> Int
h = v =>
  let @OA(x) = v else! (@OB(_) | @OC(_)) => 0 in
  x")
  (is (eq :non-exhaustive-pattern
          (elab-code "bad: List(Int) -> Int
bad = xs =>
  let @[a, b] = xs else! @[] => 0 in
  a"))))

(test elaborate-do-refutable-let-bang
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else os.print(\"eof\", io) in
    os.print(text, io)
  }")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! (
      (@Eof) => os.print(\"eof\", io)
      <| (@Failed(err)) => os.print(\"read failed\", io)
    ) in
    os.print(text, io)
  }")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! _ => os.print(\"eof\", io) in
    os.print(text, io)
  }")
  (is (eq :non-exhaustive-pattern
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! (
      (@Eof) => os.print(\"eof\", io)
    ) in
    os.print(text, io)
  }")))
  (is (eq :non-exhaustive-pattern
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) in
    os.print(text, io)
  }")))
  (is (eq :type-mismatch
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! (
      (@Eof) => 1
      <| (@Failed(_)) => 2
    ) in
    os.print(text, io)
  }"))))

(test elaborate-let-else-affine-single-scrutiny
  (elab-ok "pureTest: affine (choice { newtype A(affine IO), newtype B(Int) }) -> Int
pureTest = x =>
  let @A(io) = x else! (
    (@B(n)) => n
  ) in
  0")
  (elab-ok "pureInfer = (x: affine (choice { newtype IA(affine IO), newtype IB(Int) })) =>
  let @IA(io) = x else! (
    (@IB(n)) => n
  ) in
  0")
  (elab-ok "openTest: (String, affine IO) -> affine IO
openTest = (path, io) =>
  do (io) {
    let! @OpenedWriter(writer) = os.openWrite(path, io) else! (
      (@OpenWriterFailed(_)) => io
    ) in
    let! _ = os.writer.close(writer, io) in
    io
  }")
  (is (eq :multiplicity-conflict
          (elab-code "badElse: (affine IO, affine (choice { newtype BA(Int), newtype BB(Int) })) -> Int
badElse = (io, x) =>
  let @BA(a) = x else! (
    (@BB(b)) => let _ = io in let _ = io in b
  ) in
  a")))
  (is (eq :multiplicity-conflict
          (elab-code "badBody: (String, affine IO) -> affine IO
badBody = (path, io) =>
  do (io) {
    let! @OpenedWriter(writer) = os.openWrite(path, io) else! (
      (@OpenWriterFailed(_)) => io
    ) in
    let! _ = os.writer.close(writer, io) in
    let! _ = os.writer.close(writer, io) in
    io
  }"))))

(test elaborate-branch-match-pattern-kind-mismatch
  (is (eq :not-a-choice
          (elab-code "bad: (String, affine IO) -> Int
bad = (path, io) =>
  os.openRead(path, io) |> (
    (@OpenedReader(r)) => 1
    <| (@OpenReaderFailed(e)) => 2
  )")))
  (is (eq :not-a-record
          (elab-code "bad: Maybe(Int) -> Int
bad = m =>
  m |> (
    (@{ a }) => a
  )"))))

(test elaborate-match-and-else-block
  (is (equal "3"
             (castam::oracle-format-value
              (castam:run-source
               "len: List(Int) -> Int
len <- xs =>
  match (xs) {
    @Nil => 0,
    @Cons(_, rest) => 1 + len(rest)
  }
main: () -> Int = () => len([10, 20, 30])"))))
  (is (equal "5"
             (castam::oracle-format-value
              (castam:run-source
               "pairSum: (Maybe(Int), Maybe(Int)) -> Int
pairSum = (a, b) =>
  match (a, b) {
    (@Some(x), @Some(y)) => x + y,
    (@Some(x), @None) => x,
    (@None, @Some(y)) => y,
    (@None, @None) => 0
  }
main: () -> Int = () => pairSum(Some(2), Some(3))"))))
  (elab-ok "myHeadVect: <A: Type, n: erase Nat>(xs: Vect(S(n), A)) -> A
myHeadVect = <A, n>(xs) =>
  match (xs) {
    @Cons(x, _) => x
  }")
  (elab-ok "affineMatch: affine (choice { newtype MA(affine IO), newtype MB(Int) }) -> Int
affineMatch = x =>
  match (x) {
    @MA(io) => 0,
    @MB(n) => n
  }")
  (elab-ok "elseBlock: affine IO -> { result: Unit, io: affine IO }
elseBlock = io =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! {
      @Eof => os.print(\"eof\", io),
      @Failed(_) => os.print(\"failed\", io)
    } in
    os.print(text, io)
  }")
  (is (equal "True"
             (castam::oracle-format-value
              (castam:run-source
               "or3: (Bool, Bool, Bool) -> Bool =
  (a, b, c) =>
    match (a, b, c) {
      (@False, @False, @False) => False,
      _ => True
    }
main: () -> Bool = () => or3(False, True, False)"))))
  (is (eq :arity-mismatch
          (elab-code "bad: (Maybe(Int), Maybe(Int)) -> Int
bad = (a, b) =>
  match (a, b) {
    @Some(x) => x
  }")))
  (is (eq :non-exhaustive-pattern
          (elab-code "bad: total (Maybe(Int) -> Int)
bad = m =>
  match (m) {
    @Some(x) => x
  }")))
  ;; Empty match on non-empty choice reports :non-exhaustive-pattern with missing patterns
  (let* ((res (castam:analyze-source "f: List(Char) -> Int
f = xs =>
  match (xs) {

  }"))
         (diags (castam:analysis-result-diagnostics res))
         (diag (first diags)))
    (is (= 1 (length diags)))
    (is (eq :non-exhaustive-pattern (castam:diagnostic-code diag)))
    (let ((missing (getf (castam::diagnostic-details diag) :missing-patterns)))
      (is (member "@Nil" missing :test #'string=))
      (is (some (lambda (p) (search "@Cons" p)) missing))))
  ;; Empty else! block on refutable let reports :non-exhaustive-pattern with missing patterns
  (let* ((res (castam:analyze-source "f: Maybe(Int) -> Int
f = m =>
  let @Some(x) = m else! {} in
  x"))
         (diags (castam:analysis-result-diagnostics res))
         (diag (first diags)))
    (is (= 1 (length diags)))
    (is (eq :non-exhaustive-pattern (castam:diagnostic-code diag)))
    (is (member "@None" (getf (castam::diagnostic-details diag) :missing-patterns)
                :test #'string=)))
  ;; Empty match on Void (0-constructor choice) is exhaustive
  (elab-ok "absurd: <A: Type>(Void) -> A
absurd = <A>(v) => match (v) {}"))

(test elaborate-record-spread-update
  (let ((defs "Point = { x: Int, y: Int }
origin: Point = { x = 1, y = 2 }
"))
    ;; Check mode, infer mode, and out-of-order overrides
    (is (equal "9"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "updated: Point = { ...origin, y = 9 }
main: () -> Int = () => updated.y")))))
    (is (equal "1"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "updated = { ...origin, y = 9 }
main: () -> Int = () => updated.x")))))
    (is (equal "10"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "updated: Point = { ...origin, y = 7, x = 3 }
main: () -> Int = () => updated.x + updated.y")))))
    (is (equal "2"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "copied = { ...origin }
main: () -> Int = () => copied.y")))))
    ;; Non-direct expected-type (polymorphic identity instantiates meta)
    (is (equal "9"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "id: <A: Type>(A) -> A = <A>(x) => x
main: () -> Int = () => id({ ...origin, y = 9 }).y")))))
    ;; Override expressions must not be shadowed by earlier record fields
    (is (equal "10"
               (castam::oracle-format-value
                (castam:run-source
                 (concatenate 'string defs
                              "f: Int -> Point = x => { ...origin, y = x }
main: () -> Int = () => f(10).y")))))
    ;; Unknown override key
    (is (eq :record-field-mismatch
            (elab-code (concatenate 'string defs
                                    "bad: Point = { ...origin, z = 3 }"))))
    (is (eq :record-field-mismatch
            (elab-code (concatenate 'string defs
                                    "bad = { ...origin, z = 3 }"))))
    ;; Non-record base (infer mode rejects :not-a-record; check mode fails checking base against record type)
    (is (eq :not-a-record
            (elab-code "bad = { ...42, x = 1 }")))
    (is (eq :type-mismatch
            (elab-code "bad: { x: Int } = { ...42, x = 1 }")))
    ;; newtype wrapping a record does NOT auto-unwrap
    (is (eq :not-a-record
            (elab-code "Wrapped = newtype { x: Int, y: Int }
bad: Wrapped -> Wrapped = w => { ...w, x = 2 }")))
    (is (eq :not-a-record
            (elab-code "Wrapped = newtype { x: Int, y: Int }
bad = (w: Wrapped) => { ...w, x = 2 }")))
    ;; Single-evaluation check via affine IO helper and Core AST count
    (let* ((source "R = { a: affine Int, b: Int, io: affine IO }
touch: affine IO -> affine R = io0 => { a = 1, b = 2, io = io0 }
updateOnce: affine IO -> affine R = io0 => { ...touch(io0), b = 9 }")
           (program (elab-ok source))
           (def (elab-definition program "main:updateOnce"))
           (body (castam::core-definition-body def))
           (touch-calls
             (core-form-count
              body
              (lambda (term)
                (and (castam::core-app-group-p term)
                     (castam::core-global-p
                      (castam::core-app-group-function term))
                     (string=
                      "main:touch"
                      (castam::core-global-id
                       (castam::core-app-group-function term))))))))
      (is (= 1 touch-calls)))))

(test elaborate-pipe-bidirectional-constructor-inference
  (let ((helpers
          "toMaybe: Int -> Maybe(String) = n => if n == 0 then None else Some(\"ok\")
expectEq: <A: Type>(A) -> (A) -> Bool = <A>(expected) => actual => True
expectNone: <A: Type>(Maybe(A)) -> Bool = (@None) => True <| (@Some(_)) => False
expectNoneStr: Maybe(String) -> Bool = (@None) => True <| (@Some(_)) => False
"))
    ;; 1. checked position: Some/None without `as Maybe(String)`
    (elab-ok (concatenate 'string helpers
                          "actual: Maybe(String) = Some(\"I\")
checkSome: Bool = actual |> expectEq(Some(\"I\"))
checkNone: Bool = actual |> expectEq(None)"))
    ;; 2. inferred position (no outer annotation)
    (elab-ok (concatenate 'string helpers
                          "res = toMaybe(1) |> expectEq(Some(\"ok\"))
resNone = toMaybe(0) |> expectEq(None)"))
    ;; 3. affine pipe and do-block regressions
    (elab-ok "exitMain: affine OSWorld(Ready) -> affine OSWorld(Done) = w0 =>
  let @{ w1 @ world, io0 @ io, _ = args } = os.start(w0) in
  os.exitFailure(w1, 1, io0)
doMain: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! _ = os.print(\"hi\", io) in
    os.print(\"bye\", io)
  }")
    ;; 4. non-application right, branch-match pipe, lambda pipe, and left requiring expected type
    (elab-ok (concatenate 'string helpers
                          "checkExpectNone: Bool = toMaybe(0) |> expectNone
checkLeftNone: Bool = None |> expectNoneStr
checkBranchMatch: String = toMaybe(1) |> ((@Some(s)) => s <| (@None) => \"\")
checkLambda: Int = 1 |> (x => x + 1)"))
    ;; 5. literal checking, checked-position bidirectional literal inference, and trailing implicit PiGroup
    (elab-ok "expectEqNat: Nat -> Nat -> Bool = expected => actual => True
checkNatLit: Bool = 1 |> expectEqNat(1)
addLocal: <A: Type>(A) -> (A) -> A = <A>(a) => b => a
checkNatBidirectional: Nat = 1 |> addLocal(1)
checkU8Lit: UInt8 = 1 |> addLocal(1 as UInt8)
makeTrailingImplicit: (Int) -> <A: Type>(A) -> Bool = n => <A>(x) => True
checkTrailingImplicit: Bool = \"ok\" |> makeTrailingImplicit(1)
checkTrailingImplicitInferred = \"ok\" |> makeTrailingImplicit(1)")
    ;; Pre-existing UInt8 deferred :integer-literal failure matches direct curried call exactly
    (is (eq (elab-code "addLocal: <A: Type>(A) -> (A) -> A = <A>(a) => b => a
checkU8Lit: UInt8 = addLocal(1)(1)")
            (elab-code "addLocal: <A: Type>(A) -> (A) -> A = <A>(a) => b => a
checkU8Lit: UInt8 = 1 |> addLocal(1)")))
    (is (eq :negative-nat-literal
            (elab-code "expectEqNat: Nat -> Nat -> Bool = expected => actual => True
bad: Bool = -1 |> expectEqNat(1)")))
    (is (eq :negative-nat-literal
            (elab-code "expectEqNat: Nat -> Nat -> Bool = expected => actual => True
bad: Bool = (-1) |> expectEqNat(1)")))
    ;; 6. partial hint rollback: pipe-domain unifies ?A := choice { Some(String), None }, then
    ;;    pipe-result-type fails, so ?A must roll back to :unsolved
    (let* ((state (castam::make-elaboration-state
                   :module-name "test"
                   :global-env (castam::standard-core-environment)))
           (fn-type (elaborate-test-type
                     "<A: Type>(A) -> (A) -> { first: A, second: Int }"))
           (arg-type (elaborate-test-type "choice { Some(String), None }"))
           (bad-result-type (elaborate-test-type
                             "{ first: choice { Some(String), None }, second: String }"))
           (ctx (castam::kernel-context-extend
                 (castam::empty-kernel-context)
                 "makePair" fn-type))
           (call-node (parse-expression-raw "makePair(Some(\"I\"))"))
           (signaled-code nil))
      (handler-case
          (castam::elaborate-application-infer
           state ctx call-node nil
           :pipe-argument-type arg-type
           :pipe-result-type bad-result-type)
        (castam::castam-elaboration-error (condition)
          (setf signaled-code
                (castam::diagnostic-code
                 (castam::castam-elaboration-error-diagnostic condition)))))
      (is (eq :unknown-name signaled-code))
      (is (every (lambda (cell)
                   (not (castam::meta-cell-solved-p cell)))
                 (castam::elaboration-state-metavariables state))))
    ;; 7. guard against unifying pipe-argument-type with a trailing implicit PiGroup binder
    (let* ((state (castam::make-elaboration-state
                   :module-name "test"
                   :global-env (castam::standard-core-environment)))
           (fn-type (elaborate-test-type
                     "<A: Type>(A) -> <B: Type>(B) -> Bool"))
           (arg-type (elaborate-test-type "choice { Some(String), None }"))
           (ctx (castam::kernel-context-extend
                 (castam::empty-kernel-context)
                 "wrap" fn-type))
           (call-node (parse-expression-raw "wrap(1)"))
           (result (multiple-value-list
                    (castam::elaborate-application-infer
                     state ctx call-node nil
                     :pipe-argument-type arg-type))))
      (is (castam::sem-pi-group-p (second result))))
    ;; 8. *verification-evidence* recorded during pipe application must survive
    ;;    both the fallback path and the try-pipe-hint path in the enclosing scope
    (let* ((prog (elab-ok "f: Int -> Int -> Bool = a => b => True
g: <A: Type>(A) -> (A) -> Bool = <A>(a) => b => True
actual: Maybe(String) = Some(\"I\")"))
           (state (castam::make-elaboration-state
                   :module-name "main"
                   :global-env (castam::checked-program-global-env prog)
                   :names '(("f" . "main:f")
                            ("g" . "main:g")
                            ("actual" . "main:actual"))
                   :ensures-contracts
                   (list (castam::make-ensures-contract
                          :target-id "main:f"
                          :companion-id "main:f$ensures"
                          :group-arities '(1 1))
                         (castam::make-ensures-contract
                          :target-id "main:g"
                          :companion-id "main:g$ensures"
                          :group-arities '(1 1 1)))))
           (ctx (castam::empty-kernel-context))
           (fallback-node (parse-expression-raw "1 |> f(2)"))
           (hint-node (parse-expression-raw "actual |> g(Some(\"I\"))")))
      (let ((castam::*verification-evidence* nil))
        (castam::elaborate-pipe-application
         state ctx
         (castam::surface-infix-left fallback-node)
         (castam::surface-infix-right fallback-node)
         (castam::surface-span fallback-node))
        (is (= 1 (length castam::*verification-evidence*))))
      (let ((castam::*verification-evidence* nil))
        (castam::elaborate-pipe-application
         state ctx
         (castam::surface-infix-left hint-node)
         (castam::surface-infix-right hint-node)
         (castam::surface-span hint-node))
        (is (= 1 (length castam::*verification-evidence*)))))))

(test elaborate-do-control-flow-penetration
  ;; Positive: if, match, else! { ... }, where, and nested do inside do
  (is (castam:checked-program-p
       (elab-ok "runIf: (Bool, affine OSWorld(Ready)) -> affine OSWorld(Done)
runIf = (flag, w0) =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    if flag then
      let! _ = os.println(\"yes\", io) in
      os.exit(world, io)
    else
      let! _ = os.println(\"no\", io) in
      os.exitFailure(world, 1, io)
  }

runMatch: (Maybe(String), affine OSWorld(Ready)) -> affine OSWorld(Done)
runMatch = (opt, w0) =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    match (opt) {
      @Some(s) =>
        let! _ = os.println(s, io) in
        os.exit(world, io),
      @None =>
        let! _ = os.println(\"none\", io) in
        os.exit(world, io)
    }
  }

runElseBlock: affine OSWorld(Ready) -> affine OSWorld(Done)
runElseBlock = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! @Line(text) = os.readLine(io) else! {
      @Eof =>
        let! _ = os.println(\"eof\", io) in
        os.exitFailure(world, 1, io),
      @Failed(_) =>
        let! _ = os.println(\"failed\", io) in
        os.exitFailure(world, 1, io)
    } in
    let! _ = os.println(text, io) in
    os.exit(world, io)
  }

runWhere: affine OSWorld(Ready) -> affine OSWorld(Done)
runWhere = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    (let! _ = os.println(msg, io) in os.exit(world, io)) where {
      msg = \"ok\"
    }
  }

runNestedDo: (String, affine OSWorld(Ready)) -> affine OSWorld(Done)
runNestedDo = (path, w0) =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! @OpenedWriter(writer) = os.openWrite(path, io) else! {
      @OpenWriterFailed(_) =>
        let! _ = os.println(\"open failed\", io) in
        os.exitFailure(world, 1, io)
    } in
    let! _ = do (io, writer) {
      let! _ = os.writer.writeLine(writer, \"hello\", io) in
      os.writer.close(writer, io)
    } in
    os.exit(world, io)
  }")))
  ;; Negative: lambda, section, pipe branch-lambda, callback else! lambda, and if condition must NOT penetrate
  (is (eq :threaded-let-outside-do
          (elab-code "badLambda: affine IO -> Int -> affine IO
badLambda = io =>
  do (io) {
    x => let! _ = os.println(show(x), io) in io
  }")))
  (is (eq :threaded-let-outside-do
          (elab-code "badSection: affine IO -> String -> affine IO
badSection = io =>
  do (io) {
    `let! _ = os.println(_, io) in io`
  }")))
  (is (eq :threaded-let-outside-do
          (elab-code "badPipeBranch: (Maybe(String), affine IO) -> affine IO
badPipeBranch = (opt, io) =>
  do (io) {
    opt |> (
      (@Some(s)) => let! _ = os.println(s, io) in io
      <| (@None) => io
    )
  }")))
  (is (eq :threaded-let-outside-do
          (elab-code "badElseLambda: affine OSWorld(Ready) -> affine OSWorld(Done)
badElseLambda = w0 =>
  let @{ world, io, _ = args } = os.start(w0) in
  do (io, world) {
    let! @Line(text) = os.readLine(io) else! (
      (@Eof) => let! _ = os.println(\"eof\", io) in os.exit(world, io)
      <| (@Failed(_)) => os.exit(world, io)
    ) in
    os.exit(world, io)
  }")))
  (is (eq :threaded-let-outside-do
          (elab-code "badCond: affine IO -> affine IO
badCond = io =>
  do (io) {
    if (let! _ = os.println(\"a\", io) in True) then io else io
  }"))))

(test elaborate-toplevel-mutual-types-functions-and-errors
  ;; 1. Full ast.ctm-style mutual block: no : Type annotations, List/Maybe, out-of-order
  (let ((ast-source "
mutual {
  Multiplicity = choice { Default, Affine, Linear, Erased }
  Visibility = choice { Explicit, Implicit }
  Relevance = choice { Runtime, Erased }

  BinderRole = choice {
    NoneRole,
    Dictionary(String, List(CoreTerm))
  }

  LiteralKind = choice { IntLit, StringLit, BoolLit }
  LiteralValue = choice { IntVal(Int), StringVal(String), BoolVal(Bool) }

  Binder = {
    name: Maybe(String),
    ty: CoreTerm,
    multiplicity: Multiplicity,
    visibility: Visibility,
    relevance: Relevance,
    role: BinderRole
  }

  Field = {
    name: String,
    ty: CoreTerm,
    multiplicity: Multiplicity,
    relevance: Relevance
  }

  RecordEntry = { name: String, value: CoreTerm }

  ConstructorSpec = {
    name: String,
    uniqueId: Maybe(String),
    payloadTypes: List(CoreTerm),
    payloadMultiplicities: List(Multiplicity),
    proofBinders: List(Binder)
  }

  CaseAlternative = {
    constructorName: String,
    constructorUniqueId: Maybe(String),
    binders: List(Binder),
    indexBinders: List(Binder),
    impossibleP: Bool,
    body: Maybe(CoreTerm)
  }

  CoreTerm <- choice {
    Var(Nat),
    Global(String),
    PiGroup(List(Binder), CoreTerm, Bool, Relevance, Multiplicity, Multiplicity),
    RecordType(List(Field)),
    RecordValue(List(RecordEntry)),
    Literal(LiteralKind, LiteralValue),
    Choice(Maybe(String), List(ConstructorSpec)),
    Case(CoreTerm, CoreTerm, CoreTerm, Maybe(CoreTerm), List(CaseAlternative))
  }
}

mkSample: () -> CoreTerm = () =>
  let b = ({
    name = Some(\"x\"),
    ty = Global(\"std:Int\"),
    multiplicity = Default,
    visibility = Explicit,
    relevance = Runtime,
    role = Dictionary(\"Eq\", [Var(0)])
  } as Binder) in
  PiGroup([b], Var(0), True, Runtime, Default, Default)

describeTag: CoreTerm -> Int = t => match (t) {
  @Var(_) => 1,
  @Global(_) => 2,
  @PiGroup(_, _, _, _, _, _) => 3,
  @RecordType(_) => 4,
  @RecordValue(_) => 5,
  @Literal(_, _) => 6,
  @Choice(_, _) => 7,
  @Case(_, _, _, _, _) => 8
}

main: () -> Int = () => describeTag(mkSample())
"))
    (is (castam:checked-program-p (elab-ok ast-source)))
    (is (equal "3" (castam::oracle-format-value (castam:run-source ast-source)))))
  ;; 2. Out-of-order signature after binding + unannotated alias before mutual type
  (is (castam:checked-program-p
       (elab-ok "
mutual {
  TermList = List(Tree)
  Tree <- choice { Leaf(Int), Branch(TermList) }

  even <- (@Z) => True <| (@S(k)) => odd(k)
  even: total (Nat -> Bool)

  odd: total (Nat -> Bool)
  odd <- (@Z) => False <| (@S(k)) => even(k)
}

proof even = {
  ensures: Equal(result, result) = _ => Refl
}
")))
  ;; 3. Unannotated non-type cycle reports :missing-annotation
  (is (eq :missing-annotation
          (elab-code "mutual { a = b  b = a }")))
  ;; 4. Shared ordinary constructors allowed; duplicate newtype constructors rejected
  (is (castam:checked-program-p
       (elab-ok "mutual { A = choice { Mk(Int) }  B = choice { Mk(String) } }")))
  (is (eq :duplicate-constructor
          (elab-code "mutual { A = choice { newtype U(Int) }  B = choice { newtype U(String) } }")))
  ;; 5. Unguarded cycles (pure = choice, record alias, non-choice newtype) rejected
  (is (eq :non-positive-recursive-type
          (elab-code "mutual { A = choice { MkA(B) }  B = choice { MkB(A) } }")))
  (is (eq :non-positive-recursive-type
          (elab-code "mutual { A = { b: B }  B = { a: A } }")))
  (is (eq :non-positive-recursive-type
          (elab-code "mutual { A = newtype { b: B }  B = newtype { a: A } }")))
  ;; 6. Typed hole inside mutual reports :typed-hole cleanly
  (is (eq :typed-hole
          (elab-code "mutual { f: Int -> Int  f <- x => ? }")))
  ;; 7. Error rollback: failed mutual does not leak placeholders into subsequent defs
  (let* ((analysis (castam::analyze-source "
mutual {
  bad: Int -> Int
  bad <- x => \"wrong\"
}
ok: Int = 42
"))
         (diags (castam::analysis-result-diagnostics analysis))
         (defs (and (castam::analysis-result-semantic-info analysis)
                    (castam::semantic-info-definitions
                     (castam::analysis-result-semantic-info analysis)))))
    (is (= 1 (length diags)))
    (is (eq :type-mismatch (castam::diagnostic-code (first diags))))
    (is (find "ok" defs :key #'castam::semantic-definition-name :test #'string=))
    (is (null (find "bad" defs :key #'castam::semantic-definition-name :test #'string=)))))

(test elaborate-expression-mutual-fixes
  ;; 1. @ = mutual without : Type, plus constructing and pattern-matching values (no stack overflow)
  (let ((source "
@ = mutual {
  A <- choice { MkA(B) },
  B <- choice { MkB(A), End }
}

x: A = MkA(MkB(MkA(End)))

depth: A -> Int = a => match (a) {
  @MkA(b) => match (b) {
    @MkB(_) => 2,
    @End => 1
  }
}

main: () -> Int = () => depth(x)
"))
    (is (castam:checked-program-p (elab-ok source)))
    (is (equal "2" (castam::oracle-format-value (castam:run-source source)))))
  ;; 2. c = mutual omitting : Type and traversing List(Binder)
  (is (castam:checked-program-p
       (elab-ok "
c = mutual {
  Binder = { ty: CoreTerm },
  CoreTerm <- choice { Pi(List(Binder)), Leaf }
}
")))
  ;; 3. impl inside expression-level mutual is rejected with exact message
  (let ((diag (elab-diagnostic "c = mutual { impl Eq(Int) = { eq = (a, b) => True } }")))
    (is (eq :unsupported-syntax (castam::diagnostic-code diag)))
    (is (equal "impl declarations are only allowed in top-level mutual blocks"
               (castam::diagnostic-message diag)))))

(test mutual-review-fixes
  ;; #5a: surface-referenced-variable-names handles lists; cycle gives :missing-annotation
  (is (castam:checked-program-p
       (elab-ok "mutual { a = [b]  b = 1 }")))
  (is (eq :missing-annotation
          (elab-code "mutual { a = [b]  b = [a] }")))
  ;; #5b: surface-total in signature sees later parameterized type
  (is (castam:checked-program-p
       (elab-ok "
mutual {
  f: total (Int -> MyBox(Int))
  f <- n => Mk(n)
  MyBox = (A: Type) => choice { Mk(A) }
}
")))
  ;; #5c: unannotated value bindings using mutual choice constructor / record alias
  (is (castam:checked-program-p
       (elab-ok "
mutual {
  T <- choice { Mk(Int) }
  defaultT = Mk(0) as T
}
")))
  (is (castam:checked-program-p
       (elab-ok "
mutual {
  R = { x: Int }
  defaultR = { x = 1 } as R
}
")))
  ;; #6: kernel-subst-type-source preserves :projections
  (let* ((src (castam::make-sem-type-source
               :global-id "main:c"
               :groups (list (list (castam::make-sem-neutral-var 0)))
               :projections (list "F")
               :expandable-p t
               :kind :alias))
         (substituted
           (castam::kernel-subst-type-source
            src 0 (castam::make-sem-neutral-global "std:Int"))))
    (is (equal '("F") (castam::sem-type-source-projections substituted))))
  ;; #7: eval-core on projected applied global does not reorder groups after projections
  (let* ((src "
mkRec: Type -> { T: Type } = A => { T = choice { Mk(A) } }
x: mkRec(Int).T = Mk(1)
")
         (prog (elab-ok src)))
    (is (castam:checked-program-p prog)))
  ;; #8: c = mutual { A, B } distinct impls do not falsely overlap
  (let ((src "
c = mutual {
  A = choice { MkA(Int) },
  B = choice { MkB(Int) }
}
impl Eq(c.A) = { eq = (@MkA(x), @MkA(y)) => eq(x, y) }
impl Eq(c.B) = { eq = (@MkB(x), @MkB(y)) => eq(x, y) }
main: () -> Bool = () => eq(MkA(1) as c.A, MkA(1) as c.A) && eq(MkB(2) as c.B, MkB(2) as c.B)
"))
    (is (castam:checked-program-p (elab-ok src)))
    (is (equal "True" (castam::oracle-format-value (castam:run-source src)))))
  ;; #9: Real deferred constraint error is NOT swallowed when a sibling has a typed hole ?
  (let* ((analysis (castam::analyze-source "
mutual {
  NoEq = choice { Mk }
  bad: (NoEq, NoEq) -> Bool
  bad <- (x, y) => eq(x, y)
  holeFn: Int -> Int
  holeFn <- x => ?
}
"))
         (codes (mapcar #'castam::diagnostic-code
                        (castam::analysis-result-diagnostics analysis))))
    (is (member :no-instance codes)))
  ;; #10: Non-recovering elaborate-declaration-toplevel-item rolls back state on :invalid-declaration
  (let* ((prelude (castam::prelude-snapshot-for-source castam::*prelude-source*))
         (state (castam::make-elaboration-state
                 :module-name "main"
                 :global-env (castam::standard-core-environment)))
         (prog (parse-program-raw "mutual { x = 1 }"))
         (item (first (castam::surface-program-items prog))))
    (castam::restore-elaboration-state state (castam::prelude-snapshot-state prelude))
    (setf (castam::elaboration-state-module-name state) "main")
    (signals castam::castam-elaboration-error
      (castam::elaborate-declaration-toplevel-item state item nil))
    (is (null (castam::lookup-surface-global
               (castam::elaboration-state-names state) "x")))
    (is (null (castam::lookup-core-definition
               (castam::elaboration-state-global-env state) "main:x")))))

(test elaborate-mutual-recursive-value-requires-arrow
  ;; 1. Top-level mutual functions using '=' instead of '<-' rejected
  (is (eq :invalid-recursion
          (elab-code "
mutual {
  even: Nat -> Bool
  even = n => match (n) {
    @Z => True,
    @S(k) => odd(k)
  }

  odd: Nat -> Bool
  odd = n => match (n) {
    @Z => False,
    @S(k) => even(k)
  }
}
")))
  ;; 2. Asymmetric '=' and '<-' in mutual cycle still rejected
  (let ((diag (elab-diagnostic "
mutual {
  even: Nat -> Bool
  even = n => match (n) {
    @Z => True,
    @S(k) => odd(k)
  }

  odd: Nat -> Bool
  odd <- n => match (n) {
    @Z => False,
    @S(k) => even(k)
  }
}
")))
    (is (eq :invalid-recursion (castam::diagnostic-code diag)))
    (is (search "\"even\"" (castam::diagnostic-message diag))))
  ;; 3. Self-recursive function using '=' inside mutual rejected
  (is (eq :invalid-recursion
          (elab-code "
mutual {
  f: Nat -> Nat
  f = n => f(n)
}
")))
  ;; 4. Function mutually recursive with impl inside mutual must use '<-'
  (let ((diag (elab-diagnostic "
mutual {
  Tree <- choice { Tip(Int), Node(Tree) }

  eqHelper: (Tree, Tree) -> Bool
  eqHelper = (a, b) => eq(a, b)

  impl Eq(Tree) = {
    eq = (a, b) => match (a, b) {
      (@Tip(x), @Tip(y)) => eq(x, y),
      (@Node(x), @Node(y)) => eqHelper(x, y),
      _ => False
    }
  }
}
")))
    (is (eq :invalid-recursion (castam::diagnostic-code diag)))
    (is (search "\"eqHelper\"" (castam::diagnostic-message diag))))
  ;; 5. Non-recursive helper using '=' alongside recursive '<-' function is allowed
  (is (castam:checked-program-p
       (elab-ok "
mutual {
  baseVal: Int = 1

  countDown: total (Nat -> Int)
  countDown <- n => match (n) {
    @Z => baseVal,
    @S(k) => countDown(k)
  }
}
")))
  ;; 6. Expression-level mutual functions using '=' instead of '<-' rejected
  (is (eq :invalid-recursion
          (elab-code "
c = mutual {
  even: Nat -> Bool,
  even = n => match (n) {
    @Z => True,
    @S(k) => odd(k)
  },
  odd: Nat -> Bool,
  odd = n => match (n) {
    @Z => False,
    @S(k) => even(k)
  }
}
"))))

(test literal-range-or-and-list-spread-patterns
  ;; 1. Expression `[car, ...cdr]` for List and Vect (check & infer) + Array rejection
  (let ((res (castam:run-source "
prependTwo: (Int, Int, List(Int)) -> List(Int)
prependTwo = (a, b, xs) => [a, b, ...xs]

main: () -> Int = () =>
  match (prependTwo(1, 2, [3, 4])) {
    @[1, 2, ...rest] =>
      match (rest) {
        @[x, y] => x + y,
        _ => 0
      },
    _ => -1
  }
")))
    (is (= 7 (castam::rt-integer-value res))))
  (is (castam:checked-program-p
       (elab-ok "
v2: Vect(2, Int) = [2, 3]
v3: Vect(3, Int) = [1, ...v2]
v3Inferred = [1, ...v2]
sum2: Vect(2, Int) -> Int
sum2 = v => match (v) {
  @[a, b] => a + b
}
")))
  (is (eq :unsupported-sequence-spread
          (elab-code "
v2: Vect(2, Int) = [2, 3]
arr: Array(3, Int) = [1, ...v2]
")))
  ;; 2. Char / String / Int literal patterns + nested `@['\\', esc, ...rest]` + `<|`
  (let ((res (castam:run-source "
unescape: Char -> Char
unescape =
  'n' => '\\n'
  <| 't' => '\\t'
  <| 'r' => '\\r'
  <| other => other

kwCode: String -> Int
kwCode = s =>
  match (s) {
    \"let\" => 1,
    \"match\" => 2,
    _ => 0
  }

headTag: List(Char) -> Int
headTag = xs =>
  match (xs) {
    @[] => 0,
    @['\"', ...rest] => 1,
    @['\\\\', esc, ...rest] =>
      if unescape(esc) == '\\r' then 2 else 3,
    @[c, ...rest] => 4
  }

main: () -> Int = () =>
  kwCode(\"match\") * 100
    + headTag(['\\\\', 'r', 'x']) * 10
    + headTag(['\"'])
")))
    (is (= 221 (castam::rt-integer-value res))))
  ;; 3. Range patterns (`..hi`, `lo..hi`, `lo..`) + discrete interval-merging exhaustiveness
  (let ((res (castam:run-source "
sign: Int -> String
sign = n =>
  match (n) {
    ..-1 => \"neg\",
    0 => \"zero\",
    1.. => \"pos\"
  }

classifyChar: Char -> Int
classifyChar = c =>
  match (c) {
    ' ' | '\\t' | '\\r' | '\\n' => 1,
    '0'..'9' => 2,
    'a'..'z' | 'A'..'Z' => 3,
    _ => 0
  }

byteHalf: UInt8 -> Int
byteHalf = b =>
  match (b) {
    0..127 => 0,
    128..255 => 1
  }

namedOr: Char -> Char
namedOr = c =>
  match (c) {
    ch @ ('a' | 'b') => ch,
    _ => 'z'
  }

main: () -> String = () =>
  sign(-5) + \":\" + sign(0) + \":\" + sign(9)
    + \":\" + show(classifyChar('7'))
    + \":\" + show(classifyChar('Q'))
    + \":\" + show(classifyChar('\\r'))
    + \":\" + show(byteHalf(200))
    + \":\" + show(namedOr('b'))
")))
    (is (equal "neg:zero:pos:2:3:1:1:'b'" (castam::rt-string-value res))))
  ;; 4. Exhaustiveness gap detection, fixed-width range check, reversed range, or-pattern binding mismatch
  (is (eq :non-exhaustive-pattern
          (elab-code "
f: Int -> Int
f = n => match (n) {
  ..0 => 0,
  2.. => 2
}
")))
  (is (eq :integer-literal-out-of-range
          (elab-code "
f: UInt8 -> Int
f = b => match (b) {
  256 => 1,
  _ => 0
}
")))
  (is (eq :invalid-range-pattern
          (elab-code "
f: Char -> Int
f = c => match (c) {
  'z'..'a' => 1,
  _ => 0
}
")))
  (is (eq :or-pattern-binding-mismatch
          (elab-code "
f: Maybe(Int) -> Int
f = m => match (m) {
  @Some(x) | @None => 0
}
")))
  ;; 5. Or-pattern with matching bindings works end-to-end
  (let ((res (castam:run-source "
Pair2 = choice { Left(Int), Right(Int) }
val: Pair2 -> Int
val = p => match (p) {
  @Left(x) | @Right(x) => x
}
main: () -> Int = () => val(Left(10)) + val(Right(32))
")))
    (is (= 42 (castam::rt-integer-value res))))
  ;; 6. Formatter idempotence on all new syntax
  (let* ((src "f: (Int, List(Char)) -> Int
f = (n, xs) =>
  match (n) {
    ..-1 => 0,
    0..9 =>
      match (xs) {
        @['\\\\', c @ ('n' | 'r'), ...rest] => 1,
        _ => 2
      },
    10.. => 3
  }
")
         (fmt1 (castam:format-source src))
         (fmt2 (castam:format-source fmt1)))
    (is (string= fmt1 fmt2))
    (is (search "@['\\\\', c @ ('n' | 'r'), ...rest]" fmt1))
    (is (search "..-1 => 0" fmt1))
    (is (search "10.. => 3" fmt1))
    ;; 7. LSP analysis (`analyze-source` / `surface-ast->s-expression`) succeeds with zero diagnostics
    (let ((analysis (castam:analyze-source src)))
      (is (null (castam::analysis-result-diagnostics analysis))))))

(test elaborate-let-type-annotations
  (elab-ok "f: (x: Nat, Equal(x, S(S(Z)))) -> Equal(x, S(S(Z)))
f = (x, p) => let eq: Equal(x, S(S(Z))) = p in eq")
  (elab-ok "x = let m: Maybe(Int) = None in m")
  (elab-ok "IdBounds = choice { MkIdBounds(Int, Int) }
main: () -> IdBounds = () => let b: IdBounds = MkIdBounds(-1, -1) in b")
  (elab-ok "f: (A: Type) -> affine (A -> A)
f = A => let g: affine (A -> A) = x => x in g")
  (elab-ok "main: () -> Int = () => let @Some(n): Maybe(Int) = Some(1) else 0 in n")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! line: ReadLine = os.readLine(io) in
    match (line) {
      (@Line(text)) => os.print(text, io),
      (@Eof) => os.print(\"eof\", io),
      (@Failed(_)) => os.print(\"err\", io)
    }
  }")
  (elab-ok "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Line(text): ReadLine = os.readLine(io) else! _ => os.print(\"eof\", io) in
    os.print(text, io)
  }")
  (is (eq :type-mismatch
          (elab-code "main: () -> Int = () => let x: Int = \"bad\" in x")))
  (is (eq :not-a-type
          (elab-code "main: () -> Int = () => let x: 123 = 1 in x")))
  (is (eq :type-mismatch
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! x: Int = os.readLine(io) in
    os.print(\"x\", io)
  }")))
  (is (eq :type-mismatch
          (elab-code "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! @Some(n): Maybe(Int) = os.randomInt(1, 10, io) else os.print(\"no\", io) in
    os.print(\"x\", io)
  }")))
  ;; Dependent proof let annotation
  (elab-ok "lemma: (n: Nat) -> Equal(plus(Z, n), n)
lemma = n => let eq: Equal(plus(Z, n), n) = Refl in eq"))

(test elaborate-lexical-constructor-inference
  ;; Prelude parameterized constructors
  (elab-ok "f: Int -> Maybe(Int) = n => let x = Some(n) in x")
  (elab-ok "f: () -> Maybe(Int) = () => let x = None in x")
  (elab-ok "f: () -> List(Int) = () => let xs = Cons(1, Nil) in xs")
  (elab-ok "f: () -> Result(Int, String) = () => let r = Ok(1) in r")
  (elab-ok "f: () -> Maybe(Int) = () => let mk = Some in mk(1)")
  ;; Current module non-unique choice constructors (unique-id stays nil!)
  (let* ((program
           (elab-ok "IdBounds = choice { MkIdBounds(Int, Int) }
main: () -> IdBounds = () => let b = MkIdBounds(-1, -1) in b"))
         (main-def (elab-definition program "main:main"))
         (let-node (castam::core-lam-group-body
                    (castam::core-definition-body main-def)))
         (ctor (castam::core-let-value let-node)))
    (is (castam::core-constructor-p ctor))
    (is (null (castam::core-constructor-unique-id ctor))))
  ;; Local choice shadows prelude constructor names in unqualified inference
  (elab-ok "LocalMaybe = choice { Some(Int), None }
main: () -> LocalMaybe = () => let x = Some(7) in x")
  (elab-ok "LocalMaybe = choice { Some(Int), None }
main: () -> LocalMaybe = () => let x = None in x")
  ;; Ambiguous local constructors: error without expected type, ok with annotation/as/expected-type
  (is (eq :ambiguous-constructor
          (elab-code "Expr = choice { Var(String) }
Pat = choice { Var(String) }
main: () -> Expr = () => let v = Var(\"a\") in v")))
  (elab-ok "Expr = choice { Var(String) }
Pat = choice { Var(String) }
main: () -> Expr = () => let v: Expr = Var(\"a\") in v")
  (elab-ok "Expr = choice { Var(String) }
Pat = choice { Var(String) }
main: () -> Pat = () => let v = (Var(\"a\") as Pat) in v")
  (elab-ok "Expr = choice { Var(String) }
Pat = choice { Var(String) }
takeExpr: Expr -> String = (@Var(s)) => s
main: () -> String = () => takeExpr(Var(\"a\"))")
  ;; Normal lexical binding always shadows constructors
  (elab-ok "main: Int -> Int = Some => let x = Some in x")
  ;; Mutual block choice constructor available inside the same mutual block
  (elab-ok "mutual {
  Tree <- choice { Leaf(Int), Node(Tree, Tree) }
  mkLeaf: Int -> Tree = n => let t = Leaf(n) in t
}"))

(test elaborate-else-handler-function-check
  (elab-ok "f: Result(Int, String) -> Result(Int, String)
f = r => let @Ok(n) = r else! `_` in Ok(n + 1)")
  (is (eq :type-mismatch
          (elab-code "g: Result(Int, String) -> Result(Bool, String)
g = r => let @Ok(n) = r else! `_` in Ok(n == 0)")))
  (elab-ok "handleErr: Result(Int, String) -> Result(Int, String) = r => r
f: Result(Int, String) -> Result(Int, String)
f = r => let @Ok(n) = r else! handleErr in Ok(n + 1)"))

(test elaborate-meta-scope-unreferenced-pi-env
  ;; Curried apply in a let binding without explicit type arguments
  (elab-ok "Box = (A: Type) => choice { MkBox(A) }
pureBox: <A: Type>(A) -> Box(A) = <A>(x) => MkBox(x)
applyBox: <A: Type, B: Type>(Box(A -> B), Box(A)) -> Box(B)
applyBox = <A, B>(@MkBox(f), @MkBox(x)) => MkBox(f(x))
mk2: Bool -> String -> Pair(Bool, String) = a => b => { first = a, second = b }
run: (Box(Bool), Box(String)) -> Box(Pair(Bool, String))
run = (p1, p2) =>
  let step1 = applyBox(pureBox(mk2), p1) in
  applyBox(step1, p2)")
  ;; Section pipeline without explicit type arguments
  (elab-ok "Box = (A: Type) => choice { MkBox(A) }
pureBox: <A: Type>(A) -> Box(A) = <A>(x) => MkBox(x)
applyBox: <A: Type, B: Type>(Box(A -> B), Box(A)) -> Box(B)
applyBox = <A, B>(@MkBox(f), @MkBox(x)) => MkBox(f(x))
mk2: Bool -> String -> Pair(Bool, String) = a => b => { first = a, second = b }
run: (Box(Bool), Box(String)) -> Box(Pair(Bool, String))
run = (p1, p2) =>
  pureBox(mk2) |> `applyBox(_, p1)` |> `applyBox(_, p2)`")
  ;; Direct semantic check: genuine scope escape must still be rejected
  (let* ((env (elab-ok-prelude-kernel-env))
         (nat-core (castam::make-core-global :id "std:Nat"))
         (int-core (castam::make-core-global :id "std:Int"))
         (type0-core (castam::make-core-universe
                      :level (castam::make-core-global :id "std:Z")))
         (type0-sem (castam::eval-core type0-core nil env))
         (make-vect-core
           (lambda (index)
             (castam::make-core-app-group
              :function (castam::make-core-global :id "std:Vect")
              :arguments (list (castam::make-core-var :index index) int-core))))
         (make-nat-binder
           (lambda (name)
             (castam::make-core-binder
              :name name :type nat-core
              :multiplicity :default :visibility :explicit))))
    ;; (n: Nat) -> ?B vs (n: Nat) -> Vect(n, Int)
    (let* ((state (castam::make-elaboration-state
                   :module-name "t" :global-env env))
           (meta-b (castam::fresh-elab-meta
                    state type0-sem (castam::empty-kernel-context)
                    nil :scope-direct))
           (meta-cell (castam::core-meta-cell meta-b))
           (left (castam::eval-core
                  (castam::make-core-pi-group
                   :binders (list (funcall make-nat-binder "n"))
                   :result meta-b)
                  nil env))
           (right (castam::eval-core
                   (castam::make-core-pi-group
                    :binders (list (funcall make-nat-binder "n"))
                    :result (funcall make-vect-core 0))
                   nil env)))
      (is (equal '(nil :meta-scope-violation)
                 (multiple-value-list
                  (castam::unify-elab-values
                   state left right (castam::empty-kernel-context) 0 nil))))
      (is (eq :unsolved (castam::meta-cell-status meta-cell))))
    ;; (n: Nat) -> ?B vs (n: Nat) -> ((m: Nat) -> Vect(n, Int))
    (let* ((state (castam::make-elaboration-state
                   :module-name "t" :global-env env))
           (meta-b (castam::fresh-elab-meta
                    state type0-sem (castam::empty-kernel-context)
                    nil :scope-nested))
           (meta-cell (castam::core-meta-cell meta-b))
           (left (castam::eval-core
                  (castam::make-core-pi-group
                   :binders (list (funcall make-nat-binder "n"))
                   :result meta-b)
                  nil env))
           (right (castam::eval-core
                   (castam::make-core-pi-group
                    :binders (list (funcall make-nat-binder "n"))
                    :result (castam::make-core-pi-group
                             :binders (list (funcall make-nat-binder "m"))
                             :result (funcall make-vect-core 1)))
                   nil env)))
      (is (equal '(nil :meta-scope-violation)
                 (multiple-value-list
                  (castam::unify-elab-values
                   state left right (castam::empty-kernel-context) 0 nil))))
      (is (eq :unsolved (castam::meta-cell-status meta-cell))))
    ;; (n: Nat) -> ?B vs (n: Nat) -> ((m: Nat) -> Vect(m, Int))
    (let* ((state (castam::make-elaboration-state
                   :module-name "t" :global-env env))
           (meta-b (castam::fresh-elab-meta
                    state type0-sem (castam::empty-kernel-context)
                    nil :scope-inner-only))
           (meta-cell (castam::core-meta-cell meta-b))
           (left (castam::eval-core
                  (castam::make-core-pi-group
                   :binders (list (funcall make-nat-binder "n"))
                   :result meta-b)
                  nil env))
           (right (castam::eval-core
                   (castam::make-core-pi-group
                    :binders (list (funcall make-nat-binder "n"))
                    :result (castam::make-core-pi-group
                             :binders (list (funcall make-nat-binder "m"))
                             :result (funcall make-vect-core 0)))
                   nil env)))
      (is (eq t (castam::unify-elab-values
                 state left right (castam::empty-kernel-context) 0 nil)))
      (is (eq :solved (castam::meta-cell-status meta-cell))))))

(test elaborate-read-slice-escape-rejected-by-meta-scope-violation
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "/tmp/castam-read-slice-escape-~D-~D"
                        (get-universal-time)
                        (sb-posix:getpid))))
         (main-path (merge-pathnames "main.ctm" root)))
    (ensure-directories-exist main-path)
    (unwind-protect
         (progn
           (with-open-file (out main-path
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :external-format :utf-8)
             (write-string
              "MA = import(\"std:mut-array\")
escape: () -> Int = () =>
  let a = MA.new(3, 0) in
  let out = MA.withReadView(a, (_, view) => view) in
  let _ = MA.dispose(out.array) in
  0
"
              out))
           (let ((result (castam:check-project root :module "main")))
             (is (castam::diagnostic-p result))
             (is (eq :type-mismatch (castam::diagnostic-code result)))
             (is (eq :meta-scope-violation
                     (getf (castam::diagnostic-details result) :reason)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(test elaborate-mut-slice-escape-rejected-by-meta-scope-violation
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "/tmp/castam-mut-slice-escape-~D-~D"
                        (get-universal-time)
                        (sb-posix:getpid))))
         (main-path (merge-pathnames "main.ctm" root)))
    (ensure-directories-exist main-path)
    (unwind-protect
         (progn
           (with-open-file (out main-path
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :external-format :utf-8)
             (write-string
              "MA = import(\"std:mut-array\")
Par = import(\"std:par\")
escape: affine IO -> affine IO = io0 =>
  let a = MA.new(4, 0) in
  let r = Par.split(
    2,
    2,
    a,
    (_, s1) => { result = s1, slice = s1 },
    (_, s2) => { result = 0, slice = s2 },
    io0
  ) in
  let _ = MA.dispose(r.array) in
  r.io
"
              out))
           (let ((result (castam:check-project root :module "main")))
             (is (castam::diagnostic-p result))
             (is (eq :type-mismatch (castam::diagnostic-code result)))
             (is (eq :meta-scope-violation
                     (getf (castam::diagnostic-details result) :reason)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
