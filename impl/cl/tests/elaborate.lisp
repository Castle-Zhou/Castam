(in-package #:castam-tests)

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

(defun elab-ok (source &key (module-name "main"))
  (let ((result (elab-source source :module-name module-name)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    (is (castam::checked-program-p result))
    (let ((rechecked
            (castam::check-core-program
             (castam::standard-core-environment)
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
      ((castam::core-if-p term)
       (or (core-contains-form-p (castam::core-if-condition term) predicate)
           (core-contains-form-p (castam::core-if-then term) predicate)
           (core-contains-form-p (castam::core-if-else term) predicate)))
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
      (is (eq :erased (castam::core-binder-relevance (first binders))))
      (is (eq :runtime (castam::core-binder-relevance (second binders))))))
  (let ((program (elab-ok "dep: { A: Type, x: A } = { A = Int, x = 42 }")))
    (let* ((definition (elab-definition program "main:dep"))
           (record-term (castam::core-definition-signature definition))
           (fields (castam::core-record-type-fields record-term)))
      (is (= 2 (length fields)))
      (is (eq :erased (castam::core-field-relevance (first fields))))
      (is (not (null (elab-definition program "main:dep")))))))

(test elaborate-explicit-erase-parameters
  (let* ((program (elab-ok "f: (n: erase Int) -> Int = (n: erase Int) => 7"))
         (definition (elab-definition program "main:f"))
         (signature (castam::core-definition-signature definition))
         (sig-binder (first (castam::core-pi-group-binders signature)))
         (lam-binder (first
                      (castam::core-lam-group-binders
                       (castam::core-definition-body definition)))))
    (is (eq :erased (castam::core-binder-relevance sig-binder)))
    (is (eq :erased (castam::core-binder-relevance lam-binder)))))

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
      (is (core-contains-form-p body #'castam::core-if-p))))
  (let ((program
          (elab-ok "main: Bool -> Bool = a => a || False")))
    (let ((body (castam::core-lam-group-body
                 (castam::core-definition-body
                  (elab-definition program "main:main")))))
      (is (core-contains-form-p body #'castam::core-if-p))))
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
  (is (eq :duplicate-binding
          (elab-code "main: Int = let @ = { x = 1, x = 2 } in x")))
  (is (eq :missing-definition
          (elab-code "answer: Int")))
  (is (eq :cannot-infer-lambda
          (elab-code "f = x => x")))
  (is (eq :unknown-name
          (elab-code "x: Int = y
y: Int = 1"))))

(test elaborate-unsupported-surface-forms
  (is (eq :unsupported-choice
          (elab-code "x = choice { A }")))
  (is (eq :unsupported-newtype
          (elab-code "x = newtype Int")))
  (is (eq :unsupported-interface
          (elab-code "x = interface (A: Type) => {}")))
  (is (eq :unsupported-impl
          (elab-code "x = impl {}")))
  (is (eq :unsupported-mutual
          (elab-code "x = mutual {}")))
  (is (eq :unsupported-section
          (elab-code "x = `_`")))
  (is (eq :unsupported-implicit-parameter
          (elab-code "f = <A>(x) => x")))
  (is (eq :unsupported-constraint
          (elab-code "f: <A: Type | Eq(A)>(A) -> A")))
  (is (eq :unsupported-array
          (elab-code "x = [1, 2]")))
  (is (eq :unsupported-module
          (elab-code "x = import(\"m\")")))
  (is (eq :unsupported-module
          (elab-code "export 1")))
  (is (eq :unsupported-recursive-definition
          (elab-code "x <- 1")))
  (is (eq :unsupported-total
          (elab-code "f: total (Int -> Int)")))
  (is (eq :unsupported-pattern
          (elab-code "f: Int -> Int = (@Some(x)) => x")))
  (is (eq :unsupported-pattern
          (elab-code "f: Int -> Int = _ => 1")))
  (is (eq :unsupported-pattern
          (elab-code "@Some(x) = value")))
  (is (eq :unsupported-where
          (elab-code "x: Int = 1 where { y = 2 }")))
  (is (eq :unsupported-hole
          (elab-code "x: Int = ?")))
  (is (eq :unsupported-impossible
          (elab-code "x: Int = impossible")))
  (is (eq :unsupported-operator
          (elab-code "x: Int = 1 + 2")))
  (is (eq :unsupported-operator
          (elab-code "b: Bool = 1 == 1")))
  (is (eq :unsupported-operator
          (elab-code "x: Int = 1 |> f")))
  (is (eq :unsupported-multiplicity
          (elab-code "f: (x: linear Int) -> Int = x => 1")))
  (is (eq :unsupported-field-reference
          (elab-code "v: { x: Int, y: Int } = { x = 1, y = x }")))
  (is (eq :unsupported-namespace
          (elab-code "PIN { empty: Int = 1 }"))))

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
