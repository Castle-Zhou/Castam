(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun rt-bool (value)
  (castam::oracle-boolean-constructor value))

(defun erased-definition-of (program id)
  (find id
        (castam::erased-program-definitions program)
        :key #'castam::erased-definition-id
        :test #'string=))

(defun erased-body (program id)
  (let ((definition (erased-definition-of program id)))
    (unless definition
      (error "missing erased definition ~S" id))
    (castam::erased-definition-body definition)))

(defun erased-error-code (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (castam::erasure-error (condition)
      (castam::erasure-error-code condition))))

(test erase-program-drops-type-level-definitions
  (let* ((checked (elab-ok "pairType = { answer: Int, label: String }
main: () -> Int = () => 7"))
         (erased (castam::erase-program checked)))
    (is (castam::erased-program-p erased))
    (is (null (erased-definition-of erased "main:pairType")))
    (is (not (null (erased-definition-of erased "main:main"))))))

(test erase-parameters-and-argument-order
  (let* ((checked
           (elab-ok "f: (n: erase Int, x: Int) -> Int =
  (n: erase Int, x: Int) => x
use: Int = f(3, 4)"))
         (erased (castam::erase-program checked))
         (f-body (erased-body erased "main:f"))
         (use-body (erased-body erased "main:use"))
         (binders (castam::erased-lam-params f-body))
         (arguments (castam::erased-app-arguments use-body)))
    (is (castam::erased-lam-p f-body))
    (is (= 1 (length binders)))
    (is (equal "x" (first binders)))
    (is (castam::erased-var-p
         (castam::erased-lam-body f-body)))
    (is (= 0 (castam::erased-var-index
              (castam::erased-lam-body f-body))))
    (is (castam::erased-app-p use-body))
    (is (= 1 (length arguments)))
    (is (castam::erased-literal-p (first arguments)))
    (is (= 4 (castam::erased-literal-value (first arguments))))))

(test erase-normal-unused-parameters-stay
  (let* ((checked
           (elab-ok "ignore: (x: Int) -> Int = (x: Int) => 7
use: Int = ignore(9)"))
         (erased (castam::erase-program checked))
         (ignore-body (erased-body erased "main:ignore"))
         (use-body (erased-body erased "main:use")))
    (is (= 1 (length (castam::erased-lam-params ignore-body))))
    (is (equal "x" (first (castam::erased-lam-params ignore-body))))
    (is (= 1 (length (castam::erased-app-arguments use-body))))
    (is (= 9 (castam::erased-literal-value
              (first (castam::erased-app-arguments use-body)))))))

(test erase-type-parameters
  (let* ((checked
           (elab-ok "idDep: (A: Type, x: A) -> A = (A, x) => x
use: Int = idDep(Int, 42)"))
         (erased (castam::erase-program checked))
         (id-body (erased-body erased "main:idDep"))
         (use-body (erased-body erased "main:use")))
    (is (= 1 (length (castam::erased-lam-params id-body))))
    (is (equal "x" (first (castam::erased-lam-params id-body))))
    (is (castam::erased-var-p (castam::erased-lam-body id-body)))
    (is (= 0 (castam::erased-var-index
              (castam::erased-lam-body id-body))))
    (is (= 1 (length (castam::erased-app-arguments use-body))))
    (is (= 42 (castam::erased-literal-value
              (first (castam::erased-app-arguments use-body)))))))

(test erase-record-slots-and-projections
  (let* ((checked
           (elab-ok "recType = { hidden: erase Int, keep: String, tag: Bool }
makeRec: () -> recType = () =>
  { hidden = 1, keep = \"ok\", tag = True }
keepOf: recType -> String = r => r.keep
tagOf: recType -> Bool = r => r.tag
u: Unit = {}"))
         (erased (castam::erase-program checked))
         (make-body (erased-body erased "main:makeRec"))
         (keep-body (castam::erased-lam-body
                     (erased-body erased "main:keepOf")))
         (tag-body (castam::erased-lam-body
                    (erased-body erased "main:tagOf")))
         (u-body (erased-body erased "main:u"))
         (lam (castam::erased-lam-body make-body)))
    (is (castam::erased-let-p lam))
    (is (equal "keep" (castam::erased-let-binder lam)))
    (is (equal "ok"
               (castam::erased-literal-value
                (castam::erased-let-value lam))))
    (let* ((tag-let (castam::erased-let-body lam))
           (record (castam::erased-let-body tag-let))
           (entries (castam::erased-record-value-entries record)))
      (is (castam::erased-let-p tag-let))
      (is (equal "tag" (castam::erased-let-binder tag-let)))
      (let ((tag-value (castam::erased-let-value tag-let)))
        (is (castam::erased-constructor-p tag-value))
        (is (equal "True" (castam::erased-constructor-name tag-value)))
        (is (equal "std:True"
                   (castam::erased-constructor-unique-id tag-value))))
      (is (castam::erased-record-value-p record))
      (is (= 2 (length entries)))
      (is (= 1 (castam::erased-var-index (first entries))))
      (is (= 0 (castam::erased-var-index (second entries)))))
    (is (castam::erased-projection-p keep-body))
    (is (= 0 (castam::erased-projection-slot keep-body)))
    (is (equal "keep" (castam::erased-projection-key keep-body)))
    (is (= 1 (castam::erased-projection-slot tag-body)))
    (is (equal "tag" (castam::erased-projection-key tag-body)))
    (is (castam::erased-record-value-p u-body))
    (is (null (castam::erased-record-value-entries u-body)))))

(test erase-dependent-record-field-type-parameter
  (let* ((checked
           (elab-ok "dep: { A: Type, x: A } = { A = Int, x = 42 }"))
         (erased (castam::erase-program checked))
         (body (erased-body erased "main:dep"))
         (record (castam::erased-let-body body))
         (entries (castam::erased-record-value-entries record)))
    (is (castam::erased-let-p body))
    (is (= 42 (castam::erased-literal-value
               (castam::erased-let-value body))))
    (is (castam::erased-record-value-p record))
    (is (= 1 (length entries)))
    (is (= 0 (castam::erased-var-index (first entries))))))

(test erase-preserves-if-and-literals
  (let* ((checked
           (elab-ok "choose: Bool -> Int = b => if b then 1 else 2"))
         (erased (castam::erase-program checked))
         (body (erased-body erased "main:choose"))
         (conditional (castam::erased-lam-body body))
         (alternatives (castam::erased-case-alternatives conditional)))
    (is (castam::erased-case-p conditional))
    (is (= 2 (length alternatives)))
    (let ((true-branch (first alternatives))
          (false-branch (second alternatives)))
      (is (equal "True"
                 (castam::erased-case-alternative-constructor-name
                  true-branch)))
      (is (equal "std:True"
                 (castam::erased-case-alternative-tag true-branch)))
      (is (= 1
             (castam::erased-literal-value
              (castam::erased-case-alternative-body true-branch))))
      (is (equal "False"
                 (castam::erased-case-alternative-constructor-name
                  false-branch)))
      (is (equal "std:False"
                 (castam::erased-case-alternative-tag false-branch)))
      (is (= 2
             (castam::erased-literal-value
              (castam::erased-case-alternative-body false-branch)))))))

(test erase-marks-unused-affine-bindings-for-release
  (let* ((checked
           (elab-ok "f: (x: affine Int) -> Int = x => 1
g: (x: affine Int) -> affine Int = x => let y = x in 1
h: (x: affine Int) -> affine Int = x => x"))
         (erased (castam::erase-program checked))
         (f-lam (erased-body erased "main:f"))
         (g-lam (erased-body erased "main:g"))
         (h-lam (erased-body erased "main:h")))
    (let ((release (castam::erased-lam-body f-lam)))
      (is (castam::erased-release-p release))
      (is (= 0 (castam::erased-release-index release)))
      (is (castam::erased-literal-p (castam::erased-release-body release))))
    (let* ((outer (castam::erased-lam-body g-lam))
           (inner (castam::erased-let-body outer)))
      (is (castam::erased-let-p outer))
      (is (not (castam::erased-let-release-p outer)))
      (is (castam::erased-let-p inner))
      (is (equal "y" (castam::erased-let-binder inner)))
      (is (castam::erased-let-release-p inner)))
    (is (castam::erased-var-p (castam::erased-lam-body h-lam)))))

(test erase-rejects-projection-of-erased-field
  (let* ((env (kt-env))
         (int (kt-global "std:Int"))
         (record-type
           (kt-record-type
            (list (kt-field "hidden" int :multiplicity :erased)
                  (kt-field "keep" int))))
         (signature
           (kt-pi (list (kt-binder "r" record-type)) int))
         (body
           (kt-lam (list (kt-binder "r" record-type))
                   (castam::make-core-projection
                    :object (kt-var 0) :key "hidden")))
         (definition
           (castam::make-core-definition
            :id "m:bad" :kind :function
            :signature signature :body body
            :total-p t :pure-p t))
         (program
           (castam::make-checked-program
            :definitions (list definition)
            :global-env env
            :runtime-definitions (list definition)))
         (code
           (handler-case
               (progn (castam::erase-program program) nil)
             (castam::erasure-error (condition)
               (castam::erasure-error-code condition)))))
    (is (eq :erased-field-projection code))))

(test runtime-values-are-explicit-data
  (let* ((int (castam::make-rt-integer :value 42))
         (float (castam::make-rt-float :value 1.5))
         (string (castam::make-rt-string :value "yes"))
         (boolean (rt-bool t))
         (record (castam::make-rt-record :slots (list int string)))
         (body (castam::make-erased-literal :kind :integer :value 1))
         (closure (castam::make-rt-closure
                   :params (list "x")
                   :body body
                   :env (list int))))
    (is (castam::rt-integer-p int))
    (is (castam::rt-float-p float))
    (is (castam::rt-string-p string))
    (is (castam::rt-constructor-p boolean))
    (is (castam::rt-record-p record))
    (is (= 2 (length (castam::rt-record-slots record))))
    (is (castam::rt-closure-p closure))
    (is (not (functionp closure)))
    (is (equal '("x") (castam::rt-closure-params closure)))
    (is (eq body (castam::rt-closure-body closure)))
    (is (= 1 (length (castam::rt-closure-env closure))))))

(defun rt-program (&rest definitions)
  (castam::make-erased-program :definitions definitions))

(defun rt-def (id body)
  (castam::make-erased-definition :id id :body body))

(defun rt-lit (kind value)
  (castam::make-erased-literal :kind kind :value value))

(defun rt-var (index)
  (castam::make-erased-var :index index))

(defun rt-global (id)
  (castam::make-erased-global :id id))

(defun rt-lam (params body)
  (castam::make-erased-lam :params params :body body))

(defun rt-app (function arguments)
  (castam::make-erased-app :function function :arguments arguments))

(defun rt-record (entries)
  (castam::make-erased-record-value :entries entries))

(defun rt-projection (object slot &optional key)
  (castam::make-erased-projection
   :object object :slot slot :key (or key "f")))

(defun rt-bool-term (value)
  (castam::make-erased-constructor
   :tag (if value "std:True" "std:False")
   :name (if value "True" "False")
   :unique-id (if value "std:True" "std:False")
   :arguments nil))

(defun rt-bool-case (condition then else)
  (castam::make-erased-case
   :scrutinee condition
   :alternatives
   (list
    (castam::make-erased-case-alternative
     :tag "std:True"
     :constructor-name "True"
     :constructor-unique-id "std:True"
     :binders nil
     :body then)
    (castam::make-erased-case-alternative
     :tag "std:False"
     :constructor-name "False"
     :constructor-unique-id "std:False"
     :binders nil
     :body else))))

(defun runtime-error-code* (thunk)
  (handler-case
      (progn (funcall thunk) nil)
    (castam::runtime-error (condition)
      (castam::runtime-error-code condition))))

(test runtime-boolean-values-use-constructors
  (let* ((program (rt-program))
         (true-value (castam::eval-erased-term (rt-bool-term t) program))
         (false-value (castam::eval-erased-term (rt-bool-term nil) program))
         (wrapped (castam::foreign-descriptor-wrap-result t "bool"))
         (coerced (castam::foreign-descriptor-coerce-argument
                   true-value "bool" nil)))
    (is (castam::rt-constructor-p true-value))
    (is (equal "std:True" (castam::rt-constructor-unique-id true-value)))
    (is (castam::rt-constructor-p false-value))
    (is (equal "std:False" (castam::rt-constructor-unique-id false-value)))
    (is (eq t (castam::oracle-condition-boolean true-value)))
    (is (eq nil (castam::oracle-condition-boolean false-value)))
    (is (castam::rt-constructor-p wrapped))
    (is (equal "std:True" (castam::rt-constructor-unique-id wrapped)))
    (is (castam::rt-constructor-p coerced))
    (is (eq t (castam::foreign-coerced-raw-value coerced)))))

(test runtime-oracle-formats-primitive-values-and-conditions
  (is (equal "42"
             (castam::oracle-format-value
              (castam::make-rt-integer :value 42))))
  (is (equal "1.5"
             (castam::oracle-format-value
              (castam::make-rt-float :value 1.5))))
  (is (equal "\"yes\""
             (castam::oracle-format-value
              (castam::make-rt-string :value "yes"))))
  (is (equal "True"
             (castam::oracle-format-value
              (rt-bool t))))
  (is (equal "False"
             (castam::oracle-format-value
              (rt-bool nil))))
  (is (equal "{}"
             (castam::oracle-format-value
              (castam::make-rt-record :slots nil))))
  (is (equal "{1, \"x\"}"
             (castam::oracle-format-value
              (castam::make-rt-record
               :slots (list (castam::make-rt-integer :value 1)
                            (castam::make-rt-string :value "x"))))))
  (is (eq t (castam::oracle-condition-boolean
             (rt-bool t))))
  (is (eq nil (castam::oracle-condition-boolean
               (rt-bool nil))))
  (is (eq :not-a-boolean
          (runtime-error-code*
           (lambda ()
             (castam::oracle-condition-boolean
              (castam::make-rt-integer :value 1))))))
  (is (castam::oracle-primitive-equal
       (castam::make-rt-string :value "a")
       (castam::make-rt-string :value "a")))
  (is (not (castam::oracle-primitive-equal
            (castam::make-rt-integer :value 1)
            (castam::make-rt-integer :value 2)))))

(test runtime-evaluates-closures-and-lexical-scope
  (let* ((program
           (rt-program
            (rt-def
             "m:maker"
             (rt-lam (list "x")
                     (rt-lam (list "y")
                             (rt-var 1))))))
         (value
           (castam::eval-erased-term
            (rt-app (rt-app (rt-global "m:maker")
                            (list (rt-lit :integer 10)))
                    (list (rt-lit :integer 20)))
            program)))
    (is (castam::rt-integer-p value))
    (is (= 10 (castam::rt-integer-value value))))
  (let* ((program
           (rt-program
            (rt-def
             "m:shadow"
             (rt-lam (list "x")
                     (rt-lam (list "x")
                             (rt-var 0))))))
         (value
           (castam::eval-erased-term
            (rt-app (rt-app (rt-global "m:shadow")
                            (list (rt-lit :integer 10)))
                    (list (rt-lit :integer 20)))
            program)))
    (is (= 20 (castam::rt-integer-value value))))
  (let* ((program
           (rt-program
            (rt-def "m:make"
                    (rt-lam (list "x")
                            (rt-lam (list "y")
                                    (rt-var 1))))))
         (closure
           (castam::eval-erased-term
            (rt-app (rt-global "m:make")
                    (list (rt-lit :integer 9)))
            program)))
    (is (castam::rt-closure-p closure))
    (is (not (functionp closure)))
    (is (equal '("y") (castam::rt-closure-params closure)))
    (is (castam::erased-var-p (castam::rt-closure-body closure)))
    (is (= 1 (length (castam::rt-closure-env closure))))
    (is (= 9 (castam::rt-integer-value
              (first (castam::rt-closure-env closure)))))))


(defun rt-error-code (term &optional program)
  (handler-case
      (progn
        (castam::eval-erased-term term (or program (rt-program)))
        nil)
    (castam::runtime-error (condition)
      (castam::runtime-error-code condition))))

(test runtime-strict-argument-and-record-order
  (let* ((bad-missing (rt-projection (rt-record nil) 0 "x"))
         (bad-call (rt-app (rt-lit :integer 1) nil))
         (ignoring (rt-lam (list "a") (rt-lit :integer 7)))
         (pair-fn (rt-lam (list "a" "b") (rt-lit :integer 7)))
         (program (rt-program)))
    (is (eq :missing-field
            (rt-error-code
             (rt-app ignoring (list bad-missing))
             program)))
    (is (eq :not-a-function
            (rt-error-code
             (rt-app pair-fn (list bad-call bad-missing))
             program)))
    (is (eq :missing-field
            (rt-error-code
             (rt-app pair-fn (list bad-missing bad-call))
             program)))
    (is (eq :not-a-function
            (rt-error-code
             (rt-record (list bad-call bad-missing))
             program)))
    (is (eq :missing-field
            (rt-error-code
             (rt-record (list bad-missing bad-call))
             program)))))

(test runtime-case-only-evaluates-selected-branch-and-short-circuits
  (let ((bad (rt-projection (rt-record nil) 0 "x"))
        (program (rt-program)))
    (is (= 42
           (castam::rt-integer-value
            (castam::eval-erased-term
             (rt-bool-case (rt-bool-term t)
                           (rt-lit :integer 42)
                           bad)
             program))))
    (is (= 7
           (castam::rt-integer-value
            (castam::eval-erased-term
             (rt-bool-case (rt-bool-term nil)
                           bad
                           (rt-lit :integer 7))
             program))))
    (is (eq nil
            (castam::oracle-condition-boolean
             (castam::eval-erased-term
              (rt-bool-case (rt-bool-term nil)
                            bad
                            (rt-bool-term nil))
              program))))
    (is (eq t
            (castam::oracle-condition-boolean
             (castam::eval-erased-term
              (rt-bool-case (rt-bool-term t)
                            (rt-bool-term t)
                            bad)
              program))))
    (is (eq :pattern-match-failure
            (rt-error-code
             (rt-bool-case (rt-lit :integer 1)
                           (rt-lit :integer 1)
                           (rt-lit :integer 2))
             program)))))

(test runtime-let-projection-and-structured-errors
  (let ((program (rt-program))
        (bad (rt-projection (rt-record nil) 0 "x")))
    (is (= 5
           (castam::rt-integer-value
            (castam::eval-erased-term
             (castam::make-erased-let
              :binder "x"
              :value (rt-lit :integer 5)
              :body (rt-var 0))
             program))))
    (is (eq :missing-field
            (rt-error-code
             (castam::make-erased-let
              :binder "x"
              :value bad
              :body (rt-lit :integer 1))
             program)))
    (is (eq :not-a-record
            (rt-error-code
             (rt-projection (rt-lit :integer 1) 0)
             program)))
    (is (eq :missing-field
            (rt-error-code
             (rt-projection (rt-record (list (rt-lit :integer 1))) 3)
             program)))
    (is (eq :not-a-function
            (rt-error-code
             (rt-app (rt-lit :integer 1) nil)
             program)))
    (is (eq :arity-mismatch
            (rt-error-code
             (rt-app (rt-lam (list "x") (rt-var 0)) nil)
             program)))
    (is (eq :arity-mismatch
            (rt-error-code
             (rt-app (rt-lam (list "x") (rt-var 0))
                     (list (rt-lit :integer 1)
                           (rt-lit :integer 2)))
             program)))
    (is (eq :unknown-global
            (rt-error-code
             (rt-global "missing")
             program)))))

(test runtime-tail-calls-reuse-continuation
  (let* ((count 12000)
         (definitions nil))
    (loop for index from (1- count) downto 0
          do (push
              (rt-def (format nil "t:~D" index)
                      (rt-lam
                       (list)
                       (if (= index (1- count))
                           (rt-lit :integer 99)
                           (rt-app
                            (rt-global (format nil "t:~D" (1+ index)))
                            nil))))
              definitions))
    (let ((value
            (castam::eval-erased-term
             (rt-app (rt-global "t:0") nil)
             (castam::make-erased-program :definitions definitions))))
      (is (= 99 (castam::rt-integer-value value))))))

(test runtime-evaluates-erased-surface-program
  (let* ((checked
           (elab-ok "pairType = { answer: Int, label: String }
makePair: (Int, String) -> pairType =
  (answer, label) => { answer = answer, label = label }
answerOf: pairType -> Int = p => p.answer
pick: Bool -> String = flag =>
  if flag then makePair(42, \"yes\").label else \"no\"
main: () -> String = () => pick(True)"))
         (erased (castam::erase-program checked))
         (program
           (castam::make-erased-program
            :definitions
            (list
             (castam::make-erased-definition
              :id "main:makePair"
              :body (erased-body erased "main:makePair"))
             (castam::make-erased-definition
              :id "main:answerOf"
              :body (erased-body erased "main:answerOf"))
             (castam::make-erased-definition
              :id "main:pick"
              :body (erased-body erased "main:pick"))
             (castam::make-erased-definition
              :id "main:main"
              :body (erased-body erased "main:main")))))
         (value
           (castam::eval-erased-term
            (rt-app (rt-global "main:main") nil)
            program)))
    (is (castam::rt-string-p value))
    (is (equal "yes" (castam::rt-string-value value)))))


(defun erased-only-term-p (term)
  (cond
    ((castam::erased-var-p term) t)
    ((castam::erased-global-p term) t)
    ((castam::erased-literal-p term) t)
    ((castam::erased-lam-p term)
     (erased-only-term-p (castam::erased-lam-body term)))
    ((castam::erased-app-p term)
     (and (erased-only-term-p (castam::erased-app-function term))
          (every #'erased-only-term-p
                 (castam::erased-app-arguments term))))
    ((castam::erased-record-value-p term)
     (every #'erased-only-term-p
            (castam::erased-record-value-entries term)))
    ((castam::erased-projection-p term)
     (erased-only-term-p (castam::erased-projection-object term)))
    ((castam::erased-wf-rec-p term)
     (and (erased-only-term-p (castam::erased-wf-rec-step term))
          (every #'erased-only-term-p
                 (castam::erased-wf-rec-indices term))))
    ((castam::erased-let-p term)
     (and (erased-only-term-p (castam::erased-let-value term))
          (erased-only-term-p (castam::erased-let-body term))))
    ((castam::erased-release-p term)
     (erased-only-term-p (castam::erased-release-body term)))
    ((castam::erased-constructor-p term)
     (every #'erased-only-term-p
            (castam::erased-constructor-arguments term)))
    ((castam::erased-case-p term)
     (and (erased-only-term-p (castam::erased-case-scrutinee term))
          (every (lambda (alternative)
                   (erased-only-term-p
                    (castam::erased-case-alternative-body alternative)))
                 (castam::erased-case-alternatives term))))
    ((castam::erased-rec-group-p term)
     (every (lambda (entry)
              (erased-only-term-p (castam::erased-rec-entry-body entry)))
            (castam::erased-rec-group-entries term)))
    (t nil)))

(test erase-output-contains-only-erased-terms
  (let* ((checked
           (elab-ok "pairType = { answer: Int, label: String }
makePair: (Int, String) -> pairType =
  (answer, label) => { answer = answer, label = label }
answerOf: pairType -> Int = p => p.answer
pick: Bool -> String = flag =>
  if flag then makePair(42, \"yes\").label else \"no\"
main: () -> String = () => pick(True)"))
         (erased (castam::erase-program checked)))
    (dolist (definition (castam::erased-program-definitions erased))
      (is (erased-only-term-p
           (castam::erased-definition-body definition))))))

(test erase-constructor-tags-are-stable-and-single-constructor-tagless
  (let* ((checked
           (elab-ok "A = choice { X, Y(Int) }
B = choice { Y(Int), X }
a: A = Y(3)
b: B = Y(4)
x: A = X
Wrap = choice { W(Int) }
w: Wrap = W(5)
Unique = newtype choice { newtype U(Int) }
u: Unique = U(6)"))
         (erased (castam::erase-program checked))
         (a-body (erased-body erased "main:a"))
         (b-body (erased-body erased "main:b"))
         (x-body (erased-body erased "main:x"))
         (w-body (erased-body erased "main:w"))
         (u-body (erased-body erased "main:u")))
    (is (castam::erased-constructor-p a-body))
    (is (castam::erased-constructor-p b-body))
    (is (equal (castam::erased-constructor-tag a-body)
               (castam::erased-constructor-tag b-body)))
    (is (integerp (castam::erased-constructor-tag a-body)))
    (is (not (equal (castam::erased-constructor-tag a-body)
                    (castam::erased-constructor-tag x-body))))
    (is (null (castam::erased-constructor-tag w-body)))
    (is (stringp (castam::erased-constructor-tag u-body)))))

(test runtime-constructor-format-and-boolean-condition
  (let ((constructor (castam::make-rt-constructor
                      :tag 0 :name "Some"
                      :slots (list (castam::make-rt-integer :value 42)))))
    (is (equal "Some(42)" (castam::oracle-format-value constructor))))
  (let ((true-value (castam::make-rt-constructor
                     :tag "std:True" :name "True"
                     :unique-id "std:True" :slots nil)))
    (is (eq t (castam::oracle-condition-boolean true-value)))
    (is (equal "True" (castam::oracle-format-value true-value)))))

(test erase-constructor-proof-tail-zero-overhead
  (let* ((source "Parity: Nat -> Type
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

main: () -> Nat = () => halfOf(10)")
         (checked (elab-ok source))
         (erased (castam::erase-program checked))
         (half-body (erased-body erased "main:halfOf"))
         (parity-body (erased-body erased "main:parity")))
    ;; halfOf case alternatives bind only 1 runtime slot (h), proof binder is erased
    (is (castam::erased-lam-p half-body))
    (let ((case-node (castam::erased-lam-body half-body)))
      (is (castam::erased-case-p case-node))
      (dolist (alt (castam::erased-case-alternatives case-node))
        (is (= 1 (length (castam::erased-case-alternative-binders alt))))))
    ;; All Even/Odd runtime constructors inside parity carry only 1 argument (no proof arg)
    (labels ((check-ctor-arity (term)
               (typecase term
                 (castam::erased-constructor
                  (when (member (castam::erased-constructor-name term)
                                '("Even" "Odd") :test #'string=)
                    (is (= 1 (length (castam::erased-constructor-arguments term)))))
                  (dolist (a (castam::erased-constructor-arguments term))
                    (check-ctor-arity a)))
                 (castam::erased-lam
                  (check-ctor-arity (castam::erased-lam-body term)))
                 (castam::erased-let
                  (check-ctor-arity (castam::erased-let-value term))
                  (check-ctor-arity (castam::erased-let-body term)))
                 (castam::erased-case
                  (check-ctor-arity (castam::erased-case-scrutinee term))
                  (dolist (alt (castam::erased-case-alternatives term))
                    (check-ctor-arity (castam::erased-case-alternative-body alt))))
                 (castam::erased-app
                  (check-ctor-arity (castam::erased-app-function term))
                  (dolist (a (castam::erased-app-arguments term))
                    (check-ctor-arity a)))
                 (t nil))))
      (check-ctor-arity parity-body))
    ;; Runtime evaluation of main() produces 5
    (let ((result (castam:run-source source)))
      (is (equal "5" (castam::oracle-format-value result))))))

(test erase-wf-termination-proof-block-zero-overhead
  (let* ((source "ack: total ((Nat, Nat) -> Nat)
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

main: () -> Nat = () => ack(2, 2)")
         (checked (elab-ok source))
         (erased (castam::erase-program checked))
         (ack-body (erased-body erased "main:ack")))
    ;; ack lowers to multi-arg erased-wf-rec with 2 runtime indices and no proof lets
    (is (castam::erased-lam-p ack-body))
    (is (= 2 (length (castam::erased-lam-params ack-body))))
    (let ((wf-node (castam::erased-lam-body ack-body)))
      (is (castam::erased-wf-rec-p wf-node))
      (is (= 2 (length (castam::erased-wf-rec-indices wf-node))))
      ;; No erased global references to lexLeft/lexRight/wfLexNat remain at runtime
      (labels ((no-proof-globals (term)
                 (typecase term
                   (castam::erased-global
                    (is (not (member (castam::erased-global-id term)
                                     '("std:lexLeft" "std:lexRight" "std:wfLexNat")
                                     :test #'string=))))
                   (castam::erased-lam
                    (no-proof-globals (castam::erased-lam-body term)))
                   (castam::erased-wf-rec
                    (no-proof-globals (castam::erased-wf-rec-step term))
                    (dolist (idx (castam::erased-wf-rec-indices term))
                      (no-proof-globals idx)))
                   (castam::erased-let
                    (no-proof-globals (castam::erased-let-value term))
                    (no-proof-globals (castam::erased-let-body term)))
                   (castam::erased-case
                    (no-proof-globals (castam::erased-case-scrutinee term))
                    (dolist (alt (castam::erased-case-alternatives term))
                      (no-proof-globals (castam::erased-case-alternative-body alt))))
                   (castam::erased-app
                    (no-proof-globals (castam::erased-app-function term))
                    (dolist (a (castam::erased-app-arguments term))
                      (no-proof-globals a)))
                   (castam::erased-constructor
                    (dolist (a (castam::erased-constructor-arguments term))
                      (no-proof-globals a)))
                   (t nil))))
        (no-proof-globals ack-body)))
    (let ((result (castam:run-source source)))
      (is (equal "7" (castam::oracle-format-value result))))))

(test erase-program-caches-prelude-definitions
  (let* ((checked1 (elab-ok "main: () -> Int = () => 1"))
         (checked2 (elab-ok "main: () -> Int = () => 2"))
         (erased1 (castam::erase-program checked1))
         (erased2 (castam::erase-program checked2))
         (std-def-1
           (find-if (lambda (def)
                      (castam::module-prefix-p
                       (castam::erased-definition-id def) "std"))
                    (castam::erased-program-definitions erased1)))
         (std-def-2
           (when std-def-1
             (erased-definition-of
              erased2 (castam::erased-definition-id std-def-1)))))
    (is (not (null std-def-1)))
    (is (eq std-def-1 std-def-2))
    (is (not (eq (erased-definition-of erased1 "main:main")
                 (erased-definition-of erased2 "main:main"))))
    (let ((castam::*prelude-snapshot-cache* nil))
      (let* ((isolated-checked (elab-ok "main: () -> Int = () => 3"))
             (isolated-erased (castam::erase-program isolated-checked))
             (isolated-std-def
               (erased-definition-of
                isolated-erased (castam::erased-definition-id std-def-1))))
        (is (not (null isolated-std-def)))
        (is (not (eq std-def-1 isolated-std-def)))))
    (is (equal "1"
               (castam::oracle-format-value
                (castam:run-source "main: () -> Int = () => 1"))))
    (is (equal "True"
               (castam::oracle-format-value
                (castam:run-source "main: () -> Bool = () => \"a\" != \"b\""))))))

(test erase-program-definition-cache-reuses-and-isolates
  (let* ((checked (elab-ok "helper: (x: Int) -> Int = (x: Int) => x + 1
main: () -> Int = () => helper(41)"))
         (cache-a (make-hash-table :test #'eq))
         (cache-b (make-hash-table :test #'eq))
         (erased1 (castam::erase-program checked :definition-cache cache-a))
         (erased2 (castam::erase-program checked :definition-cache cache-a))
         (erased3 (castam::erase-program checked :definition-cache cache-b))
         (helper1 (erased-definition-of erased1 "main:helper"))
         (helper2 (erased-definition-of erased2 "main:helper"))
         (helper3 (erased-definition-of erased3 "main:helper")))
    (is (not (null helper1)))
    (is (eq helper1 helper2))
    (is (not (eq helper1 helper3)))))

(defun render-diagnostic-to-string (diagnostic)
  (with-output-to-string (stream)
    (castam::write-diagnostic-report diagnostic stream)))

(test runtime-stack-trace-formatting-tco-actor-and-cross-module
  ;; 1. Basic call chain with interface method & anonymous lambda
  (let* ((diag (castam:run-source
                "divide: (Int, Int) -> Int
divide = (x, y) => x / y

compute: (Int) -> Int
compute = (n) => divide(n, 0) + 1

main: () -> Int
main = () => compute(10)"
                :module-name "app"))
         (report (render-diagnostic-to-string diag)))
    (is (castam:diagnostic-p diag))
    (is (eq :division-by-zero (castam:diagnostic-code diag)))
    (is (search "  stack trace:" report))
    (is (search "at Div(Int).div (stdlib/prelude.ctm:" report))
    (is (search "at app:divide (2:20)" report))
    (is (search "at app:compute (5:18)" report))
    (is (search "at app:main (8:14)" report))
    ;; Inner-to-outer order
    (is (< (search "at app:divide" report)
           (search "at app:compute" report)))
    (is (< (search "at app:compute" report)
           (search "at app:main" report))))

  (let* ((diag (castam:run-source
                "applyAll: (Int -> Int, Int) -> Int
applyAll = (f, x) => f(x) + 1

main: () -> Int
main = () => applyAll((v) => 10 / v, 0)"
                :module-name "lam"))
         (report (render-diagnostic-to-string diag)))
    (is (search "at <lambda in lam:main> (5:30)" report))
    (is (search "at lam:applyAll (2:22)" report)))

  ;; 2. Deep tail recursion preserves O(1) TCO with fixed ring buffer & elided count,
  ;;    and completed sibling tail calls do not leak into subsequent errors.
  (let* ((diag (castam:run-source
                "okTail: (Int) -> Int
okTail <- (n) => if n == 0 then 0 else okTail(n - 1)

boomTail: (Int) -> Int
boomTail <- (n) => if n == 0 then 1 / 0 else boomTail(n - 1)

main: () -> Int
main = () =>
  let _ = okTail(50) in
  boomTail(1000) + 1"
                :module-name "tail"))
         (report (render-diagnostic-to-string diag)))
    (is (eq :division-by-zero (castam:diagnostic-code diag)))
    (is (search "[tail call]" report))
    (is (search "earlier tail calls elided)" report))
    (is (search "at tail:main" report))
    (is (null (search "okTail" report))))

  ;; 3. Deep non-tail direct recursion folds consecutive identical frames
  (let* ((diag (castam:run-source
                "deepRec: (Int) -> Int
deepRec <- (n) => if n == 0 then 1 / 0 else 1 + deepRec(n - 1)

main: () -> Int
main = () => deepRec(50)"
                :module-name "deep"))
         (report (render-diagnostic-to-string diag)))
    (is (search "... repeated 49 times ..." report))
    (is (search "at deep:main" report)))

  ;; 4. Deep alternating non-tail recursion truncates to cap while preserving head & tail
  (let* ((diag (castam:run-source
                "@ = mutual {
  ping: (Int) -> Int
  ping <- (n) => if n == 0 then 1 / 0 else 1 + pong(n - 1)

  pong: (Int) -> Int
  pong <- (n) => if n == 0 then 1 / 0 else 1 + ping(n - 1)
}

main: () -> Int
main = () => ping(40)"
                :module-name "alt"))
         (report (render-diagnostic-to-string diag)))
    (is (search "frames omitted) ..." report))
    (is (search "at alt:ping" report))
    (is (search "at alt:pong" report))
    (is (search "at alt:main" report)))

  ;; 5. Actor boundary shows actor id, spawn site, and isolates actor stack
  (let* ((diag (castam:run-source
                "AccVal = choice { Val(Int) }

worker: (Int, Int) -> Int
worker = (s, msg) => s / msg

main: (affine OSWorld(Ready)) -> affine OSWorld(Done)
main = (w) =>
  let @{ w2 = world, io, _ = args } = os.start(w) in
  let @{ io2 = io, actor, join } = spawn<AccVal, AccVal>(Val(10), (sum, msg, aio) =>
    let @Val(x) = sum in
    let @Val(y) = msg in
    { state = Val(worker(x, y)), io = aio }, io) in
  let @{ io3 = io, res = result } = actorSend(actor, Val(0), io2) in
  res |> (
    (@Sent) =>
      let @{ io4 = io, st = state } = actorJoin(join, io3) in
      let @Val(_) = st in
      os.exit(w2, io4)
    <| (@Closed(@Val(_))) =>
      let @{ io4 = io, st = state } = actorJoin(join, io3) in
      let @Val(_) = st in
      os.exit(w2, io4)
  )"
                :module-name "act"))
         (report (render-diagnostic-to-string diag)))
    (is (eq :division-by-zero (castam:diagnostic-code diag)))
    (is (search "  in actor #1 (spawned at 9:" report))
    (is (search "at act:worker (4:22)" report))
    (is (null (search "at act:main" report))))

  ;; 6. wfRec (proof acc = wfPred) displays original function name without $wf-rec
  (let* ((diag (castam:run-source
                "boom: (Nat) -> Int
boom = (_) => 1 / 0

countdown: total (Nat -> Int)
countdown <-
  (@Z) => boom(Z)
  <| (@S(k)) => countdown(k) + 1

proof countdown = {
  acc = wfPred
}

main: () -> Int
main = () => countdown(3)"
                :module-name "wf"))
         (report (render-diagnostic-to-string diag)))
    (is (eq :division-by-zero (castam:diagnostic-code diag)))
    (is (search "at wf:boom" report))
    (is (search "at wf:countdown" report))
    (is (null (search "$wf-rec" report))))

  ;; 7. Cross-module project displays each module's actual file path
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames
                (format nil "castam-stack-trace-~D/" (get-universal-time))
                (uiop:temporary-directory)))))
    (ensure-directories-exist root)
    (unwind-protect
         (progn
           (with-open-file (out (merge-pathnames "math.ctm" root)
                                :direction :output :if-exists :supersede)
             (write-string
              "divide: (Int, Int) -> Int
divide = (x, y) => x / y

export { divide }
"
              out))
           (with-open-file (out (merge-pathnames "main.ctm" root)
                                :direction :output :if-exists :supersede)
             (write-string
              "@{ divide } = import(\"math\")

compute: (Int) -> Int
compute = (n) => divide(n, 0) + 1

main: () -> Int
main = () => compute(10)
"
              out))
           (let* ((diag (castam:run-project root :module "main" :entry "main"))
                  (report (render-diagnostic-to-string diag)))
             (is (castam:diagnostic-p diag))
             (is (eq :division-by-zero (castam:diagnostic-code diag)))
             (is (search "math.ctm:2:20)" report))
             (is (search "main.ctm:4:18)" report))
             (is (search "main.ctm:7:14)" report))))
      (ignore-errors (uiop:delete-directory-tree root :validate t))))

  ;; 8. REPL prints runtime stack trace and preserves session
  (let* ((input (make-string-input-stream
                 (format nil "boom = (x: Int) => x / 0~%boom(1)~%1 + 2~%:quit~%")))
         (output (make-string-output-stream))
         (error-output (make-string-output-stream))
         (code (castam::run-repl :input input
                                 :output output
                                 :error-output error-output))
         (out-text (get-output-stream-string output))
         (err-text (get-output-stream-string error-output)))
    (is (= 0 code))
    (is (search "runtime/division-by-zero" err-text))
    (is (search "  stack trace:" err-text))
    (is (search "at main:boom" err-text))
    (is (search "3" out-text))))

(test runtime-module-from-id-handles-ctor-edge-cases
  (is (equal "std" (castam::runtime-module-from-id "std:Nat:ctor:S")))
  (is (equal "std:map" (castam::runtime-module-from-id "std:map:empty")))
  (is (equal "main" (castam::runtime-module-from-id "main:ctor:ctor:Mk")))
  (is (equal "std:foo" (castam::runtime-module-from-id "std:foo:ctor:ctor:Mk")))
  (is (equal "pkg:ctor" (castam::runtime-module-from-id "pkg:ctor:helper")))
  (is (equal "pkg:ctor" (castam::runtime-module-from-id "pkg:ctor:Type:ctor:Mk")))
  (is (equal "pkg:ctor" (castam::runtime-module-from-id "pkg:ctor:ctor:ctor:Mk"))))

(test runtime-nat-and-fin-compact-integer-representation
  ;; Large Nat and Fin arithmetic/comparisons/conversions execute in O(1) without stack overflow
  (let* ((source
           "main: () -> Int = () =>
  let n = intMeasure(200000) in
  let m = plus(n, n) in
  let prod = mulNat(intMeasure(300), intMeasure(400)) in
  let diff = natSub(m, n) in
  let zeroDiff = natSub(intMeasure(10), n) in
  let h = half(m) in
  let odd = isOdd(S(m)) in
  let @Some(p0) = pred(n) else -1 in
  let @None = pred(Z) else -2 in
  let @S(p) = n else -10 in
  let @Some(f) = integerToFin(199999, S(p)) else -3 in
  let @None = integerToFin(200000, S(p)) else -4 in
  let @None = integerToFin(-1, S(p)) else -5 in
  let peeled = match (p0) { @Z => 0, @S(@S(k)) => natToInt(k), @S(_) => -6 } in
  let fPeeled = match (f) { @FZ => -7, @FS(r) => finToInt(p, r) } in
  if diff == n && zeroDiff == Z && h == n && n < m && odd then
    natToInt(prod) + peeled + fPeeled
  else
    -99
")
         (val (castam:run-source source)))
    ;; 120000 + 199997 + 199998 = 519995
    (is (not (castam:diagnostic-p val)))
    (is (equal "519995" (castam::oracle-format-value val))))
  ;; First-class references to fast-path Nat functions work identically
  (let* ((source
           "main: () -> List(Int) = () =>
  map([intMeasure(100000), intMeasure(200000)], natToInt)
")
         (val (castam:run-source source)))
    (is (equal "[100000, 200000]" (castam::oracle-format-value val))))
  ;; User-defined structural Z/S choice is not hijacked by std:Nat optimization
  (let* ((source
           "MyNum <- choice { Z, S(MyNum) }
count: MyNum -> Int
count <- @Z => 0 <| @S(k) => 1 + count(k)
main: () -> Int = () => count(S(S(Z)))
")
         (val (castam:run-source source)))
    (is (equal "2" (castam::oracle-format-value val))))
  ;; Direct runtime representation and equality checks
  (let ((n0 (castam:run-source "main: () -> Nat = () => Z"))
        (n7 (castam:run-source "main: () -> Nat = () => 7"))
        (f0 (castam:run-source "main: () -> Fin(3) = () => 0"))
        (f2 (castam:run-source "main: () -> Fin(3) = () => 2"))
        (i0 (castam:run-source "main: () -> Int = () => 0")))
    (is (castam::rt-nat-p n0))
    (is (= 0 (castam::rt-nat-value n0)))
    (is (castam::rt-nat-p n7))
    (is (= 7 (castam::rt-nat-value n7)))
    (is (castam::rt-fin-p f0))
    (is (= 0 (castam::rt-fin-value f0)))
    (is (castam::rt-fin-p f2))
    (is (= 2 (castam::rt-fin-value f2)))
    (is (castam::cl-values-equal-p n0 (castam::make-rt-nat-value 0)))
    (is (castam::cl-values-equal-p f2 (castam::make-rt-fin-value 2)))
    (is (not (castam::cl-values-equal-p n0 f0)))
    (is (not (castam::cl-values-equal-p n0 i0)))
    (is (not (castam::cl-values-equal-p f0 i0)))))

(test erase-case-refine-handles-nil-result-type
  ;; Bug #8: erase-case-refine-branch-context does not pass nil to infer-core-term
  (let* ((env (castam::standard-core-environment))
         (kctx (castam::empty-kernel-context))
         (bool-val (castam::eval-core (castam::make-core-global :id "std:Bool") nil env))
         (choice (castam::kernel-resolve-choice-value env bool-val))
         (spec (first (castam::sem-choice-constructor-specs choice)))
         (ectx (castam::make-erase-context :kernel-context kctx :erased-flags nil))
         (scrutinee (castam::make-core-global :id "std:True"))
         (term (castam::make-core-case
                :scrutinee scrutinee
                :scrutinee-type (castam::make-core-global :id "std:Bool")
                :result-type nil
                :motive nil
                :alternatives nil)))
    (multiple-value-bind (extended ctor-val branch-type)
        (castam::erase-case-refine-branch-context
         ectx term scrutinee choice spec nil nil nil env)
      (is (castam::erase-context-p extended))
      (is (castam::sem-constructor-p ctor-val))
      (is (null branch-type)))))

(test export-erased-program-sexpr-structure
  (let* ((checked
           (elab-ok "MyPair = { x: Int, y: Bool }
MyChoice = choice { A(Int), B }
add1: Int -> Int = n => n + 1
useFloat: Float = 3.14
mkPair: () -> MyPair = () => { x = 1, y = True }
mkA: Int -> MyChoice = n => A(n)
useLet: Int = let a = 10 in a
matchIt: MyChoice -> Int = c => match (c) { @A(n) => n, @B => 0 }
main: () -> Int = () => add1(matchIt(mkA(useLet)))"))
         (sexpr (castam::erased-program->sexpr checked :entry "main:main"))
         (text (castam::export-erased-program-to-string
                checked :entry "main:main")))
    (is (eq :erased-program (first sexpr)))
    (is (equal '(:version 1) (assoc :version (rest sexpr))))
    (is (equal '(:entry "main:main") (assoc :entry (rest sexpr))))
    (is (not (null (assoc :oracles (rest sexpr)))))
    (is (not (null (assoc :ffi (rest sexpr)))))
    (let ((layouts (second (assoc :layouts (rest sexpr))))
          (defs (second (assoc :definitions (rest sexpr)))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :scalar-layout)
                                     (equal (second l) "std:Int64")))
                              layouts))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :choice-layout)
                                     (equal (second l) "std:Nat")
                                     (eq (third l) :nat)))
                              layouts))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :choice-layout)
                                     (equal (second l) "std:Fin")
                                     (eq (third l) :fin)))
                              layouts))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :record-layout)
                                     (equal (second l) "main:MyPair")))
                              layouts))))
      (let ((add1-def (find-if (lambda (d)
                                 (equal (second d) "main:add1"))
                               defs)))
        (is (not (null add1-def)))
        (is (eq :def (first add1-def)))
        (is (eq :mult (first (third add1-def))))
        (is (eq :sig-hint (first (fourth add1-def))))
        (is (eq :lam (first (fifth add1-def))))))
    (is (stringp text))
    (is (search "(:erased-program" text))
    (is (search "(:float-val " text))
    (is (search "(:ctor " text))
    (is (search "(:case " text))
    (is (search "(:let " text))))

(test export-erased-program-metadata-accuracy
  (let* ((zero-checked
           (elab-ok "CustomTag = choice { ZTag, ATag }
addPair: (Int, Int) -> Int = (x, y) => x + y
addFloatPair: (Float, Float) -> Float = (x, y) => x + y
main: () -> Int = () => addPair(1, 2)"))
         (zero-sexpr (castam::erased-program->sexpr
                      zero-checked :entry "main:main"))
         (osw-checked
           (elab-ok "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  os.exit(w1, io0)"))
         (osw-sexpr (castam::erased-program->sexpr
                     osw-checked :entry "main:main")))
    (is (equal '(:entry-kind :zero) (assoc :entry-kind (rest zero-sexpr))))
    (is (equal '(:entry-kind :osworld) (assoc :entry-kind (rest osw-sexpr))))
    (is (eq :entry (first (third zero-sexpr))))
    (is (eq :entry-kind (first (fourth zero-sexpr))))
    (let* ((oracles (second (assoc :oracles (rest zero-sexpr))))
           (add-int (find "std:addInt" oracles :key #'second :test #'equal))
           (add-float (find "std:addFloat" oracles :key #'second :test #'equal))
           (layouts (second (assoc :layouts (rest zero-sexpr))))
           (defs (second (assoc :definitions (rest zero-sexpr)))))
      (is (not (null add-int)))
      (is (eql 2 (third add-int)))
      (is (not (null add-float)))
      (is (eql 2 (third add-float)))
      (is (not (null (fourth add-float))))
      (is (eq :float (fourth add-float)))
      (let* ((osw-oracles (second (assoc :oracles (rest osw-sexpr))))
             (os-start (find "std:osStart" osw-oracles :key #'second :test #'equal))
             (os-exit (find "std:osExit" osw-oracles :key #'second :test #'equal))
             (os-exit-failure
               (find "std:osExitFailure" osw-oracles :key #'second :test #'equal))
             (os-print-line
               (find "std:osPrintLine" osw-oracles :key #'second :test #'equal))
             (os-open-read
               (find "std:osOpenRead" osw-oracles :key #'second :test #'equal)))
        (is (not (null os-start)))
        (is (eql 1 (third os-start)))
        (is (null (fourth os-start)))
        (is (not (null os-exit)))
        (is (eql 2 (third os-exit)))
        (is (null (fourth os-exit)))
        (is (not (null os-exit-failure)))
        (is (eql 3 (third os-exit-failure)))
        (is (null (fourth os-exit-failure)))
        (is (not (null os-print-line)))
        (is (integerp (third os-print-line)))
        (is (not (null os-open-read)))
        (is (integerp (third os-open-read))))
      (flet ((ctor-tag (layout-id ctor-name)
               (let* ((layout (find-if (lambda (l)
                                         (and (eq (first l) :choice-layout)
                                              (equal (second l) layout-id)))
                                       layouts))
                      (ctors (and layout (fourth layout)))
                      (ctor (find ctor-name ctors :key #'third :test #'equal)))
                 (values layout ctor (and ctor (second ctor))))))
        (multiple-value-bind (maybe-layout none-ctor none-tag)
            (ctor-tag "std:Maybe" "None")
          (is (not (null maybe-layout)))
          (is (not (null none-ctor)))
          (is (eql 0 none-tag)))
        (multiple-value-bind (maybe-layout some-ctor some-tag)
            (ctor-tag "std:Maybe" "Some")
          (is (not (null maybe-layout)))
          (is (not (null some-ctor)))
          (is (eql 1 some-tag)))
        (multiple-value-bind (list-layout cons-ctor cons-tag)
            (ctor-tag "std:List" "Cons")
          (is (not (null list-layout)))
          (is (not (null cons-ctor)))
          (is (eql 0 cons-tag)))
        (multiple-value-bind (list-layout nil-ctor nil-tag)
            (ctor-tag "std:List" "Nil")
          (is (not (null list-layout)))
          (is (not (null nil-ctor)))
          (is (eql 1 nil-tag)))
        (multiple-value-bind (custom-layout a-ctor a-tag)
            (ctor-tag "main:CustomTag" "ATag")
          (is (not (null custom-layout)))
          (is (not (null a-ctor)))
          (is (eql 0 a-tag)))
        (multiple-value-bind (custom-layout z-ctor z-tag)
            (ctor-tag "main:CustomTag" "ZTag")
          (is (not (null custom-layout)))
          (is (not (null z-ctor)))
          (is (eql 1 z-tag))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :choice-layout)
                                     (equal (second l) "std:Bool")))
                              layouts))))
      (is (not (null (find-if (lambda (l)
                                (and (eq (first l) :choice-layout)
                                     (equal (second l) "std:Result")))
                              layouts))))
      (let* ((plus-def (find "std:plus" defs :key #'second :test #'equal))
             (sig-hint (and plus-def (fourth plus-def)))
             (params (and sig-hint (rest (second sig-hint)))))
        (is (not (null plus-def)))
        (is (eq :sig-hint (first sig-hint)))
        (is (not (null params)))))))

(test export-erased-signature-hint-erasure-and-currying
  (let* ((checked
           (elab-ok "polyAff: (A: erase Type, x: affine A) -> affine A
polyAff = (A, x) => x
hkId: (F: Type -> Type, x: F(Int)) -> F(Int)
hkId = (F, x) => x
impAff: <A: Type>(x: affine A) -> affine A
impAff = x => x
curried: (x: Int) -> (y: Int) -> Int
curried = x => y => x + y
add1: (x: Int) -> Int = x => x + 1
fnVal: (x: Int) -> Int = add1
constErased: (A: erase Type) -> Int
constErased = A => 42
main: () -> Int = () => curried(fnVal(1))(constErased(Int))"))
         (sexpr (castam::erased-program->sexpr checked :entry "main:main"))
         (defs (second (assoc :definitions (rest sexpr)))))
    (flet ((def-sig-hint (id)
             (let ((entry (find id defs :key #'second :test #'equal)))
               (is (not (null entry)))
               (fourth entry))))
      (is (equal '(:sig-hint
                   (:params (:param "x" :affine :poly))
                   (:result :poly))
                 (def-sig-hint "main:polyAff")))
      (is (equal '(:sig-hint
                   (:params (:param "x" :default :unknown))
                   (:result :unknown))
                 (def-sig-hint "main:hkId")))
      (is (equal '(:sig-hint
                   (:params)
                   (:result :fn))
                 (def-sig-hint "main:impAff")))
      (is (equal '(:sig-hint
                   (:params (:param "x" :default :int))
                   (:result :fn))
                 (def-sig-hint "main:curried")))
      (is (equal '(:sig-hint
                   (:params)
                   (:result :fn))
                 (def-sig-hint "main:fnVal")))
      (is (equal '(:sig-hint
                   (:params)
                   (:result :int))
                 (def-sig-hint "main:constErased")))))
  (let* ((osw-checked
           (elab-ok "main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  os.exit(w1, io0)"))
         (osw-sexpr (castam::erased-program->sexpr
                     osw-checked :entry "main:main"))
         (osw-defs (second (assoc :definitions (rest osw-sexpr))))
         (main-def (find "main:main" osw-defs :key #'second :test #'equal)))
    (is (equal '(:sig-hint
                 (:params (:param nil :affine (:ref "std:OSWorld")))
                 (:result (:ref "std:OSWorld")))
               (fourth main-def)))))

(test export-erased-program-ffi-oracles
  (let* ((repo-root
           (truename (merge-pathnames "../../"
                                      (asdf:system-source-directory :castam))))
         (math-root (merge-pathnames "examples/ffi/math/" repo-root))
         (checked (castam::check-project-internal math-root "main" nil)))
    (is (castam::checked-program-p checked))
    (let* ((sexpr (castam::erased-program->sexpr checked :entry "main:main"))
           (oracles (second (assoc :oracles (rest sexpr))))
           (ffi (second (assoc :ffi (rest sexpr))))
           (text (castam::export-erased-program-to-string
                  checked :entry "main:main")))
      (is (equal '((:ffi-oracle "math:cSqrt" "m" "sqrt" "c" "pure"
                                ("f64") "f64" "none"))
                 ffi))
      (is (null (find "math:cSqrt" oracles :key #'second :test #'equal)))
      (is (search "(:ffi-oracle \"math:cSqrt\" \"m\" \"sqrt\" \"c\" \"pure\" (\"f64\") \"f64\" \"none\")"
                  text))))
  (let* ((handle-obj (castam::make-ffi-object
                      :entries (list (cons "handle" "Device"))))
         (erased (castam::make-erased-program
                  :definitions nil
                  :oracles
                  (list
                   (cons "dev:open"
                         (list :library "devlib"
                               :library-name "device"
                               :symbol "device_open"
                               :abi "c"
                               :purity "effect"
                               :args (list "utf8-string" handle-obj)
                               :result (list :handle "Device")
                               :failure "runtime-error"))))))
    (multiple-value-bind (ffi-entries ffi-ids)
        (castam::export-erased-collect-ffi erased)
      (is (equal '((:ffi-oracle "dev:open" "device" "device_open" "c" "effect"
                                ("utf8-string" (:handle "Device"))
                                (:handle "Device")
                                "runtime-error"))
                 ffi-entries))
      (is (null (castam::export-erased-collect-oracles erased nil ffi-ids))))))
