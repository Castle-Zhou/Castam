(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun expr (source)
  (parse-expression-raw source))

(defun program* (source)
  (parse-program-raw source))

(defun first-item (source)
  (first (castam::surface-program-items (program* source))))

(defun binding-value* (source)
  (castam::surface-binding-value (first-item source)))

(defun infix-operator (node)
  (castam::surface-infix-operator node))

(defun infix-left (node)
  (castam::surface-infix-left node))

(defun infix-right (node)
  (castam::surface-infix-right node))

(defun parameter-pattern (parameter)
  (castam::surface-pattern-parameter-pattern parameter))

(defun first-lambda-pattern (node)
  (parameter-pattern (first (castam::surface-lambda-parameters node))))

(defun first-implicit-pattern (node)
  (parameter-pattern
   (if (castam::surface-lambda-p node)
       (first (castam::surface-lambda-implicit-parameters node))
       (first (castam::surface-function-type-implicit-parameters node)))))

(test infix-precedence
  (let ((node (expr "1 + 2 * 3")))
    (is (string= "+" (infix-operator node)))
    (is (string= "*" (infix-operator (infix-right node)))))
  (let ((node (expr "(1 + 2) * 3")))
    (is (string= "*" (infix-operator node)))
    (is (string= "+" (infix-operator (infix-left node)))))
  (let ((node (expr "1 - 2 - 3")))
    (is (string= "-" (infix-operator (infix-left node)))))
  (let ((node (expr "1 - -2")))
    (is (castam::surface-prefix-p (infix-right node))))
  (let ((node (expr "-f(x)")))
    (is (castam::surface-application-p
         (castam::surface-prefix-operand node))))
  (let ((node (expr "a > b + c")))
    (is (string= ">" (infix-operator node)))
    (is (string= "+" (infix-operator (infix-right node)))))
  (let ((node (expr "a < b + c")))
    (is (string= "<" (infix-operator node))))
  (let ((node (expr "a && b || c")))
    (is (string= "||" (infix-operator node)))
    (is (string= "&&" (infix-operator (infix-left node)))))
  (let ((node (expr "w |> f |> g")))
    (is (string= "|>" (infix-operator node)))
    (is (string= "|>" (infix-operator (infix-left node)))))
  (dolist (operator '("==" "!=" "<=" ">="))
    (let ((node (expr (format nil "a ~A b" operator))))
      (is (string= operator (infix-operator node))))))

(test postfix-and-as
  (let ((node (expr "f(1).name")))
    (is (castam::surface-projection-p node))
    (is (castam::surface-application-p
         (castam::surface-projection-object node))))
  (let ((node (expr "value.name(1)")))
    (is (castam::surface-application-p node))
    (is (castam::surface-projection-p
         (castam::surface-application-function node))))
  (is (castam::surface-application-p
       (castam::surface-application-function (expr "f(1)(2)"))))
  (let ((node (expr "x as Int + y")))
    (is (castam::surface-infix-p node))
    (is (castam::surface-as-p (infix-left node))))
  (let ((node (expr "x as A as B")))
    (is (castam::surface-as-p (castam::surface-as-expression node))))
  (let ((node (expr "value.as")))
    (is (string= "as" (castam::surface-projection-key node))))
  (let ((node (expr "x as (Int -> Int)")))
    (is (castam::surface-function-type-p (castam::surface-as-type node))))
  (let ((node (expr "f(1)")))
    (is (castam::surface-application-p node))))

(test top-level-bindings
  (let ((binding (first-item "x = 1")))
    (is (castam::surface-binding-p binding))
    (is (null (castam::surface-binding-annotation binding)))
    (is (null (castam::surface-binding-recursive-p binding))))
  (let ((binding (first-item "x: Int = 1")))
    (is (castam::surface-variable-p
         (castam::surface-binding-annotation binding))))
  (is (castam::surface-binding-recursive-p (first-item "x <- value")))
  (is (castam::surface-signature-p (first-item "answer: Int")))
  (is (= 2 (length (castam::surface-program-items (program* "x = 1, y = 2")))))
  (is (= 2 (length (castam::surface-program-items (program* "x = 1 y = 2")))))
  (is (= 2 (length (castam::surface-program-items (program* "x = 1, y = 2,"))))))

(test lambdas
  (let ((node (expr "x => x + 1")))
    (is (castam::surface-lambda-p node))
    (is (castam::surface-variable-pattern-p (first-lambda-pattern node))))
  (is (castam::surface-lambda-p
       (castam::surface-lambda-body (expr "x => y => x + y"))))
  (is (= 2 (length (castam::surface-lambda-parameters
                    (expr "(x, y) => x + y")))))
  (is (null (castam::surface-lambda-parameters (expr "() => 0"))))
  (let ((node (expr "(x: Int) -> Int => x + 1")))
    (is (castam::surface-variable-p
         (castam::surface-lambda-result-annotation node)))
    (is (castam::surface-variable-p
         (castam::surface-pattern-parameter-annotation
          (first (castam::surface-lambda-parameters node)))))))

(test function-types-and-implicit-parameters
  (let ((node (expr "Int -> Int")))
    (is (castam::surface-function-type-p node))
    (is (= 1 (length (castam::surface-function-type-parameters node)))))
  (let ((node (expr "(A: Type) -> A -> A")))
    (is (castam::surface-function-type-p
         (castam::surface-function-type-result node)))
    (is (string= "A"
                 (castam::surface-parameter-name
                  (first (castam::surface-function-type-parameters node))))))
  (let ((node (expr "<A>(x) => x")))
    (is (castam::surface-variable-pattern-p (first-implicit-pattern node))))
  (let* ((node (expr "<A: Type>(A) -> A"))
         (parameter (first (castam::surface-function-type-implicit-parameters node))))
    (is (castam::surface-pattern-parameter-p parameter))
    (is (string= "Type"
                 (castam::surface-variable-name
                  (castam::surface-pattern-parameter-annotation parameter)))))
  (let ((node (expr "<A: Type, B: Type | Eq(A) & Show(B)>(x) => x")))
    (is (= 2 (length (castam::surface-lambda-implicit-parameters node))))
    (is (= 2 (length (castam::surface-lambda-implicit-constraints node)))))
  (let ((node (expr "<A>(@Nil) => None")))
    (is (castam::surface-constructor-pattern-p (first-lambda-pattern node)))))

(test combinations
  (let ((node (expr "{}")))
    (is (castam::surface-combination-p node))
    (is (null (castam::surface-combination-keys node))))
  (is (castam::surface-combination-p (expr "{x = 1}")))
  (is (castam::surface-combination-p (expr "{x: Int = 1}")))
  (is (castam::surface-combination-type-p (expr "{x: Int, y: Int}")))
  (is (= 2 (length (castam::surface-combination-keys (expr "{x = 1 y = 2}")))))
  (is (= 2 (length (castam::surface-combination-keys (expr "{x = 1, y = 2,}")))))
  (let ((node (expr "{ point = { x = 1 }, unit = {} }")))
    (is (castam::surface-combination-p
         (castam::surface-binding-value
          (first (castam::surface-combination-keys node)))))
    (is (castam::surface-combination-p
         (castam::surface-binding-value
          (second (castam::surface-combination-keys node))))))
  (let ((node (expr "{x = 1}.x")))
    (is (castam::surface-projection-p node))
    (is (castam::surface-combination-p (castam::surface-projection-object node))))
  (is (castam::surface-combination-type-p
       (first (castam::surface-constructor-payload-types
               (first (castam::surface-choice-constructors
                       (expr "choice { Some({ value: A }), None }"))))))))

(test choices-and-newtypes
  (is (null (castam::surface-choice-constructors (expr "choice {}"))))
  (let ((node (expr "choice { Some(A), None }")))
    (is (= 2 (length (castam::surface-choice-constructors node)))))
  (is (= 2 (length (castam::surface-choice-constructors
                    (expr "choice { Some(A) None }")))))
  (is (= 2 (length (castam::surface-choice-constructors
                    (expr "choice { Some(A), None, }")))))
  (is (castam::surface-newtype-p (expr "newtype String")))
  (is (castam::surface-combination-type-p
       (castam::surface-newtype-type (expr "newtype { x: Int }"))))
  (let ((node (expr "newtype choice { newtype True, newtype False }")))
    (is (every #'castam::surface-constructor-unique-p
               (castam::surface-choice-constructors
                (castam::surface-newtype-type node)))))
  (is (castam::surface-newtype-p
       (castam::surface-newtype-type (expr "newtype newtype String")))))

(test special-expressions
  (is (= 3 (length (castam::surface-sequence-elements (expr "[1, 2, 3]")))))
  (is (null (castam::surface-sequence-elements (expr "[]"))))
  (let ((node (expr "if b then x else if c then y else z")))
    (is (castam::surface-if-p node))
    (is (castam::surface-if-p (castam::surface-if-else-branch node))))
  (let ((node (expr "affine World(M)(s)")))
    (is (castam::surface-multiplicity-p node))
    (is (castam::surface-application-p
         (castam::surface-application-function
          (castam::surface-multiplicity-type node)))))
  (is (castam::surface-function-type-p
       (castam::surface-total-type (expr "total (Nat -> Nat)"))))
  (let* ((node (expr "`apply(`_ + 1`, _)`"))
         (body (castam::surface-section-body node))
         (arguments (castam::surface-application-arguments body)))
    (is (castam::surface-section-p node))
    (is (castam::surface-section-p (first arguments)))
    (is (string= "_" (castam::surface-variable-name (second arguments))))))

(test patterns
  (let ((node (expr "(@Some(x)) => x")))
    (is (castam::surface-constructor-pattern-p (first-lambda-pattern node)))
    (is (castam::surface-variable-pattern-p
         (first (castam::surface-constructor-pattern-arguments
                 (first-lambda-pattern node))))))
  (is (null (castam::surface-constructor-pattern-arguments
             (first-lambda-pattern (expr "(@None) => default")))))
  (let ((node (expr "(@Some(@Cons(x, _))) => x")))
    (is (castam::surface-constructor-pattern-p (first-lambda-pattern node)))
    (is (castam::surface-wildcard-pattern-p
         (second (castam::surface-constructor-pattern-arguments
                  (first (castam::surface-constructor-pattern-arguments
                          (first-lambda-pattern node))))))))
  (is (castam::surface-wildcard-pattern-p (first-lambda-pattern (expr "_ => value"))))
  (let ((node (expr "(whole @ Some(x)) => whole")))
    (is (castam::surface-named-pattern-p (first-lambda-pattern node)))
    (is (string= "whole"
                 (castam::surface-named-pattern-name
                  (first-lambda-pattern node)))))
  (is (castam::surface-record-pattern-p (first-lambda-pattern (expr "(@{x, y}) => x + y"))))
  (let* ((pattern (first-lambda-pattern (expr "(@{ @Some(x) = value, next }) => x")))
         (entries (castam::surface-record-pattern-entries pattern)))
    (is (string= "value" (castam::surface-record-pattern-entry-key (first entries))))
    (is (castam::surface-constructor-pattern-p
         (castam::surface-record-pattern-entry-pattern (first entries))))
    (is (string= "next" (castam::surface-record-pattern-entry-key (second entries)))))
  (is (castam::surface-record-pattern-p
       (castam::surface-named-pattern-pattern
        (first-lambda-pattern (expr "(point @ {x, y}) => point")))))
  (let* ((binding (first-item "@{ a @ x, b @ y } = value"))
         (pattern (castam::surface-pattern-binding-pattern binding))
         (entries (castam::surface-record-pattern-entries pattern)))
    (is (castam::surface-pattern-binding-p binding))
    (is (string= "x" (castam::surface-record-pattern-entry-key (first entries))))
    (is (string= "a"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (first entries)))))
    (is (string= "y" (castam::surface-record-pattern-entry-key (second entries)))))
  (let* ((pattern
           (first-lambda-pattern
            (expr "(@{ a = x, _ = ignored, @{ z = y } = nested, whole @ Some(v) = payload, next }) => a")))
         (entries (castam::surface-record-pattern-entries pattern)))
    (is (= 5 (length entries)))
    (is (string= "x" (castam::surface-record-pattern-entry-key (first entries))))
    (is (string= "a"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (first entries)))))
    (is (string= "ignored" (castam::surface-record-pattern-entry-key (second entries))))
    (is (castam::surface-wildcard-pattern-p
         (castam::surface-record-pattern-entry-pattern (second entries))))
    (is (string= "nested" (castam::surface-record-pattern-entry-key (third entries))))
    (is (castam::surface-record-pattern-p
         (castam::surface-record-pattern-entry-pattern (third entries))))
    (is (string= "payload" (castam::surface-record-pattern-entry-key
                            (fourth entries))))
    (is (castam::surface-named-pattern-p
         (castam::surface-record-pattern-entry-pattern (fourth entries))))
    (is (string= "next" (castam::surface-record-pattern-entry-key
                         (fifth entries)))))
  (is (castam::surface-constructor-pattern-p
       (castam::surface-pattern-binding-pattern (first-item "@Some(x) = Some(42)"))))
  (is (castam::surface-open-pattern-p
       (castam::surface-pattern-binding-pattern (first-item "@ = record"))))
  (is (string= "z"
               (castam::surface-open-pattern-name
                (castam::surface-pattern-binding-pattern (first-item "z@ = record")))))
  (is (castam::surface-constructor-pattern-p
       (first-implicit-pattern (expr "<@False>(_) => Z"))))
  (is (castam::surface-named-pattern-p
       (first-implicit-pattern (expr "<whole @ Some(x)>(_) => whole")))))

(test lambda-pattern-parameters
  (let* ((node (expr "(@{ a @ x, @{ z = y } = b, w }) => a"))
         (pattern (first-lambda-pattern node))
         (entries (castam::surface-record-pattern-entries pattern)))
    (is (castam::surface-lambda-p node))
    (is (castam::surface-record-pattern-p pattern))
    (is (= 3 (length entries)))
    (is (string= "x" (castam::surface-record-pattern-entry-key (first entries))))
    (is (string= "a"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (first entries)))))
    (is (string= "b" (castam::surface-record-pattern-entry-key (second entries))))
    (let* ((nested (castam::surface-record-pattern-entry-pattern (second entries)))
           (nested-entries (castam::surface-record-pattern-entries nested)))
      (is (castam::surface-record-pattern-p nested))
      (is (string= "y" (castam::surface-record-pattern-entry-key
                        (first nested-entries))))
      (is (string= "z"
                   (castam::surface-variable-pattern-name
                    (castam::surface-record-pattern-entry-pattern
                     (first nested-entries))))))
    (is (string= "w" (castam::surface-record-pattern-entry-key (third entries))))
    (is (string= "w"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (third entries))))))
  (let ((pattern (first-lambda-pattern (expr "(whole @ { x, y }) => whole"))))
    (is (castam::surface-named-pattern-p pattern))
    (is (string= "whole" (castam::surface-named-pattern-name pattern)))
    (is (castam::surface-record-pattern-p
         (castam::surface-named-pattern-pattern pattern))))
  (is (castam::surface-wildcard-pattern-p
       (first-lambda-pattern (expr "(_) => 1"))))
  (let* ((parameter (first (castam::surface-lambda-parameters
                            (expr "(@{ x, y }: Rec) => x"))))
         (pattern (parameter-pattern parameter)))
    (is (castam::surface-record-pattern-p pattern))
    (is (string= "Rec"
                 (castam::surface-variable-name
                  (castam::surface-pattern-parameter-annotation parameter)))))
  (let ((pattern (first-lambda-pattern (expr "(@Some(x)) => x"))))
    (is (castam::surface-constructor-pattern-p pattern)))
  (let* ((node (expr "(@{ a @ x, b @ y }) => { x = a, y = b }"))
         (entries (castam::surface-record-pattern-entries
                   (first-lambda-pattern node))))
    (is (= 2 (length entries)))
    (is (string= "x" (castam::surface-record-pattern-entry-key (first entries))))
    (is (string= "a"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (first entries)))))
    (is (string= "y" (castam::surface-record-pattern-entry-key (second entries))))
    (is (string= "b"
                 (castam::surface-variable-pattern-name
                  (castam::surface-record-pattern-entry-pattern (second entries)))))))

(test grouping-and-pattern-lambda-disambiguation
  (let ((grouped (expr "(x)")))
    (is (castam::surface-variable-p grouped))
    (is (string= "x" (castam::surface-variable-name grouped))))
  (let ((grouped (expr "(x + y)")))
    (is (castam::surface-infix-p grouped))
    (is (string= "+" (infix-operator grouped))))
  (let ((node (expr "(x) => x + 1")))
    (is (castam::surface-lambda-p node))
    (is (= 1 (length (castam::surface-lambda-parameters node))))
    (is (castam::surface-variable-pattern-p (first-lambda-pattern node))))
  (let ((node (expr "(x: Int) -> Int => x + 1")))
    (is (castam::surface-lambda-p node))
    (is (castam::surface-variable-p
         (castam::surface-lambda-result-annotation node))))
  (let ((node (expr "(x: Int) -> Int")))
    (is (castam::surface-function-type-p node))
    (is (string= "x"
                 (castam::surface-parameter-name
                  (first (castam::surface-function-type-parameters node))))))
  (dolist (source '("(@Some(x)) -> Int"
                    "<A>(@Some(x)) -> Int"
                    "(@{ x }) -> Int"
                    "(_) -> Int"
                    "(whole @ { x }) -> Int"))
    (signals castam::parser-error
      (parse-expression-raw source))))

(test where-rejects-patterns
  (dolist (source '("a where @ = { x = 1 }"
                    "a where @Some(n) = value"
                    "a where @{ x } = value"
                    "a where { @Some(n) = value }"))
    (signals castam::parser-error
      (parse-expression-raw source))))

(test branches
  (let* ((node (expr "(@False) => True <| (@True) => False"))
         (branches (castam::surface-branches-branches node)))
    (is (castam::surface-branches-p node))
    (is (= 2 (length branches)))
    (is (string= "False"
                 (castam::surface-constructor-pattern-name
                  (first-lambda-pattern (first branches)))))
    (is (string= "True"
                 (castam::surface-constructor-pattern-name
                  (first-lambda-pattern (second branches))))))
  (is (= 3 (length (castam::surface-branches-branches
                    (expr "(@A) => a <| (@B) => b <| (@C) => c")))))
  (let* ((node (expr "<A>(@Nil) => None <| <A>(@Cons(x, _)) => Some(x)"))
         (branches (castam::surface-branches-branches node)))
    (is (every (lambda (branch)
                 (= 1 (length (castam::surface-lambda-implicit-parameters branch))))
               branches)))
  (let ((node (expr "<@False>(_) => Z <| <@True>(_) => S(Z)")))
    (is (castam::surface-constructor-pattern-p
         (first-implicit-pattern
          (first (castam::surface-branches-branches node))))))
  (is (castam::surface-branches-p
       (expr "((@False) => True <| (@True) => False)"))))

(test let-where-and-proofs
  (let ((node (expr "let @ = { x = 1, y = 2 } in x + y")))
    (is (castam::surface-open-pattern-p (castam::surface-let-pattern node)))
    (is (castam::surface-combination-p (castam::surface-let-value node))))
  (let ((node (expr "let @{ x, y } = point in x")))
    (is (castam::surface-record-pattern-p (castam::surface-let-pattern node))))
  (let ((node (expr "let @ = record in x")))
    (is (castam::surface-open-pattern-p (castam::surface-let-pattern node))))
  (let ((node (expr "let z@ = record in z")))
    (is (string= "z" (castam::surface-open-pattern-name
                      (castam::surface-let-pattern node)))))
  (let ((node (expr "let @Some(n) = Some(10) else 0 in n")))
    (is (castam::surface-constructor-pattern-p
         (castam::surface-let-pattern node)))
    (is (string= "0" (castam::surface-literal-lexeme
                      (castam::surface-let-else-branch node)))))
  (let ((node (expr "let @Some(n) = Some(10) in n")))
    (is (null (castam::surface-let-else-branch node))))
  (let ((node (expr "let x = 1 in x")))
    (is (castam::surface-variable-pattern-p
         (castam::surface-let-pattern node))))
  (let ((node (expr "x + y where { x = 1 }")))
    (is (eq :bindings (castam::surface-where-kind node)))
    (is (castam::surface-infix-p (castam::surface-where-body node))))
  (let ((node (expr "isValid(\"1234\" as PIN) where PIN")))
    (is (eq :open (castam::surface-where-kind node)))
    (is (string= "PIN" (castam::surface-variable-name
                        (castam::surface-where-target node)))))
  (let ((hole (expr "?")))
    (is (castam::surface-hole-p hole))
    (is (null (castam::surface-hole-name hole))))
  (let ((hole (expr "?todo")))
    (is (castam::surface-hole-p hole))
    (is (string= "todo" (castam::surface-hole-name hole))))
  (is (castam::surface-impossible-p
       (castam::surface-lambda-body (expr "(@Refl) => impossible")))))

(test interfaces-and-instances
  (let ((interface (binding-value* "Eq = interface (A: Type) => { eq: (A, A) -> Bool }")))
    (is (castam::surface-interface-p interface))
    (is (= 1 (length (castam::surface-interface-parameters interface))))
    (is (castam::surface-combination-type-p
         (castam::surface-interface-body interface))))
  (let ((interface (binding-value*
                    "Ord = interface (A: Type | Eq(A)) => { less: (A, A) -> Bool }")))
    (is (= 1 (length (castam::surface-interface-constraints interface)))))
  (let ((binding (first-item "impl Eq(Color) = { eq = (@Red, @Red) => True <| _ => False }")))
    (is (castam::surface-instance-binding-p binding))
    (is (castam::surface-application-p (castam::surface-instance-binding-head binding)))
    (is (castam::surface-impl-p
         (castam::surface-instance-binding-implementation binding))))
  (let* ((binding (first-item
                   "impl <A: Type | Eq(A)> Eq(Maybe(A)) = { eq = (@None, @None) => True <| _ => False }"))
         (implementation (castam::surface-instance-binding-implementation binding)))
    (is (= 1 (length (castam::surface-impl-implicit-parameters implementation))))
    (is (= 1 (length (castam::surface-impl-implicit-constraints implementation))))
    (is (castam::surface-combination-p (castam::surface-impl-body implementation)))))

(test mutual-and-namespace-removed
  (let ((node (expr "mutual { even <- (@Z) => True <| (@S(k)) => odd(k), odd <- (@Z) => False <| (@S(k)) => even(k) }")))
    (is (castam::surface-mutual-p node))
    (is (= 2 (length (castam::surface-mutual-items node))))
    (is (every #'castam::surface-binding-recursive-p
               (castam::surface-mutual-items node))))
  (signals castam::parser-error
    (program* "namespace PIN = { empty: PIN = \"\" as PIN }"))
  (signals castam::parser-error
    (program* "namespace PIN = {}"))
  (signals castam::parser-error
    (program* "namespace Foo = { x: Int = 1 }")))

(test modules
  (is (string= "src/util/color"
               (castam::surface-import-path (binding-value* "color = import(\"src/util/color\")"))))
  (is (string= "src/util/color"
               (castam::surface-import-impl-path (first-item "import impl \"src/util/color\""))))
  (let* ((export (first-item "export { Color, describe }"))
         (keys (castam::surface-combination-keys (castam::surface-export-value export))))
    (is (castam::surface-export-p export))
    (is (= 2 (length keys)))
    (is (every (lambda (key)
                 (castam::surface-variable-p (castam::surface-binding-value key)))
               keys)))
  (is (string= "main"
               (castam::surface-variable-name
                (castam::surface-export-value (first-item "export main")))))
  (is (castam::surface-open-pattern-p
       (castam::surface-pattern-binding-pattern
        (first (castam::surface-combination-keys
                (castam::surface-export-value (first-item "export { @ = import(\"color\") }")))))))
  (is (string= "src/util/color"
               (castam::surface-export-impl-path
                (first-item "export impl \"src/util/color\""))))
  (signals castam::parser-error
    (first-item "export impl { Eq(Color) }")))

(test character-literals
  (let ((node (expr "'a'")))
    (is (castam::surface-literal-p node))
    (is (eq :character (castam::surface-literal-kind node)))
    (is (char= #\a (castam::surface-literal-value node)))
    (is (string= "'a'" (castam::surface-literal-lexeme node))))
  (dolist (pair (list (cons "'\\n'" #\NewLine)
                      (cons "'\\r'" #\Return)
                      (cons "'\\t'" #\Tab)
                      (cons "'\\0'" #\Null)
                      (cons "'\\''" #\')
                      (cons "'\\\\'" #\\)
                      (cons "'\"'" #\")))
    (is (char= (cdr pair)
               (castam::surface-literal-value (expr (car pair)))))
    (unless (string= (car pair) "'\"'")
      (is (string= (car pair)
                   (castam::format-character-literal (cdr pair))))))
  (let ((str-node (expr "\"a\\r\\n\\t\\0b\"")))
    (is (string= (concatenate 'string "a" (string #\Return) (string #\NewLine)
                              (string #\Tab) (string #\Null) "b")
                 (castam::surface-literal-value str-node)))
    (is (string= "\"a\\r\\n\\t\\0b\""
                 (castam::fmt-string-literal (castam::surface-literal-value str-node))))
    (is (string= "\"a\\r\\n\\t\\0b\""
                 (castam::oracle-format-string (castam::surface-literal-value str-node)))))
  (dolist (source (list "''"
                        "'ab'"
                        "'a"
                        (concatenate 'string "'a" (string #\NewLine) "'")))
    (signals castam::lexer-error
      (parse-expression-raw source))))

(test invalid-expressions
  (dolist (source '("x ="
                    "x =>"
                    "Int ->"
                    "(x, y)"
                    "()"
                    "(x + y) => x"
                    "f<A>"
                    "f<>(x)"
                    "f<A,>(x)"
                    "choice { newtype newtype Cons }"
                    "(@)"
                    "(@) => x"
                    "(@Some()) => x"
                    "(@Some(x,)) => x"
                    "(@Some(x) None) => x"
                    "(@Some(x)) -> Int"
                    "<A>"
                    "<A:>"
                    "<@>"
                    "<@Some()>(_) => x"
                    "<A: Type | Eq(A), B: Type>(x) => x"
                    "1 <| (@A) => a"
                    "(@A) => a <| 1"
                    "(@A) => a <|"
                    "let { x = 1 } x"
                    "let { x = 1 } in x"
                    "let bob in age"
                    "let @Some(n) = None else in n"
                    "x where"))
    (signals castam::parser-error
      (parse-expression-raw source))))

(test invalid-programs
  (dolist (source '("@{x,} = value"
                    "@{x y} = value"
                    "@{a @} = value"
                    "@{value = @Some(x)} = value"
                    "import()"
                    "export impl <A: Type>"
                    "PIN { empty: PIN = \"\" as PIN }"
                    "oracle Reader: Type"
                    "x = let y = oracle in y"
                    "f <- oracle"
                    "f: Int -> Int <- oracle"
                    "Eq(Int) = impl { eq = (x, y) => True }"
                    "impl Eq(Int) = impl { eq = (x, y) => True }"
                    "importImpl \"std/map\""
                    "exportImpl \"std/map\""
                    "exportImpl { Eq(Color) }"
                    "x = impl {}"))
    (signals castam::parser-error
      (parse-program-raw source))))

(test oracle-syntax-forms
  (let ((item (first-item "Reader: Type = oracle")))
    (is (castam::surface-oracle-p item))
    (is (string= "Reader" (castam::surface-oracle-name item)))
    (is (not (castam::surface-oracle-separated-p item)))
    (is (castam::surface-variable-p (castam::surface-oracle-annotation item))))
  (let* ((items (castam::surface-program-items
                 (program* "f: Int -> Int
f = oracle")))
         (sig (first items))
         (decl (second items)))
    (is (castam::surface-signature-p sig))
    (is (castam::surface-oracle-p decl))
    (is (string= "f" (castam::surface-oracle-name decl)))
    (is (null (castam::surface-oracle-annotation decl)))
    (is (castam::surface-oracle-separated-p decl)))
  (signals castam::parser-error
    (parse-expression-raw "let x = oracle in x"))
  (signals castam::parser-error
    (parse-expression-raw "oracle"))
  (signals castam::parser-error
    (parse-expression-raw "impl {}")))

(test dotted-top-level-names-are-rejected
  (dolist (source '("os.print: (String) -> String"
                    "os.print = \"\""
                    "os.print <- \"\""
                    "os.print: (String) -> (affine IO) -> affine IO = oracle"))
    (signals castam::parser-error
      (parse-program-raw source)))
  (let* ((program
           (parse-program-raw "nativeSin: (Float) -> Float = oracle"))
         (item (first (castam::surface-program-items program))))
    (is (castam::surface-oracle-p item))
    (is (string= "nativeSin" (castam::surface-oracle-name item))))
  (signals castam::parser-error
    (parse-program-raw
     "namespace Point = { nativeShow: (Int) -> String = oracle }")))

(test full-program
  (let* ((source "Bool = newtype choice { newtype True, newtype False }
not = (@False) => True <| (@True) => False
Maybe = (A: Type) => choice { Some(A), None }
List <- (A: Type) => choice { Nil, Cons(A, List(A)) }
head: <A: Type>(List(A)) -> Maybe(A)
head = <A>(@Nil) => None <| <A>(@Cons(x, _)) => Some(x)
Eq = interface (A: Type) => { eq: (A, A) -> Bool }
impl Eq(Bool) = { eq = (@True, @True) => True <| (@False, @False) => True <| _ => False }
parity = mutual { even <- (@Z) => True <| (@S(k)) => odd(k), odd <- (@Z) => False <| (@S(k)) => even(k) }
PIN = newtype String
color = import(\"src/util/color\")
import impl \"src/util/color\"
export { Bool, not, PIN }
export impl \"src/util/color\"")
         (program (program* source))
         (items (castam::surface-program-items program)))
    (is (= 14 (length items)))
    (is (castam::surface-choice-p
         (castam::surface-newtype-type (castam::surface-binding-value (first items)))))
    (is (castam::surface-branches-p (castam::surface-binding-value (second items))))
    (is (castam::surface-interface-p (castam::surface-binding-value (seventh items))))
    (is (castam::surface-instance-binding-p (eighth items)))
    (is (castam::surface-mutual-p (castam::surface-binding-value (ninth items))))
    (is (castam::surface-import-p (castam::surface-binding-value (nth 10 items))))
    (is (castam::surface-import-impl-p (nth 11 items)))
    (is (castam::surface-export-p (nth 12 items)))
    (is (castam::surface-export-impl-p (nth 13 items)))
    (is (listp (castam::surface-ast->s-expression program)))))

(test block-and-doc-comments
  (let* ((program (program* "/* multi
line */
x = 1"))
         (items (castam::surface-program-items program)))
    (is (= 1 (length items)))
    (is (= 3 (castam::span-start-line
              (castam::surface-binding-span (first items))))))
  (is (= 1 (length (castam::surface-program-items
                    (program* "/* /* */ x = 1")))))
  (dolist (source (list "/* unterminated" "/*/" "/** unterminated"))
    (signals castam::lexer-error (program* source)))
  (is (null (castam::surface-binding-documentation
             (first-item "/**/ x = 1"))))
  (is (equal "Adds one."
             (castam::surface-binding-documentation
              (first-item "/** Adds one. */ x = 1"))))
  (is (equal "Adds one.
Second line."
             (castam::surface-binding-documentation
              (first-item "/**
 * Adds one.
 * Second line.
 */
x = 1"))))
  (is (equal "A
B"
             (castam::surface-binding-documentation
              (first-item "/** A */ /** B */ x = 1"))))
  (is (equal "Oracle doc"
             (castam::surface-oracle-documentation
              (first-item "/** Oracle doc */ foo: Int = oracle"))))
  (is (equal "Signature doc"
             (castam::surface-signature-documentation
              (first-item "/** Signature doc */ foo: Int"))))
  (let* ((program (program* "f: (Int) -> Int = x =>
  /** inner */
  x + 1
g = 2"))
         (items (castam::surface-program-items program)))
    (is (= 2 (length items)))
    (is (null (castam::surface-binding-documentation (first items))))
    (is (null (castam::surface-binding-documentation (second items))))))

(test rendering-empty-input-and-spans
  (is (equal '(:infix "+"
               (:literal :integer "1")
               (:infix "*"
                (:literal :integer "2")
                (:literal :integer "3")))
             (castam::surface-ast->s-expression (expr "1 + 2 * 3"))))
  (is (null (castam::surface-program-items (program* ""))))
  (is (null (castam::surface-program-items (program* "// only a comment"))))
  (let ((second (second (castam::surface-program-items (program* "x = 1
y = 2")))))
    (is (= 2 (castam::span-start-line (castam::surface-binding-span second)))))
  (handler-case
      (parse-program-raw "x = 1 +")
    (castam::parser-error (condition)
      (is (= 1 (castam::token-line (castam::parser-error-token condition))))
      (is (= 8 (castam::token-column (castam::parser-error-token condition))))))
  (let ((node (expr "a < b + c")))
    (is (string= "<" (infix-operator node))))
  (is (castam::surface-infix-p (expr "(1 + 2)"))))

(test parse-do-block-and-let-bang
  (let ((node (expr "do (io, reader) { let! line = os.reader.readLine in os.print(\"x\") }")))
    (is (castam::surface-do-p node))
    (is (equal '("io" "reader")
               (mapcar #'castam::surface-do-token-name
                       (castam::surface-do-tokens node))))
    (let ((body (castam::surface-do-body node)))
      (is (castam::surface-let-p body))
      (is (castam::surface-let-threaded-p body))
      (is (castam::surface-application-p
           (castam::surface-let-body body)))))
  (let ((node (expr "let x = 1 in x")))
    (is (castam::surface-let-p node))
    (is (not (castam::surface-let-threaded-p node))))
  (let* ((source "main = io => do (io) { let! _ = os.print(\"a\") in let! _ = os.print(\"b\") in os.print(\"c\") }")
         (do-node
           (castam::surface-lambda-body
            (castam::surface-binding-value (first-item source)))))
    (is (castam::surface-do-p do-node))
    (is (castam::surface-let-threaded-p
         (castam::surface-do-body do-node)))
    (is (castam::surface-let-threaded-p
         (castam::surface-let-body
          (castam::surface-do-body do-node)))))
  (is (equal '(:do ((:token "io") (:token "reader"))
               (:let! (:variable-pattern "line")
                (:projection (:projection (:variable "os") "reader") "readLine")
                nil
                (:application
                 (:projection (:variable "os") "print")
                 (:literal :string "\"x\""))))
             (castam::surface-ast->s-expression
              (expr "do (io, reader) { let! line = os.reader.readLine in os.print(\"x\") }"))))
  (dolist (source '("do () { 1 }"
                    "do (io) 1"
                    "do (io) {"
                    "do (1) { 1 }"))
    (signals castam::parser-error (expr source))))

(test parse-let-bang-adjacency-and-else-handler
  (let ((node (expr "let! x = 1 in x")))
    (is (castam::surface-let-threaded-p node)))
  (signals castam::parser-error (expr "let ! x = 1 in x"))
  (let ((node (expr "let x = 1 else! (@None) => 0 in x")))
    (is (castam::surface-let-else-handler-p node))
    (is (castam::surface-lambda-p
         (castam::surface-let-else-branch node))))
  (let ((node (expr "let x = False else !x in x")))
    (is (not (castam::surface-let-else-handler-p node)))
    (is (castam::surface-prefix-p
         (castam::surface-let-else-branch node)))
    (is (string= "!"
                 (castam::surface-prefix-operator
                  (castam::surface-let-else-branch node)))))
  (let ((node (expr "let! x = 1 else! y => 0 in x")))
    (is (castam::surface-let-threaded-p node))
    (is (castam::surface-let-else-handler-p node)))
  (let ((sexpr (castam::surface-ast->s-expression
                (expr "let! x = 1 else! (@None) => 0 in x"))))
    (is (eq :let! (first sexpr)))
    (is (eq :else! (first (fourth sexpr))))))

(test parse-rewrite-block
  (let* ((node (binding-value* "r = rewrite { p1, p2, Refl }"))
         (sexp (castam::surface-ast->s-expression node)))
    (is (castam::surface-rewrite-block-p node))
    (is (= 2 (length (castam::surface-rewrite-block-steps node))))
    (is (= 3 (length (castam::surface-rewrite-block-items node))))
    (is (equal :rewrite-block (first sexp)))
    (is (= 3 (length (rest sexp)))))
  (let ((node (binding-value* "r = rewrite { p1, Refl, }")))
    (is (= 1 (length (castam::surface-rewrite-block-steps node))))
    (is (not (null (castam::surface-rewrite-block-final node)))))
  (let ((node (expr "rewrite(x, Refl)")))
    (is (castam::surface-application-p node))
    (is (equal "rewrite"
               (castam::surface-variable-name
                (castam::surface-application-function node)))))
  (signals castam::parser-error (expr "rewrite {}"))
  (signals castam::parser-error (expr "rewrite { Refl }")))

(test surface-keyword-tables-agree
  (let* ((path (asdf:system-relative-pathname
                "castam" "../../editors/vscode/syntaxes/ctm.tmLanguage.json"))
         (json (castam::json-parse-string (uiop:read-file-string path)))
         (repo (castam::json-object-get json "repository"))
         (keywords-node (castam::json-object-get repo "keywords"))
         (patterns (castam::json-array-items
                    (castam::json-object-get keywords-node "patterns")))
         (tokens (make-hash-table :test #'equal)))
    (labels ((alnum-p (ch)
               (or (and (char>= ch #\a) (char<= ch #\z))
                   (and (char>= ch #\A) (char<= ch #\Z))
                   (and (char>= ch #\0) (char<= ch #\9))))
             (collect (text)
               (let ((start nil)
                     (length (length text)))
                 (loop for i from 0 below length do
                   (if (alnum-p (char text i))
                       (unless start (setf start i))
                       (when start
                         (setf (gethash (subseq text start i) tokens) t)
                         (setf start nil))))
                 (when start
                   (setf (gethash (subseq text start length) tokens) t)))))
      (dolist (pattern patterns)
        (collect (castam::json-object-get pattern "match"))))
    (is (equal (sort (copy-list castam::*surface-keywords*) #'string<)
               (sort (copy-list castam::*lsp-keywords*) #'string<)))
    (dolist (keyword castam::*surface-keywords*)
      (is (gethash keyword tokens) "VS Code keyword pattern missing ~S" keyword))
    (let* ((md-path (asdf:system-relative-pathname
                     "castam" "../../editors/vscode/src/markdown.ts"))
           (md-text (uiop:read-file-string md-path))
           (start (search "const KEYWORDS = new Set([" md-text))
           (end (and start (search "]);" md-text :start2 start)))
           (md-keywords nil))
      (is (and start end))
      (when (and start end)
        (let ((pos start))
          (loop
            (let ((q1 (position #\" md-text :start pos :end end)))
              (unless q1 (return))
              (let ((q2 (position #\" md-text :start (1+ q1) :end end)))
                (unless q2 (return))
                (push (subseq md-text (1+ q1) q2) md-keywords)
                (setf pos (1+ q2))))))
        (is (equal (sort (copy-list castam::*surface-keywords*) #'string<)
                   (sort md-keywords #'string<)))))
    (is (every (lambda (kw) (string= kw (string-downcase kw)))
               castam::*surface-keywords*))
    (is (not (gethash "module" tokens)))
    (is (not (gethash "namespace" tokens)))
    (is (not (gethash "importImpl" tokens)))
    (is (not (gethash "exportImpl" tokens)))
    (is (= 25 (length castam::*surface-keywords*)))))

(test match-and-else-block-syntax
  (let ((node (expr "match (xs) { @Nil => 0, @Cons(h, _) => h }")))
    (is (castam::surface-match-p node))
    (is (= 1 (length (castam::surface-match-scrutinees node))))
    (is (= 2 (length (castam::surface-match-branches node))))
    (is (eq :match (first (castam::surface-ast->s-expression node)))))
  (let ((node (expr "match (a, b) { (@Nil, _) => 0, (@Cons(x, _), @Cons(y, _)) => x + y, }")))
    (is (castam::surface-match-p node))
    (is (= 2 (length (castam::surface-match-scrutinees node))))
    (is (= 2 (length (castam::surface-match-branches node)))))
  (let ((node (expr "let! @Line(t) = os.readLine(io) else! { @Eof => 0, @Failed(_) => 1 } in 2")))
    (is (castam::surface-let-p node))
    (is (castam::surface-let-else-handler-p node))
    (is (castam::surface-branches-p (castam::surface-let-else-branch node)))
    (is (castam::surface-branches-block-p (castam::surface-let-else-branch node)))
    (is (= 2 (length (castam::surface-branches-branches
                      (castam::surface-let-else-branch node))))))
  (let ((node (expr "let @Ok(x) = r else! @Err(e) => Err(e) in Ok(x)")))
    (is (castam::surface-let-p node))
    (is (castam::surface-let-else-handler-p node))
    (is (castam::surface-lambda-p (castam::surface-let-else-branch node))))
  (let ((node (expr "map(xs, @None => 0 <| @Some(n) => n)")))
    (is (castam::surface-application-p node))
    (is (castam::surface-branches-p
         (second (castam::surface-application-arguments node)))))
  (signals castam::parser-error (expr "match () { _ => 0 }"))
  (let ((node (expr "match (x) { }")))
    (is (castam::surface-match-p node))
    (is (null (castam::surface-match-branches node))))
  (let ((node (expr "let @Some(x) = y else! { } in x")))
    (is (castam::surface-let-p node))
    (is (castam::surface-let-else-handler-p node))
    (is (castam::surface-branches-p (castam::surface-let-else-branch node)))
    (is (castam::surface-branches-block-p (castam::surface-let-else-branch node)))
    (is (null (castam::surface-branches-branches (castam::surface-let-else-branch node))))))

(test record-spread-update
  (let ((node (expr "{ ...base }")))
    (is (castam::surface-record-update-p node))
    (is (castam::surface-variable-p (castam::surface-record-update-base node)))
    (is (equal "base"
               (castam::surface-variable-name
                (castam::surface-record-update-base node))))
    (is (null (castam::surface-record-update-updates node)))
    (is (equal '(:record-update (:variable "base") ())
               (castam::surface-ast->s-expression node))))
  (let ((node (expr "{ ...base, b = 2, a = 1 }")))
    (is (castam::surface-record-update-p node))
    (is (= 2 (length (castam::surface-record-update-updates node))))
    (is (equal '("b" "a")
               (mapcar #'castam::surface-binding-name
                       (castam::surface-record-update-updates node))))
    (is (equal '(:record-update
                 (:variable "base")
                 ((:binding "b" nil (:literal :integer "2"))
                  (:binding "a" nil (:literal :integer "1"))))
               (castam::surface-ast->s-expression node))))
  (let ((node (expr "{ ...base, b = 2, a = 1, }")))
    (is (castam::surface-record-update-p node))
    (is (= 2 (length (castam::surface-record-update-updates node)))))
  (let ((node (expr "{ ...base, }")))
    (is (castam::surface-record-update-p node))
    (is (null (castam::surface-record-update-updates node))))
  (signals castam::parser-error (expr "{ a = 1, ...base }"))
  (signals castam::parser-error (expr "{ ...a, ...b }"))
  (signals castam::parser-error (expr "{ ...base, a = 1, a = 2 }"))
  (signals castam::parser-error (expr "{ ...base, a: Int }"))
  (signals castam::parser-error (expr "{ ...base, a: Int = 1 }"))
  (signals castam::parser-error (expr "{ ...base, a <- 1 }"))
  (signals castam::parser-error (expr "x where { ...base }")))

(test toplevel-mutual-and-doc-comments
  (let* ((program (program* "
mutual {
  /** Multiplicity doc */
  Multiplicity = choice { Default, Affine }

  Binder = { ty: CoreTerm }

  CoreTerm <- choice { Pi(List(Binder)) }

  impl Eq(Binder) = {
    eq = (a, b) => True
  }
}"))
         (items (castam::surface-program-items program))
         (mutual-node (first items))
         (members (castam::surface-mutual-items mutual-node)))
    (is (= 1 (length items)))
    (is (castam::surface-mutual-p mutual-node))
    (is (= 4 (length members)))
    (is (castam::surface-binding-p (first members)))
    (is (equal "Multiplicity doc"
               (castam::surface-binding-documentation (first members))))
    (is (castam::surface-instance-binding-p (fourth members))))
  (handler-case
      (progn
        (program* "mutual { f: Int -> Int  f <- x => f(x)  proof f = { f(x) = x } }")
        (fail "expected parser-error for proof inside mutual"))
    (castam::parser-error (condition)
      (is (search "proof blocks are not allowed inside mutual blocks"
                  (castam::parser-error-message condition)))))
  (multiple-value-bind (program docs lex-errors parse-errors)
      (castam::parse-program-recovering-raw "bad = )
mutual {
  A <- choice { MkA }
}")
    (declare (ignore docs lex-errors))
    (is (= 1 (length parse-errors)))
    (is (some #'castam::surface-mutual-p
              (castam::surface-program-items program))))
  ;; Sub-item error recovery inside mutual / combination / choice preserves valid siblings
  (multiple-value-bind (program docs lex-errors parse-errors)
      (castam::parse-program-recovering-raw "mutual {
  A = choice { X, ), Y }
  impl Show(A) = {
    show =
  }
  B = Int
}")
    (declare (ignore docs lex-errors))
    (is (>= (length parse-errors) 2))
    (let* ((items (castam::surface-program-items program))
           (mutual (find-if #'castam::surface-mutual-p items)))
      (is (not (null mutual)))
      (let* ((members (castam::surface-mutual-items mutual))
             (a-def (find "A" members
                          :key (lambda (m) (and (castam::surface-binding-p m)
                                                (castam::surface-binding-name m)))
                          :test #'equal))
             (b-def (find "B" members
                          :key (lambda (m) (and (castam::surface-binding-p m)
                                                (castam::surface-binding-name m)))
                          :test #'equal))
             (impl-def (find-if #'castam::surface-instance-binding-p members)))
        (is (not (null a-def)))
        (is (equal '("X" "Y")
                   (mapcar #'castam::surface-constructor-name
                           (castam::surface-choice-constructors
                            (castam::surface-binding-value a-def)))))
        (is (not (null impl-def)))
        (is (not (null b-def)))))))

(test structured-doc-comments-and-attachment
  ;; Module doc /*! ... */ attaches to surface-program, not first item
  (let* ((program (program* "/*!
 * @file Search utilities
 * @module std:search
 * @author Castam Team
 */

/** Detached doc should not attach across blank line */

/**
 * Finds first match
 * @description
 * Returns None when no element satisfies the predicate.
 * @param 1(arr) Input array
 * @param 2(target) Target value
 * @returns First matching index
 * @requires arr is sorted
 * @time-complexity O(log n)
 * @space-complexity O(1)
 * @deprecated Use binarySearch instead
 * @see std:array
 * @note Pure function
 * @warning Assumes ascending order
 * @todo Add custom comparator
 * @since 0.2.0
 * @example
 * find(arr, 3)
 */
find: <n: Nat>(Array(n, Int), Int) -> Maybe(Fin(n))
"))
         (items (castam::surface-program-items program))
         (mod-doc (castam::surface-program-documentation program))
         (fn-doc (castam::surface-signature-documentation (first items))))
    (is (stringp mod-doc))
    (is (search "@file Search utilities" mod-doc))
    (is (stringp fn-doc))
    (is (null (search "Detached doc" fn-doc)))
    (let ((parsed (castam::parse-doc-comment fn-doc)))
      (is (castam::parsed-doc-comment-has-tags-p parsed))
      (is (equal "Finds first match" (castam::parsed-doc-comment-summary parsed)))
      (is (equal "Returns None when no element satisfies the predicate."
                 (castam::parsed-doc-comment-description parsed)))
      (is (= 2 (length (castam::parsed-doc-comment-params parsed))))
      (let ((p1 (first (castam::parsed-doc-comment-params parsed)))
            (p2 (second (castam::parsed-doc-comment-params parsed))))
        (is (= 1 (castam::doc-param-index p1)))
        (is (equal "arr" (castam::doc-param-display-name p1)))
        (is (equal "Input array" (castam::doc-param-text p1)))
        (is (= 2 (castam::doc-param-index p2)))
        (is (equal "target" (castam::doc-param-display-name p2)))
        (is (equal "Target value" (castam::doc-param-text p2))))
      (is (equal "First matching index"
                 (castam::parsed-doc-comment-returns parsed)))
      (is (equal '("arr is sorted")
                 (castam::parsed-doc-comment-requires parsed)))
      (is (equal "O(log n)"
                 (castam::parsed-doc-comment-time-complexity parsed)))
      (is (equal "O(1)"
                 (castam::parsed-doc-comment-space-complexity parsed)))
      (is (equal "Use binarySearch instead"
                 (castam::parsed-doc-comment-deprecated parsed)))
      (is (castam::doc-comment-deprecated-p fn-doc))
      (is (equal '("std:array") (castam::parsed-doc-comment-sees parsed)))
      (is (equal '("Pure function") (castam::parsed-doc-comment-notes parsed)))
      (is (equal '("Assumes ascending order")
                 (castam::parsed-doc-comment-warnings parsed)))
      (is (equal '("Add custom comparator")
                 (castam::parsed-doc-comment-todos parsed)))
      (is (equal "0.2.0" (castam::parsed-doc-comment-since parsed)))
      (is (equal '("find(arr, 3)")
                 (castam::parsed-doc-comment-examples parsed))))
    (let ((rendered (castam::render-doc-comment-markdown fn-doc)))
      (is (search "**Deprecated**: Use binarySearch instead" rendered))
      (is (search "**Parameters**" rendered))
      (is (search "`arr` — Input array" rendered))
      (is (search "**Returns**: First matching index" rendered))
      (is (search "**Time Complexity**: O(log n)" rendered))
      (is (search "**Space Complexity**: O(1)" rendered))
      (is (search "```castam" rendered))))
  ;; Choice constructors and record fields receive doc comments
  (let* ((program (program* "
MyList <- (A: Type) => choice {
  /** Empty list */
  MyNil,
  /**
   * Non-empty node
   * @param 0(car) First element
   * @param 1(cdr) Rest of list
   */
  MyCons(A, MyList(A))
}

Point = {
  /** Horizontal coordinate */
  x: Int,
  /** Vertical coordinate */
  y: Int
}
"))
         (items (castam::surface-program-items program))
         (list-choice (castam::surface-lambda-body
                       (castam::surface-binding-value (first items))))
         (ctors (castam::surface-choice-constructors list-choice))
         (point-rec (castam::surface-binding-value (second items)))
         (fields (castam::surface-combination-type-keys point-rec)))
    (is (equal "Empty list"
               (castam::surface-constructor-documentation (first ctors))))
    (is (search "@param 0(car) First element"
                (castam::surface-constructor-documentation (second ctors))))
    (is (equal "Horizontal coordinate"
               (castam::surface-signature-documentation (first fields))))
    (is (equal "Vertical coordinate"
               (castam::surface-signature-documentation (second fields)))))
  ;; Indentation inside Markdown list/code blocks is preserved
  (let* ((doc (castam::surface-binding-documentation
               (first-item "/**
 * Summary
 *   - nested item
 */
x = 1"))))
    (is (search "  - nested item" doc))))

(test parse-let-type-annotation
  (let* ((node (expr "let x: Maybe(Int) = None in x"))
         (sexpr (castam::surface-ast->s-expression node)))
    (is (castam::surface-let-p node))
    (is (not (null (castam::surface-let-type-annotation node))))
    (is (eq :let (first sexpr)))
    (is (eq :annotation (first (third sexpr)))))
  (let* ((node (expr "let @Some(n): Maybe(Int) = Some(1) else 0 in n"))
         (sexpr (castam::surface-ast->s-expression node)))
    (is (castam::surface-let-p node))
    (is (not (null (castam::surface-let-type-annotation node))))
    (is (not (null (castam::surface-let-else-branch node))))
    (is (eq :annotation (first (third sexpr)))))
  (let* ((node (expr "let! line: ReadLine = os.readLine(io) in line"))
         (sexpr (castam::surface-ast->s-expression node)))
    (is (castam::surface-let-threaded-p node))
    (is (not (null (castam::surface-let-type-annotation node))))
    (is (eq :let! (first sexpr)))
    (is (eq :annotation (first (third sexpr)))))
  ;; Unannotated let keeps the exact 5-element s-expression shape
  (let ((sexpr (castam::surface-ast->s-expression (expr "let x = 1 in x"))))
    (is (= 5 (length sexpr)))
    (is (eq :let (first sexpr)))))
