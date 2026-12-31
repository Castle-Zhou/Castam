(in-package #:castam-tests)

(in-suite castam-integration-tests)

(defun end-to-end-boolean-value (value)
  (unless (castam::rt-constructor-p value)
    (error "expected constructor value, got ~S" value))
  (cond
    ((equal "std:True" (castam::rt-constructor-unique-id value)) t)
    ((equal "std:False" (castam::rt-constructor-unique-id value)) nil)
    (t (error "not a standard Bool constructor: ~S" value))))

(defun end-to-end-diagnostic (result)
  (unless (castam::diagnostic-p result)
    (error "expected diagnostic, got ~S" result))
  result)

(test end-to-end-acceptance-example
  (let* ((source "pairType = { answer: Int, label: String }

makePair: (Int, String) -> pairType =
  (answer, label) => { answer = answer, label = label }

answerOf: pairType -> Int = p => p.answer
pick: Bool -> String = flag =>
  if flag then makePair(42, \"yes\").label else \"no\"

main: () -> String = () => pick(True)")
         (checked (castam:check-source source)))
    (is (castam::checked-program-p checked))
    (is (= 5 (length (castam::checked-program-definitions checked))))
    (let ((value (castam:run-source source)))
      (is (castam::rt-string-p value))
      (is (equal "yes" (castam::rt-string-value value))))))

(test end-to-end-character-literals-and-primitive-type
  (let ((value (castam:run-source "main: () -> Char = () => 'a'")))
    (is (castam::rt-char-p value))
    (is (char= #\a (castam::rt-char-value value))))
  (let ((value (castam:run-source "main: () -> Char = () => '\\n'")))
    (is (castam::rt-char-p value))
    (is (char= #\NewLine (castam::rt-char-value value))))
  (let ((result (castam:check-source
                 "main: () -> Char = () => \"a\" as Char")))
    (is (eq :type-mismatch (castam::diagnostic-code result))))
  (let ((result (castam:check-source
                 "main: () -> String = () => 'a'")))
    (is (eq :type-mismatch (castam::diagnostic-code result))))
  (is (equal "\"a'b\""
             (stdlib-format-project
              "Str = import(\"std:string\")
main: () -> String = () => Str.fromChars(Str.toChars(\"a'b\"))")))
  (let ((value (castam:run-source
                "main: () -> Bool = () => 'a' == 'a' && 'a' < 'b'")))
    (is (eq t (end-to-end-boolean-value value)))))

(test end-to-end-entry-and-module-name
  (let ((value (castam:run-source
                "answer: () -> Int = () => 42"
                :entry "answer")))
    (is (castam::rt-integer-p value))
    (is (= 42 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () => 7"
                :module-name "demo")))
    (is (= 7 (castam::rt-integer-value value))))
  (is (eq :entry-not-found
          (castam::diagnostic-code
           (castam:run-source
            "main: () -> Int = () => 1"
            :entry "missing"))))
  (is (eq :entry-not-zero-arity
          (castam::diagnostic-code
           (end-to-end-diagnostic
            (castam:run-source
             "main: Int -> Int = x => x")))))
  (is (eq :entry-not-function
          (castam::diagnostic-code
           (end-to-end-diagnostic
            (castam:run-source
             "main: Int = 42"))))))

(test end-to-end-values-records-let-and-conditionals
  (let ((int (castam:run-source "main: () -> Int = () => 42")))
    (is (= 42 (castam::rt-integer-value int))))
  (let ((float (castam:run-source "main: () -> Float = () => 1.5")))
    (is (= 1.5 (castam::rt-float-value float))))
  (let ((string (castam:run-source
                 "main: () -> String = () => \"Castam\"")))
    (is (equal "Castam" (castam::rt-string-value string))))
  (let ((boolean (castam:run-source
                  "main: () -> Bool = () => False")))
    (is (eq nil (end-to-end-boolean-value boolean))))
  (let ((unit (castam:run-source "main: () -> Unit = () => {}")))
    (is (castam::rt-record-p unit))
    (is (null (castam::rt-record-slots unit))))
  (let ((record (castam:run-source
                 "pairType = { answer: Int, label: String }
main: () -> pairType = () => { answer = 42, label = \"ok\" }")))
    (is (castam::rt-record-p record))
    (is (equal "{42, \"ok\"}"
               (castam::oracle-format-value record))))
  (let ((value (castam:run-source
                "main: () -> Int = () => let @ = { x = 40, y = x } in y")))
    (is (= 40 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () => { x = 40, y = x }.y")))
    (is (= 40 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "pair = { x = 40, y = x }
main: () -> Int = () => pair.y")))
    (is (= 40 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () =>
  let @{ x, y } = { x = 20, y = 22 } in y")))
    (is (= 22 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () =>
  let z@ = { a = 1, b = 2 } in z.b")))
    (is (= 2 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () =>
  let z@ = { a = 1, b = 2 } in a")))
    (is (= 1 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () =>
  let z@ = { a = 1, b = 2 } in b")))
    (is (= 2 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () =>
  let @{ a @ x } = { x = 7 } in a")))
    (is (= 7 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "pick: ({ x: Int, y: Int }) -> Int = (@{ x, y }) => y
main: () -> Int = () => pick({ x = 19, y = 23 })")))
    (is (= 23 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "pick: Int -> Int = _ => 41
main: () -> Int = () => pick(0)")))
    (is (= 41 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "identity: ({ x: Int }) -> { x: Int } =
  (whole @ { x }) => whole
main: () -> Int = () => identity({ x = 5 }).x")))
    (is (= 5 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "main: () -> Int = () => let x = 7 else 99 in x")))
    (is (= 7 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "outer: Int = 5
main: () -> Int = () => let outer = 1 else outer in outer")))
    (is (= 1 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "@{ x, y } = { x = 10, y = 32 }
main: () -> Int = () => y")))
    (is (= 32 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "@{ x, y } = { x = 10, y = 32 }
main: () -> Int = () => x")))
    (is (= 10 (castam::rt-integer-value value))))
  (let ((value (castam:run-source
                "pick: Bool -> String = flag =>
  if flag then \"yes\" else \"no\"
main: () -> String = () => pick(False)")))
    (is (equal "no" (castam::rt-string-value value))))
  (let ((value (castam:run-source
                "main: () -> Bool = () => False && True")))
    (is (eq nil (end-to-end-boolean-value value))))
  (let ((value (castam:run-source
                "main: () -> Bool = () => True || False")))
    (is (eq t (end-to-end-boolean-value value))))
  (let ((value (castam:run-source
                "main: () -> Bool = () => !False")))
    (is (eq t (end-to-end-boolean-value value)))))

(test end-to-end-nested-records-and-projections
  (let* ((source "point = { x: Int, y: Int }
segment = { from: point, to: point }
make: () -> segment = () =>
  { from = { x = 1, y = 2 }, to = { x = 3, y = 4 } }
sumY: segment -> Int = s => s.to.y
main: () -> Int = () => sumY(make())")
         (value (castam:run-source source)))
    (is (= 4 (castam::rt-integer-value value)))))

(test end-to-end-type-errors-never-reach-runtime
  (dolist (source (list
                   "x: Int = \"Castam\""
                   "main: () -> Int = () => \"no\""
                   "main: () -> Int = () => unknown"
                   "main: () -> Bool = () => if 1 then True else False"
                   "main: () -> Int = () => let @ = { x = 1, x = 2 } in x"))
    (let ((result (castam:run-source source)))
      (is (castam::diagnostic-p result))
      (unless (castam::diagnostic-p result)
        (error "expected diagnostic for ~S" source))
      (is (not (eq :runtime (castam::diagnostic-phase result))))
      (is (keywordp (castam::diagnostic-code result)))))
  (let ((result (castam:run-source "main: () -> Int = () => 1")))
    (is (castam::rt-integer-p result)))
  (let ((erasure-result
          (castam:run-source
           "recType = { hidden: erase Int, keep: Int }
bad: recType -> Int = r => r.hidden
unused: () -> Int = () => 1"
           :entry "unused")))
    (is (castam::diagnostic-p erasure-result))
    (is (eq :erased-value-used-at-runtime
            (castam::diagnostic-code erasure-result)))))

(test end-to-end-check-source-parse-and-lex-diagnostics
  (let ((result (castam:check-source "main = ")))
    (is (castam::diagnostic-p result))
    (is (eq :parse-error (castam::diagnostic-code result)))
    (is (castam::diagnostic-span result)))
  (let ((result (castam:check-source "main = \"unterminated")))
    (is (castam::diagnostic-p result))
    (is (eq :lex-error (castam::diagnostic-code result)))
    (is (castam::diagnostic-span result)))
  (let ((result (castam:check-source "#")))
    (is (castam::diagnostic-p result))
    (is (eq :lex-error (castam::diagnostic-code result)))
    (is (equal "unexpected character '#'"
               (castam::diagnostic-message result)))
    (is (equal "#" (castam::diagnostic-source result))))
  (let ((result (castam:check-source "main: Int = \"Castam\"")))
    (is (castam::diagnostic-p result))
    (is (eq :type-mismatch (castam::diagnostic-code result)))
    (is (castam::diagnostic-span result))))

(test end-to-end-erased-arguments-are-not-evaluated
  (let* ((source "recType = { hidden: erase Int, keep: Int }
f: (n: erase Int, x: Int) -> Int = (n: erase Int, x: Int) => x
main: () -> Int = () =>
  f(({ hidden = 1, keep = 2 }).hidden, 9)")
         (value (castam:run-source source)))
    (is (castam::rt-integer-p value))
    (is (= 9 (castam::rt-integer-value value))))
  (let* ((source "idDep: (A: Type, x: A) -> A = (A, x) => x
main: () -> Int = () => idDep(Int, 42)")
         (value (castam:run-source source)))
    (is (= 42 (castam::rt-integer-value value)))))

(test end-to-end-public-package-exports
  (dolist (name '("CHECK-SOURCE" "RUN-SOURCE"
                  "DIAGNOSTIC-P" "DIAGNOSTIC-CODE"
                  "DIAGNOSTIC-MESSAGE" "DIAGNOSTIC-SPAN"))
    (multiple-value-bind (symbol status)
        (find-symbol name :castam)
      (declare (ignore symbol))
      (is (eq :external status)))))

(defun end-to-end-error-code (result)
  (castam::diagnostic-code (end-to-end-diagnostic result)))

(test end-to-end-choice-recursion-and-patterns
  (let* ((source "plusLocal: (Nat, Nat) -> Nat
plusLocal <- (@Z, b) => b
            <| (@S(a), b) => S(plusLocal(a, b))
main: () -> Nat = () => plusLocal(S(Z), S(S(Z)))")
         (value (castam:run-source source)))
    (is (castam::rt-nat-p value))
    (is (= 3 (castam::rt-nat-value value)))
    (is (equal "3" (castam::oracle-format-value value))))
  (let* ((source "IntList <- choice { Nil, Cons(Int, IntList) }
lenIntList: IntList -> Nat
lenIntList <- (@Nil) => Z
            <| (@Cons(_, cdr)) => S(lenIntList(cdr))
main: () -> Nat = () => lenIntList(Cons(1, Cons(2, Nil)))")
         (value (castam:run-source source)))
    (is (equal "2" (castam::oracle-format-value value))))
  (let* ((source "LocalMaybe = choice { Some(Int), None }
PairRec = { a: LocalMaybe, b: LocalMaybe }
main: () -> Int = () =>
  let @{ @Some(x) = a, @None = b } =
    ({ a = Some(5), b = None } as PairRec) else 0 in x")
         (value (castam:run-source source)))
    (is (= 5 (castam::rt-integer-value value))))
  (let* ((source "LocalMaybe = choice { Some(Int), None }
main: () -> Int = () =>
  let @Some(n) = (None as LocalMaybe) else 12 in n")
         (value (castam:run-source source)))
    (is (= 12 (castam::rt-integer-value value))))
  (let* ((source "LocalMaybe = choice { Some(Int), None }
f: LocalMaybe -> Int = (@Some(x)) => x
main: () -> Int = () => f(None)"))
    (is (eq :non-exhaustive-pattern
            (end-to-end-error-code (castam:run-source source)))))
  (let ((missing-let (castam:run-source
                      "LocalMaybe = choice { Some(Int), None }
main: () -> Int = () => let @Some(x) = (None as LocalMaybe) in x"))
        (missing-top (castam:run-source
                      "LocalMaybe = choice { Some(Int), None }
@Some(x) = (None as LocalMaybe)")))
    (is (eq :non-exhaustive-pattern
            (end-to-end-error-code missing-let)))
    (is (eq :non-exhaustive-pattern
            (end-to-end-error-code missing-top))))
  (let ((reordered (castam:run-source
                    "A = choice { X, Y(Int) }
B = choice { Y(Int), X }
g: A -> Int = (@X) => 0 <| (@Y(n)) => n
main: () -> Int = () => g((Y(8) as B))"))
        (mixed (castam:run-source
                "A = newtype choice { One }
B = newtype choice { Two }
main: () -> A = () => (Two as B)"))
        (duplicate (castam:run-source
                    "A = newtype choice { newtype C }
B = newtype choice { newtype C }"))
        (non-positive (castam:run-source
                       "Bad <- choice { Mk(Bad -> Int) }")))
    (is (= 8 (castam::rt-integer-value reordered)))
    (is (eq :type-mismatch (end-to-end-error-code mixed)))
    (is (eq :duplicate-constructor
            (end-to-end-error-code duplicate)))
    (is (eq :non-positive-recursive-type
            (end-to-end-error-code non-positive))))
  (let ((cycle (castam:run-source
                "x: Int
x <- x
main: () -> Int = () => x"))
        (single (castam:run-source
                 "Wrap = choice { W(Int) }
main: () -> Int = () => let @W(x) = (W(4) as Wrap) in x")))
    (is (eq :recursive-value-cycle
            (end-to-end-error-code cycle)))
    (is (= 4 (castam::rt-integer-value single)))))

(test end-to-end-mutual-and-bool-constructors
  (let* ((source "c = mutual {
  even: Nat -> Bool
  even <- (@Z) => True
       <| (@S(k)) => odd(k)

  odd: Nat -> Bool
  odd <- (@Z) => False
      <| (@S(k)) => even(k)
}
main: () -> Bool = () => c.even(S(S(S(S(Z)))))")
         (value (castam:run-source source)))
    (is (castam::rt-constructor-p value))
    (is (equal "std:True" (castam::rt-constructor-unique-id value))))
  (let* ((source "not: Bool -> Bool =
  (@True) => False
  <| (@False) => True
main: () -> Bool = () => not(False)")
         (value (castam:run-source source)))
    (is (equal "std:True" (castam::rt-constructor-unique-id value))))
  (let ((source "main: () -> Bool = () => !(True && False) || False"))
    (is (equal "std:True"
               (castam::rt-constructor-unique-id
                (castam:run-source source))))))

(test end-to-end-qol-let-constructors-and-else-handler
  ;; let pat: Type = expr in body
  (is (= 42
         (castam::rt-integer-value
          (castam:run-source
           "main: () -> Int = () =>
  let @Some(n): Maybe(Int) = Some(41) else 0 in
  n + 1"))))
  ;; Lexical-scope unambiguous constructor inference
  (is (= -2
         (castam::rt-integer-value
          (castam:run-source
           "IdBounds = choice { MkIdBounds(Int, Int) }
main: () -> Int = () =>
  let b = MkIdBounds(-1, -1) in
  match (b) { (@MkIdBounds(lo, hi)) => lo + hi }"))))
  (is (= 42
         (castam::rt-integer-value
          (castam:run-source
           "main: () -> Int = () =>
  let xs = Cons(10, Cons(32, Nil)) in
  match (xs) {
    (@Cons(a, @Cons(b, @Nil))) => a + b,
    _ => 0
  }"))))
  ;; else! section handler `_`
  (let ((ok-res
          (castam:run-source
           "f: Result(Int, String) -> Result(Int, String)
f = r => let @Ok(n) = r else! `_` in Ok(n + 1)
main: () -> Int = () =>
  match (f(Ok(41))) { (@Ok(n)) => n, (@Err(_)) => 0 }"))
        (err-res
          (castam:run-source
           "f: Result(Int, String) -> Result(Int, String)
f = r => let @Ok(n) = r else! `_` in Ok(n + 1)
main: () -> String = () =>
  match (f(Err(\"oops\"))) { (@Ok(_)) => \"ok\", (@Err(e)) => e }")))
    (is (= 42 (castam::rt-integer-value ok-res)))
    (is (equal "oops" (castam::rt-string-value err-res)))))
