(in-package #:castam-tests)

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
    (is (eq nil (castam::rt-boolean-value boolean))))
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
    (is (eq nil (castam::rt-boolean-value value))))
  (let ((value (castam:run-source
                "main: () -> Bool = () => True || False")))
    (is (eq t (castam::rt-boolean-value value))))
  (let ((value (castam:run-source
                "main: () -> Bool = () => !False")))
    (is (eq t (castam::rt-boolean-value value)))))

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
    (is (eq :erased-field-projection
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
