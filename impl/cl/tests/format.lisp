(in-package #:castam-tests)

(defun format-ok (source)
  (let ((result (castam:format-source source)))
    (when (castam::diagnostic-p result)
      (error "unexpected diagnostic ~A: ~A"
             (castam::diagnostic-code result)
             (castam::diagnostic-message result)))
    result))

(defun format-source-ast-equal-p (source)
  (let* ((formatted (format-ok source))
         (original-ast (castam::surface-ast->s-expression
                        (castam::parse-program-raw source)))
         (formatted-ast (castam::surface-ast->s-expression
                         (castam::parse-program-raw formatted))))
    (equal original-ast formatted-ast)))

(test format-top-level-layout-and-signatures
  (is (equal "x = 1

y: Int
y = 2

z: Int = 3
"
             (format-ok "x = 1
y: Int
y = 2
z: Int = 3")))
  (is (equal "import(\"src/util\")
importImpl \"src/util\"

export { main }
"
             (format-ok "import(\"src/util\")
importImpl \"src/util\"
export { main = main }"))))

(test format-branch-alignment
  (is (equal "rows = (@Nil) => Nil
    <| (@Cons(x, xs)) => Cons(x, xs)

f <- (@Z) => Z
  <| (@S(k)) => S(k)
"
             (format-ok "rows = (@Nil) => Nil
<| (@Cons(x, xs)) => Cons(x, xs)
f <- (@Z) => Z
<| (@S(k)) => S(k)")))
  (is (equal "g = (x) =>
  x |> (
    (@None) => None
    <| (@Some(y)) => Some(y)
  )
"
             (format-ok "g = (x) => x |> ( (@None) => None <| (@Some(y)) => Some(y) )"))))

(test format-expressions-and-delimiters
  (let ((source "Choice = choice { A, B(Int, String) }
Rec = { x: Int, y: String }
f: (Int) -> Int = (x) => let y = x + 1 in if y > 0 then y else -y
arr: List(Int) = [1,2,3]
g = (x) => { a = x, b = x + 1 }"))
    (is (equal "Choice = choice { A, B(Int, String) }

Rec = { x: Int, y: String }

f: (Int) -> Int = (x) =>
  let y = x + 1 in
  if y > 0 then y else -y

arr: List(Int) = [1, 2, 3]

g = (x) => { a = x, b = x + 1 }
"
               (format-ok source)))
    (is (format-source-ast-equal-p source))
    (is (string= (format-ok source) (format-ok (format-ok source))))))

(test format-comments-and-documentation
  (let* ((source "// top comment
/** doc */
x: Int = 1 // trailing
/* block
   comment */
y = [
  1, // one
  /* two */ 2
]
f = (x) =>
  // inner
  x + 1")
         (formatted (format-ok source)))
    (is (equal "// top comment
/** doc */
x: Int = 1 // trailing

/* block
   comment */
y = [
  1, // one
  /* two */
  2
]

f = (x) =>
  // inner
  x + 1
"
               formatted))
    (is (format-source-ast-equal-p source))
    (is (string= formatted (format-ok formatted)))))

(test format-rejects-syntax-errors
  (let ((result (castam:format-source "x = ")))
    (is (castam::diagnostic-p result))
    (is (eq :parse-error (castam::diagnostic-code result))))
  (let ((result (castam:format-source "/* unterminated")))
    (is (castam::diagnostic-p result))
    (is (eq :lex-error (castam::diagnostic-code result)))
    (is (search "unterminated block comment"
                (castam::diagnostic-message result)))))

(test format-idempotence-and-ast-equivalence
  (dolist (source (list
                   "f: <A: Type | Eq(A)>(A, A) -> Bool =
  <A>(x, y) => x == y"
                   "Color = choice { Red, Green, Blue }
Eq(Color) = impl {
  eq = (@Red, @Red) => True
    <| (@Green, @Green) => True
    <| _ => False
}"
                   "PI = 3.14159
pair: { x: Int, y: Int } = { x = 1, y = 2 }
nested = ({ x = 1, y = pair }).y
holes = ?"))
    (let ((formatted (format-ok source)))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted))))))
