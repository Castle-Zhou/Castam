(in-package #:castam-tests)

(in-suite castam-unit-tests)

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
import impl \"src/util\"

export { main }
"
             (format-ok "import(\"src/util\")
import impl \"src/util\"
export { main = main }"))))

(test format-branch-alignment
  (is (equal "rows = @Nil => Nil <| @Cons(x, xs) => Cons(x, xs)

f <- @Z => Z <| @S(k) => S(k)
"
             (format-ok "rows = (@Nil) => Nil
<| (@Cons(x, xs)) => Cons(x, xs)
f <- (@Z) => Z
<| (@S(k)) => S(k)")))
  (is (equal "parseLine: ReadLine -> Maybe(Int) =
  @Line(text) => intParse(text)
  <| @Eof => None
  <| @Failed(_) => None
"
             (format-ok "parseLine: ReadLine -> Maybe(Int) = (@Line(text)) => intParse(text) <| (@Eof) => None <| (@Failed(_)) => None")))
  (is (equal "eval <-
  @Lit(n) => Ok(n)
  <| @Negate(e) =>
    eval(e) |> (
      @Err(message) => Err(message)
      <| @Ok(value) => Ok(-value)
    )
"
             (format-ok "eval <- (@Lit(n)) => Ok(n)
     <| (@Negate(e)) =>
       eval(e) |> (
         (@Err(message)) => Err(message)
         <| (@Ok(value)) => Ok(-value)
       )")))
  (is (equal "g = x =>
  x |> (
    @None => None
    <| @Some(y) => Some(y)
  )
"
             (format-ok "g = (x) => x |> ( (@None) => None <| (@Some(y)) => Some(y) )")))
  (is (equal "open = w => w |> (@PureClosed(log) => PureOpen(Cons(\"open\", log)))
"
             (format-ok "open = w => w |> ( (@PureClosed(log)) => PureOpen(Cons(\"open\", log)) )"))))

(test format-implicit-grouped-branches
  (let ((source "valueOf <- <A: Type>(
  @FTVal(x) => Some(x)
  <| @FTNode2(_, _) => None
  <| @FTNode3(_, _, _) => None
)
"))
    (let ((formatted (format-ok source)))
      (is (equal source formatted))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted)))))
  (let* ((source "f <- <A: Type>() => ((@Some(x)) => Some(x) <| (@None) => None)")
         (formatted (format-ok source)))
    (is (search "<A: Type>() =>" formatted))
    (is (format-source-ast-equal-p source))
    (is (string= formatted (format-ok formatted)))))

(test format-impl-blocks-and-width
  (is (equal "impl Eq(Entry) = {
  eq = (a, b) => a.dist == b.dist
}

impl Empty = {}
"
             (format-ok "impl Eq(Entry) = { eq = (a, b) => a.dist == b.dist }
impl Empty = {}")))
  (is (equal "impl Ord(Entry) = {
  less = (a, b) =>
    if a.dist == b.dist then a.vertex < b.vertex else a.dist < b.dist
}
"
             (format-ok "impl Ord(Entry) = { less = (a, b) => if a.dist == b.dist then a.vertex < b.vertex else a.dist < b.dist }")))
  (is (equal "impl <A: Type | Eq(A)> Eq(List(A)) = {
  eq = (@Nil, @Nil) => True <| _ => False
}
"
             (format-ok "impl <A: Type | Eq(A)> Eq(List(A)) = { eq = (@Nil, @Nil) => True <| _ => False }"))))

(test format-oracle-declarations
  (is (equal "Reader: Type = oracle
"
             (format-ok "Reader: Type = oracle")))
  (is (equal "f: Int -> Int
f = oracle
"
             (format-ok "f: Int -> Int
f = oracle"))))

(test format-branch-body-parentheses
  (let ((source "rows = (n, rows) =>
  rows |> (
    (@Cons(row, rest)) => (if n == 0 then row else rowAt(n - 1, rest))
    <| (@Nil) => Nil
  )

f <- (@Z) => (let x = 1 in x)
   <| (@S(k)) => k"))
    (let ((formatted (format-ok source)))
      (is (search "@Cons(row, rest) => if n == 0 then row else rowAt(n - 1, rest)" formatted))
      (is (not (search "(if n == 0" formatted)))
      (is (not (search "(let x = 1 in" formatted)))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted)))))
  (let ((source "items <- <A: Type>(
  (@Nil) => Nil
  <| (@Cons(x, xs)) => xs
)"))
    (let ((formatted (format-ok source)))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted))))))

(test format-function-type-and-pattern-parentheses
  (is (equal "id: Int -> Int = x => x

apply: (Int -> Int) -> Int = f => f(1)

named: (x: Int) -> Int = x => x

two: (Int, Int) -> Int = (a, b) => a + b

main: affine OSWorld(Ready) -> affine OSWorld(Done) = w => w
"
             (format-ok "id: (Int) -> Int = x => x
apply: (Int -> Int) -> Int = f => f(1)
named: (x: Int) -> Int = x => x
two: (Int, Int) -> Int = (a, b) => a + b
main: (affine OSWorld(Ready)) -> affine OSWorld(Done) = w => w")))
  (let ((formatted (format-ok "p = (@Some(x)) => x
q = (whole @ { x, y }) => whole
r = (whole @ Some(x)) => whole")))
    (is (search "p = @Some(x) => x" formatted))
    (is (search "q = (whole @ { x, y }) => whole" formatted))
    (is (search "r = (whole @ Some(x)) => whole" formatted))
    (is (format-source-ast-equal-p "p = (@Some(x)) => x
q = (whole @ { x, y }) => whole
r = (whole @ Some(x)) => whole")))
  (is (equal "dequeItems: <A: Type>(Deque(A)) -> List(A)
"
             (format-ok "dequeItems: <A: Type>(Deque(A)) -> List(A)")))
  (is (equal "annotated = (x: Int) => x

wildcard = _ => False

implicit = <A: Type>(x) => x
"
             (format-ok "annotated = (x: Int) => x
wildcard = _ => False
implicit = <A: Type>(x) => x"))))

(test format-choice-layout
  (is (equal "Digit = choice {
  One,
  Two,
  Three
}
"
             (format-ok "Digit = choice { One, Two, Three }")))
  (is (equal "Pair = choice { Yes, No }
"
             (format-ok "Pair = choice { Yes, No }")))
  (is (equal "f = x => choice {
  A,
  B,
  C
}
"
             (format-ok "f = (x) => choice { A, B, C }")))
  (is (format-source-ast-equal-p
       "Digit = choice { One, Two, Three }")))

(test format-comment-block-spacing
  (is (equal "// file comment

x: Int = 1
"
             (format-ok "// file comment

x: Int = 1")))
  (is (equal "// attached
x: Int = 2
"
             (format-ok "// attached
x: Int = 2"))))

(test format-export-combinations
  (is (equal "export {
  name = \"hello\",
  root = \".\",
  main = \"src/main.ctm\",
  entry = \"main\"
}
"
             (format-ok "export { name = \"hello\", root = \".\", main = \"src/main.ctm\", entry = \"main\" }")))
  (is (equal "export { main }
"
             (format-ok "export { main = main }")))
  (is (equal "export { Color, describe }
"
             (format-ok "export { Color, describe }")))
  (is (equal "r = { x = 1, y = 2, z = 3 }
"
             (format-ok "r = { x = 1, y = 2, z = 3 }")))
  (is (equal "export {
  name = \"hello\",
  root = \".\"
}

export impl \"src/util/color\"
"
             (format-ok "export {
  name = \"hello\",
  root = \".\"
}
export impl \"src/util/color\"")))
  (is (equal "export { main }
export impl \"src/util/color\"
"
             (format-ok "export { main }
export impl \"src/util/color\""))))

(test format-lambda-hugs-delimited-bodies
  (is (equal "main: () -> List(Result(Int, String)) = () => [
  eval(Plus(Lit(40), Lit(2))),
  eval(Times(Plus(Lit(3), Lit(4)), Negate(Lit(6)))),
  eval(Divide(Lit(9), Lit(0)))
]
"
             (format-ok "main: () -> List(Result(Int, String)) = () => [eval(Plus(Lit(40), Lit(2))), eval(Times(Plus(Lit(3), Lit(4)), Negate(Lit(6)))), eval(Divide(Lit(9), Lit(0)))]")))
  (is (equal "main = () => [1, 2, 3]
"
             (format-ok "main = () => [1, 2, 3]")))
  (is (format-source-ast-equal-p
       "main: () -> List(Result(Int, String)) = () => [eval(Plus(Lit(40), Lit(2))), eval(Times(Plus(Lit(3), Lit(4)), Negate(Lit(6)))), eval(Divide(Lit(9), Lit(0)))]")))

(test format-if-layout
  (is (equal "x = if b then 1 else 2
"
             (format-ok "x = if b then 1 else 2")))
  (is (equal "f = if y == 0 then
  Nil
else
  [repeat(x, \"/ \\\\_\"), repeat(x, \"\\\\_/ \"), hexagons(x, y - 1)]
"
             (format-ok "f = if y == 0 then Nil else [repeat(x, \"/ \\\\_\"), repeat(x, \"\\\\_/ \"), hexagons(x, y - 1)]")))
  ;; Prefer breaking if/then/else before breaking inside record/update branches
  (let ((source "advance = (c: Char, lexer: LexState) => if c == '\\n' then { ...lexer, line = lexer.line + 1, col = 0 } else { ...lexer, col = lexer.col + 1 }"))
    (is (equal "advance = (c: Char, lexer: LexState) =>
  if c == '\\n' then
    { ...lexer, line = lexer.line + 1, col = 0 }
  else
    { ...lexer, col = lexer.col + 1 }
"
               (format-ok source))))
  (let ((source "x = (c) => if c then { aaaaaaaaaa = 1, bbbbbbbbbb = 2, cccccccccc = 3, dddddddddd = 4 } else { eeeeeeeeee = 5, ffffffffff = 6, gggggggggg = 7 }"))
    (let ((formatted (format-ok source)))
      (is (search "if c then
    {" formatted))
      (is (search "  else
    { eeeeeeeeee = 5, ffffffffff = 6, gggggggggg = 7 }" formatted))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted))))))

(test format-expressions-and-delimiters
  (let ((source "Choice = choice { A, B(Int, String) }
Rec = { x: Int, y: String }
f: (Int) -> Int = (x) => let y = x + 1 in if y > 0 then y else -y
arr: List(Int) = [1,2,3]
g = (x) => { a = x, b = x + 1 }"))
    (is (equal "Choice = choice { A, B(Int, String) }

Rec = { x: Int, y: String }

f: Int -> Int = x =>
  let y = x + 1 in
  if y > 0 then y else -y

arr: List(Int) = [1, 2, 3]

g = x => { a = x, b = x + 1 }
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

f = x =>
  // inner
  x + 1
"
               formatted))
    (is (format-source-ast-equal-p source))
    (is (string= formatted (format-ok formatted))))
  (let* ((doc-source "/*!
 * @file Search utilities
 * @module std:search
 */

/**
 * Finds first match
 * @param 0(x) Input value
 * @returns Same value
 */
id: Int -> Int = x => x

MyList <- (A: Type) => choice {
  /** Empty list */
  MyNil,

  /**
   * Non-empty node
   * @param 0(car) First element
   * @param 1(cdr) Rest
   */
  MyCons(A, MyList(A))
}
")
         (formatted (format-ok doc-source)))
    (is (equal doc-source formatted))
    (is (string= formatted (format-ok formatted))))
  ;; Misaligned doc-comment stars inside mutual block are normalized to 1-space alignment
  (let* ((misaligned "mutual {
  /**
  *
  *   - nested
  */
  A = choice { MkA }
}
")
         (expected "mutual {
  /**
   *
   *   - nested
   */
  A = choice { MkA }
}
")
         (formatted (format-ok misaligned)))
    (is (equal expected formatted))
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
impl Eq(Color) = {
  eq = (@Red, @Red) => True
    <| (@Green, @Green) => True
    <| _ => False
}"
                   "PI = 3.14159
pair: { x: Int, y: Int } = { x = 1, y = 2 }
nested = ({ x = 1, y = pair }).y
holes = ?
named = ?todo"))
    (let ((formatted (format-ok source)))
      (is (format-source-ast-equal-p source))
      (is (string= formatted (format-ok formatted))))))

(test format-do-block-and-let-bang
  (let ((source "main: affine IO -> { result: Unit, io: affine IO } = io => do (io) { let! _ = os.print(\"a\", io) in os.print(\"b\", io) }"))
    (is (equal "main: affine IO -> { result: Unit, io: affine IO } = io =>
  do (io) {
    let! _ = os.print(\"a\", io) in
    os.print(\"b\", io)
  }
"
               (format-ok source)))
    (is (format-source-ast-equal-p source))
    (let ((formatted (format-ok source)))
      (is (string= formatted (format-ok formatted))))))

(test format-branch-chain-comments
  (let ((source "f = (@A) => 1 // tail
  <| (@B) => 2"))
    (is (equal "f =
  @A => 1 // tail
  <| @B => 2
"
               (format-ok source)))
    (is (format-source-ast-equal-p source))
    (let ((formatted (format-ok source)))
      (is (string= formatted (format-ok formatted))))))

(test format-let-else-handler-and-refutable-let-bang
  (let ((source "main: affine IO -> { result: Unit, io: affine IO } = io => do (io) { let! @Line(text) = os.readLine(io) else! ((@Eof) => os.print(\"eof\", io) <| (@Failed(err)) => os.print(\"failed\", io)) in os.print(text, io) }"))
    (is (format-source-ast-equal-p source))
    (let ((formatted (format-ok source)))
      (is (search "else!" formatted))
      (is (string= formatted (format-ok formatted)))))
  (let ((source "main: Bool = let y = True in let x = False else !y in x"))
    (is (format-source-ast-equal-p source))
    (is (search "else !y" (format-ok source)))))

(test format-match-and-else-block
  (let ((source "f = (xs) => match (xs) { (@Nil) => 0, (whole @ Cons(h, t)) => h }"))
    (is (equal "f = xs =>
  match (xs) {
    @Nil => 0,
    (whole @ Cons(h, t)) => h
  }
"
               (format-ok source)))
    (is (format-source-ast-equal-p source))
    (let ((formatted (format-ok source)))
      (is (string= formatted (format-ok formatted)))))
  (let ((source "g = (a, b) => match (a, b) { (@Nil, _) => 0, (@Cons(x, _), @Cons(y, _)) => x + y }"))
    (is (equal "g = (a, b) =>
  match (a, b) {
    (@Nil, _) => 0,
    (@Cons(x, _), @Cons(y, _)) => x + y
  }
"
               (format-ok source)))
    (is (format-source-ast-equal-p source)))
  (let ((source "h = io => do (io) { let! @Line(text) = os.readLine(io) else! { (@Eof) => os.print(\"eof\", io), (@Failed(err)) => os.print(\"failed\", io) } in os.print(text, io) }"))
    (is (format-source-ast-equal-p source))
    (let ((formatted (format-ok source)))
      (is (search "else! {" formatted))
      (is (search "@Eof =>" formatted))
      (is (string= formatted (format-ok formatted)))))
  (let ((source "digitValue = c => if c == 'I' then Some(1) else if c == 'V' then Some(5) else if c == 'X' then Some(10) else if c == 'D' then Some(500) else if c == 'M' then Some(1000) else None"))
    (is (equal "digitValue = c =>
  if c == 'I' then
    Some(1)
  else if c == 'V' then
    Some(5)
  else if c == 'X' then
    Some(10)
  else if c == 'D' then
    Some(500)
  else if c == 'M' then
    Some(1000)
  else
    None
"
               (format-ok source)))
    (is (format-source-ast-equal-p source))))

(test format-import-bindings-stay-adjacent-to-import-impl
  (is (equal "Q @ { Queue } = import(\"std:queue\")
import impl \"std:queue\"
M = import(\"std:map\")
import impl \"std:map\"
"
             (format-ok "Q @ { Queue } = import(\"std:queue\")
import impl \"std:queue\"
M = import(\"std:map\")
import impl \"std:map\""))))

(test format-infix-operator-breaks
  (is (equal "dotRowCol: (Matrix, Fin(3), Matrix, Fin(3)) -> Int
dotRowCol = (a, i, b, j) =>
  cellAt(a, i, 0) * cellAt(b, 0, j)
    + cellAt(a, i, 1) * cellAt(b, 1, j)
    + cellAt(a, i, 2) * cellAt(b, 2, j)
"
             (format-ok "dotRowCol: (Matrix, Fin(3), Matrix, Fin(3)) -> Int
dotRowCol = (a, i, b, j) =>
  cellAt(a, i, 0) * cellAt(b, 0, j) + cellAt(a, i, 1) * cellAt(b, 1, j) + cellAt(a, i, 2) * cellAt(b, 2, j)
")))
  (is (equal "x = superLongFunctionName(aaaaaaaaaaaaaaa, bbbbbbbbbbbbbbb)
  * anotherLongFunctionName(ccccccccccccccc, ddddddddddddddd)
  + extraTerm(eeeeeeeeeeeee)
"
             (format-ok "x = superLongFunctionName(aaaaaaaaaaaaaaa, bbbbbbbbbbbbbbb) * anotherLongFunctionName(ccccccccccccccc, ddddddddddddddd) + extraTerm(eeeeeeeeeeeee)")))
  (let ((source "y = a && bbbbbbbbbbbbbbbbbbbbbbbb && cccccccccccccccccccccc && ddddddddddddddddddd
"))
    (is (equal "y = a
  && bbbbbbbbbbbbbbbbbbbbbbbb
  && cccccccccccccccccccccc
  && ddddddddddddddddddd
"
               (format-ok source)))
    (is (format-source-ast-equal-p source)))
  (is (equal "plus = a + b
"
             (format-ok "plus = a + b"))))

(test format-rewrite-block
  (let* ((source "f <-
  (@S(k), m) => rewrite { plusComm(k, m), plusS(m, k), Refl }
g <-
  (@S(k), m) => rewrite { plusComm(plus(k, m), secondArgument), plusS(secondArgument, plus(k, m)), Refl, }
")
         (formatted (format-ok source)))
    (is (search "rewrite { plusComm(k, m), plusS(m, k), Refl }" formatted))
    (is (search "rewrite {
    plusComm(plus(k, m), secondArgument),
    plusS(secondArgument, plus(k, m)),
    Refl
  }" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-top-level-proof-block
  (let* ((source "inc: (n: Nat) -> Nat
inc = (n) => S(n)

proof inc = {
  ensures: Equal(result, S(n)) = Refl,
  ensures (r): Equal(r, S(n))
} where {
  helper: (n: Nat) -> Equal(inc(n), S(n))
  helper = (n) => Refl
}
")
         (formatted (format-ok source)))
    (is (search "proof inc = {" formatted))
    (is (search "ensures: Equal(result, S(n)) = Refl" formatted))
    (is (search "ensures (r): Equal(r, S(n))" formatted))
    (is (search "} where {" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-constructor-proof-and-pattern
  (let* ((source "Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}

f = (p) =>
  p |> (
    (@Even(h) proof { eq }) => h
    <| (@Odd(h)) => h
  )
")
         (formatted (format-ok source)))
    (is (search "Even(half: Nat) proof { Equal(plus(half, half), n) }" formatted))
    (is (search "@Even(h) proof { eq } => h" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-top-level-proof-block
  (let* ((source "inc: (n: Nat) -> Nat
inc = (n) => S(n)

proof inc = {
  ensures: Equal(result, S(n)) = Refl,
  ensures (r): Equal(r, S(n))
} where {
  helper: (n: Nat) -> Equal(inc(n), S(n))
  helper = (n) => Refl
}
")
         (formatted (format-ok source)))
    (is (search "proof inc = {" formatted))
    (is (search "ensures: Equal(result, S(n)) = Refl" formatted))
    (is (search "ensures (r): Equal(r, S(n))" formatted))
    (is (search "} where {" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-record-spread-update
  (let* ((source "x = { ...base, width = 10, align = Left }
")
         (formatted (format-ok source)))
    (is (equal source formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "copy = { ...base }
")
         (formatted (format-ok source)))
    (is (equal source formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "x = {
  // keep base
  ...base,
  // override width
  width = 10
}
")
         (formatted (format-ok source)))
    (is (search "// keep base" formatted))
    (is (search "...base" formatted))
    (is (search "// override width" formatted))
    (is (search "width = 10" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "f = base => {
  ...base,
  width = 10,
  precision = 2,
  align = Left,
  padding = \"0\",
  prefix = True
}
")
         (formatted (format-ok source)))
    (is (search "f = base => {" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-record-as-and-trailing-suffix-fit
  (let* ((source "left = z =>
  Some({ left = ls, focus = l, right = Cons(parts.focus, parts.right) } as ListZipper(A))
")
         (formatted (format-ok source)))
    (is (equal "left = z =>
  Some(
    {
      left = ls,
      focus = l,
      right = Cons(parts.focus, parts.right)
    } as ListZipper(A)
  )
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-function-type-hug-and-multiline-params
  (let* ((source "readerReadAllLines: (affine Reader, affine IO) -> { result: Result(List(String), IOError), reader: affine Reader, io: affine IO } = oracle
")
         (formatted (format-ok source)))
    (is (equal "readerReadAllLines: (affine Reader, affine IO) -> {
  result: Result(List(String), IOError),
  reader: affine Reader,
  io: affine IO
} = oracle
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "chain: <A: Type, x: A, y: A, z: A, w: A>(p: Equal(x, y), q: Equal(y, z), r: Equal(z, w)) -> Equal(x, w)
")
         (formatted (format-ok source)))
    (is (equal "chain: <A: Type, x: A, y: A, z: A, w: A>(
  p: Equal(x, y),
  q: Equal(y, z),
  r: Equal(z, w)
) -> Equal(x, w)
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "osOpenAppend: (String, affine IO) -> { result: OpenWriterResult, io: affine IO } = oracle
")
         (formatted (format-ok source)))
    (is (search "-> {" formatted))
    (is (search "} = oracle" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-let-else-breaks-before-else
  (let* ((source "f = () =>
  let @Some(parent) = search(toList(dictionary), targetWord, initialState) else \"no path found\" in
  parent
")
         (formatted (format-ok source)))
    (is (equal "f = () =>
  let @Some(parent) = search(toList(dictionary), targetWord, initialState)
    else \"no path found\" in
  parent
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-let-bang-else-pattern-not-split
  (let* ((source "f = (world, io, path) =>
  do (io) {
    let! @OpenedReader(reader) = os.openRead(path, io) else! @OpenReaderFailed(err) => failWith(world, io, \"cannot read \" + path + \": \" + show(err)) in
    reader
  }
")
         (formatted (format-ok source)))
    (is (not (search "@OpenReaderFailed(
" formatted)))
    (is (search "@OpenReaderFailed(err) =>" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-implicit-and-interface-constrained-headers
  (let* ((source "wfRecAccUnfold: <A: Type, R: (A, A) -> Type, B: A -> Type, C: (A, B(A)) -> Type>(x: A) -> Type
")
         (formatted (format-ok source)))
    (is (equal "wfRecAccUnfold: <
  A: Type,
  R: (A, A) -> Type,
  B: A -> Type,
  C: (A, B(A)) -> Type
>(x: A) -> Type
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "longConstraintFn: <FirstType: Type, SecondType: Type, ThirdType: Type | Eq(FirstType) & Ord(SecondType) & Eq(ThirdType)>(FirstType, SecondType) -> Bool
")
         (formatted (format-ok source)))
    (is (equal "longConstraintFn: <
  FirstType: Type,
  SecondType: Type,
  ThirdType: Type
  | Eq(FirstType)
  & Ord(SecondType)
  & Eq(ThirdType)
>(FirstType, SecondType) -> Bool
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "Ord = interface (A: Type | Eq(A)) => { less: (A, A) -> Bool }
")
         (formatted (format-ok source)))
    (is (equal source formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-implicit-application-indentation
  (let* ((source "f = (graph, formatDist) =>
  let text = Str.join(mapList<Pair(Int, Int), String>(MapM.toList<Int, Int>(dijkstra(graph, 0)), formatDist), \", \") in
  text
")
         (formatted (format-ok source)))
    (is (equal "f = (graph, formatDist) =>
  let text = Str.join(
    mapList<Pair(Int, Int), String>(
      MapM.toList<Int, Int>(dijkstra(graph, 0)),
      formatDist
    ),
    \", \"
  ) in
  text
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "x = someVeryLongGenericFunction<VeryLongFirstTypeArgument, VeryLongSecondTypeArgument>(value)
")
         (formatted (format-ok source)))
    (is (equal "x = someVeryLongGenericFunction<
  VeryLongFirstTypeArgument,
  VeryLongSecondTypeArgument
>(value)
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-toplevel-mutual-block
  (let* ((source "mutual {
  Binder = { ty: CoreTerm }
  CoreTerm <- choice { Pi(List(Binder)), Leaf }
  impl Eq(Binder) = {
    eq = (a, b) => True
  }
}
")
         (formatted (format-ok source)))
    (is (stringp formatted))
    ;; No commas separating top-level mutual items
    (is (null (search "}," formatted)))
    ;; Multi-line / distinct top-level items inside mutual are separated cleanly
    (is (search "mutual {
  Binder = { ty: CoreTerm }" formatted))
    ;; Idempotent & AST-preserving
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-single-record-or-sequence-arg-hugs-parens
  (let* ((source "f = (st, acc, rest) =>
  Ok({ value = fromChars(reverse(acc)), state = lexerAdvance('\"', { ...st, chars = rest }) })
")
         (formatted (format-ok source)))
    (is (equal "f = (st, acc, rest) =>
  Ok({
    value = fromChars(reverse(acc)),
    state = lexerAdvance('\"', { ...st, chars = rest })
  })
"
               formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))

(test format-let-type-annotation
  (let* ((source "f = () => let x: Maybe(Int) = None in x
")
         (formatted (format-ok source)))
    (is (search "let x: Maybe(Int) = None in" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source)))
  (let* ((source "g = io => do (io) { let! @Line(text): ReadLine = os.readLine(io) else! _ => os.print(\"eof\", io) in os.print(text, io) }
")
         (formatted (format-ok source)))
    (is (search "let! @Line(text): ReadLine = os.readLine(io)" formatted))
    (is (equal formatted (format-ok formatted)))
    (is (format-source-ast-equal-p source))))
