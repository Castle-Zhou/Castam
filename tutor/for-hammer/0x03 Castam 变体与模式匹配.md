# 0x03 Castam 变体与模式匹配

## 变体类型

在组合类型中，所有的键都会被使用。但有些值只需要是几种情况中的一种，一个整数要么有值，要么没有。一个形状要么是圆，要么是矩形。变体类型就是用来表示这种“多选一”的。

变体类型用 `choice` 定义，并在 `{ ... }` 中给出所有可能的构造：

```ctm
MaybeInt = choice { Some(Int), None }
Shape = choice { Circle(Float), Rectangle(Float, Float) }
```

这里的构造子分别是 `Some`、`None`、`Circle` 和 `Rectangle`。它们以类似于函数调用的语法来定义和构造值。

`choice` 的类型层级取各构造子负载所在宇宙的较高层。如果负载类型分别在 `TypeUniverse(i)` 和 `TypeUniverse(j)`，整个变体位于 `TypeUniverse(max(i, j))`。取 `max` 是变体类型的形成规则，不要求先把各负载类型提升到同一层。累积则允许低层类型通过更高层宇宙的检查。

变体类型的值只能是其中一个构造。例如：

```ctm
x: MaybeInt = Some(42)
y: MaybeInt = None
z: MaybeInt = 42 // 类型错误，42 是 Int 而不是 MaybeInt
```

和组合类型一样，MaybeInt 只是这个变体类型的别名，不是新的类型。与组合类型不同的是，构造子的定义顺序不影响类型匹配。

构造子的负载没有名称，但允许组合负载，例如：

```ctm
Tagged = choice { Tag({ name: String, value: Int }) }
```

变体也可以用 `newtype` 定义为独特变体类型。当 `newtype` 写在类型前面时，与组合类型一样，会给该类型一个独立的类型身份。当 `newtype` 写在构造子前面时，会让构造子全局唯一。

内建类型 `Bool` 本身就是名义 `choice` 类型，构造子 `True` 和 `False` 具有全局唯一身份；它由语言内置，不需要用户用 `newtype choice` 定义。

> 提示：构造子前的 `newtype` 决定它是否全局唯一。类型前的 `newtype` 只决定类型身份。

## 模式匹配

### 变体匹配与 `match`

要使用变体值，就需要知道它是由哪个构造子构造的。`match` 用来按构造子分发并提取负载：

```ctm
valueOr: (MaybeInt, Int) -> Int
valueOr = (m, default) =>
  match (m) {
    @Some(n) => n,
    @None => default
  }
```

其中，`@` 用于标示模式匹配。`@Some(n)` 表示匹配 `Some` 构造子，并将其负载绑定到变量 `n` 上；`@None` 表示匹配 `None` 构造子。分支之间用逗号 `,` 分隔（允许可选尾逗号），编译器按顺序尝试每一条分支。

多参数构造子按位置绑定，组合负载可以直接解构：

```ctm
area: Shape -> Float
area = shape =>
  match (shape) {
    @Circle(r) => 3.14 * r * r,
    @Rectangle(w, h) => w * h
  }
```

需要同时匹配多个值时，把它们一起放进 `match (...)` 里即可（不需要元组）：

```ctm
orElse: (MaybeInt, MaybeInt) -> MaybeInt
orElse = (a, b) =>
  match (a, b) {
    (whole @ Some(_), _) => whole,
    (_, other) => other
  }
```

如果函数的参数直接就是被匹配的对象（不需要透传其他参数），或者只是写一个分支很少的短 lambda，也可以直接用 `<|` 把分支函数拼在一起：

```ctm
Flag = choice { On, Off }

anyOn: (Flag, Flag, Flag) -> Flag =
  (@Off, @Off, @Off) => Off
  <| _ => On

@None => 0 <| @Some(n) => n
```

> 提示：匹配中间表达式，或者函数还有不需要匹配、只想透传的其他参数时，优先用 `match (...) { ... }`，免得在每条分支里重复写透传参数。纯分支匹配的函数定义和分支很少的短 lambda 可以直接用 `<|`。

### 命名匹配

命名匹配允许在模式中为整个匹配的值绑定一个名字，而不仅仅是构造子的负载：

```ctm
boundBox: Shape -> Shape =
  @Circle(r) => Rectangle(2 * r, 2 * r)
  <| (rect @ Rectangle(w, h)) => rect
```

### 通配匹配

通配匹配用 `_` 来匹配任意值，用于不关心具体值的情况：

```ctm
orElse: (MaybeInt, MaybeInt) -> MaybeInt =
  (whole @ Some(_), _) => whole
  <| (_, b) => b

describe: Shape -> String =
  @Circle(_) => "circle"
  <| @Rectangle(_, _) => "rectangle"
```

### 组合匹配

组合匹配允许在模式中匹配组合类型的值，并提取其键：

```ctm
addComb: { x: Int, y: Int } -> Int = @{ x, y } => x + y
```

也可以用 `@` 来为整个组合值绑定一个名字：

```ctm
addComb: { x: Int, y: Int } -> Int = (point @ { x, y }) => point.x + point.y
```

组合字段也可以递归嵌套模式，并且沿用“模式在左、被匹配对象在右”的方向：

```ctm
swap: { x: Int, y: Int } -> { x: Int, y: Int } =
  @{ a = x, b = y } => { x = b, y = a }

firstOf: { value: MaybeInt, next: Int } -> Int =
  @{ @Some(x) = value, next } => x
  <| @{ @None = value, next } => next
```

组合字段写 `pattern = key` 时，字段 `key` 的值按 `pattern` 匹配。省略 `= key` 时，`key` 简写为同名变量绑定（等价于 `key = key`）。`name @ key` 是重命名的简写，等价于 `name = key`，例如上面的 `swap` 也可以写成 `(@{ a @ x, b @ y })`。字段的 `pattern` 也可以是命名模式，例如 `whole @ Some(x) = value` 同时把整个字段值绑定到 `whole` 并解构出 `x`，`_ = ignored` 则忽略字段。

### 字面量匹配

字面量匹配允许整数、字符和字符串字面量直接出现在模式中，用于匹配具体的常量值：

```ctm
isZero: Int -> Bool
isZero = n =>
  match (n) {
    0 => True,
    _ => False
  }

greet: String -> String
greet = lang =>
  match (lang) {
    "zh" => "你好",
    "en" => "Hello",
    _ => "Hi"
  }
```

浮点字面量不支持模式匹配；`Bool` 本身是变体类型，继续使用 `@True` / `@False`。

### 范围匹配

范围匹配允许用 `a..b` 闭区间来匹配整数或字符的范围：

```ctm
isByteRange: Int -> Bool
isByteRange = n =>
  match (n) {
    0..255 => True,
    _ => False
  }

isCapital: Char -> Bool
isCapital = c =>
  match (c) {
    'A'..'Z' => True,
    _ => False
  }
```

字符串字面量不支持范围匹配。

也可以省略下界或上界，写出半开放区间 `..b`（`<= b`）和 `a..`（`>= a`）。当区间和单点合并后覆盖整个值域时，编译器会直接判定为穷尽，不需要额外的 `_` 兜底：

```ctm
Sign = choice { Minus, Zero, Plus }

sign: Int -> Sign
sign = n =>
  match (n) {
    ..-1 => Minus,
    0 => Zero,
    1.. => Plus
  }
```

范围模式也可以嵌套在构造子模式中，配合命名模式同时取出值：

```ctm
absMaybe: MaybeInt -> Int
absMaybe = m =>
  match (m) {
    @Some(x @ ..-1) => -x,
    @Some(x @ 0..) => x,
    @None => 0
  }
```

### 或模式

或模式允许在同一个分支中匹配多个备选模式，模式之间用 `|` 分隔：

```ctm
isVowel: Char -> Bool
isVowel = c =>
  match (c) {
    'a' | 'e' | 'i' | 'o' | 'u' => True,
    _ => False
  }

isAlphabet: Char -> Bool
isAlphabet = c =>
  match (c) {
    'a'..'z' | 'A'..'Z' => True,
    _ => False
  }
```

或模式也可以用在构造子模式内部或构造子分支之间，如果备选模式包含变量绑定，所有分支必须绑定相同的变量名集合：

```ctm
isLuckyNumber: MaybeInt -> Bool
isLuckyNumber = m =>
  match (m) {
    @Some(0 | 42) => True,
    @Some(_) => False,
    @None => False
  }

EitherInt = choice { Left(Int), Right(Int) }

unwrapEither: EitherInt -> Int
unwrapEither = e =>
  match (e) {
    @Left(x) | @Right(x) => x
  }
```

> 提示：字面量与范围模式本身不带 `@`，但在命名模式中仍需使用 `name @ pat` 来绑定整个值；当命名模式内部是或模式时，需要用括号包住或模式，例如 `ch @ ('a' | 'b')`。

### 模式绑定

模式匹配的表达式可以在绑定时直接匹配值，从而提取其中的部分内容。模式总能匹配时（例如完整的组合模式、变量模式、通配模式、穷尽的构造子模式），可以直接写 `let <pattern> = <expr> in <body>`：

```ctm
@{ x, y } = { x = 1, y = 2 }
@ = { x = 1, y = 2 } // x = 1, y = 2
z@ = { a = 1, b = 2 } // z = { a = 1, b = 2 }, a = 1, b = 2

let @{ a = x, b = y } = { x = 3, y = 4 } in
  a + b // 7
```

模式可能失败时，必须写 `else` 分支。`else` 属于 `let` 绑定，在匹配失败时执行：

```ctm
let @Some(n) = Some(42) else 0 in n // 42
let @Some(n) = None else 0 in n // 0
```

规则如下：

- 模式总能匹配时可以省略 `else`。
- 模式可能失败时必须带 `else`，否则编译器报错，不再把失败留到运行时。
- `else` 分支的结果类型和 `in` 后主体的结果类型相同。
- `else` 分支能看见前面的 `let` 绑定，但看不见当前模式绑定的变量。
- 成功路径和失败路径上的线性、仿射令牌都必须各自恰好使用一次。
- 顶层的模式绑定要求模式穷尽，例如 `@ = { x = 1, y = 2 }`。`@Some(n) = None` 这种可失败模式必须改用带 `else` 的 `let` 或穷尽模式。

失败分支需要拿到被匹配的值时，把 `else` 换成 `else!`。`else` 后面是普通结果值，`else!` 后面是从失败值到结果类型的处理器。单条失败分支直接写 `@Pat => expr`，多条失败分支写 `{ @Pat1 => expr1, @Pat2 => expr2 }`（与 `match` 块同构）：

```ctm
Res = choice { newtype Err(String), newtype Ok(Int) }

work: Res -> Res = r =>
  let @Ok(value) = r else! @Err(message) => Err(message) in
  Ok(value + 1)
```

- `else!` 的 `!` 必须紧贴 `else`，`let!` 的 `!` 也必须紧贴 `let`。
- 处理器可以写成单条无括号模式 lambda（`else! @Err(message) => ...`）、分支块（`else! { @Eof => ..., @Failed(err) => ... }`），或具名处理函数（`else! handleError`）。
- 分支覆盖按成功模式和处理器分支合并检查。处理器只需要覆盖成功模式没有覆盖的构造子，不需要重复覆盖左侧模式已经匹配的情况。
- `else!` 处理器只能看见前面的 `let` 绑定和传给它的失败值，看不见成功模式的变量。

穷尽检查复用 `total` 函数的覆盖检查，递归检查组合字段、`choice` 构造子和嵌套模式。缺少分支时报告编译错误。

`let` 只支持模式绑定，不再提供 `let { ... } in ...` 组合绑定糖。需要顺序局部绑定时构造组合再用开放模式打开：

```ctm
let @ = { x = 1, y = 2 } in x + y // 3
let @ = bob in inc(age) // 26
```

`let rec in body` 这种隐式打开组合的写法也不支持，必须写 `let @ = rec in body`。需要只取部分键时写明确的模式：

```ctm
let @{ x, y } = point in x + y
```

`where` 不支持模式匹配，不能写 `where @Some(n) = a`，也不能写 `where @ = { ... }`。`where` 支持 `where rec` 这样的整体打开，或者直接写 `where { ... }` 绑定组合字段。
