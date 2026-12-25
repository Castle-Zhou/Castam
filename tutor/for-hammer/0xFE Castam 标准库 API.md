# 0xFE Castam 标准库 API

> 提示：Castam 的核心部分自动导入，绑定名是 `std`。想限定访问就写 `std.mapList`、`std.Bool`。集合、容器、字符串/字符/数值辅助操作与 zipper 在可选模块里，按需 `import("std:...")`。各章的例子里为了短，可能直接写 `length`、`head`、`append`、`tail`。标准库以本附录的接口名为准。

普通函数签名也可能导出编译器推断出的 total 属性。本附录在需要强调公开契约时显式写出 `total`，不把它当成每个非递归函数都必须重复的标注。

编译器内建的类型名（含 `Type`，在文档中显示为 `TypeUniverse(0)`）和 106 个核心数值运算/转换内建算子的签名汇总在编辑器的只读虚拟声明文档 `builtins.d.ctm` 中。prelude 的 `oracle` 声明（如 `stringLength`、`intParse`、`eqString`）和 prelude 普通定义则收录在 prelude 模块（`std`）的工作区索引里，跳转会进入只读的 `prelude.ctm`。这些虚拟文档都不是可导入模块，也不会发布诊断。

## 失败约定

预期内的缺席用 `Maybe(A)`，例如 `std:int` 的 `parse`、`std:string` 的 `charAt` 和 `std:array` 的 `getAt`。调用方可以恢复并只需要展示原因时用 `Result(A, String)`。需要按失败类别分支处理的公开接口使用具名错误类型或领域 `choice`。

运行时错误只用于前置条件违反、内部不变量破坏或不可恢复的宿主故障。运行时错误会终止程序，语言不提供捕获和栈展开。标准库公开函数如果可能触发运行时错误，必须在契约中写明触发条件和错误码。`total` 函数不能调用可能触发运行时错误的操作，除非前置条件已经由类型或契约保证。

契约级运行时错误码包括 `:division-by-zero`、`:invalid-argument`、`:pattern-match-failure`、`:recursive-value-cycle`、`:array-index-out-of-range`、`:invalid-osworld-token`、`:invalid-io-token`、`:invalid-join-token`、`:scheduler-deadlock`、`:osworld-not-done`，以及 `:ffi-value-out-of-range`、`:ffi-handle-mismatch`、`:ffi-effect-token-mismatch`、`:missing-effect-adapter`、`:unknown-foreign-symbol`、`:foreign-call-failed`。错误消息文案不是稳定接口。内部不变量错误码不属于公开契约。

## 基础类型

```ctm
Unit
Void = choice {}
Bool // 内建名义 choice，构造子 True / False（全局唯一身份）
Nat <- choice { Z, S(Nat) }
Int
Int8
Int16
Int32
Int64
UInt8
UInt16
UInt32
UInt64
Float
Float32
Float64 = Float
String
Char
Type // 即 TypeUniverse(0)
TypeUniverse: (i: Nat) -> TypeUniverse(S(i))
```

`A: TypeUniverse(i)` 且 `i ≤ j` 时，也有 `A: TypeUniverse(j)`。低层类型可以直接用于更高层。

`Int` 是任意精度整数，没有溢出。`Add`、`Mul`、`Neg` 在 `Int` 上是 total。`std:int` 的 `parse`（底层 `intParse`）解析失败返回 `None`，除零报 `:division-by-zero` 运行时错误。

固定宽度整数 `Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64` 采用二进制补码表示；`Add`、`Mul`、`Neg` 溢出时按位宽回绕，`Div` 除零报运行时错误、有符号除法向零截断，`Mod` 与 `Div` 配套且余数符号跟随被除数，除数为 0 时同样报运行时错误。显式数值转换为 total：目标 `UIntN` 取低 N 位（补 0），目标 `IntN` 取低 N 位后按补码解释（符号扩展或截断）。字面量在编译期做范围检查。

`Float` 采用 IEEE-754 binary64；`Float64` 是 `Float` 的别名。`Float32` 采用 IEEE-754 binary32。浮点除零按 IEEE-754 返回带符号无穷或 NaN，不报运行时错误。`NaN` 的比较与相等、`+0.0` 与 `-0.0` 的行为按 IEEE-754 规则定义。prelude 已经提供 `Ord(Float)` 和 `Ord(Float32)` 实例，其 `less` 直接用底层 `<`：由于 `NaN` 下 `<` 双向为假且 `==` 为假，这不是数学意义上的全序，调用方遇到 `NaN` 时需自行处理。

`Char` 表示 Unicode 标量值，是内建原语类型，不是 `newtype String`。字符字面量用单引号，例如 `'a'`，支持 `\n`、`\t`、`\\`、`\'`、`\"` 转义；`String` 表示不可变字符串。两者之间通过 `std:string` 的 `toChars` / `fromChars`（或 prelude 的 `stringToChars` / `stringFromChars`）转换，不能用 `as`。长度、下标、切片、空白和格式化等规则由编译器中的版本化神谕语义表（`*oracle-semantics-versions*`，当前版本标识 `:string-code-point-v1`、`:ieee-binary64-v1`、`:splitmix64-v1`、`:effect-random-v1`）固定并驱动运行时行为，具体契约写在下面对应段落中。

字符串与位置的横向单位要分清三套约定：`std:string` 的 `length` 和 `charAt`/`substring` 使用 **Unicode 码点**（0 起始下标）；编译器内部源码 `span` 使用 **1 起始行号与 1 起始码点列号**；LSP 线协议的 `position.character` 使用 **0 起始 UTF-16 code unit**（LSP 层在两者之间做显式双向换算，遇到 emoji 等增补平面字符时码点宽为 1、UTF-16 宽为 2）。

## 等式与证明

```ctm
Equal: <A: Type>(A, A) -> Type
Refl: <A: Type, x: A>(erase Equal(x, x)) // 构造子

cong: <A: Type, B: Type, x: A, y: A>(
  f: (A) -> B, erase Equal(x, y)
) -> Equal(f(x), f(y))

sym: <A: Type, x: A, y: A>(erase Equal(x, y)) -> Equal(y, x)

trans: <A: Type, x: A, y: A, z: A>(
  erase Equal(x, y), erase Equal(y, z)
) -> Equal(x, z)

rewrite: <A: Type, x: A, y: A, P: A -> Type>(
  erase Equal(x, y), P(x)
) -> P(y)

Dec: (A: Type) -> Type
Dec = (A: Type) => choice { Yes(A), No((A) -> Void) }
```

上面 `rewrite` 写的是二元函数类型签名。Surface 另有顺序块语法糖 `rewrite { p1, p2, finalExpr }`（逗号分隔、允许尾逗号、至少 2 项），详尽化时展开为右嵌套的二元 `rewrite`，见 `0x0E`。编译期判定指令 `decide(expr)`、`DecEq` 接口、以及顶层函数证明块 `proof fn = { ensures: ... }`（含可选 `where { ... }`）见 `0x0E` 对应专节；构造子固定擦除证明尾部 `Ctor(...) proof { ... }` 与模式绑定 `@Ctor(...) proof { ... }` 见 `0x11`。

## 良基递归

```ctm
Rel = <i: Nat, r: Nat>(A: TypeUniverse(i)) =>
  total ((A, A) -> TypeUniverse(r))

Acc: <i: Nat, r: Nat, A: TypeUniverse(i)>(
  R: Rel<i, r>(A), x: A
) -> TypeUniverse(max(i, r))

AccIntro: <i: Nat, r: Nat, A: TypeUniverse(i), R: Rel<i, r>(A), x: A>(
  below: total ((y: A, R(y, x)) -> Acc(R, y))
) -> Acc(R, x)

WellFounded: <i: Nat, r: Nat, A: TypeUniverse(i)>(
  R: Rel<i, r>(A)
) -> TypeUniverse(max(i, r))
WellFounded = <i, r, A>(R) => total ((x: A) -> Acc(R, x))

wfRec: <i: Nat, r: Nat, j: Nat, I: TypeUniverse(i), R: Rel<i, r>(I), B: total ((I) -> TypeUniverse(j))>(
  erase WellFounded(R),
  step: total (
    (x: I, rec: (y: I, erase R(y, x)) -> B(y)) -> B(x)
  )
) -> total ((x: I) -> B(x))

Less: (Nat, Nat) -> Type
Less = (m, n) => {
  k: Nat,
  proof: erase Equal(S(plus(m, k)), n)
}

decLess: (m: Nat, n: Nat) -> Dec(Less(m, n))
wfNatLess: erase WellFounded(Less)

decEqNat: (n: Nat, m: Nat) -> Dec(Equal(n, m))
decEqBool: (x: Bool, y: Bool) -> Dec(Equal(x, y))

DecEq = interface (A: Type) => {
  decEq: (x: A, y: A) -> Dec(Equal(x, y))
}
decEqList: <A: Type | DecEq(A)>(xs: List(A), ys: List(A)) -> Dec(Equal(xs, ys))
```

等式判定另提供接口 `DecEq(A)`（方法 `decEq`），内置实例有 `DecEq(Nat)`、`DecEq(Bool)` 和 `DecEq(List(A))`（需 `A` 满足 `DecEq(A)`）。编译期证明指令 `decide(expr)` 用 `Dec` 结果直接证明当前目标命题（详见 [0x0E](<0x0E Castam 证明与等式.md>)“DecEq 与 decide”）。

```ctm
Pred: (Nat, Nat) -> Type
Pred = (y, x) => Equal(S(y), x)
wfPred: (n: Nat) -> Acc(Pred, n)

MeasureLess: <i: Nat, A: TypeUniverse(i)>(
  total ((A) -> Nat), A, A
) -> Type
MeasureLess = <i, A>(measure, y, x) => Less(measure(y), measure(x))

wfMeasure: <i: Nat, A: TypeUniverse(i)>(measure: total ((A) -> Nat))
  -> erase WellFounded((y, x) => MeasureLess(measure, y, x))

measureRec: <i: Nat, j: Nat, A: TypeUniverse(i), B: total ((A) -> TypeUniverse(j))>(
  measure: total ((A) -> Nat),
  step: total (
    (x: A, rec: (y: A, erase Less(measure(y), measure(x))) -> B(y))
      -> B(x)
  )
) -> total ((x: A) -> B(x))

MeasureLess2: <A: Type, B: Type>(
  measure: total ((A, B) -> Nat), y1: A, y2: B, x1: A, x2: B
) -> Type

wfMeasure2: <A: Type, B: Type>(measure: total ((A, B) -> Nat)) ->
  erase total ((x1: A, x2: B) ->
    Acc((y1: A, y2: B, z1: A, z2: B) =>
      MeasureLess2<A, B>(measure, y1, y2, z1, z2), x1, x2))

LexNat: (Nat, Nat, Nat, Nat) -> Type
lexLeft: (m1: Nat, m2: Nat, n1: Nat, n2: Nat, erase Equal(S(m1), m2)) ->
  erase LexNat(m1, n1, m2, n2)
lexRight: (m: Nat, n1: Nat, n2: Nat, erase Equal(S(n1), n2)) ->
  erase LexNat(m, n1, m, n2)
wfLexNat: erase total ((m: Nat, n: Nat) -> Acc(LexNat, m, n))

wfRecAccUnfold: <A: Type, R: (A, A) -> Type, B: A -> Type>(
  wf: (z: A) -> Acc(R, z),
  step: (x: A, rec: (y: A, erase R(y, x)) -> B(y)) -> B(x),
  x: A,
  ev: Acc(R, x)
) -> Equal(wfRecAcc(ev, step, x), step(x, (y, p) => wfRec(wf, step)(y)))

wfRecUnfold: <A: Type, R: (A, A) -> Type, B: A -> Type>(
  wf: (z: A) -> Acc(R, z),
  step: (x: A, rec: (y: A, erase R(y, x)) -> B(y)) -> B(x),
  x: A
) -> Equal(wfRec(wf, step)(x), step(x, (y, p) => wfRec(wf, step)(y)))
```

`wfRec` 是一般良基递归器（支持单参数与多参数索引）。`measureRec` 是由它派生的单参数自然数度量形式，`wfMeasure2` 与 `wfLexNat` 分别用于二元自然数度量与二元自然数字典序。日常递归可直接写 `<-` 配合紧随其后的 `proof fn = { acc = ... }` 或 `proof fn = { decreases = ... }`（见 `0x10`）。这里显式写出了部分宇宙参数，教程中的签名省略这些参数。`Acc` 和 `WellFounded` 的宇宙由索引类型与关系的层级共同决定。

`Acc`、`AccIntro` 和 `wfRec` 属于核心。`Rel`、`WellFounded`、`Less`、`MeasureLess`、`MeasureLess2`、`LexNat` 是库定义，`wfNatLess`、`wfPred`、`wfMeasure`、`wfMeasure2`、`wfLexNat` 与 `wfRecUnfold` 是库定理。

## 列表类型

```ctm
List <- (A: Type) => choice { Nil, Cons(A, List(A)) }

mapList: <A: Type, B: Type>(List(A), (A) -> B) -> List(B)
tailList: <A: Type>(List(A)) -> Maybe(List(A))
filter: <A: Type>(List(A), (A) -> Bool) -> List(A)
appendList: <A: Type>(List(A), List(A)) -> List(A)
concat: <A: Type>(List(List(A))) -> List(A)
reverse: <A: Type>(List(A)) -> List(A)
foldl: <A: Type, B: Type>(List(A), B, (B, A) -> B) -> B
foldr: <A: Type, B: Type>(List(A), B, (A, B) -> B) -> B
take: <A: Type>(List(A), Nat) -> List(A)
drop: <A: Type>(List(A), Nat) -> List(A)
containsBy: <A: Type>(List(A), (A, A) -> Bool, A) -> Bool
contains: <A: Type | Eq(A)>(List(A), A) -> Bool
all: <A: Type>(List(A), (A) -> Bool) -> Bool
any: <A: Type>(List(A), (A) -> Bool) -> Bool
sort: <A: Type | Ord(A)>(List(A)) -> List(A)
sortBy: <A: Type>(List(A), (A, A) -> Bool) -> List(A)
sortOn: <A: Type, B: Type | Ord(B)>(List(A), (A) -> B) -> List(A)
insertSortedBy: <A: Type>(List(A), (A, A) -> Bool, A) -> List(A)
getAt: <A: Type>(List(A), Nat) -> Maybe(A)
find: <A: Type>(List(A), (A) -> Bool) -> Maybe(A)
findIndex: <A: Type>(List(A), (A) -> Bool) -> Maybe(Nat)
indexOf: <A: Type | Eq(A)>(List(A), A) -> Maybe(Nat)
lastList: <A: Type>(List(A)) -> Maybe(A)
initList: <A: Type>(List(A)) -> Maybe(List(A))
partition: <A: Type>(List(A), (A) -> Bool) -> { matching: List(A), rest: List(A) }
span: <A: Type>(List(A), (A) -> Bool) -> { matching: List(A), rest: List(A) }
zip: <A: Type, B: Type>(List(A), List(B)) -> List(Pair(A, B))
unzip: <A: Type, B: Type>(List(Pair(A, B))) -> Pair(List(A), List(B))
filterMap: <A: Type, B: Type>(List(A), (A) -> Maybe(B)) -> List(B)
replicateList: <A: Type>(Nat, A) -> List(A)
iterate: <A: Type>(Nat, A, (A) -> A) -> List(A)
updateAt: <A: Type>(List(A), Nat, A) -> Maybe(List(A))
groupBy: <A: Type>(List(A), (A, A) -> Bool) -> List(List(A))
range: (Int, Int) -> List(Int)
```

`containsBy` 接收自定义相等判断；`getAt` 返回安全下标结果，越界返回 `None`；`partition` / `span` 返回 `{ matching, rest }`；`groupBy` 按相邻元素关系分组；`range(start, stop)` 生成左闭右开区间；`sort` 按 `Ord(A)` 排序；`sortBy` 接收比较函数 `before(a, b)`，当它返回 `True` 时 `a` 排在 `b` 前；`sortOn` 按 key 函数的返回值排序；`insertSortedBy` 按自定义顺序插入已排序列表。`length` 见 `Sized`，`head` 见 `Head`，`zipWith` 见 `Zip`，`map` 见 `Functor`。

## 二元对

```ctm
Pair = (A: Type, B: Type) => { first: A, second: B }
```

## Maybe 与 Result

```ctm
Maybe = (A: Type) => choice { Some(A), None }

valueOr: <A: Type>(Maybe(A), A) -> A
mapMaybe: <A: Type, B: Type>(Maybe(A), (A) -> B) -> Maybe(B)
bindMaybe: <A: Type, B: Type>(Maybe(A), (A) -> Maybe(B)) -> Maybe(B)
isSome: <A: Type>(Maybe(A)) -> Bool
isNone: <A: Type>(Maybe(A)) -> Bool
```

```ctm
Result = (A: Type, E: Type) => choice { Err(E), Ok(A) }

resultOr: <A: Type, E: Type>(Result(A, E), A) -> A
mapResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> B) -> Result(B, E)
bindResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> Result(B, E)) -> Result(B, E)
resultToMaybe: <A: Type, E: Type>(Result(A, E)) -> Maybe(A)
maybeToResult: <A: Type, E: Type>(Maybe(A), E) -> Result(A, E)
```

## 接口

```ctm
Eq = interface (A: Type) => {
  eq: (A, A) -> Bool
}

Ord = interface (A: Type | Eq(A)) => {
  less: (A, A) -> Bool
}

Show = interface (A: Type) => {
  show: (A) -> String
}

Add = interface (A: Type) => {
  add: (A, A) -> A
}

Num = interface (A: Type) => {
  fromInt: (Int) -> A
}

Mul = interface (A: Type) => {
  mul: (A, A) -> A
}

Neg = interface (A: Type) => {
  neg: (A) -> A
}

Div = interface (A: Type) => {
  div: (A, A) -> A
}

Mod = interface (A: Type) => {
  mod: (A, A) -> A
}

Cast = interface (A: Type, B: Type) => {
  cast: (A) -> B
}

Hash = interface (A: Type | Eq(A)) => {
  hash: (A) -> Int
}
```

`Hash` 为 `Int`、`Float`、`String`、`Bool`、`Char` 提供实现，用于 `HashMap` / `HashSet` 的分桶索引。

`Show` 用作调试和规范文本表示（类似 Haskell 的 `Show`）：`String` 输出带引号和转义的字符串字面量，`Char` 输出带单引号的字符字面量；内置数值类型以及 `Bool`、`Nat`、`Unit`、`List(A)`、`Maybe(A)`、`Result(A, E)`、`Pair(A, B)`、`Fin(n)`、`IOError`、`ReadLine`、`Vect(n, A)`、`Array(n, A)` 都有 `Show` 实例（复合类型需要元素类型也有 `Show` 实例）。`natToInt` 提供 `Nat` 到 `Int` 的转换。

`Eq` 覆盖 `Int`、`Float`、`String`、`Bool`、`Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64`、`Float32`、`Nat`、`Unit`、`Char`，以及 `List(A)`、`Maybe(A)`、`Result(A, E)`、`Pair(A, B)`、`Vect(n, A)`、`Array(n, A)`、`IOError`、`ReadLine`。`Ord` 覆盖 `Int`、`Float`、`String`、`Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64`、`Float32`、`Nat`、`Bool`、`Char`，以及 `List(A)`、`Maybe(A)`、`Result(A, E)`、`Pair(A, B)`（注意 `Ord` 没有 `Unit`、`Vect`、`Array`、`IOError`、`ReadLine` 实例）。`Hash` 还覆盖 `Nat`、`Unit`、`Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64`、`Float32`，以及 `List(A)`、`Maybe(A)`、`Result(A, E)`、`Pair(A, B)`。`Add`、`Mul`、`Num` 也覆盖 `Nat`；`Num(Nat).fromInt` 使用 `intMeasure` 的语义，负数映射为 `Z`。`Cast` 提供总能成功的数值转换实例：`Cast(Int, Float)`、`Cast(Int, Float32)`、`Cast(Float32, Float)`、`Cast(Float, Float32)`，以及 `Int` 与各固定宽度整数之间的双向转换。数值 `Cast` 使用补 0、符号扩展和截断语义。

`Num` 为 `Int`、`Float`、`Float32`、`Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64` 提供 `fromInt` 实例。`Num(A)` 只表示类型支持整数字面量转换，不继承 `Add(A)`；需要做加法时还要显式声明 `Add(A)` 约束。当整数字面量的期望类型是受 `Num(A)` 约束的类型变量时，编译器会自动用 `Num` 字典解析字面量：

```ctm
inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1

inc(41)        // 42: Int
inc(2.5)       // 3.5: Float
inc(41 as Int32) // 42: Int32
```

只有 `Add(A)` 约束而没有 `Num(A)` 时，`A` 类型上没有可用的 `1`，`x + 1` 会报类型错误；只有 `Num(A)` 时可以用整数字面量，但不能使用 `+`。`Nat`、`Fin`、`String` 不实现 `Num`，它们的字面量和 `Add` 语义保持不变。

## Sized、Head、Tail 与 Append

```ctm
Sized = interface (T: Type) => {
  length: (T) -> Nat
}

Head = interface (T: Type, A: Type) => {
  head: (T) -> Maybe(A)
}

Tail = interface (T: Type) => {
  tail: (T) -> Maybe(T)
}

Append = interface (T: Type) => {
  append: (T, T) -> T
}
```

实例：

```ctm
impl <A: Type> Sized(List(A)) = { length = lengthList }
impl <n: Nat, A: Type> Sized(Vect(n, A)) = { length = lengthVect }
impl <n: Nat, A: Type> Sized(Array(n, A)) = { length = lengthArray }
impl Sized(String) = { length = lengthString }

impl <A: Type> Head(List(A), A) = { head = headList }
impl <n: Nat, A: Type> Head(Vect(n, A), A) = { head = headVect }

impl <A: Type> Tail(List(A)) = { tail = tailList }
impl <A: Type> Append(List(A)) = { append = appendList }
```

具体函数：

```ctm
lengthList: <A: Type>(List(A)) -> Nat
lengthVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat
lengthArray: <A: Type, n: erase Nat>(Array(n, A)) -> Nat
lengthString: (String) -> Nat

headList: <A: Type>(List(A)) -> Maybe(A)
headVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> Maybe(A)

tailList: <A: Type>(List(A)) -> Maybe(List(A))
appendList: <A: Type>(List(A), List(A)) -> List(A)
```

`Head` 的 `head` 对 `Vect` 返回 `Maybe(A)`。非空 `Vect` 的精确 `head` 是 `Vect(S(n), A) -> A`，不用 `Head`。`Vect` 的 `tailVect` / `appendVect` 依赖长度，不套 `Tail` / `Append`。

`Set`、`Map`、`Sequence`、`Queue`、`Deque`、`Stack`、`Heap`、`HashSet`、`HashMap` 都有 `Sized` 实例。`Sequence`、`Queue`、`Deque`、`Stack` 也有 `Head` / `Tail` / `Append`。`Heap` 有 `Head` / `Tail`，没有 `Append`。`Set`、`Map`、`HashSet`、`HashMap` 没有 `Head` / `Tail` / `Append`。

## Listable 与 foreach

```ctm
Listable = interface (T: Type, A: Type) => {
  toList: (T) -> List(A)
}
```

实例：

```ctm
impl <A: Type> Listable(List(A), A) = { toList = xs => xs }
impl Listable(String, Char) = { toList = s => stringToChars(s) }
impl <n: Nat, A: Type> Listable(Vect(n, A), A) = { toList = xs => toListVect(xs) }
impl <n: Nat, A: Type> Listable(Array(n, A), A) = {
  toList = arr => toListVect(arrayToVect(arr))
}
```

可选标准库容器也都有 `Listable` 实例：`Set(A)`、`Map(K, V)`、`HashMap(K, V)`、`HashSet(A)`、`Heap(A)`、`Queue(A)`、`Deque(A)`、`Stack(A)`、`Sequence(A)` 和 `ListZipper(A)`。这些实例在各自模块里，通过 `import impl` 导出/引入后才能在泛型上下文中使用。具体函数：

```ctm
toListVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> List(A)

foreachList: <A: Type>(List(A), (A, affine IO) -> affine IO, affine IO) -> affine IO
foreach: <T: Type, A: Type | Listable(T, A)>(
  T, (A, affine IO) -> affine IO, affine IO
) -> affine IO
```

`foreach` 按 `toList` 的顺序依次执行回调并串接 `affine IO`；它是 `foreachList` 在 `Listable` 之上的派生函数，不属于接口方法。回调采用扁平签名 `(A, affine IO) -> affine IO`，例如 `(x, io) => os.print(show(x), io)`。

## Functor、Applicative 与 Monad

```ctm
Functor = interface (F: Type -> Type) => {
  map: <A: Type, B: Type>(F(A), (A) -> B) -> F(B)
}

Applicative = interface (F: Type -> Type | Functor(F)) => {
  pure: <A: Type>(A) -> F(A)
  ap: <A: Type, B: Type>(F((A) -> B), F(A)) -> F(B)
}

Monad = interface (M: Type -> Type | Applicative(M)) => {
  flatMap: <A: Type, B: Type>(M(A), (A) -> M(B)) -> M(B)
}
```

实例：

```ctm
impl Functor(List) = { map = mapList }
impl Functor(Maybe) = { map = mapMaybe }
impl <n: Nat> Functor((A: Type) => Vect(n, A)) = { map = mapVect }
impl <E: Type> Functor((A: Type) => Result(A, E)) = { map = mapResult }

impl Monad(List) = { flatMap = flatMapList }
impl Monad(Maybe) = { flatMap = flatMapMaybe }
impl <E: Type> Monad((A: Type) => Result(A, E)) = { flatMap = flatMapResult }
```

`List`、`Maybe`、`Result`、`Vect(n)` 都有 `Applicative` 实例。`Vect` 在标准库里没有 `Monad`，但用户可以用对角线自己实现一个。具体函数：

```ctm
mapVect: total <A: Type, B: Type, n: erase Nat>(Vect(n, A), (A) -> B) -> Vect(n, B)
mapResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> B) -> Result(B, E)

flatMapList: <A: Type, B: Type>(List(A), (A) -> List(B)) -> List(B)
flatMapMaybe: <A: Type, B: Type>(Maybe(A), (A) -> Maybe(B)) -> Maybe(B)
flatMapResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> Result(B, E)) -> Result(B, E)
```

## Zip

```ctm
Zip = interface (F: Type -> Type) => {
  zipWith: <A: Type, B: Type, C: Type>(F(A), F(B), (A, B) -> C) -> F(C)
}

zip: <F: Type -> Type | Zip(F), A: Type, B: Type>(F(A), F(B)) -> F(Pair(A, B))
zip = <F: Type, A: Type, B: Type>(fa, fb) =>
  zipWith(fa, fb, (a, b) => { first = a, second = b })
```

实例：

```ctm
impl Zip(List) = { zipWith = zipWithList }
impl <n: Nat> Zip((A: Type) => Vect(n, A)) = { zipWith = zipWithVect }
```

具体函数：

```ctm
zipWithList: <A: Type, B: Type, C: Type>(
  List(A), List(B), (A, B) -> C
) -> List(C)

zipWithVect: total <A: Type, B: Type, C: Type, n: erase Nat>(
  Vect(n, A), Vect(n, B), (A, B) -> C
) -> Vect(n, C)
```

## Vect

Vect 族函数（`lengthVect`、`headVect`、`toListVect`、`tailVect`、`mapVect`、`zipWithVect`、`appendVect`）都是 `total` 纯函数（`.ctm` 定义，非原生 `oracle`），在类型层遇到具体向量参数也能归约（`n: erase Nat` 下可直接匹配 `Vect` 构造子分支）。

```ctm
Vect: (Nat, Type) -> Type
Vect <- (@Z, A) => choice { Nil }
  <| (@S(k), A) => choice { Cons(A, Vect(k, A)) }

tailVect: total <A: Type, n: erase Nat>(Vect(S(n), A)) -> Vect(n, A)
index: <A: Type>(n: erase Nat, i: Fin(n), vec: Vect(n, A)) -> A
replicate: <A: Type>(n: Nat, A) -> Vect(n, A)
appendVect: total <A: Type, n: erase Nat, m: erase Nat>(Vect(n, A), Vect(m, A))
  -> Vect(plus(n, m), A)
toListVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> List(A)
```

`length` 见 `Sized`，`head` 见 `Head`，`map` 见 `Functor`，`zipWith` 见 `Zip`，`toList` 见 `Listable`。

```ctm
SizedVect = (A: Type) => { n: Nat, vec: Vect(n, A) }

getSizedVect: <A: Type>(sv: SizedVect(A), i: Fin(sv.n)) -> A
```

## Fin

```ctm
Fin: Nat -> Type
Fin <- (@Z) => Void
  <| (@S(k)) => choice { FZ, FS(Fin(k)) }

integerToFin: (i: Int, n: Nat) -> Maybe(Fin(n))
```

## 数组

模块 `std:array`（底层顶层神谕函数在 prelude 中为 `arrayFromVect`、`arrayToVect`、`arrayAt`、`arrayModify`、`arraySlice`，另提供 `lengthArray`）：

```ctm
Array: (Nat, Type) -> Type

// std:array（建议限定导入：Arr = import("std:array")）
fromVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Array(n, A)
toVect: <A: Type, n: erase Nat>(Array(n, A)) -> Vect(n, A)
at: <A: Type, n: erase Nat>(Array(n, A), Fin(n)) -> A
getAt: <A: Type, n: Nat>(arr: Array(n, A), i: Int) -> Maybe(A)
modify: <A: Type, n: erase Nat>(Array(n, A), Fin(n), A) -> Array(n, A)

slice: <A: Type, n: Nat>(
  arr: Array(n, A), start: Fin(n), len: Nat
) -> Maybe(Array(len, A))

concat: <A: Type, n: Nat, m: Nat>(
  Array(n, A), Array(m, A)
) -> Array(plus(n, m), A)

length: <A: Type, n: erase Nat>(Array(n, A)) -> Nat
```

因为 `std:array` 的 `getAt` 与 `concat` 和 prelude 的 `List` 同名函数重名，标准用法是限定导入 `Arr = import("std:array")`。`length` 也可走 `Sized` 接口。

```ctm
SizedArray = (A: Type) => { n: Nat, arr: Array(n, A) }

getSizedArray: <A: Type>(sa: SizedArray(A), i: Fin(sa.n)) -> A
```

## 集合与容器

这些容器在可选的标准库模块里，通过 `std:<name>` 按需引入：

```ctm
M = import("std:map")
```

`import` 返回模块导出的组合。`M.Map` 是类型，`M.insert` 是函数。也可以只接需要的名字：

```ctm
@{ Map, insert } = import("std:map")
```

容器自己的实现也在模块里。要用 `Sized(Set(A))`、`Listable(Set(A), A)` 这类实例，写 `import impl "std:set"`。实现挂在独特类型上，所以先引入模块，再 `import impl`。

### Set

模块 `std:set`

```ctm
Set: (A: Type) -> Type

emptyBy: <A: Type>((A, A) -> Bool) -> Set(A)
emptyOn: <A: Type, B: Type | Ord(B)>(A -> B) -> Set(A)
empty: <A: Type | Ord(A)>() -> Set(A)
isEmpty: <A: Type>(Set(A)) -> Bool
insert: <A: Type>(Set(A), A) -> Set(A)
delete: <A: Type>(Set(A), A) -> Set(A)
member: <A: Type>(Set(A), A) -> Bool
union: <A: Type>(Set(A), Set(A)) -> Set(A)
intersection: <A: Type>(Set(A), Set(A)) -> Set(A)
difference: <A: Type>(Set(A), Set(A)) -> Set(A)
filter: <A: Type>(Set(A), A -> Bool) -> Set(A)
map: <A: Type, B: Type | Ord(B)>(Set(A), A -> B) -> Set(B)
toList: <A: Type>(Set(A)) -> List(A)
fromListBy: <A: Type>((A, A) -> Bool, List(A)) -> Set(A)
fromListOn: <A: Type, B: Type | Ord(B)>(A -> B, List(A)) -> Set(A)
fromList: <A: Type | Ord(A)>(List(A)) -> Set(A)
```

`Set(A)` 会保存创建时的比较函数。`emptyBy` / `fromListBy` 使用自定义比较函数，`emptyOn` / `fromListOn` 使用 key 函数的 `Ord(B)`，`empty` / `fromList` 使用 `Ord(A)`。之后 `insert` / `delete` / `member` / `toList` 自动沿用保存的顺序；`union` / `intersection` / `difference` 保留左边 Set 的顺序。`Sized(Set(A))` 提供 `length`，`isEmpty` 判断空集，`filter` 过滤元素，`map` 映射元素（结果按 `Ord(B)` 重新排序）。

### Map

模块 `std:map`

```ctm
Map: (K: Type, V: Type) -> Type
Dict = Map

emptyBy: <K: Type, V: Type>((K, K) -> Bool) -> Map(K, V)
emptyOn: <K: Type, V: Type, B: Type | Ord(B)>(K -> B) -> Map(K, V)
empty: <K: Type, V: Type | Ord(K)>() -> Map(K, V)
isEmpty: <K: Type, V: Type>(Map(K, V)) -> Bool
insert: <K: Type, V: Type>(Map(K, V), K, V) -> Map(K, V)
lookup: <K: Type, V: Type>(Map(K, V), K) -> Maybe(V)
delete: <K: Type, V: Type>(Map(K, V), K) -> Map(K, V)
member: <K: Type, V: Type>(Map(K, V), K) -> Bool
keys: <K: Type, V: Type>(Map(K, V)) -> List(K)
values: <K: Type, V: Type>(Map(K, V)) -> List(V)
toList: <K: Type, V: Type>(Map(K, V)) -> List(Pair(K, V))
fromListBy: <K: Type, V: Type>((K, K) -> Bool, List(Pair(K, V))) -> Map(K, V)
fromListOn: <K: Type, V: Type, B: Type | Ord(B)>(K -> B, List(Pair(K, V))) -> Map(K, V)
fromList: <K: Type, V: Type | Ord(K)>(List(Pair(K, V))) -> Map(K, V)
mapValues: <K: Type, V: Type, W: Type>(Map(K, V), V -> W) -> Map(K, W)
filterEntries: <K: Type, V: Type>(Map(K, V), Pair(K, V) -> Bool) -> Map(K, V)
foldEntries: <K: Type, V: Type, Acc: Type>(
  Map(K, V),
  Acc,
  (Acc, Pair(K, V)) -> Acc
) -> Acc
```

`Map(K, V)` 会保存创建时的比较函数；`emptyBy` / `fromListBy` 使用自定义比较函数，`emptyOn` / `fromListOn` 使用 key 函数的 `Ord(B)`，`empty` / `fromList` 使用 `Ord(K)`。比较函数认为等价的 key 视为同一个 key。

### Sequence

模块 `std:sequence`

```ctm
Sequence: (A: Type) -> Type
Seq = Sequence

empty: <A: Type>() -> Sequence(A)
isEmpty: <A: Type>(Sequence(A)) -> Bool
cons: <A: Type>(Sequence(A), A) -> Sequence(A)
snoc: <A: Type>(Sequence(A), A) -> Sequence(A)
index: <A: Type>(Sequence(A), Nat) -> Maybe(A)
splitAt: <A: Type>(Sequence(A), Nat)
  -> { left: Sequence(A), right: Sequence(A) }
toList: <A: Type>(Sequence(A)) -> List(A)
fromList: <A: Type>(List(A)) -> Sequence(A)
```

`Sequence` 有 `Head` / `Tail` / `Append` / `Sized` / `Zip` 实例。内部用 FingerTree。

### Queue

模块 `std:queue`

```ctm
Queue: (A: Type) -> Type

empty: <A: Type>() -> Queue(A)
isEmpty: <A: Type>(Queue(A)) -> Bool
push: <A: Type>(Queue(A), A) -> Queue(A)
toList: <A: Type>(Queue(A)) -> List(A)
fromList: <A: Type>(List(A)) -> Queue(A)
```

`head` / `tail` 走 `Head` / `Tail`（队首）。`length` 走 `Sized`。

### Deque

模块 `std:deque`

```ctm
Deque: (A: Type) -> Type

empty: <A: Type>() -> Deque(A)
isEmpty: <A: Type>(Deque(A)) -> Bool
pushFront: <A: Type>(Deque(A), A) -> Deque(A)
pushBack: <A: Type>(Deque(A), A) -> Deque(A)
popFront: <A: Type>(Deque(A)) -> Maybe({ value: A, next: Deque(A) })
popBack: <A: Type>(Deque(A)) -> Maybe({ value: A, next: Deque(A) })
toList: <A: Type>(Deque(A)) -> List(A)
fromList: <A: Type>(List(A)) -> Deque(A)
```

`head` / `tail` 看前端。`length` 走 `Sized`。

### Stack

模块 `std:stack`

```ctm
Stack: (A: Type) -> Type

empty: <A: Type>() -> Stack(A)
isEmpty: <A: Type>(Stack(A)) -> Bool
push: <A: Type>(Stack(A), A) -> Stack(A)
pop: <A: Type>(Stack(A)) -> Maybe({ value: A, next: Stack(A) })
toList: <A: Type>(Stack(A)) -> List(A)
fromList: <A: Type>(List(A)) -> Stack(A)
```

`head` / `tail` 走 `Head` / `Tail`。`length` 走 `Sized`。

### Heap

模块 `std:heap`

```ctm
Heap: (A: Type) -> Type
PriorityQueue = Heap

emptyBy: <A: Type>((A, A) -> Bool) -> Heap(A)
emptyOn: <A: Type, B: Type | Ord(B)>((A) -> B) -> Heap(A)
empty: <A: Type | Ord(A)>() -> Heap(A)
isEmpty: <A: Type>(Heap(A)) -> Bool

insert: <A: Type>(Heap(A), A) -> Heap(A)
merge: <A: Type>(Heap(A), Heap(A)) -> Heap(A)
head: <A: Type>(Heap(A)) -> Maybe(A)
tail: <A: Type>(Heap(A)) -> Maybe(Heap(A))
toList: <A: Type>(Heap(A)) -> List(A)

fromListBy: <A: Type>((A, A) -> Bool, List(A)) -> Heap(A)
fromListOn: <A: Type, B: Type | Ord(B)>((A) -> B, List(A)) -> Heap(A)
fromList: <A: Type | Ord(A)>(List(A)) -> Heap(A)
```

`Heap(A)` 会保存创建时指定的比较函数。`emptyBy` / `fromListBy` 直接接受 `(A, A) -> Bool`（`less(x, y) == True` 表示 `x` 排在 `y` 前面），`emptyOn` / `fromListOn` 接受 key 函数并使用 key 类型的 `Ord(B)`；`empty` / `fromList` 等价于使用 `Ord(A)` 的版本。之后 `insert` / `merge` / `head` / `tail` / `toList` 自动沿用 Heap 中保存的顺序，`merge` 使用左边 Heap 的顺序。比较函数认为同序的元素都会保留在同一个桶里。

`head` 走 `Head`（最小值），`tail` 走 `Tail`（删除最小值），`length` 走 `Sized`。Heap 没有 `Append`，合并用 `merge`。

### HashSet

模块 `std:hash-set`

```ctm
HashSet: (A: Type) -> Type

emptyBy: <A: Type>((A, A) -> Bool, A -> Int) -> HashSet(A)
empty: <A: Type | Hash(A)>() -> HashSet(A)
isEmpty: <A: Type>(HashSet(A)) -> Bool
insert: <A: Type>(HashSet(A), A) -> HashSet(A)
delete: <A: Type>(HashSet(A), A) -> HashSet(A)
member: <A: Type>(HashSet(A), A) -> Bool
union: <A: Type>(HashSet(A), HashSet(A)) -> HashSet(A)
intersection: <A: Type>(HashSet(A), HashSet(A)) -> HashSet(A)
difference: <A: Type>(HashSet(A), HashSet(A)) -> HashSet(A)
filter: <A: Type>(HashSet(A), A -> Bool) -> HashSet(A)
toList: <A: Type>(HashSet(A)) -> List(A)
fromListBy: <A: Type>((A, A) -> Bool, A -> Int, List(A)) -> HashSet(A)
fromList: <A: Type | Hash(A)>(List(A)) -> HashSet(A)
```

`HashSet(A)` 会保存创建时的相等判断与哈希函数。`emptyBy` / `fromListBy` 直接接受 `(eq, hash)`，`empty` / `fromList` 使用 `Hash(A)` 实例；后续操作自动沿用保存的函数。

### HashMap

模块 `std:hash-map`

```ctm
HashMap: (K: Type, V: Type) -> Type

emptyBy: <K: Type, V: Type>((K, K) -> Bool, K -> Int) -> HashMap(K, V)
empty: <K: Type, V: Type | Hash(K)>() -> HashMap(K, V)
isEmpty: <K: Type, V: Type>(HashMap(K, V)) -> Bool
insert: <K: Type, V: Type>(HashMap(K, V), K, V) -> HashMap(K, V)
lookup: <K: Type, V: Type>(HashMap(K, V), K) -> Maybe(V)
delete: <K: Type, V: Type>(HashMap(K, V), K) -> HashMap(K, V)
member: <K: Type, V: Type>(HashMap(K, V), K) -> Bool
keys: <K: Type, V: Type>(HashMap(K, V)) -> List(K)
values: <K: Type, V: Type>(HashMap(K, V)) -> List(V)
toList: <K: Type, V: Type>(HashMap(K, V)) -> List(Pair(K, V))
filterEntries: <K: Type, V: Type>(HashMap(K, V), Pair(K, V) -> Bool) -> HashMap(K, V)
fromListBy: <K: Type, V: Type>((K, K) -> Bool, K -> Int, List(Pair(K, V))) -> HashMap(K, V)
fromList: <K: Type, V: Type | Hash(K)>(List(Pair(K, V))) -> HashMap(K, V)
```

`HashMap(K, V)` 会保存创建时的相等判断与哈希函数。`emptyBy` / `fromListBy` 直接接受 `(eq, hash)`，`empty` / `fromList` 使用 `Hash(K)` 实例；后续操作自动沿用保存的函数。

### Zipper

原 `std/zipper` 已拆分为两个独立模块：

#### `std:list-zipper`

```ctm
ListZipper: (A: Type) -> Type

fromList: <A: Type>(List(A), Nat) -> Maybe(ListZipper(A))
focus: <A: Type>(ListZipper(A)) -> A
left: <A: Type>(ListZipper(A)) -> Maybe(ListZipper(A))
right: <A: Type>(ListZipper(A)) -> Maybe(ListZipper(A))
update: <A: Type>(ListZipper(A), A) -> ListZipper(A)
toList: <A: Type>(ListZipper(A)) -> List(A)
```

另导出实例 `impl <A: Type> Listable(ListZipper(A), A)`（通过 `import impl "std:list-zipper"` 引入）。

#### `std:tree-zipper`

```ctm
Tree: (A: Type) -> Type
Tree <- (A: Type) => newtype choice { Leaf, Node(Tree(A), A, Tree(A)) }
TreeZipper: (A: Type) -> Type

leaf: <A: Type>() -> Tree(A)
node: <A: Type>(Tree(A), A, Tree(A)) -> Tree(A)
fromTree: <A: Type>(Tree(A)) -> TreeZipper(A)
focus: <A: Type>(TreeZipper(A)) -> Tree(A)
update: <A: Type>(TreeZipper(A), Tree(A)) -> TreeZipper(A)
down: <A: Type>(TreeZipper(A)) -> Maybe(TreeZipper(A))
up: <A: Type>(TreeZipper(A)) -> Maybe(TreeZipper(A))
left: <A: Type>(TreeZipper(A)) -> Maybe(TreeZipper(A))
right: <A: Type>(TreeZipper(A)) -> Maybe(TreeZipper(A))
toTree: <A: Type>(TreeZipper(A)) -> Tree(A)
```

`FingerTree` 是 `Sequence` 的内部实现，位于 `std:finger-tree` 模块，目前提供基础的按大小缓存序列操作：`empty` / `cons` / `snoc` / `append` / `head` / `tail` / `toList` / `fromList` / `length` / `index` / `splitAt`。该模块不作为稳定的公开 API，需要自定义 measure 的版本时再另行扩展。

## 字符与字符串

核心类型 `Char`、`String` 与底层顶层神谕函数（如 `stringLength`、`stringCharAt`、`charIsDigit` 等）留在 prelude；用户分组 API 分别位于 `std:string` 与 `std:char`（不重复导出类型名）。

### `std:string`

建议限定导入 `Str = import("std:string")` 或选择性解构 `@{ trim, toLower } = import("std:string")`（`contains`、`indexOf`、`concat` 与 prelude 的 `List` 同名函数在裸导入时会报 `:import-conflict`）：

```ctm
length: String -> Nat
charAt: (String, Nat) -> Maybe(Char)
toChars: String -> List(Char)
fromChars: List(Char) -> String
substring: (String, Nat, Nat) -> String
lines: String -> List(String)
words: String -> List(String)
split: (String, String) -> List(String)
join: (List(String), String) -> String
trim: String -> String
startsWith: (String, String) -> Bool
endsWith: (String, String) -> Bool
toUpper: String -> String
toLower: String -> String
contains: (String, String) -> Bool
indexOf: (String, String) -> Maybe(Nat)
lastIndexOf: (String, String) -> Maybe(Nat)
replace: (String, String, String) -> String
repeat: (String, Nat) -> String
padStart: (String, Nat, String) -> String
padEnd: (String, Nat, String) -> String
concat: List(String) -> String
```

`Str.length` 直接给出字符串的码点数（如 `"😀"` 的 `length` 为 1），`Sized(String)` 实例同样提供 `length`。`Str.charAt(s, i)` 按 **0 起始码点下标** 取字符，越界返回 `None`；`Str.substring(s, start, len)` 第三个参数是**长度**而非结束下标，结束位置截断到字符串末尾，`start` 超出末尾时返回 `""`。`Str.words` 和 `Str.trim` 识别的空白只有四个 ASCII 字符：空格（32）、制表符（9）、换行 LF（10）、回车 CR（13），不含其他 Unicode 空白。`Str.lines` 只按 `\n` 切分，不剥离 `\r`（如 `"a\r\nb"` 第一段为 `"a\r"`），并保留末尾空串（`"a\n"` 得到 `["a", ""]`）；`os.reader.readLine` 的行尾 `\r` 处理与 `Str.lines` 不同。`Str.split` 的分隔串为空串时按单码点拆分。`toUpper`/`toLower` 使用宿主的 Unicode 大小写映射。

### `std:char`

```ctm
isDigit: Char -> Bool
isAlpha: Char -> Bool
isSpace: Char -> Bool
toUpper: Char -> Char
toLower: Char -> Char
toInt: Char -> Int
fromInt: Int -> Maybe(Char)
```

字符字面量写作 `'a'`，转义写法如 `'\n'`、`'\''`、`'\\'`。`fromInt`（底层 `charFromInt`）拒绝负数和 surrogate 码点。

## Nat

```ctm
plus: (Nat, Nat) -> Nat
pred: (Nat) -> Maybe(Nat)
half: total (Nat -> Nat)
isOdd: total (Nat -> Bool)
halfLess: (k: Nat) -> erase Less(half(S(S(k))), S(S(k)))
halfLessEven: (k: Nat, h: Nat,
  erase Equal(plus(h, h), S(S(k)))
) -> erase Less(h, S(S(k)))
halfLessOdd: (k: Nat, h: Nat,
  erase Equal(S(plus(h, h)), S(S(k)))
) -> erase Less(h, S(S(k)))
natToInt: Nat -> Int
```

`natToInt` 直接在 prelude 中提供，不单独建 `std:nat` 模块。

## 泛型 `min` / `max` 与 `std:int` / `std:float`

prelude 提供泛型 `min` 与 `max`（内核内部宇宙层级算子已更名为 `"std:levelMax"`）：

```ctm
min: <A: Type | Ord(A)>(A, A) -> A
max: <A: Type | Ord(A)>(A, A) -> A
```

prelude 另提供 `Positive`、`decPositive`、`intMeasure`、`intMeasureStep` 以及底层神谕 `intParse`、`floatParse`、`floatFloor`、`floatCeil`、`floatRound`。`intMeasure` 把非正数映射为 `Z`，把正数映射为对应的自然数。

模块 `std:int`：

```ctm
parse: String -> Maybe(Int)
abs: Int -> Int
pow: (Int, Nat) -> Int
toNat: Int -> Nat
```

模块 `std:float`：

```ctm
parse: String -> Maybe(Float)
floor: Float -> Int
ceil: Float -> Int
round: Float -> Int
abs: Float -> Float
```

`std:float` 的 `parse`（底层 `floatParse`）接受严格十进制浮点语法：可选 `+` 或 `-` 符号、十进制数字序列（至少 1 位数字，因此 `.5` 和 `1.` 合法，单独的 `.` 不合法）、可选 `.` 与小数数字、可选 `e`/`E` 加可选正负号的整数指数；不接受首尾空白、`NaN`/`Infinity` 字样、`#x10` 等 Lisp reader 语法、`1d3` 或多余尾部字符，失败返回 `None`。数值转换先把整数和小数位精确累加为任意精度整数，构造精确有理数后一次性按 IEEE round-to-nearest-even 舍入为 binary64（例如 `"0.1"` 精确等于字面量 `0.1`，长十进制位不会在乘指数前提前丢精度）。结果超出 binary64 最大有限值（如 `1e309`）时返回 `None`；过小正数下溢按最近舍入到 subnormal（如 `"5e-324"` 返回最小的正 subnormal）或带符号零。

`std:float` 的 `floor` 向 `-∞` 取整、`ceil` 向 `+∞` 取整、`round` 使用 round-half-to-even（如 `0.5` 舍入为 `0`、`2.5` 舍入为 `2`），三者都返回任意精度 `Int`；输入为 `NaN` 或 `±Infinity` 时报 `:invalid-argument` 运行时错误（不会抛出宿主 Lisp 异常）。浮点的规范 `Show` 文本：有限值用可往返（round-trip）的定点十进制（不带指数记法，整数浮点带 `.0`），特殊值固定输出 `NaN`、`Infinity`、`-Infinity`，负零输出 `-0.0`。`formatFloatFixed`（`std:format` 的 `formatFixed`）先取该二进制浮点的精确有理数值，乘 `10^digits` 后按 round-half-even 舍入（所以 `2.675` 保留 2 位是 `"2.67"`），负零保留负号（如 `digits=2` 时输出 `"-0.00"`）。

## 固定宽度数值类型

```ctm
Int8
Int16
Int32
Int64
UInt8
UInt16
UInt32
UInt64
Float32
Float64 = Float
```

固定宽度整数、`Float32` 均为满足 `Unrestricted` 的内建数值类型，`Eq`、`Ord`、`Add`、`Mul`、`Neg`、`Div`、`Show` 均有对应实例；`Mod` 只在 `Int` 和固定宽度整数上提供实例，浮点类型暂不实现取模。

转换函数：

```ctm
int8ToInt: (Int8) -> Int
int16ToInt: (Int16) -> Int
int32ToInt: (Int32) -> Int
int64ToInt: (Int64) -> Int
uint8ToInt: (UInt8) -> Int
uint16ToInt: (UInt16) -> Int
uint32ToInt: (UInt32) -> Int
uint64ToInt: (UInt64) -> Int

intToInt8: (Int) -> Int8
intToInt16: (Int) -> Int16
intToInt32: (Int) -> Int32
intToInt64: (Int) -> Int64
intToUInt8: (Int) -> UInt8
intToUInt16: (Int) -> UInt16
intToUInt32: (Int) -> UInt32
intToUInt64: (Int) -> UInt64

float32FromInt: (Int) -> Float32
float32ToFloat: (Float32) -> Float
floatToFloat32: (Float) -> Float32
```

固定宽度到 `Int` 是精确扩展；`Int` 到固定宽度按目标位宽取模（补 0 / 符号扩展 / 截断），全部为 total，不做范围失败返回。字面量 `x: Int8 = 300` 报编译期范围错误；显式转换 `int8ToInt(cast(300))` 按截断得到 `44`。

## std:format

`import("std:format")`（或限定导入 `Fmt = import("std:format")`）共导出 16 项，包含既有快捷函数与结构化格式化选项：

```ctm
showIntBase: (Int, Nat) -> Maybe(String) // base 2..36，小写数字
showIntHex: (Int) -> String              // 等价于 base 16
showIntBinary: (Int) -> String           // 等价于 base 2
formatFixed: (Float, Nat) -> String      // 固定小数位数，round-half-even

Align = choice { Left, Right, Center }
Sign = choice { MinusOnly, Always, Space }
IntBase = choice { Binary, Octal, Decimal, Hex, HexUpper }

IntOptions = {
  base: IntBase,
  width: Nat,
  align: Align,
  fill: Char,
  sign: Sign,
  prefix: Bool
}

FloatOptions = {
  precision: Maybe(Nat),
  width: Nat,
  align: Align,
  fill: Char,
  sign: Sign
}

TextOptions = {
  width: Nat,
  align: Align,
  fill: Char
}

defaultInt: IntOptions       // Decimal, width=0, Right, ' ', MinusOnly, prefix=False
defaultFloat: FloatOptions   // None, width=0, Right, ' ', MinusOnly
defaultText: TextOptions     // width=0, Left, ' '

formatInt: (Int, IntOptions) -> String
formatFloat: (Float, FloatOptions) -> String
formatText: (String, TextOptions) -> String
```

推荐配合记录展开更新使用（受益于双向类型推导，构造子无需模块前缀或 `as` 标注）：

```ctm
Fmt = import("std:format")

Fmt.formatFloat(3.14159, { ...Fmt.defaultFloat, width = 10, precision = Some(2), align = Left })
// => "3.14      "

Fmt.formatInt(255, { ...Fmt.defaultInt, base = HexUpper, width = 8, fill = '0', prefix = True })
// => "0X0000FF"

Fmt.formatText("hi", { ...Fmt.defaultText, width = 5, align = Center, fill = '-' })
// => "-hi--"
```

契约与边界规则：

- `IntBase` 使用 `Decimal`（而非 `Dec`），避免与 prelude 的可判定性类型 `Dec` 同名。
- `showIntBase` 在 base 不在 2..36 时返回 `None`；负数输出带 `-` 号。`formatFixed` 补齐指定小数位，采用 round-half-even；`digits = 0` 时不输出小数点，`-0.0` 保留负号，`NaN` 输出 `NaN`，无穷输出 `Infinity`/`-Infinity`。
- **进制前缀**（`prefix = True`）：`Binary` -> `"0b"`、`Octal` -> `"0o"`、`Decimal` -> `""`、`Hex` -> `"0x"`、`HexUpper` -> `"0X"`；负号始终在前缀之前（如 `"-0xff"`）。
- **符号显示**（`Sign`）：`MinusOnly` 仅负数（含 `-0.0`、`-Infinity`）输出 `"-"`；`Always` 非负数（含 `0`）输出 `"+"`；`Space` 非负数（含 `0`）输出 `" "`。`NaN` 在任何 `Sign` 下都不添加 `+` 或空格符号。
- **对齐与宽度**：按 Unicode 码点长度 `stringLength` 计算；内容长度 ≥ `width` 时原样返回不截断。`Left` 右侧补齐、`Right` 左侧补齐、`Center` 两侧均分（奇数余量**左少右多**，如总需补 3 格 -> 左 1 右 2）。
- **零填充**：仅当有限整数或有限浮点且 `fill == '0'`、`align == Right` 时，将 `'0'` 插入符号与前缀之后、数字之前（如 `"-00042"`、`"0x00ff"`、`"0X0000FF"`、`"+003.14"`、`"-000.00"`）；其他填充字符或对齐方式一律在外侧填充。
- **浮点特例**：`precision = None` 使用 `showFloat`，`Some(d)` 使用 `formatFloatFixed`（round-half-even）。`-0.0` 保留负号。`NaN`、`Infinity`、`-Infinity` 不触发数字前零填充，且 `fill == '0'` 时退化为空格 `' '` 对齐。

## std:test

单元测试模块 `std:test` 提供测试树构造子与断言组合子，供 `*.test.ctm` 文件和 `castam test` 使用。可以直接裸导入 `import("std:test")`（不与 prelude 命名冲突），也可以绑定为命名空间 `T = import("std:test")`。

```ctm
TestResult = choice { Pass, Fail(List(String)) }

Test <- choice {
  PureCase(String, () -> TestResult),
  IOCase(String, affine IO -> affine { result: TestResult, io: affine IO }),
  Skipped(String),
  Suite(String, List(Test)),
  Group(List(Test))
}

suite: (String, List(Test)) -> Test
test: (String, () -> TestResult) -> Test
testIO: (String, affine IO -> affine { result: TestResult, io: affine IO }) -> Test
skip: (String, () -> TestResult) -> Test
testEach: <A: Type>(String, List(A), A -> TestResult) -> Test

expectEq: <A: Type | Eq(A) & Show(A)>(A, A) -> TestResult
expectTrue: Bool -> TestResult
expectFalse: Bool -> TestResult
expectSome: <A: Type>(Maybe(A)) -> TestResult
expectNone: <A: Type>(Maybe(A)) -> TestResult
expectOk: <A: Type, E: Type | Show(E)>(Result(A, E)) -> TestResult
expectErr: <A: Type, E: Type | Show(A)>(Result(A, E)) -> TestResult
fail: String -> TestResult
expectAll: List(TestResult) -> TestResult
```

`suite` 按层次组织测试并在报告路径中以 `" > "` 连接名称；`test` 构造纯测试用例；`testIO` 构造带 `affine IO` 的用例，运行时为每个用例注入隔离的 `IO` 令牌，并在结束后释放该用例泄漏的文件句柄、通道和 actor；`skip` 标记跳过用例而不执行其函数体；`testEach` 为列表元素生成带 1 起始序号的用例（`"<name> [1]"`、`"<name> [2]"`……）。

`expectEq(actual, expected)` 扁平接收实际值与期望值（data-first），可直接写 `expectEq(actual, expected)`，或配合管道与 section 语法写 `` actual |> `expectEq(_, expected)` ``（两种写法均支持 `Maybe` 等构造子从左到右的双向类型推断），失败时输出 `"expected: " + show(expected) + "\nactual:   " + show(actual)`。`expectTrue` / `expectFalse` / `expectSome` / `expectNone` / `expectOk` / `expectErr` 分别检查布尔值、`Maybe` 与 `Result`；`fail` 无条件失败；`expectAll` 顺序聚合一组 `TestResult`，全部为 `Pass`（或空列表）时返回 `Pass`，否则按原顺序收集所有 `Fail` 消息。

测试文件须命名为 `*.test.ctm` 并导出 `tests: List(Test)`（`export { tests }`），由 `castam test [project-root | file.test.ctm] [--filter SUBSTRING]` 发现并执行。

## 文件与流

`IOError` 是文件与流操作共用的错误类型：

```ctm
IOError = choice {
  NotFound(String),
  PermissionDenied(String),
  InvalidPath(String),
  IoFailure(String)
}
```

`ReadLine` 表示行读取结果：

```ctm
ReadLine = choice {
  Line(String),
  Eof,
  Failed(IOError)
}
```

`Reader` 和 `Writer` 是核心 prelude 中的仿射流句柄类型。它们通过 `os` 的标准流和文件打开函数获得，流操作挂在 `os.reader` 与 `os.writer` 两个嵌套子组合上（底层 prelude 顶层神谕为 `readerReadLine`、`readerReadAll`、`readerReadAllLines`、`readerClose`、`writerWriteString`、`writerWriteLine`、`writerFlush`、`writerClose`）：

```ctm
os.reader.readLine: (affine Reader, affine IO)
  -> { result: ReadLine, reader: affine Reader, io: affine IO }

os.reader.readAll: (affine Reader, affine IO)
  -> { result: Result(String, IOError), reader: affine Reader, io: affine IO }

os.reader.readAllLines: (affine Reader, affine IO)
  -> { result: Result(List(String), IOError), reader: affine Reader, io: affine IO }

os.reader.close: (affine Reader, affine IO)
  -> { result: Result(Unit, IOError), io: affine IO }

os.writer.writeString: (affine Writer, String, affine IO)
  -> { result: Result(Unit, IOError), writer: affine Writer, io: affine IO }

os.writer.writeLine: (affine Writer, String, affine IO)
  -> { result: Result(Unit, IOError), writer: affine Writer, io: affine IO }

os.writer.flush: (affine Writer, affine IO)
  -> { result: Result(Unit, IOError), writer: affine Writer, io: affine IO }

os.writer.close: (affine Writer, affine IO)
  -> { result: Result(Unit, IOError), io: affine IO }
```

`os.reader.readLine` 读取一行，返回内容不含行结束符，`\r\n` 和 `\n` 都识别为行结束。空行返回 `Line("")`，到达 EOF 返回 `Eof`。`os.reader.readAll` 读取当前位置到 EOF 的全部文本，`os.reader.readAllLines` 读取剩余全部行并返回 `Ok(List(String))`。`os.writer.writeLine` 写入字符串后追加 `\n`，`os.writer.writeString` 不追加换行。`close` 消费句柄。普通文件句柄在作用域丢弃时由运行时关闭，标准流视图关闭时不关闭宿主标准流。

打开流的结果是专门的 `choice`：

```ctm
OpenReaderResult = choice {
  OpenedReader(affine Reader),
  OpenReaderFailed(IOError)
}

OpenWriterResult = choice {
  OpenedWriter(affine Writer),
  OpenWriterFailed(IOError)
}
```

## os

`IO` 是核心原语。`OSState`（`choice { Ready, Running, Done }`）与 `OSWorld = World(OSState)` 由核心 prelude 提供，无需在程序中重新声明。下面是 `os` 组合值的字段签名：

```ctm
start: affine OSWorld(Ready)
  -> { world: affine OSWorld(Running), io: affine IO, args: List(String) }

print: (String, affine IO) -> affine IO
readLine: affine IO -> { result: ReadLine, io: affine IO }
randomInt: (Int, Int, affine IO) -> { result: Int, io: affine IO }

exit: (affine OSWorld(Running), affine IO) -> affine OSWorld(Done)
exitWithCode: (affine OSWorld(Running), Int, affine IO) -> affine OSWorld(Done)
exitFailure: (affine OSWorld(Running), Int, affine IO) -> affine OSWorld(Done)

stdin: affine IO -> { reader: affine Reader, io: affine IO }
stdout: affine IO -> { writer: affine Writer, io: affine IO }
stderr: affine IO -> { writer: affine Writer, io: affine IO }

openRead: (String, affine IO) -> { result: OpenReaderResult, io: affine IO }
openWrite: (String, affine IO) -> { result: OpenWriterResult, io: affine IO }
openAppend: (String, affine IO) -> { result: OpenWriterResult, io: affine IO }

readFile: (String, affine IO) -> { result: Result(String, IOError), io: affine IO }
writeFile: (String, String, affine IO) -> { result: Result(Unit, IOError), io: affine IO }
appendFile: (String, String, affine IO) -> { result: Result(Unit, IOError), io: affine IO }
exists: (String, affine IO) -> { result: Result(Bool, IOError), io: affine IO }
listDir: (String, affine IO) -> { result: Result(List(String), IOError), io: affine IO }
getEnv: (String, affine IO) -> { result: Maybe(String), io: affine IO }
currentTimeMillis: affine IO -> { result: Int, io: affine IO }
printErr: (String, affine IO) -> affine IO
println: (String, affine IO) -> affine IO
printlnErr: (String, affine IO) -> affine IO
```

`os.start` 是唯一发放根 `affine IO` 的地方，同时返回 `Running` 的 `OSWorld` 令牌和启动参数列表。`print`、`readLine`、`randomInt` 等都是组合值 `os` 的字段，接收 `affine IO` 令牌（结果放在返回组合的 `result`/`io` 字段里），并不挂在 `IO` 类型上。`os.randomInt(lo, hi, io)` 返回**闭区间 `[lo, hi]`**（含两端）内的随机 `Int`（`lo > hi` 时报 `:invalid-argument` 运行时错误）；它是非确定性效果操作，**不使用 `Seed` 算法**，也不承诺跨运行可复现。

纯随机序列用 `std:seed`（底层 prelude 顶层神谕为 `seedFromInt`、`seedNext`）：`fromInt: Int -> Seed` 取 `Int` 的低 64 位（模 `2^64`）作为初始状态，`next: Seed -> { result: Int, seed: Seed }` 按版本化 SplitMix64 算法（版本 `:splitmix64-v1`，64 位无符号回绕）推进一步，`result` 返回 `[0, 2^64 - 1]` 范围内的无符号 64 位整数，`seed` 是推进后的下一个种子。`Seed` 是纯函数，给定相同种子结果完全确定，并且种子变化显式通过返回值传递。`os.exit(world, io)` 以退出码 0 退出，`exitWithCode(world, code, io)` 允许退出码 `0–255`，`exitFailure(world, code, io)` 要求退出码 `1–255`（收到 0 或范围外退出码报 `:invalid-argument` 运行时错误）；这三个退出函数同时消费 `affine IO` 与 `OSWorld` 令牌。

`os.stdin`、`os.stdout`、`os.stderr` 返回标准流的仿射视图。`openRead` 以只读方式打开文件，`openWrite` 创建或截断文件后写入，`openAppend` 创建文件或追加到末尾。`readFile`、`writeFile`、`appendFile` 按 UTF-8 读写整个文件。`exists` 检查路径是否存在，`listDir` 返回目录项名称列表，不包含 `.` 和 `..`，按 Unicode 标量顺序排序。`getEnv` 在变量不存在时返回 `None`。`currentTimeMillis` 返回 Unix 纪元以来的毫秒数。`printErr` 向标准错误输出，不追加换行。

## do 与 let!

`do` 块列出要托管自动重绑的令牌变量；块内所有调用（`let!` 右侧、`else!` 分支、普通 `let` 与尾表达式）都必须**显式传入全部参数**，不做隐式令牌补参。`let!` 绑定结果组合的 `result` 字段，并把返回结果中的同名令牌字段自动重绑覆盖。

```ctm
echoOnce: affine IO -> { result: Unit, io: affine IO }
echoOnce = (io) =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! {
      @Eof => os.print("eof", io),
      @Failed(_) => os.print("read failed", io)
    } in
    os.print(text, io)
  }
```

`let!` 支持反驳模式。`else` 是普通兜底值，`else!` 是从失败值到结果类型的处理器（支持 `{ @Pat => body, ... }` 分支块，与 `match (x) { ... }` / `match (a, b) { ... }` 语法一致）。令牌字段在模式匹配前更新，成功分支和失败分支都使用新的令牌。`else!` 的分支覆盖和左侧成功模式合并检查。

结果组合统一使用 `result` 加上具体令牌字段。`io` 字段对应 `affine IO`，`reader` 对应 `affine Reader`，`writer` 对应 `affine Writer`，`tx`/`rx` 对应通道端点，`world` 对应 `OSWorld` 令牌。块内令牌变量需要与字段同名。`let!` 右侧必须返回记录（不接受直接返回单个裸令牌的函数；纯 `T1 -> T2` 转换请直接用 `let tok = f(tok) in`）。

## 并发

```ctm
Actor: (M: Type) -> Type
Join: (S: Type) -> Type
Sender: (A: Type) -> Type
Receiver: (A: Type) -> Type

spawn: <S: Type, M: Type>(
  linear S,
  linear ((linear S, linear M, affine IO) ->
          linear { state: linear S, io: affine IO }),
  affine IO
) -> { io: affine IO, actor: Actor(M), join: linear Join(S) }

actorSend: <M: Type>(Actor(M), linear M, affine IO)
  -> { result: choice { Sent, Closed(linear M) }, io: affine IO }

actorStop: <M: Type>(Actor(M), affine IO) -> affine IO

actorJoin: <S: Type>(linear Join(S), affine IO)
  -> { state: linear S, io: affine IO }

channel: <A: Type | Unrestricted(A)>(Nat, affine IO)
  -> { tx: affine Sender(A), rx: affine Receiver(A), io: affine IO }

channelSend: <A: Type | Unrestricted(A)>(affine Sender(A), A, affine IO)
  -> { result: choice { Sent, Closed }, tx: affine Sender(A), io: affine IO }

channelRecv: <A: Type | Unrestricted(A)>(affine Receiver(A), affine IO)
  -> { result: choice { Msg(A), Closed }, rx: affine Receiver(A), io: affine IO }
```

这是并发计算和并发 IO 的神谕。`spawn` 分叉父 `affine IO`，给子 actor 独立 `affine IO`。actor 的最终状态和其中的 `World` 或线性资源通过线性 `Join` 归还。`Sender(A)` 和 `Receiver(A)` 是仿射端点，通道收发同时消费并返回 `affine IO` 与对应端点（便于 `do (io, tx, rx)` 自动重绑）。通道负载要求满足 `Unrestricted(A)`。mailbox 容量由运行时配置决定，不写在 `spawn` 签名里。队列满时 `actorSend` 阻塞。通道容量为 0 时会合，大于 0 时有界缓冲，满时发送阻塞。任一端点关闭后，`channelSend` 和 `channelRecv` 幂等地返回 `{ result = Closed, tx/rx, io }`。当前语义不承诺调度公平性、跨 actor 全局顺序、无死锁或消息必然送达。

## 运算符

| 运算符 | 接口          | 等价形式                    |
| ------ | ------------- | --------------------------- |
| `+`    | `Add`         | `add(a, b)`                 |
| `-`    | `Neg` / `Add` | `neg(a)` / `add(a, neg(b))` |
| `*`    | `Mul`         | `mul(a, b)`                 |
| `/`    | `Div`         | `div(a, b)`                 |
| `%`    | `Mod`         | `mod(a, b)`                 |
| `==`   | `Eq`          | `eq(a, b)`                  |
| `!=`   | `Eq`          | `!eq(a, b)`                 |
| `<`    | `Ord`         | `less(a, b)`                |
| `>`    | `Ord`         | `less(b, a)`                |
| `<=`   | `Ord`         | `!less(b, a)`               |
| `>=`   | `Ord`         | `!less(a, b)`               |
| `&&`   | `Bool`        | 逻辑与                      |
| `\|\|` | `Bool`        | 逻辑或                      |
| `!`    | `Bool`        | 逻辑非                      |
| `\|>`  | —             | 管道                        |
| `<\|`  | —             | 分支                        |
