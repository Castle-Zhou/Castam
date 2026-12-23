# 0x0E Castam 证明与等式

> 核心 prelude 已提供本章用到的 `plus`、`cong`、`sym`、`trans`、`plusZLeft`、`plusZRight`、`plusS`、`plusComm`、`Dec`、`decEqNat`、`DecEq`、`decEq`、`noZS`、`noSZ` 与 `sInjective`，`Equal`、`Refl` 是核心内建定义，`rewrite`、`decide` 是核心关键字。下面为了讲解证明过程会写出它们的定义或片段；实际程序中直接使用这些名字即可，不要重复声明。

## 命题即类型

类型不只是数据的分类，也可以表示命题。

一个类型有值，就表示对应的命题成立。没有值，就表示命题不成立。比如，`Void` 没有值，所以它表示假。`Unit` 有一个值 `{}`，所以它表示真。

用于构造证明的计算必须 total，证明所依赖的函数也必须 total。一个不停调用自身的函数即使声称返回 `Void`，也没有真正给出值。把它留在普通运行时计算中不会产生问题，但不能把它当成证明。

不能确认 total 的函数也不能出现在证明命题的计算位置。要证明与它有关的性质，需要先给出 total 的定义或独立的 total 模型。

## 等式类型

在 Castam 中，最简单的命题是等式。`Equal(x, y)` 是一个表示 `x` 等于 `y` 的类型，它的值就是 `x` 等于 `y` 的证明。如果 `x` 与 `y` 不相等，那就不会有这个类型的值。

```ctm
Equal: <A: Type>(A, A) -> Type
```

`A` 是隐式的，平时写 `Equal(x, y)`，类型可以直接从 `x` 和 `y` 推断。推断不出时写 `Equal<Int>(x, y)`。

`Equal` 是神谕类型，不能用 `choice` 定义。`Equal(x, y)` 的形成不要求 `x` 和 `y` 定义性相等。只有构造 `Refl` 时，才要求两边定义性相等。普通 `choice` 表达不了这种带索引的构造子。

等式的证明只有一个构造子：

```ctm
Refl: <A: Type, x: A>(erase Equal(x, x))
```

`Refl` 不带参数，`A` 和 `x` 由期望类型推断。`Refl` 表示 `x` 与 `x` 相等的证明。`erase` 表示这个证明只在类型检查时存在，运行时不占空间。

```ctm
oneEqOne: erase Equal(1, 1)
oneEqOne = Refl
```

`1` 和 `1` 是同一个表达式，`Refl` 的类型 `Equal(x, x)` 取 `x = 1`，正好是 `Equal(1, 1)`。

`plus(Z, m)` 也能直接 `Refl`。`plusZLeft` 已由标准库提供，这里展示它的证明：

```ctm
plusZLeft: (m: Nat) -> erase Equal(plus(Z, m), m)
plusZLeft = (m) => Refl
```

`plus` 已由核心 prelude 提供，回顾一下它的定义：

```ctm
plus: (Nat, Nat) -> Nat
plus <- (@Z, b) => b
  <| (@S(a), b) => S(plus(a, b))
```

可以发现，从定义上看，`plus(Z, m)` 会被归约成 `m`。目标从 `Equal(plus(Z, m), m)` 变成 `Equal(m, m)`，`Refl` 正好能构造。这里的归约发生在类型检查时，不是运行时。

## 归纳证明

`plus(n, Z) = n` 不能直接 `Refl`，因为 `plus(n, Z)` 不会自动归约成 `n`。

```ctm
plusZRight: (n: Nat) -> erase Equal(plus(n, Z), n)
```

`plusZRight` 已由标准库提供；下面先写 `Z` 分支展示推演过程：

```ctm
plusZRight <- (@Z) => Refl
  <| (@S(n)) => ?
```

`plus(Z, Z)` 归约成 `Z`，目标是 `Equal(Z, Z)`，那直接就是 `Refl`。

那对于 `S(k)` 分支，我们想要证明：

```text
Equal(plus(S(k), Z), S(k))
```

按 `plus` 的定义，`plus(S(k), Z)` 是 `S(plus(k, Z))`，所以目标变成：

```text
Equal(S(plus(k, Z)), S(k))
```

归纳假设 `plusZRight(k)` 是：

```text
Equal(plus(k, Z), k)
```

目标正好是归纳假设的两边各套一个 `S`。这里需要一个东西，把 `Equal(a, b)` 变成 `Equal(S(a), S(b))`。这个东西叫 `cong`，它已由标准库提供，签名如下：

```ctm
cong: <A: Type, B: Type, x: A, y: A>(
  f: (A) -> B, erase Equal(x, y)
) -> Equal(f(x), f(y))
```

`cong` 是 congruence（同余）的缩写。

所以 `S(k)` 分支写成（标准库中的 `plusZRight` 完整定义与这里一致，实际程序无需复制）：

```ctm
plusZRight <- (@Z) => Refl
  <| (@S(k)) => cong(S, plusZRight(k))
```

`cong(S, plusZRight(k))` 把 `plusZRight(k)` 的两边套上 `S`，得到 `Equal(S(plus(k, Z)), S(k))`，由刚刚我们的推演，这正好就是目标。

`cong` 本身对任何 `f` 都恒成立。它在这里的作用，是把归纳假设从 `k` 推到 `k + 1`。这样我们就使用数学归纳法完成了 `plusZRight` 的证明，可以发现 `plusZRight` 对每个自然数 `n` 都有取值，即命题成立。

再看一条引理。`plusS` 同样由标准库提供：

```ctm
plusS: (n: Nat, m: Nat) -> erase Equal(plus(n, S(m)), S(plus(n, m)))
plusS <- (@Z, m) => Refl
  <| (@S(k), m) => cong(S, plusS(k, m))
```

当 `n = Z` 时，`plus(Z, S(m))` 展开成 `S(m)`，右边的 `S(plus(Z, m))` 也是 `S(m)`，两边一样，`Refl` 就行。

当 `n = S(k)` 时，`plus(S(k), S(m))` 展开成：

```ctm
S(plus(k, S(m)))
```

而 `S(plus(S(k), m))` 展开成：

```ctm
S(S(plus(k, m)))
```

`plusS(k, m)` 说的是 `Equal(plus(k, S(m)), S(plus(k, m)))`。两边套上 `S`：

```ctm
Equal(S(plus(k, S(m))), S(S(plus(k, m))))
```

这正好是 `n = S(k)` 的目标。所以这一分支写 `cong(S, plusS(k, m))`。

## sym 和 trans

`sym` 是 symmetry（对称性）的缩写，用来交换等式的两边。它已由标准库提供，签名和用法如下：

```ctm
sym: <A: Type, x: A, y: A>(erase Equal(x, y)) -> Equal(y, x)

sym(plusZRight(m))
// Equal(m, plus(m, Z))
```

`plusZRight(m)` 是 `Equal(plus(m, Z), m)`，那么 `sym(plusZRight(m))` 就是 `Equal(m, plus(m, Z))`。

`trans` 是 transitivity（传递性）的缩写，用来把两条等式接起来。它已由标准库提供，签名和用法如下：

```ctm
trans: <A: Type, x: A, y: A, z: A>(
  erase Equal(x, y), erase Equal(y, z)
) -> Equal(x, z)

trans(plusZLeft(m), sym(plusZRight(m)))
// Equal(plus(Z, m), plus(m, Z))
```

`plusZLeft(m)` 是 `Equal(plus(Z, m), m)`，`sym(plusZRight(m))` 是 `Equal(m, plus(m, Z))`，接起来就是 `Equal(plus(Z, m), plus(m, Z))`。

## rewrite

`rewrite` 是核心关键字，用一条等式改写目标。单步改写写 `rewrite(proof, expr)`。多步连续改写可以用顺序块 `rewrite { ... }`。

```ctm
rewrite: <A: Type, x: A, y: A, P: A -> Type>(
  erase Equal(x, y), P(x)
) -> P(y)
```

`plusComm` 已由标准库提供；对 `plus` 的交换律可以用顺序块证明：

```ctm
plusComm: (n: Nat, m: Nat) -> erase Equal(plus(n, m), plus(m, n))
plusComm <-
  (@Z, m) => sym(plusZRight(m))
  <| (@S(k), m) => rewrite { plusComm(k, m), plusS(m, k), Refl }
```

`rewrite { ... }` 的规则很简单：

- 花括号内用逗号分隔步骤，允许尾逗号；至少要写 2 项。
- 除最后一项外，每一项都是一条等式证明，按从左到右的顺序依次改写当前目标。最后一项是改写后剩余目标的证明，通常是 `Refl`。
- 顺序块只是语法糖。`rewrite { p1, p2, final }` 等价于 `rewrite(p1, rewrite(p2, final))`，`p` 的二元形式与顺序块使用完全相同的方向推断规则；想改变方向偏好时可以写 `sym(p)`。证明只在编译期存在，运行时没有额外开销。

先看 `n = Z`。目标是 `Equal(plus(Z, m), plus(m, Z))`。`plus(Z, m)` 展开成 `m`，所以目标就是 `Equal(m, plus(m, Z))`。`plusZRight(m)` 说的是 `Equal(plus(m, Z), m)`，`sym` 把它反过来，正好是这个目标。

再看 `n = S(k)`。目标是 `Equal(plus(S(k), m), plus(m, S(k)))`。`plus(S(k), m)` 展开成 `S(plus(k, m))`，目标变成：

```text
Equal(S(plus(k, m)), plus(m, S(k)))
```

归纳假设 `plusComm(k, m)` 是 `Equal(plus(k, m), plus(m, k))`。先用它把目标里的 `plus(k, m)` 换掉：

```text
Equal(S(plus(m, k)), plus(m, S(k)))
```

`plusS(m, k)` 是 `Equal(plus(m, S(k)), S(plus(m, k)))`。再用它把 `plus(m, S(k))` 换掉：

```text
Equal(S(plus(m, k)), S(plus(m, k)))
```

两边一样，`Refl` 收尾。

上面的 `rewrite { plusComm(k, m), plusS(m, k), Refl }` 按定义展开就是：

```ctm
rewrite(plusComm(k, m),
  rewrite(plusS(m, k), Refl))
```

步骤较多时也可以先用 `let` 给中间证明命名，再放进顺序块：

```ctm
plusComm <-
  (@Z, m) => sym(plusZRight(m))
  <| (@S(k), m) =>
    let @ = {
      ih = plusComm(k, m),
      step = plusS(m, k)
    } in
    rewrite { ih, step, Refl }
```

## Dec

`Dec` 是 decidable（可判定的）的缩写，表示一个命题是否可判定。它已由标准库提供，定义如下：

```ctm
Dec: (A: Type) -> Type
Dec = (A: Type) => choice { Yes(A), No((A) -> Void) }
```

`Dec(A)` 的值只有两种：

- `Yes(proof)`。`A` 成立，`proof` 是 `A` 的证明。
- `No(contra)`。`A` 不成立，`contra` 能把 `A` 变成 `Void`。

等式也可以判定：

```ctm
decEq11: Dec(Equal(1, 1))
decEq11 = Yes(Refl)
```

`1` 和 `1` 归一化后相同，`Refl` 能证明 `Equal(1, 1)`。

`No` 的负载是一个函数。`Equal(1, 2)` 没有证明，所以这个函数的分支不可能执行。Castam 用 `impossible` 标记不可能分支：

```ctm
no12: Equal(1, 2) -> Void
no12 = (@Refl) => impossible
```

`impossible` 表示这个分支不可能到达。编译器会检查 `@Refl` 确实匹配不了 `Equal(1, 2)`，此时相当于分支返回 `Void`。

```ctm
decEq12: Dec(Equal(1, 2))
decEq12 = No(no12)
```

`noZS`、`noSZ`、`sInjective` 已由标准库提供。注意 prelude 中的精确签名如下：`noZS` 处理 `Equal(S(n), Z)`，`noSZ` 处理 `Equal(Z, S(n))`，两者都把自然数 `n` 和证明 `p` 作为两个显式参数接收：

```ctm
noZS: (n: Nat, Equal(S(n), Z)) -> Void
noZS = (n, p) => p |> ((@Refl) => impossible)

noSZ: (n: Nat, Equal(Z, S(n))) -> Void
noSZ = (n, p) => p |> ((@Refl) => impossible)
```

`@Refl` 匹配时 `Z` 和 `S(k)` 归约后不同，这个分支不可能，所以用 `impossible`。`sInjective` 则说明 `S` 是单射（证明思路如下）：

```ctm
sInjective: <k: Nat, j: Nat>(Equal(S(k), S(j))) -> Equal(k, j)
sInjective = <k, j>(@Refl) => Refl
```

如果 `S(k)` 等于 `S(j)`，`@Refl` 模式会让 `S(k)` 和 `S(j)` 统一，`k` 和 `j` 也跟着统一。所以分支里的 `Refl` 就是 `Equal(k, j)` 的证明。

prelude 中的 `decEqNat` 组合这几个引理和 `cong` 完成自然数等式判定（以下即 prelude 中的实际定义）：

```ctm
decEqNat: (n: Nat, m: Nat) -> Dec(Equal(n, m))
decEqNat <-
  (@Z, @Z) => Yes(Refl)
  <| (@Z, @S(k)) => No(p => noSZ(k, p))
  <| (@S(k), @Z) => No(p => noZS(k, p))
  <| (@S(k), @S(j)) =>
    decEqNat(k, j) |> (
      (@Yes(p)) => Yes(cong(S, p))
      <| (@No(c)) => No(p2 => c(sInjective(p2)))
    )
```

`Z` / `Z` 直接 `Yes(Refl)`。`Z` / `S(k)` 和 `S(k)` / `Z` 分别用 `noSZ` / `noZS` 包装反证。`S(k)` / `S(j)` 先递归判定 `k` 和 `j`。`Yes(p)` 时用 `cong(S, p)` 得到 `Equal(S(k), S(j))` 的证明；`No(c)` 时用 `sInjective` 从 `Equal(S(k), S(j))` 反证中提取 `Equal(k, j)` 交给 `c`，得到 `Void`。

## DecEq 与 decide

自然数、布尔等类型的相等可以用 `Dec(Equal(x, y))` 表达可判定性。为了让等式判定也能按接口组合和泛型调用，prelude 提供 `DecEq` 接口及 `decEq` 方法：

```ctm
DecEq = interface (A: Type) => {
  decEq: (x: A, y: A) -> Dec(Equal(x, y))
}
```

prelude 已提供 `DecEq(Nat)`、`DecEq(Bool)` 实例，以及 `DecEq(List(A))` 实例（当 `A` 满足 `DecEq(A)` 约束时可用，方法由 `decEqList` 提供）。`Nat` 实例的方法体就是 `decEqNat`。在顶层有具体类型实例时可直接调用 `decEq(...)`，在泛型函数中也可以用约束调用：

```ctm
viaInst: Dec(Equal<Nat>(3, 3))
viaInst = decEq(3, 3)

genDec: <A: Type | DecEq(A)>(x: A, y: A) -> Dec(Equal(x, y))
genDec = (x, y) => decEq(x, y)
```

写类型注解时注意：数字字面量默认类型是 `Int`，而 `decEqNat` 作用在 `Nat` 上；给自然数等式写注解时使用 `Equal<Nat>(x, y)`（或给元素使用带 `Nat` 类型的列表），避免默认成 `Int` 导致类型域不一致。

`decide(expr)` 是核心关键字形式的特殊指令，用 `Dec` 判定器在编译期直接交出当前命题的证明，省去手动从 `Yes`/`No` 分支里拆证明的过程：

```ctm
lessExample: Less(2, 5)
lessExample = decide(decLess(2, 5))

eqExample: Equal<Nat>(2, 2)
eqExample = decide(decEq(2, 2))

listEqExample: Equal<List(Nat)>([2, 3], [2, 3])
listEqExample = decide(decEq([2, 3], [2, 3]))
```

`decide(expr)` 的规则如下：

- 必须恰好接收 1 个参数，且参数类型是 `Dec(P)`（缺省或多传参数报 `arity-mismatch`，非 `Dec` 参数报 `type-mismatch`）。在已知目标类型 `P` 的位置，`P` 取自期望类型；没有类型注解的位置会从参数的 `Dec(P)` 类型推断出 `P`，例如 `x = decide(decLess(1, 3))` 得到 `Less(1, 3)`。
- 参数的 core 项引用的全局定义必须 pure 且 total（复用类型级计算门禁）；不满足时报 `:non-total-in-type` 或 `:impure-in-type`，判定不会执行死循环。
- 编译器在类型检查时把参数求值到结果：得到 `Yes(p)` 时，把 `p` 作为证明项交给内核按目标类型 `P` 再做一次类型检查，通过后作为整个 `decide(expr)` 表达式的结果；得到 `No(...)` 时报 `decide-refuted`（命题被判定为假）。
- 如果参数是未绑定的局部判定变量，或者含自由变量导致判定器无法归约成 `Yes` / `No`，报 `decide-stuck`。因此 `decide` 适合判定器能算完的具体命题；`Equal(plus(n, Z), n)` 这类含自由变量的引理仍需用归纳引理 `plusZRight(n)` 或显式等式推导。

`decide` 产出的仍是普通的 `Equal` / `P` 证明项，运行时照常擦除，不会给程序增加判定器或证明的运行时开销。

## 等式理论约定

Castam 的等式是 intensional 的。

- `Equal` 的证明在类型检查中定义性无关：若 `p` 和 `q` 都是同一类型 `Equal(x, y)` 的证明，则 `p ≡ q`。因此 `Equal(p, q)` 可以直接用 `Refl` 证明，K 和 UIP 对 `Equal` 的证明定义性成立；这里没有引入独立的 K/UIP 公理值。
- 证明无关仅限 `Equal` 的证明。普通 `Type` 数据、非 `Equal` 命题和 `Eq(A)` 接口中的 `eq` 结果仍按各自的构造与值区分；不引入 `propext` 或 univalence。
- `Equal(x, y)` 的形成不要求 `x ≡ y`。构造 `Refl` 仍要求两个端点定义性相等。证明定义性无关不会让 `plus(n, Z)` 和 `n` 这样的不同端点变成定义性相等。

例如，同一等式的两条不同推导路径可以直接互证：

```ctm
proofIrrel: <A: Type, x: A, y: A>(p: Equal(x, y), q: Equal(x, y)) -> Equal(p, q)
proofIrrel = (p, q) => Refl

proofPathEq: (n: Nat) -> Equal(sym(sym(plusZRight(n))), plusZRight(n))
proofPathEq = n => Refl
```

匹配 `Equal(x, y)` 上的 `@Refl` 时，只使用可逆的索引细化。

- 两边已经定义性相等时直接成功。
- 一边是可以被分支替换的局部变量时，用另一边替换它。
- 两边是同一构造子时，递归细化负载。
- 两边是不同构造子时，分支不可能。
- 不得从 `f(x) = f(y)` 推出 `x = y`，也不得把任意两个不同中性表达式强行视为相等。
- 无法确定时，要求进一步拆分或显式标注。

`sInjective` 走“同一构造子递归细化负载”的规则，`noZS` 和 `noSZ` 走构造子冲突规则。`impossible` 只在存在机械可确认的不可达证据时允许，包括 `Equal(Z, S(k))` 上匹配 `Refl`、`Fin(Z)` 归约为 `Void`、索引要求同一值同时是不同构造子，以及细化使参数成为空 `choice`。

## refinement

refinement 是“类型 + 谓词”。比如“等于 1 的整数”可以写成：

```ctm
One: (Int) -> Type
One = (x) => Equal(x, 1)

one: { value: Int, proof: erase One(value) }
one = { value = 1, proof = Refl }
```

`One(1)` 归一化为 `Equal(1, 1)`，`Refl` 就是 `proof`。`proof` 标 `erase`，运行时不存在。

refinement 不需要单独语法。`{ value: A, proof: P(value) }` 就是依赖组合，`proof` 用 `erase`。

## 函数后置条件与 proof 块

依赖组合适合让单个值随身携带性质。但很多时候，我们只想给一个普通函数补上性质证明，不希望改变它的返回类型，也不想让调用方拆一层组合。

Castam 用顶层 `proof` 块把性质证明挂在函数后面，顺序和日常写代码一致：先写签名，再写实现，再写证明。

```ctm
doubleNat: (n: Nat) -> Nat
doubleNat <-
  (@Z) => Z
  <| (@S(k)) => S(S(doubleNat(k)))

doubleNatIsPlus: (n: Nat) -> erase Equal(doubleNat(n), plus(n, n))
doubleNatIsPlus <-
  (@Z) => Refl
  <| (@S(k)) => rewrite { doubleNatIsPlus(k), plusS(k, k), Refl }

proof doubleNat = {
  ensures: Equal(result, plus(n, n)) = doubleNatIsPlus
}
```

这里 `doubleNat` 的类型仍然是 `(n: Nat) -> Nat`。调用处照常写 `doubleNat(3)`，拿到的就是裸的 `Nat`，不会多出组合壳。

`proof doubleNat = { ... }` 里的 `ensures:` 用来声明后置条件。命题里可以直接引用函数签名的参数名（如 `n`），以及代表返回值的 `result`。`=` 后面给出对应的证明函数或证明表达式。

编译器不会把 `ensures` 当成公理跳过，而是为每条 `ensures` 生成一条普通的内部 `total` 伴随证明函数，交给内核按普通定义检查。

如果某条引理只给当前函数用，不想暴露在模块顶层，可以直接接 Castam 已有的 `where { ... }`：

```ctm
proof doubleNat = {
  ensures: Equal(result, plus(n, n)) = lemma
} where {
  lemma: (n: Nat) -> erase Equal(doubleNat(n), plus(n, n))
  lemma <-
    (@Z) => Refl
    <| (@S(k)) => rewrite { lemma(k), plusS(k, k), Refl }
}
```

如果目标可以直接由归约（`Refl`）、上下文中已有的擦除假设或闭合的 `decide` 解出，也可以省略 `= 证明项`，交给编译器的证明求解器自动填上：

```ctm
addZero: (n: Nat) -> Nat
addZero = (n) => plus(Z, n)

proof addZero = {
  ensures: Equal(result, n)
}
```

`plus(Z, n)` 在类型检查时归约成 `n`，目标变成 `Equal(n, n)`，求解器直接填上 `Refl`。如果解不出，编译器不会静默通过，而是报出未解证明目标的诊断，列出目标命题和当前上下文里可用的假设。

如果函数签名里已经有参数叫 `result`，可以在 `ensures` 后面把返回值改个名字，避免遮蔽：

```ctm
keepResult: (result: Nat) -> Nat
keepResult = (result) => result

proof keepResult = {
  ensures (out): Equal(out, result)
}
```

函数挂上 `ensures` 之后，其它证明上下文里只要调用了它，对应的伴随证明就会自动进入当前验证上下文，供证明求解器直接取用：

```ctm
doubleNat2: (n: Nat) -> Nat
doubleNat2 = (n) => doubleNat(n)

proof doubleNat2 = {
  ensures: Equal(result, plus(n, n))
}
```

这里 `doubleNat2` 的 `proof` 块没有写 `= 证明项`：`doubleNat(n)` 的伴随证明已经自动进入验证上下文，求解器按类型直接命中。

使用 `proof fn = { ensures: ... }` 的几条规则如下：

- 目标函数必须在当前模块定义，并且有显式类型签名；无签名绑定不能挂 `proof` 块。
- 目标函数必须经编译器确认是纯且 `total` 的（因为后置条件的类型里会出现 `fn(...)`）。
- 同一块里可以写多条 `ensures`，用逗号分隔；不能只写裸命题，必须带标签 `ensures:`。
- `ensures` 不是全局关键字，只是 `proof` 块里的子句标签，出了 `proof` 块仍然可以当普通变量名。
- `proof` 块不把前置条件伪装成普通函数类型。需要调用方提供前置证明的函数，直接把擦除证明参数写在函数签名里，例如 `(n: Nat, erase Equal(...)) -> ...`。

## 证明擦除

等式的证明运行时不存在。`Refl`、`cong`、`sym`、`trans`、`rewrite` 的证明参数都标 `erase`，`Equal` 的类型索引也在运行时擦除。`proof` 块生成的伴随证明函数同样只在编译期检查，运行时彻底擦除。

所以证明不会给运行时增加开销。`plusComm` 和 `proof doubleNat` 只影响类型检查，运行时没有这些证明值。

公开证明函数可以把 `total` 写成稳定的接口承诺。结构归纳证明通常能自动确认 total，不需要机械地给每个引理加标注。
