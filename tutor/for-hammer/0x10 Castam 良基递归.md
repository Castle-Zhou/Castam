# 0x10 Castam 良基递归

## 非结构递归

构造子子项递归能自动确认 total，但有些递归的参数不是原值的子项。例如，自然数折半可以定义为：

```ctm
half: Nat -> Nat
half <- (@Z) => Z
  <| (@S(Z)) => Z
  <| (@S(S(k))) => S(half(k))
```

`half` 本身是结构递归，所以是 total。但当一个函数对 `half(n)` 递归时，递归参数不是 `n` 的构造子子项，不能再用原来的检查确认终止。

普通运行时函数可以这样递归，不需要额外证明。如果需要这个函数的 total 保证，就要提供另一种终止依据。良基递归就是统一的依据。

## 递归关系

类型 `A` 上的关系可以写成：

```ctm
Rel = (A: Type) => total ((A, A) -> Type)
```

如果 `R: Rel(A)`，就用 `R(y, x)` 表示从 `x` 的计算可以递归进入 `y` 的计算。

例如，自然数的小于关系是一个命题：

```ctm
Less: (Nat, Nat) -> Type
Less = (m, n) => {
  k: Nat,
  proof: erase Equal(S(plus(m, k)), n)
}
```

`Less(m, n)` 表示存在自然数 `k`，使 `S(plus(m, k)) = n`，也就是 `m < n`。`Less` 是命题，不是返回 `Bool` 的比较运算。`a < b` 不能直接作为终止证明。

自然数小于关系是可判定的：

```ctm
decLess: (m: Nat, n: Nat) -> Dec(Less(m, n))
```

`decLess(m, n)` 返回 `Yes(proof)` 时，`proof` 才能作为 `Less(m, n)` 的证明。

构造子子项也是一种关系。例如，`k` 是 `S(k)` 的子项，`cdr` 是 `Cons(car, cdr)` 的子项。不同的递归可以使用不同的关系，关键是这个关系不能形成无限递归链。

## 可访问性

`Acc(R, x)` 表示从 `x` 出发，沿关系 `R` 不会形成无限递归链。这称为 `x` 对关系 `R` 可访问。

```ctm
Acc: <A: Type>(R: Rel(A), x: A) -> Type
```

它的构造子是：

```ctm
AccIntro: <A: Type, R: Rel(A), x: A>(
  below: total ((y: A, R(y, x)) -> Acc(R, y))
) -> Acc(R, x)
```

要构造 `Acc(R, x)`，必须对每一个满足 `R(y, x)` 的 `y`，都给出 `Acc(R, y)`。`below` 就是取得这些更小证据的函数，它本身也必须是 total。

`Acc` 是严格正的归纳类型。`Acc(R, y)` 出现在 `below` 的返回位置，不在函数参数位置。每次取出 `below(y, proof)`，得到的都是更小的可访问性证据。

如果一个关系中的所有值都可访问，这个关系就是良基的：

```ctm
WellFounded: <A: Type>(Rel(A)) -> Type
WellFounded = <A>(R) => total ((x: A) -> Acc(R, x))
```

自然数的 `Less` 是良基的，因为从任何自然数出发，严格变小的自然数序列都必须在有限步内到达 `Z`：

```ctm
wfNatLess: erase WellFounded(Less)
```

再看一个完整的证明。自然数前驱关系可以写成：

```ctm
Pred: (Nat, Nat) -> Type
Pred = (y, x) => Equal(S(y), x)
```

`Pred(y, x)` 表示 `x = S(y)`。每个自然数只有有限个前驱，因此这个关系是良基的：

```ctm
wfPred: (n: Nat) -> Acc(Pred, n)
wfPred <-
  (@Z) =>
    AccIntro((y, p) => p |> ((@Refl) => impossible))

  <| (@S(k)) =>
    AccIntro((y, p) =>
      rewrite(
        sym(sInjective(p)),
        wfPred(k)
      )
    )
```

在 `Z` 分支，`p: Equal(S(y), Z)` 不可能成立，匹配 `@Refl` 直接用 `impossible` 消去。在 `S(k)` 分支，`p: Equal(S(y), S(k))`。`sInjective(p)` 给出 `Equal(y, k)`，取对称后改写 `wfPred(k)`，就得到需要的 `Acc(Pred, y)`。`Pred` 和 `wfPred` 都已由标准库提供，实际程序中直接使用即可。

`wfPred` 自身是构造子子项递归，因此是 total。它也给出了一份 `WellFounded(Pred)` 证据，而不是一条无条件的公理。

## 良基递归器

有了良基关系，就可以写出通用的递归器：

```ctm
wfRec: <I: Type, R: Rel(I), B: total ((I) -> Type)>(
  erase WellFounded(R),
  step: total (
    (x: I, rec: (y: I, erase R(y, x)) -> B(y)) -> B(x)
  )
) -> total ((x: I) -> B(x))
```

其中，`I` 是递归参数的类型，`B(x)` 是结果类型。结果类型可以依赖 `x`。

`step` 定义一步计算。它除了当前参数 `x`，还得到一个受限的递归函数 `rec`：

```ctm
rec(y, proof)
```

`proof` 必须证明 `R(y, x)`。因此，每次递归都必须沿着已经证明良基的关系前进。

`wfRec` 的递归最终落在 `Acc` 的 `below` 证据上。每次递归都消耗更小的可访问性证据，所以结果可以确认 total。`step` 本身也必须是 total，不能在不调用 `rec` 的情况下引入其他不终止计算。

计算时，可以用内部辅助递归器 `wfRecAcc` 把这个过程写清楚：

```text
wfRecAcc(x, AccIntro(below), step)
  = step(x, (y, r) => wfRecAcc(y, below(y, r), step))

wfRec(wf, step)(x)
  = wfRecAcc(x, wf(x), step)
```

`wf(x)` 给出 `Acc(R, x)`，`AccIntro(below)` 暴露出所有前驱的可访问性证据。每次 `rec(y, r)` 都取出 `below(y, r)`，再对这份更小的证据递归。

类型级归约也遵循这个规则。`wf(x)` 能归约为 `AccIntro(below)` 时，`wfRec` 展开一步。`wf(x)` 是变量或其他中性表达式时，`wfRec` 保持阻塞。`rec(y, r)` 只有在对应的 `below(y, r)` 可用时才继续归约，不做无条件的不动点展开。

在内核中，`Acc` 证据与 `Equal` 证明一样具有定义性证明无关：同一类型 `Acc(R, x)` 的任意两份证据都定义性相等。因此标准库无需额外公理就能证明单步展开定理 `wfRecUnfold`，对用 `wfRec` 定义的函数照样可以写等式证明或 `ensures` 后置条件。

`Acc`、`AccIntro` 和 `wfRec` 也直接支持多参数关系，例如二元关系 `R: (A, B, A, B) -> Type` 对应的 `Acc(R, x1, x2)`。不需要为了多参数递归在运行时把参数打成组合。

> 提示：这里的签名省略了宇宙参数。完整的宇宙层级仍按 `TypeUniverse` 的规则计算。

## 自然数度量

直接构造 `Acc` 很通用，但很多函数只需要一个自然数度量：

```ctm
measure: total ((A) -> Nat)
```

每次递归时，只要证明新参数的度量小于当前参数的度量即可。这个关系可以写成：

```ctm
MeasureLess: <A: Type>(total ((A) -> Nat), A, A) -> Type
MeasureLess = <A>(measure, y, x) => Less(measure(y), measure(x))
```

沿 `measure` 把自然数的良基关系拉回到 `A`，就得到 `A` 上的良基关系：

```ctm
wfMeasure: <A: Type>(measure: total ((A) -> Nat))
  -> erase WellFounded((y, x) => MeasureLess(measure, y, x))
```

于是可以得到更便于使用的 `measureRec`：

```ctm
measureRec: <A: Type, B: total ((A) -> Type)>(
  measure: total ((A) -> Nat),
  step: total (
    (x: A, rec: (y: A, erase Less(measure(y), measure(x))) -> B(y))
      -> B(x)
  )
) -> total ((x: A) -> B(x))
```

`measureRec` 是 `wfRec` 的派生形式。它不要求编译器自动寻找度量，也不要求编译器自动证明算术命题。度量由函数作者给出，每次递归的变小证明由当前分支提供。

## 用度量实现 `natToBin`

自然数转二进制时，可以让递归参数每次折半。奇偶性用结构递归计算：

```ctm
isOdd: Nat -> Bool
isOdd <- (@Z) => False
  <| (@S(k)) => not(isOdd(k))
```

对大于等于 `2` 的自然数，折半结果严格变小。引理 `halfLess` 把这个事实写成命题：

```ctm
halfLess: (k: Nat) -> erase Less(half(S(S(k))), S(S(k)))
```

使用 `measureRec`，`natToBin` 可以写成：

```ctm
natToBin: total (Nat -> List(Bool))
natToBin = measureRec(
  n => n,
  (n, rec) =>
    n |> (
      (@Z) => Nil
      <| (@S(Z)) => Cons(True, Nil)
      <| (whole @ S(S(k))) =>
        Cons(
          isOdd(whole),
          rec(half(whole), halfLess(k))
        )
    )
)
```

这里 `n => n` 表示自然数本身就是度量。`whole @ S(S(k))` 把当前参数绑定为 `whole`，同时暴露出它形如 `S(S(k))`。递归调用 `rec(half(whole), halfLess(k))` 提供了折半变小的证明。

`natToBin` 使用 `=` 而不是 `<-`，因为它没有直接调用自身。递归由 `measureRec` 完成，得到的函数是 total：

```ctm
natToBin(2) // [False, True]
natToBin(4) // [False, False, True]
```

结果是最低位在前，所以 `4` 表示为 `[False, False, True]`。

## 用 proof 块写良基递归

`wfRec` 和 `measureRec` 把良基递归的原理写得很清楚，但平时写函数时，要把整个函数体改写成 `(x, rec) => ...` 的回调，每次自调用都得拖一个 `rec(y, proof)`。

Castam 允许函数照常写成普通的 `<-` 递归，再在紧随其后的 `proof` 块里用 `acc` 或 `decreases` 给出终止依据。编译器在背后把它降级为 `wfRec`，并把函数体里的直接自调用改写为带递减目标的递归调用。

先看 `acc` 的例子。用前面定义的前驱关系 `Pred` 和良基定理 `wfPred`，把一个自然数递归归零：

```ctm
toZero: total (Nat -> Nat)
toZero <-
  (@Z) => Z
  <| (@S(k)) => toZero(k)

proof toZero = {
  acc = wfPred,
  ensures: Equal(result, Z) = lemma
} where {
  lemma: (n: Nat) -> erase Equal(toZero(n), Z)
  lemma <-
    (@Z) => Refl
    <| (@S(k)) => lemma(k)
}
```

这里 `toZero` 函数体写的就是普通的 `<-` 递归和自调用 `toZero(k)`。`proof` 块里的 `acc = wfPred` 告诉编译器按 `Pred` 关系检查终止性：在 `@S(k)` 分支，递减目标是 `Pred(k, S(k))`，展开就是 `Equal(S(k), S(k))`，证明求解器直接用 `Refl` 解出。同一块里还可以顺手挂上 `ensures`，一起证明 `toZero(n)` 恒等于 `Z`。

如果只需要自然数度量，可以把 `acc = wfMeasure(m)` 简写成 `decreases = m`。前面用 `measureRec` 写的 `natToBin`，改用 `decreases` 之后就是普通递归：

```ctm
natToBin: total (Nat -> List(Bool))
natToBin <-
  (@Z) => Nil
  <| (@S(Z)) => Cons(True, Nil)
  <| (whole @ S(S(k))) =>
    let _ = halfLess(k) in
    Cons(isOdd(whole), natToBin(half(whole)))

proof natToBin = {
  decreases = (n) => n
}
```

`natToBin(half(whole))` 产生的递减目标是 `Less(half(S(S(k))), S(S(k)))`。上一行 `let _ = halfLess(k) in ...` 把擦除的证明放进当前局部上下文，证明求解器按类型直接命中它并填入隐藏位置。运行时 `let _ = halfLess(k)` 整条擦除，不产生任何计算。

多参数递归同样直接写。标准库提供了自然数二元字典序关系 `LexNat`、构造引理 `lexLeft` / `lexRight` 与良基定理 `wfLexNat`，用它可以直接写出 `total` 的阿克曼函数：

```ctm
ack: total ((Nat, Nat) -> Nat)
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

ack(2, 2) // 7
```

两个参数 `(m, n)` 直接传给底层多参数 `wfRec`，运行时不会打包成组合。二元自然数度量也可以直接写 `decreases = (a, b) => ...`，编译器会自动展开为标准库的 `wfMeasure2`。

使用 `proof fn = { acc / decreases }` 的规则如下：

- `acc` 或 `decreases` 必须写在紧跟在 `fn <- ...` 之后的下一条顶层项里，且 `fn` 必须有显式签名；同一块中 `acc` 与 `decreases` 互斥，只能选一个。
- `wf` 或度量函数 `m` 必须纯且 `total`，且不能引用 `fn` 自身。需要局部辅助函数时，可以放在块后的 `where { ... }` 中。
- `fn` 在函数体内只能以完整自调用 `fn(y...)` 出现，不能作为普通函数值逃逸（例如 `map(xs, fn)` 会被拒绝），因为高阶逃逸处无法静态验证参数递减。
- 多态函数同样支持 `acc` / `decreases`，但递归调用必须保持同一组类型参数，不允许在递归中改变类型实参。
- 递减目标由证明求解器按“局部/验证上下文直接匹配 → `Refl` → 闭合 `decide`”依次求解；解不出时会列出目标关系命题和当前上下文可用假设，提示用 `let _ = <证明> in ...` 补上证明。
- `acc` 和 `decreases` 不是全局关键字，只是 `proof` 块内的子句标签。

## 良基关系的组合

自然数度量不是唯一的选择。常用的良基关系还有：

- 构造子子项关系，有限构造树上的子项关系不可能无限下降。
- 反向拉取，如果 `R` 良基，那么 `R(f(y), f(x))` 也良基。自然数度量就是这个方法的特例。
- 字典序，先按第一个关系比较。第一部分相等时，再按第二个关系比较。两个组成部分都良基时，字典序也良基。
- 自定义关系，直接构造 `Acc`，证明每个值都可访问。

编译器的构造子子项检查和 size-change 检查，可以看成自动寻找这些良基证据。自动检查成功时，不需要手写 `Acc` 或 `wfRec`。自动检查无法覆盖所有会终止的函数，需要 total 保证时可以显式给出证据。

## 核心与库

核心只需要 `Acc`、`AccIntro`、`wfRec`（均支持单参数与多参数）以及对 `Acc` 的归约与证明无关规则。`Rel`、`WellFounded`、`Less`、`MeasureLess`、`MeasureLess2` 和 `LexNat` 都可以用已有的依赖类型定义。

`wfNatLess`、`wfPred`、`wfMeasure`、`wfMeasure2`、`wfLexNat` 和 `wfRecUnfold` 都是标准库里的定理，不是无条件接受的公理。`measureRec`、`proof fn = { acc / decreases }`、反向拉取和字典序也是由核心递归原理派生的工具。

## 互递归

互递归可以把所有调用合并成一个递归域。每个构造子表示调用哪个函数，负载表示调用参数。返回类型可以由这个构造子决定，因此不同的互递归函数不必有相同的参数和返回类型。

例如，可以用两个函数计算二进制对数：

```text
logFloor(Z)      = Z
logFloor(S(Z))   = Z
logFloor(n ≥ 2)  = logFloorSucc(half(n))

logFloorSucc(n)  = S(logFloor(n))
```

它们互相调用，而且 `logFloor` 在折半结果上递归，不是构造子子项递归。先把两种调用写成一个变体：

```ctm
LogCall = choice { LogFloor(Nat), LogFloorSucc(Nat) }

double: Nat -> Nat
double <- (@Z) => Z
  <| (@S(k)) => S(S(double(k)))

logMeasure: LogCall -> Nat
logMeasure =
  (@LogFloor(n)) => double(n)
  <| (@LogFloorSucc(n)) => S(double(n))
```

`logMeasure(LogFloor(n)) = 2 * n`，`logMeasure(LogFloorSucc(n)) = 2 * n + 1`。两条递归边分别需要以下引理：

```ctm
logHalfLess: (k: Nat) -> erase Less(
  S(double(half(S(S(k))))),
  double(S(S(k)))
)

logSuccLess: (n: Nat) -> erase Less(double(n), S(double(n)))
```

第一条对应 `logFloor(n)` 调用 `logFloorSucc(half(n))`，第二条对应 `logFloorSucc(n)` 调用 `logFloor(n)`。于是互递归可以统一写成：

```ctm
logFloorLoop: total (LogCall -> Nat)
logFloorLoop = measureRec(
  logMeasure,
  (call, rec) =>
    call |> (
      (@LogFloor(n)) =>
        n |> (
          (@Z) => Z
          <| (@S(Z)) => Z
          <| (@S(S(k))) =>
            rec(LogFloorSucc(half(n)), logHalfLess(k))
        )

      <| (@LogFloorSucc(n)) =>
        S(rec(LogFloor(n), logSuccLess(n)))
    )
)

logFloor: total (Nat -> Nat)
logFloor = (n) => logFloorLoop(LogFloor(n))

logFloorSucc: total (Nat -> Nat)
logFloorSucc = (n) => logFloorLoop(LogFloorSucc(n))
```

带终止证明的 `mutual` 块使用同样的编码。块内函数名对应这里的构造子，`rec` 的关系证明写在各个分支中。结构互递归仍由 size-change 自动处理，不需要显式写出这个变体。

## 整数递归

自然数阶乘可以直接使用结构递归：

```text
factorial(Z)    = 1
factorial(S(k)) = S(k) * factorial(k)
```

`k` 是 `S(k)` 的构造子子项，所以能自动确认 total。

直接使用整数时，递归参数通常是 `n - 1`。普通运行时函数可以这样写：

```ctm
factorial: Int -> Int
factorial <- (n) =>
  if n == 0 then 1 else n * factorial(n - 1)
```

这个定义对负数不会遇到 `0`，因此会对负数一直递归。它是合法的普通值层函数，但不能对整个 `Int` 取得 total 保证。

如果基础情况改成 `n <= 0`，函数就会对所有整数终止。整数库提供正数命题、判定函数和终止度量：

```ctm
Positive: Int -> Type

decPositive: (n: Int) -> Dec(Positive(n))

intMeasure: total (Int -> Nat)

intMeasureStep: (n: Int, erase Positive(n))
  -> erase Less(intMeasure(n - 1), intMeasure(n))
```

`intMeasure` 把非正数映射为 `Z`，把正数映射为对应的自然数。`intMeasureStep` 说明正数减一后度量严格变小。

用 `decPositive` 取得分支证据后，可以写出完整的 total 阶乘：

```ctm
factorialTotal: total (Int -> Int)
factorialTotal = measureRec(
  intMeasure,
  (n, rec) =>
    decPositive(n) |> (
      (@No(_)) => 1
      <| (@Yes(p)) =>
        n * rec(n - 1, intMeasureStep(n, p))
    )
)
```

`No` 分支包括零和负数，直接返回 `1`。`Yes(p)` 分支携带 `Positive(n)`，所以可以给递归调用提供变小证明。普通 `if n > 0` 只产生 `Bool`，本身不能替代这里的命题和引理。

## 擦除

良基证明、关系证明、`proof` 块中的 `acc` / `decreases` 子句、局部 `let _ = <证明> in ...` 以及 `total` 属性都只用于编译期检查。`Acc` 的证据树、`WellFounded` 的证明以及 `rec` 的关系证明都不会成为运行时数据。

擦除之后，`rec(y, proof)` 和 `proof` 块里的直接自调用 `f(y)` 都只保留对 `y` 的运行时递归调用，多参数递归也不需要额外打包组合，不需要运行时比较，也不需要额外的 fuel。安全性来自擦除前完成的检查。
