# 0x09 Castam 依赖类型与索引族

## 依赖类型

Castam 是一个依赖类型的函数式编程语言。前面的泛型只能让类型依赖类型，如 `List(Int)`，`Maybe(Float)` 等。但有些类型还需要依赖值。比如一个定长的数组：

```ctm
Vect(3, Int) // 3 个 Int
Vect(0, Int) // 空
```

`Vect(3, Int)` 和 `Vect(0, Int)` 是不同的类型。长度 `3` 是值，却出现在类型里，这就是依赖类型。

这里的 `3` 在类型层，不是运行时值。`Vect` 是类型构造器，`3` 是它的类型级参数。运行时 `Vect` 的值只有 `Nil` 和 `Cons`，不存 `3`。

后面会看到 `lengthVect`，它的 `n` 是值参数，和 `Vect(n, A)` 的 `n` 不在同一层。到时候再具体区分。

## 类型级函数

> 核心 prelude 已提供 `Vect`、`Fin`、`plus`、`replicate`、`lengthVect` 与 `SizedVect`。下面展示的这些完整定义仅用于说明归约规则；实际程序中直接使用这些名字，不要重复声明。

`Vect` 本身就是一个类型级函数，它接受一个值（长度）和一个类型，返回一个新的类型。标准库中的定义如下：

```ctm
Vect: (Nat, Type) -> Type
Vect <- (@Z, A) => choice { Nil }
  <| (@S(k), A) => choice { Cons(A, Vect(k, A)) }
```

这是一个递归定义，在结构更小的 `k` 上递归，所以递归能够终止。它让长度为 0 的向量只能取 `Nil`，而非空向量只能取 `Cons`，且 `Cons` 的尾部长度比原向量少 1。

类型级函数必须 total。`Vect` 的递归能由构造子子项检查确认，所以它可以参与类型检查时的归一化。不能确认 total 的函数仍可作为普通运行时函数，但不能用于依赖类型的计算位置，也不能在类型检查过程中求值。

类型级计算按需归约。能够继续归约的表达式按需要展开。无法继续归约的中性表达式保持原样，不做无条件的递归展开。

`Vect(2, Int)` 就是长度为 2 的链表：

```ctm
vec: Vect(2, Int) = Cons(1, Cons(2, Nil))
vec2: Vect(2, Int) = Cons(4, Nil) // 类型错误，长度不匹配
```

> 提示：`Vect(n, A)` 与 `List(A)` 都有 `Nil` 和 `Cons` 构造子。此处由期望类型区分。也可以使用 `as` 显式区分。如果无期望类型也无 `as`，就会导致歧义，从而报错。

小于 `n` 的自然数 `Fin` 也由标准库提供，它的定义是：

```ctm
Fin: Nat -> Type
Fin <- (@Z) => Void
  <| (@S(k)) => choice { FZ, FS(Fin(k)) }
```

`Fin(Z)` 就是 `Void`，没有构造子，也没有值。`Fin(S(k))` 有两个构造子：`FZ` 和 `FS(Fin(k))`，所以 `Fin(S(k))` 能够递归地表示小于 `S(k)` 的自然数：

```ctm
zero: Fin(3) = 0
one: Fin(3)  = 1
two: Fin(3)  = 2
```

`Fin(n)` 的值可以写数字字面量。`2 : Fin(3)` 展开成 `FS(FS(FZ))`。越界或负数报错。模式里仍然写 `@FZ` / `@FS(k)`，没有 `@0` / `@1`。`n` 不是具体数字时，只有能确定的前几个值能用字面量展开。否则写构造子。

> 提示：`Nat` 是递归类型，检查严格正性，`Fin`/`Vect` 是类型级函数，必须能确认 total。两者都用 `<-`，但前者保证值由构造器归纳生成，后者保证类型级计算会停。

## 依赖函数

依赖函数允许返回值类型依赖其参数值。核心 prelude 已提供下面这个 `replicate` 的定义，这里展示它来说明依赖返回类型：

```ctm
replicate: <A: Type>(n: Nat, A) -> Vect(n, A)
replicate <- <A: Type>(
  (@Z, x) => Nil
  <| (@S(k), x) => Cons(x, replicate(k, x))
)
```

它的返回值类型 `Vect(n, A)` 依赖于参数 `n` 的值，保证了返回的向量长度与 `n` 一致。

`head` 也可以把“非空”写进类型：

```ctm
head: <A: Type>(n: erase Nat, Vect(S(n), A)) -> A
head = <A: Type>(_, @Cons(x, _)) => x
```

该函数的参数要求 `Vect(S(n), A)`，保证了向量非空，不可能取 `Nil`，所以只需要匹配 `Cons`。如果 `Nil` 被传入，类型检查就会失败，因为没有任何一个 `n` 能使 `Vect(S(n), A)` 为 `Nil`。

`n` 只用来组成 `Vect(S(n), A)`，实现里用 `_` 忽略了它。这里为它标记了 `erase`，表示这个值只在类型检查时存在，运行时不占空间。

## 索引

依赖类型还能安全地索引。如 `Fin(3)` 表示小于 3 的自然数，有三个可能的值：`0`、`1`、`2`（展开成 `FZ`、`FS(FZ)`、`FS(FS(FZ))`）。我们可以用它来约束数组下标不越界：

```ctm
index: <A: Type>(n: Nat, i: Fin(n), lst: Vect(n, A)) -> A
index <- <A: Type>(
  (@S(k), @FZ, @Cons(car, _)) => car
  <| (@S(k), @FS(i), @Cons(_, cdr)) => index(k, i, cdr)
)
```

此处 `n` 不可能为 `Z`，因为 `Fin(Z)` 是 `Void`，没有任何值可以传入 `i`，所以类型检查会在编译期就排除这种情况。`n` 至少是 `S(k)`，保证了 `lst` 至少有一个元素，从而安全地取 `@Cons(car, cdr)`。

还可以把向量合并的长度写进类型。`plus` 已由标准库提供，下面只写 `append` 的定义：

```ctm
append: <A: Type>(n: Nat, m: Nat, Vect(n, A), Vect(m, A))
  -> Vect(plus(n, m), A)
append <- <A: Type>(
  (@Z, m, @Nil, lst) => lst
  <| (@S(k), m, @Cons(car, cdr), lst) =>
    Cons(car, append(k, m, cdr, lst))
)
```

`plus(Z, m)` 归一化为 `m`，`plus(S(k), m)` 归一化为 `S(plus(k, m))`，所以两个分支的返回类型都对得上。

> 提示：`append` 的长度只靠 `plus` 的归约，但 `plus(n, m) = plus(m, n)` 这类等式需要证明，不能仅靠归约，这会在后续章节讨论。

长度本身也可以单独取出来。`lengthVect` 已由标准库提供，下面展示它的定义：

```ctm
lengthVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat
lengthVect <- <A: Type, n: erase Nat>(
  (@Nil) => Z
  <| (@Cons(_, cdr)) => S(lengthVect(cdr))
)
```

`n` 只用来组成 `Vect(n, A)`。`Nil` 和 `Cons` 的结构已经隐含了长度，运行时不需要 `n`，所以给 `n` 标 `erase`。`erase` 表示这个值只在类型检查时存在。

也正因为 `n` 被擦了，`lengthVect` 不能直接返回 `n`。它只能沿 `Nil` / `Cons` 递归，把长度重新数出来。要直接返回 `n`，就不能标 `erase`，`Vect` 的运行时表示也得保留长度。

`erase` 只用在值参数上。类型级参数不用写 `erase`，它们本来就在类型层，运行时不出现。三个 `n` 的情况不一样（下面只是签名对比，这些定义都由标准库提供）：

```ctm
// Vect 的类型级参数：天生擦除
Vect: (Nat, Type) -> Type

// lengthVect 的值参数：只用于类型，显式 erase
lengthVect: total <A: Type, n: erase Nat>(Vect(n, A)) -> Nat

// replicate 的值参数：运行时要用，不能 erase
replicate: <A: Type>(n: Nat, x: A) -> Vect(n, A)
```

`Vect` 的 `n` 根本就不会进运行时。`lengthVect` 的 `n` 是值参数，但会被 `erase` 显式擦掉。`replicate` 的 `n` 要用来决定复制几次，所以留着。

`erase` 参数本身不能在运行时直接匹配（不能对 `n` 直接写 `@Z` / `@S(k)`，因为运行时没有 `n` 这个值）。但是**类型里引用了 `n` 的运行时值可以直接匹配构造子**，例如直接对 `xs: Vect(n, A)` 写 `(@Nil) => ... <| (@Cons(x, rest)) => ...`，无需把 `n` 变成运行时参数：编译器会在分支内精化下标（`Nil` 分支 `n ≡ Z`，`Cons` 分支 `n ≡ S(k)` 并恢复下标关系），分支返回类型也随之精化，`rest` 仍被识别为 `xs` 的子项，因此可以写 `total` 递归。用户自定义的同构索引族 `MyVect` 同样适用。`let @Cons(x, rest) = xs else E in ...` 这类带 `else` 的单模式 `let`（以及下标已知非空时无 `else` 的 `let`）也遵循同样的索引族精化规则。若像上面的 `index` 示例那样直接对 `n` 写 `@Z` / `@S(k)` 模式，则仍需保留 `n` 为运行时下标参数。

`Fin` 的索引也一样，只用来限制取值范围，运行时只剩 `FZ` / `FS` 的整数表示。

索引本身不占空间。代价是，像 `lengthVect` 这样需要长度的地方，得从结构里重新数一遍。

当然，索引不一定是 `Nat`。`Fin(n)` 是 `Nat` 上的安全索引，保证不越界。下面我们以一个以 `PowerSource` 为索引的 `Vehicle` 类型为例，说明索引的应用：

```ctm
PowerSource = choice { Petrol, Pedal }

Vehicle: PowerSource -> Type
Vehicle = @Pedal => choice { Bicycle }
  <| @Petrol => choice { Car(Nat), Bus(Nat) }
```

`Vehicle(Pedal)` 只有 `Bicycle`，`Vehicle(Petrol)` 有 `Car` 和 `Bus`。`refuel` 只处理 `Vehicle(Petrol)`：

```ctm
refuel: Vehicle(Petrol) -> Vehicle(Petrol)
refuel = @Car(_) => Car(100)
  <| @Bus(_) => Bus(200)
```

`wheels` 则把索引细化到分支里：

```ctm
wheels: (p: PowerSource, Vehicle(p)) -> Nat
wheels = (@Pedal, @Bicycle) => 2
  <| (@Petrol, @Car(_)) => 4
  <| (@Petrol, @Bus(_)) => 4
```

`(@Pedal, @Bicycle)` 里 `p` 是 `Pedal`，`Bicycle` 的类型是 `Vehicle(Pedal)`。`(@Petrol, ...)` 里 `p` 是 `Petrol`。这就是索引细化，即模式匹配反过来约束索引。

## 依赖组合

依赖函数让返回类型依赖参数值，而依赖组合则允许组合后面的键依赖前面的键：

`SizedVect` 已由核心 prelude 提供，类型是 `SizedVect(A) = { n: Nat, vec: Vect(n, A) }`，使用时不需要重新定义：

```ctm
sized: SizedVect(Int) = { n = 3, vec = Cons(1, Cons(2, Cons(3, Nil))) }
size: <A: Type>(SizedVect(A)) -> Nat = <A>(v) => v.n
```

这里的 `vec` 键的类型是 `Vect(n, A)`，依赖于前面的 `n` 键的值。

`size` 直接返回 `v.n`，是 $O(1)$ 的。因为 `n` 是组合的键，没有标 `erase`，不会被擦除。尽管 `vec` 的长度索引会被擦除，但组合里的 `n` 没擦，所以不用像 `lengthVect` 那样重新数。

代价是每个 `SizedVect` 多存一个 `Nat`。`Vect` 省空间，`SizedVect` 省时间。

```ctm
get: <A: Type>(sv: SizedVect(A), i: Fin(sv.n)) -> A
get = <A>(sv, i) => index(sv.n, i, sv.vec)
```

`sv` 在 `i` 前面，因为 `i: Fin(sv.n)` 依赖 `sv`。

要看第一个元素，可以模式匹配 `sv.vec`：

```ctm
sizedHead: <A: Type>(SizedVect(A)) -> Maybe(A)
sizedHead = <A>(sv) =>
  sv.vec |> (
    (@Nil) => None
    <| (@Cons(car, _)) => Some(car)
  )
```
