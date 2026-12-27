# 0x04 Castam 递归

## 递归类型

递归类型是指类型本身包含对自身的引用，由 `<-` 定义。皮亚诺公理中的自然数类型就是一个典型的例子，它可以定义为：

```ctm
Nat <- choice { Z, S(Nat) }
```

> 提示：`<-` 意味着这个定义允许自引用。`=` 意味着 RHS 里的同名从外部找。

其中，`Nat` 是自然数类型，`Z` 表示零，`S` 就是后继构造子。`S(Nat)` 表示一个自然数的后继，因此 `Nat` 类型递归地构造了所有的自然数。

例如，构造自然数 0、1、2 可以写作：

```ctm
zero: Nat = Z
one: Nat = S(Z)
two: Nat = S(S(Z))
```

可以写一个求自然数前驱的函数：

```ctm
MaybeNat = choice { Some(Nat), None }

pred: Nat -> MaybeNat = @Z => None <| @S(n) => Some(n)

pred(zero) // None
pred(one)  // Some(Z)
pred(two)  // Some(S(Z))
```

> 提示：`TypeUniverse` 的层级也是用 `Nat` 索引的。`TypeUniverse: (i: Nat) -> TypeUniverse(S(i))`。`TypeUniverse(Z)` 是第 0 层，`TypeUniverse(S(Z))` 是第 1 层。

链表也是递归类型的典例：

```ctm
IntList <- choice { Nil, Cons(Int, IntList) }
```

其中，`IntList` 是链表类型，`Nil` 表示空链表，`Cons` 是构造子，`Cons(Int, IntList)` 表示一个整数元素和一个链表，因此 `IntList` 类型递归地构造了所有的链表。

## 递归函数

递归函数是指在函数的定义中直接或间接调用自身的函数。对于递归类型，递归函数通常用于对递归结构进行操作。

递归函数需要用 `<-` 定义：

```ctm
plus: (Nat, Nat) -> Nat
plus <- (@Z, b) => b <| (@S(a), b) => S(plus(a, b))

plus(Z, S(Z))       // S(Z)
plus(S(Z), S(Z))    // S(S(Z))
plus(S(S(Z)), S(Z)) // S(S(S(Z)))
```

```ctm
length: IntList -> Nat
length <- @Nil => Z <| @Cons(_, cdr) => S(length(cdr))

length(Nil)                   // Z
length(Cons(1, Cons(2, Nil))) // S(S(Z))

sum: IntList -> Int
sum <- @Nil => 0 <| @Cons(car, cdr) => car + sum(cdr)

sum(Nil)                   // 0
sum(Cons(1, Cons(2, Nil))) // 3
```

这些递归函数能终止，因为它们每次递归调用都作用于“更小的子项”，最终到达基础构造子，从而结束递归。如 `plus(a, b)` 里的 `a` 来自 `S(a)`，比 `S(a)` 少一层构造子。`length(cdr)` 里的 `cdr` 来自 `Cons(_, cdr)`，比原链表少一层 `Cons`。递归最终会落到 `Z` 或 `Nil`。

这种能由编译器确认对所有输入都正常产生结果的函数称为 total 函数。`plus`、`length` 和 `sum` 都是 total。total 不只要求递归会停，也要求模式匹配有分支可处理当前输入。缺少可匹配分支不算正常产生结果。

一个函数是否 total，还要看它调用的其他函数。只有整个计算依赖都能确认正常产生结果时，函数才是 total。没有递归的函数也可能因为调用了不终止的函数而无法确认 total。

普通函数类型 `Nat -> Nat` 只描述参数和返回值的类型，不承诺函数一定返回。需要显式写出保证时，可以写 `total (Nat -> Nat)`。`total` 与多重性一样，是函数类型上的属性，total 函数可以用于普通函数的位置，普通函数不能直接当成 total 函数使用。

编译器会尝试推断定义是否 total。普通签名不会隐藏推断出的属性。显式写出 `total` 则要求检查必须成功。标注本身不提供终止证明。

并不是所有递归都能通过构造子子项检查：

```ctm
loop: Nat -> Nat
loop <- n => loop(n)

bad: (Nat, Nat) -> Nat
bad <- (a, b) => bad(plus(a, b), b)

callLoop: Nat -> Nat
callLoop = n => loop(n)
```

`loop` 和 `bad` 可以作为普通值层函数存在，但编译器不能确认它们 total。`loop` 的参数没有变小，调用时不会返回。`bad` 的递归参数 `plus(a, b)` 不是 `a` 或 `b` 的子项，也不能仅凭构造子子项检查确认终止。`callLoop` 没有递归，但调用了不终止的 `loop`，同样不能确认 total。

如果签名明确要求 total，无法确认就是类型错误：

```ctm
totalLoop: total (Nat -> Nat)
totalLoop <- n => totalLoop(n) // 错误：无法确认 totalLoop 会正常返回
```

## 互递归

多个类型或函数需要互相引用时，可以放进顶层 `mutual { ... }` 块里。块里的成员不讲究先后顺序，它们直接作为模块顶层定义存在，可以像普通定义一样使用。

### 互递归函数

例如判断奇偶：

```ctm
mutual {
  even: total (Nat -> Bool)
  even <- @Z => True <| @S(k) => odd(k)

  odd: total (Nat -> Bool)
  odd <- @Z => False <| @S(k) => even(k)
}

even(S(S(S(Z))))
```

`even` 和 `odd` 在同一个 `mutual` 块里，可以互相调用。递归函数需要写显式类型签名，签名放在定义前面或后面都可以。

块内同样遵守 `=` 和 `<-` 的约定。只要一个函数或值落在递归环里，无论是调用自己，还是和别的函数互相调用，都必须用 `<-` 定义。误写成 `=` 时，编译器会报 `:invalid-recursion`。没有参与递归环的辅助函数或常量，照常写 `=` 就行。

### 互递归类型

顶层 `mutual` 块也可以用来定义互相引用的 `choice`、组合类型和 `newtype`：

```ctm
mutual {
  TreePair = { left: Tree, right: Tree }

  Tree <- choice { Leaf(Int), Branch(TreePair) }
}
```

这里 `TreePair` 引用了 `Tree`，`Tree` 又引用了 `TreePair`。`T = choice { ... }` 依然是普通变体，`T <- choice { ... }` 和 `newtype choice { ... }` 才给类型名义身份。只有显式标了 `newtype` 的构造子才会注册全局唯一标识。

每个类型递归环都必须至少经过一个 `<- choice` 或 `newtype choice`。如果环里只有 `=` `choice`、组合别名或非 `choice` 的 `newtype`，编译器会报 `:non-positive-recursive-type`。

`choice`、组合类型和 `newtype` 成员可以省略 `: Type` 标注。不参与类型环的别名，即使写在它引用的类型前面，编译器也会自动推导出它的类型。

### 终止性检查

编译器按调用图的强连通分量检查终止性。没有递归环的定义检查自己的计算依赖，有递归环的定义按整个环检查。一个分量无法确认 total 时，依赖它的其他定义也不能自动取得 total 保证。

`mutual` 块的终止检查使用 size-change，每个递归环至少要有一个参数在构造子子项或记录字段投影上严格递减。上面的 `even` 和 `odd` 都在 `k` 上递减，所以整个分量都能确认 total。

无法由结构检查确认终止的互递归仍然可以作为普通值层函数存在，但不会自动取得 total 保证，也不能进入类型层计算或标上 `total` 签名。

### 表达式级 `mutual`

`mutual { ... }` 也可以作为表达式使用，返回一个包含各成员的组合：

```ctm
c = mutual {
  even: Nat -> Bool,
  even <- @Z => True <| @S(k) => odd(k),
  odd: Nat -> Bool,
  odd <- @Z => False <| @S(k) => even(k)
}

c.even(S(S(S(Z))))
```

也可以用 `@ = mutual { ... }` 或 `@{ even, odd } = mutual { ... }` 把键接进当前作用域。表达式级 `mutual` 里的类型成员同样可以省略 `: Type`，递归值成员同样要用 `<-`。模块里的互递归定义通常优先使用顶层 `mutual { ... }`。

## 递归类型的严格正性

递归类型需要满足严格正性。直观上，递归类型的每个值都必须是有限构造树，递归出现只能放在构造子的负载里，且不能放在函数参数位置。

```ctm
Nat <- choice { Z, S(Nat) }
IntList <- choice { Nil, Cons(Int, IntList) }

Bad1 <- choice { Mk(Bad1 -> Int) }          // 递归出现在函数参数中，不满足严格正性
Bad2 <- choice { Mk((Bad2 -> Int) -> Int) } // 递归出现在函数参数中，不满足严格正性
```

`Bad1 -> Int` 里的 `Bad1` 在箭头左边，是被函数消耗的位置。允许这种负递归，递归类型就不再保证是有限构造树，可能编码自应用和不终止。假设 `Bad1` 不被禁止，可能会导致无限循环：

```ctm
unMk: Bad1 -> (Bad1 -> Int)
unMk = (@Mk(f)) => f

x: Bad1 = Mk(b => unMk(b)(b) + 1)
unMk(x)(x) // 不停机
```

像这种负递归的类型定义无法通过编译器的严格正性检查。
