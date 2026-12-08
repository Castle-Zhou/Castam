# 0x04 Castam 递归

## 递归类型

递归类型是指类型本身包含对自身的引用，由 `<-` 定义。皮亚诺公理中的自然数类型就是一个典型的例子，它可以定义为：

```ctm
Nat <- choice { Z, S(Nat) }
```

> 提示：`<-` 意味着这个定义允许自引用；`=` 意味着 RHS 里的同名从外部找。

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

pred: Nat -> MaybeNat =
  (@Z) => None
  <| (@S(n)) => Some(n)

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
plus <- (@Z, b) => b
     <| (@S(a), b) => S(plus(a, b))

plus(Z, S(Z))       // S(Z)
plus(S(Z), S(Z))    // S(S(Z))
plus(S(S(Z)), S(Z)) // S(S(S(Z)))
```

```ctm
length: IntList -> Nat
length <- (@Nil) => Z
       <| (@Cons(_, cdr)) => S(length(cdr))

length(Nil)                   // Z
length(Cons(1, Cons(2, Nil))) // S(S(Z))

sum: IntList -> Int
sum <- (@Nil) => 0
    <| (@Cons(car, cdr)) => car + sum(cdr)

sum(Nil)                   // 0
sum(Cons(1, Cons(2, Nil))) // 3
```

这些递归函数能终止，因为它们每次递归调用都作用于“更小的子项”，最终到达基础构造子，从而结束递归。如 `plus(a, b)` 里的 `a` 来自 `S(a)`，比 `S(a)` 少一层构造子；`length(cdr)` 里的 `cdr` 来自 `Cons(_, cdr)`，比原链表少一层 `Cons`。递归最终会落到 `Z` 或 `Nil`。

```ctm
// 错误：参数没有变小
loop: Nat -> Nat
loop <- (n) => loop(n)

// 错误：plus(a, b) 不是 a 或 b 的子项
bad: (Nat, Nat) -> Nat
bad <- (a, b) => bad(plus(a, b), b)
```

## 互递归

有些函数会互相调用，比如判断奇偶：

```ctm
mutual {
  even: (Nat) -> Bool
  even <- (@Z) => True
       <| (@S(k)) => odd(k)

  odd: (Nat) -> Bool
  odd <- (@Z) => False
      <| (@S(k)) => even(k)
}
```

`mutual { ... }` 是一个表达式，返回一个组合。`even` 和 `odd` 可以互相引用，组合的类型是：

```ctm
{ even: (Nat) -> Bool, odd: (Nat) -> Bool }
```

可以直接绑定到名字：

```ctm
c = mutual {
  even: ...
  odd: ...
}

c.even(3)
```

也可以把键接进当前作用域：

```ctm
@ = mutual {
  even: ...
  odd: ...
}

even(3)
```

或者只接需要的键：

```ctm
@{ even, odd } = mutual { ... }
```

`mutual` 块内每个函数仍然要求 total。终止检查用 size-change：每个递归环至少有一个参数在构造子子项上递减。`even` / `odd` 都在 `k` 上递减，所以通过。

互递归的依赖只在块内可见。块外看到的是普通组合，`c.even` 和 `c.odd` 的类型就是各自的函数类型，不需要知道它们互相调用。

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
