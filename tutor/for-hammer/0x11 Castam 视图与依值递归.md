# 0x11 Castam 视图与依值递归

## 匹配中间结果

有时需要匹配的不是函数参数，而是一个中间计算的结果。把表达式送入管道，就可以直接对它做模式匹配：

```ctm
describeHalf: Nat -> String
describeHalf = (n) =>
  half(n) |> (
    (@Z) => "small"
    <| (@S(_)) => "large"
  )
```

多个中间结果可以先组成组合，再一次解构。嵌套的中间匹配也可以写成嵌套管道。这里不需要额外的匹配语法。

## 视图与构造子 proof 尾部

普通的 `Bool` 只告诉我们是或否。有时还需要知道判断的理由，以及这个理由与原值的关系。视图就是携带这些信息的值。

自然数要么是某个数的两倍，要么是某个数的两倍再加一。在 `choice` 中，构造子可以给运行时参数命名，并在括号后面紧跟 `proof { ... }` 挂上与原值相关的性质：

```ctm
Parity: Nat -> Type
Parity = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}
```

`Even(half: Nat)` 括号里是普通的运行时负载，`half` 只是给它起了名字，好让后面的 `proof { ... }` 引用。`proof { ... }` 里面是用逗号分隔的命题列表，全部自动标为 `erase`，不用再手写 `erase`，也不用为了挂证明在构造子里套一层组合（如 `{ half: Nat, proof: erase ... }`）。

`Even(h)` 不只表示“是偶数”，还附带一条编译期证明：

```ctm
Equal(plus(h, h), n)
```

`Odd(h)` 则附带 `Equal(S(plus(h, h)), n)`。运行时这些证明全部擦除，`Even` 和 `Odd` 只保留标签和一个 `Nat`。

## 覆盖函数

覆盖函数为每个输入构造一个视图值：

```ctm
parity: (n: Nat) -> Parity(n)
parity <-
  (@Z) => Even(Z)
  <| (@S(Z)) => Odd(Z)
  <| (@S(S(k))) =>
    parity(k) |> (
      (@Even(h) proof { p }) =>
        let _ = trans(
          cong(S, plusS(h, h)),
          cong(S, cong(S, p))
        ) in
        Even(S(h))
      <| (@Odd(h) proof { p }) =>
        let _ = trans(
          cong(S, cong(S, plusS(h, h))),
          cong(S, cong(S, p))
        ) in
        Odd(S(h))
    )
```

构造调用处只写运行时参数：`Even(Z)`、`Odd(Z)`、`Even(S(h))` 和 `Odd(S(h))`。背后的证明参数由编译器的证明求解器自动填充：

- `@Z` 分支中，`Equal(plus(Z, Z), Z)` 归约后两边相等，求解器直接填上 `Refl`。`@S(Z)` 分支同理。
- `@S(S(k))` 分支中，模式 `@Even(h) proof { p }` 把构造子里的运行时负载绑到 `h`，把隐藏证明绑到局部擦除变量 `p`。接着用 `let _ = ... in Even(S(h))` 把推出来的等式放进局部上下文，求解器按类型直接命中它。

如果某个函数只关心分解出来的 `h`，不需要在分支里手动操作证明，模式匹配可以省略 `proof { ... }`，就像匹配普通构造子一样：

```ctm
halfOf: (n: Nat) -> Nat
halfOf = (n) =>
  parity(n) |> (
    (@Even(h)) => h
    <| (@Odd(h)) => h
  )
```

即使省略了 `proof { ... }`，隐藏证明仍然会自动进入该分支的验证上下文：证明求解器可以直接按类型取用它，`impossible` 也能利用它排除不可达分支。

`parity` 在构造子子项 `k` 上递归，因此是 total。构造子里的证明字段和 `let _ = ...` 都在编译期擦除，运行时只剩标签和 `h`。

## 从视图到递归证据

视图中的等式不仅说明原值的形状，也能用来建立递归关系。

对 `n = S(S(k))`，偶数分支和奇数分支的 `half` 都严格小于 `n`。标准库已经提供这两条引理（实际程序中直接使用，无需重复声明）：

```ctm
halfLessEven: (k: Nat, h: Nat,
  erase Equal(plus(h, h), S(S(k)))
) -> erase Less(h, S(S(k)))

halfLessOdd: (k: Nat, h: Nat,
  erase Equal(S(plus(h, h)), S(S(k)))
) -> erase Less(h, S(S(k)))
```

匹配视图拿到 `h` 和 `p` 后，把它们传给 `halfLessEven` 或 `halfLessOdd`，视图提供的形状知识就变成了良基递归需要的递减证明。

## 用视图实现 `natToBin`

把构造子 `proof` 尾部和上一章的 `proof fn = { decreases = ... }` 配合起来，自然数转二进制可以写成普通的 `<-` 递归：

```ctm
natToBinView: total (Nat -> List(Bool))
natToBinView <-
  (@Z) => Nil
  <| (@S(Z)) => Cons(True, Nil)
  <| (whole @ S(S(k))) =>
    parity(whole) |> (
      (@Even(h) proof { p }) =>
        let _ = halfLessEven(k, h, p) in
        Cons(False, natToBinView(h))
      <| (@Odd(h) proof { p }) =>
        let _ = halfLessOdd(k, h, p) in
        Cons(True, natToBinView(h))
    )

proof natToBinView = {
  decreases = (n) => n
}

natToBinView(6) // [False, True, True]
```

`Even` 分支写入最低位 `False`，`Odd` 分支写入 `True`。两个递归调用都直接写 `natToBinView(h)`，不需要改成 `measureRec` 回调，也不需要 `r.half` 和 `r.proof`。底层依然降级为 `wfRec` 并经内核检查。

整个过程分成两步：

- `parity` 观察输入，给出分解结果 `h` 和擦除等式 `p`。
- `proof natToBinView = { decreases = (n) => n }` 借助 `halfLessEven` / `halfLessOdd` 确认每次折半都严格变小。

普通中间结果匹配用管道，依值递归用视图和良基递归。两者可以直接组合，不需要再引入独立的 `with` 语法。

## 构造子 proof 尾部与依赖组合

构造子括号里的运行时负载彼此独立，不能让后面的运行时参数依赖前面的运行时参数；只有紧跟其后的 `proof { ... }` 可以引用前面的参数，并且固定擦除。

因此两者的分工很清楚：

- 运行时只需要普通数据、只是想附带几条编译期性质（像 `Parity` 这类视图，或带不变量的构造子），用构造子 `proof { ... }` 尾部，运行时没有额外的组合包装。
- 后一个运行时字段的类型本身依赖前一个运行时字段（像 `SizedVect` 里 `vec: Vect(n, A)` 依赖 `n`），仍然用依赖组合。
