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

## 视图

普通的 `Bool` 只告诉我们是或否。有时还需要知道判断的理由，以及这个理由与原值的关系。视图就是携带这些信息的值。

自然数要么是某个数的两倍，要么是某个数的两倍再加一。用依赖组合和等式，可以把这个事实写成 `Parity`：

```ctm
Parity: Nat -> Type
Parity = (n) => choice {
  Even({
    half: Nat,
    proof: erase Equal(plus(half, half), n)
  }),
  Odd({
    half: Nat,
    proof: erase Equal(S(plus(half, half)), n)
  })
}
```

`Even(r)` 不只表示“是偶数”，还给出 `r.half` 和证明：

```ctm
Equal(plus(r.half, r.half), n)
```

`Odd(r)` 则给出 `S(plus(r.half, r.half)) = n` 的证明。原值、分解结果和它们之间的关系都保存在视图里。

## 覆盖函数

覆盖函数为每个输入构造一个视图值：

```ctm
parity: (n: Nat) -> Parity(n)
parity <-
  (@Z) =>
    Even({ half = Z, proof = Refl })

  <| (@S(Z)) =>
    Odd({ half = Z, proof = Refl })

  <| (@S(S(k))) =>
    parity(k) |> (
      (@Even(r)) =>
        Even({
          half = S(r.half),
          proof = trans(
            cong(S, plusS(r.half, r.half)),
            cong(S, cong(S, r.proof))
          )
        })

      <| (@Odd(r)) =>
        Odd({
          half = S(r.half),
          proof = trans(
            cong(S, cong(S, plusS(r.half, r.half))),
            cong(S, cong(S, r.proof))
          )
        })
    )
```

前两个分支直接用 `Refl`。递归分支把 `k` 的视图转换成 `S(S(k))` 的视图：`half` 增加一层，`plusS`、`cong` 和 `trans` 把等式改成新的形状。

`parity` 在构造子子项 `k` 上递归，因此是 total。证明字段被擦除，运行时只需要视图构造子和 `half`。

## 从视图到递归证据

视图中的等式不仅说明原值的形状，也能用来建立递归关系。

对 `n = S(S(k))`，偶数分支和奇数分支的 `half` 都严格小于 `n`。自然数库提供两条引理：

```ctm
halfLessEven: (k: Nat, h: Nat,
  erase Equal(plus(h, h), S(S(k)))
) -> erase Less(h, S(S(k)))

halfLessOdd: (k: Nat, h: Nat,
  erase Equal(S(plus(h, h)), S(S(k)))
) -> erase Less(h, S(S(k)))
```

匹配视图后，`r.half` 和 `r.proof` 正好可以作为这些引理的参数。这样，视图提供的形状知识就变成了良基递归需要的终止证据。

## 用视图实现 `natToBin`

仍然使用自然数本身作为度量，递归调用改为从视图中取得折半结果：

```ctm
natToBinView: total (Nat -> List(Bool))
natToBinView = measureRec(
  n => n,
  (n, rec) =>
    n |> (
      (@Z) => Nil
      <| (@S(Z)) => Cons(True, Nil)
      <| (whole @ S(S(k))) =>
        parity(whole) |> (
          (@Even(r)) =>
            Cons(False, rec(
              r.half,
              halfLessEven(k, r.half, r.proof)
            ))

          <| (@Odd(r)) =>
            Cons(True, rec(
              r.half,
              halfLessOdd(k, r.half, r.proof)
            ))
        )
    )
)
```

`Even` 分支写入最低位 `False`，`Odd` 分支写入 `True`。两个递归调用都使用视图中的 `half`，终止证明则来自视图中的等式。

整个过程分成两步：

- `parity` 观察输入，给出分解结果和等式证据。
- `measureRec` 使用这些证据，确认递归会正常结束。

普通中间结果匹配用管道，依值递归用视图和良基递归器。两者可以组合，不需要再引入独立的 `with` 语法。
