# 0x0A Castam 函子、应用式与单子

## Functor

前面给 List 写了 `mapList`：

```ctm
mapList([1, 2], `_ * 2`) // [2, 4]
```

Vect 也需要一样的操作：

```ctm
vec: Vect(2, Int) = [1, 2]
mapVect(vec, `_ * 2`) // [2, 4]
```

Maybe 和 Result 也各有自己的 map。

它们是不同名的函数，却做着几乎相同的事，把函数作用于容器中的每一个元素。Castam 提供了 `Functor` 接口来统一它们。

先看 List 和 Maybe。它们的 map 可以放进同一个接口：

```ctm
Functor = interface (F: Type -> Type) => {
  map: <A: Type, B: Type>(F(A), (A) -> B) -> F(B)
}
```

`F` 是一个类型构造器。`List`、`Maybe` 本身就是 `Type -> Type`。实现它们：

```ctm
mapMaybe: <A: Type, B: Type>(Maybe(A), (A) -> B) -> Maybe(B)
mapMaybe =
  (@None, f) => None
  <| (@Some(x), f) => Some(f(x))

impl Functor(List) = { map = mapList }
impl Functor(Maybe) = { map = mapMaybe }
```

现在 `map` 就可以按类型工作：

```ctm
map([1, 2], `_ * 2`) // [2, 4]
map(Some(1), `_ * 2`) // Some(2)
```

## 类型级 lambda

Vect 不是 `Type -> Type`。它的类型是 `(Nat, Type) -> Type`，有两个参数。要把一个确定长度，泛型类型的 `Vect` 填进 `F`，就需要用到类型级 lambda：

```ctm
mapVect: total <A: Type, B: Type, n: erase Nat>(Vect(n, A), (A) -> B) -> Vect(n, B)
mapVect <- <A: Type, B: Type, n: erase Nat>(
  (@Nil, f) => Nil
  <| (@Cons(car, cdr), f) => Cons(f(car), mapVect(cdr, f))
)

impl <n: Nat> Functor((A: Type) => Vect(n, A)) = {
  map = mapVect
}
```

`Result` 也一样，只把成功值映射到成功值，失败值不变：

```ctm
mapResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> B) -> Result(B, E)
mapResult =
  (@Err(e), f) => Err(e)
  <| (@Ok(x), f) => Ok(f(x))

impl <E: Type> Functor((A: Type) => Result(A, E)) = {
  map = mapResult
}
```

`List`、`Maybe` 不用类型级 lambda，因为它们本身就是 `Type -> Type`。`Vect`、`Result` 需要 lambda，因为它们的类型构造器的参数不止一个。

编译器只比较类型表达式的形状，修改参数名字不会影响实例匹配。

## Zip

`Functor` 只处理一个容器，如果要处理两个容器，就可以用 `Zip` 把两个容器配起来。

`map` 是一个容器配一个函数，`zipWith` 是两个容器配一个二元函数：

```ctm
Zip = interface (F: Type -> Type) => {
  zipWith: <A: Type, B: Type, C: Type>(F(A), F(B), (A, B) -> C) -> F(C)
}
```

`List` 的 `zipWith` 截到较短的那个：

```ctm
zipWithList: <A: Type, B: Type, C: Type>(List(A), List(B), (A, B) -> C) -> List(C)
zipWithList <- <A: Type, B: Type, C: Type>(
  (@Nil, _, f) => Nil
  <| (_, @Nil, f) => Nil
  <| (@Cons(a, as), @Cons(b, bs), f) =>
    Cons(f(a, b), zipWithList(as, bs, f))
)
```

`Vect` 的 `zipWith` 要求两个向量长度相同：

```ctm
zipWithVect: total <A: Type, B: Type, C: Type, n: erase Nat>(
  Vect(n, A), Vect(n, B), (A, B) -> C
) -> Vect(n, C)

zipWithVect <- <A: Type, B: Type, C: Type, n: erase Nat>(
  (@Nil, @Nil, f) => Nil
  <| (@Cons(a, as), @Cons(b, bs), f) =>
    Cons(f(a, b), zipWithVect(as, bs, f))
)
```

实现：

```ctm
impl Zip(List) = { zipWith = zipWithList }
impl <n: Nat> Zip((A: Type) => Vect(n, A)) = { zipWith = zipWithVect }
```

`zip` 用 `zipWith` 把两个值配成 `Pair`：

```ctm
zip: <F: Type -> Type | Zip(F), A: Type, B: Type>(F(A), F(B)) -> F(Pair(A, B))
zip = <F: Type, A: Type, B: Type>(fa, fb) =>
  zipWith(fa, fb, (a, b) => { first = a, second = b })
```

```ctm
zip([1, 2], ["a", "b"]) // [{ first = 1, second = "a" }, { first = 2, second = "b" }]
```

## Applicative

`Functor` 处理一个容器，`Zip` 处理两个容器。如果函数本身也在容器里，就要用 `Applicative`：

```ctm
Applicative = interface (F: Type -> Type | Functor(F)) => {
  pure: <A: Type>(A) -> F(A)
  ap: <A: Type, B: Type>(F((A) -> B), F(A)) -> F(B)
}
```

`pure` 把普通值放进容器，`ap` 把容器里的函数应用到容器里的值。

`Maybe` 的实现：

```ctm
impl Applicative(Maybe) = {
  pure = Some
  ap = (@Some(f), @Some(x)) => Some(f(x))
    <| _ => None
}
```

`Result` 遇到 `Err` 就短路：

```ctm
impl <E: Type> Applicative((A: Type) => Result(A, E)) = {
  pure = Ok
  ap = (@Ok(f), @Ok(x)) => Ok(f(x))
    <| (@Err(e), _) => Err(e)
    <| (_, @Err(e)) => Err(e)
}
```

`Vect` 的 `pure` 用 `replicate`，`ap` 用 `zipWithVect`：

```ctm
impl <n: Nat> Applicative((A: Type) => Vect(n, A)) = {
  pure = `replicate(n, _)`
  ap = (fs, xs) => zipWithVect(fs, xs, (f, x) => f(x))
}
```

`List` 的 `ap` 让每个函数作用到每个值：

```ctm
impl Applicative(List) = {
  pure = `Cons(_, Nil)`
  ap = (fs, lst) => concat(mapList(fs, (f) => mapList(lst, f)))
}
```

注意这里的 `concat` 及下文的 `append` 是标准库里的函数，此处不做实现。

```ctm
x: Maybe(Int) = pure(1)   // Some(1)
y: Vect(3, Int) = pure(1) // [1, 1, 1]

ap(Some(`_ * 2`), Some(1)) // Some(2)
ap(Some(`_ * 2`), None)    // None
```

## Monad

有了 `map` 和 `ap`，可以处理一个已经在容器里的值。如果下一步的计算依赖上一步的结果，就可以用 `Monad`。`Monad` 把“先算出一个容器，再根据里面的值算出下一个容器”串起来：

```ctm
Monad = interface (M: Type -> Type | Applicative(M)) => {
  flatMap: <A: Type, B: Type>(M(A), (A) -> M(B)) -> M(B)
}
```

`Maybe` 和 `Result` 遇到 `None` / `Err` 就短路：

```ctm
flatMapMaybe: <A: Type, B: Type>(Maybe(A), (A) -> Maybe(B)) -> Maybe(B)
flatMapMaybe =
  (@None, f) => None
  <| (@Some(x), f) => f(x)

flatMapResult: <A: Type, B: Type, E: Type>(Result(A, E), (A) -> Result(B, E)) -> Result(B, E)
flatMapResult =
  (@Err(e), f) => Err(e)
  <| (@Ok(x), f) => f(x)
```

`List` 的 `flatMap` 是 `concatMap`：

```ctm
flatMapList: <A: Type, B: Type>(List(A), (A) -> List(B)) -> List(B)
flatMapList <- <A: Type, B: Type>(
  (@Nil, f) => Nil
  <| (@Cons(car, cdr), f) => append(f(car), flatMapList(cdr, f))
)
```

实现：

```ctm
impl Monad(List) = { flatMap = flatMapList }
impl Monad(Maybe) = { flatMap = flatMapMaybe }
impl <E: Type> Monad((A: Type) => Result(A, E)) = { flatMap = flatMapResult }
```

Castam 标准库没有给 `Vect` 实现 `Monad`。按 `List` 直觉，每个元素展开成一个新的 `Vect` 后拼接，长度会变成 `n * m`。如果强行给固定长度的 `Vect` 写 `Monad`，只能取对角线，即把 `Vect(n, Vect(n, A))` 的对角线取出来。这不是标准库想默认提供的语义。下面是一个自己实现的对角 `Monad`：

```ctm
tailVect: total <A: Type, n: erase Nat>(Vect(S(n), A)) -> Vect(n, A)
tailVect <- <A: Type, n: erase Nat>(
  (@Cons(_, cdr)) => cdr
)

diagonal: <A: Type, n: Nat>(Vect(n, Vect(n, A))) -> Vect(n, A)
diagonal <- <A: Type, n: Nat>(
  (@Nil) => Nil
  <| (@Cons(@Cons(x, _), rows)) =>
    Cons(x, diagonal(mapVect(rows, (row) => tailVect(row))))
)

flatMapVect: <A: Type, B: Type, n: Nat>(Vect(n, A), (A) -> Vect(n, B)) -> Vect(n, B)
flatMapVect = (xs, f) => diagonal(mapVect(xs, f))

impl <n: Nat> Monad((A: Type) => Vect(n, A)) = { flatMap = flatMapVect }

flatMap(Cons(1, Cons(2, Cons(3, Nil))), (x) => replicate(3, x + 1)) // Cons(2, Cons(3, Cons(4, Nil)))
```

```ctm
flatMap(Some(1), (x) => Some(x + 1)) // Some(2)
flatMap(Some(1), (x) => if x > 0 then Some(x) else None)  // Some(1)
flatMap(Some(-1), (x) => if x > 0 then Some(x) else None) // None
```
