# 0x0A Castam 函子、应用式与单子

## Functor

前面给 List 写了 `mapList`：

```ctm
mapList(`_ * 2`, [1, 2]) // [2, 4]
```

Vect 也需要一样的操作：

```ctm
vec: Vect(2, Int) = [1, 2]
mapVect(`_ * 2`, vec) // [2, 4]
```

Maybe 和 Result 也各有自己的 map。

它们是不同名的函数，却做着几乎相同的事，把函数作用于容器中的每一个元素。Castam 提供了 `Functor` 接口来统一它们。

先看 List 和 Maybe。它们的 map 可以放进同一个接口：

```ctm
Functor = interface (F: Type -> Type) => {
  map: <A: Type, B: Type>((A) -> B, F(A)) -> F(B)
}
```

`F` 是一个类型构造器。`List`、`Maybe` 本身就是 `Type -> Type`。实现它们：

```ctm
mapMaybe: <A: Type, B: Type>((A) -> B, Maybe(A)) -> Maybe(B)
mapMaybe =
  (f, @None) => None
  <| (f, @Some(x)) => Some(f(x))

Functor(List) = impl { map = mapList }
Functor(Maybe) = impl { map = mapMaybe }
```

现在 `map` 就可以按类型工作：

```ctm
map(`_ * 2`, [1, 2]) // [2, 4]
map(`_ * 2`, Some(1)) // Some(2)
```

## 类型级 lambda

Vect 不是 `Type -> Type`。它的类型是 `(Nat, Type) -> Type`，有两个参数。要把一个确定长度，泛型类型的 `Vect` 填进 `F`，就需要用到类型级 lambda：

```ctm
mapVect: total <A: Type, B: Type, n: erase Nat>((A) -> B, Vect(n, A)) -> Vect(n, B)
mapVect <- <A: Type, B: Type, n: erase Nat>(
  (f, @Nil) => Nil
  <| (f, @Cons(car, cdr)) => Cons(f(car), mapVect(f, cdr))
)

Functor((A: Type) => Vect(n, A)) = impl <n: Nat> {
  map = mapVect
}
```

`Result` 也一样，只把成功值映射到成功值，失败值不变：

```ctm
mapResult: <A: Type, B: Type, E: Type>((A) -> B, Result(A, E)) -> Result(B, E)
mapResult =
  (f, @Err(e)) => Err(e)
  <| (f, @Ok(x)) => Ok(f(x))

Functor((A: Type) => Result(A, E)) = impl <E: Type> {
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
  zipWith: <A: Type, B: Type, C: Type>((A, B) -> C, F(A), F(B)) -> F(C)
}
```

`List` 的 `zipWith` 截到较短的那个：

```ctm
zipWithList: <A: Type, B: Type, C: Type>((A, B) -> C, List(A), List(B)) -> List(C)
zipWithList <- <A: Type, B: Type, C: Type>(
  (f, @Nil, _) => Nil
  <| (f, _, @Nil) => Nil
  <| (f, @Cons(a, as), @Cons(b, bs)) =>
    Cons(f(a, b), zipWithList(f, as, bs))
)
```

`Vect` 的 `zipWith` 要求两个向量长度相同：

```ctm
zipWithVect: total <A: Type, B: Type, C: Type, n: erase Nat>(
  (A, B) -> C, Vect(n, A), Vect(n, B)
) -> Vect(n, C)

zipWithVect <- <A: Type, B: Type, C: Type, n: erase Nat>(
  (f, @Nil, @Nil) => Nil
  <| (f, @Cons(a, as), @Cons(b, bs)) =>
    Cons(f(a, b), zipWithVect(f, as, bs))
)
```

实现：

```ctm
Zip(List) = impl { zipWith = zipWithList }
Zip((A: Type) => Vect(n, A)) = impl <n: Nat> { zipWith = zipWithVect }
```

`zip` 用 `zipWith` 把两个值配成 `Pair`：

```ctm
zip: <F: Type -> Type | Zip(F), A: Type, B: Type>(F(A), F(B)) -> F(Pair(A, B))
zip = <F: Type, A: Type, B: Type>(fa, fb) =>
  zipWith((a, b) => { first = a, second = b }, fa, fb)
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
Applicative(Maybe) = impl {
  pure = Some
  ap = (@Some(f), @Some(x)) => Some(f(x))
    <| _ => None
}
```

`Result` 遇到 `Err` 就短路：

```ctm
Applicative((A: Type) => Result(A, E)) = impl <E: Type> {
  pure = Ok
  ap = (@Ok(f), @Ok(x)) => Ok(f(x))
    <| (@Err(e), _) => Err(e)
    <| (_, @Err(e)) => Err(e)
}
```

`Vect` 的 `pure` 用 `replicate`，`ap` 用 `zipWithVect`：

```ctm
Applicative((A: Type) => Vect(n, A)) = impl <n: Nat> {
  pure = `replicate(n, _)`
  ap = (fs, xs) => zipWithVect((f, x) => f(x), fs, xs)
}
```

`List` 的 `ap` 让每个函数作用到每个值：

```ctm
Applicative(List) = impl {
  pure = `Cons(_, Nil)`
  ap = (fs, lst) => concat(mapList((f) => mapList(f, lst), fs))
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
  flatMap: <A: Type, B: Type>((A) -> M(B), M(A)) -> M(B)
}
```

`Maybe` 和 `Result` 遇到 `None` / `Err` 就短路：

```ctm
flatMapMaybe: <A: Type, B: Type>((A) -> Maybe(B), Maybe(A)) -> Maybe(B)
flatMapMaybe =
  (f, @None) => None
  <| (f, @Some(x)) => f(x)

flatMapResult: <A: Type, B: Type, E: Type>((A) -> Result(B, E), Result(A, E)) -> Result(B, E)
flatMapResult =
  (f, @Err(e)) => Err(e)
  <| (f, @Ok(x)) => f(x)
```

`List` 的 `flatMap` 是 `concatMap`：

```ctm
flatMapList: <A: Type, B: Type>((A) -> List(B), List(A)) -> List(B)
flatMapList <- <A: Type, B: Type>(
  (f, @Nil) => Nil
  <| (f, @Cons(car, cdr)) => append(f(car), flatMapList(f, cdr))
)
```

实现：

```ctm
Monad(List) = impl { flatMap = flatMapList }
Monad(Maybe) = impl { flatMap = flatMapMaybe }
Monad((A: Type) => Result(A, E)) = impl <E: Type> { flatMap = flatMapResult }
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
    Cons(x, diagonal(mapVect((row) => tailVect(row), rows)))
)

flatMapVect: <A: Type, B: Type, n: Nat>((A) -> Vect(n, B), Vect(n, A)) -> Vect(n, B)
flatMapVect = (f, xs) => diagonal(mapVect(f, xs))

Monad((A: Type) => Vect(n, A)) = impl <n: Nat> { flatMap = flatMapVect }

flatMap((x) => replicate(3, x + 1), Cons(1, Cons(2, Cons(3, Nil)))) // Cons(2, Cons(3, Cons(4, Nil)))
```

```ctm
flatMap((x) => Some(x + 1), Some(1)) // Some(2)
flatMap((x) => if x > 0 then Some(x) else None, Some(1))  // Some(1)
flatMap((x) => if x > 0 then Some(x) else None, Some(-1)) // None
```
