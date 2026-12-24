# 0x0B Castam 数组

## 数组

在 Castam 中，数组是一块固定长度的连续内存，长度在创建时确定，运行时不会改变。`Array(n, A)` 表示长度为 `n`、元素类型为 `A` 的数组：

```ctm
Array: (Nat, Type) -> Type
```

`Array` 没有构造子，值由运行时提供。这样的类型叫神谕类型。`Int` 等基本类型是编译器内置的原语类型，也是神谕类型。

在 Castam 中，可以用 `[ ... ]` 的方式来创建一个数组，这被称为数组字面量：

```ctm
arr: Array(3, Int) = [1, 2, 3]
vec: Vect(3, Int) = [1, 2, 3]
lst: List(Int) = [1, 2, 3]
```

可以发现，`[ ... ]` 语法在 Castam 中既可以用来创建数组，也可以用来创建向量和列表，具体类型由上下文决定。`Array(3, Int)` 和 `Vect(3, Int)` 的字面量必须正好三个元素。长度不对会报错。

`Array` 字面量会先构造 `Vect`，再走 `arrayFromVect`。

如果上下文不够，可以用 `as` 消歧：

```ctm
[1, 2, 3] as List(Int)
[1, 2, 3] as Vect(3, Int)
[1, 2, 3] as Array(3, Int)
```

没有期望类型时，`[ ... ]` 会被推导成列表，即 `List(A)`。没有期望类型的空列表会报错。

数组字面量只能用于创建值，不能用于模式匹配。

## 神谕 API

对数组的底层操作由 prelude 中的顶层神谕函数提供，常用用户 API 封装在标准库模块 `std:array` 中：

```ctm
// std:array（导入：Arr = import("std:array")）
fromVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Array(n, A)
toVect: <A: Type, n: erase Nat>(Array(n, A)) -> Vect(n, A)
at: <A: Type, n: erase Nat>(Fin(n), Array(n, A)) -> A
modify: <A: Type, n: erase Nat>(Fin(n), A, Array(n, A)) -> Array(n, A)

slice: <A: Type, n: Nat>(
  start: Fin(n), len: Nat, arr: Array(n, A)
) -> Maybe(Array(len, A))

concat: <A: Type, n: Nat, m: Nat>(
  Array(n, A), Array(m, A)
) -> Array(plus(n, m), A)
```

`std:array` 中的 `fromVect`、`toVect`、`at`、`modify`、`slice` 分别转发到 prelude 顶层神谕 `arrayFromVect`、`arrayToVect`、`arrayAt`、`arrayModify`、`arraySlice`，另提供纯函数 `getAt`、`concat` 和别名 `length`（指向 `lengthArray`）。因为 `std:array` 的 `getAt`、`concat` 与 prelude 的 `List` 同名函数重名，通常用限定导入 `Arr = import("std:array")`。`length` 这种跨类型的能力也可以走 `Sized` 接口。

`Arr.slice` 的 `start` 用 `Fin(n)` 保证起点在界内，`len` 可能越界，所以返回 `Maybe`。`Arr.concat` 的长度是 `plus(n, m)`。

`Arr.fromVect` 把 `Vect` 变成数组，`Arr.toVect` 把数组变为 `Vect`。`Arr.at` 用 `Fin(n)` 读取元素。

```ctm
Arr = import("std:array")
arr: Array(3, Int) = [1, 2, 3]

Arr.at(1, arr) // 2
Arr.at(3, arr) // 错误：3 不是 Fin(3) 的值

vec: Vect(3, Int) = Arr.toVect(arr)
```

`Arr.modify` 用 `Fin(n)` 改一个位置，返回新数组，但不改变原数组。`length` 由 `Sized` 接口提供。

```ctm
Arr.modify(1, 9, arr) // [1, 9, 3]
length(arr) // 3
```

其它的 API 不在本章讨论。

## SizedArray

`SizedArray(A)` 把长度和数组放在一起：

```ctm
SizedArray = (A: Type) => { n: Nat, arr: Array(n, A) }

sized: SizedArray(Int) = { n = 3, arr = [1, 2, 3] }

size: <A: Type>(SizedArray(A)) -> Nat = <A>(sa) => sa.n

get: <A: Type>(sa: SizedArray(A), i: Fin(sa.n)) -> A
get = <A>(sa, i) => Arr.at(i, sa.arr)
```

`size` 取长度，`get` 用 `Fin(sa.n)` 安全读取。`get` 的 `sa` 在 `i` 前面，因为 `i: Fin(sa.n)` 依赖 `sa`。

```ctm
get(sized, 1) // 2
```

## Int 下标

大多数时候，用户传入的数都是 `Int` 类型，它不一定在数组的有效下标范围内。此时需要 `integerToFin` 来检查越界：

```ctm
integerToFin: (i: Int, n: Nat) -> Maybe(Fin(n))

integerToFin(2, 5) // Some(2)
integerToFin(6, 5) // None
integerToFin(-1, 5) // None
```

把 `Int` 下标转换成 `Fin(n)`，再用 `arrayAt` 读取数组，就得到了 `std:array` 中的 `getAt`（纯 `.ctm` 函数，`integerToFin` 也是纯 `.ctm` 递归函数）：

```ctm
arrayGetAt: <A: Type>(n: Nat, i: Int, arr: Array(n, A)) -> Maybe(A)
arrayGetAt = <A: Type>(n, i, arr) =>
  let r = integerToFin(i, n) in
  r |> (
    (@Some(fi)) => Some(arrayAt(fi, arr))
    <| (@None) => None
  )

Arr.getAt(3, 1, arr) // Some(2)
Arr.getAt(3, 5, arr) // None
```
