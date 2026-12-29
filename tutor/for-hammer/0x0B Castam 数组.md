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

`Array` 字面量会先构造 `Vect`，再经由底层数组原语转为 `Array`。

如果上下文不够，可以用 `as` 消歧：

```ctm
[1, 2, 3] as List(Int)
[1, 2, 3] as Vect(3, Int)
[1, 2, 3] as Array(3, Int)
```

没有期望类型时，`[ ... ]` 会被推导成列表，即 `List(A)`。没有期望类型的空列表会报错。

对于 `List(A)` 和 `Vect(n, A)`，序列字面量还支持在末尾使用 `...tail` 展开尾部，等价于嵌套调用 `Cons`（例如 `[car, ...cdr]` 等价于 `Cons(car, cdr)`，`[a, b, ...rest]` 等价于 `Cons(a, Cons(b, rest))`）：

```ctm
xs: List(Int) = [3, 4]
ys: List(Int) = [1, 2, ...xs] // [1, 2, 3, 4]

v2: Vect(2, Int) = [2, 3]
v3: Vect(3, Int) = [1, ...v2] // 长度自动加 1
```

`...tail` 只能出现在序列末尾，是 `Cons` 的语法糖，仅支持 `List` 和 `Vect`，不能用于 `Array`。

相应地，模式匹配中 `List` 和 `Vect` 也支持镜像写法 `@[...]`（作为 `Nil` / `Cons` 嵌套的语法糖），同样支持尾部 `...rest` 与命名模式 `xs @ [a, ...rest]`，并保留 `Vect` 的长度精化与穷尽检查：

```ctm
// @[]           等价于 @Nil
// @[a, b]       等价于 @Cons(a, @Cons(b, @Nil))
// @[a, ...rest] 等价于 @Cons(a, rest)
lexStep: List(Char) -> Int
lexStep = xs =>
  match (xs) {
    @[] => 0,
    @['"', ...rest] => 1,
    @['\\', esc, ...rest] => 2,
    @[c, ...rest] => 3
  }

sum2: Vect(2, Int) -> Int
sum2 = v => match (v) {
  @[a, b] => a + b
}
```

底层原语 `Array` 没有 `Nil` / `Cons` 构造子，不支持 `[ ... ]` 或 `@[ ... ]` 模式匹配。

## 神谕 API

对数组的底层神谕集中在标准库内部模块 `std:primitive` 中，公开的用户 API 封装在 `std:array` 模块里：

```ctm
// std:array（导入：Arr = import("std:array")）
fromVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Array(n, A)

toVect: <A: Type, n: erase Nat>(Array(n, A)) -> Vect(n, A)

at: <A: Type, n: erase Nat>(Array(n, A), Fin(n)) -> A

modify: <A: Type, n: erase Nat>(Array(n, A), Fin(n), A) -> Array(n, A)

slice: <A: Type, n: Nat>(arr: Array(n, A), start: Fin(n), len: Nat) ->
  Maybe(Array(len, A))

concat: <A: Type, n: Nat, m: Nat>(Array(n, A), Array(m, A)) ->
  Array(plus(n, m), A)
```

`std:array` 中的 `fromVect`、`toVect`、`at`、`modify`、`slice` 分别包装底层数组原语，另提供纯函数 `getAt`、`concat` 和别名 `length`（指向 prelude 的 `lengthArray`）。因为 `std:array` 的 `getAt`、`concat` 与 prelude 的 `List` 同名函数重名，通常用限定导入 `Arr = import("std:array")`。`length` 这种跨类型的能力也可以走 `Sized` 接口。

`Arr.slice` 的 `start` 用 `Fin(n)` 保证起点在界内，`len` 可能越界，所以返回 `Maybe`。`Arr.concat` 的长度是 `plus(n, m)`。

`Arr.fromVect` 把 `Vect` 变成数组，`Arr.toVect` 把数组变为 `Vect`。`Arr.at` 用 `Fin(n)` 读取元素。

```ctm
Arr = import("std:array")
arr: Array(3, Int) = [1, 2, 3]

Arr.at(arr, 1) // 2
Arr.at(arr, 3) // 错误：3 不是 Fin(3) 的值

vec: Vect(3, Int) = Arr.toVect(arr)
```

`Arr.modify` 用 `Fin(n)` 改一个位置，返回新数组，但不改变原数组。`length` 由 `Sized` 接口提供。

```ctm
Arr.modify(arr, 1, 9) // [1, 9, 3]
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
get = <A>(sa, i) => Arr.at(sa.arr, i)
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

把 `Int` 下标转换成 `Fin(n)`，再用 `Arr.at` 读取数组，就得到了 `std:array` 中的 `getAt`（纯 `.ctm` 函数，`integerToFin` 也是纯 `.ctm` 递归函数）：

```ctm
arrayGetAt: <A: Type, n: Nat>(arr: Array(n, A), i: Int) -> Maybe(A)
arrayGetAt = <A: Type, n: Nat>(arr, i) =>
  match (integerToFin(i, n)) {
    @Some(fi) => Some(Arr.at(arr, fi)),
    @None => None
  }

Arr.getAt(arr, 1) // Some(2)
Arr.getAt(arr, 5) // None
```
