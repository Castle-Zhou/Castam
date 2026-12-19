# 0x05 Castam 泛型

## 类型参数

在前几章中，我们定义了 `MaybeInt` 和 `MaybeNat` 作为具体类型的别名，而泛型类型则允许我们定义在使用时才确定具体类型的类型参数。

类型参数用于定义泛型类型，它允许类型在定义时不固定，而在使用时再指定具体类型。例如，可以定义一个泛型的 `Maybe` 类型：

```ctm
Maybe = (A: Type) => choice { Some(A), None }
```

这里的 `Maybe` 是一个类型构造器。类型构造器就是返回 `Type` 的类型级函数。它接受一个类型参数 `A`，返回一个新的变体类型 `choice { Some(A), None }`。

`A` 是类型参数，属于类型层。类型层是编译期的世界，类型、类型构造器、类型级计算都在这里。值层是运行时的世界，程序真正执行的值、函数调用都在这里。`inc(x)` 里的 `x` 是值参数，属于值层。

使用时，需要为 `Maybe` 指定具体类型，例如：

```ctm
Maybe(Int) // 等价于前面定义的 MaybeInt
Maybe(Nat) // 等价于前面定义的 MaybeNat
```

> 提示：`Maybe` 本身不是类型，`Maybe(A)` 才是类型。

又如，可以定义一个泛型的链表类型：

```ctm
List <- (A: Type) => choice { Nil, Cons(A, List(A)) }
```

对于 `A: Type`，`Maybe(A)` 和 `List(A)` 都留在 `TypeUniverse(0)`，因为 `A` 在第 0 层，构造结果也在第 0 层。`Maybe` 和 `List` 自身的类型是 `(A: Type) -> Type`，这个函数类型位于 `TypeUniverse(1)`，因为参数类型 `Type` 本身位于第 1 层。类型构造器本身的层级与构造结果的层级要分别计算。

`Maybe(Type)` 不合法，因为 `Type` 在第 1 层，而 `Maybe` 的参数要求第 0 层。累积只允许从低到高，编译器也不会因此自动为 `Maybe` 引入宇宙多态。

类型构造器可以有多个参数：

```ctm
Pair = (A: Type, B: Type) => { first: A, second: B }
```

## 构造泛型值

```ctm
empty: List(Int) = Nil
numbers: List(Int) = Cons(1, Cons(2, Nil))
words: List(String) = Cons("Castam", Cons("code", Nil))
answer: Maybe(Int) = Some(42)
p: Pair(Int, String) = { first = 1, second = "Castam" }
```

`Nil` 和 `Cons` 在使用时不需要指定类型参数，类型参数由上下文推导得出。如果上下文无法推导出类型参数，则需要显式指定。例如：

```ctm
x: List(Int) = Nil // Nil 的类型参数来自期望类型 List(Int)
```

## 期望类型

构造子本身不携带类型名字，编译器靠期望类型来定它是哪个类型。

```ctm
Color = choice { Red, Green, Blue }
palette = { MoreColor = choice { Red, Green, Blue, Cyan, Yellow, Purple, Black, White } }

red: Color = Red
moreRed: palette.MoreColor = Red
unknown = Red // 无法推导出类型，编译器会报错，因为 Color 和 MoreColor 都可能由 Red 构造
```

期望类型可以来自标注、函数参数、返回值、模式匹配的上下文。

## 泛型函数

类型构造器就是一个泛型函数，不过它返回的是一个类型。更普遍地，要定义一个泛型函数，可以使用类型作为参数。例如:

```ctm
the: (A: Type) -> A -> A
the = (A: Type) => (x: A) => x
```

注意 the 的类型签名不是 `Type -> A -> A`，而是为第一个参数命了名。这是因为后面的参数会依赖这个参数。如果不依赖，也可以选择为其命名，这样可以提高可读性。

函数类型的层级按 Π 类型的形成规则计算，如果参数类型 `A` 本身位于 `TypeUniverse(i)`，返回类型 `B` 位于 `TypeUniverse(j)`，那么 `(x: A) -> B` 位于 `TypeUniverse(max(i, j))`。这里看的是参数类型和返回类型各自所在的宇宙，不是参数值所在的宇宙。

`the: (A: Type) -> A -> A` 里，第一个参数类型是 `Type`，而 `Type: TypeUniverse(1)`。绑定后，`A: TypeUniverse(0)`，所以 `A -> A` 位于第 0 层，完整的函数类型位于 `TypeUniverse(max(1, 0))`，即 `TypeUniverse(1)`。

应用类型参数后，`the(Int): Int -> Int`，这个剩余函数类型位于第 0 层。类似地，`g: (A: TypeUniverse(1)) -> String` 的完整类型位于第 2 层，因为 `TypeUniverse(1): TypeUniverse(2)`。这与 `g` 能通过累积接受 `Int` 和 `Type` 是两件事。

使用时，需要为类型参数 `A` 指定具体类型：

```ctm
the(Int)(42)        // 返回 42，类型为 Int
the(String)("Castam") // 返回 "Castam"，类型为 String
```

如果不想显式地指定类型参数，可以把参数放在 `<>` 中。这叫隐式参数，它只改变传参时能否自动推断，不影响层级等，例如：

```ctm
id: <A: Type>(A) -> A
id = <A>(x) => x

id(1)       // A 是 Int
id("Castam")  // A 是 String
id<Int>(42) // 显式指定 A
```

对于泛型的 `List`，可以定义类似的泛型函数：

```ctm
length: <A: Type>(List(A)) -> Nat
length <- <A: Type>(
  (@Nil) => Z
  <| (@Cons(_, cdr)) => S(length(cdr))
)

length(numbers) // S(S(Z))
length(words)   // S(S(Z))

head: <A: Type>(List(A)) -> Maybe(A)
head = <A: Type>(
  (@Nil) => None
  <| (@Cons(car, _)) => Some(car)
)

head(numbers) // Some(1)
head(empty)   // None

mapList: <A: Type, B: Type>(fn: (A) -> B, lst: List(A)) -> List(B)
mapList <- <A: Type, B: Type>(
  (fn, @Nil) => Nil
  <| (fn, @Cons(car, cdr)) => Cons(fn(car), mapList(fn, cdr))
)

mapList(`_ * 2`, numbers) // Cons(2, Cons(4, Nil))
```

> 提示：`head` 不是递归函数，用 `=` 定义。`length` 是递归函数，用 `<-` 定义。当然，都可以统一用 `<-` 来定义，不过非递归函数用 `=` 更易读。

泛型函数可以通过接口约束使用运算能力。`Num(A)` 只提供整数字面量解析，加法由 `Add(A)` 单独约束，因此需要对任意数值类型写 `x + 1` 时同时写出两者：

```ctm
inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1

inc(41)          // 42: Int
inc(2.5)         // 3.5: Float
inc(41 as Int32) // 42: Int32
```

这里的 `1` 仍然写作普通整数字面量；编译器在期望类型带 `Num(A)` 约束时自动通过该约束解析它。

隐式参数也能够模式匹配：

```ctm
boolToNat: <A: Bool>() -> Nat
boolToNat =
  <@False>() => Z
  <| <@True>() => S(Z)
```

上面的例子也说明了可以在模式匹配时把隐式参数列表放在每个分支里，而不一定要将所有模式分支包裹起来。

## 泛型类型命名空间

泛型类型也有命名空间，但其命名空间挂在类型构造器上，不是每个实例：

```ctm
Box = (A: Type) => newtype { value: A }

Box {
  make: <A: Type>(A) -> Box(A)
  make = (x) => { value = x } as Box(A)

  map: <A: Type, B: Type>((A) -> B, Box(A)) -> Box(B)
  map = <A: Type, B: Type>(f, b) => { value = f(b.value) } as Box(B)
}
```

```ctm
Box.make(1)                   // { value = 1 }
Box.map(`_ * 2`, Box.make(1)) // { value = 2 }
```

命名空间块本身不带类型参数，每个键自己绑 `<A: Type>`、`<B: Type>`。

命名空间本身是组合，可以直接解构。用的时候不必每次都写 `Box.`。`@ = Box` 把 `make`、`map` 这些名字全部拿进来。只想要一个，写 `@{ make } = Box`。写在定义末尾的 `where Box` 也一样，只是作用域限于这个定义。

命名空间挂在 `Box` 上，所以解构写 `Box`，不写 `Box(Int)`。`Box(Int)` 只是 `Box` 的一个实例。

## 类型擦除

类型参数只参与类型检查，运行时不存在。`List(Int)` 和 `List(String)` 在运行时都是 `Nil` 或 `Cons(元素, 尾部)`。`A` 不占运行时空间，`List(Int)` 和 `List(String)` 的运行时表示相同。

`Maybe(Int)` 和 `Maybe(String)` 也一样，运行时只保留构造子和负载。
