# 0x03 Castam 变体与模式匹配

## 变体类型

在组合类型中，所有的键都会被使用。但有些值只需要是几种情况中的一种：一个整数要么有值，要么没有；一个形状要么是圆，要么是矩形。变体类型就是用来表示这种“多选一”的。

变体类型用 `choice` 定义，并在 `{ ... }` 中给出所有可能的构造：

```ctm
MaybeInt = choice { Some(Int), None }
Shape = choice { Circle(Float), Rectangle(Float, Float) }
```

这里的构造子分别是 `Some`、`None`、`Circle` 和 `Rectangle`。它们以类似于函数调用的语法来定义和构造值。

`choice` 的类型层级取各构造子负载所在宇宙的较高层。如果负载类型分别在 `TypeUniverse(i)` 和 `TypeUniverse(j)`，整个变体位于 `TypeUniverse(max(i, j))`。取 `max` 是变体类型的形成规则，不要求先把各负载类型提升到同一层；累积则允许低层类型通过更高层宇宙的检查。

变体类型的值只能是其中一个构造。例如：

```ctm
x: MaybeInt = Some(42)
y: MaybeInt = None
z: MaybeInt = 42 // 类型错误，42 是 Int 而不是 MaybeInt
```

和组合类型一样，MaybeInt 只是这个变体类型的别名，不是新的类型。与组合类型不同的是，构造子的定义顺序不影响类型匹配。

构造子的负载没有名称，但允许组合负载，例如：

```ctm
Tagged = choice { Tag({ name: String, value: Int }) }
```

变体也可以用 `newtype` 定义为独特变体类型。当 `newtype` 写在类型前面时，与组合类型一样，会给该类型一个独立的类型身份。当 `newtype` 写在构造子前面时，会让构造子全局唯一：

```ctm
Bool = newtype choice { newtype True, newtype False }
```

> 提示：构造子前的 `newtype` 决定它是否全局唯一；类型前的 `newtype` 只决定类型身份。

## 模式匹配

### 变体匹配

要使用变体值，就需要知道它属于哪个变体，是由哪个构造子构造的。模式匹配就是用来检查变体值的构造子，并提取其负载的机制：

```ctm
valueOr: (Int, MaybeInt) -> Int =
  (default, @Some(n)) => n
  <| (default, @None) => default
```

其中，`@` 用于标示模式匹配。`@Some(n)` 表示匹配 `Some` 构造子，并将其负载绑定到变量 `n` 上。`@None` 则表示匹配 `None` 构造子。模式匹配会按照顺序依次尝试每个分支，直到找到匹配的构造子为止。

每一个分支都是一个函数，分支之间用 `<|` 分隔。

多参数构造子按位置绑定：

```ctm
area: Shape -> Float =
  (@Circle(r)) => 3.14 * r * r
  <| (@Rectangle(w, h)) => w * h
```

### 命名匹配

命名匹配允许在模式中为整个匹配的值绑定一个名字，而不仅仅是构造子的负载：

```ctm
boundBox: Shape -> Shape =
  (@Circle(r)) => Rectangle(2 * r, 2 * r)
  <| (rect @ Rectangle(w, h)) => rect
```

### 通配匹配

通配匹配用 `_` 来匹配任意值，用于不关心具体值的情况：

```ctm
orElse: (MaybeInt, MaybeInt) -> MaybeInt =
  (whole @ Some(_), _) => whole
  <| (_, b) => b

describe: Shape -> String =
  (@Circle(_)) => "circle"
  <| (@Rectangle(_, _)) => "rectangle"
```

### 组合匹配

组合匹配允许在模式中匹配组合类型的值，并提取其键：

```ctm
addComb: ({ x: Int, y: Int }) -> Int =
  (@{ x, y }) => x + y
```

也可以用 `@` 来为整个组合值绑定一个名字：

```ctm
addComb: ({ x: Int, y: Int }) -> Int =
  (point @ { x, y }) => point.x + point.y
```

`@` 还能用于重命名键：

```ctm
swap: ({ x: Int, y: Int }) -> { x: Int, y: Int } =
  (@{ a @ x, b @ y }) => { x = b, y = a }
```

### 模式绑定

模式匹配的表达式可以在绑定时直接匹配值，从而提取其中的部分内容。例如：

```ctm
@{ x, y } = { x = 1, y = 2 }
@Some(n) = Some(42)

x // 1
y // 2
n // 42
```

模式绑定可能会失败，此时会出现模式匹配错误：

```ctm
@Some(n) = None // 模式匹配错误，None 不是 Some 的构造子
```

对组合还可以不写模式以默认绑定：

```ctm
@ = { x = 1, y = 2 } // x = 1, y = 2
z@ = { a = 1, b = 2 } // z = { a = 1, b = 2 }, a = 1, b = 2
```

`let ... in` 也可以使用模式绑定来解构值。例如：

```ctm
let @{ a @ x, b @ y } = { x = 3, y = 4 } in
  a + b // 7

let @Some(n) = Some(10) in n // 10
```

`let { x = 1, y = 2 } in ...` 是组合绑定的糖，不写 `@`。`where` 不支持模式匹配，只能解构组合或独特类型的命名空间。
