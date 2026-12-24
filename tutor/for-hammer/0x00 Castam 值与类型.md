# 0x00 Castam 值与类型

## 值与类型

在 Castam 中，可以这样写一个值：

```ctm
1
3.14
"Castam"
'a'
{}
```

它们分别是一个整数，一个小数，一个字符串，一个字符，和一个 Unit 值。

它们都有类型：

```ctm
1:        Int
3.14:     Float
"Castam": String
'a':      Char
{}:       Unit
```

从上面的例子我们可以发现，每个值都有类型，类型写在值的右边，中间用 `:` 隔开，如 `1: Int` 表示 `1` 的类型是 `Int`。

内建数值类型包括任意精度 `Int`、IEEE-754 binary64 的 `Float`（别名 `Float64`）、IEEE-754 binary32 的 `Float32`，以及固定宽度整数 `Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64`。固定宽度整数运算按位宽使用二进制补码回绕；显式转换遵循补 0、符号扩展和截断语义。

`Char` 是表示单个 Unicode 字符的内建原语类型，字面量用单引号包住一个字符，例如 `'a'`；`String` 是内建原语类型，字面量用双引号。`Char` 不是 `String` 的别名或 `newtype`，两者之间通过 `std:string` 中的 `toChars` 与 `fromChars`（或 prelude 中的 `stringToChars` 与 `stringFromChars`）转换。

> 提示：`{}` 不是“无值”或“未定义”，也不表示“失败”，它是 Unit 类型的唯一值。

## 表达式与绑定

在 Castam 里，表达式是可以计算出值的代码片段。例如：

```ctm
1 + 2    // 计算出 3
"Castam" // 计算出 "Castam"
```

> 提示：Castam 用 `//` 表示单行注释。

绑定就是给一个“名称”绑定一个值：

```ctm
x = 1 + 2
greeting = "Castam"
```

绑定时，也可以用 `:` 来显式指定类型：

```ctm
x: Int = 1 + 2
greeting: String = "Castam"
```

> 提示：Castam 不允许对一个名称重复绑定函数或值。每个名称在同一作用域内只能绑定一次。在文档里为了简便，可能会多次在不同代码块内使用相同的名称。但在实际代码中不能重复绑定，会导致编译错误。

也可以将类型和绑定分开写：

```ctm
answer: Int
answer = 42
```

## 类型作为值

Castam 中，类型本身也是值，可以出现在代码中：

```ctm
Int:    Type
String: Type
Char:   Type
Unit:   Type
```

其中，`Type` 是类型的类型，也就是说，`Int`、`String`、`Char`、`Unit` 都是 `Type` 类型的值。

## 类型宇宙

`Type` 本身是更高层级的类型。如果 `Type: Type`，就会出现类型悖论。

Castam 用 `TypeUniverse` 描述类型的层级，也称类型宇宙的层级。其中，`TypeUniverse(i)` 表示第 `i` 层类型宇宙。`Type` 是第 0 层类型宇宙的简写，即 `Type = TypeUniverse(0)`。而 `Type` 本身是 `TypeUniverse(1)` 的值，即 `Type: TypeUniverse(1)`。第 `i` 层的类型宇宙又是第 `i + 1` 层类型宇宙的值。

低层的类型可以直接当作高层的类型使用。如果 `A: TypeUniverse(i)` 且 `i` 小于等于 `j`，那么也有 `A: TypeUniverse(j)`。这叫宇宙的累积（cumulativity）。反过来不成立，即第 1 层的类型不能当作第 0 层的类型。

```ctm
Int: TypeUniverse(0)
Int: TypeUniverse(1) // 累积：第 0 层的类型也是第 1 层的类型
```

日常写代码只写 `Type` 就够了，它始终表示第 0 层。需要更高层时，显式写 `TypeUniverse(i)`。编译器不会根据使用上下文改变 `Type` 的层级，也不会自动为定义引入宇宙多态。

函数、组合和变体等类型的层级按各自的形成规则确定性地计算，例如取 `max(i, j)`。这是层级计算，不是宇宙推断。取 `max` 与累积是两条独立的规则。前者决定一个复合类型位于哪一层，后者允许低层类型通过更高层宇宙的检查。

> 提示：此处的值指类型层的值，不是运行时的值。`Int` 可以用来描述一个值的类型，但不能像 `1` 那样参与运行时的加法或打印。类型层和值层的区分在后面的章节再展开。

## 类型错误

类型不匹配时，就会出现类型错误，它们会在编译期被发现。例如：

```ctm
answer: Int = "Castam" // 类型错误：String 不是 Int
{}: Int                // 类型错误：{} 是 Unit
```
