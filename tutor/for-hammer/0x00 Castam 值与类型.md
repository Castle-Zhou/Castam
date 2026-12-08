# 0x00 Castam 值与类型

## 值与类型

在 Castam 中，可以这样写一个值：

```ctm
1
3.14
"Castam"
{}
```

它们分别是一个整数，一个小数，一个字符串，和一个 Unit 值。

它们都有类型：

```ctm
1:      Int
3.14:   Float
"Castam": String
{}:     Unit
```

从上面的例子我们可以发现，每个值都有类型，类型写在值的右边，中间用 `:` 隔开，如 `1: Int` 表示 `1` 的类型是 `Int`。

> 提示：`{}` 不是“无值”或“未定义”，也不表示“失败”，它是 Unit 类型的唯一值。

## 表达式与绑定

在 Castam 里，表达式是可以计算出值的代码片段。例如：

```ctm
1 + 2  // 计算出 3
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
Unit:   Type
```

其中，`Type` 是类型的类型，也就是说，`Int`、`String`、`Unit` 都是 `Type` 类型的值。

## 类型宇宙

`Type` 本身是更高层级的类型。如果 `Type: Type`，就会出现类型悖论。

Castam 用 `TypeUniverse` 描述类型的层级，也称类型宇宙的层级。其中，`TypeUniverse(i)` 表示第 `i` 层类型宇宙。`Type` 是第 0 层类型宇宙的简写，即 `Type = TypeUniverse(0)`。而 `Type` 本身是 `TypeUniverse(1)` 的值，即 `Type: TypeUniverse(1)`。第 `i` 层的类型宇宙又是第 `i + 1` 层类型宇宙的值。

日常写代码只写 `Type` 就够了，编译器会在需要时推断层级。只有定义类型构造器或写类型论规则时，才需要显式写 `TypeUniverse(i)`。

> 提示：此处的值指类型层的值，不是运行时的值。`Int` 可以用来描述一个值的类型，但不能像 `1` 那样参与运行时的加法或打印。类型层和值层的区分在后面的章节再展开。

## 类型错误

类型不匹配时，就会出现类型错误，它们会在编译期被发现。例如：

```ctm
answer: Int = "Castam" // 类型错误：String 不是 Int
{}: Int             // 类型错误：{} 是 Unit
```
