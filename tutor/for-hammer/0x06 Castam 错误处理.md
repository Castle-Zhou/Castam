# 0x06 Castam 错误处理

## 单元类型

单元类型 `Unit` 表示没有额外信息的值。它不被用来表示失败。相反，它用来表示成功但没有额外的信息。

在 Castam 中，`Unit` 的唯一值是 `{}`，也就是空组合。

## 空变体

空变体 `Void` 表示没有可能的值。它也不被用来表示失败，而表示这个类型不可能有值。

空变体的定义为 `Void = choice {}`。

```ctm
absurd: <A: Type>(Void) -> A
```

`absurd` 可以从 `Void` 推导出任意类型的值，`absurd` 可以从 `Void` 推出任意类型。因为 `Void` 没有值，所以这个函数不需要处理任何输入。从逻辑上讲，它表示“从假推出一切”。

## Maybe 类型

`Maybe` 类型表示一个可能有值也可能没有值的容器。它通常用来表示预期内的缺席，不提供具体原因。

在 Castam 中，`Maybe` 的定义为：

```ctm
Maybe = (A: Type) => choice { Some(A), None }
```

其中 `None` 表示没有值，`Some` 表示有值。

```ctm
head: <A: Type>(List(A)) -> Maybe(A) =
  <A: Type>(
    (@Nil) => None
    <| (@Cons(car, _)) => Some(car)
  )
```

## Result 类型

`Result` 类型表示一个可能成功也可能失败的操作。与 `Maybe` 不同，`Result` 提供了失败的具体原因。

在 Castam 中，`Result` 的定义为：

```ctm
Result = (A: Type, E: Type) => choice { Err(E), Ok(A) }
```

其中 `Ok` 表示成功，`Err` 表示失败。

```ctm
r: Result(Int, String) = Ok(42)
e: Result(Int, String) = Err("division by zero")
```

`Result` 可以丢弃错误信息转换为 `Maybe`：

```ctm
resultToMaybe: <A: Type, E: Type>(Result(A, E)) -> Maybe(A) =
  <A: Type, E: Type>(
    (@Err(_)) => None
    <| (@Ok(x)) => Some(x)
  )
```

`Maybe` 也可以附上错误信息转换为 `Result`：

```ctm
maybeToResult: <A: Type, E: Type>(Maybe(A), E) -> Result(A, E) =
  <A: Type, E: Type>(
    (@None, err) => Err(err)
    <| (@Some(x), _) => Ok(x)
  )
```

## 失败形式的选择

`Maybe` 和 `Result` 都是正常返回值，用来把预期内的失败交给调用方处理。`Maybe` 不携带原因，适合找不到元素、下标越界、解析失败这类只需要知道“没有”的情况。`Result(A, String)` 携带一段可读的错误消息，适合调用方主要关心成功还是失败、并把消息展示给用户的场景。

需要调用方按失败类别分支处理时，可以用具名的 `choice` 描述错误。比如一个解析操作可以把失败分为 `Empty`、`InvalidFormat` 和 `OutOfRange` 三个分支，调用方直接匹配分支，不靠比较错误字符串来判断。

有些情况不通过返回值表达。调用方违反前置条件，或者运行时无法按约定继续计算时，会触发运行时错误。整数除零就是一个例子：

```ctm
1 / 0  // 运行时错误
```

普通输入不合法不应该设计成运行时错误。解析失败、查找不到目标这类预期内的失败，都应该作为调用方能够处理的失败值返回。

## 运行时错误

运行时错误会中止当前计算，程序不会继续运行。未处理的运行时错误会打印诊断并以退出码 `70` 终止进程，不返回一个值。语言没有捕获机制，也不会自动重启或恢复执行。运行时错误不是 `Err(e)`，不能作为普通返回值传递。

普通函数可以触发运行时错误。`total` 函数不能调用可能在合法输入上触发运行时错误的操作，除非类型或函数的约定已经排除了这种情况。整数除零会报 `:division-by-zero` 运行时错误（`Int` 与各固定宽度整数的 `/`、`%`，以及底层 `divInt`、`modInt` 等整数除/取模原语，其定义级 `total-p` 为 `nil`，`total` 函数无条件直接调用它们会在类型检查时被拒绝；`divFloat` 按 IEEE-754 除零不报错，仍是 `total`）。把整数除法包进 `total` 函数前，必须先用前置条件证明或类型约束排除除数为零的情况。`Float` 的除零遵循 IEEE-754，返回带符号无穷或 NaN，不触发运行时错误。`std:float` 中的 `floor`、`ceil`、`round`（底层为 prelude 的 `floatFloor`、`floatCeil`、`floatRound`）的输入为 `NaN` 或正负无穷时无法给出 `Int` 结果，会报 `:invalid-argument` 运行时错误而不是触发宿主异常。

## total 与失败

`Err(e)` 是一个正常返回的值，不妨碍函数 total。total 函数可以返回 `Result(A, E)`，用 `Ok` 和 `Err` 分别表示成功和失败。返回 `Maybe` 也是一样，`None` 不会破坏 total 保证。

运行时不返回、模式匹配没有分支可处理、或者直接中止，都不等于返回 `Err(e)`。需要 total 保证时，这些情况不能被当成正常结果。

`absurd` 是 total，因为 `Void` 没有输入需要处理。它不需要通过返回一个值来证明终止。
