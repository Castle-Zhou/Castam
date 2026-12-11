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

## total 与失败

`Err(e)` 是一个正常返回的值，不妨碍函数 total。total 函数可以返回 `Result(A, E)`，用 `Ok` 和 `Err` 分别表示成功和失败。

运行时不返回、模式匹配没有分支可处理、或者直接中止，都不等于返回 `Err(e)`。需要 total 保证时，这些情况不能被当成正常结果。

`absurd` 是 total，因为 `Void` 没有输入需要处理。它不需要通过返回一个值来证明终止。
