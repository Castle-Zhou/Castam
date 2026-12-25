# 0x07 Castam 分支与控制流

## Bool 类型

在 Castam 中，`Bool` 是内建的名义 `choice` 类型，构造子为 `True` 和 `False`。`True` 和 `False` 具有全局唯一的构造子身份，因此见到 `True` 或 `False` 时只会匹配到这两个构造子；它们不需要用户用 `newtype choice` 定义。

可以用模式匹配来消去 `Bool`：

```ctm
not: Bool -> Bool =
  (@False) => True
  <| (@True) => False
```

对 `Bool` 类型也有一套逻辑运算符。`&&` 表示逻辑与，`||` 表示逻辑或，`!` 表示逻辑非。`!`、`&&`、`||` 和 `if` 都是 `Bool` 上的语法糖，编译器把它们降为 `Bool` 的 `case`；`if` 只求值选中的分支，`&&` 和 `||` 保持短路。

## if 表达式

`if` 表达式是另一种消去 `Bool` 的方式：

```ctm
not: Bool -> Bool =
  b => if b then False else True
```

当 `if` 与 `then` 间的条件表达式为 `True` 时，整个 `if` 表达式的值为 `then` 分支的值。当表达式为 `False` 时，整个 `if` 表达式的值为 `else` 分支的值。

`if` 表达式可以嵌套使用，从而实现多分支的条件判断：

```ctm
or3: (Bool, Bool, Bool) -> Bool =
  (a, b, c) =>
    if a then
      True
    else if b then
      True
    else
      c
```

有时用函数分支会更简洁：

```ctm
or3: (Bool, Bool, Bool) -> Bool =
  (@False, @False, @False) => False
  <| _ => True
```

`if` 表达式的条件表达式必须是 `Bool` 类型，两个分支必须都存在，且为相同类型，否则会导致类型错误：

```ctm
if 1 then 0 else 1      // 错误：1 不是 Bool
if True then 0          // 错误：缺少 else
if True then 0 else "x" // 错误：两个分支类型不同
```

## 比较

`Bool` 最常见的来源是比较运算：

```ctm
1 == 1  // True
1 == 2  // False
1 != 2  // True
1 < 2   // True
2 > 1   // True
1 <= 1  // True
2 >= 3  // False
```

比较的两个操作数必须是同一类型，结果是 Bool。

可以用 `if` 表达式来实现一个安全的整数相除函数：

```ctm
safeDiv: (Int, Int) -> Result(Int, String) =
  (x, y) =>
    if y == 0 then
      Err("division by zero")
    else
      Ok(x / y)

safeDiv(4, 2)  // Ok(2)
safeDiv(4, 0)  // Err("division by zero")
```
