# 0xFC Castam 最佳实践

## 参数顺序

普通函数把主数据放在第一位，也就是 data-first 风格。所有带 `affine IO` 令牌的函数一律把 `io` 放在最后一个参数位置：

```ctm
os.writer.writeLine(writer, line, io)
os.openRead(path, io)
os.println("hello", io)
channelSend<Int>(tx, 42, io)
```

这样主对象在前、业务参数居中、效果令牌殿后，调用点从左到右读起来很自然。对于没有主对象的生成器或工厂函数，把次数或容量放第一位：

```ctm
replicateList(3, "x")
iterate(5, 0, x => x + 1)
channel<Int>(4, io)
```

## 模块与接口

容器和工具模块内的函数名不带类型后缀，调用侧用短别名限定导入：

```ctm
Str = import("std:string")
M @ { Map } = import("std:map")
S @ { Set } = import("std:set")

S.filter(items, x => x > 0)
M.insert(scores, "alice", 10)
```

需要跨类型编写泛型代码时，优先使用 `interface` 与 `impl`（如 `Eq`、`Ord`、`Show`、`Sized`、`Listable`、`Functor`）。在热路径或不需要多态派发的地方，直接调用具体模块的函数即可。

## 失败形式

Castam 中常见的失败外壳按语义分为三类。预期缺席用 `Maybe(A)`，例如查找、取头和简单解析。可恢复且需要附带错误信息的失败用 `Result(A, E)`，例如文件读写。需要区分正常非错误分支时用具名 `choice`，例如 `ReadLine` 中的 `Eof` 表示流结束而不是错误。

运行时错误只留给不可恢复的前置条件违背，例如除零或非法退出码，不要把普通的用户输入错误设计成运行时错误。

## 管道与 `do` 块

`|>` 是一元函数应用的语法糖，`x |> f` 等价于 `f(x)`，它不对函数的参数顺序提要求。多参函数进入管道时，统一用反引号 section 显式标出槽位：

```ctm
text
  |> Str.lines
  |> `map(_, Str.trim)`
  |> `Str.join(_, ", ")`
```

`do` 块不会隐式补齐参数，所有调用仍然把参数写全。`do` 只负责把返回记录 `{ result, <tokens...> }` 中的 `result` 绑定到 `let!` 左侧，并按字段名自动重绑托管令牌：

```ctm
do (io, world) {
  let! _ = os.println("Hello, Castam!", io) in
  os.exit(world, io)
}
```

如果一个函数只是推进单个状态且没有业务返回值（形如 `T1 -> T2`），直接用普通 `let tok = f(tok) in` 局部遮蔽即可，不需要硬塞进 `do`。

## 状态推进与返回值

推进状态或资源（`IO`、`Reader`、`Writer`、`tx`/`rx`、`Seed` 或自定义状态机）并产出结果的操作，统一返回扁平记录：

```ctm
{ result: A, io: affine IO }
{ result: A, reader: affine Reader, io: affine IO }
```

不要把后续仍要继续使用的令牌塞进 `choice` 载荷里，否则 `do` 无法自动重绑。创建新资源的工厂函数（如 `os.start`、`os.stdin`、`channel`）先用 `let @{ ... }` 解构出句柄，再放进 `do (...)` 中托管。

## 构造子载荷

Castam 没有匿名元组。构造子在 0 到 1 个载荷（`None`、`Some(A)`、`Ok(A)`）或固定递归骨架（`Cons(A, List(A))`、`Node(Tree(A), A, Tree(A))`）时使用位置参数。当存在 2 个及以上业务字段或同类型多字段时，打包成单载荷的具名组合：

```ctm
PrintJob = { name: String, pages: Int }

Command = choice {
  AddNormal(PrintJob),
  AddUrgent(PrintJob),
  PrintNext
}
```

具名组合既能让每个字段的含义一目了然，本身也是一等值，可以直接传参或用 `{ ...job, pages = 10 }` 做展开更新。

## 可选参数与配置

1 到 3 个类型分明的必填参数可以直接平铺。一旦包含可选参数、配置项，或参数超过 3 个且容易传反，把配置收进具名 `Options` 组合，并配套提供 `default*` 基准值：

```ctm
Fmt = import("std:format")

Fmt.formatInt(255, { ...Fmt.defaultInt, base = Fmt.Hex, prefix = True })
```

主数据仍然放第一位，配置组合紧随其后。如果还带 `affine IO`，依然放在最后。

## 控制流与模式匹配

存在一条主路径和若干提前返回时，优先用 `let @Pat = expr else ... in` 或 `let! @Pat = op(...) else! ... in` 把嵌套拍平。只有一条失败分支时用行内 `else! @Err(err) => ...`，有两条及以上失败分支时用 `else! { @Eof => ..., @Failed(err) => ... }` 保持左边缘对齐。

匹配中间表达式（例如 `match (lookup(m, k)) { ... }`），或者函数还有不需要匹配、只想透传的其他参数（例如 `(less, k, v, tree) => match (tree) { ... }`）时，统一使用 `match (...) { ... }`。这样透传参数只需在函数头命名一次，不需要在每条分支里重复抄写，也不用为了多参分支写 `expr |> ( ... <| ... )`。

如果顶层函数本身就是纯分支匹配，所有参数都直接参与模式匹配且没有多余的透传参数（例如 `or3`、`eval`、`collectFailures`），或者在写分支很少的短内联 lambda（例如 `map(xs, @None => 0 <| @Some(n) => n)`），直接用 `<|` 更干净，不需要为了 `match` 凭空多起参数名。
