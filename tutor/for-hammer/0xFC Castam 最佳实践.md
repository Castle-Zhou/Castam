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

## `let` 与 `where`

按步骤顺序求值的中间结果，或者需要配合 `else` / `else!` 提前返回的解构，用 `let` 写在主干流程里。只服务于当前函数的局部辅助函数（尤其是尾递归累加器 `go`）放到 `where { ... }` 中，让主逻辑保持自顶向下的阅读顺序，也避免把一次性辅助函数散落到模块顶层。

## 用 `newtype` 隔离领域类型

底层同为 `Int` 或 `String` 但业务含义不同的值（例如 `UserId`、`Port`、`PIN`），优先用 `newtype` 区分，避免调用时传反。带内部不变量的容器或领域类型，用 `newtype` 包住内部表示，在模块中只导出类型名和公开操作函数，不导出内部构造细节。

## 纯逻辑与 IO 分离

核心计算、解析、校验和状态转移尽量写成纯函数，把 `os.*` 和句柄读写留在程序边缘（例如 `main` 或很薄的一层适配函数）。不要把 `affine IO` 一路透传进本来不需要 IO 的业务函数里。涉及复杂状态机流转时，把外部操作抽成接口，生产代码接真实 `World` 或 `IO`，测试接纯模型。

## `total`、`erase` 与证明视图

对外公开的纯函数尽量标注 `total`，既向调用者承诺必然终止，也允许它们参与类型层计算和证明。只在编译期用于校验的索引和证明参数标上 `erase`，保证运行时零开销。

需要非结构递归终止证明时，优先用 `proof fn = { decreases = ... }` 和构造子 `proof { ... }` 视图，不要一开始就手写原始 `wfRec`，也不要把证明字段塞进普通业务组合里。

## 数据结构与尾递归

处理可能很长的列表时，用累加器配合 `where` 写尾递归，最后再 `reverse` 一次，利用尾调用优化避免栈溢出，也避免在递归里反复把单个元素拼到列表尾部导致性能退化。需要频繁按索引读取、先进先出队列或双端操作时，直接使用 `std:array`、`std:queue`、`std:deque` 或 `std:finger-tree`，不要所有场景都拿 `List` 硬扛。

## 文档注释

文档注释只补充类型签名和证明没有直接说清的意图、边界条件、前置约束与复杂度，不在注释里重复参数类型、可见性或已经写成 `proof` 的接口律。公开函数和 `choice` 构造子如果使用了匿名参数，尽量通过 `@param 0(name)` 补上可读的名字，让调用方和模式匹配处都能在 LSP 里看到清晰的参数提示。

单行摘要以及只写一句话的 `@param`、`@returns`、`@requires` 等标签末尾不打句号。需要多句话展开说明时，把详细内容放到 `@description` 下并正常使用标点，多行时让 `@description` 独占一行。模块说明统一用文件顶部的 `/*! ... */` 书写，文档正文内需要分隔段落时使用 Markdown 的 `---` 语法。
