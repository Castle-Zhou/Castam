# 0x0D Castam 模块与工程化

## 模块

程序小的时候，所有定义放在一个文件里就够了。程序变大之后，一个文件会变得很长，不同的东西混在一起。Castam 用模块来分文件。

一个 `.ctm` 文件就是一个模块。文件名就是模块名：

```ctm
// color.ctm
Color = choice {
  Red,
  Green,
  Blue
}
```

`color.ctm` 就是模块 `color`，对于放在子目录里的文件，模块名是相对搜索根的路径。例如 `src/util/color.ctm` 就是模块 `"src/util/color"`。

## 导出

模块里的顶层定义默认是私有的，只有用 `export` 或 `export impl` 显式导出，才能在模块外访问：

```ctm
// color.ctm
Color = choice {
  Red,
  Green,
  Blue
}

impl Eq(Color) = {
  eq =
    (@Red, @Red) => True
    <| (@Green, @Green) => True
    <| (@Blue, @Blue) => True
    <| _ => False
}

describe: Color -> String
describe = @Red => "Red" <| @Green => "Green" <| @Blue => "Blue"

impl Show(Color) = {
  show = describe
}

export impl { Eq(Color), Show(Color) }
export { Color, describe }
```

`export` 用于导出类型、值等顶层定义，使其在模块外可见。`export impl` 用于导出类型对接口的实现，使其在模块外可见。二者必须放在模块的最后，即它们的后面不能再有其他顶层定义。它们之间的顺序不限。

导出函数时，它的 `total` 属性随函数类型一起导出，不需要单独的导出项。这与 `affine` 等多重性的属性类似。调用方可以直接使用这个终止保证。

`export` 后可以跟任意表达式，特别地，在 `export` 后跟组合时，可以不写键只写值。还可以在 `export` 后跟函数等。

当 `export` 导出类型时，不需要导出它的构造子。因为 `choice` 是结构类型，构造子一直都在，只是因为构造子的期望类型被导出了，所以导入者可以使用构造子来构造该类型。但类型的实现不会自动导出，需要使用 `export impl` 显式导出。

`export impl` 后可以跟集合表达式，类似于 `choice` 后跟的集合，表示导出多个类型对接口的实现。当有多个 `export impl` 时，会导出集合的并集。

泛型实现的导出需要在 `export impl` 中把类型及约束写全：

```ctm
// src/util/box.ctm
Box = (A: Type) => choice { Boxed(A) }

impl <A: Type | Eq(A)> Eq(Box(A)) = {
  eq = (@Boxed(x), @Boxed(y)) => eq(x, y)
}

export { Box }
export impl { <A: Type | Eq(A)> Eq(Box(A)) }
```

> 提示：`export`、`export impl` 和 `import impl` 用于模块边界，不能放在组合中。构造子的可见性跟随所属的 `choice`，无论它在顶层还是组合中定义，引入这个 `choice` 时，构造子也会一起引入。

## 导入

用 `import` 来导入一个模块。`import` 很像一个函数：

```ctm
color = import("src/util/color")
// color = { Color = choice { Red, Green, Blue }, describe = Color -> String }
```

注意此时 `Red` 等构造子直接可用，而不需要通过 `color.Color` 来访问。

可以用模式绑定来解构模块，语法与正常的模式绑定没有差别：

```ctm
@{ Color } = import("src/util/color")
// Color = choice { Red, Green, Blue }
// describe 无法访问
```

```ctm
color @ { Color } = import("src/util/color")
// Color = choice { Red, Green, Blue }
// color = { Color = choice { Red, Green, Blue }, describe = Color -> String }
```

```ctm
@ = import("src/util/color")
// Color = choice { Red, Green, Blue }
// describe = Color -> String
```

顶层还可以直接写裸 `import("...")`，它是顶层 `@ = import("...")` 的语法糖，会把模块导出的名字全部引入当前作用域：

```ctm
import("src/util/color")
// 等价于顶层写 @ = import("src/util/color")
// Color = choice { Red, Green, Blue }
// describe = Color -> String
```

裸 `import("...")` 只能作为顶层模块项使用，不能写在表达式、组合、函数体、`let` 或 `where` 等位置；需要局部导入时仍写 `import("...")` 表达式。

作为表达式的 `import("...")` 可以放在表达式位置：

```ctm
describe = import("src/util/color").describe
```

`let ... in` 或 `where` 也可以局部导入模块。

`import` 无法导入实现，要导入实现，需要使用双关键字 `import impl`。`import impl` 的语法与 `import` 不同，它并不像一个函数：

```ctm
@ = import("src/util/color")
import impl "src/util/color"

// 此时可以使用 Color 实现的 eq 和 show
```

`import impl` 只把实现加进当前模块的实例表。如果 `import impl` 中涉及到独特类型身份的类型，需要先 `import` 进来。`import impl` 只能放在顶层。

模块路径统一采用 `库:路径` 语法：

```text
module-spec ::= rel-path | lib-name ":" rel-path
lib-name    ::= [A-Za-z0-9_-]+
rel-path    ::= segment ("/" segment)*
```

- 省略前缀的 `<rel-path>`（如 `"src/util/color"`）只在当前库的 `root` 下查找，不会越界搜到第三方库或全局库。
- `<lib>:<rel-path>` 引用显式命名的库（如 `"std:map"`、`"json:src/parse"`）；写当前库自身 `project.ctm` 的 `name`（如 `"my-app:src/util/color"`）与无前缀路径 `"src/util/color"` 在缓存、循环检测和实例去重上完全等价。
- 路径非空且最多含一个 `:`；禁止以 `/` 开头、禁止 `\`、禁止空段、`.`、`..`，末段不能以 `.d` 或 `.ffi` 结尾，且不能逃逸出项目根目录。

## 重导出

重导出是指在一个模块中导入另一个模块的定义，然后再通过 `export` 或 `export impl` 导出，使其在模块外可见。例如：

```ctm
// src/util/index.ctm
import impl "src/util/color"
import impl "src/util/box"

export impl "src/util/color"
export impl "src/util/box"
export {
  @ = import("src/util/color"),
  @ = import("src/util/box")
}
```

注意 `export impl` 跟字符串时表示导出整个模块的实现，此时该模块的实现必须先被导入。

实例不会自动穿过模块。假设 `palette` 导入了 `color` 的值和实例，`main` 只导入了 `palette`。`main` 不会自动拿到 `Eq(Color)`。`palette` 要写 `export impl "color"`，或者显式列出 `Eq(Color)`，`main` 才能用。

两个模块给同一个类型各写一份 `Eq(Color)` 并导出时不会报错。但如果某个模块同时 `import impl` 它们就会产生冲突，编译器会报错。

菱形导入时不会重复报错，因为同一来源的实现只算一份。`main` 导入 `a` 和 `b`，`a`、`b` 都 `export impl "color"`，`main` 的实例表里 `Eq(Color)` 还是只有一份。

模块之间的 `import` 和 `import impl` 形成一张图。图里不能有环，编译器会拒绝循环 `import`，并列出环上的模块。

## total 与公开接口

能由编译器确认 total 的函数，即使签名不写 `total`，导出时也会带上这个属性。显式标注的作用是把正常返回的保证作为公开承诺，并强制实现一直满足它：

```ctm
totalPlus: total ((Nat, Nat) -> Nat)
totalPlus <- (@Z, b) => b <| (@S(a), b) => S(totalPlus(a, b))
```

局部辅助函数和明显的结构递归通常可以省略标注。公共 API 如果希望调用者稳定地依赖 total 保证，可以显式写出。只在运行时使用、允许不终止的函数则保持普通函数类型。

高阶函数如果需要 total 的参数，也要写在参数类型上：

```ctm
applyTotal: <A: Type, B: Type>(total (A -> B), A) -> B
applyTotal = <A, B>(f, x) => f(x)
```

`applyTotal` 自身没有递归，传入的 `f` 又是 total，所以编译器也能确认它 total。

显式标注还能让破坏 total 的修改更早暴露。写了 `total` 时，实现失去终止保证会直接在这个定义处报错。没有标注时，编译器保留能够推断出的属性。推断失败只表示函数退为普通函数，下游在需要 total 的位置才会看到错误。

## 标准库

标准库分核心和可选模块两部分。

核心部分自动导入。`Int`、`String`、`List`、`Maybe`、`Eq`、`Show`、`True`、`False` 这些直接可用，`Eq(Int)`、`Eq(String)` 等实现也已经在实例表里。核心的名字也绑定在 `std` 上，想限定访问时写 `std.mapList`、`std.Bool`。

其余的模块通过 `std:<name>` 按需引入（包括集合容器、格式化、基础类型专属操作与 zipper）：

```ctm
M = import("std:map")
import impl "std:map"
```

`import("std:map")` 返回模块导出的组合。`M.Map` 是类型，`M.insert` 是函数。也可以只接需要的名字：

```ctm
@{ Map, insert } = import("std:map")
```

`import impl` 把模块的实现加进当前模块的实例表。和普通模块一样，实现不会自动跟着 `import` 走。实现挂在独特类型上时，要先引入模块，再 `import impl`。

`std:` 前缀只留给内置标准库（`"std:prelude"` 保留报错）。任何项目 `lib` 或全局 `~/.castam/lib/std` 都不能覆盖或遮蔽 `std:`；旧的 `"std/..."` 不再视为标准库路径。

## 声明文件

`.d.ctm` 是 Castam 的声明文件，承担类似 TypeScript `.d.ts` 的职责，只描述类型、接口和签名，不包含运行时实现。它有两种用法：与同名 `.ctm` 配对的声明覆盖层，以及只有声明文件的独立类型声明模块。编辑器还会把核心与内建神谕汇总成只读虚拟文档 `builtins.d.ctm` 用于跳转和 hover。

`oracle` 只是写在 `=` 右侧的实现来源标记（`Name: Type = oracle` 或分离签名 `Name = oracle`），可以写在普通 `.ctm` 模块，也可以写在 `.d.ctm` 声明文件。`oracle` 声明的名字必须是普通标识符，不能带点。

### 配对声明覆盖层

同名的 `shape.d.ctm` 与 `shape.ctm` 属于同一个模块 `shape`。声明文件中的类型定义、接口、神谕声明和环境签名对 `shape.ctm` 可见，默认不导出，模块导出仍由 `shape.ctm` 的 `export` 与 `export impl` 决定：

```ctm
// shape.d.ctm
Shape = choice { Circle(Int), Rect(Int, Int) }

ShapeShow = interface (A: Type) => { show: A -> String }

area: Shape -> Int
```

```ctm
// shape.ctm
area = @Circle(r) => r * r <| @Rect(w, h) => w * h

impl ShapeShow(Shape) = {
  show = @Circle(r) => "circle" <| @Rect(w, h) => "rect"
}

export { Shape, ShapeShow, area }
export impl { ShapeShow(Shape) }
```

声明文件里的无体环境签名 `area: (Shape) -> Int` 是 `.ctm` 对应实现必须满足的签名。实现时只写 `area = ...` 或递归定义 `area <- ...`，不要再重复类型标注。缺少实现会报 `:missing-definition`，重复标注会报 `:duplicate-definition`，诊断位置和路径指向 `.d.ctm` 中对应的声明。

声明文件里的静态 `import` 与 `.ctm` 的 `import` 一起参与模块依赖图和环检测。修改 `.d.ctm` 内容会使该模块和依赖它的模块缓存失效。

### 允许与禁止的内容

`.d.ctm` 允许包含文档注释和普通注释、`Name: Type = oracle` 神谕声明（或同文件前置 `Name: Type` 配对的 `Name = oracle`）、无体环境签名 `name: Type`、类型定义（`choice`、`newtype`、组合类型、类型别名、类型族和 `interface`）以及仅包含类型定义的顶层 `mutual { ... }` 块；独立声明模块还允许 `import`、`export` 与 `export impl`。配对覆盖层中可以写 `import` 引用其他模块导出的类型和接口，但不能写 `export` 或 `export impl`。

`.d.ctm` 不允许普通顶层值定义 `name = expression`（`name = oracle` 与前置签名配对除外）、递归值定义 `name <- expression`、`impl` 实例块（包括 `mutual` 块内的运行时定义与 `impl`）、运行时函数体、lambda 值或模式匹配实现。类型级定义可以有类型体，例如 `Color = choice { Red, Green }` 和 `TypeFun <- (A: Type) => choice { Box(A) }`。非法声明统一报 `:invalid-declaration`，span 指向对应顶层项。

### 独立类型声明模块

只有 `types.d.ctm` 而没有 `types.ctm` 时，模块 `types` 是独立声明模块。它可以被其他模块 `import` 来解析类型、构造子和接口，不产生运行时初始化代码，例如：

```ctm
// types.d.ctm
Color = choice { Red, Blue }
export { Color }
```

独立声明模块可以导出类型定义、类型别名、类型族和接口，不能导出没有运行时提供者的普通值或函数签名。导出环境签名等未实现运行时值时会报 `:unbacked-declaration`。只声明但未导出的运行时签名不提供运行时值，也无法被导入方使用。

需要外部运行时实现的值使用 `.ffi.ctm` 绑定。模块的 `.ctm` 或 `.d.ctm` 含有 `oracle` 声明时就需要同名 `.ffi.ctm`，绑定清单校验模块内所有 `oracle` 声明，绑定条目使用 `Name = oracle { ... }`。只含类型和普通环境签名的 `.d.ctm` 不需要 `.ffi.ctm`。`.ffi.ctm` 不再强制要求存在 `.d.ctm`，只要同名 `.ctm` 中有对应的 `oracle` 声明即可。只有 `oracle` 声明而没有 `.ctm` 实现的独立声明模块会报 `:missing-module-implementation`。

### 工具链支持

`castam check` 和 `castam fmt` 支持 `.d.ctm` 文件，`castam fmt` 会按统一的 80 列 Castam 规则格式化声明文件。直接对 `.d.ctm` 运行 `castam check` 时会收集配对 `.ctm` 与声明文件的双文件诊断，`castam run` 则要求声明文件存在可运行的 `.ctm` 实现。

LSP 打开 `.d.ctm` 时会结合配对 `.ctm` 分析，诊断按实际文件归属发布，hover、跳转、引用和重命名可以在声明与实现之间联动。修改声明文件会刷新受影响的打开文档。内建的只读声明文档则使用虚拟路径 `builtins.d.ctm`，打开时不发布诊断，hover 与跳转从内建声明条目构造。

### 错误码

- `:invalid-declaration`：声明文件含有不允许的运行时定义或实现块
- `:missing-definition`：配对 `.ctm` 缺少声明文件中环境签名的实现
- `:duplicate-definition`：声明签名与 `.ctm` 重复标注或重名
- `:unbacked-declaration`：独立声明模块导出了没有运行时提供者的普通值或函数
- `:missing-ffi-binding`：模块含有 `oracle` 声明但缺少 `.ffi.ctm`
- `:missing-module-implementation`：`.ffi.ctm` 或需要实现的声明缺少同名 `.ctm`

## 项目清单

当一个项目的文件多了以后，需要告诉编译器项目的根在哪里。项目根放一个 `project.ctm` 文件：

```ctm
// project.ctm
export {
  name = "coins",
  root = ".",
  lib = [{ name = "json", path = "vendor/json" }],
  main = "src/main.ctm",
  entry = "main"
}
```

其中，`name` 定义了项目的名称。`root` 定义了项目的根目录，是无前缀 `import` / `import impl` 的基准路径。`lib` 是静态可类型化的 `List({ name: String, path: String })`，列出当前库可见的命名依赖（每项恰好含 `name` 与 `path`；`name` 不能为 `"std"`、不能与当前项目 `name` 重名且列表内唯一；`path` 禁止绝对路径与 `..` 逃逸当前库根目录）。`main` 定义了主文件。`entry` 定义了程序的入口函数。

所有键都可以省略。`name` 默认是清单所在的目录名。`root` 默认是清单所在的目录。`lib` 默认是空列表。`main` 和 `entry` 没有默认值。`main` 省略时，`castam run` 必须显式给入口文件。`entry` 省略时，入口文件的 `export` 值本身就是入口函数。

清单也是程序，会以脚本的形式运行。它自己的 `import` 和 `import impl` 只按清单所在目录和全局 `lib` 解析，不能用它自己还没求值出的 `root` 和 `lib`。清单里的神谕调用会真的执行，构建结果可能依赖运行环境。清单的 `export` 和 `export impl` 不会进入项目的模块系统，其它模块无法 `import` 及 `import impl` 清单导出的内容。

全局 `lib` 默认是 `~/.castam/lib`，可以用环境变量 `CASTAM_LIB` 换成别的目录或一组目录，分隔符和系统 `PATH` 一样。每库依赖严格私有隔离：

- 无前缀 `<rel-path>` 只查当前库的 `root`；
- `std:<rel-path>` 只查内置标准库 `stdlib/`，不可被任何项目或全局库遮蔽；
- `<lib>:<rel-path>` 先匹配当前库自身 `name`（自引用），再查当前库自己的 `lib` 表，最后回退到全局库 `<global-root>/<lib>/`；主项目不可见子库私有的 `lib`。
- 内部规范模块 ID 对本地嵌套库采用相对于根项目目录的路径（如 `"vendor/bar:src/x"`），对全局库固定为 `"<lib>:<rel-path>"`，不泄漏本机绝对路径，避免子库同名私有依赖碰撞。

## 入口

清单中 `main` 指向入口文件，而 `entry` 决定调用入口文件的哪个函数。

如果 `entry` 有值，则入口文件必须 `export` 一个组合，`entry` 值对应了组合中的某个键名：

```ctm
// src/main.ctm
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = w0 =>
  let @{ world, io, args } = os.start(w0) in
  do (io, world) {
    let! _ = os.print("Hello, Castam!", io) in
    os.exit(world, io)
  }

export { main }
```

```ctm
// project.ctm
export {
  root = ".",
  main = "src/main.ctm",
  entry = "main"
}
```

如果 `entry` 省略，入口文件的 `export` 值本身就应是入口函数。把上面的 `export { main }` 换成 `export main`，再删掉 `project.ctm` 里的 `entry`，效果一样。

入口函数支持两种类型之一：零参数函数 `() -> ...`（不限制返回类型），或者 `affine OSWorld(Ready) -> affine OSWorld(Done)`。后一种情况下运行时把 `affine OSWorld(Ready)` 令牌交给它，执行返回的 `affine OSWorld(Done)` 链；前一种情况下入口直接以无参调用执行，不要求返回 `OSWorld(Done)`。

`World(M)(s)` 和 `IO` 是原语。`OSState`、`OSWorld` 和 `os` 组合值由核心 prelude 提供，`os` 提供进程控制、标准流、文件和系统查询字段。`Ready` / `Running` / `Done` 是 `OSState` 的三个状态。

`os.start` 是唯一发放根 `IO` 的地方：

```ctm
start: affine OSWorld(Ready) -> {
  world: affine OSWorld(Running),
  io: affine IO,
  args: List(String)
}
```

`os.print`、`os.readLine`、`os.randomInt` 是 prelude 组合值 `os` 的字段（`os.print` 类型为 `(String, affine IO) -> { result: Unit, io: affine IO }`）。`os.exit` 以退出码 0 结束，`os.exitWithCode(world, code, io)` 允许显式指定退出码（范围 `0–255`），`os.exitFailure(world, code, io)` 以非零失败码结束（`1–255`，收到 0 或超范围码报 `:invalid-argument` 运行时错误）。`os.exit` 消费 `affine IO` 与 `OSWorld` 令牌并终止进程，不能再执行需要 `IO` 的操作。

业务状态机（如 `ATMWorld`）是独立的令牌族，不能直接接 `OSWorld`。入口只负责 OS 层。要把业务状态机接到入口，需要运行时提供显式的桥接操作，或者把业务状态机作为独立程序入口。

`entry` 写的名字在入口文件的 `export` 组合里找不到，或者入口值既不是零参数函数也不是 `affine OSWorld(Ready) -> affine OSWorld(Done)`，都会在检查或运行准备时报错。

`main` 省略时，`castam run` 必须显式给入口文件。`entry` 仍然按上面的规则生效。命令行显式给了文件时，以命令行为准，`main` 被覆盖，`entry` 仍然生效。

单文件可以直接作为位置参数运行或检查：

```text
castam run path/to/main.ctm [--entry NAME] [-- ARGS...]
castam check path/to/main.ctm
```

单文件不在当前项目清单上下文中时，文件所在目录作为模块搜索根，文件名（去掉 `.ctm`）作为模块名。当前目录有 `project.ctm` 且文件位于该项目内时，沿用清单的 `root`、`lib` 与 `entry`，命令行文件覆盖清单的 `main`。

## 格式化

`castam fmt` 用于格式化 `.ctm` 文件：

```text
castam fmt [--check] <file.ctm | directory>...
```

默认原地写回文件；`--check` 只检查，不修改文件，遇到未格式化的文件时以非零状态退出。目录参数会递归处理其中的 `.ctm` 与 `.d.ctm` 文件，跳过 `.ffi.ctm` 文件和隐藏目录。

格式化的基本规则：

- 使用 2 空格缩进、LF 换行，去掉行尾空白，文件末尾保留一个换行，按 80 列折行
- 中缀表达式超宽时优先在运算符（`+`、`*`、`&&`、`|>` 等）前折行，续行相对表达式起点缩进 2 格；同一优先级的运算符链一起折行。操作数内的 `()`、`[]`、`{}` 只有在自身仍放不下时才展开
- 顶层声明之间空一行，签名和紧随其后的同名定义相邻
- 分支链整体能放进一行时保持单行；否则第一个分支也换到声明行的下一行，分支链整体缩进 2 格，`<|` 对齐，分支体换行后相对分支行再缩进 2 格
- 非空 `impl` 块始终多行展开，空 `impl {}` 保持单行
- `choice` 有 3 个及以上构造子时始终多行展开，1–2 个构造子在 80 列内保持单行
- `export { ... }` 中只有简写导出名时可在 80 列内保持单行，包含 `key = value` 字段绑定时始终多行展开
- 多行 `export { ... }` 与紧随其后的 `export impl` 之间空一行。单行 `export { ... }` 与 `export impl` 紧邻不空行
- 前导注释块与后续声明在源码中隔有空行时保留该空行
- 隐式参数包裹分支 lambda（`<A: Type>( ... )`）保持该写法，不转换为 `<A: Type>() => (...)`。带显式 `()` 与 `=>` 的零参 lambda 保持原样
- 单参数匿名函数类型省略参数括号（如 `Int -> Int`、`affine IO -> affine IO`），带名字参数和多参数保留括号
- 单参数 lambda 在无隐式参数头、无结果类型标注且参数是无标注的普通变量、`_`、构造子模式或记录模式时省略括号（`x => x`、`_ => False`、`@Some(x) => x`、`@{ x, y } => x`）。带类型标注、命名模式或多参数时保留括号（`(x: Int) => ...`、`(whole @ { x, y }) => ...`、`(a, b) => ...`）
- `|>` 右侧是单分支 lambda 且整体能放进一行时保持 `x |> (@Pat => ...)`。右侧是多分支链或整体超宽时拆成多行括号块
- `match (x) { ... }` 与 `else! { ... }` 的分支块固定多行展开，分支之间以逗号分隔
- lambda 体或 `if` 分支是 `[...]`、`{...}`、`choice { ... }` 等块状字面量时，开分隔符或块头跟随 `=>` / `then` / `else` 同行，内容换行缩进。短的 `if ... then ... else ...` 保持单行。`if` 整体放不进一行而折行时，所有分支一起折行，多行 `if` 的 `else` 紧跟在 `}` 后（`} else {`）
- `let ... in`、`let! ... in`、`if`、组合、列表、`choice`、`interface` 等按固定结构换行和缩进
- `do (tokens) { ... }` 固定多行展开，块内绑定保留 `in`
- 保留行注释、块注释和文档注释

遇到词法或语法错误时，`castam fmt` 报告诊断并保持该文件不变，不做部分格式化。

## 命令行与项目清单

`castam` 当前提供六个子命令：`castam run`（运行文件或项目）、`castam check`（只做静态检查）、`castam test`（发现并运行 `*.test.ctm` 单元测试，支持 `--filter` 按测试路径子串过滤）、`castam repl`（交互式检查和求值，支持 `:type`、`:load`、`:reload`、`:run`、`:with-world`、`:reset`、`:paste`、`:quit` 等命令，并按项目搜索根解析 `import`）、`castam fmt`（源码格式化，支持 `--check`）和 `castam lsp`（LSP 服务）。`castam` 目前没有 `build`、`publish`、`upgrade` 子命令；包拉取、发布、版本升级命令以及工具链安装布局尚未实现。REPL 行编辑支持左右键在当前行移动光标、上下键切换历史输入或跳转多行输入；多行输入时上下键在输入行之间移动，行内支持 Backspace、Delete、Home 与 End 等基础编辑键。Enter 提交当前输入，源码尚不完整时会自动续行；Shift+Enter 或 Ctrl-J 强制插入换行而不提交，适合提前输入跨行分支（部分终端可能无法区分 Shift+Enter 与 Enter，可使用 Ctrl-J 或在终端设置中把 Shift+Enter 映射为发送 ESC Enter）。

`project.ctm` 当前是项目清单文件（本身是导出一个组合值的 `.ctm` 模块），上面例子使用的字段为 `root`、`main` 和可选的 `entry`：`root` 指定源码搜索根，`main` 指定入口模块相对路径，`entry` 指定入口导出名。`castam run`、`castam check` 在项目根目录下可读取 `project.ctm`，也可以用 `check-project` / `run-project` 指定目录和模块。清单不要求 `.d.ctm` 或包发布元数据字段。

编译器内部已经实现了公开接口兼容性比较（比较编译器产出的接口而非源码文本）：比较导出名、签名、total 属性、choice 构造子变化及接口方法的调用者/实现者影响。函数体改变而导出类型、构造子和 total 属性不变，不影响调用方。该比较能力有测试覆盖，但还没有接成 `publish`/`upgrade` 这样的命令行发布子命令。

total 属性的变化需要特别注意：

| 变化             | 对调用方的影响                    |
| ---------------- | --------------------------------- |
| total → 普通函数 | 依赖 total 保证的下游代码可能失效 |
| 普通函数 → total | 向后兼容的能力增强                |
| total 属性不变   | 不影响这部分接口                  |

显式标注的增删本身不一定改变接口。如果删去标注后编译器仍能推断 total，导出属性就不变。如果推断失败，调用方看到的就是 total 到普通函数的变化。

接口兼容性报告区分调用者与实现者两侧影响。按语义化版本解释接口差异时，丢失 total 通常属于破坏性变化，增加 total 则是对调用方兼容的能力增强。这样，普通运行时测试没有覆盖到的接口变化也能被结构化比较发现。

### 调用者与实现者

接口变化要分别考虑调用者和实现者。例如，给接口方法增加 total 要求：

```ctm
Normalize = interface (A: Type) => { normalize: total (A -> A) }
```

对调用者来说，可用的保证增强了。对实现者来说，原本只满足普通函数签名的实现可能不再合法。一个包如果允许下游提供实现，这种变化仍然会破坏下游代码，因此整个包应按破坏性变化处理。

反过来，删除接口的 total 要求会让实现更容易提供，但依赖这个保证的调用者可能失效。判断兼容性时，不能只看代码是否更容易写，还要看变化发生在接口的哪一侧。

## 注释

Castam 支持四种注释。`// ...` 是单行注释，从 `//` 一直到行末。`/* ... */` 是普通多行注释，可以跨行但不嵌套，遇到第一个 `*/` 结束，未闭合会报词法错误。`/** ... */` 是声明文档注释，用来记录紧随其后的声明。`/*! ... */` 是模块文档注释，放在文件顶部，用来描述整个模块。

### 附着与书写规则

`/*! ... */` 必须位于文件最开头，出现在任何顶层声明之前。其他模块在 `import` 路径或模块别名上悬停时，LSP 会展示这份模块文档。

`/** ... */` 紧贴着目标声明书写，与声明之间不留空行。它可以附着在顶层声明（包括签名、绑定、`oracle`、`export`、`impl` 以及 `mutual` 块内的成员）、`interface` 成员签名、`choice` 构造子和组合类型的字段上。签名与定义分开写时，文档注释放在签名上方。

简短说明可以写成单行 `/** 空列表 */`。多行文档注释习惯每行对齐一个前导 `*`，解析时会剥掉前导 `*` 及其后的单个空格，其余缩进保持不变，以便正文里继续使用 Markdown 列表和代码块。

### 参数说明与匿名参数

`@param` 用来说明函数或构造子的参数。Castam 不区分类型参数和值参数，隐式参数和显式参数统一用 `@param`，并且按签名中所有参数从左到右展平的顺序从 `0` 开始编号，柯里化箭头连接的多组参数也依次顺延。

具名参数可以直接写参数名，也可以写下标。匿名参数由于签名里没有名字，通过 `0-based` 数字下标指定位置，还可以用 `0(name)` 的形式在文档里为它补充显示名。调用该函数时，LSP 会在参数提示（`signatureHelp`）和悬停卡片里直接展示这个名字以及当前参数的说明。

```ctm
/**
 * 将函数应用到列表的每个元素
 * @param A 源列表元素类型
 * @param B 目标列表元素类型
 * @param 2(xs) 输入列表
 * @param 3(f) 映射函数
 * @returns 映射后的新列表
 */
map: <A: Type, B: Type>(List(A), A -> B) -> List(B)
```

签名里如果不打算逐个说明隐式参数，也可以跳过它们，直接写 `@param 2(xs)` 和 `@param 3(f)`。下标始终包含前面的隐式参数，因此不会因为省略隐式参数说明而错位。

`choice` 构造子的载荷同样支持文档注释和 `@param`。写好之后，无论在构造值还是在模式匹配时，LSP 都能提示每个位置代表什么。

```ctm
List <- (A: Type) => choice {
  /** 空列表 */
  Nil,
  /**
   * 非空列表节点
   * @param 0(car) 首元素
   * @param 1(cdr) 剩余子列表
   */
  Cons(A, List(A))
}
```

### 标签与元信息

Castam 的类型系统已经静态表达了参数类型、返回值类型、可见性、资源线性度与 `total`，文档注释不再引入 `@type`、`@public`、`@throws` 这类冗余标签。正文支持 Markdown，标签区域支持以下结构化标签。

| 标签           | 用途                                                                          |
| -------------- | ----------------------------------------------------------------------------- |
| `@description` | 展开多句或跨段详细说明，多行时标签独占一行                                    |
| `@param`       | 说明参数，格式为 `@param name 说明`、`@param 0 说明` 或 `@param 0(name) 说明` |
| `@returns`     | 说明返回值含义                                                                |
| `@example`     | 给出使用示例，LSP 中按 `ctm` 代码块渲染                                       |
| `@file`        | 模块头中简述文件职责                                                          |
| `@module`      | 模块头中标明模块路径                                                          |
| `@author`      | 模块头中标明作者                                                              |
| `@since`       | 标明引入的版本号                                                              |
| `@deprecated`  | 标明已废弃并说明替代方案，LSP 会对补全项和调用处给出废弃提示                  |
| `@see`         | 指向相关符号或模块                                                            |
| `@note`        | 补充背景说明                                                                  |
| `@warning`     | 提醒易错点或运行时风险，例如非 `total` 函数可能发散                           |
| `@todo`        | 记录待完善事项                                                                |
| `@requires`    | 说明未编码进类型的调用前置条件，例如输入列表需已升序排列                      |
| `@time-complexity`  | 标明时间复杂度                                                                |
| `@space-complexity` | 标明空间复杂度                                                                |

下面是一份同时包含模块文档与声明文档的完整示例。

```ctm
/*!
 * @file 有序数组查找工具
 * @description
 * 提供面向已排序数组的二分查找操作。
 * 所有查找函数均为纯函数，不修改输入数组。
 * @module std:search
 * @author Castam Team
 */

/**
 * 返回有序数组中第一个不小于目标值的元素下标
 * @description
 * 如果数组中所有元素都小于目标值，返回 `None`。
 * @param 1(arr) 输入数组
 * @param 2(target) 查找目标值
 * @returns 第一个满足条件的元素下标
 * @requires `arr` 按升序排列
 * @time-complexity O(log n)
 * @space-complexity O(1)
 * @example
 * lowerBound([1, 3, 5] as Array(3, Int), 3) // => Some(1)
 */
lowerBound: <n: Nat>(Array(n, Int), Int) -> Maybe(Fin(n))
```
