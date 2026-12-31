# Castam

> 有的时候，复杂才是简单，简单反而是复杂。有限制才有自由，真正的自由处处受限。

Castam 是一门静态类型的函数式编程语言。语言提供依赖类型与索引族、等式证明、`total` 终止性检查，以及 `linear` / `affine` / `erase` 多重性。外部世界通过神谕（oracle）类型与带状态索引的 `World(M)(s)` 令牌访问，并发使用 actor 与 channel。

本仓库包含参考实现（Common Lisp / SBCL）、标准库、示例、一致性测试与中文教程。

## 构建与测试

需要 SBCL 与 ASDF。

```bash
./impl/cl/build.sh
```

生成 `impl/cl/dist/castam`。实现测试需要 FiveAM，分为单元测试（`castam/unit-tests`）与集成/标准库/一致性测试（`castam/integration-tests`），全量入口为 `castam/tests`：

```bash
cd impl/cl
# 本地快速验证（仅单元测试）
sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "castam.asd"))' \
  --eval '(asdf:test-system :castam/unit-tests)'

# 仅集成、标准库与一致性测试
sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "castam.asd"))' \
  --eval '(asdf:test-system :castam/integration-tests)'

# 全量测试（单元测试 + 集成/标准库/一致性测试）
sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "castam.asd"))' \
  --eval '(asdf:test-system :castam/tests)'
```

测试由 FiveAM 单元测试与 `tests/conformance/` 下的一致性测试组成：`accept/` 检查应通过的输入，`reject/` 检查应报出的诊断，`eval/` 检查求值结果与退出码。检查项目或单文件使用 `castam check <path>`。

## 运行

```bash
$ ./impl/cl/dist/castam run examples/hello
Hello, Castam!
$ ./impl/cl/dist/castam run examples/dijkstra.ctm
0:0, 1:3, 2:1, 3:8, 4:10
$ ./impl/cl/dist/castam run examples/word-count -- the quick brown fox the
brown: 1
fox: 1
quick: 1
the: 2
$ ./impl/cl/dist/castam test examples/tests
$ ./impl/cl/dist/castam repl
```

项目由根目录的 `project.ctm` 描述（`name`、`root`、`lib`、`main`、`entry`）。项目入口函数的类型为 `affine OSWorld(Ready) -> affine OSWorld(Done)`，见 `examples/hello/src/main.ctm`。单文件程序可以直接运行，默认以顶层 `main` 为入口，也可以用 `--entry` 指定入口名。

## 命令行

| 命令                                                                                | 说明                                                                    |
| ----------------------------------------------------------------------------------- | ----------------------------------------------------------------------- |
| `castam run [project-root \| file.ctm] [--module NAME] [--entry NAME] [-- ARGS...]` | 运行项目或单文件；`--` 后的参数传给程序                                 |
| `castam check [project-root \| file.ctm] [--module NAME]`                           | 对项目或文件做静态检查，通过时输出 `ok`                                 |
| `castam test [project-root \| file.test.ctm] [--filter SUBSTRING]`                  | 发现并运行 `*.test.ctm` 单元测试；`--filter` 按测试路径子串过滤         |
| `castam repl [project-root] [--module NAME]`                                        | 启动交互式 REPL，`:help` 查看可用命令                                   |
| `castam fmt [--check] <file.ctm \| directory>...`                                   | 格式化 `.ctm` 源码；`--check` 只检查不修改                              |
| `castam lsp [--stdio]`                                                              | 在标准输入输出上启动 LSP 服务器；`--stdio` 为兼容标准编辑器客户端可接受 |

`castam lsp` 提供诊断、补全、悬停、定义跳转、引用查找、重命名、签名帮助、语义高亮、文档符号、inlay hints、code actions 与格式化。

## 编辑器支持

- VS Code：扩展位于 `editors/vscode/`。在目录中执行 `npm install && npm run package`，再执行 `code --install-extension castam-0.1.1.vsix` 安装。通过设置 `castam.server.path` 指定 `castam` 可执行文件（默认从 `PATH` 查找 `castam`）。
- Neovim：配置 `cmd = { "castam", "lsp" }` 与 `filetypes = { "ctm" }` 后即可使用 LSP；语法文件可按需放在 Neovim 配置目录。

## 语言概览

```ctm
Shape = choice { Circle(Float), Rectangle(Float, Float) }

area: Shape -> Float
area = (@Circle(r)) => 3.14 * r * r
  <| (@Rectangle(w, h)) => w * h

main: () -> Float = () => area(Rectangle(3.0, 4.0))
```

保存为 `shape.ctm` 后运行：

```bash
$ ./impl/cl/dist/castam run shape.ctm
12.0
```

当前实现包含：

- 类型系统：函数、组合、`choice` 变体与模式匹配、泛型与类型擦除、接口与泛型实现；索引族（`Vect`、`Fin`）、依赖组合、`Equal` 等式、证明定义性无关与证明擦除。
- 终止性：`total` 函数保证正常返回，支持结构递归、良基递归（`wfRec`、`measureRec`）与视图。
- 多重性：默认无限制，`affine` 至多使用一次，`linear` 恰好使用一次，`erase` 仅在编译期存在。
- 效应与并发：`World(M)(s)` 状态机令牌、`OSWorld` 与 `affine IO`；`Actor`、`Sender` / `Receiver` 提供消息传递并发。当前参考运行时内置 `OSWorld` 与 `os` 操作。
- 模块：每个 `.ctm` 文件是一个模块，`project.ctm` 声明项目，`import` / `import impl` 与 `export` / `export impl` 管理可见性和实例。

## 标准库

核心 prelude 自动导入，提供 `Int`、`String`、`List`、`Maybe`、`Eq`、`Show` 等类型、函数与实例，也可以用 `std.` 前缀访问。

其余模块按需通过 `std:<name>` 引入：`std:array`、`std:char`、`std:deque`、`std:finger-tree`、`std:float`、`std:format`、`std:hash-map`、`std:hash-set`、`std:heap`、`std:int`、`std:list-zipper`、`std:map`、`std:queue`、`std:seed`、`std:sequence`、`std:set`、`std:stack`、`std:string`、`std:test`、`std:tree-zipper`。

```ctm
@{ Map, insert, empty } = import("std:map")
import impl "std:map"

m: Map(String, Int) = insert(empty(), "a", 1)
```

完整接口见 [0xFE 标准库 API](<tutor/for-hammer/0xFE Castam 标准库 API.md>)。

## 目录结构

```text
impl/cl/            参考实现（Common Lisp）
  src/              词法/语法分析、elaborator、内核、运行时、模块、CLI、REPL、格式化、LSP
  tests/            FiveAM 测试
  castam.asd        ASDF 系统定义
  build.sh          构建脚本
stdlib/             标准库，prelude.ctm 为核心自动导入部分
examples/           示例项目与单文件程序
tests/conformance/  一致性测试：accept / reject / eval
tutor/for-hammer/   Castam 中文教程、标准库 API 参考与术语表
tutor/for-castamer/ Calamus（远期姊妹语言，设计预览）面向 Castam 读者的中文教程
```

## 许可

本项目使用 MIT 许可证，全文见 [LICENSE](LICENSE)。

## 相关文档

中文教程位于 `tutor/for-hammer/`，按编号顺序阅读：

- 基础：[0x00 值与类型](<tutor/for-hammer/0x00 Castam 值与类型.md>)、[0x01 函数](<tutor/for-hammer/0x01 Castam 函数.md>)、[0x02 组合](<tutor/for-hammer/0x02 Castam 组合.md>)、[0x03 变体与模式匹配](<tutor/for-hammer/0x03 Castam 变体与模式匹配.md>)、[0x04 递归](<tutor/for-hammer/0x04 Castam 递归.md>)、[0x05 泛型](<tutor/for-hammer/0x05 Castam 泛型.md>)、[0x06 错误处理](<tutor/for-hammer/0x06 Castam 错误处理.md>)、[0x07 分支与控制流](<tutor/for-hammer/0x07 Castam 分支与控制流.md>)
- 进阶：[0x08 接口与重载](<tutor/for-hammer/0x08 Castam 接口与重载.md>)、[0x09 依赖类型与索引族](<tutor/for-hammer/0x09 Castam 依赖类型与索引族.md>)、[0x0A 函子、应用式与单子](<tutor/for-hammer/0x0A Castam 函子、应用式与单子.md>)、[0x0B 数组](<tutor/for-hammer/0x0B Castam 数组.md>)、[0x0C 神谕与状态机](<tutor/for-hammer/0x0C Castam 神谕与状态机.md>)、[0x0D 模块与工程化](<tutor/for-hammer/0x0D Castam 模块与工程化.md>)、[0x0E 证明与等式](<tutor/for-hammer/0x0E Castam 证明与等式.md>)、[0x0F 编译与运行时表示](<tutor/for-hammer/0x0F Castam 编译与运行时表示.md>)、[0x10 良基递归](<tutor/for-hammer/0x10 Castam 良基递归.md>)、[0x11 视图与依值递归](<tutor/for-hammer/0x11 Castam 视图与依值递归.md>)、[0x12 FFI 与宿主嵌入](<tutor/for-hammer/0x12 Castam FFI 与宿主嵌入.md>)
- 参考：[0xFC 最佳实践](<tutor/for-hammer/0xFC Castam 最佳实践.md>)、[0xFD 测试与纯模型](<tutor/for-hammer/0xFD Castam 测试与纯模型.md>)、[0xFE 标准库 API](<tutor/for-hammer/0xFE Castam 标准库 API.md>)、[0xFF 术语表与索引](<tutor/for-hammer/0xFF Castam 术语表与索引.md>)

远期姊妹语言 Calamus（`.clm`，设计预览、尚未实现）面向熟悉 Castam 读者的中文教程位于 `tutor/for-castamer/`：

- 语法与类型：[0x00 导览](<tutor/for-castamer/0x00 Calamus 导览.md>)、[0x01 绑定、函数与模式匹配](<tutor/for-castamer/0x01 Calamus 绑定、函数与模式匹配.md>)、[0x02 数据、GADT 与宇宙多态](<tutor/for-castamer/0x02 Calamus 数据、GADT 与宇宙多态.md>)、[0x03 行多态、多参接口与错误处理](<tutor/for-castamer/0x03 Calamus 行多态、多参接口与错误处理.md>)
- 元编程与工程化：[0x04 卫生语法宏](<tutor/for-castamer/0x04 Calamus 卫生语法宏.md>)、[0x05 类型化多阶段代码生成](<tutor/for-castamer/0x05 Calamus 类型化多阶段代码生成.md>)、[0x06 详尽化反射宏](<tutor/for-castamer/0x06 Calamus 详尽化反射宏.md>)、[0x07 证明、并发与工程化](<tutor/for-castamer/0x07 Calamus 证明、并发与工程化.md>)、[0xFF 术语表与索引](<tutor/for-castamer/0xFF Calamus 术语表与索引.md>)
