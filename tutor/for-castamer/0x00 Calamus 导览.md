# 0x00 Calamus 导览

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。Calamus 将在 Castam 的 `CIR` / `CIR-RC` 后端稳定后启动实现，当前仓库尚未包含可执行的 Calamus 编译器。

## Calamus 与 Castam 的关系

Calamus（副标题 TL;DR：_Typed Lisp, compiled via Dependent Representation_）是面向熟悉 Castam 的读者设计的姊妹语言，源码后缀为 `.clm`。

在核心世界观上，Calamus 沿用 Castam 的全部基础概念，包括纯函数式求值、依赖类型与索引族、0 维集合层等式与证明擦除、`total` 终止性检查、`linear` / `affine` / `erase` 多重性、`OSWorld` 与 `affine IO` 能力令牌，以及共享的 `CIR` / `CIR-RC`（Perceus 引用计数）原生后端。

在能力与表达形式上，Calamus 是 Castam 的语义超集，但采用全前缀 S-expression 语法。相比 Castam，它新增了统一固定骨架的原生索引归纳族与开放类型索引 GADT（`defdata`）、带缺失约束的行多态非依赖记录（`&row`）、定义级宇宙多态（`&universe`），以及内核之外的三层元编程体系（卫生语法宏、类型化多阶段代码生成与详尽化反射宏）。

> 提示：本系列教程假定读者已了解 `tutor/for-hammer/` 中介绍的依赖类型、多重性、证明擦除与能力令牌等基础概念，因此不再从零重复这些原理，重点说明语法映射与 Calamus 的新增能力。

## 如何阅读 S-expression 与三括号分工

即使之前没有接触过 Lisp，也可以用一条规则读懂 Calamus 的全部语法：把 Castam 中的函数调用 `f(a, b)` 与中缀运算 `1 + 2 * 3` 统一写成“左括号、操作名、若干参数、右括号”，参数之间只用空格分隔，不写逗号：

```ctm
// Castam
f(a, b)
1 + 2 * 3
```

```clm
;; Calamus
(f a b)
(+ 1 (* 2 3))
```

括号本身就决定了运算顺序，因此不需要记忆运算符优先级表。与 Castam 一样，Calamus 的类型、函数和值共享同一个命名空间（Lisp 语境中称为 Lisp-1），纯函数式求值，不存在可变赋值或全局可变变量。

与传统 Lisp 只使用圆括号不同，Calamus 对三种括号作了单向严格分工。

圆括号 `(...)` 是万能的 S-expression 基座，用于函数调用、特殊形式、类型构造、构造子模式以及宏生成的代码。在任何列表位置，圆括号都是合法的。

方括号 `[...]` 仅用于非调用的静态分组，包括参数表、`->` / `pi` 的参数类型表、`let` 绑定项、`match` 与 `:else!` 分支、`defdata` 的参数与字段表，以及 `defimpl` 的约束槽位。方括号严禁用于函数调用，`[+ 1 2]` 会直接报错。

花括号 `{...}` 专用于记录（对应 Castam 的组合）。记录类型写为 `{(field Type) ...}`，记录值与记录模式写为 `{:field expr ...}`。在源码读取阶段（Reader，负责把源码文本读成括号树的前端阶段），花括号会 1:1 展开为核心特殊形式 `(record ...)`。`record` 与 `choice` 一样是保留核心关键字，不能被局部变量遮蔽，也可以直接用纯圆括号写成 `(record ...)`。

> 提示：Castam 以组合承载多种语言结构，因此称作“组合”和“键”。在 Calamus 中，花括号只用来表示纯粹的数据记录，因此统一称作“记录”（`record`）和“字段”（`field`），二者底层语义与 Castam 组合等价。

```clm
;; 算术与函数调用全部前缀，无中缀运算符
(+ 1 (* 2 3))

;; 记录类型与记录值语法分离，避免与一等 Type 冲突
(def Point Type {(x Float) (y Float)})
(def origin Point {:x 0.0 :y 0.0})

;; Reader 展开后的等价核心写法（同样合法）
(def Point Type (record (x Float) (y Float)))
(def origin Point (record :x 0.0 :y 2.0))
```

在 `(record ...)` 内部，记录类型与记录值靠元素形态天然区分，不会产生歧义。元素为绑定对 `(field Type)` 或 `(&row r)` 时，表示记录类型，例如 `(record (x Float) (y Float))`、`(record (x Float) (&row r))`。元素以 `:keyword` 字段名开头时，在表达式位置表示记录值 `(record :x 1.0 :y 2.0)`，在模式位置表示记录模式 `(record :x a (&row _))`。空的 `{}` 或 `(record)` 表示空记录值 `unit`（与 Castam 的 `{}: Unit` 一致），空记录类型直接写 `Unit`。

> 提示：允许 `(...)` 出现在 `[...]` 合法的位置，是为了让所有列表结构都能用纯圆括号统一表达。但反向不成立，`[...]` 永远不能当函数调用使用。

## 零中缀与点号投影

传统 Lisp 中常用中缀点对 `(a . b)` 拼接表头与表尾。Calamus 彻底取消了一切中缀符号，所有括号列表都是正规列表，剩余参数的捕获统一使用 `(&rest rest)`。

因此，裸点号 `.` 在语言里只有一种用途，即前缀字段投影、模块投影与构造子投影。对象写在前面，字段名写在后面，支持链式写法：

```clm
(. origin x)
(. player pos x)
```

在非浮点标识符内部出现 `.`（例如 `origin.x`）会直接报词法错误。独立的 `.x` 是一等字段访问函数，例如 `(map points .x)`。

> 提示：字符字面量沿用 Common Lisp 写法 `#\a`、`#\Space`、`#\(`。浮点字面量要求小数点两侧都有数字，如 `3.14`。数组或向量字面量可选用 `#[1 2 3]`。

## Common Lisp 命名传统与无大小写特权

Calamus 在命名风格上继承 Common Lisp 的习惯。列表与向量的首元素和剩余尾部访问沿用 `car`、`cdr`（分别对应 Castam 中的 `head` 与 `tail`，同时提供 `cadr`、`cddr` 等组合简写）。返回 `Bool` 的谓词函数以 `-p` 结尾，如 `empty-p`、`digit-p`、`zero-p`。类型转换函数以 `->` 连接，如 `int->string`、`char->int`、`list->vect`。

类型标注沿用 `(the Type expr)`，同时支持表达式位与嵌套模式位，且严格不跨 `defnewtype` 边界。`(as expr Type)` 沿用 Castam 语义，同时支持表达式类型标注与 `defnewtype` 零成本转换。空返回值为 `unit`，`t` 和 `nil` 只是普通变量名，不作布尔或空表常量。

与 Haskell 不同，Calamus 中“类型和构造子首字母大写、函数和变量小写”只是命名习惯，不是语法规则。因此在模式位置中，裸标识符永远表示变量绑定，构造子模式必须使用圆括号：

```clm
(match xs
  [(Nil)      0]
  [(Cons h t) (+ 1 (length t))])
```

在表达式位置中，零参构造子是普通值标识符，直接写 `Nil`、`True`、`False`、`None`、`Z`，不需要额外括号。

## 元字面量 `:keyword` 的三条边界

以 `:` 开头的词法符号（如 `:x`、`:returns`、`:else`）称为关键字元字面量。它永远不是运行时值，不能赋值给变量、不能作为函数参数值传入，也不能被重绑或遮蔽。

关键字元字面量只允许出现在三类位置。第一类是记录的具名字段、命名可选参数，以及项目与 FFI 等静态配置清单的字段键。在记录构造与记录模式中，紧跟在另一个 `:keyword` 或 `}` 前的裸 `:io` 是同名简写，等价于 `:io io`。第二类是外层特殊形式、控制结构或模式内部的从属子句与修饰标记（如 `:returns`、`:rec`、`:else`、`:else!`、`(:range ...)` 等）。第三类是顶层无返回值的模块编译指令（如 `(:export ...)`、`(:import-impl ...)` 等）。

只有在数据引用中，关键字才会作为普通数据节点出现。普通标识符内部与末尾禁止出现 `:`（孤立 `:` 同样报词法错误）。核心类型与语言关键字 `record`、`choice`、`erase`、`affine`、`linear`、`total`、`as`、`the` 均不带冒号。

## 特殊符号 `_`、`?` 与 `%`

`_` 表示忽略、省略或无界端点，用于模式通配、隐式参数占位省略，以及范围模式的无界端 `(:range _ -1)`。

`?` 开头的标识符（如 `?`、`?goal`）专用于 Typed Hole，由编译器报告该位置的期望类型与局部上下文。`?` 出现在标识符非首字符位置时是普通合法字符。

`%`、`%1`、`%2` 用于短匿名函数 `#(...)` 的位置形参，例如 `#(+ % 1)` 或 `#(id (&implicit Int) %)`。短匿名函数严禁嵌套 `#(#(...))`，需要嵌套时外层改用 `(lambda [x] ...)`。

## 注释与文档注释

普通注释沿用 Common Lisp 风格，单行注释使用 `;`、`;;`、`;;;`，多行可嵌套块注释使用 `#| ... |#`。

文档注释单独标记，不放在函数体内部，保持函数体永远是单个表达式。单行文档注释使用 `;;: ...`，多行可嵌套文档注释使用 `#|: ... |#`。文档正文复用 Castam 的 Markdown 与结构化 `@tag` 约定（`@param`、`@returns`、`@example`、`@requires`、`@time-complexity`、`@space-complexity`、`@note`、`@warning`、`@deprecated`、`@see`）。

## 七大 `&`-分组与基本对照

Calamus 用七种统一圆括号形态的 `&`-分组替代零散的标点语法，分别是 `(&universe ...)`、`(&implicit ...)`、`(&where ...)`、`(&key ...)`、`(&rest ...)`、`(&proof ...)` 与 `(&row ...)`。

下面给出从 Castam 到 Calamus 的第一批常见语法对照：

| 概念                | Castam                     | Calamus                        |
| :------------------ | :------------------------- | :----------------------------- |
| 不可变绑定          | `x: Int = 42`              | `(def x Int 42)`               |
| 顶层声明            | `f: Int -> Int`            | `(declare f (-> [Int] Int))`   |
| 依赖函数类型        | `(x: A) -> B(x)`           | `(pi [(x A)] (B x))`           |
| 普通函数类型        | `(A, B) -> C`              | `(-> [A B] C)`                 |
| 匿名函数            | `(x, y) => x + y`          | `(lambda [x y] (+ x y))`       |
| 组合类型 / 记录类型 | `{ x: Float, y: Float }`   | `{(x Float) (y Float)}`        |
| 组合 / 记录值       | `{ x = 1.0, y = 2.0 }`     | `{:x 1.0 :y 2.0}`              |
| 键投影 / 字段投影   | `p.x`                      | `(. p x)`                      |
| 变体构造子模式      | `@Some(n)` / `@None`       | `(Some n)` / `(None)`          |
| 宇宙层级            | `Type` / `TypeUniverse(u)` | `Type` / `(TypeUniverse u)`    |
| 类型标注            | `expr as T`                | `(the T expr)` / `(as expr T)` |
| 新类型转换          | `x as T`                   | `(as x T)`                     |
