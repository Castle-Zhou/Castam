# 0x04 Calamus 卫生语法宏

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 元编程的共同底线

Calamus 提供三层元编程能力，分别是 Layer 1 卫生语法宏、Layer 2 类型化多阶段代码生成与 Layer 3 详尽化反射宏。三层按需开放不同的编译器表面积，但共同遵守四条底线。

宏永远在可信核（TCB）之外。无论哪一层宏生成了什么代码，最终产物都必须通过独立的 Core 内核类型检查、QTT 多重性检查与 `total` 终止性检查。宏无法伪造等式证明，也无法绕过 `linear` 或 `affine` 约束。

阶段模型严格锁定为两层，只区分 Phase 0 运行期与 Phase 1 编译期，不引入更高阶的阶段塔，也禁止宏在展开结果中生成新的宏定义（不支持宏写宏）。宏之间需要复用逻辑时，直接抽取普通的编译期辅助函数即可，每个模块拥有的宏在词法顶层就能静态看清。

进入类型位置的函数必须通过真正的 `total` 证明。运行三层宏的编译期求值器则通过递减的 `fuel : Nat` 保证停机。`fuel` 严格按单次顶层宏展开或单次阶段代码拼接独立分配默认预算，不跨调用共享全局计数，以保证展开结果确定且增量缓存可命中。需要扩大预算时使用独立核心形式 `(with-fuel N expr)`，耗尽时报 `:macro-fuel-exhausted`。

三层宏与 Core 内核共用同一诊断结构 `{(phase DiagPhase) (code Keyword) (message String) (primary-span Span) (expansion-stack (List {(macro Symbol) (call-span Span) (def-span Span)}))}`，展开链可精准回溯到源码调用点。

## 语法引用与模板拼接

为了区分纯数据列表与携带作用域和源码位置信息的语法树，Calamus 使用对称的前缀表示两类引用：

| 层级     | 类型     | 规范表单                             | Reader 简写     | 拼接与展开      | 主要用途               |
| :------- | :------- | :----------------------------------- | :-------------- | :-------------- | :--------------------- |
| 纯数据   | `Sexpr`  | `(quote ...)` / `(quasiquote ...)`   | `'` / `` ` ``   | `,x` / `,@xs`   | 数据结构、序列化、测试 |
| 卫生语法 | `Syntax` | `(syntax ...)` / `(quasisyntax ...)` | `#'` / `` #` `` | `#,x` / `#,@xs` | Layer 1 纯语法宏       |

对于未接触过 Lisp 宏的读者，可以把这些前缀理解为“按字面保存代码”和“代码模板插值”。

`'`（或 `#'`）表示按字面保留，不求值。例如 `'(+ 1 2)` 得到的是包含三个元素的列表数据 `(+ 1 2)`，而不是求值结果 `3`。

`` ` ``（或 `` #` ``）表示代码模板。模板整体按字面保留，但里面遇到 `#,x` 时会把变量 `x` 持有的语法节点填入该位置，遇到 `#,@xs` 时会把列表 `xs` 拆开平铺插入外层列表中：

```clm
;; 假设 a 为语法节点 #'1，b 为 #'2，rest 为列表 (list #'3 #'4)
#`(add #,a #,b)             ; 生成语法树 (add 1 2)
#`(+ (add #,a #,b) #,@rest) ; 生成语法树 (+ (add 1 2) 3 4)
```

前面提到的短匿名函数 `#(...)` 在展开时会跳过引用模板内部，不会误扫模板中的 `%`。

## `defmacro` 与纯语法变换

Layer 1 宏只接触语法树，不知道类型信息。`(defmacro name [pat body] ...)` 是 Phase-1 纯函数 `(-> [Syntax] Syntax)` 的多分支形式，内置 `(syntax-error stx msg)` 用于中止展开并附带当前宏的 `expansion-stack`。

由于 Calamus 取消了点对 `(a . b)`，宏模式中捕获剩余语法列表统一使用 `(&rest rest)`（`rest` 的类型为 `(List Syntax)`）。在 `syntax-match` 中，`(...)` 仅匹配圆括号（防止误把方括号当作调用），`[...]` 同时匹配方括号与宏生成的圆括号（让分组位置自动兼容纯圆括号展开结果），并支持整体别名 `(@ stx pat)`。

```clm
;; 变参算子宏 + 与 -（左结合展开为接口函数 add / sub / neg）
(defmacro +
  [(_ a)                a]
  [(_ a b)              #`(add #,a #,b)]
  [(_ a b (&rest rest)) #`(+ (add #,a #,b) #,@rest)])

(defmacro -
  [(_ a)                #`(neg #,a)]
  [(_ a b)              #`(sub #,a #,b)]
  [(_ a b (&rest rest)) #`(- (sub #,a #,b) #,@rest)])
```

所有变参算子（`+`、`-`、`*`、`<`、`<=`、`>=`、`and`、`or`、`list`）都以这种方式写成纯宏。需要把算子作为高阶参数传递时，直接传底层一等函数 `add`、`mul` 等。

> 提示：Calamus 刻意不引入 Racket `syntax-parse` 风格的 `...` 省略号模式语言，以保持单一、极小的规范核心。重复结构通过 `(&rest ...)` 自递归或标准库辅助函数（如 `syntax-map`）处理。

## `:keyword` 宏子句与外向内浅层展开

在传统 Scheme 或 Racket 宏中，如果宏模式需要按字面匹配 `else` 这样的辅助词，必须专门声明 `#:literals`，并小心调用方把 `else` 遮蔽成局部变量。

在 Calamus 中，所有宏内部子句头与分隔标记统一使用 `:keyword`（如 `[:else ...]`、`:step`、`:by`）。因为 `:keyword` 永远不能被绑定为变量，它在模式里天然按字面匹配，既不会与用户绑定冲突，也不要求调用方导入任何辅助符号。

前面章节用到的 `guard`、`cond`、`|>`、`loop` 与 `:match` / `:match*` 全部都是这种 Layer 1 纯语法宏，不占用内核特殊形式。

宏的展开顺序是标准的外向内浅层展开。外层宏只解析自己的直接子句，内层宏及其内部的 `:keyword` 留待内层展开时再处理，因此宏套宏不会发生子句冲突。

下面给出几个标准库控制宏与证明宏的实现：

```clm
;; 经典 cond：拦截非末位 :else 与缺失 :else，并保留外层调用 Span
(defmacro cond
  [(_ [:else body])
   body]
  [(@ stx (_ [:else _] (&rest _)))
   (syntax-error stx "cond :else branch must be last")]
  [(@ stx (_ [test body]))
   (syntax-error stx "cond requires a final [:else body] branch")]
  [(_ [test body] (&rest rest))
   #`(match #,test
       [(True)  #,body]
       [(False) (cond #,@rest)])]
  [stx
   (syntax-error stx "invalid cond syntax; expected [test body] ... [:else body]")])

;; 布尔早退宏 guard
(defmacro guard
  [(_ test :else fallback body)
   #`(match #,test
       [(True)  #,body]
       [(False) #,fallback])])

;; data-first 管道宏 |>（区分函数值 (. mod fn) / (lambda ...) 与普通调用 (f args...)）
(defmacro |>
  [(_ x)
   x]
  [(_ x (. (&rest path)) (&rest rest))
   #`(|> ((. #,@path) #,x) #,@rest)]
  [(_ x (lambda (&rest lam)) (&rest rest))
   #`(|> ((lambda #,@lam) #,x) #,@rest)]
  [(_ x (f (&rest args)) (&rest rest))
   #`(|> (#,f #,x #,@args) #,@rest)]
  [(_ x f (&rest rest))
   #`(|> (#,f #,x) #,@rest)])

;; 等式证明链 calc
(defmacro calc
  [(_ lhs :step rhs :by pf)
   #`(the (Equal #,lhs #,rhs) #,pf)]
  [(_ lhs :step mid :by pf (&rest rest))
   #`(trans (the (Equal #,lhs #,mid) #,pf)
            (calc #,mid #,@rest))])
```

## 递归 `Syntax`、卫生性与跨模块边界

每个 `Syntax` 值都是递归不可变 ADT。每个节点携带独立的 `:span Span`、`:scopes (Set ScopeId)`、`:delim DelimShape` 与 `:doc (Maybe String)`，列表节点内部递归持有 `(List Syntax)`，不退化为剥离上下文的扁平 `Sexpr`。

在传统的非卫生宏（类似纯文本替换）中，如果宏在展开模板里定义了临时变量 `tmp`，而调用方恰好也有自己的同名变量 `tmp`，两者就会撞名并悄悄遮蔽调用方的值。Calamus 采用作用域集合（sets-of-scopes）模型实现默认卫生，自动区分不同来源的同名标识符。

宏模板内引入的局部变量自带本次展开的独立作用域标记，不会意外捕获调用方同名变量。宏模板内引用的定义模块符号（包括定义模块的私有辅助函数）在展开时直接固化为规范全局 ID，不会把解锁外模块私有作用域的权限写入 `:scopes`。

确实需要编写有意向调用方暴露隐含变量名的宏（例如在条件分支里隐式绑定变量 `it` 的 `aif`）时，调用纯函数 `(datum->syntax ctx-stx 'it)` 即可。它只拷贝 `ctx-stx` 的局部 `:scopes` 与 `:span`，无需编译器令牌，也不能借此跨模块绕过 `:opaque` 封装。

## 固定词法外壳 `#tag"..."`

为了保证 LSP、格式化器与语法高亮无需执行用户代码即可静态切词与配对括号，Calamus 禁止传统 Lisp 中允许用户修改词法读取规则的自定义 Readtable。

常规 DSL 优先使用纯 S-expression 变参宏。需要更紧凑的字面量前缀时，Reader 仅开放静态固定词法外壳 `#tag"..."`（其中 `tag` 必须以字母开头，匹配 `[a-zA-Z][a-zA-Z0-9_-]*`），例如 `#re"^[0-9]+$"`、`#sql"SELECT ..."`、`#fmt"At {x}"`。Reader 统一按双引号切分并展开为 `(tag-literal "...")`，再交由宏处理。宏内通过 `(read-syntax sub :base-span slice-span)` 可以把语义高亮、Hover 与错误波浪线映射回字符串内部的具体行列。
