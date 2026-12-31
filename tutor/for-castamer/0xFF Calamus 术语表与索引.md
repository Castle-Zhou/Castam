# 0xFF Calamus 术语表与索引

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 术语

| 术语                   | 含义                                                                    | 备注                                                   |
| :--------------------- | :---------------------------------------------------------------------- | :----------------------------------------------------- |
| 三括号分工             | `(...)` 万能、`[...]` 静态分组、`{...}` 记录专属                        | `[...]` 严禁用于函数调用                               |
| `:keyword`             | 冒号开头的元层面字面量                                                  | 永不作运行时值，严格限定三领地                         |
| 七大 `&`-分组          | `&universe`、`&implicit`、`&where`、`&key`、`&rest`、`&proof`、`&row`   | 统一采用圆括号形态 `(&group ...)`                      |
| 三槽位标注             | `(def pat Type expr)`、`[pat Type expr]`、`(defun f FullType [xs] ...)` | 避免与单参构造子模式 `(Ctor pat)` 冲突                 |
| `(the Type x)`         | 表达式位与任意嵌套模式位的严格类型标注                                  | 沿用 Common Lisp 写法，不跨 `defnewtype` 边界          |
| `(as expr Type)`       | 表达式类型标注与 `defnewtype` 零成本转换                                | 沿用 Castam `as` 语义，可接入 `\|>` 管道               |
| `defdata`              | 统一固定骨架的名义归纳族定义                                            | 涵盖 ADT、值索引族、开放 GADT、视图与存在包装          |
| `defnewtype`           | 非递归、零成本名义包装                                                  | 经 `(as expr Target)` 互转，支持 `:opaque`             |
| `:opaque`              | 不透明类型封装修饰符                                                    | 跨模块禁止构造子匹配、`(. T C)` 与 `as` 强转           |
| `(:open-ctors ...)`    | 显式将类型构造子打开进当前词法作用域的编译期指令                        | 保留构造子身份与宇宙多态                               |
| `(&universe u)`        | 定义级显式宇宙多态参数                                                  | 仅限顶层定义头部，配合 `(u+1 u)` / `(u-max u v)`       |
| 记录 / 字段            | `{(f T) ...}` / `{:f v ...}`，展开为核心形式 `(record ...)`             | 对应 Castam 的组合与键                                 |
| `(&row r)`             | 非依赖记录的行多态尾部                                                  | 遵循 Lacks Constraint，禁止重复字段                    |
| `Droppable`            | 内核密封的可丢弃约束（允许 `default`/`erase`/`affine`）                 | 用于 `.x` 与开放记录模式 `(&row _)`，禁止丢弃 `linear` |
| `rec-upd` / `rec-swp`  | 记录纯函数式更新与线性字段置换                                          | `rec-swp` 返回 `{(result old) (rec new)}`              |
| `match` / `match*`     | 单值模式匹配与多值同时模式匹配                                          | 拆分以保证纯 `(...)` 宏输出零歧义                      |
| `:match` / `:match*`   | `defun`/`labels`/`lambda` 的单参/多参模式匹配子句                       | 纯 Layer 1 宏展开，零内核改动                          |
| `rewrite` / `rewrite*` | 二元等式重写核心与顺序重写宏                                            | 拆分以保证纯 `(...)` 宏输出零歧义                      |
| `labels` / `loop`      | 局部单递归/互递归函数与单尾递归控制宏                                   | 捕获的自由变量必须满足 `Unrestricted`                  |
| `Syntax`               | 递归不可变语法树节点                                                    | 带 `:span`、`:scopes`、`:delim`、`:doc`                |
| sets-of-scopes         | Layer 1 卫生宏的作用域集合模型                                          | 默认卫生，显式逃逸走纯函数 `datum->syntax`             |
| `(OpenCode env A)` / `(Code A)` | Layer 2 开放阶段代码（2 参）与封闭阶段代码别名（1 参）                  | 仅限编译期，`(Code A)` 即 `(OpenCode EmptyEnv A)`      |
| `Lift` / `derive-lift` | Phase 1 纯数据显式提升到 Phase 0 的接口与派生宏                         | 禁止隐式跨阶段持久化（CSP）                            |
| `let-code`             | Layer 2 显式 ANF 共享原语                                               | 防止重复拼接导致运行期重复求值                         |
| `defelab` / `ElabM`    | Layer 3 详尽化反射宏与受控仿射编译器能力令牌                            | 严禁真实 OS IO，产出仍过独立 Core 内核验收             |
| `fuel`                 | 编译期 `CIR` 解释器的递减停机预算                                       | 按单次顶层展开独立分配，`(with-fuel N expr)` 覆写      |
| `with-tokens`          | 替代 Castam 内置 `do` 的标准库 Layer 3 宏                               | 配合扁平 `(:let pat [Type] expr ...)` 自动穿线令牌     |
| `CIR` / `CIR-RC`       | 与 Castam 共享的两层中端 IR                                             | TRO、Perceus RC、FBIP 与 `SimdVec` 拆箱                |

## 语法速查

### 绑定、函数与三槽位标注

```clm
(def x 42)
(def pi-approx Float 3.1415926)
(declare f (pi [(&universe u) (&implicit (A (TypeUniverse u))) (x A)] A))
(defun f [x] x)

(defun area (-> [Shape] Float) :match
  [(Circle r) (* pi-approx r r)]
  [(Rect w h) (* w h)])

(defun :rec eq-nat (-> [Nat Nat] Bool) :match*
  [[(Z)   (Z)]   True]
  [[(S x) (S y)] (eq-nat x y)]
  [[_     _]     False])

(let [[(Ok n) (Result Int String) (parse-int s)
       :else! [(Err msg) (Err msg)]]]
  (Ok n))

(loop [[ys xs] [acc Int 0]]
  :returns Int
  (match ys
    [(Nil)      acc]
    [(Cons h t) (recur t (+ acc h))]))
```

### 数据、GADT、新类型与存在包装

```clm
(defdata Vect [(n Nat) (A Type)]
  (Nil  []                      :returns (Vect Z A))
  (Cons [(x A) (xs (Vect n A))] :returns (Vect (S n) A)))

(defdata Packet []
  (Ping    [])
  (Payload [(_ (List Byte))]))

(defdata Drawable []
  (MkDrawable [(&implicit (T Type)) (&where (Unrestricted T) (Draw T)) (val T)]))

(defnewtype :opaque Email [] String)
```

### 记录、行多态与模式组合子

```clm
(def Point Type {(x Float) (y Float)})
(def p Point {:x 1.0 :y 2.0})
(. p x)
(rec-upd p :x 3.0)

(match xs
  [(:seq a b (&rest _)) (+ a b)]
  [_                    0])

(match ch
  [(:or #\+ #\-)      True]
  [(:range #\0 #\9)   True]
  [_                  False])

(let [[{:x a (&row _)} p]] a)
```

### 接口、实现与 `&key` / `&rest`

```clm
(definterface Collide [(A Type) (B Type)]
  (collides-p (-> [A B] Bool)))

(defimpl [(&implicit (A Type)) (&where (Eq A))] (Eq (List A))
  (defun eq [xs ys] ...))

(declare format-int (-> [Int (&key (base IntBase))] String))
(defun format-int [n (&key (base Decimal))] ...)
;; 内联速记：(defun format-int [(n Int) (&key (base IntBase Decimal))] :returns String ...)
(defun sum-all [(&rest (xs Int))] :returns Int ...)
```

### 三层元编程与令牌穿线

```clm
;; Layer 1
(defmacro guard
  [(_ test :else fallback body)
   #`(match #,test [(True) #,body] [(False) #,fallback])])

;; Layer 2
(defun pow-staged [(&implicit (env Env)) (n Nat) (x (OpenCode env Float))]
  :returns (OpenCode env Float)
  (let-code [v x] ...))

;; Layer 3
(derive-eq Shape)
(with-tokens [io w]
  ((. os println) "hi" io)
  (:let (Line line) ((. os read-line) io)
    :else! [(Eof) ...] [(Failed err) ...])
  ((. os exit) w io))
```

### 证明与模块

```clm
(calc (+ (S k) m)
  :step (S (+ k m)) :by Refl
  :step (S (+ m k)) :by (cong S (plus-comm k m)))

(rewrite* [p1 p2] expr)
(defproof nat-to-bin :decreases (lambda [n] n))

(def {:parse parse-int (&row _)} (import "std:int"))
(:open-ctors Expr {:LitInt :Var EVar})
(:import-impl  "std:map")
(:import-macro "std:control" [cond guard loop])
(:export {:Shape :area})
```

## Castam 与 Calamus 对照

| 特性            | Castam                              | Calamus                                                       |
| :-------------- | :---------------------------------- | :------------------------------------------------------------ |
| 语法形态        | 中缀 + 花括号                       | 100% 纯前缀 S-expression，三括号单向分工                      |
| 顶层绑定与递归  | `=` / `<-` / `mutual { ... }`       | `def` / `def :rec` / `defun` / `defun :rec` / `(mutual ...)`  |
| 局部递归        | 局部 `<-`                           | `labels`、`let [:rec ...]` 与 `loop` / `recur`                |
| 变体与索引族    | `choice { ... }` + 可选 `newtype`   | 统一固定骨架 `defdata`（含开放 GADT）+ 匿名 `(choice ...)`    |
| 组合 / 记录     | `{ x: Float }` / `{ x = 1.0 }`      | `{(x Float)}` / `{:x 1.0}`，支持行多态 `(&row r)`             |
| 组合 / 记录模式 | 默认开放 `@{ x }`                   | 默认封闭 `{:x a}`，显式 `{:x a (&row _)}` 忽略剩余字段        |
| 组合 / 记录更新 | `{ ...r, x = 2.0 }`                 | `(rec-upd r :x 2.0)` / 线性置换 `(rec-swp r :x v)`            |
| 函数分支匹配    | `(@A) => ... <\| (@B) => ...`       | `defun`/`labels`/`lambda` 的 `:match` / `:match*` 子句        |
| 宇宙多态        | 仅累积，无定义级宇宙多态            | 显式定义级 `(&universe u)`                                    |
| 令牌穿线        | 内置 `do (io) { let! ... }`         | 标准库 Layer 3 宏 `(with-tokens [io] (:let ...))`             |
| 元编程          | 无宏                                | Layer 1 `defmacro` + Layer 2 `(OpenCode env A)` / `(Code A)` + Layer 3 `defelab` |
| 后端与运行时    | `CIR` / `CIR-RC` + `libcastam_rt.a` | 与 Castam 共享同一套后端与运行时，原生双向互调                |

## 章节索引

| 编号   | 章节                                                                               |
| :----- | :--------------------------------------------------------------------------------- |
| `0x00` | [Calamus 导览](<0x00 Calamus 导览.md>)                                             |
| `0x01` | [Calamus 绑定、函数与模式匹配](<0x01 Calamus 绑定、函数与模式匹配.md>)             |
| `0x02` | [Calamus 数据、GADT 与宇宙多态](<0x02 Calamus 数据、GADT 与宇宙多态.md>)           |
| `0x03` | [Calamus 行多态、多参接口与错误处理](<0x03 Calamus 行多态、多参接口与错误处理.md>) |
| `0x04` | [Calamus 卫生语法宏](<0x04 Calamus 卫生语法宏.md>)                                 |
| `0x05` | [Calamus 类型化多阶段代码生成](<0x05 Calamus 类型化多阶段代码生成.md>)             |
| `0x06` | [Calamus 详尽化反射宏](<0x06 Calamus 详尽化反射宏.md>)                             |
| `0x07` | [Calamus 证明、并发与工程化](<0x07 Calamus 证明、并发与工程化.md>)                 |
| `0xFF` | [Calamus 术语表与索引](<0xFF Calamus 术语表与索引.md>)                             |
