# 0x02 Calamus 数据、GADT 与宇宙多态

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 固定骨架的 `defdata`

在 Castam 中，代数数据类型由结构化的 `choice { ... }` 加可选 `newtype` 组成。在 Calamus 中，所有名义归纳类型、值索引族、视图、开放类型索引 GADT 和存在包装都统一由同一个原生内核形式 `defdata` 定义：

```clm
(defdata Shape []
  (Circle [Float])
  (Rect   [Float Float]))
```

`defdata` 的完整骨架是固定的：

```clm
(defdata [:opaque] TypeName [(&universe u ...)? type-params...]
  (CtorName [fields...] [:returns RetType])
  ...)
```

在每个构造子的字段表 `[fields...]` 中，裸原子（如 `Float`、`Int`、`String`）是无名字段 `(_ Float)` 的简写。任何带圆括号的项必须是绑定对 `(name Type)` / `(_ Type)`，或者是 `&`-分组 `(&implicit ...)`、`(&where ...)`、`(&proof ...)`。

因此，如果一个无名字段的类型本身是复合类型（如 `(List Byte)`），必须写成 `(_ (List Byte))`：

```clm
(defdata Packet []
  (Ping    [])
  (Payload [(_ (List Byte))]))
```

`defdata` 天然允许自递归（受严格正性检查保护），互递归的 `defdata` 放入 `(mutual ...)` 中。

### 匿名结构变体 `choice`

`defdata` 定义的是名义归纳类型。如果只需要一次性的匿名结构变体，直接使用 `(choice ...)`，沿用与 `defdata` 相同的构造子字段骨架（空类型 `Void` 写作 `(choice)`）：

```clm
(def flag (choice (On []) (Off [])) On)

(defun parse-token [(s String)]
  :returns (choice (Num [Int]) (Ident [String]) (Eof []))
  ...)

;; 原位提供期望类型以解析裸构造子
(as  (Num 42) (choice (Num [Int]) (Ident [String]) (Eof [])))
(the (choice (Left [Int]) (Right [String])) (Left 1))
```

与 Castam 的匿名 `choice` 一样，`(choice ...)` 是结构类型，构造子的书写顺序不影响类型等价。它不与名义 `defdata` 互相兼容，也不支持自递归或开放 GADT。

## 索引族、开放 GADT 与视图

由于 Calamus 在前端内核中将索引归纳族作为原生定义，因此不仅支持 Castam 已有的值索引族 `Vect` 和视图 `Parity`，也原生支持开放类型索引 GADT（包括存在量化构造子）：

```clm
;; 值索引族 Vect（类型参数 n、A 在构造子中默认视作隐式擦除参数）
(defdata Vect [(n Nat) (A Type)]
  (Nil  []                      :returns (Vect Z A))
  (Cons [(x A) (xs (Vect n A))] :returns (Vect (S n) A)))

;; 开放类型索引 GADT（含存在量化的 App 构造子）
(defdata Expr [(A Type)]
  (LitInt  [(n Int)]                                                 :returns (Expr Int))
  (LitBool [(b Bool)]                                                :returns (Expr Bool))
  (Add     [(x (Expr Int)) (y (Expr Int))]                           :returns (Expr Int))
  (If      [(c (Expr Bool)) (t (Expr A)) (e (Expr A))]               :returns (Expr A))
  (App     [(&implicit (B Type)) (f (Expr (-> [B] A))) (x (Expr B))] :returns (Expr A)))

;; 视图 Parity（擦除证明挂在构造子尾部的 &proof 中，对应 Castam 的 proof { ... }）
(defdata Parity [(n Nat)]
  (Even [(half Nat) (&proof (Equal (+ half half) n))])
  (Odd  [(half Nat) (&proof (Equal (S (+ half half)) n))]))
```

不含存在 `Type` 字段的 GADT（如 `Vect`、`Parity`）仍留在 `Type`（即 `(TypeUniverse 0)`）中。像 `Expr` 的 `App` 这样量化了 `(B Type)` 的类型，其宇宙层级由内核按形成规则自动上浮到 `(TypeUniverse 1)`。

```clm
(defun :rec append
  [(&implicit (A Type) (n (erase Nat)) (m (erase Nat)))
   (xs (Vect n A))
   (ys (Vect m A))]
  :returns (Vect (+ n m) A)
  (match xs
    [(Nil)        ys]
    [(Cons x xss) (Cons x (append xss ys))]))
```

## 存在包装与 QTT 安全边界

Calamus 不引入面向对象式的类继承与动态多派发子系统（如 Common Lisp 的 CLOS）。静态多派发由接口完成。确实需要在同一容器中存放异构元素并做动态派发时，使用带存在量化的 `defdata` 包装：

```clm
(defdata Drawable []
  (MkDrawable
    [(&implicit (T Type))
     (&where (Unrestricted T) (Draw T))
     (val T)]))
```

`defdata` 的构造子允许携带 `(&where ...)`（对应 Castam 的接口约束 `| ...`），由详尽化器按全局 Coherence 自动打包对应的接口字典。调用处只需写 `(MkDrawable shape)`，无需也不可手动传入字典。

存在包装中的值字段若引用了存在类型参数 `T`，必须声明 `(&where (Unrestricted T))` 或 `(&where (Droppable T))`（`Droppable` 由内核自动判定，表示值允许被丢弃，覆盖默认、`erase` 与 `affine` 类型，但不包含 `linear` 类型），否则外层数据类型本身会自动继承 `linear` 或 `affine` 多重性。这条规则防止把 `linear` 资源装入 `Unrestricted` 包装后被静默复制或丢弃。

> 提示：由于 `Drawable` 量化了 `(T Type)`，它位于 `(TypeUniverse 1)`。

## `defnewtype` 与 `:opaque` 封装

`defnewtype` 只承担非递归的零成本名义包装。它通过 `(as expr TargetType)` 在外层类型与底层类型之间做零开销互转，不承担 Castam 中构造子全局唯一性标记的作用。

`defdata` 与 `defnewtype` 都支持可选的 `:opaque` 修饰符：

```clm
(defnewtype :opaque Email [] String)

(defun parse-email [(s String)] :returns (Result Email String)
  (guard (valid-email-p s) :else (Err "invalid email")
    (Ok (as s Email))))
```

标记 `:opaque` 后，仅定义模块内部允许使用 `as`、构造子调用、构造子模式匹配和 `(. Email ...)` 投影。跨出定义模块后，外部代码只能通过模块导出的智能构造器与公开函数操作该类型，无法绕过不变量伪造值。`:opaque` 新类型默认对外隐藏底层的 `Unrestricted` 与 `Droppable` 推导，若需对外公开这些性质，须在定义模块内显式声明。

## 构造子作用域、投影与 `(:open-ctors ...)`

Calamus 对同一模块内多个 `defdata` 允许重名构造子（例如 `Expr` 与 `Pat` 都定义 `Var`），构造子解析规则与 Castam 保持一致。

每个公开 `defdata` 的构造子都挂在类型名下，可以用静态详尽化形式 `(. Expr Var)` 显式点名。它既可以在表达式位置作为一等函数传递（如 `(map names (. Expr Var))`），也可以直接写在模式位置（如 `[((. Expr Var) name) ...]`）。

在有明确期望类型 `T` 的上下文（函数传参、类型标注、`match` 分支，且 `T` 非 `:opaque`）中，无论 `T` 的构造子是否引入当前词法域，都可以直接裸写构造子。

在无期望类型的上下文中，裸构造子只查找当前文件的显式词法作用域，包括本文件无冲突的 `defdata` 构造子、`prelude` 基础构造子（`True`、`False`、`Some`、`None`、`Ok`、`Err`、`Nil`、`Cons`、`Z`、`S`），以及通过 `(:open-ctors ...)` 显式打开的构造子。

当模块导入了某个类型，又希望在无期望类型的位置高频裸写它的构造子（或改名避冲突）时，使用编译期指令 `(:open-ctors ...)`：

```clm
(def ast (import "./ast"))
(:open-ctors (. ast Expr) {:LitInt :Var EVar})
```

这条指令在编译期将 `LitInt` 与重命名后的 `EVar` 打开到当前词法作用域中，同时完整保留它们的构造子身份与宇宙多态属性，不会像普通值解构那样把构造子退化成普通函数。

## 定义级宇宙多态 `(&universe u)`

在 Castam 中，基础容器 `List`、`Maybe`、`Equal` 固定在 `TypeUniverse(0)`，不能直接装载 `TypeUniverse(1)` 的类型。Calamus 引入 Lean 4 / Coq 风格的定义级宇宙多态，在避免 `Typeω` 与悖论的前提下解决容器复用问题。

宇宙参数通过 `(&universe u ...)` 显式声明，且只允许出现在顶层定义头部。在 `defun`、`defdata`、`definterface`、`defimpl` 中，置于参数槽首位。在 `declare` 中，置于类型表达式最外层的 `pi` 参数槽首位，以保持 `declare` 始终是两参数形式。

```clm
(defdata List [(&universe u) (A (TypeUniverse u))]
  (Nil  [])
  (Cons [(head A) (tail (List A))]))

(declare id
  (pi [(&universe u) (&implicit (A (TypeUniverse u))) (x A)]
    A))
(defun id [x] x)

;; 宇宙多态支持在每个调用点独立实例化
(id id)
```

0 层宇宙常量写作 `Type`，带层级的宇宙写作 `(TypeUniverse u)`，两者在统一命名空间中互不重名。宇宙层级运算提供 `(u+1 u)` 与 `(u-max u v)`，宇宙变量不与运行时 `Nat` 混用。借助宇宙多态，前文位于 `(TypeUniverse 1)` 的 `Drawable` 也可以直接放进标准库的 `(List Drawable)`。
