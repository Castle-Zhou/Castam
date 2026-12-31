# 0x01 Calamus 绑定、函数与模式匹配

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 顶层绑定与三槽位标注

在 Castam 中，顶层绑定写成 `x = 42` 或 `x: Int = 42`。在 Calamus 中，顶层绑定统一使用 `def`，支持两槽位（省略类型）和三槽位（显式类型）两种形式：

```clm
(def answer 42)
(def pi-approx Float 3.1415926)
(def {:x px :y py} {:x 1.0 :y 2.0})
```

与 Castam 一样，同一模块的顶层不允许对同一名称重复绑定，也不允许同名遮蔽。

将类型标注放在模式与值之间，而不是写成 `(def (x Int) 42)`，是为了避免与单参构造子模式 `(Ok n)` 发生语法碰撞。同时，`(the Type pat)` 本身是任意位置都合法的模式，因此既可用于嵌套模式内部给子变量标注类型，也可直接以两槽位写成 `(def (the Float pi-approx) 3.1415926)` 或 `[(the Float x) 3.14]`：

```clm
(def (the Float pi-approx) 3.1415926)

(match xs
  [(Cons (the Int h) t) (+ h (sum-list t))]
  [(Nil)                0])
```

如果需要将签名与定义分开，顶层可以使用两参数的 `declare`：

```clm
(declare answer Int)
(def answer 42)
```

> 提示：`declare` 永远只接受两个参数，且只能出现在顶层，不能放进函数体内部。

## 函数定义与 `defun`

函数是一等值，匿名函数用 `lambda` 构造：

```clm
(lambda [x y] (+ x y))
(lambda [(x Int) (y Int)] :returns Int (+ x y))
```

顶层定义函数通常使用 `defun`。它的函数体永远是单个表达式，支持三种等价的签名写法：

```clm
;; 1. 分离式：顶层 declare 配合无标注参数表
(declare add-one (-> [Int] Int))
(defun add-one [x] (+ x 1))

;; 2. 完整类型内联式（与 def 统一的三槽位）
(defun double (-> [Int] Int) [x] (* x 2))

;; 3. 多参内联速记式（参数表不是构造子模式，直接写 (name Type)）
(defun area [(w Float) (h Float)] :returns Float
  (* w h))
```

在 `defun` 的参数表中，`(w Float)` 表示带类型的参数绑定，不与构造子模式冲突。完整类型内联式与 `:returns` 不可同时出现，因为完整函数类型已经包含了返回类型。

需要显式传入隐式参数时，在调用处对称地使用 `(&implicit ...)`。需要部分省略时用 `_` 占位，也可按参数名传递（同一组内不能混写位置与命名参数）：

```clm
(append xs ys)
(append (&implicit Int _ 3) xs ys)
(append (&implicit :m 3) xs ys)
(map nums #(id (&implicit Int) %))
```

与 Castam 仅做单参应用的 `x |> f`（等价于 `f(x)`）不同，Calamus 的前缀管道 `(|> x step1 step2 ...)` 是首参数插入管道（Data-First）。

当某一步是调用形式 `(f arg2 arg3 ...)` 时，`|>` 会把上一步结果直接插入到该调用的第一个参数位，展开为 `(f prev arg2 arg3 ...)`，不需要像 Castam 那样写 section 占位符。当某一步是函数名或函数值（如 `length`、`(. str trim)`、`(lambda ...)`、`#(...)`）时，`|>` 直接把上一步结果作为唯一参数调用它，展开为 `(fn prev)`。

```clm
(|> raw-text
    (. str trim)
    (split-char #\,)
    length)

;; 等价于：
(length (split-char ((. str trim) raw-text) #\,))
```

> 提示：`|>` 只按语法形态区分上述两类步骤（裸标识符、`(. ...)` 投影、`(lambda ...)` 与 `#(...)` 视为函数值，其余圆括号列表一律做首参数插入）。如果某一步是求值后才返回函数的表达式（如 `(make-adder 10)`），写 `((make-adder 10))` 或 `#((make-adder 10) %)` 即可把它当作函数调用。

## 递归、`mutual`、`labels` 与 `loop`

Castam 用 `=` 与 `<-` 区分非递归与递归，用 `mutual { ... }` 显式包裹互递归。Calamus 保持相同的区分原则，防止在严格求值下构造出循环引用的值。

### 顶层递归与互递归

普通的 `def` 与 `defun` 都是非递归的。顶层自递归显式加上 `:rec` 修饰符（带有 `:decreases` 或 `:acc` 时自动视作 `:rec`）：

```clm
(defun :rec fact [(n Nat)] :returns Nat
  (match n
    [(Z)   (S Z)]
    [(S k) (* (S k) (fact k))]))

(def :rec id-nat (-> [Nat] Nat)
  (lambda [n]
    (match n
      [(Z)   Z]
      [(S k) (S (id-nat k))])))
```

`def :rec` 与 `mutual` 中的值绑定强制遵守语法值限制，右侧必须是 `(lambda ...)`，禁止构造类似 `(def :rec xs (Cons 1 xs))` 的堆上循环引用。

顶层互递归（包括互递归类型和互递归函数）显式放入 `mutual` 中：

```clm
(mutual
  (defun even-p (total (-> [Nat] Bool)) [n]
    (match n
      [(Z)   True]
      [(S k) (odd-p k)]))

  (defun odd-p (total (-> [Nat] Bool)) [n]
    (match n
      [(Z)   False]
      [(S k) (even-p k)])))
```

### 局部递归 `labels` 与 `loop`

局部绑定 `let` 默认是非递归的，允许安全遮蔽外层同名变量。需要局部单递归或局部互递归函数时，使用沿用自 Common Lisp 命名的 `labels`（单条即单递归，多条即互递归，体内不遮蔽外层同名函数）：

```clm
(defun sum-list (-> [(List Int)] Int) [xs]
  (labels
    [[go [(ys (List Int)) (acc Int)] :returns Int
       (match ys
         [(Nil)      acc]
         [(Cons h t) (go t (+ acc h))])]]
    (go xs 0)))
```

为了防止递归调用重复消费被捕获的受限资源，`labels`（以及 `let` 中的单条 `[:rec ...]`）捕获的所有自由变量必须满足 `Unrestricted`。需要在递归过程中传递 `linear` 或 `affine` 资源时，必须将其显式写成函数参数。

对于常见的单尾递归循环，标准库提供 `loop` 与 `recur` 语法。它的绑定项与 `let` 一致（支持两槽位和三槽位标注），等价于一个单函数 `labels` 加上初始调用：

```clm
(defun sum-list (-> [(List Int)] Int) [xs]
  (loop [[ys xs] [acc Int 0]]
    :returns Int
    (match ys
      [(Nil)      acc]
      [(Cons h t) (recur t (+ acc h))])))
```

> 提示：`let` 中也允许用 `[:rec f FnType (lambda ...)]` 写单条局部递归绑定，它会直接脱糖为 `labels`，并适用同样的自由变量 `Unrestricted` 检查。

## 局部绑定 `let`、`:else` 与 `:else!`

Calamus 用统一的顺序 `let` 替代 Castam 的 `let ... in` 与 `else` / `else!`。多个绑定按从上到下的顺序依次求值，同样支持两槽位与三槽位类型标注：

```clm
(let [[x 10]
      [y Int (+ x 20)]]
  (+ x y))
```

当左侧模式是可能失败的变体模式时，可以直接在绑定项尾部接 `:else` 或 `:else!`。`:else fallback` 在模式未命中时丢弃未命中值并直接返回 `fallback`。`:else! [p1 e1] [p2 e2] ...` 对未命中的剩余变体做穷尽模式匹配（等价于 `match`），享有完整的穷尽检查、索引类型精化与线性消费检查：

```clm
(defun parse-score [(s String)] :returns (Result Int String)
  (let [[(Ok n) (Result Int String) (parse-int s)
         :else! [(Err msg) (Err (string-append "parse failed: " msg))]]]
    (guard (>= n 0) :else (Err "negative")
      (guard (<= n 100) :else (Err "too large")
        (Ok n)))))
```

布尔早退使用 `guard`。多分支布尔判断使用 `cond`，强制要求最后一条为 `[:else fallback]`（如果该分支逻辑上不可达，可写 `[:else (absurd pf)]`）。

## 模式匹配与函数匹配子句

### `match` 与 `match*`

单值匹配使用 `match`，多值同时匹配使用独立的 `match*`：

```clm
(match s
  [(Circle r) (* 3.14 r r)]
  [(Rect w h) (* w h)])

(match* [a b]
  [[(Z)   (Z)]   True]
  [[(S x) (S y)] (eq-nat x y)]
  [[_     _]     False])
```

将单值与多值拆成 `match` 和 `match*`，是因为在允许纯圆括号替代方括号分组的规则下，`(match (f x) ...)` 中的单值调用 `(f x)` 会与多值列表 `(f x)` 发生碰撞。拆开之后，两者在任何括号形态下都零歧义，且多值匹配不需要构造临时元组。

在 `match*` 中，多列 QTT 检查同样生效，通配符 `_` 不能用于丢弃尚未消费的 `linear` 列。

### 常用模式组合子与记录模式

构造子模式始终带圆括号，如 `(Nil)`、`(Cons h t)`、`(Some x)`。

整体别名使用前缀 `(@ whole pat)`，如 `(@ whole (Cons h t))`。对于构造子模式与封闭记录模式，分支内部享有定义性等价 `whole ≡ pat`。QTT 路径追踪允许同时读取其中的 `Unrestricted` 子字段，但对 `linear` / `affine` 叶子强制 `whole` 与子绑定互斥消费。

范围、或与序列模式使用 `:keyword` 模式组合子 `(:range a b)`（无界端写 `_`，如 `(:range _ -1)`、`(:range 1 _)`）、`(:or p1 p2 ...)` 与 `(:seq a b (&rest rest))`。

与 Castam 组合模式默认开放不同，Calamus 的记录模式默认封闭，要求列出全部字段，防止遗漏消费其中的 `linear` 字段。

不可达分支在分支体写 `(impossible)`，由编译器验证该分支在类型索引下不可达。Calamus 不提供 `:when` 守卫。

```clm
(defun digit-p [(ch Char)] :returns Bool
  (match ch
    [(:range #\0 #\9) True]
    [_                False]))

(defun head-two [(xs (List Int))] :returns (Maybe Int)
  (match xs
    [(:seq a b (&rest _)) (Some (+ a b))]
    [_                    None]))
```

### 函数模式匹配子句 `:match` 与 `:match*`

在 Castam 中，可以直接用 `<|` 连接多个模式分支来定义函数。在 Calamus 中，`defun`、`labels` 与 `lambda` 均支持以 `:match`（单参）和 `:match*`（多参）直接编写多方程模式匹配函数：

```clm
(defun area (-> [Shape] Float) :match
  [(Circle r) (* 3.14 r r)]
  [(Rect w h) (* w h)])

(declare dec (-> [Nat] Nat))
(defun dec :match
  [(Z)   Z]
  [(S k) k])

(defun :rec eq-nat (-> [Nat Nat] Bool) :match*
  [[(Z)   (Z)]   True]
  [[(S x) (S y)] (eq-nat x y)]
  [[_     _]     False])

;; 匿名函数同样支持
(lambda :match*
  [[(Some x) _] x]
  [[(None)   y] y])
```

`:match` 与 `:match*` 分别等价于 `lambda` 配 `match` 或 `match*`，不需要额外核心机制。在表达力上，它与依值模式匹配树完全等价，同时保持每个顶层 S-expression 都是一个完整独立定义的 Lisp 结构特性。
