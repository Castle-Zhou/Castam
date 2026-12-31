# 0x03 Calamus 行多态、多参接口与错误处理

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 行多态记录与缺失约束

在 Castam 中，所有组合类型都是封闭的，键的集合和顺序固定。Calamus 在普通非依赖记录上引入了行多态（row polymorphism），用 `(&row r)` 表示“其余未知字段”：

```clm
(defun move
  [(&implicit (r Row))
   (obj {(x Float) (y Float) (&row r)})
   (dx Float)
   (dy Float)]
  :returns {(x Float) (y Float) (&row r)}
  (rec-upd obj
    :x (+ (. obj x) dx)
    :y (+ (. obj y) dy)))

(def player {:name "hero" :x 0.0 :y 0.0 :hp 100})
(def moved  (move player 1.5 -0.5))
```

`move` 可以接受任何至少包含 `x: Float` 和 `y: Float` 字段的记录，并保留其余全部字段的精确类型返回。

行多态遵守缺失约束（Lacks Constraint），行尾 `r` 静态保证不包含已经显式列出的字段（如 `r \ x` 且 `r \ y`），彻底禁止重复字段，与 Castam 禁止重名键的语义一致。行多态也只适用于普通非依赖记录，依赖记录（如模块导出记录或存在依赖字段）保持封闭。

## 记录纯更新 `rec-upd` 与线性置换 `rec-swp`

由于 Calamus 是纯函数式语言，更新记录不会原地修改原值，而是返回新记录。

`(rec-upd rec :k1 v1 :k2 v2 ...)` 返回更新后的新记录，静态禁止覆写 `linear` 字段，因为覆写等于丢弃旧值。

`(rec-swp rec :k v)` 用于置换可能包含 `linear` 资源的字段，返回记录 `{(result old-val) (rec updated-rec)}`。它复用与 Castam 相同的 `:result` 返回字段约定。

## 行多态下的 QTT 安全性与开放记录模式

如果一个函数丢弃了未知行尾 `r`，而调用方传入的记录中恰巧藏有一个 `linear` 字段，线性资源就会被静默丢弃。

为了防止这类泄漏，未加约束的 `(&row r)` 在 QTT 检查中会为局部变量贡献一条合成的 `linear` 尾叶 `obj.<row>`。加上内核密封约束 `(&where (Droppable r))` 时，尾叶降为 `affine`。加上 `(&where (Unrestricted r))` 时，尾叶才降为无限制。行多态局部变量同样享有叶级路径移动追踪，因此 `(. obj x)` 只读取 `x` 字段，不提前消费整条记录。

独立字段访问器 `.x` 只读取 `x` 并丢弃行尾 `r`（从不复制整条记录），因此它精确要求 `(&where (Droppable r))`，允许 `default`、`erase` 与 `affine` 字段安全释放，但严禁丢弃 `linear` 字段。从函数参数的多重性来看，对参数更克制的函数可以安全传入期待更宽松函数的位置（只消费一次的 `linear` 参数函数可以传给期待 `affine` 或无限制参数的位置，最多用一次的 `affine` 参数函数也可以传给期待无限制参数的位置）。因此 `.x` 可以直接传给 `map` 等高阶函数：

```clm
(|> points
    (map .x)
    (filter #(> % 0.0))
    (foldl 0.0 add))
```

如前面所述，记录模式默认封闭。有了行多态后，需要忽略其余字段时显式写 `{:x a (&row _)}`（自动检查被忽略的字段全满足 `Droppable`），需要把剩余字段打包成新记录继续使用时写 `{:x a (&row rest)}`：

```clm
(let [[{:x px (&row _)}    player]] px)
(let [[{:x px (&row rest)} player]] {:x (+ px 1.0) :rest rest})
```

> 提示：`Unrestricted` 与 `Droppable` 都是内核密封特性，由编译器根据类型结构自动判定，用户不能手动写 `defimpl`，也不能由外部声明伪造。

## 多参接口与全局 Coherence

Calamus 的接口定义 `definterface` 与 `defdata` 保持对称骨架，原生支持多参数接口：

```clm
(definterface Eq [(A Type)]
  (eq (-> [A A] Bool)))

(definterface Collide [(A Type) (B Type)]
  (collides-p (-> [A B] Bool)))
```

接口实现使用固定槽位的 `defimpl`，即使没有隐式参数或前置约束也保留空的 `[]` 槽位：

```clm
(defimpl [] (Eq Shape)
  (defun eq [a b] ...))

(defimpl [(&implicit (A Type)) (&where (Eq A))] (Eq (List A))
  (defun eq [xs ys] ...))
```

与 Castam 一样，Calamus 坚持全局实例一致性（Coherence），调用点**不支持**手动覆盖接口字典，以保证 `Map`、`Set` 等依赖全局唯一 `Ord` 的数据结构不变量不被破坏。

针对多参接口，包级孤儿检查升级为有序覆盖局部类型规则（Rust RFC 2451）。编写 `(defimpl ... (Iface T1 T2 ...))` 时，实现要么位于定义 `Iface` 的包内，要么位于参数列表中第一个被局部类型覆盖的非变量位置所在的包内。Castam 与 Calamus 跨语言共享同一套全局包 ID。

## `&key` 命名参数与 `&rest` 变参

当业务确实需要自定义策略（例如自定义排序比较器，而不应破坏全局 `Ord`）时，沿用 Common Lisp 习惯使用命名可选参数 `(&key ...)`。每个关键字参数都必须给出默认值，因此在函数体内直接拿到声明的类型本身，不会暗中套上一层 `Maybe`。如果某个参数确实需要表达“调用方未传入”，只需显式把类型声明为 `Maybe`，默认值写 `None`。

采用多参内联速记写法时，`&key` 里的每一项都是三槽位 `(参数名 类型 默认值)`，和 `def`、`let` 的三槽位标注保持同一节奏。下面的 `format-int` 中，`Decimal`、`None`、`#\Space` 就是三个参数的默认值：

```clm
(defun format-int
  [(n Int)
   (&key (base IntBase Decimal)
         (width (Maybe Int) None)
         (pad Char #\Space))]
  :returns String
  ...)

(format-int 255 :base Hex :width (Some 8) :pad #\0)
(sort xs :by reverse-compare)
```

如果改用顶层 `declare` 与 `defun` 分离的写法（或者把完整函数类型内联在参数表之前），默认值表达式不会写进类型里。类型中的 `&key` 只写二槽位 `(参数名 类型)`，默认值则落在 `defun` 参数表的二槽位 `(参数名 默认值)` 中：

```clm
(declare format-int
  (-> [Int (&key (base IntBase) (width (Maybe Int)) (pad Char))]
      String))

(defun format-int [n (&key (base Decimal) (width None) (pad #\Space))]
  ...)
```

需要接受运行时不定数量的同构参数时，使用 `&rest`。内联速记写作 `(&rest (xs Type))`，分离式则在类型里写 `(&rest Type)`（需要依赖该列表时在 `pi` 中写作 `(&rest (xs Type))`），`defun` 参数表里直接写 `(&rest xs)`，函数体内 `xs` 的静态类型为 `(List Type)`：

```clm
(declare sum-all (-> [(&rest Int)] Int))
(defun sum-all [(&rest xs)] ...)
```

同一个函数禁止混用 `&key` 与 `&rest`。

> 提示：`&rest` 参数在调用点打包为 `(List Type)`，`&key` 参数在调用点补齐默认值。一等函数值本身不携带隐式变参或关键字缺省，因此 `&key` 与 `&rest` 只出现在具名函数的 `declare` 与 `defun` 签名中。需要把这类函数作为高阶参数传入时，用短匿名函数包一层即可，例如 `#(format-int % :base Hex)`。

## 三层错误处理与静态 Restart

在 Castam 的错误分层基础上，Calamus 将错误处理整理为三层，全部与 QTT 线性资源兼容，不引入代数效应或定界续延。

越界、除零、空表 `car` 等契约级错误，在编译期通过依赖类型（`Fin`、`NonEmpty`、`(&proof ...)`）彻底消除。常规可预期失败返回 `Result`、`Maybe` 或自定义 `defdata`，在调用侧配合 `let` 的 `:else` 与 `:else!` 做穷尽处理。

当批处理或解析流程遇到坏数据，希望由调用方决定跳过、替换默认值还是中止而不立刻展开调用栈时，可以将恢复选项建模为普通 `defdata`，通过 `&key` 策略回调传入（相当于静态化的 Common Lisp Restart）：

```clm
(defdata CsvRestart []
  (SkipRow    [])
  (UseDefault [Int])
  (Abort      [String]))

(defun load-all
  [(lines (List String))
   (&key (on-error (-> [Nat String] CsvRestart)
                   (lambda [_ msg] (Abort msg))))]
  :returns (Result (List Int) String)
  ...)
```

与动态 Lisp 的 Condition/Restart 相比，这种写法由编译器穷尽检查所有恢复选项，不会在运行时触发不存在的 restart，也不涉及调用栈展开。
