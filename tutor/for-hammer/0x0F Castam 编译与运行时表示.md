# 0x0F Castam 编译与运行时表示

## 类型层和值层

Castam 在编译时分类型层和值层。

类型层在编译期，负责类型、索引、证明、类型级计算。值层在运行期，负责真正的值和函数调用。

类型层的东西不进入运行时。`Vect(3, Int)` 的类型 `Int` 和索引 `3`、`Fin(3)` 的索引 `3`、`Equal(x, y)` 的证明，运行时都看不到。值层的东西会进入运行时，除非显式 `erase` 擦除。

类型级计算是纯的、total，不构造 `World(M)(s)` 令牌。`World(M)(s)` 只在值层出现。

## 求值与归一化

运行时采用严格求值。函数调用先求值函数和参数，`let` 先求值右侧，构造子和组合的负载按顺序求值。创建函数值时不执行函数体。

`if` 和 `<|` 只求值选中的分支，`&&` 和 `||` 短路。被 `erase` 的参数不参与运行时求值。

类型级计算按需归约。能够继续归约的表达式按需要展开。无法继续归约的中性表达式保持原样。total 保证归约会结束，求值策略不会改变它是否结束。

## 擦除

前面几章已经分散讲过擦除，这里收在一起。

类型参数运行时不存在：

```ctm
id: <A: Type>(A) -> A
```

`A` 只用于类型检查，`id(1)` 运行时只传 `1`。

类型索引也擦除：

```ctm
Vect(3, Int)
```

`3` 和 `Int` 不占运行时空间，值只有 `Nil` / `Cons`。

宇宙层级也不进入运行时。`TypeUniverse(i)` 只在类型检查时用来分层，运行时没有层级信息。

证明也擦除：

```ctm
plusComm: (n: Nat, m: Nat) -> erase Equal(plus(n, m), plus(m, n))
```

`plusComm` 在编译期检查，运行时没有这个值。

`total` 属性也只用于编译期检查。普通函数和 total 函数的运行时表示相同，函数值上不需要额外的 total 标记。

`erase` 值参数运行时也不存在：

```ctm
lengthVect: total (<A: Type, n: erase Nat>(Vect(n, A)) -> Nat)
```

`n` 只用于类型，运行时不需要。

与之相对的是，普通值参数或 `affine` / `linear` 的值在运行时存在。对 `affine World(M)(s)` 令牌来说，它的运行时是句柄。

## `choice` 的运行时表示

多分支 `choice` 需要 tag：

```ctm
Maybe = (A: Type) => choice { Some(A), None }
```

`Maybe(Int)` 运行时：

```text
None    -> tag 0
Some(x) -> tag 1, payload x
```

单分支不需要 tag：

```ctm
Wrap = (A: Type) => choice { Mk(A) }
```

`Wrap(Int)` 只表示 payload。零分支 `choice {}` 没有运行时表示，因为值不存在。

`newtype choice` 和普通 `choice` 布局相同，类型身份只在类型层。

## 组合的运行时表示

组合按键的顺序布局：

```ctm
Person = { name: String, age: Int }
```

`name` 在前，`age` 在后。后面的键可以依赖前面的键：

```ctm
SizedVect = (A: Type) => { n: Nat, vec: Vect(n, A) }
```

`n` 是运行时键，占一个 `Nat`，但 `vec` 的索引 `n` 被擦除，不占额外空间。

被 `erase` 的键不占空间：

```ctm
{ n: erase Nat, xs: Vect(n, A) }
```

这里 `n` 只在类型里用，运行时不存。

组合 eta 如 `{ l = r.l }` 和 `r` 运行时相同。组合由它的投影唯一决定。`{ name = r.name, age = r.age }` 和 `r` 是同一个值，运行时布局也相同。

## `newtype` 的运行时表示

`newtype` 组合和底层组合布局相同：

```ctm
A = newtype { q: Int, r: Int }
```

`A` 运行时就是两个 `Int`，没有额外包装。`{ q = 1, r = 2 } as A` 和底层组合的表示一样。

`newtype choice` 和普通 `choice` 布局相同。类型身份只在类型层，运行时不需要 tag 之外的标记。

`as` 是零成本转换。它只影响类型检查，不改变运行时表示。

## `World(M)(s)` 的运行时表示

`World(M)(s)` 的状态索引 `s` 在运行时擦除。`affine World(M)(s)` 的令牌本身是运行时句柄，表示当前的外部世界状态。

`affine` 检查在编译期完成。运行时不需要引用计数，也不需要检查“这个令牌有没有被用过”。

操作映射到后端的系统调用或指令序列。`|>` 是顺序，`<|` 是分支。

## 并发的运行时表示

`Actor(M)` 的状态、`mailbox`、`Sender(A)` / `Receiver(A)` 的消息队列由运行时管理。消息是运行时值，`actor`、`channel` 端点和线性 `Join` 句柄也是运行时值。

`affine IO` 是编译期检查的环境能力令牌，没有状态索引，运行时可以擦除为零大小或权限见证，不需要保存资源状态。

`actor` 的调度、`mailbox` 的顺序、`channel` 的阻塞由后端决定。类型检查器只看签名。

## 运行时接口层

解释器和编译器通过统一的运行时 backend 接口访问宿主能力，不直接依赖某一种实现语言。当前参考解释器的 backend 由 Common Lisp 实现，接口包含四类契约：

- **值表示**：字面量转换为 `Int`、`Float`、`String`、`Char` 等运行时值；布尔构造与条件判读、值格式化、运行时值相等比较由 backend 负责；
- **神谕与 FFI**：解析并调用内建 oracle primitive，调用纯 FFI 或带效果令牌的 FFI oracle，并维护效果型 FFI 的宿主适配器；
- **效果与句柄**：创建 `affine IO` 见证、创建并校验 `OSWorld(M)(s)` 句柄；被丢弃的仿射值通过 release 操作释放其内部句柄和通道端点；
- **调度与求值**：从擦除后的程序项进入运行时调度器执行，延续严格求值、分支只求值选中项、`erase` 参数不求值以及 continuation 挂起/恢复语义。

backend 接口只服务值层执行。类型检查、内核转换检查和类型级归约不经过它；纯 FFI 的 `purity = "pure"` 也不因为经过 backend 就获得类型级归约能力。

## 擦除的代价

擦除省空间，但有时要用时间换。

`lengthVect` 的 `n` 被擦除，运行时只能沿 `Nil` / `Cons` 重新数长度，O(n)：

```ctm
lengthVect: total (<A: Type, n: erase Nat>(Vect(n, A)) -> Nat)
```

`SizedVect` 把 `n` 留在组合里，`size` 直接读 `n`，O(1)，但每个值多存一个 `Nat`。

证明擦除不占运行时空间，但编译期检查证明有成本。

## 编译流程

编译器大概做这些事。

1. 类型检查。
2. 归一化类型级表达式。
3. 擦除分析，确定哪些类型、索引、证明、`erase` 参数不进入运行时。
4. 交给后端生成代码。
