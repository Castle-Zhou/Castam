# 0xFF Castam 术语表与索引

## 术语

| 术语                     | 含义                                                 | 备注                                                        |
| ------------------------ | ---------------------------------------------------- | ----------------------------------------------------------- |
| 组合                     | 有序键值对 `{ l = v, ... }`                          | 结构类型。键顺序重要                                        |
| 键                       | 组合的成员名                                         | 组合是键值对                                                |
| 变体                     | `choice { l(A), ... }`                               | 多选一                                                      |
| 构造子                   | `Some`、`None`、`Cons` 等                            | `choice` 的标签                                             |
| `newtype`                | 给组合或 `choice` 名义身份。构造子前让构造子全局唯一 | 运行时无额外包装                                            |
| `mutual`                 | 顶层互递归定义块（也可作返回组合的表达式）           | `mutual { ... }`、`c = mutual { ... }`                      |
| `total`                  | 函数对所有输入都正常产生结果的保证                   | 普通函数类型不作此承诺                                      |
| `refinement`             | 类型 + 谓词，用依赖组合表达                          | `{ value: A, proof: P(value) }`                             |
| 组合展开更新             | `{ ...base, k = v }`                                 | 不可变记录更新，仅允许首项单次 `...`                        |
| 依赖组合                 | `{ n: Nat, xs: Vect(n, A) }`                         | Sigma / existential                                         |
| 索引族                   | 用值索引的类型，如 `Vect(n, A)`、`Fin(n)`            | 索引运行时擦除                                              |
| 类型层                   | 编译期，类型、索引、证明、类型级计算                 | 不进入运行时                                                |
| 值层                     | 运行期，值、函数调用、`World(M)(s)` 令牌             | 进入运行时，除非 `erase`                                    |
| 多重性                   | 值在运行时能用多少次                                 | 默认、`affine`、`linear`、`erase`                           |
| `affine`                 | 最多一次，可丢弃                                     | `World(M)(s)` 令牌                                          |
| `linear`                 | 恰好一次，不可丢弃                                   | 文件、锁等资源                                              |
| `erase`                  | 运行时不存在                                         | 类型参数、索引、证明                                        |
| `Unrestricted(A)`        | `A` 的每个运行时值都可以自由复制和丢弃               | 内核结构判定，证明擦除，用户不能写 `impl`                   |
| 擦除                     | 类型 / 索引 / 证明 / `erase` 值不进入运行时          | 见 0x0F                                                     |
| 神谕类型                 | 运行时提供实现或编译器内置的类型                     | `Int`、`Float`、`Int32`、`Float32`、`Equal`、`World(M)(s)`  |
| `oracle` 声明            | 标记实现来自运行时、FFI 或内建的右值标记             | `Name: Type = oracle` 或分离 `Name = oracle`                |
| FFI                      | 通过 oracle 声明与 `.ffi.ctm` 绑定接入宿主实现       | 见 0x12                                                     |
| 不透明神谕类型           | 签名以宇宙结尾的 oracle 类型                         | 没有构造子，通常由运行时句柄表示                            |
| 宿主适配器               | 效果型 FFI 在宿主运行时的实现函数                    | 按 `library` 和 `symbol` 注册                               |
| `World(M)(s)` 令牌       | `affine World(M)(s)`                                 | 独占状态令牌，状态索引运行时擦除                            |
| `IO`                     | `affine IO` 环境/并发能力令牌                        | 不可复制。`os.start` 发放根能力。值签名写 `affine IO`       |
| 类型参数                 | `List(A)` 的 `A`                                     | 类型层                                                      |
| 值参数                   | `inc(x)` 的 `x`                                      | 值层                                                        |
| 类型级参数               | `Vect(n, A)` 的 `n`                                  | 类型层，可以是 `Nat`                                        |
| 接口                     | `interface (A: Type) => { ... }`                     | 一组方法的组合类型                                          |
| 实例 / 实现              | `impl Eq(Int) = { ... }`                             | 接口组合值                                                  |
| 定义性等式               | 内核通过归约与 η 自动判断的等式                      | 记作 `≡`，`Refl` 依赖它                                     |
| 命题等式                 | `Equal(x, y)` 表示 `x` 等于 `y` 的命题               | 需要程序提供证明                                            |
| `Equal`                  | 命题等式 `Equal(x, y)`                               | 内建神谕类型（类型构造器），不是 `Eq` 接口，构造子为 `Refl` |
| `Refl`                   | `Equal(x, x)` 的证明                                 | 构造子。构造时要求两边定义性相等                            |
| `cong`                   | 等式两边套函数                                       | congruence，同余                                            |
| `sym`                    | 交换等式两边                                         | symmetry，对称                                              |
| `trans`                  | 连接两条等式                                         | transitivity，传递                                          |
| `rewrite`                | 用等式改写目标                                       | `rewrite(proof, expr)` 或顺序块 `rewrite { p1, ..., x }`    |
| `Dec`                    | 可判定。`Yes(proof)` / `No(contra)`                  | 不是 `Bool`                                                 |
| `impossible`             | 不可能分支的标记                                     | 编译器检查分支不可达                                        |
| `Rel`                    | 类型上的递归关系                                     | `total ((A, A) -> Type)`                                    |
| `Acc`                    | 沿某个关系不会无限递归的证据                         | `Acc(R, x)`，支持多参数，定义性证明无关                     |
| `WellFounded`            | 关系中的所有值都可访问                               | `total ((x: A) -> Acc(R, x))`                               |
| `wfRec`                  | 一般良基递归器                                       | 经 `wfRecAcc` 对 `Acc` 归约，支持多参数                     |
| `wfRecUnfold`            | `wfRec` 单步展开定理                                 | 零公理库定理，依赖 `Acc` 定义性无关                         |
| `measureRec`             | 自然数度量递归器                                     | 由 `wfRec` 派生                                             |
| `LexNat`                 | 二元自然数严格字典序关系                             | 配套 `lexLeft`、`lexRight`、`wfLexNat`                      |
| `proof` 块               | 函数后置条件/良基终止证明块与构造子擦除证明尾部      | `proof fn = { ... }`、`Ctor(...) proof { ... }`             |
| 视图                     | 携带观察结果及其与原值关系的值                       | `Parity(n)`                                                 |
| 覆盖函数                 | 为每个输入构造一个视图值                             | `parity: (n: Nat) -> Parity(n)`                             |
| `Actor`                  | 并发计算单元                                         | `Actor(M)` 是可复制的发送句柄                               |
| `Join`                   | actor 的线性结束句柄                                 | `Join(S)` 恰好使用一次，取回最终状态                        |
| `Sender` / `Receiver`    | 通道的仿射发送/接收端点                              | 任一端点关闭后另一端返回 `Closed`                           |
| `mailbox`                | `actor` 的消息队列                                   | 容量由运行时配置，按入队顺序处理，满时发送阻塞              |
| 模块                     | 一个 `.ctm` 文件                                     | 文件名是模块名                                              |
| `export` / `export impl` | 导出值和实现                                         | 模块最后                                                    |
| `import` / `import impl` | 导入值和实现                                         | `库:路径` 或相对路径字符串                                  |
| `project.ctm`            | 项目清单                                             | 根目录、库、入口                                            |
| `castam`                 | Castam 的统一命令行工具                              | `run`（运行）、`check`（静态检查）、`repl`、`fmt` 与 `lsp`  |

## 关键字

Castam 的语法关键字共 25 个，全部为纯小写单词。它们不能作为变量或参数绑定名（也不可以顶层重定义），但可以用作组合的字段键和投影键（如 `{ as = 1 }`、`r.as`）。模块由 `.ctm` 文件与 `project.ctm` 清单描述，没有 `module` 语句，`module` 不是关键字。

| 关键字                        | 用途                            | 示例                                            |
| ----------------------------- | ------------------------------- | ----------------------------------------------- |
| `import`                      | 导入模块值；配 `impl` 导入实现  | `import("std:map")`、`import impl "std:map"`    |
| `export`                      | 导出值；配 `impl` 重导出实现    | `export { Color }`、`export impl "src/color"`   |
| `choice` / `newtype`          | 变体类型 / 名义包装与唯一构造子 | `Maybe = (A: Type) => choice { Some(A), None }` |
| `interface` / `impl`          | 接口声明 / 实例与模块实例声明   | `impl Eq(Int) = { eq = eqInt }`                 |
| `oracle`                      | 顶层绑定右值来源标记            | `cSqrt: Float -> Float = oracle`                |
| `mutual` / `total`            | 互递归块 / 函数正常返回保证     | `mutual { ... }`、`total (Nat -> Nat)`          |
| `if` / `then` / `else`        | 条件表达式                      | `if b then x else y`                            |
| `match`                       | 单值或多值模式匹配              | `match (x) { @Some(v) => v, @None => 0 }`       |
| `let` / `in` / `where`        | 模式绑定 / 局部组合打开         | `let x = 1 in x`、`x where { ... }`             |
| `do`                          | 令牌穿线块                      | `do (io) { ... }`                               |
| `as`                          | 类型标注 / newtype 转换         | `x as Int`                                      |
| `affine` / `linear` / `erase` | 多重性                          | `affine World(M)(s)`                            |
| `proof`                       | 函数证明块与构造子擦除证明尾部  | `proof f = { decreases = n => n }`              |
| `rewrite`                     | 等式改写与顺序改写块            | `rewrite(p, x)`、`rewrite { p, x }`             |
| `decide`                      | 用 `Dec` 判定器在编译期交出证明 | `decide(decLess(2, 5))`                         |
| `impossible`                  | 不可能分支                      | `(@Refl) => impossible`                         |

### 相关内建名称与概念（非关键字）

| 名称或概念                      | 说明                                                               |
| ------------------------------- | ------------------------------------------------------------------ |
| `TypeUniverse`                  | 宇宙层级构造器，`TypeUniverse(i): TypeUniverse(S(i))`              |
| `Type`                          | `TypeUniverse(0)` 的简写                                           |
| `Equal` / `Refl`                | 等式类型与等式证明构造子，证明在类型检查时定义性无关               |
| `ensures` / `acc` / `decreases` | 顶层 `proof` 块内的子句标签，非全局关键字，出了块仍可作普通标识符  |
| `Cast`                          | 总能成功的显式类型转换接口，如 `Cast(Int, Int32)`                  |
| `Show`                          | 字符串表示接口，`show: (A) -> String`                              |
| 固定宽度整数                    | `Int8`..`Int64`、`UInt8`..`UInt64`；转换按位截断或扩展             |
| 累积                            | 低层类型可直接用作更高层类型，如 `A: TypeUniverse(i)` 可用于更高层 |
| `_`                             | 通配符 / section 参数，如 `(@Cons(_, cdr))`                        |

## 语法速查

### 绑定

```ctm
x = 1                 // 非递归；RHS 同名从外部找
f <- (@Z) => 0        // 递归；RHS 同名指向自身
x: Int = 1            // 类型标注
```

### 函数

```ctm
inc: (Int) -> Int = (x) => x + 1
id: <A: Type>(A) -> A = <A>(x) => x
add: (Int, Int) -> Int = (x, y) => x + y
totalInc: total (Int -> Int) = (x) => x + 1 // 显式标注；此处也能自动推断
```

### 组合

```ctm
Person = { name: String, age: Int }
p = { name = "ham", age = 3 }
p.name
```

### 组合展开更新

```ctm
p2 = { ...p, age = 4 }
```

### 变体

```ctm
Maybe = (A: Type) => choice { Some(A), None }
x: Maybe(Int) = Some(3)
```

### 模式

```ctm
(@Some(x)) => x
(@Cons(car, cdr)) => car
(@{ @Some(x) = value, next }) => x
@{ a = x, y } = p
```

### 分支和管道

```ctm
value |> f

(@Some(x)) => x
<| (@None) => 0
```

### 多重性

```ctm
affine World(M)(s)
linear File
erase Nat
```

### 接口

```ctm
Eq = interface (A: Type) => { eq: (A, A) -> Bool }
impl Eq(Int) = { eq = eqInt }
```

### 互递归

```ctm
mutual {
  Binder = { ty: CoreTerm }

  CoreTerm <- choice { Leaf(Int), Pi(List(Binder), CoreTerm) }

  even: total (Nat -> Bool)
  even <- @Z => True <| @S(k) => odd(k)

  odd: total (Nat -> Bool)
  odd <- @Z => False <| @S(k) => even(k)
}
```

### 证明与契约

```ctm
Parity: Nat -> Type = (n) => choice {
  Even(half: Nat) proof { Equal(plus(half, half), n) },
  Odd(half: Nat) proof { Equal(S(plus(half, half)), n) }
}

(@Even(h) proof { p }) => ...

proof f = {
  decreases = (n) => n,
  ensures: Equal(result, n) = lemma
} where {
  lemma = ...
}
```

### 模块

```ctm
color = import("src/color")
@{ Color } = import("src/color")
import impl "src/color"

export { Color }
export impl "src/color"
```

## 章节索引

| 编号   | 章节               |
| ------ | ------------------ |
| `0x00` | 值与类型           |
| `0x01` | 函数               |
| `0x02` | 组合               |
| `0x03` | 变体与模式匹配     |
| `0x04` | 递归               |
| `0x05` | 泛型               |
| `0x06` | 错误处理           |
| `0x07` | 分支与控制流       |
| `0x08` | 接口与重载         |
| `0x09` | 依赖类型与索引族   |
| `0x0A` | 函子、应用式与单子 |
| `0x0B` | 数组               |
| `0x0C` | 神谕与状态机       |
| `0x0D` | 模块与工程化       |
| `0x0E` | 证明与等式         |
| `0x0F` | 编译与运行时表示   |
| `0x10` | 良基递归           |
| `0x11` | 视图与依值递归     |
| `0x12` | FFI 与宿主嵌入     |
| `0xFC` | 最佳实践           |
| `0xFD` | 测试与纯模型       |
| `0xFE` | 标准库 API         |
| `0xFF` | 术语表与索引       |
