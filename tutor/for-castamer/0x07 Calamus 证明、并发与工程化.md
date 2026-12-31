# 0x07 Calamus 证明、并发与工程化

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 证明、良基契约与重写

Calamus 沿用 Castam 的 0 维集合层等式理论、UIP 与定义性证明无关，所有 `erase` 与 `Equal` / `Acc` 证明在编译期完全擦除，不产生运行期开销。

在语法上，证明相关形式保持对称分工。构造子定义与模式尾部统一使用 `(&proof ...)`。函数的良基递减与后置契约既可以写在 `defun` 头部（`:decreases`、`:acc`、`:ensures`），也可以作为顶层独立块 `(defproof fn :acc ... :ensures ... :where [...])`。

可判定命题求值继承 Castam 的 `(decide expr)`，在编译期求值 `(Dec P)` 并由内核复查，遵循动态载荷擦除规则（数据见证保留，证明擦除）。等式重写分为二元核心形式 `(rewrite pf expr)` 与顺序重写宏 `(rewrite* [p1 p2 ...] expr)`，避免纯 `(...)` 宏展开时与单个复合证明调用产生歧义。多步等式链由 Layer 1 宏 `calc` 表达。

```clm
(declare plus-comm
  (pi [(n Nat) (m Nat)]
    (erase (Equal (+ n m) (+ m n)))))

(defun :rec plus-comm [n m]
  (match n
    [(Z)   (sym (plus-right-zero m))]
    [(S k) (calc (+ (S k) m)
             :step (S (+ k m))  :by Refl
             :step (S (+ m k))  :by (cong S (plus-comm k m))
             :step (+ m (S k))  :by (sym (plus-right-succ m k)))]))

(defproof nat-to-bin
  :decreases (lambda [n] n))
```

## 并发、Actor 与 GADT 一次性回信

Calamus 复用 Castam 共享运行时 `libcastam_rt.a` 的并发调度与 Perceus ST/MT 引用计数切换。跨线程传递 `Unrestricted` 值通过 `MarkShared` 零深拷贝共享，传递 `linear` / `affine` 资源直接 Move 交接。

在 Castam 线性消息守恒（向已停止 Actor 发送消息返回 `(Closed (linear M))`，`actor-join` 返还最终 `linear S` 状态）的基础上，Calamus 利用原生 GADT 与 `linear (Oneshot R)` 表达强类型异构 RPC：

```clm
;; 按返回值类型 R 索引的请求 GADT
(defdata CounterReq [(R Type)]
  (Inc [Int] :returns (CounterReq Unit))
  (Get []    :returns (CounterReq Int)))

;; 单构造子 RPC 信封：确保 actor-ask 遇到 (Closed env) 时可唯一拆包释放 Oneshot
(defdata RpcEnv [(Req (-> [Type] Type))]
  (MkRpcEnv
    [(&implicit (R Type))
     (&where (Droppable (Req R)))
     (req (Req R))
     (reply (linear (Oneshot R)))]))

;; Actor 主循环：linear Mailbox 配合带外停机排空队列，尾递归由 CIR TRO 编译为 O(1) 栈循环
(defun :rec counter-loop
  [(state Int) (self (linear (Mailbox (RpcEnv CounterReq))))]
  :returns Int
  (match (recv-or-stop self)
    [(Drained)
     state]
    [(Got (MkRpcEnv req reply) self)
     (match req
       [(Inc n) (let [[_ (reply-once reply unit)]]
                  (counter-loop (+ state n) self))]
       [(Get)   (let [[_ (reply-once reply state)]]
                  (counter-loop state self))])]))
```

在 `match req` 的每一条分支中，内核 QTT 都会静态强制精确调用一次 `reply-once` 并给出 GADT 精化后的返回类型。邮箱句柄 `self` 为 `linear`，避免提前丢弃邮箱而泄漏队列中等待回复的 `Oneshot`。

标准库同步提供三个并发原语与宏。`(actor-ask actor Get)` 提供单行类型安全同步 RPC。`(select [(:recv ch-a m) ...] [(:after-ms 500) ...])` 是由 RTS 原语配合宏实现的多路复用，在每条分支中自动重新绑定所有未命中的线性/仿射通道与 `io`，防止资源遗失。`(with-scope [scope rt] ...)` 提供结构化并发作用域，子任务句柄具线性约束，离开作用域前必须 `await` 或发起协作式 `cancel`（通知子任务完整走完清理路径，绝不抢占式强杀蒸发 `linear` 资源）。

## 模块系统、声明文件与 FFI 边界

Calamus 沿用 Castam “1 文件 = 1 模块”的简单规则，不使用 Common Lisp 的 `defpackage` / `in-package`。项目配置 `project.clm` 是纯 S-expression 记录字面量 `{:name "my-app" :version "0.1.0" :src "src" :deps {...}}`，源文件 `src/net/http.clm` 自动对应模块路径 `"my-app:net/http"`（同包支持相对路径 `"./http"`）。

模块图分为两层严格无环 DAG。运行期导入无环，宏与阶段导入 `(:import-macro ...)` / `(import-syntax ...)` 更严格指向已编译的纯模块，且绝不链接进运行期二进制。

每个文件至多包含一个 `(:export expr)`，可导出单个值、函数、类型，或导出一个封闭记录：

```clm
(def map (import "std:map"))
(def {:parse parse-int (&row _)} (import "std:int"))
(:import-impl  "std:map")
(:import-macro "std:control" [cond guard loop when-some])
(def-syntax {:syntax-list (&row _)} (import-syntax "std:syntax"))

(:export       {:Shape :area :append :move})
(:export-macro [when-some])
```

因为公开 `defdata` 的构造子挂在类型名下（`(. Expr Var)`），导出方只需导出类型名即可，同模块多个类型含重名构造子不会触发记录重名字段冲突。聚合模块重新导出子模块记录（如 `(:export {:parser :ast})`）后，调用方直接使用链式投影 `((. mylib parser parse) src)`。

外部信任边界严格隔离在三类文件中。

`.clm` 是普通源码文件，在宏展开之后静态检查严禁出现 `deforacle`。

`.d.clm` 是可选的接口声明文件，也是唯一允许书写 `deforacle` 的位置，例如 `(deforacle Device Type)`、`(deforacle device-open (-> [String (affine IO)] {(device (linear Device)) (io (affine IO))}))`。它完整继承 Castam D7 健全性护栏，禁止 `deforacle` 构造 `Equal`/`Acc`/`Unrestricted`/`Droppable` 证据，纯 FFI 仍非 `total` 且不参与类型级归约，不透明外部类型默认既非 `Unrestricted` 也非 `Droppable`。

`.ffi.clm` 是纯 S-expression 记录清单，使用 `:keyword` 枚举校验目标平台、ABI、纯度、参数表示、`:borrowed` / `:owned` 所有权与外部句柄析构函数。依托 Perceus RC 对象不移动的特性，借用参数无需 GC pin 即可直连 C ABI。

## 文档注释与工具链

多行文档注释使用可嵌套的 `#|: ... |#`，内容复用 Castam 的 Markdown 与结构化 `@tag` 规范，并支持 `calamus test --doc` 验证文档示例代码块：

````clm
#|:
计算平面几何图形的面积。

@param s 待计算的几何图形
@returns 非负面积值
@time-complexity O(1)
@example
```clm
(area (Circle 1.0)) ; => 3.14
```
|#
(defun area (-> [Shape] Float) :match
  [(Circle r) (* 3.14 r r)]
  [(Rect w h) (* w h)])
````

依托无环模块 DAG、纯血无隐式 IO 与可重放的沙盒宏，工具链层面一等支持增量 `check`、精确依赖图 `test --affected`、`--format=json` 结构化诊断，以及支持 `:expand`（单步宏展开）、`:stage`（查看 Layer 2 生成代码）与 `:hole` / `:split` 的交互式 REPL。

## 与 Castam 的双向零成本互操作

Calamus 与 Castam 共享同一套 `CIR` → `CIR-RC`（Perceus RC）→ C 后端与 `libcastam_rt.a` 运行时。两门语言使用相同的对象头、ADT 按构造子名字典序固定 tag 编号、相同的闭包与容器布局以及相同的 QTT 线性契约，因此可以链接进同一个原生二进制并以原生 `CallDirect` 零拷贝互调（含跨语言传递 `linear` 句柄与 `affine IO` 令牌）。

### Calamus 调用 Castam

Castam 的核心类型系统落在 Calamus 的子集内，Calamus 可直接读取 Castam 模块接口并导入 Castam 标准库，同时将 `camelCase` 重命名为 `kebab-case`：

```clm
(def {:parseInt parse-int (&row _)} (import "castam:std:int"))
```

Castam 的单态 `std:List`、`Maybe`、`Result` 映射到 Calamus 的 `u = 0` 实例化，且从 Castam 侧仅接收闭 `Nat` 宇宙层级（Castam 叶子-`choice` 编码的 `Vect` 在布局统一前暂不跨语言直传）。双语言共享规范全局类型与接口 ID（如 `std:Eq`、`std:Ord`），跨语言共享 `Map` 等数据结构不会破坏 Coherence。

### Castam 调用 Calamus

Calamus 的宏与 Layer 2 `(OpenCode env A)` / `(Code A)` 在编译期完全擦除。只要 Calamus 模块对外 `(:export ...)` 的签名落在 Castam 兼容子集内（封闭记录、普通 ADT 或值索引族、已单态化函数，不含未单态化行多态、开放 GADT 或 `(&universe u)`），编译器即可自动产出 `.d.ctm` 声明与 `CIR` 目标供 Castam 原生导入。

> 提示：在 `CIR-RC` 运行时中，存在包装（如 `Drawable`）与多态递归 GADT（如 `Expr.App`）统一采用 Lean 4 风格表示（小标量走 tagged immediate，多字结构体与堆对象走带 RC 头与 `LayoutId` 的 `BoxedRef`），确保擦除类型变量后 `Inc`、`Dec`、`MarkShared` 与 FBIP 复用全部安全工作。
