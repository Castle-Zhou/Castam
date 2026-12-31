# 0x05 Calamus 类型化多阶段代码生成

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## 阶段即类型

Layer 1 宏只能操纵未检查的语法树，展开后如果产出类型错误，只能在调用处事后发现。当需要编写编译期代码生成器（例如特化 `printf`、正则表达式状态机、循环展开或 SIMD 算子融合）时，使用 Layer 2 的类型化多阶段代码生成。

Layer 2 提供两个固定参数个数的类型构造器：`(OpenCode env A)` 与 `(Code A)`。

`(OpenCode env A)` 表示“在变量环境 `env : Env` 下，一段类型为 `A` 的待生成代码”。`Env` 是编译器内置的抽象环境类型，空环境是 `EmptyEnv`，用来记录目标代码当前作用域里已经绑定了哪些局部变量。进入 `#~(lambda [x] ...)` 或 `(let-code [v ...] ...)` 内部时，目标代码里会多出一个局部变量，编译器会在类型层自动把当前环境 `env` 扩展为包含该变量的新环境 `env'`（用户在需要标类型时写 `_` 推导即可，不需要手写环境构造）。如果有人试图把引用了 `x` 的内层代码逃逸到外层（外层环境不包含 `x`），两个环境类型不匹配，编译器就会直接报错。

`(Code A)` 则是 `(OpenCode EmptyEnv A)` 的普通类型别名，表示不依赖任何外层未绑定局部变量的封闭待生成代码。`OpenCode` 与 `Code` 均对宇宙 `(&universe u)` 多态。

与前面介绍的纯数据引用 `'` / `` ` `` 和卫生语法引用 `#'` / `` #` `` 并列，Layer 2 引入第三组类型化阶段引用。`#~expr`（规范表单 `(code expr)`）构造一段类型为 `(OpenCode env A)`（在空环境下即 `(Code A)`）的待生成代码，因为 `#tag"..."` 要求 `tag` 以字母开头，所以 `#~""` 与其没有词法冲突。`#$x` 将一段类型为 `(OpenCode env A)` 的阶段代码拼接进当前目标位置，短匿名函数 `#(...)` 同样会跳过 `#~` 内部。

与 C++ `constexpr` 将编译期与运行期混用同一类型不同，Calamus 把阶段直接编码进类型。`total` 负责“必停机、纯函数、可安全进入类型位置”，Phase 1 与 Phase 0 负责“值是否在编译期已知”。`#$x` 要求 `x` 的类型为 `(OpenCode env A)`。把 Phase-0 运行期变量（例如 `read-line` 读入的字符串）直接塞进 `#$`，本身就是静态类型错误。

标准库代码在 Phase 1 与 Phase 0 之间完全复用，不需要为编译期重写一套函数。

## 四条硬契约

Layer 2 严格仅限编译期，语言不提供运行期 `eval` 或 `run`。凡类型签名中提及 `OpenCode` 或 `Code` 的定义自动归属 Phase 1，编译期完全擦除，禁止作为 Phase-0 运行期入口或普通 `(:export ...)` 导出（即 Phase-0 `Code`-freedom）。在 Phase 0 代码中，通过 `#$expr` 触发编译期求值并拼接生成的代码。

跨阶段传递数据禁止隐式持久化（CSP）。Phase 1 的纯数据必须经由 `Lift` 接口的 `(lift x)` 显式提升到 Phase 0，严禁隐式提升 Phase 1 闭包、`MutArray` 或 `linear` / `IO` 句柄。`Lift` 的方法对任意目标环境 `env` 均成立，类型为 `(pi [(&implicit (env Env))] (-> [A] (OpenCode env A)))`。基础原语内置 `Lift` 实例。仅含 `Unrestricted` 且实现 `Lift` 字段的封闭记录与 `defdata`，可由标准库宏 `(derive-lift MyType)` 按构造子递归派生（零参构造子展开为 `#~Ctor`，带参构造子展开为 `#~(Ctor #$(lift a1) ...)`，封闭记录展开为 `#~{:f #$(lift f) ...}`）。

重复拼接同一段代码会导致运行期重复求值。`(let-code [v x] body)` 会在生成的 Phase 0 代码中先插入一个 `let` 绑定，把 `x` 求值一次并绑定到局部名 `v`（即 ANF 形式），同时编译器会在 `body` 内自动扩展环境 `env'` 并令 `v : (OpenCode env' A)`。如果误把 `(OpenCode env (linear T))` 重复拼接两次，内核的 QTT 检查会直接拦截。

环境索引 `env` 静态禁止生成引用悬空自由变量的代码，防止作用域逃逸。高阶 `#~(lambda [x] ...)` 依靠期望类型双向推导 `x` 的类型。在 Phase 1 生成的 `#~(...)` 中，接口实例直接固化为 canonical instance ID，防止被调用方模块意外改变。

## 共享求值与循环展开

下面的函数在编译期按已知指数 `n : Nat` 展开浮点幂运算，同时用 `let-code` 保证底数 `x` 在运行期只计算一次：

```clm
(defun pow-staged [(&implicit (env Env)) (n Nat) (x (OpenCode env Float))]
  :returns (OpenCode env Float)
  (let-code [v x]
    (labels
      [[go [(k Nat)] :returns (OpenCode _ Float)
         (match k
           [(Z)   #~1.0]
           [(S m) #~(* #$v #$(go m))])]]
      (go n))))

;; Phase 0 展开结果等价于 (let [[v (compute-base)]] (* v (* v (* v 1.0))))
(def cube (-> [Float] Float)
  (lambda [x] #$(pow-staged (S (S (S Z))) #~x)))
```

## 类型安全且可扩展的 `printf`

借助依值类型（`FmtType` 在类型位置运行）与 Layer 2（`compile-fmt-go` 在项位置运行），完全不需要改动编译器内核或语法，就可以在库层写出编译期类型安全、运行期零格式解析且支持用户扩展新格式指令的 `printf`：

```clm
;; 用户自定义格式指令：打包标签、参数类型与环境多态代码生成器（位于 (TypeUniverse 1)）
(defdata Directive []
  (MkDirective
    [(tag    String)
     (ArgTy  Type)
     (render (pi [(&implicit (env Env))]
               (-> [(OpenCode env ArgTy)] (OpenCode env String))))]))

(defdata FmtChunk []
  (FLit    [String])
  (FInt    [])
  (FStr    [])
  (FShow   [FmtOpts])
  (FCustom [Directive]))

;; FShow 量化了 (A Type)，结果类型落在 (TypeUniverse 1)，由宇宙多态的 OpenCode/Code 承载
(defun :rec FmtType (total (-> [(List FmtChunk)] (TypeUniverse 1))) [chunks]
  (match chunks
    [(Nil)                                  String]
    [(Cons (FLit _)                      r) (FmtType r)]
    [(Cons (FInt)                        r) (-> [Int]    (FmtType r))]
    [(Cons (FStr)                        r) (-> [String] (FmtType r))]
    [(Cons (FShow _)                     r) (pi [(&implicit (A Type)) (&where (Format A)) (x A)]
                                              (FmtType r))]
    [(Cons (FCustom (MkDirective _ T _)) r) (-> [T] (FmtType r))]))

(defun :rec compile-fmt-go
  [(&implicit (env Env))
   (chunks (List FmtChunk))
   (acc (OpenCode env String))]
  :returns (OpenCode env (FmtType chunks))
  (match chunks
    [(Nil)
     acc]
    [(Cons (FLit s) rest)
     (compile-fmt-go rest #~(string-append #$acc #$(lift s)))]
    [(Cons (FInt) rest)
     #~(lambda [n] #$(compile-fmt-go rest #~(string-append #$acc (int->string n))))]
    [(Cons (FStr) rest)
     #~(lambda [s] #$(compile-fmt-go rest #~(string-append #$acc s)))]
    [(Cons (FShow opts) rest)
     #~(lambda [(&implicit (A Type)) (&where (Format A)) (x A)]
         #$(compile-fmt-go rest #~(string-append #$acc (fmt-with #$(lift opts) x))))]
    [(Cons (FCustom (MkDirective _ _ render)) rest)
     #~(lambda [x]
         #$(compile-fmt-go rest #~(string-append #$acc #$(render #~x))))]))

(defun compile-fmt
  [(pattern String) (&key (directives (List Directive) Nil))]
  :returns (Code (FmtType (parse-fmt pattern directives)))
  (compile-fmt-go (parse-fmt pattern directives) #~""))
```

调用方既可以直接使用内置指令与任意实现 `Format` 接口的类型，也可以零全局状态传入自定义指令：

```clm
(def greet-fmt
  #$(compile-fmt "Drawing %a at (%d, %d)"))

(def my-directives
  (list (MkDirective "date" Date (lambda [d] #~(format-iso8601 #$d)))))

(def log-event
  #$(compile-fmt "At %date: code %d" :directives my-directives))
```

## 编译期 SIMD 算子融合

Calamus 与 Castam 共享同一套 `std:simd`（`Vec4f32`、`Vec8f32`、`Vec2f64`、`Vec4f64`、`Vec16u8` 等定宽向量）原语。借助 Layer 2，可以把高阶向量运算在编译期展开为无中间数组、无循环分支的扁平表达式：

```clm
;; 将多项式系数在编译期展开为纯 simd-fma 流水线（Vec4f64 为 256-bit 4 路 Float64 向量）
(defun :rec eval-poly-go
  [(&implicit (env Env))
   (coeffs (List Float))
   (x (OpenCode env Vec4f64))]
  :returns (OpenCode env Vec4f64)
  (match coeffs
    [(Nil)          #~(simd-splat 0.0)]
    [(Cons c (Nil)) #~(simd-splat #$(lift c))]
    [(Cons c rest)  #~(simd-fma #$x #$(eval-poly-go rest x) (simd-splat #$(lift c)))]))

(defun compile-poly-simd [(coeffs (List Float))]
  :returns (Code (-> [Vec4f64] Vec4f64))
  #~(lambda [v] #$(eval-poly-go coeffs #~v)))

;; Phase 0 得到零循环、零系数数组读取的纯 SIMD 内核
(def approx-kernel (-> [Vec4f64] Vec4f64)
  #$(compile-poly-simd (list 0.0 1.0 0.0 -0.16666667)))
```

> 提示：在 Calamus 中，日常 SIMD 算术与掩码操作通过多参 `Simd` 接口统一写为 `simd-add`、`simd-fma`、`simd-splat`、`simd-select`、`simd-reduce-add`、`simd-to-bitmask`，带位宽的加载与存储使用 `load-vec4f32`、`store-vec8f32` 等 `kebab-case` 名称。
