# 0x06 Calamus 详尽化反射宏

> [!NOTE]
> 本文档属于 Calamus（`.clm`）语言设计预览。当前仓库尚未包含可执行的 Calamus 编译器。

## `defelab` 与 `affine ElabM`

有些编译期任务单靠纯语法变换或阶段代码生成无法完成，例如按 `defdata` 的构造子自动派生 `Eq` / `Lift` 实例、按表达式返回记录的字段类型自动穿线能力令牌、读取目标平台元数据做条件编译，或在测试中验证某段非法代码确实会触发指定编译错误。

Calamus 为这类任务提供 Layer 3 详尽化反射宏 `defelab`。编译期求值器在运行 `defelab` 时，会向宏函数注入一个受控的仿射能力令牌 `affine ElabM`。

`affine ElabM` 严禁任何真实操作系统 IO（文件、网络、环境变量等），仅开放只读查询、局部展开与详尽化原语。

上下文与类型查询包括 `elab-goal-type`、`elab-local-context`、`elab-lookup-data`、`elab-lookup-type`、`elab-types-equal-p` 和 `elab-with-pattern-bindings`（按模式与类型扩展局部上下文供后续子句查询类型）。只读目标平台信息通过 `elab-target-info` 读取，返回含 `:os`、`:arch`、`:backend`、`:features` 字段的只读记录。

可控表头展开通过 `(elab-expand-head stx stop-macros elab)` 完成，其中 `stop-macros : (List Syntax)` 指定需要停手的宏标识符列表。该函数反复展开最外层表头宏并扣减当前 `fuel`，遇到非列表、表头非已绑定宏（含所有 `:keyword` 如 `:let`）、表头命中 `stop-macros` 或表头已落到核心特殊形式时立即停止。

元变量、试检与诊断包括 `elab-fresh-meta`、`elab-unify`、`elab-check`、`elab-try-check-core`（事务性内核试检，返回 `Result` 且不污染外层 `ElabM` 状态）与 `elab-fail`。

无论 `defelab` 做了什么查询与合成，它返回的 `Syntax` 最终仍由独立的 Core 内核验收。

## 编译期派生实例 `derive-eq`

下面展示如何用 `defelab` 实现编译期自动派生 `Eq` 实例，零运行期反射开销：

```clm
(defelab derive-eq [(_ type-name-stx) elab]
  (let [[{:result res :elab} (elab-lookup-data type-name-stx elab)]]
    (match res
      [(Err msg)
       (elab-fail type-name-stx msg elab)]
      [(Ok info)
       (let [[branches
              (map (. info constructors)
                (lambda [ctor]
                  (let [[vis-arity (. ctor runtime-arity)]
                        [lhs-vars  (fresh-idents "a" vis-arity)]
                        [rhs-vars  (fresh-idents "b" vis-arity)]
                        [checks    (zip-with lhs-vars rhs-vars (lambda [a b] #`(eq #,a #,b)))]
                        [body      (foldl checks #'True (lambda [acc c] #`(and #,acc #,c)))]]
                    #`[[(#,(. ctor name) #,@lhs-vars)
                        (#,(. ctor name) #,@rhs-vars)]
                       #,body])))]
             [all-branches
              (if (> (length (. info constructors)) 1)
                  (append branches (list #'[[_ _] False]))
                  branches)]
             [impl-stx
              #`(defimpl [#,@(. info eq-constraints)] (Eq #,(. info applied-type))
                  (defun :rec eq [x y]
                    (match* [x y]
                      #,@all-branches)))]]
         {:result impl-stx :elab})])))

;; 一行调用，编译期展开为标准 defimpl
(derive-eq Shape)
```

完整标准库版本会同步跳过 `erase` 与 `(&proof ...)` 字段，为带类型参数的 `defdata` 自动补全 `(&implicit ...)` 与 `(&where (Eq ...))`，并按类型是否自递归决定是否加 `:rec`。

## 用库宏实现 `with-tokens`

在 Castam 中，`do (io) { ... }` 与 `let!` 是编译器内置的语法特性。在 Calamus 中，令牌穿线被降格为一个标准的 Layer 3 库宏 `with-tokens`，不需要内核特例。

在 `with-tokens` 体内，任意非末句的裸表达式会自动匹配返回记录或裸返回值中的受管令牌并续接，丢弃不需要的返回值。单句绑定使用扁平的宏子句 `(:let pat [Type] expr [:else ... | :else! [p e] ...])`，支持 2 空格齐头缩进。

字段匹配遵循“优先按字段名匹配并校验类型/状态一致，其次按唯一类型兜底，多命中时精准报错”的规则，且 `TokenInfo` 保留原始 `ident : Syntax` 以维护卫生作用域。每句先经 `elab-expand-head` 展开，因此子宏也可以展开成 `(:let ...)`。遇到 `(:let ...)` 时通过 `elab-with-pattern-bindings` 将新绑定变量推入 `elab` 上下文，供后续语句查类型。

```clm
(defun resolve-token-binding
  [(field FieldInfo) (tracked (List TokenInfo)) (span Span) (elab (affine ElabM))]
  :returns {(result (Maybe {(key Keyword) (ident Syntax)})) (elab (affine ElabM))}
  (if (= (. field name) 'result)
      {:result None :elab}
      (let [[k (symbol->keyword (. field name))]]
        (match (find-p tracked #(= (. % name) (. field name)))
          [(Some tok)
           (let [[{:result ok :elab} (elab-types-equal-p (. tok type) (. field type) elab)]]
             (if ok
                 {:result (Some {:key k :ident (. tok ident)}) :elab}
                 (elab-fail span "token field name matches but type/typestate mismatches" elab)))]
          [(None)
           (let [[{:result matches :elab} (elab-filter-type-matches tracked (. field type) elab)]]
             (match matches
               [(Nil)          {:result None :elab}]
               [(Cons t (Nil)) {:result (Some {:key k :ident (. t ident)}) :elab}]
               [_              (elab-fail span
                                 "ambiguous token type; wrap in distinct newtype or match field name"
                                 elab)]))]))))

(defun :rec thread-stmts
  [(tracked  (List TokenInfo))
   (stmts    (List Syntax))
   (call-stx Syntax)
   (elab     (affine ElabM))]
  :returns {(result Syntax) (elab (affine ElabM))}
  (match stmts
    [(Nil)
     (elab-fail call-stx "with-tokens requires at least one expression" elab)]
    [(Cons last (Nil))
     (let [[{:result head-stx :elab} (elab-expand-head last Nil elab)]]
       (syntax-match head-stx
         [(:let (&rest _))
          (elab-fail head-stx "with-tokens cannot end with a (:let ...) clause" elab)]
         [_
          {:result last :elab}]))]
    [(Cons stx rest)
     (let [[{:result head-stx :elab} (elab-expand-head stx Nil elab)]]
       (syntax-match head-stx
         [(:let (&rest clause-items))
          (let [[{:result parsed :elab} (parse-let-clause head-stx clause-items elab)]
                [{:result ty :elab}     (elab-lookup-type (. parsed expr) elab)]
                [{:result plan :elab}   (plan-token-unpack ty tracked head-stx elab)]
                [{:result rest-stx :elab}
                 (elab-with-pattern-bindings (. parsed pat) (. plan result-ty) elab
                   (lambda [elab] (thread-stmts tracked rest call-stx elab)))]]
            {:result (emit-let-with-tokens parsed plan rest-stx) :elab})]
         [expr
          (let [[{:result ty :elab}       (elab-lookup-type expr elab)]
                [{:result plan :elab}     (plan-token-unpack ty tracked head-stx elab)]
                [{:result rest-stx :elab} (thread-stmts tracked rest call-stx elab)]]
            {:result (emit-stmt-with-tokens expr plan rest-stx) :elab})]))]))

(defelab with-tokens [(@ call-stx (_ token-list (&rest stmts))) elab]
  (let [[idents (syntax-list->list token-list)]
        [{:result tracked :elab} (elab-lookup-locals idents elab)]]
    (thread-stmts tracked stmts call-stx elab)))
```

有了 `with-tokens` 之后，日常 `OSWorld` / `IO` 入口代码可以直接平铺书写，且在 `:else!` 分支中拿到的也是更新后的最新令牌：

```clm
(defun main (-> [(affine (OSWorld Ready))] (affine (OSWorld Done))) [w0]
  (let [[{:world w :io :args _} ((. os start) w0)]]
    (with-tokens [io w]
      ((. os println) "Hello, Calamus!" io)
      (:let (Line line) ((. os read-line) io)
        :else!
        [(Eof)
         (with-tokens [io w]
           ((. os println) "eof" io)
           ((. os exit) w io))]
        [(Failed err)
         (with-tokens [io w]
           ((. os println) err io)
           ((. os exit) w io))])
      ((. os println) line io)
      ((. os exit) w io))))
```

> 提示：`with-tokens` 就绪后，后续的 `defelab` 宏本身也可以直接用 `(with-tokens [elab] ...)` 编写，免去手工穿线 `{:result ... :elab}`。前面介绍的线性字段置换 `rec-swp` 因为复用 `:result` 约定，同样可直接接入 `with-tokens`。

## 条件编译与编译期负例测试

借助 `affine ElabM` 暴露的原语，条件编译与编译期负例测试也无需改动内核即可在标准库层实现。

条件编译宏 `when-target` / `cond-target` 调用 `(elab-target-info elab)` 读取目标平台、架构与特性，仅展开并类型检查命中的分支，替代 Common Lisp 破坏词法结构的 `#+` / `#-`。例如，可以为上一章的 SIMD 内核按目标平台静态选择向量位宽：

```clm
(def SimdF64 Type
  (cond-target
    [:avx2 Vec4f64]
    [:else Vec2f64]))
```

编译期负例测试 `(expect-compile-error :code expr)` 在 `deftest` 套件中调用事务性原语 `(elab-try-check-core expr elab)` 试检非法代码（如 `:linear-used-twice`、`:type-mismatch`），命中预期错误码即通过，与单元测试 `(check ...)`、性质测试 `(for-all ...)` 和编译期证明组成完整的测试体系。
