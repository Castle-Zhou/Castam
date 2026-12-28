(in-package #:castam-tests)

(in-suite castam-unit-tests)

(defun generics-run (source &key (entry "main"))
  (let ((value (castam:run-source source :entry entry)))
    (when (castam::diagnostic-p value)
      (error "unexpected runtime diagnostic ~A: ~A"
             (castam::diagnostic-code value)
             (castam::diagnostic-message value)))
    value))

(defun generics-format (source &key (entry "main"))
  (castam::oracle-format-value (generics-run source :entry entry)))

(defun generics-runtime-code (source &key (entry "main"))
  (let ((value (castam:run-source source :entry entry)))
    (unless (castam::diagnostic-p value)
      (error "expected runtime diagnostic for ~S, got ~S" source value))
    (castam::diagnostic-code value)))

(test interface-templates-zonk-all-stored-core
  (let* ((source "LocalOrd = interface (A: Type | Eq(A)) => {
  eqProof: (x: A) -> Equal(x, x)
  lt2: (x: A, y: A) -> Bool
}
impl LocalOrd(Int) = {
  eqProof = x => Refl
  lt2 = (x, y) => True
}
export { LocalOrd }
")
         (result (castam::analyze-source source :module-name "main"))
         (diagnostics (castam::analysis-result-diagnostics result)))
    (is (null diagnostics))
    (unless diagnostics
      (let* ((checked (castam::analysis-result-checked-program result))
             (interface (castam::analysis-result-interface result))
             (global-env (castam::checked-program-global-env checked)))
        (dolist (entry global-env)
          (let ((def (cdr entry)))
            (is (not (castam::core-term-has-meta-p
                      (castam::core-definition-signature def))))
            (when (castam::core-definition-body def)
              (is (not (castam::core-term-has-meta-p
                        (castam::core-definition-body def)))))))
        (dolist (iface (castam::module-interface-interfaces interface))
          (is (not (castam::core-term-has-meta-p
                    (castam::interface-info-signature-core iface))))
          (dolist (param (castam::interface-info-parameters iface))
            (is (not (castam::core-term-has-meta-p
                      (castam::interface-param-type-core param))))
            (is (not (castam::core-term-has-meta-p
                      (castam::core-binder-type
                       (castam::interface-param-binder param))))))
          (dolist (spec (castam::interface-info-superconstraints iface))
            (dolist (arg (castam::interface-constraint-spec-arg-cores spec))
              (is (not (castam::core-term-has-meta-p arg)))))
          (dolist (method (castam::interface-info-methods iface))
            (is (not (castam::core-term-has-meta-p
                      (castam::interface-method-type-core method))))))))))

(test generics-implicit-grouped-branch-syntax
  (is (castam::checked-program-p
       (elab-ok "f: <A: Type>(Maybe(A)) -> Maybe(A)
f <- <A: Type>(
  (@Some(x)) => Some(x)
  <| (@None) => None
)")))
  (is (castam::checked-program-p
       (elab-ok "f: <A: Type>(Maybe(A)) -> Maybe(A)
f <- <A: Type>(@Some(x)) => Some(x)
   <| <A: Type>(@None) => None")))
  (is (eq :arity-mismatch
          (elab-code "f: <A: Type>(Maybe(A)) -> Maybe(A)
f <- <A: Type>() => ((@Some(x)) => Some(x) <| (@None) => None)")))
  (is (castam::checked-program-p
       (elab-ok "f: <A: Type>() -> (Maybe(A) -> Maybe(A))
f <- <A: Type>() => ((@Some(x)) => Some(x) <| (@None) => None)")))
  (is (eq :arity-mismatch
          (elab-code "f: <A: Type>() -> (Maybe(A) -> Maybe(A))
f <- <A: Type>(
  (@Some(x)) => Some(x)
  <| (@None) => None
)"))))

(test generics-implicit-parameters-and-generic-types
  (is (equal "5"
             (generics-format
              "id: <A: Type>(A) -> A = <A>(x) => x
main: () -> Int = () => id(5)")))
  (is (equal "42"
             (generics-format
              "id: <A: Type>(A) -> A = <A>(x) => x
main: () -> Int = () => id<Int>(42)")))
  (is (equal "1"
             (generics-format
              "main: () -> Int = () =>
  let f = <A: Type>(x: A) => x in f(1)")))
  (is (equal "Some(3)"
             (generics-format
              "LocalMaybe = (A: Type) => choice { Some(A), None }
mapMaybeLocal: <A: Type, B: Type>((A) -> B, LocalMaybe(A)) -> LocalMaybe(B)
mapMaybeLocal =
  (f, @None) => None
  <| (f, @Some(x)) => Some(f(x))
main: () -> LocalMaybe(Int) = () => mapMaybeLocal((x: Int) => x, Some(3))")))
  (is (equal "[2, 4]"
             (generics-format
              "mapListLocal: <A: Type, B: Type>((A) -> B, List(A)) -> List(B)
mapListLocal <- (f, @Nil) => Nil
         <| (f, @Cons(x, xs)) => Cons(f(x), mapListLocal(f, xs))
main: () -> List(Int) = () => mapListLocal((x: Int) => x * 2, [1, 2])"))))

(test generics-metavariables-unification-and-zonk
  (let* ((program (elab-ok "id: <A: Type>(A) -> A = <A>(x) => x"))
         (definition (elab-definition program "main:id")))
    (is (not (castam::core-term-has-meta-p
              (castam::core-definition-signature definition))))
    (is (not (castam::core-term-has-meta-p
              (castam::core-definition-body definition)))))
  (let* ((program (elab-ok "x = 1 + 2"))
         (definition (elab-definition program "main:x"))
         (signature (castam::core-definition-signature definition))
         (body (castam::core-definition-body definition)))
    (is (not (castam::core-term-has-meta-p signature)))
    (is (not (castam::core-term-has-meta-p body)))
    (is (castam::core-global-p signature))
    (is (string= "std:Int" (castam::core-global-id signature))))
  ;; Finite pattern unification solves a meta applied to a bound variable.
  (let* ((env (castam::standard-core-environment))
         (state (castam::make-elaboration-state
                 :module-name "t" :global-env env))
         (context (castam::kernel-context-extend
                   (castam::empty-kernel-context)
                   "A"
                   (castam::eval-core
                    (castam::make-core-universe
                     :level (castam::make-core-global :id "std:Z"))
                    nil env)
                   :multiplicity :erased))
         (pi-type (castam::make-sem-pi-group
                   :term (castam::make-core-pi-group
                          :binders
                          (list (castam::make-core-binder
                                 :name "x"
                                 :type (castam::make-core-universe
                                        :level (castam::make-core-global
                                                :id "std:Z"))))
                          :result (castam::make-core-universe
                                   :level (castam::make-core-global
                                           :id "std:Z"))
                          :total-p nil)
                   :env nil :global-env env))
         (meta-core (castam::fresh-elab-meta
                     state pi-type context nil :pattern))
         (meta-value (castam::make-sem-meta
                      :cell (castam::core-meta-cell meta-core)
                      :arguments (list (castam::make-sem-neutral-var 0))
                      :term meta-core
                      :span nil))
         (argument (castam::make-sem-neutral-var 0)))
    (multiple-value-bind (ok reason)
        (castam::unify-elab-values state meta-value argument context 1 nil)
      (is (not (null ok)))
      (is (eq :solved reason)))
    (is (castam::sem-neutral-p
         (castam::force-semantic-value meta-value)))
    (is (= 0
           (castam::sem-neutral-head-value
            (castam::sem-neutral-head
             (castam::force-semantic-value meta-value))))))
  ;; Occurs check and scope check reject invalid solutions.
  (let* ((env (castam::standard-core-environment))
         (state (castam::make-elaboration-state
                 :module-name "t" :global-env env))
         (type-type (castam::eval-core
                     (castam::make-core-universe
                      :level (castam::make-core-global :id "std:Z"))
                     nil env))
         (occurs-core (castam::fresh-elab-meta
                       state type-type (castam::empty-kernel-context)
                       nil :occurs))
         (occurs-cell (castam::core-meta-cell occurs-core))
         (occurs-value (castam::meta-semantic-value occurs-cell nil))
         (compound (castam::make-sem-neutral
                    :head (castam::make-sem-neutral-head
                           :kind :global :value "std:List")
                    :spine (list (castam::make-sem-neutral-app
                                  :arguments (list occurs-value))))))
    (is (equal '(nil :occurs-check)
               (multiple-value-list
                (castam::unify-elab-values
                 state occurs-value compound
                 (castam::empty-kernel-context) 0 nil))))
    (is (eq :unsolved
            (castam::meta-cell-status occurs-cell))))
  (let* ((env (castam::standard-core-environment))
         (state (castam::make-elaboration-state
                 :module-name "t" :global-env env))
         (type-type (castam::eval-core
                     (castam::make-core-universe
                      :level (castam::make-core-global :id "std:Z"))
                     nil env))
         (scope-core (castam::fresh-elab-meta
                      state type-type (castam::empty-kernel-context)
                      nil :scope))
         (scope-cell (castam::core-meta-cell scope-core))
         (scope-value (castam::meta-semantic-value scope-cell nil))
         (out-of-scope (castam::make-sem-neutral-var 0)))
    (is (equal '(nil :meta-scope-violation)
               (multiple-value-list
                (castam::unify-elab-values
                 state scope-value out-of-scope
                 (castam::empty-kernel-context) 0 nil))))
    (is (eq :unsolved (castam::meta-cell-status scope-cell))))
  ;; The independent kernel rejects residuals metavariables.
  (let* ((env (castam::standard-core-environment))
         (state (castam::make-elaboration-state
                 :module-name "t" :global-env env))
         (type-type (castam::eval-core
                     (castam::make-core-universe
                      :level (castam::make-core-global :id "std:Z"))
                     nil env))
         (meta-core (castam::fresh-elab-meta
                     state type-type (castam::empty-kernel-context)
                     nil :residual))
         (definition
           (castam::make-core-definition
            :id "t:bad" :kind :alias
            :signature (castam::make-core-universe
                        :level (castam::make-core-global :id "std:Z"))
            :body meta-core
            :total-p t :pure-p t)))
    (handler-case
        (progn
          (castam::check-core-definition env definition)
          (is (= 0 1)))
      (castam::core-type-error (condition)
        (is (eq :unsolved-metavariable
                (castam::core-type-error-code condition)))))))

(test generics-interfaces-instances-and-dictionaries
  (is (equal "True"
             (generics-format
              "LocalMaybe = (A: Type) => choice { Some(A), None }
impl <A: Type | Eq(A)> Eq(LocalMaybe(A)) = {
  eq = (@None, @None) => True
    <| (@Some(x), @Some(y)) => eq(x, y)
    <| _ => False
}
same: <A: Type | Eq(A)>(A, A) -> Bool = <A>(x, y) => eq(x, y)
main: () -> Bool = () => same(Some(1) as LocalMaybe(Int), Some(1) as LocalMaybe(Int))")))
  (is (equal "False"
             (generics-format
              "LocalMaybe = (A: Type) => choice { Some(A), None }
impl <A: Type | Eq(A)> Eq(LocalMaybe(A)) = {
  eq = (@None, @None) => True
    <| (@Some(x), @Some(y)) => eq(x, y)
    <| _ => False
}
same: <A: Type | Eq(A)>(A, A) -> Bool = <A>(x, y) => eq(x, y)
main: () -> Bool = () => same(Some(1) as LocalMaybe(Int), Some(2) as LocalMaybe(Int))")))
  (is (equal "True"
             (generics-format
              "usesSuper: <A: Type | Ord(A)>(A, A) -> Bool = <A>(x, y) => eq(x, y)
main: () -> Bool = () => usesSuper(1, 1)")))
  (is (equal "7"
             (generics-format
              "LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = { size = x => x }
main: () -> Int = () => size(7)")))
  (is (equal "8"
             (generics-format
              "LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = { size = x => x + 1 }
main: () -> Int = () => LocalSized.size(7)")))
  (is (eq :ambiguous-method
          (elab-code
           "OtherEq = interface (A: Type) => { eq: (A, A) -> Bool }
f: <A: Type | OtherEq(A)>(A) -> Bool = <A>(x) => eq(x, x)")))
  (is (eq :overlapping-instance
          (elab-code
           "LocalMaybe = (A: Type) => choice { Some(A), None }
impl <A: Type | Eq(A)> Eq(LocalMaybe(A)) = {
  eq = (@None, @None) => True
    <| _ => False
}
impl Eq(LocalMaybe(Int)) = { eq = (x, y) => True }")))
  (is (eq :overlapping-instance
          (elab-code
           "LocalMaybe = (A: Type) => choice { Some(A), None }
impl Eq(LocalMaybe(Int)) = { eq = (x, y) => True }
impl <A: Type | Eq(A)> Eq(LocalMaybe(A)) = {
  eq = (@None, @None) => True
    <| _ => False
}")))
  (is (eq :missing-method
          (elab-code "LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = {}")))
  (is (eq :unknown-method
          (elab-code "LocalSized = interface (A: Type) => { size: (A) -> Int }
impl LocalSized(Int) = { size = x => x, extra = x => x }")))
  ;; Interface methods must be functions, not plain values
  (is (eq :invalid-interface
          (elab-code
           "Sexpr = choice { Sym(String) }
FromSexpr = interface (A: Type) => { fromSexpr: Sexpr }")))
  (is (eq :invalid-interface
          (elab-code
           "BadVal = interface (A: Type) => { empty: A }")))
  (is (eq :invalid-interface
          (elab-code
           "BadInt = interface (A: Type) => { count: Int }")))
  (is (eq :invalid-interface
          (elab-code
           "BoxFn = (A: Type) => newtype (A -> A)
BadNewtype = interface (A: Type) => { run: BoxFn(A) }")))
  ;; Zero-arg function, total function, and function type alias remain valid
  (is (null (castam::analysis-result-diagnostics
             (castam:analyze-source
              "Sexpr = choice { Sym(String) }
ZeroArg = interface (A: Type) => { fromSexpr: () -> Sexpr }
AliasFn = Sexpr -> String
WithAlias = interface (A: Type) => { render: AliasFn }
WithTotal = interface (A: Type) => { norm: total (A -> A) }"))))
  (is (eq :invalid-instance-head
          (elab-code
           "LocalMaybe = (A: Type) => choice { Some(A), None }
impl <A: Type, B: Type> Eq(LocalMaybe(A)) = { eq = (x, y) => True }")))
  (is (eq :orphan-instance
          (elab-code
           "impl Eq(Int) = { eq = (_, _) => True }")))
  (is (eq :orphan-instance
          (elab-code
           "MyInt = Int
impl Eq(MyInt) = { eq = (_, _) => True }")))
  (is (eq :orphan-instance
          (elab-code
           "Color = choice { Red, Green }
impl Show(List(Color)) = { show = _ => \"colors\" }")))
  (is (eq :orphan-instance
          (elab-code
           "impl <A: Type> Show(A) = { show = _ => \"any\" }")))
  (is (eq :orphan-instance
          (elab-code
           "impl Show({ x: Int }) = { show = _ => \"rec\" }")))
  (is (eq :non-terminating-instance
          (elab-code
           "Box = (A: Type) => choice { Wrap(A) }
impl <A: Type | Eq(Box(A))> Eq(Box(A)) = { eq = (_, _) => True }
same: <A: Type | Eq(A)>(A, A) -> Bool = <A>(x, y) => eq(x, y)
b: Box(Int) = Wrap(1)
main: () -> Bool = () => same(b, b)"))))

(test generics-multi-parameter-instance-dictionary-order
  (is (equal "\"a\""
             (generics-format
              "Box = (A: Type, B: Type) => choice { MkBox(A, B) }
I = interface (T: Type, A: Type) => { get: (T) -> A }
impl <K: Type, V: Type> I(Box(K, V), K) = {
  get = (b) => b |> ( (@MkBox(x, _)) => x )
}
b: Box(String, Int) = MkBox(\"a\", 1)
main: () -> String = () => get(b)"))))

(test generics-constraint-lambda-branches
  (is (equal "True"
             (generics-format
              "LocalMaybe = (A: Type) => choice { Some(A), None }
same: <A: Type | Eq(A)>(LocalMaybe(A), LocalMaybe(A)) -> Bool =
  <A>(@None, @None) => True
  <| <A>(@Some(x), @Some(y)) => eq(x, y)
  <| <A>(_, _) => False
main: () -> Bool = () => same(Some(1) as LocalMaybe(Int), Some(1) as LocalMaybe(Int))")))
  (is (equal "False"
             (generics-format
              "LocalMaybe = (A: Type) => choice { Some(A), None }
same: <A: Type | Eq(A)>(LocalMaybe(A), LocalMaybe(A)) -> Bool =
  <A: Type | Eq(A)>(@None, @None) => True
  <| <A: Type | Eq(A)>(@Some(x), @Some(y)) => eq(x, y)
  <| <A: Type | Eq(A)>(_, _) => False
main: () -> Bool = () => same(Some(1) as LocalMaybe(Int), Some(2) as LocalMaybe(Int))")))
  (is (eq :unknown-interface
          (elab-code "f: <A: Type | Int>(A) -> A = <A>(x) => x")))
  (is (equal "\"1 == 1\""
             (generics-format
              "showEq: <A: Type | Show(A) & Eq(A)>(A, A) -> String = <A>(x, y) =>
  show(x) + (if eq(x, y) then \" == \" else \" != \") + show(y)
main: () -> String = () => showEq(1, 1)")))
  (let* ((program
           (elab-ok
            "same: <A: Type | Eq(A)>(A, A) -> Bool = <A>(x, y) => eq(x, y)"))
         (erased (castam::erase-program program))
         (definition
           (find "main:same"
                 (castam::erased-program-definitions erased)
                 :key #'castam::erased-definition-id
                 :test #'string=))
         (outer (castam::erased-definition-body definition))
         (inner (and (castam::erased-lam-p outer)
                     (castam::erased-lam-body outer))))
    (is (castam::erased-lam-p outer))
    (is (equal '("$dEq1") (castam::erased-lam-params outer)))
    (is (castam::erased-lam-p inner))
    (is (equal '("x" "y") (castam::erased-lam-params inner)))))

(test generics-num-literal-interface
  (is (equal "42"
             (generics-format
              "inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1
main: () -> Int = () => inc(41)")))
  (is (equal "3.5"
             (generics-format
              "inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1
main: () -> Float = () => inc(2.5)")))
  (is (equal "42"
             (generics-format
              "inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1
main: () -> Int32 = () => inc(41 as Int32)")))
  (is (equal "1"
             (generics-format
              "Box = { n: Int }
impl Num(Box) = { fromInt = (n) => { n = n } }
boxOne: Box = 1
main: () -> Int = () => boxOne.n")))
  (is (equal "2"
             (generics-format
              "Point = { x: Int, y: Int }
impl Add(Point) = { add = (a, b) => { x = a.x + b.x, y = a.y + b.y } }
impl Num(Point) = { fromInt = (n) => { x = n, y = n } }
inc: <A: Type | Add(A) & Num(A)>(A) -> A = <A>(x) => x + 1
main: () -> Int = () => (inc({ x = 1, y = 2 })).x")))
  (is (eq :type-mismatch
          (elab-code
           "inc: <A: Type | Add(A)>(A) -> A = <A>(x) => x + 1"))))

(test generics-literals-operators-and-prelude
  (is (equal "3" (generics-format "main: () -> Int = () => 1 + 2")))
  (is (equal "7" (generics-format "main: () -> Int = () => 1 + 2 * 3")))
  (is (equal "3" (generics-format "main: () -> Int = () => 5 - 2")))
  (is (equal "3" (generics-format "main: () -> Int = () => 7 / 2")))
  (is (equal "-5" (generics-format "main: () -> Int = () => -5")))
  (is (equal "3" (generics-format "x = 1 + 2
main: () -> Int = () => x")))
  (is (= 1.0d0
         (castam::rt-float-value
          (generics-run "main: () -> Float = () => 1"))))
  (is (= 4.0d0
         (castam::rt-float-value
          (generics-run "main: () -> Float = () => 1.5 + 2.5"))))
  (is (equal "5.0"
             (generics-format
              "twice: <A: Type | Add(A)>(A) -> A = <A>(x) => x + x
main: () -> Float = () => twice(2.5)")))
  (is (equal "\"ab\""
             (generics-format "main: () -> String = () => \"a\" + \"b\"")))
  (is (equal "True" (generics-format "main: () -> Bool = () => 1 == 1")))
  (is (equal "True" (generics-format "main: () -> Bool = () => 1 != 2")))
  (is (equal "True" (generics-format "main: () -> Bool = () => 1 < 2")))
  (is (equal "False" (generics-format "main: () -> Bool = () => 2 <= 1")))
  (is (equal "True" (generics-format "main: () -> Bool = () => 2 > 1")))
  (is (equal "True" (generics-format "main: () -> Bool = () => 1 >= 1")))
  (is (equal "True"
             (generics-format "main: () -> Bool = () => True == True")))
  (is (equal "True"
             (generics-format "main: () -> Bool = () => \"a\" < \"b\"")))
  (is (equal "4"
             (generics-format
              "Point = { x: Int, y: Int }
impl Add(Point) = { add = (a, b) => { x = a.x + b.x, y = a.y + b.y } }
main: () -> Int = () => ({ x = 1, y = 2 } + { x = 3, y = 4 }).x")))
  (is (eq :type-mismatch
          (elab-code "main: () -> String = 1 + \"a\"")))
  (is (eq :division-by-zero
          (generics-runtime-code
           "main: () -> Int = () => 1 / 0"))))

(test generics-sequence-literals-and-list
  (is (equal "[1, 2, 3]"
             (generics-format "main: () -> List(Int) = () => [1, 2, 3]")))
  (is (equal "[]"
             (generics-format "main: () -> List(Int) = () => []")))
  (is (equal "[1, 2]"
             (generics-format
              "items = [1, 2]
main: () -> List(Int) = () => items")))
  (is (equal "[1.0, 2.0]"
             (generics-format "main: () -> List(Float) = () => [1, 2]")))
  (is (eq :cannot-infer-empty-sequence
          (elab-code "x = []")))
  (is (eq :type-mismatch
          (elab-code "main: () -> List(Int) = () => [1, \"a\"]")))
  (is (eq :type-mismatch
          (elab-code "main: () -> Int = () => [1]")))
  (is (equal "3"
             (generics-format
              "localLength: List(Int) -> Int
localLength <- (@Nil) => 0
            <| (@Cons(_, xs)) => 1 + localLength(xs)
main: () -> Int = () => localLength([1, 2, 3])"))))

(test generics-newtype-as-and-nominal-identity
  (is (equal "\"abc\""
             (generics-format
              "PIN = newtype String
main: () -> String = () => (\"abc\" as PIN) as String")))
  (is (equal "\"abc\""
             (generics-format
              "PIN = newtype String
v: PIN = \"abc\" as PIN
main: () -> String = () => v as String")))
  (is (equal "\"x\""
             (generics-format
              "PIN = newtype String
PIN2 = newtype PIN
main: () -> String = () => (\"x\" as PIN2) as String")))
  (is (equal "4"
             (generics-format
              "Comb1 = newtype { x: Int, y: Int }
main: () -> Int = () => (({ x = 3, y = 4 } as Comb1).x + 1)")))
  (is (equal "9"
             (generics-format
              "Comb1 = newtype { x: Int, y: Int }
f: Comb1 -> Int = (@{ x, y }) => x + y
main: () -> Int = () => f({ x = 4, y = 5 } as Comb1)")))
  (is (equal "5"
             (generics-format
              "Comb1 = newtype { x: Int, y: Int }
Comb2 = newtype Comb1
main: () -> Int = () => (({ x = 4, y = 5 } as Comb1) as Comb2).y")))
  (is (eq :type-mismatch
          (elab-code "PIN = newtype String
main: () -> PIN = () => 5 as PIN")))
  (is (eq :type-mismatch
          (elab-code "PIN = newtype String
main: () -> PIN = () => \"abc\"")))
  (is (eq :type-mismatch
          (elab-code "x: Int = 1
main: () -> Float = () => x as Float")))
  (is (eq :type-mismatch
          (elab-code "A = newtype Int
B = newtype Int
f: A -> B = x => x")))
  (is (eq :type-mismatch
          (elab-code
           "A = newtype choice { One }
B = newtype choice { Two }
f: B -> A = x => x as A")))
  (is (equal "[[1, 2], [3, 4]]"
             (generics-format
              "Matrix = (n: Nat, m: Nat, A: Type) => newtype Vect(n, Vect(m, A))
main: () -> Matrix(2, 2, Int) = () => [[1, 2], [3, 4]] as Matrix(2, 2, Int)")))
  (is (eq :type-mismatch
          (elab-code
           "Matrix = (n: Nat, m: Nat, A: Type) => newtype Vect(n, Vect(m, A))
main = [[1, 2], [3, 4]] as Matrix(2, 3, Int)")))
  (let* ((program (elab-ok "PIN = newtype String
v: PIN = \"abc\" as PIN"))
         (erased (castam::erase-program program))
         (definition
           (find "main:v"
                 (castam::erased-program-definitions erased)
                 :key #'castam::erased-definition-id
                 :test #'string=)))
    (is (castam::erased-literal-p
         (castam::erased-definition-body definition)))
    (is (equal "abc"
               (castam::erased-literal-value
                (castam::erased-definition-body definition))))))

(test generics-unrestricted-constraint
  (is (equal "3"
             (generics-format
              "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
forward: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => useU(x)
main: () -> Int = () => forward(3)")))
  (is (equal "3"
             (generics-format
              "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
main: () -> Int = () => useU(3)")))
  (is (equal "[1, 2]"
             (generics-format
              "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
main: () -> List(Int) = () => useU([1, 2])")))
  (is (eq :sealed-constraint
          (elab-code "impl Unrestricted(Int) = {}")))
  (is (eq :no-instance
          (elab-code
           "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
f: <A: Type>(A) -> A = <A>(x) => useU(x)")))
  (let* ((program
           (elab-ok
            "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x"))
         (erased (castam::erase-program program))
         (definition
           (find "main:useU"
                 (castam::erased-program-definitions erased)
                 :key #'castam::erased-definition-id
                 :test #'string=))
         (outer (castam::erased-definition-body definition))
         (inner (castam::erased-lam-body outer)))
    (is (castam::erased-lam-p outer))
    (is (null (castam::erased-lam-params outer)))
    (is (castam::erased-lam-p inner))
    (is (equal '("x") (castam::erased-lam-params inner)))))

(test meta-ids-and-unsolved-meta-predicate
  (let* ((env (castam::standard-core-environment))
         (state-a (castam::make-elaboration-state :module-name "a" :global-env env))
         (state-b (castam::make-elaboration-state :module-name "b" :global-env env))
         (type-type (castam::eval-core
                     (castam::make-core-universe
                      :level (castam::make-core-global :id "std:Z"))
                     nil env))
         (ctx (castam::empty-kernel-context))
         (m1 (castam::fresh-elab-meta state-a type-type ctx nil :test))
         (m2 (castam::fresh-elab-meta state-b type-type ctx nil :test)))
    (is (not (castam::meta-cell-same-p
              (castam::core-meta-cell m1) (castam::core-meta-cell m2))))
    (is (not (= (castam::meta-cell-id (castam::core-meta-cell m1))
                (castam::meta-cell-id (castam::core-meta-cell m2)))))
    (is (castam::core-term-has-meta-p m1))
    (is (castam::core-term-has-unsolved-meta-p m1))
    (let ((cell (castam::core-meta-cell m1)))
      (setf (castam::meta-cell-status cell) :solved
            (castam::meta-cell-solution-core cell) (core-test-global "std:Int"))
      (is (not (castam::core-term-has-unsolved-meta-p m1)))
      (is (castam::core-term-has-meta-p m1)))))

(test semantic-size-and-leaves-ignore-sibling-sharing
  (let* ((checked (castam:check-source "main = 1"))
         (env (castam::checked-program-global-env checked))
         (maybe-int-core
           (castam::make-core-app-group
            :function (castam::make-core-global :id "std:Maybe")
            :arguments (list (castam::make-core-global :id "std:Int"))))
         (arg1 (castam::eval-core maybe-int-core nil env))
         (arg2 (castam::eval-core maybe-int-core nil env))
         (shared-neutral
           (castam::make-sem-neutral
            :head (castam::make-sem-neutral-head :kind :global :value "std:List")
            :spine (list (castam::make-sem-neutral-app
                          :arguments (list arg1 arg1)))
            :global-env env))
         (distinct-neutral
           (castam::make-sem-neutral
            :head (castam::make-sem-neutral-head :kind :global :value "std:List")
            :spine (list (castam::make-sem-neutral-app
                          :arguments (list arg1 arg2)))
            :global-env env))
         (field-type maybe-int-core)
         (single-record
           (castam::eval-core
            (castam::make-core-record-type
             :fields (list (castam::make-core-field :name "f1" :type field-type)))
            nil env))
         (double-record
           (castam::eval-core
            (castam::make-core-record-type
             :fields (list (castam::make-core-field :name "f1" :type field-type)
                           (castam::make-core-field :name "f2" :type field-type)))
            nil env))
         (single-leaves
           (castam::mc-type-leaves single-record nil :linear
                                   (make-hash-table :test #'equal) 0))
         (double-leaves
           (castam::mc-type-leaves double-record nil :linear
                                   (make-hash-table :test #'equal) 0)))
    (is (= (castam::semantic-type-size shared-neutral)
           (castam::semantic-type-size distinct-neutral)))
    (is (plusp (length single-leaves)))
    (is (= (* 2 (length single-leaves)) (length double-leaves)))))

(test state-slot-macros-and-repeat-elaboration-determinism
  (let ((s (castam::make-elaboration-state :module-name "t")))
    (is (eq :ok
            (castam::with-elaboration-state-slots
                s ((castam::elaboration-state-current-definition-id "outer"))
              (castam::with-elaboration-state-slots
                  s ((castam::elaboration-state-current-definition-id
                      (concatenate 'string
                                   (castam::elaboration-state-current-definition-id s)
                                   "-inner")))
                (unless (equal "outer-inner" (castam::elaboration-state-current-definition-id s))
                  (error "parallel binding leaked"))
                :ok))))
    (is (null (castam::elaboration-state-current-definition-id s)))
    (block outer-block
      (castam::with-elaboration-state-slots
          s ((castam::elaboration-state-current-definition-id "ret"))
        (return-from outer-block :returned)))
    (is (null (castam::elaboration-state-current-definition-id s)))
    (handler-case
        (castam::with-elaboration-state-slots*
            s ((castam::elaboration-state-current-definition-id "seq1")
               (castam::elaboration-state-threaded-token-scope
                (list (castam::elaboration-state-current-definition-id s))))
          (unless (equal '("seq1") (castam::elaboration-state-threaded-token-scope s))
            (error "sequential slot value not visible"))
          (error "stop"))
      (error () nil))
    (is (null (castam::elaboration-state-current-definition-id s)))
    (is (null (castam::elaboration-state-threaded-token-scope s))))
  (dolist (name '("*CURRENT-DEFINITION-ID*" "*CURRENT-CHOICE-NOMINAL-ID*"
                  "*DEFINITION-COVERAGE-COMPLETE-P*" "*THREADED-TOKEN-SCOPE*"
                  "*THREADED-ALLOW-IMPLICIT*" "*ELABORATION-FALLBACK-LEVEL*"
                  "*SOLVING-META-STACK*" "*MC-GLOBAL-ENV*" "*MC-ROOT-COUNTER*"
                  "*MC-DEFINITION-ID*" "*KERNEL-TYPE-POSITION-GLOBAL-ENV*"
                  "*KERNEL-TYPE-POSITION-ALLOWED-ID*" "*CORE-META-TRANSFORM*"
                  "*TOTAL-NODES*" "*TOTAL-EDGES*" "*TOTAL-CURRENT-NODE*"))
    (let ((symbol (find-symbol name :castam)))
      (when symbol
        (is (not (boundp symbol))))))
  (let* ((source "id: <A: Type>(A) -> A
id <- <A>(x) => x
main: Int = id(5)
")
         (first-run (elab-source source))
         (failing-run (castam:check-source "bad: MissingUnknownType = 1\n"))
         (second-run (elab-source source))
         (canonical
           (lambda (program)
             (mapcar (lambda (d)
                       (list (castam::core-definition-id d)
                             (castam::core-term->canonical-sexpr
                              (castam::core-definition-signature d))
                             (when (castam::core-definition-body d)
                               (castam::core-term->canonical-sexpr
                                (castam::core-definition-body d)))))
                     (castam::checked-program-definitions program)))))
    (declare (ignorable failing-run))
    (is (castam::checked-program-p first-run))
    (is (castam::checked-program-p second-run))
    (is (equal (funcall canonical first-run) (funcall canonical second-run)))))

(test runtime-session-counters-and-state-are-explicit
  (let ((session-a (castam::make-runtime-session))
        (session-b (castam::make-runtime-session)))
    (is (= 1 (incf (castam::runtime-session-actor-counter session-a))))
    (is (= 2 (incf (castam::runtime-session-actor-counter session-a))))
    (is (= 1 (incf (castam::runtime-session-actor-counter session-b))))
    (is (= 1 (incf (castam::runtime-session-os-world-counter session-a))))
    (is (= 0 (castam::runtime-session-os-world-counter session-b)))
    (is (= 1 (incf (castam::runtime-session-ffi-handle-counter session-b))))
    (is (= 0 (castam::runtime-session-ffi-handle-counter session-a))))
  (dolist (name '("*RUNTIME-CONTEXT*" "*SCHEDULER*" "*CURRENT-TASK*"
                  "*PROGRAM-ARGUMENTS*" "*OS-WORLD-COUNTER*" "*ACTOR-COUNTER*"
                  "*FFI-HANDLE-COUNTER*"))
    (let ((symbol (find-symbol name :castam)))
      (when symbol
        (is (not (boundp symbol)))))))

(test parameterized-nominal-choice-implicit-unification-and-instances
  ;; Implicit parameterized newtype choice must not equate distinct type arguments
  (let ((bad-box (castam:check-source
                  "Box = <A: Type>() => newtype choice { Mk(A) }
bad: Box<Int>() -> Box<String>() = x => x
main: () -> Int = () => 0
")))
    (is (typep bad-box 'castam::diagnostic))
    (is (eq :type-mismatch (castam::diagnostic-code bad-box))))
  ;; Indexed newtype choice family must not equate distinct indices
  (let ((bad-fin (castam:check-source
                  "MyFin: Nat -> Type
MyFin <- @Z => Void <| @S(k) => newtype choice { MFZ, MFS(MyFin(k)) }
bad: MyFin(1) -> MyFin(2) = x => x
main: () -> Int = () => 0
")))
    (is (typep bad-fin 'castam::diagnostic))
    (is (eq :type-mismatch (castam::diagnostic-code bad-fin))))
  ;; Instance for Box<Int>() must not resolve Eq(Box<String>())
  (let ((wrong-inst (castam:check-source
                     "Box = <A: Type>() => newtype choice { Mk(A) }
impl Eq(Box<Int>()) = { eq = (a, b) => True }
f: (Box<String>(), Box<String>()) -> Bool = (a, b) => eq(a, b)
main: () -> Bool = () => f(Mk(\"a\"), Mk(\"b\"))
")))
    (is (typep wrong-inst 'castam::diagnostic))
    (is (eq :no-instance (castam::diagnostic-code wrong-inst))))
  ;; Disjoint instances for Box<Int>() and Box<String>() must not overlap
  (let ((disjoint (castam:check-source
                   "Box = <A: Type>() => newtype choice { Mk(A) }
impl Eq(Box<Int>()) = { eq = (a, b) => True }
impl Eq(Box<String>()) = { eq = (a, b) => False }
main: () -> Bool = () => eq(Mk(1) as Box<Int>(), Mk(2) as Box<Int>())
")))
    (is (castam::checked-program-p disjoint)))
  ;; Generic instance for Box<A>() must bind A and resolve Eq(A)
  (let ((generic-eq (castam:check-source
                     "Box = <A: Type>() => newtype choice { Mk(A) }
impl <A: Type | Eq(A)> Eq(Box<A>()) = { eq = (@Mk(x), @Mk(y)) => eq(x, y) }
f: (Box<Int>(), Box<Int>()) -> Bool = (a, b) => eq(a, b)
main: () -> Bool = () => f(Mk(1), Mk(2))
")))
    (is (castam::checked-program-p generic-eq))))

(test elaborate-toplevel-mutual-impls
  ;; 1. Mutual impl Eq(Binder) <-> Eq(CoreTerm) including List(Binder) and Maybe(CoreTerm), proven total & runnable
  (let ((source "
mutual {
  Binder = {
    name: String,
    ty: CoreTerm,
    opt: Maybe(CoreTerm)
  }

  CoreTerm <- choice {
    Leaf(Int),
    Pi(List(Binder), CoreTerm)
  }
}

mutual {
  impl Eq(Binder) = {
    eq = (a, b) => eq(a.name, b.name) && eq(a.ty, b.ty) && eq(a.opt, b.opt)
  }

  impl Eq(CoreTerm) = {
    eq = (x, y) => match (x, y) {
      (@Leaf(a), @Leaf(b)) => eq(a, b),
      (@Pi(bs1, r1), @Pi(bs2, r2)) => eq(bs1, bs2) && eq(r1, r2),
      _ => False
    }
  }
}

checkTotal: total (CoreTerm, CoreTerm) -> Bool = (a, b) => eq(a, b)

main: () -> Bool = () =>
  let b1 = ({ name = \"x\", ty = Leaf(1), opt = Some(Leaf(2)) } as Binder) in
  let b2 = ({ name = \"x\", ty = Leaf(1), opt = Some(Leaf(2)) } as Binder) in
  checkTotal(Pi([b1], Leaf(3)), Pi([b2], Leaf(3)))
"))
    (is (castam::checked-program-p (castam:check-source source)))
    (is (equal "True" (castam::oracle-format-value (castam:run-source source)))))
  ;; 2. Mixing mutual types and mutual impl in one single mutual block
  (let ((mixed "
mutual {
  TreePair = { tree: Tree, weight: Int }
  Tree <- choice { Tip(Int), Node(TreePair) }

  impl Eq(TreePair) = {
    eq = (a, b) => eq(a.tree, b.tree) && eq(a.weight, b.weight)
  }

  impl Eq(Tree) = {
    eq = (x, y) => match (x, y) {
      (@Tip(a), @Tip(b)) => eq(a, b),
      (@Node(p1), @Node(p2)) => eq(p1, p2),
      _ => False
    }
  }
}

main: () -> Bool = () => eq(Node({ tree = Tip(1), weight = 2 }) as Tree, Node({ tree = Tip(1), weight = 2 }) as Tree)
"))
    (is (castam::checked-program-p (castam:check-source mixed)))
    (is (equal "True" (castam::oracle-format-value (castam:run-source mixed)))))
  ;; 3. Orphan and overlapping impl inside mutual still rejected
  (let ((orphan (castam:check-source "mutual { impl Show(Int) = { show = x => \"bad\" } }")))
    (is (typep orphan 'castam::diagnostic))
    (is (eq :orphan-instance (castam::diagnostic-code orphan))))
  (let ((overlap (castam:check-source "
MyT <- choice { Mk(Int) }
mutual {
  impl Eq(MyT) = { eq = (a, b) => True }
  impl Eq(MyT) = { eq = (a, b) => False }
}
")))
    (is (typep overlap 'castam::diagnostic))
    (is (eq :overlapping-instance (castam::diagnostic-code overlap)))))

(test higher-order-polymorphic-and-interface-method-implicit-instantiation
  ;; 1. Passing interface method `show` to higher-order `map` inside a mutual block
  (let* ((source "
mutual {
  BinderRole <- choice {
    NoneRole,
    Dictionary(String, List(CoreTerm))
  }
  CoreTerm <- choice { Leaf(Int) }

  impl Show(BinderRole) = {
    show = @NoneRole => \"bind\"
      <| @Dictionary(id, args) =>
        \"impl \" + id + show(map(args, show))
  }

  impl Show(CoreTerm) = {
    show = @Leaf(n) => show(n)
  }
}

main: () -> String = () => show(Dictionary(\"Eq\", [Leaf(1), Leaf(2)]) as BinderRole)
")
         (checked (castam:check-source source)))
    (is (eq :ok (if (castam::checked-program-p checked)
                    :ok
                    (castam:diagnostic-code checked))))
    (when (castam::checked-program-p checked)
      (is (equal "\"impl Eq[\\\"1\\\", \\\"2\\\"]\""
                 (generics-format source)))))
  ;; 2. Assigning polymorphic function to monomorphic function type
  (let* ((source "
myId: <A: Type>(A) -> A = <A: Type>(x) => x
intId: Int -> Int = myId
polyId: <A: Type>(A) -> A = myId
main: () -> Int = () => intId(40) + polyId<Int>(2)
")
         (checked (castam:check-source source)))
    (is (eq :ok (if (castam::checked-program-p checked)
                    :ok
                    (castam:diagnostic-code checked))))
    (when (castam::checked-program-p checked)
      (is (equal "42" (generics-format source)))))
  ;; 3. LSP occurrence on `show` inside `map(args, show)` records instantiated type
  (let* ((source "
f: List(Int) -> List(String) = xs => map(xs, show)
")
         (result (castam:analyze-source source :module-name "main"))
         (occurrences (castam::semantic-info-occurrences
                       (castam:analysis-result-semantic-info result)))
         (show-occ (find "show" occurrences
                         :key #'castam::semantic-occurrence-name
                         :test #'string=)))
    (is (null (castam:analysis-result-diagnostics result)))
    (is (not (null show-occ)))
    (when show-occ
      (let ((rendered (castam::lsp-format-occurrence-type
                       show-occ "main")))
        (is (not (search "<A:" rendered)))
        (is (search "Int" rendered))
        (is (search "String" rendered))))))

(test patterns-overlap-detects-overlapping-record-type-instances
  (let* ((env (castam::standard-core-environment))
         (int (castam::make-core-global :id "std:Int"))
         (rec-term (castam::make-core-record-type
                    :fields (list (castam::make-core-field :name "x" :type int))))
         (left (castam::eval-core rec-term nil env))
         (right (castam::eval-core rec-term nil env)))
    (is-true (castam::patterns-overlap-p left right nil nil))))
