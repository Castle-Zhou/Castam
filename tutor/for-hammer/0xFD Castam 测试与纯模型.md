# 0xFD Castam 测试与纯模型

## 测试纯函数

类型检查能挡住很多错误。`affine DoorWorld(Closed)` 不会被当成 `affine DoorWorld(Open)`，`Vect(3, Int)` 不会被当成 `Vect(2, Int)`。但类型检查不知道 `length` 有没有多算一个，也不知道 `atm` 有没有扣错钱。测试就是拿具体的输入和期望输出，去检查这些逻辑。

除了在 REPL 里手动测试，我们还可以把测试写在程序里。

先写一个最小的测试函数。它比较期望值和实际值，相等返回空列表，不相等返回一条失败信息：

```ctm
check: <A: Type | Eq(A) & Show(A)>(String, A, A) -> List(String)
check = <A: Type | Eq(A) & Show(A)>(name, expected, actual) =>
  if eq(expected, actual) then
    Nil
  else
    Cons(name + ": expected " + show(expected) + ", got " + show(actual), Nil)
```

其中 `Nil` 表示成功，`Cons` 表示一条失败信息。多个测试可以用 `append` 或 `concat` 连接：

```ctm
append: <A: Type>(List(A), List(A)) -> List(A)
append <- <A: Type>(
  (@Nil, lst) => lst
  <| (@Cons(car, cdr), lst) => Cons(car, append(cdr, lst))
)


concat: <A: Type>(List(List(A))) -> List(A)
concat <- <A: Type>(
  (@Nil) => Nil
  <| (@Cons(lst, cdr)) => append(lst, concat(cdr))
)
```

试试测试 `length`、`head`、`mapList`：

```ctm
numbers: List(Int) = [1, 2]

failures: List(String) = concat([
  check("length", S(S(Z)), length(numbers)),
  check("head", Some(1), head(numbers)),
  check("mapList", [2, 4], mapList(`_ * 2`, numbers))
])
```

`failures` 是空列表，说明三个测试都过了。

## 声明测试表

如果同一个函数要测很多输入，不要把 `check` 复制很多遍。把输入和期望输出放进一个列表：

```ctm
DoubleCase = { input: Int, expected: Int }

double: Int -> Int = (x) => x * 2

cases: List(DoubleCase) = [
  { input = 1, expected = 2 },
  { input = 2, expected = 4 },
  { input = 3, expected = 6 }
]

doubleFailures: List(String) = concat(mapList(
  (c) => check("double(" + show(c.input) + ")", c.expected, double(c.input)),
  cases
))
```

这样只需要声明测试表 `cases`，就可以自动生成所有测试的失败信息列表。

## 测试纯模型

纯函数好测，因为它的输出只依赖输入，没有副作用。但状态机的世界令牌是抽象的，测试时拿不到真实世界，所以我们需要将其抽象为纯模型来测试：

```ctm
DoorState = choice { Closed, Open }
DoorWorld = World(DoorState)

PureWorld = (s: DoorState) => { log: List(String), state: s }

pureInitial: affine PureWorld(Closed) = { log = Nil, state = Closed }

pureOpen: affine PureWorld(Closed) -> affine PureWorld(Open)
pureOpen = (w) => { log = Cons("open", w.log), state = Open }

pureClose: affine PureWorld(Open) -> affine PureWorld(Closed)
pureClose = (w) => { log = Cons("close", w.log), state = Closed }

pureRingBell: affine PureWorld(Closed) -> affine PureWorld(Closed)
pureRingBell = (w) => { log = Cons("ringBell", w.log), state = Closed }
```

`PureWorld` 是普通组合，`log` 和 `state` 都能直接看。测试就是比较日志：

```ctm
check("open log",
  Cons("open", Nil),
  pureOpen(pureInitial).log)
```

类型检查也会挡住错误操作：

```ctm
pureClose(pureInitial) // 错误：pureClose 要 affine PureWorld(Open)，但 pureInitial 是 affine PureWorld(Closed)
```

单个操作可以像普通的纯函数一样测试。但 `doorProg` 直接调用了神谕操作，要想测试它就需要先将操作抽象为接口：

```ctm
Door = interface (W: DoorState -> Type) => {
  open: affine W(Closed) -> affine W(Open)
  close: affine W(Open) -> affine W(Closed)
  ringBell: affine W(Closed) -> affine W(Closed)
}
```

`W` 是一个类型构造器，`DoorWorld` 和 `PureWorld` 都可以填进去。`doorProg` 改成对 `W` 泛型：

```ctm
doorProg: <W: DoorState -> Type | Door(W)>(affine W(Closed)) -> affine W(Closed)
doorProg = <W: DoorState -> Type | Door(W)>(d) =>
  d |> ringBell |> open |> close
```

纯模型实现 `Door(PureWorld)`：

```ctm
Door(PureWorld) = impl {
  open = pureOpen,
  close = pureClose,
  ringBell = pureRingBell
}
```

现在可以直接在纯模型上跑整个程序：

```ctm
doorResult: affine PureWorld(Closed) = doorProg<PureWorld>(pureInitial)

check("door log",
  Cons("close", Cons("open", Cons("ringBell", Nil))),
  doorResult.log)
```

真实程序里，`Door(DoorWorld)` 由运行时提供。`doorProg` 不用改，就能在真实世界和纯模型上跑。测试和运行共用同一段状态机逻辑，不会出现“测试里一个版本，线上另一个版本”。

## 测试模块

测试就是一个普通模块。把 `check`、`append`、`concat`、`report` 和用例放进去，最后导出一个 `main`：

```ctm
// test/door.ctm
...
report: List(String) -> String
report =
  (@Nil) => "ok"
  <| (@Cons(car, cdr)) => car

os = import("os")

OSState = choice { Ready, Running, Done }
OSWorld = World(OSState)

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, args } = os.start(w0) in
  let @ = { io1 = io0 |> os.print(report(failures)) } in
  w1 |> os.exit(io1)

export { main }
```

这样测试就可以跟普通 Castam 程序一样运行，测试逻辑和真实逻辑完全一致。
