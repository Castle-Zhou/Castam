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

PureWorld: DoorState -> Type
PureWorld <- (@Closed) => choice { PureClosed(List(String)) }
         <| (@Open) => choice { PureOpen(List(String)) }

pureInitial: affine PureWorld(Closed) = PureClosed(Nil)

pureOpen: affine PureWorld(Closed) -> affine PureWorld(Open)
pureOpen = (w) =>
  w |> ( (@PureClosed(log)) => PureOpen(Cons("open", log)) )

pureClose: affine PureWorld(Open) -> affine PureWorld(Closed)
pureClose = (w) =>
  w |> ( (@PureOpen(log)) => PureClosed(Cons("close", log)) )

pureRingBell: affine PureWorld(Closed) -> affine PureWorld(Closed)
pureRingBell = (w) =>
  w |> ( (@PureClosed(log)) => PureClosed(Cons("ringBell", log)) )
```

`PureWorld` 按状态返回不同的 `choice` 类型，`PureClosed` / `PureOpen` 的负载保存日志，所以 `PureWorld(Closed)` 和 `PureWorld(Open)` 是不同类型。这里不用带 `affine` 的组合投影：仿射组合的投影会保持仿射多重性，日志无法直接传给 `Cons`；模式匹配 `choice` 后取出的 `log` 是无限制的 `List(String)`。测试时用同一个帮助函数读取日志：

```ctm
pureLog: affine PureWorld(Closed) -> List(String)
pureLog = (w) => w |> ( (@PureClosed(log)) => log )

pureLogOpen: affine PureWorld(Open) -> List(String)
pureLogOpen = (w) => w |> ( (@PureOpen(log)) => log )

pureLogOpen(pureOpen(pureInitial)) // Cons("open", Nil)
```

类型检查也会挡住错误操作：

```ctm
pureClose(pureInitial) // 错误：pureClose 要 affine PureWorld(Open)，但 pureInitial 是 affine PureWorld(Closed)
```

单个操作可以像普通的纯函数一样测试。但 `doorProg` 直接调用了世界令牌操作，要想测试它就需要先将操作抽象为接口：

```ctm
Door = interface (W: DoorState -> Type) => {
  open: affine W(Closed) -> affine W(Open)
  close: affine W(Open) -> affine W(Closed)
  ringBell: affine W(Closed) -> affine W(Closed)
}
```

`W` 是一个类型构造器，`PureWorld` 可以填进去。`doorProg` 改成对 `W` 泛型：

```ctm
doorProg: <W: DoorState -> Type | Door(W)>(affine W(Closed)) -> affine W(Closed)
doorProg = <W: DoorState -> Type | Door(W)>(d) =>
  close<W>(open<W>(ringBell<W>(d)))
```

这里给接口方法显式传入类型构造器 `W`，让接口方法解析到当前实现。纯模型实现 `Door(PureWorld)`：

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

pureLog(doorResult)
// Cons("close", Cons("open", Cons("ringBell", Nil)))
```

当前参考运行时只内置 `OSWorld` 与 `os` 操作，并不会自动提供 `Door(DoorWorld)` 的实现；要操作真实世界，需要自己通过神谕或 FFI 提供对应的状态机操作。纯模型用来测试与真实实现共用的 `doorProg` 逻辑，不会出现“测试里一个版本，线上另一个版本”。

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

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 @ world, io0 @ io, args } = os.start(w0) in
  let @ = { io1 = io0 |> os.print(report(failures)) } in
  w1 |> os.exit(io1)

export { main }
```

这样测试就可以跟普通 Castam 程序一样运行，测试逻辑和真实逻辑完全一致。
