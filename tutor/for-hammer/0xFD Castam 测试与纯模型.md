# 0xFD Castam 测试与纯模型

## 测试纯函数

类型检查能挡住很多错误。`affine DoorWorld(Closed)` 不会被当成 `affine DoorWorld(Open)`，`Vect(3, Int)` 不会被当成 `Vect(2, Int)`。但类型检查不知道 `length` 有没有多算一个，也不知道 `atm` 有没有扣错钱。测试就是拿具体的输入和期望输出，去检查这些逻辑。

除了在 REPL 里手动测试，还可以用标准库模块 `std:test` 把测试写成 `*.test.ctm` 文件，再交给 `castam test` 运行。

先看一个最小的测试文件。每个测试文件导入 `std:test`，用 `suite` 和 `test` 组织用例，并导出 `tests: List(Test)`：

```ctm
import("std:test")

numbers: List(Int) = [1, 2]

tests: List(Test) = [
  suite(
    "list basics",
    [
      test("length", () => expectEq(length(numbers), S(S(Z)))),
      test("head", () => expectEq(head(numbers), Some(1))),
      test("mapList", () => expectEq(mapList(numbers, x => x * 2), [2, 4])),
      test("empty head", () => expectEq(headList<Int>([]), None))
    ]
  )
]

export { tests }
```

`expectEq(actual, expected)` 扁平接收实际值与期望值（data-first，不再柯里化）。除了直接调用 `expectEq(actual, expected)` 外，若习惯管道写法，也可以配合 section 语法写成 `` actual |> `expectEq(_, expected)` ``。得益于从左到右的双向类型推导，两种写法下 `Some(1)`、`None` 这类构造子都不需要额外写 `as Maybe(Int)` 类型标注。

如果一个用例要连续检查多项条件并汇总所有失败，可以用 `expectAll`；常用断言还包括 `expectTrue`、`expectFalse`、`expectSome`、`expectNone`、`expectOk`、`expectErr` 与 `fail`：

```ctm
checkMaybe: Test = test(
  "maybe helpers",
  () =>
    expectAll(
      [
        expectSome(headList([10, 20])),
        expectNone(headList<Int>([])),
        expectTrue(1 + 1 == 2),
        expectFalse(False)
      ]
    )
)
```

保存为 `tests/basics.test.ctm` 后，运行：

```bash
$ ./impl/cl/dist/castam test
```

## 声明测试表

如果同一个函数要测很多输入，不要把 `test` 复制很多遍。把输入和期望输出放进一个列表，交给 `testEach`：

```ctm
import("std:test")

DoubleCase = { input: Int, expected: Int }

double: Int -> Int = x => x * 2

cases: List(DoubleCase) = [
  { input = 1, expected = 2 },
  { input = 2, expected = 4 },
  { input = 3, expected = 6 }
]

tests: List(Test) = [
  suite(
    "double",
    [
      testEach(
        "cases",
        cases,
        c => double(c.input) |> `expectEq(_, c.expected)`
      )
    ]
  )
]

export { tests }
```

`testEach` 会为列表中的第 1、2、3 项自动生成名为 `double > cases [1]`、`double > cases [2]`、`double > cases [3]` 的独立用例，哪一行失败就会精确报出对应编号与 `expected` / `actual` 差异。完整多组表驱动示例见仓库中的 [roman.test.ctm](../../examples/tests/src/roman.test.ctm)。

## 跳过用例与 IO 测试

尚未实现或暂时禁用的用例可以用 `skip` 占位，运行器会直接输出 `SKIP` 而不执行函数体：

```ctm
skip("pending feature", () => fail("not implemented yet"))
```

需要文件读写或并发原语的测试使用 `testIO`。函数体接收运行器提供的 `affine IO` 令牌，并返回 `affine { result: TestResult, io: affine IO }`：

```ctm
import("std:test")

tests: List(Test) = [
  suite(
    "io",
    [
      testIO(
        "roundtrip temp file",
        io =>
          do (io) {
            let! @Ok(_) = os.writeFile("/tmp/castam-demo.txt", "ok", io)
              else! _ => { result = fail("write failed"), io = io } in
            let! @Ok(text) = os.readFile("/tmp/castam-demo.txt", io)
              else! _ => { result = fail("read failed"), io = io } in
            { result = expectEq(text, "ok"), io = io }
          }
      )
    ]
  )
]

export { tests }
```

`castam test` 会为每个测试用例创建独立的运行时会话与调度器：单个用例触发运行时错误（如除零或通道死锁）只将该用例记为 `ERROR`，不会中断后续用例；用例结束时会自动关闭和回收该用例打开的非标准流文件句柄、通道与 actor。

## 测试纯模型

纯函数好测，因为它的输出只依赖输入，没有副作用。但状态机的世界令牌是抽象的，测试时拿不到真实世界，所以我们需要将其抽象为纯模型来测试：

```ctm
DoorState = choice { Closed, Open }
DoorWorld = World(DoorState)

PureWorld: DoorState -> Type
PureWorld <-
  @Closed => choice { PureClosed(List(String)) }
  <| @Open => choice { PureOpen(List(String)) }

pureInitial: affine PureWorld(Closed) = PureClosed(Nil)

pureOpen: affine PureWorld(Closed) -> affine PureWorld(Open)
pureOpen = w => w |> (@PureClosed(log) => PureOpen(Cons("open", log)))

pureClose: affine PureWorld(Open) -> affine PureWorld(Closed)
pureClose = w => w |> (@PureOpen(log) => PureClosed(Cons("close", log)))

pureRingBell: affine PureWorld(Closed) -> affine PureWorld(Closed)
pureRingBell = w => w |> (@PureClosed(log) => PureClosed(Cons("ringBell", log)))
```

`PureWorld` 按状态返回不同的 `choice` 类型，`PureClosed` / `PureOpen` 的负载保存日志，所以 `PureWorld(Closed)` 和 `PureWorld(Open)` 是不同类型。这里不用带 `affine` 的组合投影：仿射组合的投影会保持仿射多重性，日志无法直接传给 `Cons`；模式匹配 `choice` 后取出的 `log` 是无限制的 `List(String)`。测试时用同一个帮助函数读取日志：

```ctm
pureLog: affine PureWorld(Closed) -> List(String)
pureLog = w => w |> (@PureClosed(log) => log)

pureLogOpen: affine PureWorld(Open) -> List(String)
pureLogOpen = w => w |> (@PureOpen(log) => log)

pureLogOpen(pureOpen(pureInitial)) // Cons("open", Nil)
```

类型检查也会挡住错误操作：

```ctm
pureClose(pureInitial) // 错误：pureClose 要 affine PureWorld(Open)，但 pureInitial 是 affine PureWorld(Closed)
```

单个操作可以像普通的纯函数一样测试。但 `doorProg` 直接调用了世界令牌操作，要想测试它就需要先将操作抽象为接口：

```ctm
Door = interface (W: DoorState -> Type) => {
  open: affine W(Closed) -> affine W(Open),
  close: affine W(Open) -> affine W(Closed),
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
impl Door(PureWorld) = {
  open = pureOpen,
  close = pureClose,
  ringBell = pureRingBell
}
```

现在可以直接在纯模型上跑整个程序，并用 `std:test` 断言状态转换后的日志：

```ctm
doorResult: affine PureWorld(Closed) = doorProg<PureWorld>(pureInitial)

// pureLog(doorResult) => ["close", "open", "ringBell"]
```

当前参考运行时只内置 `OSWorld` 与 `os` 操作，并不会自动提供 `Door(DoorWorld)` 的实现；要操作真实世界，需要自己通过神谕或 FFI 提供对应的状态机操作。纯模型用来测试与真实实现共用的 `doorProg` 逻辑，不会出现“测试里一个版本，线上另一个版本”。

## 测试文件与运行命令

把上面的纯模型与测试放进同一个 `*.test.ctm` 模块（或者从测试模块 `import` 业务模块），导出 `tests: List(Test)`：

```ctm
// tests/door.test.ctm
import("std:test")

// ... DoorState、PureWorld、Door 与 doorProg 定义 ...

tests: List(Test) = [
  suite(
    "door pure model",
    [
      test(
        "ring, open, then close",
        () =>
          pureLog(doorProg<PureWorld>(pureInitial))
            |> `expectEq(_, ["close", "open", "ringBell"])`
      )
    ]
  )
]

export { tests }
```

使用 `castam test` 发现并运行测试：

- `castam test`：扫描当前目录（跳过 `.` 开头的隐藏目录及 `dist`、`node_modules`、`_build`）下所有 `*.test.ctm` 文件并执行
- `castam test examples/tests`：只运行指定目录下的测试文件
- `castam test examples/tests/src/roman.test.ctm`：只运行单个测试文件
- `castam test examples/tests --filter roundTrip`：按 `"suite > case"` 路径子串过滤要执行的用例

当全部用例通过或跳过（0 失败、0 错误、0 文件错误）时返回退出码 `0`；存在失败、运行时错误或未发现测试文件时返回 `1`；参数错误或路径不存在时返回 `2`。
