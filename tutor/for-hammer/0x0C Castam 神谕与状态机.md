# 0x0C Castam 神谕与状态机

## 纯函数与外部世界

纯函数的输出只依赖输入，不依赖外部状态，也不会产生副作用。对于同样的输入，它总是产生相同的输出。

但程序要读输入、写输出、取时钟、访问网络。这些操作会改变外部世界，不能是普通纯函数。

涉及外部操作时，total 只保证语言内的计算能够正常完成，不承诺外部世界一定响应。控制台输入、网络等操作是否阻塞，由相应的神谕 API 说明。类型级计算还必须是纯的，不能使用这些外部操作。

为了在保持纯函数性质的同时与外部世界交互，Castam 引入了世界令牌来表示外部世界：

```ctm
World: (M: Type) -> (s: M) -> Type
```

`affine World(M)(s)` 是仿射令牌类型，表示状态机 `M` 当前状态为 `s` 的外部世界令牌。`s` 是一个状态值，不是状态类型。跟变体和组合不同，`World` 是一个抽象类型族，由运行时提供，是神谕类型。

> 提示：神谕类型指由运行时提供实现或编译器内置的类型，程序无法自己定义其构造子。

神谕类型有稳定身份，但和其他类型一样不能挂类型命名空间；底层操作作为 prelude 顶层神谕函数声明（如 `arraySlice`、`stringLength`），用户常用的分组 API 位于 `std:array`、`std:string` 等标准库模块中。

下面每个例子都会给状态机起一个别名，例如 `DoorWorld = World(DoorState)`。`World` 本身是原语，只声明一次。

令牌的操作构成了状态机。

### 神谕声明

神谕由 `=` 右侧的 `oracle` 标记实现来源，可以是内联签名 `Name: Type = oracle`，也可以是分离签名 `Name: Type` 加 `Name = oracle`。`oracle` 声明可以写在普通 `.ctm` 模块，也可以写在同名 `.d.ctm` 声明文件中，名字必须是普通标识符（不能带点），且 `oracle` 仅允许作为顶层绑定的完整右值（不能出现在表达式内部或与 `<-` 连用）：

```ctm
Array: (Nat, Type) -> Type = oracle
arrayFromVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Array(n, A) = oracle
arrayToVect: <A: Type, n: erase Nat>(Array(n, A)) -> Vect(n, A) = oracle
```

`os.print`、`os.reader.readLine`、`os.writer.writeLine` 都不是命名空间：`os` 是核心 prelude 提供的组合值，`reader` 和 `writer` 是它的嵌套组合字段，`.` 只是普通组合字段投影。

当模块中的 `.ctm` 或 `.d.ctm` 含有 `oracle` 声明时，模块需要 `.ffi.ctm` 绑定清单。`.ffi.ctm` 校验模块内所有 `oracle` 声明，绑定条目同样使用 `= oracle { ... }` 与普通标识符名，例如 `arrayFromVect = oracle { ... }`。神谕的类型与函数区分、绑定校验、效果签名和多线程安全边界保持不变。模块可以使用普通函数包装原始神谕，只导出安全的公开 API。

## 多重性

有些值在运行时不能随便复制。世界令牌就是这样，复制一个令牌，等于把外部世界复制成两份。Castam 用多重性来限制一个值在运行时能用多少次。

`World(M)(s)` 的令牌是仿射的，需要用 `affine` 来限定：

```ctm
op: affine World(M)(s) -> affine World(M)(t)
```

`affine` 使值最多用一次，当然也可以不用，但一定不能复制。

默认的类型没有限制，可以随意使用。

`linear` 限定的值能且只能用一次，多了少了都不行。复制和丢弃也不被允许。

`erase` 的值在类型里可以随便引用，但是在运行时不存在。`lengthVect` 的 `n: erase Nat` 就是 `erase`。

`erase` 的值本身不能在运行时直接匹配（例如直接对 `n: erase Nat` 写 `@Z` / `@S(k)`），因为它在运行时不存在。但类型里引用了它的运行时值可以匹配构造子：例如 `xs: Vect(n, A)` 本身在运行时存在，即使 `n` 标了 `erase`，也可以直接对 `xs` 写 `(@Nil)` / `(@Cons(x, rest))` 分支，由编译器在分支里精化 `n` 与相关类型。

多重性也有松紧之分。没有限制的值可以当任何多重性用。`affine` 还可以传入需要 `linear` 和 `erase` 值的函数中。`linear` 和 `erase` 无法传入需要别的多重性限制的函数中。

组合的键和 `choice` 负载也可以带多重性：

```ctm
{ line: String, next: affine World(M)(s) }
```

含仿射或线性多重性键的组合不能整个复制。键也可以分别投影，纯键不受限，有约束的键受各自多重性约束。

## IO 操作

OS 的生命周期由 `OSWorld` 令牌表示。入口从 `Ready` 开始，运行期在 `Running`，最后到 `Done`。

`OSState` 和 `OSWorld` 由核心 prelude 提供，`OSWorld` 是 `World(OSState)` 的别名；用户程序无需重新声明。运行时向入口发放初始的 `affine OSWorld(Ready)` 令牌。

`OSWorld` 只负责进程生命周期和退出码。控制台、随机数这类共享服务使用另一类环境能力令牌 `affine IO`。`IO` 没有状态索引，不可复制，通过消费和返回传递使用权限。在值签名中，环境能力令牌统一写 `affine IO`。裸 `IO` 只表示类型名。

核心内置的环境权限只有 `IO`。`World`、`Sender`、`Receiver`、`Join` 和线性资源令牌属于资源权限或生命周期义务，不要求额外的 `IO`。持有 `IO` 也不能直接操作已有的 `World` 资源。

`os.start` 是启动边界，也是唯一发放根 `IO` 的地方：

```ctm
os.start: affine OSWorld(Ready)
  -> { world: affine OSWorld(Running), io: affine IO, args: List(String) }
```

它消费 `Ready` 令牌，返回运行中的 OS 令牌、根 `affine IO` 以及进程启动时确定的参数 `List(String)`。不存在通用的 `World -> affine IO` 转换。

进程退出由 `OSWorld` 令牌负责：

```ctm
os.exit: (affine OSWorld(Running), affine IO) -> affine OSWorld(Done)
os.exitWithCode: (affine OSWorld(Running), Int, affine IO) -> affine OSWorld(Done)
os.exitFailure: (affine OSWorld(Running), Int, affine IO) -> affine OSWorld(Done)
```

`os.exit` 表示正常退出，退出码为 0。`os.exitWithCode(world, code, io)` 以显式给定的退出码退出，`code` 允许 `0–255`。`os.exitFailure(world, code, io)` 表示失败退出，`code` 要求 `1–255`；超出范围或收到 0 会报 `:invalid-argument` 运行时错误。它们同时消费 `affine IO` 和 `OSWorld(Running)`，退出后没有 `affine IO` 令牌可用，不能再执行需要 `IO` 的操作。正常退出写 `os.exit(w, io)`，显式退出码写 `os.exitWithCode(w, code, io)`，失败退出写 `os.exitFailure(w, code, io)`。

控制台和效果随机操作是 prelude 组合值 `os` 的字段（下面是字段签名，不是挂在 `IO` 类型上的方法）：

```ctm
os.print: (String, affine IO) -> { result: Unit, io: affine IO }
os.readLine: affine IO -> { result: ReadLine, io: affine IO }
os.randomInt: (Int, Int, affine IO) -> { result: Int, io: affine IO }
```

`ReadLine` 是 `choice { Line(String), Eof, Failed(IOError) }`。`IOError` 包含 `NotFound(String)`、`PermissionDenied(String)`、`InvalidPath(String)` 和 `IoFailure(String)` 四个分支。读到空行是 `Line("")`，没有更多输入是 `Eof`，读取失败是 `Failed(IOError)`。

`os.print` 返回 `{ result: Unit, io: affine IO }`。`os.readLine` 返回 `ReadLine` 结果和下一个 `IO`。`os.randomInt(lo, hi, io)` 返回闭区间 `[lo, hi]` 内的整数和下一个 `IO`。它们不改变 `OSWorld` 的状态。

`os` 是核心 prelude 提供的组合值，字段包含进程控制、标准流、文件和系统查询等神谕。`os.print` 等写法是对该组合字段的投影。

可以用模式绑定 `let @{ ... } = ... in` 和开放绑定 `let @ = { ... } in` 中写入依赖组合来解构返回值、串联令牌。

至此，我们终于可以写出一个 Hello World 了：

```ctm
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 = world, io0 = io, args } = os.start(w0) in
  let @{ io1 = io } = os.print("Hello World", io0) in
  os.exit(w1, io1)
```

试试读操作：

```ctm
readHello: affine IO -> { result: Unit, io: affine IO }
readHello = (io) =>
  let @{ line = result, io1 = io } = os.readLine(io) in
  line |> (
    (@Line(text)) => os.print("Hello " + text, io1)
    <| (@Eof) => { result = {}, io = io1 }
    <| (@Failed(_)) => { result = {}, io = io1 }
  )
```

## 令牌穿线

用 `let @{ ... } = ... in` 串起多个令牌操作时，每个返回值都要写出完整的组合模式。Castam 提供 `do` 块来自动重绑返回的令牌，消除 `io0` / `io1`、`writer0` / `writer1` 这类递增命名样板，同时保持所有调用参数显式传全。

`do` 后的括号列出要托管的令牌变量。这些变量来自外层作用域的同名绑定，要求名称唯一、类型互异；在块内是局部重绑定，块结束后不泄漏。块的最后一条表达式是 `do` 的值。每一步操作写成 `let!`，它绑定结果组合的 `result` 字段，并把返回结果中与托管令牌同名的字段自动重绑覆盖对应变量。

```ctm
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ world, io, args } = os.start(w0) in
  do (io, world) {
    let! _ = os.print("Hello World", io) in
    os.exit(world, io)
  }
```

`os.print("Hello World", io)` 与其他 `os.*` 操作一样返回 `{ result: Unit, io: affine IO }`。`let! _ = os.print(..., io)` 按字段名自动重绑 `io` 令牌。`os.exit(world, io)` 在块的最后表达式位置显式消费 `world` 和更新后的 `io`，块的值是 `OSWorld(Done)`。

参与穿线的操作统一返回带 `result` 和令牌字段的组合（`let!` 右侧必须返回组合；不接受直接返回单个裸令牌的函数，纯 `T1 -> T2` 转换请直接写 `let tok = f(tok) in`）：

```ctm
{ result: A, io: affine IO }
{ result: A, reader: affine Reader, io: affine IO }
{ result: A, writer: affine Writer, io: affine IO }
{ result: A, world: affine OSWorld(s), io: affine IO }
```

`let!` 按字段名更新同名令牌变量。`io` 字段更新 `do` 头部的 `io`，`reader` 更新 `reader`，`world` 更新 `world`。结果组合没有出现的已用令牌视为被消费。例如 `os.reader.close(reader, io)` 消费 `reader`，返回值只带 `io`，之后的步骤不能再使用 `reader`。

`do` 块不做任何隐式参数注入：无论是 `let!` 右侧、`else!` 分支、普通 `let` 还是尾表达式，所有调用都与块外一样显式传入全部参数。普通 `let` 只做常规绑定，不重绑令牌。需要从返回值中同时取出非托管字段（如 `reader` / `writer` / `tx` / `rx`）时，继续使用普通 `let @{ reader, io } = os.stdin(io) in ...`。

```ctm
readHello: affine IO -> { result: Unit, io: affine IO }
readHello = (io) =>
  do (io) {
    let! line = os.readLine(io) in
    line |> (
      (@Line(text)) => os.print("Hello " + text, io)
      <| (@Eof) => { result = {}, io = io }
      <| (@Failed(_)) => { result = {}, io = io }
    )
  }
```

`do (io, reader)` 同时托管两个令牌：

```ctm
printLine: (affine Reader, affine IO) -> { result: Unit, io: affine IO }
printLine = (reader, io) =>
  do (io, reader) {
    let! line = os.reader.readLine(reader, io) in
    let! _ = os.reader.close(reader, io) in
    line |> (
      (@Line(text)) => os.print(text, io)
      <| (@Eof) => { result = {}, io = io }
      <| (@Failed(_)) => { result = {}, io = io }
    )
  }
```

`os.reader.close(reader, io)` 的返回值没有 `reader` 字段，所以 `reader` 在这一步之后被消费，块内只剩 `io` 令牌。

`let!` 也支持反驳模式。模式匹配的是结果组合的 `result` 字段。结果组合里的令牌字段在模式匹配前已经更新，所以成功分支和失败分支都使用新的令牌。可反驳模式需要写 `else` 或 `else!`：

```ctm
readOne: affine IO -> { result: Unit, io: affine IO }
readOne = (io) =>
  do (io) {
    let! @Line(text) = os.readLine(io) else! {
      @Eof => os.print("eof", io),
      @Failed(err) => os.print("read failed", io)
    } in
    os.print(text, io)
  }
```

- `else` 后面是普通兜底值，不需要失败负载时可以写 `let! @Line(text) = os.readLine(io) else os.print("eof", io) in ...`。
- `else!` 后面是从失败值到结果类型的处理器，推荐直接写 `{ @Pat => body, ... }` 分支块（与 `match (x) { ... }` 同构），也兼容单分支 lambda 或具名处理函数。
- 可反驳模式没有 `else` 或 `else!` 时报穷尽性错误。
- 分支覆盖按成功模式和 `else!` 处理器分支合并检查。处理器不用重复覆盖成功模式已经匹配的构造子。

`let!` 只允许直接出现在 `do` 块的绑定链中。`<-` 仍然只用于递归定义。

## 状态机

先来看看一扇门，它有两个状态：

```ctm
DoorState = choice { Closed, Open }

DoorWorld = World(DoorState)
```

`affine DoorWorld(Closed)` 是门关着的时候的令牌，`affine DoorWorld(Open)` 是门开着的时候的令牌。它们的类型不同。

门的状态变化可以用操作来表示：

```ctm
open: affine DoorWorld(Closed) -> affine DoorWorld(Open)
close: affine DoorWorld(Open) -> affine DoorWorld(Closed)
ringBell: affine DoorWorld(Closed) -> affine DoorWorld(Closed)
```

其中，`open` 和 `ringBell` 只作用于关着的门，`close` 只作用于开着的门。类型签名明确规定了每个操作适用的状态。

状态机接入运行时后，程序从运行时拿到初始令牌：

```ctm
initial: affine DoorWorld(Closed)
```

可以用 `|>` 将初始令牌传递给一系列操作，形成状态机的执行流程：

```ctm
doorProg: affine DoorWorld(Closed) -> affine DoorWorld(Closed)
doorProg = d => d |> ringBell |> open |> close
```

一个状态可能会转移到多种状态，比如 `tryOpen` 操作可能成功，也可能卡住：

```ctm
tryOpen: affine DoorWorld(Closed) ->
         choice { Opened(affine DoorWorld(Open)), Jammed(affine DoorWorld(Closed)) }

tryOpenProg: affine DoorWorld(Closed) -> affine DoorWorld(Closed)
tryOpenProg = (d0) =>
  d0 |> tryOpen |> (
    (@Opened(d1)) => d1 |> close
    <| (@Jammed(d2)) => d2
  )
```

`tryOpenProg` 会根据 `tryOpen` 的结果选择不同的执行路径。但最终只会有一个令牌返回，不会复制令牌。

---

再来看看一个 ATM 机的例子：

```ctm
ATMState = choice { Ready, CardInserted, Session }

ATMWorl = World(ATMState)

PIN = newtype String
```

它的操作有：

```ctm
insertCard: affine ATMWorl(Ready) -> affine ATMWorl(CardInserted)

getPIN: affine ATMWorl(CardInserted) ->
        { pin: PIN, next: affine ATMWorl(CardInserted) }

checkPIN: (affine ATMWorl(CardInserted), PIN) ->
          choice { Correct(affine ATMWorl(Session)), Incorrect(affine ATMWorl(CardInserted)) }

getAmount: affine ATMWorl(Session) ->
           { amount: Nat, next: affine ATMWorl(Session) }

dispense: (affine ATMWorl(Session), Nat) -> affine ATMWorl(Session)
```

`ejectCard` 要把有卡的状态送回 `Ready`。用 `HasCard(s)` 只允许有卡的状态：

```ctm
HasCard: (s: ATMState) -> Type
HasCard = @Ready => Void
  <| @CardInserted => Unit
  <| @Session => Unit

ejectCard: (s: ATMState, HasCard(s), affine ATMWorl(s)) -> affine ATMWorl(Ready)
```

其中 `@Ready` 对应的类型是 `Void`，表示没有卡的状态不允许调用 `ejectCard`。`@CardInserted` 和 `@Session` 对应的类型是 `Unit`，表示有卡的状态允许调用 `ejectCard`，但没有额外信息。

`atm` 从 `Ready` 开始，最后回到 `Ready`：

```ctm
atm: affine ATMWorl(Ready) -> affine ATMWorl(Ready)
atm = (d0) =>
  let @ = { d1 = insertCard(d0) } in
  let @{ pin, d2 = next } = getPIN(d1) in
  checkPIN(d2, pin) |> (
    (@Correct(d3)) =>
      let @{ amount, d4 = next } = getAmount(d3) in
        ejectCard(Session, {}, dispense(d4, amount))
    <| (@Incorrect(d3)) => ejectCard(CardInserted, {}, d3)
  )
```

可以发现，Castam 的标准库与世界操作统一采用扁平非柯里化与 data-first 签名：状态机/句柄主体通常排在第一参数，业务参数在中间，附带 `affine IO` 时放在最后一位；依赖参数（如上例 `ejectCard` 中的 `s`）保持在被引用参数之前。

## 仿射规则

`affine World(M)(s)` 是仿射的，这意味着每个令牌在程序中最多使用一次，不能复制或重复使用同一个 `affine World(M)(s)` 令牌，只能将其传递给操作、丢弃令牌或绑定到新的名称。违反仿射规则会导致类型错误：

```ctm
bad: affine DoorWorld(Closed) -> affine DoorWorld(Closed)
bad = (d0) =>
  let @ = { d1 = ringBell(d0) } in
  d0 |> open // 错误，重复使用令牌。d0 已经被用在 ringBell 中。
```

类型检查器会拒绝这个定义，因为 `d0` 被用了两次。

纯值不受这个限制。`Int`、普通组合、`choice` 的纯分支都可以随便用。

函数应用 `f(a)` 里，`f` 和 `a` 不能同时使用同一个令牌。`let @ = { x = e1, y = e2 } in body` 也一样，`e1`、`e2`、`body` 各自用的令牌必须互不相交。绑定出来的 `x` / `y` 如果含令牌，也按仿射处理。模式绑定 `let @{ ... } = e in body` 同理，`e` 只求值一次，拆出来的键各自受约束。

`<|` 分支里，一个令牌最多进一个分支，每个分支各拿一个。含令牌的组合不能整体复制。纯键投影不受限，带令牌的键投影消耗该键。含令牌的 `choice` 也按仿射处理，case 消去消耗一次。

闭包捕获令牌时，闭包本身也是仿射的。

## 纯模型与运行时

`World(M)(s)` 是抽象的，由运行时提供。测试时可以用一个按状态索引的纯类型代替它。由于 `affine` 组合的投影会保持仿射多重性，纯模型用 `choice` 包住各状态的日志，再通过模式匹配取出可自由使用的纯日志：

```ctm
DoorState = choice { Closed, Open }

PureWorld: DoorState -> Type
PureWorld <- (@Closed) => choice { PureClosed(List(String)) }
  <| (@Open) => choice { PureOpen(List(String)) }

pureInitial: affine PureWorld(Closed) = PureClosed(Nil)

pureOpen: affine PureWorld(Closed) -> affine PureWorld(Open)
pureOpen = (w) =>
  w |> ( (@PureClosed(log)) => PureOpen(Cons("open", log)) )
```

`PureWorld(Closed)` 和 `PureWorld(Open)` 是不同类型，`pureOpen` 只能作用在关着的纯世界上。测试时可以这样读出日志：

```ctm
pureLog: affine PureWorld(Closed) -> List(String)
pureLog = (w) => w |> ( (@PureClosed(log)) => log )

pureLogOpen: affine PureWorld(Open) -> List(String)
pureLogOpen = (w) => w |> ( (@PureOpen(log)) => log )

pureLogOpen(pureOpen(pureInitial)) // Cons("open", Nil)
```

真实实现可以通过操作系统句柄或 FFI 提供同样的状态转移，纯模型则用普通数据模拟它，两者的操作签名一致。类型检查器只看到操作签名，仿射检查在编译期完成，运行时不需要检查令牌是否已使用。

## 并发神谕

并发计算和并发 IO 由运行时神谕提供，类型检查器只看签名。并发使用两类令牌：

- `World(M)(s)` 是独占状态令牌，不能被通用操作复制或分裂。要交给其它 actor，只能在状态或消息中移动。
- `affine IO` 是环境能力令牌，没有状态索引，不可复制。`spawn` 是唯一显式的 IO 能力分叉点，运行时为子 actor 的 handler 提供独立的 `affine IO`。

```ctm
IO
Actor: (M: Type) -> Type
Join: (S: Type) -> Type
Sender: (A: Type) -> Type
Receiver: (A: Type) -> Type

spawn: <S: Type, M: Type>(
  linear S,
  linear ((linear S, linear M, affine IO) ->
          linear { state: linear S, io: affine IO }),
  affine IO
) -> { io: affine IO, actor: Actor(M), join: linear Join(S) }

actorSend: <M: Type>(Actor(M), linear M, affine IO)
  -> { result: choice { Sent, Closed(linear M) }, io: affine IO }

actorStop: <M: Type>(Actor(M), affine IO) -> affine IO

actorJoin: <S: Type>(linear Join(S), affine IO)
  -> { state: linear S, io: affine IO }

channel: <A: Type | Unrestricted(A)>(Nat, affine IO)
  -> { tx: affine Sender(A), rx: affine Receiver(A), io: affine IO }

channelSend: <A: Type | Unrestricted(A)>(affine Sender(A), A, affine IO)
  -> { result: choice { Sent, Closed }, tx: affine Sender(A), io: affine IO }

channelRecv: <A: Type | Unrestricted(A)>(affine Receiver(A), affine IO)
  -> { result: choice { Msg(A), Closed }, rx: affine Receiver(A), io: affine IO }
```

`Actor(M)` 是可复制的发送句柄，`M` 是消息类型。`spawn(state0, handler, io)` 消费初始状态、handler 和父 `affine IO`，返回新的父 `affine IO`、句柄 `Actor(M)` 和线性结束句柄 `Join(S)`。运行时给子 actor 的 handler 提供自己的 `affine IO`。handler 逐条处理消息，消费状态、消息和 `affine IO`，返回新的 `{ state, io }` 组合。actor 的状态 `S` 对外不可见，可以包含 `affine World(M)(s)`、线性文件、`Sender` 等资源。初始状态整体移动进入 actor，泛型签名不分析内部字段。`actorJoin` 返回最终状态 `S`，线性 `Join(S)` 保证它必须恰好被使用一次。

每条消息 `M` 以线性方式交给 handler。发送成功就移动给 handler，发送失败用 `Closed(linear M)` 原样返还，不静默丢失资源。每个 actor 的 `mailbox` 按入队顺序处理，跨 actor 没有全局顺序。mailbox 容量由运行时配置决定，不写在 `spawn` 签名里。队列满时 `actorSend` 阻塞，直到出现空位或 actor 停止。`actorStop` 设置停止状态，此前入队的消息处理完后退出。停止后的 `actorSend` 立即返回 `Closed(linear M)`。`actorJoin` 在还没有停止请求时先请求停止，等待退出并返回最终状态。

`channel(capacity, io)` 返回有向的仿射端点 `Sender(A)` 和 `Receiver(A)`。容量 `Nat` 提供有界缓冲和背压。`0` 表示会合，发送阻塞直到有接收方就绪。容量大于 0 时缓冲满则发送阻塞。通道内消息按发送顺序传递。任一端点被丢弃后，通道关闭；此后 `channelRecv` 和 `channelSend` 都幂等地返回 `{ result = Closed, tx/rx, io }` 并保留端点，便于在 `do (io, tx, rx)` 中自动重绑（可失败模式必须配穷尽 `else!`）。通道收发同时消费并返回 `affine IO`，避免 `OSWorld` 进入 `Done` 后还保留可用端点继续操作。

`A` 带 `Unrestricted(A)` 约束，表示 `A` 的每个运行时值都可以自由复制和丢弃。这个约束由编译器判断并在运行时擦除。`Int`、`List(Int)` 和纯组合满足该约束。`World`、`IO`、`Sender`、`Receiver`、`Join` 不满足。函数类型按外层多重性判断，无限制函数类型满足，`affine`、`linear` 和 `erase` 函数类型不满足。用户不能为 `Unrestricted(A)` 编写 `impl`。通道关闭时缓冲区里未消费的消息可能被丢弃，只有无限制值才能作为负载。需要移动线性资源时走 actor 状态或 actor 消息。多个生产者通过共享可复制的 `Actor(M)` 句柄实现，多个消费者通过 actor 分发。

一个求和的 actor。状态和消息都用 `C` 包装成 `choice`，在 handler 里用模式匹配取出纯 `Int` 后再相加：

```ctm
C = choice { Count(Int) }

sendCount: (Actor(C), linear C, affine IO) -> affine IO
sendCount = (a, m, io) =>
  let r = actorSend<C>(a, m, io) in
  let @{ res = result, io1 = io } = r in
  res |> (
    (@Sent) => io1
    <| (@Closed(m1)) => let @Count(_) = m1 in io1
  )

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ io1 = io, a = actor, j = join } = spawn<C, C>(Count(0), (sum, msg, io) =>
    let @Count(x) = sum in
    let @Count(y) = msg in
    { state = Count(x + y), io = io }, io0) in
  let io2 = sendCount(a, Count(1), io1) in
  let io3 = sendCount(a, Count(2), io2) in
  let io4 = sendCount(a, Count(3), io3) in
  let @{ st = state, io5 = io } = actorJoin<C>(j, io4) in
  let @Count(sumTotal) = st in
  let @ = { io6 = os.print(show(sumTotal), io5) } in
  os.exit(w1, io6)
```

`World` 状态机不能分叉。`Door` 的 `Closed` 和 `Open` 只能由一个所有者管理。要把状态机交给子 actor，就把它放进 actor 初始状态 `S` 或消息里移动过去，父 actor 之后不能再使用它，退出时通过 `Join` 取回。

### 并发语义约定

- 调度、阻塞和唤醒由运行时负责。当前语义不承诺调度公平性、跨 actor 全局消息顺序、无死锁或消息在有限时间内送达。
- 阻塞中的 `actorSend`、`channelSend`、`channelRecv`、`actorJoin` 可能无限等待。只有对端关闭、停止流程或进程终止能解除等待。
- 未处理的运行时错误终止整个进程。可恢复失败必须通过 `Result` 或 `choice` 携带状态返回。
- 取消、超时和 `select` 不属于当前范围，后续作为新增神谕原语加入，不改变现有令牌的所有权规则。

## 神谕分类

神谕按操作形式分为集合形式和令牌形式两类。

集合形式神谕以“内建值 + 纯函数”的形式提供，操作只返回新值，不消费令牌，不改变已有值，遵守持久语义。`Int`、`Float`、`Char`、`String` 的运算、`Array` 的底层原语和纯随机 `Seed` 都属于这一类。这里要区分“能通过类型级 pure/total 门禁”和“能在类型层实际归约”两件事：

- prelude 中的非效果 `oracle` 声明自动获得定义级 `pure-p = t` 和 `total-p = t`（普通用户模块里的纯 FFI oracle 默认 `pure-p = t` 但 `total-p = nil`）。凡 `pure-p` 与 `total-p` 都为 `t` 的全局定义都能通过类型级 pure/total 门禁。
- 但 `oracle` 是黑盒原语声明，内核求值器 `eval-core` 不会展开它的 `:oracle` 定义体，它的运行时 handler 也不会在类型检查期执行；所以像 `stringLength("abc")` 这样的表达式在类型层仍是卡住的中性项，写 `Refl` 证明它等于 `3` 不会成功。
- 真正的普通 `.ctm` 纯函数（`:function` kind）会由 total 检查器分析函数体，通过后可以在类型层对具体参数归约。prelude 已把一批纯包装下沉为普通 Castam 函数，例如 `eqBool`、`showBool`、`integerToFin`、`lengthArray`、`lengthString`、`min`、`max`，`std:array` 中的 `getAt` 与 `concat` 也是普通 Castam 函数；它们既能通过门禁也能在类型层归约；其余纯 oracle 仍保持黑盒原语。纯 `Seed` PRNG（SplitMix64，经 `std:seed` 或 prelude `seedFromInt`/`seedNext` 使用）与 `os.randomInt` 效果随机相互独立，后者的行为规则见 `0xFE` 的版本化神谕语义表说明。

令牌形式神谕的操作消费并返回线性或仿射令牌，用来表达外部效果和顺序。它们在严格求值下立即执行，只允许出现在值层，不参与类型级归约。`World(M)(s)` 是独占状态令牌，负责资源和协议状态。`affine IO` 是环境能力令牌，`spawn` 是它唯一显式的分叉点。`OSWorld(Ready / Running / Done)` 是进程生命周期令牌，`os.start` 进入运行期，`os.exit`、`os.exitWithCode` 和 `os.exitFailure` 结束运行期。

令牌链在严格求值下消费推进，旧令牌失效。独占资源不可分叉，`IO` 只在 `spawn` 处显式分叉权限。操作结果用带类型的组合或 `choice` 显式返回。
