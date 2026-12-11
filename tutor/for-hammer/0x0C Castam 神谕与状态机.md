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

神谕类型有稳定身份，可以挂类型命名空间，例如 `Array.slice`、`Array.concat`。

下面每个例子都会给状态机起一个别名，例如 `DoorWorld = World(DoorState)`；`World` 本身是原语，只声明一次。

令牌的操作构成了状态机。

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

`erase` 的值不能拿来模式匹配。它运行时不存在；要匹配，得看运行时是哪个构造子。只有值能从别的地方推出来，才能在 `erase` 参数上写模式。

多重性也有松紧之分。没有限制的值可以当任何多重性用；`affine` 还可以传入需要 `linear` 和 `erase` 值的函数中；`linear` 和 `erase` 无法传入需要别的多重性限制的函数中。

组合的键和 `choice` 负载也可以带多重性：

```ctm
{ line: String, next: affine World(M)(s) }
```

含仿射或线性多重性键的组合不能整个复制。键也可以分别投影，纯键不受限，有约束的键受各自多重性约束。

## IO 操作

控制台是 OS 的一部分。入口从 `Ready` 开始，控制台操作在 `Running`，最后到 `Done`。

```ctm
OSState = choice { Ready, Running, Done }

OSWorld = World(OSState)

initial: affine OSWorld(Ready)
start: affine OSWorld(Ready) -> affine OSWorld(Running)
```

对控制台令牌的操作，以最简单的读一行及打印一行为例：

```ctm
readLine: affine OSWorld(Running) -> { line: String, next: affine OSWorld(Running) }
print: String -> affine OSWorld(Running) -> affine OSWorld(Running)
```

`readLine` 消费令牌，返回读到的行和下一个令牌。`print` 消费令牌，打印字符串，返回下一个令牌。它们不改变状态，所以前后都是 `affine OSWorld(Running)`。

`start`、`print`、`readLine`、`exit` 来自 `os` 模块；例子里省略了 `os.`，完整程序里写 `os.start`、`os.print`、`os.readLine`、`os.exit`。

`os.print` 在控制台的 `Running` 状态上操作：`print: String -> affine OSWorld(Running) -> affine OSWorld(Running)`。

可以用 `let @{ ... } = ... in` 来解构 `readLine` 返回的组合，获取下一个令牌。

由此，我们终于可以写出一个 Hello World 了：

```ctm
main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w) =>
  w |> os.start |> os.print("Hello World") |> os.exit
```

试试读操作：

```ctm
readHello: affine OSWorld(Running) -> affine OSWorld(Running)
readHello = (w) =>
  let @{ line, w @ next } = readLine(w) in
  w |> print("Hello " + line)
```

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

程序从运行时拿到初始令牌：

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

checkPIN: PIN -> affine ATMWorl(CardInserted) ->
          choice { Correct(affine ATMWorl(Session)), Incorrect(affine ATMWorl(CardInserted)) }

getAmount: affine ATMWorl(Session) ->
           { amount: Nat, next: affine ATMWorl(Session) }

dispense: Nat -> affine ATMWorl(Session) -> affine ATMWorl(Session)
```

`ejectCard` 要把有卡的状态送回 `Ready`。用 `HasCard(s)` 只允许有卡的状态：

```ctm
HasCard: (s: ATMState) -> Type
HasCard = @Ready => Void
       <| @CardInserted => Unit
       <| @Session => Unit

ejectCard: (s: ATMState, HasCard(s)) -> affine ATMWorl(s) -> affine ATMWorl(Ready)
```

其中 `@Ready` 对应的类型是 `Void`，表示没有卡的状态不允许调用 `ejectCard`；`@CardInserted` 和 `@Session` 对应的类型是 `Unit`，表示有卡的状态允许调用 `ejectCard`，但没有额外信息。

`atm` 从 `Ready` 开始，最后回到 `Ready`：

```ctm
atm: affine ATMWorl(Ready) -> affine ATMWorl(Ready)
atm = (d0) =>
  let { d1 = insertCard(d0) } in
  let @{ pin, d2 @ next } = getPIN(d1) in
  d2 |> checkPIN(pin) |> (
    (@Correct(d3)) =>
      let @{ amount, d4 @ next } = getAmount(d3) in
        d4 |> dispense(amount) |> ejectCard(Session, {})
    <| (@Incorrect(d3)) => d3 |> ejectCard(CardInserted, {})
  )
```

可以发现，如果操作是多参函数，Castam 通常会将 `affine ATMWorl(s)` 单独柯里化出来。

## 仿射规则

`affine World(M)(s)` 是仿射的，这意味着每个令牌在程序中最多使用一次，不能复制或重复使用同一个 `affine World(M)(s)` 令牌，只能将其传递给操作、丢弃令牌或绑定到新的名称。违反仿射规则会导致类型错误：

```ctm
bad: affine DoorWorld(Closed) -> affine DoorWorld(Closed)
bad = (d0) =>
  let { d1 = ringBell(d0) } in
  d0 |> open // 错误，重复使用令牌。d0 已经被用在 ringBell 中。
```

类型检查器会拒绝这个定义，因为 `d0` 被用了两次。

纯值不受这个限制。`Int`、普通组合、`choice` 的纯分支都可以随便用。

函数应用 `f(a)` 里，`f` 和 `a` 不能同时使用同一个令牌。`let { x = e1, y = e2 } in body` 也一样：`e1`、`e2`、`body` 各自用的令牌必须互不相交。绑定出来的 `x` / `y` 如果含令牌，也按仿射处理。模式条目 `@{ ... } = e` 同理：`e` 只求值一次，拆出来的键各自受约束。

`<|` 分支里，一个令牌最多进一个分支，每个分支各拿一个。含令牌的组合不能整体复制。纯键投影不受限，带令牌的键投影消耗该键。含令牌的 `choice` 也按仿射处理，case 消去消耗一次。

闭包捕获令牌时，闭包本身也是仿射的。

## 纯模型与运行时

`World(M)(s)` 是抽象的，由运行时提供。测试时可以用一个具体类型代替它。以 Door 为例：

```ctm
PureWorld = (s: DoorState) => { log: List(String), state: s }

pureInitial: affine PureWorld(Closed) = { log = Nil, state = Closed }

pureOpen: affine PureWorld(Closed) -> affine PureWorld(Open)
pureOpen = (w) => { log = Cons("open", w.log), state = Open }
```

在测试时，可以用 `pureOpen` 来模拟开门操作，运行时实现再把令牌映射到系统调用、文件、网络：

```ctm
pureOpen(pureInitial) // { log = Cons("open", Nil), state = Open }
```

类型检查器只看到 `World`、`initial` 和操作的签名，不展开 `World` 的实现。仿射检查在编译期完成，运行时不需要检查令牌是否已使用。

## 并发神谕

并发计算可以做成神谕。actor 和 channel 由运行时提供，类型检查器只看签名。

```ctm
Actor: (M: Type) -> Type
Channel: (A: Type) -> Type

spawn: <S: Type, M: Type>(S, (S, M) -> S) -> Actor(M)
actorSend: <M: Type>(Actor(M), M) -> Unit
actorStop: <M: Type>(Actor(M)) -> Unit
actorJoin: <M: Type>(Actor(M)) -> Unit

channel: <A: Type>() -> { send: Channel(A), recv: Channel(A) }
channelSend: <A: Type>(Channel(A), A) -> Unit
channelRecv: <A: Type>(Channel(A)) -> A
```

`Actor(M)` 是 `actor` 句柄，`M` 是消息类型。`spawn(state0, handler)` 创建 `actor`，`state0` 是初始状态，`handler` 是 `(状态, 消息) -> 新状态`。`actor` 的状态对外不可见，只能通过消息交互。

每个 `actor` 的 `mailbox` 按发送顺序处理。跨 `actor` 没有全局顺序。`actorSend` 异步投递，`actorStop` 请求停止，`actorJoin` 等 `actor` 退出。

`channel()` 返回发送端和接收端。`channelSend` 投递消息，`channelRecv` 阻塞等待。`Channel(A)` 是普通句柄，可以复制。多个生产者、多个消费者共享同一个 `channel`，唯一性由程序员保证。

一个求和的 `actor`：

```ctm
SumMsg = choice { Add(Int), Get(Channel(Int)) }

sumHandler: (Int, SumMsg) -> Int
sumHandler = (sum, @Add(n)) => sum + n
          <| (sum, @Get(reply)) =>
               let { u = channelSend(reply, sum) } in sum

main: affine OSWorld(Ready) -> affine OSWorld(Done)
main = (w0) =>
  let {
    @{ send, recv } = channel(Int),
    actor = spawn(0, sumHandler),
    u1 = actorSend(actor, Add(1)),
    u2 = actorSend(actor, Add(2)),
    u3 = actorSend(actor, Get(send)),
    sum = channelRecv(recv)
  } in
  w0 |> os.start |> os.print(show(sum)) |> os.exit
```

`send` 端点交给 `actor`，`recv` 留在主 `actor`。`channelRecv(recv)` 会阻塞，直到 `actor` 处理完前面的消息并回复。这里的并发只是计算：`worker` 只算总和，`print` 由主 `actor` 做。

### 并发 IO

并发 IO 也由同一个神谕提供。`spawnIO` 给子 `actor` 分配自己的 `affine World(St)(s)`：

```ctm
spawnIO: <S: Type, M: Type, St: Type, s: St>(
  S,
  (S, M, affine World(St)(s)) -> (S, affine World(St)(s)),
  affine World(St)(s)
) -> { actor: Actor(M), token: affine World(St)(s) }
```

`spawnIO(state0, handler, token)` 消费父 `actor` 的令牌，返回父 `actor` 的新令牌和子 `actor` 句柄。运行时给子 `actor` 分配一条独立的 `affine World(St)(s)`。父/子各一条，状态索引必须相同 `s`。

状态机不能分叉：`Door` 的 `Closed` / `Open` 只能由一个 `actor` 管；`print`、`readLine` 这种不改变状态类型的 IO 可以并发。

其它资源用 `spawnWith`：

```ctm
spawnWith: <S: Type, M: Type, R: Type>(
  S,
  (S, M, R) -> (S, R),
  R
) -> Actor(M)
```

父 `actor` 把资源 `R` 完全交给子 `actor`，之后不再持有。`R` 可以是 `linear File`、`Lock`、`Channel(A)`。`spawnIO` 是 `R = affine World(St)(s)` 且父/子各一条的特例。
