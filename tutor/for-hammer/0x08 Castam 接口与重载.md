# 0x08 Castam 接口与重载

## 接口与实现

在 Castam 中，接口用于定义一组方法的集合。具体的类型想要实现这些方法，需要通过 `impl` 关键字来提供接口的实现。之后泛型函数就可以通过约束来使用这些方法。

内建的 `Eq` 接口就用于表示可比较相等的类型：

```ctm
Eq = interface (A: Type) => { eq: (A, A) -> Bool }
```

`Eq` 接受一个类型参数 `A`，返回一个接口组合类型。`Eq(Int)`、`Eq(String)` 都是接口组合类型，里面放着接口要求的方法。

要实现 `Eq` 接口，需要使用 `impl` 关键字提供方法集合的实现：

```ctm
Color = choice {
  Red,
  Green,
  Blue
}

impl Eq(Color) = {
  eq =
    (@Red, @Red) => True
    <| (@Green, @Green) => True
    <| (@Blue, @Blue) => True
    <| _ => False
}
```

`impl` 后跟的是接口组合的值。实现后，编译器在寻找 `Eq(Color)` 时就会使用该接口组合值。同一接口对同一类型只能有一份实现，这与键不能重复绑定的机制类似。

为了保证接口实例在跨包组合时不会意外冲突，`impl` 遵循包级孤儿规则。实现 `impl I(T1, ...)` 时，接口 `I` 或至少一个头部类型构造子必须定义在当前包内。同一个包内可以把类型定义和 `impl` 拆在不同文件中，但不能在自己的包里为外部包的类型实现外部包的接口。确实需要为外部类型提供第二套接口行为时，用 `newtype` 包一层再实现。

## 约束

在函数定义中，可以对类型参数进行约束，要求其实现特定的接口。例如：

```ctm
Show = interface (A: Type) => { show: A -> String }

impl Show(Color) = {
  show = @Red => "Red" <| @Green => "Green" <| @Blue => "Blue"
}

hello: <A: Type | Show(A)>(A) -> String = <A>(x) => "Hello, " + show(x)
```

这里的 `<A: Type | Show(A)>` 表示类型参数 `A` 必须实现 `Show` 接口。`|` 左侧与隐式泛型的语法一致，右侧则用于接口约束。

```ctm
hello(Red) // "Hello, Red"
```

注意 `show` 函数是通过接口约束来使用的，编译器会根据类型参数 `A` 的具体类型找到对应的接口实现。当 `A` 是具体类型时，编译器直接找全局实例。`A` 是抽象类型时，就必须由约束提供。

`Show` 只提供无参数的规范 `show: (A) -> String`；十六进制、多进制和固定小数位等格式由独立的格式化函数提供，不放进 `Show` 接口。

多个约束之间用 `&` 分隔：

```ctm
showEq: <A: Type | Show(A) & Eq(A)>(A, A) -> String = <A>(x, y) =>
  show(x) + (if eq(x, y) then " == " else " != ") + show(y)
```

还可以对实现接口的类型进行约束：

```ctm
Ord = interface (A: Type | Eq(A)) => { less: (A, A) -> Bool }
```

则实现 `Ord` 接口的类型必须先实现 `Eq` 接口。在写约束时，如果已有 `Ord` 约束，则编译器会自动推导出 `Eq` 约束，无需再显式写出：

```ctm
impl Ord(Color) = {
  less =
    (@Red, @Green) => True
    <| (@Red, @Blue) => True
    <| (@Green, @Blue) => True
    <| _ => False
}

showOrd: <A: Type | Ord(A) & Show(A)>(A, A) -> String = <A>(x, y) =>
  show(x)
    + (if less(x, y) then " < " else if eq(x, y) then " == " else " > ")
    + show(y)
```

## 接口中的 total

接口方法可以要求 total：

```ctm
Normalize = interface (A: Type) => { normalize: total (A -> A) }

impl Normalize(Int) = {
  normalize = x => x
}
```

实现必须提供满足 total 要求的方法，可以由编译器自动确认，也可以显式给出终止依据。接口只要求普通函数时，实现仍然可以额外地是 total。

通过接口约束调用方法时，调用者只能依赖接口声明的保证。具体实现额外具有的 total 属性可以随实现导出，但不会反向加强已经写好的普通接口约束。

## 运算符重载

在 Castam 中，大多数运算符都是接口的语法糖，实现了相应的接口就等同于重载了该运算符。

### 重载比较运算符

实现 `Eq` 接口可以重载 `==` 和 `!=` 运算符。

`a == b` 等价于 `eq(a, b)`，`a != b` 等价于 `!eq(a, b)`。

实现 `Ord` 接口可以重载 `<`、`>`、`<=` 和 `>=` 运算符。

`a < b` 等价于 `less(a, b)`，`a > b` 等价于 `less(b, a)`，`a <= b` 等价于 `!less(b, a)`，`a >= b` 等价于 `!less(a, b)`。注意实现 `Ord` 接口的类型必须先实现 `Eq` 接口。

### 重载算术运算符

实现 `Add` 接口可以重载 `+` 运算符：

```ctm
Add = interface (A: Type) => { add: (A, A) -> A }
```

`a + b` 等价于 `add(a, b)`。`String` 的 `+` 也走 `Add(String)`：

```ctm
impl Add(String) = { add = concatString }

"Hello, " + "Castam" // "Hello, Castam"
```

实现 `Mul` 接口可以重载 `*` 运算符：

```ctm
Mul = interface (A: Type) => { mul: (A, A) -> A }
```

`a * b` 等价于 `mul(a, b)`。

实现 `Neg` 接口可以重载一元负号 `-` 运算符：

```ctm
Neg = interface (A: Type) => { neg: A -> A }
```

`-a` 等价于 `neg(a)`。当 `Add` 和 `Neg` 接口都实现时，可以重载 `-` 运算符的二元形式，即 `a - b` 等价于 `add(a, neg(b))`。

实现 `Div` 接口可以重载 `/` 运算符：

```ctm
Div = interface (A: Type) => { div: (A, A) -> A }
```

`a / b` 等价于 `div(a, b)`。

实现 `Mod` 接口可以重载 `%` 运算符：

```ctm
Mod = interface (A: Type) => { mod: (A, A) -> A }
```

`a % b` 等价于 `mod(a, b)`。余数与 `/` 的向零截断除法配套，满足 `(a / b) * b + (a % b) == a`，余数的符号跟随被除数，例如 `-7 % 3 == -1`。除数为 0 时报运行时错误。

## 数字与数值字面量

数值运算能力由 `Add`、`Mul`、`Neg`、`Div`、`Mod` 等独立接口表达；整数字面量由内建数值类型清单根据期望类型解析。

### 整数字面量

整数字面量根据上下文类型解析，默认是 `Int`：

```ctm
x: Int = 1       // 直接是 Int
y: Float = 1     // 转换为 Float
z = 2            // 无期望类型，默认为 Int
a: Int32 = 42    // 固定宽度整数做范围检查
b: Float32 = 1.5 // Float32 字面量
```

`Nat` 和 `Fin` 是例外，它们没有实现数值接口，但仍可以写 `2` 得到 `S(S(Z))` 或 `FS(FS(FZ))`，因为这是 `Nat` 和 `Fin` 的语法糖。固定宽度整数（`Int8`、`Int16`、`Int32`、`Int64`、`UInt8`、`UInt16`、`UInt32`、`UInt64`）的字面量在编译期检查范围：

```ctm
x: Int8 = 127    // 正确
y: Int8 = 300    // 错误：超出 Int8 范围
```

### 小数字面量

小数字面量默认是 `Float`（binary64）：

```ctm
pi = 3.14 // 推导为 Float
f: Float32 = 3.14 // 检查并舍入为 binary32
```

### 字符字面量

`Char` 是内建原语类型，字符字面量用单引号包住一个字符：

```ctm
letter = 'a'
digit = '7'
newline = '\n'
quote = '\''
backslash = '\\'
```

字符字面量必须恰好包含一个字符。支持 `\n`、`\t`、`\\`、`\'`、`\"` 转义。`Char` 不是 `newtype String`，不能用 `as` 在 `Char` 与 `String` 之间转换，需要转换时使用 `stringToChars` / `stringFromChars`（或 `std:string` 的 `toChars` / `fromChars`），例如 `stringFromChars(Cons('a', Nil))`。

## 类型转换

`as` 不是通用的类型转换。它只做两件事。

第一件是带检查的类型标注，把值的类型显式写出来，让编译器确认它确实是这个类型。

```ctm
x: Int = 1
x as Int    // 正确：x 已经是 Int
x as Float  // 错误：Int 不是 Float

a: Int32 = 42 as Int32   // 正确：字面量按 Int32 检查
b: Int8 = 300 as Int8    // 错误：字面量超出范围
c: Int32 = x as Int32    // 错误：as 不会把 Int 变量转成 Int32
```

第二件是 `newtype` 组合的包装和拆开。`newtype` 组合的底层表示和普通组合一样，所以可以用 `as` 在两者之间显式转换：

```ctm
Comb = newtype { value: Int }
x: Int = 1

{ value = x } as Comb // 正确：包成 Comb
y: Comb = x           // 错误：普通组合不会隐式变成 newtype
y: Comb = { value = x } as Comb // 正确
```

普通 `choice` 类型没有 `as` 转换。`Nil as List(Int)` 只是把 `Nil` 的类型写成 `List(Int)`，不是从别的类型转过来。`newtype choice` 没有底层结构，也不能用 `as`。

如果要转换任意两个类型，用 `Cast` 接口。`Cast(A, B)` 表示可以把 `A` 转成 `B`：

```ctm
Cast = interface (A: Type, B: Type) => { cast: A -> B }
```

标准库实现了总能成功的数值 `Cast`，例如：

```ctm
x: Float = cast(1)              // Int -> Float
y: Float32 = cast(1)            // Int -> Float32
i8: Int8 = cast(300)            // Int -> Int8，按位宽取低 8 位得到 44
u32: UInt32 = cast(-1)          // Int -> UInt32，按位宽取模得到 4294967295
z: Int = cast(i8)               // Int8 -> Int，精确扩展
```

数值 `Cast` 是 total 的，采用补 0、符号扩展和截断语义：目标 `UIntN` 取低 N 位，目标 `IntN` 取低 N 位后按有符号补码解释。`Int` 到固定宽度的 `Cast` 不会做范围报错；字面量本身仍会做编译期范围检查。找不到对应的 `Cast` 就报错。范围校验转换（如需要）应作为显式 `Maybe` API 或后续 `TryCast` 接口提供，不属于 `Cast`。

## 泛型实现

泛型类型也可以实现接口：

```ctm
impl <A: Type | Eq(A)> Eq(Maybe(A)) = {
  eq = (@None, @None) => True <| (@Some(x), @Some(y)) => eq(x, y) <| _ => False
}
```

这里的 `A` 由前面的 `<...>` 引入，作用域从左到右覆盖实例头和方法体。`<A: Type | Eq(A)>` 同时说明 `A` 是一个类型，并且有 `Eq(A)`。没有这个绑定，`Maybe(A)` 里的 `A` 就是凭空出现的，编译器不知道它是什么。

`<...>` 里的变量要和实例头对得上，头里出现的变量，都要在 `<...>` 里绑定。`<...>` 里的变量，也要在实例头里出现。只出现在约束里的变量，决定不了实例对应哪个类型，编译器就不知道该用哪一份。

具体实例不需要隐式绑定，直接写 `impl Eq(Color) = { ... }` 就行。只有头里有自由变量时，才写 `impl <...> Head = { ... }`。

实例头本身必须是一个类型应用，比如 `Eq(Maybe(A))`、`Eq(Color)`。不能只写 `impl Eq = { ... }`，因为编译器要用 `Eq(T)` 去匹配目标，光有 `Eq` 不知道是哪个 `T`。

匹配实例时，`=` 定义的别名会展开，比如 `IntList = List(Int)`。`newtype` 和 `<-` 定义的递归类型看类型构造子，不展开。

同一组输入最多只能有一份实例。比如同时写 `Eq(Maybe(A))` 和 `Eq(Maybe(Int))`，后者更具体，但两者能重叠。编译器不会替你选，直接报错。

### 互递归实现

当两个或多个类型互相引用时，它们的接口实例可以一起放进顶层 `mutual { ... }` 块里，也可以和类型定义合写在同一个 `mutual` 块里：

```ctm
mutual {
  Binder = { name: String, ty: CoreTerm, opt: Maybe(CoreTerm) }

  CoreTerm <- choice { Leaf(Int), Pi(List(Binder), CoreTerm) }

  impl Eq(Binder) = {
    eq = (a, b) => eq(a.name, b.name) && eq(a.ty, b.ty) && eq(a.opt, b.opt)
  }

  impl Eq(CoreTerm) = {
    eq = (x, y) =>
      match (x, y) {
        (@Leaf(a), @Leaf(b)) => eq(a, b),
        (@Pi(bs1, r1), @Pi(bs2, r2)) => eq(bs1, bs2) && eq(r1, r2),
        _ => False
      }
  }
}
```

`mutual` 块内的 `impl` 依然写 `impl Head = { ... }`，同样遵守孤儿实例检查和重叠检查。编译器会按具体方法检查它们的终止性，如果方法里用到了 `Eq(List(Binder))` 或 `Eq(Maybe(CoreTerm))` 这类标准库容器实例，也会一并验证它们只在更小的子项上调用对应方法。表达式级 `mutual` 不允许包含 `impl`。

## 接口组合与一致性

接口在运行时是一组方法的组合。`impl` 是这个组合的值。约束 `<A: Type | Eq(A)>` 会插入一个隐式的接口组合参数，方法调用从接口组合值里取。

```ctm
contains: <A: Type | Eq(A)>(List(A), A) -> Bool
contains <- <A: Type | Eq(A)>(
  (@Nil, x) => False
  <| (@Cons(car, cdr), x) => if eq(car, x) then True else contains(cdr, x)
)
```

概念上，它相当于多了一个接口组合参数：

```ctm
contains: <A: Type>(d: Eq(A), List(A), A) -> Bool
```

函数体里的 `eq(car, x)` 就是 `d.eq(car, x)`。

这里的 `d` 是一个 `Eq(A)` 的接口组合值。`<A: Type | Eq(A)>` 是约束，两者不是一回事。约束会在调用点变成隐式的接口组合参数，编译器负责找到对应的值。

同一对“接口 + 类型”只能有一份全局 `impl`。`Eq(Color)` 写两次会报错。`Eq(Maybe(A))` 和 `Eq(Maybe(Int))` 这种能重叠的实例也会报错。编译器不会替你选更具体的那个。

`eq(Red, Red)` 能直接在顶层写，是因为 `Color` 有 `Eq(Color)`。如果在一个没有 `Eq(A)` 约束的泛型函数里写 `eq(x, y)`，就会报错，方法名只在对应约束下可见，不是全局函数。两个约束提供同名方法时，用限定名区分，比如 `Add.add`、`Mul.mul`、`Cast.cast`。

`impl` 默认作为隐式的接口组合参数传递。需要显式传接口组合时，底层形式仍然保留，例如 `EqComb(A)`，但 surface 上优先使用约束。
