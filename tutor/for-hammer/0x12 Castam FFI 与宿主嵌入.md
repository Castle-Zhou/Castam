# 0x12 Castam FFI 与宿主嵌入

## 神谕与 FFI

前面的章节里，`os.print`、`Array.fromVect` 这些神谕用来表示外部世界和运行时提供的操作。它们由标准库或编译器直接提供，写 Castam 程序时只需要知道签名。

有些时候，程序要调用的实现不在 Castam 里，而在宿主库中。比如数学库里的 `sin` 和 `sqrt`，设备驱动提供的打开和关闭接口，或者某个业务系统暴露的 C 函数。这些实现由宿主运行时提供。

Castam 用 FFI 接入这类实现。FFI 不会把 C 函数直接搬进语言。Castam 里仍然先写神谕声明，再用 `.ffi.ctm` 描述这个神谕对应哪段宿主实现。类型检查只关心神谕的签名和多重性，不需要知道动态库、符号名和 C 指针。

## 神谕声明

神谕由 `oracle` 声明提供签名：

```ctm
oracle cSqrt: (Float) -> Float
```

`oracle` 只表示这个定义的实现来自运行时、FFI 或内建。它的名字和普通定义一样，都是标识符。

神谕可以写在普通模块里，也可以写在同名的 `.d.ctm` 声明文件里。两种写法对模块外来说没有区别。

### 在模块中声明

下面的 `math.ctm` 直接声明一个原始神谕，并用普通函数把它包装成公开接口：

```ctm
// math.ctm
oracle cSqrt: (Float) -> Float

sqrt: (Float) -> Float = x => cSqrt(x)

export { sqrt }
```

`cSqrt` 默认是私有的，只有 `sqrt` 被导出。模块外只能看到 `sqrt`，看不到原始神谕。

`sqrt` 的运行时实现就是直接调用 `cSqrt`，没有额外的类型转换。包装层可以加入参数检查、错误转换或状态机约束。

> 提示：模块的 `.ctm` 或 `.d.ctm` 里只要含有 `oracle` 声明，就需要同名 `.ffi.ctm` 绑定清单。只有 `.d.ctm` 而没有 `.ctm` 时，模块只能包含类型、接口和环境签名，不能声明 oracle。

### 在声明文件中声明

也可以把神谕声明放到 `.d.ctm` 中，让 `.ctm` 只保留包装函数：

```ctm
// math.d.ctm
oracle cSqrt: (Float) -> Float
```

```ctm
// math.ctm
sqrt: (Float) -> Float = x => cSqrt(x)

export { sqrt }
```

这里的 `math.d.ctm` 与 `math.ctm` 属于同一个模块 `math`。`.d.ctm` 里的声明对 `math.ctm` 可见，默认不导出，导出仍由 `math.ctm` 的 `export` 决定。

`.d.ctm` 不需要包含所有神谕。把 oracle 直接写在 `.ctm` 也是合法的。可以把声明集中放在 `.d.ctm`，也可以让模块文件自己包含声明。

### 类型命名空间下的神谕

如果神谕属于一个类型命名空间，可以在普通的类型命名空间块里写 `oracle` 成员。命名空间成员本身仍然是普通名字：

```ctm
Point = newtype Int

namespace Point = {
  oracle nativeShow: (Point) -> String
  label: (Point) -> String = p => nativeShow(p)
}
```

这里的成员分别是 `Point.nativeShow` 和 `Point.label`。限定名来自命名空间块，不是 `oracle` 关键字带来的。`Point.nativeShow` 在 `.ffi.ctm` 中也用完整限定名绑定，例如 `oracle Point.nativeShow = { ... }`。

`Point.nativeShow` 可以从 `Point` 类型命名空间以投影形式调用。`os.print` 不算这类命名空间成员，因为 `os` 是核心 prelude 提供的组合值，`os.print` 只是组合字段投影。

## FFI 绑定清单

`.ffi.ctm` 与同名模块的 oracle 声明配对。它不是可 `import` 的 Castam 模块，只用来告诉编译器和运行时，这些 oracle 对应哪个宿主实现。清单使用一组固定的顶层键，值支持字符串、整数、浮点数、数组和对象。

一个最小的纯 FFI 清单如下：

```ctm
// math.ffi.ctm
target = "native"

libraries = {
  libm = { name = "m", mode = "dynamic", search = [] }
}

oracle cSqrt = {
  library = "libm",
  symbol = "sqrt",
  abi = "c",
  purity = "pure",
  args = ["f64"],
  result = "f64",
  failure = "none"
}
```

清单最外层可以写 `target`、`libraries` 和 `oracle`。`target` 是目标平台，值为 `"native"`。`libraries` 是宿主库表，键是库的逻辑名称。`oracle` 是一个绑定条目，同一个名字不能重复出现。

每个 `oracle` 条目都必须和模块里的 oracle 声明对应。漏写声明对应的绑定，或者多写模块里没有的 oracle 名，加载模块时都会报错。命名空间成员在两边都用限定名，例如声明 `Point.nativeShow` 时清单里也写 `oracle Point.nativeShow = { ... }`。

函数 oracle 的绑定需要 `library`、`symbol`、`abi`、`purity`、`args`、`result` 和 `failure` 字段。`library` 必须对应 `libraries` 中的一个键。`symbol` 是宿主库中的符号名，`abi` 是调用约定名称，`purity` 是 `"pure"` 或 `"effect"`。`args` 是参数描述符数组，只描述会在 Castam 值和宿主值之间转换的普通参数，`result` 是结果描述符，`failure` 是描述失败语义的非空字符串。

清单里的描述符写成字符串，例如 `args = ["f64"]` 和 `result = "f64"`。

`libraries` 里的每个条目描述一个宿主库，`name` 是库名，`mode` 是加载方式，`search` 是搜索目录列表。

`.ctm` 或 `.d.ctm` 中出现 `oracle` 声明时，模块必须有同名 `.ffi.ctm`。反过来说，`.ffi.ctm` 不要求存在 `.d.ctm`，只要同名 `.ctm` 提供了对应 oracle 声明。模块里没有 oracle 声明时不需要 `.ffi.ctm`。`.ffi.ctm` 不进入模块导入系统，普通代码不能写 `import("math.ffi")` 这种路径。

## 纯 FFI

纯 FFI 只做无外部状态、无 I/O 的计算。它的签名里不能出现 `affine IO` 或 `World` 令牌，绑定里的 `purity` 必须是 `"pure"`。

```ctm
oracle cSqrt: (Float) -> Float
```

```ctm
oracle cSqrt = {
  library = "libm",
  symbol = "sqrt",
  abi = "c",
  purity = "pure",
  args = ["f64"],
  result = "f64",
  failure = "none"
}
```

签名和 `purity` 必须对应。函数的签名里没有效果令牌时写 `"pure"`，带有效果令牌时写 `"effect"`。签名和 `purity` 写反了，会在加载清单时报错。

### 描述符

`args` 和 `result` 使用描述符表示 Castam 值和宿主值之间怎样转换。可用的描述符如下。

`i8`、`i16`、`i32`、`i64` 表示有符号固定位宽整数，`u8`、`u16`、`u32`、`u64` 表示无符号固定位宽整数。它们在 Castam 中都对应 `Int`，描述符只决定转换时的位宽和范围检查。参数或结果超出范围时会报运行时错误。

`f32` 和 `f64` 分别表示单精度和双精度浮点数。`bool` 表示布尔值。`utf8-string` 表示 UTF-8 字符串，也接受 `utf8string` 和 `string` 这两个别名。`unit` 只用于结果描述符，返回 `{}`。

不透明神谕类型的句柄使用对象描述符 `{ handle = "Device" }`，它只出现在效果型 FFI 中。

纯 FFI 只能使用可复制的纯标量描述符。句柄、指针、回调和原始内存地址都不能出现在纯 FFI 中。`ptr`、`pointer`、`raw-pointer`、`callback` 这些描述符不能使用，清单校验会拒绝它们。纯 FFI 也不能使用不透明句柄。

`failure` 是必填的非空字符串，用来声明失败语义。运行时不按字符串内容自动生成 `Result` 或 `Maybe` 转换。宿主函数抛出异常时会报运行时错误，范围错误等转换问题也会报错，可恢复的失败由 Castam 包装层按返回值处理。

### 纯 FFI 与类型层

纯 FFI 的 `purity = "pure"` 只说明计算没有外部状态，不会因此自动获得 `total` 保证。普通模块里的纯 FFI oracle 默认没有终止性证明，也不能进入类型级计算。例如把 `cSqrt` 直接放进类型表达式，类型检查会失败，因为编译器无法确认这个调用会停。

需要在类型层使用的计算仍然要写成 Castam 函数，并通过结构递归或良基递归取得 total 证明。

## 效果型 FFI

涉及外部世界、资源、句柄或副作用的操作使用效果型 FFI。签名里必须带有 `affine IO` 或 `World` 状态令牌，绑定里的 `purity` 必须是 `"effect"`。

效果型 FFI 和纯 FFI 的区别在令牌。调用适配器时，运行时只把普通参数转换成宿主值，效果令牌不会当成 C 参数传入。调用结束后，运行时把宿主返回的普通值和输入的效果令牌重新组装成 Castam 的结果。

### 参数与结果布局

看一个带状态的设备接口：

```ctm
// device.d.ctm
oracle Device: Type
oracle deviceOpen: (String, affine IO)
  -> { device: linear Device, io: affine IO }
oracle deviceClose: (linear Device, affine IO) -> affine IO
```

`deviceOpen` 的参数中，`String` 是普通参数，`affine IO` 是效果令牌。结果表明有一个普通字段 `device` 和一个令牌字段 `io`。运行时调用适配器时，只传入 `String` 对应的原始参数，返回值用于构造 `device` 字段，`io` 令牌则由输入的 `io` 重新放回结果字段。

对应的 `.ffi.ctm` 如下：

```ctm
// device.ffi.ctm
target = "native"

libraries = {
  devicelib = { name = "mydevice", mode = "dynamic", search = [] }
}

oracle Device = {
  representation = "opaque-handle",
  table = "device-handles",
  cleanup = "deviceClose"
}

oracle deviceOpen = {
  library = "devicelib",
  symbol = "device_open",
  abi = "c",
  purity = "effect",
  args = ["utf8-string"],
  result = { handle = "Device" },
  failure = "runtime-error"
}

oracle deviceClose = {
  library = "devicelib",
  symbol = "device_close",
  abi = "c",
  purity = "effect",
  args = [{ handle = "Device" }],
  result = "unit",
  failure = "runtime-error"
}
```

`args` 只列出普通参数的描述符。`deviceOpen` 的签名里有两个参数，但 `args` 只有一个 `utf8-string`，因为第二个参数是效果令牌。`deviceClose` 的 `args` 只有句柄描述符，`affine IO` 同样不进入 `args`。

结果的令牌布局由签名自动推导。`deviceClose` 的返回类型是 `affine IO`，所以适配器的原始返回值只负责普通部分，没有普通部分时结果描述符写 `unit`，运行时返回输入的 `io` 令牌。

调用时的效果令牌位置必须和签名一致。参数数量不对，结果需要某个令牌但调用时没有提供，或者结果组合中出现多个需要原始值填充的字段，运行时都会拒绝调用。

### 不透明神谕类型

`oracle Device: Type` 的签名以宇宙结尾，它不是函数神谕，而是一个不透明神谕类型。

不透明神谕类型没有构造子，也没有定义体，不能像 `choice` 那样模式匹配，不能像组合那样投影，也不能做一般的 `as` 转换。它只能由同一个模块中的 oracle 函数创建和消费。

在 `.ffi.ctm` 中，不透明神谕类型的绑定不使用 `library`、`symbol` 和 `purity`。它使用 `representation` 表示句柄表示，使用 `table` 表示逻辑资源表名，还可以用 `cleanup` 指向同一个模块中声明的清理 oracle。`cleanup` 引用的名字必须在模块的 oracle 声明中存在，纯 FFI 也不能接收或返回这种句柄。

句柄在 Castam 中仍然遵守多重性。设备打开后返回 `linear Device`，关闭时消费 `linear Device`，类型检查器会在编译期保证设备不会被复制或漏关。

### 包装成安全接口

原始设备神谕默认私有，模块通过普通函数导出更安全的接口：

```ctm
// device.ctm
openDevice: (String, affine IO)
  -> { device: linear Device, io: affine IO }
openDevice = (path, io) => deviceOpen(path, io)

closeDevice: (linear Device, affine IO) -> affine IO
closeDevice = (device, io) => deviceClose(device, io)

export { Device, openDevice, closeDevice }
```

外部程序只看到 `openDevice` 和 `closeDevice`，不会直接接触原始 oracle 名。以后替换宿主库或包一层错误转换，只需要改 `device.ctm` 和绑定清单，不影响调用方。

## 宿主适配器

外部函数的实现由宿主提供。纯 FFI 的调用落到宿主提供的纯函数，效果型 FFI 通过宿主适配器接入。

适配器按 `(library, symbol)` 两个字段查找。调用效果型 FFI 时，运行时先校验效果令牌位置和参数描述符，再把普通参数转换成宿主值传给适配器。适配器的返回值按结果描述符包装，效果令牌按签名重新放回。

继续看前面的设备模块。`device_open` 适配器收到转换后的字符串 `path`，返回一个宿主句柄令牌。运行时按结果描述符 `{ handle = "Device" }` 把它包装成 `Device` 句柄，并把输入的 `io` 令牌放回结果的 `io` 字段。

`device_close` 适配器收到 `Device` 句柄的宿主表示。返回值的普通部分由 `unit` 描述符包装为 `{}`，输入的 `io` 令牌重新作为结果返回。

适配器没有注册、适配器执行失败、句柄类型不匹配或令牌布局不一致时，运行时会报错并终止这次调用。
