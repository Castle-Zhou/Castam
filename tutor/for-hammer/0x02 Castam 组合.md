# 0x02 Castam 组合

## 组合类型

在 Castam 中，组合类型是一组固定的有序键值对，也称为记录类型。

定义组合类型时，需要指定每个键的名称和类型，整个组合类型用花括号 `{}` 包裹，键值对之间用逗号分隔。例如：

```ctm
Person = { name: String, age: Int }
```

组合类型是有序的结构类型，这意味着在类型匹配时，只要求键的名称和类型及其出现的顺序匹配，而不关心组合类型的具体标识符。这也代表着 `Person` 类型不是一个新的类型，而只是一个组合类型的别名。

> 提示：组合类型的键顺序很重要，即使键的名称和类型相同，但顺序不同，也会被视为不同的类型。如 `{ x: Int, y: Int }` 和 `{ y: Int, x: Int }` 是不同的组合类型。

组合的类型层级取各键类型所在宇宙的较高层。如果键类型分别在 `TypeUniverse(i)` 和 `TypeUniverse(j)`，整个组合位于 `TypeUniverse(max(i, j))`。例如 `{ x: Int, y: Type }: TypeUniverse(1)`，因为 `Int: TypeUniverse(0)`，而 `Type: TypeUniverse(1)`。

取 `max` 是组合类型的形成规则，不要求先把各键类型提升到同一层。累积是另一条规则，它允许低层类型通过更高层宇宙的检查，例如由 `Int: TypeUniverse(0)` 得到 `Int: TypeUniverse(1)`。

## 组合

组合也称组合值，是类型为组合类型的值。组合值字面量使用花括号 `{}` 包裹，键与值之间用等号 `=` 连接，键值对之间用逗号分隔：

```ctm
{ name = "Alice", age = 30 }
```

组合也是值，它可以作为函数的返回值、传递给函数、绑定到名称：

```ctm
divmod: (Int, Int) -> { q: Int, r: Int }
divmod = (a, b) => { q = a / b, r = a % b }

divmod(10, 3) // { q = 3, r = 1 }

ageOf: Person -> Int = p => p.age
bob: Person = { name = "Bob", age = 25 }
ageOf(bob) // 25
```

组合还能互相嵌套：

```ctm
Point = { x: Int, y: Int }
Circle = { center: Point, radius: Int }
circle: Circle = { center = { x = 0, y = 0 }, radius = 5 }
```

### 空组合

空组合是没有任何键值对的组合，等同于 Unit 值，使用空花括号 `{}` 表示。注意空组合是一个值。空组合的类型是 `Unit`。

### 组合的类型匹配

组合的类型匹配要求组合的键名称、类型以及顺序都必须与组合类型定义一致，且键的个数也必须相同。例如：

```ctm
Person = { name: String, age: Int }
p1: Person = { name = "Alice", age = 30 }                    // 正确
p2: Person = { age = 30, name = "Alice" }                    // 错误，键顺序不匹配
p3: Person = { name = "Alice" }                              // 错误，键的个数不匹配
p4: Person = { name = "Alice", age = 30, gender = "female" } // 错误，键的个数不匹配
```

## 组合的投影

在组合外部，可以用 `.` 来访问组合的键，这被称为组合的投影。例如：

```ctm
bob.name // "Bob"
bob.age  // 25
```

在组合内部，可以通过键名直接访问对应的值。例如：

```ctm
{ x = 1, y = x } // { x = 1, y = 1 }
```

## 组合的局部绑定

要访问组合的键，不一定要使用投影。`let ... in` 和 `where` 可以用来对组合进行局部绑定。例如：

```ctm
let { x = 1, y = 2 } in x + y // 3
x + y where { x = 1, y = 2 }  // 3

let bob in inc(age) // 26
inc(age) where bob  // 26
```

`let` 与 `in` 之间的组合和 `where` 后的组合会被局部绑定到对应的键名。在上面的例子中，`age` 就是 `bob.age` 的局部绑定。

局部绑定还会遮蔽外部同名的键：

```ctm
x = 1

let { x = x + 1 } in x // 2

let { x = x + 1 } in
let { x = x + 1 } in x // 3
```

> 提示：`=` 右边如果出现了左边的键名，会被视为外部的同名键，而不是它自己。

## 独特类型

独特类型用 `newtype` 定义，每个 `newtype` 都会产生一个独特的类型身份。独特类型用在组合上时，即使键的名称和类型相同，也会被视为不同的类型：

```ctm
Comb = { x: Int, y: Int }
Comb1 = newtype { x: Int, y: Int } // 也可写成 Comb1 = newtype Comb
Comb2 = newtype { x: Int, y: Int } // 也可写成 Comb2 = newtype Comb1

PIN = newtype String
```

使用 `as` 构造或显式转换独特组合：

```ctm
c1: Comb1 = { x = 1, y = 2 } as Comb1
c2: Comb2 = { x = 3, y = 4 } as Comb2
pin: PIN = "1234" as PIN
raw: String = pin as String

f1: Comb1 -> Int = c => c.x + c.y
f2: Comb2 -> Int = c => c.x + c.y

f1(c1) // 3
f2(c2) // 7
f2(c1) // 错误，类型不匹配
f1(c2) // 错误，类型不匹配

f1({ x = 1, y = 2 })          // 错误，普通组合到独特组合必须显式转换
f1({ x = 1, y = 2 } as Comb1) // 正确，类型匹配
f1(c2 as Comb1)               // 正确，独特组合允许显式转换
```

> 提示：对组合而言，`newtype` 可以包普通组合，也可以包另一个 `newtype`，它们底层表示不变，只增加一层名义上的类型身份。键仍然可见，`as` 可以在表示相同的类型之间显式转换。对普通类型而言也一样。

## 类型命名空间

独特类型有稳定的类型身份，可以挂一组类型命名空间。用 `类型名 {}` 定义命名空间，用 `类型名.名字` 访问命名空间中的键。结构类型（比如普通组合）没有稳定身份，不能挂类型命名空间：

```ctm
PIN = newtype String

PIN {
  isValid: (PIN) -> Bool
  empty: PIN = "" as PIN
}
```

`newtype` 组合也可以：

```ctm
Comb1 = newtype { x: Int, y: Int }

Comb1 {
  norm: (Comb1) -> Int
  norm = (c) => c.x * c.x + c.y * c.y

  origin: Comb1 = { x = 0, y = 0 } as Comb1

  Coords = { x: Int, y: Int }
}
```

访问就是键的投影：

```ctm
Comb1.norm({ x = 3, y = 4 } as Comb1) // 25
Comb1.origin                          // { x = 0, y = 0 }
c: Comb1.Coords = { x = 1, y = 2 }
```

类型命名空间不是只能放函数。它其实就是一个普通的组合，与普通组合一样，可以放值、函数、类型、嵌套组合。

> 提示：命名空间块必须和类型在同一个作用域中定义。类型在文件顶层定义，就在顶层写它的命名空间，类型在某个组合内定义，就在同一个组合内写。

既然它是组合，就可以像模块一样解构：

```ctm
@ = PIN

valid = isValid("1234" as PIN)
```

`@ = PIN` 把 `PIN` 里的名字全部拿进来；只想要一个，写 `@{ isValid } = PIN`。类型名出现在绑定位置时，指的就是它的命名空间；出现在其它位置，仍然是类型。命名空间里的类型也能这样接：

```ctm
@{ Coords } = Comb1
c: Coords = { x = 1, y = 2 }
```

`where` 也可以直接写类型名，把这个命名空间解构到当前表达式：

```ctm
isValid("1234" as PIN) where PIN
```

`where PIN` 和 `where { ... }` 一样，都是整体解构，作用域限于这个表达式。只想拿几个名字，可以用 `let @{ isValid } = PIN in ...` 来组合绑定。
