(in-package #:castam)

(defparameter *prelude-source*
  "List <- (A: Type) => choice { Nil, Cons(A, List(A)) }

Vect: (Nat, Type) -> Type
Vect <- (@Z, A) => choice { Nil }
     <| (@S(k), A) => choice { Cons(A, Vect(k, A)) }

Fin: Nat -> Type
Fin <- (@Z) => Void
    <| (@S(k)) => choice { FZ, FS(Fin(k)) }

OSWorld = World(OSState)

os = {
  print = os.print,
  readLine = os.readLine,
  randomInt = os.randomInt,
  start = os.start,
  exit = os.exit,
  exitWithCode = os.exitWithCode,
  exitFailure = os.exitFailure
}

oracle Array: (Nat, Type) -> Type
oracle Array.fromVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Array(n, A)
oracle Array.toVect: <A: Type, n: erase Nat>(Array(n, A)) -> Vect(n, A)
oracle Array.at: <A: Type, n: erase Nat>(Fin(n), Array(n, A)) -> A
oracle Array.modify: <A: Type, n: erase Nat>(Fin(n), A, Array(n, A)) -> Array(n, A)
oracle Array.getAt: <A: Type>(n: Nat, i: Int, arr: Array(n, A)) -> Maybe(A)
oracle Array.slice: <A: Type, n: Nat>(start: Fin(n), len: Nat, arr: Array(n, A)) -> Maybe(Array(len, A))

oracle Int.parse: (String) -> Maybe(Int)

oracle Seed: Type
oracle Seed.fromInt: (Int) -> Seed
oracle Seed.next: (Seed) -> { value: Int, next: Seed }

oracle Actor: (M: Type) -> Type
oracle Join: (S: Type) -> Type
oracle Sender: (A: Type) -> Type
oracle Receiver: (A: Type) -> Type

oracle spawn: <S: Type, M: Type>(
  affine IO,
  linear S,
  linear ((linear S, linear M, affine IO) -> linear { state: linear S, io: affine IO })
) -> { io: affine IO, actor: Actor(M), join: linear Join(S) }

oracle actorSend: <M: Type>(Actor(M), linear M, affine IO)
  -> { result: choice { Sent, Closed(linear M) }, io: affine IO }

oracle actorStop: <M: Type>(Actor(M), affine IO) -> affine IO

oracle actorJoin: <S: Type>(linear Join(S), affine IO)
  -> { state: linear S, io: affine IO }

oracle channel: <A: Type | Unrestricted(A)>(Nat, affine IO)
  -> { tx: affine Sender(A), rx: affine Receiver(A), io: affine IO }

oracle channelSend: <A: Type | Unrestricted(A)>(affine IO, affine Sender(A), A)
  -> { result: choice { Sent(affine Sender(A)), Closed }, io: affine IO }

oracle channelRecv: <A: Type | Unrestricted(A)>(affine IO, affine Receiver(A))
  -> { result: choice { Msg(A, affine Receiver(A)), Closed }, io: affine IO }

cong: <A: Type, B: Type, x: A, y: A>(f: (A) -> B, p: erase Equal(x, y)) -> Equal(f(x), f(y))
cong = <A: Type, B: Type, x: A, y: A>(f, @Refl) => Refl

sym: <A: Type, x: A, y: A>(p: erase Equal(x, y)) -> Equal(y, x)
sym = <A: Type, x: A, y: A>(@Refl) => Refl

trans: <A: Type, x: A, y: A, z: A>(p: erase Equal(x, y), q: erase Equal(y, z)) -> Equal(x, z)
trans = <A: Type, x: A, y: A, z: A>(@Refl, q) => q

Eq = interface (A: Type) => { eq: (A, A) -> Bool }
Ord = interface (A: Type | Eq(A)) => { less: (A, A) -> Bool }
Add = interface (A: Type) => { add: (A, A) -> A }
Num = interface (A: Type | Add(A)) => { fromInt: (Int) -> A }
Mul = interface (A: Type) => { mul: (A, A) -> A }
Neg = interface (A: Type) => { neg: (A) -> A }
Div = interface (A: Type) => { div: (A, A) -> A }

Eq(Int) = impl { eq = (x, y) => eqInt(x, y) }
Eq(Float) = impl { eq = (x, y) => eqFloat(x, y) }
Eq(String) = impl { eq = (x, y) => eqString(x, y) }
Eq(Bool) = impl { eq = (x, y) => eqBool(x, y) }

Ord(Int) = impl { less = (x, y) => ltInt(x, y) }
Ord(Float) = impl { less = (x, y) => ltFloat(x, y) }
Ord(String) = impl { less = (x, y) => ltString(x, y) }

Add(Int) = impl { add = (x, y) => addInt(x, y) }
Add(Float) = impl { add = (x, y) => addFloat(x, y) }
Add(String) = impl { add = (x, y) => concatString(x, y) }

Mul(Int) = impl { mul = (x, y) => mulInt(x, y) }
Mul(Float) = impl { mul = (x, y) => mulFloat(x, y) }
Neg(Int) = impl { neg = (x) => negInt(x) }
Neg(Float) = impl { neg = (x) => negFloat(x) }
Div(Int) = impl { div = (x, y) => divInt(x, y) }
Div(Float) = impl { div = (x, y) => divFloat(x, y) }


Eq(Int8) = impl { eq = (x, y) => eqInt8(x, y) }
Eq(Int16) = impl { eq = (x, y) => eqInt16(x, y) }
Eq(Int32) = impl { eq = (x, y) => eqInt32(x, y) }
Eq(Int64) = impl { eq = (x, y) => eqInt64(x, y) }
Eq(UInt8) = impl { eq = (x, y) => eqUInt8(x, y) }
Eq(UInt16) = impl { eq = (x, y) => eqUInt16(x, y) }
Eq(UInt32) = impl { eq = (x, y) => eqUInt32(x, y) }
Eq(UInt64) = impl { eq = (x, y) => eqUInt64(x, y) }
Eq(Float32) = impl { eq = (x, y) => eqFloat32(x, y) }
Ord(Int8) = impl { less = (x, y) => ltInt8(x, y) }
Ord(Int16) = impl { less = (x, y) => ltInt16(x, y) }
Ord(Int32) = impl { less = (x, y) => ltInt32(x, y) }
Ord(Int64) = impl { less = (x, y) => ltInt64(x, y) }
Ord(UInt8) = impl { less = (x, y) => ltUInt8(x, y) }
Ord(UInt16) = impl { less = (x, y) => ltUInt16(x, y) }
Ord(UInt32) = impl { less = (x, y) => ltUInt32(x, y) }
Ord(UInt64) = impl { less = (x, y) => ltUInt64(x, y) }
Ord(Float32) = impl { less = (x, y) => ltFloat32(x, y) }
Add(Int8) = impl { add = (x, y) => addInt8(x, y) }
Add(Int16) = impl { add = (x, y) => addInt16(x, y) }
Add(Int32) = impl { add = (x, y) => addInt32(x, y) }
Add(Int64) = impl { add = (x, y) => addInt64(x, y) }
Add(UInt8) = impl { add = (x, y) => addUInt8(x, y) }
Add(UInt16) = impl { add = (x, y) => addUInt16(x, y) }
Add(UInt32) = impl { add = (x, y) => addUInt32(x, y) }
Add(UInt64) = impl { add = (x, y) => addUInt64(x, y) }
Add(Float32) = impl { add = (x, y) => addFloat32(x, y) }
Num(Int) = impl { fromInt = (x) => x }
Num(Float) = impl { fromInt = (x) => floatFromInt(x) }
Num(Float32) = impl { fromInt = (x) => float32FromInt(x) }
Num(Int8) = impl { fromInt = (x) => intToInt8(x) }
Num(Int16) = impl { fromInt = (x) => intToInt16(x) }
Num(Int32) = impl { fromInt = (x) => intToInt32(x) }
Num(Int64) = impl { fromInt = (x) => intToInt64(x) }
Num(UInt8) = impl { fromInt = (x) => intToUInt8(x) }
Num(UInt16) = impl { fromInt = (x) => intToUInt16(x) }
Num(UInt32) = impl { fromInt = (x) => intToUInt32(x) }
Num(UInt64) = impl { fromInt = (x) => intToUInt64(x) }
Mul(Int8) = impl { mul = (x, y) => mulInt8(x, y) }
Mul(Int16) = impl { mul = (x, y) => mulInt16(x, y) }
Mul(Int32) = impl { mul = (x, y) => mulInt32(x, y) }
Mul(Int64) = impl { mul = (x, y) => mulInt64(x, y) }
Mul(UInt8) = impl { mul = (x, y) => mulUInt8(x, y) }
Mul(UInt16) = impl { mul = (x, y) => mulUInt16(x, y) }
Mul(UInt32) = impl { mul = (x, y) => mulUInt32(x, y) }
Mul(UInt64) = impl { mul = (x, y) => mulUInt64(x, y) }
Mul(Float32) = impl { mul = (x, y) => mulFloat32(x, y) }
Neg(Int8) = impl { neg = (x) => negInt8(x) }
Neg(Int16) = impl { neg = (x) => negInt16(x) }
Neg(Int32) = impl { neg = (x) => negInt32(x) }
Neg(Int64) = impl { neg = (x) => negInt64(x) }
Neg(UInt8) = impl { neg = (x) => negUInt8(x) }
Neg(UInt16) = impl { neg = (x) => negUInt16(x) }
Neg(UInt32) = impl { neg = (x) => negUInt32(x) }
Neg(UInt64) = impl { neg = (x) => negUInt64(x) }
Neg(Float32) = impl { neg = (x) => negFloat32(x) }
Div(Int8) = impl { div = (x, y) => divInt8(x, y) }
Div(Int16) = impl { div = (x, y) => divInt16(x, y) }
Div(Int32) = impl { div = (x, y) => divInt32(x, y) }
Div(Int64) = impl { div = (x, y) => divInt64(x, y) }
Div(UInt8) = impl { div = (x, y) => divUInt8(x, y) }
Div(UInt16) = impl { div = (x, y) => divUInt16(x, y) }
Div(UInt32) = impl { div = (x, y) => divUInt32(x, y) }
Div(UInt64) = impl { div = (x, y) => divUInt64(x, y) }
Div(Float32) = impl { div = (x, y) => divFloat32(x, y) }

oracle String.length: (String) -> Nat
oracle String.charAt: (Nat, String) -> Maybe(Char)
oracle String.toChars: (String) -> List(Char)
oracle String.fromChars: (List(Char)) -> String
oracle String.substring: (Nat, Nat, String) -> String
oracle String.lines: (String) -> List(String)
oracle String.words: (String) -> List(String)
oracle String.split: (String, String) -> List(String)
oracle String.join: (String, List(String)) -> String
oracle String.trim: (String) -> String
oracle String.startsWith: (String, String) -> Bool
oracle String.endsWith: (String, String) -> Bool
oracle String.toUpper: (String) -> String
oracle String.toLower: (String) -> String
oracle String.contains: (String, String) -> Bool

oracle Char.isDigit: (Char) -> Bool
oracle Char.isAlpha: (Char) -> Bool
oracle Char.isSpace: (Char) -> Bool
oracle Char.toUpper: (Char) -> Char
oracle Char.toLower: (Char) -> Char

oracle lengthArray: <A: Type, n: erase Nat>(Array(n, A)) -> Nat
oracle lengthVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Nat
oracle headVect: <A: Type, n: erase Nat>(Vect(n, A)) -> Maybe(A)
oracle toListVect: <A: Type, n: erase Nat>(Vect(n, A)) -> List(A)

oracle integerToFin: (i: Int, n: Nat) -> Maybe(Fin(n))
oracle tailVect: <A: Type, n: erase Nat>(Vect(S(n), A)) -> Vect(n, A)
oracle mapVect: <A: Type, B: Type, n: erase Nat>((A) -> B, Vect(n, A)) -> Vect(n, B)
oracle zipWithVect: <A: Type, B: Type, C: Type, n: erase Nat>((A, B) -> C, Vect(n, A), Vect(n, B)) -> Vect(n, C)

plus: (Nat, Nat) -> Nat
plus <- (@Z, b) => b
         <| (@S(a), b) => S(plus(a, b))

oracle Array.concat: <A: Type, n: Nat, m: Nat>(Array(n, A), Array(m, A)) -> Array(plus(n, m), A)
oracle appendVect: <A: Type, n: erase Nat, m: erase Nat>(Vect(n, A), Vect(m, A)) -> Vect(plus(n, m), A)

replicate: <A: Type>(n: Nat, A) -> Vect(n, A)
replicate <- <A: Type>(
  (@Z, x) => Nil
  <| (@S(k), x) => Cons(x, replicate<A>(k, x))
)

Pair = (A: Type, B: Type) => { first: A, second: B }
Result = (A: Type, E: Type) => choice { Err(E), Ok(A) }
Dec = (A: Type) => choice { Yes(A), No((A) -> Void) }

valueOr: <A: Type>(A, Maybe(A)) -> A
valueOr = <A: Type>(default, m) =>
  m |> ( (@Some(x)) => x <| (@None) => default )

mapMaybe: <A: Type, B: Type>((A) -> B, Maybe(A)) -> Maybe(B)
mapMaybe = <A: Type, B: Type>(f, m) =>
  m |> ( (@Some(x)) => Some(f(x)) <| (@None) => None )

bindMaybe: <A: Type, B: Type>((A) -> Maybe(B), Maybe(A)) -> Maybe(B)
bindMaybe = <A: Type, B: Type>(f, m) =>
  m |> ( (@Some(x)) => f(x) <| (@None) => None )

isSome: <A: Type>(Maybe(A)) -> Bool
isSome = <A: Type>(m) =>
  m |> ( (@Some(_)) => True <| (@None) => False )

isNone: <A: Type>(Maybe(A)) -> Bool
isNone = <A: Type>(m) =>
  m |> ( (@Some(_)) => False <| (@None) => True )

resultOr: <A: Type, E: Type>(A, Result(A, E)) -> A
resultOr = <A: Type, E: Type>(default, r) =>
  r |> ( (@Ok(x)) => x <| (@Err(_)) => default )

mapResult: <A: Type, B: Type, E: Type>((A) -> B, Result(A, E)) -> Result(B, E)
mapResult = <A: Type, B: Type, E: Type>(f, r) =>
  r |> ( (@Ok(x)) => Ok(f(x)) <| (@Err(e)) => Err(e) )

bindResult: <A: Type, B: Type, E: Type>((A) -> Result(B, E), Result(A, E)) -> Result(B, E)
bindResult = <A: Type, B: Type, E: Type>(f, r) =>
  r |> ( (@Ok(x)) => f(x) <| (@Err(e)) => Err(e) )

resultToMaybe: <A: Type, E: Type>(Result(A, E)) -> Maybe(A)
resultToMaybe = <A: Type, E: Type>(r) =>
  r |> ( (@Ok(x)) => Some(x) <| (@Err(_)) => None )

maybeToResult: <A: Type, E: Type>(Maybe(A), E) -> Result(A, E)
maybeToResult = <A: Type, E: Type>(m, e) =>
  m |> ( (@Some(x)) => Ok(x) <| (@None) => Err(e) )

mapList: <A: Type, B: Type>((A) -> B, List(A)) -> List(B)
mapList <- <A: Type, B: Type>(
  (f, @Nil) => Nil
  <| (f, @Cons(x, xs)) => Cons(f(x), mapList<A, B>(f, xs))
)

tailList: <A: Type>(List(A)) -> Maybe(List(A))
tailList <- <A: Type>(
  (@Nil) => None
  <| (@Cons(_, xs)) => Some(xs)
)

headList: <A: Type>(List(A)) -> Maybe(A)
headList <- <A: Type>(
  (@Nil) => None
  <| (@Cons(x, _)) => Some(x)
)

lengthList: <A: Type>(List(A)) -> Nat
lengthList <- <A: Type>(
  (@Nil) => Z
  <| (@Cons(_, xs)) => S(lengthList<A>(xs))
)

filter: <A: Type>((A) -> Bool, List(A)) -> List(A)
filter <- <A: Type>(
  (f, @Nil) => Nil
  <| (f, @Cons(x, xs)) => if f(x) then Cons(x, filter<A>(f, xs)) else filter<A>(f, xs)
)

appendList: <A: Type>(List(A), List(A)) -> List(A)
appendList <- <A: Type>(
  (@Nil, ys) => ys
  <| (@Cons(x, xs), ys) => Cons(x, appendList<A>(xs, ys))
)

concat: <A: Type>(List(List(A))) -> List(A)
concat <- <A: Type>(
  (@Nil) => Nil
  <| (@Cons(xs, xss)) => appendList<A>(xs, concat<A>(xss))
)

reverseAcc: <A: Type>(List(A), List(A)) -> List(A)
reverseAcc <- <A: Type>(
  (@Nil, acc) => acc
  <| (@Cons(x, xs), acc) => reverseAcc<A>(xs, Cons(x, acc))
)

reverse: <A: Type>(List(A)) -> List(A)
reverse = <A: Type>(xs) => reverseAcc<A>(xs, Nil)

foldl: <A: Type, B: Type>((B, A) -> B, B, List(A)) -> B
foldl <- <A: Type, B: Type>(
  (f, acc, @Nil) => acc
  <| (f, acc, @Cons(x, xs)) => foldl<A, B>(f, f(acc, x), xs)
)

foldr: <A: Type, B: Type>((A, B) -> B, B, List(A)) -> B
foldr <- <A: Type, B: Type>(
  (f, acc, @Nil) => acc
  <| (f, acc, @Cons(x, xs)) => f(x, foldr<A, B>(f, acc, xs))
)

take: <A: Type>(Nat, List(A)) -> List(A)
take <- <A: Type>(
  (@Z, _) => Nil
  <| (@S(k), @Nil) => Nil
  <| (@S(k), @Cons(x, xs)) => Cons(x, take<A>(k, xs))
)

drop: <A: Type>(Nat, List(A)) -> List(A)
drop <- <A: Type>(
  (@Z, xs) => xs
  <| (@S(k), @Nil) => Nil
  <| (@S(k), @Cons(_, xs)) => drop<A>(k, xs)
)

contains: <A: Type | Eq(A)>(A, List(A)) -> Bool
contains <- <A: Type | Eq(A)>(
  (x, @Nil) => False
  <| (x, @Cons(y, ys)) => if eq(x, y) then True else contains<A>(x, ys)
)

all: <A: Type>((A) -> Bool, List(A)) -> Bool
all <- <A: Type>(
  (p, @Nil) => True
  <| (p, @Cons(x, xs)) => if p(x) then all<A>(p, xs) else False
)

any: <A: Type>((A) -> Bool, List(A)) -> Bool
any <- <A: Type>(
  (p, @Nil) => False
  <| (p, @Cons(x, xs)) => if p(x) then True else any<A>(p, xs)
)

insertSorted: <A: Type | Ord(A)>(A, List(A)) -> List(A)
insertSorted <- <A: Type | Ord(A)>(
  (x, @Nil) => Cons(x, Nil)
  <| (x, @Cons(y, ys)) => if less(x, y) then Cons(x, Cons(y, ys)) else Cons(y, insertSorted<A>(x, ys))
)

sort: <A: Type | Ord(A)>(List(A)) -> List(A)
sort <- <A: Type | Ord(A)>(
  (@Nil) => Nil
  <| (@Cons(x, xs)) => insertSorted(x, sort<A>(xs))
)

flatMapList: <A: Type, B: Type>((A) -> List(B), List(A)) -> List(B)
flatMapList <- <A: Type, B: Type>(
  (f, @Nil) => Nil
  <| (f, @Cons(x, xs)) => appendList<B>(f(x), flatMapList<A, B>(f, xs))
)

flatMapMaybe: <A: Type, B: Type>((A) -> Maybe(B), Maybe(A)) -> Maybe(B)
flatMapMaybe = <A: Type, B: Type>(f, m) =>
  m |> ( (@Some(x)) => f(x) <| (@None) => None )

flatMapResult: <A: Type, B: Type, E: Type>((A) -> Result(B, E), Result(A, E)) -> Result(B, E)
flatMapResult = <A: Type, B: Type, E: Type>(f, r) =>
  r |> ( (@Ok(x)) => f(x) <| (@Err(e)) => Err(e) )

zipWithList: <A: Type, B: Type, C: Type>((A, B) -> C, List(A), List(B)) -> List(C)
zipWithList <- <A: Type, B: Type, C: Type>(
  (f, @Nil, _) => Nil
  <| (f, _, @Nil) => Nil
  <| (f, @Cons(x, xs), @Cons(y, ys)) =>
    Cons(f(x, y), zipWithList<A, B, C>(f, xs, ys))
)

Show = interface (A: Type) => { show: (A) -> String }
Cast = interface (A: Type, B: Type) => { cast: (A) -> B }
Hash = interface (A: Type | Eq(A)) => { hash: (A) -> Int }
Sized = interface (T: Type) => { length: (T) -> Nat }
Listable = interface (T: Type, A: Type) => { toList: (T) -> List(A) }
Head = interface (T: Type, A: Type) => { head: (T) -> Maybe(A) }
Tail = interface (T: Type) => { tail: (T) -> Maybe(T) }
Append = interface (T: Type) => { append: (T, T) -> T }
Functor = interface (F: (A: Type) -> Type) => {
  map: <A: Type, B: Type>((A) -> B, F(A)) -> F(B)
}
Applicative = interface (F: (A: Type) -> Type | Functor(F)) => {
  pure: <A: Type>(A) -> F(A)
  ap: <A: Type, B: Type>(F((A) -> B), F(A)) -> F(B)
}
Monad = interface (M: (A: Type) -> Type | Applicative(M)) => {
  flatMap: <A: Type, B: Type>((A) -> M(B), M(A)) -> M(B)
}
Zip = interface (F: (A: Type) -> Type) => {
  zipWith: <A: Type, B: Type, C: Type>((A, B) -> C, F(A), F(B)) -> F(C)
}

Show(Int) = impl { show = (x) => showInt(x) }
Show(Float) = impl { show = (x) => showFloat(x) }
Show(String) = impl { show = (x) => x }
Show(Bool) = impl { show = (x) => showBool(x) }

Hash(Int) = impl { hash = (x) => 0 }
Hash(Float) = impl { hash = (x) => 0 }
Hash(String) = impl { hash = (x) => 0 }
Hash(Bool) = impl { hash = (x) => 0 }
Eq(Char) = impl { eq = (x, y) => eqChar(x, y) }
Ord(Char) = impl { less = (x, y) => ltChar(x, y) }
Hash(Char) = impl { hash = (x) => 0 }
Show(Char) = impl { show = (x) => showChar(x) }
Show(Int8) = impl { show = (x) => showInt8(x) }
Show(Int16) = impl { show = (x) => showInt16(x) }
Show(Int32) = impl { show = (x) => showInt32(x) }
Show(Int64) = impl { show = (x) => showInt64(x) }
Show(UInt8) = impl { show = (x) => showUInt8(x) }
Show(UInt16) = impl { show = (x) => showUInt16(x) }
Show(UInt32) = impl { show = (x) => showUInt32(x) }
Show(UInt64) = impl { show = (x) => showUInt64(x) }
Show(Float32) = impl { show = (x) => showFloat32(x) }

Cast(Int, Float) = impl { cast = (x) => floatFromInt(x) }
Cast(Int, Float32) = impl { cast = (x) => float32FromInt(x) }
Cast(Float32, Float) = impl { cast = (x) => float32ToFloat(x) }
Cast(Float, Float32) = impl { cast = (x) => floatToFloat32(x) }
Cast(Int, Int8) = impl { cast = (x) => intToInt8(x) }
Cast(Int, Int16) = impl { cast = (x) => intToInt16(x) }
Cast(Int, Int32) = impl { cast = (x) => intToInt32(x) }
Cast(Int, Int64) = impl { cast = (x) => intToInt64(x) }
Cast(Int, UInt8) = impl { cast = (x) => intToUInt8(x) }
Cast(Int, UInt16) = impl { cast = (x) => intToUInt16(x) }
Cast(Int, UInt32) = impl { cast = (x) => intToUInt32(x) }
Cast(Int, UInt64) = impl { cast = (x) => intToUInt64(x) }
Cast(Int8, Int) = impl { cast = (x) => int8ToInt(x) }
Cast(Int16, Int) = impl { cast = (x) => int16ToInt(x) }
Cast(Int32, Int) = impl { cast = (x) => int32ToInt(x) }
Cast(Int64, Int) = impl { cast = (x) => int64ToInt(x) }
Cast(UInt8, Int) = impl { cast = (x) => uint8ToInt(x) }
Cast(UInt16, Int) = impl { cast = (x) => uint16ToInt(x) }
Cast(UInt32, Int) = impl { cast = (x) => uint32ToInt(x) }
Cast(UInt64, Int) = impl { cast = (x) => uint64ToInt(x) }


lengthString: (String) -> Nat = s => String.length(s)

Sized(List(A)) = impl <A: Type> { length = (xs) => lengthList<A>(xs) }
Sized(String) = impl { length = (xs) => lengthString(xs) }
Functor(List) = impl {
  map = <A: Type, B: Type>(f, xs) => mapList<A, B>(f, xs)
}
Functor(Maybe) = impl {
  map = <A: Type, B: Type>(f, m) => mapMaybe<A, B>(f, m)
}
Applicative(List) = impl {
  pure = <A: Type>(x) => Cons(x, Nil)
  ap = <A: Type, B: Type>(fs, xs) =>
    flatMapList<(A) -> B, B>((f) => mapList<A, B>(f, xs), fs)
}
Applicative(Maybe) = impl {
  pure = <A: Type>(x) => Some(x)
  ap = <A: Type, B: Type>(mf, mx) =>
    mf |> ( (@Some(f)) => mapMaybe<A, B>(f, mx) <| (@None) => None )
}
Monad(List) = impl {
  flatMap = <A: Type, B: Type>(f, xs) => flatMapList<A, B>(f, xs)
}
Monad(Maybe) = impl {
  flatMap = <A: Type, B: Type>(f, m) => flatMapMaybe<A, B>(f, m)
}
Zip(List) = impl {
  zipWith = <A: Type, B: Type, C: Type>(f, xs, ys) =>
    zipWithList<A, B, C>(f, xs, ys)
}
Functor((A: Type) => Result(A, E)) = impl <E: Type> {
  map = <A: Type, B: Type>(f, r) => mapResult<A, B, E>(f, r)
}
Applicative((A: Type) => Result(A, E)) = impl <E: Type> {
  pure = <A: Type>(x) => Ok(x)
  ap = <A: Type, B: Type>(mf, mx) =>
    mf |> ( (@Ok(f)) => mapResult<A, B, E>(f, mx) <| (@Err(e)) => Err(e) )
}
Monad((A: Type) => Result(A, E)) = impl <E: Type> {
  flatMap = <A: Type, B: Type>(f, r) => flatMapResult<A, B, E>(f, r)
}
Functor((A: Type) => Vect(n, A)) = impl <n: Nat> {
  map = <A: Type, B: Type>(f, xs) => mapVect<A, B, n>(f, xs)
}
Applicative((A: Type) => Vect(n, A)) = impl <n: Nat> {
  pure = <A: Type>(x) => replicate<A>(n, x)
  ap = <A: Type, B: Type>(fs, xs) =>
    zipWithVect<(A) -> B, A, B, n>((f, x) => f(x), fs, xs)
}
Zip((A: Type) => Vect(n, A)) = impl <n: Nat> {
  zipWith = <A: Type, B: Type, C: Type>(f, xs, ys) =>
    zipWithVect<A, B, C, n>(f, xs, ys)
}

Sized(Vect(n, A)) = impl <n: Nat, A: Type> { length = (xs) => lengthVect<A>(xs) }
Sized(Array(n, A)) = impl <n: Nat, A: Type> { length = (arr) => lengthArray<A>(arr) }

Listable(List(A), A) = impl <A: Type> { toList = (xs) => xs }
Listable(String, Char) = impl { toList = (xs) => String.toChars(xs) }
Listable(Vect(n, A), A) = impl <n: Nat, A: Type> {
  toList = (xs) => toListVect<A>(xs)
}
Listable(Array(n, A), A) = impl <n: Nat, A: Type> {
  toList = (arr) => toListVect<A>(Array.toVect(arr))
}

foreachList: <A: Type>((A) -> affine IO -> affine IO, List(A)) -> affine IO -> affine IO
foreachList <- <A: Type>(
  (f, @Nil) => (io: affine IO) => io
  <| (f, @Cons(x, xs)) => (io: affine IO) => foreachList<A>(f, xs)(f(x)(io))
)

foreach: <T: Type, A: Type | Listable(T, A)>(
  (A) -> affine IO -> affine IO, T
) -> affine IO -> affine IO
foreach = <T: Type, A: Type | Listable(T, A)>(f, container) =>
  foreachList<A>(f, toList(container))

Head(List(A), A) = impl <A: Type> { head = (xs) => headList<A>(xs) }
Head(Vect(n, A), A) = impl <n: Nat, A: Type> { head = (xs) => headVect<A>(xs) }
Tail(List(A)) = impl <A: Type> { tail = (xs) => tailList<A>(xs) }
Append(List(A)) = impl <A: Type> { append = (xs, ys) => appendList<A>(xs, ys) }

SizedArray = (A: Type) => { n: Nat, arr: Array(n, A) }
getSizedArray: <A: Type>(sa: SizedArray(A), i: Fin(sa.n)) -> A
getSizedArray = <A: Type>(sa, i) => Array.at(i, sa.arr)
SizedVect = (A: Type) => { n: Nat, vec: Vect(n, A) }
getSizedVect: <A: Type>(sv: SizedVect(A), i: Fin(sv.n)) -> A
getSizedVect = <A: Type>(sv, i) => Array.at(i, Array.fromVect(sv.vec))

Rel = (A: Type) => (A, A) -> Type

WellFounded: <A: Type>(R: (A, A) -> Type) -> Type
WellFounded = <A: Type>(R) => total ((x: A) -> Acc(R, x))

Less: (Nat, Nat) -> Type
Less = (m, n) => { k: Nat, proof: erase Equal(S(plus(m, k)), n) }

plusZRight: (n: Nat) -> Equal(plus(n, Z), n)
plusZRight <- (@Z) => Refl
           <| (@S(k)) => cong(S, plusZRight(k))

plusS: (a: Nat, b: Nat) -> Equal(plus(a, S(b)), S(plus(a, b)))
plusS <- (@Z, b) => Refl
      <| (@S(k), b) => cong(S, plusS(k, b))

plusSuccRight: (a: Nat, b: Nat) -> Equal(plus(S(a), b), S(plus(a, b)))
plusSuccRight = (a, b) => Refl

sInjective: <k: Nat, j: Nat>(Equal(S(k), S(j))) -> Equal(k, j)
sInjective = <k, j>(@Refl) => Refl

noZS: (n: Nat, Equal(S(n), Z)) -> Void
noZS = (n, p) => p |> (@Refl) => impossible

noSZ: (n: Nat, Equal(Z, S(n))) -> Void
noSZ = (n, p) => p |> (@Refl) => impossible

plusZLeft: (n: Nat) -> Equal(plus(Z, n), n)
plusZLeft = (n) => Refl

plusComm: (a: Nat, b: Nat) -> Equal(plus(a, b), plus(b, a))
plusComm <- (@Z, b) => sym(plusZRight(b))
         <| (@S(a), b) =>
           trans(cong(S, plusComm(a, b)), sym(plusS(b, a)))

pred: (Nat) -> Maybe(Nat)
pred <- (@Z) => None
     <| (@S(k)) => Some(k)

half: total (Nat -> Nat)
half <- (@Z) => Z
     <| (@S(Z)) => Z
     <| (@S(S(k))) => S(half(k))

isOdd: total (Nat -> Bool)
isOdd <- (@Z) => False
      <| (@S(k)) => if isOdd(k) then False else True

halfPlusHalfUp: (k: Nat) -> Equal(plus(half(k), half(S(k))), k)
halfPlusHalfUp <- (@Z) => Refl
               <| (@S(Z)) => Refl
               <| (@S(S(j))) =>
                 trans(cong(S, plusS(half(j), half(S(j)))),
                       cong(S, cong(S, halfPlusHalfUp(j))))

halfLess: (k: Nat) -> erase Less(half(S(S(k))), S(S(k)))
halfLess = (n) => { k = half(S(n)), proof = cong(S, cong(S, halfPlusHalfUp(n))) }

decLess: (m: Nat, n: Nat) -> Dec(Less(m, n))
decLess <- (@Z, @Z) => No(p => noZS(plus(Z, p.k), p.proof))
        <| (@Z, @S(b)) => Yes({ k = b, proof = Refl })
        <| (@S(a), @Z) => No(p => noZS(plus(S(a), p.k), p.proof))
        <| (@S(a), @S(b)) =>
          decLess(a, b) |> (
            (@Yes(p)) => Yes({ k = p.k, proof = cong(S, p.proof) })
            <| (@No(f)) =>
              No(p => f({ k = p.k, proof = sInjective(p.proof) }))
          )

accPlus: (y: Nat, k: Nat, h: Acc(Less, plus(y, k))) -> Acc(Less, y)
accPlus <- (y, @Z, h) => rewrite(sym(plusZRight(y)), h)
        <| (y, @S(k), h) =>
          rewrite(plusS(y, k), h) |>
            ( (@AccIntro(below)) =>
              below(y, { k = k, proof = Refl }) )

wfNatLess: erase WellFounded(Less)
wfNatLess <- (@Z) => AccIntro((y, p) =>
               p.proof |> ( (@Refl) => impossible ))
          <| (@S(k)) => AccIntro((y, p) =>
               accPlus(y, p.k,
                 rewrite(sym(sInjective(p.proof)), wfNatLess(k))))

Pred: (Nat, Nat) -> Type
Pred = (y, x) => Equal(S(y), x)

wfPred: (n: Nat) -> Acc(Pred, n)
wfPred <- (@Z) => AccIntro((y, p) =>
             p |> ( (@Refl) => impossible ))
       <| (@S(k)) => AccIntro((y, p) =>
             rewrite(sym(sInjective(p)), wfPred(k)))

accPullback: <A: Type>(f: (A) -> Nat, x: A, h: Acc(Less, f(x))) -> Acc((y: A, z: A) => Less(f(y), f(z)), x)
accPullback <- <A: Type>(
  (f, x, h) => h |> ( (@AccIntro(below)) =>
    AccIntro((y, p) => accPullback(f, y, below(f(y), p))) )
)

MeasureLess: <A: Type>(measure: total ((A) -> Nat), y: A, x: A) -> Type
MeasureLess = <A: Type>(measure, y, x) => Less(measure(y), measure(x))

wfMeasure: <A: Type>(measure: total ((A) -> Nat)) -> erase WellFounded((y: A, x: A) => MeasureLess(measure, y, x))
wfMeasure = <A: Type>(measure) => (x: A) =>
  accPullback(measure, x, wfNatLess(measure(x)))

measureRec: <A: Type, B: (A) -> Type>(
  measure: total ((A) -> Nat),
  step: total ((x: A, rec: (y: A, erase Less(measure(y), measure(x))) -> B(y)) -> B(x))
) -> total ((x: A) -> B(x))
measureRec = <A: Type, B: (A) -> Type>(measure, step) =>
  wfRec(wfMeasure(measure), step)

oracle Positive: (Int) -> Type
oracle decPositive: (n: Int) -> Dec(Positive(n))
oracle intMeasure: total ((Int) -> Nat)
oracle intMeasureStep: (n: Int, erase Positive(n))
  -> erase Less(intMeasure(addInt(n, negInt(1))), intMeasure(n))
")
