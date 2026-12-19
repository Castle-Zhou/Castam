(in-package #:castam)

(defparameter *prelude-source*
  "List <- (A: Type) => choice { Nil, Cons(A, List(A)) }

Vect: (Nat, Type) -> Type
Vect <- (@Z, A) => choice { Nil }
     <| (@S(k), A) => choice { Cons(A, Vect(k, A)) }

Fin: Nat -> Type
Fin <- (@Z) => Void
    <| (@S(k)) => choice { FZ, FS(Fin(k)) }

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
Mul = interface (A: Type) => { mul: (A, A) -> A }
Neg = interface (A: Type) => { neg: (A) -> A }
Div = interface (A: Type) => { div: (A, A) -> A }
Num = interface (A: Type | Add(A) & Mul(A)) => { fromInt: (Int) -> A }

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

Num(Int) = impl { fromInt = (x) => x }
Num(Float) = impl { fromInt = (x) => floatFromInt(x) }
")
