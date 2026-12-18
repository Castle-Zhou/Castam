(in-package #:castam)

(defparameter *prelude-source*
  "List <- (A: Type) => choice { Nil, Cons(A, List(A)) }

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
