# Type arguments of constructors

The right column of programs was checked and evaluated at ff74b28322.
The type and value are for both spellings unless a difference is given below.
A local type is shown by its name while it is in scope. The last column
shows what the evaluator returned, even when statics marked the program.
A stuck expression is shown at the point evaluation stopped.

Prefix each pair with the declaration in its second column. A dash means
no declaration.

| Key | Declaration |
| --- | --- |
| R | `type Result(e,a) = + Error(e) + Ok(a) in` |
| E | `type Choice(a,b) = + Left(a) + Right(b) in` |
| G | `type Ghost(a) = + Tag(Int) in` |
| L | `type Chain(a) = + Nil + Cons(a, Chain(a)) in` |
| T | `type Tree(a) = + Leaf + Node(Tree(a),a,Tree(a)) in` |
| P | `let p : Option((a=Int,b=Int)) = Some@<(a=Int,b=Int)>(a=1,b=2) in` |
| B | `type Pair(a) = + Box(x=a,y=a) in` |
| M | `module M = { type T(a) = + Pack(a) } in type Box = M.T in` |
| F | `let map : ([a],a -> b) -> [b] = fun (xs,f) -> case xs \| [] => [] \| x :: ys => f(x) :: map@<a,b>(ys,f) end in` |
| D | `type First(a) = + Shared(a) + One in type Second(a) = + Shared(a) + Two in` |

| # | Key | Left out | Written | Type | Error | Value |
|---|---|---|---|---|---|---|
| 1 | - | `Some(3)` | `Some@<Int>(3)` | `Option(Int)` | — | `Some(3)` |
| 2 | - | `Some(3) + 1` | `Some@<Int>(3) + 1` | `Int` | expected Int, got Option(Int) | `stuck at Some(3):Int + 1` |
| 3 | - | `None` | `None@<Int>` | `poly a -> Option(a)` | — | `None` |
| 4 | - | `[None, Some(3)]` | `[None@<Int>, Some@<Int>(3)]` | `[Option(Int)]` | — | `[None,Some(3)]` |
| 5 | - | `[Some(3), None]` | `[Some@<Int>(3), None@<Int>]` | `[Option(Int)]` | — | `[Some(3),None]` |
| 6 | - | `if true then None else Some(3)` | `if true then None@<Int> else Some@<Int>(3)` | `Option(Int)` | — | `None` |
| 7 | - | `let f : Option(Int) -> Int = fun _ -> 1 in f(None)` | `let f : Option(Int) -> Int = fun _ -> 1 in f(None@<Int>)` | `Int` | — | `1` |
| 8 | - | `let x : Option(Int) = None in x` | `let x : Option(Int) = None@<Int> in x` | `Option(Int)` | — | `None` |
| 9 | - | `case None \| None => 0 \| Some(x) => x end` | `case None@<Int> \| None => 0 \| Some(x) => x end` | `Int` | pattern mismatch | `stuck case` |
| 10 | - | `case Some(3) \| None => 0 \| Some(x) => x end` | `case Some@<Int>(3) \| None => 0 \| Some(x) => x end` | `Int` | — | `3` |
| 11 | R | `Error(true)` | `Error@<Bool,Int>(true)` | `?` | missing a | `Error(true)` |
| 12 | R | `[Error(true), Ok(1)]` | `[Error@<Bool,Int>(true), Ok@<Bool,Int>(1)]` | `[Result(Bool,Int)]` | — | `[Error(true),Ok(1)]` |
| 13 | R | `if false then Error(true) else Ok(1)` | `if false then Error@<Bool,Int>(true) else Ok@<Bool,Int>(1)` | `Result(Bool,Int)` | — | `Ok(1)` |
| 14 | R | `let f : Result(Bool,Int) -> Int = fun _ -> 1 in f(Error(true))` | `let f : Result(Bool,Int) -> Int = fun _ -> 1 in f(Error@<Bool,Int>(true))` | `Int` | — | `1` |
| 15 | R | `let x : Result(Bool,Int) = Error(true) in x` | `let x : Result(Bool,Int) = Error@<Bool,Int>(true) in x` | `Result(Bool,Int)` | — | `Error(true)` |
| 16 | R | `case Error(true) \| Error(b) => b \| Ok(_) => false end` | `case Error@<Bool,Int>(true) \| Error(b) => b \| Ok(_) => false end` | `Bool` | missing a | `true` |
| 17 | E | `Left(1)` | `Left@<Int,Bool>(1)` | `?` | missing b | `Left(1)` |
| 18 | E | `[Right(true),Left(1)]` | `[Right@<Int,Bool>(true),Left@<Int,Bool>(1)]` | `[Choice(Int,Bool)]` | — | `[Right(true),Left(1)]` |
| 19 | E | `let x : Choice(Int,?) = Left(1) in x` | `let x : Choice(Int,?) = Left@<Int,?>(1) in x` | `Choice(Int,?)` | — | `Left(1)` |
| 20 | G | `Tag(1)` | `Tag@<Bool>(1)` | `?` | missing a | `Tag(1)` |
| 21 | G | `let x : Ghost(Bool) = Tag(1) in x` | `let x : Ghost(Bool) = Tag@<Bool>(1) in x` | `Ghost(Bool)` | — | `Tag(1)` |
| 22 | L | `Cons(1,Nil)` | `Cons@<Int>(1,Nil@<Int>)` | `Chain(Int)` | — | `Cons(1,Nil)` |
| 23 | L | `Cons(1,Cons(2,Nil))` | `Cons@<Int>(1,Cons@<Int>(2,Nil@<Int>))` | `Chain(Int)` | — | `Cons(1,Cons(2,Nil))` |
| 24 | L | `[Nil,Cons(1,Nil)]` | `[Nil@<Int>,Cons@<Int>(1,Nil@<Int>)]` | `[Chain(Int)]` | — | `[Nil,Cons(1,Nil)]` |
| 25 | T | `Node(Leaf,1,Leaf)` | `Node@<Int>(Leaf@<Int>,1,Leaf@<Int>)` | `Tree(Int)` | — | `Node(Leaf,1,Leaf)` |
| 26 | T | `Node(Node(Leaf,2,Leaf),1,Leaf)` | `Node@<Int>(Node@<Int>(Leaf@<Int>,2,Leaf@<Int>),1,Leaf@<Int>)` | `Tree(Int)` | — | `Node(Node(Leaf,2,Leaf),1,Leaf)` |
| 27 | P | `p == Some((1,2))` | `p == Some@<(a=Int,b=Int)>((1,2))` | `Bool` | — | `true` |
| 28 | P | `Some((1,2)) == p` | `Some@<(a=Int,b=Int)>((1,2)) == p` | `Bool` | — | `true` |
| 29 | P | `[p,Some((1,2))]` | `[p,Some@<(a=Int,b=Int)>((1,2))]` | `[Option((a=Int,b=Int))]` | — | `[Some(a=1,b=2),Some(a=1,b=2)]` |
| 30 | B | `Box(1,2)` | `Box@<Int>(1,2)` | `Pair(Int)` | — | `Box(x=1,y=2)` |
| 31 | B | `Box(y=2,x=1)` | `Box@<Int>(y=2,x=1)` | `Pair(Int)` | — | `Box(x=1,y=2)` |
| 32 | M | `Pack(3)` | `Pack@<Int>(3)` | `Box(Int)` | — | `Pack(3)` |
| 33 | M | `let x : M.T(Int) = Pack(3) in x` | `let x : M.T(Int) = Pack@<Int>(3) in x` | `M.T(Int)` | — | `Pack(3)` |
| 34 | - | `map([1,2],Some)` | `map([1,2],Some@<Int>)` | `[?]` | missing a | `[Some(1),Some(2)]` |
| 35 | F | `map@<Int,Option(Int)>([1,2],Some)` | `map@<Int,Option(Int)>([1,2],Some@<Int>)` | `[Option(Int)]` | — | `[Some(1),Some(2)]` |
| 36 | D | `Shared(1)` | `Shared@<Int>(1)` | `Second(Int)` | — | `Shared(1)` |
| 37 | D | `let x : First(Int) = Shared(1) in x` | `let x : First(Int) = Shared@<Int>(1) in x` | `First(Int)` | written only, wrong declaration | `Shared(1)` |
| 38 | - | `Some(?)` | `Some@<?>(?)` | `Option(?)` | — | `Some(?)` |
| 39 | - | `[None,?,Some(3)]` | `[None@<Int>,?,Some@<Int>(3)]` | `[Option(Int)]` | — | `[None,?:Option(Int),Some(3)]` |
| 40 | - | `let f : ? = Some in f@<Int>(3)` | `let f : ? = typfun a -> Some@<a> in f@<Int>(3)` | `?` | — | `Some(3)` |

* 3 and 9. Bare `id` on the base has type `poly a -> a -> a` without an
  error. Similarly the bare value `None` can keep its schema. Patterns do
  not determine a scrutinee's arguments. The written instance in 3 has type
  `Option(Int)` and the written case in 9 returns `0` without error.
* 11, 16, 17 and 20. The missing parameter has no substitute. As for
  `let mk : a -> [b] = fun _ -> [] in mk(1)`, keep the found argument
  in the diagnostic and report the missing one at the use. The written
  versions succeed with `Result(Bool,Int)` and `Error(true)`, `Bool` and
  `true`, `Choice(Int,Bool)` and `Left(1)`, and `Ghost(Bool)` and `Tag(1)`.
  The explicit unknown in 19 and the payload hole in 38 supply evidence.
* 29. The two types agree up to the name. The inferred list prints as
  `[None + Some((a=Int,b=Int))]` and the written list as
  `[Option((a=Int,b=Int))]`. The tuple labels and values agree.
* 34. Builtin `map` leaves its input type unknown here (try `map([1],id)`).
  The written version returns `[Some(1),Some(2)]`. Row 35 gives the callback
  a concrete type.
* 37. An annotation selects the first declaration. An explicit application
  first looks up the bare name and gets the second one, so the written
  program has a mismatch and a cast around the value.
* 40. The written version abstracts over the parameter before passing the
  constructor through `?`. The base leaves the left version stuck at the
  type application. Both now return `Some(3)`.
