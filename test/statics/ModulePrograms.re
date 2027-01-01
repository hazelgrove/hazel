/* Base programs for the hole law. Right asks only for termination.
   The quick rows sample scope, pattern matching and refusals.
   Only rows about a diagnostic specify its wording. */
type verdict =
  | Right
  | Gives(string)
  | Refused
  | Says(string);

let reader = "type S = { type T; let x : T; let read : T -> Int } in\n";
let int_reader = "{ type T = Int; let x = 1; let read(n) = n }";
let bool_reader = "{ type T = Bool; let x = true; let read(b) = if b then 1 else 0 }";
let a = reader ++ "module A : S = " ++ int_reader ++ " in\n";
let package = body => "(module X : S = " ++ body ++ " in (X.x, X.read))";
let p = package(int_reader);
let q = package(bool_reader);
let maker = {|type S = { type T; let v : T } in
type O = { type T; let w : T; let r : T -> Int } in
module N : S = { type T = Int; let v = 1 } in
|};
let mk =
  maker
  ++ "let mk : S -> O = fun m -> { type T = Int; let w = 1; let r(n) = n } in\n";
let alternating = "type S(a, b) = { type F = (a, [S(b, a)..F]) } in\n";

let rows = [
  (
    `Slow,
    "a module function in a pair",
    Gives("1"),
    mk ++ "let (g, k) = (mk, 1) in mk(N).r(g(N).w)",
  ),
  (
    `Slow,
    "a module function in a member",
    Gives("1"),
    mk ++ "module L = { let g = mk } in mk(N).r(L.g(N).w)",
  ),
  (
    `Slow,
    "choose the module function",
    Gives("1"),
    mk ++ "let g = if true then mk else mk in mk(N).r(g(N).w)",
  ),
  (
    `Slow,
    "call a parameter twice",
    Gives("1"),
    mk ++ "let app = fun (g : S -> O) -> g(N).r(g(N).w) in app(mk)",
  ),
  (
    `Slow,
    "name a partial call",
    Gives("1"),
    maker
    ++ {|let mk : Int -> S -> O = fun k -> fun m -> { type T = Int; let w = k; let r(n) = n } in
let g = mk(1) in mk(1)(N).r(g(N).w)|},
  ),
  (
    `Slow,
    "alias of a submodule in a call",
    Gives("1"),
    mk
    ++ {|module A : { module E : S } = { module E = N } in
module K = A.E in let h : mk(K).T -> mk(A.E).T = fun x -> x in 1|},
  ),
  (
    `Slow,
    "name a call result in an arrow",
    Gives("1"),
    mk ++ "module R = mk(N) in let h : R.T -> mk(N).T = fun x -> x in 1",
  ),
  (
    `Slow,
    "spell out the result at a call",
    Gives("1"),
    mk
    ++ "let f : { type T = mk(N).T; let w : T; let r : T -> Int } -> Int = fun _ -> 1 in f(mk(N))",
  ),
  (
    `Slow,
    "same owner in both branches",
    Gives("1"),
    a ++ "let m = if true then A else A in m.read(A.x)",
  ),
  (
    `Slow,
    "recover an owner from a list",
    Gives("1"),
    a ++ "case [A] | [m] => m.read(A.x) | _ => 0 end",
  ),
  (
    `Quick,
    "a hole beside another owner's value",
    Refused,
    a
    ++ "module B : S = "
    ++ bool_reader
    ++ " in let (h, y) = (?, A.x) in B.read(y)",
  ),
  (
    `Slow,
    "three branches return a pair",
    Gives("1"),
    reader
    ++ "let (x, read) = case 3 | 1 => "
    ++ p
    ++ " | 2 => "
    ++ q
    ++ " | _ => "
    ++ p
    ++ " end in read(x)",
  ),
  (
    `Slow,
    "choose a pair twice",
    Gives("1"),
    reader
    ++ "let (x, read) = if false then "
    ++ p
    ++ " else (if true then "
    ++ q
    ++ " else "
    ++ p
    ++ ") in read(x)",
  ),
  (
    `Slow,
    "match two packages",
    Gives("1"),
    reader
    ++ "let p = "
    ++ p
    ++ " in let q = "
    ++ q
    ++ " in case (p, q) | ((x, read), _) => read(x) end",
  ),
  (
    `Slow,
    "shadow the owner of a pair",
    Gives("3"),
    reader
    ++ "let (x, read) = "
    ++ p
    ++ " in module X = { let y = 2 } in read(x) + X.y",
  ),
  (
    `Slow,
    "return a pair in a member",
    Gives("1"),
    reader
    ++ "let f = fun (m : S) -> { module M = m; let v = (m.x, m.read) } in 1",
  ),
  (
    `Quick,
    "return the owner inside another module",
    Gives("1"),
    reader
    ++ "let f = fun (m : S) -> { module A = { module M = m }; let v = m.x } in 1",
  ),
  (
    `Slow,
    "read through a dependent member",
    Gives("1"),
    reader
    ++ "module B : { module M : S; let v : M.T } = (module X : S = "
    ++ int_reader
    ++ " in { module M = X; let v = X.x }) in B.M.read(B.v)",
  ),
  (
    `Quick,
    "argument with a hidden signature",
    Gives("2"),
    {|let f = fun (m : { type S; let v : S }) -> 2 in
f({ type S = { type U; let x : U }; let v = { type U = Int; let x = 1 } })|},
  ),
  (
    `Slow,
    "a repeated parameter at a signature",
    Right,
    {|let apply_to = typfun c -> fun (u : c, v : c) -> 0 in
fun (p : { type U; let y : U }) -> apply_to@<{ type U; let y : U }>(p, p)|},
  ),
  (
    `Quick,
    "a constructor with a payload from a named signature",
    Right,
    {|type R = { type T = + Aa(Int) + Bb; let v : T } in
fun (m : R) -> case m.v | m.Aa(x) => 1 | _ => 2 end|},
  ),
  (
    `Slow,
    "qualified patterns on a polymorphic result",
    Gives("3"),
    {|module P = { type R(a) = + Fail + Ok(a, String); let ret(x) = Ok(x, "") } in
case P.ret(3) | P.Ok(n, _) => n | P.Fail => 0 end|},
  ),
  (
    `Slow,
    "a labeled member from a pair",
    Gives("3"),
    {|module M : { let x : (a=Int); let y : Int } = { let (a=x, b=y) = (a=1, b=2) } in M.x.a + M.y|},
  ),
  (
    `Quick,
    "a function under a singleton label",
    Gives("true"),
    {|module M : { let x : (a=Int -> Bool) } = { let x = fun n:Int -> true } in M.x.a(1)|},
  ),
  (
    `Quick,
    "wrong type under a label",
    Refused,
    {|module M : { let x : (a=Int) } = { let (a=x:String) = "s" } in M.x.a + 1|},
  ),
  (
    `Slow,
    "alternating entries",
    Gives("(1, [(true, [(2, [])])])"),
    alternating ++ "((1, [(true, [(2, [])])]) : S(Int, Bool)..F)",
  ),
  (
    `Slow,
    "wrong second entry",
    Refused,
    alternating ++ "((1, [(2, [])]) : S(Int, Bool)..F)",
  ),
  (
    `Slow,
    "a tree of pairs below an integer",
    Gives("Fork(Fork(Tip, (1, 2)), 3)"),
    {|type Tree(a) = { type T = + Tip + Fork(Tree((a, a))..T, a) } in
(Fork(Fork(Tip, (1, 2)), 3) : Tree(Int)..T)|},
  ),
  (
    `Slow,
    "a recursive signature rebuilt by a module function",
    Right,
    {|type Q = { module M : { module N : Q; let x : Int } } in
module F(X : Q) : Q = { module M = X.M } in fun (q : Q) -> F(q).M.N.M.x|},
  ),
  (
    `Slow,
    "head through a nested sequence",
    Gives("1"),
    {|type Seq(a) = { let head : a; let tail : [Seq(a)] } in
module S : Seq(Int) = { let head = 1; let tail = [] } in
let f : { module Q : Seq(Int) } -> Int = fun m -> m.Q.head in f({ module Q = S })|},
  ),
  (
    `Slow,
    "head at an abstract element type",
    Gives("1"),
    {|type Seq(a) = { let head : a; let tail : [Seq(a)] } in
let f = typfun a -> fun (s : Seq(a)) -> s.head in
module A : { type T; let s : Seq(T); let n : T -> Int } =
  { type T = Int; let s = { let head = 1; let tail = [] }; let n(x) = x } in
A.n(f@<A.T>(A.s))|},
  ),
  (
    `Slow,
    "recursive signatures of different widths",
    Says(
      "These two types may be equal. Hazel stopped comparing them. Use one definition for both.",
    ),
    {|type A = { let v : Int; let w : Int; module J : A } in
type B = { let v : Int; module J : B } in fun (a : A) -> (a : B)|},
  ),
  (
    `Quick,
    "negative literal in a type path",
    Says(
      "A call in a type needs a stable path. Give this argument a name with let first",
    ),
    {|let mk = fun n:Int -> { type T = Int; let v = n } : { type T; let v : T } in
let x : mk(-1).T = mk(-1).v in 1|},
  ),
  (
    `Slow,
    "reversed parameters of a projected pair",
    Refused,
    {|type K(a, b) = { type U = (a, b) } in
type L(b, a) = { type U = (a, b) } in
fun (x : K(Int, Bool)..U) -> (x : L(Int, Bool)..U)|},
  ),
  (
    `Quick,
    "different calls below a manifest alias",
    Refused,
    {|let f : poly a -> Int -> { type T; type U = T; let v : U } = typfun a -> fun n -> { type T = Int; type U = T; let v = n } in
fun (x : f@<[Int]>(0).U) -> (x : f@<[Bool]>(0).U)|},
  ),
  (
    `Slow,
    "binders at alternating depths",
    Right,
    {|type F(a, b) = poly c -> (a, b, F(a, c)) in
type G(a, b) = poly c -> (a, b, poly d -> (a, c, G(a, d))) in
fun (x : poly u -> F(u, u)) -> (x : poly u -> G(u, u))|},
  ),
  (
    `Slow,
    "the type argument inside a value argument",
    Refused,
    {|type S = { type T; let x : T } in
module A : S = { type T = Int; let x = 1 } in
let h = typfun a -> fun (i : Int) -> i in
module V : { let f : Int -> S; type D(a) = f(h@<a>(0)).T } = { let f = fun (i : Int) -> A; type D(a) = A.T } in
fun (x : V.D(Int)) -> (x : V.D(Bool))|},
  ),
  (
    `Slow,
    "choose the view needed by a local call",
    Gives("1"),
    {|type V = { let b : Bool } in
let f : V -> { type T; let v : T } = fun m -> { type T = Int; let v = 1 } in
let r = (module X = { let b = true; let i = 1 } in { module A : {} = X; module B : V = X; let u = f((X : V)).v }) in 1|},
  ),
  (
    `Slow,
    "eta expansion of a hidden family",
    Gives("0"),
    {|module M : { type T(a) } = { type T(a) = [a] } in
let f : { type F = abs a -> M.T(a) } -> Int = fun _ -> 0 in
f({ type F = M.T })|},
  ),
  (
    `Slow,
    "a local call at equal growing arguments",
    Right,
    {|type N1(a) = + E + N(a, N1((a, a))) in
type M(b, a) = + E + N(a, M(b, (a, a))) in
let f : poly t -> { let x : Int } -> { type T; let v : T } =
  typfun t -> fun m -> { type T = Int; let v = 1 } in
let res = (
  module L = { let x = 1 } in
  { module Keep = f@<M(Bool, Int)>(L); let v = (f@<N1(Int)>(L)).v }
) in res|},
  ),
  (
    `Quick,
    "equality with an abstract type in a type member",
    Refused,
    {|module A : { type T } = { type T = Int } in ({ type U = A.T; let x = 1 }) == ({ type U = A.T; let x = 1 })|},
  ),
  (
    `Slow,
    "recursive sum at a module parameter",
    Gives("Cons(1, Nil)"),
    {|type L(a) = { type T = + Nil + Cons(a, L(a)..T) } in
module F(X : { type U; let u : U }) : { type U; let xs : L(U)..T } = { type U = X.U; let xs = Cons(X.u, Nil) } in
module M = F({ type U = Int; let u = 1 }) in M.xs|},
  ),
  (
    `Slow,
    "opposite choices of argument",
    Refused,
    {|type Desk = { let b : Bool } in
module Red = { let b = true } in
module Blue = { let b = false } in
let tk : Desk -> { type T; let issue : T; let number : T -> Int } =
  fun d -> if d.b then { type T = Int;  let issue = 1;    let number = fun n -> n + 1 }
           else        { type T = Bool; let issue = true; let number = fun n -> 0 } in
let c = true in
let r1 = tk(if c then Red else Blue) in
let r2 = tk(if c then Blue else Red) in r1.number(r2.issue)|},
  ),
  (
    `Slow,
    "a module function through two sealed receivers",
    Gives("2"),
    {|type Desk = { let b : Bool } in
module Red = { let b = true } in
let tk : Desk -> { type T; let issue : T; let number : T -> Int } =
  fun d -> { type T = Int; let issue = 1; let number = fun n -> n + 1 } in
type Sh = { let mk : Desk -> { type T; let issue : T; let number : T -> Int } } in
module P : Sh = { let mk = tk } in
module Q : Sh = P in Q.mk(Red).number(P.mk(Red).issue)|},
  ),
  (
    `Slow,
    "add a point twice",
    Gives("(6, 8)"),
    {|module Geometry = {
  type Point = (Int, Int);
  let origin : Point = (0, 0);
  let add(p : Point, q : Point) =
    let (x1, y1) = p in
    let (x2, y2) = q in
    (x1 + x2, y1 + y2)
} in
let p : Geometry.Point = (3, 4) in
Geometry.add(p, Geometry.add(p, Geometry.origin))|},
  ),
  (
    `Slow,
    "insert into an abstract ordered list",
    Gives("[3, 4, 5]"),
    {|type Order(a) = { let less : (a, a) -> Bool } in
module Up : Order(Int) = { let less(x, y) = x < y } in
module Sorted@<a>(O : Order(a)) : {
  type T;
  let empty : T;
  let insert : (a, T) -> T;
  let to_list : T -> [a]
} = {
  type T = [a];
  let empty = [];
  let insert(x, t) =
    case t
    | [] => [x]
    | y :: rest => if O.less(x, y) then x :: t else y :: insert(x, rest)
    end;
  let to_list(t) = t
} in
module Ints = Sorted@<Int>(Up) in
Ints.to_list(Ints.insert(3, Ints.insert(5, Ints.insert(4, Ints.empty))))|},
  ),
  (
    `Slow,
    "sum repeated keys with two module parameters",
    Gives("7"),
    {|type Key(k) = { let same : (k, k) -> Bool } in
type Sum(v) = { let zero : v; let plus : (v, v) -> v } in
module Table@<k, v>(K : Key(k), V : Sum(v)) : {
  type T;
  let empty : T;
  let add : (T, k, v) -> T;
  let total : (T, k) -> v
} = {
  type T = [(k, v)];
  let empty = [];
  let add(t, key, value) = (key, value) :: t;
  let total(t, key) =
    case t
    | [] => V.zero
    | (k1, v1) :: rest =>
      if K.same(k1, key) then V.plus(v1, total(rest, key)) else total(rest, key)
    end
} in
module Name = { let same(a : String, b : String) = a == b } in
module Price = { let zero = 0; let plus(a : Int, b : Int) = a + b } in
module Bill = Table@<String, Int>(Name, Price) in
let bill = Bill.add(Bill.add(Bill.empty, "tea", 3), "tea", 4) in
Bill.total(bill, "tea")|},
  ),
];
