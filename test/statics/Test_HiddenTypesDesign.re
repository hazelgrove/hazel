open Language;
open Test_ModuleDesign;

/* The current answer, and where relevant what a path with calls would allow. */

type gives =
  | Gives({
      ty: string,
      value: string,
    })
  /* As in Test_ModuleDesign: each error once, the term and what is said. */
  | Errors(list(string));

type row = {
  name: string,
  program: string,
  gives,
  /* What it gives once a function's result can have a type of its parameter,
     and a call of a module's maker is a path: `makeSet(Up).S`. */
  later: option(gives),
  /* Another answer that is reasonable too, not the one proposed. */
  instead: option(gives),
};

let row = (~later=?, ~instead=?, name, program, gives) => {
  name,
  program,
  gives,
  later,
  instead,
};

let counter = "type Counter = { type T; let start : T; let next : T -> T; let read : T -> Int } in\n";
let a =
  counter
  ++ "module A : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in\n";
let two =
  a
  ++ "module O : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = if b then 1 else 0 } in\n";
let same =
  a
  ++ "module B : Counter = { type T = Int; let start = 5; let next(n) = n + 1; let read(n) = n } in\n";
let make =
  counter
  ++ "let make = fun (n : Int) -> ({ type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } : Counter) in\n";
let sealed = name =>
  "module "
  ++ name
  ++ " : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n }";
/* Two functions in a list, that give a module each. [made]: a new counter. */
let two_functions = (one, other, use) => {
  let made = "({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter)";
  let gives = body =>
    "fun (u : Int) -> ("
    ++ String.substr_replace_all(body, ~pattern="made", ~with_=made)
    ++ ")";
  "let fs = ["
  ++ gives(one)
  ++ ", "
  ++ gives(other)
  ++ "] in\ncase fs | [f, _] => let r = f(1) in "
  ++ use
  ++ " | _ => 1 end";
};
let local = "module M : Counter = { type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } in ";
let other = "module N : Counter = { type T = Bool; let start = true; let next(b) = !b; let read(b) = if b then 1 else 0 } in ";
let ordering = "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet makeSet = fun (o : Ord) ->\n  module S : { type S; let empty : S; let add : (o.T, S) -> S; let size : S -> Int } =\n    { type S = [o.T]; let empty = []; let add(x, s) = x :: s; let size(s) = case s | [] => 0 | _ :: _ => 1 end } in\n  S in\n";
let ids = "type Id = { type T; let of_int : Int -> T; let show : T -> Int } in\nmodule Plain = { type T = Int; let of_int = fun (n : Int) -> (n : T); let show = fun (n : T) -> (n : Int) } in\n";
let stack = "module Stack : { type T(a); let empty : poly a -> T(a); let push : poly a -> (a, T(a)) -> T(a) } =\n  { type T(a) = [a]; let empty = typfun a -> ([] : [a]); let push = typfun a -> fun (x : a, s : [a]) -> x :: s } in\n";
let bag = "module Bag : { type Elem = Int; type T; let empty : T; let add : (Elem, T) -> T; let sum : T -> Elem } =\n  { type Elem = Int; type T = [Int]; let empty = []; let add(x, b) = x :: b; let sum(b) = case b | [] => 0 | x :: _ => x end } in\n";
let set = "module Set : { type T; let empty : T; let add : (Int, T) -> T } =\n  { type T = [Int]; let empty = []; let add(x, s) = x :: s } in\n";

let db = "module Db : { type T; let get : T -> Int; let put : Int -> T } = { type T = Int; let get(n) = n; let put(n) = n } in\n";
let views =
  db
  ++ "type Reader(t) = { let get : t -> Int } in type Writer(t) = { let put : Int -> t } in module Read : Reader(Db.T) = Db in module Write : Writer(Db.T) = Db in ";
let projected_argument = {|type F(a) = { type S = a } in
type B = { type U; module I : F({ type W = U; type T = Int })..S } in
|};

let outer_alias = {|type S = { type T; type A = T; module K : { type T = Int; type V = A; let x : V } } in
module M : S = { type T = Bool; type A = T; module K = { type T = Int; type V = Bool; let x = true } } in
|};

let programs: list((string, list(row))) = [
  (
    "computed signatures",
    [
      row(
        "a nested T cannot capture the T in a sibling alias",
        outer_alias ++ "M.K.x + 1",
        Errors(["M.K.x: Expecting type Int but got inconsistent type M.K.V"]),
      ),
      row(
        "the nested alias still names the outer abstract type",
        outer_alias ++ "let y : M.T = M.K.x in 3",
        Gives({
          ty: "Int",
          value: "3",
        }),
      ),
      row(
        "the nested alias cannot expose the outer abstract type",
        outer_alias ++ "let y : S..K..V = 1 in 3",
        Errors([
          "V: The signature hides type T. Select it through a module instead",
        ]),
      ),
      row(
        "an intermediate module in a path can depend on an outer type",
        {|type B = {
  type U;
  type A = { type W = U; type T = Int };
  module K : { type U = Bool; module L : { type S = A } };
  module I : K.L.S
} in let y : B..I..T = 1 in y + 1|},
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a projected argument keeps its independent type",
        projected_argument ++ "let y : B..I..T = 1 in y + 1",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a dependency in a projected argument belongs to the outer signature",
        projected_argument ++ "let y : B..I..W = 1 in 1",
        Errors([
          "W: The signature hides type U. Select it through a module instead",
        ]),
      ),
      row(
        "a sibling tuple field supplies the signature argument",
        {|type Box(s) = { type P = (a = s); module I : P..a } in
module B : { module M : Box({ type T }); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type P = (a = { type T }); module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "an entry of a recursive tuple supplies the next representation",
        {|type Mut = (a = { module Next : Mut..b }, b = { type T; module Back : [Mut..a] }) in
module B : { module M : Mut..a; let x : M.Next.T; let f : M.Next.T -> Int } = {
  module M = { module Next = { type T = Int; module Back = [] } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.Next.T but got inconsistent type String",
        ]),
      ),
      row(
        "a second seal over a recursive tuple has a new owner",
        {|type Mut = (a = { module Next : Mut..b }, b = { type T; let x : T; module Back : [Mut..a] }) in
module A : Mut..a = { module Next = { type T = Int; let x = 1; module Back = [] } } in
module B : Mut..a = A in
let v : A.Next.T = B.Next.x in v|},
        Errors([
          "B.Next.x: Expecting type A.Next.T but got inconsistent type B.Next.T",
        ]),
      ),
      row(
        "a module witnesses sharing through a sibling tuple",
        {|type Box(s) = { type P = (a = s); module I : P..a } in
type H = { type T } in
module B : Box(H) = { type P = (a = H); module I = { type T = Int } } in
let f : { type P = (a = H); module I : { type T = B.I.T } } -> Int = fun _ -> 0 in
f(B)|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the sibling of a recursive entry retains its binder",
        {|type Mut = { type A = { module Next : Mut..B }; type B = { type T; let back : [Mut..A] } } in
module B : { module M : Mut..A; let x : M.Next.T; let f : M.Next.T -> Int } = {
  module M = { module Next = { type T = Int; let back = [] } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.Next.T but got inconsistent type String",
        ]),
      ),
      row(
        "a second seal changes the owner two entries down",
        {|type Mut = {
  type A = { module M : Mut..B };
  type B = { module N : Mut..C };
  type C = { type T; let x : T; let back : [Mut..A] }
} in
module X : Mut..A = { module M = { module N = { type T = Int; let x = 1; let back = [] } } } in
module Y : Mut..A = X in
let v : X.M.N.T = Y.M.N.x in v|},
        Errors([
          "Y.M.N.x: Expecting type X.M.N.T but got inconsistent type Y.M.N.T",
        ]),
      ),
      row(
        "a name witnesses sharing two entries down",
        {|type Mut = {
  type A = { module M : Mut..B };
  type B = { module N : Mut..C };
  type C = { type T; let x : T; let back : [Mut..A] }
} in
module X : Mut..A = { module M = { module N = { type T = Int; let x = 1; let back = [] } } } in
let f : { module M : { module N : { type T = X.M.N.T; let x : X.M.N.T; let back : [Mut..A] } } } -> Int = fun _ -> 0 in
f(X)|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "both constructors of a folded sum cover it",
        {|type R = { type T; module Next : R; type U = + Nil + Cons(T, Next.U); let u : U } in
fun (m : R) -> case m.u | m.Nil => 0 | m.Cons(_, _) => 1 end|},
        Gives({
          ty: "(rec R -> { type T; module Next : R; type U = Nil + Cons((T, Next.U)); let u : U }) -> Int",
          value: "fun (m:(rec R -> { type T; module Next:R; type U = Nil + Cons(T, Next.U); let u:U })):(rec R -> { type T; module Next:R; type U = Nil + Cons(T, Next.U); let u:U }) -> case m.u | Nil => 0| Cons(_, _) => 1 end",
        }),
      ),
      row(
        "an independent field of a dependent signature through a module",
        {|type S = { module K : { type U; type R = { type W = U; type T = Int } }; module I : K.R } in
module A : S = {
  module K = { type U = Bool; type R = { type W = Bool; type T = Int } };
  module I = { type W = Bool; type T = Int }
} in
let x : A.I.T = 1 in x|},
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an independent field of a dependent signature through a signature",
        {|type S = { module K : { type U; type R = { type W = U; type T = Int } }; module I : K.R } in
let x : S..I..T = 1 in x|},
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an overridden field needs no surviving owner",
        {|fun (m : { type U }) -> ((a = 1) : ((a = m.U) ... (a = Int)))|},
        Gives({
          ty: "{ type U } -> (a=Int)",
          value: "fun (m:{ type U }):{ type U } -> ((a=1):(a=Int))",
        }),
      ),
    ],
  ),
  (
    "hiding at all",
    [
      row(
        "a changed argument supplies the representation of a sibling",
        {|type H = { type T } in
type R(a) = { module I : a; module Next : R(H) } in
let bad = fun (m : R({})) ->
  module B : { module M : R({}); let x : M.Next.I.T; let f : M.Next.I.T -> Int } = {
    module M = m;
    let x = "a";
    let f(n) = n + 1
  } in B.f(B.x)
in 0|},
        Errors([
          "\"a\": Expecting type M.Next.I.T but got inconsistent type String",
          "n: Expecting type Int but got inconsistent type M.Next.I.T",
        ]),
      ),
      row(
        "a recursive call passes the argument on through three parameters",
        {|type H = { type T } in
type R(a,b,c) = { module I : a; module Next : R(b,c,H) } in
let bad = fun (m : R({},{},{})) ->
  module B : { module M : R({},{},{}); let x : M.Next.Next.Next.I.T; let f : M.Next.Next.Next.I.T -> Int } = {
    module M = m;
    let x = "a";
    let f(n) = n + 1
  } in B.f(B.x)
in 0|},
        Errors([
          "\"a\": Expecting type M.Next.Next.Next.I.T but got inconsistent type String",
          "n: Expecting type Int but got inconsistent type M.Next.Next.Next.I.T",
        ]),
      ),
      row(
        "a new seal applies after two recursive calls",
        {|type H = { type T; let x : T } in
type R(a, b) = { module I : a; module Next : R(b, H) } in
let f = fun (a : R({}, {})) ->
  module B : R({}, {}) = a in
  let v : a.Next.Next.I.T = B.Next.Next.I.x in 0
in 0|},
        Errors([
          "B.Next.Next.I.x: Expecting type a.Next.Next.I.T but got inconsistent type B.Next.Next.I.T",
        ]),
      ),
      row(
        "a second name keeps the owner through changing parameters",
        {|type H = { type T; let x : T } in
type R(a, b) = { module I : a; module Next : R(b, H) } in
let f = fun (a : R({}, {})) ->
  module B = a in
  let v : a.Next.Next.I.T = B.Next.Next.I.x in 0
in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a sibling asks for sharing beyond the first recursive call",
        {|type H={type T;let x:T} in type R(a,b)={module I:a;module Next:R(b,H)} in let f=fun(m:R({},{})) -> module B:{module M:R({},{});let y:M.Next.Next.Next.Next.I.T}={module M=m;let y=m.Next.Next.Next.Next.I.x} in 1 in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a sibling at a changing recursive argument",
        {|type H={type T;let x:T} in type R(a,b)={module I:a;module Next:R(H,[b])} in let f=fun(m:R({},Int)) -> module B:{module M:R({},Int);let y:M.Next.Next.Next.Next.I.T}={module M=m;let y=m.Next.Next.Next.Next.I.x} in 1 in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a recursive family keeps a discarded signature argument unused",
        {|type H = { type T; let x : T } in
type R(a, b) = { module I : a; module Next : R(a, H) } in
let f = fun (a : R({type T=Int;let x:Int}, {})) ->
  module B : R({type T=Int;let x:Int}, {}) = a in
  let v : a.Next.Next.I.T = B.Next.Next.I.x in 0
in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "sharing at the first abstract member of a recursive family",
        {|type H = { type T } in
type R(a, b) = { module I : a; module Next : R(b, H) } in
let f = fun (a : R({}, {})) ->
  let g : { module I : {}; module Next : { module I : {}; module Next : { module I : { type T = a.Next.Next.I.T }; module Next : R(H, H) } } } -> Int = fun _ -> 0 in
  g(a)
in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a second use of the same family supplies a representation",
        {|type H = { type T } in
type Node(a, b) = { module I : a; module Next : b; let xs : [Node(a, b)] } in
module B : { module M : Node({}, Node(H, {})); let y : M.Next.I.T } = {
  module M = {
    module I = {};
    module Next = { module I = { type T = Int }; module Next = {}; let xs = [] };
    let xs = []
  };
  let y = 1
} in 0|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "an explicit equation inside a third use of the same family",
        {|type H = { type T; let x : T } in
type Node(a, b) = { module I : a; module Next : b; let xs : [Node(a, b)] } in
module A : Node({}, Node({}, Node(H, {}))) = {
  module I = {};
  module Next = {
    module I = {};
    module Next = { module I = { type T = Int; let x = 1 }; module Next = {}; let xs = [] };
    let xs = []
  };
  let xs = []
} in
let g : {
  module I : {};
  module Next : {
    module I : {};
    module Next : {
      module I : { type T = A.Next.Next.I.T; let x : A.Next.Next.I.T };
      module Next : {};
      let xs : [Node(H, {})]
    };
    let xs : [Node({}, Node(H, {}))]
  };
  let xs : [Node({}, Node({}, Node(H, {})))]
} -> Int = fun _ -> 0 in
g(A)|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a sibling alias denotes the signature argument",
        {|type Box(s) = { type S = s; module I : S } in
module B : { module M : Box({ type T }); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type S = { type T }; module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "a sibling type function returns the signature argument",
        {|type Box(s) = { type F(a) = a; module I : F(s) } in
module B : { module M : Box({ type T }); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type F(a)=a; module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "a submodule member denotes the signature argument",
        {|type Box(s) = { module K : { type S = s }; module I : K.S } in
module B : { module M : Box({ type T }); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { module K={type S={type T}}; module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "a sibling projects the argument through a local family",
        {|type Box(s) = { type F(a)={type S=a}; module K:F(s); module I:K.S } in type H = {type T} in module B : { module M : Box(H); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type F(a)={type S=a}; module K={type S=H}; module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "a signature projection returns the argument",
        {|type Box(s) = { type F(a)={type S=a}; module I:F(s)..S } in type H = {type T} in module B : { module M : Box(H); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type F(a)={type S=a}; module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          "\"a\": Expecting type M.I.T but got inconsistent type String",
        ]),
      ),
      row(
        "an unsealed argument remains a path through a sibling",
        {|type Box(s) = { type S = s; module I : S } in
type H = { type T } in
let f = fun (m : Box(H)) -> ({ type U = Int; let v = 1 } : { type U; let v : U }) in
module A : Box(H) = { type S = H; module I = { type T = Int } } in
let r1 = f(A) in
let r2 = f(A) in
let v : r1.U = r2.v in v|},
        Gives({
          ty: "f(A).U",
          value: "1",
        }),
      ),
      row(
        "a nested alias supplies its actual representation",
        {|type Box(s) = { type S = s; module I : S } in type H = {type T} in module B : { module M : Box(H); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { type S = H; module I = { type T = Int } };
  let x=1;
  let f(n) = n + 1
} in B.f(B.x)|},
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "an alias in a family keeps each seal distinct",
        {|type Box(s) = { type S = s; module I : S } in
type H = { type T; let x : T } in
module A : Box(H) = { type S = H; module I = { type T = Int; let x = 1 } } in
module B : Box(H) = A in
let v : A.I.T = B.I.x in v|},
        Errors([
          "B.I.x: Expecting type A.I.T but got inconsistent type B.I.T",
        ]),
      ),
      row(
        "two separately sealed arguments do not give one path",
        {|type Box(s) = { type S = s; module I : S } in
type H = { type T } in
let f = fun (m : Box(H)) -> ({ type U = Int; let v = 1 } : { type U; let v : U }) in
module A : Box(H) = { type S = H; module I = { type T = Int } } in
let r1 = f(A : Box(H)) in
let r2 = f(A : Box(H)) in
let v : r1.U = r2.v in v|},
        Errors(["r2.v: Expecting type r1.U but got inconsistent type r2.U"]),
      ),
      row(
        "a module witnesses sharing through a sibling alias",
        {|type Box(s) = { type S = s; module I : S } in
type H = { type T } in
module B : Box(H) = { type S = H; module I = { type T = Int } } in
let f : { type S = H; module I : { type T = B.I.T } } -> Int = fun _ -> 0 in
f(B)|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the sibling depends on a hidden type passed as a type argument",
        {|type Box(s) = { module I : s } in
type H = { type T } in
module B : { module M : Box(H); let x : M.I.T; let f : M.I.T -> Int } = {
  module M = { module I = { type T = Int } };
  let x = "a";
  let f(n) = n + 1
} in B.f(B.x)|},
        Errors([
          {|"a": Expecting type M.I.T but got inconsistent type String|},
        ]),
      ),
      row(
        "sealing a signature argument gives its module a fresh owner",
        {|type Box(s) = { module I : s } in
type H = { type T; let x : T } in
module A : Box(H) = { module I = { type T = Int; let x = 1 } } in
module B : Box(H) = A in
let v : A.I.T = B.I.x in v|},
        Errors([
          "B.I.x: Expecting type A.I.T but got inconsistent type B.I.T",
        ]),
      ),
      row(
        "a sharing equation on one member leaves the other abstract",
        {|module A : { type S; type T; let x : T } = { type S = Bool; type T = Int; let x = 1 } in
let f : { type S; type T = A.T; let x : T } -> Int =
  fun m -> let y : A.T = m.x in 3 in
f(A)|},
        Gives({
          ty: "Int",
          value: "3",
        }),
      ),
      row(
        "a signature argument can witness its own equation",
        {|type Box(s) = { module I : s } in
type H = { type T } in
module B : Box(H) = { module I = { type T = Int } } in
let f : { module I : { type T = B.I.T } } -> Int = fun _ -> 0 in
f(B)|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a hidden type is not its definition",
        a ++ "A.start + 1",
        Errors(["A.start: Expecting type Int but got inconsistent type A.T"]),
      ),
      row(
        "the module lacks the type",
        "module M : { type T; let x : T } = { let x = 1 } in\nM.x",
        Errors([
          "{ let x = 1 }: Module is missing members required by its signature: T",
        ]),
      ),
      row(
        "a member that does not fit the definition",
        "module M : { type T; let x : T } = { type T = Int; let x = true } in\n1",
        Errors(["true: Expecting type T but got inconsistent type Bool"]),
      ),
      row(
        "a member that the signature leaves out",
        "module M : { let x : Int } = { let x = 1; let y = 2 } in\nM.y",
        Errors(["y: Module has no member y; its members are x"]),
      ),
      /* x is called by the view of p, and p, which is x, ends with it. */
      row(
        "a thing whose type is not bound, seen by a signature where its names end",
        "module M = { type y = free; let p : { type E = Int; let q : E } = (let x : y = free in x) } in 1",
        Errors([
          "free: Type variable free is not bound",
          "free: Variable free is not bound",
        ]),
      ),
      row(
        "a hole hides nothing",
        "module M : { type T = ?; let x : T } = { type T = Int; let x = 1 } in\nM.x + 1",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
    ],
  ),
  (
    "checking nested implementations",
    [
      row(
        "a hidden family still guides implicit quantification",
        {|type S = { type F(a); let mk : a -> F(a) } in
module A : { module I : S } = { module I = { type F(a) = a; let mk(x) = x } } in A.I.mk@<Int>(5)|},
        Gives({
          ty: "A.I.F(Int)",
          value: "5",
        }),
      ),
      row(
        "labels inside a module with a hidden type",
        {|type S = { type T; let p : (a = Int, b = Bool) } in
module A : { module I : S } = { module I = { type T = Int; let p = (1, true) } } in A.I.p.a|},
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a polymorphic function at the implementation of a family",
        {|module O : { module Inner : { type T(a); let mk : a -> T(a) } } =
  { module Inner = { type T(a) = [a]; let mk = fun x -> [x] } } in
O.Inner.mk@<Int>(1)|},
        Gives({
          ty: "O.Inner.T(Int)",
          value: "[1]",
        }),
      ),
      row(
        "a constructor known only from the inner signature",
        {|module O : { module Inner : { type T; let c : + A + B } } =
  { module Inner = { type T = Int; let c = A } } in
O.Inner.c|},
        Gives({
          ty: "A + B",
          value: "A",
        }),
      ),
      row(
        "a later function uses the supplied module",
        {|type C = { type T; let v : T } in
module A : C = { type T = Int; let v = 1 } in
module O : { module Inner : C; let mk : a -> Inner.T -> (a, Inner.T) } =
  { module Inner = A; let mk = fun x -> fun t -> (x, t) } in
O.mk@<String>("hi")(O.Inner.v)|},
        Gives({
          ty: "(String, O.Inner.T)",
          value: "(\"hi\", 1)",
        }),
      ),
      row(
        "an ascribed sibling supplies its own name",
        {|type C = { type T; let v : T } in
module A : C = { type T = Int; let v = 1 } in
module O : { module Inner : C; let mk : a -> Inner.T -> (a, Inner.T) } =
  { module Inner : C = A; let mk = fun x -> fun t -> (x, t) } in
O.mk@<String>("hi")(O.Inner.v)|},
        Gives({
          ty: "(String, O.Inner.T)",
          value: "(\"hi\", 1)",
        }),
      ),
      row(
        "a constructor payload depends on a sibling",
        {|module O : { module Inner : { type T; let v : T }; let c : + A(Inner.T) + B } = { module Inner = { type T = Int; let v = 1 }; let c = A(Inner.v) } in O.c|},
        Gives({
          ty: "A(O.Inner.T) + B",
          value: "A(1)",
        }),
      ),
      row(
        "the private definition stays inside",
        {|module R:{module Z:{type T;let x:T};let g:Z.T} = {module Z={type T=Int;let x=0};let g=Z.x+1} in R.g+1|},
        Errors(["R.g: Expecting type Int but got inconsistent type R.Z.T"]),
      ),
      row(
        "an incompatible sibling is marked where written",
        {|type S = { type T; let x : T } in module O:{module I:S; let x:I.T}={module I={type T=Int; let x=1}; let x=false} in O.x|},
        Errors(["false: Expecting type I.T but got inconsistent type Bool"]),
      ),
      row(
        "the guidance reaches a grandchild",
        {|type S = { type F(a); let mk : a -> F(a) } in
module A : { module J : { module I : S } } ={module J={module I= { type F(a) = a; let mk(x) = x } } } in A.J.I.mk@<Int>(5)|},
        Gives({
          ty: "A.J.I.F(Int)",
          value: "5",
        }),
      ),
      row(
        "the sibling's own written signature makes a new owner",
        {|type C = { type T; let v : T } in
module A : C = { type T = Int; let v = 1 } in
module O : { module Inner : C; let mk : a -> Inner.T -> (a, Inner.T) } =
  { module Inner : C = A; let mk = fun x -> fun t -> (x, A.v) } in
O.mk@<String>("hi")(O.Inner.v)|},
        Errors(["A.v: Expecting type Inner.T but got inconsistent type A.T"]),
      ),
      row(
        "both branches are guided without sealing them",
        {|type S = { type F(a); let mk : a -> F(a) } in
module A : { module I : S } = { module I = if true then { type F(a) = a; let mk(x) = x } else { type F(a)=a;let mk(x)=x } } in A.I.mk@<Int>(5)|},
        Gives({
          ty: "A.I.F(Int)",
          value: "5",
        }),
      ),
      row(
        "a labeled pattern guides the right literal after reordering",
        {|type S = { type F(a); let mk : a -> F(a) } in
module A : { let i:S;let n:Int } = { let (a=i,b=n) = (b=1,a={ type F(a) = a; let mk(x) = x }) } in A.i.mk@<Int>(5)|},
        Gives({
          ty: "A.i.F(Int)",
          value: "5",
        }),
      ),
      row(
        "the outer sibling can guide a nested declaration",
        {|module O:{module I:{type T;let v:T};module J:{type U;let mk:a -> (a,I.T)}}={module I={type T=Int;let v=0};module J={type U=Bool;let mk(x)=(x,I.v)}} in O.J.mk@<String>("w")|},
        Gives({
          ty: "(String, O.I.T)",
          value: "(\"w\", 0)",
        }),
      ),
    ],
  ),
  (
    "the module's own functions",
    [
      row(
        "its own functions",
        a ++ "A.read(A.next(A.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a function of the user",
        a
        ++ "let twice = fun (x : A.T) -> A.next(A.next(x)) in\nA.read(twice(A.start))",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
    ],
  ),
  (
    "what an outsider may not do",
    [
      row(
        "a constant for a hidden type",
        a ++ "let x : A.T = 1 in\nA.read(x)",
        Errors(["1: Expecting type A.T but got inconsistent type Int"]),
      ),
      row(
        "a constructor of the hidden type",
        "module M : { type Tree; let x : Tree } = { type Tree = + Leaf + Stem(Int); let x = Leaf } in\ncase M.x | Leaf => 0 | Stem(n) => n end",
        Errors([
          "Leaf: Constructor is not defined",
          "Stem: Constructor is not defined",
        ]),
      ),
      row(
        "the type by the signature's name",
        a ++ "let x : Counter..T = A.start in\nA.read(x)",
        Errors([
          "T: The signature hides type T. Select it through a module instead",
        ]),
      ),
    ],
  ),
  (
    "two modules with one signature",
    [
      row(
        "with one definition",
        same ++ "A.read(B.start)",
        Errors(["B.start: Expecting type A.T but got inconsistent type B.T"]),
      ),
      row(
        "in a list",
        "type S = { type T; let x : T } in\nmodule A : S = { type T = Int; let x = 1 } in\nmodule O : S = { type T = Bool; let x = true } in\n[A, O]",
        Gives({
          ty: "[{ type T; let x : T }]",
          value: "[{ type T = ?; let x = 1 }, { type T = ?; let x = true }]",
        }),
      ),
    ],
  ),
  (
    "second names",
    [
      row(
        "module B = A",
        a ++ "module B = A in\nB.read(A.next(B.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a second name for a sealed sibling",
        a
        ++ "module P = { module I : Counter = A; module J = I } in P.I.read(P.J.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "two exports of one local module",
        counter
        ++ "module P = ("
        ++ local
        ++ "{ module I = M; module J = M }) in P.I.read(P.J.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "in a module",
        a ++ "module P = { module Inner = A } in\nA.read(P.Inner.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a signature hides anew",
        a ++ "module B : Counter = A in\nA.read(B.start)",
        Errors(["B.start: Expecting type A.T but got inconsistent type B.T"]),
      ),
    ],
  ),
  (
    "made in a function, an if, a list",
    [
      row(
        "an if",
        two ++ "let m = if true then A else O in\nm.read(m.next(m.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an if is neither module",
        two ++ "let m = if true then A else O in\nA.read(m.start)",
        Errors(["m.start: Expecting type A.T but got inconsistent type m.T"]),
      ),
      row(
        "two of a list",
        two ++ "case [A, O] | [m, n] => m.read(n.start) | _ => 0 end",
        Errors(["n.start: Expecting type m.T but got inconsistent type n.T"]),
      ),
      row(
        "made by a function",
        make ++ "let a = make(1) in\na.read(a.next(a.start))",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "made twice by one call",
        make ++ "let a = make(1) in\nlet b = make(1) in\na.read(b.start)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "made, and used without a name",
        make ++ "make(1).start + 1",
        Errors([
          "make(1).start: Expecting type Int but got inconsistent type make(1).T",
        ]),
      ),
    ],
  ),
  (
    "a module as an argument and as a result",
    [
      row(
        "an argument",
        a ++ "let f = fun (m : Counter) -> m.read(m.next(m.start)) in\nf(A)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an argument with another member",
        "let f = fun (m : { let x : Int }) -> m.x in\nmodule W = { let x = 1; let y = 2 } in\nf(W)",
        Errors([
          "W: Expecting type { let x:Int } but got inconsistent type { let x:Int; let y:Int }; to leave out its other members, write the signature at the module, e.g. (m : S)",
        ]),
      ),
      row(
        "a result is not the argument",
        a
        ++ "let id : Counter -> Counter = fun m -> m in\nlet a = id(A) in\nA.read(a.start)",
        Errors(["a.start: Expecting type A.T but got inconsistent type a.T"]),
      ),
      row(
        "a result of the argument's type",
        a ++ "let first = fun (m : Counter) -> m.start in\nA.read(first(A))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a set of an ordering's type",
        ordering ++ "let s = makeSet(Up) in\ns.size(s.add(Up.one, s.empty))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        ~later=
          Gives({
            ty: "Up.T",
            value: "1",
          }),
        "arguments of the argument's type",
        "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet larger = fun (o : Ord, x : o.T, y : o.T) -> if o.less(x, y) then y else x in\nlarger(Up, Up.one, Up.one)",
        Errors([
          "o.T: Type o.T is hidden and o goes out of scope here. Share the type through a type parameter, as in poly a -> { type T = a; let x : a } -> a",
        ]),
      ),
    ],
  ),
  (
    "a hidden type that leaves its scope",
    [
      row(
        "a projected recursive member discards a local type argument",
        {|type F(a) = { type T = [T] } in
fun (m : { type U }) -> ([] : F(m.U)..T)|},
        Gives({
          ty: "{ type U } -> rec T -> [T]",
          value: "fun (m:{ type U }):{ type U } -> ([]:(rec T -> [T]))",
        }),
      ),
      row(
        "a projected recursive member below a submodule",
        {|type F(a) = { module I : {type T = [T]} } in
fun (m : { type U }) -> ([] : F(m.U)..I..T)|},
        Gives({
          ty: "{ type U } -> rec T -> [T]",
          value: "fun (m:{ type U }):{ type U } -> ([]:(rec T -> [T]))",
        }),
      ),
      row(
        "an applied recursive member discards a local type argument",
        {|type F(a)={type T(b)=+ Leaf+Node(T(b),b)} in fun (m:{type U}) -> (Leaf:F(m.U)..T(Int))|},
        Gives({
          ty: "{ type U } -> (rec T -> abs b -> Leaf + Node((T(b), b)))(Int)",
          value: "fun (m:{ type U }):{ type U } -> (Leaf:(rec T -> abs b -> (Leaf + Node(T(b), b)))(Int))",
        }),
      ),
      row(
        "a recursive projection at the end of a block",
        {|type F(a)={type T=[T]} in module M:{type U}={type U=Int} in ([]: F(M.U)..T)|},
        Gives({
          ty: "rec T -> [T]",
          value: "[]",
        }),
      ),
      row(
        "a recursive member really uses the hidden argument",
        {|type F(a) = { type T = [(T,a)] } in
fun (m : { type U }) -> ([] : F(m.U)..T)|},
        Gives({
          ty: "(m : { type U }) -> rec T -> [(T, m.U)]",
          value: "fun (m:{ type U }):{ type U } -> ([]:(rec T -> [(T, ?)]))",
        }),
      ),
      row(
        "a hidden argument occurs only in the name of a list element",
        {|type Tag(a) = Int in
fun (m : { type T }) -> [(1 : Tag(m.T)), 2]|},
        Gives({
          ty: "{ type T } -> [Int]",
          value: "fun (m:{ type T }):{ type T } -> [(1:Int), 2]",
        }),
      ),
      row(
        "a hidden argument occurs only in one name at a branch join",
        {|type Tag(a) = Int in
fun (m : { type T }) -> if true then (1 : Tag(m.T)) else 2|},
        Gives({
          ty: "{ type T } -> Int",
          value: "fun (m:{ type T }):{ type T } -> if true then (1:Int) else 2",
        }),
      ),
      row(
        "a list element still needs its owner when the argument matters",
        {|type Tag(a)=[a] in fun (m:{type T}) -> [([]:Tag(m.T)),[]]|},
        Gives({
          ty: "(m : { type T }) -> [[m.T]]",
          value: "fun (m:{ type T }):{ type T } -> [([]:[?]), []:[?]]",
        }),
      ),
      row(
        "a value",
        counter ++ "let x = (" ++ local ++ "M.start) in\n1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a value and the function for it",
        counter ++ "let (s, r) = (" ++ local ++ "(M.start, M.read)) in\nr(s)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "with its module",
        counter
        ++ "module P = ("
        ++ local
        ++ "{ module I = M; let z = M.start }) in\nP.I.read(P.z)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "another name is left",
        a ++ "let x = (module B = A in B.start) in\nA.read(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        ~instead=
          Errors([
            "A.next(A.start): Type A.T is hidden and A goes out of scope here. Return it in a module together with A",
          ]),
        "the result of the program",
        a ++ "A.next(A.start)",
        Gives({
          ty: "A.T",
          value: "1",
        }),
      ),
    ],
  ),
  (
    "a module whose name has ended",
    [
      row(
        "a module in each branch, of which one says what a member is",
        "let r = (if false then (module M = { let s = 0 } in { module P = M; module Q = M }) else (module N : { let s : Int } = { let s = 1 } in { module P = N; module Q = N })) in r.P.s + r.Q.s",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a member that nothing else in its module speaks of, and a module",
        counter
        ++ "let (x, r) = (if true then (module A = { "
        ++ sealed("I")
        ++ " } in (A.I.start, A.I.read)) else ("
        ++ local
        ++ "(M.start, M.read))) in\nr(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a member beside one more, and a module",
        counter
        ++ "let (x, r) = (if true then (module A = { "
        ++ sealed("I")
        ++ "; let v = 3 } in (A.I.start, A.I.read)) else ("
        ++ local
        ++ "(M.start, M.read))) in\nr(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a member, and what a function in the same module gives of it",
        counter
        ++ "let r = { "
        ++ sealed("A")
        ++ "; let q = fun (i : Int) -> { module B = A; let w = A.start } } in\nr.q(1).B.read(r.A.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a member that is a number, and the module that it makes",
        counter
        ++ make
        ++ "let r = { let n = 1 + 1; module M = make(n) } in\nmake(r.n).read(r.M.start)",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "two names of a number",
        counter
        ++ make
        ++ "let r = { let n = 1 + 1; let k = n } in\nmake(r.k).read(make(r.n).start)",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a number, and a module one level below that it makes",
        counter
        ++ make
        ++ "let r = { let n = 1 + 1; module Q = { module M = make(n) } } in\nmake(r.n).read(r.Q.M.start)",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a number and the module that it makes, in each branch",
        counter
        ++ make
        ++ "let r = (if true then { let n = 1 + 1; module M = make(n) } else { let n = 1 + 2; module M = make(n) }) in\nmake(r.n).read(r.M.start)",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a function, and the module that its result makes",
        counter
        ++ make
        ++ "let r = { let g = (fun (i : Int) -> i + 1); module M = make(g(1)) } in\nmake(r.g(1)).read(r.M.start)",
        Gives({
          ty: "Int",
          value: "2",
        }),
      ),
      row(
        "a name that ends around a module, and in it",
        counter
        ++ two_functions(
             "let a = made in { module K = { module N = a; let v = a.start } }",
             "{ module K = (let a = made in { module N = a; let v = a.start }) }",
             "r.K.N.read(r.K.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a name that ends two modules outside, and in the inner one",
        counter
        ++ two_functions(
             "let a = made in { module J = { module K = { module N = a; let v = a.start } } }",
             "{ module J = { module K = (let a = made in { module N = a; let v = a.start }) } }",
             "r.J.K.N.read(r.J.K.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a name that ends two modules outside, and one",
        counter
        ++ two_functions(
             "let a = made in { module J = { module K = { module N = a; let v = a.start } } }",
             "{ module J = (let a = made in { module K = { module N = a; let v = a.start } }) }",
             "r.J.K.N.read(r.J.K.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a name that ends around a module, and two members of it",
        counter
        ++ two_functions(
             "let a = made in { module Z = a; module B = a; let v = a.start }",
             "{ module Z = made; module B = Z; let v = Z.start }",
             "r.Z.read(r.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a thing that is a member of the module and of the one around it",
        counter
        ++ two_functions(
             "let a = made in { module J = { module P = a; let v = a.start }; module Z = a }",
             "{ module J = { module P = made; let v = P.start }; module Z = J.P }",
             "r.J.P.read(r.J.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a call for a member of the module, and a member around it that is this call",
        counter
        ++ "module F : Counter -> Counter = fun m -> ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) in\n"
        ++ two_functions(
             "let a = made in let b = F(a) in { module J = { module P = a; let v = F(a).start }; module Z = F(a) }",
             "{ module J = { module P = made; let v = F(P).start }; module Z = F(J.P) }",
             "r.Z.read(r.J.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the member of the module is a view, and only the one around it is taken",
        counter
        ++ "module F : Counter -> Counter = fun m -> ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) in\n"
        ++ two_functions(
             "let a = made in { module J = { module P : { let next : Int -> Int } = { let next(n) = n }; module Q : { type T = a.T; let start : T } = a; let v = F(a).start }; module Z = a }",
             "let a = made in { module J = { module Q : { type T = a.T; let start : T } = a; module P : { let next : Int -> Int } = { let next(n) = n }; let v = F(a).start }; module Z = a }",
             "F(r.Z).read(r.J.v)",
           ),
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a call for a member, whose result has that member, too",
        counter
        ++ "let r = (fun (u : Int) -> (let a = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) in module G = fun (x : Counter) -> { module K = a; module V = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) } in { module H = G; module Z = G(a); let v = a.start; let w = G(a).V.start }))(1) in\nr.Z.K.read(r.v) + r.Z.V.read(r.w)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "two such calls, each with the member of the other",
        counter
        ++ "let r = (fun (u : Int) -> (let a = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) in module G = fun (x : Counter) -> { module K = a; module V = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) } in let b = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) in module G2 = fun (x : Counter) -> { module K = b; module V = ({ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n } : Counter) } in { module H = G; module H2 = G2; module Z = G(b); module Y = G2(a); let v = a.start; let w = G2(a).V.start }))(1) in\nr.Z.K.read(r.v) + r.Y.V.read(r.w)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "two members of another module that are one thing",
        counter
        ++ "let r = { "
        ++ sealed("A")
        ++ "; let q = fun (i : Int) -> A } in\nlet s = { module C = r.A; module D = r.q(2) } in\ns.D.read(s.C.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a member and an element of a list beside it",
        counter
        ++ "let r = { module Q = { "
        ++ sealed("A")
        ++ "; let v = A.start }; let l = [Q] } in\ncase r.l | [y] => r.Q.A.read(y.v) | _ => 1 end",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a value and the function for it, from each branch",
        counter
        ++ "let (x, r) = (if true then ("
        ++ local
        ++ "(M.start, M.read)) else ("
        ++ other
        ++ "(N.start, N.read))) in\nr(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a module and its value, from each branch",
        counter
        ++ "let r = (if false then ("
        ++ local
        ++ "(M, M.start)) else ("
        ++ other
        ++ "(N, N.start))) in\ncase r | (m, x) => m.read(x) end",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "each of three branches",
        counter
        ++ "let (x, r) = (case 3 | 1 => ("
        ++ local
        ++ "(M.start, M.read)) | 2 => ("
        ++ other
        ++ "(N.start, N.read)) | _ => ("
        ++ local
        ++ "(M.next(M.start), M.read)) end) in\nr(x)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a branch that is not written yet",
        counter
        ++ "let (x, r) = (case 1 | 1 => ("
        ++ local
        ++ "(M.start, M.read)) | 2 => ? | _ => ("
        ++ other
        ++ "(N.start, N.read)) end) in\nr(x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a value of one module and the function of another, in one branch",
        counter
        ++ "let (x, r) = (if true then ("
        ++ local
        ++ "(M.start, M.read)) else ("
        ++ local
        ++ other
        ++ "(M.start, N.read))) in\nr(x)",
        Errors(["x: Expecting type N~.T but got inconsistent type M~.T"]),
      ),
      row(
        "two names for one module, in each branch",
        counter
        ++ "let r = (if false then ("
        ++ local
        ++ "{ module P = M; module Q = M }) else ("
        ++ other
        ++ "{ module P = N; module Q = N })) in\nr.P.read(r.Q.start)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "two names for one module, in one branch only",
        counter
        ++ "let r = (if false then ("
        ++ local
        ++ "{ module P = M; module Q = M }) else ("
        ++ local
        ++ other
        ++ "{ module P = N; module Q = M })) in\nr.P.read(r.Q.start)",
        Errors([
          "r.Q.start: Expecting type r.P.T but got inconsistent type r.Q.T",
        ]),
      ),
      row(
        "a module in scope in one branch, one that ends in the other",
        a
        ++ "let (x, r) = (if true then (A.start, A.read) else ("
        ++ other
        ++ "(N.start, N.read))) in\nr(x)",
        Errors([
          "if true then (A.start, A.read) else (module N:Counter = { type T = Bool; let start = true; let next(b) = ! b; let read(b) = if b then 1 else 0 } in (N.start, N.read)): (static error)",
        ]),
      ),
      row(
        "a member of a thing without a name",
        counter
        ++ "({ type T = Int; let start = 5; let next(n) = n + 1; let read(n) = n } : Counter).start",
        Gives({
          ty: "it.T",
          value: "5",
        }),
      ),
      row(
        "a value that is no number",
        counter ++ "let x = (" ++ local ++ "M.start) in\nx + 1",
        Errors(["x: Expecting type Int but got inconsistent type M~.T"]),
      ),
      row(
        "a call with a member of a module whose name has ended",
        counter
        ++ "module F : Int -> Counter = fun n -> { type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } in\nF((module M : { type T; let n : Int } = { type T = Int; let n = 1 } in M.n)).start && true",
        Errors([
          "F((module M:{ type T; let n:Int } = { type T = Int; let n = 1 } in M.n)).start: Expecting type Bool but got inconsistent type F(M~.n).T",
        ]),
      ),
      row(
        "a function's result",
        counter ++ "fun (n : Int) -> (" ++ local ++ "M.start)",
        Errors([
          "M.start: Type M.T is hidden and M goes out of scope here. Return it in a module together with M",
        ]),
      ),
      row(
        "a function's result, in a tuple with the module",
        counter ++ "fun (n : Int) -> (" ++ local ++ "(M, M.start))",
        Errors([
          "(M, M.start): Type M.T is hidden and M goes out of scope here. Return it in a module together with M",
        ]),
      ),
      row(
        "a function's result, in a module with the module",
        counter
        ++ "let f = fun (n : Int) -> ("
        ++ local
        ++ "{ module I = M; let x = M.start }) in\nf(1).I.read(f(1).x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "an element of a list",
        counter ++ "[(" ++ local ++ "M.start)]",
        Errors([
          "M.start: Type M.T is hidden and M goes out of scope here. Return it in a module together with M",
        ]),
      ),
      row(
        "an element of a list, with its module",
        counter
        ++ "case [("
        ++ local
        ++ "{ module I = M; let x = M.start })] | r :: _ => r.I.read(r.x) | _ => 9 end",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
    ],
  ),
  (
    "inside other types",
    [
      row(
        "a tuple with labels",
        a ++ "let t : (c=Int, n=Int) = (c=A.start, n=1) in\nt.c",
        Errors(["A.start: Expecting type Int but got inconsistent type A.T"]),
      ),
      row(
        "a list",
        a
        ++ "case [A.start, A.next(A.start)] | _ :: x :: _ => A.read(x) | _ => 9 end",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a hidden type binds its name in the rest of the signature",
        {|let id : a -> a = fun x -> x in
let f : a -> a =
  let _ : { type a(b); let x : a(Int) } = { type a(b) = Int; let x = 1 } in
  id in
f@<Int>(42)|},
        Gives({
          ty: "Int",
          value: "42",
        }),
      ),
      row(
        "the definition of a hidden type must take the promised arguments",
        {|type S = { type T(a); let x : T(Int) } in
module M : S = { type T = Int; let x = 1 } in M.x|},
        Errors([
          "Int: Type member T has kind Type but its signature requires Type -> Type",
        ]),
      ),
      row(
        "a hidden type required to stand on its own",
        {|module M : { type T; let x : T } = { type T(a) = a; let x = 1 } in M.x|},
        Errors([
          "a: Type member T has kind Type -> Type but its signature requires Type",
        ]),
      ),
      row(
        "a hidden type with a parameter",
        stack
        ++ "let s : Stack.T(Bool) = Stack.push@<Int>(3, Stack.empty@<Int>) in\n1",
        Errors([
          "Stack.push @< Int > (3, Stack.empty @< Int >): Expecting type Stack.T(Bool) but got inconsistent type Stack.T(Int)",
        ]),
      ),
    ],
  ),
  (
    "one type shown and one hidden",
    [
      row(
        "the shown one",
        bag ++ "Bag.sum(Bag.add(3, Bag.empty)) + 1",
        Gives({
          ty: "Int",
          value: "4",
        }),
      ),
      row(
        "the hidden one",
        bag ++ "3 :: Bag.empty",
        Errors([
          "Bag.empty: Expecting type [Int] but got inconsistent type Bag.T",
        ]),
      ),
    ],
  ),
  (
    "printing, equality, ?",
    [
      row(
        "a module",
        "module A : { type T; let start : T } = { type T = Int; let start = 0 } in\nA",
        Gives({
          ty: "{ type T; let start : T }",
          value: "{ type T = ?; let start = 0 }",
        }),
      ),
      row(
        "the application of a hidden type in another definition",
        "type S={type T(a);type V=T(Bool)} in module A:S={type T(a)=[a];type V=[Bool]} in A",
        Gives({
          ty: "{ type T(a); type V = T(Bool) }",
          value: "{ type T = ?; type V = T(Bool) }",
        }),
      ),
      row(
        "a question mark leaves the definition visible",
        "type S={type T=?;type V=[T]} in module A:S={type T=Int;type V=[Int]} in A",
        Gives({
          ty: "{ type T = ?; type V = [T] }",
          value: "{ type T = Int; type V = [Int] }",
        }),
      ),
      row(
        ~instead=
          Gives({
            ty: "Bool",
            value: "false",
          }),
        "equality",
        set
        ++ "Set.add(1, Set.add(2, Set.empty)) == Set.add(2, Set.add(1, Set.empty))",
        Errors([
          "Set.add(1, Set.add(2, Set.empty)) == Set.add(2, Set.add(1, Set.empty)): The module hides type Set.T. Use a comparison function it provides",
        ]),
      ),
      row(
        "an applied hidden type",
        "module A : { type T(a); let x : T(Int) } = { type T(a) = a; let x = 1 } in A.x != A.x",
        Errors([
          "A.x != A.x: The module hides type A.T(Int). Use a comparison function it provides",
        ]),
      ),
      row(
        "an implicitly quantified type variable",
        "let eq : (a, a) -> Bool = fun (x, y) -> x == y in eq@<Int>(1, 0)",
        Gives({
          ty: "Bool",
          value: "false",
        }),
      ),
      row(
        "only a local parameter of a type equation",
        "let ok = typfun a -> let m = { type T(a) = a -> Bool } in m == m in ok@<Int>",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "a parameter bound inside the equation",
        "let ok = typfun a -> let m = { type T = poly a -> a -> Bool } in m == m in ok@<Int>",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "a signature in a manifest type has no representation to compare",
        "module M = { type S = { type T; let x : T }; let n = 1 } in M == M",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "the local binder through a signature abbreviation",
        "type S = {type T; let x : Int} in module M = {type U = S; let k = 1} in M != M",
        Gives({
          ty: "Bool",
          value: "false",
        }),
      ),
      row(
        "a polymorphic comparison can inspect a hidden value",
        a
        ++ "let different = typfun t -> fun (x:t,y:t) -> x != y in different@<A.T>(A.start,A.next(A.start))",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "comparison through mem at unknown",
        a ++ "mem([A.start],A.start)",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "the implementation provides equality",
        "module M : {type T; let x:T; let eq:(T,T)->Bool} = {type T=Int; let x=1; let eq(a,b)=a==b} in M.eq(M.x,M.x)",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "an explicit comparison at ?",
        a ++ "(A.start : ?) == (A.start : ?)",
        Gives({
          ty: "Bool",
          value: "true",
        }),
      ),
      row(
        "through ?",
        a ++ "(A.start : ?) + 1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
    ],
  ),
  (
    "sharing a type between views",
    [
      row(
        "views hiding the same member independently",
        db
        ++ "module Read : { type T; let get : T -> Int } = Db in module Write : { type T; let put : Int -> T } = Db in Read.get(Write.put(3))",
        Errors([
          "Write.put(3): Expecting type Read.T but got inconsistent type Write.T",
        ]),
      ),
      row(
        "sets made with different orders after the maker leaves",
        "type Order = { let before : (Int,Int) -> Bool } in type Set = { type T; let empty : T; let add : (Int,T) -> T } in let (up, down) = (let make = fun (o : Order) -> ({type T = [Int]; let empty = []; let add(x,s) = if o.before(x,0) then x :: s else s} : Set) in (make({let before(x,y) = x < y}), make({let before(x,y) = y < x}))) in up.add(1,down.empty)",
        Errors([
          "down.empty: Expecting type up.T but got inconsistent type down.T",
        ]),
      ),
      row(
        "read what the other view wrote",
        views ++ "Read.get(Write.put(3))",
        Gives({
          ty: "Int",
          value: "3",
        }),
      ),
      row(
        "a stepper takes and returns the reader's hidden type",
        a
        ++ "type Reader(t) = { let read : t -> Int } in type Stepper(t) = { let next : t -> t } in "
        ++ "module Read : Reader(A.T) = A in module Step : Stepper(A.T) = A in Read.read(Step.next(A.start))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "the parameter is still hidden",
        views ++ "Read.get(3)",
        Errors(["3: Expecting type Db.T but got inconsistent type Int"]),
      ),
      row(
        "read and write with a manifest member",
        db
        ++ "module Read : { type T = Db.T; let get : T -> Int } = Db in module Write : { type T = Db.T; let put : Int -> T } = Db in Read.get(Write.put(4))",
        Gives({
          ty: "Int",
          value: "4",
        }),
      ),
    ],
  ),
  (
    "parameters one after the other",
    [
      row(
        "the module that comes out has the first",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : Int) -> { module X = m; let y = m.start } in let r = mk(A)(1) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a functor in a library, with two parameters",
        {|type Ord = { type T; let one : T; let lt : (T, T) -> Bool } in
type Mon = { type T; let zero : T; let plus : (T, T) -> T; let read : T -> Int } in
module Table(K : Ord)(V : Mon) = {
  module Key = K; module Val = V;
  type M = [(K.T, V.T)];
  let empty : M = [];
  let add : (K.T, V.T, M) -> M = fun (k, v, m) -> (k, v) :: m;
  let sum : M -> V.T = fun m -> case m | [] => V.zero | (_, v) :: rest => V.plus(v, sum(rest)) end
} in
module K : Ord = { type T = Int; let one = 1; let lt(x, y) = x < y } in
module V : Mon = { type T = Int; let zero = 0; let plus(x, y) = x + y; let read(n) = n } in
module R = Table(K)(V) in
R.Val.read(R.sum(R.add(R.Key.one, R.Val.zero, R.empty)))|},
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "another member that is the first, below the arrow",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : Int) -> { module X = m; module Y = m } in let r = mk(A)(1) in r.X.read(r.Y.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the first by the nearest signature, not by one outside of the function",
        two
        ++ "let mk = fun (m : Counter) -> { module P = m; let f = fun (n : Int) -> { module X = m; let y = m.start } } in let q = mk(A).f(1) in q.X.read(q.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a signature outside of the function, where none inside has it",
        two
        ++ "let mk = fun (m : Counter) -> { module P = m; let f = fun (n : Int) -> { let y = m.start } } in let r = mk(A) in r.P.read(r.f(1).y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a type function between",
        two
        ++ "let mk = fun (m : Counter) -> typfun a -> fun (z : a) -> { module X = m; let y = (m.start, z) } in let r = mk(A)@<Bool>(true) in let (s, _) = r.y in r.X.read(s)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a let between",
        two
        ++ "let mk = fun (m : Counter) -> let g = fun (n : Int) -> { module X = m; let y = m.start } in g in let r = mk(A)(1) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "an if below the second",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : Int) -> if n < 1 then { module X = m; let y = m.start } else { module X = m; let y = m.start } in let r = mk(A)(1) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "in a tuple",
        two
        ++ "let mk = fun (m : Counter) -> ({ module X = m; let y = m.start }, 1) in let (r, _) = mk(A) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "in a labeled tuple",
        two
        ++ "let mk = fun (m : Counter) -> (a={ module X = m; let y = m.start }, b=1) in let (a=r, b=_) = mk(A) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "in a list",
        two
        ++ "let mk = fun (m : Counter) -> [{ module X = m; let y = m.start }] in case mk(A) | r :: _ => r.X.read(r.y) | [] => 1 end",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a functor in the module of a functor",
        two
        ++ "module Outer(M : Counter) = { module Inner(N : Counter) = { module M = M; module N = N; let y : M.T = M.start } } in let r = Outer(A).Inner(O) in r.M.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a module hidden inside of the function",
        two
        ++ "let mk = fun (k : Int) -> module L : Counter = { type T = Int; let start = k; let next(n) = n; let read(n) = n } in fun (n : Int) -> { module X = L; let y = L.start } in let r = mk(3)(1) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "3",
        }),
      ),
      row(
        "the signature of the result, written after it",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : Int) -> { module X = m; let y = m.start } in let k : Counter -> Int -> { module X : Counter; let y : X.T } = mk in let r = k(A)(1) in r.X.read(r.y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "not the member that is the other parameter",
        two
        ++ "let mk = fun (m : Counter) -> fun (k : Counter) -> { module X = m; module Z = k; let y = m.start } in let r = mk(A)(O) in r.Z.read(r.y)",
        Errors(["r.y: Expecting type r.Z.T but got inconsistent type r.X.T"]),
      ),
      row(
        "a module that shows none of what it is",
        two
        ++ "let mk = fun (n : Int) -> (module L : Counter = { type T = Int; let start = n; let next(k) = k; let read(k) = k } in module M = { module I = L } in { module B = (M : {}); let v = M.I.start }) in mk(1).v + 1",
        Errors([
          "{ module B = (M:{}); let v = M.I.start }: Type L.T is hidden and L goes out of scope here. Return it in a module together with L",
        ]),
      ),
      row(
        "the same at the end of a module",
        two
        ++ "module W = { module Q = (module L : Counter = { type T = Int; let start = 1; let next(k) = k; let read(k) = k } in module M = { module I = L } in { module B = (M : {}); let v = M.I.start }) } in W.Q.v + 1",
        Errors(["W.Q.v: Expecting type Int but got inconsistent type L~.T"]),
      ),
      row(
        "in a tuple that is a member, at the end of the module",
        two
        ++ "module W = { let p = ((module L : Counter = { type T = Int; let start = 1; let next(k) = k; let read(k) = k } in { module I = L; let v = L.start }), 1) } in (W.p : Bool)",
        Errors([
          "W.p: Expecting type Bool but got inconsistent type ({ module I:Counter; let v:I.T }, Int)",
        ]),
      ),
      row(
        "no member is the first",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : Int) -> { let y = m.start } in 1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "the type of the second, which stands in no signature",
        two
        ++ "let mk = fun (m : Counter) -> fun (n : m.T) -> { module X = m; let y = n } in 1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an entry beside the module, as no type in a tuple can name another entry",
        two ++ "let mk = fun (m : Counter) -> ({ module X = m }, m.start) in 1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
    ],
  ),
  (
    "an entry with a label",
    [
      row(
        "a parameter",
        two
        ++ "let g = fun (p : (a=Counter, b=Counter)) -> p.a.read(p.a.start) in g(a=A, b=O)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "an `if` around the tuple",
        two
        ++ "let g = fun (c : Bool, p : (a=Counter, b=Counter)) -> (if c then p else p).a.read(p.a.start) in g(true, (a=A, b=O))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "an `if` of two tuples, under one name",
        two
        ++ "let p = (if true then (a=(A : Counter), b=O) else (a=(O : Counter), b=A)) in p.a.read(p.a.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the type by a name",
        two
        ++ "type Env = (m=Counter, n=Int) in let e : Env = (m=A, n=1) in e.m.read(e.m.start) + e.n",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an entry with a name of its own",
        two
        ++ "let g = fun (p : (a=Counter, b=Counter)) -> let m = p.a in m.read(p.a.start) + p.a.read(m.start) in g(a=A, b=O)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a pattern",
        two
        ++ "let g = fun (p : (a=Counter, b=Counter)) -> let (a=m, b=n) = p in m.read(p.a.start) + p.b.read(n.start) in g(a=A, b=O)",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "an element of a list",
        two
        ++ "let l : [(m=Counter, n=Int)] = [(m=A, n=0)] in case l | e :: _ => e.m.read(e.m.start) | [] => 1 end",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a tuple in a tuple",
        two
        ++ "let g = fun (p : (a=(b=Counter, n=Int), c=Int)) -> p.a.b.read(p.a.b.start) in g(a=(b=A, n=1), c=1)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a tuple in a module",
        two
        ++ "module N = { let p = (a=(A : Counter), b=1) } in N.p.a.read(N.p.a.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a module in the entry",
        two
        ++ "let g = fun (p : (a={ module M : Counter }, b=Int)) -> p.a.M.read(p.a.M.start) in g(a={ module M = A }, b=1)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a known module in the entry is that one",
        two
        ++ "let p = (a={ module M = A; let y = M.start }, b=1) in A.read(p.a.y) + p.a.M.read(A.start)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a longer tuple",
        two
        ++ "let g = fun (p : (a=Counter, b=Int)) -> let q = (p ... (b=true)) in q.a.read(q.a.start) in g(a=A, b=1)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the name of the tuple ends",
        two
        ++ "let r = (let p = (a=(A : Counter), b=1) in (m=p.a, x=p.a.start)) in r.m.read(r.x)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "not the other entry",
        two
        ++ "let g = fun (p : (a=Counter, b=Counter)) -> p.a.read(p.b.start) in 1",
        Errors([
          "p.b.start: Expecting type p.a.T but got inconsistent type p.b.T",
        ]),
      ),
      row(
        "not the entry of a tuple that it may not be",
        two
        ++ "let g = fun (c : Bool, p : (a=Counter), q : (a=Counter)) -> (if c then p else q).a.read(p.a.start) in 1",
        Errors([
          "p.a.start: Expecting type it~.T but got inconsistent type p.a.T",
        ]),
      ),
      row(
        "written on the spot it has no path",
        two ++ "(a=(A : Counter), b=1).a.read((a=(A : Counter), b=1).a.start)",
        Errors([
          "(a=(A:Counter), b=1).a.start: Expecting type it~.T but got inconsistent type it~.T",
        ]),
      ),
      row(
        "by its position it has none",
        two
        ++ "let g = fun (p : (Counter, Counter)) -> let (m, _) = p in let (n, _) = p in m.read(n.start) in 1",
        Errors(["n.start: Expecting type m.T but got inconsistent type n.T"]),
      ),
    ],
  ),
  (
    "to tell two answers apart",
    [
      row(
        "a value of one call and the function of another",
        counter
        ++ "let f = fun (n : Int) -> (module M : Counter = { type T = Int; let start = n; let next(k) = k + 1; let read(k) = k } in (M.start, M.read)) in\nlet (s, _) = f(1) in\nlet (_, r) = f(2) in\nr(s)",
        Errors([
          "(M.start, M.read): Type M.T is hidden and M goes out of scope here. Return it in a module together with M",
        ]),
      ),
      row(
        "a result of another argument's type",
        two ++ "let first = fun (m : Counter) -> m.start in\nA.read(first(O))",
        Errors([
          "first(O): Expecting type A.T but got inconsistent type O.T",
        ]),
      ),
      row(
        "a set of an ordering's type, a wrong element",
        ordering ++ "let s = makeSet(Up) in\ns.size(s.add(true, s.empty))",
        Errors(["true: Expecting type Up.T but got inconsistent type Bool"]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "2",
          }),
        "made twice by calls that say the same, of no name or constant",
        make
        ++ "let a = make(1 + 1) in\nlet b = make(1 + 1) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        "made by two calls",
        make ++ "let a = make(1) in\nlet b = make(2) in\na.read(b.start)",
        Errors(["b.start: Expecting type a.T but got inconsistent type b.T"]),
      ),
      row(
        ~instead=
          Gives({
            ty: "Int",
            value: "7",
          }),
        "one module by one signature, twice",
        ids
        ++ "module UserId : Id = Plain in\nmodule OrderId : Id = Plain in\nOrderId.show(UserId.of_int(7))",
        Errors([
          "UserId.of_int(7): Expecting type OrderId.T but got inconsistent type UserId.T",
        ]),
      ),
      row(
        "a literal argument leaves out its extra member",
        "let f = fun (m : { let x : Int }) -> m.x in\nf({ let x = 1; let y = 2 })",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a value of unknown type at a hidden type",
        a ++ "let h : ? = true in\nlet x : A.T = h in\n1",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a failed cast names the submodule's type",
        "type S={type T;let x:T} in type R={module B:S;type V=B.T;let f:V -> Int} in module M:R={module B={type T=Int;let x=1};type V=Int;let f(n)=n} in M.f((true:?))",
        Gives({
          ty: "Int",
          value: "true:B.T",
        }),
      ),
      row(
        "a value of unknown type, given to the module",
        a ++ "let h : ? = true in\nA.read(h)",
        Gives({
          ty: "Int",
          value: "true:T",
        }),
      ),
      row(
        "equality of a hidden type that is a function's",
        "module M : { type T; let x : T } = { type T = Int -> Int; let x = fun n -> n } in\nM.x == M.x",
        Errors([
          "M.x == M.x: The module hides type M.T. Use a comparison function it provides",
        ]),
      ),
      row(
        "in a tuple with its module",
        counter ++ "let (m, s) = (" ++ local ++ "(M, M.start)) in\nm.read(s)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        ~later=
          Errors([
            "true: Expecting type Up.T but got inconsistent type Bool",
          ]),
        "arguments of the argument's type, a wrong one",
        "type Ord = { type T; let less : (T, T) -> Bool; let one : T } in\nmodule Up : Ord = { type T = Int; let less(x, y) = x < y; let one = 1 } in\nlet larger = fun (o : Ord, x : o.T, y : o.T) -> if o.less(x, y) then y else x in\nlarger(Up, Up.one, true)",
        Errors([
          "o.T: Type o.T is hidden and o goes out of scope here. Share the type through a type parameter, as in poly a -> { type T = a; let x : a } -> a",
        ]),
      ),
    ],
  ),
  (
    "a result at the argument",
    [
      row(
        "named with a different parameter",
        a ++ "let f : (p:Counter) -> p.T = fun m -> m.start in A.read(f(A))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a cast through the unknown type",
        a
        ++ "let f : (p:Counter) -> p.T = ((fun (m:Counter) -> m.start) : ?) in A.read(f(A))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a hole in the result of one branch",
        a
        ++ "let f=if true then (fun (m:Counter) -> (m.start,1)) else (fun (q:Counter) -> ((q.start : ?),2)) in let (x,n)=f(A) in A.read(x)+n",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a hole in each branch of a dependent arrow",
        a
        ++ "let f=if true then (fun (m:Counter) -> (m.start,(1 : ?))) else (fun (q:Counter) -> ((q.start : ?),2)) in let (x,n)=f(A) in A.read(x)+n",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "two dependent components each with a hole in one branch",
        a
        ++ "let f=if true then (fun (m:Counter) -> (m.start,(m.start : ?))) else (fun (q:Counter) -> ((q.start : ?),q.start)) in let (x,y)=f(A) in A.read(x)+A.read(y)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a result that needs no path",
        two
        ++ "let f : (m:Counter) -> Int = fun m -> m.read(m.start) in f(if true then A else O)",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "a pathless argument at a partial result annotation",
        two
        ++ "let f=fun (m:Counter) -> (m.start,1) in let (_,n)=(f(if true then A else O) : (?, Int)) in n",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a pathless argument where the result needs its path",
        two ++ "let f=fun (m:Counter) -> m.start in f(if true then A else O)",
        Errors([
          "f(if true then A else O): The result type needs this argument’s path. Give the argument a name with let first, or annotate the result with ? where it depends on the argument",
        ]),
      ),
    ],
  ),
  (
    "paths from a tuple argument",
    [
      row(
        "a labeled projection",
        two
        ++ "let f=fun (p:(a=Counter,b=Counter)) -> p.a.start in A.read(f(a=A,b=O))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "projection in the other order",
        two
        ++ "let f=fun (p:(a=Counter,b=Counter)) -> p.a.start in O.read(f(b=A,a=O))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "the entry supplied now",
        two
        ++ "let f=fun (p:(a=Counter,b=Counter)) -> p.a.start in let g=f(a=A,b=_) in A.read(g(b=O))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
      row(
        "the entry supplied later",
        two
        ++ "let f=fun (p:(a=Counter,b=Counter)) -> p.b.start in let g=f(a=A,b=_) in O.read(g(b=O))",
        Gives({
          ty: "Int",
          value: "1",
        }),
      ),
      row(
        "a tuple of paths and a name for the tuple",
        two
        ++ "let f=fun (p:(a=Counter,b=Counter)) -> p.a.start in let p=(a=A,b=O) in A.read(f(p))",
        Gives({
          ty: "Int",
          value: "0",
        }),
      ),
    ],
  ),
];

let show =
  fun
  | Gives({ ty, value }) => [ty, value]
  | Errors(errors) => errors;

let given = (program: string): gives => {
  let exp = read(program);
  switch (outcome_of(~around_a_hole=false, exp)) {
  | Unread(errors)
  | Errors(errors) => Errors(errors)
  | Runs(value)
  | Runs_around_a_hole(value) =>
    Gives({
      ty:
        Test_Statics_Prelude.(synthesized_type(statics(exp), exp))
        |> Option.value_map(~default="no type", ~f=Typ.pretty_print)
        |> on_one_line,
      value,
    })
  };
};

/* What the stepper shows with the settings a user starts with, which leave out
   casts and the steps that only cast. */
let shown_steps = (program: string): list(string) => {
  let settings = CoreSettings.on;
  let show = exp =>
    Haz3lcore.ExpToSegment.exp_to_segment(
      ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
      ~settings=
        Haz3lcore.ExpToSegment.Settings.of_core(~inline=true, settings),
      exp,
    )
    |> Haz3lcore.Printer.of_segment(~holes="?")
    |> on_one_line;
  let rec go = (fuel, exp) =>
    switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
    | AvailableSteps([]) => [show(exp)]
    | AutoStep(_)
    | AvailableSteps(_) when fuel == 0 =>
      Alcotest.fail("Stepping did not finish: " ++ program)
    | AutoStep(step)
    | AvailableSteps([step, ..._]) =>
      let hidden =
        Transition.should_hide_step_kind(
          ~settings=settings.evaluation,
          EvaluatorStep.get_step_kind(step),
        );
      let rest =
        EvaluatorStep.take_step(step)
        |> Option.value_map(~default=[], ~f=go(fuel - 1));
      hidden ? rest : [show(exp), ...rest];
    };
  go(100, Test_Evaluator_Prelude.elaborate(read(program)));
};

/* The stepper takes the same steps where a type is hidden as where the signature
   gives it: a module that is given its signature shows `type T = ?` then. */
let steps_where_hidden =
  Alcotest.test_case(
    "the steps where a type is hidden",
    `Quick,
    () => {
      let program = a ++ "A.read(A.next(A.start))";
      let with_t = (t, s) =>
        String.substr_replace_all(s, ~pattern="type T;", ~with_=t);
      let without_definitions =
        String.substr_replace_all(
          ~pattern="type T = Int;",
          ~with_="type T = ?;",
        );
      Alcotest.(check(list(string)))(
        program,
        shown_steps(with_t("type T = Int;", program))
        |> List.map(~f=without_definitions),
        shown_steps(program) |> List.map(~f=without_definitions),
      );
    },
  );

/* A body that is open twice hides two modules, not one: the binder of each copy
   has an id of its own, by which the statics tells what it hides. */
let copies_are_two =
  Alcotest.test_case(
    "two copies of one body, both open",
    `Quick,
    () => {
      let settings = CoreSettings.on;
      let rec is_open = (e: Exp.t) =>
        switch (e.term) {
        | Let(_) => true
        | Parens(e)
        | Asc(e, _) => is_open(e)
        | _ => false
        };
      let is_call = step =>
        switch (EvaluatorStep.get_step_kind(step)) {
        | FunAp(_)
        | BinOp(_) => true
        | _ => false
        };
      /* Calls and their arguments first, so that neither body is done before
         both are open. */
      let rec both_open = (fuel, exp: Exp.t): Exp.t => {
        let steps =
          switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
          | AutoStep(step) => [step]
          | AvailableSteps(steps) =>
            let (calls, others) = List.partition_tf(steps, ~f=is_call);
            calls @ others;
          };
        switch (exp.term, steps) {
        | (Tuple([Unlabeled(a), Unlabeled(b)]), _)
            when is_open(a) && is_open(b) => exp
        | (_, [step, ..._]) when fuel > 0 =>
          EvaluatorStep.take_step(step)
          |> Option.value_exn
          |> both_open(fuel - 1)
        | (_, _) => Alcotest.fail("The two bodies did not open")
        };
      };
      let pair =
        counter
        ++ "let f = fun (n : Int) -> ("
        ++ local
        ++ "{ module I = M; let x = M.start }) in (f(1 + 1), f(1 + 1))"
        |> read
        |> Test_Evaluator_Prelude.elaborate
        |> both_open(20);
      let errors = use =>
        switch (read("let (r, s) = 0 in " ++ use)) {
        | { term: Let(p, _, body), _ } as program =>
          let (infos, _) =
            Statics.mk(
              settings,
              Builtins.ctx_init(Some(Int)),
              {
                ...program,
                term: Let(p, pair, body),
              },
            );
          List.length(Test_Statics_Prelude.errors(infos));
        | _ => Alcotest.fail("Not a let")
        };
      let check = (use, expected) =>
        Alcotest.(check(int))(use, expected, errors(use));
      check("r.I.read(r.x)", 0);
      check("s.I.read(s.x)", 0);
      check("r.I.read(s.x)", 1);
      check("s.I.read(r.x)", 1);
    },
  );

/* A step can make a second name of a module whose binder and uses stay the same
   objects: `let n = (if true then A else B) in …` steps to `let n = A in …`. */
let becomes_a_second_name = {
  let rec take_step = (e: Exp.t): Exp.t => {
    let with_ = (term: Exp.term): Exp.t => {
      ...e,
      term,
    };
    switch (e.term) {
    | If(_, taken, _) => taken
    | Let(p, def, body) => with_(Let(p, take_step(def), take_step(body)))
    | Fun(p, body, typ, name) => with_(Fun(p, take_step(body), typ, name))
    | TyAlias(p, typ, body) => with_(TyAlias(p, typ, take_step(body)))
    | ModuleExp(m, def, body) => with_(ModuleExp(m, def, take_step(body)))
    | Parens(e) => with_(Parens(take_step(e)))
    /* No other form is on the way to it in these programs. */
    | _ => e
    };
  };
  let errors = e =>
    Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(e));
  let the_path =
    Alcotest.test_case(
      "the first name of one path, before a step and after it",
      `Quick,
      () => {
        let program =
          read(two ++ "let n = (if true then A else O) in (n.start : n.T)");
        /* Where the body is checked, and what is called [x] there. */
        let at_the_body = e => {
          let infos = Test_Statics_Prelude.statics(e);
          Id.Map.to_alist(infos)
          |> List.find_map(~f=((_, info: Info.t)) =>
               switch (info) {
               | InfoExp({ user_term: { term: Asc(_), _ }, ctx, _ }) =>
                 Option.map(Ctx.lookup_var(ctx, "n"), ~f=_ => ctx)
               | _ => None
               }
             )
          |> Option.value_exn(~message="No body");
        };
        let named = (ctx, x) =>
          Typ.temp(Var(Option.value_exn(Ctx.lookup_var(ctx, x)).Ctx.name));
        let before = at_the_body(program);
        let after = at_the_body(take_step(program));
        let path = named(before, "n");
        let is_called = (ctx, x) =>
          Alcotest.(check(bool))(
            x,
            true,
            Typ.equal(Typ.canonical_path(ctx, path), named(ctx, x)),
          );
        is_called(before, "n");
        is_called(after, "A");
        is_called(before, "n");
      },
    );
  /* What `n.start` is has a name outside only as a member of the result. */
  let what_a_function_gives =
    Alcotest.test_case(
      "a type that a function gives, whose owner is a second name since a step",
      `Quick,
      () => {
        let program =
          two
          ++ "fun (m : Counter) -> (let n = (if true then m else A) in { module I = m; let v = (n.start : n.T) })"
          |> read;
        Alcotest.(check(int))(
          "before the step",
          1,
          List.length(errors(program)),
        );
        Alcotest.(check(list(string)))(
          "after it",
          [],
          errors(take_step(program)),
        );
      },
    );
  [the_path, what_a_function_gives];
};

let cases =
  List.concat_map(programs, ~f=((group, rows)) =>
    List.map(rows, ~f=({ name, program, gives, later, instead }) =>
      Alcotest.test_case(
        group ++ ": " ++ name,
        `Quick,
        () => {
          let or_else = (what, gives) =>
            Option.value_map(gives, ~default="", ~f=gives =>
              Printf.sprintf(
                "\n(%s: %s)",
                what,
                String.concat(~sep="; ", show(gives)),
              )
            );
          Alcotest.(check(list(string)))(
            program
            ++ or_else("with functions that depend on modules", later)
            ++ or_else("the other answer", instead),
            show(gives),
            show(given(program)),
          );
        },
      )
    )
  )
  @ [steps_where_hidden, copies_are_two]
  @ becomes_a_second_name
  @ [
    Alcotest.test_case(
      "a hidden type checks both occurrences of a repeated parameter",
      `Quick,
      () =>
      List.iter(
        ["T(a, a)", "(T(a, a))"],
        ~f=head => {
          let program =
            "type S = { type " ++ head ++ "; let x : T(Int, Bool) } in 0";
          let errors =
            Haz3lcore.ErrorPrint.all(
              Test_Statics_Prelude.statics(read(program)),
            );
          Alcotest.(check(list(string)))(
            program,
            ["Duplicate type variable a", "Duplicate type variable a"],
            List.map(errors, ~f=e => snd(split_error(e))),
          );
        },
      )
    ),
    Alcotest.test_case(
      "an escaping value still runs",
      `Quick,
      () => {
        let program =
          counter ++ "let (s, r) = (" ++ local ++ "(M.start, M.read)) in r(s)";
        Alcotest.(check(string))(program, "0", value_of(read(program)));
      },
    ),
  ];
let tests = ("Statics.HiddenTypesDesign", cases);

/* Use the module design generator's bindings, second names and ways of
   checking a value. Generate the interface and its two implementations
   together so changing a representation cannot invalidate a
   body. Clients use neither unknown types nor polymorphic comparison.
   The observation is an Int even when the private value is a Bool. */
let draw = {
  open QCheck.Gen;
  let+ names = gen_second_names
  and+ seed = int_range(0, 9)
  and+ count = int_range(0, 3)
  and+ boxed = bool;
  (names, seed, count, boxed);
};
let client = {
  open QCheck.Gen;
  let+ base = draw
  and+ wrap = option(Programs.gen_box)
  and+ projection = option(pair(bool, bool));
  (base, wrap, projection);
};

let program =
    (
      ~shown=false,
      ~alias=true,
      ~other=false,
      ~misuse=false,
      ((names: second_names, seed, count, boxed), wrap, projection),
    ) => {
  let base = other ? "Bool" : "Int";
  let typ = boxed ? "[" ++ base ++ "]" : base;
  let initial = other ? "true" : Int.to_string(seed);
  let initial = boxed ? "[" ++ initial ++ "]" : initial;
  let signature =
    "{ type T"
    ++ (shown ? " = " ++ typ : "")
    ++ "; let x : T; let next : T -> T; let read : T -> Int }";
  let body =
    "{ type T = "
    ++ typ
    ++ "; let x = "
    ++ initial
    ++ "; let next(t) = t; let read(t) = "
    ++ (
      boxed
        ? "case t | [] => 0 | _ :: _ => 1 end"
        : other ? "if t then 1 else 0" : "t"
    )
    ++ " }";
  let (pre, view, body, suffix) =
    switch (wrap) {
    | None => ("", signature, body, "")
    | Some(path) =>
      let (pre, view, impl, suffix) =
        Programs.box(~argument="H", ~body, path);
      ("type H=" ++ signature ++ " in " ++ pre, view, impl, suffix);
    };
  pre
  ++ with_names(
       names,
       view,
       body,
       (a, b) => {
         let name = a ++ suffix;
         let path = (alias ? b : a) ++ suffix;
         let rec apply = (i, x) =>
           i == 0 ? x : name ++ ".next(" ++ apply(i - 1, x) ++ ")";
         let value = path ++ ".x";
         misuse
           ? value ++ " + 1"
           /* The last place in used_at takes a fresh module parameter. Its
              private type is different. Use the original module directly here. */
           : {
             let typed =
               names.place == 4
                 ? value
                 : List.nth_exn(
                     used_at(~signature, ~ty="T", ~x="x"),
                     names.place,
                     ~at=name,
                     ~value=path,
                   );
             let result = name ++ ".read(" ++ apply(count, typed) ++ ")";
             switch (projection) {
             | None => result
             | Some((nested, family)) =>
               Programs.projected(~nested, ~family, result)
             };
           };
       },
     );
};

let laws = {
  let law = (name, holds) =>
    QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      name,
      QCheck.make(client, ~print=d => program(d)),
      holds,
    );
  let accepted = source =>
    switch (given(source)) {
    | Gives({ ty, value }) => (ty, value)
    | Errors(errors) =>
      QCheck.Test.fail_report(
        source ++ "\n" ++ String.concat(~sep="\n", errors),
      )
    };
  law("Changing a private representation preserves outside errors", d => {
    let errors = other =>
      switch (given(program(~other, ~misuse=true, d))) {
      | Errors(es) => es
      | Gives(_) => []
      };
    let a = errors(false);
    let b = errors(true);
    !List.is_empty(a)
    && List.equal(String.equal, a, b)
    || QCheck.Test.fail_report(
         String.concat(~sep="\n", ["Int", ...a] @ ["Bool", ...b]),
       );
  })
  @ law("Every use of a module without holes has a known type", d => {
      let source = program(d);
      let m = Test_Statics_Prelude.statics(read(source));
      let errors = Haz3lcore.ErrorPrint.all(m);
      if (!List.is_empty(errors)) {
        QCheck.Test.fail_report(String.concat(~sep="\n", errors));
      };
      Id.Map.for_all(
        m,
        ~f=
          fun
          | Info.InfoExp({
              user_term: { term: Var(_) | Constructor(_) | Dot(_), _ },
              syn_ty,
              elab_syn_ty,
              _,
            }) =>
            !Typ.has_unknown(syn_ty) && !Typ.has_unknown(elab_syn_ty)
          | _ => true,
      );
    })
  @ law("Showing a hidden definition preserves the result", d => {
      let (_, hidden) = accepted(program(d));
      let (_, shown) = accepted(program(~shown=true, d));
      String.equal(hidden, shown)
      || QCheck.Test.fail_report(hidden ++ " / " ++ shown);
    })
  @ law("Replacing a module alias preserves the type and value", d => {
      let (t, v) = accepted(program(d));
      let (t2, v2) = accepted(program(~alias=false, d));
      String.equal(t, t2)
      && String.equal(v, v2)
      || QCheck.Test.fail_report(String.concat(~sep=" / ", [t, v, t2, v2]));
    });
};

/* A declaration promises its arity even when no later item uses the
   type. A value before its definition is checked once the definition
   becomes available. Vary the ordering as for other module programs. */
let shape_laws = {
  open QCheck.Gen;
  let law = (name, draw, holds) =>
    QuickAndSlow.law(
      ~quick=6,
      ~count=100,
      name,
      QCheck.make(draw, ~print=Fn.id),
      holds,
    );
  let head = n => List.nth_exn(["T", "T(a)", "T(a, b)"], n);
  let arity = {
    let+ arity = int_range(0, 2)
    and+ delta = int_range(1, 2)
    and+ bound = bool;
    let body = "{ type " ++ head((arity + delta) mod 3) ++ " = Int }";
    (bound ? "module N = " ++ body ++ " in " : "")
    ++ "module M : { type "
    ++ head(arity)
    ++ " } = "
    ++ (bound ? "N" : body)
    ++ " in 0";
  };
  let wrong_value = {
    let+ order = gen_order
    and+ t = bool;
    let items = [
      "type T = " ++ (t ? "Int" : "Bool"),
      "let x = " ++ (t ? "true" : "1"),
    ];
    let items = List.hd_exn(order) mod 2 == 0 ? items : List.rev(items);
    "module M : { type T; let x : T } = { "
    ++ String.concat(~sep="; ", items)
    ++ " } in 0";
  };
  let rejected = program =>
    List.length(
      Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(read(program))),
    )
    == 1;
  law(
    "A hidden type requires the declared number of parameters",
    arity,
    rejected,
  )
  @ law(
      "A hidden member is checked in either declaration order",
      wrong_value,
      rejected,
    );
};

/* A result may name a labeled entry or a curried argument. */
let same_for_each_way = {
  let ways = [
    "fun (p : (a=Counter,b=Int)) -> let m=p.a in let n=p.b in ",
    "fun (m : Counter) -> fun (n : Int) -> ",
    "fun (n : Int) -> fun (m : Counter) -> ",
    "fun (m : Counter) -> let g = fun (n : Int) -> BODY in g",
  ];
  let errors = (body, way) => {
    let functor_ =
      String.is_substring(way, ~substring="BODY")
        ? String.substr_replace_all(way, ~pattern="BODY", ~with_=body)
        : way ++ body;
    read(counter ++ "let mk = " ++ functor_ ++ " in 1")
    |> Test_Statics_Prelude.statics
    |> Haz3lcore.ErrorPrint.all;
  };
  let body = {
    open QCheck.Gen;
    let items = [
      ("module X = m", `Exports),
      ("module Y = m", `Exports),
      ("module N = { module Z = m; let w = m.start }", `Exports),
      ("let y = m.start", `Needs),
      ("let f = fun (t : m.T) -> m.read(t) + n", `Needs),
      ("let g = fun (k : Int) -> { module V = m; let v = m.start }", `Closed),
      ("let l = [m.start]", `Needs),
    ];
    let+ items = list_size(int_range(1, 4), oneof_list(items))
    and+ around =
      oneof_list(["BODY", "(BODY, 1)", "(a=BODY, b=n)", "[BODY]"]);
    let has = tag =>
      List.exists(items, ~f=((_, kind)) => Poly.equal(tag, kind));
    let fields =
      List.dedup_and_sort(List.map(items, ~f=fst), ~compare=String.compare);
    let program =
      String.substr_replace_all(
        around,
        ~pattern="BODY",
        ~with_="{ " ++ String.concat(~sep="; ", List.rev(fields)) ++ " }",
      );
    (program, has(`Needs) && !has(`Exports));
  };
  /* In either order, every result here is expressible at a named argument. */
  let named = body =>
    List.iter(ways, ~f=way =>
      switch (errors(body, way)) {
      | [] => ()
      | errs =>
        QCheck.Test.fail_report(
          way ++ body ++ "\n" ++ String.concat(~sep="\n", errs),
        )
      }
    );
  /* The positional pair has no projection. The original rule for exporting
     a parameter as a member still applies to that pair. */
  let positional = (body, needs_path) => {
    let way = "fun (m : Counter, n : Int) -> ";
    switch (errors(body, way)) {
    | [] when !needs_path => ()
    | [e]
        when
          needs_path
          && String.is_substring(e, ~substring="m goes out of scope") =>
      ()
    | errs =>
      QCheck.Test.fail_report(
        way ++ body ++ "\n" ++ String.concat(~sep="\n", errs),
      )
    };
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "results at a labeled pair, curried arguments and a positional pair",
    QCheck.make(body, ~print=fst),
    ((program, needs_path)) => {
      named(program);
      positional(program, needs_path);
      true;
    },
  );
};

let law_tests = (
  "Statics.HiddenTypeLaws",
  laws @ shape_laws @ same_for_each_way,
);
