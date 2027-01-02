/* After label inference, replacing an expression or type by a hole adds
   no error to a correct program. A filling that triggers label inference
   changes the program, so write the inferred labels before erasing. */

open Language;
module Laws = Test_ModuleEquality;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

let read = Test_ModuleDesign.read;
let errors = e => Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(e));

let s0 = "type S = { type T; let x : T; let read : T -> Int } in ";
let a0 =
  s0
  ++ "module A : S = { type T = Int; let x = 1; let read(n) = n } in let reads = fun (m : S) -> m.read(m.x) in ";
let f0 =
  a0
  ++ "module F : S -> S = fun m -> ({ type T = Int; let x = 2; let read(n) = n } : S) in ";
let mk0 =
  a0
  ++ "let mk = typfun t -> fun (m : S) -> ({ type T = Int; let x = 2; let read(n) = n } : S) in ";
let m0 = "module M : S = { type T = Int; let x = 1; let read(n) = n } in ";
let g0 = "module G : Int -> S = fun n -> { type T = Int; let x = n; let read(k) = k + n } in ";
let mk1 =
  a0
  ++ "let mk : Int -> S -> S = fun n -> fun m -> { type T = Int; let x = n; let read(k) = k } in ";
let n0 = "module N : S = { type T = Bool; let x = true; let read(b) = 1 } in ";

type row = {
  name: string,
  pre: string,
  /* With a □ for the part. */
  body: string,
  part: string,
};
let row = (name, pre, body, part) => {
  name,
  pre,
  body,
  part,
};
/* An uppercase name that nothing defines is an error where `?` is expected, too, as
   modules have uppercase names (the page on holes, the law). */
let undefined = [
  ("let x : ? = Aa in x", "Aa"),
  ("type T = ? in (Aa : T)", "Aa"),
  ("let f : ? -> Int = fun x -> 1 in f(Aa)", "Aa"),
  ("let x : (Int, ?) = (1, Aa) in x", "Aa"),
];
/* By a name for `?`. */
let by_a_name = [
  row(
    "the result of a recursive function with a type parameter",
    "",
    "type R = □ in let f : poly a -> R = typfun b -> fun x -> f@<b>(x) in 1",
    "(Int -> Int)",
  ),
  row(
    "a recursive function whose type gives itself",
    "",
    "type F = poly a -> (a -> F) in type R = □ in let f : R = typfun a -> fun (x : a) -> f in 1",
    "F",
  ),
  row(
    "what the operators are read at",
    "",
    "type R = □ in use R in 1",
    "Int",
  ),
];
let arguments = "type Arg={let n:Int} in module A={let n=1} in fun (f:Arg -> {type T;let x:T}) -> ";
let rows = [
  row(
    "a label of a named tuple of modules",
    arguments,
    "let p=(□=A,b=A) in let _:f(A).T=f(p.a).x in 0",
    "a",
  ),
  row(
    "a label in the type of a function's result",
    "",
    "let id=fun (z:(□=Int,b=Int)) -> z in let n:Int=id(a=1,b=2).a in n",
    "a",
  ),
  row(
    "the tuple selected from in a type",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f((□).a).T=f(p).x in 0",
    "a=p,b=q",
  ),
  row(
    "the tuple below the view selected from in a type",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f(((□):(a=Int,b=Int)).a).T=f(p).x in 0",
    "a=p,b=q",
  ),
  row(
    "an entry of a tuple argument in a member of one branch",
    "",
    "fun (f:? -> {type T;let x:T},p:Int,q:Int) -> let r=if true then {module R=f(p,q)} else {module R=f(p,□)} in let _:r.R.T=f(p,q).x in 0",
    "q",
  ),
  row(
    "an entry of a tuple argument in one branch",
    "",
    "fun (f:? -> {type T;let x:T},p:Int,q:Int) -> let r=if true then f(p,q) else f(p,□) in let _:r.T=f(p,q).x in 0",
    "q",
  ),
  row(
    "a label in the view of a selected tuple",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f(p).T=f(((a=p,b=q):(□=Int,b=Int)).a).x in 0",
    "a",
  ),
  row(
    "a label in the view of a named tuple",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let r=((a=p,b=q):(□=Int,b=Int)) in let _:f(p).T=f(r.a).x in let _:f(r.a).T=f(p).x in 0",
    "a",
  ),
  row(
    "the inner view of a selected tuple in a type",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f((((a=p,b=q):□):(a=Int,b=Int)).a).T=f(p).x in 0",
    "(a=Int,b=Int)",
  ),
  row(
    "the inner view of a selected tuple in an expression",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f(p).T=f((((a=p,b=q):□):(a=Int,b=Int)).a).x in 0",
    "(a=Int,b=Int)",
  ),
  row(
    "the view of a selected tuple in a type",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f(((a=p,b=q):□).a).T=f(p).x in 0",
    "(a=Int,b=Int)",
  ),
  row(
    "the view of a selected tuple in an expression",
    "",
    "fun (f:Int -> {type T;let x:T},p:Int,q:Int) -> let _:f(p).T=f(((a=p,b=q):□).a).x in 0",
    "(a=Int,b=Int)",
  ),
  row(
    "the type of a pair of units",
    "",
    "fun (f:? -> {type T;let x:T},p:□) -> let _:f(p).T=f((),()).x in 0",
    "((),())",
  ),
  row(
    "the type of a pair of units on the right",
    "",
    "fun (f:? -> {type T;let x:T},p:□) -> let _:f((),()).T=f(p).x in 0",
    "((),())",
  ),
  row(
    "the label and type of a projected field",
    "",
    "type P=(□,b=Int) in fun (p:P,f:P -> {type T;let x:T}) -> let _:f(p).T=f(a=p.a,b=p.b).x in 0",
    "a=Int",
  ),
  row(
    "the argument of a call, in a type",
    f0,
    "let g : F(□).T -> Int = F(A).read in g(F(A).x)",
    "A",
  ),
  row("the argument of a call, of a value", f0, "F(A).read(F(□).x)", "A"),
  row(
    "the argument of a call, by a name",
    f0,
    "module N = □ in F(A).read(F(N).x)",
    "A",
  ),
  row(
    "a type argument, in a type",
    mk0,
    "let g : mk@<□>(A).T -> Int = mk@<Int>(A).read in g(mk@<Int>(A).x)",
    "Int",
  ),
  row(
    "a type argument, of a value",
    mk0,
    "mk@<Int>(A).read(mk@<□>(A).x)",
    "Int",
  ),
  row(
    "a branch that is a hole, and two entries for one module",
    s0,
    "case (if true then ("
    ++ m0
    ++ "(M, M.x)) else □) | (m, x) => m.read(x) end",
    "(" ++ n0 ++ "(N, N.x))",
  ),
  row(
    "a branch that is a hole, and two members that are one module",
    s0,
    "let r = (if true then ("
    ++ m0
    ++ "{ module P = M; module Q = M }) else □) in r.P.read(r.Q.x)",
    "(" ++ n0 ++ "{ module P = N; module Q = N })",
  ),
  row(
    "an entry of a branch",
    s0,
    "let (x, read) = (if true then ("
    ++ m0
    ++ "(M.x, M.read)) else ("
    ++ n0
    ++ "(□, N.read))) in read(x)",
    "N.x",
  ),
  row(
    "a member of a hole, as an argument",
    s0
    ++ "module G : Int -> S = fun n -> ({ type T = Int; let x = n; let read(k) = k } : S) in let r = { let n = 1 + 1; module M = G(n) } in ",
    "G(□.n).read(r.M.x)",
    "r",
  ),
  row(
    "a signature in what a function gives, whose module ends there",
    f0,
    "let f : S -> { module I : □; let v : I.T } = fun m -> (module M = F(m) in { module I = M; let v = M.x }) in f(A).I",
    "S",
  ),
  row(
    "what a function takes, written, that is made by a call",
    mk1,
    "let g : □ -> S = mk(1) in mk(1)(A).read(g(A).x)",
    "S",
  ),
  row(
    "an argument before the last, in a type",
    mk1,
    "let h : mk(□)(A).T -> Int = mk(1)(A).read in h(mk(1)(A).x)",
    "1",
  ),
  row(
    "two holes side by side, in one type and in a value",
    mk1,
    "let h : mk(□)(A).T -> Int = mk(□)(A).read in h(mk(□)(A).x)",
    "1",
  ),
  row("two holes side by side, as arguments", f0, "F(□).read(F(□).x)", "A"),
  row(
    "two holes side by side, as type arguments",
    mk0,
    "mk@<□>(A).read(mk@<□>(A).x)",
    "Int",
  ),
  row(
    "the type of a module, by a name, whose constructor is a pattern",
    "",
    "type R = □ in fun (m : R) -> case ? | m.Aa => 1 | _ => 2 end",
    "{ type T = Aa + Bb }",
  ),
  row(
    "the type of what ends in a function",
    f0,
    "let f : S -> { module I : S; let v : □ } = fun m -> (module M = F(m) in { module I = M; let v = M.x }) in f(A).I",
    "I.T",
  ),
  row(
    "the member that shows a type of a parameter",
    s0,
    "fun (m : S) -> { module M = □; let v = m.x }",
    "m",
  ),
  row(
    "the member that shows a type of a module from inside",
    s0,
    "fun (n : Int) -> (" ++ m0 ++ "{ module I = □; let v = M.x })",
    "M",
  ),
  row(
    "a module that is taken for what it is, not for its type",
    a0,
    "module B : { type T = A.T; let x : T; let read : T -> Int } = □ in reads(B)",
    "A",
  ),
  row(
    "what the type of such a module says",
    a0,
    "module B : { type T = □; let x : T; let read : T -> Int } = A in reads(B)",
    "A.T",
  ),
  row(
    "the signature of a member that a type goes through",
    "type K = { type S = { type T = Int } } in ",
    "type B = { module I : □ } in let y : B..I..T = 1 in y",
    "K..S",
  ),
  row("a module itself", a0, "module B = □ in A.read(B.x)", "A"),
  row(
    "the signature of a module",
    a0,
    "module B : □ = A in B.read(B.x)",
    "S",
  ),
  row(
    "a type by a call",
    f0,
    "let g : □ -> Int = F(A).read in g(F(A).x)",
    "F(A).T",
  ),
];

let test_row = ({ name, pre, body, part }) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let with_ = part =>
        pre ++ String.substr_replace_all(body, ~pattern="□", ~with_=part);
      let adds_none = part =>
        Alcotest.(check(list(string)))(
          with_(part),
          [],
          errors(read(with_(part))),
        );
      adds_none(part);
      adds_none("?");
    },
  );

/* What there is `?`, and what is not: only what speaks of a hidden type of a thing that
   depends on a hole. So an error of anything else stays. */
let o0 =
  a0
  ++ "type O = { type T; let w : T; let n : Int; let r : T -> Int } in module H : S -> O = fun m -> { type T = Int; let w = 1; let n = 2; let r(k) = k } in ";
let made = (name, items) =>
  fmt(
    "(module %s : { %s } = { type T = Int; let n = 1; let i = 0 } in %s.n)",
    name,
    items,
    name,
  );
let one_thing_or_two = (first, second) =>
  s0
  ++ g0
  ++ "let c = true in if c then G(if c then "
  ++ made("X", first)
  ++ " else "
  ++ made("Y", second)
  ++ ").x else ("
  ++ m0
  ++ "M.x)";
/* A module that a branch or a function hides. */
let hides = (x, items) =>
  fmt(
    "(%s%s)",
    String.substr_replace_first(
      m0,
      ~pattern="module M",
      ~with_="module " ++ x,
    ),
    items,
  );
/* What a function gives that a branch hides, or that is unfinished, or a hole. */
let by_a_call = (g, items, other) =>
  fmt(
    "let %s = fun (n : Int) -> if n == 0 then %s else %s in ",
    g,
    hides("X", items),
    other,
  );
let of_one = "{ module M = X; let v = X.x }";
/* A number of A beside what two branches give, neither of them A. */
let read_by_a = (one, other) =>
  fmt(
    "%slet a = if true then %s else %s in A.read(a.P.x)",
    a0
    ++ "module G : S -> S = fun m -> { type T = Bool; let x = true; let read(b) = 1 } in ",
    one,
    other,
  );
let hides_n = body => "(" ++ n0 ++ body ++ ")";
let submodule = "(module K : { module P : S } = { module P = { type T = Bool; let x = true; let read(b) = 1 } } in K)";
let no_a =
  Test_HiddenTypesDesign.Errors([
    "a.P.x: Expecting type A.T but got inconsistent type a.P.T",
  ]);
let says =
  Test_HiddenTypesDesign.[
    /* No hole says that they can be one with A. */
    row(
      "a hidden module beside a submodule of another",
      read_by_a(hides_n("{ module P = N }"), submodule),
      no_a,
    ),
    row(
      "a submodule beside a hidden module",
      read_by_a(submodule, hides_n("{ module P = N }")),
      no_a,
    ),
    row(
      "a call at a hidden module beside a submodule of another",
      read_by_a(hides_n("{ module P = G(N) }"), submodule),
      no_a,
    ),
    /* What a function gives at other arguments than its own. */
    row(
      "a function that calls itself at another type",
      "let f = typfun a -> fun (x : a, n : Int) -> if n < 1 then x else f@<Bool>(true, n - 1) in f@<Int>(1, 1) + 1",
      Errors([
        "f @< Bool > (true, n - 1): Expecting type a but got inconsistent type Bool",
      ]),
    ),
    row(
      "a function that calls itself at its own type",
      "let f = typfun a -> fun (x : a, n : Int) -> if n < 1 then x else f@<a>(x, n - 1) in f@<Int>(1, 1) + 1",
      Gives({
        ty: "Int",
        value: "2",
      }),
    ),
    row(
      "a function that calls itself at another module",
      a0
      ++ n0
      ++ "let f = fun (m : S) -> fun (n : Int) -> if n < 1 then m.x else f(N)(n - 1) in A.read(f(A)(1))",
      Errors([
        "fun (n:Int) -> if n < 1 then m.x else f(N)(n - 1): Type m.T is hidden and m goes out of scope here. Share the type through a type parameter, as in poly a -> { type T = a; let x : a } -> a",
      ]),
    ),
    row(
      "a list beside an empty one",
      s0
      ++ "case (if true then "
      ++ hides("X", "[X.x]")
      ++ " else []) | [v] => v + 1 | _ => 0 end",
      Errors(["v: Expecting type Int but got inconsistent type X~.T"]),
    ),
    row(
      "a list of one module beside an empty one, with another module",
      s0
      ++ "case (if true then "
      ++ hides("X", hides("Y", "(X, [Y.x])"))
      ++ " else "
      ++ hides("X", "(X, [])")
      ++ ") | (m, [v]) => m.read(v) | _ => 0 end",
      Errors(["v: Expecting type m.T but got inconsistent type Y~.T"]),
    ),
    row(
      "a list of the module that is beside it, and an empty one",
      s0
      ++ "case (if true then "
      ++ hides("X", "(X, [X.x])")
      ++ " else "
      ++ hides("Y", "(Y, [])")
      ++ ") | (m, [v]) => m.read(v) | _ => 0 end",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
    row(
      "a constructor beside one without an argument",
      s0
      ++ "type O(a) = + None + Some(a) in case (if true then "
      ++ hides("X", "Some@<X.T>(X.x)")
      ++ " else None) | Some(v) => v + 1 | None => 0 end",
      Errors(["v: Expecting type Int but got inconsistent type X~.T"]),
    ),
    row(
      "a function beside one whose parameter has no type",
      s0
      ++ "(if true then "
      ++ hides("X", "fun (u : X.T) -> X.read(u)")
      ++ " else (fun u -> 1))(3)",
      Errors(["3: Expecting type X~.T but got inconsistent type Int"]),
    ),
    row(
      "entries of two branches, each of one of them",
      s0
      ++ "let (x, read) = if true then "
      ++ hides("X", "(X.x, ?)")
      ++ " else "
      ++ hides("Y", "(?, Y.read)")
      ++ " in read(x)",
      Gives({
        ty: "Int",
        value: "?(1):Int",
      }),
    ),
    row(
      "a module of a recursive function without a type, used as a number",
      s0 ++ by_a_call("g", of_one, "g(n - 1)") ++ "g(1).v + 1",
      Errors(["g(1).v: Expecting type Int but got inconsistent type ? .T"]),
    ),
    row(
      "modules of two recursive functions without a type",
      s0
      ++ by_a_call("g", of_one, "g(n - 1)")
      ++ by_a_call("h", of_one, "h(n - 1)")
      ++ "g(1).M.read(h(1).v)",
      /* Which modules these are is not known, but that they are hidden. */
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
    row(
      "a module of a recursive function without a type",
      s0 ++ by_a_call("g", of_one, "g(n - 1)") ++ "g(1).M.read(g(1).v)",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
    /* What the call has for v is not known, so v can be of any hidden module. */
    row(
      "a value of a hidden module beside another, of a recursive function",
      s0
      ++ m0
      ++ by_a_call("f", "{ module N = M; let v = X.x }", "f(n - 1)")
      ++ "f(1).N.read(f(1).v)",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
    row(
      "such a value as a number",
      s0
      ++ m0
      ++ by_a_call("f", "{ module N = M; let v = X.x }", "f(n - 1)")
      ++ "f(1).v + 1",
      Errors(["f(1).v: Expecting type Int but got inconsistent type ? .T"]),
    ),
    /* The first look at f has no error that is kept. */
    row(
      "a value of a module that goes out of scope, of a recursive function",
      s0
      ++ m0
      ++ by_a_call(
           "f",
           "{ module N = M; let v = X.x }",
           hides("Y", "{ module N = f(n - 1).N; let v = Y.x }"),
         )
      ++ "f(1).v + 1",
      Errors([
        "f(1).v: Expecting type Int but got inconsistent type ? .T",
        "if n == 0 then (module X:S = { type T = Int; let x = 1; let read(n) = n } in { module N = M; let v = X.x }) else (module Y:S = { type T = Int; let x = 1; let read(n) = n } in { module N = f(n - 1).N; let v = Y.x }): Type Y.T is hidden and Y goes out of scope here. Return it in a module together with Y",
      ]),
    ),
    /* The hole can be Y. */
    row(
      "a hole beside a call of the function itself, in a branch of a branch",
      s0
      ++ "let f = fun (n : Int) -> if n == 0 then "
      ++ hides("X", "{ module M = X; let v = ? }")
      ++ " else (if n == 1 then f(n - 1) else "
      ++ hides("Y", "{ module M = ?; let v = Y.x }")
      ++ ") in f(2).M.read(f(2).v)",
      Gives({
        ty: "Int",
        value: "(?:{ type T; let x:T; let read:T -> Int }).read(1)",
      }),
    ),
    row(
      "a module by two names, of a recursive function without a type",
      s0
      ++ by_a_call(
           "g",
           "{ module M = X; module N = X; let v = X.x }",
           "g(n - 1)",
         )
      ++ "g(1).v + 1",
      Errors(["g(1).v: Expecting type Int but got inconsistent type ? .T"]),
    ),
    /* Which module v is of depends on the hole. */
    row(
      "a module by two names in one branch, and a hole",
      s0
      ++ by_a_call("f", "{ module M = X; module N = X; let v = X.x }", "?")
      ++ "f(0).v",
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    /* With a v of a third module, none shows it. */
    row(
      "a module in one branch, and a hole, where `?` is expected",
      a0
      ++ "let f : Int -> { module M : S; let v : ? } = if true then (fun (n : Int) -> if n == 0 then "
      ++ hides("X", of_one)
      ++ " else ?) else (fun (n : Int) -> { module M = A; let v = 3 }) in f(0).v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a module in one branch, and a hole",
      s0 ++ by_a_call("f", of_one, "?") ++ "f(0).v",
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    /* A choice among members (the page on holes, §4). */
    row(
      "a member that is a hole could be the parameter",
      a0 ++ "let f = fun (m : S) -> { module M = ?; let v = m.x } in f(A).v",
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole, before the one that is the module",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = ?; module Q = M; let v = M.x }))(1).v",
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole, after the one that is the module",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = M; module Q = ?; let v = M.x }))(1).v",
      Gives({
        ty: "it.P.T",
        value: "1",
      }),
    ),
    row(
      "a number that is a hole is no module",
      a0
      ++ "let f = fun (m : S) -> { let a = (? : Int); module M = m; let v = m.x } in f(A).v",
      Gives({
        ty: "f(A).M.T",
        value: "1",
      }),
    ),
    row(
      "a hole of the module could be any member",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ ?; module Q = M; let v = M.x }))(1).v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole in the nearest signature",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = M; module K = { module L = ?; let v = M.x } }))(1).K.v",
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole in a signature further out",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module L = ?; module K = { module P = M; let v = M.x } }))(1).K.v",
      Gives({
        ty: "it.K.P.T",
        value: "1",
      }),
    ),
    row(
      "two members that are one module in one branch, where another has a hole",
      a0
      ++ "let r = (if true then { module P = A; module Q = A } else { module P = ?; module Q = A }) in (r.P.x, r.Q.x, A.read(r.Q.x), A.read(r.P.x))",
      Gives({
        ty: "((?), A.T, Int, Int)",
        value: "(1, 1, 1, 1)",
      }),
    ),
    /* Branches (the page, §6). What one of them hides is not `?` beside a `?` of
       another. */
    row(
      "a number that one branch does not know",
      s0
      ++ g0
      ++ "(G(if true then 1 else ?).x, G(1).read(G(if true then 1 else ?).x))",
      Gives({
        ty: "((?), Int)",
        value: "(1, 2)",
      }),
    ),
    row(
      "a hole in a branch of a branch",
      s0
      ++ "let c = true in (if c then (if c then ("
      ++ m0
      ++ "(M.x, M.read)) else ("
      ++ n0
      ++ "(?, N.read))) else (module K : S = { type T = Int; let x = 1; let read(n) = n } in (K.x, K.read)))",
      /* As it is with N.x in the hole. */
      Gives({
        ty: "(K.T, (K.T) -> Int)",
        value: "(1, fun n:T:Int -> n:Int)",
      }),
    ),
    row(
      "two modules that are not joined to the one beside them",
      one_thing_or_two(
        "type T; let n : Int; let i : Int",
        "type T; let n : Int; let i : Int",
      ),
      Errors([
        "if c then G(if c then (module X:{ type T; let n:Int; let i:Int } = { type T = Int; let n = 1; let i = 0 } in X.n) else (module Y:{ type T; let n:Int; let i:Int } = { type T = Int; let n = 1; let i = 0 } in Y.n)).x else (module M:S = { type T = Int; let x = 1; let read(n) = n } in M.x): Expecting branches to have consistent types but got types: G(Y~.n).T, M~.T",
      ]),
    ),
    row(
      "two modules that are joined only by a hole, and one beside them",
      one_thing_or_two(
        "type T; let n : Int; let i : Int",
        "type T; let n : Int; ?",
      ),
      /* With `let j : Bool` in the hole, G is given a number that has no name, and what
         it gives is joined to M. So it is not known which module this is of. */
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    row(
      "two modules that are joined only by two holes, and one beside them",
      one_thing_or_two("type T; let n : Int; ?", "type T; let n : Int; ?"),
      Gives({
        ty: "?.T",
        value: "1",
      }),
    ),
    row(
      "the members of what a function gives, one by one, and one is a hole",
      s0
      ++ "let r = (fun (n : Int) -> ("
      ++ m0
      ++ "{ let x = ?; let read = M.read }))(1) in (r.x, r.read(1))",
      /* With M.x in the hole, 1 is no x.T, and with a number M goes out of scope. */
      Errors(["1: Expecting type ? .T but got inconsistent type Int"]),
    ),
    row(
      "a constructor of a module, whose type is no signature",
      "type R = Int in fun (m : R) -> case 1 | m.Aa => 1 | _ => 2 end",
      Errors(["Aa: Expected a constructor"]),
    ),
    row(
      "a constructor of a module, whose signature has a hole",
      "type R = { type T; ? } in fun (m : R) -> case 1 | m.Aa => 1 | _ => 2 end",
      Gives({
        ty: "{ type T; ? } -> Int",
        value: "fun (m:{ type T; ? }):{ type T; ? } -> case 1 | ? => 1| _ => 2 end",
      }),
    ),
    /* What a function gives for a hole (§1). */
    row(
      "a member without a hidden type",
      o0 ++ "H(?).n",
      Gives({
        ty: "Int",
        value: "2",
      }),
    ),
    row(
      "a member without a hidden type, used as another",
      o0 ++ "H(?).n && true",
      Errors(["H().n: Expecting type Bool but got inconsistent type Int"]),
    ),
    row(
      "a member of a hidden type",
      o0 ++ "H(?).w",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a function of a hidden type",
      o0 ++ "H(?).r",
      Gives({
        ty: "? -> Int",
        value: "fun k:T:Int -> k:Int",
      }),
    ),
    row(
      "what a function of a hidden type gives, used as another",
      o0 ++ "H(?).r(1) && true",
      Errors(["H().r(1): Expecting type Bool but got inconsistent type Int"]),
    ),
    row(
      "a member that is not there",
      o0 ++ "H(?).zz",
      Errors(["zz: Module has no member zz; its members are w, n, r"]),
    ),
    row(
      "a member of a hidden type, where one of a known module is wanted",
      o0 ++ "H(A).r(H(?).w)",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
  ];
let test_says = ({ name, program, gives, _ }: Test_HiddenTypesDesign.row) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let show = Test_HiddenTypesDesign.show;
      let answer = show(Test_HiddenTypesDesign.given(program));
      Alcotest.(check(list(string)))(program, show(gives), answer);
    },
  );

let test_undefined = ((program, name)) =>
  Alcotest.test_case("nothing defines the name: " ++ program, `Quick, () =>
    Alcotest.(check(list(string)))(
      program,
      [name ++ ": Constructor is not defined"],
      Test_HiddenTypesDesign.show(Test_HiddenTypesDesign.given(program)),
    )
  );

/* Count the parts once. Each edit starts a fresh walk and returns
   both the changed expression and what the holes replaced. */
let edits = (e: Exp.t) => {
  let holed = places => {
    let next = ref(0);
    let gone = ref([]);
    let is_next = () => {
      let it = List.mem(places, next^, ~equal=Int.equal);
      incr(next);
      it;
    };
    let rec f_exp = (continue, e: Exp.t) =>
      switch (e.term) {
      /* A deferral leaves the argument open. */
      | EmptyHole
      | Deferral(_) => e
      | Invalid(_)
      | MultiHole(_)
      | DynamicErrorHole(_, _)
      | Undefined
      | Atom(_)
      | DrvQuote(_, _)
      | ListLit(_)
      | Constructor(_, _)
      | Fun(_, _, _, _)
      | TypFun(_, _, _)
      | Tuple(_)
      | LabelLit(_)
      | Dot(_, _)
      | LivelitName(_)
      | Var(_)
      | Let(_, _, _)
      | Theorem(_, _, _)
      | Forall(_, _)
      | FixF(_, _, _)
      | TyAlias(_, _, _)
      | Use(_, _)
      | Ap(_, _, _)
      | TypAp(_, _)
      | DeferredAp(_, _)
      | If(_, _, _)
      | Seq(_, _)
      | Test(_)
      | HintedTest(_, _)
      | Filter(_, _)
      | Closure(_, _)
      | Parens(_)
      | Projector(_, _)
      | Cons(_, _, _)
      | ListConcat(_, _, _)
      | UnOp(_, _)
      | BinOp(_, _, _)
      | BuiltinFun(_)
      | Match(_, _)
      | TupleExtension(_, _)
      | Asc(_, _)
      | Module(_)
      | ModuleExp(_, _, _) =>
        if (is_next()) {
          gone := [(Exp(e): Any.t), ...gone^];
          {
            ...e,
            term: EmptyHole,
          };
        } else {
          continue(e);
        }
      }
    and f_typ = (continue, ty: Typ.t) =>
      switch (ty.term) {
      /* Lists have an unwritten element type. A deferred argument
         keeps a parameter open and replacing it changes the arity. */
      | Unknown(_)
      | Deferral => ty
      /* Visit the arguments, skipping their wrapper. */
      | TypTuple(_) => continue(ty)
      | Sum(variants) =>
        if (is_next()) {
          gone := [(Typ(ty): Any.t), ...gone^];
          {
            ...ty,
            term: Unknown(Hole(EmptyHole)),
          };
        } else {
          /* Replacing a variant name turns it into a hole and drops its
             payload, so record the whole variant in [gone]. */
          let variants =
            List.map(
              variants,
              ~f=
                fun
                | ConstructorMap.Variant(c, ann, payload) as v =>
                  if (is_next()) {
                    gone :=
                      [
                        (
                          Typ({
                            ...ty,
                            term: Sum([v]),
                          }): Any.t
                        ),
                        ...gone^,
                      ];
                    ConstructorMap.BadEntry(
                      {
                        term: Unknown(Hole(EmptyHole)),
                        annotation: IdTagged.IdTag.mk_internal(ann.ids),
                      }: Typ.t,
                    );
                  } else {
                    ConstructorMap.Variant(
                      c,
                      ann,
                      Option.map(~f=map_typ, payload),
                    );
                  }
                | ConstructorMap.BadEntry(t) =>
                  ConstructorMap.BadEntry(map_typ(t)),
            );
          {
            ...ty,
            term: Sum(variants),
          };
        }
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_, _)
      | TypAbs(_, _)
      | TypParamAp(_, _)
      | Prod(_)
      | Label(_)
      | Parens(_)
      | Projector(_, _)
      | Rec(_, _)
      | Poly(_, _)
      | ProdProjection(_, _)
      | ProdExtension(_, _)
      | Sig(_)
      | TypeMember(_)
      | Path(_) =>
        if (is_next()) {
          gone := [(Typ(ty): Any.t), ...gone^];
          {
            ...ty,
            term: Unknown(Hole(EmptyHole)),
          };
        } else {
          continue(ty);
        }
      }
    and map_typ = ty => Typ.map_term(~f_exp, ~f_typ, ty);
    let result = Exp.map_term(~f_exp, ~f_typ, e);
    (next^, (result, gone^));
  };
  let (n, _) = holed([]);
  (n, places => snd(holed(places)));
};

/* Draw places in the unedited program. Pruning a parent shortens the walk. */
let with_holes = (places, e) => {
  let (n, edit) = edits(e);
  QCheck.assume(n > 0);
  edit(List.map(places, ~f=i => i % n));
};

/* TermBase maps a sum entry's name as Var. Its original expectation
   distinguishes a constructor from a reference to a type of the same name. */
let removed_names = (before, gone: list(Any.t)) => {
  let constructors = ref([]);
  let variables = ref([]);
  List.iter(gone, ~f=part =>
    ignore(
      Any.map_term(
        ~f_typ=
          (continue, ty) => {
            switch (ty.term) {
            | Var(x) =>
              let names =
                switch (Id.Map.find(before, Typ.rep_id(ty))) {
                | Some(Info.InfoTyp(t))
                    when Info.typ_is_constructor_expected(t) => constructors
                | Some(
                    Info.InfoTyp(_) | InfoDrv(_) | InfoExp(_) | InfoPat(_) |
                    InfoTPat(_) |
                    InfoMod(_) |
                    InfoSig(_) |
                    InfoHyp(_) |
                    InfoMPat(_) |
                    InfoLabel(_) |
                    Secondary(_),
                  )
                | None => variables
                };
              names := [TyVar.written(x), ...names^];
            | Unknown(_)
            | Atom(_)
            | DrvQuoteTy(_)
            | List(_)
            | Arrow(_, _)
            | TypAbs(_, _)
            | TypParamAp(_, _)
            | TypTuple(_)
            | Deferral
            | Sum(_)
            | Prod(_)
            | Label(_)
            | Parens(_)
            | Projector(_, _)
            | Rec(_, _)
            | Poly(_, _)
            | ProdProjection(_, _)
            | ProdExtension(_, _)
            | Sig(_)
            | TypeMember(_)
            | Path(_) => ()
            };
            continue(ty);
          },
        part,
      ),
    )
  );
  (constructors^, variables^);
};

/* A use can lose its implicit quantifier or start needing a type argument.
   Compare the binder at that use before and after with the erased variables. */
let changed_quantifier = (before, variables, exp: Info.exp, mark, ana, syn) => {
  let implicit_vars = ty =>
    switch (ImplicitQuantification.split_implicit_poly(ty)) {
    | None => []
    | Some((tp, _)) => List.map(TPat.tyvars_of(tp), ~f=TyVar.written)
    };
  let has = List.mem(~equal=String.equal);
  switch (Id.Map.find(before, Exp.rep_id(exp.user_term))) {
  | Some(Info.InfoExp(old)) =>
    let old_vars = implicit_vars(old.syn_ty);
    let new_vars = implicit_vars(syn);
    let lost =
      List.exists(variables, ~f=v => has(old_vars, v) && !has(new_vars, v));
    let gained =
      List.exists(variables, ~f=v => has(new_vars, v) && !has(old_vars, v));
    ConstructorStaticsHelpers.is_poly(ana)
    && lost
    || gained
    && Option.is_some(
         ImplicitQuantification.type_arguments_message(
           Info.ctx_of_mark(exp, mark),
           exp.user_term,
           ~with_subject=true,
           ~ana,
           ~syn,
         ),
       );
  | Some(
      Info.InfoDrv(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoHyp(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      Secondary(_),
    )
  | None => false
  };
};

/* A name whose binder became a hole does not count, by its reason:
   - a constructor that is among what is [gone], or whose type is `?` now, where it
     stands. Nothing defines it, and an uppercase name that nothing defines is an error
     where `?` is expected, too;
   - a type variable that is quantified where it is used, and is among what is gone. */
let is_of_what_went = (before, gone) => {
  let rec is_open = (ctx, ana) =>
    switch (Typ.term_of(Typ.head(ctx, ana))) {
    | Unknown(_) => true
    /* It is applied. */
    | Arrow(_, sum) => is_open(ctx, sum)
    /* Any other type is one, and has it or not. */
    | _ => false
    };
  let (constructors, variables) = removed_names(before, gone);
  let lost = name => List.mem(constructors, name, ~equal=String.equal);
  (info: Info.t) => {
    let allowed = (mark: Mark.t) =>
      switch (mark, info) {
      | (FreeConstructor(name), InfoExp({ ctx, ana, _ }))
      | (FreeConstructor(name), InfoPat({ ctx, ana, _ })) =>
        lost(name) || is_open(ctx, ana)
      | (ModuleMemberNotFound({ name, _ }), _) => lost(name)
      | (
          ExpectationMismatch({ ana, syn, is_undecided: false, _ }),
          InfoExp(exp),
        )
          when !List.is_empty(variables) =>
        changed_quantifier(before, variables, exp, mark, ana, syn)
      /* Any other mark (including future ones) is an unexpected error and must fail the law. */
      | _ => false
      };
    let marks = Info.marks_of(info);
    !List.is_empty(marks) && List.for_all(marks, ~f=allowed);
  };
};

/* Erasing parts of an accepted program adds no error except a lost binding. */
let no_added_error = (before, holed, gone, infos) => {
  let found = Id.Map.filter(infos, ~f=Info.is_error);
  let added =
    Id.Map.is_empty(found)
      ? []
      : Id.Map.filter(found, ~f=Fn.non(is_of_what_went(before, gone)))
        |> Haz3lcore.ErrorPrint.all;
  if (!List.is_empty(added)) {
    Alcotest.fail(
      String.concat(
        ~sep="\n",
        ["a hole adds no error", QCheck_Util.show_core_exp(holed), ...added],
      ),
    );
  };
  Id.Map.is_empty(found);
};

/* Write the result of label inference in parameter order on both sides.
   For instance, both f(b=2,a=1) and f(1,2) give f(a=1,b=2). */
let tuple_calls = {
  open Gen;
  let* (ty, x, y) =
    oneof_list([
      ("()", "p", "()"),
      ("((),())", "p", "(),()"),
      ("(a=Int)", "p", "a=p.a"),
      ("(a=Int,b=Int)", "p", "a=p.a,b=p.b"),
      ("(a=Int,b=Int)", "a=p.a,b=p.b", "a=p.a,b=p.b"),
      ("(a=Int,b=Int)", "a=1,b=2", "a=1,b=2"),
      ("(a=(c=Int,d=Int),b=Int)", "p", "a=(c=p.a.c,d=p.a.d),b=p.b"),
    ]);
  let* (x, y) = oneof_list([(x, y), (y, x)]);
  let+ input = oneof_list(["P", "?"]);
  fmt(
    "type P=%s in fun (f:%s -> {type T;let x:T},p:P) -> let _:f(%s).T=f(%s).x in 0",
    ty,
    input,
    x,
    y,
  );
};

/* Give the counter programs the signature under which all are accepted. */
let counters =
  Test_ModuleDesign.(
    List.map(programs, ~f=((_, program, _)) =>
      by_name(~signature=given, program)
    )
  );

let gen = {
  open Gen;
  let written =
    List.concat_map(Test_HiddenTypesDesign.programs, ~f=((_, rows)) =>
      List.filter_map(rows, ~f=(r: Test_HiddenTypesDesign.row) =>
        switch (r.gives) {
        | Gives(_) => Some(r.program)
        | Errors(_) => None
        }
      )
    )
    @ List.filter_map(ModulePrograms.rows, ~f=((_, _, verdict, program)) =>
        switch (verdict) {
        | Right
        | Gives(_) => Some(program)
        | Refused
        | Says(_) => None
        }
      )
    @ counters
    @ List.concat_map(Test_ModuleCallsDesign.programs, ~f=((_, rows)) =>
        List.filter_map(rows, ~f=(r: Test_ModuleCallsDesign.row) =>
          switch (r.gives) {
          | Gives(_) => Some(r.program)
          | Errors(_) => None
          }
        )
      );
  oneof([
    tuple_calls,
    oneof_list(written),
    map(
      (p: Laws.scoped_pair) => Laws.decl_scoped ++ p.s,
      Laws.gen_scoped_pair,
    ),
    map(
      ((_, pre, client, f, arg)) => pre ++ client(f, arg),
      Laws.gen_call,
    ),
  ]);
};

/* Only the slow cases draw from generators that can also produce refusals. */
let cases = program => {
  open Gen;
  let place = int_bound(10000);
  QCheck.make(
    ~print=
      ((program, places)) =>
        fmt(
          "parts %s of %s",
          String.concat(~sep=", ", List.map(places, ~f=Int.to_string)),
          program,
        ),
    pair(
      program,
      oneof_weighted([
        (2, list_size(return(1), place)),
        (1, list_size(int_range(2, 3), place)),
      ]),
    ),
  );
};

let counts_as_several = gone => List.length(gone) > 1;

/* Count a program once, at a labeled call still present after erasure.
   The argument's expected type is the input supplied by the function. */
let labeled_call_input = (infos: Statics.Map.t) =>
  Id.Map.data(infos)
  |> List.find_map(~f=info =>
       switch ((info: Info.t)) {
       | InfoExp({
           user_term: { term: Ap(_, { term: Var("f"), _ }, arg), _ },
           _,
         }) =>
         switch (
           Exp.strip_wrappers(arg).term,
           Id.Map.find(infos, Exp.rep_id(arg)),
         ) {
         | (Tuple(es), Some(InfoExp({ ana, ctx, _ })))
             when
               List.exists(es, ~f=e =>
                 Option.is_some(TupleEntry.known_label_name(e))
               ) =>
           Some(Typ.has_unknown(Typ.head(ctx, ana)))
         /* This aim needs both a surviving written tuple label and
            the argument expression's expected type as evidence. */
         | _ => None
         }
       /* Only a direct call of f identifies the generated call site.
          Other syntax cannot witness that this call survived erasure. */
       | _ => None
       }
     );

/* Erasing parts of a correct program after label inference adds no error. */
let hole_adds_no_error = ((program, places)) => {
  let e = read(program);
  let before = Test_Statics_Prelude.statics(e);
  if (Id.Map.exists(before, ~f=Info.is_error)) {
    None;
  } else {
    let (holed, gone) = with_holes(places, e);
    let infos = Test_Statics_Prelude.statics(holed);
    no_added_error(before, holed, gone, infos) ? Some((infos, gone)) : None;
  };
};

let law = {
  let holds = QuickAndSlow.aim(~minimum=300, "no error added");
  let several = QuickAndSlow.aim(~minimum=100, "by more than one hole");
  let known = QuickAndSlow.aim(~minimum=5, "labeled call with known input");
  let unknown =
    QuickAndSlow.aim(~minimum=5, "labeled call with a hole in the input");
  QuickAndSlow.law(
    ~quick=2,
    ~count=600,
    ~parts=6,
    ~aims=[holds, several, known, unknown],
    "after label inference a hole adds no error",
    cases(Gen.oneof([tuple_calls, Gen.oneof_list(counters)])),
    ~slow_cases=cases(gen),
    QuickAndSlow.count_applicable(
      (checked, draw) => {
        Option.iter(
          hole_adds_no_error(draw),
          ~f=((infos, gone)) => {
            QuickAndSlow.reach(checked);
            Option.iter(labeled_call_input(infos), ~f=hole =>
              QuickAndSlow.reach(hole ? unknown : known)
            );
            if (counts_as_several(gone)) {
              QuickAndSlow.reach(several);
            };
          },
        );
        true;
      },
      holds,
    ),
  );
};

let pair_type = "(a=Int,b=Int)";

let call_program = (~named, (ty, x, y)) => {
  let pre = fmt("fun (f:%s -> {type T;let x:T}) -> ", ty);
  let use = (x, y) => fmt("let _:f(%s).T=f(%s).x in 0", x, y);
  if (named) {
    /* Give the bindings exactly the context the calls would supply. */
    let ann = String.equal(ty, pair_type) ? ":" ++ ty : "";
    pre
    ++ fmt("let p%s=(%s) in let q%s=(%s) in ", ann, x, ann, y)
    ++ use("p", "q");
  } else {
    pre ++ use(x, y);
  };
};

let call_rows =
  List.map(
    [
      ("?", "a=1,2", "b=3,4", true),
      ("?", "a=1,2", "b=2,1", true),
      ("?", "a=1,2", "a=1,2", false),
      ("?", "a=1,2", "a=1,3", true),
      ("?", "a=1,b=2", "b=2,a=1", true),
      ("?", "(a=1,2),3", "(b=2,1),3", true),
      ("(?,?)", "a=1,2", "b=2,1", true),
      ("?", "a=1", "1", true),
      ("?", "?=1,2", "b=1,2", false),
      (pair_type, "a=1,2", "b=2,1", false),
      (pair_type, "a=1,2", "b=3,4", true),
    ],
    ~f=((ty, x, y, expected)) => {
      let program = (~named) => call_program(~named, (ty, x, y));
      Alcotest.test_case(program(~named=false), `Quick, () =>
        List.iter(
          [("named first", true), ("in the call", false)],
          ~f=((name, named)) =>
          Alcotest.(check(bool))(
            name,
            expected,
            Test_ModuleCallsDesign.call_mismatch(program(~named)),
          )
        )
      );
    },
  );

let tuple_pairs = {
  open Gen;
  let* ty = oneof_list(["?", pair_type]);
  let* (a, b) = pair(int_bound(4), int_bound(4));
  let* (c, d) = oneof_list([(a, b), (b, a), (a, b + 1)]);
  let+ label = oneof_list(["a", "b"]);
  (ty, fmt("a=%d,%d", a, b), fmt("%s=%d,%d", label, c, d));
};

/* Naming both tuples before calling a module function preserves the errors. */
let naming_preserves_errors = args =>
  Alcotest.(check(bool))(
    "mismatch at f(...).x",
    Test_ModuleCallsDesign.call_mismatch(call_program(~named=true, args)),
    Test_ModuleCallsDesign.call_mismatch(call_program(~named=false, args)),
  );

let naming_law =
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "naming tuple arguments preserves errors",
    QCheck.make(~print=call_program(~named=false), tuple_pairs),
    args => {
      naming_preserves_errors(args);
      true;
    },
  );

/* A join must not choose a path whose agreement depends on p being a tuple. */
let unknown_tuples = ["a=p.a,b=p.b", "()", "u", "w"];
let named_tuples = "let u=() in let w=(a=p.a,b=p.b) in ";

let tuple_joins =
  List.map(unknown_tuples, ~f=x =>
    Alcotest.test_case(
      "joining f(p) with f(" ++ x ++ ")",
      `Quick,
      () => {
        let check = (a, b) => {
          let source =
            s0
            ++ fmt(
                 "fun (f:? -> S,p:?) -> %slet _:f(%s).T=f(%s).x in let r=if true then f(%s) else f(%s) in let _:r.T=f(1).x in 0",
                 named_tuples,
                 a,
                 b,
                 a,
                 b,
               );
          Alcotest.(check(list(string)))(
            source,
            [],
            errors(read(source)),
          );
        };
        check("p", x);
        check(x, "p");
      },
    )
  );

/* Branches that call with one tuple give the call's own types. */
let tuple_branches =
  List.map(
    [("p,q", false), ("q,p", true), ("p,p", true)], ~f=((used, mismatch)) =>
    Alcotest.test_case(
      "two branches call f(p,q), then f(" ++ used ++ ")", `Quick, () =>
      List.iter(
        ["?", "(Int,Int)"],
        ~f=input => {
          let source =
            fmt("fun (f:%s -> {type T;let x:T},p:Int,q:Int) -> ", input);
          List.iter(
            [
              ("if true then f(p,q) else f(p,q)", "r.T"),
              (
                "if true then {module R=f(p,q)} else {module R=f(p,q)}",
                "r.R.T",
              ),
            ],
            ~f=((branches, ty)) => {
              let source =
                source
                ++ fmt(
                     "let r=%s in let _:%s=f(%s).x in 0",
                     branches,
                     ty,
                     used,
                   );
              Alcotest.(check(bool))(
                source,
                mismatch,
                Test_ModuleCallsDesign.call_mismatch(source),
              );
            },
          );
        },
      )
    )
  );

/* No value of another type is a tuple. */
let other_types =
  Alcotest.test_case(
    "an argument of another type is no tuple",
    `Quick,
    () => {
      let (ctx, _) =
        Test_ModuleNameLaws.(
          at_it(
            clean(
              "type V=+Va+Vb in module M:{type T;let x:T}={type T=Int;let x=1} in typfun a -> fun (f:? -> {type T},atom:Int,list:[Int],arrow:Int -> Int,sum:V,poly_:(poly b -> b -> b),sig_:{let n:Int},variable:a,hidden:M.T) -> let it=0 in it",
            ),
          )
        );
      let at = Test_Statics_Naming.read(ctx);
      let call = x => at(fmt("f(%s).T", x));
      let agrees = (~casts, x, y) =>
        switch (Compare.types(~casts, Consistent, ctx, call(x), call(y))) {
        | Yes(_) => true
        | No => false
        | Stopped => Alcotest.fail("comparison stopped")
        };
      List.iter(
        [
          "atom",
          "list",
          "arrow",
          "sum",
          "poly_",
          "sig_",
          "variable",
          "hidden",
        ],
        ~f=x =>
        List.iter([(x, "1,2"), ("1,2", x)], ~f=((a, b)) =>
          List.iter([false, true], ~f=casts =>
            Alcotest.(check(bool))(
              fmt("f(%s) and f(%s)", a, b),
              false,
              agrees(~casts, a, b),
            )
          )
        )
      );
    },
  );

/* An agreement by a hole cannot settle the same question at a known input. */
let known_inputs =
  Alcotest.test_case(
    "a hole cannot hide a known difference",
    `Quick,
    () => {
      let (ctx, _) =
        Test_ModuleNameLaws.(
          at_it(
            clean(
              "fun (f:? -> {type T},g:Int -> {type T},p:?,q:?,i:Int,j:Int,t:(Int,Int),h:() -> {type T},k:((?),(?))) -> let z=((),()) in "
              ++ named_tuples
              ++ "let a=(x=1,y=2) in let b=(y=2,x=1) in let it=0 in it",
            ),
          )
        );
      let at = Test_Statics_Naming.read(ctx);
      let check = (~casts=false, left, right, expected) => {
        let actual =
          switch (
            Compare.types(~casts, Consistent, ctx, at(left), at(right))
          ) {
          | Yes(used) => Some(Lazy.force(used))
          | No => None
          | Stopped => Alcotest.fail("comparison stopped")
          };
        Alcotest.(check(option(bool)))(
          left ++ " and " ++ right,
          expected,
          actual,
        );
      };
      List.iter(
        ["(),()", ...unknown_tuples],
        ~f=x => {
          let tuple = fmt("f(%s).T", x);
          List.iter(
            [("f(p).T", tuple), (tuple, "f(p).T")],
            ~f=((a, b)) => {
              check(a, b, Some(true));
              check(~casts=true, a, b, None);
            },
          );
        },
      );
      List.iter(
        ["f((),()).T", "f(z).T"],
        ~f=tuple => {
          check("f(k).T", tuple, Some(true));
          check(~casts=true, "f(k).T", tuple, None);
        },
      );
      check("h(p).T", "h(u).T", Some(false));
      check(~casts=true, "h(p).T", "h(u).T", Some(false));
      check("f(p).T", "f(q).T", Some(true));
      check("f(?).T", "f(1,2).T", Some(true));
      check("f(a=1,b=2).T", "f(1,2).T", None);
      check("f(a=1,1,2).T", "f(1,2,1).T", None);
      check("f(1).T", "f(2).T", None);
      check("f(1,2).T", "f(2,1).T", None);
      check("f(a=1,b=2).T", "f(b=1,a=2).T", None);
      check("f(a=1,b=2).T", "f(1).T", None);
      check("f(a).T", "f(b).T", None);
      check("f(a).T", "f(2,1).T", None);
      check("f(t).T", "f((),()).T", None);
      check("f(i).T", "f(j).T", None);
      check("(f(p).T,g(p).T)", "(f(q).T,g(q).T)", None);
    },
  );

let several_counts_replaced_holes =
  Alcotest.test_case(
    "several-hole aim counts actually replaced holes",
    `Quick,
    () => {
      let e = read("1 + 2");
      let check_places = (label, places, expected) => {
        let (_, gone) = with_holes(places, e);
        Alcotest.(check(bool))(label, expected, counts_as_several(gone));
      };
      check_places("duplicate index", [0, 0], false);
      check_places("modulo collision", [0, 3], false);
      check_places("root hides child", [0, 1], false);
      check_places("two distinct operands", [1, 2], true);
    },
  );

let tests = (
  "Module holes",
  List.map(rows @ by_a_name, ~f=test_row)
  @ List.map(says, ~f=test_says)
  @ List.map(undefined, ~f=test_undefined)
  @ law
  @ call_rows
  @ naming_law
  @ tuple_joins
  @ tuple_branches
  @ [other_types, known_inputs, several_counts_replaced_holes],
);

let step_limit = 100000;

/* Evaluation must finish even when the result is blocked on a hole. */
let evaluation_ends = (e, elab) => {
  switch (
    Evaluator.evaluate_and_limit(~env=Builtins.env_init, ~step_limit, elab)
  ) {
  | LimitedCompleted((value, _)) => value
  | StepLimitExceeded =>
    Alcotest.fail("evaluation ends\n" ++ QCheck_Util.show_core_exp(e))
  };
};

/* Check the verdict and any stated result, keeping the static information for edits. */
let base_verdict = (program, e, verdict: ModulePrograms.verdict) => {
  let (infos, elab) = StandaloneProgram.statics_and_elab(e);
  let found = Haz3lcore.ErrorPrint.all(infos);
  let check_accepted = expected => {
    Alcotest.(check(list(string)))(program, [], found);
    let value = evaluation_ends(e, elab);
    Option.iter(expected, ~f=expected =>
      Alcotest.(check(string))(
        program,
        expected,
        Test_Evaluator_Prelude.printed_with_ascriptions(value)
        |> Test_ModuleDesign.on_one_line,
      )
    );
    Some(infos);
  };
  switch (verdict) {
  | Right => check_accepted(None)
  | Gives(expected) => check_accepted(Some(expected))
  | Refused =>
    Alcotest.(check(bool))(
      "refused: " ++ program,
      true,
      !List.is_empty(found),
    );
    if (Laws.is_limit_error(found)) {
      Alcotest.fail("comparison stopped before refusal\n" ++ program);
    };
    None;
  | Says(message) =>
    Alcotest.(check(list(string)))(
      program,
      [message],
      List.map(found, ~f=s => snd(Test_ModuleDesign.split_error(s))),
    );
    None;
  };
};

/* Pruning a parent removes its descendants from the walk. Redraw if a
   place was repeated or the shorter walk did not reach it. */
let several_holes = (n, edit, size, rand) => {
  let rec draw = attempts => {
    if (attempts == 0) {
      Alcotest.fail(fmt("could not place %d holes among %d parts", size, n));
    };
    let places =
      Gen.list_size(Gen.return(size), Gen.int_bound(n - 1), rand);
    let (_, gone) as edited = edit(places);
    List.length(gone) == size ? edited : draw(attempts - 1);
  };
  draw(1000);
};

/* On each single edit and a random pair and triple, check both laws. */
let check_edits = (~observe=(_, _) => (), name, e, before) => {
  let (n, edit) = edits(e);
  let rand =
    Stdlib.Random.State.make([|QuickAndSlow.seed, String.hash(name)|]);
  let check = ((holed, gone)) => {
    let (infos, elab) = StandaloneProgram.statics_and_elab(holed);
    ignore(no_added_error(before, holed, gone, infos));
    observe(holed, evaluation_ends(holed, elab));
  };
  for (i in 0 to n - 1) {
    check(edit([i]));
  };
  List.iter([2, 3], ~f=size => check(several_holes(n, edit, size, rand)));
};

let program_case = ((speed, name, verdict, program)) =>
  Alcotest.test_case(
    name,
    speed,
    () => {
      /* A diagnostic may be about syntax that only the editor accepts. */
      let e =
        switch ((verdict: ModulePrograms.verdict)) {
        | Says(_) => AtOnce.exp(program)
        | Right
        | Gives(_)
        | Refused => read(program)
        };
      switch (base_verdict(program, e, verdict)) {
      | Some(before) => check_edits(name, e, before)
      | None => ()
      };
    },
  );

let singles = e => {
  let (n, edit) = edits(e);
  List.init(n, ~f=i => edit([i]));
};

let single_texts = program =>
  List.map(singles(read(program)), ~f=((holed, _)) =>
    QCheck_Util.show_core_exp(holed)
  );

/* Count the holes in the printed edits independently of the walk. */
let check_list_edits = () => {
  let edits = ref([]);
  let results = ref([]);
  let observe = (exp, result) => {
    let text = QCheck_Util.show_core_exp(exp);
    edits := [text, ...edits^];
    if (String.equal(text, "[1 + 2, ?, 5]")) {
      results := [QCheck_Util.show_core_exp(result), ...results^];
    };
  };
  let e = read("[1+2, 4, 5]");
  let (before, _) = StandaloneProgram.statics_and_elab(e);
  check_edits(~observe, "list", e, before);
  Alcotest.(check(int))(
    "distinct edits",
    8,
    List.length(List.dedup_and_sort(edits^, ~compare=String.compare)),
  );
  Alcotest.(check(list(int)))(
    "visible holes",
    [1, 1, 1, 1, 1, 1, 2, 3],
    List.rev_map(edits^, ~f=String.count(~f=Char.equal('?'))),
  );
  Alcotest.(check(list(string)))(
    "the unedited sum evaluates",
    ["[3, ?:Int, 5]"],
    results^,
  );
};

/* Arguments are editable individually, except for the slots left open. */
let check_arguments = () => {
  let program = "type F(a) = a in (1 : F(_)(Int))";
  let e = read(program);
  Alcotest.(check(list(string)))("before", [], errors(e));
  List.iter(singles(e), ~f=((holed, _)) =>
    Alcotest.(check(list(string)))(
      QCheck_Util.show_core_exp(holed),
      [],
      errors(holed),
    )
  );
  let arguments = single_texts("1 : F(Int, Bool)");
  List.iter(["1:F(?, Bool)", "1:F(Int, ?)"], ~f=expected =>
    Alcotest.(check(bool))(
      expected,
      true,
      List.mem(arguments, expected, ~equal=String.equal),
    )
  );
};

/* Removing A cannot excuse a missing member Aa. */
let check_names = () => {
  let (infos, _) =
    StandaloneProgram.statics_and_elab(
      read("module M = { let x = 1 } in M.Aa"),
    );
  let lost = program => {
    let e = read(program);
    let (before, _) = StandaloneProgram.statics_and_elab(e);
    is_of_what_went(before, [Exp(e)]);
  };
  let marked = Id.Map.filter(infos, ~f=Info.is_error);
  Alcotest.(check(int))("missing Aa", 1, Id.Map.length(marked));
  Alcotest.(check(bool))(
    "lost Aa",
    true,
    Id.Map.for_all(marked, ~f=lost("type T = + Aa in 1")),
  );
  Alcotest.(check(bool))(
    "lost A",
    false,
    Id.Map.exists(marked, ~f=lost("type T = + A in 1")),
  );
  Alcotest.(check(bool))(
    "Aa is a type alias",
    false,
    Id.Map.exists(marked, ~f=lost("type Aa = Int in (1 : Aa)")),
  );
};

/* Erasing b cannot account for a lost type argument of id over a. */
let check_quantifier = () => {
  let e =
    read(
      "let other = fun (y : b) -> y in let id = fun (x : a) -> x in id@<Int>(1)",
    );
  let (before, _) = StandaloneProgram.statics_and_elab(e);
  Alcotest.(check(list(string)))(
    "before",
    [],
    Haz3lcore.ErrorPrint.all(before),
  );
  let changed =
    List.filter_map(singles(e), ~f=((holed, gone)) =>
      switch (gone) {
      | [Typ({ term: Var(x), _ })] =>
        Some((TyVar.written(x), (holed, gone)))
      /* Filter to single type-variable erasures; any other erased form is ignored. */
      | _ => None
      }
    );
  let erased = List.Assoc.find_exn(changed, ~equal=String.equal);
  let (holed, gone) = erased("a");
  let (infos, _) = StandaloneProgram.statics_and_elab(holed);
  let marked = Id.Map.filter(infos, ~f=Info.is_error);
  Alcotest.(check(int))("missing quantifier", 1, Id.Map.length(marked));
  Alcotest.(check(bool))(
    "lost a",
    true,
    Id.Map.for_all(marked, ~f=is_of_what_went(before, gone)),
  );
  Alcotest.(check(bool))(
    "lost b",
    false,
    Id.Map.exists(marked, ~f=is_of_what_went(before, snd(erased("b")))),
  );
  /* Erasing a in another binding cannot excuse an unrelated error on id
     when id still keeps its own implicit poly a. */
  let shared =
    read(
      "let other = fun (y : a) -> y in let id = fun (x : a) -> x in id@<Int>(1)",
    );
  let (before_shared, _) = StandaloneProgram.statics_and_elab(shared);
  Alcotest.(check(list(string)))(
    "shared before",
    [],
    Haz3lcore.ErrorPrint.all(before_shared),
  );
  let (holed_other, gone_other) =
    List.find_exn(singles(shared), ~f=((holed, gone)) =>
      switch (gone) {
      | [Typ({ term: Var(x), _ })]
          when
            String.equal(TyVar.written(x), "a")
            && List.is_empty(errors(holed)) =>
        true
      /* Filter to single type-variable erasures of [a]; any other erased form is ignored. */
      | _ => false
      }
    );
  let wrong_poly =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | TypAp(fn, _) => {
              ...e,
              term:
                Asc(
                  fn,
                  Typ.temp(
                    Poly(
                      TPat.temp(Var(TyVar.of_written("c"))),
                      Typ.temp(Atom(Bool)),
                    ),
                  ),
                ),
            }
          /* Only the type application is replaced to check id under an incompatible poly expectation. */
          | _ => continue(e)
          },
      holed_other,
    );
  let (poly_infos, _) = StandaloneProgram.statics_and_elab(wrong_poly);
  let poly_marked = Id.Map.filter(poly_infos, ~f=Info.is_error);
  Alcotest.(check(bool))(
    "incompatible poly expectation",
    true,
    !Id.Map.is_empty(poly_marked),
  );
  Alcotest.(check(bool))(
    "kept poly a is not lost",
    false,
    Id.Map.exists(
      poly_marked,
      ~f=is_of_what_went(before_shared, gone_other),
    ),
  );
  let dropped_typap =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | TypAp(fn, _) => fn
          /* Only the type application is stripped so id keeps its original id without type arguments. */
          | _ => continue(e)
          },
      holed_other,
    );
  let (dropped_infos, _) = StandaloneProgram.statics_and_elab(dropped_typap);
  let dropped_marked = Id.Map.filter(dropped_infos, ~f=Info.is_error);
  Alcotest.(check(int))(
    "missing type argument",
    1,
    Id.Map.length(dropped_marked),
  );
  Alcotest.(check(bool))(
    "kept poly a is not gained",
    false,
    Id.Map.exists(
      dropped_marked,
      ~f=is_of_what_went(before_shared, gone_other),
    ),
  );
};

/* Replacing a sum constructor drops its payload too, so erased payload names
   must be recorded in [gone]. */
let check_sum_payload = () => {
  let check_program = (name, program) => {
    let e = read(program);
    let (before, _) = StandaloneProgram.statics_and_elab(e);
    Alcotest.(check(list(string)))(
      name ++ " before",
      [],
      Haz3lcore.ErrorPrint.all(before),
    );
    check_edits(name, e, before);
  };
  check_program(
    "sum payload type variable",
    "let f = fun (x : + Ok(a)) -> x in f@<Int>(?)",
  );
  check_program(
    "sum payload nested constructor",
    "type T = + Ok(+ Inner) in fun (x : T) -> case x | Ok(Inner) => 1 end",
  );
};

let checks = [
  Alcotest.test_case(
    "only written parts change",
    `Quick,
    () => {
      Alcotest.(check(list(string)))(
        "empty list",
        ["?"],
        single_texts("[]"),
      );
      Alcotest.(check(list(string)))(
        "expression hole",
        [],
        single_texts("?"),
      );
      Alcotest.(check(list(string)))(
        "type hole",
        ["?", "?:?"],
        single_texts("1 : ?"),
      );
    },
  ),
  Alcotest.test_case("deferred arguments stay open", `Quick, check_arguments),
  Alcotest.test_case(
    "a lost constructor only excuses its own name",
    `Quick,
    check_names,
  ),
  Alcotest.test_case(
    "only the erased type variable loses its quantifier",
    `Quick,
    check_quantifier,
  ),
  Alcotest.test_case(
    "replacing a sum constructor records its payload",
    `Quick,
    check_sum_payload,
  ),
  Alcotest.test_case(
    "each single edit, a pair and a triple are evaluated",
    `Quick,
    check_list_edits,
  ),
];

let programs = (
  "Module programs",
  List.map(ModulePrograms.rows, ~f=program_case) @ checks,
);
