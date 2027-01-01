open Alcotest;
open Language;
open Test_Statics_Prelude;

/* A type variable is known by the place that binds it, inside a module, in a
   signature and beside one: what programs with modules and parameterized types
   then mean, two laws of the comparison of signatures, and that an edit changes
   no type it has nothing to do with. */

/* The parser of pasted text: the one the other tests read with types each
   character, and there are thousands of programs here. */
let parse_exp = (src: string): Exp.t =>
  switch (Haz3lcore.FastParse.of_text(~root=Exp, src)) {
  | Some(seg) => Haz3lcore.MakeTerm.go(seg).term
  | None => fail("the program does not parse: " ++ src)
  };

let pick = (xs, rs) => QCheck.Gen.oneof_list(xs, rs);
let below = (n, rs) => QCheck.Gen.int_bound(n - 1, rs);
let coin = rs => below(2, rs) == 0;

/* ==================== Programs ==================== */

let marks_of = (src: string): list(Mark.t) =>
  statics(parse_exp(src)) |> errors |> List.concat_map(~f=snd);

let evaluated = src =>
  parse_exp(src)
  |> Test_Evaluator_Prelude.elaborate
  |> Test_Evaluator_Prelude.evaluate;

/* Statics accepts [src], and it evaluates to [value]. */
let runs = (name, src, value) =>
  test_case(
    name,
    `Quick,
    () => {
      check(
        list(testable(Fmt.using(Mark.show, Fmt.string), equal_mark)),
        "no marks in " ++ src,
        [],
        marks_of(src),
      );
      check(testable_exp, src, evaluated(value), evaluated(src));
    },
  );

/* Statics marks [src] once, for a type that does not fit. */
let one_mismatch = (name, src) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      "one mismatch in " ++ src,
      true,
      switch (marks_of(src)) {
      | [ExpectationMismatch(_)] => true
      /* Any other marks, or none. */
      | _ => false
      },
    )
  );

/* The programs of the modules design, their type members visible, with the
   module bound by `module` or `let` and its signature named or in place. */
let design_programs = {
  let impl = "{ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n }";
  let programs = (~bind: string => string, ~use: string => string, ~named) => {
    let written = "{ type T = Int; let start : T; let next : T -> T; let read : T -> Int }";
    let s = named ? "Counter" : written;
    let sealed = x => Printf.sprintf("%s : %s = %s in ", bind(x), s, impl);
    let h =
      (named ? "type Counter = " ++ written ++ " in " : "") ++ sealed("A");
    let id = h ++ Printf.sprintf("let id : %s -> %s = fun m -> m in ", s, s);
    let a = use("A");
    let b = use("B");
    let p = Printf.sprintf;
    [
      (
        "an alias of a module",
        h
        ++ p("%s = %s in %s.read(%s.next(%s.start))", bind("B"), a, b, a, b),
        "1",
      ),
      (
        "an alias of an alias",
        h
        ++ p(
             "%s = %s in %s = %s in %s.read(%s.start)",
             bind("B"),
             a,
             bind("C"),
             b,
             a,
             use("C"),
           ),
        "0",
      ),
      (
        "a module in a module",
        h
        ++ p(
             "module P = { %s = %s } in %s.read(P.%s.start)",
             bind("Inner"),
             a,
             a,
             use("Inner"),
           ),
        "0",
      ),
      ("a member as the type it is", h ++ p("%s.start + 1", a), "1"),
      (
        "two modules of one visible type",
        h ++ sealed("Other") ++ p("%s.read(%s.start)", a, use("Other")),
        "0",
      ),
      (
        "an alias with its own signature",
        h ++ p("let b : %s = %s in %s.read(b.start)", s, a, a),
        "0",
      ),
      (
        "a choice of two",
        h
        ++ sealed("Other")
        ++ p(
             "let m = if true then %s else %s in m.read(m.start)",
             a,
             use("Other"),
           ),
        "0",
      ),
      (
        "an alias out of a block",
        h ++ p("let b = (let c = %s in c) in %s.read(b.start)", a, a),
        "0",
      ),
      (
        "a member out of a block",
        h
        ++ p(
             "let x = (%s = %s in %s.start) in %s.read(x)",
             bind("B"),
             a,
             b,
             a,
           ),
        "0",
      ),
      (
        "an alias in parentheses",
        h ++ p("let b = (%s) in %s.read(b.start)", a, a),
        "0",
      ),
      (
        "a function of a module",
        h
        ++ p("let f = fun (m : %s) -> m.read(m.next(m.start)) in f(%s)", s, a),
        "1",
      ),
      (
        "an alias of a parameter",
        h
        ++ p(
             "let f = fun (m : %s) -> let n = m in m.read(n.start) in f(%s)",
             s,
             a,
           ),
        "0",
      ),
      (
        "a module from a function",
        id ++ p("let r = id(%s) in let q = r in r.read(q.start)", a),
        "0",
      ),
      (
        "a module from a function, and its argument",
        id ++ p("let r = id(%s) in %s.read(r.start)", a, a),
        "0",
      ),
      ("a module without a name", id ++ p("id(%s).start + 1", a), "1"),
      (
        "a module in a tuple",
        h ++ p("let (b, n) = (%s, 1) in %s.read(b.start)", a, a),
        "0",
      ),
      (
        "a path in an annotation",
        h ++ p("let x : %s.T = %s.start in %s.read(x)", a, a, a),
        "0",
      ),
    ];
  };
  let cases = (what, ~bind, ~use, ~named) =>
    List.map(programs(~bind, ~use, ~named), ~f=((name, src, value)) =>
      runs(what ++ ": " ++ name, src, value)
    );
  let by_let = String.uncapitalize;
  List.concat([
    cases(
      "module, named",
      ~bind=x => "module " ++ x,
      ~use=Fn.id,
      ~named=true,
    ),
    cases(
      "module, in place",
      ~bind=x => "module " ++ x,
      ~use=Fn.id,
      ~named=false,
    ),
    cases(
      "let, named",
      ~bind=x => "let " ++ by_let(x),
      ~use=by_let,
      ~named=true,
    ),
    cases(
      "let, in place",
      ~bind=x => "let " ++ by_let(x),
      ~use=by_let,
      ~named=false,
    ),
  ]);
};

let counter = "type Counter = { type T = Int; let start : T; let read : T -> Int } in module A : Counter = { type T = Int; let start = 0; let read(n) = n } in ";
let two_orders = "type S1 = { type T = Bool; type U = Int; let x : U } in type S2 = { let x : Int; type U = Int; type T = Bool } in ";

let programs = [
  /* A type member is marked where it is defined otherwise than its signature
     says. Which was meant is not known, so the members after it may fit either. */
  test_case("a mismatched type member is marked once", `Quick, () =>
    List.iter(
      [
        "let m : { type T = Bool; let x : T } = { type T = Int; let x : T = 1 } in m.x",
        "let m : { type T = Bool; let x : T } = { type T = Int; let x = 1 } in m.x",
        "let m : { type T = Bool; let x : T } = { type T = Int; let x = true } in m.x",
        "let m : { type T = Bool; type U = [T]; let x : U } = { type T = Int; type U = [T]; let x : U = [1] } in m.x",
        "let m : { type T = Bool; let n : { type U = T } } = { type T = Int; let n = { type U = T } } in m",
      ],
      ~f=src =>
      check(
        bool,
        "one mark, at the definition of T, in " ++ src,
        true,
        switch (marks_of(src)) {
        | [ModuleTypeMemberMismatch({ name: "T", _ })] => true
        /* Any other marks, or none. */
        | _ => false
        },
      )
    )
  ),
  /* A module that a function takes has no name outside it, so the type of its
     member is unknown there. What is wrong then stops at the first cast. */
  runs(
    "a value of a type nobody can name stops where it is used",
    "module A = { type T = Int; let next : T -> T = fun n -> n + 1 } in let start = fun (m : { type T = ?; let start : T }) -> m.start in A.next(start({ type T = Bool; let start = true }))",
    "let u : ? = true in (u : Int) + 1",
  ),
  /* What stands where a label has to is read as a type all the same. */
  test_case("a signature in the place of a label", `Quick, () =>
    List.iter(
      [
        "type T = B.{} in 1",
        "type T(x) = B.{ let y : x } in 1",
        "type T = { let y : B.{} } in 1",
        "let y : B.{ type T = Int; let z : T } = 1 in y",
      ],
      ~f=src =>
      check(
        bool,
        "it is no label in " ++ src,
        true,
        marks_of(src)
        |> List.exists(
             ~f=
               fun
               | Mark.BadLabel(_)
               /* `{}` is one token. */
               | BadToken("{}") => true
               /* Whatever else is wrong. */
               | _ => false,
           ),
      )
    )
  ),
  one_mismatch(
    "a value of a type member's other type",
    counter ++ "A.read(true)",
  ),
  /* Members are paired by name before any two are compared, so their order says
     nothing, nor does it matter which one refers to which. */
  runs(
    "signatures with their members in another order",
    two_orders
    ++ "let there = fun (a : S1) -> (a : S2) in let back = fun (b : S2) -> (b : S1) in back(there({ type T = Bool; type U = Int; let x = 3 })).x",
    "3",
  ),
  one_mismatch(
    "a member that means its sibling, against one that does not",
    "type S1 = { type T = Bool; type U = T; let x : U } in type S2 = { type U = Int; type T = Bool; let x : U } in fun (a : S1) -> (a : S2)",
  ),
  one_mismatch(
    "a member that means its sibling, the other way",
    "type S1 = { type T = Bool; type U = T; let x : U } in type S2 = { type U = Int; type T = Bool; let x : U } in fun (b : S2) -> (b : S1)",
  ),
  /* The inner `a` is another binding than the outer, before a step and after
     (Evaluator.Stepper). */
  test_case("the variable of a typfun is a binding of its own", `Quick, () =>
    check(
      bool,
      "the branches do not fit",
      true,
      switch (
        marks_of(
          "let keep = typfun a -> fun (x : a) -> typfun a -> fun (y : a) -> if true then x else y in !keep@<Int>(1)@<Bool>(true)",
        )
      ) {
      | [NoMeet(_, _)] => true
      | _ => false
      },
    )
  ),
  runs(
    "the outer variable is still meant under the inner",
    "let keep = typfun a -> fun (x : a) -> typfun a -> fun (y : a) -> x in keep@<Int>(1)@<Bool>(true) + 1",
    "2",
  ),
  /* A path in a signature means the module beside it, in a module as well. */
  runs(
    "a path to a module of the same signature",
    "type MakeS(a) = { module I : { type T = a; let x : T }; let y : (Bool, I.T) } in let f = fun (p : MakeS(Int)) -> (p.y : (Bool, Int)) in f({ module I = { type T = Int; let x = 1 }; let y = (true, 2) })",
    "(true, 2)",
  ),
  one_mismatch(
    "a path to a module of the same signature, at another type",
    "type MakeS(a) = { module I : { type T = a; let x : T }; let y : (Bool, I.T) } in fun (p : MakeS(Int)) -> (p.y : (Bool, String))",
  ),
  runs(
    "a parameterized type in a module",
    "module P = { type Box(a, b) = (a, b); let swap = fun ((x, y) : Box(Int, Bool)) -> (y, x) } in let b : P.Box(Int, Bool) = (1, true) in P.swap(b)",
    "(true, 1)",
  ),
  one_mismatch(
    "a parameterized type in a module, at another argument",
    "module P = { type Box(a, b) = (a, b) } in fun (b : P.Box(Int, Bool)) -> (b : P.Box(Int, String))",
  ),
  runs(
    "a recursive parameterized type in a module",
    "module P = { type Tree(a) = + E + N(a, Tree(a)); let one : Tree(Int) = N(1, E) } in let t : P.Tree(Int) = P.one in case t | E => 0 | N(n, _) => n end",
    "1",
  ),
  /* The second parameter shows nowhere, so what it is does not matter. */
  runs(
    "a parameter that does not matter, through a module",
    counter
    ++ "module P = { module Inner = A; type Box(a, b) = + E + K(a, Box(a, b)) } in let b : P.Box(A.T, Int) = K(P.Inner.start, E) in case (b : P.Box(P.Inner.T, Bool)) | E => 7 | K(n, _) => n end",
    "0",
  ),
  one_mismatch(
    "a parameter that matters, through a module",
    "module P = { type Box(a, b) = + E + K(a, Box(a, b)) } in fun (b : P.Box(Int, Int)) -> (b : P.Box(Bool, Int))",
  ),
  runs(
    "a signature with a family as a member",
    "type S = { type Box(a) = (a, Int); let b : Box(Bool) } in module M : S = { type Box(a) = (a, Int); let b = (true, 1) } in let x : M.Box(Bool) = M.b in x",
    "(true, 1)",
  ),
  runs(
    "a path through a renaming alias",
    "module Stack = { type T = [Int]; let empty : T = [] } in type Handler = Stack.T -> Stack.T in let f : Handler = fun s -> s in f(1 :: Stack.empty)",
    "[1]",
  ),
  runs(
    "an alias of a module shares its types",
    "module Stack = { type T = [Int]; let empty : T = [] } in module Q = Stack in let s : Q.T = Stack.empty in 1 :: s",
    "[1]",
  ),
  runs(
    "a partly applied family",
    "type R(e, o) = + Er(e) + Good(o) in type SR = R(String, _) in let r : SR(Int) = Good(1) in case r | Er(_) => 0 | Good(n) => n end",
    "1",
  ),
  runs(
    "a family of one module as a member of another",
    "type P(a) = + L + R(a) in module M = { type T = P(Int); let x : T = R(1) } in let y : M.T = M.x in case y | L => 0 | R(n) => n end",
    "1",
  ),
  /* One name for a type variable and for a value beside it. */
  runs(
    "a polymorphic function's pair",
    "let f : poly a -> (a, Int) -> Int = typfun a -> fun (x, n) -> n in f@<Bool>(true, 2)",
    "2",
  ),
  /* The order of the members in the value does not matter. */
  runs(
    "a module where another order is expected",
    "type R = { let y : Int; let x : Int } in let f : R -> Int = fun m -> m.y in let r : { let x : Int; let y : Int } = { let x = 1; let y = 2 } in f(r)",
    "2",
  ),
];

/* A name used again for something else between where a type is written and where
   it is used: each `M.T`, `M` and `A` goes on meaning what it did there. */
let reused_names = {
  let known = (~between="", u) =>
    "module M = { type A = Int; type B = (A, [B]); let x : B = (0, []) } in "
    ++ between
    ++ "let known : M.B = M.x in let u : ? = "
    ++ u
    ++ " in let v = if true then u else known in let (n, _) = v in n + 1";
  [
    runs(
      "a path expected inside another module of its root's name",
      "module M = { type T = Int } in let x : M.T = module M = { type T = String } in let u : ? = 2 in if true then u else 1 in x + 1",
      "3",
    ),
    runs(
      "a type expected inside a module of its name",
      "type M = Int in let x : M = module M = { type T = String } in let u : ? = 2 in if true then u else 1 in x + 1",
      "3",
    ),
    one_mismatch(
      "a value that fits only the inner module's type",
      "module M = { type T = Int } in let x : M.T = module M = { type T = String } in let u : ? = \"hi\" in if true then u else \"bye\" in x + 1",
    ),
    runs(
      "a path that leaves its module's scope for another of that name",
      "module M = { type T = String } in let x = module M = { type T = Int } in (1 : M.T) in let u : ? = 2 in let v = if true then u else x in v + 1",
      "3",
    ),
    one_mismatch(
      "a path that leaves its module's scope means what it did",
      "let x = module M = { type T = Int } in (1 : M.T) in x ++ \"!\"",
    ),
    runs(
      "a member given to a family that is a signature with one of its name",
      "type F(b) = { type T = Int; let y : b } in let m : { type T = Bool; let x : F(T) } = { type T = Bool; let x = { type T = Int; let y = true } } in m.x.y && true",
      "true",
    ),
    runs(
      "such a member at the cast of a function's argument",
      "type F(b) = { type T = Int; let y : b } in let f = fun (m : { type T = Bool; let x : F(T) }) -> m in let u : ? = { type T = Bool; let x = { type T = Int; let y = true } } in f(u).x.y && true",
      "true",
    ),
    runs(
      "a recursive member beside another type of its sibling's name",
      known(~between="type A = String in ", "(1, [])"),
      "2",
    ),
    runs(
      "what does not fit a recursive member fails at its cast",
      known("(\"not an int\", [])"),
      "let u : ? = \"not an int\" in (u : Int) + 1",
    ),
  ];
};

let shown_paths = [
  /* A path in a signature is kept as it was written where its root is in
     scope. */
  test_case(
    "a path in a signature keeps its name",
    `Quick,
    () => {
      let map =
        statics(
          parse_exp(
            "module N = { type T = Int } in fun (m : { type T = N.T; let y : T }) -> m",
          ),
        );
      let shown =
        Id.Map.data(map)
        |> List.filter_map(~f=(info: Info.t) =>
             switch (info) {
             | InfoExp({ user_term: { term: Var("m"), _ }, elab_syn_ty, _ }) =>
               Some(Typ.pretty_print(elab_syn_ty))
             | _ => None
             }
           );
      check(
        list(string),
        "the parameter's type",
        ["{ type T = N.T; let y : T }"],
        shown,
      );
    },
  ),
  /* The alias's name is not in scope outside, so the path is read there as
     the member, not as a path into the whole signature. */
  test_case(
    "a path into an alias is the member it names where the alias ends",
    `Quick,
    () =>
    List.iter(
      ~f=
        ((program, expected)) =>
          check(
            option(string),
            program,
            Some(expected),
            type_of(parse_exp(program)) |> Option.map(~f=Typ.pretty_print),
          ),
      [
        ("type S = { type T = [Int] } in fun x : S..T -> x", "[Int] -> [Int]"),
        ("type P = (a=Int, b=Bool) in fun x : P..a -> x", "Int -> Int"),
        (
          "type S = { module M : { type T = Int } } in fun x : [S..M..T] -> x",
          "[Int] -> [Int]",
        ),
        (
          "type S = { type T = Int } in type R = { type U = [S..T] } in fun x : R..U -> x",
          "[Int] -> [Int]",
        ),
        (
          "type S(a) = { type T = [a] } in fun x : S(Int)..T -> x",
          "[Int] -> [Int]",
        ),
        (
          "{ type S = { type T = [Int] }; let f = fun x : S..T -> x; type S = Int }",
          "{ let f : [Int] -> [Int]; type S = Int }",
        ),
        (
          "{ type S = { type T = [Int] }; let f = fun x : S..T -> x }",
          "{ type S = { type T = [Int] }; let f : (S..T) -> S..T }",
        ),
      ],
    )
  ),
];

/* ==================== Laws of the comparison of signatures ==================== */

/* What a type is, once every name in it is replaced by what it means. */
type meaning =
  | Unknown
  | Int
  | Bool
  | List(meaning)
  | Pair(meaning, meaning);

/* A signature by what its members are. All of a triple have the same members, so
   that they differ only in what those are. [family]: a parameterized type. */
type family =
  | Id
  | Twice;
type signature_meaning = {
  types: list((string, meaning)),
  values: list((string, meaning)),
  family,
  inner: (meaning, meaning),
};

let rec consistent = (a: meaning, b: meaning) =>
  switch (a, b) {
  | (Unknown, _)
  | (_, Unknown)
  | (Int, Int)
  | (Bool, Bool) => true
  | (List(a), List(b)) => consistent(a, b)
  | (Pair(a1, a2), Pair(b1, b2)) =>
    consistent(a1, b1) && consistent(a2, b2)
  | (Int | Bool | List(_) | Pair(_, _), _) => false
  };

let consistent_signatures = (a, b) =>
  List.for_all2_exn(
    a.types @ a.values, b.types @ b.values, ~f=((_, a), (_, b)) =>
    consistent(a, b)
  )
  && Poly.equal(a.family, b.family)
  && consistent(fst(a.inner), fst(b.inner))
  && consistent(snd(a.inner), snd(b.inner));

let rec gen_meaning = (~unknown, fuel, rs): meaning => {
  let sub = () => gen_meaning(~unknown, fuel - 1, rs);
  switch (fuel <= 0 ? below(2, rs) : below(5, rs)) {
  | _ when unknown && below(6, rs) == 0 => Unknown
  | 0 => Int
  | 1 => Bool
  | 2 => List(sub())
  | 3 => Pair(sub(), sub())
  | _ => List(Int)
  };
};

let gen_signature = (~unknown, rs) => {
  let one = () => gen_meaning(~unknown, 2, rs);
  {
    types: List.map(["T", "U", "V"], ~f=x => (x, one())),
    values: List.map(["x", "y"], ~f=x => (x, one())),
    family: coin(rs) ? Id : Twice,
    inner: (one(), one()),
  };
};

/* The same, or with one member something else. */
let vary = (~unknown, s, rs) => {
  let one = () => gen_meaning(~unknown, 2, rs);
  let at = (x, ms) =>
    List.map(ms, ~f=((y, m)) => (y, String.equal(x, y) ? one() : m));
  switch (below(8, rs)) {
  | 0 => {
      ...s,
      types: at("T", s.types),
    }
  | 1 => {
      ...s,
      types: at("V", s.types),
    }
  | 2 => {
      ...s,
      values: at("x", s.values),
    }
  | 3 => {
      ...s,
      inner: (fst(s.inner), one()),
    }
  | 4 => {
      ...s,
      family: coin(rs) ? Id : Twice,
    }
  | _ => s
  };
};

/* A meaning as a type: by a name in scope that means it, or by its parts.
   [family]: what the family in scope is, if one is. */
let rec write = (~names, ~family, m: meaning, rs): string => {
  let sub = m => write(~names, ~family, m, rs);
  let named =
    List.filter_map(names, ~f=((x, m')) =>
      Poly.equal(m, m') ? Some(x) : None
    );
  switch (family, m) {
  | _ when !List.is_empty(named) && below(4, rs) > 0 => pick(named, rs)
  | (Some((f, Id)), m) when below(6, rs) == 0 =>
    Printf.sprintf("%s(%s)", f, sub(m))
  | (Some((f, Twice)), Pair(a, b)) when Poly.equal(a, b) && coin(rs) =>
    Printf.sprintf("%s(%s)", f, sub(a))
  | (_, Unknown) => "?"
  | (_, Int) => "Int"
  | (_, Bool) => "Bool"
  | (_, List(a)) => Printf.sprintf("[%s]", sub(a))
  | (_, Pair(a, b)) => Printf.sprintf("(%s, %s)", sub(a), sub(b))
  };
};

/* Values see the preceding lines. Write a type by earlier names in
   the model's dependency order, even if they come later in the text.
   This keeps the meaning chosen for each member independently. */
let write_signature = (~outer, s: signature_meaning, rs): string => {
  let items =
    List.map(s.types, ~f=((x, m)) => `Type((x, m)))
    @ List.map(s.values, ~f=((x, m)) => `Value((x, m)))
    @ [`Family, `Inner];
  let shadow = (x, m, names) => [
    (x, m),
    ...List.filter(names, ~f=((y, _)) => !String.equal(x, y)),
  ];
  /* I.T can also name an earlier type. Include it in the dependency
     order so a forward reference cannot introduce a cycle through I. */
  let order =
    QCheck.Gen.shuffle_list([("I.T", fst(s.inner)), ...s.types], rs);
  let earlier = x =>
    List.take_while(order, ~f=((y, _)) => !String.equal(x, y));
  let dependencies = (x, names) =>
    List.filter(earlier(x), ~f=((y, _)) =>
      !String.equal(y, "I.T")
      || List.Assoc.mem(names, y, ~equal=String.equal)
    )
    @ List.filter(names, ~f=((y, _)) =>
        !List.Assoc.mem(order, y, ~equal=String.equal)
      );
  let (_, written) =
    List.fold_map(
      QCheck.Gen.shuffle_list(items, rs),
      ~init=(outer, None),
      ~f=((names, family), item) => {
        let say = m => write(~names, ~family, m, rs);
        switch (item) {
        | `Type(x, m) => (
            (shadow(x, m, names), family),
            Printf.sprintf(
              "type %s = %s",
              x,
              write(
                ~names=dependencies(x, names),
                ~family=Some(("F", s.family)),
                m,
                rs,
              ),
            ),
          )
        | `Value(x, m) => (
            (names, family),
            Printf.sprintf("let %s : %s", x, say(m)),
          )
        | `Family => (
            (names, Some(("F", s.family))),
            switch (s.family) {
            | Id => "type F(a) = a"
            | Twice => "type F(a) = (a, a)"
            },
          )
        | `Inner =>
          let (t, v) = s.inner;
          let usable =
            List.filter(names, ~f=((x, _)) =>
              !String.equal(x, "T")
              && (
                !List.Assoc.mem(s.types, x, ~equal=String.equal)
                || List.Assoc.mem(earlier("I.T"), x, ~equal=String.equal)
              )
            );
          let def = write(~names=usable, ~family, t, rs);
          let inner_names = shadow("T", t, names);
          (
            (shadow("I.T", t, names), family),
            Printf.sprintf(
              "module I : { type T = %s; let v : %s }",
              def,
              write(~names=inner_names, ~family, v, rs),
            ),
          );
        };
      },
    );
  let pair = ["type Even = (T, [Odd])", "type Odd = (U, [Even])"];
  let pair = coin(rs) ? pair : List.rev(pair);
  "{ " ++ String.concat(~sep="; ", pair @ written) ++ " }";
};

type triple = {
  meanings: list(signature_meaning),
  source: string,
};

let gen_triple = (~unknown, rs): triple => {
  let outer = [("T", List(Int)), ("O", Bool), ("U", Pair(Int, Int))];
  let a = gen_signature(~unknown, rs);
  let b = vary(~unknown, a, rs);
  let c = vary(~unknown, b, rs);
  let meanings = [a, b, c];
  {
    meanings,
    source:
      "type T = [Int] in type O = Bool in type U = (Int, Int) in "
      ++ String.concat(
           List.map2_exn(["A", "B", "C"], meanings, ~f=(x, s) =>
             Printf.sprintf(
               "type %s = %s in ",
               x,
               write_signature(~outer, s, rs),
             )
           ),
         ),
  };
};

/* What is under the type aliases of a program. */
let rec body = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | TyAlias(_, _, e) => body(e)
  /* Any other form is what they are over. */
  | _ => e
  };

let compares_by_meaning = (~unknown, name) =>
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    name,
    QCheck.make(gen_triple(~unknown), ~print=t => t.source),
    ({ meanings, source }) => {
      let program = parse_exp(source ++ "0");
      let ctx =
        Info.ctx_of(
          Id.Map.find_exn(statics(program), Exp.rep_id(body(program))),
        );
      let named =
        List.map2_exn(["A", "B", "C"], meanings, ~f=(x, m) =>
          (
            x,
            Typ.resolve_vars(ctx, Var(TyVar.of_written(x)) |> Typ.temp),
            m,
          )
        );
      List.for_all(named, ~f=((x, a, ma)) =>
        List.for_all(
          named,
          ~f=((y, b, mb)) => {
            let expected = consistent_signatures(ma, mb);
            if (!Bool.equal(Typ.is_consistent(ctx, a, b), expected)) {
              QCheck.Test.fail_reportf(
                "%s and %s are %s",
                x,
                y,
                expected ? "consistent" : "not consistent",
              );
            };
            /* What the two say together is consistent with each. */
            switch (Typ.meet(ctx, a, b)) {
            | None => !expected
            | Some(met) =>
              Typ.is_consistent(ctx, met, a)
              && Typ.is_consistent(ctx, b, met)
            };
          },
        )
      );
    },
  );

let laws =
  List.concat([
    /* Without a `?`, types that are consistent are equal, and being equal does
       not depend on the side, and goes from one to the next: that they are
       compared by what they mean says both. */
    compares_by_meaning(
      ~unknown=false,
      "signatures are equal if their members mean the same",
    ),
    compares_by_meaning(
      ~unknown=true,
      "signatures with holes are consistent if their members are",
    ),
  ]);

/* ==================== An edit changes no type it has nothing to do with ==================== */

/* An item of a program, with its ids. [uses]: the names it mentions, [defines]:
   the one it binds. */
type item = {
  exp: Exp.t,
  src: string,
  uses: list(string),
  defines: string,
};

let item = (~uses, ~defines, src): item => {
  exp: parse_exp(src ++ " in 0"),
  src,
  uses,
  defines,
};

/* [item]'s binding, over [body]. */
let over = (body: Exp.t, item: item): Exp.t => {
  let term: Exp.term =
    switch (item.exp.term) {
    | TyAlias(tp, ty, _) => TyAlias(tp, ty, body)
    | Let(p, def, _) => Let(p, def, body)
    | ModuleExp(mp, def, _) => ModuleExp(mp, def, body)
    | _ => failwith("an item binds a name")
    };
  {
    ...item.exp,
    term,
  };
};

let program = (items: list(item)): Exp.t =>
  List.fold_right(items, ~init=parse_exp("0"), ~f=(item, body) =>
    over(body, item)
  );

let type_names = ["T", "U", "V"];
let module_names = ["M", "N"];
let value_names = ["x", "y"];

/* A type written with names in or out of scope, and the names in it. */
let rec gen_typ = (fuel, rs): (string, list(string)) => {
  let two = form => {
    let (a, xs) = gen_typ(fuel - 1, rs);
    let (b, ys) = gen_typ(fuel - 1, rs);
    (form(a, b), xs @ ys);
  };
  switch (fuel <= 0 ? below(4, rs) : below(8, rs)) {
  | 0 => ("Int", [])
  | 1 =>
    let m = pick(module_names, rs);
    (m ++ ".T", [m]);
  | 2
  | 3 =>
    let x = pick(type_names, rs);
    (x, [x]);
  | 4 => two((a, b) => Printf.sprintf("(%s, %s)", a, b))
  | 5 => two((a, b) => Printf.sprintf("(%s -> %s)", a, b))
  | 6 =>
    let (a, xs) = gen_typ(fuel - 1, rs);
    ("F(" ++ a ++ ")", ["F", ...xs]);
  /* A type's own binder, written like a definition. */
  | _ =>
    let (a, xs) = gen_typ(fuel - 1, rs);
    let x = pick(type_names, rs);
    (
      Printf.sprintf("(poly %s -> (%s, %s))", x, x, a),
      List.filter(xs, ~f=y => !String.equal(x, y)),
    );
  };
};

let gen_definition = (rs): item => {
  let (ty, uses) = gen_typ(2, rs);
  switch (below(6, rs)) {
  | 0 =>
    let x = pick(type_names, rs);
    item(
      ~uses=List.filter(uses, ~f=y => !String.equal(x, y)),
      ~defines=x,
      Printf.sprintf("type %s = + Leaf + Node(%s, %s)", x, x, ty),
    );
  | 1 => item(~uses, ~defines="F", Printf.sprintf("type F(a) = (a, %s)", ty))
  | 2 =>
    let m = pick(module_names, rs);
    item(
      ~uses,
      ~defines=m,
      Printf.sprintf("module %s = { type T = %s; let v : T = ? }", m, ty),
    );
  | _ =>
    let x = pick(type_names, rs);
    /* One that mentions itself is recursive, whatever is above. */
    item(
      ~uses=List.filter(uses, ~f=y => !String.equal(x, y)),
      ~defines=x,
      Printf.sprintf("type %s = %s", x, ty),
    );
  };
};

let gen_value = (rs): item => {
  let x = pick(value_names, rs);
  let y = pick(value_names, rs);
  let (ty, uses) = gen_typ(2, rs);
  switch (below(5, rs)) {
  | 0 =>
    let a = pick(type_names, rs);
    item(
      ~uses=List.filter(uses, ~f=y => !String.equal(a, y)),
      ~defines=x,
      Printf.sprintf(
        "let %s = typfun %s -> fun (z : (%s, %s)) -> z",
        x,
        a,
        a,
        ty,
      ),
    );
  | 1 =>
    item(
      ~uses=[y],
      ~defines=x,
      Printf.sprintf("let %s = fun z -> (z, %s)", x, y),
    )
  | 2 =>
    item(
      ~uses=List.filter(uses, ~f=y => !String.equal("T", y)) @ [y],
      ~defines=x,
      Printf.sprintf(
        "let %s = { type T = Bool; let v : (T, %s) = ?; let w = (v, %s) }",
        x,
        ty,
        y,
      ),
    )
  | 3 =>
    let m = pick(module_names, rs);
    item(~uses=[m], ~defines=x, Printf.sprintf("let %s = %s.v", x, m));
  | _ => item(~uses, ~defines=x, Printf.sprintf("let %s : %s = ?", x, ty))
  };
};

type edit = {
  /* Where the edit is, among the items. */
  at: int,
  before: list(item),
  after: list(item),
};

let gen_edit = (rs): edit => {
  let before =
    List.init(4 + below(6, rs), ~f=_ =>
      below(5, rs) < 3 ? gen_definition(rs) : gen_value(rs)
    );
  let at = below(List.length(before), rs);
  let (above, below_) = List.split_n(before, at);
  let after =
    switch (below(4, rs), below_) {
    /* A definition added, often of a name already used. */
    | (0 | 1, _)
    | (_, []) => above @ [gen_definition(rs)] @ below_
    /* One deleted. */
    | (2, [_, ...rest]) => above @ rest
    /* One changed, or renamed. */
    | (_, [_, ...rest]) => above @ [gen_definition(rs)] @ rest
    };
  {
    at,
    before,
    after,
  };
};

/* The items that [items] depends on, one list for each, itself in front: an
   item is meant by the id of its term. A name nothing defines is its own. */
let dependencies = (items: list(item)): Id.Map.t(list(string)) =>
  List.fold(
    items,
    ~init=(Id.Map.empty, String.Map.empty),
    ~f=((deps, scope), item) => {
      let id = Exp.rep_id(item.exp);
      let of_uses =
        List.concat_map(item.uses, ~f=x =>
          switch (Map.find(scope, x)) {
          | Some(deps) => deps
          | None => ["nothing defines " ++ x]
          }
        );
      let all =
        [Id.show(id), ...of_uses]
        |> List.dedup_and_sort(~compare=String.compare);
      (
        Id.Map.set(deps, ~key=id, ~data=all),
        Map.set(scope, ~key=item.defines, ~data=all),
      );
    },
  )
  |> fst;

/* Every type statics stores in an item, by the node and what it is there. Each
   is given with all the names in it, as it is stored: names that differ and
   mean the same would count as a change. */
let stored = (map: Statics.Map.t, item: item): list((string, string)) => {
  let ids = ref([]);
  let note = id => ids := [id, ...ids^];
  ignore(
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          note(Exp.rep_id(e));
          cont(e);
        },
      ~f_pat=
        (cont, p) => {
          note(Pat.rep_id(p));
          cont(p);
        },
      ~f_typ=
        (cont, t) => {
          note(Typ.rep_id(t));
          cont(t);
        },
      /* The body it was parsed with is not in the program. */
      over(Exp.fresh(EmptyHole), item),
    ),
  );
  let own = Exp.rep_id(item.exp);
  let show = (ty: Typ.t) => {
    let names = ref([]);
    ignore(
      Typ.map_term(
        ~f_typ=
          (cont, ty: Typ.t) => {
            switch (Typ.written_term(ty)) {
            | Var(x) => names := [TyVar.show(x), ...names^]
            /* Only a variable has a name. */
            | _ => ()
            };
            cont(ty);
          },
        ~f_tpat=
          (cont, tp) => {
            TPat.tyvar_of_utpat(tp)
            |> Option.iter(~f=x => names := [TyVar.show(x), ...names^]);
            cont(tp);
          },
        ty,
      ),
    );
    String.concat(~sep=" ", [Typ.pretty_print(ty), ...names^]);
  };
  List.concat_map(ids^, ~f=id =>
    switch (Id.equal(id, own) ? None : Id.Map.find(map, id)) {
    | Some(InfoExp({ ana, syn_ty, elab_syn_ty, _ })) => [
        (Id.show(id) ++ " ana", show(ana)),
        (Id.show(id) ++ " syn", show(syn_ty)),
        (Id.show(id) ++ " elab", show(elab_syn_ty)),
      ]
    | Some(InfoPat({ ana, syn_ty, ty, _ })) => [
        (Id.show(id) ++ " ana", show(ana)),
        (Id.show(id) ++ " syn", show(syn_ty)),
        (Id.show(id) ++ " ty", show(ty)),
      ]
    | Some(_)
    | None => []
    }
  );
};

let compare_edit = ({ before, after, at }) => {
  let compared = ref(false);
  let map_before = statics(program(before));
  let map_after = statics(program(after));
  let deps_before = dependencies(before);
  let deps_after = dependencies(after);
  List.iteri(
    before,
    ~f=(i, item) => {
      let id = Exp.rep_id(item.exp);
      switch (Id.Map.find(deps_before, id), Id.Map.find(deps_after, id)) {
      | (Some(b), Some(a)) when List.equal(String.equal, a, b) =>
        List.iter2_exn(
          stored(map_before, item),
          stored(map_after, item),
          ~f=((where, b), (_, a)) => {
            /* On insertion the old item at [at] now follows the edit.
               On deletion or replacement it has no matching id. */
            if (i >= at) {
              compared := true;
            };
            if (!String.equal(b, a)) {
              QCheck.Test.fail_reportf(
                "in %s, %s: %s became %s",
                item.src,
                where,
                b,
                a,
              );
            };
          },
        )
      /* Deleted, or it depends on the edit. */
      | _ => ()
      };
    },
  );
  compared^;
};
let edit_coverage =
  Alcotest.test_case(
    "an independent alias with no stored types contributes no comparison",
    `Quick,
    () => {
      let a = item(~uses=[], ~defines="A", "type A=Int");
      let b = item(~uses=[], ~defines="B", "type B=Bool");
      let extra = item(~uses=[], ~defines="T", "type T=String");
      let compared = tail =>
        compare_edit({
          before: [a, tail],
          after: [extra, a, tail],
          at: 0,
        });
      Alcotest.(check(bool))("alias only", false, compared(b));
      Alcotest.(check(bool))(
        "stored value",
        true,
        compared(item(~uses=[], ~defines="x", "let x=1")),
      );
    },
  );
let edits = {
  let below =
    QuickAndSlow.aim(
      ~minimum=76,
      "compared a stored type in an independent later item",
    );
  QuickAndSlow.law(
    ~quick=4,
    ~aims=[below],
    ~count=150,
    "an edit of a type definition changes no stored type of an item that does not depend on it",
    QCheck.make(
      gen_edit,
      ~print=({ before, after, _ }) => {
        let lines = items =>
          String.concat(List.map(items, ~f=i => i.src ++ " in\n"));
        "before:\n" ++ lines(before) ++ "after:\n" ++ lines(after);
      },
    ),
    edit => {
      if (compare_edit(edit)) {
        QuickAndSlow.reach(below);
      };
      true;
    },
  );
};

let tests = (
  "Statics.TypeSites",
  List.concat([
    design_programs,
    programs,
    reused_names,
    shown_paths,
    laws,
    edits,
    [edit_coverage],
  ]),
);
