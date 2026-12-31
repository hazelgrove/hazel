/* A comparison remembers what it was asked, and a meet what it is making. An answer
   may be used again only where everything that it depends on is the same. */
open Language;
module Laws = Test_ModuleNameLaws;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

/* The types of two results of one function are one just if its arguments are: here
   [T] is Int at some arguments and Bool at the others. */
let things = "type S = {type T; let v : T; let eat : T -> Int} in\n";
let int_or_bool = condition =>
  fmt(
    "if %s then {type T = Int; let v = 1; let eat = fun x -> x + 1} else {type T = Bool; let v = true; let eat = fun x -> if x then 1 else 0}",
    condition,
  );

let refused = (name, source) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(
      check(
        bool,
        source ++ "\nis refused",
        true,
        !List.is_empty(Laws.check(source).errors),
      )
    )
  );
let runs = (name, source, value) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(string, source, value, Laws.value(Laws.clean(source))))
  );

let is_accepted = (name, source) =>
  Alcotest.test_case(name, `Quick, () =>
    ignore(Laws.clean(source): Laws.checked)
  );

/* ==================== Literals ==================== */

let at_floats = (~below, x, y) =>
  things
  ++ fmt(
       "let f : Float -> S = fun x -> %s in\n",
       int_or_bool("x <. " ++ below),
     )
  ++ fmt("f(%s).eat(f(%s).v)", x, y);

let literals = [
  refused(
    "two floats that agree in 12 digits are two arguments",
    at_floats(
      ~below="0.12345678901235",
      "0.1234567890123",
      "0.1234567890124",
    ),
  ),
  refused(
    "two floats are two arguments",
    at_floats(~below="0.15", "0.1", "0.2"),
  ),
  runs(
    "one float is one argument",
    at_floats(~below="0.15", "0.1234567890123", "0.1234567890123"),
    "2",
  ),
];

/* Often near to each other, as only then a key can take them for one. */
let gen_literals: Gen.t((Atom.t, Atom.t)) = {
  open Gen;
  let float = {
    let* x =
      oneof([
        oneof_list([0.0, (-0.0), Float.nan, Float.infinity, 1e15, 0.1]),
        float,
      ]);
    let+ next = int_range(-1, 1);
    next == 0
      ? x : next > 0 ? Float.one_ulp(`Up, x) : Float.one_ulp(`Down, x);
  };
  let one =
    oneof([
      map(x => Atom.Float(x), float),
      map(n => Atom.Int(Util.Bigint.of_int(n)), int_range(-2, 2)),
      map(n => Atom.Nat(Util.Bigint.of_int(n)), int_range(0, 2)),
      map(n => Atom.SInt(n), int_range(-2, 2)),
      map(b => Atom.Bool(b), bool),
      map(s => Atom.String(s), oneof_list(["", "0", "true", "1"])),
    ]);
  let beside = (a: Atom.t) =>
    switch (a) {
    | Float(x) =>
      oneof_list([a, Atom.Float(Float.one_ulp(`Up, x)), Atom.Float(-. x)])
    | Int(_)
    | Nat(_)
    | SInt(_)
    | Bool(_)
    | String(_) => one
    };
  let* a = one;
  let+ b = oneof([beside(a), one]);
  (a, b);
};
let literal_law =
  QuickAndSlow.law(
    ~quick=100,
    ~count=2000,
    "Two literals are one argument just if they are equal",
    QCheck.make(
      ~print=
        ((a, b)) =>
          fmt("%s and %s", Atom.to_literal(a), Atom.to_literal(b)),
      gen_literals,
    ),
    ((a, b)) => {
      let path = a => Typ.temp(Path(Literal(a)));
      switch (Compare.paths(Ctx.empty, path(a), path(b))) {
      | Yes(_) => Atom.equal(a, b)
      | No => !Atom.equal(a, b)
      | Stopped => false
      };
    },
  );

/* ==================== Two signatures in one question ==================== */

/* [T] is `f(a).T` in the first of two signatures and `f(b).T` in the second. These are
   one type where [a] and [b] have a type of one value, and in no other. */
let show_things = "type S = {type T; let v : T; let show : T -> Int} in\n";
let f_and_g =
  show_things
  ++ "let f : () -> S = fun u -> {type T = Int; let v = 1; let show = fun x -> x} in\n"
  ++ "let g : Int -> S = fun i -> if i == 1 then {type T = Int; let v = 1; let show = fun x -> x} else {type T = Bool; let v = true; let show = fun x -> if x then 1 else 0} in\n";
let of_units = x => fmt("{let a : (); let b : (); let x : f(%s).T}", x);
let of_ints = x => fmt("{let a : Int; let b : Int; let x : g(%s).T}", x);
let two_signatures = (first, second) =>
  f_and_g
  ++ fmt(
       "type A = (%s, %s) in\ntype B = (%s, %s) in\nlet h : A -> B = fun p -> p in\n",
       first("a"),
       second("a"),
       first("b"),
       second("b"),
     );
let fields = "(x=a.x, y=a.y)";
let two_tuples = (~second, written) =>
  "type S = {type T; let v : T} in\n"
  ++ "let f : (x=Int, y=Int) -> S = fun u -> {type T = Int; let v = 1} in\n"
  ++ "let g : ? -> S = fun i -> {type T = Bool; let v = true} in\n"
  ++ (
       ((of_first, of_second)) =>
         fmt(
           "let h : (%s, %s) -> (%s, %s) = fun p -> p in h",
           of_first("a"),
           of_second("a"),
           of_first(written),
           of_second(written),
         )
     )((
       fmt("{let a : (x=Int, y=Int); let x : f(%s).T}"),
       fmt("{let a : %s; let x : g(%s).T}", second),
     ));

/* What was asked is remembered from the 50th head on. */
let many = String.concat(~sep=", ", List.init(60, ~f=_ => "Int"));
let in_a_long_one = (~second, x, y) => {
  let part = (kind, x) =>
    fmt("{let a : %s; let b : %s; let x : [f(%s).T]}", kind, kind, x);
  let whole = x =>
    fmt("(%s, %s, %s)", many, part("()", x), part(second, x));
  "type S = {type T; let v : T} in\n"
  ++ "let f : ? -> S = fun u -> {type T = Int; let v = 1} in\n"
  ++ fmt("let h : %s -> %s = fun p -> p in 1", whole(x), whole(y));
};

let signatures = [
  refused(
    "a member is not taken for another as those of a signature before were one",
    two_signatures(of_units, of_ints)
    ++ "let p : A = ({let a = (); let b = (); let x = f(a).v}, {let a = 1; let b = 2; let x = g(a).v}) in\n"
    ++ "let (_, w) = h(p) in g(w.b).show(w.x)",
  ),
  refused(
    "nor with the signatures in the other order",
    two_signatures(of_ints, of_units) ++ "h",
  ),
  refused(
    "a tuple with an entry more is not its first entries",
    two_tuples(~second="(x=Int, y=Int, z=Int)", fields),
  ),
  refused("nor in a long question", in_a_long_one(~second="Int", "a", "b")),
  runs(
    "a long question with two members of one value",
    in_a_long_one(~second="()", "a", "b"),
    "1",
  ),
  runs(
    "two members of one value are one in each signature",
    two_signatures(of_units, of_units)
    ++ "let p : A = ({let a = (); let b = (); let x = f(a).v}, {let a = (); let b = (); let x = f(a).v}) in\n"
    ++ "let (_, w) = h(p) in f(w.b).show(w.x)",
    "1",
  ),
];

/* ==================== A meet inside of its own signature ==================== */

/* Both come back at the abstract type of each signature inside. With `?` in two places
   neither says all that the other does, so a meet is made. */
let two_families = (~n, ~of_family) => {
  let family = (name, p, q) =>
    fmt(
      "type %s(a) = {type T; let v : a; let p : %s; let q : %s; let eat : T -> Int; %s : %s} in\n",
      name,
      p,
      q,
      n,
      of_family(name),
    );
  family("D1", "Int", "?") ++ family("D2", "?", "Int");
};
let modules = two_families(~n="module N", ~of_family=fmt("%s(T)"));
let functions = two_families(~n="let n", ~of_family=fmt("() -> %s(T)"));
let either = "fun (c : Bool, a : D1(Int), b : D2(Int)) -> let r = if c then a else b in\n";
/* [T] is Int, then Bool in the signature inside, and then a value of that. */
let made_of_functions =
  functions
  ++ "let again : () -> D1(Bool) = fun u -> again(u) in\n"
  ++ "let a : D1(Int) = {type T = Int; let v = 1; let p = 1; let q = 1; let eat = fun x -> x + 1; let n = fun u -> {type T = Bool; let v = 1; let p = 1; let q = 1; let eat = fun x -> if x then 1 else 0; let n = fun u -> {type T = Bool; let v = true; let p = 1; let q = 1; let eat = fun x -> if x then 1 else 0; let n = again } } } in\n"
  ++ "let stop : () -> D2(Int) = fun u -> stop(u) in\n"
  ++ "let r = if true then a else stop(()) in let r1 = r.n(()) in let r2 = r1.n(()) in\n";
let meets = [
  refused(
    "a type of the module inside is not that of the one around it",
    modules ++ either ++ "r.eat(r.N.N.v)",
  ),
  refused(
    "nor behind a function",
    functions
    ++ either
    ++ "let r1 = r.n(()) in let r2 = r1.n(()) in r.eat(r2.v)",
  ),
  refused("nor with values", made_of_functions ++ "r.eat(r2.v)"),
  runs(
    "it is the type of the module inside",
    made_of_functions ++ "r1.eat(r2.v)",
    "1",
  ),
  is_accepted(
    "the same of a member",
    modules ++ either ++ "r.N.eat(r.N.N.v)",
  ),
];

let tests = (
  "Statics: remembered questions",
  List.concat([literals, signatures, meets, literal_law]),
);
