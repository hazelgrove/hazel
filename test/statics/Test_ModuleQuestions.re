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

let tests = ("Statics: remembered questions", literals @ literal_law);
