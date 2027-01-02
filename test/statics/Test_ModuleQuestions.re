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
let padding = make => List.init(60, ~f=_ => make());
let many = String.concat(~sep=", ", padding(() => "Int"));
let in_a_long_one = (~second, x, y) => {
  let part = (kind, x) =>
    fmt("{let a : %s; let b : %s; let x : [f(%s).T]}", kind, kind, x);
  let whole = x =>
    fmt("(%s, %s, %s)", many, part("()", x), part(second, x));
  "type S = {type T; let v : T} in\n"
  ++ "let f : ? -> S = fun u -> {type T = Int; let v = 1} in\n"
  ++ fmt("let h : %s -> %s = fun p -> p in 1", whole(x), whole(y));
};

/* An argument of an unknown type is told by the input of the function, which here is a
   member of each signature. */
let functions_in_a_long_one = (~second, x, y) => {
  let part = (input, x) =>
    fmt("{let f : %s -> S; let x : [f(%s).T]}", input, x);
  let whole = x =>
    fmt("(%s, %s, %s)", many, part("()", x), part(second, x));
  "type S = {type T; let v : T} in\n"
  ++ "let a : ? = () in let b : ? = () in\n"
  ++ fmt("let h : %s -> %s = fun p -> p in 1", whole(x), whole(y));
};

/* Two arguments may coincide at the first domain only. The result
   comparison in the second arrow must use its own domain. */
let at_parameter = (kind, x) =>
  fmt(
    "(p:{let a:%s; let b:%s; let f:%s -> S}) -> [p.f(p.%s).T]",
    kind,
    kind,
    kind,
    x,
  );
let at_two_domains = second => {
  let whole = x =>
    fmt(
      "(%s, %s, %s)",
      many,
      at_parameter("()", x),
      at_parameter(second, x),
    );
  things
  ++ fmt("let h : %s -> %s = fun p -> p in 1", whole("a"), whole("b"));
};

let signatures = [
  refused(
    "a function of a signature is not taken for that of one before",
    functions_in_a_long_one(~second="Int", "a", "b"),
  ),
  runs(
    "two functions of one input",
    functions_in_a_long_one(~second="()", "a", "b"),
    "1",
  ),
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
  refused(
    "the arguments can differ in the second arrow",
    at_two_domains("Int"),
  ),
  runs(
    "both arrows have arguments of a single value",
    at_two_domains("()"),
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

/* ==================== Laws on random types ==================== */

/* What two members [a] and [b] of a signature are. One argument is another by its type
   for some of these: `()` has one value, and `(x=a.x, y=a.y)` is [a] or not. */
type kind =
  | Unit
  | Number
  | Two_fields
  | Three_fields;
type arg =
  | A
  | B
  | Fields_of_a;
type family =
  | D
  | E;
/* Each `Sig` binds [a], [b] and an abstract [T] of its own. */
type ty =
  | Int
  | Bool
  | Hole
  | Own
  | Made_from(arg)
  | List(ty)
  | Pair(ty, ty)
  | Arrow(ty, ty)
  | From_parameter(kind, bool)
  | Use(family, ty)
  | Sig(kind, list(ty));

/* `D(t)` and `E(t)` have their `?` in other places, so their meet is a type of its
   own, and each comes back at its own abstract type. */
let families = {
  let family = (name, p, q) =>
    fmt(
      "type %s(t) = {type T; let v : t; let p : %s; let q : %s; let n : () -> %s(T)} in\n",
      name,
      p,
      q,
      name,
    );
  "type S = {type T; let v : T} in\n"
  ++ "let f : ? -> S = fun u -> {type T = Int; let v = 1} in\n"
  ++ family("D", "Int", "?")
  ++ family("E", "?", "Int");
};

let field_type =
  fun
  | Unit => "()"
  | Number => "Int"
  | Two_fields => "(x=Int, y=Int)"
  | Three_fields => "(x=Int, y=Int, z=Int)";

let rec written = ty =>
  switch (ty) {
  | Int => "Int"
  | Bool => "Bool"
  | Hole => "?"
  | Own => "T"
  | Made_from(A) => "f(a).T"
  | Made_from(B) => "f(b).T"
  | Made_from(Fields_of_a) => "f((x=a.x, y=a.y)).T"
  | List(a) => fmt("[%s]", written(a))
  | Pair(a, b) => fmt("(%s, %s)", written(a), written(b))
  | Arrow(a, b) => fmt("(%s -> %s)", written(a), written(b))
  | From_parameter(kind, first) =>
    at_parameter(field_type(kind), first ? "a" : "b")
  | Use(D, a) => fmt("D(%s)", written(a))
  | Use(E, a) => fmt("E(%s)", written(a))
  | Sig(kind, items) =>
    let kind = field_type(kind);
    let item = (i, ty) => fmt("; let m%d : %s", i, written(ty));
    fmt(
      "{ type T; let a : %s; let b : %s%s }",
      kind,
      kind,
      String.concat(List.mapi(items, ~f=item)),
    );
  };

let gen_kind = Gen.oneof_list([Unit, Number, Two_fields, Three_fields]);
let rec gen_ty = (~kind, fuel): Gen.t(ty) => {
  open Gen;
  let sub = rs => gen_ty(~kind, fuel - 1, rs);
  let arg =
    switch (kind) {
    | Two_fields
    | Three_fields => oneof_list([A, B, Fields_of_a])
    | Unit
    | Number => oneof_list([A, B])
    };
  let leaf =
    oneof_weighted([
      (1, oneof_list([Int, Bool, Hole])),
      (2, return(Own)),
      (3, map(a => Made_from(a), arg)),
    ]);
  fuel == 0
    ? leaf
    : oneof_weighted([
        (2, leaf),
        (1, map(a => List(a), sub)),
        (1, map2((a, b) => Pair(a, b), sub, sub)),
        (1, map2((a, b) => Arrow(a, b), sub, sub)),
        (3, map2((d, a) => Use(d, a), oneof_list([D, E]), sub)),
        (2, rs => gen_sig(fuel - 1, rs)),
      ]);
}
and gen_sig = fuel =>
  Gen.(
    let* kind = gen_kind;
    let+ items = list_size(int_range(1, 2), gen_ty(~kind, fuel));
    Sig(kind, items)
  );

/* [ty] with [f] of each part of it, those inside first. */
let rec map_ty = (f, ty) => {
  let go = map_ty(f);
  f(
    switch (ty) {
    | Int
    | Bool
    | Hole
    | Own
    | Made_from(_)
    | From_parameter(_) => ty
    | List(a) => List(go(a))
    | Pair(a, b) => Pair(go(a), go(b))
    | Arrow(a, b) => Arrow(go(a), go(b))
    | Use(d, a) => Use(d, go(a))
    | Sig(kind, items) => Sig(kind, List.map(items, ~f=go))
    },
  );
};
/* A type near [ty]: each part is another with a chance of 1 in 3. */
let gen_near = (ty): Gen.t(ty) =>
  rs =>
    map_ty(
      part =>
        Gen.int_bound(2, rs) > 0
          ? part
          : (
            switch (part) {
            | From_parameter(k, first) => From_parameter(k, !first)
            | Made_from(A) => Made_from(B)
            | Made_from(B | Fields_of_a) => Made_from(A)
            | Use(D, a) => Use(E, a)
            | Use(E, a) => Use(D, a)
            | Int => Hole
            | Bool
            | Hole
            | Own
            | List(_)
            | Pair(_)
            | Arrow(_)
            | Sig(_) => part
            }
          ),
      ty,
    );
/* The same with other kinds, so that what is asked of the two is written alike. A type
   has no fields that only the kind before had. */
let at_kind = (kind, ty) => {
  let has_fields =
    switch (kind) {
    | Two_fields
    | Three_fields => true
    | Unit
    | Number => false
    };
  map_ty(
    fun
    | Sig(_, items) => Sig(kind, items)
    | From_parameter(_, first) => From_parameter(kind, first)
    | Made_from(Fields_of_a) => Made_from(has_fields ? Fields_of_a : B)
    | (
        Int | Bool | Hole | Own | Made_from(A | B) | List(_) | Pair(_) |
        Arrow(_) |
        Use(_)
      ) as part => part,
    ty,
  );
};

/* Two types near each other, and the two at another kind. */
type drawn = {
  one: (ty, ty),
  other: (ty, ty),
};
let gen_drawn: Gen.t(drawn) =
  Gen.(
    let* a =
      oneof_weighted([
        (5, gen_sig(2)),
        (1, map2((k, first) => From_parameter(k, first), gen_kind, bool)),
      ]);
    let* b = gen_near(a);
    let+ kind = gen_kind;
    {
      one: (a, b),
      other: (at_kind(kind, a), at_kind(kind, b)),
    }
  );
let print_drawn = ({ one: (a, b), other: (c, d) }) =>
  families
  ++ String.concat(
       List.mapi([a, b, c, d], ~f=(i, ty) =>
         fmt("type T%d = %s in\n", i, written(ty))
       ),
     )
  ++ "?";
/* Where the definitions are in scope */
let in_scope = lazy(fst(Laws.Show.last(families ++ "let it = 1 in it")));

let type_law = (~quick=3, ~count, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts=count / 250,
    name,
    QCheck.make(~print=print_drawn, gen_drawn),
    ({ one: (a, b), other: (c, d) }) => {
      let ctx = Lazy.force(in_scope);
      let read = ty => Laws.Show.read(ctx, written(ty));
      holds(ctx, (read(a), read(b)), (read(c), read(d)));
    },
  );
let consistent = (ctx, a, b) => Typ.is_consistent(ctx, a, b);
let below = (ctx, a, b) =>
  switch (Compare.types(More_precise, ctx, a, b)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

/* A pair of result questions has to agree with asking each on its own.
   At arrows, put them where the comparison remembers its questions. */
let consistent_in_pairs = (ctx, (a, b), (c, d)) => {
  let pair = (x, y) => {
    let entries: list(TupleEntry.t(Typ.t)) = [Unlabeled(x), Unlabeled(y)];
    let before: list(TupleEntry.t(Typ.t)) =
      Typ.is_arrow(x)
        ? padding(() => Grammar.Unlabeled(Typ.fresh_atom(Int))) : [];
    Typ.temp(Prod(before @ entries));
  };
  let parts = consistent(ctx, a, b) && consistent(ctx, c, d);
  Bool.equal(parts, consistent(ctx, pair(a, c), pair(b, d)))
  && Bool.equal(parts, consistent(ctx, pair(c, a), pair(d, b)));
};

let type_laws =
  List.concat([
    type_law(
      ~count=1000, "Consistency of types is symmetric", (ctx, (a, b), _) =>
      Bool.equal(consistent(ctx, a, b), consistent(ctx, b, a))
    ),
    type_law(
      ~quick=2,
      ~count=2000,
      "Two pairs are consistent just if their parts are, in either order",
      consistent_in_pairs,
    ),
    type_law(
      ~count=2000,
      "Two consistent types have a meet, which says all that each of them does",
      (ctx, (a, b), _) =>
      switch (Typ.meet(ctx, a, b)) {
      | None => !consistent(ctx, a, b)
      | Some(met) =>
        consistent(ctx, a, b)
        && below(ctx, met, a)
        && below(ctx, met, b)
        || QCheck.Test.fail_reportf("the meet is %s", Typ.pretty_print(met))
      }
    ),
  ]);

/* ==================== Random paths that are run ==================== */

/* A module of [S] by any name: [T] is Int or Bool, which a value of it shows only when
   it is used. */
type thing = {
  bindings: string,
  paths: list(string),
};
let start = {
  bindings:
    things
    ++ "module M : S = {type T = Int; let v = 1; let eat = fun x -> x + 1} in\n"
    ++ "module N : S = {type T = Bool; let v = true; let eat = fun x -> if x then 1 else 0} in\n"
    ++ fmt(
         "let of_int : Int -> S = fun i -> %s in\n",
         int_or_bool("i == 1"),
       )
    ++ fmt(
         "let of_float : Float -> S = fun x -> %s in\n",
         int_or_bool("x <. 0.12345678901235"),
       )
    ++ fmt(
         "let of_fields : (x=Int, y=Int) -> S = fun p -> %s in\n",
         int_or_bool("p.x == 1"),
       )
    ++ "let same : S -> S = fun m -> m in\n"
    ++ "let first : (S, S) -> S = fun (m, n) -> m in\n",
  paths: ["M", "N"],
};
/* What each function that gives a module is called with */
let calls = (paths): list(Gen.t(string)) => {
  open Gen;
  let path = oneof_list(paths);
  let number = oneof_list(["1", "2"]);
  [
    map(fmt("of_int(%s)"), number),
    map(
      fmt("of_float(%s)"),
      oneof_list(["0.1", "0.1234567890123", "0.1234567890124"]),
    ),
    map2(fmt("of_fields((x=%s, y=%s))"), number, number),
    map(fmt("same(%s)"), path),
    map2(fmt("first(%s, %s)"), path, path),
  ];
};
let gen_step = (i, { bindings, paths }): Gen.t(thing) => {
  open Gen;
  let path = oneof_list(paths);
  let z = fmt("z%d", i);
  let called = oneof(calls(paths));
  let named = (bound, value, paths') => {
    bindings: bindings ++ fmt("let %s = %s in\n", bound, value),
    paths: paths' @ paths,
  };
  oneof([
    map(value => named(z, value, [z]), oneof([path, called, called])),
    map2(
      (a, b) =>
        named(
          fmt("(%s, %s')", z, z),
          fmt("(%s, %s)", a, b),
          [z, z ++ "'"],
        ),
      path,
      oneof([path, called]),
    ),
    map3(
      (c, a, b) => named(z, fmt("if %b then %s else %s", c, a, b), [z]),
      bool,
      path,
      oneof([path, called]),
    ),
    map2(
      (a, b) =>
        named(
          z,
          fmt("{module A = %s; module B = %s}", a, b),
          [z ++ ".A", z ++ ".B"],
        ),
      path,
      path,
    ),
    map(
      called =>
        {
          bindings,
          paths: [called, ...paths],
        },
      called,
    ),
  ]);
};
let gen_use: Gen.t(string) =
  Gen.(
    let* steps = int_range(2, 6);
    let rec go = (i, thing) =>
      i == steps ? return(thing) : gen_step(i, thing) >>= go(i + 1);
    let* { bindings, paths } = go(0, start);
    let path = oneof_list(paths);
    /* Any two, or two calls of one function */
    let+ (p, q) =
      oneof([
        pair(path, path),
        oneof_list(calls(paths)) >>= (call => pair(call, call)),
      ]);
    bindings ++ fmt("%s.eat(%s.v)", p, q)
  );
let accepted = QuickAndSlow.aim("uses were accepted", ~minimum=200);
let use_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=1000,
    ~parts=8,
    ~aims=[accepted],
    "A value of a hidden type runs wherever it is accepted",
    QCheck.make(~print=Fn.id, gen_use),
    source => {
      let checked = Laws.check(source);
      if (List.is_empty(checked.errors)) {
        QuickAndSlow.reach(accepted);
        let value = Laws.value(checked);
        List.mem(["0", "1", "2"], value, ~equal=String.equal)
        || Laws.fail(source, "gives " ++ value);
      } else {
        true;
      };
    },
  );

/* pN shares both of its entries at every level. */
let shared_tuple = (~labels, ~member, n) => {
  let bindings =
    Test_TypWalk.chain(n, (i, j) =>
      fmt(
        "let p%d=(%sp%d,%sp%d)",
        i,
        labels ? "a=" : "",
        j,
        labels ? "b=" : "",
        j,
      )
    );
  let p = fmt("p%d", n);
  let (before, x) =
    member ? (fmt("module M={let pair=%s} in ", p), "M.pair") : ("", p);
  ("let p0=0 in " ++ bindings ++ before, x);
};

let shared_calls = (~labels, ~member, ~show, n) => {
  let (pre, x) = shared_tuple(~labels, ~member, n);
  let source =
    pre
    ++ (
      show
        ? fmt(
            "fun (f:? -> {type T;let x:T}) -> let it=f(%s).x in let _:f(%s).T=it in 0",
            x,
            x,
          )
        : fmt("fun (f:? -> Int) -> f(%s)", x)
    );
  let exp = Test_ModuleDesign.read(source);
  EditorWork.function_calls(() => {
    let c = Laws.clean(~reader=_ => exp, source);
    if (show) {
      let (ctx, ty) = Laws.at_it(c);
      let shown = Laws.inspect(ctx, ty);
      Alcotest.(check(string))(
        "name of the result",
        fmt("f(%s).T", x),
        shown,
      );
    };
  });
};

/* Doubling the depth should roughly double the work, including naming the result. */
let linear_work = run => {
  let double = (n, previous) => {
    let count = run(n);
    Alcotest.(check(bool))(
      fmt("%d calls at depth %d, up from %d", count, n, previous),
      true,
      count <= 3 * previous,
    );
    count;
  };
  let first = run(10);
  let second = double(20, first);
  ignore(double(40, second));
};

let sharing =
  List.map(
    [
      ("plain", false, false, false),
      ("labeled", true, false, false),
      ("in a module", false, true, false),
      ("comparing and showing", true, true, true),
    ],
    ~f=((name, labels, member, show)) =>
    Alcotest.test_case("shared tuple argument, " ++ name, `Slow, () =>
      linear_work(shared_calls(~labels, ~member, ~show))
    )
  );

/* The same name as in the slow test, which also counts the work */
let shared_name =
  Alcotest.test_case(
    "naming the result of a call with a shared tuple", `Quick, () =>
    ignore(shared_calls(~labels=true, ~member=true, ~show=true, 3))
  );

/* A and B are two views of one hidden module. Give the call a
   physically shared pair, so a cache keyed by that pair alone would
   use A again in the second position, where only B fits. */
let distinct_inputs =
  Alcotest.test_case(
    "one shared pair needs different names at different inputs",
    `Quick,
    () => {
      let (ctx, _) =
        Laws.at_it(
          Laws.clean(
            "type L={let a:Int} in type R={let b:Int} in fun (f:((L,L),(R,R)) -> {type T}) -> let it=0 in it",
          ),
        );
      let read = Test_Statics_Naming.read(ctx);
      let wanted = read("{module A:L; module B:R; let x:f((A,A),(B,B)).T}");
      let name = TyVar.at("M", Binder(Id.mk()));
      let m =
        Typ.temp(
          Path(
            Hidden({
              name,
              thing: One(name),
              typ: read("{let a:Int; let b:Int}"),
              known: Known.nothing,
            }),
          ),
        );
      let twice = x => Typ.temp(Prod([Unlabeled(x), Unlabeled(x)]));
      let argument = twice(twice(m));
      let before =
        Typ.map_term(
          ~f_typ=
            (continue, ty) =>
              switch (ty.term) {
              | Path(Call(f, _)) => Typ.temp(Path(Call(f, argument)))
              /* Only the call carries the pair we want to share. */
              | _ => continue(ty)
              },
          wanted,
        );
      let known = Known.members([("A", Known.at(m)), ("B", Known.at(m))]);
      let after =
        Path.of_members(ctx, ~siblings=Ctx.TyVarMap.empty, known, before);
      Alcotest.(check(bool))(
        "the two aliases",
        true,
        Typ.equal_up_to_aliases(ctx, wanted, after),
      );
    },
  );

let tests = (
  "Statics: remembered questions",
  List.concat([
    [shared_name, distinct_inputs],
    sharing,
    literals,
    signatures,
    meets,
    literal_law,
    type_laws,
    use_law,
  ]),
);
