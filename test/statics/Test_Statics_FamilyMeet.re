open Alcotest;
open Language;

/* When statics compares two applied recursive families. */

let errors = (program: string): list(string) =>
  AtOnce.exp(program)
  |> StandaloneProgram.statics_and_elab
  |> fst
  |> Haz3lcore.ErrorPrint.all;

let accepted = (name, program) =>
  test_case(name, `Quick, () =>
    check(list(string), "no static errors", [], errors(program))
  );

let stopped = (name, program) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      "the comparison is stopped, and says so",
      true,
      List.exists(
        errors(program),
        ~f=String.is_substring(~substring="Hazel stopped comparing them"),
      ),
    )
  );

let rejected = (~speed=`Quick, name, program) =>
  test_case(name, speed, () =>
    check(bool, "a static error", false, List.is_empty(errors(program)))
  );

/* A value of [N] used at [O], each a list that calls itself at the
   argument given. */
let two_lists = (~aliases="", n, o, ty) =>
  Printf.sprintf(
    "%stype N(a) = + Nil + Cons(a, %s) in type O(a) = + Nil + Cons(a, %s) in let x : N(Int) = Nil in let y : O(%s) = x in y",
    aliases,
    n,
    o,
    ty,
  );

/* Two chains of families. Each holds two copies of the preceding
   one, so comparing them by unfolding can take exponential work. */
let two_chains = (~depth: int, left, right): (Ctx.t, Typ.t, Typ.t) => {
  let chain = (letter, family) => {
    let name = i => letter ++ Int.to_string(i);
    List.init(
      depth,
      ~f=i => {
        let entry = (leaf, arg) =>
          if (i == 0) {
            leaf;
          } else {
            let prev = name(i - 1) ++ "(" ++ arg ++ ")";
            prev ++ ", " ++ prev;
          };
        "type " ++ name(i) ++ "(a) = " ++ family(name(i), entry) ++ " in ";
      },
    )
    |> String.concat;
  };
  let last = name => name ++ Int.to_string(depth - 1) ++ "(Int)";
  Test_Statics_TypeEquality.pair_of(
    chain("A", left)
    ++ chain("B", right)
    ++ "let x : ("
    ++ last("A")
    ++ ", "
    ++ last("B")
    ++ ") = ? in 1",
  );
};

/* What a definition has at a place: `?`, a type, its parameter of that number, or a
   list of one of these. Where a parameter is used at `?`, a tuple has an entry of
   which it is said that it has no label, `(?)`. A `?` there does not say so. */
type element =
  | Hole
  | Unlabeled_hole
  | Base(string)
  | Parameter(int)
  | Items(element);

let rec text = (names, element) =>
  switch (element) {
  | Hole => "?"
  | Unlabeled_hole => "(?)"
  | Base(name) => name
  | Parameter(i) => List.nth_exn(names, i)
  | Items(element) => "[" ++ text(names, element) ++ "]"
  };
let rec at = (args, element) =>
  switch (element) {
  | Hole
  | Unlabeled_hole
  | Base(_) => element
  | Parameter(i) =>
    switch (List.nth_exn(args, i)) {
    | Hole => Unlabeled_hole
    | arg => arg
    }
  | Items(element) => Items(at(args, element))
  };
let rec joined = (x, y): option(element) =>
  switch (x, y) {
  | (Hole, it)
  | (it, Hole)
  | (Unlabeled_hole, it)
  | (it, Unlabeled_hole) => Some(it)
  | (Base(x), Base(y)) => Option.some_if(String.equal(x, y), Base(x))
  | (Items(x), Items(y)) =>
    Option.map(joined(x, y), ~f=element => Items(element))
  | (Parameter(i), Parameter(j)) => Option.some_if(i == j, Parameter(i))
  | (Base(_) | Parameter(_), Items(_) | Parameter(_))
  | (Items(_), Base(_) | Parameter(_))
  | (Parameter(_), Base(_)) => None
  };

/* `type T(a, b) = + N + C((..)) + D(T(b, a))`, used at two arguments. */
type family = {
  parameters: list(string),
  payload: list(element),
  swaps: bool,
  args: list(element),
};

let sum = (names, payload, next) =>
  Printf.sprintf(
    "+ N + C((%s)) + D(%s)",
    String.concat(~sep=", ", List.map(payload, ~f=text(names))),
    next,
  );
let use = (name, args) =>
  name ++ "(" ++ String.concat(~sep=", ", args) ++ ")";
let define = (name, { parameters, payload, swaps, _ }) =>
  Printf.sprintf(
    "type %s = %s in ",
    use(name, parameters),
    sum(
      parameters,
      payload,
      use(name, swaps ? List.rev(parameters) : parameters),
    ),
  );
let used = (name, { args, _ }) => use(name, List.map(args, ~f=text([])));

/* What C has at an even depth, and at an odd one. */
let layers = ({ payload, swaps, args, _ }) =>
  List.map([args, swaps ? List.rev(args) : args], ~f=args =>
    List.map(payload, ~f=at(args))
  );

/* The join, layer by layer, as a type without parameters. */
let join_of_layers = (t, u) =>
  List.map2_exn(layers(t), layers(u), ~f=(xs, ys) =>
    Option.all(List.map2_exn(xs, ys, ~f=joined))
  )
  |> Option.all
  |> Option.map(
       ~f=
         fun
         | [even, odd] =>
           "type J = " ++ sum([], even, sum([], odd, "J")) ++ " in "
         | _ => fail("a family has two layers"),
     );

let gen_families = rs => {
  let one_of = xs => QCheck.Gen.oneof_list(xs, rs);
  let base = () => one_of([Hole, Base("Int"), Base("Int"), Base("Bool")]);
  let width = one_of([1, 2, 3]);
  let family = parameters => {
    parameters,
    payload:
      List.init(width, ~f=_ =>
        switch (QCheck.Gen.int_bound(5, rs)) {
        | 0 => Items(Parameter(one_of([0, 1])))
        | 1 => base()
        | 2 => Hole
        /* 3, 4 and 5 */
        | _ => Parameter(one_of([0, 1]))
        }
      ),
    swaps: QCheck.Gen.bool(rs),
    args: [base(), base()],
  };
  let t = family(["a", "b"]);
  (t, family(one_of([["a", "b"], ["b", "a"], ["b", "c"], ["c", "d"]])));
};

let program_of = ((t, u)) =>
  define("T", t)
  ++ define("U", u)
  ++ Option.value(join_of_layers(t, u), ~default="type J = Int in ")
  ++ Printf.sprintf(
       "let x : ((%s, %s), J) = ? in 0",
       used("T", t),
       used("U", u),
     );

let neither = QuickAndSlow.aim(~minimum=100, "joins that are neither type");

/* RULE. The join of `D(s)` and `E(t)` is that of what they unfold to: a parameter
   stands for the argument of its own definition. So it has no name of a parameter,
   and at a place where one of the two has `?` it says what the other does. */
let joins_by_layers = families => {
  let (t, u) = families;
  let (ctx, both, expected) =
    Test_Statics_TypeEquality.pair_of(program_of(families));
  let (a, b) =
    switch (Typ.written_term(Typ.strip_wrappers(both))) {
    | Prod([a, b]) => TupleEntry.(value(a), value(b))
    | _ => QCheck.Test.fail_report("not a pair")
    };
  let holds = (a, b) =>
    switch (
      Typ.meet_all(~empty=Typ.temp(Unknown(Internal)), ctx, [a, b]),
      join_of_layers(t, u),
    ) {
    | (None, None) => true
    | (Some(ty), Some(_)) =>
      let says_all = (x, y) => Typ.is_more_precise(ctx, x, y);
      if (!says_all(a, b) && !says_all(b, a)) {
        QuickAndSlow.reach(neither);
      };
      let known = Typ.free_vars(a) @ Typ.free_vars(b);
      List.for_all(
        Typ.free_vars(ty),
        ~f=List.mem(known, ~equal=TyVar.equal),
      )
      && says_all(ty, expected)
      && says_all(expected, ty)
      || QCheck.Test.fail_reportf("joined to %s", Typ.pretty_print(ty));
    | (Some(ty), None) =>
      QCheck.Test.fail_reportf(
        "joined, though they differ, to %s",
        Typ.pretty_print(ty),
      )
    | (None, Some(_)) => QCheck.Test.fail_report("not joined")
    };
  holds(a, b) && holds(b, a);
};

let join_laws =
  QuickAndSlow.law(
    ~quick=20,
    ~count=2000,
    ~aims=[neither],
    "the join of two recursive definitions is that of what they unfold to",
    QCheck.make(gen_families, ~print=program_of),
    joins_by_layers,
  );

let tests = (
  "Statics.FamilyMeet",
  join_laws
  @ [
    /* 2254/F201: one family, its head written in two ways. */
    accepted(
      "a payload named by an alias",
      "type I(a) = a in type P(a) = + L + N(a, P([a])) in type Q(a) = + L + N(I(a), Q([a])) in let x : P(Int) = L in let y : Q(Int) = x in 1",
    ),
    accepted(
      "a recursive call named by an alias, its argument doubling",
      "type Id(a) = a in type N(a) = + Nil + Cons(a, N((a, a))) in type O(a) = + Nil + Cons(a, Id(O((a, a)))) in let x : N(Int) = Nil in let y : O(Int) = x in y",
    ),
    accepted(
      "a deferred slot, against the normalized type of a module",
      "module M = { type T(d, V) = + E + F(T(V, _)((d, V))); let f : T(Int, Bool) -> Int = fun s -> 1 } in let x : M.T(Int, Bool) = E in M.f(x)",
    ),
    accepted(
      "a deferred slot, in the type of a list",
      "type T(d, U) = + C + R(T(U, _)([d])) in let w : T(Int, Int) = C in let v = (if true then C else w) in case v :: [] | x :: _ => x | _ => w end",
    ),
    /* 2254/F202: two families that differ, whose comparison no repeated
       pair ends. Without a bound on the work these do not finish. */
    /* No argument matters, so there is nothing to tell the two apart. */
    accepted(
      "arguments that double, with nothing else to tell the two apart",
      "type P(a) = + L + N(P((a, a))) in type Q(a) = + L + N(Q((a, Int))) in let f = fun (x : Q(Int)) -> 1 in let x : P(Int) = L in f(x)",
    ),
    rejected(
      "arguments that double",
      two_lists("N((a, a))", "O((a, Int))", "Bool"),
    ),
    rejected(
      "one family written in two ways, at two arguments",
      two_lists(
        ~aliases="type Id(a) = a in ",
        "N((a, a))",
        "Id(O((a, a)))",
        "Bool",
      ),
    ),
    /* At arbitrary a the two definitions meet again after two steps. */
    /* Two definitions whose parameter grows, equal at every argument. */
    stopped(
      "one family, its recursive call written out once in the other",
      two_lists(
        "N((a, a))",
        "+ Nil + Cons((a, a), O(((a, a), (a, a))))",
        "Int",
      ),
    ),
    rejected(
      "a step written out with the wrong second argument",
      two_lists(
        "N((a, a))",
        "+ Nil + Cons((a, a), O(((a, a), (a, Int))))",
        "Int",
      ),
    ),
    rejected(
      "arguments that triple",
      two_lists("N((a, a, a))", "O((a, a, Int))", "Bool"),
    ),
    rejected(
      ~speed=`Slow,
      "arguments that grow tenfold",
      two_lists(
        "N((a, a, a, a, a, a, a, a, a, a))",
        "O((a, a, a, a, a, a, a, a, a, Int))",
        "Int",
      ),
    ),
    rejected(
      "recursive calls that branch",
      two_lists("(N([a]), N((a, Int)))", "(O([a]), O((a, Bool)))", "Int"),
    ),
    rejected(
      "a perfect tree and one with a constructor more",
      "type P(a) = + Leaf(a) + Node(P((a, a))) in type Q(a) = + Leaf(a) + Node(Q((a, a))) + Extra in let x : P(Int) = Leaf(1) in let f : Q(Int) -> Int = fun _ -> 1 in f(x)",
    ),
    /* 2254/F214. The nodes built, not the time: each pair of families in the
       chains is told apart once, by the normal forms of their heads, however
       many times the comparison comes to it. */
    test_case(
      "two chains of families, their heads compared once a pair",
      `Quick,
      () => {
        let family = (leaf, name, entry) =>
          "+ Nil + Cons(" ++ entry(leaf, "a") ++ ", " ++ name ++ "(a))";
        let (ctx, a, b) = two_chains(~depth=7, family("Int"), family("?"));
        let before = IdTagged.built^;
        check(bool, "they meet", true, Typ.is_consistent(ctx, a, b));
        let built = IdTagged.built^ - before;
        /* 4065 when this was written. */
        check(
          bool,
          Printf.sprintf("%d nodes built", built),
          true,
          built < 6000,
        );
      },
    ),
    test_case(
      "definitions in a chain, each unrolled an extra step",
      `Quick,
      () => {
        let layer = (entry, next) =>
          "+ Z + C(" ++ entry ++ ") + D(" ++ next ++ ")";
        let one = (name, entry) => layer(entry("a", "a"), name ++ "([a])");
        let twice = (leaf, name, entry) =>
          layer(
            entry("a", "a"),
            layer(entry(leaf, "[a]"), name ++ "([[a]])"),
          );
        let compare = (~depth, leaf, expected: Compare.answer) => {
          let (ctx, a, b) = two_chains(~depth, one, twice(leaf));
          let before = TypWalk.work^;
          let answer = Typ.compare(ctx, a, b);
          let work = TypWalk.work^ - before;
          check(bool, leaf, true, Poly.equal(answer, expected));
          check(
            bool,
            Printf.sprintf("%d steps", work),
            true,
            work < 100_000,
          );
        };
        /* As the parameter grows, equal ones are not told, nor is what they
           differ in where it is further away than the limit. */
        compare(~depth=13, "[a]", Stopped);
        compare(~depth=13, "a", Stopped);
        compare(~depth=2, "a", No);
      },
    ),
    test_case(
      "one unrolling says less about a payload",
      `Quick,
      () => {
        let stopped = src => {
          let (ctx, a, b) = Test_Statics_TypeEquality.pair_of(src);
          let is = (a, b) => Poly.equal(Typ.compare(ctx, a, b), Stopped);
          check(bool, "meet", true, is(a, b));
          check(bool, "swapped", true, is(b, a));
          check(bool, "more", false, Typ.is_more_precise(ctx, a, b));
          check(bool, "less", false, Typ.is_more_precise(ctx, b, a));
        };
        stopped(
          "type F(a) = + Z + C(a) + D(F([a])) in type G(a) = + Z + C(a) + D(+ Z + C(?) + D(G([[a]]))) in let x : (F(Int), G(Int)) = ? in 0",
        );
        stopped(
          "type F(a) = (x=(a, F([a])..x), b=a) in type G(a) = (y=(a, (?, G([[a]])..y)), u=Bool) in let x : (F(Int)..x, G(Int)..y) = ? in 0",
        );
      },
    ),
    rejected(
      "a hole in one step does not hide a different argument two steps later",
      two_lists("N([a])", "+ Nil + Cons(?, O([a]))", "Int"),
    ),
    test_case(
      "a binder inside a repeated argument can change its name",
      `Quick,
      () => {
        let (ctx, left, right) =
          Test_Statics_TypeEquality.pair_of(
            "type A = (A, ?) in type B(a) = (B(B(Int)), a) in let x : (A, B(Int)) = ? in 0",
          );
        let forms = t => [t, Typ.normalize(ctx, t)];
        List.iter(forms(left), ~f=a =>
          List.iter(
            forms(right),
            ~f=b => {
              check(bool, "meet", true, Typ.is_consistent(ctx, a, b));
              check(bool, "swapped", true, Typ.is_consistent(ctx, b, a));
              check(
                bool,
                "B refines A",
                true,
                Typ.is_more_precise(ctx, b, a),
              );
              check(
                bool,
                "a hole in A",
                false,
                Typ.equal_up_to_aliases(ctx, a, b),
              );
            },
          )
        );
      },
    ),
    test_case(
      "constructors are compared before any payload",
      `Quick,
      () => {
        let sum = (names): ConstructorMap.t(int) =>
          List.map(names, ~f=((name, payload)) =>
            ConstructorMap.Variant(
              name,
              ConstructorMap.empty_variant_ann,
              payload,
            )
          );
        let meet = (a, b) =>
          ConstructorMap.meet(
            Int.equal,
            (_, _) => fail("met a payload"),
            sum(a),
            sum(b),
          )
          |> Option.is_some;
        check(
          bool,
          "one more",
          false,
          meet([("A", Some(1))], [("A", Some(1)), ("B", None)]),
        );
        check(
          bool,
          "a payload on one side",
          false,
          meet(
            [("A", Some(1)), ("B", None)],
            [("A", Some(1)), ("B", Some(2))],
          ),
        );
      },
    ),
  ],
);
