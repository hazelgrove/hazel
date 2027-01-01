open Alcotest;
open Language;
open TypReference;

/* Consistency and precision (Typ), against the reference model, which unrolls
   both types and knows none of the rules that Typ goes by: on every pair of a
   small enumeration, with recursion that hands on a variable of a `poly`. Where
   the model does not come to an end, Typ has to. */

let rec to_typ = (t: TypReference.t): Typ.t => Typ.temp(term(t))
and term = (t): Typ.term =>
  switch (t) {
  | Hole => Unknown(Internal)
  | Base("Int") => Atom(Int)
  | Base(_) => Atom(Bool)
  | Const(n) => Var(TyVar.of_written("c" ++ Int.to_string(n)))
  | Var(x) => Var(TyVar.of_written(x))
  | List(t) => List(to_typ(t))
  /* No entry has a label here, as in TypReference, nor may a `?` have one. */
  | Prod(ts) =>
    Prod(
      List.map(ts, ~f=t =>
        TupleEntry.close_type_if(true, Unlabeled(to_typ(t)))
      ),
    )
  | Sum(cs) =>
    Sum(
      List.map(cs, ~f=((c, t)) =>
        ConstructorMap.Variant(
          c,
          ConstructorMap.empty_variant_ann,
          Option.map(t, ~f=to_typ),
        )
      ),
    )
  | Poly(xs, t) => Poly(binder(xs), to_typ(t))
  | Abs(xs, t) => TypAbs(binder(xs), to_typ(t))
  | App(f, [t]) => TypParamAp(to_typ(f), to_typ(t))
  | App(f, ts) =>
    TypParamAp(to_typ(f), TypTuple(List.map(ts, ~f=to_typ)) |> Typ.temp)
  | Rec(x, t) => Rec(binder([x]), to_typ(t))
  }
and binder = (xs): TPat.t =>
  switch (List.map(xs, ~f=x => TPat.temp(Var(TyVar.of_written(x))))) {
  | [x] => x
  | xs => TPat.temp(Tuple(xs))
  };

/* With other names for the variables of its `poly`s, so that an argument that
   names some can be put under them. */
let rec renamed = (t: TypReference.t): TypReference.t =>
  switch (t) {
  | Poly([p], t) =>
    let p' = p ++ "'";
    Poly([p'], renamed(subst([(p, Var(p'))], t)));
  | t => map(renamed, t)
  };

/* The most a comparison may take, of what TypWalk.work counts. */
let most_work = 60_000;

/* What is wrong with the answers for [a] and [b], if something is. */
let wrong =
    (~first=to_typ, a: TypReference.t, b: TypReference.t): option(string) => {
  let (ty_a, ty_b) = (first(a), to_typ(b));
  let before = TypWalk.work^;
  let met = Typ.meet(Ctx.empty, ty_a, ty_b);
  let work = TypWalk.work^ - before;
  let precise = Typ.is_more_precise(Ctx.empty, ty_a, ty_b);
  let agrees = (verdict, answer) =>
    switch (verdict) {
    | Yes => answer
    | No => !answer
    | Open => true
    };
  if (work > most_work) {
    Some(Printf.sprintf("takes %d", work));
  } else if (!agrees(compare(~precise=false, a, b), Option.is_some(met))) {
    Some("consistent: " ++ Bool.to_string(Option.is_some(met)));
  } else if (!agrees(compare(~precise=true, a, b), precise)) {
    Some("more precise: " ++ Bool.to_string(precise));
  } else {
    switch (met) {
    | Some(met)
        when !Test_Statics_TypeEquality.is_meet(Ctx.empty, ty_a, ty_b, met) =>
      Some("the meet is no meet: " ++ Typ.pretty_print(met))
    | Some(_)
    | None => None
    };
  };
};

let check_all = (~first=?, pairs: list((TypReference.t, TypReference.t))) => {
  let failures =
    List.filter_map(pairs, ~f=((a, b)) =>
      (
        switch (wrong(~first?, a, b)) {
        | exception Loop when Option.is_some(first) =>
          Some("the guarded reference did not reach its head")
        | exception Loop => None
        | exception Stack_overflow => Some("does not end")
        | wrong => wrong
        }
      )
      |> Option.map(~f=what =>
           Printf.sprintf(
             "%s\n  %s\n  %s",
             what,
             Typ.pretty_print(to_typ(a)),
             Typ.pretty_print(to_typ(b)),
           )
         )
    );
  if (!List.is_empty(failures)) {
    failf(
      "%d of %d: %s",
      List.length(failures),
      List.length(pairs),
      List.take(failures, 5) |> String.concat(~sep="\n"),
    );
  };
};

/* A quick run compares one of [every] pairs, the slow one all. */
let enumerated = (~every=5, ~offset=0, ~first=?, name, pairs) => [
  test_case(name, `Quick, () =>
    check_all(
      ~first?,
      List.filteri(pairs(), ~f=(i, _) => i % every == offset),
    )
  ),
  test_case(name ++ ", all of them", `Slow, () =>
    check_all(~first?, pairs())
  ),
];

let int = Base("Int");
let bool = Base("Bool");
let call = (f, t) => App(f, [t]);

/* A definition of one parameter: what is around its one call, given that, and
   the argument of the call. */
type definition = {
  around: TypReference.t => TypReference.t,
  argument: TypReference.t,
};

/* Lists around the call, one or two, each with a `poly` or without, and with a
   variable beside the rest or without. */
let definitions: list(definition) = {
  /* What can be around the rest, with the variables that the rest can name. */
  let layers = (p, vars) => {
    let bound = [p, ...vars];
    [
      (t => List(t), vars),
      (t => List(Poly([p], t)), bound),
      ...List.map(bound, ~f=x =>
           (t => List(Poly([p], Prod([Var(x), t]))), bound)
         ),
    ];
  };
  let ending = (~growing=[], around, vars) =>
    growing
    @ [Hole, int, ...List.map(vars, ~f=x => Var(x))]
    |> List.map(~f=argument =>
         {
           around,
           argument,
         }
       );
  List.concat_map(layers("p", ["a"]), ~f=((outer, vars)) =>
    ending(~growing=[List(Var("a"))], outer, vars)
    @ List.concat_map(layers("q", vars), ~f=((inner, vars)) =>
        ending(t => outer(inner(t)), vars)
      )
  );
};

/* The function so defined; with [written_out], with its first call written out,
   which makes the same types. */
let family = (~written_out=false, { around, argument }): TypReference.t => {
  let rest = call(Var("F"), argument);
  Rec(
    "F",
    Abs(
      ["a"],
      around(
        written_out
          ? subst([("a", argument)], renamed(around(rest))) : rest,
      ),
    ),
  );
};
let rec permutations = (xs: list(string)): list(list(string)) =>
  switch (xs) {
  | [] => [[]]
  | _ =>
    List.concat_map(xs, ~f=x =>
      List.filter(xs, ~f=y => !String.equal(x, y))
      |> permutations
      |> List.map(~f=rest => [x, ...rest])
    )
  };
let at = (f, xs) => App(f, List.map(xs, ~f=x => Var(x)));

/* Functions of these parameters that call themselves twice, with the parameters
   in another order each time, and use the first beside, or have `?` there. */
let permuting = (params: list(string)): list(TypReference.t) => {
  let a = Var(List.hd_exn(params));
  let calls = permutations(params) |> List.map(~f=at(Var("F")));
  List.concat_map([[a, Hole], [Hole, a], [a, a]], ~f=beside =>
    List.cartesian_product(calls, calls)
    |> List.map(~f=((call1, call2)) =>
         Rec("F", Abs(params, List(Prod(beside @ [call1, call2]))))
       )
  );
};
/* Each with each, at the variables of a `poly`; one in [every]. */
let permuted = (~every, params: list(string)) => {
  let functions = permuting(params);
  List.cartesian_product(functions, functions)
  |> List.filteri(~f=(i, _) => i % every == 0)
  |> List.map(~f=((f, g)) =>
       (Poly(params, at(f, params)), Poly(params, at(g, params)))
     );
};

/* Two functions of [n] parameters, each with a `?` where the other has a type. Both
   call themselves with the parameters rotated, and then the first with the first two
   swapped, and the second with the first three in this order. */
let in_two_orders = (order: list(string), n: int) => {
  let params = List.take(["a", "b", "c", "d", "e", "f", "g"], n);
  let define = (beside, order) =>
    Poly(
      params,
      at(
        Rec(
          "F",
          Abs(
            params,
            Prod(
              beside
              @ [
                at(Var("F"), List.tl_exn(params) @ ["a"]),
                at(Var("F"), order @ List.drop(params, 3)),
              ],
            ),
          ),
        ),
        params,
      ),
    );
  (
    define([Var("a"), Hole], ["b", "a", "c"]),
    define([Hole, Var("a")], order),
  );
};

/* Even when the bounded reference stops, splitting the binder preserves the tree. */
let same_tree = (single, split) =>
  Typ.equal_up_to_aliases(Ctx.empty, single, split)
  && Typ.equal_up_to_aliases(Ctx.empty, split, single);

/* Split a generated recursion into two signature equations. Only the
   implementation sees the split, the reference still unrolls one binder. */
let through_sibling = t =>
  switch (t) {
  | App(Rec("F", body), [arg]) =>
    let items = [
      Sig.type_item(~id=Id.mk(), "F", to_typ(Var("G"))),
      Sig.type_item(~id=Id.mk(), "G", to_typ(body)),
    ];
    let fn =
      Typ.temp(
        ProdProjection(
          Typ.temp(Sig(Open(items))),
          Label.temp(Label("F")),
        ),
      );
    let ty = Typ.temp(TypParamAp(fn, to_typ(arg)));
    let split = TypeDecl.read(Ctx.empty, Typ.resolve_vars(Ctx.empty, ty));
    if (!same_tree(to_typ(t), split)) {
      failf("splitting the binder changed %s", Typ.pretty_print(to_typ(t)));
    };
    split;
  /* The split requires a recursive application. Reject all other inputs. */
  | _ => failwith("expected a recursive application")
  };

/* With holes, each says what the other does not, so the meet is a third, of
   which the recursion can come up under other names than those it is made
   with. */
let tests = (
  "Statics.TypReference",
  enumerated(
    /* Leave the growing argument at index zero to the full run. */
    ~offset=43,
    ~every=86,
    ~first=through_sibling,
    "two sibling equations agree with a single recursive binder",
    () =>
    List.concat_map(definitions, ~f=d =>
      List.map([int, bool, Hole], ~f=arg =>
        (call(family(d), int), call(family(d), arg))
      )
    )
  )
  @ enumerated(~every=71, "a recursion and its unrollings", () =>
      List.concat_map(
        definitions,
        ~f=definition => {
          let f = family(definition);
          let g = family(~written_out=true, definition);
          let under = t => List(Poly(["r"], t));
          [
            (call(f, int), call(g, int)),
            (call(g, int), call(f, Hole)),
            (call(f, int), call(f, bool)),
            (call(f, int), call(g, bool)),
            (under(call(f, int)), call(f, int)),
            (call(f, bool), under(call(g, int))),
          ];
        },
      )
    )
  @ enumerated("a recursion and its unrolling, with holes", () =>
      List.filteri(definitions, ~f=(i, _) => i % 2 == 0)
      |> List.map(~f=({ around, argument }) => {
           let with_ = entries => {
             around: t => around(List(Prod(entries @ [t]))),
             argument,
           };
           (
             call(family(with_([Hole, int])), int),
             call(family(~written_out=true, with_([bool, Hole])), int),
           );
         })
    )
  @ enumerated(~every=19, "calls that permute two and three parameters", () =>
      permuted(~every=1, ["a", "b"]) @ permuted(~every=97, ["a", "b", "c"])
    )
  @ [
    /* The meet has to be made for each order, beside every other: 6 of them with
       four parameters, 266 with five. There are 5,040 orders of seven, so only the
       limit ends that. */
    test_case(
      "calls that permute three to seven parameters",
      `Quick,
      () => {
        let pairs = in_two_orders(["a", "c", "b"]);
        check_all(
          [pairs(3), pairs(4)] @ QuickAndSlow.in_full_run([pairs(7)]),
        );
        List.iter(
          [(3, "yes"), (4, "yes"), (5, "stopped")]
          @ QuickAndSlow.in_full_run([(6, "stopped"), (7, "stopped")]),
          ~f=((n, answer)) => {
            let (a, b) = pairs(n);
            let before = TypWalk.work^;
            check(
              string,
              Printf.sprintf("%d parameters", n),
              answer,
              switch (Typ.compare(Ctx.empty, to_typ(a), to_typ(b))) {
              | Yes(_) => "yes"
              | No => "no"
              | Stopped => "stopped"
              },
            );
            check(
              Alcotest.bool,
              "work",
              true,
              TypWalk.work^ - before <= most_work,
            );
          },
        );
      },
    ),
    /* `b, a, c` and `a, c, b` are one swap, rotated, so the two definitions above
       come up in 5,040 pairs of orders. These come up in millions, and the
       comparison before the meet has to stop. */
    test_case(
      "calls that permute seven parameters, in millions of pairs",
      `Slow,
      () => {
        let (a, b) = in_two_orders(["c", "b", "a"], 7);
        check(
          Alcotest.bool,
          "stopped",
          true,
          switch (Typ.compare(Ctx.empty, to_typ(a), to_typ(b))) {
          | Stopped => true
          | Yes(_)
          | No => false
          },
        );
      },
    ),
    /* The meet of the two `G` in `F` calls the meet of the two `F` around it. Beside
       these it is asked again, where nothing has that name. */
    test_case(
      "a meet inside another, and beside it",
      `Quick,
      () => {
        let both = (x, y) => {
          let g = f => Rec("G", List(Prod([x, y, f])));
          let f = Rec("F", Prod([y, x, g(Var("F"))]));
          Prod([f, g(f), f]);
        };
        check_all([(both(Hole, int), both(int, Hole))]);
      },
    ),
    /* Three functions defined by each other, of arguments that swap. The limit
       on work has to end it, or it is decided. */
    test_case(
      "many calls of three functions",
      `Quick,
      () => {
        let at = (f, x, y) => App(Var(f), [x, y]);
        let (a, b) = (Var("a"), Var("b"));
        let define = (f, x, y) =>
          Rec(
            f,
            Abs(["a", "b"], List(Prod([Prod([at(f, a, b), x]), y]))),
          );
        let within = (x, t, f) => subst([(x, t)], f);
        let f0 = define("F", a, at("G", Hole, a));
        let g0 =
          Rec(
            "G",
            Abs(
              ["a", "b"],
              List(Prod([Prod([at("F", a, b), Hole]), at("H", b, a)])),
            ),
          );
        let h0 = define("H", a, at("G", b, a));
        /* Each with the others written into it. */
        let g_in_h = within("F", f0, g0);
        let f = within("G", within("H", h0, g0), f0);
        let g = within("H", h0, g_in_h);
        let h = within("G", g_in_h, h0);
        let at = (f, x, y) => App(f, [x, y]);
        check_all([
          (
            at(g, at(h, Hole, int), at(f, int, Hole)),
            at(f, at(h, int, int), at(h, int, Hole)),
          ),
        ]);
      },
    ),
    /* The definitions do not say of each other what the types do. */
    test_case(
      "as precise only at these arguments",
      `Quick,
      () => {
        let define = (argument, beside) =>
          Rec(
            "F",
            Abs(["a"], List(Prod([call(Var("F"), argument), beside]))),
          );
        let g = define(Hole, Hole);
        let h = define(Hole, Var("a"));
        check_all([
          (call(g, Hole), call(h, Hole)),
          (call(h, Hole), call(g, Hole)),
          (call(g, int), call(h, int)),
          (call(h, int), call(g, int)),
        ]);
      },
    ),
  ]
  @ enumerated(~every=11, "two recursions", () =>
      List.cartesian_product(definitions, definitions)
      |> List.filteri(~f=(i, _) => i % 23 == 0)
      |> List.map(~f=((d1, d2)) =>
           (call(family(d1), int), call(family(d2), int))
         )
    ),
);
