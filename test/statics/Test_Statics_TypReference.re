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
  | Prod(ts) => Prod(List.map(ts, ~f=to_typ))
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

/* What is wrong with the answers for [a] and [b], if something is. */
let wrong = (a: TypReference.t, b: TypReference.t): option(string) => {
  let (ty_a, ty_b) = (to_typ(a), to_typ(b));
  let met = Typ.meet(Ctx.empty, ty_a, ty_b);
  let precise = Typ.is_more_precise(Ctx.empty, ty_a, ty_b);
  let agrees = (verdict, answer) =>
    switch (verdict) {
    | Yes => answer
    | No => !answer
    | Open => true
    };
  if (!agrees(compare(~precise=false, a, b), Option.is_some(met))) {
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

let check_all = (pairs: list((TypReference.t, TypReference.t))) => {
  let failures =
    List.filter_map(pairs, ~f=((a, b)) =>
      (
        switch (wrong(a, b)) {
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
let tests = (
  "Statics.TypReference",
  [
    test_case("a recursion and its unrollings", `Quick, () =>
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
      |> check_all
    ),
    /* Each says what the other does not, so the meet is a third, of which the
       recursion can come up under other names than those it is made with. */
    test_case("a recursion and its unrolling, with holes", `Quick, () =>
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
      |> check_all
    ),
    test_case("two recursions", `Quick, () =>
      List.cartesian_product(definitions, definitions)
      |> List.filteri(~f=(i, _) => i % 23 == 0)
      |> List.map(~f=((d1, d2)) =>
           (call(family(d1), int), call(family(d2), int))
         )
      |> check_all
    ),
  ],
);
