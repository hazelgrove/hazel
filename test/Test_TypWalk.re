/* A type can hold one object in many places. What goes through a type takes each
   object once (TypWalk), or it does not end on a type that is written in a few
   lines. Here each function that does so goes through types of [n] and of twice
   as many objects, that double at each: 1,024 and 1,048,576 places of the last
   for 10 and 20. Or through recursive types that each hold the two before them.

   What is compared is how often the objects are looked at, and not the time,
   which is another on every machine. With each object taken once, or the pairs
   of one with those around it, twice as many take at most four times the work.
   As a tree the larger takes a hundred times that, or a thousand. */
open Alcotest;
open Language;

/* How often a type made by [t] was looked at, by whatever goes through it: its
   term is read from the object each time. */
let looks = ref(0);
let t = (term: Typ.term): Typ.t => {
  open Js_of_ocaml;
  let ty = Typ.temp(term);
  ignore(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "Object"),
      "defineProperty",
      [|
        Js.Unsafe.inject(ty),
        /* The first field of the record. */
        Js.Unsafe.inject(1),
        Js.Unsafe.obj([|
          (
            "get",
            Js.Unsafe.inject(
              Js.wrap_callback(() => {
                incr(looks);
                term;
              }),
            ),
          ),
        |]),
      |],
    ),
  );
  ty;
};
let x = TyVar.of_written("x");
let int_ty = (): Typ.t => t(Atom(Int));
let var = (): Typ.t => t(Var(x));

let label = IdTagged.FreshGrammar.Label.label("l");

let doubled = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Prod([Unlabeled(ty), Unlabeled(ty)]))
  );
let labeled = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Prod([TupleEntry.labeled("l", ty), TupleEntry.labeled("m", ty)]))
  );
let functions = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Arrow(ty, ty))
  );
/* `rec R -> + A(R1) + B(R2) + C(R)`, of the two before it. */
let recursive = (n: int, leaf: Typ.t): Typ.t => {
  let sum = entries =>
    t(
      Sum(
        List.map(entries, ~f=((c, ty)) =>
          ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty)
        ),
      ),
    );
  let (ty, _) =
    List.fold(
      List.init(n, ~f=Fn.id),
      ~init=(leaf, leaf),
      ~f=((ty1, ty2), i) => {
        let name = TyVar.of_written("R" ++ Int.to_string(i));
        (
          t(
            Rec(
              Var(name) |> TPat.temp,
              sum([
                ("N", None),
                ("A", Some(ty1)),
                ("B", Some(ty2)),
                ("C", Some(t(Var(name)))),
              ]),
            ),
          ),
          ty1,
        );
      },
    );
  ty;
};

/* [f] at a size and at twice that: [count] says how much it did, and the second
   does at most [growth] times as much. */
let at_once = (~count: ref(int), ~n: int, ~growth=5, name, f: int => unit) =>
  test_case(
    name,
    `Quick,
    () => {
      let start = Stdlib.Sys.time();
      let work = n => {
        let before = count^;
        f(n);
        count^ - before;
      };
      let (once, twice) = (work(n), work(2 * n));
      check(
        bool,
        Printf.sprintf(
          "%s: %d looks, and at twice the size %d",
          name,
          once,
          twice,
        ),
        true,
        twice <= growth * max(once, 1),
      );
      /* Only against no end. */
      check(
        bool,
        name ++ " ends",
        true,
        Float.(Stdlib.Sys.time() - start < 60.),
      );
    },
  );

/* `rec L -> abs x -> + N + A(…) + C(L(x))` at [arg], the parameter in a large
   part. */
let family = (make: (int, Typ.t) => Typ.t, n: int, arg: Typ.t): Typ.t => {
  let name = TyVar.of_written("L");
  let entry = (c, ty) =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty);
  let body =
    t(
      Sum([
        entry("N", None),
        entry("A", Some(make(n, var()))),
        entry("C", Some(t(TypParamAp(t(Var(name)), var())))),
      ]),
    );
  t(
    TypParamAp(
      t(
        Rec(Var(name) |> TPat.temp, t(TypAbs(Var(x) |> TPat.temp, body))),
      ),
      arg,
    ),
  );
};

/* `F(R, R)` for the one before, F a recursive function of two. */
let applications = (n: int, leaf: Typ.t): Typ.t => {
  let (f, a, b) = (
    TyVar.of_written("F"),
    TyVar.of_written("a"),
    TyVar.of_written("b"),
  );
  let of_name = name => t(Var(name));
  let binder = (name): TPat.t => Var(name) |> TPat.temp;
  let both = (fn, ty1, ty2) => t(TypParamAp(fn, t(TypTuple([ty1, ty2]))));
  let entry = (c, ty) =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty);
  let family =
    t(
      Rec(
        binder(f),
        t(
          TypAbs(
            Tuple([binder(a), binder(b)]) |> TPat.temp,
            t(
              Sum([
                entry("N", None),
                entry(
                  "A",
                  Some(
                    t(
                      Prod([
                        Unlabeled(of_name(a)),
                        Unlabeled(of_name(b)),
                      ]),
                    ),
                  ),
                ),
                entry(
                  "C",
                  Some(both(of_name(f), of_name(a), of_name(b))),
                ),
              ]),
            ),
          ),
        ),
      ),
    );
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    both(family, ty, ty)
  );
};

let ctx = Ctx.empty;
let bound = Typ.bind_apart(ctx, Var(x) |> TPat.temp);
let binder: TPat.t = Var(x) |> TPat.temp;

/* Of one type, with [ty] a leaf made anew. */
let of_one: list((string, Typ.t => unit)) = [
  ("a hash", ty => ignore(TypHash.hash(ty))),
  ("free variables", ty => ignore(Typ.free_vars(ty))),
  ("whether there is a hole", ty => ignore(Typ.has_unknown(ty))),
  ("new ids", ty => ignore(Typ.all_ids_temp(ty))),
  ("ids for those that have none", ty => ignore(Typ.replace_temp(ty))),
  ("substitution", ty => ignore(Typ.subst(int_ty(), binder, ty))),
  (
    "substitution of itself",
    ty => ignore(Typ.subst(ty, binder, Typ.all_ids_temp(ty))),
  ),
  ("names not bound", ty => ignore(Typ.unbound_to_unknown(ctx, ty))),
  ("tokens", ty => ignore(Typ.forget_tokens(ty))),
  ("the form it is displayed in", ty => ignore(Typ.as_displayed(ty))),
  ("a type as shown", ty => ignore(Typ.as_shown(ty))),
  ("a normal form", ty => ignore(Typ.normalize(bound, ty))),
  ("signatures", ty => ignore(Typ.desugar_sig(ctx, ty))),
  ("whether there is a function", ty => ignore(Typ.has_fun(ty))),
  ("a loop", ty => ignore(Typ.non_contractive(bound, ty))),
  ("a short text", ty => ignore(Typ.pretty_print_short(ty))),
  ("a text", ty => ignore(Typ.pretty_print(ty))),
  (
    "the floats in it",
    ty => ignore(FloatLitBits.of_key(~ana=ty, ~ctx, Exp.fresh(EmptyHole))),
  ),
  ("kinds", ty => ignore(Kinding.erase_kind_errors(bound, ty))),
  /* Statics makes the types with a `?` to match, `? -> ?` and `[?]`. */
  (
    "what of ana a synthesized type takes",
    ty => {
      ignore(Typ.match_synswitch(ty, ty));
      ignore(Typ.match_synswitch(t(List(t(Unknown(SynSwitch)))), ty));
    },
  ),
  (
    "deferred arguments",
    ty =>
      ignore(
        Typ.normalize(
          bound,
          t(
            TypParamAp(
              t(
                TypParamAp(
                  t(
                    TypAbs(
                      Tuple([
                        Var(TyVar.of_written("a")) |> TPat.temp,
                        Var(TyVar.of_written("b")) |> TPat.temp,
                      ])
                      |> TPat.temp,
                      t(Var(TyVar.of_written("a"))),
                    ),
                  ),
                  t(TypTuple([ty, t(Deferral)])),
                ),
              ),
              ty,
            ),
          ),
        ),
      ),
  ),
  (
    "a name that shadows",
    ty =>
      ignore(
        Typ.extend_alias(
          Typ.extend_alias(
            Typ.extend_alias(ctx, x, Id.invalid, int_ty()),
            TyVar.of_written("y"),
            Id.invalid,
            ty,
          ),
          x,
          Id.invalid,
          t(Atom(Bool)),
        ),
      ),
  ),
  /* Those that say they look at the head and its arguments only. */
  ("a kind", ty => ignore(Kinding.kind_of_typ(bound, ty))),
  ("a head", ty => ignore(Typ.weak_head_normalize(bound, ty))),
  ("one unfolding", ty => ignore(Typ.unfold_once(bound, ty))),
  ("an unrolling", ty => ignore(Typ.unroll(bound, ty))),
  ("all unfoldings", ty => ignore(Typ.unfold_recursive(bound, ty))),
  ("constructors", ty => ignore(Typ.get_sum_constructors(bound, ty))),
  ("a function's type", ty => ignore(MatchedTyp.arrow(bound, ty))),
  ("a list's type", ty => ignore(MatchedTyp.list_tolerant(bound, ty))),
  (
    "an entry",
    ty =>
      ignore(
        Typ.weak_head_normalize(
          bound,
          t(
            ProdProjection(
              t(
                Rec(
                  Var(TyVar.of_written("S")) |> TPat.temp,
                  t(
                    Prod([
                      Labeled(
                        IdTagged.IdTag.temp(),
                        label,
                        t(
                          Prod([
                            Unlabeled(ty),
                            Unlabeled(t(Var(TyVar.of_written("S")))),
                            Unlabeled(ty),
                          ]),
                        ),
                      ),
                    ]),
                  ),
                ),
              ),
              label,
            ),
          ),
        ),
      ),
  ),
  /* In expressions. */
  (
    "an expression's tags",
    ty => Exp.each_tag(ignore, Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh),
  ),
  (
    "an expression's new ids",
    ty =>
      ignore(
        Exp.replace_all_ids(Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh),
      ),
  ),
  (
    "an expression's free names",
    ty =>
      ignore(Exp.free_vars(Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh)),
  ),
  (
    "substitution in an expression's types",
    ty =>
      ignore(
        DHExp.ty_subst(
          int_ty(),
          binder,
          Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh,
        ),
      ),
  ),
  (
    "substitution of expressions",
    ty =>
      ignore(
        Substitution.in_exp(
          Environment.empty,
          Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh,
        ),
      ),
  ),
  (
    "a cast",
    ty =>
      ignore(
        Ascriptions.transition_multiple(
          Asc(
            Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh,
            Typ.all_ids_temp(ty),
          )
          |> Exp.fresh,
        ),
      ),
  ),
];
/* Of two, separate copies. */
let of_two: list((string, (Typ.t, Typ.t) => unit)) = [
  ("equality", (a, b) => ignore(Typ.fast_equal(a, b))),
  ("equality as written", (a, b) => ignore(Typ.equal(a, b))),
  (
    "equality up to names",
    (a, b) => ignore(Typ.equal_up_to_aliases(bound, a, b)),
  ),
  ("a meet", (a, b) => ignore(Typ.meet(bound, a, b))),
  ("precision", (a, b) => ignore(Typ.is_more_precise(bound, a, b))),
  (
    "a label that a message does not show",
    (a, b) => {
      let with_entry = (entry, ty) =>
        t(Prod([entry, Grammar.Unlabeled(ty)]));
      let closed = Parens(t(Unknown(Internal))) |> Typ.temp;
      ignore(
        LabeledTupleStaticsHelpers.hidden_label_message(
          bound,
          ~ana=with_entry(TupleEntry.labeled("l", int_ty()), a),
          [with_entry(Grammar.Unlabeled(closed), b)],
        ),
      );
    },
  ),
  (
    "equality of expressions",
    (a, b) => {
      let exp = ty => Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh;
      ignore(Exp.fast_equal(exp(a), exp(b)));
    },
  ),
];

/* Once under each binder: a resolved name is apart from those around it. */
let resolved =
  List.map(
    [("doubled", doubled), ("functions", functions)], ~f=((shape, make)) =>
    at_once(~count=looks, ~n=10, "names resolved, " ++ shape, n =>
      List.iter([int_ty, var], ~f=leaf =>
        ignore(Typ.resolve_vars(bound, make(n, leaf())))
      )
    )
  );

let shapes = [
  ("doubled", doubled),
  ("labeled", labeled),
  ("functions", functions),
  ("recursive", recursive),
  ("applications", applications),
  ("a family", family(doubled)),
  ("a family of functions", family(functions)),
];
let leaves = [
  ("Int", int_ty),
  ("x", var),
  ("?", () => t(Unknown(Internal))),
];

/* Whole programs, checked, elaborated and run. [errors] at size n. */
let program = (~errors=_ => 0, ~growth=?, ~n=8, name, src: int => string) =>
  at_once(
    ~growth?,
    ~count=TypWalk.work,
    ~n,
    name,
    n => {
      let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src(n));
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      check(
        int,
        "static errors",
        errors(n),
        List.length(Test_Statics_Prelude.errors(info_map)),
      );
      ignore(Test_Evaluator_Prelude.evaluate(elab));
    },
  );
let times = (n, text) => String.concat(List.init(n, ~f=_ => text));
/* A chain of definitions, each by the one before. */
let chain = (~between=" in ", n, def: (int, int) => string) =>
  String.concat(List.init(n, ~f=i => def(i + 1, i) ++ between));
let pairs = n =>
  "type R0 = Int in "
  ++ chain(n, (i, before) =>
       Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
     );
let applied = (i, before) =>
  Printf.sprintf("type R%d = F(R%d, R%d)", i, before, before);
let entries = (n, defs) =>
  Printf.sprintf(
    "%s in let y : %sInt%s = ? in 1",
    defs,
    times(n, "Box("),
    times(n, ").x"),
  );
let entry_chain = (n, first) =>
  "type T = (x0="
  ++ first
  ++ chain(~between="", n, (i, j) =>
       Printf.sprintf(", x%d=(T.x%d, T.x%d)", i, j, j)
     )
  ++ Printf.sprintf(") in let x : T.x%d = ? in 1", n);
let mutual_entries = n => {
  let all =
    String.concat(~sep=", ", List.init(n, ~f=Printf.sprintf("[T.x%d]")));
  Printf.sprintf(
    "type T = (%s) in let x : T.x0 = ? in 1",
    String.concat(
      ~sep=", ",
      List.init(n, ~f=i => Printf.sprintf("x%d=(%s)", i, all)),
    ),
  );
};
let growing_entries = n =>
  "type T(t) = (x0=t"
  ++ chain(~between="", n, (i, j) =>
       Printf.sprintf(", x%d=(T([t]).x%d, T([t]).x%d)", i, j, j)
     )
  ++ Printf.sprintf(") in let x : T(Int).x%d = ? in 1", n);
/* Only once the type around it is known does the entry `bad` show to apply what
   is no type function. */
let nested_mistakes = n => {
  let rec go = i =>
    i == n
      ? "Int"
      : Printf.sprintf(
          "rec T%d -> (x=%s, bad=T%d.x(Int), next=%s)",
          i,
          i == 0 ? "Int" : Printf.sprintf("T%d.x", i - 1),
          i,
          go(i + 1),
        );
  Printf.sprintf("let v : %s = ? in 1", go(0));
};
let programs = [
  /* The two are told apart by the limit on arguments that grow, whatever the
     size of the first ones. */
  program(
    ~errors=_ => 1,
    "a program with deferred arguments that double",
    n =>
      pairs(n)
      ++ Printf.sprintf(
           "type T(a, b) = + N + C(b) + D(T(_, (a, a))((a, a))) in type S(a, b) = + N + C(b) + D(S((a, a), (b, b))) in let x : T(R%d, Int) = N in let y = (x : S(R%d, Int)) in 1",
           n,
           n,
         ),
  ),
  program("a program with nested applications", n =>
    Printf.sprintf(
      "type P(a) = (a, a) in type Q(a) = %sa%s in let x : Q(Int) = ? in let y : Q(Int) = x in 1",
      times(n, "P("),
      times(n, ")"),
    )
  ),
  program("a program with labeled tuples in tuples as arguments", n =>
    "type P(a) = (l=a, m=a) in type R0 = Int in "
    ++ chain(n, (i, before) =>
         Printf.sprintf("type R%d = P(R%d)", i, before)
       )
    ++ Printf.sprintf(
         "let x : R%d = ? in let y : ? = x in let z : R%d = y in z.l",
         n,
         n,
       )
  ),
  /* 2254/F272: each name uses the one before twice, at its own parameter. The
     definition of each goes through those of all before it, and what they give at
     its parameter: at most eight times the work for twice as many. */
  program(~growth=8, "a program with a chain of type functions", n =>
    "type P0(a) = a in "
    ++ chain(n, (i, before) =>
         Printf.sprintf("type P%d(a) = (P%d(a), P%d(a))", i, before, before)
       )
    ++ Printf.sprintf("let x : P%d(Int) = ? in 1", n)
  ),
  program(
    ~growth=8, "a program with a chain of functions of two parameters", n =>
    "type P0(a, b) = a in "
    ++ chain(n, (i, before) =>
         Printf.sprintf(
           "type P%d(a, b) = P%d(a, [b]) -> P%d(a, [b])",
           i,
           before,
           before,
         )
       )
    ++ Printf.sprintf("let x : P%d(Int, Bool) = ? in 1", n)
  ),
  /* An entry of a recursive tuple type is normalized where it is taken. */
  program("a program with entries of entries", n =>
    entries(n, "type Box(t) = (x = (t, Box(t)))")
  ),
  program("a program with entries that drop entries", n =>
    entries(n, "type Drop(u, v) = ? in type Box(t) = (x = Drop(t, Box(t)))")
  ),
  program(~n=4, "each entry takes the one before it twice", n =>
    entry_chain(n, "Int")
  ),
  program(~n=4, "each entry takes the one before it twice, from a hole", n =>
    entry_chain(n, "?")
  ),
  program(~n=4, "each entry takes the one before it twice, from a variable", n =>
    "let f = typfun q -> (" ++ entry_chain(n, "q") ++ ") in 1"
  ),
  /* Twice as many entries is four times the text. */
  program(~growth=4, ~n=4, "each entry takes all of them, in lists", n =>
    mutual_entries(n)
  ),
  /* Each entry is found at the parameter, once, and not at each of the larger
     and larger arguments that it is asked for at. */
  program(~n=4, "each entry takes the one before it at a larger argument", n =>
    growing_entries(n)
  ),
  /* Statics judges the type at each level, and there the head of `T.x` goes
     through every level around it. */
  program(
    ~errors=n => n,
    ~growth=8,
    ~n=4,
    "a mistake at each level of a type",
    n => nested_mistakes(n),
  ),
  /* The kind of an entry is found again where it is taken. */
  program("a program with an entry of nested applications", n =>
    "type F(a, b) = + C(a, b, F(a, b)) in type R0 = Int in "
    ++ chain(n, applied)
    ++ Printf.sprintf(
         "type T = (x = F(R%d, T)) in let f : T.x -> T.x = fun x -> x in 1",
         n,
       )
  ),
  program("a program with a module of nested applications", n =>
    "module M = { type F(a, b) = + C(a, b, F(a, b)); type R0 = Int; "
    ++ chain(~between="; ", n, applied)
    ++ Printf.sprintf("let v = 1 } in let x : M.R%d = ? in 1", n)
  ),
  /* Its item is checked against the line, in which each name of the signature
     is replaced by what it stands for. */
  program("a program with a signature of types that double", n =>
    "module M : { type R0 = Int; "
    ++ chain(~between="; ", n, (i, before) =>
         Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
       )
    ++ Printf.sprintf("let v : R%d } = { let v = ? } in M.v", n)
  ),
  program("a program that compares", n =>
    pairs(n) ++ Printf.sprintf("let x : R%d = ? in let y = x == x in 1", n)
  ),
  program("a program with a type function at a large type", n =>
    pairs(n)
    ++ Printf.sprintf(
         "let f : poly a -> a -> a = typfun a -> fun (x : a) -> x in let y = f@<R%d>(?) in 1",
         n,
       )
  ),
  program("a program with a sum of large types", n =>
    pairs(n)
    ++ Printf.sprintf(
         "type L(a) = + N + C(a, L(a)) in let x : L(R%d) = N in let h : ? = x in let y : L(R%d) = h in case y | C(_, _) => 0 | N => 1 end",
         n,
         n,
       )
  ),
  at_once(
    ~count=IdTagged.built,
    ~n=6,
    "EvalInfo on a program with ProofOf in a shared type DAG",
    n => {
      let src =
        "type R0 = (proof_of true end, proof_of true end) in "
        ++ chain(n, (i, before) =>
             Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
           )
        ++ Printf.sprintf("let f : R%d -> Int = fun x -> 0 in f(?)", n);
      let exp =
        switch (Haz3lcore.Parser.to_term(~root=Exp, src)) {
        | Some(e) => e
        | None => fail("parse failure: " ++ src)
        };
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      check(
        int,
        "static errors",
        0,
        List.length(Test_Statics_Prelude.errors(info_map)),
      );
      ignore(
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ~pinned=None,
          info_map,
        ),
      );
      ignore(Substitution.in_exp(Environment.empty, elab));
    },
  ),
  at_once(
    ~count=IdTagged.built,
    ~n=6,
    "EvalInfo on a program with an ill-kinded type in a shared type DAG",
    n => {
      let src =
        "type R0 = (Option, Option) in "
        ++ chain(n, (i, before) =>
             Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
           )
        ++ Printf.sprintf("let f : R%d -> Int = fun x -> 0 in f(?)", n);
      let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ~pinned=None,
          info_map,
        ),
      );
      ignore(Substitution.in_exp(Environment.empty, elab));
    },
  ),
];

/* Names each defined by the one before, `N3 = (N2, N2)` and
   `F3(x) = (F2(x), F2(x))`: with F, N3 is F3(Int). */
let chained = (~functions, n: int): (Ctx.t, int => Typ.t) => {
  let name = (c, i) => TyVar.of_written(c ++ Int.to_string(i));
  let named = i =>
    functions
      ? t(TypParamAp(t(Var(name("F", i))), int_ty()))
      : t(Var(name("N", i)));
  let twice = ty => t(Prod([Unlabeled(ty), Unlabeled(ty)]));
  let def = i =>
    switch (functions, i) {
    | (false, 0) => int_ty()
    | (false, i) => twice(named(i - 1))
    | (true, 0) => t(TypAbs(binder, var()))
    | (true, i) =>
      t(
        TypAbs(
          binder,
          twice(t(TypParamAp(t(Var(name("F", i - 1))), var()))),
        ),
      )
    };
  let ctx =
    List.fold(List.init(n + 1, ~f=Fn.id), ~init=ctx, ~f=(ctx, i) =>
      Typ.extend_alias(
        ctx,
        name(functions ? "F" : "N", i),
        Id.invalid,
        def(i),
      )
    );
  (ctx, named);
};
let lists = (depth, ty) =>
  List.fold(List.init(depth, ~f=Fn.id), ~init=ty, ~f=(ty, _) =>
    t(List(ty))
  );

/* Types nested past the limit of [normalize], which cuts them off at 1000 */
let cut_off =
  List.concat_map(
    [(false, "names"), (true, "type functions")],
    ~f=((functions, name)) => {
      let at_once = (what, make) =>
        at_once(
          ~count=TypWalk.work,
          ~n=8,
          /* A type function's normal form is gone through again for each that uses
             it. Doubling would be by 256. */
          ~growth=functions ? 10 : 5,
          what ++ ", of " ++ name,
          n => {
            let (ctx, named) = chained(~functions, n);
            ignore(Typ.normalize(ctx, make(n, named(n))));
          },
        );
      [
        /* Else the work is twice as much for each name past the limit. */
        at_once("a type with the limit inside", (n, ty) =>
          lists(1000 - n, ty)
        ),
        at_once("a type beside one past the limit", (_, ty) =>
          t(Prod([Unlabeled(lists(1002, int_ty())), Unlabeled(ty)]))
        ),
        test_case(
          "what is cut off is not kept for later, of " ++ name,
          `Quick,
          () => {
            let n = 7;
            let (ctx, named) = chained(~functions, n);
            let types = List.init(n + 1, ~f=named);
            let normal = List.map(types, ~f=Typ.normalize(ctx));
            List.iter(
              List.range(980, 1003),
              ~f=depth => {
                let forms = Typ.new_normal_forms();
                /* Each beside the deep one too, where it can take over what was
                   found there. */
                let all =
                  t(
                    Prod(
                      List.map([lists(depth, named(n)), ...types], ~f=ty =>
                        Grammar.Unlabeled(ty)
                      ),
                    ),
                  );
                ignore(Typ.normal_form(~forms, ctx, all));
                List.iteri(
                  List.zip_exn(types, normal), ~f=(i, (ty, normal)) =>
                  check(
                    bool,
                    Printf.sprintf("%d, after one %d deep", i, depth),
                    true,
                    Typ.fast_equal(Typ.normal_form(~forms, ctx, ty), normal),
                  )
                );
              },
            );
          },
        ),
      ];
    },
  )
  @ [
    /* `(abs f -> [[[[[f(Int)]]]]])(abs x -> (x, x))`: the function is known in full
       from before, and only what it gives is cut off. */
    test_case(
      "an application that is cut off is not kept for later",
      `Quick,
      () => {
        let f = TyVar.of_written("f");
        let fn =
          t(
            TypAbs(
              Var(f) |> TPat.temp,
              lists(5, t(TypParamAp(t(Var(f)), int_ty()))),
            ),
          );
        let arg =
          t(
            TypAbs(binder, t(Prod([Unlabeled(var()), Unlabeled(var())]))),
          );
        let applied = () => t(TypParamAp(fn, arg));
        let normal = Typ.normalize(ctx, applied());
        List.iter(
          List.range(980, 1003),
          ~f=depth => {
            let forms = Typ.new_normal_forms();
            /* So many steps that applications are kept */
            let many =
              t(
                Prod(
                  List.init(60, ~f=_ => Grammar.Unlabeled(t(Prod([])))),
                ),
              );
            ignore(Typ.normal_form(~forms, ctx, many));
            ignore(Typ.normal_form(~forms, ctx, fn));
            let later = applied();
            let both =
              t(
                Prod([
                  Unlabeled(lists(depth, applied())),
                  Unlabeled(later),
                ]),
              );
            ignore(Typ.normal_form(~forms, ctx, both));
            check(
              bool,
              Printf.sprintf("after one %d deep", depth),
              true,
              Typ.fast_equal(Typ.normal_form(~forms, ctx, later), normal),
            );
          },
        );
      },
    ),
    test_case(
      "a part that is not cut off is kept",
      `Quick,
      () => {
        let (ctx, named) = chained(~functions=false, 8);
        let forms = Typ.new_normal_forms();
        let both =
          t(
            Prod([Unlabeled(lists(1002, int_ty())), Unlabeled(named(8))]),
          );
        switch (Typ.term_of(Typ.normal_form(~forms, ctx, both))) {
        | Prod([_, Unlabeled(part)]) =>
          check(
            bool,
            "the same object",
            true,
            phys_equal(part, Typ.normal_form(~forms, ctx, named(8))),
          )
        /* The normal form of a pair is one. */
        | _ => fail("no pair")
        };
      },
    ),
  ];

/* [n] types shown together, each with a variable of ctx whose name means another
   one there, so that it has primes: [a'] in each. Each type is gone through as
   often as it is shown and once more for the names in all, and not once for each
   of the others. */
let shown_together = {
  let a = TyVar.of_written("a");
  let outer = TyVar.fresh(~taken=TyVar.equal(a), a);
  let ctx =
    List.fold([outer, a], ~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          in_term: a,
          id: Id.invalid,
          written_at: None,
          kind: Abstract,
          typ_kind: TypKind.Type,
        },
      )
    );
  let type_ = (): Typ.t => t(Arrow(t(Var(outer)), int_ty()));
  let types = n => List.init(n, ~f=_ => type_());
  let info =
    lazy(
      {
        open Test_Statics_Prelude;
        let e = AtOnce.exp("1");
        Id.Map.find_exn(statics(e), Exp.rep_id(e))
        |> Info.map_ctx(_ => Some(ctx))
        |> Option.value_exn;
      }
    );
  let has_primes = (n, text) =>
    check(
      int,
      "variables with primes",
      n,
      List.length(
        String.substr_index_all(text, ~may_overlap=false, ~pattern="'"),
      ),
    );
  let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
  [
    at_once(
      ~count=looks, ~n=20, ~growth=3, "a message on inconsistent types", n =>
      Haz3lcore.ErrorPrint.string_of_marks(
        Lazy.force(info),
        [
          NoMeet(
            List,
            Typ.add_source(List.init(n, ~f=_ => Id.mk()), types(n)),
          ),
        ],
      )
      |> has_primes(n)
    ),
    /* Whether two of them read the same is asked of each once, and not of each
       two: they are all alike but the last. */
    at_once(
      ~count=TypWalk.work,
      ~n=40,
      ~growth=3,
      "a message on types that a poly is left out of",
      n => {
        let x = TyVar.of_written("x");
        let binder = {
          ...(Var(x): TPat.term) |> TPat.fresh,
          annotation: {
            ...TPat.fresh(EmptyHole).annotation,
            ids: [Id.mk_implicit()],
          },
        };
        let types =
          List.init(n, ~f=_ =>
            t(Poly(binder, t(Arrow(t(Var(x)), int_ty()))))
          )
          @ [int_ty()];
        let message =
          Haz3lcore.ErrorPrint.string_of_marks(
            Lazy.force(info),
            [
              NoMeet(
                List,
                Typ.add_source(List.init(n + 1, ~f=_ => Id.mk()), types),
              ),
            ],
          );
        check(
          bool,
          "no poly",
          false,
          String.is_substring(message, ~substring="poly"),
        );
      },
    ),
    at_once(~count=looks, ~n=20, ~growth=3, "the rows of the context panel", n =>
      List.foldi(types(n), ~init=ctx, ~f=(i, ctx, typ) =>
        Ctx.extend(
          ctx,
          VarEntry({
            name: "x" ++ Int.to_string(i),
            id: Id.mk(),
            typ,
            custom_statics: None,
          }),
        )
      )
      |> Web.ContextInspector.ctx_view(~globals)
      |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
      |> Virtual_dom_test_helpers.Node_helpers.inner_text
      |> has_primes(n)
    ),
  ];
};

let tests = (
  "TypWalk",
  programs
  @ shown_together
  @ resolved
  @ cut_off
  @ List.concat_map(shapes, ~f=((shape, make)) =>
      List.map(of_one, ~f=((name, f)) =>
        at_once(~count=looks, ~n=10, name ++ ", " ++ shape, n =>
          List.iter(leaves, ~f=((_, leaf)) => f(make(n, leaf())))
        )
      )
      @ List.map(of_two, ~f=((name, f)) =>
          at_once(~count=looks, ~n=10, name ++ ", " ++ shape, n =>
            List.iter(
              leaves,
              ~f=((_, leaf)) => {
                f(make(n, leaf()), make(n, leaf()));
                f(make(n, leaf()), make(n, t(Unknown(Internal))));
                f(make(n, leaf()), make(n, t(Atom(Bool))));
              },
            )
          )
        )
    ),
);
