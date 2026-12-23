/* A type can hold one object in many places. What goes through a type takes each
   object once (TypWalk), or it does not end on a type that is written in a few
   lines. Here each function that does so goes through a type of 27 objects that
   is 134,217,727 written out, or through recursive types that each hold the two
   before them. As a tree either takes many seconds, or all the memory there
   is. */
open Alcotest;
open Language;

let t: Typ.term => Typ.t = Typ.temp;
let x = TyVar.of_written("x");
let int_ty = (): Typ.t => t(Atom(Int));
let var = (): Typ.t => t(Var(x));

let doubled = (~n=26, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Prod([ty, ty]))
  );
let functions = (leaf: Typ.t): Typ.t =>
  List.fold(List.init(26, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Arrow(ty, ty))
  );
/* `rec R -> + A(R1) + B(R2) + C(R)`, of the two before it. */
let recursive = (leaf: Typ.t): Typ.t => {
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
      List.init(40, ~f=Fn.id),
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

let at_once = (name, f: unit => unit) =>
  test_case(
    name,
    `Quick,
    () => {
      let start = Stdlib.Sys.time();
      f();
      check(
        bool,
        name ++ " takes each object once",
        true,
        Float.(Stdlib.Sys.time() - start < 1.0),
      );
    },
  );

/* `rec L -> abs x -> + N + A(…) + C(L(x))` at [arg], the parameter in a large
   part. */
let family = (make: Typ.t => Typ.t, arg: Typ.t): Typ.t => {
  let name = TyVar.of_written("L");
  let entry = (c, ty) =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty);
  let body =
    t(
      Sum([
        entry("N", None),
        entry("A", Some(make(var()))),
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
let applications = (leaf: Typ.t): Typ.t => {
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
                entry("A", Some(t(Prod([of_name(a), of_name(b)])))),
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
  List.fold(List.init(26, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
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
  (
    "type functions that are applied",
    ty => ignore(Typ.apply_written_abs(ty)),
  ),
  ("a normal form", ty => ignore(Typ.normalize(bound, ty))),
  ("signatures", ty => ignore(Typ.desugar_sig(ctx, ty))),
  ("whether there is a function", ty => ignore(Typ.has_fun(ty))),
  ("a loop", ty => ignore(Typ.non_contractive(bound, ty))),
  ("a short text", ty => ignore(Typ.pretty_print_short(ty))),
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
                  t(TypTuple([ty, t(ExplicitNonlabel)])),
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
                      t(
                        TupLabel(
                          t(Label("l")),
                          t(
                            Prod([ty, t(Var(TyVar.of_written("S"))), ty]),
                          ),
                        ),
                      ),
                    ]),
                  ),
                ),
              ),
              t(Label("l")),
            ),
          ),
        ),
      ),
  ),
  /* In expressions. */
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
    [("doubled", ty => doubled(ty)), ("functions", functions)],
    ~f=((shape, make)) =>
    at_once("names resolved, " ++ shape, () =>
      List.iter([int_ty, var], ~f=leaf =>
        ignore(Typ.resolve_vars(bound, make(leaf())))
      )
    )
  );

let shapes = [
  ("doubled", ty => doubled(ty)),
  ("functions", functions),
  ("recursive", recursive),
  ("applications", applications),
  ("a family", family(ty => doubled(ty))),
  ("a family of functions", family(functions)),
];
let leaves = [
  ("Int", int_ty),
  ("x", var),
  ("?", () => t(Unknown(Internal))),
];

/* Whole programs, checked, elaborated and run. */
let program = (~errors=0, name, src) =>
  at_once(
    name,
    () => {
      let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      check(
        int,
        "static errors",
        errors,
        List.length(Test_Statics_Prelude.errors(info_map)),
      );
      ignore(Test_Evaluator_Prelude.evaluate(elab));
    },
  );
let pairs =
  "type R0 = Int in "
  ++ String.concat(
       List.init(30, ~f=i =>
         Printf.sprintf("type R%d = (R%d, R%d) in ", i + 1, i, i)
       ),
     );
/* As a module gives them, without names. */
let nested = arg =>
  String.concat(List.init(30, ~f=_ => "P(")) ++ arg ++ String.make(30, ')');
let programs = [
  /* The two are told apart by the limit on arguments that grow. */
  program(
    ~errors=1,
    "a program with deferred arguments that double",
    "type T(a, b) = + N + C(b) + D(T(_, (a, a))((a, a))) in type S(a, b) = + N + C(b) + D(S((a, a), (b, b))) in let x : T(Int, Int) = N in let y = (x : S(Int, Int)) in 1",
  ),
  program(
    "a program with nested applications",
    "type P(a) = (a, a) in type Q(a) = "
    ++ nested("a")
    ++ " in let x : Q(Int) = ? in let y : Q(Int) = x in 1",
  ),
  /* An entry of a recursive tuple type is normalized where it is taken. */
  program(
    "a program with entries of entries",
    "type Box(t) = (x = (t, Box(t))) in let y : "
    ++ String.concat(List.init(14, ~f=_ => "Box("))
    ++ "Int"
    ++ String.concat(List.init(14, ~f=_ => ").x"))
    ++ " = ? in 1",
  ),
  program(
    "a program with entries that drop entries",
    "type Drop(u, v) = ? in type Box(t) = (x = Drop(t, Box(t))) in let y : "
    ++ String.concat(List.init(14, ~f=_ => "Box("))
    ++ "Int"
    ++ String.concat(List.init(14, ~f=_ => ").x"))
    ++ " = ? in 1",
  ),
  /* The kind of an entry is found again where it is taken. */
  program(
    "a program with an entry of nested applications",
    "type F(a, b) = + C(a, b, F(a, b)) in type R0 = Int in "
    ++ String.concat(
         List.init(30, ~f=i =>
           Printf.sprintf("type R%d = F(R%d, R%d) in ", i + 1, i, i)
         ),
       )
    ++ "type T = (x = F(R30, T)) in let f : T.x -> T.x = fun x -> x in 1",
  ),
  program(
    "a program with a module of nested applications",
    "module M = { type F(a, b) = + C(a, b, F(a, b)); type R0 = Int"
    ++ String.concat(
         List.init(30, ~f=i =>
           Printf.sprintf("; type R%d = F(R%d, R%d)", i + 1, i, i)
         ),
       )
    ++ " } in let x : M.R30 = ? in 1",
  ),
  program(
    "a program that compares",
    pairs ++ "let x : R30 = ? in let y = x == x in 1",
  ),
  program(
    "a program with a type function at a large type",
    pairs
    ++ "let f : poly a -> a -> a = typfun a -> fun (x : a) -> x in let y = f@<R30>(?) in 1",
  ),
  program(
    "a program with a sum of large types",
    pairs
    ++ "type L(a) = + N + C(a, L(a)) in let x : L(R30) = N in let h : ? = x in let y : L(R30) = h in case y | C(_, _) => 0 | N => 1 end",
  ),
];

let tests = (
  "TypWalk",
  programs
  @ resolved
  @ List.concat_map(shapes, ~f=((shape, make)) =>
      List.map(of_one, ~f=((name, f)) =>
        at_once(name ++ ", " ++ shape, () =>
          List.iter(leaves, ~f=((_, leaf)) => f(make(leaf())))
        )
      )
      @ List.map(of_two, ~f=((name, f)) =>
          at_once(name ++ ", " ++ shape, () =>
            List.iter(
              leaves,
              ~f=((_, leaf)) => {
                f(make(leaf()), make(leaf()));
                f(make(leaf()), make(t(Unknown(Internal))));
                f(make(leaf()), make(t(Atom(Bool))));
              },
            )
          )
        )
    ),
);
