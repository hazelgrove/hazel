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
let t = (~called=[], term: Typ.term): Typ.t => {
  open Js_of_ocaml;
  let ty = IdTagged.with_called(called, Typ.temp(term));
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
/* Signatures, whose items a type goes through apart from its other parts. */
let signature = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(
    List.init(n, ~f=Fn.id),
    ~init=leaf,
    ~f=(ty, _) => {
      let member = x =>
        Sig.temp(SigLet(Pat.fresh(Asc(Pat.fresh(Var(x)), ty))));
      t(Sig(Closed(ClosedSig.of_items([member("a"), member("b")]))));
    },
  );
/* The same, where the members are of a type the signature declares. */
let signature_of_type = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(
    List.init(n, ~f=Fn.id),
    ~init=leaf,
    ~f=(ty, _) => {
      let own =
        t(
          TypeMember({
            up: 0,
            root: TypeRoot("T"),
          }),
        );
      let both = t(Prod([Unlabeled(own), Unlabeled(ty)]));
      let member = x =>
        Sig.temp(SigLet(Pat.fresh(Asc(Pat.fresh(Var(x)), both))));
      let declared =
        Sig.temp(
          SigType(
            Var(TyVar.of_written("T")) |> TPat.fresh,
            Some(t(Atom(Int))),
          ),
        );
      t(
        Sig(
          Closed(ClosedSig.of_items([declared, member("a"), member("b")])),
        ),
      );
    },
  );
let functions = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(Arrow(ty, ty))
  );
/* `Tag(R)` for the one before, where `type Tag(a) = (Int, a, a)`: what a name
   was applied to is held by the name too. */
let named = (n: int, leaf: Typ.t): Typ.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, _) =>
    t(
      ~called=[
        {
          name: Var(TyVar.of_written("Tag")) |> Typ.temp,
          args: [ty],
        },
      ],
      Prod([Unlabeled(int_ty()), Unlabeled(ty), Unlabeled(ty)]),
    )
  );
/* `Tag(R)` where `type Tag(a) = Int`: only the name holds it. */
let discarded = (n: int, leaf: Typ.t): Typ.t =>
  t(
    ~called=[
      {
        name: Var(TyVar.of_written("Tag")) |> Typ.temp,
        args: [doubled(n, leaf)],
      },
    ],
    Atom(Int),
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
   does at most [growth] times as much. Some read only a part that all sizes
   share, and do the same. */
let at_once =
    (~count: ref(int), ~n: int, ~growth=5, ~grows=true, name, f: int => unit) =>
  test_case(name, `Quick, () =>
    WorkCount.check_growth(~n, ~growth, ~grows, ~what=name, n =>
      snd(WorkCount.counted(count, () => f(n)))
    )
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
  ("whether there is a function", ty => ignore(Typ.has_fun(ty))),
  ("contractive", ty => ignore(Definition.is_contractive(bound, ty))),
  ("a short text", ty => ignore(Typ.pretty_print_short(ty))),
  ("names shown", ty => ignore(Naming.called_here(bound, ty))),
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
  /* Those that say they look at the head and its arguments only. */
  ("a kind", ty => ignore(Kinding.kind_of_typ(bound, ty))),
  ("a head", ty => ignore(Typ.head(bound, ty))),
  ("a last call", ty => ignore(Typ.last_call(bound, ty))),
  ("a call that comes back", ty => ignore(Typ.folded(bound, ty))),
  ("constructors", ty => ignore(Typ.get_sum_constructors(bound, ty))),
  ("a function's type", ty => ignore(MatchedTyp.arrow(bound, ty))),
  ("a list's type", ty => ignore(MatchedTyp.list_tolerant(bound, ty))),
  (
    "an entry",
    ty =>
      ignore(
        Typ.head(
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
          ~into_closures=false,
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
    "equality with names",
    (a, b) => ignore(Typ.equal_with_annotations(a, b)),
  ),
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
    "what of a module goes through ?",
    (a, b) => {
      let hole = Exp.fresh(EmptyHole);
      ignore(StaticsBase.at_unknown(bound, ~ana=b, hole, a));
      /* With a module at the bottom, and where `?` is one level down. */
      let in_module = Typ.subst(Typ.any_module, binder, a);
      ignore(StaticsBase.at_unknown(bound, ~ana=b, hole, in_module));
    },
  ),
  (
    "equality of expressions",
    (a, b) => {
      let exp = ty => Asc(Exp.fresh(EmptyHole), ty) |> Exp.fresh;
      ignore(Exp.fast_equal(exp(a), exp(b)));
      ignore(Exp.fast_equal_with_annotations(exp(a), exp(b)));
    },
  ),
];

/* `(B1.T, …, Bn.T)` where each `Bi` is hidden by another, and so many second
   names of modules are in scope. */
let hidden_paths = (n: int): (Ctx.t, Typ.t) => {
  let module_of = (ty: Typ.t): Typ.t =>
    t(
      Sig(
        Closed(
          ClosedSig.of_items([
            Sig.temp(
              SigType(TPat.temp(Var(TyVar.of_written("T"))), Some(ty)),
            ),
          ]),
        ),
      ),
    );
  let names = prefix =>
    List.init(n, ~f=i =>
      TyVar.at(prefix ++ Int.to_string(i), Binder(Id.mk()))
    );
  let path = name => t(Var(name));
  let bind_all = (~stands_for=[], ty, names, ctx) =>
    List.foldi(names, ~init=ctx, ~f=(i, ctx, name) =>
      Ctx.extend(
        ctx,
        VarEntry({
          name,
          id: Id.invalid,
          typ: module_of(ty()),
          custom_statics: None,
          known:
            List.nth(stands_for, i)
            |> Option.value_map(~default=Known.nothing, ~f=x =>
                 Known.at(path(x))
               ),
        }),
      )
    );
  let hidden = names("B");
  let ctx =
    Ctx.empty
    |> bind_all(int_ty, hidden)
    |> bind_all(int_ty, ~stands_for=hidden, names("M"))
    |> bind_all(() => t(Atom(Bool)), names("B"));
  let member = name =>
    t(
      Path(
        Select(
          path(name),
          TypeStep,
          IdTagged.FreshGrammar.Label.label("T"),
        ),
      ),
    );
  (
    ctx,
    t(Prod(List.map(hidden, ~f=name => Grammar.Unlabeled(member(name))))),
  );
};
/* Of two types that are one, with another name for each part. */
let shared =
  List.map(
    [
      ("doubled", doubled),
      ("labeled", labeled),
      ("functions", functions),
      ("signatures", signature),
      ("recursive", recursive),
    ],
    ~f=((shape, make)) =>
    at_once(
      ~count=looks,
      ~n=10,
      "names shared, " ++ shape,
      n => {
        let named = name => TyVar.of_written(name);
        let ctx =
          List.fold(["Age", "Size"], ~init=ctx, ~f=(ctx, name) =>
            Ctx.extend_alias(ctx, named(name), Id.invalid, int_ty())
          );
        let by = name => make(n, t(Var(named(name))));
        let a = by("Age");
        ignore(Typ.shared_names(ctx, ~met=a, a, by("Size")));
      },
    )
  )
  @ [
    at_once(
      ~count=looks,
      ~n=10,
      "names shared, of arguments that differ",
      n => {
        let tag = TyVar.of_written("Tag");
        let param = TPat.fresh(Var(TyVar.of_written("a")));
        let ctx =
          Ctx.extend_alias(
            ctx,
            tag,
            Id.invalid,
            t(TypAbs(param, int_ty())),
          );
        let applied = arg => t(TypParamAp(t(Var(tag)), arg));
        ignore(
          Typ.shared_names(
            ctx,
            ~met=int_ty(),
            applied(doubled(n, int_ty())),
            applied(t(Atom(Bool))),
          ),
        );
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
  )
  @ [
    at_once(~count=looks, ~n=10, "names shown, signatures of a type", n =>
      ignore(Naming.called_here(bound, signature_of_type(n, var())))
    ),
    at_once(
      ~count=looks,
      ~n=20,
      ~growth=3,
      "names shown, hidden paths among second names",
      n => {
        let (ctx, ty) = hidden_paths(n);
        check(
          string,
          "by the second names",
          String.concat(
            ~sep=", ",
            List.init(n, ~f=i => "M" ++ Int.to_string(i) ++ ".T"),
          )
          |> Printf.sprintf("(%s)"),
          Typ.pretty_print(Naming.called_here(ctx, ty)),
        );
      },
    ),
    at_once(~count=looks, ~n=10, "to_member_refs, doubled", n =>
      ignore(
        Typ.to_member_refs(
          ~siblings=
            Ctx.TyVarMap.(set(empty, ~key=x, ~data=Grammar.TypeRoot("T"))),
          doubled(n, var()),
        ),
      )
    ),
    at_once(
      ~count=looks,
      ~n=10,
      "resolved_items (map_member_refs), doubled",
      n => {
        let leaf =
          t(
            TypeMember({
              up: 0,
              root: TypeRoot("T"),
            }),
          );
        let items = [
          Sig.temp(
            SigType(
              TPat.temp(Var(TyVar.of_written("T"))),
              Some(int_ty()),
            ),
          ),
          Sig.temp(
            SigLet(
              Pat.fresh(Asc(Pat.fresh(Var("v")), doubled(n, leaf))),
            ),
          ),
        ];
        ignore(Typ.resolved_items(Closed(ClosedSig.of_items(items))));
      },
    ),
    at_once(
      ~count=looks,
      ~n=10,
      /* The member is shared at every leaf. This partial walk even
         reads fewer tags at depth 20 than at 10. */
      ~grows=false,
      "leave_scope, doubled",
      n => {
        let m = TyVar.of_written("m");
        let m_sig =
          t(
            Sig(
              Closed(
                ClosedSig.of_items([
                  Sig.temp(
                    SigType(
                      TPat.temp(Var(TyVar.of_written("T"))),
                      Some(int_ty()),
                    ),
                  ),
                ]),
              ),
            ),
          );
        let inner =
          Ctx.extend(
            Ctx.empty,
            VarEntry({
              name: m,
              id: Id.invalid,
              typ: m_sig,
              custom_statics: None,
              known: Known.nothing,
            }),
          );
        let leaf =
          t(
            Path(
              Select(
                t(Var(m)),
                TypeStep,
                IdTagged.FreshGrammar.Label.label("T"),
              ),
            ),
          );
        ignore(
          Typ.leave_scope(~inner, ~outer=Ctx.empty, ()).typ(
            doubled(n, leaf),
          ),
        );
      },
    ),
  ];

let shapes = [
  ("doubled", doubled),
  ("labeled", labeled),
  ("signatures", signature),
  ("functions", functions),
  ("named", named),
  ("discarded", discarded),
  ("recursive", recursive),
  ("applications", applications),
  ("a family", family(doubled)),
  ("a family of functions", family(functions)),
  ("a family of signatures", family(signature)),
];
let leaves = [
  ("Int", int_ty),
  ("x", var),
  ("?", () => t(Unknown(Internal))),
];

/* Extending the context only adds an entry. Even when x shadows an
   earlier name, it must not inspect the type already bound to y. */
let shadowing = (shape, make) =>
  test_case("a name that shadows, " ++ shape, `Quick, () =>
    List.iter([10, 20], ~f=n =>
      List.iter(
        leaves,
        ~f=((_, leaf)) => {
          let ty = make(n, leaf());
          let y = TyVar.of_written("y");
          let newest = t(Atom(Bool));
          let first = int_ty();
          let ((before, extended), reads) =
            WorkCount.counted(
              looks,
              () => {
                let ctx = Ctx.extend_alias(ctx, x, Id.invalid, first);
                let ctx = Ctx.extend_alias(ctx, y, Id.invalid, ty);
                (ctx, Ctx.extend_alias(ctx, x, Id.invalid, newest));
              },
            );
          check(int, "type reads while extending the context", 0, reads);
          check(
            bool,
            "the first type given to x",
            true,
            Option.exists(
              Ctx.lookup_alias(before, x),
              ~f=phys_equal(first),
            ),
          );
          check(
            bool,
            "the same type for y",
            true,
            Option.exists(Ctx.lookup_alias(extended, y), ~f=phys_equal(ty)),
          );
          check(
            bool,
            "the last type given to x",
            true,
            Option.exists(
              Ctx.lookup_alias(extended, x),
              ~f=phys_equal(newest),
            ),
          );
        },
      )
    )
  );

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
    times(n, ")..x"),
  );
let entry_chain = (n, first) =>
  "type T = (x0="
  ++ first
  ++ chain(~between="", n, (i, j) =>
       Printf.sprintf(", x%d=(T..x%d, T..x%d)", i, j, j)
     )
  ++ Printf.sprintf(") in let x : T..x%d = ? in 1", n);
let mutual_entries = n => {
  let all =
    String.concat(~sep=", ", List.init(n, ~f=Printf.sprintf("[T..x%d]")));
  Printf.sprintf(
    "type T = (%s) in let x : T..x0 = ? in 1",
    String.concat(
      ~sep=", ",
      List.init(n, ~f=i => Printf.sprintf("x%d=(%s)", i, all)),
    ),
  );
};
let growing_entries = n =>
  "type T(t) = (x0=t"
  ++ chain(~between="", n, (i, j) =>
       Printf.sprintf(", x%d=(T([t])..x%d, T([t])..x%d)", i, j, j)
     )
  ++ Printf.sprintf(") in let x : T(Int)..x%d = ? in 1", n);
/* Only once the type around it is known does the entry `bad` show to apply what
   is no type function. */
let nested_mistakes = n => {
  let rec go = i =>
    i == n
      ? "Int"
      : Printf.sprintf(
          "rec T%d -> (x=%s, bad=T%d..x(Int), next=%s)",
          i,
          i == 0 ? "Int" : Printf.sprintf("T%d..x", i - 1),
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
  /* Statics judges the type at each level, and there the head of `T..x` goes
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
         "type T = (x = F(R%d, T)) in let f : T..x -> T..x = fun x -> x in 1",
         n,
       )
  ),
  /* Each of two independent chains doubles the previous argument.
     Comparing their results needs each pair of owners only once. */
  program(
    ~n=QuickAndSlow.is_quick_run ? 8 : 16,
    "shared arguments of calls that make modules",
    n =>
    "type S={type T;let x:T;let read:T -> Int} in "
    ++ "let g:Int -> S=fun i -> {type T=Int;let x=i;let read=fun k->k} in "
    ++ "let f=fun (x:Int) -> fun (y:Int) -> x in let a0=1 in let b0=1 in "
    ++ chain(n, (i, j) =>
         Printf.sprintf(
           "let a%d=f(a%d)(a%d) in let b%d=f(b%d)(b%d)",
           i,
           j,
           j,
           i,
           j,
           j,
         )
       )
    ++ Printf.sprintf(
         "module P={let t=g(a%d);let z=g(b%d)} in P.t.read(P.z.x)",
         n,
         n,
       )
  ),
  program("a program with a module of nested applications", n =>
    "module M = { type F(a, b) = + C(a, b, F(a, b)); type R0 = Int; "
    ++ chain(~between="; ", n, applied)
    ++ Printf.sprintf("let v = 1 } in let x : M.R%d = ? in 1", n)
  ),
  /* Its item is checked against the line, whose names stand for what the
     signature's members before it say. */
  program("a program with a signature of types that double", n => {
    let types =
      "type R0 = Int; "
      ++ chain(~between="; ", n, (i, before) =>
           Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
         );
    Printf.sprintf(
      "module M : { %slet v : R%d } = { %slet v = ? } in M.v",
      types,
      n,
      types,
    );
  }),
  /* The module is all that is known of `R`, and goes through `?` with it. */
  program("a program with modules in tuples that go through ?", n =>
    "type R0 = { let x : Int } in "
    ++ chain(n, (i, before) =>
         Printf.sprintf("type R%d = (R%d, R%d)", i, before, before)
       )
    ++ Printf.sprintf(
         "let x : R%d = ? in let y : ? = x in let z : R%d = y in 1",
         n,
         n,
       )
  ),
  program("a program with modules in functions that go through ?", n =>
    "type R0 = { let x : Int } in "
    ++ chain(n, (i, before) =>
         Printf.sprintf("type R%d = R%d -> R%d", i, before, before)
       )
    ++ Printf.sprintf(
         "let x : R%d = ? in let y : ? = x in let z : R%d = y in 1",
         n,
         n,
       )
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
    "EvalInfo on a program with signatures in a shared type DAG",
    n => {
      let src =
        "type R0 = ({ let x : Int }, { let y : Bool }) in "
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
      Ctx.extend_alias(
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

/* Types that are nested deeply */
let deep =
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
        at_once("a type that many names lead to", (n, ty) =>
          lists(1000 - n, ty)
        ),
        at_once("a type beside a deep one", (_, ty) =>
          t(Prod([Unlabeled(lists(1002, int_ty())), Unlabeled(ty)]))
        ),
      ];
    },
  )
  @ [
    test_case(
      "a type is written out once",
      `Quick,
      () => {
        let (ctx, named) = chained(~functions=false, 8);
        let both =
          t(
            Prod([Unlabeled(lists(1002, int_ty())), Unlabeled(named(8))]),
          );
        switch (Typ.term_of(Typ.normalize(ctx, both))) {
        | Prod([_, Unlabeled(part)]) =>
          check(
            bool,
            "the same object",
            true,
            phys_equal(part, Typ.normalize(ctx, named(8))),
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
            name: TyVar.of_written("x" ++ Int.to_string(i)),
            known: Known.nothing,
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

/* Head checks can stop before the growing part. In [discarded] only
   the saved argument of the name grows, so require growth only for
   operations that visit that argument. */
let grows = (shape, operation) =>
  switch (shape, operation) {
  | (
      "discarded",
      "substitution" | "substitution of itself" | "deferred arguments" |
      "an entry" |
      "substitution in an expression's types" |
      "equality with names" |
      "what of a module goes through ?" |
      "equality of expressions",
    ) =>
    true
  | ("discarded", _)
  | ("signatures", "kinds")
  | ("functions", "a function's type" | "a list's type")
  | (
      "a family" | "a family of functions" | "a family of signatures",
      "contractive",
    ) =>
    false
  | (_, "a kind") => String.equal(shape, "applications")
  | _ => true
  };

let tests = (
  "TypWalk",
  programs
  @ shown_together
  @ resolved
  @ shared
  @ deep
  @ List.concat_map(shapes, ~f=((shape, make)) =>
      [shadowing(shape, make)]
      @ List.map(of_one, ~f=((name, f)) =>
          at_once(
            ~grows=grows(shape, name),
            ~count=looks,
            ~n=10,
            name ++ ", " ++ shape,
            n =>
            List.iter(leaves, ~f=((_, leaf)) => f(make(n, leaf())))
          )
        )
      @ List.map(
          of_two,
          ~f=((name, f)) => {
            /* The message is made of both types, written out: a quick run
               has it of smaller ones. */
            let n =
              QuickAndSlow.is_quick_run
              && String.equal(name, "a label that a message does not show")
                ? 4 : 10;
            at_once(
              ~grows=grows(shape, name),
              ~count=looks,
              ~n,
              name ++ ", " ++ shape,
              n =>
              List.iter(
                leaves,
                ~f=((_, leaf)) => {
                  f(make(n, leaf()), make(n, leaf()));
                  f(make(n, leaf()), make(n, t(Unknown(Internal))));
                  f(make(n, leaf()), make(n, t(Atom(Bool))));
                },
              )
            );
          },
        )
    ),
);
