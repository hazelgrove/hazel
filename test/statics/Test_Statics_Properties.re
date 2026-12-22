open Language;
open Test_Statics_Prelude;

/* Statics' one known failure (QCheck_Util.is_alias_loop) is let by;
   anything else it raises is a failure. */
let qcheck_statics_does_not_crash =
  QCheck.Test.make(
    ~name="Statics does not crash",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    exp => {
    switch (statics(exp)) {
    | _m => true
    | exception e when QCheck_Util.is_alias_loop(e) => true
    }
  });

let elab_type_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t): option(Typ.t) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({ana, elab_syn_ty, ctx, _}) =>
    Some(
      Typ.match_synswitch(ana, elab_syn_ty)
      |> Typ.normalize(ctx)
      |> Typ.all_ids_temp,
    )
  | None => None
  };

/* Property: running statics on the elaborated expression yields the same type
   as the original expression. A program statics cannot process, or one
   with no type recorded at its root, is not compared: `skipped` says what
   to do then (nothing, for a generated program). */
let check_elaboration_preserves_type =
    (~skipped=(_: string) => (), exp: Language.Exp.t): unit =>
  switch (safe_statics(exp)) {
  | `Skip => skipped("statics skipped the program")
  | `Ok(m_user, elab) =>
    switch (elab_type_of(m_user, exp)) {
    | None => skipped("the program has no type recorded")
    | Some(user_ty) =>
      /* Re-check with `use_mode = None`, as `CachedStatics` does for
         already-elaborated terms: `Operators.replace_*` re-specialize
         literals to the ambient mode, so a `Some(Int)` pass rewrites
         `use SInt in -?` back to an `Int` minus. */
      switch (safe_statics(~ctx=Builtins.ctx_init(None), elab)) {
      | `Skip => skipped("statics skipped the elaboration")
      | `Ok(m_elab, _) =>
        switch (elab_type_of(m_elab, elab)) {
        | None => skipped("the elaboration has no type recorded")
        | Some(elab_ty) =>
          Alcotest.check(
            testable_typ,
            "the elaborated term synthesizes the user term's type",
            QCheck_Util.erase_proof_props(user_ty),
            QCheck_Util.erase_proof_props(elab_ty),
          )
        }
      }
    }
  };

let qcheck_elaboration_preserves_type =
  QCheck.Test.make(
    ~name="Elaboration preserves type",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    exp => {
      check_elaboration_preserves_type(exp);
      true;
    },
  );

/* Property: for each user sub-expression, the parent-recorded `elab_syn_ty`
   agrees with the `elab_syn_ty` a fresh statics run produces for that sub's
   `elab_term`. Comparing against the elaborated sub rather than re-analyzing
   the user sub means the ana-driven rewrites already baked into `elab_term` --
   number-literal replacement, constructor ADT resolution, label inference --
   agree on both sides.

   Bare labels and bare ExplicitNonlabels are skipped: neither has a type
   outside its enclosing product type, so they always "differ" for reasons
   that say nothing about elaboration. MultiHoles are skipped too (see
   is_multihole). */
type syn_disagreement = {
  sub: Language.Exp.t,
  parent_ty: Typ.t,
  fresh_ty: Typ.t,
};

let show_syn_disagreement = ({sub, parent_ty, fresh_ty}: syn_disagreement) =>
  Printf.sprintf(
    "%s: parent %s, fresh %s",
    QCheck_Util.show_core_exp(sub),
    QCheck_Util.show_core_typ(parent_ty),
    QCheck_Util.show_core_typ(fresh_ty),
  );

let syn_and_elab_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t)
    : option((Typ.t, Ctx.t, Language.Exp.t)) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({elab_syn_ty, ctx, elab_term, _}) =>
    Some((elab_syn_ty, ctx, elab_term))
  | None => None
  };

let is_bare_label = (e: Language.Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Label(_)
  | ExplicitNonlabel => true
  /* Every other form is compared, a new one too: if it needs skipping, the
     property fails and says so. */
  | _ => false
  };

/* A MultiHole is broken code: statics records it as `?` on purpose, but
   elaborates it to its expression children in sequence so they still run,
   and that sequence re-checks as the last child's type (`y.(74)`'s broken
   field elaborates to `74`). The property is about well-formed terms. */
let is_multihole = (e: Language.Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | MultiHole(_) => true
  /* compared, as in is_bare_label */
  | _ => false
  };

/* A module literal checked against a type that names one of its `let`s. Its
   items are checked against the type's fields through ascriptions the
   lowering adds and the elaboration leaves out
   (ModuleHelpers.is_signature_ascription). The two agree where the item
   fits its field, and where it clashes with it, since the item is then cast
   to the field's type. They differ where the field is less precise:
   `{ let x = 48 } : (x=?)` records `(x=?)` for a term that re-checks as
   `(x=Int)`.
   TODO(#2493): drop this skip once module literals are no longer lowered
   to `let`s. */
let is_checked_module = (info_map: Statics.Map.t, e: Language.Exp.t): bool =>
  switch (Exp.term_of(e), Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
  /* the lowering ascribes only a `let` of a variable the type names
     (ModuleHelpers.modlet_pat) */
  | (Module(items), Some({ana, _})) =>
    let labels = List.map(~f=fst, ModuleHelpers.extract_ana_labels(ana));
    List.exists(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, _) =>
        switch (Pat.strip_wrappers(p).term) {
        | Var(name) => List.mem(labels, name, ~equal=String.equal)
        /* compared, as in is_bare_label */
        | _ => false
        }
      | ModType(_)
      | ModuleMod(_)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => false
      }
    );
  /* compared, as in is_bare_label */
  | _ => false
  };

let differing_subs =
    (
      ~checked_modules=false,
      ~erase_proofs=true,
      info_map: Statics.Map.t,
      exp: Language.Exp.t,
    )
    : list(syn_disagreement) => {
  let erase = (ty: Typ.t): Typ.t =>
    erase_proofs ? QCheck_Util.erase_proof_props(ty) : ty;
  let results = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, sub) => {
          if (!is_bare_label(sub)
              && !is_multihole(sub)
              && (checked_modules || !is_checked_module(info_map, sub))) {
            switch (syn_and_elab_of(info_map, sub)) {
            | None => ()
            | Some((recorded_ty, ctx, elab_term)) =>
              let parent_ty =
                recorded_ty |> Typ.normalize(ctx) |> erase |> Typ.all_ids_temp;
              /* elab_term is already elaborated: no ambient use mode, or
                 a Float negation re-specializes to Int. */
              switch (
                safe_statics(~ctx=Ctx.set_use_mode(ctx, None), elab_term)
              ) {
              | `Skip => ()
              | `Ok(m_elab, _) =>
                switch (
                  Statics.Map.lookup_exp(Exp.rep_id(elab_term), m_elab)
                ) {
                | None => ()
                | Some({elab_syn_ty, ctx: elab_ctx, _}) =>
                  let fresh_ty =
                    elab_syn_ty
                    |> Typ.normalize(elab_ctx)
                    |> erase
                    |> Typ.all_ids_temp;
                  if (!Typ.fast_equal(parent_ty, fresh_ty)) {
                    let disagreement = {
                      sub,
                      parent_ty,
                      fresh_ty,
                    };
                    results := [disagreement, ...results^];
                  };
                }
              };
            };
          };
          cont(sub);
        },
      exp,
    );
  results^;
};

let synthesis_msg = "every sub-expression's recorded elab_syn_ty agrees with a fresh synthesis";

let check_subexp_synthesis_agrees_never_skipped =
  check_no_violations_never_skipped(
    ~violations=differing_subs,
    ~show=show_syn_disagreement,
    ~msg=synthesis_msg,
  );

let qcheck_subexp_synthesis_agrees =
  QCheck.Test.make(
    ~name="Sub-expression synthesis agrees with a fresh run",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    exp => {
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg=synthesis_msg,
        exp,
      );
      true;
    },
  );

/* The aliases an elaborated term's types mention, builtin ones included.
   The runtime reads those types with no context to look one up in, so there
   should be none (StaticsBase.elab_typ expands them). A node's context
   is its own info's, else its nearest enclosing node's; a type's own
   binders (`rec`, `forall`) rebind their names. */
let elab_aliases = (info_map: Statics.Map.t, elab: Exp.t): list(string) => {
  let ctx = ref(Builtins.ctx_init(Some(Int)));
  let bound = ref([]);
  let found = ref([]);
  let f_typ = (cont, t: Typ.t) => {
    let outer = bound^;
    switch (t.term) {
    | Var(x) =>
      if (!List.mem(outer, x, ~equal=TyVar.equal) && Ctx.is_alias(ctx^, x)) {
        found := [TyVar.written(x), ...found^];
      }
    | Rec(tp, _)
    | Poly(tp, _) =>
      bound := Option.to_list(TPat.tyvar_of_utpat(tp)) @ outer
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => ()
    };
    let t = cont(t);
    bound := outer;
    t;
  };
  let f_exp = (cont, e: Exp.t) => {
    let outer = ctx^;
    switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
    | Some(info) => ctx := info.ctx
    | None => ()
    };
    let e = cont(e);
    ctx := outer;
    e;
  };
  let _ = Exp.map_term(~f_exp, ~f_typ, elab);
  List.rev(found^);
};

let qcheck_elab_carries_no_alias =
  QCheck.Test.make(
    ~name="An elaborated term carries no alias",
    ~count=2000,
    QCheck_Util.arb_exp_full(),
    exp => {
    switch (safe_statics(exp)) {
    | `Skip => true
    | `Ok(info_map, elab) =>
      switch (elab_aliases(info_map, elab)) {
      | [] => true
      | aliases =>
        QCheck.Test.fail_reportf(
          "aliases %s in %s",
          String.concat(~sep=", ", aliases),
          QCheck_Util.show_core_exp(elab),
        )
      }
    }
  });

/* `check_elaboration_preserves_type` for a fixed program: one it can't
   compare checks nothing, so fail instead. */
let check_elaboration_preserves_type_never_skipped = exp =>
  check_elaboration_preserves_type(~skipped=Alcotest.fail, exp);

let known_gap_tests = [
  /* A `let`-bound module's name stands for its type members in the body, and
     the type recorded for the whole `let` is `?` where a fresh run on the
     elaboration synthesizes those members. The full generator does not reach
     this; the curated one does (QCHECK_SEED=1, size 50).
     TODO(#2493): expect no disagreement. */
  Alcotest.test_case(
    "A let whose body's type names its module re-checks differently",
    `Quick,
    () => {
      let exp = parse_exp("let m = { type t = Bool } in ? : m");
      switch (safe_statics(exp)) {
      | `Skip => Alcotest.fail("statics skipped the program")
      | `Ok(info_map, _) =>
        Alcotest.(
          check(
            list(string),
            "the sub-expressions whose types differ",
            ["let m = { type t = Bool } in ?:m: parent ?, fresh (t=Bool)"],
            List.map(
              ~f=show_syn_disagreement,
              differing_subs(info_map, exp),
            ),
          )
        )
      };
    },
  ),
  /* `module x = def in body` is checked non-recursively but elaborates to
     a `let`, which a fresh run checks as recursive. The two differ only in
     what a `proof_of` quotes, which the properties erase, so they don't
     meet it. Compared with nothing erased, it shows.
     TODO(#2752): expect agreement. */
  Alcotest.test_case(
    "A self-referencing module binding re-checks differently with proofs unerased",
    `Quick,
    () => {
      let exp =
        parse_exp("proof_object module x = typfun y -> x in undefined end");
      switch (safe_statics(exp)) {
      | `Skip => Alcotest.fail("statics skipped the program")
      | `Ok(info_map, _) =>
        Alcotest.(
          check(
            bool,
            "every sub-expression's recorded type agrees with a fresh synthesis",
            false,
            List.is_empty(
              differing_subs(~erase_proofs=false, info_map, exp),
            ),
          )
        )
      };
    },
  ),
];

let counterexample_tests = [
  /* A placeholder `_` outside an application, behind a type alias that
     elaboration erases, must not become a second placeholder. */
  Alcotest.test_case(
    "Elaboration preserves type: _(_, (type t = Int in _))", `Quick, () =>
    check_elaboration_preserves_type_never_skipped(
      parse_exp("_(_, (type t = Int in _))"),
    )
  ),
  Alcotest.test_case(
    "Sub-expression synthesis: _(_, (type ? = () in _))", `Quick, () =>
    check_subexp_synthesis_agrees_never_skipped(
      parse_exp("_(_, (type ? = () in _))"),
    )
  ),
  /* A negation's kind must not be re-decided when its elaboration is
     re-checked. */
  Alcotest.test_case("Sub-expression synthesis: () <= - 0.000002", `Quick, () =>
    check_subexp_synthesis_agrees_never_skipped(
      parse_exp("() <= - 0.000002"),
    )
  ),
  /* A recursive alias that shadows another is bound by a renaming. Reading
     its type again renames the binder again, and the body with it. */
  Alcotest.test_case(
    "Sub-expression synthesis: type x = Int in type x = [x] in 5 : x",
    `Quick,
    () =>
    check_subexp_synthesis_agrees_never_skipped(
      parse_exp("type x = Int in type x = [x] in 5 : x"),
    )
  ),
  /* A recursive function's elaboration is a fixpoint, which synthesizes
     the type its binder is ascribed. */
  Alcotest.test_case(
    "Sub-expression synthesis: an ascribed recursive function", `Quick, () =>
    List.iter(
      [
        "let f : ? -> ? = fun x -> f(x) + 1 in f",
        "let f : Int -> ? = fun x -> f(x) in f",
        "let f = fun x -> f(x) + 1 in f",
      ],
      ~f=src =>
      check_subexp_synthesis_agrees_never_skipped(parse_exp(src))
    )
  ),
  /* The disagreement differing_subs skips (see is_checked_module): each
     program with whether its module is skipped, and whether the module's two
     types differ.
     TODO(#2493): once a checked module's recorded type and its elaboration
     agree, this goes red: delete it and the skip. */
  Alcotest.test_case(
    "A checked module records its signature's types", `Quick, () =>
    List.iter(
      [
        ("{ let x = 48 } : (x=?)", true, true),
        /* cast to the field's type, so the two agree */
        ("{ let x = 48 } : (x=Bool)", true, false),
        /* a type that names none of its fields ascribes nothing, and the
           module is compared like any other term */
        ("{ let y = 48 } : ?", false, false),
        ("{ let y = 1 } + 1", false, false),
        ("{ let y = 48 } : (x=Bool, z=Int)", false, false),
        ("{ let (x, y) = (1, 2) } : (x=Bool, y=Bool)", false, false),
      ],
      ~f=((src, skipped, differ)) => {
        let exp = parse_exp(src);
        let is_module = (e: Language.Exp.t) =>
          switch (Exp.term_of(e)) {
          | Module(_) => true
          /* asks for this one form, so any other is a no */
          | _ => false
          };
        switch (safe_statics(exp)) {
        | `Skip => Alcotest.fail("statics skipped " ++ src)
        | `Ok(info_map, _) =>
          let found = ref(false);
          let _ =
            Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  if (is_module(e) && is_checked_module(info_map, e)) {
                    found := true;
                  };
                  continue(e);
                },
              exp,
            );
          Alcotest.(
            check(bool, "its module is skipped: " ++ src, skipped, found^)
          );
          Alcotest.(
            check(
              bool,
              "the module's recorded and re-synthesized types differ: " ++ src,
              differ,
              List.exists(
                differing_subs(~checked_modules=true, info_map, exp),
                ~f=({sub, _}) =>
                is_module(sub)
              ),
            )
          );
        };
      },
    )
  ),
];

let tests = (
  "Statics.Properties",
  [
    /* `fix` types itself from its binder, so the fixpoint a recursive
       `let` elaborates to must carry the function's type there. */
    Alcotest.test_case(
      "A recursive let's fixpoint re-checks at the function's type", `Quick, () =>
      check_elaboration_preserves_type_never_skipped(
        parse_exp("let f = fun x -> f(x) in f"),
      )
    ),
    /* A module item punning on its value's only label (`let y = (y=1)` binds
       `y : Int`) is typed the way its lowered `let` is: (y=Int). */
    Alcotest.test_case(
      "Elaboration preserves type: { module y = (y=1) }", `Quick, () =>
      check_elaboration_preserves_type_never_skipped(
        parse_exp("{ module y = (y=1) }"),
      )
    ),
    QCheck_alcotest.to_alcotest(qcheck_statics_does_not_crash),
    QCheck_alcotest.to_alcotest(qcheck_elaboration_preserves_type),
    QCheck_alcotest.to_alcotest(qcheck_subexp_synthesis_agrees),
    QCheck_alcotest.to_alcotest(qcheck_elab_carries_no_alias),
    Alcotest.test_case(
      "An elaboration carries no alias: a fixpoint's body cast, builtins",
      `Quick,
      () =>
      List.iter(
        [
          "type T = Int -> Int in (fix (f : T) -> fun x -> x)(1)",
          "Some(1) : Option",
          "let f : Option -> Ord = fun x -> ? in f",
        ],
        ~f=src => {
          let exp = parse_exp(src);
          let (info_map, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          Alcotest.(
            check(
              list(string),
              "aliases in the elaboration of " ++ src,
              [],
              elab_aliases(info_map, elab),
            )
          );
        },
      )
    ),
  ]
  @ known_gap_tests
  @ counterexample_tests,
);
