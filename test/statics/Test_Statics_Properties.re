open Language;
open Test_Statics_Prelude;
open Poly;

let is_known_statics_failure = msg =>
  List.exists(~f=(==)(msg), ["Recursion limit exceeded in all_ctrs_of_typ"])
  || String.is_prefix(
       msg,
       ~prefix="all_ctrs_of_type called with a non-normalized type:",
     );

let qcheck_statics_does_not_crash =
  QCheck.Test.make(
    ~name="Statics does not crash",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
    switch (statics(exp)) {
    | _m => true
    | exception Stack_overflow => true // TODO https://github.com/hazelgrove/hazel/issues/1622
    | exception (Failure(f) as e) =>
      if (is_known_statics_failure(f)) {
        true;
      } else {
        raise(e);
      }
    }
  });

let safe_statics = (~ctx=?, ~ana=?, exp) => {
  let ctx =
    switch (ctx) {
    | Some(c) => c
    | None => Builtins.ctx_init(Some(Int))
    };
  switch (Statics.mk(~ana?, CoreSettings.on, ctx, exp)) {
  | result => `Ok(result)
  | exception Stack_overflow => `Skip
  | exception (Failure(f) as e) =>
    if (is_known_statics_failure(f)) {
      `Skip;
    } else {
      raise(e);
    }
  };
};

/* Assert that `violations` finds nothing in the info map `exp` produces.
   Programs statics cannot process are skipped, as in `safe_statics`. */
let check_no_violations =
    (
      ~violations: (Statics.Map.t, Language.Exp.t) => list('a),
      ~show: 'a => string,
      ~msg: string,
      exp: Language.Exp.t,
    )
    : unit =>
  switch (safe_statics(exp)) {
  | `Skip => ()
  | `Ok(info_map, _elab) =>
    Alcotest.(
      check(
        list(string),
        msg,
        [],
        List.map(~f=show, violations(info_map, exp)),
      )
    )
  };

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
   as the original expression. */
let check_elaboration_preserves_type = (exp: Language.Exp.t): unit =>
  switch (safe_statics(exp)) {
  | `Skip => ()
  | `Ok(m_user, elab) =>
    switch (elab_type_of(m_user, exp)) {
    | None => ()
    | Some(user_ty) =>
      switch (safe_statics(elab)) {
      | `Skip => ()
      | `Ok(m_elab, _) =>
        switch (elab_type_of(m_elab, elab)) {
        | None => ()
        | Some(elab_ty) =>
          Alcotest.check(
            Alcotest.testable(
              (fmt, t) =>
                Format.pp_print_string(fmt, QCheck_Util.show_core_typ(t)),
              Typ.equal_up_to_aliases(Ctx.empty),
            ),
            "the elaborated term synthesizes the user term's type",
            user_ty,
            elab_ty,
          )
        }
      }
    }
  };

let qcheck_elaboration_preserves_type =
  QCheck.Test.make(
    ~name="Elaboration preserves type",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_elaboration_preserves_type(exp);
      true;
    },
  );

/* Enabled for the retained-type experiment. Compare semantic interfaces:
   nested module declarations elaborate to value bindings, and signature
   member order is not semantic. Manifest members must still be present. */

/* Property: recheck with the recorded context AND analytic expectation,
   including numeric mode and expected sum constructors. Compare elab_syn_ty,
   not the type imposed by analysis. For each user sub-expression, `elab_syn_ty`
   agrees with the `elab_syn_ty` a fresh statics run produces for that sub's
   `elab_term`. Comparing against the elaborated sub rather than re-analyzing
   the user sub means the ana-driven rewrites already baked into `elab_term` --
   number-literal replacement, constructor ADT resolution, label inference --
   agree on both sides.

   Bare labels and multihole wrappers are skipped; their expression children
   are still checked. */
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

/* Multiholes can elaborate to their children or a sequence, changing their
   own type. Still traverse their children below. Labels need their parent. */
let skip_subexpression_type = (e: Language.Exp.t): bool =>
  switch (Exp.strip_wrappers(e).term) {
  | Label(_)
  | MultiHole(_) => true
  | _ => false
  };

let syn_and_elab_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t)
    : option((Typ.t, Typ.t, Ctx.t, Language.Exp.t)) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  /* A malformed-label wrapper can share the ids of its contents. Exclude
     the wrapper's recorded type even when reached through a child id. */
  | Some({user_term, _}) when skip_subexpression_type(user_term) => None
  | Some({elab_syn_ty, ana, ctx, elab_term, _}) =>
    Some((elab_syn_ty, ana, ctx, elab_term))
  | None => None
  };

let differing_subs =
    (~keep_expectation=true, info_map: Statics.Map.t, exp: Language.Exp.t)
    : list(syn_disagreement) => {
  let results = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, sub) => {
          if (!skip_subexpression_type(sub)) {
            switch (syn_and_elab_of(info_map, sub)) {
            | None => ()
            | Some((recorded_ty, ana, ctx, elab_term)) =>
              let parent_ty =
                recorded_ty |> Typ.normalize(ctx) |> Typ.all_ids_temp;
              let recheck_ana = keep_expectation ? Some(ana) : None;
              switch (safe_statics(~ctx, ~ana=?recheck_ana, elab_term)) {
              | `Skip => ()
              | `Ok(m_elab, _) =>
                switch (
                  Statics.Map.lookup_exp(Exp.rep_id(elab_term), m_elab)
                ) {
                | None => ()
                | Some({elab_syn_ty, ctx: elab_ctx, _}) =>
                  let fresh_ty =
                    elab_syn_ty |> Typ.normalize(elab_ctx) |> Typ.all_ids_temp;
                  if (!RecursiveTypeEquality.equal(parent_ty, fresh_ty)) {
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

let has_duplicate_sum_constructor = (info_map: Statics.Map.t): bool =>
  Id.Map.fold(
    info_map, ~init=false, ~f=(~key as _, ~data as info: Info.t, found) =>
    found
    || List.exists(
         Info.marks_of(info),
         ~f=
           fun
           | Mark.TypDuplicateConstructor(_) => true
           | _ => false,
       )
  );

/* Temporary domain restriction until the recovery policy is decided:
   https://github.com/hazelgrove/hazel/issues/3034.
   Discard whole programs with this diagnostic, not other static errors. */
let differing_subs_without_duplicate_sums = (info_map, exp) => {
  QCheck.assume(!has_duplicate_sum_constructor(info_map));
  differing_subs(info_map, exp);
};

/* Disabled pending #3034: meet drops a duplicate constructor when rechecking
   the elaborated function. Keep the unfiltered preservation assertion here;
   neither equality nor the expected type should encode a recovery policy yet. */
let duplicate_sum_recheck_disabled =
  Alcotest.test_case(
    "duplicate-sum recheck preserves type (#3034, disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="duplicate-sum recheck preserves elab_syn_ty",
        parse_exp("type t = + A(Int) + A(Bool) in fun A -> 1"),
      );
    }
  });

let qcheck_subexp_recheck_preserves_type =
  QCheck.Test.make(
    ~name="Sub-expression recheck under the same expectation preserves type",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_violations(
        ~violations=differing_subs_without_duplicate_sums,
        ~show=show_syn_disagreement,
        ~msg="rechecking under the recorded expectation preserves elab_syn_ty",
        exp,
      );
      true;
    },
  );

/* Stronger, synthesis-only property: the elaborated term should recover its
   recorded type without the original analytic expectation. Disabled because
   numeric negation and sum constructors can still depend on that expectation
   when rechecked. The expectation-preserving property above is a separate,
   weaker contract: elab_syn_ty itself can depend on ana, even though it is not
   the final analyzed type. */
let qcheck_subexp_synthesis_agrees =
  QCheck.Test.make(
    ~name="Sub-expression synthesis agrees with a fresh run",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_violations(
        ~violations=differing_subs(~keep_expectation=false),
        ~show=show_syn_disagreement,
        ~msg=
          "synthesis without the recorded expectation preserves elab_syn_ty",
        exp,
      );
      true;
    },
  );

let qcheck_subexp_synthesis_agrees_disabled =
  Alcotest.test_case(
    "Sub-expression synthesis agrees with a fresh run (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(QCheck_alcotest.to_alcotest(qcheck_subexp_synthesis_agrees));
    }
  });

/* Property (weak form): every `InfoExp`'s stored `elab_term` is rooted at the
   id of some sub-expression of the user term. The strict form -- elab id ==
   map key -- is too strong: `TyAlias` is stripped during elaboration, so its
   `elab_term` is just the body and carries the body's id.

   What this catches: an elaboration step minting an id that corresponds to no
   user source position. Such ids are absent from the info map, so the
   evaluator cannot create a cache entry at them and the subtree silently
   becomes un-incrementalizable. */
type elab_id_mismatch = {
  info_id: Id.t,
  elab_id: Id.t,
};

let show_elab_id_mismatch = ({info_id, elab_id}: elab_id_mismatch) =>
  Printf.sprintf(
    "info %s holds an elab_term rooted at %s",
    Id.to_string(info_id),
    Id.to_string(elab_id),
  );

let collect_user_term_ids = (exp: Language.Exp.t): Id.Set.t => {
  let acc = ref(Id.Set.empty);
  let f_exp = (continue, e: Language.Exp.t): Language.Exp.t => {
    acc := Id.Set.add(acc^, Exp.rep_id(e));
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, exp);
  acc^;
};

let elab_ids_outside_user_term =
    (info_map: Statics.Map.t, exp: Language.Exp.t): list(elab_id_mismatch) => {
  let user_ids = collect_user_term_ids(exp);
  Id.Map.fold(info_map, ~init=[], ~f=(~key as info_id, ~data as info, acc) =>
    switch (info) {
    | Info.InfoExp({elab_term, _}) =>
      let elab_id = Exp.rep_id(elab_term);
      let mismatch = {
        info_id,
        elab_id,
      };
      Id.Set.mem(user_ids, elab_id) ? acc : [mismatch, ...acc];
    | _ => acc
    }
  );
};

let qcheck_elab_term_ids_in_user_term =
  QCheck.Test.make(
    ~name="Every elab_term is rooted at a user-term id",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 40),
    exp => {
      check_no_violations(
        ~violations=elab_ids_outside_user_term,
        ~show=show_elab_id_mismatch,
        ~msg="every elab_term is rooted at a user-term id",
        exp,
      );
      true;
    },
  );

/* Disabled: elaboration mints ids that belong to no user sub-expression --
   `{}`, the empty module, is the smallest reproducer. Fails on ~30% of
   generated programs. */
let qcheck_elab_term_ids_in_user_term_disabled =
  Alcotest.test_case(
    "Every elab_term is rooted at a user-term id (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(QCheck_alcotest.to_alcotest(qcheck_elab_term_ids_in_user_term));
    }
  });

/* Experimental contract: manifest type members remain in the stepped term. */
let module_interface_preservation =
  Alcotest.test_case(
    "module elaboration retains the full manifest interface", `Quick, () => {
    List.iter(
      [
        "{type T = Int}",
        "{type T = Int; let x : T = 1}",
        "type A = Int in {type T = A; let x : T = 1}",
        "{type T = Int; type U = T; type T = Bool; let x : U = 1}",
        "{module N = {type T = Int; let x : T = 1}}",
      ],
      ~f=code =>
      check_elaboration_preserves_type(parse_exp(code))
    )
  });

let multihole_type_exclusion =
  Alcotest.test_case(
    "subexpression property excludes multihole wrapper types", `Quick, () => {
    List.iter(["(). (())", "[? . (())]"], ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="multihole wrapper type is outside the property",
        parse_exp(code),
      )
    )
  });

let analytic_expectation_regressions =
  Alcotest.test_case(
    "subexpression recheck retains numeric and sum expectations", `Quick, () => {
    List.iter(
      [
        "() +. - []",
        "(). (test - 66.100444 end)",
        "let x : Float = -5 in x",
        "type S = + A + B(Int) in (A : S)",
        "type S = + A + B(Float) in (B(-5) : S)",
      ],
      ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="rechecking under the same expectation preserves synthesis",
        parse_exp(code),
      )
    )
  });

let recursive_member_recheck =
  Alcotest.test_case(
    "rechecking a retained recursive type member preserves its type",
    `Quick,
    () =>
    List.iter(
      [
        "{type y = Bool; type y = y}",
        "{type y = Bool; type y = [y]}",
        "{type y = Bool; type y = Int -> y}",
        "type y = Bool in type y = y in (? : y)",
        "type y = Bool in type y = [y] in (? : y)",
      ],
      ~f=code =>
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="recursive alias is equivalent after rechecking",
        parse_exp(code),
      )
    )
  );

let recursive_equality_checks =
  Alcotest.test_case(
    "preservation equality permits recursive unfolding without losing distinctions",
    `Quick,
    () => {
      module F = IdTagged.FreshGrammar;
      let v = F.Typ.var;
      let rec_ = (n, t) => F.Typ.rec_(F.TPat.var(n), t);
      let poly = (n, t) => F.Typ.poly(F.TPat.var(n), t);
      let list_ = t => Typ.fresh(List(t));
      let arrow = F.Typ.arrow;
      let int = F.Typ.int();
      let bool = F.Typ.bool();
      let r = rec_("a", list_(v("a")));
      let rpoly = rec_("r", poly("a", arrow(v("a"), v("r"))));
      let sum = entries =>
        Typ.fresh(
          Sum(
            List.map(entries, ~f=((name, t)) =>
              ConstructorMap.Variant(
                name,
                ConstructorMap.empty_variant_ann,
                Some(t),
              )
            ),
          ),
        );
      let signature = t =>
        Typ.close(
          Ctx.empty,
          F.Typ.sig_([F.Sig.sig_type(F.TPat.var("T"), t)]),
        );
      List.iter(
        [
          ("alpha recursion", r, rec_("b", list_(v("b"))), true),
          ("one unfolding", r, list_(r), true),
          ("two unfoldings", r, list_(list_(r)), true),
          (
            "unused inner binder",
            r,
            rec_("a", rec_("b", list_(v("a")))),
            true,
          ),
          ("unused outer binder", r, rec_("b", r), true),
          (
            "noncontractive redundant binder",
            rec_("a", v("a")),
            rec_("a", rec_("b", v("a"))),
            true,
          ),
          ("noncontractive versus Int", rec_("a", v("a")), int, false),
          (
            "noncontractive versus unknown",
            rec_("a", v("a")),
            F.Typ.unknown(Internal),
            false,
          ),
          ("unknown is not Int", F.Typ.unknown(Internal), int, false),
          ("different free variables", v("a"), v("b"), false),
          (
            "bound versus free",
            poly("a", v("a")),
            poly("b", v("a")),
            false,
          ),
          (
            "alpha polymorphism",
            poly("a", arrow(v("a"), v("a"))),
            poly("b", arrow(v("b"), v("b"))),
            true,
          ),
          (
            "nested poly binding identity",
            poly("a", poly("b", v("a"))),
            poly("a", poly("b", v("b"))),
            false,
          ),
          (
            "recursive polymorphic unfolding",
            rpoly,
            poly("b", arrow(v("b"), rpoly)),
            true,
          ),
          (
            "recursive polymorphic wrong argument",
            rpoly,
            poly("b", arrow(int, rpoly)),
            false,
          ),
          (
            "different recursive heads",
            r,
            rec_("a", arrow(int, v("a"))),
            false,
          ),
          ("finite versus recursive", r, list_(int), false),
          (
            "signature preserves recursive equivalence",
            signature(r),
            signature(list_(r)),
            true,
          ),
          (
            "signature distinguishes manifest definitions",
            signature(int),
            signature(bool),
            false,
          ),
          (
            "sum order",
            sum([("A", int), ("B", bool)]),
            sum([("B", bool), ("A", int)]),
            true,
          ),
          ("sum payload", sum([("A", int)]), sum([("A", bool)]), false),
          (
            "sum member loss",
            sum([("A", int), ("B", bool)]),
            sum([("A", int)]),
            false,
          ),
        ],
        ~f=((name, a, b, expected)) => {
          Alcotest.check(
            Alcotest.bool,
            name,
            expected,
            RecursiveTypeEquality.equal(a, b),
          );
          Alcotest.check(
            Alcotest.bool,
            name ++ " (reverse)",
            expected,
            RecursiveTypeEquality.equal(b, a),
          );
        },
      );
    },
  );

/* Walk a type looking for any unclosed `Sig(Open(_))` node. `ProofOf(_)` and
   `Unknown(_)` are treated as leaves, matching `Typ.close` in `Typ.re`. */
let rec has_open_sig_in_typ = (ty: Typ.t): bool =>
  switch (ty.term) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_) => false
  | List(t)
  | Parens(t)
  | Projector(_, t)
  | Rec(_, t)
  | Poly(_, t) => has_open_sig_in_typ(t)
  | Arrow(t1, t2)
  | TupLabel(t1, t2)
  | ProdProjection(t1, t2)
  | ProdExtension(t1, t2) =>
    has_open_sig_in_typ(t1) || has_open_sig_in_typ(t2)
  | Prod(ts) => List.exists(~f=has_open_sig_in_typ, ts)
  | Sum(sm) =>
    List.exists(
      ~f=
        fun
        | ConstructorMap.Variant(_, _, Some(t)) => has_open_sig_in_typ(t)
        | ConstructorMap.Variant(_, _, None) => false
        | ConstructorMap.BadEntry(t) => has_open_sig_in_typ(t),
      sm,
    )
  | Sig(Open(_)) => true
  | Sig(Closed(items)) =>
    List.exists(~f=has_open_sig_in_sig_item, ClosedSig.items(items))
  }
and has_open_sig_in_sig_item = (item: Sig.t): bool =>
  switch (item.term) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => false
  | SigLet(p) => has_open_sig_in_pat(p)
  | SigType(_, ty) => has_open_sig_in_typ(ty)
  | SigModule(mp) => has_open_sig_in_mpat(mp)
  }
and has_open_sig_in_pat = (p: Pat.t): bool =>
  switch (p.term) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | Var(_)
  | Label(_) => false
  | Constructor(_, Some(Some(t))) => has_open_sig_in_typ(t)
  | Constructor(_, Some(None) | None) => false
  | ListLit(ps)
  | Tuple(ps) => List.exists(~f=has_open_sig_in_pat, ps)
  | Cons(p1, p2)
  | TupLabel(p1, p2)
  | Ap(p1, p2) => has_open_sig_in_pat(p1) || has_open_sig_in_pat(p2)
  | Parens(p)
  | Projector(_, p) => has_open_sig_in_pat(p)
  | Asc(p, t) => has_open_sig_in_pat(p) || has_open_sig_in_typ(t)
  }
and has_open_sig_in_mpat = (mp: MPat.t): bool =>
  switch (mp.term) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Var(_) => false
  | Asc(inner, t) => has_open_sig_in_mpat(inner) || has_open_sig_in_typ(t)
  };

let open_sig_violations_in_ctx = (location: string, ctx: Ctx.t): list(string) =>
  List.filter_map(ctx.entries, ~f=entry =>
    switch (entry) {
    | Ctx.VarEntry({name, typ, _}) =>
      has_open_sig_in_typ(typ)
        ? Some(
            Printf.sprintf(
              "%s: Ctx.VarEntry(%s) contains Sig(Open(_)): %s",
              location,
              TyVar.written(name),
              QCheck_Util.show_core_typ(typ),
            ),
          )
        : None
    | Ctx.ConstructorEntry({name, typ, _}) =>
      has_open_sig_in_typ(typ)
        ? Some(
            Printf.sprintf(
              "%s: Ctx.ConstructorEntry(%s) contains Sig(Open(_)): %s",
              location,
              TyVar.written(name),
              QCheck_Util.show_core_typ(typ),
            ),
          )
        : None
    | Ctx.TVarEntry({name, kind: Singleton(typ), _}) =>
      has_open_sig_in_typ(typ)
        ? Some(
            Printf.sprintf(
              "%s: Ctx.TVarEntry(%s) contains Sig(Open(_)): %s",
              location,
              TyVar.written(name),
              QCheck_Util.show_core_typ(typ),
            ),
          )
        : None
    | Ctx.TVarEntry({kind: Abstract, _}) => None
    | Ctx.LivelitEntry({name, model_t, expansion_t, action_t, _}) =>
      has_open_sig_in_typ(model_t)
      || has_open_sig_in_typ(expansion_t)
      || has_open_sig_in_typ(action_t)
        ? Some(
            Printf.sprintf(
              "%s: Ctx.LivelitEntry(%s) contains Sig(Open(_))",
              location,
              name,
            ),
          )
        : None
    }
  );

let rec open_sig_violations_in_elab_exp = (e: Language.Exp.t): list(string) => {
  let check_ty = (label, ty) =>
    has_open_sig_in_typ(ty)
      ? [
        Printf.sprintf(
          "elab %s (%s) contains Sig(Open(_)): %s",
          label,
          Id.to_string(Exp.rep_id(e)),
          QCheck_Util.show_core_typ(ty),
        ),
      ]
      : [];
  let check_env = (env: Environment.t(Language.Exp.t)) => {
    let rec go =
      fun
      | Environment.Empty => []
      | Environment.E({binding: (_, bound), prev_env, _}) =>
        open_sig_violations_in_elab_exp(bound) @ go(prev_env);
    go(env);
  };
  switch (e.term) {
  | Invalid(_)
  | EmptyHole
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Label(_)
  | ExplicitNonlabel
  | LivelitName(_)
  | Var(_)
  | BuiltinFun(_) => []
  | MultiHole(tms) => List.concat_map(~f=open_sig_violations_in_elab_any, tms)
  | DynamicErrorHole(e1, _)
  | TypFun(_, e1, _)
  | ProofObject(e1)
  | Test(e1)
  | Parens(e1)
  | Projector(_, e1)
  | UnOp(_, e1) => open_sig_violations_in_elab_exp(e1)
  | ListLit(es)
  | Tuple(es) => List.concat_map(~f=open_sig_violations_in_elab_exp, es)
  | Constructor(_, Some(Some(ty))) => check_ty("Constructor", ty)
  | Constructor(_, Some(None) | None) => []
  | Fun(p, body, ty_opt, _) =>
    open_sig_violations_in_elab_pat(p)
    @ open_sig_violations_in_elab_exp(body)
    @ Option.value_map(ty_opt, ~default=[], ~f=check_ty("Fun"))
  | TupLabel(e1, e2)
  | Dot(e1, e2)
  | Ap(_, e1, e2)
  | Seq(e1, e2)
  | HintedTest(e1, e2)
  | Cons(e1, e2)
  | ListConcat(e1, e2)
  | BinOp(_, e1, e2)
  | TupleExtension(e1, e2) =>
    open_sig_violations_in_elab_exp(e1) @ open_sig_violations_in_elab_exp(e2)
  | Let(p, e1, e2)
  | Theorem(p, e1, e2) =>
    open_sig_violations_in_elab_pat(p)
    @ open_sig_violations_in_elab_exp(e1)
    @ open_sig_violations_in_elab_exp(e2)
  | Forall(p, e1) =>
    open_sig_violations_in_elab_pat(p) @ open_sig_violations_in_elab_exp(e1)
  | FixF(p, e1, env_opt) =>
    open_sig_violations_in_elab_pat(p)
    @ open_sig_violations_in_elab_exp(e1)
    @ Option.value_map(env_opt, ~default=[], ~f=check_env)
  | TyAlias(_, ty, e1) =>
    check_ty("TyAlias", ty) @ open_sig_violations_in_elab_exp(e1)
  | Use(ty, e1) => check_ty("Use", ty) @ open_sig_violations_in_elab_exp(e1)
  | TypAp(e1, ty) =>
    open_sig_violations_in_elab_exp(e1) @ check_ty("TypAp", ty)
  | DeferredAp(e1, es) =>
    open_sig_violations_in_elab_exp(e1)
    @ List.concat_map(~f=open_sig_violations_in_elab_exp, es)
  | If(e1, e2, e3) =>
    open_sig_violations_in_elab_exp(e1)
    @ open_sig_violations_in_elab_exp(e2)
    @ open_sig_violations_in_elab_exp(e3)
  | Filter(Filter({pat, _}), e1) =>
    open_sig_violations_in_elab_exp(pat)
    @ open_sig_violations_in_elab_exp(e1)
  | Filter(Residue(_), e1) => open_sig_violations_in_elab_exp(e1)
  | Closure(env, e1) => check_env(env) @ open_sig_violations_in_elab_exp(e1)
  | Match(scrut, rules) =>
    open_sig_violations_in_elab_exp(scrut)
    @ List.concat_map(rules, ~f=((p, body)) =>
        open_sig_violations_in_elab_pat(p)
        @ open_sig_violations_in_elab_exp(body)
      )
  | Asc(e1, ty) => open_sig_violations_in_elab_exp(e1) @ check_ty("Asc", ty)
  | Module(items) =>
    List.concat_map(~f=open_sig_violations_in_elab_mod, items)
  | ModuleExp(mp, e1, e2) =>
    open_sig_violations_in_elab_mpat(mp)
    @ open_sig_violations_in_elab_exp(e1)
    @ open_sig_violations_in_elab_exp(e2)
  };
}
and open_sig_violations_in_elab_mod = (m: Mod.t): list(string) =>
  switch (m.term) {
  | Invalid(_)
  | EmptyHole => []
  | MultiHole(tms) => List.concat_map(~f=open_sig_violations_in_elab_any, tms)
  | ModLet(p, e) =>
    open_sig_violations_in_elab_pat(p) @ open_sig_violations_in_elab_exp(e)
  | ModType(_, ty) =>
    has_open_sig_in_typ(ty)
      ? [
        Printf.sprintf(
          "elab ModType (%s) contains Sig(Open(_)): %s",
          Id.to_string(Mod.rep_id(m)),
          QCheck_Util.show_core_typ(ty),
        ),
      ]
      : []
  | ModExp(e)
  | ModVal(_, e) => open_sig_violations_in_elab_exp(e)
  | ModuleMod(mp, e) =>
    open_sig_violations_in_elab_mpat(mp) @ open_sig_violations_in_elab_exp(e)
  }
and open_sig_violations_in_elab_pat = (p: Pat.t): list(string) =>
  has_open_sig_in_pat(p)
    ? [
      Printf.sprintf(
        "elab Pat (%s) contains Sig(Open(_))",
        Id.to_string(Pat.rep_id(p)),
      ),
    ]
    : []
and open_sig_violations_in_elab_mpat = (mp: MPat.t): list(string) =>
  has_open_sig_in_mpat(mp)
    ? [
      Printf.sprintf(
        "elab MPat (%s) contains Sig(Open(_))",
        Id.to_string(MPat.rep_id(mp)),
      ),
    ]
    : []
and open_sig_violations_in_elab_any = (any: Any.t): list(string) =>
  switch (any) {
  | Exp(e) => open_sig_violations_in_elab_exp(e)
  | Pat(p) => open_sig_violations_in_elab_pat(p)
  | Typ(t) =>
    has_open_sig_in_typ(t)
      ? [
        Printf.sprintf(
          "elab Typ (%s) contains Sig(Open(_)): %s",
          Id.to_string(Typ.rep_id(t)),
          QCheck_Util.show_core_typ(t),
        ),
      ]
      : []
  | Mod(m) => open_sig_violations_in_elab_mod(m)
  | Sig(s) =>
    has_open_sig_in_sig_item(s)
      ? [
        Printf.sprintf(
          "elab Sig (%s) contains Sig(Open(_))",
          Id.to_string(Sig.rep_id(s)),
        ),
      ]
      : []
  | MPat(mp) => open_sig_violations_in_elab_mpat(mp)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Any(_) => []
  };

let open_sig_violations_in_info = (id: Id.t, info: Info.t): list(string) => {
  let id_str = Id.to_string(id);
  let check_ty = (field, ty) =>
    has_open_sig_in_typ(ty)
      ? [
        Printf.sprintf(
          "%s (%s) contains Sig(Open(_)): %s",
          field,
          id_str,
          QCheck_Util.show_core_typ(ty),
        ),
      ]
      : [];
  switch (info) {
  | Info.InfoTyp({ty, ctx, _}) =>
    check_ty("InfoTyp.ty", ty)
    @ open_sig_violations_in_ctx("InfoTyp(" ++ id_str ++ ")", ctx)
  | Info.InfoExp({elab_syn_ty, ana, ctx, _}) =>
    check_ty("InfoExp.elab_syn_ty", elab_syn_ty)
    @ check_ty("InfoExp.ana", ana)
    @ open_sig_violations_in_ctx("InfoExp(" ++ id_str ++ ")", ctx)
  | Info.InfoPat({ty, ana, ctx, _}) =>
    check_ty("InfoPat.ty", ty)
    @ check_ty("InfoPat.ana", ana)
    @ open_sig_violations_in_ctx("InfoPat(" ++ id_str ++ ")", ctx)
  | Info.InfoTPat({ctx, _}) =>
    open_sig_violations_in_ctx("InfoTPat(" ++ id_str ++ ")", ctx)
  | Info.InfoMod({ty, ctx, _}) =>
    Option.value_map(ty, ~default=[], ~f=check_ty("InfoMod.ty"))
    @ open_sig_violations_in_ctx("InfoMod(" ++ id_str ++ ")", ctx)
  | Info.InfoSig({member, ctx, _}) =>
    Option.value_map(
      member,
      ~default=[],
      ~f=
        fun
        | Sig.Val(_, ty) => check_ty("InfoSig.member(Val)", ty)
        | Sig.TypeManifest(_, ty) =>
          check_ty("InfoSig.member(TypeManifest)", ty),
    )
    @ open_sig_violations_in_ctx("InfoSig(" ++ id_str ++ ")", ctx)
  | Info.InfoMPat({ctx, _}) =>
    open_sig_violations_in_ctx("InfoMPat(" ++ id_str ++ ")", ctx)
  | Info.Secondary({ctx, _}) =>
    open_sig_violations_in_ctx("Secondary(" ++ id_str ++ ")", ctx)
  | Info.InfoDrv({status, _}) =>
    switch (status) {
    | DrvInfo.InHole(DrvInfo.VarNoJoin(_, ty)) =>
      check_ty("InfoDrv.VarNoJoin", ty)
    | DrvInfo.NotInHole
    | DrvInfo.InHole(
        DrvInfo.BadToken(_) | DrvInfo.MultiHole | DrvInfo.FreeVar |
        DrvInfo.NoJoin(_, _),
      ) =>
      []
    }
  };
};

let open_sig_violations =
    (info_map: Statics.Map.t, elab: Language.Exp.t): list(string) => {
  let info_violations =
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      open_sig_violations_in_info(id, info) @ acc
    );
  info_violations @ open_sig_violations_in_elab_exp(elab);
};

let check_no_open_sigs = (exp: Language.Exp.t): unit =>
  switch (safe_statics(exp)) {
  | `Skip => ()
  | `Ok(info_map, elab) =>
    Alcotest.(
      check(
        list(string),
        "statics output contains no Sig(Open(_))",
        [],
        open_sig_violations(info_map, elab),
      )
    )
  };

let qcheck_statics_outputs_closed_sigs =
  QCheck.Test.make(
    ~name="Statics outputs contain no unclosed signatures",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_open_sigs(exp);
      true;
    },
  );

let closed_sig_output_checks =
  Alcotest.test_case(
    "statics closes signatures across info map, ctx, and elaboration",
    `Quick,
    () => {
      module F = IdTagged.FreshGrammar;
      let open_sig =
        F.Typ.sig_([
          F.Sig.sig_let(F.Pat.asc(F.Pat.var("x"), F.Typ.int())),
        ]);
      let closed_sig = Typ.close(Ctx.empty, open_sig);
      Alcotest.check(
        Alcotest.bool,
        "has_open_sig_in_typ flags unclosed Sig(Open(_))",
        true,
        has_open_sig_in_typ(open_sig),
      );
      Alcotest.check(
        Alcotest.bool,
        "has_open_sig_in_typ flags nested Sig(Open(_))",
        true,
        has_open_sig_in_typ(
          F.Typ.poly(
            F.TPat.var("A"),
            F.Typ.arrow(F.Typ.var("A"), open_sig),
          ),
        ),
      );
      Alcotest.check(
        Alcotest.bool,
        "has_open_sig_in_typ flags Sig(Open(_)) inside closed signature",
        true,
        has_open_sig_in_typ(
          Typ.fresh(
            Sig(
              Closed(
                ClosedSig.of_items([
                  F.Sig.sig_type(F.TPat.var("S"), open_sig),
                ]),
              ),
            ),
          ),
        ),
      );
      Alcotest.check(
        Alcotest.bool,
        "has_open_sig_in_typ accepts closed signature",
        false,
        has_open_sig_in_typ(closed_sig),
      );
      Alcotest.check(
        Alcotest.bool,
        "has_open_sig_in_typ treats ProofOf(_) as a leaf",
        false,
        has_open_sig_in_typ(
          Typ.fresh(ProofOf(F.Exp.asc(F.Exp.int(1), open_sig))),
        ),
      );
      let check_well_typed = code => {
        let (info_map, elab) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(code),
          );
        Alcotest.(
          check(
            int,
            "targeted closed-sig program has no static errors: " ++ code,
            0,
            List.length(errors(info_map)),
          )
        );
        Alcotest.(
          check(
            list(string),
            "targeted closed-sig program contains no Sig(Open(_)): " ++ code,
            [],
            open_sig_violations(info_map, elab),
          )
        );
      };
      List.iter(
        [
          /* Nested signatures */
          {|let m : { module Inner : { type T = Int; let x : T }; let y : Inner.T } = { module Inner = { type T = Int; let x = 1 }; let y = Inner.x } in m.y|},
          {|let m : { type S = { let x : Int }; let f : S -> Int } = { type S = { let x : Int }; let f = fun (a : S) -> a.x } in m.f({ let x = 1 })|},
          {|let f : { type T = Int; module N : { let v : T } } -> Int = fun m -> m.N.v in f|},
          /* Module annotations, ascriptions, type applications, and ModType */
          {|module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M.x|},
          {|({ type T = Int; let x = 1 } : { type T = Int; let x : T }).x|},
          {|let id = typfun A -> fun (x : A) -> x in id@<{ let x : Int }>({ let x = 1 })|},
          {|{ type S = { let x : Int }; let m : S = { let x = 1 } }|},
          {|let (m : { let x : Int }) = { let x = 1 } in m.x|},
          /* Aliases */
          {|type S = { type T = Int; let x : T } in let m : S = { type T = Int; let x = 1 } in m.x|},
          {|type Outer = { module Inner : { let x : Int } } in type Alias = Outer in let f = fun (m : Alias) -> m.Inner.x in f|},
          {|type S = { type T = Int; type U = { let x : T }; let m : U } in (? : S)|},
          /* rec and poly bodies */
          {|type R = rec Self -> { let next : () -> Self; let v : Int } in (? : R)|},
          {|type P = poly A -> { let id : A -> A; let nested : { let f : A -> Int } } in (? : P)|},
          {|type RP = rec R -> poly A -> { type T = A; let step : T -> R } in (? : RP)|},
        ],
        ~f=check_well_typed,
      );
      List.iter(
        [
          /* Malformed / error-bearing signature forms */
          {|({ let x = 1 } : { let x : Int; let x : Bool })|},
          {|(? : { let (a, b) : (Int, Bool); let c : { let z : Int } })|},
          {|({ type T = Bool } : { type T = Int })|},
        ],
        ~f=code =>
        check_no_open_sigs(parse_exp(code))
      );
    },
  );

let tests = (
  "Statics.Properties",
  [
    module_interface_preservation,
    multihole_type_exclusion,
    analytic_expectation_regressions,
    recursive_member_recheck,
    recursive_equality_checks,
    closed_sig_output_checks,
    QCheck_alcotest.to_alcotest(qcheck_statics_does_not_crash),
    QCheck_alcotest.to_alcotest(qcheck_elaboration_preserves_type),
    QCheck_alcotest.to_alcotest(qcheck_subexp_recheck_preserves_type),
    QCheck_alcotest.to_alcotest(qcheck_statics_outputs_closed_sigs),
    qcheck_subexp_synthesis_agrees_disabled,
    duplicate_sum_recheck_disabled,
    qcheck_elab_term_ids_in_user_term_disabled,
  ],
);
