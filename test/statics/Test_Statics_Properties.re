open Language;
open Test_Statics_Prelude;

let qcheck_statics_does_not_crash =
  QCheck.Test.make(
    ~name="Statics does not crash",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
    switch (statics(exp)) {
    | _m => true
    | exception Stack_overflow => true // TODO https://github.com/hazelgrove/hazel/issues/1622
    }
  });

/* Statics closes every signature where the type it is part of is well
   formed (see open_signatures_of): checked here on generated programs, which
   write signatures in annotations, ascriptions and aliases. */
let qcheck_statics_outputs_closed_signatures =
  QCheck.Test.make(
    ~name="Statics leaves no open signature where a type is well formed",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
    switch (open_signatures_of(exp)) {
    | [] => true
    | found =>
      QCheck.Test.fail_reportf(
        "open signatures in: %s",
        String.concat(~sep=", ", found),
      )
    | exception Stack_overflow => true // TODO https://github.com/hazelgrove/hazel/issues/1622
    }
  });

let safe_statics = (~ana=?, ~ctx=Builtins.ctx_init(Some(Int)), exp) => {
  switch (Statics.mk(~ana?, CoreSettings.on, ctx, exp)) {
  | result => `Ok(result)
  | exception Stack_overflow => `Skip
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
  | Some({ ana, elab_syn_ty, ctx, _ }) =>
    Some(
      Typ.match_synswitch(ana, elab_syn_ty)
      |> Typ.normalize(ctx)
      |> Typ.all_ids_temp,
    )
  | None => None
  };

/* Property: running statics on the elaborated expression yields a type
   consistent with that of the original expression. It is often another, as one
   of the two says `?` for a part that the other knows. For example,
   `let f = fun x -> f in f` gives `? -> ?` and `?`.

   With `exactly` they are to be the same. Gives whether there were two types to
   compare. */
let check_elaboration_preserves_type =
    (~exactly=false, exp: Language.Exp.t): bool => {
  /* An elaboration is read as evaluation reads it, with no kind of number
     around it: that would decide the kind of each operator anew, and the
     operand of `use Float in - ?` does not say Float. */
  let mk = kind => Statics.mk(CoreSettings.on, Builtins.ctx_init(kind));
  let (m_user, elab) = mk(Some(Int), exp);
  switch (elab_type_of(m_user, exp)) {
  | None => false
  | Some(user_ty) =>
    let (m_elab, _) = mk(None, elab);
    switch (elab_type_of(m_elab, elab)) {
    | None => false
    | Some(elab_ty) =>
      let holds =
        exactly
          ? Typ.equal_up_to_aliases(Ctx.empty, user_ty, elab_ty)
          : Typ.is_consistent(Ctx.empty, user_ty, elab_ty);
      if (!holds) {
        Alcotest.failf(
          "the program has the type %s, its elaboration %s",
          QCheck_Util.show_core_typ(user_ty),
          QCheck_Util.show_core_typ(elab_ty),
        );
      };
      true;
    };
  };
};

let elaboration_law = (~quick, ~count, name, programs) => {
  let left_out = QuickAndSlow.aim("compared with a quantifier left out");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[left_out],
    "Elaboration preserves type: " ++ name,
    programs,
    exp => {
      check_elaboration_preserves_type(exp)
        ? {
          let (_, elab) = Language.StandaloneProgram.statics_and_elab(exp);
          if (Test_ImplicitQuantificationLaws.inserts(elab)) {
            QuickAndSlow.reach(left_out);
          };
        }
        : Alcotest.fail(
            "missing root information for the program or its elaboration",
          );
      true;
    },
  );
};

let elaboration_laws =
  elaboration_law(
    ~quick=2,
    ~count=1000,
    "programs that run",
    Programs.arb({
      ...Programs.running,
      size: QuickAndSlow.is_quick_run ? 2 : Programs.running.size,
      shadows: true,
    }),
  )
  @ elaboration_law(
      ~quick=30,
      ~count=1000,
      "any expressions",
      QCheck_Util.arb_exp(~minimal_idents=true, 50),
    );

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

let show_syn_disagreement = ({ sub, parent_ty, fresh_ty }: syn_disagreement) =>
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
  | LabelLit(_)
  | MultiHole(_) => true
  | _ => false
  };

/* Statics records the type of an implicit typfun on its body, but leaves
   the body's own elaboration there (Info.exp). Recheck the term that has
   that type, including all the implicit binders already around it. */
let rec with_implicit_typfuns = (m, info: Info.exp): Info.exp =>
  switch (info.ancestors) {
  | [id, ..._] when Util.Id.is_implicit(id) =>
    switch (Statics.Map.lookup_exp(id, m)) {
    | Some(parent)
        when
          Option.is_some(
            ImplicitQuantification.split_implicit_typfun(parent.user_term),
          ) =>
      with_implicit_typfuns(m, parent)
    | _ => info
    }
  | _ => info
  };

let syn_and_elab_of =
    (info_map: Statics.Map.t, exp: Language.Exp.t)
    : option((Typ.t, Typ.t, Ctx.t, Language.Exp.t)) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  /* A malformed-label wrapper can share the ids of its contents. Exclude
     the wrapper's recorded type even when reached through a child id. */
  | Some({ user_term, _ }) when skip_subexpression_type(user_term) => None
  | Some(info) =>
    let { elab_syn_ty, ana, typ_ctx, elab_term, _ }: Info.exp =
      with_implicit_typfuns(info_map, info);
    Some((elab_syn_ty, ana, typ_ctx, elab_term));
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
                | Some({ elab_syn_ty, typ_ctx: elab_ctx, _ }) =>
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

/* Whether the elaboration has `(x=e) : ?` or `(typfun a -> e) : ?`. Values of different types where
   `x=?` is expected are lifted, then ascribed `?` since they do not meet:
   `[(), ""]` at `[(x=?)]` is `[(x=()) : ?, (x="") : ?]`, of type `[?]`.
   Rechecked, the ascriptions are lifted once more, and the type is `[(x=?)]`.
   So it is with a `typfun` that is put around the values where `poly a -> ?` is
   expected: `[1.5, ()]` is `[(typfun a -> 1.5) : ?, (typfun a -> ()) : ?]`.
   Only a recheck of an elaborated term does this, no program: such terms are
   outside of the law. */
let has_lifted_value_at_unknown =
    (info_map: Statics.Map.t, exp: Language.Exp.t): bool => {
  let found = ref(false);
  let look = elab =>
    ignore(
      Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | Asc(d, { term: Unknown(_), _ }) =>
              switch (Exp.strip_wrappers(d).term) {
              | Tuple([Labeled(_)])
              | TypFun(_) => found := true
              | _ => ()
              }
            | _ => ()
            };
            cont(e);
          },
        elab,
      ),
    );
  Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)
  |> Option.iter(~f=(info: Info.exp) => look(info.elab_term));
  found^;
};

/* Temporary domain restriction until the recovery policy is decided:
   https://github.com/hazelgrove/hazel/issues/3034.
   Discard whole programs with this diagnostic, not other static errors. */
let differing_subs_in_domain = (info_map, exp) => {
  QCheck.assume(!has_duplicate_sum_constructor(info_map));
  QCheck.assume(!has_lifted_value_at_unknown(info_map, exp));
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

let one_label_recheck_disabled =
  Alcotest.test_case(
    "recheck of a lifted entry at `?` preserves type (disabled)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      check_no_violations(
        ~violations=differing_subs,
        ~show=show_syn_disagreement,
        ~msg="recheck of a lifted entry preserves elab_syn_ty",
        parse_exp("select_labels([], `x`) :: [(), \"\"]"),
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
        ~violations=differing_subs_in_domain,
        ~show=show_syn_disagreement,
        ~msg="rechecking under the recorded expectation preserves elab_syn_ty",
        exp,
      );
      true;
    },
  );

/* Strip the outer `poly` layers an implicit `typfun` added around a term
   (`Statics.uexp_to_info_map`): their binders are the type variables `ctx`
   introduces over `typ_ctx`. */
let without_implicit_polys = (ctx: Ctx.t, typ_ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (phys_equal(ctx, typ_ctx)) {
    ty;
  } else {
    let added = Ctx.added_bindings(ctx, typ_ctx);
    let rec strip = (ty: Typ.t) =>
      switch (ty.term) {
      | Poly(tp, body)
          when
            !List.is_empty(TPat.tyvars_of(tp))
            && List.for_all(TPat.tyvars_of(tp), ~f=tv =>
                 Option.is_some(Ctx.lookup_tvar(added, tv))
               ) =>
        strip(body)
      /* Only `poly` binders introduced between `typ_ctx` and `ctx` are
         implicit; any other type form is kept as is. */
      | _ => ty
      };
    strip(ty);
  };

/* Property: checking any sub-expression's elaboration on its own in its
   context produces the type recorded for it in the whole program.

   What is compared:
   - `elab_term` is re-checked in `ctx` with `use_mode = None`, because
     literals, operators, and unlabeled tuple entries in an elaborated term
     already have their kinds and label status decided.
   - Types are normalized in their contexts and compared up to aliases and
     equi-recursive unfolding (`Typ.equal_up_to_aliases`).

   What is left out and why:
   - Programs containing a module (`{ … }` as a module, `module`, or a
     signature): modules are compared once #3705 has landed.
   - An open unlabeled `?` tuple entry recorded before elaboration (`(?, 1)`)
     may become closed (`((?), 1)`) when its elaboration is re-checked, never
     the reverse: only an editable empty hole before elaboration can still
     acquire a label.
   - Outer `poly` layers added by an implicit `typfun` around a term that
     does not write one (`() : (poly x -> x)`): statics records the `poly`
     wrapper's type on the term while keeping the body as `elab_term`, with
     the wrapper's binders added to `ctx` over `typ_ctx`.
   - `proof_of` propositions (`QCheck_Util.erase_proof_props`): `proof_of`
     quotes the user proposition expression, which elaboration rewrites
     (`theorem x = _ in x` records `proof_of _ end`, fresh gives
     `proof_of ? end`). TODO(#2753): drop once proofs are separate from
     expressions. */
let has_proof_of =
  TypWalk.somewhere((ty: Typ.t) =>
    switch (ty.term) {
    | ProofOf(_) => true
    /* Only `proof_of` propositions are erased. */
    | _ => false
    }
  );

let close_open_entries =
  Typ.map_term(~f_typ=(cont, ty) =>
    switch (ty.term) {
    | Prod(entries) =>
      cont({
        ...ty,
        term: Prod(List.map(entries, ~f=TupleEntry.close_type_if(true))),
      })
    /* Only product entries can be open; every other type form is unchanged. */
    | _ => cont(ty)
    }
  );

/* Every sub-expression of `exp` whose recorded `elab_syn_ty` differs from a
   fresh synthesis of its `elab_term`. */
let synthesized_subs =
    (
      ~on_compare=() => (),
      ~on_closed_hole=() => (),
      ~on_implicit_poly=() => (),
      ~on_erased_proof=() => (),
      info_map: Statics.Map.t,
      exp: Language.Exp.t,
    )
    : list(syn_disagreement) => {
  let results = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, sub) => {
          switch (Statics.Map.lookup_exp(Exp.rep_id(sub), info_map)) {
          | None => ()
          | Some({ elab_syn_ty, ctx, typ_ctx, elab_term, _ }) =>
            let recorded_ty =
              without_implicit_polys(ctx, typ_ctx, elab_syn_ty);
            if (!phys_equal(recorded_ty, elab_syn_ty)) {
              on_implicit_poly();
            };
            let parent_norm = Typ.normalize(ctx, recorded_ty);
            let (m_elab, _) =
              Statics.mk(
                CoreSettings.on,
                Ctx.set_use_mode(ctx, None),
                elab_term,
              );
            switch (Statics.Map.lookup_exp(Exp.rep_id(elab_term), m_elab)) {
            | None =>
              Alcotest.fail(
                "missing root info when re-checking sub-expression elaboration",
              )
            | Some({ elab_syn_ty: fresh_syn, ctx: elab_ctx, _ }) =>
              on_compare();
              let fresh_norm = Typ.normalize(elab_ctx, fresh_syn);
              if (has_proof_of(parent_norm) || has_proof_of(fresh_norm)) {
                on_erased_proof();
              };
              let parent_ty =
                parent_norm
                |> QCheck_Util.erase_proof_props
                |> Typ.all_ids_temp;
              let fresh_ty =
                fresh_norm |> QCheck_Util.erase_proof_props |> Typ.all_ids_temp;
              let agrees =
                if (Typ.equal_up_to_aliases(ctx, parent_ty, fresh_ty)) {
                  true;
                } else if (Typ.is_more_precise(ctx, fresh_ty, parent_ty)
                           && Typ.equal_up_to_aliases(
                                ctx,
                                close_open_entries(parent_ty),
                                close_open_entries(fresh_ty),
                              )) {
                  on_closed_hole();
                  true;
                } else {
                  false;
                };
              if (!agrees) {
                let disagreement = {
                  sub,
                  parent_ty,
                  fresh_ty,
                };
                results := [disagreement, ...results^];
              };
            };
          };
          cont(sub);
        },
      exp,
    );
  results^;
};

let check_subexp_synthesis_agrees =
    (
      ~on_compare=?,
      ~on_closed_hole=?,
      ~on_implicit_poly=?,
      ~on_erased_proof=?,
      exp: Language.Exp.t,
    )
    : unit => {
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  Alcotest.(
    check(
      list(string),
      "Sub-expression synthesis agrees with a fresh run",
      [],
      synthesized_subs(
        ~on_compare?,
        ~on_closed_hole?,
        ~on_implicit_poly?,
        ~on_erased_proof?,
        info_map,
        exp,
      )
      |> List.map(~f=show_syn_disagreement),
    )
  );
};

/* Modules are compared once #3705 has landed. */
let has_module = (exp: Language.Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Language.Exp.t) => {
    switch (e.term) {
    | Module(_)
    | ModuleExp(_) => found := true
    /* Only module expressions are looked for. */
    | _ => ()
    };
    found^ ? e : continue(e);
  };
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Sig(_) => found := true
    /* Only signatures are looked for. */
    | _ => ()
    };
    found^ ? t : continue(t);
  };
  ignore(Exp.map_term(~f_exp, ~f_typ, exp));
  found^;
};

let subexp_synthesis_laws = {
  let compared = QuickAndSlow.aim(~minimum=1500, "compared");
  let left_out_modules = QuickAndSlow.aim("left out for modules");
  /* About 19 of 3000 programs have one. */
  let closed_hole =
    QuickAndSlow.aim(~maximum=75, "with an open tuple hole closed");
  let implicit_poly = QuickAndSlow.aim("with an implicit poly");
  let erased_proof = QuickAndSlow.aim("with a proof_of erased");
  QuickAndSlow.law(
    ~quick=50,
    ~count=3000,
    ~slow_cases=QCheck_Util.arb_exp_full(),
    ~aims=[
      compared,
      left_out_modules,
      closed_hole,
      implicit_poly,
      erased_proof,
    ],
    "Sub-expression synthesis agrees with a fresh run",
    QCheck_Util.arb_exp_full(~fuel=2, ()),
    exp => {
      if (has_module(exp)) {
        QuickAndSlow.reach(left_out_modules);
      } else {
        let did_compare = ref(false);
        let did_closed_hole = ref(false);
        let did_poly = ref(false);
        let did_proof = ref(false);
        check_subexp_synthesis_agrees(
          ~on_compare=() => did_compare := true,
          ~on_closed_hole=() => did_closed_hole := true,
          ~on_implicit_poly=() => did_poly := true,
          ~on_erased_proof=() => did_proof := true,
          exp,
        );
        if (did_compare^) {
          QuickAndSlow.reach(compared);
        };
        if (did_closed_hole^) {
          QuickAndSlow.reach(closed_hole);
        };
        if (did_poly^) {
          QuickAndSlow.reach(implicit_poly);
        };
        if (did_proof^) {
          QuickAndSlow.reach(erased_proof);
        };
      };
      true;
    },
  );
};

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

let show_elab_id_mismatch = ({ info_id, elab_id }: elab_id_mismatch) =>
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
    | Info.InfoExp({ elab_term, _ }) =>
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

/* Each program under two type aliases of the names it uses, an expression also
   in a `proof_of` type, checked against a type from outside. */
let qcheck_types_resolved = (~name, ~count) =>
  QCheck.Test.make(
    ~name,
    ~count,
    QCheck.pair(
      QCheck_Util.arb_exp(~minimal_idents=true, 40),
      QCheck_Util.arb_exp(~minimal_idents=true, 10),
    ),
    ((exp, prop)) => {
      let alias = (name, body) =>
        Exp.fresh(
          TyAlias(
            IdTagged.FreshGrammar.TPat.var(name),
            IdTagged.FreshGrammar.Typ.int(),
            body,
          ),
        );
      let program =
        alias(
          "x",
          alias("A", Exp.fresh(Asc(exp, Typ.fresh(ProofOf(prop))))),
        );
      switch (
        safe_statics(
          ~ana=Typ.fresh(Var(TyVar.of_written("JSON"))),
          program,
        )
      ) {
      | `Skip => true
      | `Ok(info_map, _) =>
        switch (unresolved_types(info_map)) {
        | [] => true
        | unresolved =>
          QCheck.Test.fail_report(String.concat(~sep="\n", unresolved))
        }
      };
    },
  );

/* Manifest type members remain in the stepped term. */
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
      Alcotest.(check(bool))(
        code,
        true,
        check_elaboration_preserves_type(~exactly=true, parse_exp(code)),
      )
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
    "subexpression recheck retains the recorded expectation", `Quick, () => {
    List.iter(
      [
        "() +. - []",
        "(). (test - 66.100444 end)",
        "let x : Float = -5 in x",
        "type S = + A + B(Int) in (A : S)",
        "type S = + A + B(Float) in (B(-5) : S)",
        "{} : (poly (x) -> (abs (y) -> ()))",
        "{} : (poly x -> ?)",
        "[] : (rec x -> ()..x)(_, ())",
        "[] : ?(_)",
        "theorem y = () in y",
        "proof_object () end",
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
      let poly_list = (n1, n2, n3, t) =>
        F.Typ.poly(
          TPat.fresh(
            Tuple([F.TPat.var(n1), F.TPat.var(n2), F.TPat.var(n3)]),
          ),
          t,
        );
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
        TypeDecl.close(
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
            "a repeated name is the last binder's",
            poly_list("a", "b", "a", v("a")),
            poly_list("c", "a", "b", v("b")),
            true,
          ),
          (
            "a binder of a list",
            poly_list("a", "b", "c", v("a")),
            poly_list("a", "b", "c", v("b")),
            false,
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

/* Property: a constructor that nothing declares is marked where it stands,
   whatever is expected there. Its one mark is another in `{ let A }`, a
   signature that needs a name there. Declared are the constructors of the sums written
   anywhere in the program, and what the context has at the place itself: the
   builtins' constructors, and variables such as modules. Returns the names of
   the constructors that are neither declared nor marked. */
let unmarked_undeclared =
    (info_map: Statics.Map.t, exp: Language.Exp.t): list(string) => {
  let declared = ref(String.Set.empty);
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Sum(variants) =>
      List.iter(
        variants,
        ~f=
          fun
          | Variant(name, _, _) => declared := Set.add(declared^, name)
          | BadEntry(_) => (),
      )
    /* only sums declare constructors */
    | _ => ()
    };
    continue(t);
  };
  let _: Language.Exp.t = Exp.map_term(~f_typ, exp);
  let unmarked = ref([]);
  let look = (~may_be_variable, name, id) =>
    switch (Statics.Map.lookup(id, info_map)) {
    | None => ()
    | Some(info) =>
      let ctx = Info.ctx_of(info);
      /* Under an inserted label, the marks are on what the label is put on. */
      let marks = Info.marks_of(Info.pre_labeled_info(info));
      let is_declared =
        Set.mem(declared^, name)
        || Option.is_some(Ctx.lookup_ctr(ctx, name))
        || may_be_variable
        && Option.is_some(Ctx.lookup_var(ctx, name));
      let is_marked =
        List.exists(
          [Mark.FreeConstructor(name), ExpectedSignatureName], ~f=mark =>
          List.mem(marks, mark, ~equal=equal_mark)
        );
      if (!is_declared && !is_marked) {
        unmarked := [name, ...unmarked^];
      };
    };
  let f_exp = (continue, e: Language.Exp.t) => {
    switch (e.term) {
    | Constructor(name, _) =>
      look(~may_be_variable=true, name, Exp.rep_id(e))
    /* only constructors are looked for */
    | _ => ()
    };
    continue(e);
  };
  let f_pat = (continue, p: Language.Pat.t) => {
    switch (p.term) {
    | Constructor(name, _) =>
      look(~may_be_variable=false, name, Pat.rep_id(p))
    /* only constructors are looked for */
    | _ => ()
    };
    continue(p);
  };
  let _: Language.Exp.t = Exp.map_term(~f_exp, ~f_pat, exp);
  unmarked^;
};

let qcheck_undeclared_constructors_are_marked =
  QCheck.Test.make(
    ~name="Every constructor that nothing declares is marked where it stands",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
      check_no_violations(
        ~violations=unmarked_undeclared,
        ~show=Fn.id,
        ~msg="no undeclared constructor is without a mark",
        exp,
      );
      true;
    },
  );

/* The elaboration of `exp`, checked again, has just the type recorded. */
let check_elaboration_has_type = (exp: Language.Exp.t): unit =>
  Alcotest.(check(bool))(
    "there are two types to compare",
    true,
    check_elaboration_preserves_type(~exactly=true, exp),
  );

let tests = (
  "Statics.Properties",
  [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names",
        ~count=15,
      ),
    ),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      qcheck_types_resolved(
        ~name="Statics resolves every type to the bindings it names, more",
        ~count=3000,
      ),
    ),
    Alcotest.test_case(
      "A free value in a proposition stays free below a new pattern",
      `Quick,
      () =>
      List.iter(
        [
          "(case ? | y => () end) : proof_of [y] end",
          "(fun y -> ()) : proof_of y end",
          "(let m = {let x=true} in ()) : proof_of m.x end",
        ],
        ~f=src => {
          let (m, _) = StandaloneProgram.statics_and_elab(parse_exp(src));
          Alcotest.(check(list(string)))(src, [], unresolved_types(m));
        },
      )
    ),
    module_interface_preservation,
    multihole_type_exclusion,
    analytic_expectation_regressions,
    recursive_member_recheck,
    recursive_equality_checks,
    Alcotest.test_case(
      "A negation keeps the kind that `use` gave it when elaborated",
      `Quick,
      () =>
      List.iter(["use Float in - ^y", "use Float in - ?"], ~f=program =>
        Alcotest.(
          check(
            bool,
            program,
            true,
            check_elaboration_preserves_type(
              ~exactly=true,
              parse_exp(program),
            ),
          )
        )
      )
    ),
    /* `fix` types itself from its binder, so the fixpoint a recursive
       `let` elaborates to must carry the function's type there. */
    Alcotest.test_case(
      "A recursive let's fixpoint re-checks at the function's type", `Quick, () =>
      check_elaboration_has_type(parse_exp("let f = fun x -> f(x) in f"))
    ),
    /* A type written on the binder can say less than the definition's, which is
       the one recorded: in `let f : Int -> ? = …` it is `Int -> Int`, and
       the fixpoint is of type `Int -> ?`. */
    Alcotest.test_case(
      "A recursive definition's elaboration re-checks at the type recorded",
      `Quick,
      () =>
      List.iter(
        [
          "let f : ? = fun n -> if n == 0 then 0 else f(n - 1) in f",
          "let f : Int -> ? = fun n -> if n == 0 then 0 else f(n - 1) in f",
          /* 2892/F14, F15 */
          "let (f : Int -> ?) = fun n -> if n == 0 then 0 else f(n - 1) in f",
          "let (e : Int -> ?, o) = (fun n -> if n == 0 then 0 else o(n - 1), fun n -> e(n)) in (e, o)",
          "let (e : Int -> ?, o : Int -> Int) = (fun n -> if n == 0 then 0 else o(n - 1), fun n -> e(n)) in (e, o)",
          "let f = fun n -> if n == 0 then 0 else f(n - 1) in f",
        ],
        ~f=program => {
          let exp = parse_exp(program);
          Alcotest.(
            check(
              list(string),
              program,
              [],
              differing_subs(statics(exp), exp)
              |> List.map(~f=show_syn_disagreement),
            )
          );
        },
      )
    ),
    Alcotest.test_case(
      "Mutually recursive functions' fixpoint re-checks at their types",
      `Quick,
      () =>
      check_elaboration_has_type(
        parse_exp(
          {|let (even, odd) = (
  fun n -> if n == 0 then true else odd(n - 1),
  fun n -> if n == 0 then false else even(n - 1)) in
(even, odd)|},
        ),
      )
    ),
    Alcotest.test_case(
      "A partly annotated recursive let's fixpoint re-checks at its type",
      `Quick,
      () => {
        check_elaboration_has_type(
          parse_exp("let f : Int -> ? = fun n -> f(n) + 1 in f"),
        );
        check_elaboration_has_type(
          parse_exp(
            {|let (f : Int -> Int, g) = (fun n -> g(n), fun n -> f(n)) in
(f, g)|},
          ),
        );
      },
    ),
    Alcotest.test_case(
      "A polymorphic recursive function's fixpoint re-checks at its type",
      `Quick,
      () => {
        check_elaboration_has_type(
          parse_exp("let f = typfun A -> fun x : A -> f@<A>(x) in f"),
        );
        check_elaboration_has_type(
          parse_exp(
            {|let f : poly A -> A -> Int =
  typfun A -> fun x -> f@<[A]>([x]) in
f|},
          ),
        );
      },
    ),
    /* Fails once the exception is not needed. */
    Alcotest.test_case(
      "Elaboration preserves type: a label written twice", `Quick, () =>
      Alcotest.(check(bool))(
        "holds",
        true,
        check_elaboration_preserves_type(
          parse_exp("fix (y=false, y=_, 0, ?) -> ()"),
        ),
      )
    ),
    Alcotest.test_case(
      "An unlabeled tuple entry keeps its closed slot after elaboration",
      `Quick,
      () =>
      List.iter(
        [
          "(?, 1)",
          "(_=?, 1)",
          "((type x = A in ?), `x`)",
          "(use Int in ?, 1)",
          "(_, 1)",
          "(_, y=y) ... { let h = _ }",
        ],
        ~f=src =>
        check_subexp_synthesis_agrees(parse_exp(src))
      )
    ),
    Alcotest.test_case(
      "An already-elaborated numeric negation keeps its kind when re-checked",
      `Quick,
      () => {
        List.iter(
          ["use Float in - B", "use SInt in - B", "use Nat in - 82"], ~f=src =>
          check_elaboration_has_type(parse_exp(src))
        );
        List.iter(
          [
            "(- B) : Float",
            "(- (3 : Int)) : Float",
            "() <= - 0.000002",
            "use Float in (1 : Int)",
          ],
          ~f=src =>
          check_subexp_synthesis_agrees(parse_exp(src))
        );
      },
    ),
    QCheck_alcotest.to_alcotest(qcheck_statics_does_not_crash),
    QCheck_alcotest.to_alcotest(qcheck_undeclared_constructors_are_marked),
    QCheck_alcotest.to_alcotest(qcheck_statics_outputs_closed_signatures),
    QCheck_alcotest.to_alcotest(qcheck_subexp_recheck_preserves_type),
    Alcotest.test_case(
      "Each member recovers its type without the enclosing signature",
      `Quick,
      () =>
      List.iter(
        [
          {|module A : { let a : Int } = { let a = (1 : ?) } in A|},
          /* The annotation in the elaboration uses the local meaning
             of a disputed submodule member. */
          {|module M:{module I:{type T=Int}; let y:I.T}={module I={type T=Bool}; let y:I.T=true} in M|},
          {|module M:{module I:{type T=Int};let y:I.T}={module I={type T=Bool};let y=(true:I.T)} in M|},
          {|module M:{module I:{type T=Int};type U=I.T}={module I={type T=Bool};type U=I.T} in M|},
          {|module M:{module I:{type T=Int};let f:I.T->I.T}={module I={type T=Bool};let f(x:I.T)=x} in M|},
          /* A cast leaving out h keeps the other members' full types. */
          {|let p : ({ module Sub : { let u : Int } }, Int) = ({ let h = 99; module Sub = { let u = 3 } }, 1) in p|},
          {|let m : { module Sub : { let u : Int } } = { let h = 99; module Sub = { let u = 3 } } in m|},
          {|let m : { let pair : ({ let u : Int }, Int) } = { let h = 99; let pair = ({ let u = 3 },1) } in m|},
          {|let m : { module Sub : { let u : Int } } = { let h = 99; module Sub = { let u = 3; ? } } in m.Sub.u|},
          {|let m : { module Sub : { let u : Int; ? } } = { let h = 99; module Sub = { let u = 3; ? } } in m.Sub.u|},
          {|let m : { let f : Int -> { let u:Int } } = { let h = 99; let f = fun i -> { let u=i; ? } } in m.f(3).u|},
          {|let m : { let f : { let u:Int } -> Int } = { let h = 99; let f = fun i -> i.u } in m.f({let u=3; ?})|},
          {|let m : { module P : {let x:Int} } = { module P = { let h = 1; let x = 2; let ? = 0 }; let k = 3 } in m.P|},
          {|({ let a = ? } : { let a:Int })|},
          {|let m:{let a:Int;let b:Bool}={let (a,b)=((true:?), (1:?))} in (m.a,m.b)|},
          {|module M:{module P:{let a:Int}}={module P={let a=("hi":?)}} in M.P.a|},
          {|let xs : [{let a:Int}] = [{let a=?}] in xs|},
          {|type U = + K({let a:Int}) in case K({let a=("hi":?)}) | K(m)=>m.a + 1 end|},
          {|module M:{let a:Int; let b:String}={let (a,c)=(("hi", 1):?); let b=(a:?)++"!"} in M.b|},
          {|module M:{let f:Int -> Int; let b:String}={let f(x)=("hi":?); let b=(f(0):?)++"!"} in M.b|},
          {|module M:{let a:Int; let b:String}={let a:?=("hi":?); let b=(a:?)++"!"} in M.b|},
        ],
        ~f=program =>
        check_no_violations(
          ~violations=differing_subs(~keep_expectation=false),
          ~show=show_syn_disagreement,
          ~msg=program,
          parse_exp(program),
        )
      )
    ),
    duplicate_sum_recheck_disabled,
    one_label_recheck_disabled,
    qcheck_elab_term_ids_in_user_term_disabled,
  ]
  @ subexp_synthesis_laws
  @ elaboration_laws
  @ [
    /* Found at seed 101 of qcheck_types_resolved: without the mark that y is
       not bound, it looks like the inner alias. */
    Alcotest.test_case(
      "The product check keeps the unbound name in a proof type",
      `Quick,
      () => {
        let exp = parse_exp("(type y = ? in ?) : proof_of ? : y.x end");
        Alcotest.(
          check(
            list(string),
            "unresolved",
            [],
            unresolved_types(statics_unchecked(exp)),
          )
        );
      },
    ),
  ],
);
