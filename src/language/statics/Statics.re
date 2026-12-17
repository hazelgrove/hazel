/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;
include StaticsBase;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

let rec any_to_info_map =
        (
          ~ctx: Ctx.t,
          ~ancestors,
          ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
          any: Any.t,
          m: Map.t,
        )
        : (CoCtx.t, Any.t, Map.t) =>
  switch (any) {
  | Exp(e) =>
    let ({co_ctx, _}: Info.exp, elab, m) =
      uexp_to_info_map(~ctx, ~ancestors, ~probe_ids, e, m);
    (co_ctx, Exp(elab), m);
  | Pat(p) =>
    let (_, elab, m) =
      upat_to_info_map(
        ~is_synswitch=false,
        ~co_ctx=CoCtx.empty,
        ~ancestors,
        ~duplicate_bindings=[],
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (CoCtx.empty, Pat(elab), m);
  | TPat(tp) =>
    let m = utpat_to_info_map(~ctx, ~ancestors, tp, m) |> snd;
    (CoCtx.empty, TPat(tp), m);
  | Typ(ty) =>
    let m = utyp_to_info_map(~ctx, ~ancestors, ty, m) |> snd;
    (CoCtx.empty, Typ(ty), m);
  | Drv(drv) =>
    let m = drv_to_info_map(drv, m, ~ctx, ~ancestors, ~sort=Jdmt);
    (CoCtx.empty, Drv(drv), m);
  | Rul(r) => rul_to_info_map(~ctx, ~ancestors, ~probe_ids, r, m)
  | PRul(r) => prul_to_info_map(~ctx, ~ancestors, r, m)
  | Mod(m_term) => mod_to_info_map(~ctx, ~ancestors, ~probe_ids, m_term, m)
  | Sig(s_term) => sig_to_info_map(~ctx, ~ancestors, ~probe_ids, s_term, m)
  | MPat(mp_term) =>
    mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, mp_term, m)
  | Proof(p_term) =>
    let (p, m) = proof_to_info_map(~ctx, ~ancestors, p_term, m);
    (CoCtx.empty, Proof(p), m);
  | Any () => (CoCtx.empty, Any(), m)
  }
and multi =
    (~ctx, ~ancestors, ~probe_ids: Id.Map.t(unit)=Id.Map.empty, m, tms)
    : (list(CoCtx.t), list(Any.t), Map.t) =>
  List.fold_left(
    ~f=
      ((co_ctxs, tms_elab, m), any) => {
        let (co_ctx, any_elab, m) =
          any_to_info_map(~ctx, ~ancestors, ~probe_ids, any, m);
        (co_ctxs @ [co_ctx], tms_elab @ [any_elab], m);
      },
    ~init=([], [], m),
    tms,
  )
and drv_to_info_map =
    (drv: Drv.Any.t, m: Map.t, ~ctx, ~ancestors, ~sort: DrvSort.t): Map.t => {
  let rec go = (drv: Drv.Any.t, m, ~sort: DrvSort.t) => {
    let add = info => add_info(Drv.Any.ids(drv), InfoDrv(info));
    let info = DrvInfo.derived(drv, ~ancestors, ~sort);
    let add_quote = (x, m) =>
      switch (Ctx.lookup_var(ctx, x)) {
      | Some({typ: {term: DrvQuoteTy(s), _}, _}) when DrvSort.equal(sort, s) =>
        m |> add(info)
      | Some({typ: {term: Unknown(_), _}, _}) => m |> add(info)
      | Some({typ, _}) =>
        m
        |> add({
             ...info,
             status: InHole(VarNoJoin(sort, typ)),
           })
      | None =>
        m
        |> add({
             ...info,
             status: InHole(FreeVar),
           })
      };
    let add = add(info);
    switch (drv) {
    | Exp(exp) =>
      switch (exp.term) {
      | Hole(_) => m |> add
      | Var(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Parens(e) => m |> go(Exp(e), ~sort) |> add
      | Val(e) => m |> go_exp(e) |> add
      | Eval(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Entail(ctx, p) => m |> go_ctx(ctx) |> go_prop(p) |> add
      | Consistent(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | MatchedArrow(t1, t2)
      | MatchedProd(t1, t2)
      | MatchedSum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Ctx(es) =>
        List.fold_left(~f=(m, e) => m |> go_prop(e), ~init=m, es) |> add
      | Cons(e1, e2) => m |> go_prop(e1) |> go_ctx(e2) |> add
      | Concat(e1, e2) => m |> go_ctx(e1) |> go_ctx(e2) |> add
      | And(p1, p2)
      | Or(p1, p2)
      | Impl(p1, p2) => m |> go_prop(p1) |> go_prop(p2) |> add
      | Truth
      | Falsity => m |> add
      | Type(t) => m |> go_typ(t) |> add
      | HasType(e, t)
      | Syn(e, t)
      | Ana(e, t) => m |> go_exp(e) |> go_typ(t) |> add
      | NumLit(_) => m |> add
      | Neg(e) => m |> go_exp(e) |> add
      | BinOp(_, e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | True
      | False => m |> add
      | If(e1, e2, e3) =>
        m |> go_exp(e1) |> go_exp(e2) |> go_exp(e3) |> add
      | Let(p, e1, e2) => m |> go_pat(p) |> go_exp(e1) |> go_exp(e2) |> add
      | Fix(p, e)
      | Fun(p, e) => m |> go_pat(p) |> go_exp(e) |> add
      | Ap(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Tuple(es) =>
        List.fold_left(~f=(m, e) => m |> go_exp(e), ~init=m, es) |> add
      | Pair(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Triv => m |> add
      | PrjL(e)
      | PrjR(e) => m |> go_exp(e) |> add
      | InjL(e)
      | InjR(e) => m |> go_exp(e) |> add
      | Roll(e) => m |> go_exp(e) |> add
      | Unroll(e) => m |> go_exp(e) |> add
      | ExpHole => m |> add
      | Case(e, x, e1, y, e2) =>
        m
        |> go_exp(e)
        |> go_pat(x)
        |> go_exp(e1)
        |> go_pat(y)
        |> go_exp(e2)
        |> add
      }
    | Pat(pat) =>
      switch (pat.term) {
      | Hole(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(p) => m |> go_pat(p) |> add
      | Cast(p, t) => m |> go_pat(p) |> go_typ(t) |> add
      | Pair(p1, p2) => m |> go_pat(p1) |> go_pat(p2) |> add
      | InjL(p)
      | InjR(p) => m |> go_pat(p) |> add
      }
    | Typ(ty) =>
      switch (ty.term) {
      | Hole(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(t) => m |> go_typ(t) |> add
      | Num => m |> add
      | Bool => m |> add
      | Arrow(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Prod(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Unit => m |> add
      | Sum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Rec(p, t) => m |> go_tpat(p) |> go_typ(t) |> add
      | TypHole => m |> add
      }
    | TPat(tp) =>
      switch (tp.term) {
      | Hole(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      }
    };
  }
  and go_ctx = ctx => go(Exp(ctx), ~sort=Ctx)
  and go_prop = prop => go(Exp(prop), ~sort=Prop)
  and go_exp = exp => go(Exp(exp), ~sort=Exp)
  and go_pat = pat => go(Pat(pat), ~sort=Pat)
  and go_typ = typ => go(Typ(typ), ~sort=Typ)
  and go_tpat = tpat => go(TPat(tpat), ~sort=TPat);
  go(drv, m, ~sort);
}
and uexp_to_info_map =
    (
      ~ctx: Ctx.t,
      ~ana=syn,
      ~is_in_filter=false,
      /* Inside a theorem's statement or proof, `forall` and function `==` are propositions. */
      ~in_theorem=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let ids = IdTagged.ids(uexp);
  let (term, rewrap) = Exp.unwrap(uexp);
  let add =
      (
        ~user_term=uexp,
        ~elab_term: Exp.t,
        ~elab_syn_ty: Typ.t,
        ~syn_ty=elab_syn_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~ctx=ctx,
        ~ana=ana,
        ~ancestors=ancestors,
        ~co_ctx: CoCtx.t,
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~label_inference: option(Info.label_inference(Info.exp))=None, // TODO[Matt]: combine with message
        ~inferred_label: option(string)=None,
        ~label_sort=false,
        ~dot_labels: list(string)=[],
        /* Whether a mismatch with ana is marked on this node. False where
           the rule's own marks already say why it does not fit; it settles
           on ana either way. */
        ~mark_mismatch=true,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    let mismatch = expectation_mismatch_mark(ctx, ana, elab_syn_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      /* Beside any other marks: the node settles on ana either way, so a
         mismatch left out here would be reported nowhere. */
      | Some(m) => marks @ [m]
      };
    let message =
      OptUtil.get(
        () =>
          switch (ana) {
          | {term: Unknown(SynSwitch), _} => Message.Exp(Default)
          | _ => Message.Exp(Common(syn_ana_ok_common(ctx, ana, syn_ty)))
          },
        message,
      );
    let cls = Cls.Exp(Exp.cls_of_term(uexp.term));
    /* The rule's elab syn type, unless it fails ana (marked here): then ana,
       so the failure goes no further up, and the elaboration is ascribed
       with it so it still synthesizes its elab syn type on its own. A
       synthetic ana, such as a function position's, leaves the rule's type
       as it is. */
    let (elab_syn_ty, elab_term) =
      switch (mismatch) {
      | Some(_) when !Typ.is_syn_plus(ana) =>
        let settled = ana_skip_explicit_nonlabel(ana);
        (settled, ascribe(ctx, elab_term, elab_syn_ty, Some(settled)));
      | _ => (elab_syn_ty, elab_term)
      };
    let self_id = Exp.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        self_id,
        probe_targets,
      );
    let info: Info.exp = {
      cls,
      elab_syn_ty,
      syn_ty,
      marks,
      ana,
      message,
      warnings,
      ctx,
      co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      label_inference,
      inferred_label,
      label_sort,
      dot_labels,
    };
    (info, elab_term, add_info(IdTagged.ids(user_term), InfoExp(info), m));
  };
  let ancestors_inclusive = [Exp.rep_id(uexp)] @ ancestors;
  // Deliberately shadowed so there's no risk of using it by mistake. Nothing
  // reads it, which is the point, so it is exempt from the unused warning.
  [@warning "-26"]
  let ancestors = ();
  let go =
      (
        ~ctx=ctx,
        ~ana=syn,
        ~is_in_filter=is_in_filter,
        ~in_theorem=in_theorem,
        ~ancestors=ancestors_inclusive,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    uexp_to_info_map(
      ~ctx,
      ~ana,
      ~is_in_filter,
      ~in_theorem,
      ~ancestors,
      ~probe_ids,
      uexp,
      m,
    );
  };
  let quantifier_warnings =
    in_theorem ? [] : [Warning.Exp(QuantifierOutsideTheorem)];
  let map_m_go = (m, anas, es) => {
    let (pairs, m) =
      map_m2(
        (ana, e, m) =>
          go(~ana, e, m) |> (((e, elab, m)) => ((e, elab), m)),
        anas,
        es,
        m,
      );
    (List.unzip(pairs), m);
  };
  let go_pat =
    upat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids);
  /* The proof's free variables: the uses of variables bound outside
     it, by the binder they have at the theorem or explore (`ctx`). A proof's
     binders and the placeholders for the names of the facts it cites are
     other binders. Evaluation reuses a node only if its free variables
     are unchanged, and checking the proof reads these. */
  let proof_co_ctx = (~ctx: Ctx.t, proof: Proof.t, m: Map.t): CoCtx.t => {
    let uses = ref([]);
    let _: Proof.t =
      Proof.map_term(
        ~f_exp=
          (continue, e) => {
            switch (e.term, Id.Map.find(m, IdTagged.rep_id(e))) {
            | (Var(x), Some(InfoExp(info))) =>
              switch (Ctx.lookup_var(info.ctx, x), Ctx.lookup_var(ctx, x)) {
              | (Some(at_use), Some(at_theorem))
                  when phys_equal(at_use, at_theorem) =>
                uses := [info.co_ctx, ...uses^]
              | _ => ()
              }
            | _ => ()
            };
            continue(e);
          },
        proof,
      );
    CoCtx.union(uses^);
  };
  /* A theorem's statement, a proposition, and its proof. The proof can't
     cite the theorem it proves, but sees the variables bound by the
     statement's outer `forall`s and `typfun`s, so a proof of
     `forall x -> P` reasons about an arbitrary `x`. */
  let theorem_to_info_map = (stmt: Exp.t, proof: Proof.t, m: Map.t) => {
    /* A statement under outer `typfun`s holds at every type. */
    let rec stmt_typ = (stmt: Exp.t): Typ.t =>
      switch (stmt |> Exp.term_of) {
      | Parens(e1) => stmt_typ(e1)
      | TypFun(utpat, body, _) => Poly(utpat, stmt_typ(body)) |> Typ.temp
      | _ => Atom(Bool) |> Typ.temp
      };
    let (stmt_info, stmt_elab, m) =
      go(~in_theorem=true, ~ana=stmt_typ(stmt), stmt, m);
    /* Walks the binders the `Forall` rule does, threading the map so the
       binder patterns keep their info entries. */
    let rec proof_ctx_of_goal = (ctx, goal: Exp.t, m): (Ctx.t, Exp.t, Map.t) =>
      switch (goal |> Exp.term_of) {
      /* Look through parens, as `ProofCheck.peel_stmt_binders` does.
         Stopping at the paren would leave the inner binder free in the
         proof. */
      | Parens(e1) => proof_ctx_of_goal(ctx, e1, m)
      | Forall(fp, fbody) =>
        /* Only the binder's ctx is needed. The statement's own walk has
           already recorded the binder, with the uses the statement makes;
           recording it again here, with no uses, would mark it unused. */
        let (fp', _, _) =
          upat_to_info_map(
            ~is_synswitch=false,
            ~ctx,
            ~co_ctx=CoCtx.empty,
            ~ancestors=ancestors_inclusive,
            ~probe_ids,
            fp,
            m,
          );
        proof_ctx_of_goal(fp'.ctx, fbody, m);
      | TypFun(utpat, body, _) =>
        let ctx =
          switch (TPat.tyvar_of_utpat(utpat)) {
          | Some(name) when !Ctx.is_base_typ(name) =>
            let (ctx, _, _) = Typ.bind_tvar(ctx, ~name, utpat, Abstract);
            ctx;
          | Some(_)
          | None => ctx
          };
        proof_ctx_of_goal(ctx, body, m);
      | _ => (ctx, goal, m)
      };
    let (proof_ctx, goal, m) = proof_ctx_of_goal(ctx, stmt, m);
    let (proof_elab, m) =
      proof_to_info_map(
        ~ctx=proof_ctx,
        ~goal,
        ~ancestors=ancestors_inclusive,
        proof,
        m,
      );
    (stmt_info, stmt_elab, proof_elab, proof_co_ctx(~ctx, proof, m), m);
  };
  /* An explore's expression, and its steps. The expression's free
     variables are assumed, at the types its uses expect, so that it can
     be explored symbolically; they are bound for it and its steps only. */
  let explore_to_info_map = (e: Exp.t, proof: Proof.t, m: Map.t) => {
    let (pre, _, _) =
      go(~in_theorem=true, ~ana=Unknown(Internal) |> Typ.temp, e, m);
    let explore_ctx =
      List.fold_left(
        ~f=
          (explore_ctx, (name, entries: list(CoCtx.entry))) =>
            switch (Ctx.lookup_var(explore_ctx, name), entries) {
            | (Some(_), _)
            | (_, []) => explore_ctx
            | (None, [_, ..._]) =>
              Ctx.extend(
                explore_ctx,
                VarEntry({
                  name,
                  id: Exp.rep_id(uexp),
                  typ: CoCtx.meet(ctx, entries),
                  custom_statics: None,
                }),
              )
            },
        ~init=ctx,
        VarMap.to_list(pre.co_ctx),
      );
    let (e_info, e_elab, m) =
      go(
        ~ctx=explore_ctx,
        ~in_theorem=true,
        ~ana=Unknown(Internal) |> Typ.temp,
        e,
        m,
      );
    let (proof_elab, m) =
      proof_to_info_map(
        ~ctx=explore_ctx,
        ~ancestors=ancestors_inclusive,
        proof,
        m,
      );
    (
      e_info,
      e_elab,
      proof_elab,
      CoCtx.union([
        CoCtx.mk(ctx, explore_ctx, e_info.co_ctx),
        proof_co_ctx(~ctx, proof, m),
      ]),
      m,
    );
  };
  /* Analyze an expression in label position. Adds info for the label
     directly (like TupLabel does for its children) and returns
     the label name if valid. Used by CustomStatics for builtin label args. */
  // This lifts an expression into a singleton labeled tuple by rewriting the syntax in the Statics Map.
  let autolabel_singleton_tuple = (uexp: Exp.t, inner_ty, l, m) => {
    let (term, rewrap) = Exp.unwrap(uexp);
    let original_expression = Exp.fresh(term);
    let (inner_info, _, m) = go(~ana=inner_ty, original_expression, m);
    /* SynSwitch pre-pass on uexp misses expectation errors; inner_ty analysis
       is on a fresh copy — mirror it onto source ids for cursor/tests. */
    let inner_for_source = {
      ...inner_info,
      user_term: uexp,
    };

    let lifted =
      rewrap(
        Tuple([
          TupLabel(Label(l) |> Exp.fresh, original_expression) |> Exp.fresh,
        ]),
      );

    let (info, elab, m) = go(~ana, lifted, m);
    let info = {
      ...info,
      message: inner_info.message,
      label_inference:
        Some(
          SingletonLabelInference({
            label: l,
            pre_labeled_info: inner_for_source,
          }),
        ),
    };

    let m = add_info(IdTagged.ids(lifted), InfoExp(info), m);
    let m = add_info(IdTagged.ids(uexp), InfoExp(inner_for_source), m);
    (info, elab, m);
  };

  // HACK: we use the co-context to check for unused variables in surrounding
  // pattern bindings, but we don't want unused variable warnings to appear
  // when there are holes present in the binding scopes. so if we detect a
  // a hole in this expression, we add a "$hole" entry to the co-context
  // that gets bubbled up to the relevant bindings and is checked for in the
  // warning logic.
  let hole_co_ctx =
    CoCtx.singleton(
      "$hole",
      Exp.rep_id(uexp),
      Unknown(Internal) |> Typ.temp,
    );

  /* `forall p -> e` and `exists p -> e`: a Bool, with `p` bound in `e`. */
  let quantifier = (make_term, p, e) => {
    let (p', _, _) = go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, p, m);
    let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
    /* Re-analyze the binder with the body's co_ctx so its unused warning
       sees uses in the body. */
    let (p, p_elab, m) = go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, p, m);
    add(
      ~elab_term=make_term(p_elab, e_elab) |> rewrap,
      ~elab_syn_ty=Atom(Bool) |> Typ.temp,
      ~marks=[],
      ~warnings=quantifier_warnings,
      ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
      ~probe_targets=
        SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
      m,
    );
  };
  // This is the case where we aren't a singleton labeled tuple
  let default_case = () => {
    switch (term) {
    | Closure(env, e) =>
      // TODO: implement closure type checking properly - see how dynamic type assignment does it
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Closure(env, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | MultiHole(tms) =>
      /* Elaborate MultiHole as right-associative Seq through all Exp children;
       * non-Exp children still get info-mapped but are dropped from elaboration. */
      let (exp_co_ctxs, exp_probe_targets, exp_elabs, m) =
        List.fold_left(
          ~f=
            ((co_ctxs, probe_targets, elabs, m), any: Any.t) =>
              switch (any) {
              | Exp(e) =>
                let (e_info, e_elab, m) = go(~ana=syn, e, m);
                (
                  co_ctxs @ [e_info.co_ctx],
                  probe_targets @ [e_info.probe_targets],
                  elabs @ [e_elab],
                  m,
                );
              | _ =>
                let (co_ctx, _any_elab, m) =
                  any_to_info_map(
                    ~ctx,
                    ~ancestors=ancestors_inclusive,
                    any,
                    m,
                  );
                (co_ctxs @ [co_ctx], probe_targets, elabs, m);
              },
          ~init=([], [], [], m),
          tms,
        );
      let rec nest_seqs = (exps: list(Exp.t)): Exp.t =>
        switch (exps) {
        | [] => EmptyHole |> rewrap
        | [e] => e
        | [e, ...rest] => Seq(e, nest_seqs(rest)) |> rewrap
        };
      /* An unknown-infix multihole (operator token recorded as the
         lexeme, two exp kids) is a stuck application, not transient
         juxtaposition: elaborate it to a MultiHole, which the dynamics
         treats as Indet, instead of evaluating to the last kid. */
      let elab_term =
        switch (uexp.annotation.lexeme, exp_elabs) {
        | (Some(_), [e1, e2]) => MultiHole([Exp(e1), Exp(e2)]) |> rewrap
        | _ => nest_seqs(exp_elabs)
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~co_ctx=CoCtx.union(exp_co_ctxs),
        ~probe_targets=SubexpProbeTargets.union_all(exp_probe_targets),
        m,
      );
    | Asc(e, t2) =>
      let (t, t_ty, m) =
        utyp_to_ty_and_info_map(~ctx, ~ancestors=ancestors_inclusive, t2, m);
      let (e, e_elab, m) = go(~ana=t_ty, ~ctx=t.ctx, e, m);
      /* The annotation carries the expectation, so an ascription the body's
         rule added to settle on it would only repeat it. */
      let e_elab = without_inserted_ascription(e_elab);
      let typ_refs =
        ModuleHelpers.collect_module_refs_in_typ(ctx, Typ.rep_id(t2), t2);
      add(
        ~elab_term=Asc(e_elab, Typ.normalize(ctx, t.user_term)) |> rewrap,
        ~elab_syn_ty=t_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e.co_ctx, typ_refs]),
        ~probe_targets=e.probe_targets,
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_term=Invalid(token) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[BadToken(token)],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | Deferral(position) =>
      let (marks: list(Mark.t), message: option(Message.t)) =
        switch (position) {
        | InAp => ([], Some(Exp(AnaDeferralConsistent(ana))))
        | OutsideAp => ([IsDeferral(position)], None)
        };
      add(
        ~elab_term=Deferral(position) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks,
        ~message?,
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Wildcard(w) =>
      add(
        ~elab_term=Wildcard(w) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=is_in_filter ? [] : [IsWildcard(w)],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | Undefined =>
      add(
        ~elab_term=Undefined |> rewrap,
        ~elab_syn_ty=Unknown(Hole(EmptyHole)) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | DrvQuote(term, sort) =>
      let m =
        drv_to_info_map(term, m, ~ctx, ~ancestors=ancestors_inclusive, ~sort);
      add(
        ~elab_term=DrvQuote(term, sort) |> rewrap,
        ~elab_syn_ty=DrvQuoteTy(sort) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Atom(c) =>
      // Replace literal if necessary due to `use` or ana
      let c =
        Operators.replace_literal(c, Typ.is_ana_atom(ana), ctx.use_mode);
      switch (c) {
      | Ok(c) =>
        let ty = Atom(Atom.cls_of_t(c)) |> Typ.temp;
        add(
          ~elab_term=Atom(c) |> rewrap,
          ~elab_syn_ty=ty,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          m,
        );
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | LivelitName(name) =>
      let (syn_lit, marks_lit) =
        switch (Ctx.lookup_livelit(ctx, name)) {
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        | Some(livelit) => (livelit.expansion_t, [])
        };
      add(
        ~elab_term=LivelitName(name) |> rewrap,
        ~elab_syn_ty=syn_lit,
        ~marks=marks_lit,
        ~co_ctx=CoCtx.singleton(name, Exp.rep_id(uexp), ana),
        m,
      );
    | ListLit(es) =>
      let ids = List.map(~f=Exp.rep_id, es);
      let inner_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let anas = List.init(List.length(es), ~f=_ => inner_ana_ty);
      let ((es, es_elabs), m) = map_m_go(m, anas, es);
      let syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let meet_ty =
        Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, syn_tys);
      let ds =
        List.map2_exn(es_elabs, syn_tys, ~f=(d, t) =>
          ascribe(ctx, d, t, meet_ty)
        );
      let list_syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(meet_ty, ~default=Unknown(Internal) |> Typ.temp),
            List.map(~f=(e: Info.exp) => e.syn_ty, es),
          ),
        )
        |> Typ.temp;
      switch (meet_ty) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=ListLit(ds) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~syn_ty=list_syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, syn_tys))] : [],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=ListLit(ds) |> rewrap,
          ~elab_syn_ty=List(ty) |> Typ.temp,
          ~syn_ty=list_syn_ty,
          ~marks=[],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        )
      };
    | Cons(hd, tl) =>
      let head_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let (hd, hd_elab, m) = go(~ana=head_ana_ty, hd, m);
      let tail_ana_ty =
        Typ.match_synswitch(ana, List(hd.elab_syn_ty) |> Typ.temp);
      let (tl, tl_elab, m) = go(~ana=tail_ana_ty, tl, m);
      /* The head's elab syn type is the element type: it is already settled
         against the element-level ana. normalize_ctr_type, not full
         normalize: a compact builtin alias (Var("HTML")) must stay compact
         here — full normalization expanded the whole recursive sum PER CONS
         CELL and embedded it in the ascriptions, making every list of
         HTML/Attr elements quadratically expensive downstream (the
         large-sum-types contract: consumers weak_head_normalize on
         demand). */
      let inner_elab_syn_ty =
        hd.elab_syn_ty |> Typ.canonicalize(ctx) |> Typ.all_ids_temp;
      let elab_term =
        Cons(
          hd_elab,
          tl_elab
          |> ascribe(
               ctx,
               _,
               tl.elab_syn_ty,
               Some(List(inner_elab_syn_ty) |> Typ.temp),
             ),
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=List(inner_elab_syn_ty) |> Typ.temp,
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=inner_elab_syn_ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([hd.co_ctx, tl.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        m,
      );
    | ListConcat(e1, e2) =>
      let inner_ana_ty =
        List(MatchedTyp.list_tolerant(ctx, ana)) |> Typ.temp;
      let ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (e1, e1_elab, m) = go(~ana=inner_ana_ty, e1, m);
      let (e2, e2_elab, m) = go(~ana=inner_ana_ty, e2, m);
      /* Project each argument's synthesized type to its list element type.
         `list_tolerant` returns `?` when the arg's syn isn't a list, which
         is the correct behaviour for e.g. `A @ A` (where each `A` syns to
         a non-list constructor type but the result should still be `[?]`). */
      let elem_ty1 = MatchedTyp.list_tolerant(ctx, e1.elab_syn_ty);
      let elem_ty2 = MatchedTyp.list_tolerant(ctx, e2.elab_syn_ty);
      let elem_meet =
        Typ.meet_all(
          ~empty=Unknown(Internal) |> Typ.temp,
          ctx,
          [elem_ty1, elem_ty2],
        );
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(
                elem_meet,
                ~default=Unknown(Internal) |> Typ.temp,
              ),
            [
              MatchedTyp.list_tolerant(ctx, e1.syn_ty),
              MatchedTyp.list_tolerant(ctx, e2.syn_ty),
            ],
          ),
        )
        |> Typ.temp;
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=ListConcat(e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [
                NoMeet(
                  List,
                  Typ.add_source(ids, [e1.elab_syn_ty, e2.elab_syn_ty]),
                ),
              ]
              : [],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | Some(elem_ty) =>
        add(
          ~elab_term=ListConcat(e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=List(elem_ty) |> Typ.temp,
          ~syn_ty,
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        )
      };
    | Var(name) =>
      let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);

      let (syn_v, marks_v) =
        switch (Ctx.lookup_var(ctx, name)) {
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        | Some(var) => (var.typ, [])
        };
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=syn_v,
        ~marks=marks_v,
        ~co_ctx,
        m,
      );
    | DynamicErrorHole(e, err) =>
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=DynamicErrorHole(e_elab, err) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=e.marks,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Parens(e) =>
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Parens(e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Projector(data, e) =>
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Projector(data, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Standard(e) =>
      let (e, e_elab, m) = go(~ana=syn, e, m);
      add(
        ~elab_term=Standard(e_elab) |> rewrap,
        ~elab_syn_ty=Atom(Bool) |> Typ.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | UnOp(op, e) =>
      let op = Operators.replace_un_op(op, ctx.use_mode); // Replace op if necessary due to `use`
      /* Re-kind numeric negation by the analyzed class, else by the
         operand's own class (peeked with a discarded pass) — mirrors
         replace_literal, so `-1.5` and `let x: Float = -5` type as float
         negation instead of locking the operand to Int. */
      let op =
        switch (Typ.is_ana_atom(ana)) {
        | Some(_) as ana_cls => Operators.replace_un_op_cls(op, ana_cls, None)
        | None =>
          let (peek, _, _) = go(~ana=syn, e, m);
          Operators.replace_un_op_cls(
            op,
            None,
            Typ.is_ana_atom(peek.elab_syn_ty),
          );
        };
      let op_semantics = Operators.semantics_of_un_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e, e_elab, m) = go(~ana=syn, e, m);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      | Defined(ty_in, ty_out, _) =>
        let ty_in = Atom(Atom.cls_of_kind(ty_in)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e, e_elab, m) = go(~ana=ty_in, e, m);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
    | BinOp(op, e1, e2) =>
      let op = Operators.replace_bin_op(op, ctx.use_mode); // Replace op if necessary due to `use`
      let op_semantics = Operators.semantics_of_bin_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e1, e1_elab, m) = go(~ana=syn, e1, m);
        let (e2, e2_elab, m) = go(~ana=syn, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | DefinedPoly(_) =>
        let ids = List.map(~f=Exp.rep_id, [e1, e2]);
        let ((es, es_elabs), m) =
          map_m_go(
            m,
            [Unknown(Internal) |> Typ.temp, Unknown(Internal) |> Typ.temp],
            [e1, e2],
          );
        let tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
        let elab_poly =
          BinOp(op, List.nth_exn(es_elabs, 0), List.nth_exn(es_elabs, 1))
          |> rewrap;
        let co_poly = CoCtx.union(List.map(~f=Info.exp_co_ctx, es));
        let probe_targets_poly =
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, es),
          );
        switch (Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, tys)) {
        | None =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=[NoMeet(PolyEq, Typ.add_source(ids, tys))],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(ty) when Typ.may_have_fun(ctx, ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=in_theorem ? [] : [CompareFun(ty)],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(_) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=[],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        };
      | Defined(ty1, ty2, ty_out, _) =>
        let ty1 = Atom(Atom.cls_of_kind(ty1)) |> Typ.temp;
        let ty2 = Atom(Atom.cls_of_kind(ty2)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e1, e1_elab, m) = go(~ana=ty1, e1, m);
        let (e2, e2_elab, m) = go(~ana=ty2, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      };
    | TupleExtension(e1, e2) =>
      let (t1, e1_elab, m) = go(e1, m);
      let m =
        switch (Typ.weak_head_normalize(ctx, t1.elab_syn_ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (Typ.weak_head_normalize(ctx, t2.elab_syn_ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;

      switch (
        Typ.weak_head_normalize(ctx, t1.elab_syn_ty).term,
        Typ.weak_head_normalize(ctx, t2.elab_syn_ty).term,
      ) {
      | (Prod(ts1), Prod(ts2)) =>
        let extract_entry: Typ.t => (option(string), Typ.t) = (
          t =>
            switch (Typ.match_tup_label(t)) {
            | Some((name, t)) => (Some(name), t)
            | None => (None, t)
            }
        );
        let e1_entries = List.map(~f=extract_entry, ts1);
        let e2_entries = List.map(~f=extract_entry, ts2);

        let ty: Grammar.typ_t(IdTagged.IdTag.t) =
          IdTagged.FreshGrammar.Typ.(
            prod(
              List.map(
                ~f=
                  ((lab, d)) =>
                    switch (lab) {
                    | Some(l) => tup_label(label(l), d)
                    | None => d
                    },
                LabeledTuple.extension(e1_entries, e2_entries),
              ),
            )
          );

        add(
          ~elab_term,
          ~elab_syn_ty=ty,
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        );
      | _ =>
        add(
          ~elab_term,
          ~elab_syn_ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        )
      };

    | Tuple(es) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana);

      let original_labels =
        List.map(~f=e => Exp.match_tup_label(e) |> Option.map(~f=fst), es);

      /* Entries whose label the expected tuple does not have are marked
         themselves (InvalidLabel), and expect nothing. If the tuple fits ana
         once they are left out, the rest are matched with the expected
         entries without them, so each is still checked against its own
         type, though the tuple is still too long. */
      let unexpected = (e: Exp.t) =>
        switch (Exp.match_tup_label(e), expected_labels) {
        | (Some((name, _)), Some(expected)) =>
          !List.mem(expected, name, ~equal=String.equal)
        | _ => false
        };
      let match_with_ana = es =>
        MatchedTyp.prod_strict(
          ctx,
          List.map(~f=e => (None: option(string), e), es),
          ((inferred, e)) => {
            Exp.match_tup_label(e)
            |> Option.map(~f=((label, _))
                 // Keep the original syntax node so label subtrees are analyzed.
                 => (label, (inferred, e)))
          },
          ana,
          (name, (_, e)) =>
            (
              Some(name),
              TupLabel(Label(name) |> Exp.fresh, e) |> Exp.fresh,
            ),
        );
      let (inferred_es, ana_tys, fits_without_unexpected) =
        switch (List.exists(es, ~f=unexpected)) {
        | false =>
          let (inferred_es, ana_tys) = match_with_ana(es);
          (inferred_es, ana_tys, false);
        | true =>
          switch (match_with_ana(List.filter(es, ~f=e => !unexpected(e)))) {
          | (matched, Some(matched_tys)) =>
            /* Back in the written order, the matched entries in the order
               they were matched in. */
            let (inferred_es, ana_tys, _) =
              List.fold(
                es,
                ~init=([], [], List.zip_exn(matched, matched_tys)),
                ~f=((acc_es, acc_tys, rest), e) =>
                switch (unexpected(e), rest) {
                | (true, _) => (
                    acc_es @ [(None, e)],
                    acc_tys @ [Unknown(Internal) |> Typ.temp],
                    rest,
                  )
                | (false, [(e', ty), ...rest]) => (
                    acc_es @ [e'],
                    acc_tys @ [ty],
                    rest,
                  )
                | (false, []) => (acc_es, acc_tys, rest)
                }
              );
            /* Each unexpected entry is marked on its own, but the tuple
               still has more entries than expected, which is marked on
               it. */
            (inferred_es, Some(ana_tys), false);
          | (_, None) =>
            /* Matched by position with the unexpected labels set aside, as
               in (a=1, 2) against (Int, Int). If that fits and each
               unexpected entry lands where no label is expected, its label
               is all that is wrong with it: it expects its own label on its
               place's type, so its value is checked against that type. */
            let positional =
              MatchedTyp.prod_strict(
                ctx,
                List.map(~f=e => (None: option(string), e), es),
                ((inferred, e)) =>
                  unexpected(e)
                    ? None
                    : Exp.match_tup_label(e)
                      |> Option.map(~f=((label, _)) =>
                           (label, (inferred, e))
                         ),
                ana,
                (name, (inferred, e)) =>
                  unexpected(e)
                    ? (inferred, e)
                    : (
                      Some(name),
                      TupLabel(Label(name) |> Exp.fresh, e) |> Exp.fresh,
                    ),
              );
            let own_label_on = (e: Exp.t, ty: Typ.t) =>
              switch (Exp.match_tup_label(e), Typ.match_tup_label(ty)) {
              | (Some((name, _)), None) =>
                Some(TupLabel(Label(name) |> Typ.temp, ty) |> Typ.temp)
              | _ => None
              };
            let fitted =
              switch (positional) {
              | (matched, Some(tys)) =>
                List.map2_exn(matched, tys, ~f=((_, e), ty) =>
                  unexpected(e) ? own_label_on(e, ty) : Some(ty)
                )
                |> OptUtil.sequence
                |> Option.map(~f=tys => (matched, tys))
              | (_, None) => None
              };
            switch (fitted) {
            | Some((inferred_es, ana_tys)) => (
                inferred_es,
                Some(ana_tys),
                true,
              )
            | None =>
              /* Matched as written, but an unexpected entry still expects
                 nothing: it must not settle into another label's place. */
              let (inferred_es, ana_tys) = match_with_ana(es);
              let ana_tys =
                Option.map(ana_tys, ~f=tys =>
                  List.map2_exn(inferred_es, tys, ~f=((_, e), ty) =>
                    unexpected(e) ? Unknown(Internal) |> Typ.temp : ty
                  )
                );
              (inferred_es, ana_tys, false);
            };
          }
        };
      let ana_tys =
        Option.value(
          ana_tys,
          ~default=
            List.init(List.length(inferred_es), ~f=_ =>
              Unknown(Internal) |> Typ.temp
            ),
        );
      let es = List.map(~f=snd, inferred_es);
      let inferred = List.map(~f=fst, inferred_es);

      let new_labels =
        List.map(~f=e => Exp.match_tup_label(e) |> Option.map(~f=fst), es);

      let unique_duplicate_labels =
        LabeledTuple.get_duplicate_labels(Exp.match_tup_label, es);
      let duplicate_labels =
        LabeledTupleStaticsHelpers.expand_duplicate_labels(
          ~match_tup_label=Exp.match_tup_label,
          ~unique_duplicates=unique_duplicate_labels,
          es,
        );
      let (es', es_elab, m) =
        List.fold2_exn(
          ~f=
            ((es, es_elab, m), ana, (inferred_label, e: Exp.t)) =>
              switch (e.term) {
              | TupLabel({term: ExplicitNonlabel, _}, _) =>
                let (e_info, elab, m) = go(~ana, e, m);
                let (e_info, m) =
                  LabeledTupleStaticsHelpers.apply_inferred_label_exp(
                    ~inferred_label,
                    e_info,
                    m,
                  );
                (es @ [e_info], es_elab @ [elab], m);
              | TupLabel(label, value) =>
                let (labmode, val_mode) =
                  LabeledTupleStaticsHelpers.decompose_label_mode(ctx, ana);
                let (value_info, value_elab, m) =
                  go(~ana=val_mode, value, m);
                /* An unexpected label is marked on its entry, not on the
                   label as well. */
                let (lab_name, label_invalid, entry_marks, m) =
                  switch (label.term) {
                  | Label(name) =>
                    let (label_syn, label_marks, label_invalid) =
                      LabeledTupleStaticsHelpers.validate_label_name(
                        ~name,
                        ~expected_labels,
                        ~duplicate_labels,
                      );
                    let (_, _, m) =
                      add(
                        ~user_term=label,
                        ~ancestors=ancestors_inclusive,
                        ~elab_term=label,
                        ~ctx,
                        ~ana=labmode,
                        ~elab_syn_ty=label_syn,
                        ~marks=label_invalid ? [] : label_marks,
                        ~co_ctx=CoCtx.empty,
                        ~label_inference=None,
                        ~inferred_label=None,
                        ~dot_labels=[],
                        ~label_sort=true,
                        ~warnings=[],
                        m,
                      );
                    (
                      Some(name),
                      label_invalid,
                      label_invalid ? label_marks : [],
                      m,
                    );
                  | EmptyHole =>
                    let (_, _, m) =
                      add(
                        ~user_term=label,
                        ~ancestors=ancestors_inclusive,
                        ~elab_term=label,
                        ~ctx,
                        ~ana=labmode,
                        ~elab_syn_ty=Unknown(SynSwitch) |> Typ.temp,
                        ~marks=[],
                        ~co_ctx=CoCtx.empty,
                        ~label_inference=None,
                        ~inferred_label=None,
                        ~dot_labels=[],
                        ~label_sort=true,
                        ~warnings=[],
                        m,
                      );
                    (None, false, [], m);
                  | _ =>
                    let (_, _, m) = go(~ana=labmode, label, m);
                    (
                      None,
                      false,
                      [],
                      m
                      |> append_mark_exp(_, label, [BadLabel(Exp(label))])
                      |> set_label_sort_exp(_, label, true),
                    );
                  };
                let label_is_empty_hole = Poly.equal(label.term, EmptyHole);
                let (syn_tl, cms_tl) =
                  LabeledTupleStaticsHelpers.tup_label_syn_type(
                    ~lab_name,
                    ~label_invalid,
                    ~duplicate_labels,
                    ~value_ty=value_info.syn_ty,
                    ~label_is_empty_hole,
                    ~malformed_source=Exp(label),
                  );
                /* Use the child `e`'s rewrap, NOT the outer Tuple's `rewrap`
                 * shadowed at the top of uexp_to_info_map. Falling back to the
                 * Tuple's rewrap stamps every elaborated TupLabel with the
                 * Tuple's id, so multiple labelled children all collide on a
                 * single rep_id — which silently corrupts IncrEval's id-keyed
                 * cache (last write wins). The Pat-tuple loop already does
                 * this correctly; mirror it here. */
                let (_, e_rewrap) = Exp.unwrap(e);
                let (e_info, elab, m) =
                  add(
                    ~user_term=e,
                    ~elab_term=TupLabel(label, value_elab) |> e_rewrap,
                    ~ctx,
                    ~ana,
                    ~ancestors=ancestors_inclusive,
                    ~elab_syn_ty=
                      LabeledTupleStaticsHelpers.tup_label_type(
                        ~lab_name,
                        ~label_is_empty_hole,
                        value_info.elab_syn_ty,
                      ),
                    ~syn_ty=syn_tl,
                    ~marks=label_invalid ? entry_marks : cms_tl,
                    ~co_ctx=value_info.co_ctx,
                    ~probe_targets=value_info.probe_targets,
                    ~label_inference=None,
                    ~inferred_label,
                    ~dot_labels=[],
                    ~label_sort=false,
                    ~warnings=[],
                    m,
                  );
                (es @ [e_info], es_elab @ [elab], m);
              | _ =>
                let (e_info, elab, m) = go(~ana, e, m);
                let (e_info, m) =
                  LabeledTupleStaticsHelpers.apply_inferred_label_exp(
                    ~inferred_label,
                    e_info,
                    m,
                  );
                (es @ [e_info], es_elab @ [elab], m);
              },
          ~init=([], [], m),
          ana_tys,
          List.zip_exn(inferred, es),
        );

      let ty_list = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es');
      let syn_tys = List.map(~f=(e: Info.exp) => e.syn_ty, es');

      let malformed_labels =
        LabeledTupleStaticsHelpers.collect_malformed_labels(
          ~has_tup_label=
            (e: Info.exp) =>
              /* Asc is opaque here on purpose: an ascribed entry is not a
                 bare labeled entry of this tuple. */
              switch (Exp.strip_wrappers(e.user_term).term) {
              | TupLabel(_, _) => true
              | _ => false
              },
          ~get_marks=(e: Info.exp) => e.marks,
          es',
        );
      let elab_syn_tuple =
        Prod(Typ.remove_duplicate_labels(~duplicate_labels, ty_list))
        |> Typ.temp;
      let (syn_tuple, cms_tuple) =
        LabeledTupleStaticsHelpers.tuple_syn_type(
          ~duplicate_labels,
          ~invalid_labels=[],
          ~malformed_labels,
          syn_tys,
        );
      let tuple_elab =
        switch (MatchedTyp.head(ctx, ana).term) {
        | Prod(ts) =>
          Tuple(
            LabeledTuple.rearrange(
              Typ.match_tup_label,
              Exp.match_tup_label,
              ts,
              es_elab,
              (label, body) =>
              TupLabel(Label(label) |> Exp.fresh, body) |> Exp.fresh
            ),
          )
          |> rewrap
        | _ => Tuple(es_elab) |> rewrap
        };
      add(
        ~elab_term=tuple_elab,
        ~elab_syn_ty=elab_syn_tuple,
        ~syn_ty=syn_tuple,
        ~marks=cms_tuple,
        /* Its unexpected entries, each marked, may be all that keep it from
           fitting. */
        ~mark_mismatch=!fits_without_unexpected,
        ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es')),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, es'),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              original_labels,
              new_labels,
            ),
          ),
        m,
      );
    | TupLabel({term: ExplicitNonlabel, _} as label, e) =>
      let (e, elab_inner, m) = go(~ana, e, m);
      /* Add info for the ExplicitNonlabel directly */
      let (_, elab_label, m) =
        add(
          ~user_term=label,
          ~elab_term=label,
          ~ancestors=ancestors_inclusive,
          ~ctx,
          ~ana=syn,
          ~elab_syn_ty=ExplicitNonlabel |> Typ.temp,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          ~label_inference=None,
          ~inferred_label=None,
          ~dot_labels=[],
          ~label_sort=true,
          ~warnings=[],
          m,
        );
      add(
        ~elab_term=TupLabel(elab_label, elab_inner) |> rewrap,
        ~elab_syn_ty=
          TupLabel(ExplicitNonlabel |> Typ.temp, e.elab_syn_ty) |> Typ.temp,
        ~syn_ty=TupLabel(ExplicitNonlabel |> Typ.temp, e.syn_ty) |> Typ.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | TupLabel(label, e) =>
      let (labmode, val_mode) =
        LabeledTupleStaticsHelpers.decompose_label_mode(ctx, ana);
      let (e, elab_child, m) = go(~ana=val_mode, e, m);
      let (lab_name, m) =
        switch (label.term) {
        | Label(name) =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ancestors=ancestors_inclusive,
              ~ctx,
              ~ana=labmode,
              ~elab_syn_ty=Label(name) |> Typ.temp,
              ~marks=[],
              ~co_ctx=CoCtx.empty,
              ~label_inference=None,
              ~inferred_label=None,
              ~dot_labels=[],
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (Some(name), m);
        | EmptyHole =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ancestors=ancestors_inclusive,
              ~ctx,
              ~ana=labmode,
              ~elab_syn_ty=Unknown(SynSwitch) |> Typ.temp,
              ~marks=[],
              ~co_ctx=CoCtx.empty,
              ~label_inference=None,
              ~inferred_label=None,
              ~dot_labels=[],
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (None, m);
        | _ =>
          let (_, _, m) = go(~ana=labmode, label, m);
          (
            None,
            m
            |> set_label_sort_exp(_, label, true)
            |> append_mark_exp(_, label, [BadLabel(Exp(label))]),
          );
        };
      let label_is_empty_hole = Poly.equal(label.term, EmptyHole);
      let (syn_tl, cms_tl) =
        LabeledTupleStaticsHelpers.standalone_tup_label_syn_type(
          ~lab_name,
          ~value_ty=e.syn_ty,
          ~label_is_empty_hole,
          ~malformed_source=Exp(label),
        );
      add(
        ~elab_term=TupLabel(label, elab_child) |> rewrap,
        ~elab_syn_ty=
          LabeledTupleStaticsHelpers.tup_label_type(
            ~lab_name,
            ~label_is_empty_hole,
            e.elab_syn_ty,
          ),
        ~syn_ty=syn_tl,
        ~marks=cms_tl,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | ExplicitNonlabel =>
      add(
        ~elab_term=ExplicitNonlabel |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[ExplicitNonlabel],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | Label(name) =>
      add(
        ~elab_term=Label(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | BuiltinFun(string) =>
      let (syn_b, marks_b) =
        switch (Ctx.lookup_var(Builtins.ctx_init(None), string)) {
        | None => (SynTy.unknown_internal(), [Mark.Free(string)])
        | Some(var) => (var.typ, [])
        };
      add(
        ~elab_term=BuiltinFun(string) |> rewrap,
        ~elab_syn_ty=syn_b,
        ~marks=marks_b,
        ~co_ctx=CoCtx.empty,
        m,
      );

    | Dot(e1, e2) =>
      let (info_e1, e1_elab, m) = go(~ana=syn, e1, m);
      /* Dot looks through one List level (column projection over a list
         of labeled tuples), so the element head must be resolved too. */
      let whnf_dot = ty => {
        let ty = Typ.weak_head_normalize(ctx, ty);
        switch (Typ.term_of(ty)) {
        | List(inner) =>
          let inner' = Typ.weak_head_normalize(ctx, inner);
          phys_equal(inner', inner)
            ? ty
            : {
              ...ty,
              term: List(inner'),
            };
        | _ => ty
        };
      };
      let available_labels = {
        let ty = whnf_dot(info_e1.elab_syn_ty);
        switch (ty.term) {
        | Prod(ts) =>
          List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst)
        | List({term: Prod(ts), _}) =>
          List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst)
        | _ => []
        };
      };

      /* Analyze label child, then patch with label_sort, dot_labels,
         and correct self (Label produces UnexpectedLabelSort by default,
         but in dot position it should be Just(Label(name))) */

      let (info_e2, elab_e2, m) =
        switch (e2.term) {
        | Label(name) =>
          add(
            ~user_term=e2,
            ~elab_term=e2,
            ~ancestors=ancestors_inclusive,
            ~ctx,
            ~ana=syn,
            ~elab_syn_ty=Label(name) |> Typ.temp,
            ~marks=[],
            ~co_ctx=CoCtx.empty,
            ~label_inference=None,
            ~inferred_label=None,
            ~dot_labels=available_labels,
            ~label_sort=true,
            ~warnings=[],
            m,
          )
        | _ =>
          /* Malformed label — analyze via go to cover sub-expression IDs */
          let (info_e2, elab_e2, m) = go(~ana=syn, e2, m);
          (
            info_e2,
            elab_e2,
            m
            |> set_label_sort_exp(_, e2, true)
            |> set_dot_labels_exp(_, e2, available_labels),
          );
        };

      let dot_elab = Dot(e1_elab, elab_e2) |> rewrap;
      let dot_co_ctx = CoCtx.union([info_e1.co_ctx, info_e2.co_ctx]);
      let dot_probe_targets =
        SubexpProbeTargets.union_all([
          info_e1.probe_targets,
          info_e2.probe_targets,
        ]);

      let (ty, m) = {
        switch (info_e1.elab_syn_ty.term, info_e2.elab_syn_ty.term) {
        | (Unknown(_), Label(name)) =>
          // This is so that the statics will result in Unknown(Internal)
          let ty =
            Prod([
              TupLabel(
                Label(name) |> Typ.temp,
                Unknown(Internal) |> Typ.temp,
              )
              |> Typ.temp,
            ])
            |> Typ.temp;
          let (_, _, m) = go(~ana=ty, e1, m);
          (ty, m);
        | _ => (whnf_dot(info_e1.elab_syn_ty), m)
        };
      };
      switch (ty.term) {
      | Prod(ts) =>
        let labels =
          List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);

        switch (e2.term) {
        | Label(name) =>
          let element: option(Typ.t) =
            LabeledTuple.find_label(Typ.match_tup_label, ts, name);
          switch (element) {
          | Some({term: TupLabel(_, typ), _})
          | Some(typ) =>
            add(
              ~elab_term=dot_elab,
              ~elab_syn_ty=typ,
              ~marks=[],
              ~dot_labels=available_labels,
              ~co_ctx=dot_co_ctx,
              ~probe_targets=dot_probe_targets,
              m,
            )
          | None =>
            add(
              ~elab_term=dot_elab,
              ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
              ~marks=[LabelNotFound(name, labels)],
              ~dot_labels=available_labels,
              ~co_ctx=dot_co_ctx,
              ~probe_targets=dot_probe_targets,
              m,
            )
          };
        | EmptyHole =>
          add(
            ~elab_term=dot_elab,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[],
            ~dot_labels=available_labels,
            ~co_ctx=dot_co_ctx,
            ~probe_targets=dot_probe_targets,
            m,
          )
        | _ =>
          add(
            ~elab_term=dot_elab,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[BadLabel(Exp(e2))],
            ~dot_labels=available_labels,
            ~co_ctx=dot_co_ctx,
            ~probe_targets=dot_probe_targets,
            m,
          )
        };
      | List({term: Prod(ts), _}) =>
        let labels =
          List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);

        switch (e2.term) {
        | Label(name) =>
          let element: option(Typ.t) =
            LabeledTuple.find_label(Typ.match_tup_label, ts, name);
          switch (element) {
          | Some({term: TupLabel(_, typ), _})
          | Some(typ) =>
            add(
              ~elab_term=dot_elab,
              ~elab_syn_ty=List(typ) |> Typ.fresh,
              ~marks=[],
              ~dot_labels=available_labels,
              ~co_ctx=dot_co_ctx,
              ~probe_targets=dot_probe_targets,
              m,
            )
          | None =>
            add(
              ~elab_term=dot_elab,
              ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
              ~marks=[LabelNotFound(name, labels)],
              ~dot_labels=available_labels,
              ~co_ctx=dot_co_ctx,
              ~probe_targets=dot_probe_targets,
              m,
            )
          };
        | EmptyHole =>
          add(
            ~elab_term=dot_elab,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[],
            ~dot_labels=available_labels,
            ~co_ctx=dot_co_ctx,
            ~probe_targets=dot_probe_targets,
            m,
          )
        | _ =>
          add(
            ~elab_term=dot_elab,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[BadLabel(Exp(e2))],
            ~dot_labels=available_labels,
            ~co_ctx=dot_co_ctx,
            ~probe_targets=dot_probe_targets,
            m,
          )
        };
      | List({term: Unknown(_), _}) =>
        add(
          ~elab_term=dot_elab,
          ~elab_syn_ty=List(Unknown(Internal) |> Typ.temp) |> Typ.temp,
          ~marks=[],
          ~dot_labels=available_labels,
          ~co_ctx=dot_co_ctx,
          ~probe_targets=dot_probe_targets,
          m,
        )
      | _ =>
        add(
          ~elab_term=dot_elab,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[DotOperatorRequiresTuple],
          ~dot_labels=available_labels,
          ~co_ctx=dot_co_ctx,
          ~probe_targets=dot_probe_targets,
          m,
        )
      };
    | Test(e) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=Test(e_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Explore(e, pf) =>
      let (e, e_elab, pf_elab, co_ctx, m) = explore_to_info_map(e, pf, m);
      add(
        ~elab_term=Explore(e_elab, pf_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | HintedTest(e, hint) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      let (hint, hint_elab, m) = go(~ana=Atom(String) |> Typ.temp, hint, m);
      add(
        ~elab_term=HintedTest(e_elab, hint_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([e.co_ctx, hint.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e.probe_targets, hint.probe_targets]),
        m,
      );
    | Filter(Filter({pat: cond, act}), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let (body, body_elab, m) = go(~ana, body, m);
      add(
        ~elab_term=
          Filter(
            Filter({
              act,
              pat: cond_elab,
            }),
            body_elab,
          )
          |> rewrap,
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([cond.co_ctx, body.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Filter(Residue(i, act), body) =>
      let (body, body_elab, m) = go(~ana, body, m);
      add(
        ~elab_term=Filter(Residue(i, act), body_elab) |> rewrap,
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );
    | Seq(e1, e2) =>
      let (e1, e1_elab, m) = go(~ana=syn, e1, m);
      let (e2, e2_elab, m) = go(~ana, e2, m);
      add(
        ~elab_term=Seq(e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~syn_ty=e2.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1.probe_targets, e2.probe_targets]),
        m,
      );
    | Constructor(ctr, ty) =>
      let (syn_res, marks_res) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana, ty);
      /* A capitalized name is parsed as a constructor, but it may be a
         VARIABLE binding (a module: `module M = … in M.x`). Constructors
         and variables used to be consulted in a fixed order — constructor
         first, variable only if no constructor of that name existed — so a
         module named like ANY constructor in scope lost to it regardless of
         which was bound later. Resolve like every other name: the most
         recent binding of that name wins, whichever kind it is. */
      let shadowing_var =
        switch (ty, Ctx.newest_var_or_ctr(ctx, ctr)) {
        | (None, Some(`Var(v))) => Some(v)
        | _ => None
        };
      switch (marks_res, shadowing_var) {
      | ([FreeConstructor(name)], _)
      | (_, Some({name, _})) =>
        /* If not a known constructor, try looking up as a variable.
           This supports capitalized module names like M.x where M is
           parsed as Constructor but is actually a variable binding. */
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({typ, _}) =>
          let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);
          let (info, elab_term, m) =
            add(
              ~elab_term=Var(name) |> rewrap,
              ~elab_syn_ty=typ,
              ~marks=[],
              ~co_ctx,
              m,
            );
          let m =
            add_info(
              ids,
              Info.InfoExp({
                ...info,
                cls: Exp(Var),
              }),
              m,
            );
          (info, elab_term, m);
        | None =>
          let elab_term = Constructor(ctr, Some(None)) |> rewrap;
          /* A free constructor's type is a placeholder: being free is what
             keeps it from fitting ana. */
          add(
            ~elab_term,
            ~elab_syn_ty=syn_res,
            ~marks=marks_res,
            ~mark_mismatch=false,
            ~co_ctx=CoCtx.empty,
            m,
          );
        }
      | _ =>
        /* The constructor's type, refined by ana where the two agree.
           Where they do not, it keeps its own type, so that add marks the
           mismatch and settles on ana with an ascription, as for any other
           term. */
        let ctor_ty =
          switch (expectation_mismatch_mark(ctx, ana, syn_res)) {
          | None => fixed_typ(ctx, ana, syn_res)
          | Some(_) => syn_res
          };
        /* The elaboration carries the type normalized; the recorded type
           keeps the aliases written, so messages name them. */
        add(
          ~elab_term=
            Constructor(ctr, Some(Some(Typ.normalize(ctx, ctor_ty))))
            |> rewrap,
          ~elab_syn_ty=ctor_ty,
          ~syn_ty=syn_res,
          ~marks=marks_res,
          ~co_ctx=CoCtx.empty,
          m,
        );
      };
    | Ap(dir, fn, arg) =>
      switch (fn.term) {
      | LivelitName(s) =>
        // refer to livelit context to find types
        switch (Ctx.lookup_livelit(ctx, s)) {
        | Some({expansion_t, model_t, expand, _}) =>
          let (fn, fn_elab, m) = go(~ana=expansion_t, fn, m);
          let (arg, arg_elab, m) = go(~ana=model_t, arg, m);

          // try to expand
          switch (expand(arg.user_term)) {
          | Some(expanded) =>
            let (info, elab, m) =
              add(
                ~elab_term=expanded,
                ~elab_syn_ty=expansion_t,
                ~marks=[],
                ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
                ~probe_targets=
                  SubexpProbeTargets.union_all([
                    fn.probe_targets,
                    arg.probe_targets,
                  ]),
                m,
              );
            (
              info,
              elab,
              IdTagged.ids(expanded)
              |> add_missing_info(_, Info.InfoExp(info), m),
            );
          | None =>
            // if we can't expand, flag as improper model
            add(
              ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
              ~elab_syn_ty=expansion_t,
              ~marks=[BadLivelitModel(expansion_t)],
              ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg.probe_targets,
                ]),
              m,
            )
          };

        | None =>
          let (fn, fn_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, fn, m);
          let (arg, arg_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, arg, m);
          add(
            ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[],
            ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
            ~probe_targets=
              SubexpProbeTargets.union_all([
                fn.probe_targets,
                arg.probe_targets,
              ]),
            m,
          );
        }
      | _ =>
        /* If this is a builtin with custom statics */
        let custom_statics =
          switch (Exp.strip_wrappers(fn).term) {
          | Var(v) =>
            Ctx.lookup_var(ctx, v)
            |> Option.bind(_, ~f=(e: Ctx.var_entry) => e.custom_statics)
          | _ => None
          };

        /* This logic lets us treat constructors differently to functions in
           terms of error localization */
        let fn_ana =
          switch (Exp.ctr_name(fn)) {
          | Some(name) =>
            switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
            | Some(ty_ana) =>
              switch (MatchedTyp.arrow(ctx, ty_ana)) {
              | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Typ.temp
              | None => Arrow(syn, syn) |> Typ.temp
              }
            | None => Arrow(syn, syn) |> Typ.temp
            }
          | None => Arrow(syn, syn) |> Typ.temp
          };
        let (fn, fn_elab, m) = go(~ana=fn_ana, fn, m);
        switch (custom_statics) {
        | Some(kind) =>
          CustomStatics.custom_statics_ap(
            ~annotation=uexp.annotation,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~fn_info=fn,
            kind,
            (module
             {
               let uexp_to_info_map =
                   (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
                 go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
               let add = add;
             }),
            m,
            arg,
          )
        | None =>
          let (ty_in, ty_out) =
            MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
          let (arg, arg_elab, m) = go(~ana=ty_in, arg, m);
          let elab_term = Ap(dir, fn_elab, arg_elab) |> rewrap;
          let co_ap = CoCtx.union([fn.co_ctx, arg.co_ctx]);
          let probe_targets_ap =
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]);
          Id.is_nullary_ap_flag(IdTagged.ids(arg.user_term))
          && !Typ.is_consistent(ctx, ty_in, Prod([]) |> Typ.temp)
            ? add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~marks=[BadTrivAp(ty_in)],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              )
            : add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~marks=[],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              );
        };
      }
    | TypAp(fn, utyp) =>
      let typfn_ana = Poly(EmptyHole |> TPat.fresh, syn) |> Typ.temp;
      let (fn, fn_elab, m) = go(~ana=typfn_ana, fn, m);
      let (utyp_info, arg_ty, m) =
        utyp_to_ty_and_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utyp,
          m,
        );
      let utyp = utyp_info.user_term;
      let elab_term = TypAp(fn_elab, Typ.normalize(ctx, utyp)) |> rewrap;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      switch (option_name) {
      | Some(name) =>
        add(
          ~elab_term,
          ~elab_syn_ty=Typ.subst(arg_ty, name, ty_body),
          ~marks=[],
          ~co_ctx=fn.co_ctx,
          ~probe_targets=fn.probe_targets,
          m,
        )
      | None =>
        add(
          ~elab_term,
          ~elab_syn_ty=ty_body,
          ~marks=[],
          ~co_ctx=fn.co_ctx,
          ~probe_targets=fn.probe_targets,
          m,
        ) /* invalid name matches with no free type variables. */
      };
    | DeferredAp(fn, args) =>
      /* If this is a builtin with custom statics */
      let custom_statics =
        switch (Exp.strip_wrappers(fn).term) {
        | Var(v) =>
          Ctx.lookup_var(ctx, v)
          |> Option.bind(_, ~f=(e: Ctx.var_entry) => e.custom_statics)
        | _ => None
        };

      /* This logic lets us treat constructors differently to functions in
         terms of error localization */
      let fn_ana =
        switch (Exp.ctr_name(fn)) {
        | Some(name) =>
          switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
          | Some(ty_ana) =>
            switch (MatchedTyp.arrow(ctx, ty_ana)) {
            | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Typ.temp
            | None => Arrow(syn, syn) |> Typ.temp
            }
          | None => Arrow(syn, syn) |> Typ.temp
          }
        | None => Arrow(syn, syn) |> Typ.temp
        };
      let (fn, fn_elab, m) = go(~ana=fn_ana, fn, m);

      switch (custom_statics) {
      | Some(kind) =>
        CustomStatics.custom_statics_deferred_ap(
          ~elab_term=DeferredAp(fn_elab, args) |> rewrap,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~fn_info=fn,
          kind,
          (module
           {
             let uexp_to_info_map =
                 (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
               go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
             let add = add;
           }),
          m,
          args,
        )
      | None =>
        let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
        let num_args = List.length(args);
        switch (MatchedTyp.args(ctx, ty_in, num_args)) {
        | Ok(ty_ins) =>
          let ((args_infos, args_elabs), m) = map_m_go(m, ty_ins, args);
          let arg_co_ctx =
            CoCtx.union(List.map(~f=Info.exp_co_ctx, args_infos));
          let arg_probe_targets =
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, args_infos),
            );
          let ty_in' =
            List.zip_exn(ty_ins, args)
            |> List.filter(~f=((_, e)) => Exp.is_deferral(e))
            |> List.map(~f=fst)
            |> (
              fun
              | [x] => x
              | xs => Prod(xs) |> Typ.temp
            );
          add(
            ~elab_term=DeferredAp(fn_elab, args_elabs) |> rewrap,
            ~elab_syn_ty=Arrow(ty_in', ty_out) |> Typ.temp,
            ~marks=[],
            ~co_ctx=CoCtx.union([fn.co_ctx, arg_co_ctx]),
            ~probe_targets=
              SubexpProbeTargets.union_all([
                fn.probe_targets,
                arg_probe_targets,
              ]),
            m,
          );
        | Error(expected) =>
          let ty_ins =
            List.init(num_args, ~f=_ => Unknown(Internal) |> Typ.temp);
          let ((args, args_elabs), m) = map_m_go(m, ty_ins, args);
          let arg_co_ctx = CoCtx.union(List.map(~f=Info.exp_co_ctx, args));
          let arg_probe_targets =
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, args),
            );
          add(
            ~elab_term=DeferredAp(fn_elab, args_elabs) |> rewrap,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[
              IsBadPartialAp(
                ArityMismatch({
                  expected,
                  actual: num_args,
                }),
              ),
            ],
            ~co_ctx=CoCtx.union([fn.co_ctx, arg_co_ctx]),
            ~probe_targets=
              SubexpProbeTargets.union_all([
                fn.probe_targets,
                arg_probe_targets,
              ]),
            m,
          );
        };
      };
    | Fun(p, e, typ, n) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (mode_pat, mode_body) = MatchedTyp.arrow_tolerant(ctx, ana);
      let mode_pat = Option.value(~default=mode_pat, typ);
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=mode_pat, p, m);
      let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=mode_body, e, m);
      /* Second pass: re-analyze the pattern to attach the body's co_ctx.
         Use `p'.ty` (the ana-meet'd type) rather than `p'.elab_syn_ty`.
         For bare `Var`/`EmptyHole` patterns `elab_syn_ty` is `?`, which
         would erase the ana info on the pattern (breaking e.g. the
         Introduce feature and any display that relies on the pattern's
         recorded `ana`). `p'.ty` preserves the ana. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, ~ana=p'.ty, p, m);
      let elab_syn_ty_fun = Arrow(p.ty, e.elab_syn_ty) |> Typ.temp;
      /* Irrefutable patterns exhaust any type: skip the coverage check
         and, more importantly, the deep normalize it requires. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{exhaustiveness, _} =
            Coverage.check([p_constraint], Typ.normalize(ctx, p.ty));
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch(elab_syn_ty_fun, [], unseen_pattern),
            ]
          };
        };
      let elab_term = Fun(p_elab, e_elab, Some(p.ty), n) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=elab_syn_ty_fun,
        ~syn_ty=Arrow(p.ty, e.syn_ty) |> Typ.temp,
        ~marks=marks_fun,
        ~co_ctx=CoCtx.union([CoCtx.mk(ctx, p.ctx, e.co_ctx), pat_typ_refs]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | Forall(p, e) => quantifier((p, e) => Forall(p, e), p, e)
    | Exists(p, e) => quantifier((p, e) => Exists(p, e), p, e)
    | TypFun(utpat, body, tfname) =>
      let (name_expected_opt, item) =
        MatchedTyp.poly_pair_tolerant(ctx, ana);
      let m =
        utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m)
        |> snd;
      let (utpat, mode_body, ctx_body) =
        switch (TPat.tyvar_of_utpat(utpat)) {
        | Some(name) when !Ctx.is_base_typ(name) =>
          let (ctx_body, name, utpat) =
            Typ.bind_tvar(ctx, ~name, utpat, Abstract);
          let mode_body = {
            switch (name_expected_opt) {
            | Some(name_expected) =>
              Typ.subst(Var(name) |> Typ.temp, name_expected, item)
            | _ => item
            };
          };
          (utpat, mode_body, ctx_body);
        | Some(_)
        | None => (utpat, item, ctx)
        };
      let (body, body_elab, m) = go(~ctx=ctx_body, ~ana=mode_body, body, m);
      add(
        ~elab_term=TypFun(utpat, body_elab, tfname) |> rewrap,
        ~elab_syn_ty=Poly(utpat, body.elab_syn_ty) |> Typ.temp,
        ~syn_ty=Poly(utpat, body.syn_ty) |> Typ.temp,
        ~marks=[],
        ~co_ctx=body.co_ctx,
        ~probe_targets=body.probe_targets,
        m,
      );
    | Let(p, def, body) when Option.is_some(FunctionSugar.detect(p)) =>
      /* Syntactic sugar: `let f(x: Int, y): Ret = def` desugars to
         `let f = fun (x: Int, y) -> (def : Ret)`. Build the rewrite and
         delegate to the regular Let machinery by recursing; patch up
         the info map for pattern ids that vanish in the rewrite
         (the Ap wrapper and optional outer Asc). Same structural
         pattern as `ModuleExp` expansion above and `Typ.desugar_sig`. */
      let (f_name, args, ret_ty) =
        Option.value_exn(FunctionSugar.detect(p));
      let rewritten =
        FunctionSugar.rewrite(
          ~orig_let=uexp,
          ~f_name,
          ~args,
          ~ret_ty,
          ~def,
          ~body,
        );
      let (rewritten_info, rewritten_elab, m) = go(~ana, rewritten, m);
      let m = FunctionSugar.add_binder_infos(m, ~user_pat=p, ~f_name);
      add(
        ~elab_term=rewritten_elab,
        ~elab_syn_ty=rewritten_info.elab_syn_ty,
        ~syn_ty=rewritten_info.syn_ty,
        ~marks=rewritten_info.marks,
        ~co_ctx=rewritten_info.co_ctx,
        ~probe_targets=rewritten_info.probe_targets,
        m,
      );
    | Let(p, def, body) =>
      /* Save module items and RHS variable name before def is shadowed */
      let module_items =
        switch (Exp.strip_wrappers(def).term) {
        | Module(items) => Some(items)
        | _ => None
        };
      let def_rhs_var =
        switch (Exp.strip_wrappers(def).term) {
        | Var(v) => Some(v)
        | Constructor(v, _) when Option.is_some(Ctx.lookup_var(ctx, v)) =>
          Some(v)
        | _ => None
        };
      let (p_syn, _, _) =
        go_pat(~is_synswitch=true, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
      let (def_term, def_rewrap) = Exp.unwrap(def);
      let def =
        switch (
          def_term,
          Typ.term_of(Typ.weak_head_normalize(ctx, p_syn.ty)),
        ) {
        | (Tuple(ds), Prod(tys)) =>
          Tuple(
            LabeledTuple.rearrange(
              Typ.match_tup_label, DHExp.match_tup_label, tys, ds, (t, b) =>
              TupLabel(Label(t) |> Exp.fresh, b) |> Exp.fresh
            ),
          )
          |> def_rewrap
        | (_, _) => def
        };
      /* Some(n) when the definition is function-shaped: n functions for
         the n variables the pattern binds. Only then can it be recursive. */
      let fn_vars =
        switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
        | (Some(num_vars), Some(num_fns))
            when num_vars != 0 && num_vars == num_fns =>
          Some(num_vars)
        | _ => None
        };
      let fn_shaped = Option.is_some(fn_vars);
      let is_recursive = (ctx, syn: Typ.t) =>
        switch (fn_vars) {
        | None => false
        | Some(num_vars) =>
          let norm = MatchedTyp.head(ctx, syn);
          let arrow_like = t => Typ.is_arrow_like(MatchedTyp.head(ctx, t));
          switch (norm |> Typ.term_of) {
          | Prod(syns) when List.length(syns) == num_vars =>
            syns |> List.for_all(~f=arrow_like)
          | _ when arrow_like(norm) => num_vars == 1
          | _ => false
          };
        };
      /* Passes MULTIPLY with let nesting, since each re-analyzes the whole
         definition: every let-bound function took the recursive path's four
         passes (is_recursive is structural -- any function counts), and any
         other let two (the probe, then the real pass), which is up to
         4^depth. So:

         - A definition that is not function-shaped cannot be recursive, so
           it gets the single ordinary pass in ctx and no probe at all.
           Exact.
         - A function-shaped one gets the recursion probe, with its binders
           in scope at the pattern's type (? when unannotated). When the
           definition does not mention its own binders (its co_ctx: every
           variable lookup records one there, except a derivation's quotes,
           so a definition holding a derivation is never reused), what the
           ctx says about them changed nothing the probe computed but the
           ctxs it recorded. So the probe IS the analysis the later passes
           would repeat, once those ctxs are given the later pass's tail
           (reuse_probe): the binders at the probe's synthesized type when
           the let is recursive, and out of scope when it is not. That is
           exact whatever the binders shadow (but for the id of a tuple
           definition's expected type, which that pass would build afresh),
           so nesting costs nothing for a let whose definition does not call
           itself.
         - Otherwise the old passes run, reusing the probe only where a pass
           had exactly its inputs.

         is_rec, and so the elaboration (requires_fixf below), is unchanged.
         The probe starts from an empty info map, so that its map holds
         exactly the infos it added. */
      let probe = lazy(go(~ctx=p_syn.ctx, ~ana=p_syn.ty, def, Map.empty));
      let is_rec =
        fn_shaped
        && {
          let (def_rec_probe, _, _) = Lazy.force(probe);
          let rec_check_ty =
            switch (Typ.term_of(Typ.weak_head_normalize(ctx, p_syn.ty))) {
            | Unknown(SynSwitch) => def_rec_probe.elab_syn_ty
            | _ => p_syn.ty
            };
          is_recursive(ctx, rec_check_ty);
        };
      let may_reuse_probe =
        fn_shaped
        && {
          let (def_rec_probe, _, _) = Lazy.force(probe);
          !CoCtx.has_any(def_rec_probe.co_ctx, Pat.bound_vars(p));
        };
      /* The probe's analysis as if run in ONTO, the ctx of the pass it
         stands for: every ctx it recorded has its tail p_syn.ctx swapped
         for ONTO's entries, in time proportional to the definition's size.
         None if an info cannot be repaired that way, or holds a
         derivation. */
      let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
        open OptUtil.Syntax;
        let (def_info, def_elab, m_def) = Lazy.force(probe);
        let retail = Ctx.retail(~from=p_syn.ctx.entries, ~onto=onto.entries);
        let* m =
          Id.Map.fold(
            m_def,
            ~init=Some(m),
            ~f=(~key as id, ~data as info, m) => {
              let* m = m;
              let+ info =
                switch (info) {
                /* A derivation's quotes and a proof's steps look names up
                   without recording them in co_ctx, so the probe can't
                   stand in */
                | Info.InfoDrv(_)
                | InfoProof(_) => None
                | InfoExp(_)
                | InfoPat(_)
                | InfoTyp(_)
                | InfoTPat(_)
                | InfoMod(_)
                | InfoSig(_)
                | InfoMPat(_)
                | Secondary(_) => Info.map_ctx(retail, info)
                };
              Id.Map.set(m, ~key=id, ~data=info);
            },
          );
        let+ def_info = Info.map_exp_ctx(retail, def_info);
        (def_info, def_elab, m);
      };
      let (def, def_elab, p_ana_ctx, m, ty_p_ana) =
        if (!is_rec) {
          let (def, def_elab, m) =
            switch (may_reuse_probe ? reuse_probe(ctx) : None) {
            | Some(reused) => reused
            | None => go(~ana=p_syn.ty, def, m)
            };
          let ty_p_ana = def.elab_syn_ty;
          let (p_ana', _, _) =
            go_pat(
              ~is_synswitch=false,
              ~co_ctx=CoCtx.empty,
              ~ana=ty_p_ana,
              p,
              m,
            );
          (def, def_elab, p_ana'.ctx, m, ty_p_ana);
        } else {
          /* The recursive path's first pass had exactly the probe's inputs,
             so it IS the probe. */
          let (def_base, _, _) = Lazy.force(probe);
          let ty_p_ana = def_base.elab_syn_ty;
          /* Analyze pattern to incorporate def type into ctx */
          let (p_ana', _, _) =
            go_pat(
              ~is_synswitch=false,
              ~co_ctx=CoCtx.empty,
              ~ana=ty_p_ana,
              p,
              m,
            );
          let def_ctx = p_ana'.ctx;
          switch (may_reuse_probe ? reuse_probe(def_ctx) : None) {
          | Some((def, def_elab, m)) =>
            /* A function that never calls itself: the two passes below
               would re-derive the probe's type and then re-run it in
               def_ctx. Both passes synthesize the same type, so ana_ty_fn
               picks p_syn.ty, and the probe, moved into def_ctx, is the
               final analysis. */
            (def, def_elab, def_ctx, m, ty_p_ana)
          | None =>
            let (def_base2, _, _) = go(~ctx=def_ctx, ~ana=p_syn.ty, def, m);
            let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
              Poly.equal(Typ.term_of(ty_p), Unknown(SynSwitch))
              && !Typ.equal(ty_fn1, ty_fn2)
                ? ty_fn1 : ty_p;
            };
            let ana =
              switch (
                (
                  def_base.elab_syn_ty |> Typ.term_of,
                  def_base2.elab_syn_ty |> Typ.term_of,
                ),
                p_syn.ty |> Typ.term_of,
              ) {
              | ((Prod(ty_fns1), Prod(ty_fns2)), Prod(ty_ps)) =>
                let tys =
                  List.map2_exn(
                    List.zip_exn(ty_fns1, ty_fns2),
                    ty_ps,
                    ~f=ana_ty_fn,
                  );
                Prod(tys) |> Typ.temp;
              | ((_, _), _) =>
                ana_ty_fn(
                  (def_base.elab_syn_ty, def_base2.elab_syn_ty),
                  p_syn.ty,
                )
              };
            let (def, def_elab, m) = go(~ctx=def_ctx, ~ana, def, m);
            (def, def_elab, def_ctx, m, ty_p_ana);
          };
        };
      /* Inject module type exports into body context */
      let p_ana_ctx =
        switch (module_items) {
        | Some(items) =>
          switch (ModuleHelpers.single_bound_var(p)) {
          | Some(name) =>
            let exports_ty =
              ModuleHelpers.collect_type_exports(ctx, items)
              |> ModuleHelpers.type_exports_alias_type;
            switch (exports_ty) {
            | Some(exports_ty) =>
              Typ.extend_alias(
                p_ana_ctx,
                TyVar.of_written(name),
                Pat.rep_id(p),
                exports_ty,
              )
            | None => p_ana_ctx
            };
          | None => p_ana_ctx
          }
        | None =>
          /* Phase 1b: variable aliasing — propagate TVarEntry from RHS */
          switch (ModuleHelpers.single_bound_var(p), def_rhs_var) {
          | (Some(name), Some(rhs)) =>
            switch (Ctx.lookup_tvar(ctx, TyVar.of_written(rhs))) {
            | Some(Singleton(exports_ty)) =>
              Typ.extend_alias(
                p_ana_ctx,
                TyVar.of_written(name),
                Pat.rep_id(p),
                exports_ty,
              )
            | _ => p_ana_ctx
            }
          | _ => p_ana_ctx
          }
        };
      let (body, body_elab, m) = go(~ctx=p_ana_ctx, ~ana, body, m);
      /* add co_ctx to pattern */
      let (p_ana, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=body.co_ctx, ~ana=ty_p_ana, p, m);
      let syn_ty_let = body.elab_syn_ty;
      let p_constraint = Info.pat_constraint(p_ana);
      let marks_let =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{exhaustiveness, _} =
            Coverage.check([p_constraint], Typ.normalize(ctx, p_ana.ty));
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch(syn_ty_let, [], unseen_pattern),
            ]
          };
        };
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let requires_fixf =
        is_rec
        && CoCtx.has_any(
             CoCtx.union([
               def.co_ctx,
               CoCtx.mk(ctx, p_ana.ctx, body.co_ctx),
               pat_typ_refs,
             ]),
             Pat.bound_vars(p),
           );
      let (elab_term, m) =
        if (!requires_fixf) {
          let def_elab =
            LabeledTupleHelpers.align_exp_if_needed(ctx, p_syn.ty, def_elab)
            |> Exp.add_name(Pat.get_var(p));
          (Let(p_elab, def_elab, body_elab) |> rewrap, m);
        } else {
          let def_elab =
            LabeledTupleHelpers.align_exp_if_needed(ctx, p_syn.ty, def_elab)
            |> Exp.add_name(Option.map(~f=s => s ++ "+", Pat.get_var(p)));
          /* Give the fixpoint the function's surface id (which IS in
           * info_map, so it gets a cache entry), and give the inner Fun a
           * derived id (which isn't in info_map, but that's fine — the
           * FixF's cache entry subsumes it). This makes the function->closure
           * evaluation itself a reusable computation: on a second run with
           * an unrelated edit, reuse_check at the FixF id short-circuits
           * before the FixF unwrap, so no fresh substitution ids are
           * introduced into the cached closure value. */
          let fun_id = Exp.rep_id(def_elab);
          let def_elab = IdTagged.fresh_deterministic(fun_id, def_elab.term);
          let fixf =
            IdTagged.mk_internal(
              [fun_id],
              FixF(p_elab, def_elab, None): Exp.term,
            );
          /* The InfoExp at fun_id was written when `go` traversed the
           * surface Fun above; its co_ctx contains the Fun's free vars,
           * which for a recursive binding includes the recursive name (e.g.
           * `fib` in `let fib = fun n -> ... fib ...`). The elab now places
           * a FixF at this id, and FixF binds the let pattern. So the
           * effective co_ctx at fun_id is the Fun's co_ctx with pat-bound
           * vars removed; otherwise reuse_check at fun_id permanently fails
           * because the recursive name has no provenance in any reuse_map,
           * and every transitive cache hit downstream dies with it. */
          let m =
            switch (Id.Map.find(m, fun_id)) {
            | Some(Info.InfoExp(info)) =>
              add_info(
                [fun_id],
                Info.InfoExp({
                  ...info,
                  co_ctx: CoCtx.mk(ctx, p_ana.ctx, info.co_ctx),
                }),
                m,
              )
            /* go always writes an InfoExp at a definition's id, so this
               arm is unreachable; if it ever ran, reuse at fun_id would
               quietly fail, as without this patch, rather than go wrong. */
            | Some(
                Info.InfoDrv(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
                InfoMod(_) |
                InfoSig(_) |
                InfoMPat(_) |
                InfoProof(_) |
                Secondary(_),
              )
            | None => m
            };
          (Let(p_elab, fixf, body_elab) |> rewrap, m);
        };
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_let,
        ~syn_ty=body.syn_ty,
        ~marks=marks_let,
        /* A fixpoint binds the pattern in its definition too, so the names
           the definition uses recursively are not free in the let, as they
           are not at fun_id above. Leaving them in made every expression
           around a recursive let -- a module of recursive helpers, a
           function with one inside -- read a name that has no provenance
           in any reuse map, so none of it was ever reused, nor anything
           that reads it. When an outer binding has the same name, the name
           did have provenance, but the wrong one: the let depended on that
           outer binding, which it never reads, and editing it redid the
           let. */
        ~co_ctx=
          CoCtx.union([
            requires_fixf ? CoCtx.mk(ctx, p_ana.ctx, def.co_ctx) : def.co_ctx,
            CoCtx.mk(ctx, p_ana.ctx, body.co_ctx),
            pat_typ_refs,
          ]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            p_ana.probe_targets,
            def.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Theorem({term: Var(x), _} as p, e1, pf, e2) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (e1', e1_elab, pf_elab, pf_co_ctx, m) =
        theorem_to_info_map(e1, pf, m);
      /* `theorem t = ...` binds `t` in the theorem namespace only. The
         pattern is walked for its info, but nothing it binds reaches the
         body's variable context, so `t` in expression position is free
         (or names some value `t`).

         The fact records the elaborated statement: citing the theorem
         splices its right-hand side into goals, which are elaborated, and
         `Equality.ignoring_ascriptions` doesn't equate the unelaborated
         `Constructor(c, None)` with the goal's
         `Constructor(c, Some(Some(ty)))`. An `eval ... at` target written
         after such a rewrite would not be found. */
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
      let body_ctx =
        Ctx.extend_theorem(
          ctx,
          {
            name: x,
            id: IdTagged.rep_id(p),
            prop: Some(e1_elab),
          },
        );
      let (e2, e2_elab, m) = go(~ctx=body_ctx, ~ana, e2, m);
      let (p, p_elab, m) =
        go_pat(
          ~is_synswitch=false,
          ~warn_unused=false,
          ~co_ctx=e2.co_ctx,
          ~ana=p'.ty,
          p,
          m,
        );
      add(
        ~elab_term=Theorem(p_elab, e1_elab, pf_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[],
        /* No `CoCtx.mk(ctx, p.ctx, ...)`: the theorem pattern binds no
           variable, so the body's uses are not closed off here. */
        ~co_ctx=
          CoCtx.union([
            p'.co_ctx,
            e1'.co_ctx,
            pf_co_ctx,
            e2.co_ctx,
            pat_typ_refs,
          ]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            p.probe_targets,
            e1'.probe_targets,
            e2.probe_targets,
          ]),
        m,
      );
    | Theorem(p, e1, pf, e2) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (e1', e1_elab, pf_elab, pf_co_ctx, m) =
        theorem_to_info_map(e1, pf, m);
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
      let (p, p_elab, m) =
        go_pat(
          ~is_synswitch=false,
          ~warn_unused=false,
          ~co_ctx=e2.co_ctx,
          ~ana=syn,
          p,
          m,
        );
      add(
        ~elab_term=Theorem(p_elab, e1_elab, pf_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[BadTheorem(e2.elab_syn_ty)],
        ~co_ctx=
          CoCtx.union([
            p'.co_ctx,
            e1'.co_ctx,
            pf_co_ctx,
            CoCtx.mk(ctx, p.ctx, e2.co_ctx),
            pat_typ_refs,
          ]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            p.probe_targets,
            e1'.probe_targets,
            e2.probe_targets,
          ]),
        m,
      );
    | FixF(p, e, env) =>
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=p'.ty, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let elab_term =
        FixF(p_elab, Asc(e_elab, p'.ty) |> Exp.fresh, env) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=p'.elab_syn_ty,
        ~marks=[],
        ~co_ctx=
          CoCtx.union([CoCtx.mk(ctx, p''.ctx, e'.co_ctx), pat_typ_refs]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p''.probe_targets, e'.probe_targets]),
        m,
      );
    | If(e0, e1, e2) =>
      let branch_ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (cond, cond_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e0, m);
      let (cons, cons_elab, m) = go(~ana, e1, m);
      let (alt, alt_elab, m) = go(~ana, e2, m);
      let (syn_if, cms_if) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          [cons.elab_syn_ty, alt.elab_syn_ty],
          branch_ids,
        );
      let branch_elab = (branch: Info.exp, elab) =>
        ascribe_branch(
          ctx,
          ~marks=cms_if,
          ~met=syn_if,
          elab,
          branch.elab_syn_ty,
        );
      add(
        ~elab_term=
          If(
            cond_elab,
            branch_elab(cons, cons_elab),
            branch_elab(alt, alt_elab),
          )
          |> rewrap,
        ~elab_syn_ty=syn_if,
        ~syn_ty=
          meet_syn_types(ctx, ~settled=syn_if, [cons.syn_ty, alt.syn_ty]),
        ~marks=cms_if,
        ~co_ctx=CoCtx.union([cond.co_ctx, cons.co_ctx, alt.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            cons.probe_targets,
            alt.probe_targets,
          ]),
        m,
      );
    | Match(scrut, rules) =>
      let (scrut, scrut_elab, m) = go(~ana=syn, scrut, m);
      let (ps, es) = List.unzip(rules);
      let branch_ids = List.map(~f=Exp.rep_id, es);
      let (ps', _) =
        map_m(
          (p, m) => {
            let (info, _, m) =
              go_pat(
                ~is_synswitch=false,
                ~co_ctx=CoCtx.empty,
                ~ana=scrut.elab_syn_ty,
                p,
                m,
              );
            (info, m);
          },
          ps,
          m,
        );

      let p_ctxs = List.map(~f=Info.pat_ctx, ps');
      let (es, es_elabs, m) =
        List.fold2_exn(
          ~f=
            ((es, elabs, m), e, ctx) =>
              go(~ctx, ~ana, e, m)
              |> (((e, elab, m)) => (es @ [e], elabs @ [elab], m)),
          ~init=([], [], m),
          es,
          p_ctxs,
        );

      let e_syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(ctx, e_syn_tys, branch_ids);
      let (constraints, ps_elabs, m) =
        List.fold_left(
          ~f=
            (
              (
                constraints: list(Coverage.Constraint.t),
                ps_elabs: list(Pat.t),
                m: Map.t,
              ),
              (p, co_ctx),
            ) => {
              let (info, p_elab, m) =
                go_pat(
                  ~is_synswitch=false,
                  ~co_ctx,
                  ~ana=scrut.elab_syn_ty,
                  p,
                  m,
                );

              let p_constraint = Info.pat_constraint(info);
              ([p_constraint, ...constraints], ps_elabs @ [p_elab], m);
            },
          ~init=([], [], m),
          List.zip_exn(ps, e_co_ctxs),
        );

      let constraints = List.rev(constraints);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut.elab_syn_ty);
      let Coverage.CheckMatrix.{exhaustiveness, redundant_rows} =
        Coverage.check(constraints, normalized_scrut_ty);

      let marks_match' =
        switch (exhaustiveness) {
        | Exhaustive => marks_match
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch(syn_ty_match, marks_match, unseen_pattern),
          ]
        };
      let add_pattern_redundancy =
          (ps: list(Pat.t), redundant_rows: list(int), m: Map.t): Map.t =>
        List.fold_left(
          ~f=
            (m, row) => {
              let p = List.nth_exn(ps, row);
              switch (Id.Map.find_exn(m, IdTagged.rep_id(p))) {
              | Info.InfoPat(info) =>
                let info =
                  prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
                add_info(IdTagged.ids(p), InfoPat(info), m);
              | _ => failwith("Invalid sort for pattern.")
              };
            },
          ~init=m,
          redundant_rows,
        );
      let m = add_pattern_redundancy(ps, redundant_rows, m);
      let co_ctx =
        CoCtx.union([
          scrut.co_ctx,
          ...List.map2_exn(p_ctxs, e_co_ctxs, ~f=CoCtx.mk(ctx)),
        ]);
      let probe_targets =
        SubexpProbeTargets.union_all(
          [scrut.probe_targets]
          @ List.map(~f=Info.pat_probe_targets, ps')
          @ List.map(~f=Info.exp_probe_targets, es),
        );
      let es_elabs =
        List.map2_exn(es, es_elabs, ~f=(e: Info.exp, elab) =>
          ascribe_branch(
            ctx,
            ~marks=marks_match,
            ~met=syn_ty_match,
            elab,
            e.elab_syn_ty,
          )
        );
      let elab_term =
        Match(scrut_elab, List.zip_exn(ps_elabs, es_elabs)) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_match,
        ~syn_ty=
          meet_syn_types(
            ctx,
            ~settled=syn_ty_match,
            List.map(~f=(e: Info.exp) => e.syn_ty, es),
          ),
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | TyAlias(typat, utyp, body) =>
      switch (typat.term) {
      | Var(written) when !Ctx.is_base_typ(written) =>
        /* The definition may refer to the alias itself. */
        let (ctx_self, name, bound) =
          Typ.bind_tvar(ctx, ~name=written, typat, Abstract);
        let def_written = Typ.resolve_vars(ctx_self, utyp);
        /* Desugar Sig types so that type aliases like `type T = {let x : Int}`
           store Prod([TupLabel(...)]) rather than Sig([...]) in the context.
           This ensures meet/join can unify them with module expression types. */
        let utyp_desugared = Typ.desugar_sig(ctx, def_written);
        let def = Typ.recursive_def(bound, utyp_desugared);
        let m =
          utpat_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~warnings=Warning.type_binding(written, def),
            typat,
            m,
          )
          |> snd;
        let bind = ty => Typ.bind_named(ctx, ~name, bound, Singleton(ty));
        /* ctx_def: where the definition's info is read. The alias is in
           scope there, as it was where its names were resolved. */
        let (ty_def, ctx_def, ctx_body) =
          switch (def) {
          | Plain =>
            let ty = Typ.unbound_to_unknown(ctx, utyp_desugared);
            (ty, ctx_self, bind(ty));
          | Recursive(ty_rec) =>
            let ty_rec = Typ.unbound_to_unknown(ctx, ty_rec);
            let ctx_def = bind(ty_rec);
            (ty_rec, ctx_def, ctx_def);
          };
        let ctx_body =
          switch (Typ.get_sum_constructors(ctx, ty_def)) {
          | Some(sm) => Ctx.add_ctrs(ctx_body, name, sm)
          | None => ctx_body
          };
        let (
          {
            co_ctx,
            probe_targets,
            elab_syn_ty: ty_body,
            syn_ty: syn_ty_body,
            _,
          }: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx=ctx_body, ~ana, body, m);
        /* Make sure types don't escape their scope */
        let ty_escape = Typ.subst(ty_def, bound, ty_body);
        /* The definition as resolved above, where the alias binds itself,
           so the info names each binder as ty_def does. */
        let m =
          resolved_utyp_to_info_map(
            ~ctx=ctx_def,
            ~ancestors=ancestors_inclusive,
            def_written,
            m,
          )
          |> snd;
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            Typ.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_escape,
          ~syn_ty=Typ.subst(ty_def, bound, syn_ty_body),
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) =>
        let m =
          utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, typat, m)
          |> snd;
        let (
          {
            co_ctx,
            probe_targets,
            elab_syn_ty: ty_body,
            syn_ty: syn_ty_body,
            _,
          }: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx, ~ana, body, m);
        let m =
          utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utyp, m)
          |> snd;
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            Typ.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_body,
          ~syn_ty=syn_ty_body,
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      }
    | Use(typ, body) =>
      let (typ, m) =
        utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, typ, m);
      let use_mode: option(Operators.mode) =
        switch (typ.user_term |> Typ.weak_head_normalize(ctx) |> Typ.term_of) {
        | Atom(Nat) => Some(Nat)
        | Atom(Int) => Some(Int)
        | Atom(Float) => Some(Float)
        | Atom(SInt) => Some(SInt)
        | _ => None
        };
      let ctx' =
        switch (use_mode) {
        | Some(mode) => Ctx.set_use_mode(ctx, Some(mode))
        | None => ctx
        };
      let (body, body_elab, m) = go(~ctx=ctx', ~ana, body, m);
      switch (use_mode) {
      | Some(_) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None
          when Typ.fast_equal(Unknown(Internal) |> Typ.temp, typ.user_term) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[
            InvalidUseMode({
              bad_typ: typ.user_term,
              inner_typ: body.elab_syn_ty,
            }),
          ],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      };
    | Module(items) =>
      /* Expand module to nested let/type + labeled tuple, then type-check expansion.
         The expansion preserves Mod item IDs on wrapper Let/TyAlias expressions.
         Pass ~ana to expand so it can add sig type annotations to patterns.
         Process expansion in syn mode: definition errors are caught via pattern
         annotations, and the Module's own add() checks the overall type against
         ana. Using ~ana here would double-count type inconsistencies (once on
         the expansion's inner tuple, once on the Module expression). */
      let lowered = ModuleHelpers.lower(~ana, items);
      let (expanded_info, expanded_elab, m) = go(lowered.expanded, m);
      let m = ModuleHelpers.reclassify_expanded_module_items(items, m);
      /* Build actual Prod type from module's exported bindings, rather than
         using the expanded body's type, which ana would settle. */
      let actual_ty =
        ModuleHelpers.module_actual_type(~ctx, lowered.value_exports, m);
      let module_elab =
        ModuleHelpers.module_elab(
          ~module_exp_id=Exp.rep_id(uexp),
          expanded_elab,
        );
      add(
        ~elab_term=module_elab,
        ~elab_syn_ty=actual_ty,
        ~marks=[],
        ~co_ctx=expanded_info.co_ctx,
        ~probe_targets=expanded_info.probe_targets,
        m,
      );
    | ModuleExp(mp, def, body) =>
      /* Expand module M = def in body → let M = def in body.
         Process the MPat for cursor info, then expand to Let and type-check. */
      let (_, _, m) =
        any_to_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          MPat(mp),
          m,
        );
      let pat = ModuleHelpers.mpat_to_pat(mp);
      let expanded =
        IdTagged.fast_copy(
          Exp.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let (expanded_info, expanded_elab, m) = go(~ana, expanded, m);
      /* Override cls to show "Module binding" */
      let m =
        switch (Id.Map.find(m, Exp.rep_id(uexp))) {
        | Some(Info.InfoExp(info)) =>
          add_info(
            ids,
            Info.InfoExp({
              ...info,
              cls: Exp(ModuleExp),
            }),
            m,
          )
        | _ => m
        };
      let def_ana =
        switch (pat.term) {
        | Asc(_, typ) => typ
        | _ => syn
        };
      let (_, def_elab_direct, m) = go(~ana=def_ana, def, m);
      let moduleexp_elab =
        ModuleHelpers.moduleexp_elab(~def_elab_direct, expanded_elab);
      add(
        ~elab_term=moduleexp_elab,
        ~elab_syn_ty=expanded_info.elab_syn_ty,
        ~syn_ty=expanded_info.syn_ty,
        ~marks=[],
        ~co_ctx=expanded_info.co_ctx,
        ~probe_targets=expanded_info.probe_targets,
        m,
      );
    };
  };

  // This is for lifting single values into a singleton labeled tuple when the label is not present

  switch (Typ.weak_head_normalize(ctx, ana).term) {
  | Prod([{term: TupLabel({term: Label(l1), _}, ana_ty), _}]) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
    // So for performance reasons we'll just do it here.
    let (e, _, m) = go(~ana=syn, uexp, m);

    switch (Typ.weak_head_normalize(ctx, e.elab_syn_ty).term) {
    | Prod([{term: TupLabel({term: Label(l2), _}, _), _}])
        when String.equal(l1, l2) =>
      default_case()
    | Unknown(_) => default_case() // TODO I don't know if this is correct
    | _ => autolabel_singleton_tuple(uexp, ana_ty, l1, m)
    };
  | _ => default_case()
  };
}
and upat_to_info_map =
    (
      ~is_synswitch,
      ~ctx,
      // the co-ctx of the pattern's scope
      ~co_ctx,
      ~ancestors: Info.ancestors,
      ~duplicate_bindings: list(string)=[],
      ~ana: Typ.t=Unknown(Internal) |> Typ.temp,
      ~under_ascription: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      /* A proof's `forall` step, where `p !! h` may name a fact. */
      ~in_forall_step: bool=false,
      upat: Pat.t,
      m: Map.t,
    )
    : (Info.pat, Pat.t, Map.t) => {
  let ids = IdTagged.ids(upat);
  let (term, rewrap) = Pat.unwrap(upat);
  let ancestors_inclusive = [Pat.rep_id(upat)] @ ancestors;
  let add =
      (
        ~user_term: Pat.t=upat,
        ~elab_term: Pat.t=user_term,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~ana=ana,
        ~ancestors=ancestors_inclusive,
        ~elab_syn_ty: Typ.t,
        ~syn_ty=elab_syn_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~constraint_: Coverage.Constraint.t,
        ~label_inference: option(Info.label_inference(Info.pat))=None,
        ~inferred_label: option(LabeledTuple.label)=None,
        ~label_sort=false,
        m: Id.Map.t(Info.t),
      )
      : (Info.pat, Pat.t, Map.t) => {
    let marks =
      if (!List.is_empty(marks)) {
        marks;
      } else {
        switch (expectation_mismatch_mark(ctx, ana, elab_syn_ty)) {
        | None => marks
        | Some(m) => marks @ [m]
        };
      };
    let message =
      !List.is_empty(marks)
        ? Message.Pat(Message.Default)
        : Message.Pat(
            switch (ana) {
            | {term: Unknown(SynSwitch), _} => Message.Default
            | _ => Message.Common(syn_ana_ok_common(ctx, ana, syn_ty))
            },
          );
    let cls = Cls.Pat(Pat.cls_of_term(user_term.term));
    let ty = fixed_typ(ctx, ana, elab_syn_ty);
    let warning_acc =
      warnings
      @ (
        switch (user_term.term) {
        | Var(name) when warn_unused => Warning.var_is_unused(co_ctx, name)
        | _ => []
        }
      );
    let constraint_': Coverage.Constraint.t =
      switch (constraint_, !List.is_empty(marks)) {
      | (Coverage.Constraint.Hole(_), _) => constraint_
      | (_, true) => Hole(Some(constraint_))
      | (_, false) => constraint_
      };
    let self_id = Pat.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        self_id,
        probe_targets,
      );
    let info: Info.pat = {
      cls,
      elab_syn_ty,
      syn_ty,
      marks,
      ana,
      ty,
      message,
      warnings: warning_acc,
      ctx,
      co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      constraint_: constraint_',
      label_inference,
      inferred_label,
      label_sort,
    };
    (info, elab_term, add_info(IdTagged.ids(user_term), InfoPat(info), m));
  };
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (
        ~is_synswitch=is_synswitch,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~duplicate_bindings=[],
        ~ana=ana,
        ~under_ascription=false,
        ~in_forall_step=false,
        upat: Pat.t,
        m: Map.t,
      ) => {
    upat_to_info_map(
      ~is_synswitch,
      ~ctx,
      ~co_ctx,
      ~ancestors=ancestors_inclusive,
      ~duplicate_bindings,
      ~ana,
      ~under_ascription,
      ~probe_ids,
      ~warn_unused,
      ~in_forall_step,
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Typ.temp;

  let elaborate_singleton_tuple = (upat: Pat.t, inner_ty, l, m) =>
    LabeledTupleHelpers.autolabel_singleton_pat(
      ~analyze_original=
        (~ana, pat, m) =>
          upat_to_info_map(
            ~ctx,
            ~co_ctx,
            ~is_synswitch,
            ~ancestors=ancestors_inclusive,
            ~ana,
            ~probe_ids,
            ~warn_unused,
            pat,
            m,
          ),
      ~analyze_elaborated=
        (~ana, pat, m) =>
          upat_to_info_map(
            ~ctx,
            ~co_ctx,
            ~is_synswitch,
            ~ancestors=ancestors_inclusive,
            ~ana,
            ~probe_ids,
            ~warn_unused,
            pat,
            m,
          ),
      ~store_info=
        (elaborated_pat, info, m) =>
          add_info(IdTagged.ids(elaborated_pat), InfoPat(info), m),
      upat,
      ~inner_ty,
      ~ana,
      ~label=l,
      m,
    );

  let default_case = () =>
    switch (term) {
    | MultiHole(tms) =>
      let (_, _, m) =
        multi(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids, m, tms);
      add(
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_syn_ty=SynTy.unknown_internal(),
        ~marks=[BadToken(token)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | EmptyHole =>
      add(
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | Atom(c) =>
      let c =
        Operators.replace_literal(c, Typ.is_ana_atom(ana), ctx.use_mode); // Replace literal if necessary due to `use`
      switch (c) {
      | Ok(Nat(nat)) =>
        add(
          ~elab_term=Atom(Nat(nat)) |> rewrap,
          ~elab_syn_ty=Atom(Nat) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(nat),
          m,
        )
      | Ok(Int(int)) =>
        add(
          ~elab_term=Atom(Int(int)) |> rewrap,
          ~elab_syn_ty=Atom(Int) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(int),
          m,
        )
      | Ok(SInt(int)) =>
        add(
          ~elab_term=Atom(SInt(int)) |> rewrap,
          ~elab_syn_ty=Atom(SInt) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.SInt(int),
          m,
        )
      | Ok(Float(float)) =>
        add(
          ~elab_term=Atom(Float(float)) |> rewrap,
          ~elab_syn_ty=Atom(Float) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Float(float),
          m,
        )
      | Ok(Bool(bool)) =>
        add(
          ~elab_term=Atom(Bool(bool)) |> rewrap,
          ~elab_syn_ty=Atom(Bool) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=
            bool ? Coverage.Constraint.true_ : Coverage.Constraint.false_,
          m,
        )
      | Ok(String(string)) =>
        add(
          ~elab_term=Atom(String(string)) |> rewrap,
          ~elab_syn_ty=Atom(String) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.String(string),
          m,
        )
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~ctx,
          ~constraint_=Coverage.Constraint.Hole(None),
          m,
        )
      };
    | ListLit(ps) =>
      let list_constraint =
          (cons: list(Coverage.Constraint.t)): Coverage.Constraint.t =>
        List.fold_right(
          ~f=(hd, tl) => Coverage.Constraint.cons(hd, tl),
          ~init=Coverage.Constraint.nil,
          cons,
        );
      let ids = List.map(~f=Pat.rep_id, ps);
      let mode = MatchedTyp.list_tolerant(ctx, ana);
      let modes = List.init(List.length(ps), ~f=_ => mode);
      /* First pass: analyze each element with the initial mode, so sibling
         elements can contribute to the refined element type via meet. We
         discard the intermediate info map and only use the synthesized types
         to compute the refined mode. */
      let (_, tys_first, _, _, _, _) =
        fold_patterns_with_modes(
          ~analyze=
            (~ctx, ~ana, ~duplicate_bindings, p, m) =>
              go(~ctx, ~ana, ~duplicate_bindings, p, m),
          ~ctx,
          ps,
          modes,
          m,
        );
      /* Second pass: re-analyze each element against the refined element
         type so that pattern-variable bindings in sibling positions (e.g.
         `x` in `[false, x]`) pick up the refined type in their context.
         See also: the `Let` case above, which performs a similar re-analysis
         after the def's type is known. */
      let refined_mode =
        switch (Typ.meet_all(~empty=unknown, ctx, tys_first)) {
        | Some(ty) => ty
        | None => mode
        };
      let refined_modes = List.init(List.length(ps), ~f=_ => refined_mode);
      let (ctx, tys, cons, m, infos, ps_elabs) =
        fold_patterns_with_modes(
          ~analyze=
            (~ctx, ~ana, ~duplicate_bindings, p, m) =>
              go(~ctx, ~ana, ~duplicate_bindings, p, m),
          ~ctx,
          ps,
          refined_modes,
          m,
        );
      let syn_tys = List.map(~f=(info: Info.pat) => info.elab_syn_ty, infos);
      let probe_targets =
        SubexpProbeTargets.union_all(
          List.map(~f=Info.pat_probe_targets, infos),
        );
      switch (Typ.meet_all(~empty=unknown, ctx, syn_tys)) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, tys))] : [],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(cons),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~elab_syn_ty=List(ty) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(cons),
          m,
        )
      };
    | Cons(hd, tl) =>
      let inner_ty = MatchedTyp.list_tolerant(ctx, ana);
      /* First pass: determine the head's synthesized type so we can refine
         the element type used to analyze both the head and tail in pass two. */
      let (hd_first, _, _) = go(~ctx, ~ana=inner_ty, hd, m);
      let refined_inner =
        switch (Typ.meet(ctx, inner_ty, hd_first.ty)) {
        | Some(ty) => ty
        | None => inner_ty
        };
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. */
      let (hd, hd_elab, m) = go(~ctx, ~ana=refined_inner, hd, m);
      let (tl, tl_elab, m) =
        go(~ctx=hd.ctx, ~ana=List(refined_inner) |> Typ.fresh, tl, m);
      add(
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~elab_syn_ty=List(hd.elab_syn_ty) |> Typ.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=Coverage.Constraint.cons(hd.constraint_, tl.constraint_),
        m,
      );
    | Add(p1, p2) =>
      let cls: Atom.cls =
        switch (Typ.is_ana_atom(ana), ctx.use_mode) {
        | (Some((Int | Nat | SInt | Float) as cls), _) => cls
        | (_, Some(Nat)) => Nat
        | (_, Some(SInt)) => SInt
        | (_, Some(Float)) => Float
        | (_, Some(Int) | None) => Int
        };
      let num_ty = Atom(cls) |> Typ.temp;
      let (p1, p1_elab, m) = go(~ctx, ~ana=num_ty, p1, m);
      let (p2, p2_elab, m) = go(~ctx=p1.ctx, ~ana=num_ty, p2, m);
      let consts = (
        Pat.Addition.const(p1_elab),
        Pat.Addition.const(p2_elab),
      );
      let marks: list(Mark.t) =
        switch (cls, consts) {
        | (Float, _) => [BadAddPattern(Float)]
        | (_, (None, None)) => [BadAddPattern(NoConstant)]
        | _ => []
        };
      /* Adding a constant is a bijection on Int and SInt, so `p + k`
         covers what `p` does. */
      let constraint_: Coverage.Constraint.t =
        switch (consts) {
        | (Some(c1), Some(c2)) =>
          switch (Pat.Addition.plus(c1, c2)) {
          | Some(Int(n) | Nat(n)) => BigInt(n)
          | Some(SInt(n)) => SInt(n)
          | Some(Float(_) | Bool(_) | String(_))
          | None => Truth
          }
        | (Some(Nat(k)), None) =>
          Coverage.Constraint.plus_nat(k, p2.constraint_)
        | (None, Some(Nat(k))) =>
          Coverage.Constraint.plus_nat(k, p1.constraint_)
        | (Some(_), None) => p2.constraint_
        | (None, Some(_)) => p1.constraint_
        | (None, None) => Truth
        };
      add(
        ~elab_term=Add(p1_elab, p2_elab) |> rewrap,
        ~elab_syn_ty=num_ty,
        ~marks,
        ~ctx=p2.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([p1.probe_targets, p2.probe_targets]),
        ~constraint_,
        m,
      );
    | Wild =>
      add(
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Var(name) =>
      /* NOTE: The self type assigned to pattern variables (Unknown)
         may be SynSwitch, but SynSwitch is never added to the context;
         Unknown(Internal) is used in this case */
      let ctx_typ = fixed_typ(ctx, ana, Unknown(Internal) |> Typ.temp);
      let entry =
        Ctx.VarEntry({
          name,
          id: Pat.rep_id(upat),
          typ: ctx_typ,
          custom_statics: None,
        });

      List.exists(~f=l => String.equal(name, l), duplicate_bindings)
        ? {
          add(
            ~elab_syn_ty=unknown,
            ~marks=[Mark.DuplicateVar(name, unknown)],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );
        }
        : add(
            ~elab_syn_ty=unknown,
            ~marks=[],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );

    | TupLabel({term: ExplicitNonlabel, _} as label, p) =>
      let (p, p_elab, m) = go(~ana, ~ctx, p, m);
      /* Add info for the ExplicitNonlabel directly */
      let (_, _, m) =
        add(
          ~user_term=label,
          ~elab_term=label,
          ~ctx,
          ~co_ctx,
          ~ana=syn,
          ~ancestors=ancestors_inclusive,
          ~elab_syn_ty=ExplicitNonlabel |> Typ.temp,
          ~marks=[],
          ~constraint_=Coverage.Constraint.Truth,
          ~label_inference=None,
          ~inferred_label=None,
          ~label_sort=true,
          ~warnings=[],
          m,
        );
      (p, p_elab, add_info(ids, InfoPat(p), m));
    | ExplicitNonlabel =>
      add(
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[ExplicitNonlabel],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | TupLabel(label, p) =>
      let (labmode, val_mode) =
        LabeledTupleStaticsHelpers.decompose_label_mode(ctx, ana);
      let (p, _, m) = go(~ctx, ~ana=val_mode, ~duplicate_bindings, p, m);
      let (lab_name, m) =
        switch (label.term) {
        | Label(name) =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ctx,
              ~co_ctx,
              ~ana=labmode,
              ~ancestors=ancestors_inclusive,
              ~elab_syn_ty=Label(name) |> Typ.temp,
              ~marks=[],
              ~constraint_=Coverage.Constraint.Truth,
              ~label_inference=None,
              ~inferred_label=None,
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (Some(name), m);
        | EmptyHole =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ctx,
              ~co_ctx,
              ~ana=labmode,
              ~ancestors=ancestors_inclusive,
              ~elab_syn_ty=Unknown(SynSwitch) |> Typ.temp,
              ~marks=[],
              ~constraint_=Coverage.Constraint.Truth,
              ~label_inference=None,
              ~inferred_label=None,
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (None, m);
        | _ =>
          let (p_info, p_elab, m) = go(~ctx, ~ana=labmode, label, m);
          let (_, _, m) =
            add(
              ~user_term=p_info.user_term,
              ~elab_term=p_elab,
              ~ctx=p_info.ctx,
              ~co_ctx=p_info.co_ctx,
              ~ana=p_info.ana,
              ~ancestors=p_info.ancestors,
              ~elab_syn_ty=p_info.elab_syn_ty,
              ~syn_ty=p_info.syn_ty,
              ~marks=p_info.marks @ [BadLabel(Pat(label))],
              ~constraint_=p_info.constraint_,
              ~label_inference=p_info.label_inference,
              ~inferred_label=p_info.inferred_label,
              ~label_sort=true,
              ~warnings=p_info.warnings,
              m,
            );
          (None, m);
        };
      let label_is_empty_hole = Poly.equal(label.term, EmptyHole);
      let (syn_tl, cms_tl) =
        LabeledTupleStaticsHelpers.standalone_tup_label_syn_type(
          ~lab_name,
          ~value_ty=p.syn_ty,
          ~label_is_empty_hole,
          ~malformed_source=Pat(label),
        );
      add(
        ~elab_syn_ty=
          LabeledTupleStaticsHelpers.tup_label_type(
            ~lab_name,
            ~label_is_empty_hole,
            p.elab_syn_ty,
          ),
        ~syn_ty=syn_tl,
        ~marks=cms_tl,
        ~ctx=p.ctx,
        ~constraint_=Coverage.Constraint.Tuple([p.constraint_]),
        m,
      );
    | Tuple(ps) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana);

      let original_labels =
        List.map(~f=p => Pat.match_tup_label(p) |> Option.map(~f=fst), ps);

      let (inferred_ps, modes) =
        MatchedTyp.prod(
          ctx,
          List.map(~f=p => (None: option(string), p), ps),
          ((inferred, p)) => {
            Pat.match_tup_label(p)
            |> Option.map(~f=((label, value)) =>
                 (label, (inferred, value))
               )
          },
          ana,
          (name, (_, p)) =>
            (
              Some(name),
              TupLabel(Label(name) |> Pat.fresh, p) |> Pat.fresh,
            ),
        );
      let ps = List.map(~f=snd, inferred_ps);
      let inferred = List.map(~f=fst, inferred_ps);

      let new_labels =
        List.map(~f=p => Pat.match_tup_label(p) |> Option.map(~f=fst), ps);
      let new_duplicate_bindings =
        Pat.get_duplicate_bindings(Pat.fresh(term));
      let new_duplicate_labels =
        LabeledTuple.get_duplicate_labels(Pat.match_tup_label, ps);
      let duplicate_labels =
        LabeledTupleStaticsHelpers.expand_duplicate_labels(
          ~match_tup_label=Pat.match_tup_label,
          ~unique_duplicates=new_duplicate_labels,
          ps,
        );
      let invalid_labels =
        LabeledTupleStaticsHelpers.compute_invalid_labels(
          ~match_tup_label=Pat.match_tup_label,
          ~expected_labels,
          ps,
        );

      let (ctx, tys, cons, m, info_pats, ps_elabs) =
        List.fold2_exn(
          ~f=
            (
              (ctx, tys, cons, m, info_all, elabs),
              (inferred_label, e: Pat.t),
              ana,
            ) =>
              switch (e.term) {
              | TupLabel({term: ExplicitNonlabel, _}, _) =>
                let (info, elab, m) =
                  go(
                    ~ctx,
                    ~ana,
                    ~duplicate_bindings=
                      duplicate_bindings @ new_duplicate_bindings,
                    e,
                    m,
                  );
                let (info, m) =
                  LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                    ~inferred_label,
                    info,
                    m,
                  );
                (
                  info.ctx,
                  tys @ [info.elab_syn_ty],
                  cons @ [info.constraint_],
                  m,
                  info_all @ [info],
                  elabs @ [elab],
                );
              | TupLabel(label, value) =>
                let (labmode, val_mode) =
                  LabeledTupleStaticsHelpers.decompose_label_mode(ctx, ana);
                let (value_info, value_elab, m) =
                  go(
                    ~ctx,
                    ~ana=val_mode,
                    ~duplicate_bindings=
                      duplicate_bindings @ new_duplicate_bindings,
                    value,
                    m,
                  );
                let (lab_name, label_invalid, m) =
                  switch (label.term) {
                  | Label(name) =>
                    let (label_syn, label_marks, label_invalid) =
                      LabeledTupleStaticsHelpers.validate_label_name(
                        ~name,
                        ~expected_labels,
                        ~duplicate_labels=new_duplicate_labels,
                      );
                    let (_, _, m) =
                      add(
                        ~user_term=label,
                        ~elab_term=label,
                        ~ctx,
                        ~co_ctx,
                        ~ana=labmode,
                        ~ancestors=ancestors_inclusive,
                        ~elab_syn_ty=label_syn,
                        ~marks=label_marks,
                        ~constraint_=Coverage.Constraint.Truth,
                        ~label_inference=None,
                        ~inferred_label=None,
                        ~label_sort=true,
                        ~warnings=[],
                        m,
                      );
                    (Some(name), label_invalid, m);
                  | EmptyHole =>
                    let (_, _, m) =
                      add(
                        ~user_term=label,
                        ~elab_term=label,
                        ~ctx,
                        ~co_ctx,
                        ~ana=labmode,
                        ~ancestors=ancestors_inclusive,
                        ~elab_syn_ty=Unknown(SynSwitch) |> Typ.temp,
                        ~marks=[],
                        ~constraint_=Coverage.Constraint.Truth,
                        ~label_inference=None,
                        ~inferred_label=None,
                        ~label_sort=true,
                        ~warnings=[],
                        m,
                      );
                    (None, false, m);
                  | _ =>
                    let (p_info, p_elab, m) =
                      go(~ctx, ~ana=labmode, label, m);
                    let (p_info, _, m) =
                      add(
                        ~user_term=p_info.user_term,
                        ~elab_term=p_elab,
                        ~ctx=p_info.ctx,
                        ~co_ctx=p_info.co_ctx,
                        ~ana=p_info.ana,
                        ~ancestors=p_info.ancestors,
                        ~elab_syn_ty=p_info.elab_syn_ty,
                        ~syn_ty=p_info.syn_ty,
                        ~marks=p_info.marks @ [BadLabel(Pat(label))],
                        ~constraint_=p_info.constraint_,
                        ~label_inference=p_info.label_inference,
                        ~inferred_label=p_info.inferred_label,
                        ~label_sort=true,
                        ~warnings=p_info.warnings,
                        m,
                      );
                    (
                      None,
                      false,
                      add_info(
                        IdTagged.ids(p_info.user_term),
                        InfoPat(p_info),
                        m,
                      ),
                    );
                  };
                let label_is_empty_hole = Poly.equal(label.term, EmptyHole);
                let (syn_tl, cms_tl) =
                  LabeledTupleStaticsHelpers.tup_label_syn_type(
                    ~lab_name,
                    ~label_invalid,
                    ~duplicate_labels=new_duplicate_labels,
                    ~value_ty=value_info.syn_ty,
                    ~label_is_empty_hole,
                    ~malformed_source=Pat(label),
                  );
                let constraint_ =
                  Coverage.Constraint.Tuple([value_info.constraint_]);
                let (_, e_rewrap) = Pat.unwrap(e);
                let elab_tl = TupLabel(label, value_elab) |> e_rewrap;
                let (info, _, m) =
                  add(
                    ~user_term=e,
                    ~elab_term=elab_tl,
                    ~ctx=value_info.ctx,
                    ~co_ctx,
                    ~ana,
                    ~ancestors=ancestors_inclusive,
                    ~elab_syn_ty=
                      LabeledTupleStaticsHelpers.tup_label_type(
                        ~lab_name,
                        ~label_is_empty_hole,
                        value_info.elab_syn_ty,
                      ),
                    ~syn_ty=syn_tl,
                    ~marks=cms_tl,
                    ~constraint_,
                    ~label_inference=None,
                    ~inferred_label,
                    ~label_sort=false,
                    ~warnings=[],
                    m,
                  );
                (
                  info.ctx,
                  tys @ [info.elab_syn_ty],
                  cons @ [info.constraint_],
                  m,
                  info_all @ [info],
                  elabs @ [elab_tl],
                );
              | _ =>
                let (info, elab, m) =
                  go(
                    ~ctx,
                    ~ana,
                    ~duplicate_bindings=
                      duplicate_bindings @ new_duplicate_bindings,
                    e,
                    m,
                  );
                let (info, m) =
                  LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                    ~inferred_label,
                    info,
                    m,
                  );
                (
                  info.ctx,
                  tys @ [info.elab_syn_ty],
                  cons @ [info.constraint_],
                  m,
                  info_all @ [info],
                  elabs @ [elab],
                );
              },
          ~init=(ctx, [], [], m, [], []),
          List.zip_exn(inferred, ps),
          modes,
        );
      let constraint_ = Coverage.Constraint.Tuple(cons);

      let malformed_labels =
        LabeledTupleStaticsHelpers.collect_malformed_labels(
          ~has_tup_label=
            (e: Info.pat) =>
              /* Asc is opaque here on purpose: an ascribed entry is not a
                 bare labeled entry of this tuple. */
              switch (Pat.strip_wrappers(e.user_term).term) {
              | TupLabel(_, _) => true
              | _ => false
              },
          ~get_marks=(e: Info.pat) => e.marks,
          info_pats,
        );
      let (syn_tp, cms_tp) =
        LabeledTupleStaticsHelpers.tuple_syn_type(
          ~duplicate_labels,
          ~invalid_labels,
          ~malformed_labels,
          List.map(~f=(p: Info.pat) => p.syn_ty, info_pats),
        );
      add(
        ~elab_syn_ty=
          Prod(Typ.remove_duplicate_labels(~duplicate_labels, tys))
          |> Typ.temp,
        ~syn_ty=syn_tp,
        ~marks=cms_tp,
        ~ctx,
        ~constraint_,
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.pat_probe_targets, info_pats),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              original_labels,
              new_labels,
            ),
          ),
        ~elab_term=Tuple(ps_elabs) |> rewrap,
        m,
      );
    | Label(name) =>
      add(
        ~elab_syn_ty=Label(name) |> Typ.temp,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Parens(p) =>
      let (p, p_elab, m) =
        go(~ctx, ~ana, ~in_forall_step, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Parens(p_elab) |> rewrap,
        ~elab_syn_ty=p.elab_syn_ty,
        ~syn_ty=p.syn_ty,
        ~marks=p.marks,
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Projector(data, p) =>
      let (p, p_elab, m) = go(~ctx, ~ana, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Projector(data, p_elab) |> rewrap,
        ~elab_syn_ty=p.elab_syn_ty,
        ~syn_ty=p.syn_ty,
        ~marks=p.marks,
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Constructor(ctr, ty) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana, ty);
      let elab_ty =
        switch (
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, ctr),
          Ctx.lookup_ctr(ctx, ctr),
        ) {
        | (Some(ana_ty), _) => Some(Typ.normalize(ctx, ana_ty))
        | (_, Some({typ: elab_syn_ty, _})) =>
          Some(Typ.normalize(ctx, elab_syn_ty))
        | _ => None
        };
      add(
        ~elab_term=Constructor(ctr, Some(elab_ty)) |> rewrap,
        ~elab_syn_ty=syn_ctr,
        ~marks=cms_ctr,
        ~ctx,
        ~constraint_=Coverage.Constraint.Ap(ctr, None),
        m,
      );
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      let fn_ana = Arrow(syn, ana) |> Typ.temp;
      let (fn', fn_elab, m) = go(~ctx, ~ana=fn_ana, fn, m);
      let m = {
        switch (ctr) {
        | Some(_) => m
        | _ =>
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor, ());
          add_info(IdTagged.ids(fn), InfoPat(info), m);
        };
      };
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn'.elab_syn_ty);
      let (arg, arg_elab, m) = go(~ctx, ~ana=ty_in, arg, m);
      let constraint_ =
        switch (ctr) {
        | Some(ctr) => Coverage.Constraint.Ap(ctr, Some(arg.constraint_))
        | None => Coverage.Constraint.Hole(None)
        };
      add(
        ~elab_term=Ap(fn_elab, arg_elab) |> rewrap,
        ~elab_syn_ty=ty_out,
        ~marks=[],
        ~ctx=arg.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([
            fn'.probe_targets,
            arg.probe_targets,
          ]),
        ~constraint_,
        m,
      );
    | Asc(p, ann) =>
      let (ann, ann_ty, m) =
        utyp_to_ty_and_info_map(~ctx, ~ancestors=ancestors_inclusive, ann, m);
      let (p, p_elab, m) =
        go(~ctx, ~under_ascription=true, ~ana=ann_ty, p, m);
      add(
        ~elab_term=Asc(p_elab, Typ.normalize(ctx, ann.user_term)) |> rewrap,
        ~elab_syn_ty=ann_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Standard(p, h) =>
      let (p, p_elab, m) = go(~ctx, ~ana, p, ~duplicate_bindings, m);
      /* `h` names a fact, not a variable: it is walked for its info, and
         its ctx is discarded. */
      let (_, h_elab, m) =
        upat_to_info_map(
          ~is_synswitch,
          ~ctx,
          ~co_ctx=CoCtx.of_bindings(Pat.bindings(h)),
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          h,
          m,
        );
      add(
        ~elab_term=Standard(p_elab, h_elab) |> rewrap,
        ~elab_syn_ty=p.elab_syn_ty,
        ~marks=in_forall_step ? [] : [Mark.StandardFactOutsideForall],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    };

  // This is to allow lifting single values into a singleton labeled tuple when the label is not present
  if (under_ascription) {
    default_case();
  } else {
    switch (Typ.weak_head_normalize(ctx, ana).term) {
    | Prod([{term: TupLabel({term: Label(l1), _}, ana_ty), _}]) =>
      // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
      // So for performance reasons we'll just do it here.
      let (e, _, m) = go(~ana=syn, ~ctx, upat, m);

      switch (Typ.weak_head_normalize(ctx, e.ty).term) {
      | Prod([{term: TupLabel({term: Label(l2), _}, _), _}])
          when String.equal(l1, l2) =>
        default_case()
      | Unknown(_) =>
        /* Unknown type could be a singleton labeled tuple. Only elaborate
           (destructure) if the pattern is a Var whose name matches the label.
           Otherwise, the pattern should have the full tuple type. */
        switch (Pat.strip_wrappers(upat).term) {
        | Var(name) when String.equal(name, l1) =>
          /* Pattern name matches label - this is destructuring */
          elaborate_singleton_tuple(upat, ana_ty, l1, m)
        | _ =>
          /* Pattern name doesn't match label - use full tuple type */
          default_case()
        }
      | _ => elaborate_singleton_tuple(upat, ana_ty, l1, m)
      };
    | _ => default_case()
    };
  };
}
/* Info for a type written where ctx is in scope. Its names are first
   resolved to the bindings they refer to (Typ.resolve_vars), so the info
   and every type statics takes from it name bindings, not text. */
and utyp_to_info_map =
    (
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) =>
  resolved_utyp_to_info_map(
    ~ctx,
    ~expects,
    ~ancestors,
    Typ.resolve_vars(ctx, utyp),
    m,
  )
/* utyp_to_info_map, and the type the written type stands for, as a type
   statics checks against: its signatures desugared to labeled tuples,
   which meet and join unify with module types, without the rest of
   normalization, and each name ctx does not bind unknown, so a binding
   in scope where the type is used cannot capture it. */
and utyp_to_ty_and_info_map =
    (~ctx, ~ancestors, utyp: Typ.t, m: Map.t): (Info.typ, Typ.t, Map.t) => {
  let (info, m) = utyp_to_info_map(~ctx, ~ancestors, utyp, m);
  let ty =
    Typ.desugar_sig(ctx, info.user_term) |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and its binders, named apart
   there, bind as they are named. */
and resolved_utyp_to_info_map =
    (
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  open TypExpectation;
  let ids = IdTagged.ids(utyp);
  let term = IdTagged.term_of(utyp);
  let rec status_for_node =
          (~expects=expects, utyp: Typ.t)
          : (list(Mark.t), option(Message.ok_typ)) => {
    let ok = (o: Message.ok_typ): (list(Mark.t), option(Message.ok_typ)) => {
      ([], Some(o));
    };
    let err = (m: Mark.t): (list(Mark.t), option(Message.ok_typ)) => {
      ([m], None);
    };
    switch (expects, utyp.term) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (LabelExpected(_), Unknown(Hole(EmptyHole))) =>
      ok(Message.EmptyLabel)
    | (LabelProjectionExpected(_), Unknown(Hole(EmptyHole))) =>
      ok(Message.EmptyLabel)
    | (TypeExpected | ProductExpected, ProdProjection(pty, l)) =>
      switch (Typ.weak_head_normalize(ctx, pty), l.term) {
      | ({term: Prod(tys), _}, Label(l)) =>
        switch (Typ.project_type(tys, l)) {
        | Some(ty') =>
          ok(
            Message.WHNormalizedTo({
              unnormalized: utyp,
              whnormalized: ty',
            }),
          )
        | None =>
          ok(
            Message.TypeUnderdetermined(
              Message.ProdProjectionMissingLabel(
                l,
                List.filter_map(
                  ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
                  tys,
                ),
              ),
            ),
          )
        }
      | (t1, _) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdProjectionBadArgs({
              product:
                switch (t1.term) {
                | Prod(_) => None
                | _ => Some(Typ.weak_head_normalize(ctx, utyp))
                },
              label:
                switch (l.term) {
                | Label(_) => None
                | _ => Some(l)
                },
            }),
          ),
        )
      }
    | (TypeExpected | ProductExpected, ProdExtension(t1, t2)) =>
      switch (
        Typ.weak_head_normalize(ctx, t1).term,
        Typ.weak_head_normalize(ctx, t2).term,
      ) {
      | (Prod(t1s), Prod(t2s)) =>
        ok(
          Message.WHNormalizedTo({
            unnormalized: utyp,
            whnormalized: Typ.product_extension(t1s, t2s) |> Typ.fresh,
          }),
        )
      | (Prod(_), _) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t2]),
          ),
        )
      | (_, Prod(_)) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1]),
          ),
        )
      | _ =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1, t2]),
          ),
        )
      }
    | (ProductExpected, _) =>
      switch (Typ.weak_head_normalize(ctx, utyp)) {
      | {term: Prod(_), _} as ty_prod => ok(Message.Type(ty_prod))
      | ty_n => err(TypWantProduct(ty_n))
      }
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(utyp))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (VariantExpected(Unique, sum_ty), Var(name))
    | (ConstructorExpected(Unique, sum_ty), Var(name)) =>
      ok(Message.Variant(TyVar.written(name), sum_ty))
    | (VariantExpected(Duplicate, _), Var(name))
    | (ConstructorExpected(Duplicate, _), Var(name)) =>
      err(TypDuplicateConstructor(TyVar.written(name)))
    | (TypeExpected, Var(name)) =>
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false => err(TypFreeTypeVariable(TyVar.written(name)))
        | true => ok(Message.Type(Var(name) |> Typ.temp))
        }
      | true =>
        ok(Message.TypeAlias(name, Typ.weak_head_normalize(ctx, utyp)))
      }
    | (TypeExpected, Label(_))
    | (LabelExpected(Unique, _), Label(_)) => ok(Message.Type(utyp))
    | (LabelExpected(Duplicate, dupes), Label(name)) =>
      List.exists(~f=l => String.equal(name, l), dupes)
        ? err(DuplicateLabel(name, utyp)) : err(TypWantLabel)
    | (LabelProjectionExpected(Some(labels)), Label(name)) =>
      List.mem(labels, name, ~equal=String.equal)
        ? ok(Message.Type(utyp)) : err(InvalidLabel(name, labels))
    | (LabelProjectionExpected(None), Label(_)) =>
      ok(Message.Type(Unknown(Internal) |> Typ.temp))
    | (ConstructorExpected(_), Label(_))
    | (VariantExpected(_), Label(_)) =>
      err(TypWantConstructorFoundType(utyp))
    | (LabelExpected(_), _)
    | (LabelProjectionExpected(_), _) => err(TypWantLabel)
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) => err(TypWantConstructorFoundType(utyp))
    | (_, Parens(t)) => status_for_node(~expects, t)
    | (TypeExpected, _) => ok(Message.Type(utyp))
    };
  };
  let add = (~expects=expects, ~utyp=utyp, ~warnings=[], m) => {
    let st = status_for_node(~expects, utyp);
    let cls: Cls.t =
      switch (expects, Typ.cls_of_term(utyp.term)) {
      | (
          TypExpectation.VariantExpected(_) |
          TypExpectation.ConstructorExpected(_),
          Var,
        ) =>
        Cls.Typ(Constructor)
      | (_, cls) => Cls.Typ(cls)
      };
    let info: Info.typ = {
      cls,
      ctx,
      ancestors,
      marks: fst(st),
      message: Option.map(~f=x => Message.TypOk(x), snd(st)),
      expects,
      warnings,
      user_term: utyp,
    };
    (info, add_info(ids, InfoTyp(info), m));
  };
  let ancestors_inclusive = [Typ.rep_id(utyp)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (~ctx=ctx, ~expects=TypExpectation.TypeExpected, t: Typ.t, m: Map.t) =>
    resolved_utyp_to_info_map(
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~expects,
      t,
      m,
    );
  switch (term) {
  | Unknown(Hole(MultiHole(tms))) =>
    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(m);
  | Unknown(_)
  | DrvQuoteTy(_) => add(m)
  | Atom(_) => add(m)
  | Var(_) =>
    /* Names are resolved in this function's status rules */
    add(m)
  | List(t)
  | Parens(t)
  | Projector(_, t) => add(go(t, m) |> snd)
  | Arrow(t1, t2) =>
    let m = go(t1, m) |> snd;
    let m = go(t2, m) |> snd;
    add(m);
  | Prod(ts) =>
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(Typ.match_tup_label, ts);
    let m =
      List.is_empty(duplicate_labels)
        ? map_m(go, ts, m) |> snd
        : map_m(
            (t: Typ.t) =>
              go(
                ~expects=
                  switch (t.term) {
                  | Label(_)
                  | TupLabel(_, _) =>
                    LabelExpected(Duplicate, duplicate_labels)
                  | _ => TypeExpected
                  },
                t,
              ),
            ts,
            m,
          )
          |> snd;
    add(m);
  | ProdProjection(t, label) =>
    let labels =
      switch (Typ.weak_head_normalize(ctx, t).term) {
      | Prod(ts) =>
        Some(
          List.filter_map(
            ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
            ts,
          ),
        )
      | _ => None
      };
    let m = go(~expects=LabelProjectionExpected(labels), label, m) |> snd;
    let m = go(~expects=ProductExpected, t, m) |> snd;
    add(~expects=TypeExpected, m);
  | ProdExtension(t1, t2) =>
    let m = go(~expects=ProductExpected, t1, m) |> snd;
    let m = go(~expects=ProductExpected, t2, m) |> snd;
    add(m);
  | ExplicitNonlabel =>
    let ancestors = List.tl_exn(ancestors_inclusive); // Recover original ancestors

    let info: Info.typ = {
      cls: Typ(ExplicitNonlabel),
      ctx,
      ancestors,
      marks: [Mark.BadToken("_")],
      message: None,
      expects,
      user_term: utyp,
      warnings: [],
    };
    (info, add_info(ids, InfoTyp(info), m));
  | TupLabel({term: ExplicitNonlabel, _} as label, t) =>
    let (_, m) = go(t, m);

    let label_info: Info.typ = {
      cls: Typ(ExplicitNonlabel),
      ctx,
      ancestors: ancestors_inclusive,
      marks: [],
      message: Some(Message.TypOk(Message.EmptyLabel)),
      expects,
      user_term: utyp,
      warnings: [],
    };

    let m = add_info(label.annotation.ids, InfoTyp(label_info), m);
    add(~expects=TypeExpected, ~utyp=t, m);
  | TupLabel(label, t) =>
    let expects_label =
      switch (expects) {
      | LabelExpected(_) => expects
      | _ => LabelExpected(Unique, [])
      };
    let m = go(~expects=expects_label, label, m) |> snd;
    let m = go(t, m) |> snd;
    add(~expects=TypeExpected, m);
  | Label(_) => add(m)
  | Sum(variants) =>
    let (m, _) =
      List.fold_left(
        ~f=
          variant_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~ty_sum=utyp,
          ),
        ~init=(m, []),
        variants,
      );
    add(m);
  | Poly({term: Var(name), _} as utpat, tbody) =>
    /* The binder's own info shows it as written. */
    let m =
      utpat_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.rename(TyVar.of_written(TyVar.written(name)), utpat),
        m,
      )
      |> snd;
    let body_ctx = Typ.bind_named(ctx, ~name, utpat, Abstract);
    let m =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      )
      |> snd;
    add(m);
  | Poly(utpat, tbody) =>
    let m =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      )
      |> snd;
    let m =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m) |> snd;
    add(m);
  | Rec({term: Var(name), _} as utpat, tbody) =>
    let m =
      utpat_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.rename(TyVar.of_written(TyVar.written(name)), utpat),
        m,
      )
      |> snd;
    let body_ctx = Typ.bind_named(ctx, ~name, utpat, Singleton(utyp));
    let m =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      )
      |> snd;
    add(~warnings=Warning.rec_type(utpat, utyp), m);
  | Rec(utpat, tbody) =>
    let m =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      )
      |> snd;
    let m =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m) |> snd;
    add(m);
  | Sig(items) =>
    let m =
      List.fold_left(
        ~f=
          (m, item: Sig.t) => {
            let (_, _, m) =
              any_to_info_map(
                ~ctx,
                ~ancestors=ancestors_inclusive,
                Sig(item),
                m,
              );
            m;
          },
        ~init=m,
        items,
      );
    add(m);
  };
}
and utpat_to_info_map =
    (~ctx, ~ancestors, ~warnings=[], utpat: TPat.t, m: Map.t)
    : (Info.tpat, Map.t) => {
  let ids = IdTagged.ids(utpat);
  let term = IdTagged.term_of(utpat);
  let status_for_node =
      (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    | EmptyHole => ([], Some(Message.Empty))
    | Var(name) when Ctx.is_base_typ(name) => (
        [TPatShadowsType(TyVar.written(name), BaseTyp)],
        None,
      )
    | Var(name) => ([], Some(Message.Var(TyVar.written(name))))
    | Invalid(_) => ([TPatNotAVar(NotCapitalized)], None)
    | MultiHole(_) => ([TPatNotAVar(Other)], None)
    };
  let add = m => {
    let st = status_for_node(utpat);
    let info: Info.tpat = {
      cls: Cls.TPat(TPat.cls_of_term(utpat.term)),
      ancestors,
      marks: fst(st),
      message: Option.map(~f=x => Message.TPatOk(x), snd(st)),
      warnings,
      ctx,
      user_term: utpat,
    };
    (info, add_info(ids, InfoTPat(info), m));
  };
  let ancestors_inclusive = [TPat.rep_id(utpat)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  switch (term) {
  | MultiHole(tms) =>
    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(m);
  | Invalid(_)
  | EmptyHole
  | Var(_) => add(m)
  };
}
and variant_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~ty_sum,
      (m, ctrs),
      uty: ConstructorMap.variant(Typ.t),
    ) => {
  open TypExpectation;
  let go = expects => resolved_utyp_to_info_map(~ctx, ~ancestors, ~expects);
  switch (uty) {
  | BadEntry(uty) =>
    let m = go(VariantExpected(Unique, ty_sum), uty, m) |> snd;
    (m, ctrs);
  | Variant(ctr, ann, param) =>
    let m =
      go(
        ConstructorExpected(
          List.mem(ctrs, ctr, ~equal=String.equal) ? Duplicate : Unique,
          ty_sum,
        ),
        {
          term: Var(TyVar.of_written(ctr)),
          annotation: IdTagged.IdTag.mk_internal(ann.ids),
        },
        m,
      )
      |> snd;
    let m =
      switch (param) {
      | Some(param_ty) => go(TypeExpected, param_ty, m) |> snd
      | None => m
      };
    (m, [ctr, ...ctrs]);
  };
}
and rul_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      r: Rul.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) =>
  /* NOTE: This function is only used for rules that are not properly positioned in cases.
     Properly positioned rules would already have been removed in maketerm and became part
     of case expressions, so we don't need to worry about them here. */
  switch (r.term) {
  | Rules(scrut, rules) =>
    /* Treat rules not properly positioned in cases as multiholes.
     * Properly positioned rules would already have been removed
     * in maketerm and became part of case expressions */
    let tms =
      rules
      |> List.map(~f=((p, e)) => [Grammar.Pat(p), Grammar.Exp(e)])
      |> List.concat;
    any_to_info_map(
      ~ctx,
      ~ancestors,
      ~probe_ids,
      Exp({
        term: MultiHole([Exp(scrut), ...tms]),
        annotation: r.annotation,
      }),
      m,
    );
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Rul(r), m);
  | Invalid(_) => (CoCtx.empty, Rul(r), m)
  }
and prul_to_info_map =
    (~ctx, ~ancestors, r: PRul.t, m: Map.t): (CoCtx.t, Any.t, Map.t) =>
  /* Fallback handler for proof-rule tiles not absorbed into an induction;
     treat the contents as a multihole for purposes of info collection. */
  switch (r.term) {
  | ProofRules(scrut, cases) =>
    let tms =
      cases
      |> List.map(~f=((p, body)) =>
           [Grammar.Pat(p), Grammar.Proof(body)]
         )
      |> List.concat;
    any_to_info_map(
      ~ctx,
      ~ancestors,
      Exp({
        term: MultiHole([Exp(scrut), ...tms]),
        annotation: r.annotation,
      }),
      m,
    );
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, m, tms);
    (CoCtx.union(co_ctxs), PRul(r), m);
  | Invalid(_) => (CoCtx.empty, PRul(r), m)
  }
and mod_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m_term: Mod.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* NOTE: This function is only used for module parts that are not properly positioned in modules.
     Properly positioned module parts are handled in the module cases of exp_to_info_map. */
  let ids = IdTagged.ids(m_term);
  let cls = Cls.Mod(Mod.cls_of_term(m_term.term));
  let add_mod_info = m =>
    add_info(
      ids,
      InfoMod({
        id: IdTagged.rep_id(m_term),
        user_term: m_term,
        cls,
        sort: Mod,
        ctx,
        ancestors,
      }),
      m,
    );
  switch (m_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Mod(m_term), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Mod(m_term), add_mod_info(m));
  | ModLet(p, e) =>
    let (co_ctx_e, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    let (_, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Pat(p), m);
    (co_ctx_e, Mod(m_term), add_mod_info(m));
  | ModType(tp, t) =>
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, TPat(tp), m);
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, Typ(t), m);
    (CoCtx.empty, Mod(m_term), add_mod_info(m));
  | ModExp(e) =>
    let (co_ctx, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  | ModuleMod(mp, e) =>
    let (_, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, MPat(mp), m);
    let (co_ctx, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  };
}
and sig_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      s_term: Sig.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* NOTE: This function is only used for signature items that are not properly positioned in signatures.
     Properly positioned signature items are handled in the signature cases of typ_to_info_map. */
  let ids = IdTagged.ids(s_term);
  let cls = Cls.Sig(Sig.cls_of_term(s_term.term));
  let add_sig_info = m =>
    add_info(
      ids,
      InfoSig({
        id: IdTagged.rep_id(s_term),
        user_term: s_term,
        cls,
        sort: Sig,
        ctx,
        ancestors,
      }),
      m,
    );
  switch (s_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Sig(s_term), add_sig_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Sig(s_term), add_sig_info(m));
  | SigLet(p) =>
    let hole_co_ctx =
      CoCtx.singleton(
        "$hole",
        IdTagged.rep_id(s_term),
        Unknown(Internal) |> Typ.temp,
      );
    let (_, _, m) =
      upat_to_info_map(
        ~is_synswitch=false,
        ~co_ctx=hole_co_ctx,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  | SigType(tp, t) =>
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, TPat(tp), m);
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, Typ(t), m);
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  };
}
and mpat_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      mp_term: MPat.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  let ids = IdTagged.ids(mp_term);
  let cls = Cls.MPat(MPat.cls_of_term(mp_term.term));
  let add_mpat_info = m =>
    add_info(
      ids,
      InfoMPat({
        id: IdTagged.rep_id(mp_term),
        user_term: mp_term,
        cls,
        sort: MPat,
        ctx,
        ancestors,
      }),
      m,
    );
  switch (mp_term.term) {
  | Invalid(_)
  | EmptyHole
  | Var(_) => (CoCtx.empty, MPat(mp_term), add_mpat_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), MPat(mp_term), add_mpat_info(m));
  | Asc(inner, typ) =>
    let (_, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, MPat(inner), m);
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, Typ(typ), m);
    (CoCtx.empty, MPat(mp_term), add_mpat_info(m));
  };
}
/* Only the statics of the expressions inside a proof, such as type errors and
   inexhaustive patterns. Whether a step's rule applies is not checked here. */
and proof_to_info_map =
    (~ctx, ~ancestors, ~goal: option(Exp.t)=?, p_term: Proof.t, m: Map.t)
    : (Proof.t, Map.t) => {
  let ancestors_inclusive = [IdTagged.rep_id(p_term), ...ancestors];
  /* Record this node's info, and rebuild it around its elaborated parts.
     The ids and annotation are kept, so the proof map (keyed by id) and
     the checker stay in sync. */
  let add = (~marks=[], term: Proof.term, m: Map.t): (Proof.t, Map.t) => {
    let info =
      Info.InfoProof({
        id: IdTagged.rep_id(p_term),
        user_term: p_term,
        cls: Cls.Proof(Proof.cls_of_term(p_term.term)),
        sort: Proof,
        ctx,
        ancestors,
        marks,
      });
    (
      {
        ...p_term,
        term,
      },
      add_info(IdTagged.ids(p_term), info, m),
    );
  };
  /* `goal` is what the proof proves, where the statics can tell: a
     theorem's statement past its outer binders, a `have`'s statement,
     and the parts of these that `forall` and `assume` peel. Only the
     types of its binders are read from it (see `Forall`). */
  let go = (~ctx=ctx, ~goal=?, p: Proof.t, m: Map.t): (Proof.t, Map.t) =>
    proof_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~goal?, p, m);
  /* Every expression in a proof is inside a theorem, where the
     non-computable forms (`forall`, function `==`) are legal. */
  let go_exp = (~ctx=ctx, ~ana=?, ~is_in_filter=?, e: Exp.t, m: Map.t) =>
    uexp_to_info_map(
      ~ctx,
      ~ana?,
      ~is_in_filter?,
      ~in_theorem=true,
      ~ancestors=ancestors_inclusive,
      e,
      m,
    );
  let go_pat =
      (~co_ctx=CoCtx.empty, ~ana=?, ~in_forall_step=?, p: Pat.t, m: Map.t) =>
    upat_to_info_map(
      ~is_synswitch=false,
      ~ctx,
      ~co_ctx,
      ~ana?,
      ~in_forall_step?,
      ~ancestors=ancestors_inclusive,
      p,
      m,
    );
  /* A proof's binders (case patterns, `forall x =>`) name
     parts of the goal, which steps reach through the goal (`at $e do`)
     as often as by name, so they count as used. Fact names
     (`assume h = P`, `alias`) bind in the theorem namespace, not the variable one, so no
     unused-variable warning applies to them either. */
  let go_binder = (~ana=?, ~in_forall_step=?, p: Pat.t, m: Map.t) =>
    go_pat(
      ~co_ctx=CoCtx.of_bindings(Pat.bindings(p)),
      ~ana?,
      ~in_forall_step?,
      p,
      m,
    );
  let go_prop = (e: Exp.t, m: Map.t): (Exp.t, Map.t) => {
    let (_, e, m) = go_exp(~ana=Atom(Bool) |> Typ.temp, e, m);
    (e, m);
  };
  /* The fact name a pattern gives (`assume h = P`, `have h = P`), read
     through `Pat.bound_vars` as the checker reads it, so a name wrapped in
     `Parens`/`Asc` still resolves. The pattern is walked with
     `go_binder` for its info, but its ctx is discarded: like a theorem's
     name, a fact's name binds in the theorem namespace, not the variable
     one. */
  let fact_name = (x: Pat.t): option(Var.t) =>
    switch (Pat.bound_vars(x)) {
    | [h] => Some(h)
    | _ => None
    };
  let with_fact = (~ctx=ctx, name: Var.t, ~id: Id.t, prop: Exp.t): Ctx.t =>
    Ctx.extend_theorem(
      ctx,
      {
        name,
        id,
        prop: Some(prop),
      },
    );
  /* `ctx` with `name` bound to a placeholder variable, for walking a name
     that isn't a program variable without marking it `Free`. */
  let with_placeholder = (~ctx=ctx, name: Var.t): Ctx.t =>
    Ctx.extend(
      ctx,
      VarEntry({
        name,
        id: Id.invalid,
        typ: Unknown(Internal) |> Typ.temp,
        custom_statics: None,
      }),
    );
  let rec unwrap_head = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | Parens(inner)
    | Projector(_, inner) => unwrap_head(inner)
    | _ => e
    };
  /* A slot that cites a fact, when it holds a bare name `h`. The name
     belongs to the theorem namespace, so it is walked as a placeholder if
     a fact has it, and is marked `FreeHypothesis` if not. Returns the
     cited fact. None when the slot isn't a bare name. */
  let go_fact_name =
      (e: Exp.t, m: Map.t)
      : option((option(Ctx.theorem_entry), Exp.t, Map.t)) => {
    let head = unwrap_head(e);
    switch (head.term) {
    | Var(name) =>
      let fact = Ctx.lookup_theorem(ctx, name);
      let (_, e, m) =
        switch (fact) {
        | Some(_) => go_exp(~ctx=with_placeholder(name), e, m)
        | None => go_exp(e, m)
        };
      let m =
        switch (fact, Id.Map.find(m, IdTagged.rep_id(head))) {
        | (None, Some(InfoExp(info))) =>
          let marks =
            List.map(
              ~f=
                fun
                | Mark.Free(_) => Mark.FreeHypothesis(name)
                | mark => mark,
              info.marks,
            );
          add_info(
            [IdTagged.rep_id(head)],
            InfoExp({
              ...info,
              marks,
            }),
            m,
          );
        | _ => m
        };
      Some((fact, e, m));
    | _ => None
    };
  };
  /* `with <var> = <exp>`, where `<var>` names a binder of the proposition
     `prop` being cited, not a program variable, so it is walked as a
     placeholder; the checker reports an unknown binder
     (`ProofMark.UnknownInstantiationVar`). `<exp>` analyzes against the
     binder's type when `prop` ascribes one, and otherwise synthesizes: a
     missing ascription is not an error here, since the checker decides
     whether the citation makes sense. */
  let go_binder_instantiation =
      (~prop: option(Exp.t), instantiation: option((Exp.t, Exp.t)), m) => {
    /* The ascribed type of the binder `x` among `prop`'s outer `forall`
       binders. */
    let rec binder_typ_in_pat = (x: Var.t, pat: Pat.t): option(Typ.t) =>
      switch (pat.term) {
      | Parens(p1) => binder_typ_in_pat(x, p1)
      | Asc(p1, ty) =>
        switch (p1.term) {
        | Var(y) when String.equal(y, x) => Some(ty)
        | Parens(_) => binder_typ_in_pat(x, p1)
        | _ => None
        }
      | _ => None
      };
    let rec binder_typ_in_prop = (x: Var.t, prop: Exp.t): option(Typ.t) =>
      switch (prop.term) {
      | Parens(e1) => binder_typ_in_prop(x, e1)
      | Forall(pat, body) =>
        switch (binder_typ_in_pat(x, pat)) {
        | Some(_) as found => found
        | None => binder_typ_in_prop(x, body)
        }
      | _ => None
      };
    switch (instantiation) {
    | None => (None, m)
    | Some((var, inst)) =>
      let binder =
        switch (unwrap_head(var).term) {
        | Var(name) => Some(name)
        | _ => None
        };
      let (_, var, m) =
        switch (binder) {
        | Some(name) => go_exp(~ctx=with_placeholder(name), var, m)
        | None => go_exp(var, m)
        };
      let ana =
        switch (binder, prop) {
        | (Some(x), Some(prop)) => binder_typ_in_prop(x, prop)
        | _ => None
        };
      let (_, inst, m) = go_exp(~ana?, inst, m);
      (Some((var, inst)), m);
    };
  };
  /* `cases` or `induction`. Synthesize the scrutinee's type, analyze each
     pattern against it, then check each case body with the pattern's
     bindings in scope. Coverage flags inexhaustive and redundant cases;
     whether each body is a complete proof is the checker's job.
     `case_eq_name` is the name of a `cases` split's case equation, and
     `None` for `induction`. */
  let go_split = (~case_eq_name: option(Var.t), scrut, cases, m) => {
    let (scrut_info, scrut, m) = go_exp(scrut, m);
    let (ps, bodies) = List.unzip(cases);
    let (pats, m) =
      map_m(
        (p, m) => {
          let (info, p, m) =
            go_binder(~ana=refined_by_ana(scrut_info), p, m);
          ((info, p), m);
        },
        ps,
        m,
      );
    /* Each case body sees the facts `ProofCheck.check_split` installs,
       so a name shadows as it does there. A `cases` case gets the case
       equation `scrut == pat`, absent when the pattern rebinds a variable
       of the scrutinee or has a wildcard. An `induction` case loses the
       facts that mention the scrutinee and gets an `ih_<var>` per
       recursive position: the goal at the induction with that position
       in place of the scrutinee. A pattern with a wildcard gets none. The
       statics don't track the goal, so an inductive hypothesis's
       statement is left unknown. */
    let body_ctx = ((info: Info.pat, pat: Pat.t)) => {
      let id = IdTagged.rep_id(pat);
      switch (case_eq_name) {
      | Some(name) =>
        Pat.has_wild(pat)
        || CoCtx.has_any(
             scrut_info.co_ctx,
             pat |> Pat.bindings |> Binding.variable_names,
           )
          ? info.ctx
          : with_fact(
              ~ctx=info.ctx,
              name,
              ~id,
              Exp.fresh(BinOp(Poly(Equals), scrut, Exp.of_pat(pat))),
            )
      | None =>
        List.fold_left(
          ~f=
            (case_ctx, h) =>
              Ctx.extend_theorem(
                case_ctx,
                {
                  name: Induction.hypothesis_name(h),
                  id,
                  prop: None,
                },
              ),
          ~init=Ctx.forget_facts(Induction.mentions(scrut), info.ctx),
          Pat.has_wild(pat)
            ? []
            : Induction.hypotheses(
                ProofStatics.of_info_map(m),
                Typ.normalize(ctx, refined_by_ana(scrut_info)),
                pat,
              ),
        )
      };
    };
    let (bodies, m) =
      map_m2(
        (ctx, body, m) => go(~ctx, body, m),
        List.map(~f=body_ctx, pats),
        bodies,
        m,
      );
    /* Unlike an expression `case`, a split must be exhaustive to be
       valid, so inexhaustiveness is an error. The scrutinee is often a
       bare `forall`-bound variable with no annotation (type `Unknown`),
       which coverage treats as vacuously covered; so the coverage type is
       refined from the case patterns (`[]` reveals `List`). A zero-case
       split proves nothing and is always inexhaustive. */
    let pat_infos = List.map(~f=fst, pats);
    let normalized_scrut_ty = Typ.normalize(ctx, refined_by_ana(scrut_info));
    let coverage_ty =
      switch (Typ.term_of(normalized_scrut_ty)) {
      | Unknown(_) =>
        pat_infos
        |> List.map(~f=(pi: Info.pat) => Typ.normalize(ctx, pi.ty))
        |> List.find(~f=t =>
             switch (Typ.term_of(t)) {
             | Unknown(_) => false
             | _ => true
             }
           )
        |> Option.value(~default=normalized_scrut_ty)
      | _ => normalized_scrut_ty
      };
    let Coverage.CheckMatrix.{exhaustiveness, redundant_rows} =
      Coverage.check(
        List.map(~f=Info.pat_constraint, pat_infos),
        coverage_ty,
      );
    /* The mark goes on the split's own form, not the scrutinee. */
    let marks =
      switch (cases, exhaustiveness) {
      | ([], Exhaustive) => [
          Mark.InexhaustiveMatch(
            refined_by_ana(scrut_info),
            [],
            Grammar.Pat(Pat.fresh(Wild)),
          ),
        ]
      | (_, Exhaustive) => []
      | (_, Inexhaustive(unseen_pattern)) => [
          Mark.InexhaustiveMatch(
            refined_by_ana(scrut_info),
            [],
            unseen_pattern,
          ),
        ]
      };
    let m =
      List.fold_left(
        ~f=
          (m, row) => {
            let p = List.nth_exn(ps, row);
            switch (Id.Map.find(m, IdTagged.rep_id(p))) {
            | Some(Info.InfoPat(info)) =>
              let info =
                prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
              add_info(IdTagged.ids(p), InfoPat(info), m);
            | _ => m
            };
          },
        ~init=m,
        redundant_rows,
      );
    (scrut, List.zip_exn(List.map(~f=snd, pats), bodies), marks, m);
  };
  switch (p_term.term) {
  | Invalid(_)
  | EmptyHole => add(p_term.term, m)
  | MultiHole(tms) =>
    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(p_term.term, m);
  | Seq(p1, p2) =>
    let (p1, m) = go(p1, m);
    let (p2, m) = go(p2, m);
    add(Seq(p1, p2), m);
  | Parens(p) =>
    let (p, m) = go(p, m);
    add(Parens(p), m);
  | AxiomStep({direction, equality, instantiation}) =>
    /* The equality slot names a fact; it can't be an arbitrary
       expression. */
    let (cited, equality_elab, m) =
      switch (go_fact_name(equality, m)) {
      | Some(walked) => walked
      | None =>
        let (info, elab, m) = go_exp(equality, m);
        let info = {
          ...info,
          marks: [
            Mark.AxiomSlotNotHypothesis(Exp(equality)),
            ...info.marks,
          ],
        };
        (
          None,
          elab,
          add_info([IdTagged.rep_id(equality)], InfoExp(info), m),
        );
      };
    let (instantiation, m) =
      go_binder_instantiation(
        ~prop=Option.bind(cited, ~f=(fact: Ctx.theorem_entry) => fact.prop),
        instantiation,
        m,
      );
    add(
      AxiomStep({
        direction,
        equality: equality_elab,
        instantiation,
      }),
      m,
    );
  | AlgebriteStep(replacement) =>
    let (_, replacement, m) = go_exp(replacement, m);
    add(AlgebriteStep(replacement), m);
  | EvalStep => add(EvalStep, m)
  | Focus({index, selector, body}) =>
    /* The selector is a pattern over the goal. It may use the wildcards
       `$e` and `$v`, which `is_in_filter` allows, as in a stepper filter.
       It may also name variables the goal binds (`x` under a `fun x ->`), which the
       ctx doesn't have, so a name the ctx lacks is walked as a
       placeholder; a selector that matches nothing is the checker's to
       report. The body is walked with those names too, since the checker
       binds the goal's binders around the target in it. A binder the
       selector doesn't name stays unknown here. */
    let names = ref([]);
    let _: Exp.t =
      Exp.map_term(
        ~f_exp=
          (continue, e) => {
            switch (e.term) {
            | Var(x) when Option.is_none(Ctx.lookup_var(ctx, x)) =>
              names := [x, ...names^]
            | _ => ()
            };
            continue(e);
          },
        selector,
      );
    let selector_ctx =
      List.fold_left(
        ~f=(ctx, name) => with_placeholder(~ctx, name),
        ~init=ctx,
        names^,
      );
    let (_, selector, m) =
      go_exp(~ctx=selector_ctx, ~is_in_filter=true, selector, m);
    /* The checker gives the body the facts `given`, `given1`, … when
       the occurrence is beside a connective (`ProofCheck.Given`). The
       statics don't track the goal, so a name of that form the body
       cites is taken as a fact here; a missing one is the checker's to
       report. */
    let rec cited_givens = (p: Proof.t): list(Var.t) => {
      let cited = (e: Exp.t) =>
        switch (unwrap_head(e).term) {
        | Var(name)
            when
              GivenName.is_one(name)
              && Option.is_none(Ctx.lookup_theorem(ctx, name)) => [
            name,
          ]
        | _ => []
        };
      let here =
        switch (p.term) {
        | AxiomStep({equality, _}) => cited(equality)
        | Revert(e, _, _)
        | Alias(_, e, _) => cited(e)
        | _ => []
        };
      here @ List.concat_map(~f=cited_givens, Proof.children(p));
    };
    let body_ctx =
      List.fold_left(
        ~f=
          (ctx, name) =>
            Ctx.extend_theorem(
              ctx,
              {
                name,
                id: IdTagged.rep_id(body),
                prop: None,
              },
            ),
        ~init=selector_ctx,
        cited_givens(body),
      );
    let (body, m) = go(~ctx=body_ctx, body, m);
    add(
      Focus({
        index,
        selector,
        body,
      }),
      m,
    );
  | Cases(scrut, cases) =>
    let (scrut, cases, marks, m) =
      go_split(~case_eq_name=Some("case_eq"), scrut, cases, m);
    add(~marks, Cases(scrut, cases), m);
  | Induction(scrut, cases) =>
    let (scrut, cases, marks, m) =
      go_split(~case_eq_name=None, scrut, cases, m);
    add(~marks, Induction(scrut, cases), m);
  | Forall(pat, body) =>
    /* The binders enter the variable namespace, at the type of the
       goal's binder when the goal is known, as the checker binds them
       (`ProofCheck.check_forall`). That binder's type was recorded when
       the statement was walked. Without it the binder is `Unknown`, and
       so are the case patterns of an `induction` on it, which then has
       no inductive hypotheses (`Induction.hypotheses` reads their types
       from here). `p !! h` names the fact `!!p` for the body, as the
       checker does. */
    let rec peel = (g: Exp.t) =>
      switch (Exp.term_of(g)) {
      | Parens(inner) => peel(inner)
      | Forall(gp, inner) => Some((gp, inner))
      | _ => None
      };
    let peeled = Option.bind(goal, ~f=peel);
    let ana =
      Option.bind(peeled, ~f=((gp, _)) =>
        Map.lookup_pat(IdTagged.rep_id(gp), m)
        |> Option.map(~f=(info: Info.pat) => info.ty)
      );
    let (pat_info, pat, m) = go_binder(~ana?, ~in_forall_step=true, pat, m);
    let body_ctx =
      switch (Pat.standard_fact(pat)) {
      | Some((p, h)) =>
        switch (fact_name(h)) {
        | Some(h) =>
          with_fact(
            ~ctx=pat_info.ctx,
            h,
            ~id=IdTagged.rep_id(pat),
            Exp.standard_fact(p),
          )
        | None => pat_info.ctx
        }
      | None => pat_info.ctx
      };
    let (body, m) =
      go(~ctx=body_ctx, ~goal=?Option.map(~f=snd, peeled), body, m);
    add(Forall(pat, body), m);
  | Assume(e, name, body) =>
    let (e_elab, m) = go_prop(e, m);
    let (_, name, m) = go_binder(name, m);
    /* The body can cite the assumption under its name; a nested `assume`
       of the same name shadows the outer one. Only the theorem namespace
       is extended: an assumption is not a value. A name that isn't a
       single variable (a hole while editing) binds nothing. */
    let body_ctx =
      switch (fact_name(name)) {
      | Some(h) => with_fact(h, ~id=IdTagged.rep_id(p_term), e)
      | None => ctx
      };
    let rec consequent = (g: Exp.t) =>
      switch (Exp.term_of(g)) {
      | Parens(inner) => consequent(inner)
      | BinOp(Bool(Implies), _, b) => Some(b)
      | _ => None
      };
    let (body, m) =
      go(~ctx=body_ctx, ~goal=?Option.bind(goal, ~f=consequent), body, m);
    add(Assume(e_elab, name, body), m);
  | Alias(x, e, body) =>
    /* `alias <name> = <fact> => <body>` names a fact already in scope,
       given by name or as a proposition (the checker matches it against
       the facts in scope). The body sees the fact under <name>, with the
       statement as written, or, for a name, that fact's statement. */
    let (_, x_elab, m) = go_binder(x, m);
    let (e_elab, aliased, m) =
      switch (go_fact_name(e, m)) {
      | Some((Some({prop: Some(prop), _}), e, m)) => (e, prop, m)
      | Some((_, e, m)) => (e, e, m)
      | None =>
        let (e, m) = go_prop(e, m);
        (e, e, m);
      };
    let body_ctx =
      switch (fact_name(x_elab)) {
      | Some(h) => with_fact(h, ~id=IdTagged.rep_id(x), aliased)
      | None => ctx
      };
    let (body, m) = go(~ctx=body_ctx, body, m);
    add(Alias(x_elab, e_elab, body), m);
  | Generalize(e, body) =>
    /* `generalize x => body` re-quantifies the in-scope variable `x`
       (the checker rejects anything else with
       `ProofMark.MalformedGeneralize`). The new quantifier rebinds `x` at
       the same type, so `x` stays in the body's ctx, but the facts about
       the old `x` don't, as in the checker. */
    let body_ctx =
      switch (ProofSyntax.exp_to_name(e)) {
      | Some(x) => Ctx.forget_facts(Exp.occurs_free_any([x]), ctx)
      | None => ctx
      };
    let (_, e, m) = go_exp(e, m);
    let (body, m) = go(~ctx=body_ctx, body, m);
    add(Generalize(e, body), m);
  | Witness(v, body) =>
    /* `v` stands for the goal's binder, so it is analysed at that
       binder's type, recorded when the statement was walked. */
    let rec peel = (g: Exp.t) =>
      switch (Exp.term_of(g)) {
      | Parens(inner) => peel(inner)
      | Exists(gp, inner) => Some((gp, inner))
      | _ => None
      };
    let peeled = Option.bind(goal, ~f=peel);
    let ana =
      Option.bind(peeled, ~f=((gp, _)) =>
        Map.lookup_pat(IdTagged.rep_id(gp), m)
        |> Option.map(~f=(info: Info.pat) => info.ty)
      );
    let (_, v, m) = go_exp(~ana?, v, m);
    let (body, m) = go(~goal=?Option.map(~f=snd, peeled), body, m);
    add(Witness(v, body), m);
  | Obtain(x, h, e, body) =>
    /* `obtain x with h = <fact> => body`: the fact is given as for
       `alias`. `x` enters the variable namespace at the type of the
       fact's binder, and `h` names the fact's body, about `x`. */
    let (e_elab, fact, m) =
      switch (go_fact_name(e, m)) {
      | Some((Some({prop: Some(prop), _}), e, m)) => (e, prop, m)
      | Some((_, e, m)) => (e, e, m)
      | None =>
        let (e, m) = go_prop(e, m);
        (e, e, m);
      };
    let rec peel = (g: Exp.t) =>
      switch (Exp.term_of(g)) {
      | Parens(inner) => peel(inner)
      | Exists(gp, inner) => Some((gp, inner))
      | _ => None
      };
    let peeled = peel(fact);
    let ana =
      Option.bind(peeled, ~f=((gp, _)) =>
        Map.lookup_pat(IdTagged.rep_id(gp), m)
        |> Option.map(~f=(info: Info.pat) => info.ty)
      );
    let (x_info, x, m) = go_binder(~ana?, x, m);
    let (_, h, m) = go_binder(h, m);
    let instance =
      switch (peeled, Pat.bound_vars(x)) {
      | (Some((gp, inner)), [x]) =>
        switch (Pat.bound_vars(gp)) {
        | [y] =>
          Substitution.in_exp(
            Environment.of_bindings([
              (x, Exp.fresh(Var(x))),
              (y, Exp.fresh(Var(x))),
            ]),
            inner,
          )
        | _ => inner
        }
      | _ => fact
      };
    let body_ctx =
      switch (fact_name(h)) {
      | Some(h) =>
        with_fact(~ctx=x_info.ctx, h, ~id=IdTagged.rep_id(p_term), instance)
      | None => x_info.ctx
      };
    let (body, m) = go(~ctx=body_ctx, ~goal?, body, m);
    add(Obtain(x, h, e_elab, body), m);
  | Revert(e, instantiation, body) =>
    /* `revert F => body` moves the in-scope fact `F`, given by name or as
       a proposition, back into the goal. The body is checked in the
       unchanged ctx: `F` stays citable and nothing new is bound. */
    let (e_elab, m) =
      switch (go_fact_name(e, m)) {
      | Some((_, e, m)) => (e, m)
      | None => go_prop(e, m)
      };
    let (instantiation, m) =
      go_binder_instantiation(~prop=Some(e), instantiation, m);
    let (body, m) = go(body, m);
    add(Revert(e_elab, instantiation, body), m);
  | Have(e, name, sub, body) =>
    /* `have <name> = <exp> proof <subproof> => <body>`. The subproof
       proves `<exp>`, so it is checked without it in scope; the body can
       cite it under its name. A name that isn't a single variable (a hole
       while editing) binds nothing, as for `assume`. */
    let (e_elab, m) = go_prop(e, m);
    let (_, name, m) = go_binder(name, m);
    let (sub, m) = go(~goal=e, sub, m);
    let body_ctx =
      switch (fact_name(name)) {
      | Some(h) => with_fact(h, ~id=IdTagged.rep_id(p_term), e)
      | None => ctx
      };
    let (body, m) = go(~ctx=body_ctx, ~goal?, body, m);
    add(Have(e_elab, name, sub, body), m);
  };
};

/* The built-in axioms every program can cite. Their statements are rules
   in `Axioms.v`, hence `prop: None`. The names are copied rather than
   read from there because `Axioms` depends on this module; keep the
   two in sync. */
let initial_theorems: list(Ctx.theorem_entry) =
  [
    "refl",
    "standard",
    "impl_def",
    "and_comm",
    "or_comm",
    "and_assoc",
    "or_assoc",
    "demorgan_and",
    "demorgan_or",
    "and_true",
    "and_false",
    "or_true",
    "or_false",
    "not_not",
    "impl_true",
    "true_impl",
    "false_impl",
    "nil_app",
    "cons_app",
    /* Closure lemmas. */
    "nonzero_mul",
    "nonzero_of_pos",
    "nonzero_of_neg",
    "pos_mul",
    "pos_add",
    "pow_pos",
    "pow_succ",
    /* Nat. */
    "nat_succ_ne_zero",
    "nat_add_sub",
    /* Standardness of partial primitives (`Axioms.standard_primitives`). */
    "div_standard",
    "sint_div_standard",
    "nat_div_standard",
    "pow_standard",
    "sint_pow_standard",
    "int_mod_standard",
    "sint_mod_standard",
    "nat_mod_standard",
    "float_mod_standard",
    "int_of_float_standard",
    "sint_of_float_standard",
  ]
  |> List.map(~f=name =>
       Ctx.{
         name,
         id: Id.mk_str(name),
         prop: None,
       }
     );

let mk =
  Core.Memo.general(
    ~cache_size_bound=1000,
    ((ana, ctx, e, probe_ids, in_theorem)) => {
      let ctx =
        List.fold_left(~f=Ctx.extend_theorem, ~init=ctx, initial_theorems);
      let (_, elab, m) =
        uexp_to_info_map(
          ~ana,
          ~ctx,
          ~ancestors=[],
          ~probe_ids,
          ~in_theorem,
          e,
          Id.Map.empty,
        );
      /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
         Ensure they all resolve to the same info entry for cursor features. */
      let m_ref = ref(m);
      let _ =
        Grammar.map_exp_annotation(
          ({ids, _}: IdTagged.IdTag.t) => {
            let info_opt =
              List.find_map(~f=id => Id.Map.find(m_ref^, id), ids);
            switch (info_opt) {
            | Some(info) => m_ref := add_missing_info(ids, info, m_ref^)
            | None => ()
            };
            ();
          },
          e,
        );
      (m_ref^, elab);
    },
  );

let mk =
    (
      ~ana=Typ.temp(Unknown(SynSwitch)),
      ~probe_ids=Id.Map.empty,
      ~in_theorem=false,
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? mk((ana, ctx, exp, probe_ids, in_theorem))
    : (Id.Map.empty, Exp.fresh(Tuple([])));
