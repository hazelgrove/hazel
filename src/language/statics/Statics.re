/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open StaticsTerms;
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
        : (CoCtx.t, Elab.Any.t, Map.t) =>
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
    let (_, elab, m) = utpat_to_info_map(~ctx, ~ancestors, tp, m);
    (CoCtx.empty, TPat(elab), m);
  | Typ(ty) =>
    let (_, elab, m) = utyp_to_info_map(~ctx, ~ancestors, ty, m);
    (CoCtx.empty, Typ(elab), m);
  /* A derivation term is the same at every stage, but for its tags */
  | Drv(drv) =>
    let m = drv_to_info_map(drv, m, ~ctx, ~ancestors, ~sort=Jdmt);
    (CoCtx.empty, Drv(DrvGrammar.map_any_t(IdTag.Internal.of_tag, drv)), m);
  | Rul(r) => rul_to_info_map(~ctx, ~ancestors, ~probe_ids, r, m)
  | Mod(m_term) =>
    let (co_ctx, elab, m) =
      mod_to_info_map(~ctx, ~ancestors, ~probe_ids, m_term, m);
    (co_ctx, Mod(elab), m);
  | Sig(s_term) =>
    let (_, elab, m) =
      sig_to_info_map(~ctx, ~ancestors, ~probe_ids, s_term, m);
    (CoCtx.empty, Sig(elab), m);
  | MPat(mp_term) =>
    let (_, elab, m) =
      mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, mp_term, m);
    (CoCtx.empty, MPat(elab), m);
  | Label(l) =>
    let (co_ctx, l_elab, m) =
      label_to_info_map(~ctx, ~ancestors, ~probe_ids, l, m);
    (co_ctx, Label(l_elab), m);
  | Any () => (CoCtx.empty, Any(), m)
  }
and multi =
    (~ctx, ~ancestors, ~probe_ids: Id.Map.t(unit)=Id.Map.empty, m, tms)
    : (list(CoCtx.t), list(Elab.Any.t), Map.t) =>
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
      switch (Option.bind(Var.of_string(x), ~f=Ctx.lookup_var(ctx))) {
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
      /* The annotation [ana] was computed from, if any; see
         Mark.ExpectationMismatch */
      ~ana_written: option(Typ.t)=?,
      ~is_in_filter=false,
      /* uexp is an argument of a DeferredAp, where it may be `_` */
      ~in_ap=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Elab.Exp.t, Map.t) => {
  let ids = Exp.info_ids(uexp);
  let term = uexp.term;
  /* An elaborated node, at the written one's ids */
  let rewrap = (term: Elab.Exp.term): Elab.Exp.t => {
    term,
    annotation: IdTag.Internal.of_tag(uexp.annotation),
  };
  let add =
      (
        ~user_term=uexp,
        ~elab_term: Elab.Exp.t,
        ~elab_syn_ty: Ty.t,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~ctx=ctx,
        ~ana=ana,
        ~ancestors=ancestors,
        ~co_ctx: CoCtx.t,
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~label_inference: option(Info.label_inference(Info.exp))=None, // TODO[Matt]: combine with message
        ~inferred_label: option(LabelName.t)=None,
        m: Map.t,
      )
      : (Info.exp, Elab.Exp.t, Map.t) => {
    let marks =
      switch (expectation_mismatch_mark(~ana_written?, ctx, ana, elab_syn_ty)) {
      | None => marks
      | Some(m) when List.is_empty(marks) => [m] // TODO: we should probably eventually add this on top of existing marks
      | Some(_) => marks
      };
    let message =
      OptUtil.get(
        () =>
          switch (ana) {
          | {term: Unknown(SynSwitch), _} => Message.Exp(Default)
          | _ =>
            Message.Exp(Common(syn_ana_ok_common(ctx, ana, elab_syn_ty)))
          },
        message,
      );
    let cls = Cls.Exp(Exp.cls_of_term(uexp.term));
    let ty = fixed_typ(ctx, ana, elab_syn_ty);
    let self_id = IdTagged.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(self_id, probe_ids),
        self_id,
        probe_targets,
      );
    let info: Info.exp = {
      cls,
      elab_syn_ty,
      marks,
      ty,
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
    };
    (info, elab_term, add_info(Exp.info_ids(user_term), InfoExp(info), m));
  };
  let ancestors_inclusive = [IdTagged.rep_id(uexp)] @ ancestors;
  // Deliberately shadowed so there's no risk of using it by mistake. Nothing
  // reads it, which is the point, so it is exempt from the unused warning.
  [@warning "-26"]
  let ancestors = ();
  let go =
      (
        ~ctx=ctx,
        ~ana=syn,
        ~ana_written=?,
        ~is_in_filter=is_in_filter,
        ~in_ap=false,
        ~ancestors=ancestors_inclusive,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Elab.Exp.t, Map.t) => {
    uexp_to_info_map(
      ~ctx,
      ~ana,
      ~ana_written?,
      ~is_in_filter,
      ~in_ap,
      ~ancestors,
      ~probe_ids,
      uexp,
      m,
    );
  };
  let map_m_go = (~in_ap=false, m, anas, es) => {
    let (pairs, m) =
      map_m2(
        (ana, e, m) =>
          go(~ana, ~in_ap, e, m) |> (((e, elab, m)) => ((e, elab), m)),
        anas,
        es,
        m,
      );
    (List.unzip(pairs), m);
  };
  let go_pat =
    upat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids);
  let go_typ = utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive);
  // This lifts an expression into a singleton labeled tuple by rewriting the syntax in the Statics Map.
  let autolabel_singleton_tuple = (uexp: Exp.t, inner_ty, l, m) => {
    let (term, rewrap) = Exp.unwrap(uexp);
    let original_expression = Exp.fresh(term);
    let (inner_info, _, m) =
      uexp_to_info_map(
        ~ctx,
        ~ana=inner_ty,
        ~is_in_filter,
        ~ancestors=ancestors_inclusive,
        original_expression,
        m,
      );
    /* SynSwitch pre-pass on uexp misses expectation errors; inner_ty analysis
       is on a fresh copy — mirror it onto source ids for cursor/tests. */
    let inner_for_source = {
      ...inner_info,
      user_term: uexp,
    };

    let elaborated_exp =
      rewrap(Tuple([TupleEntry.labeled(l, original_expression)]));

    let (info, elab, m) =
      uexp_to_info_map(
        ~ctx,
        ~ana,
        ~ancestors=ancestors_inclusive,
        elaborated_exp,
        m,
      );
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

    let m = add_info(IdTagged.ids(elaborated_exp), InfoExp(info), m);
    let m = add_info(Exp.info_ids(uexp), InfoExp(inner_for_source), m);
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
      CoCtx.hole,
      IdTagged.rep_id(uexp),
      Unknown(Internal) |> Ty.temp,
    );

  // This is the case where we aren't a singleton labeled tuple
  let default_case = () => {
    switch (term) {
    /* Only evaluation makes these: a written term has none */
    | Closure(env, _) => Nothing.unreachable_code(env)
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
      let rec nest_seqs = (exps: list(Elab.Exp.t)): Elab.Exp.t =>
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
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[IsMulti],
        ~co_ctx=CoCtx.union(exp_co_ctxs),
        ~probe_targets=SubexpProbeTargets.union_all(exp_probe_targets),
        m,
      );
    | Asc(e, t2) =>
      let (t, t_elab, m) =
        go_typ(t2, ~expects=TypExpectation.TypeExpected, m);
      let t_ty = Elab.Typ.compute(ctx, t_elab);
      let (e, e_elab, m) =
        go(~ana=t_ty, ~ana_written=t.user_term, ~ctx=t.ctx, e, m);
      let typ_refs =
        ModuleHelpers.collect_module_refs_in_typ(
          ctx,
          IdTagged.rep_id(t2),
          t2,
        );
      add(
        ~elab_term=Asc(e_elab, Ty.normalize(ctx, t_ty)) |> rewrap,
        ~elab_syn_ty=t_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e.co_ctx, typ_refs]),
        ~probe_targets=e.probe_targets,
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_term=Invalid(token) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[BadToken(token)],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | Deferral =>
      let (marks: list(Mark.t), message: option(Message.t)) =
        in_ap
          ? ([], Some(Exp(AnaDeferralConsistent(ana))))
          : ([IsDeferral], None);
      add(
        ~elab_term=Deferral |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks,
        ~message?,
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Undefined =>
      add(
        ~elab_term=Undefined |> rewrap,
        ~elab_syn_ty=Unknown(Hole(EmptyHole)) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | DrvQuote(term, sort) =>
      let m =
        drv_to_info_map(term, m, ~ctx, ~ancestors=ancestors_inclusive, ~sort);
      add(
        ~elab_term=
          DrvQuote(DrvGrammar.map_any_t(IdTag.Internal.of_tag, term), sort)
          |> rewrap,
        ~elab_syn_ty=DrvQuoteTy(sort) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Atom(c) =>
      // Replace literal if necessary due to `use` or ana
      let c =
        Operators.replace_literal(
          Atom.of_syntax(c),
          Ty.is_ana_atom(ana),
          ctx.use_mode,
        );
      switch (c) {
      | Ok(c) =>
        let ty = Atom(Atom.cls_of_t(c)) |> Ty.temp;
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
          ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
          ~marks=[BadToken(str)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | LivelitName(name) =>
      let (syn_lit, marks_lit) =
        switch (Ctx.lookup_livelit(ctx, name)) {
        | None => (SynTy.unknown_internal(), [Mark.FreeLivelit(name)])
        | Some(livelit) => (livelit.expansion_t, [])
        };
      add(
        ~elab_term=LivelitName(name) |> rewrap,
        ~elab_syn_ty=syn_lit,
        ~marks=marks_lit,
        ~co_ctx=
          switch (Var.of_string(LivelitName.to_string(name))) {
          | Some(x) => CoCtx.singleton(x, IdTagged.rep_id(uexp), ana)
          | None => CoCtx.empty
          },
        m,
      );
    | ListLit(es) =>
      let ids = List.map(~f=Exp.rep_id, es);
      let inner_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let anas = List.init(List.length(es), ~f=_ => inner_ana_ty);
      let ((es, es_elabs), m) = map_m_go(m, anas, es);
      /* Use elements' synthesized types consistently for both the meet and
         the per-element ascription decision. Using `e.ty` (ana-coerced)
         would disagree with the syn-based meet and cause spurious Asc
         wrappings on elements that already syn to the meet type. */
      let syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let meet_ty =
        Ty.meet_all(~empty=Unknown(Internal) |> Ty.temp, ctx, syn_tys);
      let ds =
        List.map2_exn(es_elabs, syn_tys, ~f=(d, t) =>
          fresh_ascription(ctx, d, t, meet_ty)
        );
      switch (meet_ty) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Ty.temp);
        add(
          ~elab_term=ListLit(ds) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Ty.add_source(ids, syn_tys))] : [],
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
          ~elab_syn_ty=List(ty) |> Ty.temp,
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
      let tail_ana_ty = Ty.match_synswitch(ana, List(hd.ty) |> Ty.temp);
      let (tl, tl_elab, m) = go(~ana=tail_ana_ty, tl, m);
      /* `hd` was analyzed against `head_ana_ty` (the element-level ana),
         so `hd.ty` already incorporates ana info at the element level.
         Using it directly as the element type means fresh re-synthesis of
         the elab_term (which will ana-wrap hd via fresh_ascription below)
         agrees with the recorded type. normalize_ctr_type, not full
         normalize: a compact builtin alias (Var("HTML")) must stay compact
         here — full normalization expanded the whole recursive sum PER CONS
         CELL and embedded it in the ascriptions, making every list of
         HTML/Attr elements quadratically expensive downstream (the
         large-sum-types contract: consumers weak_head_normalize on
         demand). */
      let inner_elab_syn_ty = Ty.all_ids_temp(hd.ty);
      let elab_term =
        Cons(
          hd_elab
          |> fresh_ascription(
               ctx,
               _,
               hd.elab_syn_ty,
               Some(inner_elab_syn_ty),
             ),
          tl_elab
          |> fresh_ascription(
               ctx,
               _,
               tl.elab_syn_ty,
               Some(List(inner_elab_syn_ty) |> Ty.temp),
             ),
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=List(inner_elab_syn_ty) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([hd.co_ctx, tl.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        m,
      );
    | ListConcat(e1, e2) =>
      let inner_ana_ty = List(MatchedTyp.list_tolerant(ctx, ana)) |> Ty.temp;
      let ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (e1, e1_elab, m) = go(~ana=inner_ana_ty, e1, m);
      let (e2, e2_elab, m) = go(~ana=inner_ana_ty, e2, m);
      /* Project each argument's synthesized type to its list element type.
         `list_tolerant` returns `?` when the arg's syn isn't a list, which
         is the correct behaviour for e.g. `A @ A` (where each `A` syns to
         a non-list constructor type but the result should still be `[?]`). */
      let elem_ty1 = MatchedTyp.list_tolerant(ctx, e1.elab_syn_ty);
      let elem_ty2 = MatchedTyp.list_tolerant(ctx, e2.elab_syn_ty);
      switch (
        Ty.meet_all(
          ~empty=Unknown(Internal) |> Ty.temp,
          ctx,
          [elem_ty1, elem_ty2],
        )
      ) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Ty.temp);
        add(
          ~elab_term=ListConcat(e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [
                NoMeet(
                  List,
                  Ty.add_source(ids, [e1.elab_syn_ty, e2.elab_syn_ty]),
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
          ~elab_syn_ty=List(elem_ty) |> Ty.temp,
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
    | Var(name)
        when
          is_in_filter
          && List.mem(
               ["$e", "$v"],
               Var.to_string(name),
               ~equal=String.equal,
             ) =>
      /* Inside a filter, the meta-variables `$e` and `$v` stand for any
         expression/value, so we synthesize to `?` without consulting the ctx. */
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | Var(name) =>
      let co_ctx = CoCtx.singleton(name, IdTagged.rep_id(uexp), ana);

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
    | DynamicErrorHole(_, err) => Nothing.unreachable_code(err)
    | Parens(e) =>
      let (e, e_elab, m) = go(~ana, ~ana_written?, e, m);
      add(
        ~elab_term=Parens(e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~marks=e.marks,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Projector(data, e) =>
      let (e, e_elab, m) = go(~ana, ~ana_written?, e, m);
      add(
        ~elab_term=Projector(data, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~marks=e.marks,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | UnOp(op, e) =>
      let op =
        Operators.replace_un_op(Operators.op_un_of_syntax(op), ctx.use_mode); // Replace op if necessary due to `use`
      /* Re-kind numeric negation by the analyzed class, else by the
         operand's own class (peeked with a discarded pass) — mirrors
         replace_literal, so `-1.5` and `let x: Float = -5` type as float
         negation instead of locking the operand to Int. */
      let op =
        switch (Ty.is_ana_atom(ana)) {
        | Some(_) as ana_cls => Operators.replace_un_op_cls(op, ana_cls, None)
        | None =>
          let (peek, _, _) = go(~ana=syn, e, m);
          Operators.replace_un_op_cls(
            op,
            None,
            Ty.is_ana_atom(peek.elab_syn_ty),
          );
        };
      let op_semantics = Operators.semantics_of_un_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e, e_elab, m) = go(~ana=syn, e, m);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      | Defined(ty_in, ty_out, _) =>
        let ty_in = Atom(Atom.cls_of_kind(ty_in)) |> Ty.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Ty.temp;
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
      let op =
        Operators.replace_bin_op(
          Operators.op_bin_of_syntax(op),
          ctx.use_mode,
        ); // Replace op if necessary due to `use`
      let op_semantics = Operators.semantics_of_bin_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e1, e1_elab, m) = go(~ana=syn, e1, m);
        let (e2, e2_elab, m) = go(~ana=syn, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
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
            [Unknown(Internal) |> Ty.temp, Unknown(Internal) |> Ty.temp],
            [e1, e2],
          );
        let tys = List.map(~f=Info.exp_ty, es);
        let elab_poly =
          BinOp(op, List.nth_exn(es_elabs, 0), List.nth_exn(es_elabs, 1))
          |> rewrap;
        let co_poly = CoCtx.union(List.map(~f=Info.exp_co_ctx, es));
        let probe_targets_poly =
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, es),
          );
        switch (Ty.meet_all(~empty=Unknown(Internal) |> Ty.temp, ctx, tys)) {
        | None =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Ty.fresh,
            ~marks=[NoMeet(PolyEq, Ty.add_source(ids, tys))],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(ty) when Ty.has_fun_up_to_aliases(ctx, ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Ty.fresh,
            ~marks=[CompareFun(ty)],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(_) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Ty.fresh,
            ~marks=[],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        };
      | Defined(ty1, ty2, ty_out, _) =>
        let ty1 = Atom(Atom.cls_of_kind(ty1)) |> Ty.temp;
        let ty2 = Atom(Atom.cls_of_kind(ty2)) |> Ty.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Ty.temp;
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
        switch (Ty.weak_head_normalize(ctx, t1.ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (Ty.weak_head_normalize(ctx, t2.ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;

      switch (
        Ty.weak_head_normalize(ctx, t1.ty).term,
        Ty.weak_head_normalize(ctx, t2.ty).term,
      ) {
      | (Prod(ts1), Prod(ts2)) =>
        let ty = Ty.product_extension(ts1, ts2) |> Ty.temp;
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
          ~elab_syn_ty=Ty.unknown(Internal),
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        )
      };

    | Tuple(es) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana);
      let original_labels = List.map(~f=TupleEntry.label_name, es);
      /* Line the entries up with the analyzed type; an unlabeled entry
         matched to a labeled field records the label it is inferred to have */
      let (inferred_es, ana_tys) =
        MatchedTyp.prod(
          ctx,
          List.map(~f=e => (None: option(LabelName.t), e), es),
          ((inferred, e)) =>
            TupleEntry.get_label(e)
            |> Option.map(~f=((label, _)) => (label, (inferred, e))),
          ana,
          (name, (_, e)) => (Some(name), e),
        );
      let es = List.map(~f=snd, inferred_es);
      let new_labels =
        List.map(
          ~f=
            ((inferred, e)) =>
              switch (TupleEntry.label_name(e)) {
              | Some(_) as label => label
              | None => inferred
              },
          inferred_es,
        );
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(TupleEntry.get_label, es);
      let (entry_infos, es_elab, m) =
        List.fold2_exn(
          ana_tys,
          inferred_es,
          ~init=([], [], m),
          ~f=((infos, elabs, m), ana, (inferred_label, entry)) => {
            let (value_info, value_elab, m) =
              go(~ana=Ty.value(ana), TupleEntry.value(entry), m);
            let (value_info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_exp(
                ~inferred_label,
                value_info,
                m,
              );
            let value_ty = value_info.elab_syn_ty;
            let (entry_ty, elab, m): (Ty.entry, _, _) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    Ty.labeled_entry(name, value_ty),
                    Elab.TupleEntry.labeled(name, value_elab),
                    m,
                  )
                | None => (Unlabeled(value_ty), Unlabeled(value_elab), m)
                }
              | Labeled(eq, l, _) =>
                let (marks, label_ty) =
                  LabeledTupleStaticsHelpers.check_label(
                    ~expected_labels,
                    ~duplicate_labels,
                    l,
                  );
                let (_, l_elab, m) =
                  label_to_info_map(
                    ~ctx,
                    ~ancestors=ancestors_inclusive,
                    ~marks,
                    l,
                    m,
                  );
                let entry_ty: Ty.entry =
                  switch (label_ty) {
                  | Some(l) =>
                    Labeled(
                      IdTag.Internal.temp(),
                      {
                        term: Label.name(l),
                        annotation: IdTag.Internal.of_tag(l.annotation),
                      },
                      value_ty,
                    )
                  | None => Unlabeled(value_ty)
                  };
                /* only an explicit non-label is dropped from the value */
                let elab: Elab.TupleEntry.t(Elab.Exp.t) =
                  switch (l.term) {
                  | ExplicitNonlabel => Unlabeled(value_elab)
                  | Label(_)
                  | Invalid(_)
                  | EmptyHole
                  | MultiHole(_) =>
                    Labeled(IdTag.Internal.of_tag(eq), l_elab, value_elab)
                  };
                (entry_ty, elab, m);
              };
            (infos @ [(value_info, entry_ty)], elabs @ [elab], m);
          },
        );
      let value_infos = List.map(~f=fst, entry_infos);
      add(
        ~elab_term=Tuple(es_elab) |> rewrap,
        ~elab_syn_ty=
          Prod(
            Ty.remove_duplicate_labels(
              ~duplicate_labels,
              List.map(~f=snd, entry_infos),
            ),
          )
          |> Ty.temp,
        ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, value_infos)),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, value_infos),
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
    | LabelLit(name) =>
      add(
        ~elab_term=LabelLit(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | BuiltinFun(builtin) => Nothing.unreachable_code(builtin)
    | Dot(e1, l) =>
      let (info_e1, e1_elab, m) = go(~ana=syn, e1, m);
      /* Dot looks through one List level (column projection over a list
         of labeled tuples), so the element head must be resolved too. */
      let whnf_dot = ty => {
        let ty = Ty.weak_head_normalize(ctx, ty);
        switch (Ty.term_of(ty)) {
        | List(inner) =>
          let inner' = Ty.weak_head_normalize(ctx, inner);
          phys_equal(inner', inner)
            ? ty
            : {
              ...ty,
              term: List(inner'),
            };
        | _ => ty
        };
      };
      let labels_of = ts =>
        List.filter_map(~f=Ty.match_tup_label, ts) |> List.map(~f=fst);
      let dot_labels =
        switch (whnf_dot(info_e1.ty).term) {
        | Prod(ts)
        | List({term: Prod(ts), _}) => labels_of(ts)
        | _ => []
        };
      let (ty, m) =
        switch (info_e1.ty.term, l.term) {
        | (Unknown(_), Label(name)) =>
          // This is so that the statics will result in Unknown(Internal)
          let ty =
            Prod([Ty.labeled_entry(name, Unknown(Internal) |> Ty.temp)])
            |> Ty.temp;
          let (_, _, m) = go(~ana=ty, e1, m);
          (ty, m);
        | _ => (whnf_dot(info_e1.ty), m)
        };
      /* The field's type, or why the label names no field */
      let field = (ts): (option(Ty.t), list(Mark.t)) =>
        switch (l.term) {
        | Label(name) =>
          switch (Ty.find_entry(name, ts)) {
          | Some(typ) => (Some(typ), [])
          | None => (None, [LabelNotFound(name, labels_of(ts))])
          }
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ExplicitNonlabel => (None, [])
        };
      let unknown = Unknown(Internal) |> Ty.temp;
      let (elab_syn_ty, dot_marks, label_marks) =
        switch (ty.term) {
        | Prod(ts) =>
          let (typ, label_marks) = field(ts);
          (Option.value(typ, ~default=unknown), [], label_marks);
        | List({term: Prod(ts), _}) =>
          let (typ, label_marks) = field(ts);
          (
            typ
            |> Option.map(~f=typ => List(typ) |> Ty.fresh)
            |> Option.value(~default=unknown),
            [],
            label_marks,
          );
        | List({term: Unknown(_), _}) => (List(unknown) |> Ty.temp, [], [])
        | _ => (unknown, [Mark.DotOperatorRequiresTuple], [])
        };
      let (_, l_elab, m) =
        label_to_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~marks=label_marks,
          ~dot_labels,
          l,
          m,
        );
      add(
        ~elab_term=Dot(e1_elab, l_elab) |> rewrap,
        ~elab_syn_ty,
        ~marks=dot_marks,
        ~co_ctx=info_e1.co_ctx,
        ~probe_targets=info_e1.probe_targets,
        m,
      );
    | Test(e) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Ty.temp, e, m);
      add(
        ~elab_term=Test(e_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Ty.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | HintedTest(e, hint) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Ty.temp, e, m);
      let (hint, hint_elab, m) = go(~ana=Atom(String) |> Ty.temp, hint, m);
      add(
        ~elab_term=HintedTest(e_elab, hint_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Ty.temp,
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
        ~marks=[],
        ~co_ctx=CoCtx.union([cond.co_ctx, body.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Filter(Residue(_, act), _) => Nothing.unreachable_code(act)
    | Seq(e1, e2) =>
      let (e1, e1_elab, m) = go(~ana=syn, e1, m);
      let (e2, e2_elab, m) = go(~ana, e2, m);
      add(
        ~elab_term=Seq(e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1.probe_targets, e2.probe_targets]),
        m,
      );
    | Constructor(ctr, ()) =>
      let (syn_res, marks_res) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana);
      /* A capitalized name is parsed as a constructor, but it may be a
         VARIABLE binding (a module: `module M = … in M.x`). Constructors
         and variables used to be consulted in a fixed order — constructor
         first, variable only if no constructor of that name existed — so a
         module named like ANY constructor in scope lost to it regardless of
         which was bound later. Resolve like every other name: the most
         recent binding of that name wins, whichever kind it is. */
      let shadowing_var =
        switch (Ctx.newest_var_or_ctr(ctx, Constructor.to_string(ctr))) {
        | Some(`Var(v)) => Some(v)
        | Some(`Ctr(_))
        | None => None
        };
      switch (marks_res, shadowing_var) {
      | ([FreeConstructor(_)], _)
      | (_, Some(_)) =>
        /* If not a known constructor, try looking up as a variable.
           This supports capitalized module names like M.x where M is
           parsed as Constructor but is actually a variable binding. */
        let name = Var.of_constructor(ctr);
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({typ, _}) =>
          let co_ctx = CoCtx.singleton(name, IdTagged.rep_id(uexp), ana);
          let elab_term = Var(name) |> rewrap;
          let (info, _, m) =
            add(~elab_term, ~elab_syn_ty=typ, ~marks=[], ~co_ctx, m);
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
          add(
            ~elab_term,
            ~elab_syn_ty=syn_res,
            ~marks=marks_res,
            ~co_ctx=CoCtx.empty,
            m,
          );
        };
      | _ =>
        let ctor_ty = fixed_typ(ctx, ana, syn_res) |> Ty.normalize(ctx);
        let elab_term = Constructor(ctr, Some(Some(ctor_ty))) |> rewrap;
        /* Manually emit ExpectationMismatch based on the clean syn_res
           (not ctor_ty), since ctor_ty has already been reconciled with ana
           and would otherwise silently meet. */
        let marks_res =
          switch (expectation_mismatch_mark(ctx, ana, syn_res)) {
          | None => marks_res
          | Some(m) when List.is_empty(marks_res) => [m]
          | Some(_) => marks_res
          };
        add(
          ~elab_term,
          ~elab_syn_ty=ctor_ty,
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
          let (arg, arg_elab, m) = go(~ana=model_t, ApArg.exp(arg), m);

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
            go(~ana=Unknown(Internal) |> Ty.temp, fn, m);
          let (arg, arg_elab, m) =
            go(~ana=Unknown(Internal) |> Ty.temp, ApArg.exp(arg), m);
          add(
            ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
            ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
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
              | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Ty.temp
              | None => Arrow(syn, syn) |> Ty.temp
              }
            | None => Arrow(syn, syn) |> Ty.temp
            }
          | None => Arrow(syn, syn) |> Ty.temp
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
            ApArg.exp(arg),
          )
        | None =>
          let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.ty);
          let (arg, arg_elab, m) = go(~ana=ty_in, ApArg.exp(arg), m);
          let elab_term = Ap(dir, fn_elab, arg_elab) |> rewrap;
          let co_ap = CoCtx.union([fn.co_ctx, arg.co_ctx]);
          let probe_targets_ap =
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]);
          Id.is_nullary_ap_flag(IdTagged.ids(arg.user_term))
          && !Ty.is_consistent(ctx, ty_in, Prod([]) |> Ty.temp)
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
      let hole_binder: Ty.binder = {
        term: None,
        annotation: IdTag.Internal.fresh(),
      };
      let typfn_ana = Poly(hole_binder, syn) |> Ty.temp;
      let (fn, fn_elab, m) = go(~ana=typfn_ana, fn, m);
      let (_, utyp_elab, m) =
        utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utyp, m);
      let ty_arg = Elab.Typ.compute(ctx, utyp_elab);
      let elab_term = TypAp(fn_elab, Ty.normalize(ctx, ty_arg)) |> rewrap;
      let (binder, ty_body) = MatchedTyp.poly_pair_tolerant(ctx, fn.ty);
      switch (Option.bind(binder, ~f=(b: Ty.binder) => b.term)) {
      | Some(name) =>
        add(
          ~elab_term,
          ~elab_syn_ty=Ty.subst(ty_arg, name, ty_body),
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
            | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Ty.temp
            | None => Arrow(syn, syn) |> Ty.temp
            }
          | None => Arrow(syn, syn) |> Ty.temp
          }
        | None => Arrow(syn, syn) |> Ty.temp
        };
      let (fn, fn_elab, m) = go(~ana=fn_ana, fn, m);
      let arg_values = List.map(~f=TupleEntry.value, args);
      /* Each argument's label, elaborated */
      let (m, labels_elab) =
        List.fold_map(args, ~init=m, ~f=(m, arg) =>
          switch (arg) {
          | Labeled(eq, l, _) =>
            let (_, l_elab, m) =
              label_to_info_map(~ctx, ~ancestors=ancestors_inclusive, l, m);
            (m, Some((eq, l_elab)));
          | Unlabeled(_) => (m, None)
          }
        );
      /* The application, its arguments elaborated */
      let elab_term = (args_elabs: list(Elab.Exp.t)): Elab.Exp.t =>
        DeferredAp(
          fn_elab,
          List.map2_exn(
            labels_elab,
            args_elabs,
            ~f=(label, v): Elab.TupleEntry.t(Elab.Exp.t) =>
            switch (label) {
            | Some((eq, l)) => Labeled(IdTag.Internal.of_tag(eq), l, v)
            | None => Unlabeled(v)
            }
          ),
        )
        |> rewrap;

      switch (custom_statics) {
      | Some(kind) =>
        CustomStatics.custom_statics_deferred_ap(
          ~elab_term,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~fn_info=fn,
          kind,
          (module
           {
             let uexp_to_info_map =
                 (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
               go(
                 ~ctx,
                 ~ana?,
                 ~is_in_filter?,
                 ~in_ap=true,
                 ~ancestors?,
                 exp,
                 m,
               );
             let add = add;
           }),
          m,
          arg_values,
        )
      | None =>
        let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.ty);
        let num_args = List.length(args);
        switch (MatchedTyp.args(ctx, ty_in, num_args)) {
        | Ok(ty_ins) =>
          let ((args_infos, args_elabs), m) =
            map_m_go(~in_ap=true, m, ty_ins, arg_values);
          let arg_co_ctx =
            CoCtx.union(List.map(~f=Info.exp_co_ctx, args_infos));
          let arg_probe_targets =
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, args_infos),
            );
          let ty_in' =
            List.zip_exn(ty_ins, arg_values)
            |> List.filter(~f=((_, e)) => Exp.is_deferral(e))
            |> List.map(~f=fst)
            |> (
              fun
              | [x] => x
              | xs => Ty.prod(xs)
            );
          add(
            ~elab_term=elab_term(args_elabs),
            ~elab_syn_ty=Arrow(ty_in', ty_out) |> Ty.temp,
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
            List.init(num_args, ~f=_ => Unknown(Internal) |> Ty.temp);
          let ((arg_infos, args_elabs), m) =
            map_m_go(~in_ap=true, m, ty_ins, arg_values);
          let arg_co_ctx =
            CoCtx.union(List.map(~f=Info.exp_co_ctx, arg_infos));
          let arg_probe_targets =
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, arg_infos),
            );
          add(
            ~elab_term=elab_term(args_elabs),
            ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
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
    | Fun(p, e, (), ()) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (mode_pat, mode_body) = MatchedTyp.arrow_tolerant(ctx, ana);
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
      let syn_ty_fun = Arrow(p.ty, e.elab_syn_ty) |> Ty.temp;
      /* Irrefutable patterns exhaust any type: skip the coverage check
         and, more importantly, the deep normalize it requires. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{exhaustiveness, _} =
            Coverage.check([p_constraint], Ty.normalize(ctx, p.ty));
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch(syn_ty_fun, [], unseen_pattern),
            ]
          };
        };
      let elab_term = Fun(p_elab, e_elab, Some(syn_ty_fun), None) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_fun,
        ~marks=marks_fun,
        ~co_ctx=CoCtx.union([CoCtx.mk(ctx, p.ctx, e.co_ctx), pat_typ_refs]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | Forall(p, e) =>
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, p, m);
      let (e, e_elab, m) =
        go(~ctx=p'.ctx, ~ana=Atom(Bool) |> Ty.temp, e, m);
      /* Re-analyze the binder with the body's co_ctx so its unused warning
         sees uses in the body. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, p, m);
      add(
        ~elab_term=Forall(p_elab, e_elab) |> rewrap,
        ~elab_syn_ty=Atom(Bool) |> Ty.temp,
        ~marks=[],
        ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | TypFun(utpat, body, ()) =>
      let (name_expected_opt, item) =
        MatchedTyp.poly_pair_tolerant(ctx, ana);
      let (mode_body, ctx_body) =
        switch (TPat.tyvar_of_utpat(utpat)) {
        | Some(name) when !Ctx.is_base_typ(TypVar.to_string(name)) =>
          let mode_body = {
            switch (
              Option.bind(name_expected_opt, ~f=(b: Ty.binder) => b.term)
            ) {
            | Some(name_expected) =>
              Ty.subst(Ty.var(name), name_expected, item)
            | None => item
            };
          };
          let ctx_body =
            Ctx.extend_tvar(
              ctx,
              {
                name,
                id: IdTagged.rep_id(utpat),
                kind: Abstract,
              },
            );
          (mode_body, ctx_body);
        | Some(_)
        | None => (item, ctx)
        };
      let (_, utpat_elab, m) =
        utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m);
      let (body, body_elab, m) = go(~ctx=ctx_body, ~ana=mode_body, body, m);
      add(
        ~elab_term=TypFun(utpat_elab, body_elab, None) |> rewrap,
        ~elab_syn_ty=
          Poly(Typ.binder_of_tpat(utpat), body.elab_syn_ty) |> Ty.temp,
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
        ~marks=rewritten_info.marks,
        ~co_ctx=rewritten_info.co_ctx,
        ~probe_targets=rewritten_info.probe_targets,
        m,
      );
    | Let(p, def, body) =>
      let is_recursive = (ctx, p, def, syn: Ty.t) => {
        switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
        | (Some(num_vars), Some(num_fns))
            when num_vars != 0 && num_vars == num_fns =>
          let norm = MatchedTyp.head(ctx, syn);
          let arrow_like = t => Ty.is_arrow_like(MatchedTyp.head(ctx, t));
          switch (norm |> Ty.term_of) {
          | Prod(syns) when List.length(syns) == num_vars =>
            syns |> List.for_all(~f=entry => arrow_like(Ty.value(entry)))
          | _ when arrow_like(norm) => num_vars == 1
          | _ => false
          };
        | _ => false
        };
      };
      /* Save module items and RHS variable name before def is shadowed */
      let module_items =
        switch (Exp.strip_wrappers(def).term) {
        | Module(items) => Some(items)
        | _ => None
        };
      let def_rhs_var =
        switch (Exp.strip_wrappers(def).term) {
        | Var(v) => Some(v)
        | Constructor(v, _)
            when Option.is_some(Ctx.lookup_var(ctx, Var.of_constructor(v))) =>
          Some(Var.of_constructor(v))
        | _ => None
        };
      let (p_syn, _, _) =
        go_pat(~is_synswitch=true, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
      let (def_term, def_rewrap) = Exp.unwrap(def);
      let def =
        switch (def_term, Ty.term_of(Ty.weak_head_normalize(ctx, p_syn.ty))) {
        | (Tuple(ds), Prod(tys)) =>
          Tuple(
            LabeledTuple.rearrange(
              Ty.get_label, TupleEntry.get_label, tys, ds, (t, entry) =>
              TupleEntry.labeled(t, TupleEntry.value(entry))
            ),
          )
          |> def_rewrap
        | (_, _) => def
        };
      let (def_rec_probe, _, _) = go(~ctx=p_syn.ctx, ~ana=p_syn.ty, def, m);
      let rec_check_ty =
        switch (Ty.term_of(Ty.weak_head_normalize(ctx, p_syn.ty))) {
        | Unknown(SynSwitch) => def_rec_probe.ty
        | _ => p_syn.ty
        };
      let is_rec = is_recursive(ctx, p, def, rec_check_ty);
      let (def, def_elab, p_ana_ctx, m, ty_p_ana) =
        if (!is_rec) {
          let (def, def_elab, m) = go(~ana=p_syn.ty, def, m);
          let ty_p_ana = def.ty;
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
          let (def_base, _, _) = go(~ctx=p_syn.ctx, ~ana=p_syn.ty, def, m);
          let ty_p_ana = def_base.ty;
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
          let (def_base2, _, _) = go(~ctx=def_ctx, ~ana=p_syn.ty, def, m);
          let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
            Ty.is_syn(ty_p) && !Ty.equal(ty_fn1, ty_fn2) ? ty_fn1 : ty_p;
          };
          let ana =
            switch (
              (def_base.ty |> Ty.term_of, def_base2.ty |> Ty.term_of),
              p_syn.ty |> Ty.term_of,
            ) {
            | ((Prod(ty_fns1), Prod(ty_fns2)), Prod(ty_ps)) =>
              let tys =
                List.map2_exn(
                  List.zip_exn(ty_fns1, ty_fns2),
                  ty_ps,
                  ~f=((fn1, fn2), ty_p) =>
                  Ty.map_entry(
                    ty_p =>
                      ana_ty_fn((Ty.value(fn1), Ty.value(fn2)), ty_p),
                    ty_p,
                  )
                );
              Prod(tys) |> Ty.temp;
            | ((_, _), _) =>
              ana_ty_fn((def_base.ty, def_base2.ty), p_syn.ty)
            };
          let (def, def_elab, m) = go(~ctx=def_ctx, ~ana, def, m);
          (def, def_elab, def_ctx, m, ty_p_ana);
        };
      /* Inject module type exports into body context */
      let p_ana_ctx =
        switch (module_items) {
        | Some(items) =>
          /* A module's name, here a variable, also names its type exports */
          switch (
            ModuleHelpers.single_bound_var(p)
            |> Option.bind(~f=x => TypVar.of_string(Var.to_string(x)))
          ) {
          | Some(name) =>
            let exports_ty =
              ModuleHelpers.collect_type_exports(
                ~elaborate=elaborate_typ,
                ctx,
                items,
              )
              |> ModuleHelpers.type_exports_alias_type;
            switch (exports_ty) {
            | Some(exports_ty) =>
              Ctx.extend_alias(
                p_ana_ctx,
                name,
                IdTagged.rep_id(p),
                exports_ty,
              )
            | None => p_ana_ctx
            };
          | None => p_ana_ctx
          }
        | None =>
          /* Phase 1b: variable aliasing — propagate TVarEntry from RHS */
          switch (
            ModuleHelpers.single_bound_var(p)
            |> Option.bind(~f=x => TypVar.of_string(Var.to_string(x))),
            def_rhs_var
            |> Option.bind(~f=x => TypVar.of_string(Var.to_string(x))),
          ) {
          | (Some(name), Some(rhs)) =>
            switch (Ctx.lookup_tvar(ctx, rhs)) {
            | Some(Singleton(exports_ty)) =>
              Ctx.extend_alias(
                p_ana_ctx,
                name,
                IdTagged.rep_id(p),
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
            Coverage.check([p_constraint], Ty.normalize(ctx, p_ana.ty));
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
               CoCtx.mk(ctx, p_ana_ctx, body.co_ctx),
               pat_typ_refs,
             ]),
             Pat.bound_vars(p),
           );
      let (elab_term, m) =
        if (!requires_fixf) {
          let def_elab =
            LabeledTupleHelpers.align_exp_if_needed(ctx, p_syn.ty, def_elab)
            |> Elab.Exp.add_name(
                 Option.map(Pat.get_var(p), ~f=x => FnName.Named(x)),
               );
          (Let(p_elab, def_elab, body_elab) |> rewrap, m);
        } else {
          let def_elab =
            LabeledTupleHelpers.align_exp_if_needed(ctx, p_syn.ty, def_elab)
            |> Elab.Exp.add_name(
                 Option.map(Pat.get_var(p), ~f=x => FnName.Recursive(x)),
               );
          /* Give the fixpoint the function's surface id (which IS in
           * info_map, so it gets a cache entry), and give the inner Fun a
           * derived id (which isn't in info_map, but that's fine — the
           * FixF's cache entry subsumes it). This makes the function->closure
           * evaluation itself a reusable computation: on a second run with
           * an unrelated edit, reuse_check at the FixF id short-circuits
           * before the FixF unwrap, so no fresh substitution ids are
           * introduced into the cached closure value. */
          let fun_id = IdTagged.rep_id(def_elab);
          let def_elab =
            IdTagged.Internal.fresh_deterministic(fun_id, def_elab.term);
          let fixf =
            IdTagged.Internal.mk_internal(
              [fun_id],
              FixF(p_elab, def_elab, None): Elab.Exp.term,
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
            switch (Id.Map.find_opt(fun_id, m)) {
            | Some(Info.InfoExp(info)) =>
              add_info(
                [fun_id],
                Info.InfoExp({
                  ...info,
                  co_ctx: CoCtx.mk(ctx, p_ana.ctx, info.co_ctx),
                }),
                m,
              )
            | _ => m
            };
          (Let(p_elab, fixf, body_elab) |> rewrap, m);
        };
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_let,
        ~marks=marks_let,
        ~co_ctx=
          CoCtx.union([
            def.co_ctx,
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
    | Theorem({term: Var(_), _} as p, e1, e2) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Ty.temp, e1, m);
      let (p', _, _) =
        go_pat(
          ~is_synswitch=false,
          ~co_ctx=CoCtx.empty,
          ~ana=Ty.fresh(ProofOf(e1_elab)),
          p,
          m,
        );
      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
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
        ~elab_term=Theorem(p_elab, e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[],
        ~co_ctx=
          CoCtx.union([
            p'.co_ctx,
            e1'.co_ctx,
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
    | Theorem(p, e1, e2) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Ty.temp, e1, m);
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
        ~elab_term=Theorem(p_elab, e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[BadTheorem(e2.ty)],
        ~co_ctx=
          CoCtx.union([
            p'.co_ctx,
            e1'.co_ctx,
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
    | ProofObject(e) =>
      let (_, e_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Ty.temp, e, m);
      add(
        ~elab_term=ProofObject(e_elab) |> rewrap,
        ~elab_syn_ty=Ty.temp(ProofOf(e_elab)),
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      ); // TODO[Matt]: do types need coctxs now?
    | FixF(p, e, ()) =>
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=p'.ty, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let elab_term =
        FixF(p_elab, Asc(e_elab, p'.ty) |> Elab.Exp.fresh, None) |> rewrap;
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
      let (cond, cond_elab, m) = go(~ana=Atom(Bool) |> Ty.temp, e0, m);
      let (cons, cons_elab, m) = go(~ana, e1, m);
      let (alt, alt_elab, m) = go(~ana, e2, m);
      let (syn_if, cms_if) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          [cons.elab_syn_ty, alt.elab_syn_ty],
          branch_ids,
        );
      let result_ty = fixed_typ(ctx, ana, syn_if) |> Ty.all_ids_temp;
      let elab =
        If(
          cond_elab,
          fresh_ascription(ctx, cons_elab, cons.ty, Some(result_ty)),
          fresh_ascription(ctx, alt_elab, alt.ty, Some(result_ty)),
        )
        |> rewrap;
      /* Compute the `elab_syn_ty` that a fresh re-synthesis of the
         elaborated If would produce. Each branch contributes
         `result_ty` iff `fresh_ascription` actually wrapped it (i.e.
         the branch got an outer Asc), otherwise it contributes its
         original raw `elab_syn_ty`. This keeps the recorded type in
         sync with what fresh re-synth yields without altering the
         wrap decision. */
      let branch_fresh_syn = (branch_info: Info.exp) => {
        let wrapped =
          switch (result_ty.term) {
          | Unknown(Internal) => false
          | _ => !Ty.equal_up_to_aliases(ctx, result_ty, branch_info.ty)
          };
        wrapped ? result_ty : branch_info.elab_syn_ty;
      };
      let (elab_syn_ty, _) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          [branch_fresh_syn(cons), branch_fresh_syn(alt)],
          branch_ids,
        );
      add(
        ~elab_term=elab,
        ~elab_syn_ty,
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
                ~ana=scrut.ty,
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
                ps_elabs: list(Elab.Pat.t),
                m: Map.t,
              ),
              (p, co_ctx),
            ) => {
              let (info, p_elab, m) =
                go_pat(~is_synswitch=false, ~co_ctx, ~ana=scrut.ty, p, m);

              let p_constraint = Info.pat_constraint(info);
              ([p_constraint, ...constraints], ps_elabs @ [p_elab], m);
            },
          ~init=([], [], m),
          List.zip_exn(ps, e_co_ctxs),
        );

      let constraints = List.rev(constraints);

      let normalized_scrut_ty = Ty.normalize(ctx, scrut.ty);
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
        List.fold(
          redundant_rows,
          ~init=m,
          ~f=(m, row) => {
            let p = List.nth_exn(ps, row);
            switch (Id.Map.find(IdTagged.rep_id(p), m)) {
            | Info.InfoPat(info) =>
              let info =
                prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
              add_info(Pat.info_ids(p), InfoPat(info), m);
            | _ => failwith("Invalid sort for pattern.")
            };
          },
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
      /* Build elaboration with ascriptions on branch bodies */
      let result_ty = fixed_typ(ctx, ana, syn_ty_match) |> Ty.all_ids_temp;
      let e_tys = List.map(~f=Info.exp_ty, es);
      let es_elabs =
        List.map2_exn(es_elabs, e_tys, ~f=(e_elab, ty) =>
          fresh_ascription(ctx, e_elab, ty, Some(result_ty))
        );
      let elab_term =
        Match(scrut_elab, List.zip_exn(ps_elabs, es_elabs)) |> rewrap;
      /* Compute the `elab_syn_ty` that a fresh re-synthesis of the
         elaborated Match would produce. See analogous comment on If. */
      let branch_fresh_syn = (e: Info.exp) => {
        let wrapped =
          switch (result_ty.term) {
          | Unknown(Internal) => false
          | _ => !Ty.equal_up_to_aliases(ctx, result_ty, e.ty)
          };
        wrapped ? result_ty : e.elab_syn_ty;
      };
      let (elab_syn_ty, _) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          List.map(~f=branch_fresh_syn, es),
          branch_ids,
        );
      add(
        ~elab_term,
        ~elab_syn_ty,
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | TyAlias(typat, utyp, body) =>
      /* What the alias stands for is computed from the definition's
         elaboration with the alias unbound; the definition is then checked
         with it bound */
      let (_, utyp_unbound, _) =
        utyp_to_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utyp,
          Map.empty,
        );
      let ty_alias = Elab.Typ.compute(ctx, utyp_unbound);
      let alias =
        switch (typat.term) {
        | Var(name) when !Ctx.is_base_typ(TypVar.to_string(name)) =>
          Some((name, Elab.Typ.recursive_def(ctx, name, utyp_unbound)))
        | Var(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => None
        };
      let warnings =
        switch (alias) {
        | Some((name, def)) => Warning.type_binding(name, def)
        | None => []
        };
      let (_, _, m) =
        utpat_to_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~warnings,
          typat,
          m,
        );
      switch (alias) {
      | Some((name, def)) =>
        let bind = ty =>
          Ctx.extend_alias(ctx, name, IdTagged.rep_id(typat), ty);
        let (ty_def, ctx_def, ctx_body) =
          switch (def) {
          | Plain => (ty_alias, ctx, bind(ty_alias))
          | Recursive(ty_rec) =>
            let ctx_def = bind(ty_rec);
            (ty_rec, ctx_def, ctx_def);
          };
        let ctx_body =
          switch (Ty.get_sum_constructors(ctx, ty_def)) {
          | Some(sm) => Ctx.add_ctrs(ctx_body, name, sm)
          | None => ctx_body
          };
        let (
          {co_ctx, probe_targets, elab_syn_ty: ty_body, _}: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx=ctx_body, ~ana, body, m);
        /* Make sure types don't escape their scope */
        let ty_escape = Ty.subst(ty_def, name, ty_body);
        let (_, _, m) =
          utyp_to_info_map(
            ~ctx=ctx_def,
            ~ancestors=ancestors_inclusive,
            utyp,
            m,
          );
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            IdTagged.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_escape,
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      | None =>
        let (
          {co_ctx, probe_targets, elab_syn_ty: ty_body, _}: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx, ~ana, body, m);
        let (_, _, m) =
          utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utyp, m);
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            IdTagged.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_body,
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      };
    | Use(typ, body) =>
      let (_, typ_elab, m) =
        utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, typ, m);
      let used = Elab.Typ.compute(ctx, typ_elab);
      let use_mode: option(Operators.mode) =
        switch (Ty.weak_head_normalize(ctx, used).term) {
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
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None when Ty.fast_equal(Unknown(Internal) |> Ty.temp, used) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~marks=[
            InvalidUseMode({
              bad_typ: used,
              inner_typ: body.ty,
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
      let lowered =
        ModuleHelpers.lower(~elaborate=elaborate_typ, ~ctx, ~ana, items);
      let (expanded_info, expanded_elab, m) = go(lowered.expanded, m);
      let m = ModuleHelpers.reclassify_expanded_module_items(items, m);
      /* Build actual Prod type from module's exported bindings, rather than
         using expanded_info.ty which masks width errors via fixed_typ. */
      let actual_ty =
        ModuleHelpers.module_actual_type(
          ~local_names=List.map(~f=fst, lowered.type_exports),
          lowered.value_exports,
          m,
        );
      let module_elab =
        ModuleHelpers.module_elab(
          ~module_exp_id=IdTagged.rep_id(uexp),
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
          IdTagged.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let (expanded_info, expanded_elab, m) = go(~ana, expanded, m);
      /* Override cls to show "Module binding" */
      let m =
        switch (Id.Map.find_opt(IdTagged.rep_id(uexp), m)) {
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
        | Asc(_, typ) => Elab.Typ.compute(ctx, elaborate_typ(ctx, typ))
        | _ => syn
        };
      let (_, def_elab_direct, m) = go(~ana=def_ana, def, m);
      let moduleexp_elab =
        ModuleHelpers.moduleexp_elab(~def_elab_direct, expanded_elab);
      add(
        ~elab_term=moduleexp_elab,
        ~elab_syn_ty=expanded_info.elab_syn_ty,
        ~marks=[],
        ~co_ctx=expanded_info.co_ctx,
        ~probe_targets=expanded_info.probe_targets,
        m,
      );
    };
  };

  // This is for lifting single values into a singleton labeled tuple when the label is not present

  switch (Ty.weak_head_normalize(ctx, ana).term) {
  | Prod([Labeled(_, {term: Some(l1), _}, ana_ty)]) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
    // So for performance reasons we'll just do it here.
    let (e, _, m) = go(~ana=syn, uexp, m);

    switch (Ty.weak_head_normalize(ctx, e.ty).term) {
    | Prod([Labeled(_, {term: Some(l2), _}, _)])
        when LabelName.equal(l1, l2) =>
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
      ~duplicate_bindings: list(Var.t)=[],
      ~ana: Ty.t=Unknown(Internal) |> Ty.temp,
      ~under_ascription: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      upat: Pat.t,
      m: Map.t,
    )
    : (Info.pat, Elab.Pat.t, Map.t) => {
  let term = upat.term;
  /* An elaborated node, at the written one's ids */
  let rewrap = (term: Elab.Pat.term): Elab.Pat.t => {
    term,
    annotation: IdTag.Internal.of_tag(upat.annotation),
  };
  let ancestors_inclusive = [IdTagged.rep_id(upat)] @ ancestors;
  let add =
      (
        ~user_term: Pat.t=upat,
        ~elab_term: Elab.Pat.t,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~ana=ana,
        ~ancestors=ancestors_inclusive,
        ~elab_syn_ty: Ty.t,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~constraint_: Coverage.Constraint.t,
        ~label_inference: option(Info.label_inference(Info.pat))=None,
        ~inferred_label: option(LabeledTuple.label)=None,
        m: Id.Map.t(Info.t),
      )
      : (Info.pat, Elab.Pat.t, Map.t) => {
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
            | _ => Message.Common(syn_ana_ok_common(ctx, ana, elab_syn_ty))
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
    let self_id = IdTagged.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(self_id, probe_ids),
        self_id,
        probe_targets,
      );
    let info: Info.pat = {
      cls,
      elab_syn_ty,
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
    };
    (info, elab_term, add_info(Pat.info_ids(user_term), InfoPat(info), m));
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
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Ty.temp;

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
      let (_, tms_elab, m) =
        multi(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids, m, tms);
      add(
        ~elab_term=MultiHole(tms_elab) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_term=Invalid(token) |> rewrap,
        ~elab_syn_ty=SynTy.unknown_internal(),
        ~marks=[BadToken(token)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~elab_syn_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | Atom(c) =>
      let c =
        Operators.replace_literal(
          Atom.of_syntax(c),
          Ty.is_ana_atom(ana),
          ctx.use_mode,
        ); // Replace literal if necessary due to `use`
      switch (c) {
      | Ok(Nat(nat)) =>
        add(
          ~elab_term=Atom(Nat(nat)) |> rewrap,
          ~elab_syn_ty=Atom(Nat) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(nat),
          m,
        )
      | Ok(Int(int)) =>
        add(
          ~elab_term=Atom(Int(int)) |> rewrap,
          ~elab_syn_ty=Atom(Int) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(int),
          m,
        )
      | Ok(SInt(int)) =>
        add(
          ~elab_term=Atom(SInt(int)) |> rewrap,
          ~elab_syn_ty=Atom(SInt) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.SInt(int),
          m,
        )
      | Ok(Float(float)) =>
        add(
          ~elab_term=Atom(Float(float)) |> rewrap,
          ~elab_syn_ty=Atom(Float) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Float(float),
          m,
        )
      | Ok(Bool(bool)) =>
        add(
          ~elab_term=Atom(Bool(bool)) |> rewrap,
          ~elab_syn_ty=Atom(Bool) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=
            bool ? Coverage.Constraint.true_ : Coverage.Constraint.false_,
          m,
        )
      | Ok(String(string)) =>
        add(
          ~elab_term=Atom(String(string)) |> rewrap,
          ~elab_syn_ty=Atom(String) |> Ty.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.String(string),
          m,
        )
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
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
        switch (Ty.meet_all(~empty=unknown, ctx, tys_first)) {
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
      switch (Ty.meet_all(~empty=unknown, ctx, syn_tys)) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Ty.temp);
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Ty.add_source(ids, tys))] : [],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(cons),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~elab_syn_ty=List(ty) |> Ty.temp,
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
        switch (Ty.meet(ctx, inner_ty, hd_first.ty)) {
        | Some(ty) => ty
        | None => inner_ty
        };
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. */
      let (hd, hd_elab, m) = go(~ctx, ~ana=refined_inner, hd, m);
      let (tl, tl_elab, m) =
        go(~ctx=hd.ctx, ~ana=List(refined_inner) |> Ty.fresh, tl, m);
      add(
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~elab_syn_ty=List(hd.elab_syn_ty) |> Ty.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=Coverage.Constraint.cons(hd.constraint_, tl.constraint_),
        m,
      );
    | Wild =>
      add(
        ~elab_term=Wild |> rewrap,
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
      let ctx_typ = fixed_typ(ctx, ana, Unknown(Internal) |> Ty.temp);
      let entry =
        Ctx.VarEntry({
          name,
          id: IdTagged.rep_id(upat),
          typ: ctx_typ,
          custom_statics: None,
        });

      List.exists(~f=l => Var.equal(name, l), duplicate_bindings)
        ? {
          add(
            ~elab_term=Var(name) |> rewrap,
            ~elab_syn_ty=unknown,
            ~marks=[Mark.DuplicateVar(Var.to_string(name), unknown)],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );
        }
        : add(
            ~elab_term=Var(name) |> rewrap,
            ~elab_syn_ty=unknown,
            ~marks=[],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );

    | Tuple(ps) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana);
      let original_labels = List.map(~f=TupleEntry.label_name, ps);
      /* Line the entries up with the analyzed type; an unlabeled entry
         matched to a labeled field records the label it is inferred to have */
      let (inferred_ps, modes) =
        MatchedTyp.prod(
          ctx,
          List.map(~f=p => (None: option(LabelName.t), p), ps),
          ((inferred, p)) =>
            TupleEntry.get_label(p)
            |> Option.map(~f=((label, _)) => (label, (inferred, p))),
          ana,
          (name, (_, p)) => (Some(name), p),
        );
      let new_labels =
        List.map(
          ~f=
            ((inferred, p)) =>
              switch (TupleEntry.label_name(p)) {
              | Some(_) as label => label
              | None => inferred
              },
          inferred_ps,
        );
      let new_duplicate_bindings =
        Pat.get_duplicate_bindings(Pat.fresh(term));
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(
          TupleEntry.get_label,
          List.map(~f=snd, inferred_ps),
        );
      let (ctx, tys, cons, m, info_pats, ps_elabs) =
        List.fold2_exn(
          inferred_ps,
          modes,
          ~init=(ctx, [], [], m, [], []),
          ~f=(
               (ctx, tys, cons, m, info_all, elabs),
               (inferred_label, entry),
               ana,
             ) => {
            let (info, value_elab, m) =
              go(
                ~ctx,
                ~ana=Ty.value(ana),
                ~duplicate_bindings=
                  duplicate_bindings @ new_duplicate_bindings,
                TupleEntry.value(entry),
                m,
              );
            let (info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                ~inferred_label,
                info,
                m,
              );
            let value_ty = info.elab_syn_ty;
            let (label_ty, elab, m) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    Some(Label.temp(Label(name))),
                    Elab.TupleEntry.labeled(name, value_elab),
                    m,
                  )
                | None => (None, Unlabeled(value_elab), m)
                }
              | Labeled(eq, l, _) =>
                let (marks, label_ty) =
                  LabeledTupleStaticsHelpers.check_label(
                    ~expected_labels,
                    ~duplicate_labels,
                    l,
                  );
                let (_, l_elab, m) =
                  label_to_info_map(
                    ~ctx,
                    ~ancestors=ancestors_inclusive,
                    ~marks,
                    l,
                    m,
                  );
                /* only an explicit non-label is dropped from the value */
                let elab: Elab.TupleEntry.t(Elab.Pat.t) =
                  switch (l.term) {
                  | ExplicitNonlabel => Unlabeled(value_elab)
                  | Label(_)
                  | Invalid(_)
                  | EmptyHole
                  | MultiHole(_) =>
                    Labeled(IdTag.Internal.of_tag(eq), l_elab, value_elab)
                  };
                (label_ty, elab, m);
              };
            let entry_ty: Ty.entry =
              switch (label_ty) {
              | Some(l) =>
                Labeled(
                  IdTag.Internal.temp(),
                  {
                    term: Label.name(l),
                    annotation: IdTag.Internal.of_tag(l.annotation),
                  },
                  value_ty,
                )
              | None => Unlabeled(value_ty)
              };
            let constraint_ = info.constraint_;
            (
              info.ctx,
              tys @ [entry_ty],
              cons @ [constraint_],
              m,
              info_all @ [info],
              elabs @ [elab],
            );
          },
        );
      add(
        ~elab_syn_ty=
          Prod(Ty.remove_duplicate_labels(~duplicate_labels, tys)) |> Ty.temp,
        ~ctx,
        ~constraint_=Coverage.Constraint.Tuple(cons),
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
        ~elab_term=Label(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Ty.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Parens(p) =>
      let (p, p_elab, m) = go(~ctx, ~ana, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Parens(p_elab) |> rewrap,
        ~elab_syn_ty=p.elab_syn_ty,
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
        ~marks=p.marks,
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Constructor(ctr, ()) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana);
      let elab_ty =
        switch (
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, ctr),
          Ctx.lookup_ctr(ctx, ctr),
        ) {
        | (Some(ana_ty), _) => Some(Ty.normalize(ctx, ana_ty))
        | (_, Some({typ: elab_syn_ty, _})) =>
          Some(Ty.normalize(ctx, elab_syn_ty))
        | _ => None
        };
      add(
        ~elab_term=Constructor(ctr, Some(elab_ty)) |> rewrap,
        ~elab_syn_ty=syn_ctr,
        ~marks=cms_ctr,
        ~ctx,
        ~constraint_=
          Coverage.Constraint.Ap(Constructor.to_string(ctr), None),
        m,
      );
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      let fn_ana = Arrow(syn, ana) |> Ty.temp;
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
        | Some(ctr) =>
          Coverage.Constraint.Ap(
            Constructor.to_string(ctr),
            Some(arg.constraint_),
          )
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
      let (_, ann_elab, m) =
        utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ann, m);
      let ann_ty = Elab.Typ.compute(ctx, ann_elab);
      let (p, p_elab, m) =
        go(~ctx, ~under_ascription=true, ~ana=ann_ty, p, m);
      add(
        ~elab_term=Asc(p_elab, Ty.normalize(ctx, ann_ty)) |> rewrap,
        ~elab_syn_ty=ann_ty,
        ~marks=[],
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
    switch (Ty.weak_head_normalize(ctx, ana).term) {
    | Prod([Labeled(_, {term: Some(l1), _}, ana_ty)]) =>
      // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
      // So for performance reasons we'll just do it here.
      let (e, _, m) = go(~ana=syn, ~ctx, upat, m);

      switch (Ty.weak_head_normalize(ctx, e.ty).term) {
      | Prod([Labeled(_, {term: Some(l2), _}, _)])
          when LabelName.equal(l1, l2) =>
        default_case()
      | Unknown(_) =>
        /* Unknown type could be a singleton labeled tuple. Only elaborate
           (destructure) if the pattern is a Var whose name matches the label.
           Otherwise, the pattern should have the full tuple type. */
        switch (Pat.strip_wrappers(upat).term) {
        | Var(name) when LabelName.equal(LabelName.of_var(name), l1) =>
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
and utyp_to_info_map =
    (
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Elab.Typ.t, Map.t) => {
  open TypExpectation;
  /* A type is computed from its elaboration: what is written, with the
     expressions in it (a proof type's proposition) elaborated */
  let computed = (t: Elab.Typ.t) => Elab.Typ.compute(ctx, t);
  let whnf = t => Ty.weak_head_normalize(ctx, computed(t));
  let ids = Typ.info_ids(utyp);
  let term = IdTagged.term_of(utyp);
  let rewrap = (term: Elab.Typ.term): Elab.Typ.t => {
    term,
    annotation: IdTag.Internal.of_tag(utyp.annotation),
  };
  /* Its checks read the elaboration; a message names the type as written */
  let rec status_for_node =
          (~expects=expects, et: Elab.Typ.t)
          : (list(Mark.t), option(Message.ok_typ)) => {
    let ok = (o: Message.ok_typ): (list(Mark.t), option(Message.ok_typ)) => {
      ([], Some(o));
    };
    let err = (m: Mark.t): (list(Mark.t), option(Message.ok_typ)) => {
      ([m], None);
    };
    switch (expects, et.term) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (TypeExpected | ProductExpected, ProdProjection(pty, l)) =>
      switch (whnf(pty), l.term) {
      | ({term: Prod(tys), _}, Label(l)) =>
        switch (Ty.find_entry(l, tys)) {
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
                  ~f=t => Ty.match_tup_label(t) |> Option.map(~f=fst),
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
                | _ => Some(whnf(et))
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
      switch (whnf(t1).term, whnf(t2).term) {
      | (Prod(t1s), Prod(t2s)) =>
        ok(
          Message.WHNormalizedTo({
            unnormalized: utyp,
            whnormalized: Ty.product_extension(t1s, t2s) |> Ty.fresh,
          }),
        )
      | (Prod(_), _) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([computed(t2)]),
          ),
        )
      | (_, Prod(_)) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([computed(t1)]),
          ),
        )
      | _ =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([
              computed(t1),
              computed(t2),
            ]),
          ),
        )
      }
    | (ProductExpected, _) =>
      switch (whnf(et)) {
      | {term: Prod(_), _} as ty_prod => ok(Message.Type(ty_prod))
      | ty_n => err(TypWantProduct(ty_n))
      }
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(computed(et)))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (VariantExpected(uniqueness, sum_ty), Var(name))
    | (ConstructorExpected(uniqueness, sum_ty), Var(name)) =>
      switch (Constructor.of_string(TypVar.to_string(name)), uniqueness) {
      | (None, _) => err(TypWantConstructorFoundType(computed(et)))
      | (Some(c), Unique) => ok(Message.Variant(c, sum_ty))
      | (Some(c), Duplicate) => err(TypDuplicateConstructor(c))
      }
    | (TypeExpected, Var(name)) =>
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false => err(TypFreeTypeVariable(name))
        | true => ok(Message.Type(Ty.var(name)))
        }
      | true => ok(Message.TypeAlias(name, whnf(et)))
      }
    | (TypeExpected, Label(_)) => ok(Message.Type(computed(et)))
    | (ConstructorExpected(_), Label(_))
    | (VariantExpected(_), Label(_)) =>
      err(TypWantConstructorFoundType(computed(et)))
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) =>
      err(TypWantConstructorFoundType(computed(et)))
    | (_, Parens(t)) => status_for_node(~expects, t)
    | (TypeExpected, _) => ok(Message.Type(computed(et)))
    };
  };
  let add = (~expects=expects, ~warnings=[], term: Elab.Typ.term, m) => {
    let et = rewrap(term);
    let st = status_for_node(~expects, et);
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
      elab_term: et,
    };
    (info, et, add_info(ids, InfoTyp(info), m));
  };
  let ancestors_inclusive = [IdTagged.rep_id(utyp)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (~ctx=ctx, ~expects=TypExpectation.TypeExpected, t: Typ.t, m: Map.t) =>
    utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~expects, t, m);
  switch (term) {
  | Unknown(Hole(MultiHole(tms))) =>
    let (_, tms_elab, m) =
      multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(Unknown(Hole(MultiHole(tms_elab))), m);
  | Unknown(Hole(EmptyHole)) => add(Unknown(Hole(EmptyHole)), m)
  | Unknown(Hole(Invalid(token))) =>
    add(Unknown(Hole(Invalid(token))), m)
  | Unknown(SynSwitch) => add(Unknown(SynSwitch), m)
  | Unknown(Internal) => add(Unknown(Internal), m)
  | DrvQuoteTy(sort) => add(DrvQuoteTy(sort), m)
  | Atom(cls) => add(Atom(cls), m)
  /* Names are resolved in this function's status rules */
  | Var(name) => add(Var(name), m)
  | Label(name) => add(Label(name), m)
  | List(t) =>
    let (_, t_elab, m) = go(t, m);
    add(List(t_elab), m);
  | Parens(t) =>
    let (_, t_elab, m) = go(t, m);
    add(Parens(t_elab), m);
  | Projector(data, t) =>
    let (_, t_elab, m) = go(t, m);
    add(Projector(data, t_elab), m);
  | Arrow(t1, t2) =>
    let (_, t1_elab, m) = go(t1, m);
    let (_, t2_elab, m) = go(t2, m);
    add(Arrow(t1_elab, t2_elab), m);
  | Prod(ts) =>
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(TupleEntry.get_label, ts);
    let (m, entries_elab) =
      List.fold_map(
        ts,
        ~init=m,
        ~f=(m, entry: TupleEntry.t(Typ.t)) => {
          let (_, value_elab, m) = go(TupleEntry.value(entry), m);
          switch (entry) {
          | Labeled(eq, l, _) =>
            let marks =
              switch (Label.name(l)) {
              | Some(name)
                  when
                    List.mem(duplicate_labels, name, ~equal=LabelName.equal) => [
                  Mark.DuplicateLabel(name, Ty.temp(Label(name))),
                ]
              | _ => []
              };
            let (_, l_elab, m) =
              label_to_info_map(
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~marks,
                l,
                m,
              );
            let entry: Elab.TupleEntry.t(Elab.Typ.t) =
              Labeled(IdTag.Internal.of_tag(eq), l_elab, value_elab);
            (m, entry);
          | Unlabeled(_) =>
            let entry: Elab.TupleEntry.t(Elab.Typ.t) = Unlabeled(value_elab);
            (m, entry);
          };
        },
      );
    add(Prod(entries_elab), m);
  | ProdProjection(t, label) =>
    let (_, t_elab, m) = go(~expects=ProductExpected, t, m);
    let labels =
      switch (whnf(t_elab).term) {
      | Prod(ts) =>
        Some(List.filter_map(~f=Ty.match_tup_label, ts) |> List.map(~f=fst))
      | _ => None
      };
    let marks =
      switch (labels, label.term) {
      | (Some(labels), Label(name))
          when !List.mem(labels, name, ~equal=LabelName.equal) => [
          Mark.InvalidLabel(name, labels),
        ]
      | _ => []
      };
    let (_, label_elab, m) =
      label_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~marks,
        ~dot_labels=Option.value(labels, ~default=[]),
        label,
        m,
      );
    add(~expects=TypeExpected, ProdProjection(t_elab, label_elab), m);
  | ProdExtension(t1, t2) =>
    let (_, t1_elab, m) = go(~expects=ProductExpected, t1, m);
    let (_, t2_elab, m) = go(~expects=ProductExpected, t2, m);
    add(ProdExtension(t1_elab, t2_elab), m);
  | Sum(variants) =>
    /* The sum's type is computed from its entries' elaborations, so they
       come first; a constructor name is checked against that type */
    let (m, variants_elab) =
      List.fold_map(variants, ~init=m, ~f=(m, variant) =>
        switch (variant) {
        | Variant(ctr, ann, Some(param)) =>
          let (_, param_elab, m) = go(param, m);
          (m, ConstructorMap.Variant(ctr, ann, Some(param_elab)));
        | Variant(ctr, ann, None) => (
            m,
            ConstructorMap.Variant(ctr, ann, None),
          )
        | BadEntry(entry) =>
          /* checked once the sum's type is known; elaborated here */
          let (_, entry_elab, _) = go(entry, Map.empty);
          (m, ConstructorMap.BadEntry(entry_elab));
        }
      );
    let ty_sum = computed(rewrap(Sum(variants_elab)));
    let (m, _) =
      List.fold_left(
        ~f=variant_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~ty_sum),
        ~init=(m, []),
        variants,
      );
    add(Sum(variants_elab), m);
  | Poly({term: Var(name), _} as utpat, tbody) =>
    let body_ctx =
      Ctx.extend_tvar(
        ctx,
        {
          name,
          id: IdTagged.rep_id(utpat),
          kind: Abstract,
        },
      );
    let (_, tbody_elab, m) =
      utyp_to_info_map(
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      );
    let (_, utpat_elab, m) =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m);
    add(Poly(utpat_elab, tbody_elab), m); // TODO: check with andrew
  | Poly(utpat, tbody) =>
    let (_, tbody_elab, m) =
      utyp_to_info_map(
        tbody,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      );
    let (_, utpat_elab, m) =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m);
    add(Poly(utpat_elab, tbody_elab), m); // TODO: check with andrew
  | ProofOf(e) =>
    let (_, e_elab, m) =
      uexp_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana=Ty.atom(Bool),
        e,
        m,
      );
    add(ProofOf(e_elab), m);
  | Rec({term: Var(name), _} as utpat, tbody) =>
    let tvar = kind =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          id: IdTagged.rep_id(utpat),
          kind,
        },
      );
    let (_, utpat_elab, m) =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m);
    /* The body is checked with the name standing for the recursive type,
       which is computed from the body: from its elaboration with the name
       abstract, which differs only in what a proposition in it elaborates
       to */
    let (_, tbody_abstract, _) =
      utyp_to_info_map(
        tbody,
        ~ctx=tvar(Abstract),
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        Map.empty,
      );
    let rec_ty = computed(rewrap(Rec(utpat_elab, tbody_abstract)));
    let (_, tbody_elab, m) =
      utyp_to_info_map(
        tbody,
        ~ctx=tvar(Singleton(rec_ty)),
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      );
    add(
      ~warnings=Warning.rec_type(utpat, rec_ty),
      Rec(utpat_elab, tbody_elab),
      m,
    ); // TODO: check with andrew
  | Rec(utpat, tbody) =>
    let (_, tbody_elab, m) =
      utyp_to_info_map(
        tbody,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      );
    let (_, utpat_elab, m) =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m);
    add(Rec(utpat_elab, tbody_elab), m); // TODO: check with andrew
  | Sig(items) =>
    let (m, items_elab) =
      List.fold_map(
        items,
        ~init=m,
        ~f=(m, item) => {
          let (_, item_elab, m) =
            sig_to_info_map(~ctx, ~ancestors=ancestors_inclusive, item, m);
          (m, item_elab);
        },
      );
    add(Sig(items_elab), m);
  };
}
/* A written type's elaboration in [ctx], checked without recording what
   checking it finds */
and elaborate_typ = (ctx: Ctx.t, t: Typ.t): Elab.Typ.t => {
  let (_, elab, _) = utyp_to_info_map(~ctx, ~ancestors=[], t, Map.empty);
  elab;
}
and utpat_to_info_map =
    (~ctx, ~ancestors, ~warnings=[], utpat: TPat.t, m: Map.t)
    : (Info.tpat, Elab.TPat.t, Map.t) => {
  let ids = IdTagged.ids(utpat);
  let term = IdTagged.term_of(utpat);
  let status_for_node =
      (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    | EmptyHole => ([], Some(Message.Empty))
    | Var(name) when Ctx.is_base_typ(TypVar.to_string(name)) => (
        [TPatShadowsType(name, BaseTyp)],
        None,
      )
    | Var(name) => ([], Some(Message.Var(TypVar.to_string(name))))
    | Invalid(_) => ([TPatNotAVar(NotCapitalized)], None)
    | MultiHole(_) => ([TPatNotAVar(Other)], None)
    };
  let add = (term: Elab.TPat.term, m) => {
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
    let elab: Elab.TPat.t = {
      term,
      annotation: IdTag.Internal.of_tag(utpat.annotation),
    };
    (info, elab, add_info(ids, InfoTPat(info), m));
  };
  let ancestors_inclusive = [IdTagged.rep_id(utpat)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  switch (term) {
  | MultiHole(tms) =>
    let (_, tms_elab, m) =
      multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(MultiHole(tms_elab), m);
  | Invalid(token) => add(Invalid(token), m)
  | EmptyHole => add(EmptyHole, m)
  | Var(name) => add(Var(name), m)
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
  let go = expects => utyp_to_info_map(~ctx, ~ancestors, ~expects);
  switch (uty) {
  | BadEntry(uty) =>
    let (_, _, m) = go(VariantExpected(Unique, ty_sum), uty, m);
    (m, ctrs);
  /* The parameter's type is checked with the sum's entries */
  | Variant(ctr, ann, _) =>
    let (_, _, m) =
      go(
        ConstructorExpected(
          List.mem(ctrs, ctr, ~equal=Constructor.equal) ? Duplicate : Unique,
          ty_sum,
        ),
        {
          term: Var(TypVar.of_constructor(ctr)),
          annotation: IdTagged.IdTag.mk_internal(ann.ids),
        },
        m,
      );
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
    : (CoCtx.t, Elab.Any.t, Map.t) =>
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
      |> List.map(~f=((p, e)): list(Any.t) => [Pat(p), Exp(e)])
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
    let (co_ctxs, tms_elab, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (
      CoCtx.union(co_ctxs),
      Rul({
        term: MultiHole(tms_elab),
        annotation: IdTag.Internal.of_tag(r.annotation),
      }),
      m,
    );
  | Invalid(token) => (
      CoCtx.empty,
      Rul({
        term: Invalid(token),
        annotation: IdTag.Internal.of_tag(r.annotation),
      }),
      m,
    )
  }
and mod_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m_term: Mod.t,
      m: Map.t,
    )
    : (CoCtx.t, Elab.Mod.t, Map.t) => {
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
  let elab = (term: Elab.Mod.term): Elab.Mod.t => {
    term,
    annotation: IdTag.Internal.of_tag(m_term.annotation),
  };
  let go_exp = (e, m) =>
    uexp_to_info_map(~ctx, ~ancestors, ~probe_ids, e, m);
  switch (m_term.term) {
  | Invalid(token) => (CoCtx.empty, elab(Invalid(token)), add_mod_info(m))
  | EmptyHole => (CoCtx.empty, elab(EmptyHole), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, tms_elab, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), elab(MultiHole(tms_elab)), add_mod_info(m));
  | ModLet(p, e) =>
    let ({co_ctx: co_ctx_e, _}: Info.exp, e_elab, m) = go_exp(e, m);
    let (_, p_elab, m) =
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
    (co_ctx_e, elab(ModLet(p_elab, e_elab)), add_mod_info(m));
  | ModType(tp, t) =>
    let (_, tp_elab, m) = utpat_to_info_map(~ctx, ~ancestors, tp, m);
    let (_, t_elab, m) = utyp_to_info_map(~ctx, ~ancestors, t, m);
    (CoCtx.empty, elab(ModType(tp_elab, t_elab)), add_mod_info(m));
  | ModExp(e) =>
    let ({co_ctx, _}: Info.exp, e_elab, m) = go_exp(e, m);
    (co_ctx, elab(ModExp(e_elab)), add_mod_info(m));
  | ModuleMod(mp, e) =>
    let (_, mp_elab, m) =
      mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, mp, m);
    let ({co_ctx, _}: Info.exp, e_elab, m) = go_exp(e, m);
    (co_ctx, elab(ModuleMod(mp_elab, e_elab)), add_mod_info(m));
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
    : (CoCtx.t, Elab.Sig.t, Map.t) => {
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
  let elab = (term: Elab.Sig.term): Elab.Sig.t => {
    term,
    annotation: IdTag.Internal.of_tag(s_term.annotation),
  };
  switch (s_term.term) {
  | Invalid(token) => (CoCtx.empty, elab(Invalid(token)), add_sig_info(m))
  | EmptyHole => (CoCtx.empty, elab(EmptyHole), add_sig_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, tms_elab, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), elab(MultiHole(tms_elab)), add_sig_info(m));
  | SigLet(p) =>
    let hole_co_ctx =
      CoCtx.singleton(
        CoCtx.hole,
        IdTagged.rep_id(s_term),
        Unknown(Internal) |> Ty.temp,
      );
    let (_, p_elab, m) =
      upat_to_info_map(
        ~is_synswitch=false,
        ~co_ctx=hole_co_ctx,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (CoCtx.empty, elab(SigLet(p_elab)), add_sig_info(m));
  | SigType(tp, t) =>
    let (_, tp_elab, m) = utpat_to_info_map(~ctx, ~ancestors, tp, m);
    let (_, t_elab, m) = utyp_to_info_map(~ctx, ~ancestors, t, m);
    (CoCtx.empty, elab(SigType(tp_elab, t_elab)), add_sig_info(m));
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
    : (CoCtx.t, Elab.MPat.t, Map.t) => {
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
  let elab = (term: Elab.MPat.term): Elab.MPat.t => {
    term,
    annotation: IdTag.Internal.of_tag(mp_term.annotation),
  };
  switch (mp_term.term) {
  | Invalid(token) => (
      CoCtx.empty,
      elab(Invalid(token)),
      add_mpat_info(m),
    )
  | EmptyHole => (CoCtx.empty, elab(EmptyHole), add_mpat_info(m))
  | Var(name) => (CoCtx.empty, elab(Var(name)), add_mpat_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, tms_elab, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), elab(MultiHole(tms_elab)), add_mpat_info(m));
  | Asc(inner, typ) =>
    let (_, inner_elab, m) =
      mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, inner, m);
    let (_, typ_elab, m) = utyp_to_info_map(~ctx, ~ancestors, typ, m);
    (CoCtx.empty, elab(Asc(inner_elab, typ_elab)), add_mpat_info(m));
  };
}
/* ~marks are the errors only the label's context can see, like a label
   the analyzed type doesn't have */
and label_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks as context_marks: list(Mark.t)=[],
      ~dot_labels: list(LabelName.t)=[],
      l: Label.t,
      m: Map.t,
    )
    : (CoCtx.t, Elab.Label.t, Map.t) => {
  let (co_ctx, elab_term, marks, m): (
    CoCtx.t,
    Elab.Label.term,
    list(Mark.t),
    Map.t,
  ) =
    switch (l.term) {
    | Label(name) => (CoCtx.empty, Label(name), [], m)
    | ExplicitNonlabel => (CoCtx.empty, ExplicitNonlabel, [], m)
    | EmptyHole => (CoCtx.empty, EmptyHole, [], m)
    | Invalid(token) => (
        CoCtx.empty,
        Invalid(token),
        [BadToken(token)],
        m,
      )
    | MultiHole(tms) =>
      let (co_ctxs, tms_elab, m) =
        multi(
          ~ctx,
          ~ancestors=[IdTagged.rep_id(l), ...ancestors],
          ~probe_ids,
          m,
          tms,
        );
      /* A term where a label belongs, e.g. `x + y` left of `=`, is marked
         on its own tiles */
      let m =
        List.fold(tms, ~init=m, ~f=(m, tm) =>
          append_mark_any(m, tm, [BadLabel(tm)])
        );
      (CoCtx.union(co_ctxs), MultiHole(tms_elab), [IsMulti], m);
    };
  let info =
    Info.InfoLabel({
      user_term: l,
      cls: Label(Label.cls_of_term(l.term)),
      ctx,
      ancestors,
      marks: marks @ context_marks,
      dot_labels,
    });
  (
    co_ctx,
    {
      term: elab_term,
      annotation: IdTag.Internal.of_tag(l.annotation),
    },
    switch (l.term) {
    /* The multihole shares the ids of the term it holds, whose info owns
       those tiles and carries the BadLabel */
    | MultiHole(_) => add_missing_info(IdTagged.ids(l), info, m)
    | Label(_)
    | ExplicitNonlabel
    | EmptyHole
    | Invalid(_) => add_info(IdTagged.ids(l), info, m)
    },
  );
};

let mk =
  Core.Memo.general(
    ~cache_size_bound=1000,
    ((ana, ctx, e, probe_ids)) => {
      let (_, elab, m) =
        uexp_to_info_map(
          ~ana,
          ~ctx,
          ~ancestors=[],
          ~probe_ids,
          e,
          Id.Map.empty,
        );
      /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
         Ensure they all resolve to the same info entry for cursor features. */
      let m_ref = ref(m);
      let _ =
        Grammar.Syntax.map_exp_t(
          ({ids, _}: IdTagged.IdTag.t) => {
            let info_opt =
              List.find_map(~f=id => Id.Map.find_opt(id, m_ref^), ids);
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
      ~ana=Ty.temp(Unknown(SynSwitch)),
      ~probe_ids=Id.Map.empty,
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? mk((ana, ctx, exp, probe_ids))
    : (Id.Map.empty, Elab.Exp.fresh(Tuple([])));
