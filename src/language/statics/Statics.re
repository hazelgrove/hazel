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
  | Mod(m_term) => mod_to_info_map(~ctx, ~ancestors, ~probe_ids, m_term, m)
  | Sig(s_term) => sig_to_info_map(~ctx, ~ancestors, ~probe_ids, s_term, m)
  | MPat(mp_term) =>
    mpat_to_info_map(~ctx, ~ancestors, ~probe_ids, mp_term, m)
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
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      /* [uexp] is the definition of a let whose pattern may be
         generalized (ImplicitQuantification.generalizes) */
      ~generalize=false,
      ~chain=ImplicitQuantification.empty_chain,
      ~analyzed: Id.Map.t((Info.exp, Exp.t))=Id.Map.empty,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let go =
    uexp_to_info_map_core(~is_in_filter, ~ancestors, ~probe_ids, ~analyzed);
  switch (
    ImplicitQuantification.wrap_exp(~ctx, ~ana, ~generalize, ~chain, uexp)
  ) {
  | None => go(~ctx, ~ana, uexp, m)
  | Some((wrapped, chain)) =>
    /* An implicit `typfun` (ImplicitQuantification): analyze the wrapper,
       whose body is [uexp]. The user's term stands for the wrapper, so its
       info reports the wrapper's types; the rest (marks, context, its own
       elaboration) stays the body's. */
    let (info, elab, m) = go(~ctx, ~ana, ~chain, wrapped, m);
    /* A mismatch is the body's, and marked there: the wrapper, which
       nothing shows, keeps none. */
    let m =
      add_info(
        IdTagged.ids(wrapped),
        InfoExp({
          ...info,
          marks: [],
        }),
        m,
      );
    switch (Map.lookup_exp(Exp.rep_id(uexp), m)) {
    | Some(inner) =>
      let shown: Info.exp = {
        ...inner,
        ana: info.ana,
        syn_ty: info.syn_ty,
        elab_syn_ty: info.elab_syn_ty,
        message: info.message,
      };
      let m = add_info(IdTagged.ids(uexp), InfoExp(shown), m);
      (
        {
          ...shown,
          elab_term: elab,
        },
        elab,
        m,
      );
    | None => (info, elab, m)
    };
  };
}
and uexp_to_info_map_core =
    (
      ~ctx: Ctx.t,
      ~ana=syn,
      ~is_in_filter=false,
      ~is_module_binding=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~chain=ImplicitQuantification.empty_chain,
      /* [uexp] is the argument tuple of a call being instantiated: its
         entries' analyses, already in [m], which are not to be redone. */
      ~analyzed: Id.Map.t((Info.exp, Exp.t))=Id.Map.empty,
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
        ~ancestors=ancestors_inclusive,
        ~generalize=false,
        ~chain=ImplicitQuantification.empty_chain,
        ~analyzed=Id.Map.empty,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    uexp_to_info_map(
      ~analyzed,
      ~ctx,
      ~ana,
      ~is_in_filter,
      ~ancestors,
      ~probe_ids,
      ~generalize,
      ~chain,
      uexp,
      m,
    );
  };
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
  /* Implicit type application (Instantiation). The arguments [es] of a call
     whose type arguments are to be found, each analyzed once against its
     parameter type in [params]: first those that say what the type
     arguments are, then those checked against what the first ones said. */
  let go_instantiating = (~ancestors=ancestors_inclusive, inst, params, es, m) => {
    let analyze = (~last, (inst, analyzed, m), param, e) =>
      if (Bool.equal(Instantiation.checked_last(e), last)) {
        let ana =
          last
            ? Instantiation.known(inst, param)
            : Instantiation.erased(inst, param);
        let (info, elab, m) = go(~ana, ~ancestors, e, m);
        let inst =
          Instantiation.learn(
            ~checked_last=last,
            inst,
            ~param,
            ~actual=info.elab_syn_ty,
          );
        (
          inst,
          Id.Map.set(analyzed, ~key=Exp.rep_id(e), ~data=(info, elab)),
          m,
        );
      } else {
        (inst, analyzed, m);
      };
    let pass = (~last, init) =>
      List.fold2_exn(params, es, ~init, ~f=analyze(~last));
    (inst, Id.Map.empty, m) |> pass(~last=false) |> pass(~last=true);
  };
  /* The argument of a call `f(arg)`, entry by entry where it is a tuple
     matched to a tuple of parameters. */
  let go_instantiating_arg = (inst, arg: Exp.t, m) => {
    let entries =
      Option.bind(Instantiation.tuple_entries(arg), ~f=es =>
        Instantiation.params_of(inst, es)
        |> Option.map(~f=params => (params, es))
      );
    switch (entries) {
    | Some((params, es)) =>
      let (inst, analyzed, m) =
        go_instantiating(
          ~ancestors=[Exp.rep_id(arg), ...ancestors_inclusive],
          inst,
          params,
          es,
          m,
        );
      /* The tuple around them. */
      let ana = Instantiation.known(inst, inst.ty_in);
      let (info, elab, m) = go(~ana, ~analyzed, arg, m);
      (inst, info, elab, m);
    | None =>
      let (inst, analyzed, m) =
        go_instantiating(inst, [inst.ty_in], [arg], m);
      let (info, elab) = Id.Map.find_exn(analyzed, Exp.rep_id(arg));
      /* It fits its parameter type with the binders read as `?`. It can
         still fail to fit with them found, where one is used under a
         binder or label, which `Instantiation.uses_of` does not see. */
      let ty_in = Instantiation.known(inst, inst.ty_in);
      switch (expectation_mismatch_mark(ctx, ty_in, info.elab_syn_ty)) {
      | None => (inst, info, elab, m)
      | Some(mark) => (
          inst,
          info,
          ascribe(ctx, elab, info.elab_syn_ty, Some(ty_in)),
          append_mark_exp(m, arg, [mark]),
        )
      };
    };
  };
  /* The callee [fn] of a call, applied to the type arguments found: one
     inserted `@<…>` for each leading `poly`. Its info says what was found,
     and is marked if some uses did not meet. */
  let instantiate_callee = (inst: Instantiation.t, fn: Info.exp, fn_elab, m) => {
    let args = Instantiation.summary(inst);
    let m =
      set_message_exp(
        m,
        fn.user_term,
        Exp(
          Instance({
            poly: fn.elab_syn_ty,
            args,
          }),
        ),
      );
    let m =
      switch (Instantiation.conflict_mark(args)) {
      | None => m
      | Some(mark) => append_mark_exp(m, fn.user_term, [mark])
      };
    let fn_elab =
      List.foldi(
        inst.groups,
        ~init=fn_elab,
        ~f=(i, fn_elab, group) => {
          let id =
            Id.derive_implicit(
              ~salt="implicit-call-" ++ string_of_int(i),
              Exp.rep_id(fn.user_term),
            );
          ConstructorStaticsHelpers.wrap_typ_param_aps(
            ~rewrap=term => IdTagged.mk_internal([id], term),
            fn_elab,
            List.map(group, ~f=b =>
              Instantiation.found(inst, b)
              |> Instantiation.typ_of_found
              |> Typ.normalize(ctx)
              |> Typ.all_ids_temp
            ),
          );
        },
      );
    (fn_elab, m);
  };
  let go_pat =
    upat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids);
  /* Analyze an expression in label position. Adds info for the label
     directly (like TupLabel does for its children) and returns
     the label name if valid. Used by CustomStatics for builtin label args. */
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

    let lifted =
      rewrap(
        Tuple([
          TupLabel(Label(l) |> Exp.fresh, original_expression) |> Exp.fresh,
        ]),
      );

    let (info, elab, m) =
      uexp_to_info_map(~ctx, ~ana, ~ancestors=ancestors_inclusive, lifted, m);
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
        ~elab_term=
          Asc(
            e_elab,
            Typ.normalize(ctx, Kinding.erase_kind_errors(ctx, t.user_term)),
          )
          |> rewrap,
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
    | Var(("$e" | "$v") as name) when is_in_filter =>
      /* Inside a filter, the meta-variables `$e` and `$v` stand for any
         expression/value, so we synthesize to `?` without consulting the ctx. */
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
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
        | Some(ty) when Typ.has_fun_up_to_aliases(ctx, ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=[CompareFun(ty)],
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
              /* every other form is an unlabeled entry */
              | _ =>
                let (e_info, elab, m) =
                  switch (Id.Map.find(analyzed, Exp.rep_id(e))) {
                  | Some((e_info, elab)) => (e_info, elab, m)
                  | None => go(~ana, e, m)
                  };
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
           term. Preserving parameterized alias form (`TypParamAp(Var("List"), Int)`)
           lets the surrounding `Ap` propagate it into nested constructor
           analyses for implicit instantiation. */
        let ctor_ty =
          switch (expectation_mismatch_mark(ctx, ana, syn_res)) {
          | None => fixed_typ(ctx, ana, syn_res)
          | Some(_) => syn_res
          };
        let ctor_ty_for_ann = Typ.normalize(ctx, ctor_ty) |> Typ.all_ids_temp;
        /* The annotation the elaborated `Constructor` carries:
           - Polymorphic ctx-schema constructors carry the schema
             *normalized* — a `Poly` whose body exposes the
             underlying `Rec`/`Sum` for every parameterized alias
             reference. Lets re-statics meet constructor
             annotations and ascriptions structurally even after
             `get_sum_constructors`/`unroll` produces
             `TypParamAp(Rec(…), Int)` residues from both sides.
           - Monomorphic constructors use `ctor_ty_for_ann`, which
             exposes their underlying `Sum` (and any hidden arrows
             inside variants) for `DHExp.ty_comparable`.
           - Prior explicit ascriptions (`ty = Some(Some(_))`) are
             preserved as-is. */
        let (raw_poly_schema, poly_schema) =
          switch (ConstructorStaticsHelpers.lookup_ctr_for_ana(ctx, ctr, ana)) {
          | Some({typ: {term: Poly(_), _} as schema, _}) => (
              Some(schema),
              Some(Typ.normalize(ctx, schema) |> Typ.all_ids_temp),
            )
          | _ => (None, None)
          };
        let type_args =
          Option.is_none(ty)
            ? ConstructorStaticsHelpers.instantiation_args_for(ctx, ctr, ana)
            : [];
        let elab_term =
          switch (type_args) {
          | [] =>
            let annotation =
              switch (ty, poly_schema) {
              | (Some(Some(_)), _) => ctor_ty_for_ann
              | (_, Some(schema)) => schema
              | (_, None) => ctor_ty_for_ann
              };
            Constructor(ctr, Some(Some(annotation))) |> rewrap;
          | _ =>
            let schema =
              switch (poly_schema) {
              | Some(schema) => schema
              | None => ctor_ty_for_ann
              };
            let elab_type_args =
              List.map(type_args, ~f=arg =>
                Kinding.erase_kind_errors(ctx, arg)
                |> Typ.normalize(ctx)
                |> Typ.all_ids_temp
              );
            ConstructorStaticsHelpers.wrap_typ_param_aps(
              ~rewrap,
              IdTagged.mk_internal(
                [Id.derive_implicit(~salt="elab-ctor", Exp.rep_id(uexp))],
                Constructor(ctr, Some(Some(schema))): Exp.term,
              ),
              elab_type_args,
            );
          };
        /* When the elaboration wraps the constructor in
           `TypAp(_, type_args)`, the resulting expression's syn
           type is the schema's body with the args substituted —
           not the schema itself. Where it agrees with `ana`, refine
           by `ana` so parameterized alias forms propagate; where it
           does not, keep its own type so `add` marks the mismatch
           and settles on `ana` with an ascription. */
        let (elab_syn_ty, syn_ty) =
          switch (type_args, raw_poly_schema) {
          | ([_, ..._], Some({term: Poly(binder, body), _})) =>
            let binders = TPat.binders_of(binder);
            if (List.length(binders) == List.length(type_args)) {
              let inst_ty = Typ.subst_many(type_args, binders, body);
              let elab_syn_ty =
                switch (expectation_mismatch_mark(ctx, ana, inst_ty)) {
                | None => fixed_typ(ctx, ana, inst_ty)
                | Some(_) => inst_ty
                };
              (elab_syn_ty, inst_ty);
            } else {
              (ctor_ty, syn_res);
            };
          | _ => (ctor_ty, syn_res)
          };
        /* The elaboration carries the type normalized; the recorded type
           keeps the aliases written, so messages name them. */
        add(
          ~elab_term,
          ~elab_syn_ty,
          ~syn_ty,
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
          let (ty_in, ty_out, fn_elab, arg, arg_elab, m) =
            switch (Instantiation.of_callee(ctx, fn.elab_syn_ty)) {
            | Some(inst) =>
              let (inst, arg, arg_elab, m) =
                go_instantiating_arg(inst, arg, m);
              let (fn_elab, m) = instantiate_callee(inst, fn, fn_elab, m);
              (
                Instantiation.known(inst, inst.ty_in),
                Instantiation.known(inst, inst.ty_out),
                fn_elab,
                arg,
                arg_elab,
                m,
              );
            | None =>
              let (ty_in, ty_out) =
                MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
              let (arg, arg_elab, m) = go(~ana=ty_in, arg, m);
              (ty_in, ty_out, fn_elab, arg, arg_elab, m);
            };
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
      let utyp_clean = Kinding.erase_kind_errors(ctx, utyp_info.user_term);
      let elab_term =
        TypAp(fn_elab, Typ.normalize(ctx, utyp_clean)) |> rewrap;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      /* `e@<T1, T2>` (a `TypTuple`) instantiates every binder of a
         multi-binder `poly a, b -> …` at once. On an arity mismatch the
         result is unknown, so the body's binders don't leak out. */
      let (elab_syn_ty, marks) =
        switch (option_name) {
        | None => (ty_body, []) /* invalid name matches with no free type variables. */
        | Some(name) =>
          let binders = TPat.binders_of(name);
          let args =
            switch (Typ.term_of(arg_ty)) {
            | TypTuple(ts) => ts
            | _ => [arg_ty]
            };
          let (n_expected, n_actual) = (
            List.length(binders),
            List.length(args),
          );
          n_expected == n_actual
            ? (Typ.subst_many(args, binders, ty_body), [])
            : (
              Unknown(Internal) |> Typ.temp,
              [
                Mark.TypFunApplyArityMismatch({
                  expected: n_expected,
                  actual: n_actual,
                }),
              ],
            );
        };
      add(
        ~elab_term,
        ~elab_syn_ty,
        ~marks,
        ~co_ctx=fn.co_ctx,
        ~probe_targets=fn.probe_targets,
        m,
      );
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
        let num_args = List.length(args);
        let inst = Instantiation.of_callee(ctx, fn.elab_syn_ty);
        let (ty_in, ty_out, args_ctx) =
          switch (inst) {
          | Some(inst) => (inst.ty_in, inst.ty_out, inst.ctx)
          | None =>
            let (ty_in, ty_out) =
              MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
            (ty_in, ty_out, ctx);
          };
        switch (MatchedTyp.args(args_ctx, ty_in, num_args)) {
        | Ok(ty_ins) =>
          let (ty_ins, ty_out, fn_elab, args_infos, args_elabs, m) =
            switch (inst) {
            | Some(inst) =>
              let (inst, analyzed, m) =
                go_instantiating(inst, ty_ins, args, m);
              let (fn_elab, m) = instantiate_callee(inst, fn, fn_elab, m);
              let (args_infos, args_elabs) =
                List.map(args, ~f=arg =>
                  Id.Map.find_exn(analyzed, Exp.rep_id(arg))
                )
                |> List.unzip;
              (
                List.map(ty_ins, ~f=Instantiation.known(inst)),
                Instantiation.known(inst, ty_out),
                fn_elab,
                args_infos,
                args_elabs,
                m,
              );
            | None =>
              let ((args_infos, args_elabs), m) = map_m_go(m, ty_ins, args);
              (ty_ins, ty_out, fn_elab, args_infos, args_elabs, m);
            };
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
    | Forall(p, e) =>
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, p, m);
      let (e, e_elab, m) =
        go(~ctx=p'.ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      /* Re-analyze the binder with the body's co_ctx so its unused warning
         sees uses in the body. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, p, m);
      add(
        ~elab_term=Forall(p_elab, e_elab) |> rewrap,
        ~elab_syn_ty=Atom(Bool) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | TypFun(utpat, body, tfname) =>
      /* `utpat` may be a single binder or a `TPat.Tuple([…])`
         representing a multi-binder `typfun a, b -> e`. Extend the
         context with each binder, and rename the expected Poly's
         binders to the user-written names, all at once: renaming one
         at a time would capture when the names are permuted
         (`typfun b, a -> …` against `poly a, b -> …`). */
      let (name_expected_opt, item) =
        MatchedTyp.poly_pair_tolerant(ctx, ana);
      let m =
        utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m)
        |> snd;
      let (ctx_body, utpat) =
        Typ.bind_tpat_abstract(~skip_base=true, ctx, utpat);
      let user_binders = TPat.binders_of(utpat);
      let mode_body =
        switch (name_expected_opt) {
        | Some(expected_tpat) =>
          let expected_binders = TPat.binders_of(expected_tpat);
          if (List.length(expected_binders) != List.length(user_binders)) {
            /* The abstraction reports the arity mismatch. Keep the rest of
               the expected type for its body, but no expected binder is in
               scope there. A same-named typfun binder could capture it. */
            let args =
              List.map(expected_binders, ~f=_ =>
                Unknown(Internal) |> Typ.temp
              );
            Typ.subst_many(args, expected_binders, item);
          } else {
            /* A binder the user did not name (or named after a base
               type, an error) keeps the expected name. */
            let args =
              List.map2_exn(
                expected_binders, user_binders, ~f=(exp_b, user_b) =>
                switch (
                  TPat.tyvar_of_utpat(user_b),
                  TPat.tyvar_of_utpat(exp_b),
                ) {
                | (Some(name), _) when !Ctx.is_base_typ(name) =>
                  Var(name) |> Typ.temp
                | (_, Some(name)) => Var(name) |> Typ.temp
                | (_, None) => Unknown(Internal) |> Typ.temp
                }
              );
            Typ.subst_many(args, expected_binders, item);
          };
        | None => item
        };
      /* Only an inserted TypFun passes its chain through to the same
         source expression. A written TypFun starts with an empty chain. */
      let (body, body_elab, m) =
        go(~ctx=ctx_body, ~ana=mode_body, ~chain, body, m);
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
      /* `let x : a -> a = …` quantifies `a` (ImplicitQuantification). */
      let p = ImplicitQuantification.quantify_let_pat(~ctx, p);
      /* `let f = fun (x : a) -> …` quantifies `a` at the function literal */
      let generalize = ImplicitQuantification.generalizes(p);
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
      let probe =
        lazy(go(~ctx=p_syn.ctx, ~ana=p_syn.ty, ~generalize, def, Map.empty));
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
                /* A derivation's quotes look variables up without
                   recording them in co_ctx, so the probe can't stand in */
                | Info.InfoDrv(_) => None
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
            | None => go(~ana=p_syn.ty, ~generalize, def, m)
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
            let (def_base2, _, _) =
              go(~ctx=def_ctx, ~ana=p_syn.ty, ~generalize, def, m);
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
            let (def, def_elab, m) =
              go(~ctx=def_ctx, ~ana, ~generalize, def, m);
            (def, def_elab, def_ctx, m, ty_p_ana);
          };
        };
      /* Inject module type exports into body context */
      let p_ana_ctx =
        switch (module_items) {
        /* Under an implicit `typfun`, a module literal exports no type
           aliases, just as under an explicit one (2955/F12). */
        | Some(_) when ImplicitQuantification.is_implicit_typfun(def_elab) => p_ana_ctx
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
      /* A module binding takes its definition directly as checked. In
         particular a module literal lowers to lets returning a labeled
         tuple. Aligning those lets as a singleton field wraps it twice. */
      let def_elab =
        is_module_binding
          ? def_elab
          : LabeledTupleHelpers.align_exp_if_needed(ctx, p_syn.ty, def_elab);
      let (elab_term, m) =
        if (!requires_fixf) {
          let def_elab = Exp.add_name(Pat.get_var(p), def_elab);
          (Let(p_elab, def_elab, body_elab) |> rewrap, m);
        } else {
          let def_elab =
            Exp.add_name(
              Option.map(~f=s => s ++ "+", Pat.get_var(p)),
              def_elab,
            );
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
    | Theorem({term: Var(_), _} as p, e1, e2) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      let (p', _, _) =
        go_pat(
          ~is_synswitch=false,
          ~co_ctx=CoCtx.empty,
          ~ana=Typ.fresh(ProofOf(e1)),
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
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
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
        ~marks=[BadTheorem(e2.elab_syn_ty)],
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
      let (_, e_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=ProofObject(e_elab) |> rewrap,
        ~elab_syn_ty=Typ.temp(ProofOf(e)),
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      ); // TODO[Matt]: do types need coctxs now?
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
      let typat' = TPat.unwrap_parens(typat);
      let alias =
        switch (typat'.term) {
        | Var(written) when !Ctx.is_base_typ(written) =>
          Some((written, typat', None))
        | Param(head, head_params) =>
          let head = TPat.unwrap_parens(head);
          switch (TPat.head_name_of(head)) {
          | Some(written) when !Ctx.is_base_typ(written) =>
            Some((written, head, Some(head_params)))
          | Some(_)
          | None => None
          };
        | Var(_)
        | Tuple(_)
        | Parens(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => None
        };
      switch (alias) {
      | Some((written, head_tpat, head_params_opt)) =>
        /* The definition may refer to the alias itself, and for
           `type T(a, b) = …` also to its head parameters. Bind both
           through Typ.bind_tvar so names shadowing outer bindings are
           renamed apart before resolving utyp. */
        let (ctx_self_init, name, bound_head) =
          Typ.bind_tvar(
            ctx,
            ~name=written,
            ~typ_kind=TypKind.Unknown,
            head_tpat,
            Abstract,
          );
        let (ctx_for_utyp_init, bound_head_params) =
          switch (head_params_opt) {
          | Some(head_params) =>
            let (ctx', rev_params) =
              List.fold_left(
                head_params,
                ~init=(ctx_self_init, []),
                ~f=((ctx, acc), p) => {
                  let (ctx, p) =
                    Typ.bind_tpat_abstract(~skip_base=true, ctx, p);
                  (ctx, [p, ...acc]);
                },
              );
            (ctx', List.rev(rev_params));
          | None => (ctx_self_init, [])
          };
        let def_written = Typ.resolve_vars(ctx_for_utyp_init, utyp);
        let kind =
          switch (head_params_opt) {
          | Some(_) =>
            TypKind.arrows(
              List.map(~f=_ => TypKind.Type, bound_head_params),
              Kinding.kind_of_typ(ctx_for_utyp_init, def_written),
            )
          | None => Kinding.kind_of_typ(ctx_self_init, def_written)
          };
        let ctx_self =
          Typ.bind_named(ctx, ~name, ~typ_kind=kind, bound_head, Abstract);
        let extend_bound_params = (ctx, params) =>
          List.fold_left(params, ~init=ctx, ~f=(ctx, param) =>
            switch (TPat.tyvar_of_utpat(param)) {
            | Some(param_name) when !Ctx.is_base_typ(param_name) =>
              Typ.bind_named(ctx, ~name=param_name, param, Abstract)
            | Some(_)
            | None => ctx
            }
          );
        let ctx_for_utyp = extend_bound_params(ctx_self, bound_head_params);
        /* Desugar Sig types so that type aliases like `type T = {let x : Int}`
           store Prod([TupLabel(...)]) rather than Sig([...]) in the context.
           This ensures meet/join can unify them with module expression types.
           Ill-kinded parts of the definition, already marked, act as `?`. */
        let utyp_desugared =
          Typ.desugar_sig(ctx_for_utyp, def_written)
          |> Kinding.erase_kind_errors(~any_kind=true, ctx_for_utyp);
        /* What the alias stands for: its type function (built from the
           head's parameters for `type T(a, b) = …`), recursive when the
           definition mentions the alias. */
        let ty_fun =
          switch (bound_head_params) {
          | [] => utyp_desugared
          | [param] => TypAbs(param, utyp_desugared) |> Typ.temp
          | [_, ..._] =>
            TypAbs(TPat.fresh(Tuple(bound_head_params)), utyp_desugared)
            |> Typ.temp
          };
        let def = Typ.recursive_def(bound_head, ty_fun);
        let m =
          utpat_to_info_map(
            ~at_alias_head=true,
            ~alias_kind=kind,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~warnings=Warning.type_binding(written, def),
            typat,
            m,
          )
          |> snd;
        let bind = ty =>
          Typ.bind_named(
            ctx,
            ~name,
            ~typ_kind=kind,
            bound_head,
            Singleton(ty),
          );
        /* ctx_def: where the definition's info is read. The alias is in
           scope there, as it was where its names were resolved. */
        let (ty_def, ctx_def, ctx_body) =
          switch (def) {
          | Plain =>
            let ty = Typ.unbound_to_unknown(ctx, ty_fun);
            (ty, ctx_self, bind(ty));
          | Recursive(ty_rec) =>
            let ty_rec = Typ.unbound_to_unknown(ctx, ty_rec);
            let ctx_def = bind(ty_rec);
            (ty_rec, ctx_def, ctx_def);
          };
        /* Constructors only for a definition that is itself a sum: an
           alias of an application, `type IntOption = Option(Int)`, must
           not shadow `Some`'s polymorphic schema with a monomorphic one. */
        let rec defines_sum = (ty: Typ.t) =>
          switch (Typ.term_of(ty)) {
          | Parens(ty)
          | Rec(_, ty) => defines_sum(ty)
          | Sum(_) => true
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Label(_)
          | ExplicitNonlabel
          | Var(_)
          | Projector(_)
          | ProdProjection(_)
          | List(_)
          | Arrow(_)
          | TupLabel(_)
          | ProdExtension(_)
          | Prod(_)
          | Poly(_)
          | ProofOf(_)
          | Sig(_)
          | TypTuple(_)
          | TypAbs(_)
          | TypParamAp(_) => false
          };
        let ty_def_inner =
          switch (Typ.term_of(ty_def)) {
          | Rec(_, inner) => inner
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Label(_)
          | ExplicitNonlabel
          | Var(_)
          | Parens(_)
          | Projector(_)
          | ProdProjection(_)
          | List(_)
          | Arrow(_)
          | TupLabel(_)
          | ProdExtension(_)
          | Prod(_)
          | Sum(_)
          | Poly(_)
          | ProofOf(_)
          | Sig(_)
          | TypTuple(_)
          | TypAbs(_)
          | TypParamAp(_) => ty_def
          };
        let (param_groups, def_body) = Typ.typabs_binders(ty_def_inner);
        let ctrs =
          switch (param_groups) {
          | _ when !defines_sum(def_body) => None
          | [] => Typ.get_sum_constructors(ctx, ty_def)
          | [_, ..._] =>
            Typ.get_sum_constructors(
              extend_bound_params(ctx_def, List.concat(param_groups)),
              def_body,
            )
          };
        let ctx_body =
          switch (ctrs) {
          | Some(sm) =>
            Ctx.add_ctrs_with_params(ctx_body, name, param_groups, sm)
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
        let ty_escape = Typ.subst(ty_def, bound_head, ty_body);
        /* The definition as resolved above, where the alias and any
           head parameters bind themselves, so the info names each binder
           as ty_def does. */
        let m =
          resolved_utyp_to_info_map(
            ~ctx=extend_bound_params(ctx_def, bound_head_params),
            ~ancestors=ancestors_inclusive,
            ~expects=TypExpectation.AnyKindExpected,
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
          ~syn_ty=Typ.subst(ty_def, bound_head, syn_ty_body),
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      | None =>
        let m =
          utpat_to_info_map(
            ~at_alias_head=true,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            typat,
            m,
          )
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
          utyp_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~expects=TypExpectation.AnyKindExpected,
            utyp,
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
          ~elab_syn_ty=ty_body,
          ~syn_ty=syn_ty_body,
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      };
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
      let (expanded_info, expanded_elab, m) =
        uexp_to_info_map_core(
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~is_module_binding=true,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          expanded,
          m,
        );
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
      add(
        ~elab_term=ModuleHelpers.moduleexp_elab(expanded_elab),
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
      let (p, p_elab, m) = go(~ctx, ~ana, p, ~duplicate_bindings, m);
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
      /* When the expected type says nothing about a polymorphic
         constructor's type arguments (`case o | Some(n) => …` with `o`
         unannotated), it is used at unknown ones, as in expressions,
         rather than as its `poly` schema. */
      let syn_ctr =
        switch (ty, syn_ctr.term) {
        | (None, Poly(binder, body)) =>
          let binders = TPat.binders_of(binder);
          let args =
            ConstructorStaticsHelpers.instantiation_args_for(
              ~allow_poly=false,
              ctx,
              ctr,
              ana,
            );
          List.length(args) == List.length(binders)
            ? Typ.subst_many(args, binders, body) : syn_ctr;
        | _ => syn_ctr
        };
      let elab_ty =
        switch (
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, ctr),
          ConstructorStaticsHelpers.lookup_ctr_for_ana(ctx, ctr, ana),
        ) {
        | (Some(ana_ty), _) =>
          Some(Typ.normalize(ctx, ana_ty) |> Typ.all_ids_temp)
        | (_, Some(_)) =>
          Some(Typ.normalize(ctx, syn_ctr) |> Typ.all_ids_temp)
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
        ~elab_term=
          Asc(
            p_elab,
            Typ.normalize(
              ctx,
              Kinding.erase_kind_errors(ctx, ann.user_term),
            ),
          )
          |> rewrap,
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
    Kinding.erase_kind_errors(ctx, info.user_term)
    |> Typ.desugar_sig(ctx)
    |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and its binders, named apart
   there, bind as they are named. */
and resolved_utyp_to_info_map =
    (
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      /* [utyp] is a type application's argument, or a slot of its
         multi-argument group, where `_` defers the slot. */
      ~deferrable=false,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  open TypExpectation;
  /* When called with `AnyKindExpected`, skip the strict-Type check —
     the surrounding context (an alias body) is happy with any kind. */
  let kind_marks_for_expected_type =
      (~expects: TypExpectation.t, actual: TypKind.t): list(Mark.t) => {
    switch (expects) {
    | AnyKindExpected => []
    | TypeExpected
    | LabelExpected(_)
    | LabelProjectionExpected(_)
    | ProductExpected
    | ConstructorExpected(_)
    | VariantExpected(_) =>
      TypKind.consistent(actual, TypKind.Type)
        ? []
        : [
          Mark.TypKindMismatch({
            expected: TypKind.Type,
            actual,
          }),
        ]
    };
  };
  let ids = IdTagged.ids(utyp);
  let term = IdTagged.term_of(utyp);
  let status_for_node =
      (
        ~expects=expects,
        ~typ_kind: TypKind.t,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        utyp: Typ.t,
      )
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
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdProjection(pty, l),
      ) =>
      switch (Typ.weak_head_normalize(ctx, pty), l.term) {
      | ({term: Prod(tys), _}, Label(l)) =>
        switch (Typ.project_type(tys, l)) {
        | Some(ty') =>
          switch (kind_marks_for_expected_type(~expects, typ_kind)) {
          | [] =>
            ok(
              Message.WHNormalizedTo({
                unnormalized: utyp,
                whnormalized: ty',
              }),
            )
          | [mark, ..._] => err(mark)
          }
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
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdExtension(t1, t2),
      ) =>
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
    | (TypeExpected | AnyKindExpected, Var(name)) =>
      let kind_marks = kind_marks_for_expected_type(~expects, typ_kind);
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false => err(TypFreeTypeVariable(TyVar.written(name)))
        | true =>
          switch (kind_marks) {
          | [] => ok(Message.Type(Var(name) |> Typ.temp))
          | [mark, ..._] => err(mark)
          }
        }
      | true =>
        switch (kind_marks) {
        | [] =>
          ok(Message.TypeAlias(name, Typ.weak_head_normalize(ctx, utyp)))
        | [mark, ..._] => err(mark)
        }
      };
    | (TypeExpected | AnyKindExpected, Label(_))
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
    | (TypeExpected | AnyKindExpected, TypTuple(_)) =>
      /* `TypTuple` is the multi-arg bundle inside a `TypParamAp` —
         not a stand-alone type. Elements are checked at the
         enclosing `TypParamAp` site. */
      ok(Message.Default)
    | (TypeExpected | AnyKindExpected, TypParamAp(fn, _arg)) =>
      /* `T(a, …)` parses as `TypParamAp(T, TypTuple([a, …]))`;
         single-arg `T(a)` arrives as `TypParamAp(T, a)`. We treat
         the latter as a length-1 list against the callee's kind. A
         deferred slot (`_`, None in `slot_kinds`) counts toward the
         arity and makes the application a type function of the
         deferred slots.

         The "result has kind `Type`" check is gated on the
         expectation: in `AnyKindExpected` (alias-body) position the
         result may legitimately have a higher kind (e.g. partial
         application `T(String) :: Type -> Type`, or
         `Result(String, _) :: Type -> Type`), and the alias just
         inherits it. In `TypeExpected` position the result must be
         `Type`. */
      let (fn_kind, slot_kinds) =
        switch (ap_kinds) {
        | Some(kinds) => kinds
        | None => (TypKind.Unknown, [])
        };
      switch (fn_kind) {
      | TypKind.Unknown =>
        /* Callee kind unknown (e.g. unbound type var). Don't pile
           a "cannot apply" mark on top of the free-variable mark
           already reported at the callee. */
        ok(Message.Type(utyp))
      | TypKind.Type => err(Mark.TypParamApplyNonArrowKind(fn_kind))
      | TypKind.Arrow(expected, _) =>
        /* The callee's result, abstracted over any deferred slots,
           whatever kinds the supplied arguments have (marked there). */
        let applied = TypKind.apply_slots_kind(fn_kind, slot_kinds);
        let n_expected = List.length(expected);
        let n_actual = List.length(slot_kinds);
        if (n_expected != n_actual) {
          err(
            Mark.TypParamApplyArityMismatch({
              callee: fn,
              callee_kind: fn_kind,
              expected: n_expected,
              actual: n_actual,
            }),
          );
        } else if (/* Each supplied argument was already visited under
                      `TypeExpected` (including elements of `TypTuple`), so
                      an ill-kinded argument where `Type` is expected
                      already carries its own `TypKindMismatch`. Only flag
                      on the application itself if a parameter expects a
                      non-`Type` kind. */
                   List.exists2_exn(expected, slot_kinds, ~f=(exp_k, slot) =>
                     !TypKind.equal(exp_k, TypKind.Type)
                     && !Option.for_all(slot, ~f=TypKind.consistent(exp_k))
                   )) {
          let arg_kinds =
            List.map(slot_kinds, ~f=Option.value(~default=TypKind.Type));
          err(
            Mark.TypKindMismatch({
              expected:
                switch (expected) {
                | [k] => k
                | [] => TypKind.Arrow(expected, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(expected, TypKind.Type)
                },
              actual:
                switch (arg_kinds) {
                | [k] => k
                | [] => TypKind.Arrow(arg_kinds, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(arg_kinds, TypKind.Type)
                },
            }),
          );
        } else if (TypExpectation.equal(expects, TypeExpected)
                   && !TypKind.consistent(applied, TypKind.Type)) {
          err(
            Mark.TypKindMismatch({
              expected: TypKind.Type,
              actual: applied,
            }),
          );
        } else {
          switch (applied) {
          | Arrow(_) => ok(Message.TypeFunction(utyp, applied))
          | Type
          | Unknown => ok(Message.Type(utyp))
          };
        };
      };
    | (TypeExpected | AnyKindExpected, _) =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] =>
        switch (typ_kind) {
        | Arrow(_) => ok(Message.TypeFunction(utyp, typ_kind))
        | Type
        | Unknown => ok(Message.Type(utyp))
        }
      | [mark, ..._] => err(mark)
      }
    };
  };
  let add_with_status =
      (
        ~expects=expects,
        ~utyp=utyp,
        ~typ_kind: TypKind.t,
        ~marks: list(Mark.t),
        ~message: option(Message.t),
        ~warnings=[],
        m,
      ) => {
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
      marks,
      message,
      expects,
      typ_kind,
      warnings,
      user_term: utyp,
    };
    (info, add_info(ids, InfoTyp(info), m));
  };
  let add =
      (
        ~expects=expects,
        ~typ_kind: TypKind.t,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ~warnings=[],
        m,
      ) => {
    let (marks, ok_msg) =
      status_for_node(~expects, ~typ_kind, ~ap_kinds?, utyp);
    add_with_status(
      ~expects,
      ~typ_kind,
      ~marks,
      ~message=Option.map(~f=x => Message.TypOk(x), ok_msg),
      ~warnings,
      m,
    );
  };
  let ancestors_inclusive = [Typ.rep_id(utyp)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (
        ~ctx=ctx,
        ~expects=TypExpectation.TypeExpected,
        ~deferrable=false,
        t: Typ.t,
        m: Map.t,
      ) =>
    resolved_utyp_to_info_map(
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~expects,
      ~deferrable,
      t,
      m,
    );
  switch (term) {
  | Unknown(Hole(MultiHole(tms))) =>
    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(~typ_kind=TypKind.Unknown, m);
  | Unknown(_) => add(~typ_kind=TypKind.Unknown, m)
  | DrvQuoteTy(_)
  | Atom(_) => add(~typ_kind=TypKind.Type, m)
  | Var(name) =>
    /* Names are resolved in this function's status rules */
    let typ_kind =
      switch (Ctx.lookup_tvar_typ_kind(ctx, name)) {
      | Some(kind) => kind
      | None when Ctx.is_base_typ(name) => TypKind.Type
      | None => TypKind.Unknown
      };
    add(~typ_kind, m);
  | List(t) => add(~typ_kind=TypKind.Type, go(t, m) |> snd)
  | Parens(t)
  | Projector(_, t) =>
    switch (expects) {
    | TypeExpected
    | AnyKindExpected
    | ProductExpected =>
      let (inner_info, m) = go(~expects, t, m);
      add_with_status(
        ~typ_kind=inner_info.typ_kind,
        ~marks=inner_info.marks,
        ~message=inner_info.message,
        m,
      );
    | VariantExpected(_)
    | ConstructorExpected(_)
    | LabelExpected(_)
    | LabelProjectionExpected(_) =>
      /* Parenthesized or projected forms are not valid constructor
         variants or labels; analyze the inner type as a normal type
         and let `status_for_node` report `TypWantConstructorFoundType`
         or `TypWantLabel` on the wrapper. */
      let (inner_info, m) = go(t, m);
      add(~typ_kind=inner_info.typ_kind, m);
    }
  | Arrow(t1, t2) =>
    let m = go(t1, m) |> snd;
    let m = go(t2, m) |> snd;
    add(~typ_kind=TypKind.Type, m);
  | TypParamAp(t1, t2) =>
    /* The callee `t1` isn't in `TypeExpected` position — its kind
       is constrained by the enclosing `TypParamAp`, not required
       to be `Type`. Recurse with `AnyKindExpected` so `t1` and any
       parenthesized/projected callee inside it don't get spurious
       `TypKindMismatch` marks, then show a "has kind …" summary
       on `t1` when it has no marks. */
    let (fn_info, m) = go(~expects=AnyKindExpected, t1, m);
    let fn_kind = fn_info.typ_kind;
    let m =
      List.is_empty(fn_info.marks)
        ? add_info(
            IdTagged.ids(t1),
            InfoTyp({
              ...fn_info,
              message: Some(Message.TypOk(Message.Kind(fn_kind))),
            }),
            m,
          )
        : m;
    let (arg_info, m) = go(~deferrable=true, t2, m);
    /* A deferred slot (`_`) is None: it has no kind of its own to
       check, and makes the application a type function. */
    let slot_kind = (slot: Typ.t, info: option(Info.typ)) =>
      TypDeferral.is_deferral(slot)
        ? None
        : Some(
            Option.value_map(info, ~default=TypKind.Unknown, ~f=info =>
              info.typ_kind
            ),
          );
    let slot_kinds =
      switch (TypDeferral.group(t2)) {
      | Some(ts) =>
        List.map(ts, ~f=t => slot_kind(t, Map.lookup_typ(Typ.rep_id(t), m)))
      | None => [slot_kind(t2, Some(arg_info))]
      };
    /* Even when ill-kinded, the application has the kind its callee and
       arity give it, or an unknown kind: it or its argument carries the
       mark, so `Result(Option, _)(Int)` is not marked again. */
    let typ_kind = TypKind.apply_slots_kind(fn_kind, slot_kinds);
    add(~typ_kind, ~ap_kinds=(fn_kind, slot_kinds), m);
  | TypTuple(ts) =>
    /* `TypTuple` is the multi-arg bundle in a `TypParamAp`; the
       node itself is checked at its parent's site. Recurse so each
       element gets its own kind info; as a type application's
       argument, each element is a slot `_` may defer. */
    let m = map_m(go(~deferrable), ts, m) |> snd;
    add(~typ_kind=TypKind.Type, m);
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
    add(~typ_kind=TypKind.Type, m);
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
    /* `M.T`: resolve through the module's labeled-tuple exports so a
       parameterized export records its full `(Type, …) -> Type` kind. */
    let typ_kind = {
      let resolved = Typ.weak_head_normalize(ctx, utyp);
      switch (resolved.term) {
      | ProdProjection(_) => TypKind.Type
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Label(_)
      | ExplicitNonlabel
      | Var(_)
      | Parens(_)
      | Projector(_)
      | List(_)
      | Arrow(_)
      | TupLabel(_)
      | ProdExtension(_)
      | Prod(_)
      | Sum(_)
      | Poly(_)
      | ProofOf(_)
      | Sig(_)
      | TypTuple(_)
      | TypAbs(_)
      | TypParamAp(_)
      | Rec(_) => Kinding.kind_of_typ(ctx, resolved)
      };
    };
    add(~typ_kind, m);
  | ProdExtension(t1, t2) =>
    let m = go(~expects=ProductExpected, t1, m) |> snd;
    let m = go(~expects=ProductExpected, t2, m) |> snd;
    add(~typ_kind=TypKind.Type, m);
  | ExplicitNonlabel =>
    let ancestors = List.tl_exn(ancestors_inclusive); // Recover original ancestors

    /* In an argument slot, `_` defers the slot (`Result(String, _)`):
       it stands for the type argument supplied later, of kind `Type`.
       Anywhere else it is not a type. */
    let info: Info.typ =
      deferrable
        ? {
          cls: Typ(Deferral),
          ctx,
          ancestors,
          marks: [],
          message: Some(Message.TypOk(Message.Kind(TypKind.Type))),
          expects,
          typ_kind: TypKind.Type,
          user_term: utyp,
          warnings: [],
        }
        : {
          cls: Typ(ExplicitNonlabel),
          ctx,
          ancestors,
          marks: [Mark.BadToken("_")],
          message: None,
          expects,
          typ_kind: TypKind.Type,
          user_term: utyp,
          warnings: [],
        };
    (info, add_info(ids, InfoTyp(info), m));
  | TupLabel({term: ExplicitNonlabel, _} as label, t) =>
    let (t_info, m) = go(t, m);

    let label_info: Info.typ = {
      cls: Typ(ExplicitNonlabel),
      ctx,
      ancestors: ancestors_inclusive,
      marks: [],
      message: Some(Message.TypOk(Message.EmptyLabel)),
      expects,
      typ_kind: TypKind.Type,
      user_term: utyp,
      warnings: [],
    };

    let m = add_info(label.annotation.ids, InfoTyp(label_info), m);
    add_with_status(
      ~expects=TypeExpected,
      ~utyp=t,
      ~typ_kind=t_info.typ_kind,
      ~marks=t_info.marks,
      ~message=t_info.message,
      m,
    );
  | TupLabel(label, t) =>
    let expects_label =
      switch (expects) {
      | LabelExpected(_) => expects
      | _ => LabelExpected(Unique, [])
      };
    let m = go(~expects=expects_label, label, m) |> snd;
    let m = go(t, m) |> snd;
    add(~expects=TypeExpected, ~typ_kind=TypKind.Type, m);
  | Label(_) => add(~typ_kind=TypKind.Type, m)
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
    add(~typ_kind=TypKind.Type, m);
  | Poly(utpat, tbody) =>
    /* `utpat` may be a single binder (`Var`) or `TPat.Tuple([…])`
       representing `poly a, b, … -> body`. The binder's own info shows
       it as written; the body's context binds each resolved name. */
    let m =
      utpat_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.to_written(utpat),
        m,
      )
      |> snd;
    let body_ctx =
      List.fold_left(
        ~f=
          (ctx, b: TPat.t) =>
            switch (TPat.tyvar_of_utpat(b)) {
            | Some(name) => Typ.bind_named(ctx, ~name, b, Abstract)
            | None => ctx
            },
        ~init=ctx,
        TPat.binders_of(utpat),
      );
    let m =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        m,
      )
      |> snd;
    add(~typ_kind=TypKind.Type, m);
  | TypAbs(utpat, tbody) =>
    let m =
      utpat_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.to_written(utpat),
        m,
      )
      |> snd;
    let body_ctx =
      List.fold_left(
        ~f=
          (ctx, b: TPat.t) =>
            switch (TPat.tyvar_of_utpat(b)) {
            | Some(name) => Typ.bind_named(ctx, ~name, b, Abstract)
            | None => ctx
            },
        ~init=ctx,
        TPat.binders_of(utpat),
      );
    let (body_info, m) =
      resolved_utyp_to_info_map(
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        /* The body may itself be a `TypAbs` (curried alias) or a
           partial `TypParamAp` whose result is an arrow kind; the
           outer `TypAbs` already accounts for that extra arrow in
           its own kind, so don't re-flag it here. */
        ~expects=AnyKindExpected,
        m,
      );
    let n = List.length(TPat.binders_of(utpat));
    let typ_kind =
      TypKind.arrows(List.init(n, ~f=_ => TypKind.Type), body_info.typ_kind);
    add(~typ_kind, m);
  | ProofOf(e) =>
    let (_, _, m) =
      uexp_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana=Atom(Bool) |> Typ.temp,
        e,
        m,
      );
    add(~typ_kind=TypKind.Type, m);
  | Rec(utpat, tbody) =>
    switch (TPat.tyvar_of_utpat(utpat)) {
    | Some(name) =>
      let m =
        utpat_to_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          TPat.rename(TyVar.of_written(TyVar.written(name)), utpat),
          m,
        )
        |> snd;
      let body_ctx =
        Typ.bind_named(
          ctx,
          ~name,
          TPat.unwrap_parens(utpat),
          Singleton(utyp),
        );
      let (body_info, m) =
        resolved_utyp_to_info_map(
          tbody,
          ~ctx=body_ctx,
          ~ancestors=ancestors_inclusive,
          ~expects=TypeExpected,
          m,
        );
      add(
        ~typ_kind=body_info.typ_kind,
        ~warnings=Warning.rec_type(utpat, utyp),
        m,
      );
    | None =>
      let (body_info, m) =
        resolved_utyp_to_info_map(
          tbody,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~expects=TypeExpected,
          m,
        );
      let m =
        utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, utpat, m)
        |> snd;
      add(~typ_kind=body_info.typ_kind, m);
    }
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
    add(~typ_kind=TypKind.Type, m);
  };
}
and utpat_to_info_map =
    (
      ~at_alias_head=false,
      ~alias_kind: option(TypKind.t)=?,
      ~ctx,
      ~ancestors,
      ~warnings=[],
      ~duplicate_binders: list(TyVar.t)=[],
      utpat: TPat.t,
      m: Map.t,
    )
    : (Info.tpat, Map.t) => {
  /* `at_alias_head`: this is the tpat of a `type … = …` declaration,
     the only place the `T(a, b)` form (`TPat.Param`) is allowed.
     `alias_kind`: the alias's kind, as computed by `TyAlias`.
     `duplicate_binders`: names bound more than once by the enclosing
     binder list (`poly a, a`) or alias head (`type E(a, a)`); a `Var`
     among them is marked, as duplicate pattern variables are. */
  let ids = IdTagged.ids(utpat);
  let term = IdTagged.term_of(utpat);
  let rec status_for_node =
          (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    /* `Parens` is transparent — the cursor inspector entry for a
       parens tile shows the inner node's info (class and message),
       matching the exp/pat/typ convention. */
    | Parens(inner) => status_for_node(inner)
    | EmptyHole => ([], Some(Message.Empty))
    | Var(name) when Ctx.is_base_typ(name) => (
        [TPatShadowsType(TyVar.written(name), BaseTyp)],
        None,
      )
    | Var(name) when List.mem(duplicate_binders, name, ~equal=TyVar.equal) => (
        [
          Mark.DuplicateVar(
            TyVar.written(name),
            Unknown(Internal) |> Typ.temp,
          ),
        ],
        None,
      )
    | Var(name) =>
      let written = TyVar.written(name);
      /* At the alias's head, the alias being defined isn't yet in
         ctx, so prefer the caller-supplied `alias_kind` over the
         lookup. */
      switch (alias_kind, Ctx.lookup_tvar_typ_kind(ctx, name)) {
      | (Some(kind), _) when at_alias_head => (
          [],
          Some(
            Message.TypeAlias({
              name: written,
              kind,
            }),
          ),
        )
      | (_, Some(kind)) when Ctx.is_abstract(ctx, name) => (
          [],
          Some(
            Message.TypeParameter({
              name: written,
              kind,
            }),
          ),
        )
      | (_, Some(kind)) => (
          [],
          Some(
            Message.TypeAlias({
              name: written,
              kind,
            }),
          ),
        )
      /* not yet in scope: the alias being defined, or a binder */
      | (_, None) when at_alias_head => (
          [],
          Some(
            Message.TypeAlias({
              name: written,
              kind: TypKind.Type,
            }),
          ),
        )
      | (_, None) => (
          [],
          Some(
            Message.TypeParameter({
              name: written,
              kind: TypKind.Type,
            }),
          ),
        )
      };
    | Param(head, _params) when !at_alias_head =>
      let name =
        TPat.head_name_of(head)
        |> Option.map(~f=TyVar.written)
        |> Option.value(~default="?");
      ([Mark.TPatParamNotAtAliasHead(name)], None);
    | Param(head, params) =>
      switch (TPat.head_name_of(head)) {
      | Some(name) when Ctx.is_base_typ(name) => (
          [TPatShadowsType(TyVar.written(name), BaseTyp)],
          None,
        )
      | Some(name) =>
        /* Prefer the caller-supplied kind over `of_param_count`,
           which counts only surface params and would miss any
           `TypAbs` tail in the body. */
        let kind =
          switch (alias_kind) {
          | Some(k) => k
          | None => TypKind.of_param_count(List.length(params))
          };
        (
          [],
          Some(
            Message.TypeAlias({
              name: TyVar.written(name),
              kind,
            }),
          ),
        );
      | None => ([TPatNotAVar(Other)], None)
      }
    | Tuple(_) => ([], Some(Message.Default))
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
  | Param(head, params) =>
    /* The head is a sibling AST node with its own tile id. Recurse
       so it gets an info entry at its own id; in valid alias-head
       position, override it with one carrying the alias's kind.
       Sub-tpats are always visited with `at_alias_head=false`. */
    let m =
      utpat_to_info_map(~ctx, ~ancestors=ancestors_inclusive, head, m) |> snd;
    let m =
      if (at_alias_head) {
        let head_kind = TypKind.of_param_count(List.length(params));
        let head_message =
          switch (TPat.head_name_of(head)) {
          | Some(name) when Ctx.is_base_typ(name) => None
          | Some(name) =>
            Some(
              Message.TPatOk(
                Message.TypeAlias({
                  name: TyVar.written(name),
                  kind: head_kind,
                }),
              ),
            )
          | None => None
          };
        let head_info: Info.tpat = {
          cls: Cls.TPat(TPat.cls_of_term(head.term)),
          ancestors: ancestors_inclusive,
          marks:
            switch (TPat.head_name_of(head)) {
            | Some(name) when Ctx.is_base_typ(name) => [
                TPatShadowsType(TyVar.written(name), BaseTyp),
              ]
            | Some(_)
            | None => []
            },
          message: head_message,
          warnings: [],
          ctx,
          user_term: head,
        };
        add_info(IdTagged.ids(head), InfoTPat(head_info), m);
      } else {
        m;
      };
    let param_ctx =
      List.fold_left(
        ~f=
          (ctx, param) =>
            switch (TPat.tyvar_of_utpat(param)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  id: TPat.rep_id(param),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        params,
      );
    let duplicate_binders = TPat.duplicate_binders(params);
    let m =
      List.fold_left(
        ~f=
          (m, param) =>
            utpat_to_info_map(
              ~ctx=param_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              param,
              m,
            )
            |> snd,
        ~init=m,
        params,
      );
    add(m);
  | Tuple(tps) =>
    /* `Tuple` is a binder list for `Poly`/`TypFun`/`TypAbs`/`Rec`.
       Each element is a single binder; recurse with each extending
       a local tvar context so siblings see each other as abstract
       type parameters. */
    let elt_ctx =
      List.fold_left(
        ~f=
          (ctx, tp) =>
            switch (TPat.tyvar_of_utpat(tp)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  id: TPat.rep_id(tp),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        tps,
      );
    let duplicate_binders = TPat.duplicate_binders(tps);
    let m =
      List.fold_left(
        ~f=
          (m, tp) =>
            utpat_to_info_map(
              ~ctx=elt_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              tp,
              m,
            )
            |> snd,
        ~init=m,
        tps,
      );
    add(m);
  | Parens(inner) =>
    /* `Parens` is transparent — propagate `at_alias_head` and `alias_kind`
       so e.g. `type (T(a)) = …` recognizes the inner `T(a)` as an alias
       head with the right kind. */
    let m =
      utpat_to_info_map(
        ~at_alias_head,
        ~alias_kind?,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~duplicate_binders,
        inner,
        m,
      )
      |> snd;
    add(m);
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
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? mk((ana, ctx, exp, probe_ids)) : (Id.Map.empty, Exp.fresh(Tuple([])));
