/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;
include StaticsBase;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

/* How many quotation bodies the analysis is inside. An antiquote in one is
   code of a type known only once spliced, and its expression has already
   been analyzed by the enclosing Quote case, in the quotation's lexical
   scope; outside every quotation an antiquote is an error. */
let quote_depth = ref(0);
/* The application on the right of `let ^b = ^a(args) in`, while that let
   is analyzed: there, applying a livelit that takes value parameters is an
   abbreviation, and anywhere else it is a use missing them. */
let livelit_abbrev_site: ref(option(Id.t)) = ref(None);

/* How many times each expression is analyzed, by its id, with the
   expression itself. Off (None) except under `hazel analyze
   --count-passes`. In a one-pass checker every count is 1; a count above 1
   is a re-analysis, and re-analyses nested in one another multiply, which
   is how a program's checking time stops being linear in its size. */
let pass_counts: ref(option(Stdlib.Hashtbl.t(Id.t, (int, Exp.t)))) =
  ref(None);

/* The livelits a module body binds, by the module expression's id: its
   `let ^f`s, and its sub-modules' members already qualified (`Inner.f`).
   The Module case fills it from the context at the end of the body's
   lowering; the `let` that binds the module reads it, and puts each in
   its body's context as `M.f` (UserLivelit.requalify). Without it they
   never leave the body: a module's type carries values, not livelits. */
let module_livelits: Stdlib.Hashtbl.t(Id.t, list(LivelitCtx.raw_livelit)) =
  Stdlib.Hashtbl.create(8);

/* (^ticket(1071)) A query value is a labeled tuple, by convention:
     (foreign_ref = ForeignRef, period = Float, project = ? -> T)
   Foreign data read through T's ordinary syntax: a field read or a case on
   an expression of such a type elaborates to a call of foreign_query, the
   read inside the projection. query_answer_typ answers T. */
let query_labels = ["foreign_ref", "period", "project"];
let query_answer_typ = (ctx: Ctx.t, ty: Typ.t): option(Typ.t) =>
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Prod(ts) when Stdlib.List.length(ts) == 3 =>
    let labs = Stdlib.List.filter_map(Typ.match_tup_label, ts);
    Stdlib.List.for_all(l => Stdlib.List.mem_assoc(l, labs), query_labels)
      ? switch (
          Typ.weak_head_normalize(ctx, Stdlib.List.assoc("project", labs)).
            term
        ) {
        | Arrow(_, t) => Some(t)
        | _ => Some(Unknown(Internal) |> Typ.temp)
        }
      : None;
  | _ => None
  };
/* foreign_query(q.foreign_ref, fun v -> read(q.project(v)), q.period), the
   call under the read's own ids (rewrap): the compiled program keeps an
   answer per call site, by that id, so it must not change from one check
   of the program to the next. q is written three times, not bound: it is
   pure, and a binder would take the read's id. */
let query_read =
    (~rewrap: Exp.term => Exp.t, q: Exp.t, read: Exp.t => Exp.t): Exp.t => {
  module F = IdTagged.FreshGrammar;
  let field = l => F.Exp.dot(q, F.Exp.label(l));
  let v = "foreign_v__";
  (
    Ap(
      Forward,
      F.Exp.var("foreign_query"),
      F.Exp.tuple([
        field("foreign_ref"),
        F.Exp.fn(
          F.Pat.var(v),
          read(F.Exp.ap(Forward, field("project"), F.Exp.var(v))),
          None,
          None,
        ),
        field("period"),
      ]),
    ): Exp.term
  )
  |> rewrap;
};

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
    let ({ co_ctx, _ }: Info.exp, elab, m) =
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
    : (list(CoCtx.t), list(Any.t), Map.t) => {
  let (m, results) =
    List.fold_map(
      tms,
      ~init=m,
      ~f=(m, any) => {
        let (co_ctx, any_elab, m) =
          any_to_info_map(~ctx, ~ancestors, ~probe_ids, any, m);
        (m, (co_ctx, any_elab));
      },
    );
  let (co_ctxs, tms_elab) = List.unzip(results);
  (co_ctxs, tms_elab, m);
}
and drv_to_info_map =
    (drv: Drv.Any.t, m: Map.t, ~ctx, ~ancestors, ~sort: DrvSort.t): Map.t => {
  let rec go = (drv: Drv.Any.t, m, ~sort: DrvSort.t) => {
    let add = info => add_info(Drv.Any.ids(drv), InfoDrv(info));
    let info = DrvInfo.derived(drv, ~ancestors, ~sort);
    let add_quote = (x, m) =>
      switch (Ctx.lookup_var(ctx, x)) {
      | Some({ typ: { term: DrvQuoteTy(s), _ }, _ })
          when DrvSort.equal(sort, s) =>
        m |> add(info)
      | Some({ typ: { term: Unknown(_), _ }, _ }) => m |> add(info)
      | Some({ typ, _ }) =>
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
      ~coercible=false,
      ~is_in_filter=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  switch (pass_counts^) {
  | Some(counts) =>
    let id = Exp.rep_id(uexp);
    let n =
      switch (Stdlib.Hashtbl.find_opt(counts, id)) {
      | Some((n, _)) => n
      | None => 0
      };
    Stdlib.Hashtbl.replace(counts, id, (n + 1, uexp));
  | None => ()
  };
  let ids = IdTagged.ids(uexp);
  let (term, rewrap): (Exp.term, Exp.term => Exp.t) =
    IdTagged.unwrap_elab(uexp);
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
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    /* At a coercion site (a livelit parameter, a module sealed to its
       signature) the fit is coercive subtyping rather than consistency. */
    let mismatch =
      expectation_mismatch_mark(
        ~coercible,
        ~written_size?,
        ctx,
        ana,
        elab_syn_ty,
      );
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      /* Beside any other marks: the node settles on ana either way, so a
         mismatch left out here would be reported nowhere. */
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        Typ.is_syn_switch(ana)
          ? Message.Exp(Default)
          : Message.Exp(Common(syn_ana_ok_common(ctx, ana, syn_ty)))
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
        ~coercible=false,
        ~is_in_filter=is_in_filter,
        ~ancestors=ancestors_inclusive,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    uexp_to_info_map(
      ~ctx,
      ~ana,
      ~coercible,
      ~is_in_filter,
      ~ancestors,
      ~probe_ids,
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
      let (e, e_elab, m) = go(~ana, ~coercible, e, m);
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
      let (m, results) =
        List.fold_map(tms, ~init=m, ~f=(m, any: Any.t) =>
          switch (any) {
          | Exp(e) =>
            let (e_info, e_elab, m) = go(~ana=syn, e, m);
            (m, (e_info.co_ctx, Some((e_info.probe_targets, e_elab))));
          | Pat(_)
          | Typ(_)
          | TPat(_)
          | Rul(_)
          | Drv(_)
          | Mod(_)
          | Sig(_)
          | MPat(_)
          | Any(_) =>
            let (co_ctx, _any_elab, m) =
              any_to_info_map(~ctx, ~ancestors=ancestors_inclusive, any, m);
            (m, (co_ctx, None));
          }
        );
      let exp_co_ctxs = List.map(results, ~f=fst);
      let (exp_probe_targets, exp_elabs) =
        List.unzip(List.filter_map(results, ~f=snd));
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
      let (e, e_elab, m) = go(~ana=t_ty, ~coercible=true, ~ctx=t.ctx, e, m);
      /* The annotation carries the expectation, so an ascription the body's
         rule added to settle on it would only repeat it. */
      let e_elab = without_inserted_ascription(e_elab);
      let typ_refs =
        ModuleHelpers.collect_module_refs_in_typ(ctx, Typ.rep_id(t2), t2);
      /* If the ascribed type does not fit what is expected, the mark goes
         on the part of the written type that does not fit. Whether it fits
         is decided on the desugared type, which meets at least as much as
         the written one, so a misfit always has a written part. */
      let misfit = Option.is_some(expectation_mismatch_mark(ctx, ana, t_ty));
      let (marked_in_type, m) =
        misfit
          ? mark_misfit_ascription(ctx, ~ann=t.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(e_elab, Typ.normalize(ctx, t.user_term)) |> rewrap,
        ~elab_syn_ty=t_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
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

    /* A parameterized livelit's bare name is its DEFINITION, a type or
       value function, as an ordinary variable is: that is what an
       abbreviation applies, `let ^b = ^a@<T> in` or `let ^b = ^a(args) in`. */
    | LivelitName(name)
        when
          switch (Ctx.lookup_livelit(ctx, name)) {
          | Some({ tparam: Some(_), _ })
          | Some({ vparam: true, _ }) => true
          | _ => false
          } =>
      let def_ty =
        switch (Ctx.lookup_var(ctx, "^" ++ name)) {
        | Some({ typ, _ }) => typ
        | None => SynTy.unknown_internal()
        };
      add(
        ~elab_term=Var("^" ++ name) |> rewrap,
        ~elab_syn_ty=def_ty,
        ~co_ctx=CoCtx.singleton("^" ++ name, Exp.rep_id(uexp), ana),
        m,
      );
    | LivelitName(name) =>
      let livelit_name_case = (name: string) => {
        let (syn_lit, marks_lit) =
          switch (Ctx.lookup_livelit(ctx, name)) {
          | None => (SynTy.unknown_internal(), [Mark.Free(name)])
          | Some(livelit) => (livelit.expansion_t, [])
          };
        add(
          ~elab_term=LivelitName(name) |> rewrap,
          ~elab_syn_ty=syn_lit,
          ~marks=marks_lit,
          /* caret-prefixed to match the `let ^name` binder's Var entry */
          ~co_ctx=CoCtx.singleton("^" ++ name, Exp.rep_id(uexp), ana),
          m,
        );
      };
      livelit_name_case(name);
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
      let var_case = (name: Var.t) => {
        let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);

        let (syn_v, marks_v) =
          switch (Ctx.lookup_var(ctx, name)) {
          | None => (SynTy.unknown_internal(), [Mark.Free(name)])
          | Some(var) =>
            /* A module variable names its own abstract types: `M : { type T }`
               synthesizes `{ type T = M.T }`. */
            (
              Typ.strengthen(
                ctx,
                var.typ,
                ~path=Var(TyVar.of_written(name)) |> Typ.temp,
              ),
              [],
            )
          };
        add(
          ~elab_term=Var(name) |> rewrap,
          ~elab_syn_ty=syn_v,
          ~marks=marks_v,
          ~co_ctx,
          m,
        );
      };
      var_case(name);
    | DynamicErrorHole(e, err) =>
      let (e, e_elab, m) = go(~ana, ~coercible, e, m);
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
      let (e, e_elab, m) = go(~ana, ~coercible, e, m);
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
      let projector_case = (data: Grammar.projector_data, e: Exp.t) => {
        let (e, e_elab, m) = go(~ana, ~coercible, e, m);
        /* A probed livelit projector also computes view(model) in this run,
           sampled at the projector's id for the projector to render */
        let e_elab =
          switch (
            data.kind,
            Id.Map.mem(probe_ids, Exp.rep_id(uexp)),
            UserLivelit.use_parts(~elab=e_elab, ctx, e.user_term),
          ) {
          | (Livelit, true, Some((def, model))) =>
            /* the view gets the ELABORATED model (located inside the
               expansion by the surface model's id): only there are the
               model's splices decoded into refs (expose_splice_refs); in the
               surface form a splice is just its code */
            let model =
              Option.value(
                Exp.find_by_id(Exp.rep_id(model), e_elab),
                ~default=model,
              );
            UserLivelit.instrument_view(
              ~projector_id=Exp.rep_id(uexp),
              ~def,
              ~model,
              e_elab,
            );
          | _ => e_elab
          };
        add(
          ~elab_term=Projector(data, e_elab) |> rewrap,
          ~elab_syn_ty=e.elab_syn_ty,
          ~syn_ty=e.syn_ty,
          ~marks=[],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
      projector_case(data, e);
    | Splice(e) =>
      let splice_case = (e: Exp.t) => {
        let (e, e_elab, m) = go(~ana, e, m);
        add(
          ~elab_term=Splice(e_elab) |> rewrap,
          ~elab_syn_ty=e.elab_syn_ty,
          ~syn_ty=e.syn_ty,
          ~marks=e.marks,
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
      splice_case(e);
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
        let extract_entry: Typ.t => (option(string), Typ.t) = t =>
          switch (Typ.match_tup_label(t)) {
          | Some((name, t)) => (Some(name), t)
          | None => (None, t)
          };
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

      let (inferred_es, ana_tys, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~match_tup_label=Exp.match_tup_label,
          ~label=
            (name, (_, e)) =>
              (
                Some(name),
                TupLabel(Label(name) |> Exp.fresh, e) |> Exp.fresh,
              ),
          ~expected_labels,
          ana,
          es,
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
              | TupLabel({ term: ExplicitNonlabel, _ }, _) =>
                let (e_info, elab, m) = go(~ana, ~coercible, e, m);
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
                  go(~ana=val_mode, ~coercible, value, m);
                /* An unexpected label is marked on its entry, not on the
                   label as well. */
                let (lab_name, label_invalid, entry_marks, m) =
                  switch (
                    LabeledTupleStaticsHelpers.exp_label_position(label)
                  ) {
                  | LabelName(name) =>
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
                  | LabelHole =>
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
                  | NotALabel =>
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
                    /* A label error on the entry already says why it
                       does not fit. */
                    ~mark_mismatch=List.is_empty(cms_tl),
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
                let (e_info, elab, m) = go(~ana, ~coercible, e, m);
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
      let ty_list = Typ.remove_duplicate_labels(~duplicate_labels, ty_list);
      let elab_syn_tuple = Prod(ty_list) |> Typ.temp;
      let (syn_tuple, cms_tuple) =
        LabeledTupleStaticsHelpers.tuple_syn_type(
          ~duplicate_labels,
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
        /* Against a tuple type, its unexpected entries or a label error on
           it may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && (
            List.is_empty(cms_tuple)
            || !
                 LabeledTupleStaticsHelpers.label_error_explains_misfit(
                   ctx,
                   ~ana,
                   ~expected_labels,
                   ~entries=es,
                   ~syn_tys=ty_list,
                 )
          ),
        ~written_size=List.length(es),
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
    | TupLabel({ term: ExplicitNonlabel, _ } as label, e) =>
      let (e, elab_inner, m) = go(~ana, ~coercible, e, m);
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
      let (e, elab_child, m) = go(~ana=val_mode, ~coercible, e, m);
      let (lab_name, m) =
        switch (LabeledTupleStaticsHelpers.exp_label_position(label)) {
        | LabelName(name) =>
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
        | LabelHole =>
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
        | NotALabel =>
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
        /* A label error already says why it does not fit. */
        ~mark_mismatch=List.is_empty(cms_tl),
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
      let label_case = (name: string) => {
        add(
          ~elab_term=Label(name) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[UnexpectedLabelSort(name)],
          ~co_ctx=CoCtx.empty,
          m,
        );
      };
      label_case(name);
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

    | Dot(
        { term: LivelitName(ll_name), _ } as e1,
        { term: Label(member), _ } as e2,
      )
        when UserLivelit.is_user_livelit(ctx, ll_name) =>
      /* Member access on a user-defined livelit: the name denotes its
         definition record at runtime, so elaborate through the binding.
         This is also the form interactions commit (^name.update(m, a)). */
      let (info_e1, _, m) = go(~ana=syn, e1, m);
      let (info_e2, elab_e2, m) =
        add(
          ~user_term=e2,
          ~elab_term=e2,
          ~ancestors=ancestors_inclusive,
          ~ctx,
          ~ana=syn,
          ~elab_syn_ty=Label(member) |> Typ.temp,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          ~label_inference=None,
          ~inferred_label=None,
          ~dot_labels=[],
          ~label_sort=true,
          ~warnings=[],
          m,
        );
      let (_, e1_rewrap) = Exp.unwrap(e1);
      let binding = e1_rewrap(Var("^" ++ ll_name));
      add(
        ~elab_term=Dot(binding, elab_e2) |> rewrap,
        ~elab_syn_ty=UserLivelit.member_ty(ctx, ll_name, member),
        ~marks=[],
        ~co_ctx=CoCtx.union([info_e1.co_ctx, info_e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            info_e1.probe_targets,
            info_e2.probe_targets,
          ]),
        m,
      );
    /* A livelit that is a module member, `Lib.^f`: the livelit keyed
       `Lib.f` (UserLivelit.head_key), at run time the member itself,
       `Lib."^f"`, of the type Lib's signature gives it -- which is what an
       abbreviation `let ^b = Lib.^a@<T> in` takes as its definition's. As
       a bare `^f`, a livelit taking no parameters means its expansion. */
    | Dot(e1, { term: LivelitName(member), _ } as e2)
        when
          Option.is_some(
            Option.bind(
              UserLivelit.head_key(uexp),
              ~f=Ctx.lookup_livelit(ctx),
            ),
          ) =>
      let ll =
        Option.value_exn(
          Option.bind(
            UserLivelit.head_key(uexp),
            ~f=Ctx.lookup_livelit(ctx),
          ),
        );
      let e1 =
        switch (Exp.term_of(e1)) {
        | Constructor(name, _) => {
            ...e1,
            term: (Var(name): Exp.term),
          }
        | _ => e1
        };
      let (info_e1, e1_elab, m) = go(~ana=syn, e1, m);
      let (_, elab_e2, m) =
        add(
          ~user_term=e2,
          ~elab_term={
            ...e2,
            term: Label("^" ++ member),
          },
          ~ancestors=ancestors_inclusive,
          ~ctx,
          ~ana=syn,
          ~elab_syn_ty=SynTy.unknown_internal(),
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          ~label_inference=None,
          ~inferred_label=None,
          ~dot_labels=[],
          ~label_sort=true,
          ~warnings=[],
          m,
        );
      let def_ty =
        switch (Typ.as_sig(~rec_counter=0, ctx, info_e1.elab_syn_ty)) {
        | Some(items) =>
          Typ.sig_project_value(items, "^" ++ member)
          |> Option.value(~default=SynTy.unknown_internal())
        | None => SynTy.unknown_internal()
        };
      let parameterized = Option.is_some(ll.tparam) || ll.vparam;
      add(
        ~elab_term=Dot(e1_elab, elab_e2) |> rewrap,
        ~elab_syn_ty=parameterized ? def_ty : ll.expansion_t,
        ~marks=[],
        ~co_ctx=info_e1.co_ctx,
        ~probe_targets=info_e1.probe_targets,
        m,
      );
    | Dot(e1, e2) =>
      let dot_case = (e1: Exp.t, e2: Exp.t) => {
        /* A capitalized module name parses as a constructor, so a projection
           off one is a module access whenever a module of that name is in
           scope: projecting a constructor itself means nothing, and a
           constructor of the same name still applies as before. Without this
           a constructor shadows the module, which the JSON type's `List`,
           `Int`, `String`, `Float` and `Bool` do for every program. */
        let e1 =
          switch (Exp.term_of(e1)) {
          | Constructor(name, _)
              when
                Ctx.lookup_var(ctx, name)
                |> Option.map(~f=(v: Ctx.var_entry) =>
                     Option.is_some(Typ.as_sig(~rec_counter=0, ctx, v.typ))
                   )
                |> Option.value(~default=false) => {
              ...e1,
              term: (Var(name): Exp.term),
            }
          | _ => e1
          };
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
            List.filter_map(ts, ~f=Typ.match_tup_label) |> List.map(~f=fst)
          | List({ term: Prod(ts), _ }) =>
            List.filter_map(ts, ~f=Typ.match_tup_label) |> List.map(~f=fst)
          | Sig(items) => Sig.value_names(Sig.members(items))
          | _ => []
          };
        };

        /* Analyze label child, then patch with label_sort, dot_labels,
           and correct self (Label produces UnexpectedLabelSort by default,
           but in dot position it should be Just(Label(name))) */

        /* A module member that does not exist is reported on the label; the dot
           then carries a message rather than an error (see the Sig arm). */
        let label_marks =
          switch (whnf_dot(info_e1.elab_syn_ty).term, e2.term) {
          | (Sig(items), Label(name))
              when Option.is_none(Typ.sig_project_value(items, name)) => [
              Mark.ModuleMemberNotFound({
                name,
                members: available_labels,
                type_member:
                  List.mem(
                    Sig.type_names(Sig.members(items)),
                    name,
                    ~equal=String.equal,
                  ),
              }),
            ]
          | _ => []
          };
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
              ~marks=label_marks,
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

        /* (^ticket(1071)) a field of a query's answer: the read goes
           inside the projection */
        let query_dot =
          switch (query_answer_typ(ctx, info_e1.elab_syn_ty), e2.term) {
          | (Some(answer), Label(name))
              when !Stdlib.List.mem(name, query_labels) =>
            let (typ, marks, labels) =
              switch (whnf_dot(answer).term) {
              | Prod(ts) =>
                let labels =
                  List.filter_map(ts, ~f=Typ.match_tup_label)
                  |> List.map(~f=fst);
                switch (
                  LabeledTuple.find_label(Typ.match_tup_label, ts, name)
                ) {
                | Some({ term: TupLabel(_, typ), _ })
                | Some(typ) => (typ, [], labels)
                | None => (
                    Unknown(Internal) |> Typ.temp,
                    [Mark.LabelNotFound(name, labels)],
                    labels,
                  )
                };
              | _ => (Unknown(Internal) |> Typ.temp, [], [])
              };
            Some(
              add(
                ~elab_term=
                  query_read(~rewrap, e1_elab, answer =>
                    IdTagged.FreshGrammar.Exp.dot(answer, elab_e2)
                  ),
                ~elab_syn_ty=typ,
                ~marks,
                ~dot_labels=available_labels @ labels,
                ~co_ctx=dot_co_ctx,
                ~probe_targets=dot_probe_targets,
                m,
              ),
            );
          | _ => None
          };
        switch (query_dot) {
        | Some(read) => read
        | None =>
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
              List.filter_map(ts, ~f=Typ.match_tup_label) |> List.map(~f=fst);

            switch (e2.term) {
            | Label(name) =>
              let element: option(Typ.t) =
                LabeledTuple.find_label(Typ.match_tup_label, ts, name);
              switch (element) {
              | Some({ term: TupLabel(_, typ), _ })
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
          | Sig(items) =>
            /* Value member of a module. Manifest type members declared in the
               signature are substituted into the member's type; abstract ones
               become paths through the module when the module is a path
               (`m.x : m.T`), `?` otherwise. */
            let labels = Sig.value_names(Sig.members(items));
            let self = ModuleHelpers.path_of_exp(ctx, e1);
            /* A builtin module's member IS a constructor: elaborate to it, so
               the runtime never carries the module value (which substitution
               would otherwise copy into every closure that names `Html`). */
            let member_elab = name =>
              switch (Exp.term_of(e1)) {
              | Var(m)
                  when
                    Ctx.lookup_var(ctx, m)
                    |> Option.map(~f=(v: Ctx.var_entry) =>
                         Id.equal(v.id, Id.invalid)
                       )
                    |> Option.value(~default=false) =>
                switch (BuiltinsADT.builtin_module_member(m, name)) {
                | Some(v) => v.term |> rewrap
                | None => dot_elab
                }
              | _ => dot_elab
              };
            switch (e2.term) {
            | Label(name) =>
              switch (Typ.sig_project_value(~self?, items, name)) {
              | Some(typ) =>
                /* A sub-module member names its abstract types through the
                   extended path (`m.inner.T`). */
                let typ =
                  switch (self) {
                  | Some(path) =>
                    Typ.strengthen(
                      ctx,
                      typ,
                      ~path=
                        ProdProjection(path, Label(name) |> Typ.temp)
                        |> Typ.temp,
                    )
                  | None => typ
                  };
                add(
                  ~elab_term=member_elab(name),
                  ~elab_syn_ty=typ,
                  ~marks=[],
                  ~dot_labels=available_labels,
                  ~co_ctx=dot_co_ctx,
                  ~probe_targets=dot_probe_targets,
                  m,
                );
              | None =>
                add(
                  ~elab_term=dot_elab,
                  ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
                  ~marks=[],
                  ~message=
                    Message.Exp(
                      ModuleMemberNotFound({
                        name,
                        members: labels,
                      }),
                    ),
                  ~dot_labels=available_labels,
                  ~co_ctx=dot_co_ctx,
                  ~probe_targets=dot_probe_targets,
                  m,
                )
              }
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
          | List({ term: Prod(ts), _ }) =>
            let labels =
              List.filter_map(ts, ~f=Typ.match_tup_label) |> List.map(~f=fst);

            switch (e2.term) {
            | Label(name) =>
              let element: option(Typ.t) =
                LabeledTuple.find_label(Typ.match_tup_label, ts, name);
              switch (element) {
              | Some({ term: TupLabel(_, typ), _ })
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
          | List({ term: Unknown(_), _ }) =>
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
        };
      };
      dot_case(e1, e2);
    /* `quote e end`: e as code, of type Exp (PLDI 2021 Sec. 3.2.5, Fig. 3
       l.56).

       The body is analyzed in the BUILTIN context, not the lexical one.
       A Macro expansion must be closed (Fig. 5, and Sec. 2.4.3's context
       independence: it may not depend on what happens to be in scope where
       the livelit is used), so a reference to a local variable inside a
       quotation is an ordinary free-variable error, reported where it is.
       Editor features inside the body (holes, cursor info, errors) work
       as anywhere else.

       What the body's TYPE must be is not checked here. That depends on the
       splices it will be applied to, and the paper checks it at each use
       (Sec. 3.2.5: "the parameterized expansion is only validated at each
       livelit invocation site"). So the body synthesizes, and nothing is
       asked of the result.

       The elaboration keeps the SURFACE body: a quotation is final as it
       stands, and that code is what a use decodes. It contributes no
       co_ctx -- an outer variable named inside refers to nothing, so it is
       not a use -- and no probe targets, since quoted code never runs. */
    | Quote(body) =>
      let quote_case = (body: Exp.t) => {
        /* Antiquotes, `unquote e end`, in document order -- not inside a
           nested quotation, whose antiquotes are its own -- each replaced
           by a numbered placeholder in a copy of the body. */
        let unquotes = ref([]);
        let placeholder_body =
          Exp.map_term(
            ~f_exp=
              (continue, e) =>
                switch (e.term) {
                | Quote(_) => e
                | Unquote(inner) =>
                  let i = List.length(unquotes^);
                  unquotes := unquotes^ @ [inner];
                  (Var(BuiltinsADT.unquote_placeholder(i)): Exp.term)
                  |> Exp.fresh;
                | _ => continue(e)
                },
            body,
          );
        /* Each antiquote's expression runs where the quotation is written,
           so it is analyzed HERE, in the lexical scope, as an Exp; its
           variables are uses of that scope. */
        let (unquote_infos, unquote_elabs, m) =
          List.fold_left(
            unquotes^,
            ~init=([], [], m),
            ~f=((infos, elabs, m), e) => {
              let (info, elab, m) =
                go(~ana=Var(TyVar.of_written("Exp")) |> Typ.temp, e, m);
              (infos @ [info], elabs @ [elab], m);
            },
          );
        incr(quote_depth);
        let (_, _, m) =
          switch (
            go(
              ~ctx=Builtins.ctx_init(ctx.use_mode),
              ~ana=Unknown(Internal) |> Typ.temp,
              body,
              m,
            )
          ) {
          | result =>
            decr(quote_depth);
            result;
          | exception e =>
            decr(quote_depth);
            raise(e);
          };
        /* With antiquotes, the quotation is built when it is evaluated:
           %fill_quote puts each antiquote's code where its placeholder is. */
        let elab_term =
          List.is_empty(unquote_elabs)
            ? Quote(body) |> rewrap
            : Ap(
                Forward,
                (BuiltinFun(BuiltinsADT.fill_quote_name): Exp.term)
                |> Exp.fresh,
                (
                  Tuple([
                    (Quote(placeholder_body): Exp.term) |> Exp.fresh,
                    (ListLit(unquote_elabs): Exp.term) |> Exp.fresh,
                  ]): Exp.term
                )
                |> Exp.fresh,
              )
              |> rewrap;
        add(
          ~elab_term,
          ~elab_syn_ty=Var(TyVar.of_written("Exp")) |> Typ.temp,
          ~marks=[],
          ~co_ctx=
            CoCtx.union(
              List.map(unquote_infos, ~f=(i: Info.exp) => i.co_ctx),
            ),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(unquote_infos, ~f=(i: Info.exp) => i.probe_targets),
            ),
          m,
        );
      };
      quote_case(body);
    /* `unquote e end`. Inside a quotation's body its expression was
       analyzed by the Quote case above, in the quotation's scope, and it
       is code of a type known only once spliced. Outside every quotation
       it is an error. */
    | Unquote(e) when quote_depth^ > 0 =>
      add(
        ~elab_term=Unquote(e) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        ~probe_targets=SubexpProbeTargets.empty,
        m,
      )
    | Unquote(e) =>
      let unquote_case = (e: Exp.t) => {
        let (e, e_elab, m) =
          go(~ana=Var(TyVar.of_written("Exp")) |> Typ.temp, e, m);
        add(
          ~elab_term=Unquote(e_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator("unquote outside a quotation")],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
      unquote_case(e);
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
    | Filter(Filter({ pat: cond, act }), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let (body, body_elab, m) = go(~ana, ~coercible, body, m);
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
      let (body, body_elab, m) = go(~ana, ~coercible, body, m);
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
      /* Except a module: outside a projection (which the Dot rule reads as
         the module already) a module is not applied or matched, so the
         constructor of that name still applies (as in modules II part 3). */
      let shadowing_var =
        switch (ty, Ctx.newest_var_or_ctr(ctx, ctr)) {
        | (None, Some(`Var(v)))
            when Option.is_none(Typ.as_sig(~rec_counter=0, ctx, v.typ)) =>
          Some(v)
        | _ => None
        };
      switch (marks_res, shadowing_var) {
      | ([FreeConstructor(name)], _)
      | (_, Some({ name, _ })) =>
        /* If not a known constructor, try looking up as a variable.
           This supports capitalized module names like M.x where M is
           parsed as Constructor but is actually a variable binding. */
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({ typ, _ }) =>
          let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);
          /* A module variable names its own abstract types. */
          let typ =
            Typ.strengthen(
              ctx,
              typ,
              ~path=Var(TyVar.of_written(name)) |> Typ.temp,
            );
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
      let ap_case = (dir: Operators.ap_direction, fn: Exp.t, arg: Exp.t) => {
        /* A use of a livelit whose definition is `ll`, once `fn` -- the name,
           or for a direct use with parameters `^a(args)` -- is analyzed. */
        let livelit_use =
            (ll: LivelitCtx.raw_livelit, fn: Info.exp, fn_elab: Exp.t, m) => {
          let LivelitCtx.{ expansion_t, model_t, expand, user_def, _ } = ll;
          /* A spliced model field carries its REF. The splice is the
             client's code living inside the widget, and Figure 3 puts a
             handle to it in the model (l.3-4) -- so a field the author
             marked with parens, where Model says SpliceRef, reads as
             `SpliceRef(("<id>", <the code>))`. The code still evaluates in
             place, in the client's scope, and the value it had in this run
             is what eval_splice reads. Where Model says the stopgap pair
             (ref=SpliceRef, value=t), the field gets both.

             Done as a rewrite of the argument before analysis, rather than
             as a rule about splices, so splice transparency is untouched
             everywhere else -- tables still see through theirs. */
          let arg = UserLivelit.expose_splice_refs(~ctx, ~model_t, arg);
          let arg_exposed = arg;
          let (arg, arg_elab, m) = go(~ana=model_t, arg, m);

          /* A user-defined livelit's expansion embeds the model, so give it
             the ELABORATED model — only there are its splices decoded into
             refs. Builtins match on surface shapes and keep the user
             term. */
          let model_for_expand =
            Option.is_some(user_def) ? arg_elab : arg.user_term;

          /* Type the expansion — the paper's per-invocation-site validation
             (PLDI 2021, S3.2.5). The DECLARED expansion type is still what
             the use synthesizes — clients reason against the livelit's
             interface, not against whatever code came out of expand — so
             this pass runs in syn mode and throws its map away; its one
             product is the mark owed when the expansion's own type is
             inconsistent with the declaration. Statics traverses surface
             syntax only, so what gets typed is the expansion of the SURFACE
             model even where the elaborated one is what gets evaluated.
             That re-traverses the model, so a use costs twice its model
             subtree — small in practice, since a model is a literal, or
             one holding splices of the client's code. */
          let expansion_marks = (expanded: Exp.t) => {
            let to_check =
              Option.is_some(user_def)
                ? expand(arg.user_term) : Some(expanded);
            switch (to_check) {
            /* mk_expand_dot always expands, so None is unreachable for a
               user livelit; skipping the check is the safe reading if
               that ever changes. */
            | None => []
            | Some(to_check) =>
              let (checked, _, _) = go(~ana=syn, to_check, m);
              UserLivelit.expansion_mark(
                ctx,
                ~declared=expansion_t,
                ~actual=checked.elab_syn_ty,
              );
            };
          };

          /* A Macro livelit (Sec. 3.2.5, Fig. 5): run its expand on this
             model, and the use means the quoted function applied to the
             code of the splices it lists.

             - The body is elaborated in the BUILTIN context and closed
               over the builtin environment, so it cannot capture a client
               binding -- not even one shadowing a builtin -- and the
               splices, passed as arguments, cannot be captured by it:
               application substitutes without capture (Sec. 2.4.3).
             - Premise 5: the body must be a function taking each listed
               splice, at the type its code has, to the declared
               Expansion. The body is analyzed against that arrow, and a
               failure is BadMacroExpansion, at the use, saying which part
               fails: a parameter, the result against Expansion, or an
               error in the code itself (UserLivelit.macro_expansion_mark).
             - The body is typed on a throwaway map, with fresh ids: its
               ids belong to the quotation in the definition, whose cursor
               info must not be overwritten by each use. */
          let macro =
            switch (user_def) {
            | Some(def_elab) =>
              switch (
                UserLivelit.run_macro_expand(~def_elab, ~model=arg_elab)
              ) {
              | Some((body, ids)) =>
                let codes =
                  List.map(ids, ~f=id =>
                    switch (
                      UserLivelit.splice_code(arg_exposed, id),
                      UserLivelit.splice_code(arg_elab, id),
                    ) {
                    | (Some(surface), Some(_)) => Some((id, surface))
                    | _ => None
                    }
                  );
                Option.all(codes) |> Option.map(~f=codes => (body, codes));
              | None => None
              }
            | None => None
            };
          switch (macro) {
          | Some((body, codes)) =>
            let body = Exp.replace_all_ids(body);
            /* Each splice's code, typed where it is: in the client's
               scope, on a throwaway map (it was analyzed with the model
               already; this asks only for its type). */
            let code_tys =
              List.map(
                codes,
                ~f=((_, surface)) => {
                  let (info, _, _) =
                    go(~ana=Unknown(Internal) |> Typ.temp, surface, m);
                  info.elab_syn_ty;
                },
              );
            let expected =
              List.fold_right(
                code_tys,
                ~f=(ty, acc) => Arrow(ty, acc) |> Typ.temp,
                ~init=expansion_t,
              );
            /* Analyzed, not synthesized, against the arrow the splices
               call for: an unannotated `fun x -> fun y -> (y, x)`
               synthesizes ? -> ? -> (?, ?), consistent with anything, so
               only analysis gives x and y the splices' types and finds a
               mismatch in the body. Any mark in the body means the
               expansion is not what the use calls for. */
            /* The expected type is the USE's: Expansion and the splices'
               types can name the client's type aliases (Color, on the
               Color slide, is a `type ... in` of its own), which the builtin
               context does not have. So it is normalized here, in the use's
               context, before the body is analyzed against it there -- the
               body stays closed, checked against a type with no free
               names. */
            let (body_info, body_elab, body_m) =
              go(
                ~ctx=Builtins.ctx_init(ctx.use_mode),
                ~ana=Typ.normalize(ctx, expected),
                body,
                m,
              );
            /* Every id in the body, of every sort: a parameter annotated
               with a type its splice cannot have is marked on the
               PATTERN, and would be missed by looking at expressions. */
            let body_ids = {
              let ids = ref([]);
              let f
                  :
                      'a.
                      (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
                      IdTagged.t('a)
                     =
                  (continue, x) => {
                ids := IdTagged.ids(x) @ ids^;
                continue(x);
              };
              let _ =
                Exp.map_term(
                  ~f_exp=f,
                  ~f_pat=f,
                  ~f_typ=f,
                  ~f_tpat=f,
                  ~f_rul=f,
                  body,
                );
              ids^;
            };
            let body_has_error =
              List.exists(body_ids, ~f=id =>
                switch (Id.Map.find(body_m, id)) {
                | Some(info) => !List.is_empty(Info.marks_of(info))
                | None => false
                }
              );
            /* The model is bound once and each argument is the value its
               splice's ref carries in it -- what the model's evaluation, in
               the client's scope, already computed, and what eval_splice
               reads -- so a splice's code runs once, and a probe in it
               fires once. A projected use finds the model here by id (the
               Projector case) to run view on it, and binds it once more
               for the view, which this binding then reads. */
            let m_var = "%macro_model";
            let m_ref = () => (Var(m_var): Exp.term) |> Exp.fresh;
            let splice_arg = id =>
              (
                Ap(
                  Forward,
                  (BuiltinFun(BuiltinsADT.splice_value_name): Exp.term)
                  |> Exp.fresh,
                  (
                    Tuple([
                      m_ref(),
                      (Atom(String(id)): Exp.term) |> Exp.fresh,
                    ]): Exp.term
                  )
                  |> Exp.fresh,
                ): Exp.term
              )
              |> Exp.fresh;
            let app =
              List.fold_left(
                codes,
                ~f=
                  (f, (id, _)) =>
                    (Ap(Forward, f, splice_arg(id)): Exp.term) |> Exp.fresh,
                /* Closed over just the builtins the body needs, not all of
                   env_init: the same meaning, a fraction of the bytes. */
                ~init=
                  (Closure(Builtins.env_for(body_elab), body_elab): Exp.term)
                  |> Exp.fresh,
              );
            let elab =
              (Let(Pat.fresh(Var(m_var)), arg_elab, app): Exp.term)
              |> Exp.fresh;
            let (info, elab, m) =
              add(
                ~elab_term=elab,
                ~elab_syn_ty=expansion_t,
                ~marks=
                  body_has_error
                  || !
                       Typ.is_consistent(
                         ctx,
                         body_info.elab_syn_ty,
                         Typ.normalize(ctx, expected),
                       )
                    ? UserLivelit.macro_expansion_mark(
                        ctx,
                        ~expansion=Typ.normalize(ctx, expansion_t),
                        ~splices=List.map(code_tys, ~f=Typ.normalize(ctx)),
                        /* The code's type as the author wrote it: analysis
                           against the arrow fills each parameter in with
                           its splice's type, which would hide an annotated
                           parameter that cannot take its splice. Only
                           computed when there is something to report. */
                        ~code={
                          let (syn, _, _) =
                            go(
                              ~ctx=Builtins.ctx_init(ctx.use_mode),
                              body,
                              m,
                            );
                          syn.elab_syn_ty;
                        },
                        ~code_has_error=body_has_error,
                      )
                    : [],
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
              IdTagged.ids(elab)
              |> add_missing_info(_, Info.InfoExp(info), m),
            );
          | None =>
            // try to expand
            switch (expand(model_for_expand)) {
            | Some(expanded) =>
              let (info, elab, m) =
                add(
                  ~elab_term=expanded,
                  ~elab_syn_ty=expansion_t,
                  ~marks=expansion_marks(expanded),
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
            }
          };
        };
        switch (
          fn.term,
          UserLivelit.head_key(fn),
          UserLivelit.ap_head_key(fn),
        ) {
        /* A direct use with parameters, `^a(args)(model)`: the paper's
           `$slider 0 100`, beside the abbreviation `let ^b = ^a(args) in`.
           `^a(args)` is analyzed as an abbreviation's definition is, its
           arguments closed, and the use is then a use of `^a` applied to
           them. At run time the applied livelit is `^a(args)` itself, as no
           `let` names it (apply_args's `runtime`). */
        | (Ap(_), _, Some(s))
            when
              switch (Ctx.lookup_livelit(ctx, s)) {
              | Some({ vparam: true, user_def: Some(_), _ }) => true
              | _ => false
              } =>
          let outer_abbrev_site = livelit_abbrev_site^;
          livelit_abbrev_site := Some(Exp.rep_id(fn));
          let (fn_info, fn_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, fn, m);
          livelit_abbrev_site := outer_abbrev_site;
          /* `^a@<T>(args)(model)`: ^a at T first, as an abbreviation
             `let ^b = ^a@<T>(args) in` has it */
          let ty =
            Option.bind(UserLivelit.ap_head(fn), ~f=((_, ty)) => ty)
            |> Option.map(~f=Typ.normalize(ctx));
          switch (
            Option.bind(Ctx.lookup_livelit(ctx, s), ~f=ll =>
              Option.bind(
                UserLivelit.at_type(~name=s, ~id=Exp.rep_id(fn), ~ty, ll),
                ~f=ll =>
                Option.bind(UserLivelit.ap_arg(fn_elab), ~f=args =>
                  UserLivelit.apply_args(
                    ~name=s,
                    ~id=Exp.rep_id(fn),
                    ~args,
                    ~runtime=fn_elab,
                    ll,
                  )
                )
              )
            )
          ) {
          | Some(ll) => livelit_use(ll, fn_info, fn_elab, m)
          | None =>
            let (arg, arg_elab, m) =
              go(~ana=Unknown(Internal) |> Typ.temp, arg, m);
            add(
              ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
              ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
              ~co_ctx=CoCtx.union([fn_info.co_ctx, arg.co_ctx]),
              m,
            );
          };
        /* A type-parameterized livelit cannot be used until it has its
           type argument: the paper's "missing livelit parameter" (Sec.
           2.4.1). The argument is still checked, and the use means a hole. */
        | (_, Some(s), _)
            when
              switch (Ctx.lookup_livelit(ctx, s)) {
              | Some({ tparam: Some(_), _ }) => true
              | _ => false
              } =>
          let (fn, _, m) = go(~ana=syn, fn, m);
          let (arg, arg_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, arg, m);
          add(
            ~elab_term=Ap(dir, fn.elab_term, arg_elab) |> rewrap,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[LivelitNeedsTypeArgument(s)],
            ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
            m,
          );
        /* A livelit that takes value parameters (Sec. 2.4.1) is applied to
           them only in an abbreviation, `let ^b = ^a(args) in`, and then
           means its definition applied to them. The arguments are analyzed
           in the BUILTIN context, as a quotation's body is: init and update
           run there, so an argument naming a client binding is reported
           where it is written. Anywhere else the application is a use
           missing its parameters, and means a hole. */
        | (_, Some(s), _)
            when
              switch (Ctx.lookup_livelit(ctx, s)) {
              | Some({ vparam: true, _ }) => true
              | _ => false
              } =>
          let (fn, fn_elab, m) = go(~ana=syn, fn, m);
          let (ty_in, ty_out) =
            MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
          let (_, arg_elab, m) =
            go(
              ~ctx=Builtins.ctx_init(ctx.use_mode),
              ~ana=ty_in,
              ~coercible=true,
              arg,
              m,
            );
          let is_abbreviation =
            Option.equal(
              Id.equal,
              livelit_abbrev_site^,
              Some(Exp.rep_id(uexp)),
            );
          add(
            ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
            ~elab_syn_ty=
              is_abbreviation ? ty_out : Unknown(Internal) |> Typ.temp,
            ~marks=is_abbreviation ? [] : [LivelitNeedsArguments(s)],
            ~co_ctx=fn.co_ctx,
            m,
          );
        | (_, Some(s), _) =>
          // refer to livelit context to find types
          switch (Ctx.lookup_livelit(ctx, s)) {
          | Some(ll) =>
            let (fn, fn_elab, m) = go(~ana=ll.expansion_t, fn, m);
            livelit_use(ll, fn, fn_elab, m);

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
             terms of error localization.
             Optimization: When the constructor already has a type annotation
             (e.g., from elaboration in post-eval statics), use it directly as
             fn_ana. This avoids the expensive ctr_ana_typ path which unrolls
             Rec types, causing O(n) meets where n = number of sum constructors.
             For unannotated constructors (pre-eval), the original ctr_ana_typ
             path is used for proper error localization. */
          let fn_ana =
            switch (fn.term) {
            | Constructor(_, Some(Some(ty))) => ty
            | _ =>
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
              }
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
            let (arg, arg_elab, m) = go(~ana=ty_in, ~coercible=true, arg, m);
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
        };
      };
      ap_case(dir, fn, arg);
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
      /* The body is the function's result: at a coercion site it is sealed
         to the expected codomain, as a functor body is to its result
         signature. The parameter stays exact. */
      let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=mode_body, ~coercible, e, m);
      /* Second pass: re-analyze the pattern to attach the body's co_ctx.
         Use `p'.ty` (the ana-meet'd type) rather than `p'.syn_ty`.
         For bare `Var`/`EmptyHole` patterns `syn_ty` is `?`, which
         would erase the ana info on the pattern (breaking e.g. the
         Introduce feature and any display that relies on the pattern's
         recorded `ana`). `p'.ty` preserves the ana. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, ~ana=p'.ty, p, m);
      /* At a coercion site the body's checked type is the codomain, and the
         elaborated body carries the sealing cast. */
      let body_ty =
        coercible
          ? fixed_typ(~coercible, ctx, mode_body, e.elab_syn_ty)
          : e.elab_syn_ty;
      let e_elab =
        coercible
          ? ascribe(ctx, e_elab, e.elab_syn_ty, Some(body_ty)) : e_elab;
      let elab_syn_ty_fun = Arrow(p.ty, body_ty) |> Typ.temp;
      /* Irrefutable patterns exhaust any type: skip the coverage check
         and, more importantly, the deep normalize it requires. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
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
      let (body, body_elab, m) =
        go(~ctx=ctx_body, ~ana=mode_body, ~coercible, body, m);
      add(
        ~elab_term=TypFun(utpat, body_elab, tfname) |> rewrap,
        ~elab_syn_ty=Poly(utpat, body.elab_syn_ty) |> Typ.temp,
        ~syn_ty=Poly(utpat, body.syn_ty) |> Typ.temp,
        ~marks=[],
        ~co_ctx=body.co_ctx,
        ~probe_targets=body.probe_targets,
        m,
      );
    /* `do p <- cmd in body` -- Figure 3's monadic bind.

         cmd => M(a)    p : a    body <= M(b)
         ------------------------------------
              do p <- cmd in body  =>  M(b)

       The pattern is an ordinary pattern, so `do (x, y) <- c in ...`
       destructures the way a let does.

       What a bind is NOT is recursive: `p` does not scope over `cmd`,
       since `cmd` runs first and `p` names its answer. So there is no
       fixpoint here and no mutual recursion between binds either -- a
       recursive helper inside a do-chain is an ordinary `let ... in`
       between two binds, which nests freely because both are just
       expression forms.

       Mixing the monads is a type error and is meant to be. Sec. 3.2.4
       keeps eval_splice out of UpdateCmd "because the model should not
       depend directly on which closure the user has selected", and that
       separation is only real if UpdateCmd and ViewCmd cannot be chained
       together. Nothing special enforces it: the body is analyzed
       against the same `ana` the whole bind was, so an arm of the wrong
       monad is reported by ordinary inconsistency. */
    | Bind(p, cmd, body) =>
      let bind_case = (p: Pat.t, cmd: Exp.t, body: Exp.t) => {
        /* A do-block is in ONE monad. When the context already says which
           -- the body of update is an UpdateCmd -- the command is analyzed
           against that monad at an unknown payload, so a command of the
           OTHER monad is an ordinary inconsistency at the command: an
           UpdateCmd cannot evaluate a splice (Sec. 3.2.4). Analysis is also
           what lets `Pure(x)` stand first, since Pure only resolves against
           a monad. Coerced like a let's definition: a coercion site too. */
        let cmd_ana =
          switch (
            BuiltinsADT.monad_of_typ(Typ.weak_head_normalize(ctx, ana))
          ) {
          | Some((BuiltinsADT.UpdateMonad, _)) =>
            BuiltinsADT.update_cmd(Unknown(Internal) |> Typ.temp)
          | Some((BuiltinsADT.ViewMonad, _)) =>
            BuiltinsADT.view_cmd(Unknown(Internal) |> Typ.temp)
          | None => syn
          };
        let (cmd, cmd_elab, m) = go(~ana=cmd_ana, ~coercible=true, cmd, m);
        /* What the command is a command OF. None means it is not a command
           at all; the pattern then analyzes against Unknown and the
           inconsistency is reported where the command is, not here. */
        let monad = {
          let cmd_ty = Typ.weak_head_normalize(ctx, cmd.elab_syn_ty);
          switch (BuiltinsADT.monad_of_typ(cmd_ty), Typ.term_of(cmd_ty)) {
          | (Some(_) as known, _) => known
          /* A command whose type says neither monad, as foreign_get's,
             which is both an UpdateCmd and a ViewCmd, is a command of the
             monad its context is in: else the `do` over it would stay a
             bare node that neither runner runs. */
          | (None, Unknown(_)) => BuiltinsADT.monad_of_typ(cmd_ana)
          | (None, _) => None
          };
        };
        let payload =
          switch (monad) {
          | Some((_, a)) => a
          | None => Unknown(Internal) |> Typ.temp
          };
        /* As with let: this pass is only for the context the body sees. The
           pass that is kept comes after the body, given the body's co-ctx,
           or every variable the pattern binds is reported unused. */
        let (p_pre, _, _) =
          go_pat(
            ~is_synswitch=false,
            ~co_ctx=CoCtx.empty,
            ~ana=payload,
            p,
            m,
          );
        /* A do-block is in ONE monad, and its first command decides which.
           So when nothing outside says what this bind should be -- it sits
           in synthetic position, as the body of an unannotated helper does
           -- its body is checked against that same monad instead of against
           nothing. Without this, `Pure` in a helper returning a command had
           no type to resolve against, and such a helper cannot be annotated
           either: `ViewCmd([Html.T])` is not a type anyone can write. */
        let body_ana =
          switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana)), monad) {
          | (Unknown(_), Some((BuiltinsADT.UpdateMonad, _))) =>
            BuiltinsADT.update_cmd(Unknown(Internal) |> Typ.temp)
          | (Unknown(_), Some((BuiltinsADT.ViewMonad, _))) =>
            BuiltinsADT.view_cmd(Unknown(Internal) |> Typ.temp)
          | _ => ana
          };
        let (body, body_elab, m) =
          go(~ctx=p_pre.ctx, ~ana=body_ana, body, m);
        let (p_ana, p_elab, m) =
          go_pat(
            ~is_synswitch=false,
            ~co_ctx=body.co_ctx,
            ~ana=payload,
            p,
            m,
          );
        /* `do` is SUGAR. It elaborates to the real bind, instantiated:

             bind @<a> @<b> (cmd, fun p -> body)

           so the checking that matters is an ordinary application of a
           value with an honest forall type, and this case's only judgement
           is which monad and which instantiation. Hazel has no implicit
           instantiation -- TypAp substitutes explicitly -- but the author
           never writes `@<...>`, because both types are ones this rule has
           already computed.

           Two binds rather than one because the kinds are `Singleton |
           Abstract` with no arrow, so `forall M. ...` is unwritable. If a
           monad cannot be read off the command, the surface term is kept:
           there is nothing to instantiate, and the inconsistency is already
           reported at the command. */
        let elab_term =
          switch (monad) {
          | None => Bind(p_elab, cmd_elab, body_elab) |> rewrap
          | Some((which, a)) =>
            let b = body.elab_syn_ty;
            let bind_name =
              switch (which) {
              | BuiltinsADT.UpdateMonad => "update_bind"
              | BuiltinsADT.ViewMonad => "view_bind"
              };
            let inst =
              TypAp(TypAp(Var(bind_name) |> Exp.fresh, a) |> Exp.fresh, b)
              |> Exp.fresh;
            let k = Fun(p_elab, body_elab, None, None) |> Exp.fresh;
            Ap(Forward, inst, Tuple([cmd_elab, k]) |> Exp.fresh) |> rewrap;
          };
        add(
          ~elab_term,
          ~elab_syn_ty=body.elab_syn_ty,
          ~marks=[],
          ~co_ctx=
            CoCtx.union([cmd.co_ctx, CoCtx.mk(ctx, p_ana.ctx, body.co_ctx)]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              p_ana.probe_targets,
              cmd.probe_targets,
              body.probe_targets,
            ]),
          m,
        );
      };
      bind_case(p, cmd, body);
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
      let let_case = (p: Pat.t, def: Exp.t, body: Exp.t) => {
        /* Only the body's analysis is between the definition's and the
           pattern's, and only it recurses, so each is its own function:
           neither's locals sit on the stack while the body is checked. */
        let let_def = () => {
          let is_recursive = (ctx, p, def, syn: Typ.t) => {
            switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
            | (Some(num_vars), Some(num_fns))
                when num_vars != 0 && num_vars == num_fns =>
              let norm = MatchedTyp.head(ctx, syn);
              let arrow_like = t =>
                Typ.is_arrow_like(MatchedTyp.head(ctx, t));
              switch (norm |> Typ.term_of) {
              | Prod(syns) when List.length(syns) == num_vars =>
                syns |> List.for_all(~f=arrow_like)
              | _ when arrow_like(norm) => num_vars == 1
              | _ => false
              };
            | _ => false
            };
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
          /* The definition is coerced to the binder's annotation: every analysis
             of it below is a coercion site.

             Passes MULTIPLY with let nesting, since each re-analyzes the whole
             definition: every let-bound function took the recursive path's four
             passes (is_recursive is structural -- any function counts), which
             is 4^depth. Ten nested function lets took 35 s to check, and a
             livelit's view -- a let-bound function holding let-bound helpers,
             inside a module checked twice -- took 9-36 s a keystroke. So:

             - A definition that is not function-shaped cannot be recursive
               (is_recursive's own precondition), so it gets the single ordinary
               pass in ctx and no probe at all. Exact.
             - A function-shaped one gets the recursion probe, in the pattern's
               context. When the definition does not mention its own binders,
               what the ctx says about them changed nothing the probe computed
               but the ctxs it recorded, so the probe IS the analysis the later
               passes would repeat once those ctxs are given the later pass's
               tail (reuse_probe): the binders at the probe's synthesized type
               when the let is recursive, and out of scope when it is not.
             - Otherwise the old passes run, reusing the probe only where a pass
               had exactly its inputs.

             is_rec, and so the elaboration (requires_fixf below), is unchanged. */
          let outer_abbrev_site = livelit_abbrev_site^;
          switch (UserLivelit.binder_name(p), UserLivelit.strip_parens(def)) {
          | (Some(_), { term: Ap(_, head, _), _ } as ap)
              when Option.is_some(UserLivelit.head_key(head)) =>
            livelit_abbrev_site := Some(Exp.rep_id(ap))
          | _ => ()
          };
          /* A livelit binder is never function-shaped: `let ^a = fun p -> {...}`
             is a definition taking parameters, not a recursive function, and
             must take the path with the livelit's second pass. */
          let fn_shaped =
            Option.is_none(UserLivelit.binder_name(p))
            && (
              switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
              | (Some(num_vars), Some(num_fns)) =>
                num_vars != 0 && num_vars == num_fns
              | _ => false
              }
            );
          /* The probe starts from an empty info map, so that its map holds
             exactly the infos it added (reuse_probe moves them). */
          let probe =
            lazy(
              go(
                ~ctx=p_syn.ctx,
                ~ana=p_syn.ty,
                ~coercible=true,
                def,
                Map.empty,
              )
            );
          let is_rec =
            fn_shaped
            && {
              let (def_rec_probe, _, _) = Lazy.force(probe);
              let rec_check_ty =
                Typ.is_syn_switch(Typ.weak_head_normalize(ctx, p_syn.ty))
                  ? def_rec_probe.elab_syn_ty : p_syn.ty;
              is_recursive(ctx, p, def, rec_check_ty);
            };
          let may_reuse_probe =
            fn_shaped
            && {
              let (def_rec_probe, _, _) = Lazy.force(probe);
              !CoCtx.has_any(def_rec_probe.co_ctx, Pat.bound_vars(p));
            };
          /* The probe's analysis as if run in ONTO, the ctx of the pass it
             stands for: every ctx it recorded has its tail p_syn.ctx swapped
             for ONTO's entries, in time proportional to the definition's
             size. None if an info cannot be repaired that way, or holds a
             derivation. */
          let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
            open OptUtil.Syntax;
            let (def_info, def_elab, m_def) = Lazy.force(probe);
            let retail =
              Ctx.retail(~from=p_syn.ctx.entries, ~onto=onto.entries);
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
              /* A livelit definition is analyzed ONCE, against the `Livelit`
                 signature with its own Model, Action and Expansion made
                 manifest (UserLivelit.livelit_ana_ty). That pass is the
                 authoritative one: analyzing rather than synthesizing puts
                 every member where the ordinary type machinery can check it,
                 which is what makes a mismatched member an ordinary
                 inconsistency at the expression rather than a livelit-specific
                 mark on the whole definition -- and what puts the `expand`
                 sum's constructors in scope, so a definition needs no type
                 member of its own to name them.

                 Realized rather than as-written because the signature declares
                 those three ABSTRACT, and analyzing against it directly would
                 seal them: a use of ^name must keep synthesizing Expansion
                 concretely for clients to reason about.

                 The signature is read from the definition's SYNTAX: its type
                 members are normalized in ctx (ModuleHelpers.module_sig_type
                 never reads the statics map for them), and whether it is a
                 livelit at all is a matter of its shape and member names. So
                 it is the same before any pass as after one, and there is no
                 synthesizing first pass to learn it from. That first pass
                 used to run anyway, doubling the cost of every livelit
                 definition -- ~1.3 s of a playground slide's ~4 s (profiled,
                 2026-10-05). A definition too broken to realize still gets
                 the ordinary synthesizing pass, whose marks are then what the
                 author gets. */
              let livelit_sig =
                switch (UserLivelit.binder_name(p)) {
                | None => None
                | Some(_) => UserLivelit.livelit_ana_ty(~ctx, ~m, def)
                };
              let (def, def_elab, m) =
                switch (livelit_sig) {
                | Some(ana_sig) => go(~ana=ana_sig, ~coercible=true, def, m)
                | None =>
                  switch (may_reuse_probe ? reuse_probe(ctx) : None) {
                  | Some(reused) => reused
                  | None => go(~ana=p_syn.ty, ~coercible=true, def, m)
                  }
                };
              /* The definition is sealed to the pattern's annotation (a
                 coercion site), so the pattern sees the sealed type: the
                 module's extra members are gone. Otherwise the
                 definition's own type, as before. */
              let ty_p_ana =
                switch (Typ.meet(ctx, p_syn.ty, def.elab_syn_ty)) {
                | Some(_) => def.elab_syn_ty
                | None =>
                  Typ.coercion(ctx, ~from=def.elab_syn_ty, ~to_=p_syn.ty)
                  |> Option.value(~default=def.elab_syn_ty)
                };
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
                   def_ctx (with equal synthesized types, ana_ty_fn picks
                   p_syn.ty), so the probe, moved into def_ctx, is the final
                   analysis. */
                (def, def_elab, def_ctx, m, ty_p_ana)
              | None =>
                let (def_base2, _, _) =
                  go(~ctx=def_ctx, ~ana=p_syn.ty, ~coercible=true, def, m);
                let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
                  Typ.is_syn_switch(ty_p) && !Typ.equal(ty_fn1, ty_fn2)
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
                  go(~ctx=def_ctx, ~ana, ~coercible=true, def, m);
                (def, def_elab, def_ctx, m, ty_p_ana);
              };
            };
          /* Bind a livelit: `let ^name = { ...members } in ...` additionally
             puts a LivelitEntry in the body's context, carrying the module's
             declared Model, Action and Expansion types. The definition also
             remains an ordinary binding of `^name`, which the expansion of
             each use references at runtime — and which typing that expansion
             consults, so the declaration is an obligation, not an assertion. */
          livelit_abbrev_site := outer_abbrev_site;
          /* An abbreviation, `let ^b = ^a@<T> in`, where ^a takes a type
             argument: ^b is ^a at T. Or `let ^b = ^a(args) in`, where ^a takes
             values: ^b is ^a applied to them. */
          let abbreviation =
            switch (
              UserLivelit.binder_name(p),
              UserLivelit.strip_parens(def.user_term).term,
            ) {
            | (Some(ll_name), Ap(_, fn, _)) =>
              switch (UserLivelit.strip_parens(fn).term) {
              | _ when Option.is_some(UserLivelit.head_key(fn)) =>
                let a = Option.value_exn(UserLivelit.head_key(fn));
                Option.bind(Ctx.lookup_livelit(ctx, a), ~f=ll =>
                  Option.bind(UserLivelit.ap_arg(def_elab), ~f=args =>
                    UserLivelit.apply_args(
                      ~name=ll_name,
                      ~id=Pat.rep_id(p),
                      ~args,
                      ll,
                    )
                  )
                );
              /* Both: `let ^b = ^a@<T>(args) in`, where ^a takes a type
                 and then values (`typfun A -> fun x -> {...}`): ^a at T,
                 applied to them. */
              | TypAp(tfn, ty) =>
                switch (UserLivelit.strip_parens(tfn).term) {
                | _ when Option.is_some(UserLivelit.head_key(tfn)) =>
                  let a = Option.value_exn(UserLivelit.head_key(tfn));
                  Option.bind(Ctx.lookup_livelit(ctx, a), ~f=ll =>
                    Option.bind(
                      UserLivelit.instantiate(
                        ~name=ll_name,
                        ~id=Pat.rep_id(p),
                        ~ty=Typ.normalize(ctx, ty),
                        ll,
                      ),
                      ~f=ll =>
                      Option.bind(UserLivelit.ap_arg(def_elab), ~f=args =>
                        UserLivelit.apply_args(
                          ~name=ll_name,
                          ~id=Pat.rep_id(p),
                          ~args,
                          ll,
                        )
                      )
                    )
                  );
                | _ => None
                }
              | _ => None
              }
            | (Some(ll_name), TypAp(fn, ty)) =>
              switch (UserLivelit.strip_parens(fn).term) {
              | _ when Option.is_some(UserLivelit.head_key(fn)) =>
                let a = Option.value_exn(UserLivelit.head_key(fn));
                Option.bind(Ctx.lookup_livelit(ctx, a), ~f=ll =>
                  UserLivelit.instantiate(
                    ~name=ll_name,
                    ~id=Pat.rep_id(p),
                    ~ty=Typ.normalize(ctx, ty),
                    ll,
                  )
                );
              | _ => None
              }
            | _ => None
            };
          let (p_ana_ctx, livelit_marks) =
            switch (UserLivelit.binder_name(p), abbreviation) {
            | (Some(_), Some(ll)) => (
                Ctx.extend(p_ana_ctx, Ctx.LivelitEntry(ll)),
                [],
              )
            | (Some(ll_name), None) =>
              let (ll, marks) =
                UserLivelit.mk(
                  ~ctx,
                  ~m,
                  ~name=ll_name,
                  ~id=Pat.rep_id(p),
                  ~def_user=def.user_term,
                  ~def_elab,
                );
              /* A definition with a bad member type is still bound, so its
                 uses resolve and get their own check. */
              switch (ll) {
              | Some(ll) => (
                  Ctx.extend(p_ana_ctx, Ctx.LivelitEntry(ll)),
                  marks,
                )
              | None => (p_ana_ctx, marks)
              };
            | (None, _) => (p_ana_ctx, [])
            };
          /* Binding a module, `module Lib = { let ^f = ... }`: its livelits
             are usable outside it as `Lib.^f`. Under an annotation (a
             signature, or a parent module's expectation) only a member the
             signature declares gets out, as sealing keeps only those. */
          let p_ana_ctx = {
            let rec binder = (p: Pat.t) =>
              switch (p.term) {
              | Parens(p) => binder(p)
              | Var(x) => Some((x, None))
              | Asc({ term: Var(x), _ }, ty) => Some((x, Some(ty)))
              | _ => None
              };
            switch (
              binder(p),
              Stdlib.Hashtbl.find_opt(
                module_livelits,
                Exp.rep_id(UserLivelit.strip_parens(def.user_term)),
              ),
            ) {
            | (Some((module_name, sealed)), Some(lls)) =>
              let declared = (ll: LivelitCtx.raw_livelit) =>
                switch (sealed) {
                | None => true
                | Some(ty) =>
                  let member =
                    switch (String.index(ll.name, '.')) {
                    | Some(i) => String.sub(ll.name, ~pos=0, ~len=i)
                    | None => "^" ++ ll.name
                    };
                  switch (Typ.as_sig(~rec_counter=0, ctx, ty)) {
                  | Some(items) =>
                    Option.is_some(Typ.sig_project_value(items, member))
                  | None => false
                  };
                };
              List.fold_left(List.rev(lls), ~init=p_ana_ctx, ~f=(c, ll) =>
                declared(ll)
                  ? Ctx.extend(
                      c,
                      Ctx.LivelitEntry(
                        UserLivelit.requalify(~module_name, ll),
                      ),
                    )
                  : c
              );
            | _ => p_ana_ctx
            };
          };
          (
            p_syn,
            def,
            def_elab,
            p_ana_ctx,
            ty_p_ana,
            is_rec,
            livelit_marks,
            m,
          );
        };
        let (
          p_syn,
          def,
          def_elab,
          p_ana_ctx,
          ty_p_ana,
          is_rec,
          livelit_marks,
          m,
        ) =
          let_def();
        let (body, body_elab, m) = go(~ctx=p_ana_ctx, ~ana, body, m);
        let let_finish = (body: Info.exp, body_elab: Exp.t, m: Map.t) => {
          /* add co_ctx to pattern */
          let (p_ana, p_elab, m) =
            go_pat(
              ~is_synswitch=false,
              ~co_ctx=body.co_ctx,
              ~ana=ty_p_ana,
              p,
              m,
            );
          let syn_ty_let = body.elab_syn_ty;
          let p_constraint = Info.pat_constraint(p_ana);
          let marks_let =
            if (Coverage.Constraint.is_irrefutable(p_constraint)) {
              [];
            } else {
              let Coverage.CheckMatrix.{ exhaustiveness, _ } =
                Coverage.check(
                  [p_constraint],
                  Typ.normalize(ctx, p_ana.ty),
                );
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
                LabeledTupleHelpers.align_exp_if_needed(
                  ctx,
                  p_syn.ty,
                  def_elab,
                )
                |> Exp.add_name(Pat.get_var(p));
              (Let(p_elab, def_elab, body_elab) |> rewrap, m);
            } else {
              let def_elab =
                LabeledTupleHelpers.align_exp_if_needed(
                  ctx,
                  p_syn.ty,
                  def_elab,
                )
                |> Exp.add_name(
                     Option.map(~f=s => s ++ "+", Pat.get_var(p)),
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
              let def_elab =
                IdTagged.fresh_deterministic(fun_id, def_elab.term);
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
                   quietly fail rather than go wrong. */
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
            ~marks=livelit_marks @ marks_let,
            /* A fixpoint binds the pattern in its definition too, so the
               names the definition uses recursively are not free in the
               let, as they are not at fun_id above. Leaving them in made
               every expression around a recursive let -- a module of
               recursive helpers, a function with one inside -- read a
               name that has no provenance in any reuse map, so none of it
               was ever reused, nor anything that reads it. */
            ~co_ctx=
              CoCtx.union([
                requires_fixf
                  ? CoCtx.mk(ctx, p_ana.ctx, def.co_ctx) : def.co_ctx,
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
        };
        let_finish(body, body_elab, m);
      };
      let_case(p, def, body);
    | Theorem({ term: Var(_), _ } as p, e1, e2) =>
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
      let (p', p_elab, m_pat) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      /* The body is checked against ana refined by the types written on the
         binder: a label marked on the binder does not change it. Where a
         written type conflicts with ana, it is marked there, and the body
         need not be marked again for it. */
      let body_ana = fix_body_ana(ctx, m_pat, ana, p_elab);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=body_ana, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      /* The elaborated binder keeps the type it is written with, so the
         body is ascribed with what it was checked against, and the fix has
         the binder's syn type. Where that does not fit ana, the binder is
         marked for it, and the fix only settles on ana. The type is
         normalized, as in any ascription: evaluation has no context to look
         an alias up in. */
      let elab_term =
        FixF(
          p_elab,
          Asc(e_elab, Typ.normalize(ctx, body_ana)) |> Exp.fresh,
          env,
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=p'.syn_ty,
        ~mark_mismatch=false,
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
      /* (^ticket(1071)) a case on a query: the rules are read against its
         answer, and go inside the projection */
      let query_answer = query_answer_typ(ctx, scrut.elab_syn_ty);
      let scrut_ty = Option.value(query_answer, ~default=scrut.elab_syn_ty);
      let (ps, es) = List.unzip(rules);
      let branch_ids = List.map(~f=Exp.rep_id, es);
      let (ps', _) =
        map_m(
          (p, m) => {
            let (info, _, m) =
              go_pat(
                ~is_synswitch=false,
                ~co_ctx=CoCtx.empty,
                ~ana=scrut_ty,
                p,
                m,
              );
            (info, m);
          },
          ps,
          m,
        );

      let p_ctxs = List.map(~f=Info.pat_ctx, ps');
      let (m, es_and_elabs) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e, ctx)) => {
            let (e, elab, m) = go(~ctx, ~ana, e, m);
            (m, (e, elab));
          },
        );
      let (es, es_elabs) = List.unzip(es_and_elabs);

      let e_syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(ctx, e_syn_tys, branch_ids);
      let (m, constraints_and_elabs) =
        List.fold_map(
          List.zip_exn(ps, e_co_ctxs),
          ~init=m,
          ~f=(m, (p, co_ctx)) => {
            let (info, p_elab, m) =
              go_pat(~is_synswitch=false, ~co_ctx, ~ana=scrut_ty, p, m);
            (m, (Info.pat_constraint(info), p_elab));
          },
        );
      let (constraints, ps_elabs) = List.unzip(constraints_and_elabs);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut_ty);
      let Coverage.CheckMatrix.{ exhaustiveness, redundant_rows } =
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
        switch (query_answer) {
        | None =>
          Match(scrut_elab, List.zip_exn(ps_elabs, es_elabs)) |> rewrap
        | Some(_) =>
          query_read(~rewrap, scrut_elab, answer =>
            IdTagged.FreshGrammar.Exp.match(
              answer,
              List.zip_exn(ps_elabs, es_elabs),
            )
          )
        };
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
        /* A signature stays a signature: modules synthesize Sig types, so an
           alias of one unifies with them as written. */
        let utyp_desugared = def_written;
        let def = Typ.recursive_def(bound, utyp_desugared);
        let m =
          utpat_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~alias_def=utyp,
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
      let module_case = items => {
        /* Type-check the body through its lowering to nested Let/TyAlias
           wrappers (which carry the Mod item ids), read the module's signature
           back from the recorded pattern infos, and refold the elaboration into
           a Module, which dynamics evaluates directly. The lowering is checked
           in syn mode: per-member expectations are added as pattern
           annotations by `lower` (so mismatches land on definitions), and the
           module's own add() checks the whole signature against ana. */
        let ana_items =
          switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana))) {
          | Sig(items) => Some(items)
          | _ => None
          };
        let expanded = ModuleHelpers.lower(~ana_items, items);
        let (expanded_info, expanded_elab, m) = go(expanded, m);
        /* The livelits the body binds: the LivelitEntries its lowering
           added in front of this context, newest first, the first of a
           name being the one in scope at the end. */
        let rec tail = (e: Exp.t) =>
          switch (e.term) {
          | Let(_, _, body)
          | TyAlias(_, _, body) => tail(body)
          | _ => e
          };
        let rec take = (n, xs) =>
          switch (xs) {
          | [x, ...rest] when n > 0 => [x, ...take(n - 1, rest)]
          | _ => []
          };
        switch (Id.Map.find(m, Exp.rep_id(tail(expanded)))) {
        | Some(Info.InfoExp({ ctx: body_ctx, _ })) =>
          let lls =
            take(
              List.length(body_ctx.entries) - List.length(ctx.entries),
              body_ctx.entries,
            )
            |> List.fold_left(
                 ~f=
                   (acc: list(LivelitCtx.raw_livelit), entry: Ctx.entry) =>
                     switch (entry) {
                     | LivelitEntry(ll)
                         when
                           !
                             List.exists(acc, ~f=(k: LivelitCtx.raw_livelit) =>
                               String.equal(k.name, ll.name)
                             ) =>
                       acc @ [ll]
                     | _ => acc
                     },
                 ~init=[],
               );
          Stdlib.Hashtbl.replace(module_livelits, Exp.rep_id(uexp), lls);
        | _ => Stdlib.Hashtbl.remove(module_livelits, Exp.rep_id(uexp))
        };
        let m = ModuleHelpers.reclassify_expanded_module_items(items, m);
        let sig_ty = ModuleHelpers.module_sig_type(~ctx, items, m);
        let (m, mismatched_types) =
          ModuleHelpers.check_ana_type_members(~ana_items, items, m);
        /* Extra members are not marked here: the module's own add() seals them
           away at a coercion site (Typ.coercion) and reports the mismatch
           anywhere else. A hole among the items may still bind the members the
           signature declares and the module lacks: they are assumed, not
           reported. Only a hole where a member could be bound counts. */
        let (sig_ty, marks) =
          switch (ModuleHelpers.missing_items(~ana_items, sig_ty)) {
          | [] => (sig_ty, [])
          | missing when ModuleHelpers.has_hole_binder(items) => (
              ModuleHelpers.assume_members(sig_ty, missing),
              [],
            )
          | missing => (
              sig_ty,
              [
                Mark.ModuleMissingMembers(
                  ModuleHelpers.member_names(missing),
                ),
              ],
            )
          };
        add(
          ~elab_term=
            Module(ModuleHelpers.refold_module_elab(items, expanded_elab))
            |> rewrap,
          /* A type member reported on its item is not reported again as a
             mismatch of the whole module: the module then has the declared
             type, as its binder does. */
          ~elab_syn_ty=List.is_empty(mismatched_types) ? sig_ty : ana,
          ~marks,
          /* A missing member already says why the module does not fit. */
          ~mark_mismatch=List.is_empty(marks),
          ~co_ctx=expanded_info.co_ctx,
          ~probe_targets=expanded_info.probe_targets,
          m,
        );
      };
      module_case(items);
    | ModuleExp(mp, def, body) =>
      let module_exp_case = (mp, def, body) => {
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
        /* The definition's own elaboration, without what the Let wraps it
           in: read back from the info the expanded Let just recorded for it,
           not analyzed a second time. Analyzing it again here doubled the
           cost of every module binding -- a module of livelits, the most
           expensive thing a slide holds, spent ~45% of a slide's statics
           checking its body twice (profiled, Shirt and Pants, 2026-10-05). */
        let (def_elab_direct, m) =
          switch (Id.Map.find(m, Exp.rep_id(def))) {
          | Some(Info.InfoExp({ elab_term, _ })) => (elab_term, m)
          | _ =>
            let def_ana =
              switch (pat.term) {
              | Asc(_, typ) => typ
              | _ => syn
              };
            let (_, elab, m) = go(~ana=def_ana, ~coercible=true, def, m);
            (elab, m);
          };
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
      module_exp_case(mp, def, body);
    };
  };

  // This is for lifting single values into a singleton labeled tuple when the label is not present

  switch (Typ.weak_head_normalize(ctx, ana).term) {
  | Prod([{ term: TupLabel({ term: Label(l1), _ }, ana_ty), _ }]) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
    // So for performance reasons we'll just do it here.
    let (e, _, m) = go(~ana=syn, uexp, m);

    switch (Typ.weak_head_normalize(ctx, e.elab_syn_ty).term) {
    | Prod([{ term: TupLabel({ term: Label(l2), _ }, _), _ }])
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
      /* Whether this pattern is the head of a constructor application
         pattern, i.e. the `C` of `C(p)`, possibly in parens. */
      ~is_ap_head: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      upat: Pat.t,
      m: Map.t,
    )
    : (Info.pat, Pat.t, Map.t) => {
  let ids = IdTagged.ids(upat);
  let (term, rewrap): (Pat.term, Pat.term => Pat.t) =
    IdTagged.unwrap_elab(upat);
  let ancestors_inclusive = [Pat.rep_id(upat)] @ ancestors;
  let add =
      (
        ~user_term: Pat.t=upat,
        ~elab_term: Pat.t=IdTagged.strip_secondary(user_term),
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~ana=ana,
        ~ancestors=ancestors_inclusive,
        /* The type this pattern's rule gives it, built from its
           children's settled types (their ty). */
        ~rule_ty: Typ.t,
        ~syn_ty=rule_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~constraint_: Coverage.Constraint.t,
        ~label_inference: option(Info.label_inference(Info.pat))=None,
        ~inferred_label: option(LabeledTuple.label)=None,
        ~label_sort=false,
        /* Whether a mismatch with ana is marked on this pattern, as for
           expressions. False where the rule's own marks already say why it
           does not fit; ty settles on ana either way. */
        ~mark_mismatch=true,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        m: Id.Map.t(Info.t),
      )
      : (Info.pat, Pat.t, Map.t) => {
    /* A mismatch is marked here, beside any other marks, and goes no
       further up: ty settles on ana, and parents build from ty. */
    let mismatch =
      expectation_mismatch_mark(~written_size?, ctx, ana, rule_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      | Some(m) => marks @ [m]
      };
    let message =
      !List.is_empty(marks)
        ? Message.Pat(Message.Default)
        : Message.Pat(
            Typ.is_syn_switch(ana)
              ? Message.Default
              : Message.Common(syn_ana_ok_common(ctx, ana, syn_ty)),
          );
    let cls = Cls.Pat(Pat.cls_of_term(user_term.term));
    let ty = fixed_typ(ctx, ana, rule_ty);
    let warning_acc =
      warnings
      @ (
        switch (user_term.term) {
        | Var(name) when warn_unused => Warning.var_is_unused(co_ctx, name)
        | _ => []
        }
      );
    /* A pattern that does not fit what is expected matches as a hole,
       whether the mismatch is marked on it or what explains it is. */
    let ill_fitting = !List.is_empty(marks) || Option.is_some(mismatch);
    let constraint_': Coverage.Constraint.t =
      switch (constraint_, ill_fitting) {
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
        ~is_ap_head=false,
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
      ~is_ap_head,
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
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    | Invalid(token) =>
      add(
        ~rule_ty=SynTy.unknown_internal(),
        ~marks=[BadToken(token)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | EmptyHole =>
      add(
        ~rule_ty=unknown,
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
          ~rule_ty=Atom(Nat) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(nat),
          m,
        )
      | Ok(Int(int)) =>
        add(
          ~elab_term=Atom(Int(int)) |> rewrap,
          ~rule_ty=Atom(Int) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(int),
          m,
        )
      | Ok(SInt(int)) =>
        add(
          ~elab_term=Atom(SInt(int)) |> rewrap,
          ~rule_ty=Atom(SInt) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.SInt(int),
          m,
        )
      | Ok(Float(float)) =>
        add(
          ~elab_term=Atom(Float(float)) |> rewrap,
          ~rule_ty=Atom(Float) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Float(float),
          m,
        )
      | Ok(Bool(bool)) =>
        add(
          ~elab_term=Atom(Bool(bool)) |> rewrap,
          ~rule_ty=Atom(Bool) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=
            bool ? Coverage.Constraint.true_ : Coverage.Constraint.false_,
          m,
        )
      | Ok(String(string)) =>
        add(
          ~elab_term=Atom(String(string)) |> rewrap,
          ~rule_ty=Atom(String) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.String(string),
          m,
        )
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~rule_ty=Unknown(Internal) |> Typ.temp,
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
        Typ.meet_all(~empty=unknown, ctx, tys_first)
        |> Option.value(~default=mode);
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
      let probe_targets =
        SubexpProbeTargets.union_all(
          List.map(~f=Info.pat_probe_targets, infos),
        );
      let elem_meet = Typ.meet_all(~empty=unknown, ctx, tys);
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=Option.value(elem_meet, ~default=unknown),
            List.map(~f=(info: Info.pat) => info.syn_ty, infos),
          ),
        )
        |> Typ.temp;
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~rule_ty=syn_no_meet,
          ~syn_ty,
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
          ~rule_ty=List(ty) |> Typ.temp,
          ~syn_ty,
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
        Typ.meet(ctx, inner_ty, hd_first.ty)
        |> Option.value(~default=inner_ty);
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. */
      let (hd, hd_elab, m) = go(~ctx, ~ana=refined_inner, hd, m);
      let (tl, tl_elab, m) =
        go(~ctx=hd.ctx, ~ana=List(refined_inner) |> Typ.fresh, tl, m);
      add(
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~rule_ty=List(hd.ty) |> Typ.temp,
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=hd.ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=Coverage.Constraint.cons(hd.constraint_, tl.constraint_),
        m,
      );
    | Wild =>
      add(
        ~rule_ty=unknown,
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
            ~rule_ty=unknown,
            ~marks=[Mark.DuplicateVar(name, unknown)],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );
        }
        : add(
            ~rule_ty=unknown,
            ~marks=[],
            ~ctx=Ctx.extend(ctx, entry),
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );

    | TupLabel({ term: ExplicitNonlabel, _ } as label, p) =>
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
          ~rule_ty=ExplicitNonlabel |> Typ.temp,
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
        ~rule_ty=Unknown(Internal) |> Typ.temp,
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
        switch (LabeledTupleStaticsHelpers.pat_label_position(label)) {
        | LabelName(name) =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ctx,
              ~co_ctx,
              ~ana=labmode,
              ~ancestors=ancestors_inclusive,
              ~rule_ty=Label(name) |> Typ.temp,
              ~marks=[],
              ~constraint_=Coverage.Constraint.Truth,
              ~label_inference=None,
              ~inferred_label=None,
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (Some(name), m);
        | LabelHole =>
          let (_, _, m) =
            add(
              ~user_term=label,
              ~elab_term=label,
              ~ctx,
              ~co_ctx,
              ~ana=labmode,
              ~ancestors=ancestors_inclusive,
              ~rule_ty=Unknown(SynSwitch) |> Typ.temp,
              ~marks=[],
              ~constraint_=Coverage.Constraint.Truth,
              ~label_inference=None,
              ~inferred_label=None,
              ~label_sort=true,
              ~warnings=[],
              m,
            );
          (None, m);
        | NotALabel =>
          let (p_info, p_elab, m) = go(~ctx, ~ana=labmode, label, m);
          let (_, _, m) =
            add(
              ~user_term=p_info.user_term,
              ~elab_term=p_elab,
              ~ctx=p_info.ctx,
              ~co_ctx=p_info.co_ctx,
              ~ana=p_info.ana,
              ~ancestors=p_info.ancestors,
              ~rule_ty=p_info.ty,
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
        ~rule_ty=
          LabeledTupleStaticsHelpers.tup_label_type(
            ~lab_name,
            ~label_is_empty_hole,
            p.ty,
          ),
        ~syn_ty=syn_tl,
        ~marks=cms_tl,
        /* A label error already says why it does not fit. */
        ~mark_mismatch=List.is_empty(cms_tl),
        ~ctx=p.ctx,
        ~constraint_=Coverage.Constraint.Tuple([p.constraint_]),
        m,
      );
    | Tuple(ps) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana);

      let original_labels =
        List.map(~f=p => Pat.match_tup_label(p) |> Option.map(~f=fst), ps);

      let (inferred_ps, modes, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~match_tup_label=Pat.match_tup_label,
          ~label=
            (name, (_, p)) =>
              (
                Some(name),
                TupLabel(Label(name) |> Pat.fresh, p) |> Pat.fresh,
              ),
          ~expected_labels,
          ana,
          ps,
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

      let (ctx, tys, cons, m, info_pats, ps_elabs) =
        List.fold2_exn(
          ~f=
            (
              (ctx, tys, cons, m, info_all, elabs),
              (inferred_label, e: Pat.t),
              ana,
            ) =>
              switch (e.term) {
              | TupLabel({ term: ExplicitNonlabel, _ }, _) =>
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
                  tys @ [info.ty],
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
                /* An unexpected label is marked on its entry, not on the
                   label as well. */
                let (lab_name, label_invalid, entry_marks, m) =
                  switch (
                    LabeledTupleStaticsHelpers.pat_label_position(label)
                  ) {
                  | LabelName(name) =>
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
                        ~rule_ty=label_syn,
                        ~marks=label_invalid ? [] : label_marks,
                        ~constraint_=Coverage.Constraint.Truth,
                        ~label_inference=None,
                        ~inferred_label=None,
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
                  | LabelHole =>
                    let (_, _, m) =
                      add(
                        ~user_term=label,
                        ~elab_term=label,
                        ~ctx,
                        ~co_ctx,
                        ~ana=labmode,
                        ~ancestors=ancestors_inclusive,
                        ~rule_ty=Unknown(SynSwitch) |> Typ.temp,
                        ~marks=[],
                        ~constraint_=Coverage.Constraint.Truth,
                        ~label_inference=None,
                        ~inferred_label=None,
                        ~label_sort=true,
                        ~warnings=[],
                        m,
                      );
                    (None, false, [], m);
                  | NotALabel =>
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
                        ~rule_ty=p_info.ty,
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
                      [],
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
                    ~rule_ty=
                      LabeledTupleStaticsHelpers.tup_label_type(
                        ~lab_name,
                        ~label_is_empty_hole,
                        value_info.ty,
                      ),
                    ~syn_ty=syn_tl,
                    ~marks=label_invalid ? entry_marks : cms_tl,
                    /* A label error on the entry already says why it
                       does not fit. */
                    ~mark_mismatch=List.is_empty(cms_tl),
                    ~constraint_,
                    ~label_inference=None,
                    ~inferred_label,
                    ~label_sort=false,
                    ~warnings=[],
                    m,
                  );
                (
                  info.ctx,
                  tys @ [info.ty],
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
                  tys @ [info.ty],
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
          ~malformed_labels,
          List.map(~f=(p: Info.pat) => p.syn_ty, info_pats),
        );
      let tys = Typ.remove_duplicate_labels(~duplicate_labels, tys);
      add(
        ~rule_ty=Prod(tys) |> Typ.temp,
        ~syn_ty=syn_tp,
        ~marks=cms_tp,
        /* Against a tuple type, its unexpected entries or a label error on
           it may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && (
            List.is_empty(cms_tp)
            || !
                 LabeledTupleStaticsHelpers.label_error_explains_misfit(
                   ctx,
                   ~ana,
                   ~expected_labels,
                   ~entries=ps,
                   ~syn_tys=tys,
                 )
          ),
        ~written_size=List.length(ps),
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
        ~rule_ty=Label(name) |> Typ.temp,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Parens(p) =>
      let (p, p_elab, m) =
        go(~ctx, ~ana, ~is_ap_head, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Parens(p_elab) |> rewrap,
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Projector(data, p) =>
      let (p, p_elab, m) =
        go(~ctx, ~ana, ~is_ap_head, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Projector(data, p_elab) |> rewrap,
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Splice(p) =>
      let (p, p_elab, m) = go(~ctx, ~ana, p, ~duplicate_bindings, m);
      add(
        ~elab_term=Splice(p_elab) |> rewrap,
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Constructor(ctr, ty) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana, ty);
      /* Only the head of a constructor application pattern may have an
         arrow type: a bare constructor pattern matches a value of the sum
         type, so a constructor that takes an argument needs one here, even
         when the scrutinee is itself a function (issue 1547). */
      let cms_ctr =
        !is_ap_head
        && List.is_empty(cms_ctr)
        && Typ.is_arrow(Typ.weak_head_normalize(ctx, syn_ctr))
          ? [Mark.CtrPatMissingArg(ctr)] : cms_ctr;
      let elab_ty =
        switch (
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, ctr),
          Ctx.lookup_ctr(ctx, ctr),
        ) {
        | (Some(ana_ty), _) =>
          Some(ConstructorStaticsHelpers.normalize_ctr_type(ctx, ana_ty))
        | (_, Some({ typ, _ })) =>
          Some(ConstructorStaticsHelpers.normalize_ctr_type(ctx, typ))
        | (None, None) => None
        };
      add(
        ~elab_term=Constructor(ctr, Some(elab_ty)) |> rewrap,
        ~rule_ty=syn_ctr,
        ~marks=cms_ctr,
        /* A free constructor's type is a placeholder: being free is what
           keeps it from fitting ana. */
        ~mark_mismatch=List.is_empty(cms_ctr),
        ~ctx,
        ~constraint_=Coverage.Constraint.Ap(ctr, None),
        m,
      );
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      /* As for expressions, a constructor is expected to have its own type
         in ana's sum, or else any arrow: where it does not fit, the
         application is marked, not the constructor. */
      let fn_ana =
        switch (ctr) {
        | Some(name) =>
          switch (
            ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)
            |> Option.bind(~f=MatchedTyp.arrow(ctx))
          ) {
          | Some((ty_in, ty_out)) => Arrow(ty_in, ty_out) |> Typ.temp
          | None => Arrow(syn, syn) |> Typ.temp
          }
        | None => Arrow(syn, ana) |> Typ.temp
        };
      let (fn', fn_elab, m) = go(~ctx, ~ana=fn_ana, ~is_ap_head=true, fn, m);
      let m = {
        switch (ctr) {
        | Some(_) => m
        | _ =>
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor, ());
          add_info(IdTagged.ids(fn), InfoPat(info), m);
        };
      };
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn'.ty);
      let (_, syn_out) = MatchedTyp.arrow_tolerant(ctx, fn'.syn_ty);
      let (arg, arg_elab, m) = go(~ctx, ~ana=ty_in, arg, m);
      /* Parentheses and projectors pass through the head's coverage hole,
         even though the mark belongs only to the constructor inside. */
      let constraint_ =
        switch (ctr, fn'.constraint_) {
        | (Some(ctr), Coverage.Constraint.Ap(_)) =>
          Coverage.Constraint.Ap(ctr, Some(arg.constraint_))
        | (Some(ctr), Hole(_)) =>
          Hole(Some(Ap(ctr, Some(arg.constraint_))))
        | (
            Some(_),
            Truth | BigInt(_) | SInt(_) | Float(_) | String(_) | Tuple(_),
          )
        | (
            None,
            Truth | Hole(_) | BigInt(_) | SInt(_) | Float(_) | String(_) |
            Ap(_) |
            Tuple(_),
          ) =>
          Hole(None)
        };
      add(
        ~elab_term=Ap(fn_elab, arg_elab) |> rewrap,
        ~rule_ty=ty_out,
        ~syn_ty=syn_out,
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
      /* As for an ascribed expression: the mark goes on the part of the
         written type that does not fit what is expected. */
      let misfit =
        Option.is_some(expectation_mismatch_mark(ctx, ana, ann_ty));
      let (marked_in_type, m) =
        misfit
          ? mark_misfit_ascription(ctx, ~ann=ann.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=
          Asc(
            p_elab,
            ConstructorStaticsHelpers.normalize_ctr_type(ctx, ann.user_term),
          )
          |> rewrap,
        ~rule_ty=ann_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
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
    | Prod([{ term: TupLabel({ term: Label(l1), _ }, ana_ty), _ }]) =>
      // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
      // So for performance reasons we'll just do it here.
      let (e, _, m) = go(~ana=syn, ~ctx, upat, m);

      switch (Typ.weak_head_normalize(ctx, e.ty).term) {
      | Prod([{ term: TupLabel({ term: Label(l2), _ }, _), _ }])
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
   statics checks against: as written, without normalization (a signature
   stays a signature, which modules synthesize and coerce to), and each
   name ctx does not bind unknown, so a binding in scope where the type is
   used cannot capture it. */
and utyp_to_ty_and_info_map =
    (~ctx, ~ancestors, utyp: Typ.t, m: Map.t): (Info.typ, Typ.t, Map.t) => {
  let (info, m) = utyp_to_info_map(~ctx, ~ancestors, utyp, m);
  /* Read as the type it stands for, folds looked through, as dev does
     (#2177); a signature stays one (see Typ.desugar_sig). */
  let ty =
    Typ.desugar_sig(ctx, info.user_term)
    |> Typ.unbound_to_unknown(ctx)
    |> Typ.resolve_manifest_paths(ctx);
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
    | (
        LabelProjectionExpected(_) | ModuleMemberExpected(_),
        Unknown(Hole(EmptyHole)),
      ) =>
      ok(Message.EmptyLabel)
    | (TypeExpected | ProductExpected, ProdProjection(pty, l)) =>
      let whole_path =
        switch (expects) {
        | ProductExpected => Typ.path_sig(ctx, utyp)
        | _ => None
        };
      switch (whole_path, Typ.path_sig(ctx, pty), l.term) {
      | (Some((items, _)), _, _) =>
        /* A module path (`M.P`) used as the left of a further projection. */
        ok(Message.Type(Sig(items) |> Typ.temp))
      | (None, Some((items, self)), Label(l)) =>
        /* `M.T`: a type member of a module path or signature alias. */
        switch (Typ.sig_project_type_member(~self?, items, l)) {
        | Some((TypeAbstract(_), ty')) =>
          switch (self) {
          | Some(_) => ok(Message.PathAbstract(ty'))
          | None =>
            /* A signature alias names no module, so it names no abstract
               member either; the error is on the label. */
            ok(
              Message.TypeUnderdetermined(
                Message.AbstractMemberOfSignature(l),
              ),
            )
          }
        | Some((_, ty')) =>
          ok(
            Message.WHNormalizedTo({
              unnormalized: utyp,
              whnormalized: ty',
            }),
          )
        | None =>
          ok(
            Message.TypeUnderdetermined(
              Message.ModuleTypeMemberMissing(
                l,
                Sig.type_names(Sig.members(items)),
              ),
            ),
          )
        }
      | (None, Some(_), _) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdProjectionBadArgs({
              product: None,
              label: Some(l),
            }),
          ),
        )
      | (None, None, _) =>
        switch (Typ.weak_head_normalize(ctx, pty), l.term) {
        | ({ term: Prod(tys), _ }, Label(l)) =>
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
      };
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
      switch (Typ.path_sig(ctx, utyp)) {
      | Some((items, _)) =>
        /* A module variable used as the left of a type projection. */
        ok(Message.Type(Sig(items) |> Typ.temp))
      | None =>
        switch (Typ.weak_head_normalize(ctx, utyp)) {
        | { term: Prod(_), _ } as ty_prod => ok(Message.Type(ty_prod))
        | ty_n =>
          switch (utyp.term) {
          | Var(name) when Option.is_none(Ctx.lookup_tvar(ctx, name)) =>
            /* A value variable: a module root only if its type is a
               signature, or unknown (it may be a module). */
            switch (Ctx.lookup_var(ctx, TyVar.written(name))) {
            | Some({ typ, _ }) =>
              switch (Typ.weak_head_normalize(ctx, typ).term) {
              | Unknown(_) => ok(Message.Type(typ))
              | _ =>
                err(
                  TypWantModule({
                    name: TyVar.written(name),
                    typ,
                  }),
                )
              }
            | None => err(TypWantProduct(ty_n))
            }
          | _ => err(TypWantProduct(ty_n))
          }
        }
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
    | (
        ModuleMemberExpected({ members, submodule, unnameable }),
        Label(name),
      ) =>
      if (List.mem(unnameable, name, ~equal=String.equal)) {
        err(TypAbstractMemberOfSignature(name));
      } else if (List.mem(members, name, ~equal=String.equal)) {
        ok(Message.Type(utyp));
      } else {
        err(
          ModuleTypeMemberNotFound({
            name,
            members,
            submodule,
          }),
        );
      }
    | (ConstructorExpected(_), Label(_))
    | (VariantExpected(_), Label(_)) =>
      err(TypWantConstructorFoundType(utyp))
    | (LabelExpected(_), _)
    | (LabelProjectionExpected(_), _)
    | (ModuleMemberExpected(_), _) => err(TypWantLabel)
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
  | Projector(_, t)
  | Splice(t) => add(go(t, m) |> snd)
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
    let label_expects: TypExpectation.t =
      switch (Typ.path_sig(ctx, t)) {
      | Some((items, self)) =>
        /* In the middle of a path (`M.P.T`) the label names a sub-module;
           at the end it names a type member. Through a signature alias (no
           module path) an abstract member cannot be named. */
        switch (expects) {
        | ProductExpected =>
          ModuleMemberExpected({
            members: Typ.sig_module_member_names(ctx, items),
            submodule: true,
            unnameable: [],
          })
        | _ =>
          let members = Sig.members(items);
          ModuleMemberExpected({
            members: Sig.type_names(members),
            submodule: false,
            unnameable:
              switch (self) {
              | Some(_) => []
              | None =>
                List.filter_map(members, ~f=(m: Sig.member) =>
                  switch (m) {
                  | TypeAbstract(n) => Some(n)
                  | TypeManifest(_)
                  | Val(_) => None
                  }
                )
              },
          });
        }
      | None =>
        switch (Typ.weak_head_normalize(ctx, t).term) {
        | Prod(ts) =>
          LabelProjectionExpected(
            Some(
              List.filter_map(
                ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
                ts,
              ),
            ),
          )
        | _ => LabelProjectionExpected(None)
        }
      };
    let m = go(~expects=label_expects, label, m) |> snd;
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
  | TupLabel({ term: ExplicitNonlabel, _ } as label, t) =>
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
  | Poly({ term: Var(name), _ } as utpat, tbody) =>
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
  | ProofOf(e) =>
    let (_, _, m) =
      uexp_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana=Atom(Bool) |> Typ.temp,
        e,
        m,
      );
    add(m);
  | Rec({ term: Var(name), _ } as utpat, tbody) =>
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
    /* Items scope sequentially: a type member is in scope for later items. */
    let (_, m) =
      List.fold_left(
        ~f=
          ((ctx, m), item: Sig.t) => {
            let (_, _, m) =
              any_to_info_map(
                ~ctx,
                ~ancestors=ancestors_inclusive,
                Sig(item),
                m,
              );
            (Ctx.extend_sig_item(ctx, item), m);
          },
        ~init=(ctx, m),
        items,
      );
    add(m);
  };
}
and utpat_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~alias_def: option(Typ.t)=?,
      ~warnings=[],
      utpat: TPat.t,
      m: Map.t,
    )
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
    | Var(name) =>
      switch (alias_def) {
      | Some(def) => ([], Some(Message.Alias(TyVar.written(name), def)))
      | None => ([], Some(Message.Var(TyVar.written(name))))
      }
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
      List.concat_map(rules, ~f=((p, e)) =>
        [Grammar.Pat(p), Grammar.Exp(e)]
      );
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
  | ModVal(_, e) =>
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
  | SigModule(mp) =>
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, MPat(mp), m);
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  | SigTypeAbstract(tp) =>
    let (_, _, m) = any_to_info_map(~ctx, ~ancestors, TPat(tp), m);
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

let mk_uncached = ((ana, ctx, e, probe_ids)) => {
  let (_, elab, m) =
    uexp_to_info_map(~ana, ~ctx, ~ancestors=[], ~probe_ids, e, Id.Map.empty);
  /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
     Ensure they all resolve to the same info entry for cursor features. */
  let m_ref = ref(m);
  let _ =
    Grammar.map_exp_annotation(
      ({ ids, _ }: IdTagged.IdTag.t) => {
        let info_opt = List.find_map(~f=id => Id.Map.find(m_ref^, id), ids);
        switch (info_opt) {
        | Some(info) => m_ref := add_missing_info(ids, info, m_ref^)
        | None => ()
        };
        ();
      },
      e,
    );
  (m_ref^, elab);
};

/* Polymorphic compare and hash take 0.0 and -0.0 as equal, so a key holding
   a zero float literal (in `ana`, `ctx` or `e`) must also be told apart by
   `FloatLitBits.of_key`, the bits of every float literal: else an
   id-preserving edit 0.0 -> -0.0 (in the program, or in a proof type or
   context binding) would hit the cache and return the old elaboration.

   `of_key` walks the whole key, builtins ctx included, so running it on
   every call made each memo hit cost a walk (a caret move re-running
   statics on an unchanged program went from a hash and a compare to a full
   traversal). So there is one cache, keyed on the plain polymorphic key,
   and the walk runs once, on a miss, to record whether the key holds a
   zero literal at all. Only zero presence needs to agree across
   compare-equal keys: equal keys have float literals at the same positions,
   polymorphic compare tells those floats apart unless both are zeros or
   both NaNs, and `FloatUtil.bits` takes every NaN as one. (Only zero
   presence is claimed to agree, not the collected bit lists: compare-equal
   keys can collect different lists when their closure environments are
   shared differently.) So a zero-free key's cached
   result is right for every equal key, and a hit is a single lookup with
   no walk. A key with a zero literal stores the bits it was computed under
   with its result, and each call walks the key and reuses the result only
   if its bits are equal, else recomputes and replaces it. The cache holds
   at most one result per key class, so the total stays within the 1,000
   entries bound below. */
type float_key =
  | NoSignedZero(Map.t, Exp.t)
  | SignedZero(ref((FloatLitBits.t, Map.t, Exp.t)));

let bits_equal = (a: FloatLitBits.t, b: FloatLitBits.t) =>
  List.equal(Int64.equal, a.bits, b.bits)
  && List.equal(Int.equal, a.envs, b.envs);

/* Set by `by_key` on a miss, only when the key holds a zero literal, so `mk`
   knows its cell is fresh (comparing it with the bits it was just computed
   under would be vacuous). Set after `mk_uncached` returns (which may
   re-enter `mk`), and reset to `false` by `mk` before `by_key` and when it
   consumes the flag. */
let missed = ref(false);

let by_key =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=1000,
    ((ana, ctx, e, probe_ids)) => {
      let bits = FloatLitBits.of_key(~ana, ~ctx, e);
      let (m, elab) = mk_uncached((ana, ctx, e, probe_ids));
      FloatLitBits.has_signed_zero(bits)
        ? {
          missed := true;
          SignedZero(ref((bits, m, elab)));
        }
        : NoSignedZero(m, elab);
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
    ? switch (
        {
          missed := false;
          by_key((ana, ctx, exp, probe_ids));
        }
      ) {
      | NoSignedZero(m, elab) => (m, elab)
      | SignedZero(cell) =>
        let (cached_bits, m, elab) = cell^;
        missed^
          /* Just computed under this key's own bits. */
          ? {
            missed := false;
            (m, elab);
          }
          : {
            let bits = FloatLitBits.of_key(~ana, ~ctx, exp);
            if (bits_equal(bits, cached_bits)) {
              (m, elab);
            } else {
              let (m, elab) = mk_uncached((ana, ctx, exp, probe_ids));
              cell := (bits, m, elab);
              (m, elab);
            };
          };
      }
    : (Id.Map.empty, Exp.fresh(Tuple([])));
