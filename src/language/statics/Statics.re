/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;
include StaticsBase;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

/* `let p = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `let_binding`. */
type let_binding = {
  p: Pat.t,
  def: Info.exp,
  def_elab: Exp.t,
  def_ana: Typ.t,
  ty_p: Typ.t,
  ctx_scope: Ctx.t,
  is_rec: bool,
};

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  p_ana: Info.pat,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `alias_binding`. */
type alias_binding = {
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  typ_refs: CoCtx.t /* the modules the definition names */
};

/* The items of a module body checked in order: see [uexp_to_info_map]'s
   `Module` arm. */
type checked_items = {
  items: list(Mod.t),
  members: list(Sig.t), /* exported, each typed outside the module */
  checked: list(Var.t), /* value members checked against the signature on their item */
  mismatched_types: list(Var.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
  scope: Ctx.t /* in scope after the last item */
};

/* One item of a module checked alone, as the whole module checks it: see
   the interface. */
type mod_segment = {
  seg_expected: ModuleHelpers.expected,
  seg_exported: ModuleHelpers.exported,
  seg_siblings: ModuleHelpers.siblings,
  seg_tail: Exp.t,
};

/* The type the function of an application is analyzed at. A constructor
   is analyzed at its entry in the expected sum, so its application
   localizes errors as a constructor's does. A capitalized name that a
   variable binds more recently than any constructor, as a module's name
   is, means that variable (see the Constructor arm), so it is analyzed as
   any function is: how a name is capitalized does not change its errors. */
let fn_ana = (ctx: Ctx.t, ana: Typ.t, fn: Exp.t): Typ.t => {
  let any_fn = Arrow(syn, syn) |> Typ.temp;
  let names_variable = name =>
    switch (Ctx.newest_var_or_ctr(ctx, name)) {
    | Some(`Var(_)) => true
    | Some(`Ctr(_))
    | None => false
    };
  switch (Exp.ctr_name(fn)) {
  | Some(name) when !names_variable(name) =>
    switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
    | Some(ty_ana) =>
      switch (MatchedTyp.arrow(ctx, ty_ana)) {
      | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Typ.temp
      | None => any_fn
      }
    | None => any_fn
    }
  | Some(_)
  | None => any_fn
  };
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
    (ModuleHelpers.pat_refs(ctx, m, p), Pat(elab), m);
  | TPat(tp) =>
    let m = utpat_to_info_map(~ctx, ~ancestors, tp, m) |> snd;
    (ModuleHelpers.tpat_refs(ctx, m, tp), TPat(tp), m);
  | Typ(ty) =>
    let m = utyp_to_info_map(~ctx, ~ancestors, ty, m) |> snd;
    (ModuleHelpers.typ_refs(ctx, m, ty), Typ(ty), m);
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
      ~is_in_filter=false,
      /* Whether this is what is applied: a constructor there is one, and
         anywhere else a function (constructor_as_function). */
      ~is_ap_head=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~segment: option(mod_segment)=None,
      ~fit: fit=Agree,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let ids = IdTagged.ids(uexp);
  let (term, rewrap) = Exp.unwrap(uexp);
  /* A module written out is checked against the signature expected of it,
     wherever it stands. */
  let fit =
    switch (term, fit) {
    | (Module(_), Agree) => Seal
    | (_, Agree | Narrow | Seal) => fit
    };
  /* The branches of an `if` or a `case` agree only on what they hide. */
  let branch_fit =
    switch (fit) {
    | Narrow => Seal
    | Agree
    | Seal => fit
    };
  let coerce = (~ctx, ~ana, ty) => {
    let seal =
      switch (fit) {
      | Agree => None
      | Narrow => Some(false)
      | Seal => Some(true)
      };
    Option.bind(seal, ~f=seal => Typ.coerce(ctx, ~seal, ~from=ty, ana));
  };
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
        ~cls: Cls.t=Cls.Exp(Exp.cls_of_term(user_term.term)),
        /* Whether a mismatch with ana is marked on this node. False where
           the rule's own marks already say why it does not fit; it settles
           on ana either way. */
        ~mark_mismatch=true,
        /* Whether the node settles on what ana says beyond [elab_syn_ty], as a
           constructor does. */
        ~refined_by_ana=false,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    let compared = ty => {
      let met = Typ.meet(ctx, ana, ty);
      (met, expectation_mismatch_mark(~written_size?, ~met, ana, ty));
    };
    /* What a module with a name hides is known by that name. */
    let (elab_syn_ty, met, mismatch) =
      switch (compared(elab_syn_ty)) {
      | (met, None) => (elab_syn_ty, met, None)
      | (met, Some(_) as marked) =>
        let named =
          Typ.hides(ctx, elab_syn_ty)
            ? ModuleNames.path_of(~at=(ctx, elab_syn_ty), m, user_term)
              |> Option.map(~f=path =>
                   Typ.name_hidden(ctx, ~path, elab_syn_ty)
                 )
            : None;
        switch (named) {
        | Some(ty) =>
          let (met, mismatch) = compared(ty);
          (ty, met, mismatch);
        | None => (elab_syn_ty, met, marked)
        };
      };
    let ana' = ana_skip_explicit_nonlabel(ana);
    let coercion =
      Option.bind(mismatch, ~f=_ => coerce(~ctx, ~ana=ana', elab_syn_ty));
    let mismatch = Option.is_some(coercion) ? None : mismatch;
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
        switch (coercion) {
        | _ when Typ.is_syn_switch(ana) => Message.Exp(Default)
        | Some({ ty, _ }) =>
          Exp(
            Common(
              Ana(
                Consistent({
                  ana: ana',
                  syn: syn_ty,
                  meet: ty,
                }),
              ),
            ),
          )
        | None =>
          let met =
            phys_equal(syn_ty, elab_syn_ty)
              ? met : Typ.meet(ctx, ana, syn_ty);
          Exp(Common(syn_ana_ok_common(~met, ana, syn_ty)));
        }
      );
    /* INVARIANT: the type recorded is the one the elaboration has. A rule gives
       both, and builds the type from those of the parts, as they are. Here only
       can the node settle on another, and then the elaboration is cast to it.
       A rule that says more than it built has a value go on under a type it
       knows nothing of. test/statics/Test_Statics_ElabTypes.re checks this.

       The type is the rule's, unless it fails ana (marked here): then ana, so
       the failure goes no further up. A synthetic ana, such as a function
       position's, leaves the rule's type as it is. A module that is given a
       signature settles on that (coerce). */
    let settled =
      switch (mismatch, met) {
      | (Some(_), _) when !Typ.is_syn_plus(ana) => Some(ana')
      | (None, Some(met)) when refined_by_ana => Some(met)
      | (Some(_), _)
      | (None, _) => None
      };
    let (elab_syn_ty, elab_term) =
      switch (coercion, settled) {
      | (Some(coercion), _) => (
          coercion.ty,
          coerced(ctx, elab_term, elab_syn_ty, coercion),
        )
      | (None, Some(ty)) => (
          ty,
          ascribe(ctx, elab_term, elab_syn_ty, settled),
        )
      | (None, None) => (elab_syn_ty, elab_term)
      };
    /* Every expression's co-context is made here, so no form can leave out
       what its types and patterns use. */
    let co_ctx =
      CoCtx.union([co_ctx, ModuleHelpers.exp_refs(ctx, m, user_term)]);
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
        ~is_ap_head=false,
        ~ancestors=ancestors_inclusive,
        ~fit=Agree,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    uexp_to_info_map(
      ~ctx,
      ~ana,
      ~is_in_filter,
      ~is_ap_head,
      ~ancestors,
      ~probe_ids,
      ~fit,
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
  /* `let p = def` before the scope it binds over is analyzed. The
     definition is analyzed against the pattern's own type, the parts the
     pattern leaves open taken from [ana_pat]: the signature's expectation
     on the binding when it is a module item. [ctx_scope] binds the pattern
     at [ty_p], the definition's type met with that expectation. */
  let let_binding =
      (
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana_pat: option(Typ.t)=None,
        p: Pat.t,
        def: Exp.t,
        m,
      )
      : (let_binding, Map.t) => {
    let go = go(~ancestors);
    let go_pat = upat_to_info_map(~ctx, ~ancestors, ~probe_ids);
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
    let is_recursive = (syn: Typ.t) =>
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
    let (p_syn, _, _) =
      go_pat(~is_synswitch=true, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
    let def_ana =
      switch (ana_pat) {
      | None => p_syn.ty
      | Some(expected) => Typ.match_synswitch(p_syn.ty, expected)
      };
    /* A type annotation seals a module. The signature around an item without
       one hides nothing within that signature's module: what it hides there is
       what the item defines. */
    let fit =
      Option.is_some(ana_pat) && !Pat.is_annotated(p) ? Narrow : Seal;
    let written_def = def;
    let (def_term, def_rewrap) = Exp.unwrap(def);
    let def =
      switch (def_term, Typ.term_of(Typ.weak_head_normalize(ctx, def_ana))) {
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
    /* Passes MULTIPLY with let nesting, since each re-analyzes the whole
       definition: every let-bound function took the recursive path's four
       passes (is_recursive is structural -- any function counts), and any
       other let two (the probe, then the real pass), which is up to
       4^depth. So:

       - A definition that is not function-shaped cannot be recursive, so
         it gets the single ordinary pass in ctx and no probe at all.
         Exact.
       - A function-shaped one gets the recursion probe, with its binders
         in scope at the pattern's type (? when unannotated). When none of
         the probe's lookups was answered by one of those binders
         (Ctx.reads: a variable's, a type path's, a proof type's, a
         derivation quote's), what the ctx says about them changed nothing
         the probe computed but the ctxs it recorded. So the probe IS the
         analysis the later passes would repeat, once those ctxs are given
         the later pass's tail (reuse_probe): the binders at the probe's
         synthesized type when the let is recursive, and out of scope when
         it is not. That is exact whatever the binders shadow (but for the
         id of a tuple definition's expected type, which that pass would
         build afresh), so nesting costs nothing for a let whose definition
         does not call itself.
       - Otherwise the old passes run, reusing the probe only where a pass
         had exactly its inputs.

       is_rec, and so the elaboration (requires_fixf in let_finish), is
       unchanged. The probe starts from an empty info map, so that its map
       holds exactly the infos it added. */
    let probe =
      lazy(
        Ctx.recording(p_syn.ctx, () =>
          go(~ctx=p_syn.ctx, ~ana=def_ana, ~fit, def, Map.empty)
        )
      );
    let is_rec =
      fn_shaped
      && {
        let ((def_rec_probe, _, _), _) = Lazy.force(probe);
        let rec_check_ty =
          Typ.is_syn_switch(Typ.weak_head_normalize(ctx, def_ana))
            ? def_rec_probe.elab_syn_ty : def_ana;
        is_recursive(rec_check_ty);
      };
    let may_reuse_probe =
      fn_shaped
      && {
        let (_, reads) = Lazy.force(probe);
        !Ctx.answered_by(reads, Ctx.added(p_syn.ctx, ctx));
      };
    /* The probe's analysis as if run in ONTO, the ctx of the pass it
       stands for: every ctx it recorded has its tail p_syn.ctx swapped
       for ONTO's entries, in time proportional to the definition's size.
       None if an info cannot be repaired that way. */
    let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
      open OptUtil.Syntax;
      let ((def_info, def_elab, m_def), _) = Lazy.force(probe);
      let retail = Ctx.retail(~from=p_syn.ctx, ~onto);
      let* m =
        Id.Map.fold(
          m_def,
          ~init=Some(m),
          ~f=(~key as id, ~data as info, m) => {
            let* m = m;
            let+ info = Info.map_ctx(retail, info);
            Id.Map.set(m, ~key=id, ~data=info);
          },
        );
      let+ def_info = Info.map_exp_ctx(retail, def_info);
      (def_info, def_elab, m);
    };
    let (def, def_elab, def_ty, m) =
      if (!is_rec) {
        let (def, def_elab, m) =
          switch (may_reuse_probe ? reuse_probe(ctx) : None) {
          | Some(reused) => reused
          | None => go(~ctx, ~ana=def_ana, ~fit, def, m)
          };
        (def, def_elab, def.elab_syn_ty, m);
      } else {
        /* The recursive path's first pass had exactly the probe's inputs,
           so it IS the probe. */
        let ((def_base, _, _), _) = Lazy.force(probe);
        /* Analyze pattern to incorporate def type into ctx */
        let (p_ana', _, _) =
          go_pat(
            ~is_synswitch=false,
            ~co_ctx=CoCtx.empty,
            ~ana=def_base.elab_syn_ty,
            p,
            m,
          );
        let def_ctx = p_ana'.ctx;
        switch (may_reuse_probe ? reuse_probe(def_ctx) : None) {
        | Some((def, def_elab, m)) =>
          /* A function that never calls itself: the two passes below
             would re-derive the probe's type and then re-run it in
             def_ctx. Both passes synthesize the same type, so ana_ty_fn
             picks def_ana, and the probe, moved into def_ctx, is the
             final analysis. */
          (def, def_elab, def_base.elab_syn_ty, m)
        | None =>
          let (def_base2, _, _) =
            go(~ctx=def_ctx, ~ana=def_ana, ~fit, def, m);
          let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) =>
            Typ.is_syn_switch(ty_p) && !Typ.equal(ty_fn1, ty_fn2)
              ? ty_fn1 : ty_p;
          let ana =
            switch (
              (
                def_base.elab_syn_ty |> Typ.term_of,
                def_base2.elab_syn_ty |> Typ.term_of,
              ),
              def_ana |> Typ.term_of,
            ) {
            | ((Prod(ty_fns1), Prod(ty_fns2)), Prod(ty_ps)) =>
              let tys =
                List.map2_exn(
                  ~f=ana_ty_fn,
                  List.zip_exn(ty_fns1, ty_fns2),
                  ty_ps,
                );
              Prod(tys) |> Typ.temp;
            | ((_, _), _) =>
              ana_ty_fn(
                (def_base.elab_syn_ty, def_base2.elab_syn_ty),
                def_ana,
              )
            };
          let (def, def_elab, m) = go(~ctx=def_ctx, ~ana, ~fit, def, m);
          /* The pattern is bound at the definition's type with the pattern at
             its own type; the analysis under the recursive binding places the
             definition's marks and elaborates it. */
          (def, def_elab, def_base.elab_syn_ty, m);
        };
      };
    let ty_p =
      switch (ana_pat) {
      | None => def_ty
      | Some(expected) =>
        switch (Typ.meet(ctx, expected, def_ty)) {
        | Some(ty) => ty
        /* The module around it is sealed as a whole. */
        | None =>
          Option.is_some(
            Typ.coerce(ctx, ~seal=false, ~from=def_ty, expected),
          )
            ? def_ty : expected
        }
      };
    let (p_scope, _, _) =
      go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=ty_p, p, m);
    (
      {
        p,
        def,
        def_elab,
        def_ana,
        ty_p,
        ctx_scope:
          ModuleNames.note(m, ~ctx, ~scope=p_scope.ctx, p, written_def),
        is_rec,
      },
      m,
    );
  };
  /* The binding completed once its scope, of co-context [scope_co_ctx], is
     analyzed: the pattern as bound over it, and the definition as a fixpoint
     where it is recursive. */
  let let_finish =
      (~ctx, ~ancestors=ancestors_inclusive, b: let_binding, ~scope_co_ctx, m)
      : (let_finished, Map.t) => {
    let (p_ana, p_elab, m) =
      upat_to_info_map(
        ~ctx,
        ~ancestors,
        ~probe_ids,
        ~is_synswitch=false,
        ~co_ctx=scope_co_ctx,
        ~ana=b.ty_p,
        b.p,
        m,
      );
    let p_constraint = Info.pat_constraint(p_ana);
    let marks =
      if (Coverage.Constraint.is_irrefutable(p_constraint)) {
        [];
      } else {
        let Coverage.CheckMatrix.{ exhaustiveness, _ } =
          Coverage.check(
            [p_constraint],
            Typ.normalize(p_ana.ctx, p_ana.ty),
          );
        switch (exhaustiveness) {
        | Exhaustive => []
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch([], unseen_pattern),
          ]
        };
      };
    let pat_typ_refs = ModuleHelpers.pat_refs(ctx, m, b.p);
    let scope_co_ctx = CoCtx.mk(ctx, p_ana.ctx, scope_co_ctx);
    let requires_fixf =
      b.is_rec
      && CoCtx.has_any(
           CoCtx.union([b.def.co_ctx, scope_co_ctx, pat_typ_refs]),
           Pat.bound_vars(b.p),
         );
    /* A fixpoint binds the pattern in its definition too, so the names
       the definition uses recursively are not free in the let, as they
       are not at fun_id below. Leaving them in made every expression
       around a recursive let -- a module of recursive helpers, a
       function with one inside -- read a name that has no provenance
       in any reuse map, so none of it was ever reused, nor anything
       that reads it. When an outer binding has the same name, the name
       did have provenance, but the wrong one: the let depended on that
       outer binding, which it never reads, and editing it redid the
       let. */
    let co_ctx =
      CoCtx.union([
        requires_fixf ? CoCtx.mk(ctx, p_ana.ctx, b.def.co_ctx) : b.def.co_ctx,
        scope_co_ctx,
        pat_typ_refs,
      ]);
    let def_elab =
      LabeledTupleHelpers.align_exp_if_needed(ctx, b.def_ana, b.def_elab);
    let (def_elab, m) =
      if (!requires_fixf) {
        (def_elab |> Exp.add_name(Pat.get_var(b.p)), m);
      } else {
        let def_elab =
          def_elab
          |> Exp.add_name(Option.map(~f=s => s ++ "+", Pat.get_var(b.p)));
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
        (fixf, m);
      };
    (
      {
        p_ana,
        p_elab,
        def_elab,
        marks,
        co_ctx,
        probe_targets:
          SubexpProbeTargets.union_all([
            p_ana.probe_targets,
            b.def.probe_targets,
          ]),
      },
      m,
    );
  };
  /* [decl], a type declaration read where [ctx] is in scope, before the scope
     it binds over is analyzed. [ctx_scope] binds it and its constructors. */
  let alias_binding =
      (~ctx, ~ancestors=ancestors_inclusive, decl: TypeDecl.t, utyp: Typ.t, m)
      : (alias_binding, Map.t) => {
    let ctx_alias = TypeDecl.bind(ctx, decl);
    /* Where the definition's info is read. The alias is in scope there, as it
       was where its names were resolved. */
    let ctx_def =
      switch (decl.meaning) {
      | Plain => TypeDecl.bind(~kind=Abstract, ctx, decl)
      | Recursive(_) => ctx_alias
      };
    /* The definition as resolved, where the alias and any head parameters
       bind themselves, so the info names each binder as [decl.typ] does. */
    let (def_info, m) =
      resolved_utyp_to_info_map(
        ~ctx=TypeDecl.bind_params(ctx_def, decl.params),
        ~ancestors,
        ~expects=TypExpectation.AnyKindExpected,
        decl.def,
        m,
      );
    (
      {
        ctx_scope: TypeDecl.bind_constructors(ctx_alias, decl),
        def_info,
        typ_refs: ModuleHelpers.typ_refs(ctx, m, utyp),
      },
      m,
    );
  };
  /* A value where a tuple of one label is expected is lifted into it:

       e <= ty  ~>  d
       ---------------------
       e <= (l=ty)  ~>  (l=d)

     The premise is the only analysis of [e] at [ty], and all that is known of
     the lifted value comes from it. To analyze [e] a second time inside the
     tuple would double the work at each level of a nested value. */
  let lift_into_singleton = (l, entry_ty, m) => {
    /* The tuple takes the ids of [e], so [e] in it needs ids of its own. */
    let (entry, entry_elab, m) =
      go(~fit, ~ana=entry_ty, Exp.fresh(Exp.term_of(uexp)), m);
    let entry = {
      ...entry,
      user_term: uexp,
    };
    let (info, elab, m) =
      add(
        ~elab_term=
          Tuple([TupLabel(Label(l) |> Exp.fresh, entry_elab) |> Exp.fresh])
          |> rewrap,
        ~elab_syn_ty=
          LabeledTupleStaticsHelpers.singleton_type(l, entry.elab_syn_ty),
        ~syn_ty=LabeledTupleStaticsHelpers.singleton_type(l, entry.syn_ty),
        ~message=entry.message,
        ~co_ctx=entry.co_ctx,
        ~probe_targets=entry.probe_targets,
        ~label_inference=
          Some(
            SingletonLabelInference({
              label: l,
              pre_labeled_info: entry,
            }),
          ),
        m,
      );
    /* The cursor is on [e] as written, whose marks are those of the entry. */
    (info, elab, add_info(ids, InfoExp(entry), m));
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
      let (e, e_elab, m) = go(~fit, ~ana, e, m);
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
      let (e, e_elab, m) = go(~fit=Seal, ~ana=t_ty, ~ctx=t.ctx, e, m);
      /* The annotation carries the expectation, so an ascription the body's
         rule added to settle on it would only repeat it. */
      let e_elab = without_inserted_ascription(e_elab);
      /* If the ascribed type does not fit what is expected, the mark goes
         on the part of the written type that does not fit. Whether it fits
         is decided on the desugared type, which meets at least as much as
         the written one, so a misfit always has a written part. */
      let misfit =
        !Typ.is_consistent(ctx, ana, t_ty)
        && Option.is_none(coerce(~ctx, ~ana, t_ty));
      let (marked_in_type, m) =
        misfit
          ? mark_misfit_ascription(ctx, ~ann=t.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(e_elab, embedded_typ(ctx, t_ty)) |> rewrap,
        ~elab_syn_ty=t_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
        ~co_ctx=e.co_ctx,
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
        Operators.replace_literal(
          c,
          Typ.is_ana_atom(ana),
          Ctx.use_mode(ctx),
        );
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
        /* As in ascribe_branch: of one type, `?`, with the disagreement at the
           mark. */
        let ds =
          List.map2_exn(es_elabs, syn_tys, ~f=(d, t) =>
            cast_unless_equal(ctx, d, t, Unknown(Internal) |> Typ.temp)
          );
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
         against the element-level ana. It keeps its names: resolving them
         expands a large sum once per cons cell. Only the ascription on a
         tail of another type resolves them (`embedded_typ`), and the tails
         of a long list have the element type already. */
      let inner_elab_syn_ty = Typ.all_ids_temp(hd.elab_syn_ty);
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
      /* The elements of both go on under one type. */
      let concat = elem_ty => {
        let list_ty = List(elem_ty) |> Typ.temp;
        let part = (e: Info.exp, elab) =>
          cast_unless_equal(ctx, elab, e.elab_syn_ty, list_ty);
        ListConcat(part(e1, e1_elab), part(e2, e2_elab)) |> rewrap;
      };
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=concat(Unknown(Internal) |> Typ.temp),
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
          ~elab_term=concat(elem_ty),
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
      let (e, e_elab, m) = go(~fit, ~ana, e, m);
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
      let (e, e_elab, m) = go(~fit, ~ana, ~is_ap_head, e, m);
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
      let (e, e_elab, m) = go(~fit, ~ana, ~is_ap_head, e, m);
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
      let op = Operators.replace_un_op(op, Ctx.use_mode(ctx)); // Replace op if necessary due to `use`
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
      let op = Operators.replace_bin_op(op, Ctx.use_mode(ctx)); // Replace op if necessary due to `use`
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
        | Some(ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=
              switch (Typ.fun_in(ctx, ty)) {
              | Some(found) => [
                  CompareFun({
                    ty,
                    found,
                  }),
                ]
              | None => []
              },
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
        switch (MatchedTyp.head(ctx, t1.elab_syn_ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (MatchedTyp.head(ctx, t2.elab_syn_ty).term) {
        | Prod(_)
        | Unknown(_) => m
        | _ => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;

      switch (
        MatchedTyp.head(ctx, t1.elab_syn_ty).term,
        MatchedTyp.head(ctx, t2.elab_syn_ty).term,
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
                let (e_info, elab, m) = go(~fit, ~ana, e, m);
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
                  go(~fit, ~ana=val_mode, value, m);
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
                let (e_info, elab, m) = go(~fit, ~ana, e, m);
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
      let (e, elab_inner, m) = go(~fit, ~ana, e, m);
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
      let (e, elab_child, m) = go(~fit, ~ana=val_mode, e, m);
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
      /* What stands right of the dot: a label, a hole one could fill, or an
         expression that is neither. */
      let right =
        switch (e2.term) {
        | Label(name) => `Label(name)
        | EmptyHole => `Hole
        | Invalid(_)
        | Asc(_)
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Undefined
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | Fun(_)
        | TypFun(_)
        | Tuple(_)
        | ExplicitNonlabel
        | TupLabel(_)
        | Dot(_)
        | LivelitName(_)
        | Var(_)
        | Let(_)
        | Theorem(_)
        | ProofObject(_)
        | Forall(_)
        | FixF(_)
        | TyAlias(_)
        | Use(_)
        | Ap(_)
        | TypAp(_)
        | DeferredAp(_)
        | If(_)
        | Seq(_)
        | Test(_)
        | HintedTest(_)
        | Filter(_)
        | Closure(_)
        | Parens(_)
        | Projector(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Match(_)
        | TupleExtension(_)
        | Module(_)
        | ModuleExp(_) => `NotALabel
        };
      /* The label child, in dot position. A `Label` is a label here, with
         [marks] and [message] of its own; anything else is analyzed as an
         expression and tagged as being in label position. [labels] are
         what could stand here, for completion. */
      let label_child = (~cls=?, ~marks, ~message=?, ~elab_syn_ty, labels, m) =>
        switch (right) {
        | `Label(_) =>
          add(
            ~cls?,
            ~user_term=e2,
            ~elab_term=e2,
            ~ancestors=ancestors_inclusive,
            ~ctx,
            ~ana=syn,
            ~elab_syn_ty,
            ~marks,
            ~message?,
            ~co_ctx=CoCtx.empty,
            ~label_inference=None,
            ~inferred_label=None,
            ~dot_labels=labels,
            ~label_sort=true,
            ~warnings=[],
            m,
          )
        | `Hole
        | `NotALabel =>
          let (info_e2, elab_e2, m) = go(~ana=syn, e2, m);
          (
            info_e2,
            elab_e2,
            m
            |> set_label_sort_exp(_, e2, true)
            |> set_dot_labels_exp(_, e2, labels),
          );
        };
      let dot =
          (
            ~cls=?,
            ~marks=[],
            ~message=?,
            ~elab_syn_ty,
            labels,
            (info_e2, elab_e2, m): (Info.exp, Exp.t, Map.t),
          ) =>
        add(
          ~cls?,
          ~elab_term=Dot(e1_elab, elab_e2) |> rewrap,
          ~elab_syn_ty,
          ~marks,
          ~message?,
          ~dot_labels=labels,
          ~co_ctx=CoCtx.union([info_e1.co_ctx, info_e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              info_e1.probe_targets,
              info_e2.probe_targets,
            ]),
          m,
        );
      let unknown = Unknown(Internal) |> Typ.temp;
      switch (Typ.head_sig(ctx, info_e1.elab_syn_ty)) {
      | Some(s) =>
        /* `m.x`: the module's value member x. A missing member, or a type
           member named as a value, is marked on the label; the dot carries
           the same as a message. Unless a hole item in the signature could
           declare x: then x is unknown. */
        /* The type path the left side is, if it is one: a module variable, or
           a member of one, `M.P`. */
        let rec path_of = (e: Exp.t): option(Typ.t) =>
          switch (Exp.term_of(e)) {
          | Parens(e) => path_of(e)
          | Var(name) =>
            Ctx.lookup_var(ctx, name)
            |> Option.map(~f=({ name, _ }: Ctx.var_entry) =>
                 (Var(name): Typ.term) |> Typ.temp
               )
          | Dot(e, { term: Label(label), _ }) =>
            path_of(e)
            |> Option.map(~f=path =>
                 ProdProjection(path, Label(label) |> Typ.temp) |> Typ.temp
               )
          | Dot(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | Label(_)
          | ExplicitNonlabel
          | TupLabel(_)
          | LivelitName(_)
          | Let(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | FixF(_)
          | TyAlias(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Test(_)
          | HintedTest(_)
          | Filter(_)
          | Closure(_)
          | Projector(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => None
          };
        /* Read through the path, a member's type names the path's type
           members (`M.x : M.T`); otherwise each member stands alone. No type
           path reaches a module inside a labeled tuple (`p.a`), so there it
           does too. A type it hides has no other name than its path, so there
           any expression that names a module will do (ModuleNames). */
        let is_module_path = path => Option.is_some(Typ.path_sig(ctx, path));
        let self =
          switch (Option.filter(path_of(e1_elab), ~f=is_module_path)) {
          | Some(path) => Some(path)
          | None =>
            Typ.hides(ctx, info_e1.elab_syn_ty)
              ? Option.filter(ModuleNames.path_of(m, e1), ~f=is_module_path)
              : None
          };
        let members = Typ.sig_members(~self?, s);
        let labels = Sig.value_names(members);
        let label_child = label_child(~cls=Cls.Exp(ModuleMember));
        let dot = (~marks=?, ~message=?, ~elab_syn_ty, child) =>
          dot(
            ~cls=Cls.Exp(ModuleProjection),
            ~marks?,
            ~message?,
            ~elab_syn_ty,
            labels,
            child,
          );
        switch (right) {
        | `Label(name) =>
          switch (Sig.find_value(members, name)) {
          | Some(ty) =>
            label_child(~marks=[], ~elab_syn_ty=ty, labels, m)
            |> dot(~elab_syn_ty=ty)
          | None when Sig.has_hole_item(Sig.items(s)) =>
            label_child(~marks=[], ~elab_syn_ty=unknown, labels, m)
            |> dot(~elab_syn_ty=unknown)
          | None =>
            let (mark, message) =
              if (Sig.has_type(members, name)) {
                (
                  Mark.ModuleMemberIsType(name),
                  Message.ModuleMemberIsType(name),
                );
              } else {
                let not_found: Mark.member_not_found = {
                  name,
                  members: labels,
                };
                (
                  Mark.ModuleMemberNotFound(not_found),
                  Message.ModuleMemberNotFound(not_found),
                );
              };
            label_child(
              ~marks=[mark],
              ~elab_syn_ty=Label(name) |> Typ.temp,
              labels,
              m,
            )
            |> dot(~message=Message.Exp(message), ~elab_syn_ty=unknown);
          }
        | `Hole =>
          label_child(~marks=[], ~elab_syn_ty=unknown, labels, m)
          |> dot(~elab_syn_ty=unknown)
        | `NotALabel =>
          label_child(~marks=[], ~elab_syn_ty=unknown, labels, m)
          |> dot(~marks=[BadLabel(Exp(e2))], ~elab_syn_ty=unknown)
        };
      | None =>
        /* `t.x`: the labeled element x of a tuple, or the column x of a
           list of tuples, so the element head is resolved too. */
        let left =
          switch (Typ.term_of(MatchedTyp.head(ctx, info_e1.elab_syn_ty))) {
          | Prod(ts) => `Tuple(ts)
          | Unknown(_) => `Unknown
          | List(element) =>
            switch (Typ.term_of(MatchedTyp.head(ctx, element))) {
            | Prod(ts) => `Column(ts)
            | Unknown(_) => `UnknownColumn
            | List(_)
            | Atom(_)
            | DrvQuoteTy(_)
            | Label(_)
            | ExplicitNonlabel
            | Var(_)
            | Arrow(_)
            | Sum(_)
            | TupLabel(_)
            | Parens(_)
            | Projector(_)
            | Rec(_)
            | Poly(_)
            | TypAbs(_)
            | TypParamAp(_)
            | TypTuple(_)
            | ProofOf(_)
            | ProdProjection(_)
            | ProdExtension(_)
            | Sig(_)
            | TypeMember(_) => `NotATuple
            }
          | Atom(_)
          | DrvQuoteTy(_)
          | Label(_)
          | ExplicitNonlabel
          | Var(_)
          | Arrow(_)
          | Sum(_)
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_)
          | TypeMember(_) => `NotATuple
          };
        let labels =
          switch (left) {
          | `Tuple(ts)
          | `Column(ts) =>
            List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst)
          | `Unknown
          | `UnknownColumn
          | `NotATuple => []
          };
        let label_child = (~marks=[], ~elab_syn_ty, m) =>
          label_child(~marks, ~elab_syn_ty, labels, m);
        let dot =
            (
              ~cls=Cls.Exp(TupleProjection),
              ~marks=[],
              ~message=?,
              ~elab_syn_ty,
              child,
            ) =>
          dot(~cls, ~marks, ~message?, ~elab_syn_ty, labels, child);
        let element = (ts, name) =>
          LabeledTuple.find_label(Typ.match_tup_label, ts, name)
          |> Option.map(~f=(t: Typ.t) =>
               switch (t.term) {
               | TupLabel(_, typ) => typ
               | Unknown(_)
               | Atom(_)
               | DrvQuoteTy(_)
               | Var(_)
               | List(_)
               | Arrow(_)
               | Sum(_)
               | Prod(_)
               | ExplicitNonlabel
               | Label(_)
               | Parens(_)
               | Projector(_)
               | Rec(_)
               | Poly(_)
               | TypAbs(_)
               | TypParamAp(_)
               | TypTuple(_)
               | ProofOf(_)
               | ProdProjection(_)
               | ProdExtension(_)
               | TypeMember(_)
               | Sig(_) => t
               }
             );
        /* The element named: the label at the element's type, the dot at
           the type [projected] from it. A label the tuple lacks is marked on
           the label, and the dot carries the same as a message. */
        let project = (ts, name, m, ~projected) =>
          switch (element(ts, name)) {
          | Some(typ) =>
            label_child(~elab_syn_ty=typ, m)
            |> dot(~elab_syn_ty=projected(typ))
          | None =>
            label_child(
              ~marks=[LabelNotFound(name, labels)],
              ~elab_syn_ty=Label(name) |> Typ.temp,
              m,
            )
            |> dot(
                 ~message=Message.Exp(TupleLabelNotFound(name, labels)),
                 ~elab_syn_ty=unknown,
               )
          };
        switch (left, right) {
        | (`Tuple(ts), `Label(name)) =>
          project(ts, name, m, ~projected=Fun.id)
        | (`Column(ts), `Label(name)) =>
          project(ts, name, m, ~projected=typ => List(typ) |> Typ.fresh)
        | (`Unknown, `Label(name)) =>
          /* The left is a tuple with at least this label. */
          let ts = [TupLabel(Label(name) |> Typ.temp, unknown) |> Typ.temp];
          let (_, _, m) = go(~ana=Prod(ts) |> Typ.temp, e1, m);
          project(ts, name, m, ~projected=Fun.id);
        | (`Tuple(_) | `Column(_) | `Unknown, `Hole) =>
          label_child(~elab_syn_ty=unknown, m) |> dot(~elab_syn_ty=unknown)
        | (`Tuple(_) | `Column(_) | `Unknown, `NotALabel) =>
          label_child(~elab_syn_ty=unknown, m)
          |> dot(~marks=[BadLabel(Exp(e2))], ~elab_syn_ty=unknown)
        | (`UnknownColumn, `Label(_) | `Hole | `NotALabel) =>
          label_child(~elab_syn_ty=unknown, m)
          |> dot(~elab_syn_ty=List(unknown) |> Typ.temp)
        | (`NotATuple, `Label(_) | `Hole | `NotALabel) =>
          label_child(~elab_syn_ty=unknown, m)
          |> dot(
               ~cls=Cls.Exp(Dot),
               ~marks=[DotOperatorRequiresTuple],
               ~elab_syn_ty=unknown,
             )
        };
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
    | Filter(Filter({ pat: cond, act }), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let (body, body_elab, m) = go(~fit, ~ana, body, m);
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
      let (body, body_elab, m) = go(~fit, ~ana, body, m);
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
      let (e2, e2_elab, m) = go(~fit, ~ana, e2, m);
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
      | ([FreeConstructor(_)], _)
      | (_, Some(_)) =>
        /* If not a known constructor, try looking up as a variable.
           This supports capitalized module names like M.x where M is
           parsed as Constructor but is actually a variable binding. */
        let name = ctr;
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({ typ, _ }) =>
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
        };
      | _ =>
        let ctor_ty_for_ann = embedded_typ(ctx, syn_res) |> Typ.all_ids_temp;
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
        let poly_schema =
          switch (ConstructorStaticsHelpers.lookup_ctr_for_ana(ctx, ctr, ana)) {
          | Some({ typ: { term: Poly(_), _ } as schema, _ }) =>
            Some(embedded_typ(ctx, schema) |> Typ.all_ids_temp)
          /* An alias without parameters: its constructors' types are not
             quantified (Ctx.quantify_params). */
          | Some(_)
          | None => None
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
          | [_, ..._] =>
            let schema =
              switch (poly_schema) {
              | Some(schema) => schema
              | None => ctor_ty_for_ann
              };
            let elab_type_args =
              List.map(type_args, ~f=arg =>
                Kinding.erase_kind_errors(ctx, arg)
                |> embedded_typ(ctx)
                |> Typ.all_ids_temp
              );
            ConstructorStaticsHelpers.wrap_typ_param_aps(
              ~rewrap,
              IdTagged.derived(
                ~salt="elab-ctor",
                Exp.rep_id(uexp),
                Constructor(ctr, Some(Some(schema))): Exp.term,
              ),
              elab_type_args,
            );
          };
        /* The type the annotation gives it, at the type arguments. add refines it
           by ana, which keeps names written there, `List(Int)`, for messages and
           for the surrounding `Ap` to pass on to nested constructors. */
        let (syn_ty, _) =
          ConstructorStaticsHelpers.exp_typ(ctx, ctr, ana, ty);
        let elab_term =
          is_ap_head
            ? elab_term : constructor_as_function(ctx, elab_term, syn_ty);
        add(
          ~elab_term,
          ~elab_syn_ty=syn_ty,
          ~refined_by_ana=true,
          ~marks=marks_res,
          ~co_ctx=CoCtx.empty,
          m,
        );
      };
    | Ap(dir, fn, arg) =>
      switch (Exp.strip_wrappers(fn).term) {
      | LivelitName(s) =>
        // refer to livelit context to find types
        switch (Ctx.lookup_livelit(ctx, s)) {
        | Some({ expansion_t, model_t, expand, _ }) =>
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

        let (fn, fn_elab, m) =
          go(~ana=fn_ana(ctx, ana, fn), ~is_ap_head=true, fn, m);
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
          /* A constructor holds its argument as it is. A function casts it by its
             pattern. */
          let arg_elab =
            Option.is_some(constructor_name(fn_elab))
            && !Typ.is_more_precise(ctx, arg.elab_syn_ty, ty_in)
              ? ascribe(ctx, arg_elab, arg.elab_syn_ty, Some(ty_in))
              : arg_elab;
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
      let (fn, fn_elab, m) = go(~ana=typfn_ana, ~is_ap_head=true, fn, m);
      let (_, arg_ty, m) =
        utyp_to_ty_and_info_map(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utyp,
          m,
        );
      let elab_term = TypAp(fn_elab, embedded_typ(ctx, arg_ty)) |> rewrap;
      let unknown = Unknown(Internal) |> Typ.temp;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      /* `e@<T1, T2>` (a `TypTuple`) instantiates every binder of a
         multi-binder `poly a, b -> …` at once. On an arity mismatch the
         result is unknown, so the body's binders don't leak out. */
      let (elab_term, elab_syn_ty, marks) =
        switch (option_name) {
        | None => (elab_term, ty_body, []) /* invalid name matches with no free type variables. */
        /* It takes any arguments, and names none in its body. */
        | Some(name) when TPat.binds_any_number(name) => (
            elab_term,
            ty_body,
            [],
          )
        | Some(name) =>
          let binders = TPat.binders_of(name);
          let args = TypDeferral.slots(arg_ty);
          let (expected, actual) = (
            List.length(binders),
            List.length(args),
          );
          if (expected == actual) {
            (elab_term, Typ.subst_many(args, binders, ty_body), []);
          } else {
            /* Evaluation goes on with `?` for each binder (DHExp.type_args), and
               the type that gives is cast to `?`, so that the mark is the only
               one. */
            let ty =
              Typ.subst_many(
                List.map(binders, ~f=_ => unknown),
                binders,
                ty_body,
              );
            (
              cast_unless_equal(ctx, elab_term, ty, unknown),
              unknown,
              [
                Mark.TypFunApplyArityMismatch({
                  expected,
                  actual,
                }),
              ],
            );
          };
        };
      let elab_term =
        is_ap_head
          ? elab_term : constructor_as_function(ctx, elab_term, elab_syn_ty);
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

      let (fn, fn_elab, m) = go(~ana=fn_ana(ctx, ana, fn), fn, m);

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
      let (mode_pat, mode_body) = MatchedTyp.arrow_tolerant(ctx, ana);
      /* The type elaboration recorded, whose names are read where the function
         now stands: a step can put it under a binder of the same name. */
      let mode_pat =
        Option.value_map(typ, ~default=mode_pat, ~f=Typ.resolve_vars(ctx));
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=mode_pat, p, m);
      let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=mode_body, e, m);
      /* Second pass: re-analyze the pattern to attach the body's co_ctx.
         Use `p'.ty` (the ana-meet'd type) rather than `p'.syn_ty`.
         For bare `Var`/`EmptyHole` patterns `syn_ty` is `?`, which
         would erase the ana info on the pattern (breaking e.g. the
         Introduce feature and any display that relies on the pattern's
         recorded `ana`). `p'.ty` preserves the ana. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, ~ana=p'.ty, p, m);
      /* A type in the pattern can name a module bound before it there,
         `fun (m : S, x : m.T) -> ...`. */
      let leave = Typ.leave_scope(~inner=p.ctx, ~outer=ctx);
      let elab_syn_ty_fun =
        Arrow(leave(p.ty), leave(e.elab_syn_ty)) |> Typ.temp;
      /* Irrefutable patterns exhaust any type: skip the coverage check
         and, more importantly, the deep normalize it requires. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
            Coverage.check([p_constraint], Typ.normalize(p.ctx, p.ty));
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch([], unseen_pattern),
            ]
          };
        };
      let elab_term =
        Fun(p_elab, e_elab, Some(embedded_typ(ctx, leave(p.ty))), n)
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=elab_syn_ty_fun,
        ~syn_ty=Arrow(leave(p.ty), leave(e.syn_ty)) |> Typ.temp,
        ~marks=marks_fun,
        ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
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
        Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, utpat);
      let user_binders = TPat.binders_of(utpat);
      let mode_body =
        switch (name_expected_opt) {
        | Some(expected_tpat) =>
          /* Each expected binder by the name the user has for it, and `?` where
             there is none: a hole, a name of a base type (an error), or another
             number of binders, which the abstraction reports if it does not fit.
             The expected name is not in scope in the body, where it could mean
             another binder or an outer type. */
          let expected_binders = TPat.binders_of(expected_tpat);
          let name_of = (user_b): Typ.term =>
            switch (TPat.tyvar_of_utpat(user_b)) {
            | Some(name) when !Ctx.is_base_typ(name) => Var(name)
            | Some(_)
            | None => Unknown(Internal)
            };
          let args =
            List.length(expected_binders) == List.length(user_binders)
              ? List.map(user_binders, ~f=name_of)
              : List.map(expected_binders, ~f=_: Typ.term =>
                  Unknown(Internal)
                );
          Typ.subst_many(
            List.map(args, ~f=Typ.temp),
            expected_binders,
            item,
          );
        | None => item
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
    | Let(p, def, body) =>
      let (binder, def) = FunctionSugar.binding(p, def);
      let (b, m) = let_binding(~ctx, binder, def, m);
      let (body, body_elab, m) = go(~ctx=b.ctx_scope, ~ana, ~fit, body, m);
      let (f, m) = let_finish(~ctx, b, ~scope_co_ctx=body.co_ctx, m);
      let m = FunctionSugar.add_binder_infos(m, ~user_pat=p);
      add(
        ~elab_term=Let(f.p_elab, f.def_elab, body_elab) |> rewrap,
        ~elab_syn_ty=
          Typ.leave_scope(~inner=b.ctx_scope, ~outer=ctx, body.elab_syn_ty),
        ~syn_ty=Typ.leave_scope(~inner=b.ctx_scope, ~outer=ctx, body.syn_ty),
        ~marks=f.marks,
        ~co_ctx=f.co_ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([f.probe_targets, body.probe_targets]),
        m,
      );
    | Theorem({ term: Var(_), _ } as p, e1, e2) =>
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      let (p', _, _) =
        go_pat(
          ~is_synswitch=false,
          ~co_ctx=CoCtx.empty,
          ~ana=Typ.fresh(ProofOf(e1)),
          p,
          m,
        );
      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, ~fit, e2, m);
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
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      let (p', _, _) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana=syn, p, m);
      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, ~fit, e2, m);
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
      let (e_info, e_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=ProofObject(e_elab) |> rewrap,
        ~elab_syn_ty=Typ.temp(ProofOf(e)),
        ~marks=[],
        ~co_ctx=e_info.co_ctx,
        m,
      );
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
      /* The elaborated binder keeps the type it is written with, so the
         body is ascribed with what it was checked against, and the fix has
         the binder's syn type. Where that does not fit ana, the binder is
         marked for it, and the fix only settles on ana. The type is
         normalized, as in any ascription: evaluation has no context to look
         an alias up in. */
      let elab_term =
        FixF(
          p_elab,
          Asc(e_elab, embedded_typ(ctx, body_ana)) |> Exp.fresh,
          env,
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=p'.syn_ty,
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=CoCtx.mk(ctx, p''.ctx, e'.co_ctx),
        ~probe_targets=
          SubexpProbeTargets.union_all([p''.probe_targets, e'.probe_targets]),
        m,
      );
    | If(e0, e1, e2) =>
      let branch_ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (cond, cond_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e0, m);
      let (cons, cons_elab, m) = go(~fit=branch_fit, ~ana, e1, m);
      let (alt, alt_elab, m) = go(~fit=branch_fit, ~ana, e2, m);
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
    | Match(written_scrut, rules) =>
      let (scrut, scrut_elab, m) = go(~ana=syn, written_scrut, m);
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

      let p_ctxs =
        List.map2_exn(ps, ps', ~f=(p, info) =>
          ModuleNames.note(
            m,
            ~ctx,
            ~scope=Info.pat_ctx(info),
            p,
            written_scrut,
          )
        );
      let (m, es_and_elabs) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e, ctx)) => {
            let (e, elab, m) = go(~ctx, ~ana, ~fit=branch_fit, e, m);
            (m, (e, elab));
          },
        );
      let (es, es_elabs) = List.unzip(es_and_elabs);

      let e_syn_tys =
        List.map2_exn(es, p_ctxs, ~f=(e: Info.exp, inner) =>
          Typ.leave_scope(~inner, ~outer=ctx, e.elab_syn_ty)
        );
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(ctx, e_syn_tys, branch_ids);
      let (m, constraints_and_elabs) =
        List.fold_map(
          List.zip_exn(ps, e_co_ctxs),
          ~init=m,
          ~f=(m, (p, co_ctx)) => {
            let (info, p_elab, m) =
              go_pat(
                ~is_synswitch=false,
                ~co_ctx,
                ~ana=scrut.elab_syn_ty,
                p,
                m,
              );
            (m, (Info.pat_constraint(info), p_elab));
          },
        );
      let (constraints, ps_elabs) = List.unzip(constraints_and_elabs);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut.elab_syn_ty);
      let Coverage.CheckMatrix.{ exhaustiveness, redundant_rows } =
        Coverage.check(constraints, normalized_scrut_ty);

      let marks_match' =
        switch (exhaustiveness) {
        | Exhaustive => marks_match
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch(marks_match, unseen_pattern),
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
                let info = prepend_pat_mark(info, Mark.Redundant);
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
        List.map2_exn(e_syn_tys, es_elabs, ~f=(e_syn_ty, elab) =>
          ascribe_branch(
            ctx,
            ~marks=marks_match,
            ~met=syn_ty_match,
            elab,
            e_syn_ty,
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
            List.map2_exn(es, p_ctxs, ~f=(e: Info.exp, inner) =>
              Typ.leave_scope(~inner, ~outer=ctx, e.syn_ty)
            ),
          ),
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | TyAlias(typat, utyp, body) =>
      switch (TypeDecl.resolve(ctx, typat, utyp)) {
      /* A base type's name is not an alias's: it is marked, and binds
         nothing. */
      | Some(decl) when !Ctx.is_base_typ(decl.written) =>
        let m =
          utpat_to_info_map(
            ~at_alias_head=true,
            ~alias_kind=decl.kind,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~warnings=Warning.type_binding(ctx, decl.binder, decl.typ),
            typat,
            m,
          )
          |> snd;
        let (a, m) = alias_binding(~ctx, decl, utyp, m);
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
          go(~ctx=a.ctx_scope, ~ana, ~fit, body, m);
        /* Elaboration drops the alias. The body's elaboration names it
           nowhere, its types being written out (embedded_typ); the types the
           body synthesizes may, and must not leave the alias's scope so. */
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=Typ.subst(decl.typ, decl.binder, ty_body),
          ~syn_ty=Typ.subst(decl.typ, decl.binder, syn_ty_body),
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        );
      | Some(_)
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
          go(~ctx, ~ana, ~fit, body, m);
        let (_, m) =
          utyp_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~expects=TypExpectation.AnyKindExpected,
            utyp,
            m,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_body,
          ~syn_ty=syn_ty_body,
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        );
      }
    | Use(typ, body) =>
      let (typ, m) =
        utyp_to_info_map(~ctx, ~ancestors=ancestors_inclusive, typ, m);
      let use_mode: option(Operators.mode) =
        switch (typ.ty |> Typ.weak_head_normalize(ctx) |> Typ.term_of) {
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
      let (body, body_elab, m) = go(~ctx=ctx', ~ana, ~fit, body, m);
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
      let ana_items =
        Typ.head_sig(ctx, ana)
        |> Option.map(~f=s => ClosedSig.items(Sig.closed(s)));
      /* What the signature expects of each member, read on its own. That is
         the same for every item, unless the signature hides a type, which is
         the one the items so far define, or the module defines a type in
         [redefined] otherwise. That is marked at its definition. Which of the
         two was meant is not known, so to the members after it the type is
         unknown, and none of them is marked for the same thing. */
      let expected_of = ana =>
        ModuleHelpers.expected_of(ctx, ana)
        |> Option.value(~default=ModuleHelpers.expects_nothing);
      let expected_as_declared =
        switch (segment) {
        | None => expected_of(ana)
        | Some(s) => s.seg_expected
        };
      let expected_with = (redefined: list(string)) =>
        switch (redefined, ana_items) {
        | ([], _)
        | (_, None) => expected_as_declared
        | ([_, ..._], Some(items)) =>
          items
          |> List.map(~f=(item: Sig.t) =>
               switch (Sig.member_of_item(item)) {
               | Some(TypeManifest(label, _))
                   when List.mem(redefined, label, ~equal=String.equal) =>
                 Sig.map_typ(_ => Unknown(Internal) |> Typ.temp, item)
               | Some(TypeManifest(_) | TypeAbstract(_) | Val(_))
               | None => item
               }
             )
          |> (items => Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp)
          |> expected_of
        };
      /* What each item exports: the names it binds, values and a type, that no
         later item rebinds. */
      let exports =
        switch (segment) {
        | None => ModuleHelpers.exported_names(items)
        | Some(_) => Id.Map.empty
        };
      let exported_by = (item: Mod.t): ModuleHelpers.exported =>
        switch (segment) {
        | None =>
          Id.Map.find(exports, Mod.rep_id(item))
          |> Option.value(~default=ModuleHelpers.exports_nothing)
        | Some(s) => s.seg_exported
        };
      /* The type of an item read where [ctx] is in scope, as the signature
         states it. */
      let export = (~ctx, ~siblings: ModuleHelpers.siblings, inner, ty) =>
        ModuleHelpers.exported_type(
          ~inner,
          ~ctx,
          ~standing=siblings.standing,
          ty,
        );
      let add_item =
          (~ctx, ~marks=[], ~ty, ~co_ctx, ~scope_co_ctx, item: Mod.t, m) =>
        add_info(
          IdTagged.ids(item),
          InfoMod({
            id: Mod.rep_id(item),
            user_term: item,
            cls: Mod(Mod.cls_of_term(item.term)),
            sort: Mod,
            ctx,
            ancestors: ancestors_inclusive,
            marks,
            ty,
            co_ctx,
            scope_co_ctx,
          }),
          m,
        );
      let with_item = (c: checked_items, item: Mod.t, term: Mod.term) => {
        ...c,
        items: [
          {
            ...item,
            term,
          },
          ...c.items,
        ],
      };
      /* A binding item, bound over the items after it. [p] binds the
         names it exports; [member] forms the exported item of each. Only
         the exported names are expected anything of, and they are used by
         being exported. */
      let binding_item =
          (
            ~ctx,
            ~siblings,
            ~redefined,
            ~member: (~label: string, Ctx.var_entry, Typ.t) => Sig.t,
            ~go_rest,
            item: Mod.t,
            p: Pat.t,
            def: Exp.t,
            m,
          )
          : (let_finished, checked_items, Map.t) => {
        /* The names it binds, each with the label of its member, of the
           members it exports. */
        let labels =
          List.map(~f=x => (x, Mod.label(item, x)), Pat.bound_vars(p));
        let exported =
          List.filter(labels, ~f=((_, label)) =>
            List.mem(exported_by(item).values, label, ~equal=String.equal)
          );
        let expected =
          ModuleHelpers.expected_members(
            ~ctx,
            ~siblings,
            ~select=
              (m: Sig.member) =>
                switch (m) {
                | Val(l, ty) =>
                  List.filter_map(exported, ~f=((x, label)) =>
                    String.equal(l, label) ? Some(Sig.Val(x, ty)) : None
                  )
                | TypeManifest(_)
                | TypeAbstract(_) => []
                },
            expected_with(redefined),
          );
        let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
        let expectation = ModuleHelpers.expected_pat_type(~ctx, expected, p);
        let ana_pat =
          Option.map(
            ~f=(e: ModuleHelpers.pat_expectation) => e.ty,
            expectation,
          );
        let checked =
          Option.value_map(
            expectation,
            ~default=[],
            ~f=
              ModuleHelpers.checked_on_item(
                ~ctx,
                ~siblings,
                ~label=Mod.label(item),
                expected_with(redefined),
              ),
          );
        let (b, m) = let_binding(~ctx, ~ancestors, ~ana_pat, p, def, m);
        let (c, m) = go_rest(~ctx=b.ctx_scope, m);
        let export_uses =
          exported
          |> List.map(~f=((name, _)) =>
               CoCtx.singleton(
                 name,
                 Exp.rep_id(uexp),
                 Unknown(Internal) |> Typ.temp,
               )
             );
        let (f, m) =
          let_finish(
            ~ctx,
            ~ancestors,
            b,
            ~scope_co_ctx=CoCtx.union([c.co_ctx, ...export_uses]),
            m,
          );
        let members =
          List.filter_map(labels, ~f=((x, label)) =>
            Ctx.lookup_var(b.ctx_scope, x)
            |> Option.map(~f=(entry: Ctx.var_entry) => {
                 /* A module that is another's shows it: the types it
                    hides are the other's. */
                 let typ =
                   Option.fold(
                     entry.stands_for, ~init=entry.typ, ~f=(typ, path) =>
                     Typ.name_hidden(b.ctx_scope, ~path, typ)
                   );
                 member(
                   ~label,
                   entry,
                   export(~ctx, ~siblings, b.ctx_scope, typ),
                 );
               })
          );
        let m =
          add_item(
            ~ctx,
            ~marks=f.marks,
            ~ty=Some(f.p_ana.ty),
            ~co_ctx=f.co_ctx,
            ~scope_co_ctx=c.co_ctx,
            item,
            m,
          );
        (
          f,
          {
            ...c,
            members: members @ c.members,
            checked: checked @ c.checked,
            co_ctx: f.co_ctx,
            probe_targets:
              SubexpProbeTargets.union_all([
                f.probe_targets,
                c.probe_targets,
              ]),
          },
          m,
        );
      };
      let rec go_items =
              (
                ~ctx,
                ~siblings: ModuleHelpers.siblings,
                /* The type members so far that the signature defines
                   otherwise, as [expected_with] takes them. */
                ~redefined: list(string)=[],
                items: list(Mod.t),
                m,
              )
              : (checked_items, Map.t) =>
        switch (items) {
        | [] =>
          let (co_ctx, m) =
            switch (segment) {
            | None => (CoCtx.empty, m)
            | Some(s) =>
              let (tail, _, m) = go(~ctx, ~ana=syn, s.seg_tail, m);
              (tail.co_ctx, m);
            };
          (
            {
              items: [],
              members: [],
              checked: [],
              mismatched_types: [],
              co_ctx,
              probe_targets: SubexpProbeTargets.empty,
              scope: ctx,
            },
            m,
          );
        | [item, ...rest] =>
          let go_rest = (~redefined=redefined, ~ctx as ctx_rest, m) =>
            go_items(
              ~ctx=ctx_rest,
              ~siblings=
                ModuleHelpers.with_bound(
                  ModuleHelpers.bound_by(
                    ~label=Mod.label(item),
                    exported_by(item),
                    Ctx.added(ctx_rest, ctx),
                  ),
                  siblings,
                ),
              ~redefined,
              rest,
              m,
            );
          let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
          switch (item.term) {
          | ModLet(p, def) =>
            let (binder, def) = FunctionSugar.binding(p, def);
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~member=
                  (~label, _, ty) => Sig.item_of_member(Val(label, ty)),
                ~go_rest=go_rest(~redefined),
                item,
                binder,
                def,
                m,
              );
            let m = FunctionSugar.add_binder_infos(m, ~user_pat=p);
            (with_item(c, item, ModLet(f.p_elab, f.def_elab)), m);
          | ModRenamed(labels, p, def) =>
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~member=
                  (~label, _, ty) => Sig.item_of_member(Val(label, ty)),
                ~go_rest=go_rest(~redefined),
                item,
                p,
                def,
                m,
              );
            (
              with_item(c, item, ModRenamed(labels, f.p_elab, f.def_elab)),
              m,
            );
          | ModuleMod(mp, def) =>
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~member=
                  (~label, entry, ty) =>
                    Sig.module_item(~id=entry.id, label, ty),
                ~go_rest=go_rest(~redefined),
                item,
                MPat.to_pat(mp),
                def,
                m,
              );
            (with_item(c, item, ModLet(f.p_elab, f.def_elab)), m);
          | ModType(tpat, def) =>
            switch (TypeDecl.resolve(ctx, tpat, def)) {
            /* Bound as a `type` alias is. The member is named by its label. */
            | Some(decl) when !Ctx.is_base_typ(decl.written) =>
              let m =
                utpat_to_info_map(
                  ~at_alias_head=true,
                  ~alias_kind=decl.kind,
                  ~ctx,
                  ~ancestors,
                  tpat,
                  m,
                )
                |> snd;
              let label = TyVar.written(decl.written);
              let exported = Option.is_some(exported_by(item).type_);
              /* The last declaration of the name is the member the signature
                 sees. Inconsistent definitions are marked on the definition. */
              let expected =
                ModuleHelpers.expected_members(
                  ~ctx,
                  ~siblings,
                  ~select=
                    (m: Sig.member) =>
                      switch (m) {
                      | TypeManifest(l, _)
                      | TypeAbstract(l, _) =>
                        String.equal(l, label) ? [m] : []
                      | Val(_) => []
                      },
                  expected_with(redefined),
                );
              let hidden =
                exported
                && Option.is_some(Sig.find_hidden_type(expected, label));
              /* What the items after it know it by. */
              let known_as =
                hidden
                  ? Typ.hidden_as(Var(decl.name) |> Typ.temp, decl.typ)
                  : decl.typ;
              let (a, m) =
                alias_binding(
                  ~ctx,
                  ~ancestors,
                  {
                    ...decl,
                    typ: known_as,
                  },
                  def,
                  m,
                );
              let (mismatched, m) =
                switch (Sig.find_type_def(expected, label)) {
                | Some(expected)
                    when
                      exported
                      && !Typ.is_consistent(a.ctx_scope, decl.typ, expected) => (
                    [label],
                    add_info(
                      IdTagged.ids(def),
                      Info.InfoTyp({
                        ...a.def_info,
                        marks: [
                          ModuleTypeMemberMismatch({
                            name: label,
                            expected,
                            actual: decl.typ,
                          }),
                          ...a.def_info.marks,
                        ],
                        message: None,
                      }),
                      m,
                    ),
                  )
                | Some(_)
                | None => ([], m)
                };
              let (c, m) =
                go_rest(
                  ~redefined=mismatched @ redefined,
                  ~ctx=a.ctx_scope,
                  m,
                );
              let co_ctx = CoCtx.union([a.typ_refs, c.co_ctx]);
              let m =
                add_item(
                  ~ctx,
                  ~ty=Some(decl.typ),
                  ~co_ctx,
                  ~scope_co_ctx=c.co_ctx,
                  item,
                  m,
                );
              /* Retain a closed manifest definition for stepping. Expand
                 aliases now, while their lexical context is available: later
                 value substitution must not capture names in this type. The
                 definition of a parameterized type is a type function, so the
                 item keeps only the type's name of its head. */
              let c =
                with_item(
                  c,
                  item,
                  ModType(
                    TPat.to_written(decl.binder),
                    embedded_typ(ctx, decl.typ),
                  ),
                );
              (
                {
                  ...c,
                  members: [
                    Sig.type_item(
                      ~id=TPat.rep_id(decl.binder),
                      label,
                      export(~ctx, ~siblings, ctx, decl.typ),
                    ),
                    ...c.members,
                  ],
                  mismatched_types: mismatched @ c.mismatched_types,
                  co_ctx,
                },
                m,
              );
            | Some(_)
            | None =>
              let (co_ctx, m) =
                type_item_to_info_map(~ctx, ~ancestors, tpat, def, m);
              let (c, m) = go_rest(~ctx, m);
              let co_ctx = CoCtx.union([co_ctx, c.co_ctx]);
              let m =
                add_item(
                  ~ctx,
                  ~ty=None,
                  ~co_ctx,
                  ~scope_co_ctx=c.co_ctx,
                  item,
                  m,
                );
              (
                {
                  ...c,
                  co_ctx,
                },
                m,
              );
            }
          | ModExp(e) =>
            /* A bare expression item is its expression: they share ids, the
               expression's info is the item's, and its parent is the
               module. */
            let (e, e_elab, m) =
              go(~ctx, ~ancestors=ancestors_inclusive, ~ana=syn, e, m);
            let (c, m) = go_rest(~ctx, m);
            let co_ctx = CoCtx.union([e.co_ctx, c.co_ctx]);
            (
              with_item(
                {
                  ...c,
                  co_ctx,
                  probe_targets:
                    SubexpProbeTargets.union_all([
                      e.probe_targets,
                      c.probe_targets,
                    ]),
                },
                item,
                ModExp(e_elab),
              ),
              m,
            );
          | ModVal(x, e) =>
            let (e, e_elab, m) = go(~ctx, ~ancestors, ~ana=syn, e, m);
            let (ctx_rest, _) =
              Typ.bind_var(
                ctx,
                ~name=x,
                ~id=Mod.rep_id(item),
                ~typ=e.elab_syn_ty,
                (),
              );
            let (c, m) = go_rest(~ctx=ctx_rest, m);
            let co_ctx =
              CoCtx.union([e.co_ctx, CoCtx.mk(ctx, ctx_rest, c.co_ctx)]);
            let m =
              add_item(
                ~ctx,
                ~ty=Some(e.elab_syn_ty),
                ~co_ctx,
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            (
              with_item(
                {
                  ...c,
                  members: [
                    Sig.item_of_member(
                      Val(x, export(~ctx, ~siblings, ctx, e.elab_syn_ty)),
                    ),
                    ...c.members,
                  ],
                  co_ctx,
                  probe_targets:
                    SubexpProbeTargets.union_all([
                      e.probe_targets,
                      c.probe_targets,
                    ]),
                },
                item,
                ModVal(x, e_elab),
              ),
              m,
            );
          | Invalid(_)
          | EmptyHole =>
            let (c, m) = go_rest(~ctx, m);
            let m =
              add_item(
                ~ctx,
                ~ty=None,
                ~co_ctx=c.co_ctx,
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            (with_item(c, item, item.term), m);
          | MultiHole(tms) =>
            /* A hole item binds nothing. As an expression hole, it keeps
               only its expression children, elaborated: the others are
               written syntax, which an elaborated term does not carry. */
            let (co_ctxs, tms_elab, m) =
              multi(~ctx, ~ancestors, ~probe_ids, m, tms);
            let co_ctx = CoCtx.union(co_ctxs);
            let (c, m) = go_rest(~ctx, m);
            let m =
              add_item(
                ~ctx,
                ~ty=None,
                ~co_ctx=CoCtx.union([co_ctx, c.co_ctx]),
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            let exps =
              List.filter(
                ~f=(any: Any.t) => Option.is_some(Any.is_exp(any)),
                tms_elab,
              );
            (
              with_item(
                {
                  ...c,
                  co_ctx: CoCtx.union([co_ctx, c.co_ctx]),
                },
                item,
                Mod.hole(exps),
              ),
              m,
            );
          };
        };
      let (c, m) =
        go_items(
          ~ctx,
          ~siblings=
            Option.value_map(segment, ~default=ModuleHelpers.no_siblings, ~f=s =>
              s.seg_siblings
            ),
          items,
          m,
        );
      let have_items = ModuleHelpers.exports(c.members);
      /* One item alone keeps the path of a type hidden in the body: its
         place may be a member of another item. */
      let have_items =
        switch (segment) {
        | None =>
          ModuleHelpers.own_hidden(~inner=c.scope, ~outer=ctx, have_items)
        | Some(_) => have_items
        };
      let signature = items =>
        Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp;
      let (sig_items, marks, fits_without_marked) =
        switch (ana_items) {
        | None => (have_items, [], false)
        | Some(ana_items) =>
          /* A hole among the items may bind the missing members: assume
             them. */
          let (have_items, missing_marks) =
            switch (ModuleHelpers.missing_items(~ana_items, have_items)) {
            | [] => (have_items, [])
            | missing when ModuleHelpers.has_hole_binder(items) => (
                have_items @ missing,
                [],
              )
            | missing =>
              let ms = Sig.members(missing);
              (
                have_items,
                [
                  Mark.ModuleMissingMembers(
                    Sig.value_names(ms) @ Sig.type_names(ms),
                  ),
                ],
              );
            };
          let sealed =
            ModuleHelpers.sealed(
              ~ctx,
              ~expected=
                Typ.fill_hidden(ctx, ~from=signature(have_items), ana)
                |> Typ.as_sig(ctx)
                |> Option.value_map(~default=[], ~f=s =>
                     Sig.members(ClosedSig.items(s))
                   ),
              ~checked=c.checked,
              ~mismatched_types=c.mismatched_types,
              have_items,
            );
          let with_missing =
            ModuleHelpers.with_missing(~ctx, ~ana_items, sealed);
          (
            sealed,
            missing_marks,
            Option.is_some(
              Typ.coerce(
                ctx,
                ~seal=true,
                ~from=signature(with_missing),
                ana,
              ),
            ),
          );
        };
      /* Each member is typed outside the module (see [export]), and a
         missing one as the closed signature declares it. */
      let elab_syn_ty = signature(sig_items);
      add(
        ~elab_term=Module(c.items) |> rewrap,
        ~elab_syn_ty,
        ~marks,
        /* Its missing members, which are marked, may be all that keep it from
           fitting. */
        ~mark_mismatch=!fits_without_marked,
        ~co_ctx=c.co_ctx,
        ~probe_targets=c.probe_targets,
        m,
      );
    | ModuleExp(mp, def, body) =>
      /* Expand module M = def in body → let M = def in body. */
      let pat = MPat.to_pat(mp);
      let expanded =
        IdTagged.fast_copy(
          Exp.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let (expanded_info, expanded_elab, m) = go(~fit, ~ana, expanded, m);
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
        ~elab_term=expanded_elab,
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

  switch (LabeledTupleStaticsHelpers.lifting_entry(ctx, ana)) {
  | Some((l1, ana_ty)) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
    // So for performance reasons we'll just do it here.
    let (e, _, m) = go(~ana=syn, uexp, m);

    switch (MatchedTyp.head(ctx, e.elab_syn_ty).term) {
    | Prod([{ term: TupLabel({ term: Label(l2), _ }, _), _ }])
        when String.equal(l1, l2) =>
      default_case()
    | Unknown(_) => default_case() // TODO I don't know if this is correct
    /* Only the tuple type above has the entry, so a value of any other type,
       whatever its form, is the entry itself. */
    | _ => lift_into_singleton(l1, ana_ty, m)
    };
  | None => default_case()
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
      /* Whether ana says more than is known of the value, by what is written
         beside this pattern. Only a variable takes the value for what ana says,
         so it casts it, whatever stands around it. */
      ~cast_variables: bool=false,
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
        /* The type this pattern's rule gives it, built from its
           children's settled types (their ty). */
        ~rule_ty: Typ.t,
        ~syn_ty=rule_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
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
    let met = Typ.meet(ctx, ana, rule_ty);
    let mismatch =
      expectation_mismatch_mark(~written_size?, ~met, ana, rule_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        !List.is_empty(marks)
          ? Message.Pat(Message.Default)
          : {
            let met =
              phys_equal(syn_ty, rule_ty) ? met : Typ.meet(ctx, ana, syn_ty);
            Message.Pat(
              Typ.is_syn_switch(ana)
                ? Message.Default
                : Message.Common(syn_ana_ok_common(~met, ana, syn_ty)),
            );
          }
      );
    let cls = Cls.Pat(Pat.cls_of_term(user_term.term));
    let ty = settled_typ(~met, ana, rule_ty);
    let warning_acc =
      warnings @ (warn_unused ? Warning.pat_is_unused(co_ctx, user_term) : []);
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
        ~cast_variables=cast_variables,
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
      ~cast_variables,
      ~probe_ids,
      ~warn_unused,
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Typ.temp;

  /* A pattern where a tuple of one label is expected is lifted into it, by
     the rule for a value ([lift_into_singleton] in [uexp_to_info_map]). */
  let lift_into_singleton = (l, entry_ty, m) => {
    let original = Pat.fresh(term);
    let singleton = p =>
      Tuple([TupLabel(Label(l) |> Pat.fresh, p) |> Pat.fresh]) |> rewrap;
    let (entry, entry_elab, m) =
      go(~ana=entry_ty, ~duplicate_bindings, original, m);
    /* The cursor is on the pattern as written, whose marks are those of the
       entry. They are recorded there, below, and not also on the entry. */
    let m =
      add_info(
        IdTagged.ids(original),
        InfoPat({
          ...entry,
          marks: [],
        }),
        m,
      );
    add(
      ~user_term=singleton(original),
      ~elab_term=singleton(entry_elab),
      ~ctx=entry.ctx,
      ~rule_ty=LabeledTupleStaticsHelpers.singleton_type(l, entry.ty),
      ~syn_ty=LabeledTupleStaticsHelpers.singleton_type(l, entry.syn_ty),
      ~marks=entry.marks,
      ~message=entry.message,
      ~probe_targets=entry.probe_targets,
      ~constraint_=
        Coverage.Constraint.Tuple([
          Coverage.Constraint.Tuple([entry.constraint_]),
        ]),
      ~label_inference=
        Some(
          SingletonLabelInference({
            label: l,
            pre_labeled_info: entry,
          }),
        ),
      m,
    );
  };

  let default_case = () =>
    switch (term) {
    | MultiHole(tms) =>
      let (_, tms_elab, m) =
        multi(~ctx, ~ancestors=ancestors_inclusive, ~probe_ids, m, tms);
      /* Only the pattern children are elaborated; the others are written
         syntax, which an elaborated term does not carry. */
      let pats =
        List.filter(
          ~f=(any: Any.t) => Option.is_some(Any.is_pat(any)),
          tms_elab,
        );
      add(
        ~elab_term=Pat.hole(pats) |> rewrap,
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
        Operators.replace_literal(
          c,
          Typ.is_ana_atom(ana),
          Ctx.use_mode(ctx),
        ); // Replace literal if necessary due to `use`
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
      let analyze_at = (~cast_variables=cast_variables, mode) =>
        fold_patterns_with_modes(
          ~analyze=
            (~ctx, ~ana, ~duplicate_bindings, p, m) =>
              go(~ctx, ~ana, ~duplicate_bindings, ~cast_variables, p, m),
          ~ctx,
          ps,
          List.map(ps, ~f=_ => mode),
          m,
        );
      /* First pass: analyze each element with the initial mode, so sibling
         elements can contribute to the refined element type via meet. */
      let (_, tys_first, _, _, _, _) as first = analyze_at(mode);
      /* Second pass: re-analyze each element against the refined element
         type so that pattern-variable bindings in sibling positions (e.g.
         `x` in `[false, x]`) pick up the refined type in their context.
         See also: the `Let` case above, which performs a similar re-analysis
         after the def's type is known.
         An element is analyzed once at each type. Where the elements refine
         nothing the first pass is the answer: a second one would double the
         work at each level of a nested list. */
      let refined_mode =
        Typ.meet_all(~empty=unknown, ctx, tys_first)
        |> Option.value(~default=mode);
      let (ctx, tys, cons, m, infos, ps_elabs) =
        Typ.is_more_precise(ctx, mode, refined_mode)
          ? first : analyze_at(~cast_variables=true, refined_mode);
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
      let (hd_first, _, _) as first = go(~ctx, ~ana=inner_ty, hd, m);
      let refined_inner =
        Typ.meet(ctx, inner_ty, hd_first.ty)
        |> Option.value(~default=inner_ty);
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. As in a
         list literal, the first pass is the answer where it refines nothing. */
      let refines = !Typ.is_more_precise(ctx, inner_ty, refined_inner);
      let cast_variables = cast_variables || refines;
      let (hd, hd_elab, m) =
        refines
          ? go(~ctx, ~ana=refined_inner, ~cast_variables, hd, m) : first;
      let (tl, tl_elab, m) =
        go(
          ~ctx=hd.ctx,
          ~ana=List(refined_inner) |> Typ.fresh,
          ~cast_variables,
          tl,
          m,
        );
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
      let (ctx_bound, _) =
        Typ.bind_var(ctx, ~name, ~id=Pat.rep_id(upat), ~typ=ctx_typ, ());

      List.exists(~f=l => String.equal(name, l), duplicate_bindings)
        ? {
          add(
            ~rule_ty=unknown,
            ~marks=[Mark.DuplicateVar(name, unknown)],
            ~ctx=ctx_bound,
            ~constraint_=Coverage.Constraint.Truth,
            m,
          );
        }
        : add(
            ~elab_term=
              cast_variables && !Typ.is_unknown(ctx_typ)
                ? ascribe_pat(ctx, upat, ctx_typ) : upat,
            ~rule_ty=unknown,
            ~marks=[],
            ~ctx=ctx_bound,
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
      let (p, p_elab, m) =
        go(~ctx, ~ana=val_mode, ~duplicate_bindings, p, m);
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
        ~elab_term=TupLabel(label, p_elab) |> rewrap,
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
    | Constructor(ctr, ty) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.pat_typ(~is_ap_head, ctx, ctr, ana, ty);
      let elab_ty =
        switch (
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, ctr),
          ConstructorStaticsHelpers.lookup_ctr_for_ana(ctx, ctr, ana),
        ) {
        | (Some(ana_ty), _) =>
          Some(embedded_typ(ctx, ana_ty) |> Typ.all_ids_temp)
        | (_, Some(_)) =>
          Some(embedded_typ(ctx, syn_ctr) |> Typ.all_ids_temp)
        /* With neither an expected type nor a constructor in scope, there is no
           type to record. */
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
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor);
          add_info(IdTagged.ids(fn), InfoPat(info), m);
        };
      };
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn'.ty);
      let (_, syn_out) = MatchedTyp.arrow_tolerant(ctx, fn'.syn_ty);
      /* Where ana does not say what the constructor holds, the value matched
         need not hold what is said of it here. */
      let cast_variables =
        cast_variables
        || Option.bind(
             ctr,
             ~f=ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana),
           )
        |> Option.is_none;
      let (arg, arg_elab, m) = go(~ctx, ~ana=ty_in, ~cast_variables, arg, m);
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
      let (ann_info, ann_ty, m) =
        utyp_to_ty_and_info_map(~ctx, ~ancestors=ancestors_inclusive, ann, m);
      let (p, p_elab, m) =
        go(
          ~ctx,
          ~under_ascription=true,
          /* The value is cast here. */
          ~cast_variables=false,
          ~ana=ann_ty,
          p,
          m,
        );
      /* As for an ascribed expression: the mark goes on the part of the
         written type that does not fit what is expected. */
      let misfit = !Typ.is_consistent(ctx, ana, ann_ty);
      let (marked_in_type, m) =
        misfit
          ? mark_misfit_ascription(ctx, ~ann=ann_info.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(p_elab, embedded_typ(ctx, ann_ty)) |> rewrap,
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
    switch (LabeledTupleStaticsHelpers.lifting_entry(ctx, ana)) {
    | Some((l1, entry_ty)) =>
      // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
      // So for performance reasons we'll just do it here.
      let (e, _, m) = go(~ana=syn, ~ctx, upat, m);

      switch (MatchedTyp.head(ctx, e.ty).term) {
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
          lift_into_singleton(l1, entry_ty, m)
        | _ =>
          /* Pattern name doesn't match label - use full tuple type */
          default_case()
        }
      /* As for a value: what has any other type is the entry itself. */
      | _ => lift_into_singleton(l1, entry_ty, m)
      };
    | None => default_case()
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
   statics checks against (TypeDecl.read): well kinded, its signatures closed
   (Info.typ's [ty]), without the rest of normalization, and each name ctx
   does not bind unknown, so a binding in scope where the type is used cannot
   capture it. The type that elaboration puts in the term is this one too
   (embedded_typ). */
and utyp_to_ty_and_info_map =
    (~ctx, ~ancestors, utyp: Typ.t, m: Map.t): (Info.typ, Typ.t, Map.t) => {
  let (info, m) = utyp_to_info_map(~ctx, ~ancestors, utyp, m);
  /* A fold is how the editor shows the written type, so the type checked
     against, and shown in messages, is the one it hides (#2177) */
  let ty =
    info.ty
    |> Typ.forget_projectors
    |> Kinding.erase_kind_errors(ctx)
    |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and each of its binders is
   already named apart from ctx (Typ.bind_apart). */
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
    | ModuleMemberExpected(_)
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
  /* Only a well-kinded type is reduced (Kinding.erase_kind_errors). */
  let judged = Kinding.erase_kind_errors(ctx);
  /* What a part of the type as written is, for a message about it. */
  let shape = ty => MatchedTyp.head(ctx, judged(ty));
  let path_sig = ty => Typ.path_sig(ctx, judged(ty));
  let path_signature = ty => Typ.path_signature(ctx, judged(ty));
  let ids = IdTagged.ids(utyp);
  let (term, rewrap) = Typ.unwrap(utyp);
  let names_type = name =>
    switch (Ctx.newest_tvar_or_var(ctx, name)) {
    | Some(`TVar(_)) => true
    | Some(`Var(_))
    | None => false
    };
  /* The left of a projection is a module path: one to a module statics
     knows, or one whose root names no type, so is a module or should be. */
  let rec root_names_no_type = (t: Typ.t) =>
    switch (Typ.path_root(t)) {
    | Some({ name, _ }) => !names_type(name)
    | None =>
      switch (Typ.strip_wrappers(t).term) {
      | ProdProjection(t, _) => root_names_no_type(t)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | ExplicitNonlabel
      | Label(_)
      | TupLabel(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProofOf(_)
      | ProdExtension(_)
      | Sig(_)
      | TypeMember(_) => false
      }
    };
  let module_path = (t: Typ.t) =>
    Option.is_some(path_sig(t)) || root_names_no_type(t);
  /* On the closed type the node denotes, so that a signature literal in a
     path is read closed. */
  let status_for_node =
      (
        ~expects=expects,
        ~typ_kind: TypKind.t,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ty: Typ.t,
      )
      : (list(Mark.t), option(Message.ok_typ)) => {
    let ok = (o: Message.ok_typ): (list(Mark.t), option(Message.ok_typ)) => {
      ([], Some(o));
    };
    let err = (m: Mark.t): (list(Mark.t), option(Message.ok_typ)) => {
      ([m], None);
    };
    /* [o], unless the type has a kind that is not expected here. */
    let ok_of_kind = o =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] => ok(o)
      | [mark, ..._] => err(mark)
      };
    switch (expects, ty.term) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (LabelExpected(_), Unknown(Hole(EmptyHole))) =>
      ok(Message.EmptyLabel)
    | (
        LabelProjectionExpected(_) | ModuleMemberExpected(_),
        Unknown(Hole(EmptyHole)),
      ) =>
      ok(Message.EmptyLabel)
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdProjection(pty, l),
      ) =>
      let whole_path =
        switch (expects) {
        | ProductExpected => path_signature(ty)
        | TypeExpected
        | AnyKindExpected
        | LabelExpected(_)
        | LabelProjectionExpected(_)
        | ModuleMemberExpected(_)
        | ConstructorExpected(_)
        | VariantExpected(_) => None
        };
      /* The projected type, or [missing] when the label names nothing. */
      let projected = (found: option(Typ.t), missing) =>
        switch (found) {
        | Some(ty') =>
          ok_of_kind(
            Message.WHNormalizedTo({
              unnormalized: ty,
              whnormalized: ty',
            }),
          )
        | None => ok(Message.TypeUnderdetermined(missing))
        };
      switch (whole_path, path_sig(pty), l.term) {
      | (Some(signature), _, _) =>
        /* A module path (`M.P`) used as the left of a further projection. */
        ok(
          Message.ModulePath({
            path: ty,
            signature,
          }),
        )
      | (None, Some(items), Label(l)) =>
        /* `M.T`: a type member of a module path or signature alias; in
           the middle of a path (`M.P.T`), a sub-module, which `M.P` is
           not when it names a type member. */
        let items = ClosedSig.items(items);
        let (member: TypExpectation.module_member, members) =
          switch (expects) {
          | ProductExpected => (
              SubModule,
              Typ.sig_module_member_names(ctx, items),
            )
          | TypeExpected
          | AnyKindExpected
          | LabelExpected(_)
          | LabelProjectionExpected(_)
          | ModuleMemberExpected(_)
          | ConstructorExpected(_)
          | VariantExpected(_) => (
              TypeMember,
              Sig.type_names(Sig.members(items)),
            )
          };
        if (Option.is_some(Typ.hidden_path(ctx, ty))) {
          ok_of_kind(Message.PathAbstract(ty));
        } else if (Option.is_some(
                     Sig.find_hidden_type(Sig.members(items), l),
                   )) {
          ok(
            Message.TypeUnderdetermined(
              Message.AbstractMemberOfSignature(l),
            ),
          );
        } else {
          projected(
            Sig.find_type_def(Sig.members(items), l),
            Message.ModuleMemberMissing(
              member,
              {
                name: l,
                members,
              },
            ),
          );
        };
      | (None, Some(_), _) =>
        ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
      | (None, None, _) =>
        switch (Typ.path_prod(ctx, judged(pty)), l.term) {
        | (Some(tys), Label(l)) =>
          projected(
            Typ.project_type(tys, l),
            Message.ProdProjectionMissingLabel(
              l,
              List.filter_map(
                ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
                tys,
              ),
            ),
          )
        | (Some(_), _) =>
          ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
        | (None, _) =>
          /* The left names neither a module nor a tuple type: its own node
             says why, or its type is unknown. */
          ok(
            Message.TypeUnderdetermined(
              Message.ProdProjectionUnknownLeft(pty),
            ),
          )
        }
      };
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdExtension(t1, t2),
      ) =>
      switch (shape(t1).term, shape(t2).term) {
      | (Prod(t1s), Prod(t2s)) =>
        ok(
          Message.WHNormalizedTo({
            unnormalized: ty,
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
      /* A root names the newest binding of its name, type or value, as
         Typ.path_root reads it: a value bound after a type alias of the
         same name is the root even when the alias could be projected. */
      let root =
        Typ.path_root(ty)
        |> Option.map(~f=({ name, _ }: Typ.path_root) =>
             (name, Ctx.newest_tvar_or_var(ctx, name))
           );
      switch (path_signature(ty), root) {
      | (Some(signature), Some((name, Some(`TVar(_))))) =>
        /* A signature alias used as the left of a type projection. */
        ok(Message.TypeAlias(name, signature))
      | (Some(signature), _) =>
        /* A module used as the left of a type projection. */
        ok(
          Message.ModulePath({
            path: ty,
            signature,
          }),
        )
      | (None, Some((name, Some(`Var({ typ, _ }))))) =>
        /* A value variable: a module root only if its type is a
           signature, or unknown (it may be a module). */
        switch (Typ.weak_head_normalize(ctx, typ).term) {
        | Unknown(_) =>
          ok(
            Message.ModulePath({
              path: ty,
              signature: typ,
            }),
          )
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | ExplicitNonlabel
        | Label(_)
        | TupLabel(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | TypeMember(_)
        | Sig(_) =>
          err(
            TypWantModule({
              name: TyVar.written(name),
              typ,
            }),
          )
        }
      | (None, Some((name, None))) =>
        err(TypFreePathRoot(TyVar.written(name)))
      | (None, Some((_, Some(`TVar(_)))) | None) =>
        switch (shape(ty), root) {
        | ({ term: Prod(_), _ } as ty_prod, Some((name, _))) =>
          ok(Message.TypeAlias(name, ty_prod))
        | ({ term: Prod(_), _ } as ty_prod, None) =>
          ok(Message.Type(ty_prod))
        | (ty_n, _) => err(TypWantProduct(ty_n))
        }
      };
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(ty))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (VariantExpected(Unique, sum_ty), Var(name))
    | (ConstructorExpected(Unique, sum_ty), Var(name)) =>
      ok(Message.Variant(TyVar.written(name), sum_ty))
    | (VariantExpected(Duplicate, _), Var(name))
    | (ConstructorExpected(Duplicate, _), Var(name)) =>
      err(TypDuplicateConstructor(TyVar.written(name)))
    | (TypeExpected | AnyKindExpected, Var(name)) =>
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false => err(TypFreeTypeVariable(TyVar.written(name)))
        | true => ok_of_kind(Message.Type(Var(name) |> Typ.temp))
        }
      | true =>
        ok_of_kind(
          Message.TypeAlias(name, Typ.weak_head_normalize(ctx, ty)),
        )
      }
    | (TypeExpected | AnyKindExpected, Label(_))
    | (LabelExpected(Unique, _), Label(_)) => ok(Message.Type(ty))
    | (LabelExpected(Duplicate, dupes), Label(name)) =>
      List.exists(~f=l => String.equal(name, l), dupes)
        ? err(DuplicateLabel(name, ty)) : err(TypWantLabel)
    | (LabelProjectionExpected(Some(labels)), Label(name)) =>
      List.mem(labels, name, ~equal=String.equal)
        ? ok(Message.Type(ty)) : err(InvalidLabel(name, labels))
    | (LabelProjectionExpected(None), Label(_)) =>
      ok(Message.Type(Unknown(Internal) |> Typ.temp))
    | (ModuleMemberExpected(_, { unnameable, _ }), Label(name))
        when List.exists(~f=String.equal(name), unnameable) =>
      err(TypAbstractMemberOfSignature(name))
    | (ModuleMemberExpected(member, { listed, hole, _ }), Label(name)) =>
      hole || List.exists(~f=String.equal(name), listed)
        ? ok(Message.Type(ty))
        : err(
            ModuleTypeMemberNotFound(
              member,
              {
                name,
                members: listed,
              },
            ),
          )
    | (ConstructorExpected(_), Label(_))
    | (VariantExpected(_), Label(_)) => err(TypWantConstructorFoundType(ty))
    | (LabelExpected(_), _)
    | (LabelProjectionExpected(_), _)
    | (ModuleMemberExpected(_), _) => err(TypWantLabel)
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) => err(TypWantConstructorFoundType(ty))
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
        ok(Message.Type(ty))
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
          | Arrow(_) => ok(Message.TypeFunction(ty, applied))
          | Type
          | Unknown => ok(Message.Type(ty))
          };
        };
      };
    /* Where a type is expected, a form with no rule of its own above is judged
       by its kind alone. */
    | (TypeExpected | AnyKindExpected, _) =>
      ok_of_kind(
        switch (typ_kind) {
        | Arrow(_) => Message.TypeFunction(ty, typ_kind)
        | Type
        | Unknown => Message.Type(ty)
        },
      )
    };
  };
  /* [ty] is [utyp] closed, built from the children's closed types. */
  let add_with_status =
      (
        ~expects=expects,
        ~utyp=utyp,
        ~ty: Typ.t,
        ~typ_kind: TypKind.t,
        ~marks: list(Mark.t),
        ~message: option(Message.t),
        ~warnings=[],
        m,
      ) => {
    let cls: Cls.t =
      switch (expects, Typ.cls_of_term(utyp.term), ty.term) {
      | (
          TypExpectation.VariantExpected(_) |
          TypExpectation.ConstructorExpected(_),
          Var,
          _,
        ) =>
        Cls.Typ(Constructor)
      /* A path's root that names no type: a module, or a value or name
         that should be one. */
      | (ProductExpected, Var, Var(name)) when !names_type(name) =>
        Cls.Typ(ModuleRef)
      | (ModuleMemberExpected(_), Label, _) => Cls.Typ(ModuleMember)
      | (_, ProdProjection, ProdProjection(pty, _)) when module_path(pty) =>
        Cls.Typ(ModuleProjection)
      | (_, cls, _) => Cls.Typ(cls)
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
      ty,
    };
    (info, add_info(ids, InfoTyp(info), m));
  };
  let add =
      (
        ~expects=expects,
        ~ty: Typ.t,
        ~typ_kind=TypKind.Type,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ~warnings=[],
        m,
      ) => {
    let (marks, ok_msg) =
      status_for_node(~expects, ~typ_kind, ~ap_kinds?, ty);
    add_with_status(
      ~expects,
      ~ty,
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
  /* The info of a binder shows it as written. */
  let binder_info = (~alias_kind=?, tp, m) =>
    utpat_to_info_map(
      ~alias_kind?,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      TPat.to_written(tp),
      m,
    )
    |> snd;
  /* A node that wraps [t], as [wrap] does its type, and is otherwise it. */
  let wrapping = (t: Typ.t, wrap: Typ.t => Typ.term, m) =>
    switch (expects) {
    | TypeExpected
    | AnyKindExpected =>
      let (inner, m) = go(~expects, t, m);
      add_with_status(
        ~ty=wrap(inner.ty) |> rewrap,
        ~typ_kind=inner.typ_kind,
        ~marks=inner.marks,
        ~message=inner.message,
        m,
      );
    | ProductExpected =>
      /* What is wrong with the left of a path is said once, on what is
         wrapped. */
      let (inner, m) = go(~expects, t, m);
      let ty = wrap(inner.ty) |> rewrap;
      add_with_status(
        ~ty,
        ~typ_kind=inner.typ_kind,
        ~marks=[],
        ~message=
          switch (inner.marks) {
          | [] => inner.message
          | [_, ..._] => Some(Message.TypOk(Message.Type(ty)))
          },
        m,
      );
    | VariantExpected(_)
    | ConstructorExpected(_)
    | LabelExpected(_)
    | LabelProjectionExpected(_)
    | ModuleMemberExpected(_) =>
      /* Parenthesized or projected forms are not valid constructor
         variants or labels; analyze the inner type as a normal type
         and let `status_for_node` report `TypWantConstructorFoundType`
         or `TypWantLabel` on the wrapper. */
      let (inner, m) = go(t, m);
      add(~ty=wrap(inner.ty) |> rewrap, ~typ_kind=inner.typ_kind, m);
    };
  switch (term) {
  | Unknown(Hole(MultiHole(tms))) =>
    let (_, _, m) = multi(~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(~ty=utyp, ~typ_kind=TypKind.Unknown, m);
  | Unknown(_) => add(~ty=utyp, ~typ_kind=TypKind.Unknown, m)
  | DrvQuoteTy(_)
  | Atom(_)
  | Label(_) => add(~ty=utyp, m)
  /* Names are resolved in this function's status rules */
  | Var(_)
  | TypeMember(_) =>
    add(~ty=utyp, ~typ_kind=Kinding.kind_of_typ(ctx, utyp), m)
  | List(t) =>
    let (t, m) = go(t, m);
    add(~ty=List(t.ty) |> rewrap, m);
  | Parens(t) => wrapping(t, t => Parens(t), m)
  | Projector(d, t) => wrapping(t, t => Projector(d, t), m)
  | Arrow(t1, t2) =>
    let (t1, m) = go(t1, m);
    let (t2, m) = go(t2, m);
    add(~ty=Arrow(t1.ty, t2.ty) |> rewrap, m);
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
    add(
      ~ty=TypParamAp(fn_info.ty, arg_info.ty) |> rewrap,
      ~typ_kind,
      ~ap_kinds=(fn_kind, slot_kinds),
      m,
    );
  | TypTuple(ts) =>
    /* `TypTuple` is the multi-arg bundle in a `TypParamAp`; the
       node itself is checked at its parent's site. Recurse so each
       element gets its own kind info; as a type application's
       argument, each element is a slot `_` may defer. */
    let (ts, m) = map_m(go(~deferrable), ts, m);
    add(~ty=TypTuple(List.map(~f=(t: Info.typ) => t.ty, ts)) |> rewrap, m);
  | Prod(ts) =>
    let duplicate_labels =
      LabeledTuple.get_duplicate_labels(Typ.match_tup_label, ts);
    let expects_of = (t: Typ.t): TypExpectation.t =>
      switch (t.term) {
      | Label(_)
      | TupLabel(_, _) when !List.is_empty(duplicate_labels) =>
        LabelExpected(Duplicate, duplicate_labels)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | ExplicitNonlabel
      | Label(_)
      | TupLabel(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProofOf(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | TypeMember(_)
      | Sig(_) => TypeExpected
      };
    let (ts, m) =
      map_m((t: Typ.t) => go(~expects=expects_of(t), t), ts, m);
    add(~ty=Prod(List.map(~f=(t: Info.typ) => t.ty, ts)) |> rewrap, m);
  | ProdProjection(t, label) =>
    let (t, m) = go(~expects=ProductExpected, t, m);
    let member: TypExpectation.module_member =
      switch (expects) {
      | ProductExpected => SubModule
      | TypeExpected
      | AnyKindExpected
      | LabelExpected(_)
      | LabelProjectionExpected(_)
      | ModuleMemberExpected(_)
      | ConstructorExpected(_)
      | VariantExpected(_) => TypeMember
      };
    let label_expects: TypExpectation.t =
      switch (path_sig(t.ty)) {
      | Some(items) =>
        let items = ClosedSig.items(items);
        /* In the middle of a path (`M.P.T`) the label names a sub-module;
           at the end it names a type member. */
        ModuleMemberExpected(
          member,
          {
            listed:
              switch (member) {
              | SubModule => Typ.sig_module_member_names(ctx, items)
              | TypeMember => Sig.type_names(Sig.members(items))
              },
            hole: Sig.has_hole_item(items),
            unnameable:
              switch (member) {
              /* A signature hides types, not modules: one can have a module
                 of a hidden type's name. */
              | SubModule => []
              | TypeMember when Typ.is_module_path(ctx, t.ty) => []
              | TypeMember =>
                List.filter_map(Sig.members(items), ~f=(m: Sig.member) =>
                  switch (m) {
                  | TypeAbstract(x, _) => Some(x)
                  | TypeManifest(_)
                  | Val(_) => None
                  }
                )
              },
          },
        );
      | None when root_names_no_type(t.ty) =>
        /* A module statics does not know: any member may be named, and
           the root says what is wrong with it, if anything. */
        ModuleMemberExpected(
          member,
          {
            listed: [],
            hole: true,
            unnameable: [],
          },
        )
      | None =>
        LabelProjectionExpected(
          Typ.path_prod(ctx, judged(t.ty))
          |> Option.map(
               ~f=
                 List.filter_map(~f=t =>
                   Typ.match_tup_label(t) |> Option.map(~f=fst)
                 ),
             ),
        )
      };
    let (label, m) = go(~expects=label_expects, label, m);
    let ty = ProdProjection(t.ty, label.ty) |> rewrap;
    add(~ty, ~typ_kind=Kinding.kind_of_typ(ctx, ty), m);
  | ProdExtension(t1, t2) =>
    let (t1, m) = go(~expects=ProductExpected, t1, m);
    let (t2, m) = go(~expects=ProductExpected, t2, m);
    add(~ty=ProdExtension(t1.ty, t2.ty) |> rewrap, m);
  | ExplicitNonlabel =>
    let ancestors = List.tl_exn(ancestors_inclusive); // Recover original ancestors
    /* In an argument slot, `_` defers the slot (`Result(String, _)`):
       it stands for the type argument supplied later, of kind `Type`.
       Anywhere else it is not a type. */
    let (cls: Typ.cls, marks, message) =
      deferrable
        ? (Deferral, [], Some(Message.TypOk(Message.Kind(TypKind.Type))))
        : (ExplicitNonlabel, [Mark.BadToken("_")], None);
    let info: Info.typ = {
      cls: Typ(cls),
      ctx,
      ancestors,
      marks,
      message,
      expects,
      typ_kind: TypKind.Type,
      user_term: utyp,
      ty: utyp,
      warnings: [],
    };
    (info, add_info(ids, InfoTyp(info), m));
  | TupLabel({ term: ExplicitNonlabel, _ } as label, t) =>
    let (t_info, m) = go(t, m);
    let label_info: Info.typ = {
      cls: Typ(ExplicitNonlabel),
      ctx,
      ancestors: ancestors_inclusive,
      marks: [],
      message: Some(Message.TypOk(Message.EmptyLabel)),
      expects,
      typ_kind: TypKind.Type,
      user_term: label,
      ty: label,
      warnings: [],
    };
    let m = add_info(label.annotation.ids, InfoTyp(label_info), m);
    add_with_status(
      ~expects=TypeExpected,
      ~utyp=t,
      ~ty=t_info.ty,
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
    let (label, m) = go(~expects=expects_label, label, m);
    let (t, m) = go(t, m);
    add(~expects=TypeExpected, ~ty=TupLabel(label.ty, t.ty) |> rewrap, m);
  | Sum(variants) =>
    let (m, _, closed) =
      List.fold_left(
        ~f=
          variant_to_info_map(
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~ty_sum=utyp,
          ),
        ~init=(m, [], []),
        variants,
      );
    add(~ty=Sum(List.rev(closed)) |> rewrap, m);
  | Poly(utpat, tbody) =>
    /* `utpat` may be a single binder (`Var`) or `TPat.Tuple([…])`
       representing `poly a, b, … -> body`. */
    let m = binder_info(utpat, m);
    let (body, m) = go(~ctx=Typ.bind_apart(ctx, utpat), tbody, m);
    add(~ty=Poly(utpat, body.ty) |> rewrap, m);
  | TypAbs(utpat, tbody) =>
    let m = binder_info(utpat, m);
    /* The body may itself be a `TypAbs` (curried alias) or a
       partial `TypParamAp` whose result is an arrow kind; the
       outer `TypAbs` already accounts for that extra arrow in
       its own kind, so don't re-flag it here. */
    let (body, m) =
      go(
        ~ctx=Typ.bind_apart(ctx, utpat),
        ~expects=AnyKindExpected,
        tbody,
        m,
      );
    let params = List.map(TPat.binders_of(utpat), ~f=_ => TypKind.Type);
    add(
      ~ty=TypAbs(utpat, body.ty) |> rewrap,
      ~typ_kind=TypKind.arrows(params, body.typ_kind),
      m,
    );
  | ProofOf(e) =>
    let (_, _, m) =
      uexp_to_info_map(
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana=Atom(Bool) |> Typ.temp,
        e,
        m,
      );
    add(~ty=utyp, m);
  | Rec(utpat, tbody) =>
    /* The body is read with the binder standing for the whole type, closed, so
       whatever it expands to is closed. */
    let ty = TypeDecl.close(ctx, utyp);
    /* The kind of the body, whatever is expected here: the `rec` is marked
       if it is not the kind it should have, and its body is not again. */
    let typ_kind = Kinding.kind_of_typ(ctx, ty);
    let body_ctx =
      switch (TPat.tyvar_of_utpat(utpat)) {
      | Some(name) =>
        Typ.bind_named(
          ctx,
          ~name,
          ~typ_kind,
          TPat.unwrap_parens(utpat),
          Singleton(ty),
        )
      | None => ctx
      };
    let m = binder_info(~alias_kind=typ_kind, utpat, m);
    let (_, m) = go(~ctx=body_ctx, ~expects=AnyKindExpected, tbody, m);
    add(~ty, ~typ_kind, ~warnings=Warning.rec_type(ctx, utpat, ty), m);
  | Sig(s) =>
    /* Written items scope sequentially, each read where the earlier ones
       are bound; a closed item refers to an earlier one by where it is. An
       item that binds nothing is marked where it is written. */
    let marks = (closed: TypeDecl.sig_item_closed): list(Mark.t) =>
      switch (closed) {
      | Item(_) => []
      | Duplicate(member) => [SigDuplicateMember(member)]
      | NotAName => [SigLetNotAName]
      };
    let (scoped, ty) =
      switch (s) {
      | Open(items) =>
        let scopes = TypeDecl.sig_item_scopes(ctx, items);
        (
          List.map(
            ~f=
              (scope: TypeDecl.sig_item_scope) =>
                (
                  scope.ctx,
                  scope.written,
                  marks(scope.closed),
                  scope.member,
                ),
            scopes,
          ),
          Sig(Closed(TypeDecl.closed_of_scopes(scopes))) |> rewrap,
        );
      | Closed(items) => (
          List.map(
            ~f=item => (ctx, item, [], Sig.member_of_item(item)),
            ClosedSig.items(items),
          ),
          utyp,
        )
      };
    let m =
      List.fold_left(
        ~f=
          (m, (ctx, item, marks, member)) => {
            let (_, _, m) =
              sig_to_info_map(
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~marks,
                ~member,
                item,
                m,
              );
            m;
          },
        ~init=m,
        scoped,
      );
    add(~ty, m);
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
     `alias_kind`: the alias's kind, as computed by `TyAlias`, or that of a
     `rec`, whose variable names it as an alias does.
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
    /* What this pattern binds, whatever the name means outside: the alias
       being defined, or a type parameter. */
    | Var(name) =>
      let name = TyVar.written(name);
      (
        [],
        Some(
          at_alias_head
            ? Message.TypeAlias({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
              })
            : Message.TypeParameter({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
              }),
        ),
      );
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
      | None =>
        switch (TPat.unwrap_parens(head).term) {
        /* marked itself */
        | Invalid(_)
        | MultiHole(_) => ([], Some(Message.Default))
        | Var(_)
        | Param(_)
        | Tuple(_)
        | Parens(_)
        | EmptyHole => ([TPatNotAVar(Other)], None)
        }
      }
    | Tuple(_) => ([], Some(Message.Default))
    | Invalid(_)
    | MultiHole(_) when !at_alias_head => (
        [TPatNotAVar(NotAParameter)],
        None,
      )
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
    /* The head is a sibling AST node with its own tile id, and names the
       alias, so it is an alias head too, of the alias's kind. Not a head that
       has parameters itself: `type T(a)(b) = …` binds only `b`, so the inner
       list is marked. Only `abs` writes a curried type function. */
    let head_is_name =
      switch (TPat.unwrap_parens(head).term) {
      | Param(_) => false
      | Var(_)
      | Tuple(_)
      | Parens(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => true
      };
    let head_kind =
      switch (alias_kind) {
      | Some(kind) => kind
      | None => TypKind.of_param_count(List.length(params))
      };
    let m =
      utpat_to_info_map(
        ~at_alias_head=at_alias_head && head_is_name,
        ~alias_kind=head_kind,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        head,
        m,
      )
      |> snd;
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
                  in_term: name,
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
                  in_term: name,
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
      (m, ctrs, closed),
      uty: ConstructorMap.variant(Typ.t),
    ) => {
  open TypExpectation;
  let go = expects => resolved_utyp_to_info_map(~ctx, ~ancestors, ~expects);
  switch (uty) {
  | BadEntry(uty) =>
    let (info, m) = go(VariantExpected(Unique, ty_sum), uty, m);
    (m, ctrs, [ConstructorMap.BadEntry(info.ty), ...closed]);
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
    let (param, m) =
      switch (param) {
      | Some(param_ty) =>
        let (info, m) = go(TypeExpected, param_ty, m);
        (Some(info.ty), m);
      | None => (None, m)
      };
    (
      m,
      [ctr, ...ctrs],
      [ConstructorMap.Variant(ctr, ann, param), ...closed],
    );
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
        marks: [],
        ty: None,
        co_ctx: CoCtx.empty,
        scope_co_ctx: CoCtx.empty,
      }),
      m,
    );
  switch (m_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Mod(m_term), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) = multi(~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Mod(m_term), add_mod_info(m));
  | ModLet(p, e)
  | ModRenamed(_, p, e) =>
    let (co_ctx_e, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    let (co_ctx_p, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Pat(p), m);
    (CoCtx.union([co_ctx_e, co_ctx_p]), Mod(m_term), add_mod_info(m));
  | ModType(tp, t) =>
    let (co_ctx, m) = type_item_to_info_map(~ctx, ~ancestors, tp, t, m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  | ModExp(e) =>
    /* Its expression's info is the item's: they share ids. */
    let (co_ctx, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), m);
  | ModuleMod(mp, e) =>
    let (co_ctx_mp, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, MPat(mp), m);
    let (co_ctx_e, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (CoCtx.union([co_ctx_mp, co_ctx_e]), Mod(m_term), add_mod_info(m));
  | ModVal(_, e) =>
    let (co_ctx, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  };
}
/* The item `type tp = t` of a signature, or of a module that is not properly
   positioned. [tp] is the head of a type alias, whose parameters [t] may
   mention, and [t] may be a type function. The alias is in scope where ctx
   binds it, which it does for a signature's item (TypeDecl.sig_item_scopes). */
and type_item_to_info_map =
    (~ctx, ~ancestors, tp: TPat.t, t: Typ.t, m: Map.t): (CoCtx.t, Map.t) => {
  let params =
    TPat.alias_head(tp)
    |> Option.value_map(~default=[], ~f=((_, _, params)) => params);
  let ctx_def =
    List.fold_left(params, ~init=ctx, ~f=(ctx, param) =>
      Typ.bind_tpat_abstract(~skip_base=true, ctx, param) |> fst
    );
  let (def, m) =
    utyp_to_info_map(
      ~ctx=ctx_def,
      ~ancestors,
      ~expects=TypExpectation.AnyKindExpected,
      t,
      m,
    );
  let (_, m) =
    utpat_to_info_map(
      ~at_alias_head=true,
      ~alias_kind=
        TypKind.arrows(List.map(params, ~f=_ => TypKind.Type), def.typ_kind),
      ~ctx,
      ~ancestors,
      TPat.to_written(tp),
      m,
    );
  let co_ctx =
    CoCtx.union([
      ModuleHelpers.tpat_refs(ctx, m, tp),
      ModuleHelpers.typ_refs(ctx, m, t),
    ]);
  (co_ctx, m);
}
and sig_to_info_map =
    (
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks: list(Mark.t)=[],
      ~member: option(Sig.member)=None,
      s_term: Sig.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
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
        marks,
        member,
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
    (ModuleHelpers.pat_refs(ctx, m, p), Sig(s_term), add_sig_info(m));
  | SigType(tp, t) =>
    let (co_ctx, m) = type_item_to_info_map(~ctx, ~ancestors, tp, t, m);
    (co_ctx, Sig(s_term), add_sig_info(m));
  | SigTypeAbstract(tp) =>
    let params =
      TPat.alias_head(tp)
      |> Option.value_map(~default=[], ~f=((_, _, params)) => params);
    let (_, m) =
      utpat_to_info_map(
        ~at_alias_head=true,
        ~alias_kind=Sig.hidden_kind(params),
        ~ctx,
        ~ancestors,
        TPat.to_written(tp),
        m,
      );
    (ModuleHelpers.tpat_refs(ctx, m, tp), Sig(s_term), add_sig_info(m));
  | SigModule(mp) =>
    let (co_ctx, _, m) = any_to_info_map(~ctx, ~ancestors, MPat(mp), m);
    (co_ctx, Sig(s_term), add_sig_info(m));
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
  let marks: list(Mark.t) =
    switch (mp_term.term) {
    | Invalid(token) => [BadToken(token)]
    | MultiHole(_) => [IsMulti]
    | EmptyHole
    | Var(_)
    | Asc(_) => []
    };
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
        marks,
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
    let (co_ctx_inner, _, m) =
      any_to_info_map(~ctx, ~ancestors, ~probe_ids, MPat(inner), m);
    let (co_ctx_typ, _, m) = any_to_info_map(~ctx, ~ancestors, Typ(typ), m);
    (
      CoCtx.union([co_ctx_inner, co_ctx_typ]),
      MPat(mp_term),
      add_mpat_info(m),
    );
  };
};

let mk_impl = (~segment=None, (ana, ctx, e, probe_ids)) => {
  let (_, elab, m) =
    uexp_to_info_map(
      ~ana,
      ~ctx,
      ~ancestors=[],
      ~probe_ids,
      ~segment,
      e,
      Id.Map.empty,
    );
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

/* A memoized analysis, with what it read of its ctx: a hit inside another
   recording depends on that too. */
type result = {
  map: Map.t,
  elab: Exp.t,
  reads: Ctx.reads,
};
let mk_result = ((_, ctx, _, _) as key): result => {
  let ((map, elab), reads) = Ctx.recording(ctx, () => mk_impl(key));
  {
    map,
    elab,
    reads,
  };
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
  | NoSignedZero(result)
  | SignedZero(ref((FloatLitBits.t, result)));

/* The bits of a memo key. Reading its whole ctx for them is no read of the
   result's, which brings its own. */
let key_bits = (~ana, ~ctx, e) =>
  Ctx.untraced(() => FloatLitBits.of_key(~ana, ~ctx, e));

let bits_equal = (a: FloatLitBits.t, b: FloatLitBits.t) =>
  List.equal(Int64.equal, a.bits, b.bits)
  && List.equal(Int.equal, a.envs, b.envs);

/* Set by `by_key` on a miss, only when the key holds a zero literal, so `mk`
   knows its cell is fresh (comparing it with the bits it was just computed
   under would be vacuous). Set after `mk_impl` returns (which may
   re-enter `mk`), and reset to `false` by `mk` before `by_key` and when it
   consumes the flag. */
let missed = ref(false);

let by_key =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=1000,
    ((ana, ctx, e, _) as key) => {
      let bits = key_bits(~ana, ~ctx, e);
      let result = Ctx.untraced(() => mk_result(key));
      FloatLitBits.has_signed_zero(bits)
        ? {
          missed := true;
          SignedZero(ref((bits, result)));
        }
        : NoSignedZero(result);
    },
  );

/* [mk_impl], cached by [by_key] */
let mk_memo = ((ana, ctx, exp, _) as key) => {
  let result =
    switch (
      {
        missed := false;
        by_key(key);
      }
    ) {
    | NoSignedZero(result) => result
    | SignedZero(cell) =>
      let (cached_bits, result) = cell^;
      missed^
        /* Just computed under this key's own bits. */
        ? {
          missed := false;
          result;
        }
        : {
          let bits = key_bits(~ana, ~ctx, exp);
          if (bits_equal(bits, cached_bits)) {
            result;
          } else {
            let result = Ctx.untraced(() => mk_result(key));
            cell := (bits, result);
            result;
          };
        };
    };
  /* computed now or before, the result's reads are asked here */
  Ctx.replay(ctx, result.reads);
  (result.map, result.elab);
};

/* [f], or nothing with statics off */
let statics_gated =
    (
      f,
      ~ana=Typ.temp(Unknown(SynSwitch)),
      ~probe_ids=Id.Map.empty,
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? f((ana, ctx, exp, probe_ids)) : (Id.Map.empty, Exp.fresh(Tuple([])));

/* bypasses the memo, for callers that cache for themselves: per-item
   calls would churn its small LRU */
let mk_unmemoized = statics_gated(mk_impl(~segment=None));

/* [module_], a module literal of one item, checked as [segment] says its
   item is checked in its whole module (mod_segment), unmemoized */
let mk_segment =
    (
      ~probe_ids=Id.Map.empty,
      core: CoreSettings.t,
      ctx,
      ~segment: mod_segment,
      module_: Exp.t,
    ) =>
  core.statics
    ? mk_impl(~segment=Some(segment), (syn, ctx, module_, probe_ids))
    : (Id.Map.empty, Exp.fresh(Tuple([])));
let mk = statics_gated(mk_memo);
