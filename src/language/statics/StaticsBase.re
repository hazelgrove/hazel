open Util.OptUtil.Syntax;
module Info = Info;

module Map = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(Info.t);

  let empty = Id.Map.empty;
  let lookup = (id, m) => Id.Map.find(m, id);
  let add_info = (ids: list(Id.t), info: Info.t, m: t): t =>
    ids
    |> List.fold_left(
         ~f=(m, id) => Id.Map.set(m, ~key=id, ~data=info),
         ~init=m,
       );

  let add_missing_info = (ids: list(Id.t), info: Info.t, m: t): t =>
    ids
    |> List.fold_left(
         ~f=
           (m, id) =>
             switch (Id.Map.find(m, id)) {
             | Some(_) => m
             | None => Id.Map.set(m, ~key=id, ~data=info)
             },
         ~init=m,
       );

  let error_ids = (info_map: t): list(Id.t) =>
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc)
      /* Second clause is to eliminate non-representative ids,
       * which will not be found in the measurements map */
      =>
        Info.is_error(info) && Id.equal(id, Info.id_of(info))
          ? [id, ...acc] : acc
      );
  let warning_ids = (info_map: t): list(Id.t) =>
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      acc
      |> (
        Info.is_warning(info) && Id.equal(id, Info.id_of(info))
          ? List.cons(id) : Fn.id
      )
    );

  /* The ids of binding sites for for all references in term with `id` */
  let refs_in = (m: t, id: Id.t): Binding.s =>
    switch (lookup(id, m)) {
    | Some(InfoExp({ co_ctx, ctx, _ })) =>
      co_ctx
      |> Util.VarMap.to_list
      |> List.map(~f=((n, _)) => Ctx.binding_of(ctx, n))
    | _ => []
    };

  let bound_in = (m: t, id: Id.t): Binding.s =>
    switch (lookup(id, m)) {
    | Some(InfoPat({ user_term, _ })) => Pat.bindings(user_term)
    | _ => []
    };

  /* Collect all infos whose binding site is `binding_id`, plus `binding_id`
     itself. Deduplication is handled by accumulating into an `Id.Set`. */
  let ids_referencing_binding = (m: t, binding_id: Id.t): Id.Set.t =>
    Id.Map.fold(
      m,
      ~init=Id.Set.singleton(binding_id),
      ~f=(~key as id, ~data as info, acc) =>
      switch (Info.get_binding_site(info)) {
      | Some(id') when Id.equal(id', binding_id) => Id.Set.add(acc, id)
      | _ => acc
      }
    );

  /* IDs to highlight for a variable/type/constructor reference:
   * all infos that resolve to the same binding site id, plus the binding id. */
  let var_highlight_ids = (m: t, ci: Info.t): list(Id.t) => {
    let binding_id =
      switch (Info.get_binding_site(ci)) {
      | Some(_) as b => b
      | None =>
        switch (ci) {
        | Info.InfoPat({ user_term: { term: Var(_), _ }, _ })
        | Info.InfoTPat({ user_term: { term: Var(_), _ }, _ })
        | Info.InfoTyp({
            user_term: { term: Var(_), _ },
            expects:
              TypExpectation.ConstructorExpected(_, _) |
              TypExpectation.VariantExpected(_),
            _,
          }) =>
          Some(Info.id_of(ci))
        | _ => None
        }
      };
    Option.value_map(binding_id, ~default=[], ~f=binding_id =>
      Id.Set.to_list(ids_referencing_binding(m, binding_id))
    );
  };

  let parent_ci_of = (map: t, id: Id.t): option(Info.t) => {
    let* ci = lookup(id, map);
    let* parent_id = Info.parent_id_of(ci);
    lookup(parent_id, map);
  };

  let parent_term_of = (map: t, id: Id.t): option(Any.t) => {
    let* ci = parent_ci_of(map, id);
    Info.any_of(ci);
  };

  /* Starting from a binding site id (possibly inside a deep pattern),
   * climb ancestor ids to find the enclosing let, and return
   * the id of its body expression. */
  let enclosing_let_of_binding =
      (~statics: t, ~binding_id: Id.t): option(Id.t) => {
    open Util.OptUtil.Syntax;
    let* ci_binder = lookup(binding_id, statics);
    let rec climb = (ancs: list(Id.t)): option(Id.t) =>
      switch (ancs) {
      | [] => None
      | [ancestor_id, ...rest] =>
        let* ci = lookup(ancestor_id, statics);
        switch (ci) {
        | InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ }) =>
          let binds = Pat.bindings(pat);
          /* function-def sugar: Pat.bindings drops the function name f, so
             also match f's own binding here, else the enclosing let is never
             found. Curried sugar `f(x)(y)` nests the Aps, so walk the spine to
             the head. (Can't reuse FunctionSugar.detect: it depends on
             StaticsBase.) */
          let rec spine_head_binds = (fn: Pat.t) =>
            switch (IdTagged.term_of(fn)) {
            | Ap(fn, _) => spine_head_binds(fn)
            | _ => Pat.bindings(fn)
            };
          let fn_name_binds =
            switch (IdTagged.term_of(pat)) {
            | Asc(inner, _) =>
              switch (IdTagged.term_of(inner)) {
              | Ap(fn, _) => spine_head_binds(fn)
              | _ => []
              }
            | Ap(fn, _) => spine_head_binds(fn)
            | _ => []
            };
          List.exists(
            ~f=(b: Binding.t) => Id.equal(b.id, binding_id),
            binds @ fn_name_binds,
          )
            ? Some(IdTagged.rep_id(def)) : climb(rest);
        | InfoExp(_) => None
        | _ => climb(rest)
        };
      };
    climb(Info.ancestors_of(ci_binder));
  };

  let lookup_exp = (id: Id.t, m: t): option(Info.exp) =>
    switch (lookup(id, m)) {
    | Some(InfoExp(info)) => Some(info)
    | _ => None
    };

  let lookup_pat = (id: Id.t, m: t): option(Info.pat) =>
    switch (lookup(id, m)) {
    | Some(InfoPat(info)) => Some(info)
    | _ => None
    };

  let lookup_typ = (id: Id.t, m: t): option(Info.typ) =>
    switch (lookup(id, m)) {
    | Some(InfoTyp(info)) => Some(info)
    | _ => None
    };

  let ty_of = (id: Id.t, m: t): option(Typ.t) =>
    switch (lookup(id, m)) {
    | Some(InfoExp({ elab_syn_ty, _ })) => Some(elab_syn_ty)
    | Some(InfoPat({ ty, _ })) => Some(ty)
    | _ => None
    };

  let ctx_of = (id: Id.t, m: t): option(Ctx.t) =>
    Option.map(lookup(id, m), ~f=Info.ctx_of);

  let ancestors_of = (id: Id.t, m: t): list(Id.t) =>
    Option.value_map(lookup(id, m), ~default=[], ~f=Info.ancestors_of);
};

let set_marks_exp = (m: Map.t, e: Exp.t, marks: list(Mark.t)): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoExp({
        ...info,
        marks,
      }),
      m,
    )
  | _ => m
  };

let append_mark_exp = (m: Map.t, e: Exp.t, extra: list(Mark.t)): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoExp({
        ...info,
        marks: info.marks @ extra,
      }),
      m,
    )
  | _ => m
  };

let set_label_sort_exp = (m: Map.t, e: Exp.t, label_sort: bool): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoExp({
        ...info,
        label_sort,
      }),
      m,
    )
  | _ => m
  };

let set_dot_labels_exp =
    (m: Map.t, e: Exp.t, dot_labels: list(string)): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoExp({
        ...info,
        dot_labels,
      }),
      m,
    )
  | _ => m
  };

let map_m = (f, xs, m: Map.t) =>
  List.fold_map(xs, ~init=m, ~f=(m, x) => Tuple2.swap(f(x, m)))
  |> Tuple2.swap;

let map_m2 = (f, xs, ys, m: Map.t) =>
  List.fold2_exn(
    ~f=((zs, m), x, y) => f(x, y, m) |> (((z, m)) => (zs @ [z], m)),
    ~init=([], m),
    xs,
    ys,
  );

let syn = Unknown(SynSwitch) |> Typ.temp;

/* Type after hole fixing: best type consistent with analysis expectation and
   statics synthetic type (Typ.meet). On meet failure, prefer syn under
   synthesis and ana under analysis. */
let fixed_typ = (ctx: Ctx.t, ana: Typ.t, elab_syn_ty: Typ.t): Typ.t =>
  switch (Typ.meet(ctx, ana, elab_syn_ty)) {
  | Some(ty) => ty
  | None =>
    if (Typ.is_syn_plus(ana)) {
      elab_syn_ty;
    } else {
      ana;
    }
  };

/* An expression's elab syn type refined by what its parent expects. */
let refined_by_ana = (info: Info.exp): Typ.t =>
  fixed_typ(info.ctx, info.ana, info.elab_syn_ty);

/* The syn type of several things written together (list elements, branches):
   their meet. If they have none, the type they were settled to, `settled`:
   where they disagree, the disagreement is marked on whichever of them
   failed, or on the whole where they could not be settled, so it is not
   what this node's syn type should report. */
let meet_syn_types = (ctx: Ctx.t, ~settled: Typ.t, tys: list(Typ.t)): Typ.t =>
  Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, tys)
  |> Option.value(~default=settled);

/* Set both of `e`'s syn types, `syn_ty` and `elab_syn_ty`, to `new_syn_ty`. */
let patch_syn_tys_exp = (m: Map.t, e: Exp.t, new_syn_ty: Typ.t): Map.t =>
  switch (Map.lookup(Exp.rep_id(e), m)) {
  | Some(Info.InfoExp(info)) =>
    Map.add_info(
      IdTagged.ids(info.user_term),
      InfoExp({
        ...info,
        elab_syn_ty: new_syn_ty,
        syn_ty: new_syn_ty,
      }),
      m,
    )
  | _ => m
  };

/* Strip TupLabel(ExplicitNonlabel, _) wrappers on expectation. */
let rec ana_skip_explicit_nonlabel = (ty_ana: Typ.t): Typ.t =>
  switch (ty_ana.term) {
  | TupLabel({ term: ExplicitNonlabel, _ }, ana_inner) =>
    ana_skip_explicit_nonlabel(ana_inner)
  | _ => ty_ana
  };

/* Whether a list whose elements do not meet, so that it synthesizes
   `syn_no_meet`, is marked for it. In synthesis it is: nothing else gives
   its elements a type. Against an expectation its elements were each checked
   against the element type, so they can only fail to meet where the
   expectation is not a list, and the mark says the list does not fit. */
let should_emit_nomeet_mark =
    (ctx: Ctx.t, ana: Typ.t, syn_no_meet: Typ.t): bool => {
  let ana = ana_skip_explicit_nonlabel(ana);
  Typ.is_syn_switch(ana)
  || Option.is_none(
       Typ.meet(ctx, ana, ana_skip_explicit_nonlabel(syn_no_meet)),
     );
};

let syn_ana_ok_common =
    (ctx: Ctx.t, ty_ana: Typ.t, syn_ty: Typ.t): Message.ok_common => {
  let ana = ana_skip_explicit_nonlabel(ty_ana);
  if (Typ.is_syn_switch(ana)) {
    Message.Syn(syn_ty);
  } else {
    switch (Typ.meet(ctx, ana, syn_ty)) {
    | None =>
      Message.Ana(
        Message.Inconsistent({
          ana,
          syn: syn_ty,
        }),
      )
    | Some(meet) =>
      Message.Ana(
        Message.Consistent({
          ana,
          syn: syn_ty,
          meet,
        }),
      )
    };
  };
};

let expectation_mismatch_mark =
    (ctx: Ctx.t, ana: Typ.t, elab_syn_ty: Typ.t): option(Mark.t) => {
  let ana' = ana_skip_explicit_nonlabel(ana);
  let syn' = ana_skip_explicit_nonlabel(elab_syn_ty);
  if (Typ.is_syn_switch(ana')) {
    None;
  } else {
    switch (Typ.meet(ctx, ana', syn')) {
    | Some(_) => None
    | None =>
      Some(
        Mark.ExpectationMismatch({
          ana: ana',
          syn: syn',
        }),
      )
    };
  };
};

/* Lightweight pat update: prepend a mark and update dependent fields. */
let prepend_pat_mark =
    (
      info: Info.pat,
      mark: Mark.t,
      ~warnings: list(Warning.list_item)=info.warnings,
      (),
    )
    : Info.pat => {
  let marks = [mark, ...info.marks];
  let warning_acc =
    warnings
    @ (
      switch (info.user_term.term) {
      | Var(name) => Warning.var_is_unused(info.co_ctx, name)
      | _ => []
      }
    );
  let constraint_ =
    switch (info.constraint_) {
    | Coverage.Constraint.Hole(_) => info.constraint_
    | _ => Coverage.Constraint.Hole(Some(info.constraint_))
    };
  {
    ...info,
    marks,
    message: Message.Pat(Message.Default),
    warnings: warning_acc,
    constraint_,
  };
};

/* Elaborations without the source's whitespace and comments (secondary).
   Nothing reads an elaboration's secondary: only ExpToSegment's
   PreserveExact mode reads any, and only FastParse prints in that mode, a
   term it has just parsed. */

/* The hooks of a walk that takes every node's annotation through one
   function. */
type walk = {
  on_node:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a),

  /* on_node for expressions and patterns, which also walks what map_term
     leaves alone: the type an elaborated constructor carries, and a quoted
     derivation. */
  on_exp: (Exp.t => Exp.t, Exp.t) => Exp.t,
  on_pat: (Pat.t => Pat.t, Pat.t) => Pat.t,
  on_ann: IdTagged.IdTag.t => IdTagged.IdTag.t,
};

/* The walk that clears each node's secondary, and sets `changed` where it
   finds some. */
let clearing_secondary = (changed: ref(bool)): walk => {
  let on_ann = (a: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    let (before, after) = a.secondary;
    if (List.is_empty(before) && List.is_empty(after)) {
      a;
    } else {
      changed := true;
      {
        ...a,
        secondary: IdTagged.IdTag.empty_secondary,
      };
    };
  };
  let on_node
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, x) => {
    if (IdTagged.has_secondary(x)) {
      changed := true;
    };
    continue(IdTagged.strip_secondary(x));
  };
  let rec on_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t =>
    on_node(
      (e: Exp.t) => {
        let (term, rewrap) = Exp.unwrap(e);
        continue(
          switch (term) {
          | Constructor(c, Some(Some(t))) =>
            Constructor(c, Some(Some(on_typ(t)))) |> rewrap
          | DrvQuote(drv, sort) =>
            DrvQuote(DrvGrammar.map_any_annotation(on_ann, drv), sort)
            |> rewrap
          /* map_term walks all that the rest carry. */
          | Constructor(_, None | Some(None))
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | ListLit(_)
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | Label(_)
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
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => e
          },
        );
      },
      e,
    )
  and on_pat = (continue: Pat.t => Pat.t, p: Pat.t): Pat.t =>
    on_node(
      (p: Pat.t) => {
        let (term, rewrap) = Pat.unwrap(p);
        continue(
          switch (term) {
          | Constructor(c, Some(Some(t))) =>
            Constructor(c, Some(Some(on_typ(t)))) |> rewrap
          /* map_term walks all that the rest carry. */
          | Constructor(_, None | Some(None))
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | Wild
          | Atom(_)
          | ListLit(_)
          | Label(_)
          | ExplicitNonlabel
          | TupLabel(_)
          | Var(_)
          | Ap(_)
          | Cons(_)
          | Tuple(_)
          | Parens(_)
          | Projector(_)
          | Asc(_) => p
          },
        );
      },
      p,
    )
  and on_typ = (t: Typ.t): Typ.t =>
    Typ.map_term(
      ~f_exp=on_exp,
      ~f_pat=on_pat,
      ~f_typ=on_node,
      ~f_tpat=on_node,
      ~f_rul=on_node,
      ~f_mod=on_node,
      ~f_sig=on_node,
      ~f_mpat=on_node,
      t,
    );
  {
    on_node,
    on_exp,
    on_pat,
    on_ann,
  };
};

/* x with no secondary at any node, by `map`, in one walk; x itself when it
   has none, so that a type an elaboration carries is still shared with the
   statics map that holds it too. */
let without_secondary = (map: (walk, 'x) => 'x, x: 'x): 'x => {
  let changed = ref(false);
  let x' = map(clearing_secondary(changed), x);
  changed^ ? x' : x;
};

let typ_without_secondary =
  without_secondary((w, ty: Typ.t) =>
    Typ.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      ty,
    )
  );

let tpat_without_secondary =
  without_secondary((w, tp: TPat.t) =>
    TPat.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      tp,
    )
  );

let pat_without_secondary =
  without_secondary((w, p: Pat.t) =>
    Pat.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      p,
    )
  );

let exp_without_secondary =
  without_secondary((w, e: Exp.t) =>
    Exp.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      e,
    )
  );

let mod_without_secondary =
  without_secondary((w, m: Mod.t) =>
    Mod.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      m,
    )
  );

let mpat_without_secondary =
  without_secondary((w, mp: MPat.t) =>
    MPat.map_term(
      ~f_exp=w.on_exp,
      ~f_pat=w.on_pat,
      ~f_typ=w.on_node,
      ~f_tpat=w.on_node,
      ~f_rul=w.on_node,
      ~f_mod=w.on_node,
      ~f_sig=w.on_node,
      ~f_mpat=w.on_node,
      mp,
    )
  );

/* A quoted derivation, which no rule elaborates. */
let drv_without_secondary =
  without_secondary((w, drv: DrvGrammar.any_t(IdTagged.IdTag.t)) =>
    DrvGrammar.map_any_annotation(w.on_ann, drv)
  );

/* An elaboration node, its children elaborated, without secondary: its
   own, and that of the types, type patterns, labels, module syntax and
   quoted derivations it carries, which no rule elaborates on their own. d
   itself when it has none. Every form is listed, so that a new one is
   considered here. */
let elab_exp_node = (d: Exp.t): Exp.t => {
  let d = IdTagged.strip_secondary(d);
  let (term, rewrap) = Exp.unwrap(d);
  let typ = typ_without_secondary;
  switch (term) {
  | Asc(e, t) =>
    let t' = typ(t);
    phys_equal(t, t') ? d : Asc(e, t') |> rewrap;
  | TypAp(e, t) =>
    let t' = typ(t);
    phys_equal(t, t') ? d : TypAp(e, t') |> rewrap;
  | Use(t, e) =>
    let t' = typ(t);
    phys_equal(t, t') ? d : Use(t', e) |> rewrap;
  | Fun(p, e, Some(t), n) =>
    let t' = typ(t);
    phys_equal(t, t') ? d : Fun(p, e, Some(t'), n) |> rewrap;
  | Constructor(c, Some(Some(t))) =>
    let t' = typ(t);
    phys_equal(t, t') ? d : Constructor(c, Some(Some(t'))) |> rewrap;
  | TypFun(tp, e, n) =>
    let tp' = tpat_without_secondary(tp);
    phys_equal(tp, tp') ? d : TypFun(tp', e, n) |> rewrap;
  | TyAlias(tp, t, e) =>
    let tp' = tpat_without_secondary(tp);
    let t' = typ(t);
    phys_equal(tp, tp') && phys_equal(t, t')
      ? d : TyAlias(tp', t', e) |> rewrap;
  | TupLabel(l, e) =>
    let l' = exp_without_secondary(l);
    phys_equal(l, l') ? d : TupLabel(l', e) |> rewrap;
  | Module(items) =>
    let items' = List.map(~f=mod_without_secondary, items);
    List.for_all2_exn(items, items', ~f=phys_equal)
      ? d : Module(items') |> rewrap;
  | ModuleExp(mp, def, body) =>
    let mp' = mpat_without_secondary(mp);
    phys_equal(mp, mp') ? d : ModuleExp(mp', def, body) |> rewrap;
  | DrvQuote(drv, sort) =>
    let drv' = drv_without_secondary(drv);
    phys_equal(drv, drv') ? d : DrvQuote(drv', sort) |> rewrap;
  /* The rest carry only what their rules elaborate, or nothing. */
  | Fun(_, _, None, _)
  | Constructor(_, None | Some(None))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | ListLit(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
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
  | TupleExtension(_) => d
  };
};

/* elab_exp_node, for patterns. */
let elab_pat_node = (p: Pat.t): Pat.t => {
  let p = IdTagged.strip_secondary(p);
  let (term, rewrap) = Pat.unwrap(p);
  switch (term) {
  | Asc(q, t) =>
    let t' = typ_without_secondary(t);
    phys_equal(t, t') ? p : Asc(q, t') |> rewrap;
  | Constructor(c, Some(Some(t))) =>
    let t' = typ_without_secondary(t);
    phys_equal(t, t') ? p : Constructor(c, Some(Some(t'))) |> rewrap;
  | TupLabel(l, q) =>
    let l' = pat_without_secondary(l);
    phys_equal(l, l') ? p : TupLabel(l', q) |> rewrap;
  /* The rest carry only what their rules elaborate, or nothing. */
  | Constructor(_, None | Some(None))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Label(_)
  | ExplicitNonlabel
  | Var(_)
  | Ap(_)
  | Cons(_)
  | Tuple(_)
  | Parens(_)
  | Projector(_) => p
  };
};

let elab_ascription_salt = "elab-ascription";

/* `d`, of type `t`, cast to `ty` unless the two are equal up to aliases. The
   cast's id derives from `d`'s, and its type is canonical, like every type
   embedded in an elaboration (see Typ.canonicalize). */
let cast_unless_equal = (ctx: Ctx.t, d: Exp.t, t: Typ.t, ty: Typ.t): Exp.t =>
  /* Settle the common case before resolving anything: equal types need no
     ascription, and comparing normalized forms expands every alias on both
     sides first. */
  if (Typ.fast_equal(ty, t) || Typ.equal_up_to_aliases(ctx, ty, t)) {
    d;
  } else {
    /* add clears a node before it is cast, so the cast's type is cleared
       here. */
    let ty =
      Typ.canonicalize(ctx, ty) |> typ_without_secondary |> Typ.all_ids_temp;
    IdTagged.derived(
      ~salt=elab_ascription_salt,
      Exp.rep_id(d),
      Asc(d, ty): Exp.term,
    );
  };

/* `d`, of type `t`, cast to `t'` if there is one, except to the internal `?`. */
let ascribe = (ctx: Ctx.t, d: Exp.t, t: Typ.t, t': option(Typ.t)) => {
  switch (t') {
  | Some({ term: Unknown(Internal), _ })
  | None => d
  | Some(ty) => cast_unless_equal(ctx, d, t, ty)
  };
};

/* Cast a branch `d`, of type `t`, to the type the branches meet at, `met`,
   so the value has it whichever branch runs. Where they do not meet, as
   `marks` (the marks for their meet) say, `met` is `?` and each branch is
   cast to it all the same: the elaboration is then well-typed, with the
   disagreement at the mark. */
let ascribe_branch =
    (ctx: Ctx.t, ~marks: list(Mark.t), ~met: Typ.t, d: Exp.t, t: Typ.t)
    : Exp.t =>
  List.is_empty(marks)
    ? ascribe(ctx, d, t, Some(met)) : cast_unless_equal(ctx, d, t, met);

/* What `d` wraps, if `d` is an ascription that `ascribe` inserted. */
let inserted_ascription = (d: Exp.t): option(Exp.t) =>
  switch (d.term) {
  | Asc(inner, _)
      when
        Id.equal(
          Exp.rep_id(d),
          Id.derive(~salt=elab_ascription_salt, Exp.rep_id(inner)),
        ) =>
    Some(inner)
  | _ => None
  };

/* `d` without the ascription `ascribe` inserted on it, looking through
   parentheses and projectors for it. */
let rec without_inserted_ascription = (d: Exp.t): Exp.t =>
  switch (inserted_ascription(d)) {
  | Some(inner) => inner
  | None =>
    let (term, rewrap) = Exp.unwrap(d);
    switch (term) {
    | Parens(inner) => Parens(without_inserted_ascription(inner)) |> rewrap
    | Projector(data, inner) =>
      Projector(data, without_inserted_ascription(inner)) |> rewrap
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
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => d
    };
  };

/* Fold patterns with expected modes using the provided analyzer callback. */
let fold_patterns_with_modes =
    (
      ~analyze:
         (
           ~ctx: Ctx.t,
           ~ana: Typ.t,
           ~duplicate_bindings: list(string),
           Pat.t,
           Map.t
         ) =>
         (Info.pat, Pat.t, Map.t),
      ~ctx: Ctx.t,
      ~duplicate_bindings=[],
      ps: list(Pat.t),
      modes,
      m,
    ) =>
  List.fold2_exn(
    ~f=
      ((ctx, tys, cons, m, infos, elabs), p, ana) =>
        analyze(~ctx, ~ana, ~duplicate_bindings, p, m)
        |> (
          ((info, elab, m)) => (
            info.ctx,
            tys @ [info.ty],
            cons @ [info.constraint_],
            m,
            infos @ [info],
            elabs @ [elab],
          )
        ),
    ~init=(ctx, [], [], m, [], []),
    ps,
    modes,
  );

module type ExpressionStatics = {
  let uexp_to_info_map:
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t=?,
      ~is_in_filter: bool=?,
      ~ancestors: Info.ancestors=?,
      Exp.t,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
  let add:
    (
      ~user_term: Exp.t=?,
      ~elab_term: Exp.t,
      ~elab_syn_ty: Typ.t,
      ~syn_ty: Typ.t=?,
      ~marks: list(Mark.t)=?,
      ~warnings: list(Warning.list_item)=?,
      ~ctx: Ctx.t=?,
      ~ana: Typ.t=?,
      ~ancestors: Info.ancestors=?,
      ~co_ctx: CoCtx.t,
      ~probe_targets: SubexpProbeTargets.t=?,
      ~message: Message.t=?,
      ~label_inference: option(Info.label_inference(Info.exp))=?, // TODO[Matt]: combine with message
      ~inferred_label: option(string)=?,
      ~label_sort: bool=?,
      ~dot_labels: list(string)=?,
      ~mark_mismatch: bool=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
