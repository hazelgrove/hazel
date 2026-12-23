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

/* `syn` refined by `ana` where the two agree: their meet if they have one;
   otherwise, for products of one size, arrows, lists, entries whose labels
   agree or of which only one has a label, the arguments of the constructors
   two sums share, or the bodies of two `poly` or two `rec` types read under
   one binder, each part refined on its own; otherwise `syn`. A `rec` type is
   read as its unrolling beside a type of another form. So a binder that
   conflicts with `ana` in one part still has what `ana` expects of the
   others.

   `seen` holds the pairs being refined through an unrolling on the way here,
   as in Typ.meet. At a pair in it, the types only repeat, and `syn` is kept
   as it is. */
let rec refined_where_consistent =
        (~seen: list((Typ.t, Typ.t))=[], ctx: Ctx.t, ana: Typ.t, syn: Typ.t)
        : Typ.t =>
  switch (Typ.meet(ctx, ana, syn)) {
  | Some(ty) => ty
  | None =>
    let refine = refined_where_consistent(~seen, ctx);
    let under_binder = (ana_tp, ana_body, syn_tp, syn_body) => {
      let (tp, ana_body, syn_body) =
        Typ.shared_binder(ctx, ana_tp, ana_body, syn_tp, syn_body);
      (
        tp,
        refined_where_consistent(
          ~seen,
          Typ.bind_apart(ctx, tp),
          ana_body,
          syn_body,
        ),
      );
    };
    let ana_head = Typ.weak_head_normalize(ctx, ana);
    let syn_head = Typ.weak_head_normalize(ctx, syn);
    switch (ana_head.term, syn_head.term) {
    | (TupLabel(ana_label, ana_ty), TupLabel(syn_label, syn_ty)) =>
      switch (Typ.meet(ctx, ana_label, syn_label)) {
      | Some(label) => TupLabel(label, refine(ana_ty, syn_ty)) |> Typ.temp
      | None => syn
      }
    /* A label on one side only is all that conflicts there: it is set
       aside, as match_entries does, and the types are refined. */
    | (_, TupLabel(syn_label, syn_ty)) =>
      TupLabel(syn_label, refine(ana, syn_ty)) |> Typ.temp
    | (TupLabel(_, ana_ty), _) => refine(ana_ty, syn)
    | (Prod(anas), Prod(syns)) when List.length(anas) == List.length(syns) =>
      /* Paired by label where they share one, as a tuple's entries are,
         and otherwise in order. The result keeps syn's order. */
      let anas =
        LabeledTuple.rearrange(
          Typ.match_tup_label, Typ.match_tup_label, syns, anas, (_, ana) =>
          ana
        );
      Prod(List.map2_exn(anas, syns, ~f=refine)) |> Typ.temp;
    | (Arrow(ana_in, ana_out), Arrow(syn_in, syn_out)) =>
      Arrow(refine(ana_in, syn_in), refine(ana_out, syn_out)) |> Typ.temp
    | (List(ana_elem), List(syn_elem)) =>
      List(refine(ana_elem, syn_elem)) |> Typ.temp
    | (Sum(ana_ctrs), Sum(syn_ctrs)) =>
      Sum(ConstructorMap.refine(refine, ~ana=ana_ctrs, ~syn=syn_ctrs))
      |> Typ.temp
    | (Poly(ana_tp, ana_body), Poly(syn_tp, syn_body)) =>
      let (tp, body) = under_binder(ana_tp, ana_body, syn_tp, syn_body);
      Poly(tp, body) |> Typ.temp;
    | (Rec(ana_tp, ana_body), Rec(syn_tp, syn_body)) =>
      let (tp, body) = under_binder(ana_tp, ana_body, syn_tp, syn_body);
      Rec(tp, body) |> Typ.temp;
    /* A rec type is its unrolling, whatever form the other type has. */
    | (Rec(_), _)
    | (_, Rec(_))
        when
          !
            List.exists(seen, ~f=((ana, syn)) =>
              Typ.fast_equal(ana, ana_head) && Typ.fast_equal(syn, syn_head)
            ) =>
      switch (Typ.unroll(ana_head), Typ.unroll(syn_head)) {
      | (Some(ana_unrolled), Some(syn_unrolled)) =>
        let refined =
          refined_where_consistent(
            ~seen=[(ana_head, syn_head), ...seen],
            ctx,
            ana_unrolled,
            syn_unrolled,
          );
        Typ.fast_equal(refined, syn_unrolled) ? syn : refined;
      /* A type with no unrolling has no parts. */
      | (None, _)
      | (_, None) => syn
      }
    /* Nothing of ana is lost by keeping syn here:
       - Two forms that differ conflict as a whole: no part of one answers to
         a part of the other. Nor do the entries of products of different sizes
         line up.
       - Atom, DrvQuoteTy, Label, ExplicitNonlabel, and a Var that is still
         one once normalized have no parts. ProofOf holds an expression, which
         either is the one expected or is not.
       - Unknown meets every type, so it does not get here.
       - Parens, Projector, ProdProjection and ProdExtension are normalized
         away.
       - Sig is desugared to a product where a written type enters statics.
       - Rec gets here only where it repeats a pair in `seen`. */
    | (
        Prod(_) | Arrow(_) | Unknown(_) | Atom(_) | DrvQuoteTy(_) | Var(_) |
        List(_) |
        Sum(_) |
        ExplicitNonlabel |
        Label(_) |
        Parens(_) |
        Projector(_) |
        Rec(_) |
        Poly(_) |
        ProofOf(_) |
        ProdProjection(_) |
        ProdExtension(_) |
        Sig(_),
        _,
      ) => syn
    };
  };

/* What a fix's body is checked against and ascribed with: `ana`, refined by
   the types written on the binder, which win where they conflict with it.
   Nothing else marked on the binder -- a label that is unexpected, repeated,
   malformed or empty, or a tuple's size -- changes it. One exception: a type
   written under a malformed or empty label does not win over `ana`. Its value
   is checked against `?`, so no conflict shows there. The binder is marked
   already: on a malformed label or, under an empty one, on its entry.

   It is defined by recursion on the binder. Where ana is open, the type has
   the binder's own form, with its parts open in turn. The syn type of a tuple
   or a list is not used for that: it is built from its labels as they are
   written, errors and all.

   `p` is the binder's elaboration, whose entries are in the order `ana` has
   them in, and `m` has its infos. */
let rec fix_body_ana = (ctx: Ctx.t, m: Map.t, ana: Typ.t, p: Pat.t): Typ.t => {
  let go = fix_body_ana(ctx, m);
  let unknown = Unknown(Internal) |> Typ.temp;
  let info = p => Map.lookup_pat(Pat.rep_id(p), m);
  let is_marked = p =>
    Option.exists(info(p), ~f=(info: Info.pat) =>
      !List.is_empty(info.marks)
    );
  /* Whether what is expected of an entry has a label, and so a place for the
     entry's own. */
  let expects_label = p =>
    Option.exists(info(p), ~f=(info: Info.pat) =>
      Option.is_some(Typ.match_tup_label(info.ana))
    );
  /* Whether an entry has no place in ana: its label is unexpected, or repeats
     one that has the place. */
  let is_extra = p =>
    Option.is_some(Pat.match_tup_label(p))
    && is_marked(p)
    && !expects_label(p);
  let has_written_type = p => {
    let found = ref(false);
    let _ =
      Pat.map_term(
        ~f_pat=
          (continue, p) => {
            if (Pat.equal_cls(Pat.cls_of_term(p.term), Asc)) {
              found := true;
            };
            continue(p);
          },
        p,
      );
    found^;
  };
  /* `ty`, an entry of a tuple type, refined by the binder's entry there. A
     label that has no place is left out, though ty may be open and so would
     take it. Where it is only a guess that this is the entry's place, its form
     says nothing, but a type written on it does. */
  let entry = (~is_guess, ty, p) =>
    if (is_guess && !has_written_type(p)) {
      ty;
    } else {
      switch (Pat.match_tup_label(p), Typ.match_tup_label(ty)) {
      | (Some((_, value)), None) when !expects_label(p) => go(ty, value)
      | (Some(_) | None, Some(_) | None) => go(ty, p)
      };
    };
  /* The elements of a list binder, and the binder of the rest of the list,
     if it has one. */
  let rec list_parts = (p: Pat.t): (list(Pat.t), option(Pat.t)) =>
    switch (p.term) {
    | Parens(p)
    | Projector(_, p) => list_parts(p)
    | ListLit(ps) => (ps, None)
    | Cons(hd, tl) =>
      let (ps, rest) = list_parts(tl);
      ([hd, ...ps], rest);
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | Constructor(_)
    | Var(_)
    | Tuple(_)
    | Label(_)
    | TupLabel(_)
    | Ap(_)
    | Asc(_) => ([], Some(p))
    };
  /* The type a list binder has on its own. The elements of a list share one
     type: where those they are written with disagree, there is none. */
  let own_list_ty = (ps, rest) =>
    Typ.meet_all(
      ~empty=List(unknown) |> Typ.temp,
      ctx,
      List.map(ps, ~f=p => List(go(unknown, p)) |> Typ.temp)
      @ List.map(Option.to_list(rest), ~f=go(unknown)),
    );
  /* A rec type is its unrolling, as it is where the binder's parts are
     matched with ana's. */
  let ana_head = MatchedTyp.head(ctx, ana);
  /* ana as it is written, where nothing refines it. */
  let rebuilt = (term: Typ.term) => {
    let ty = Typ.temp(term);
    Typ.fast_equal(ty, ana_head) ? ana : ty;
  };
  switch (p.term, ana_head.term) {
  | (Parens(p) | Projector(_, p), _) => go(ana, p)
  | (Asc(_), _) =>
    switch (info(p)) {
    /* Where the written type fits what its place expects, it is not what
       conflicts with ana. */
    | Some({ ana: place, syn_ty: written, _ }) =>
      Typ.is_consistent(ctx, place, written)
        ? fixed_typ(ctx, ana, written)
        : refined_where_consistent(ctx, ana, written)
    | None => ana
    }
  | (TupLabel(_, value), TupLabel(label, ty)) =>
    rebuilt(TupLabel(label, go(ty, value)))
  | (TupLabel(_, value), Unknown(_)) =>
    /* An empty label is yet to be written: it has no name, and no mark. */
    switch (Pat.match_tup_label(p)) {
    | Some((name, _)) when !is_marked(p) =>
      TupLabel(Label(name) |> Typ.temp, go(unknown, value)) |> Typ.temp
    | Some(_)
    | None => go(ana, value)
    }
  /* The label is left out, whatever else ana is: only TupLabel has a place
     for one, and only Unknown is open to it. */
  | (TupLabel(_, value), _) => go(ana, value)
  | (Tuple(ps), Unknown(_)) =>
    Prod(List.map(ps, ~f=go(unknown))) |> Typ.temp
  | (Tuple(ps), Prod(tys)) =>
    /* Which entry of a tuple of the wrong size stands where is a guess, and
       so is the place of one whose label is repeated or has none. */
    let same_size = List.length(ps) == List.length(tys);
    let repeated = LabeledTuple.get_duplicate_labels(Pat.match_tup_label, ps);
    let is_repeated = p =>
      Option.exists(
        Pat.get_label(p),
        ~f=List.mem(repeated, ~equal=String.equal),
      );
    let ps = same_size ? ps : List.filter(ps, ~f=p => !is_extra(p));
    switch (
      List.map2(tys, ps, ~f=(ty, p) =>
        entry(~is_guess=!same_size || is_extra(p) || is_repeated(p), ty, p)
      )
    ) {
    | Ok(tys) => rebuilt(Prod(tys))
    | Unequal_lengths => ana
    };
  | (ListLit(_) | Cons(_), Unknown(_)) =>
    let (ps, rest) = list_parts(p);
    own_list_ty(ps, rest)
    |> Option.value(~default=List(unknown) |> Typ.temp);
  | (ListLit(_) | Cons(_), List(ty)) =>
    let (ps, rest) = list_parts(p);
    switch (own_list_ty(ps, rest)) {
    | Some(_) =>
      let ana = rebuilt(List(List.fold(ps, ~init=ty, ~f=go)));
      Option.fold(rest, ~init=ana, ~f=go);
    | None => ana
    };
  /* Two forms that differ conflict as a whole. */
  | (
      Tuple(_) | ListLit(_) | Cons(_),
      Prod(_) | List(_) | TupLabel(_) | Arrow(_) | Atom(_) | DrvQuoteTy(_) |
      Var(_) |
      Sum(_) |
      ExplicitNonlabel |
      Label(_) |
      Parens(_) |
      Projector(_) |
      Rec(_) |
      Poly(_) |
      ProofOf(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      Sig(_),
    ) => ana
  /* No other pattern has a part of its own to be compared with ana's,
     whatever ana is: a constructor's argument is expected to have the
     constructor's type. */
  | (
      Invalid(_) | EmptyHole | MultiHole(_) | Wild | ExplicitNonlabel | Atom(_) |
      Constructor(_) |
      Var(_) |
      Label(_) |
      Ap(_),
      _,
    ) =>
    switch (info(p)) {
    | Some({ syn_ty, _ }) => fixed_typ(ctx, ana, syn_ty)
    | None => ana
    }
  };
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
    (~written_size=?, ctx: Ctx.t, ana: Typ.t, elab_syn_ty: Typ.t)
    : option(Mark.t) => {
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
          written_size,
        }),
      )
    };
  };
};

/* The smallest part of the written type `ann` that holds everything in it
   that does not fit `ana`, with the part of ana it was expected to be. Steps
   into parentheses, lists, arrows, labels, tuples whose entries line up,
   sums with the same constructors (order-insensitive) and matching argument
   presence, and `rec`/`poly` (`forall`) binders (alpha-renaming ana's binder
   to ann's and binding it abstractly), while ann and ana agree in form and
   only one of the parts within does not fit. Written-side type variables and
   aliases, projections, projectors, signatures, proof types, and forms that
   differ are marked whole (type application should be added with #2254).
   None if ann fits ana. Signatures in ann are read as the types they stand
   for, and `_=` entries as their types. */
let rec misfit_part =
        (ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t): option((Typ.t, Typ.t)) => {
  let ana = ana_skip_explicit_nonlabel(ana);
  switch (Typ.meet(ctx, Typ.desugar_sig(ctx, ann), ana)) {
  | Some(_) => None
  | None =>
    let go = (ann, ana) => misfit_part(ctx, ~ann, ~ana);
    /* The part within that holds every misfit, if only one part does. */
    let only = parts =>
      switch (List.filter_opt(parts)) {
      | [part] => Some(part)
      | _ => None
      };
    let label = (ty: Typ.t) =>
      Typ.match_tup_optional_label(ty)
      |> Option.bind(~f=((label, _)) => label);
    /* Argument type pairs for two sums that have the same constructor set
       (without duplicates or bad entries) and carry an argument on both
       sides or neither; None otherwise. */
    let sum_args =
        (anns: ConstructorMap.t(Typ.t), anas: ConstructorMap.t(Typ.t)) =>
      switch (
        ConstructorMap.venn_regions(
          ConstructorMap.same_constructor(Typ.equal),
          anns,
          anas,
        )
      ) {
      | (inter, [], [])
          when
            List.length(inter) == List.length(anns)
            && List.length(inter) == List.length(anas) =>
        List.fold_right(inter, ~init=Some([]), ~f=(pair, acc) =>
          switch (acc, pair) {
          | (None, _) => None
          | (
              Some(pairs),
              (
                ConstructorMap.Variant(_, _, Some(ann)),
                ConstructorMap.Variant(_, _, Some(ana)),
              ),
            ) =>
            Some([(ann, ana), ...pairs])
          | (
              Some(pairs),
              (
                ConstructorMap.Variant(_, _, None),
                ConstructorMap.Variant(_, _, None),
              ),
            ) =>
            Some(pairs)
          | (
              Some(_),
              (
                ConstructorMap.Variant(_, _, Some(_)),
                ConstructorMap.Variant(_, _, None),
              ) |
              (
                ConstructorMap.Variant(_, _, None),
                ConstructorMap.Variant(_, _, Some(_)),
              ) |
              (ConstructorMap.BadEntry(_), _) |
              (_, ConstructorMap.BadEntry(_)),
            ) =>
            None
          }
        )
      | _ => None
      };
    /* Step into the bodies of matching `Rec` or `Poly` binders: alpha-rename
       ana's binder to ann's (keeping ann's ids intact), bind it abstractly
       in ctx (as Typ.meet does, so Var(t) meets only itself), and recurse.
       Returns None (mark whole) if renaming would shadow or capture. */
    let shadows = name =>
      Option.is_some(Ctx.lookup_tvar(ctx, name))
      || Ctx.is_base_typ(TyVar.of_written(TyVar.written(name)));
    let under_binder = (ann_tp, ann_body, ana_tp, ana_body) =>
      switch (TPat.tyvar_of_utpat(ann_tp), TPat.tyvar_of_utpat(ana_tp)) {
      | (Some(ann_name), Some(ana_name)) =>
        if (shadows(ann_name)) {
          None;
        } else if (TyVar.equal(ann_name, ana_name)) {
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfit_part(ctx, ~ann=ann_body, ~ana=ana_body);
        } else if (List.mem(
                     Typ.free_vars(~bound=[ana_name], ana_body),
                     ann_name,
                     ~equal=TyVar.equal,
                   )) {
          None;
        } else {
          let ana_body =
            Typ.subst(Typ.temp(Var(ann_name)), ana_tp, ana_body);
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfit_part(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (Some(ann_name), None) =>
        if (shadows(ann_name)
            || List.mem(
                 Typ.free_vars(ana_body),
                 ann_name,
                 ~equal=TyVar.equal,
               )) {
          None;
        } else {
          let ctx = Typ.bind_named(ctx, ~name=ann_name, ann_tp, Abstract);
          misfit_part(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (None, Some(ana_name)) =>
        if (List.mem(Typ.free_vars(ana_body), ana_name, ~equal=TyVar.equal)) {
          None;
        } else {
          misfit_part(ctx, ~ann=ann_body, ~ana=ana_body);
        }
      | (None, None) => misfit_part(ctx, ~ann=ann_body, ~ana=ana_body)
      };
    let within =
      switch (ann.term, Typ.weak_head_normalize(ctx, ana).term) {
      | (Parens(inner), _)
      | (TupLabel({ term: ExplicitNonlabel, _ }, inner), _) =>
        go(inner, ana)
      | (List(ann), List(ana)) => go(ann, ana)
      | (Arrow(ann_in, ann_out), Arrow(ana_in, ana_out)) =>
        only([go(ann_in, ana_in), go(ann_out, ana_out)])
      | (TupLabel(ann_label, ann), TupLabel(ana_label, ana))
          when Typ.fast_equal(ann_label, ana_label) =>
        go(ann, ana)
      | (Prod(anns), Prod(anas))
          when
            List.length(anns) == List.length(anas)
            && List.for_all2_exn(anns, anas, ~f=(ann, ana) =>
                 Poly.equal(label(ann), label(ana))
               ) =>
        only(List.map2_exn(anns, anas, ~f=go))
      | (Sum(anns), Sum(anas)) =>
        Option.bind(sum_args(anns, anas), ~f=pairs =>
          only(List.map(pairs, ~f=((ann, ana)) => go(ann, ana)))
        )
      | (Rec(ann_tp, ann_body), Rec(ana_tp, ana_body))
      | (Poly(ann_tp, ann_body), Poly(ana_tp, ana_body)) =>
        under_binder(ann_tp, ann_body, ana_tp, ana_body)
      /* Forms that differ, and written-side type variables/aliases,
         projections/extensions, projectors, signatures, and proof types, are
         marked whole. Type application should be added with #2254. */
      | (
          List(_) | Arrow(_) | TupLabel(_) | Prod(_) | Sum(_) | Rec(_) | Poly(_) |
          Unknown(_) |
          Atom(_) |
          DrvQuoteTy(_) |
          Var(_) |
          ExplicitNonlabel |
          Label(_) |
          Projector(_) |
          ProofOf(_) |
          ProdProjection(_) |
          ProdExtension(_) |
          Sig(_),
          _,
        ) =>
        None
      };
    Some(Option.value(within, ~default=(ann, ana)));
  };
};

/* Add marks to the type `t`'s info, which then has no ok message. None if
   `t` has no info of its own. */
let append_mark_typ =
    (m: Map.t, t: Typ.t, extra: list(Mark.t)): option(Map.t) =>
  switch (Map.lookup(Typ.rep_id(t), m)) {
  | Some(Info.InfoTyp(info)) =>
    Some(
      Map.add_info(
        IdTagged.ids(info.user_term),
        InfoTyp({
          ...info,
          marks: info.marks @ extra,
          message: None,
        }),
        m,
      ),
    )
  | Some(
      InfoExp(_) | InfoPat(_) | InfoDrv(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      Secondary(_),
    )
  | None => None
  };

/* Mark where the written type `ann` keeps an ascription from fitting `ana`:
   on the smallest part of `ann` that holds what does not fit, or on the
   whole of it if that part has no info of its own. Says whether it was
   marked: if not, the ascription is marked instead. */
let mark_misfit_ascription =
    (ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t, m: Map.t): (bool, Map.t) => {
  let ana = ana_skip_explicit_nonlabel(ana);
  let candidates =
    Option.to_list(misfit_part(ctx, ~ann, ~ana)) @ [(ann, ana)];
  switch (
    List.find_map(candidates, ~f=((part, ana)) =>
      append_mark_typ(
        m,
        part,
        [
          ExpectationMismatch({
            ana,
            syn:
              Typ.strip_wrappers(part)
              |> Typ.desugar_sig(ctx)
              |> ana_skip_explicit_nonlabel,
            written_size:
              switch (Typ.strip_wrappers(part).term) {
              | Prod(entries) => Some(List.length(entries))
              /* Only a Prod is written with entries. For any other form, one
                 added later too, the message counts the type it stands for. */
              | _ => None
              },
          }),
        ],
      )
    )
  ) {
  | Some(m) => (true, m)
  | None => (false, m)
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
   Nothing reads an elaboration's secondary: a term's secondary is read only
   to print it, by ExpToSegment in its PreserveExact mode, and no elaboration
   is printed in that mode. */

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

/* Casts to `ty`: `d`, of type `t`, cast to it unless the two are equal up to
   aliases. The cast's id derives from `d`'s. Its type is normalized, as an
   ascription in the program is: the evaluator has no context to look an alias
   up in, so a value would stay stuck behind a cast to one.

   Expanding `ty` can cost far more than the cast, so it is done once, for the
   first part that needs it: a rule that casts several parts to one type
   applies this to the type once and the result to each part. */
let cast_unless_equal = (ctx: Ctx.t, ty: Typ.t): ((Exp.t, Typ.t) => Exp.t) => {
  /* add clears a node before it is cast, so the cast's type is cleared
     here. */
  let expanded =
    lazy(Typ.normalize(ctx, ty) |> typ_without_secondary |> Typ.all_ids_temp);
  (d, t) =>
    /* Settle the common case before resolving anything: equal types need no
       ascription, and comparing normalized forms expands every alias on both
       sides first. */
    if (Typ.fast_equal(ty, t) || Typ.equal_up_to_aliases(ctx, ty, t)) {
      d;
    } else {
      IdTagged.derived(
        ~salt=elab_ascription_salt,
        Exp.rep_id(d),
        Asc(d, Lazy.force(expanded)): Exp.term,
      );
    };
};

/* Casts to `ty` if there is one, except to the internal `?`. Applied to parts
   as cast_unless_equal is. */
let ascribe = (ctx: Ctx.t, ty: option(Typ.t)): ((Exp.t, Typ.t) => Exp.t) =>
  switch (ty) {
  | Some({ term: Unknown(Internal), _ })
  | None => ((d, _) => d)
  | Some(ty) => cast_unless_equal(ctx, ty)
  };

/* Cast a branch `d`, of type `t`, to the type the branches meet at, `met`,
   so the value has it whichever branch runs. Where they do not meet, as
   `marks` (the marks for their meet) say, `met` is `?` and each branch is
   cast to it all the same: the elaboration is then well-typed, with the
   disagreement at the mark. */
let ascribe_branch =
    (ctx: Ctx.t, ~marks: list(Mark.t), ~met: Typ.t)
    : ((Exp.t, Typ.t) => Exp.t) =>
  List.is_empty(marks)
    ? ascribe(ctx, Some(met)) : cast_unless_equal(ctx, met);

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
      ~written_size: int=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
