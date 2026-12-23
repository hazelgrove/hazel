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
      co_ctx |> CoCtx.names |> List.map(~f=n => Ctx.binding_of(ctx, n))
    | _ => []
    };

  let bound_in = (m: t, id: Id.t): Binding.s =>
    switch (lookup(id, m)) {
    | Some(InfoPat({ user_term, _ })) => Pat.bindings(user_term)
    | _ => []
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

  /* Where the label of a projection in a type is declared: for `T` in `M.T`
     the item of the module's signature, and for `x` in `R.x` the entry's own
     label. The parent holds what is projected from. */
  let label_binding_site = (m: t, info: Info.t): option(Id.t) => {
    let* (name, ctx) =
      switch (info) {
      | InfoTyp({
          user_term: { term: Label(name), _ },
          expects: LabelProjectionExpected(_) | ModuleMemberExpected(_),
          ctx,
          _,
        }) =>
        Some((name, ctx))
      /* Only the label of a projection names a declaration elsewhere. */
      | _ => None
      };
    let* carrier =
      switch (parent_ci_of(m, Info.id_of(info))) {
      | Some(
          InfoTyp({
            user_term: { term: ProdProjection(carrier, _), _ },
            _,
          }),
        ) =>
        Some(carrier)
      /* A label beside no projection, as in `(x=Int)`, declares itself. */
      | _ => None
      };
    let carrier = Typ.resolve_vars(ctx, carrier);
    let* id =
      switch (Typ.path_sig(ctx, carrier)) {
      | Some(items) =>
        List.find_map(ClosedSig.items(items), ~f=(item: Sig.t) =>
          switch (item.term) {
          | SigType(tp, _)
          | SigTypeAbstract(tp)
              when
                Option.exists(TPat.head_name_of(tp), ~f=x =>
                  String.equal(TyVar.written(x), name)
                ) =>
            Some(TPat.rep_id(tp))
          | SigModule(p)
              when Option.exists(MPat.name(p), ~f=String.equal(name)) =>
            MPat.name_id(p)
          | SigType(_)
          | SigTypeAbstract(_)
          | SigModule(_)
          | SigLet(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => None
          }
        )
      | None =>
        let* fields = Typ.path_prod(ctx, carrier);
        List.find_map(fields, ~f=(field: Typ.t) =>
          switch (field.term) {
          | TupLabel({ term: Label(l), _ } as label, _)
              when String.equal(l, name) =>
            Some(Typ.rep_id(label))
          /* No other entry has this label. */
          | _ => None
          }
        );
      };
    Id.equal(id, Id.invalid) ? None : Some(id);
  };

  /* Map-aware binding-site lookup. For `Label`s in projection
     position the binding lives outside the term itself — in the
     enclosing `ProdProjection`'s carrier — so we need the map to
     walk to it. Other forms route through the pure
     `Info.get_binding_site`. */
  let binding_site_of = (m: t, info: Info.t): option(Id.t) =>
    switch (Info.get_binding_site(info)) {
    | Some(_) as b => b
    | None => label_binding_site(m, info)
    };

  /* Collect all infos whose binding site is `binding_id`, plus `binding_id`
     itself. Deduplication is handled by accumulating into an `Id.Set`. */
  let ids_referencing_binding = (m: t, binding_id: Id.t): Id.Set.t =>
    Id.Map.fold(
      m,
      ~init=Id.Set.singleton(binding_id),
      ~f=(~key as id, ~data as info, acc) =>
      switch (binding_site_of(m, info)) {
      | Some(id') when Id.equal(id', binding_id) => Id.Set.add(acc, id)
      | _ => acc
      }
    );

  /* IDs to highlight for a variable/type/constructor reference:
   * all infos that resolve to the same binding site id, plus the binding id. */
  let var_highlight_ids = (m: t, ci: Info.t): list(Id.t) => {
    let binding_id =
      switch (binding_site_of(m, ci)) {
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
        | InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ })
        | InfoMod({ user_term: { term: ModLet(pat, def), _ }, _ }) =>
          /* Pat.bindings drops the function-definition sugar's name: match
             that binding too, else the enclosing let is never found. */
          let binds = Pat.bindings(pat) @ Pat.bindings(Pat.binder(pat));
          List.exists(binds, ~f=(b: Binding.t) => Id.equal(b.id, binding_id))
            ? Some(IdTagged.rep_id(def)) : climb(rest);
        | InfoMod({ user_term: { term: ModuleMod(mp, def), _ }, _ }) =>
          List.exists(Pat.bindings(MPat.to_pat(mp)), ~f=(b: Binding.t) =>
            Id.equal(b.id, binding_id)
          )
            ? Some(IdTagged.rep_id(def)) : climb(rest)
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
    | Some(InfoMod({ ty, _ })) => ty
    | _ => None
    };

  let ctx_of = (id: Id.t, m: t): option(Ctx.t) =>
    Option.map(lookup(id, m), ~f=Info.ctx_of);

  /* all of [id]'s ancestors (Info.ancestors) */
  let ancestors_of = (id: Id.t, m: t): list(Id.t) =>
    Option.value_map(
      lookup(id, m),
      ~default=[],
      ~f=Info.ancestors(~info_map=m),
    );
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

/* What becomes of a module that has members its expected signature lacks, or
   shows types that it hides. */
type fit =
  /* It does not fit: signatures must agree. */
  | Agree
  /* The other members are left out. What the signature hides stays known: only
     the module around this one is sealed. */
  | Narrow
  /* The other members are left out, and the types hidden. */
  | Seal;

/* Type after hole fixing: best type consistent with analysis expectation and
   statics synthetic type ([met], their Typ.meet). On meet failure, prefer syn
   under synthesis and ana under analysis. */
let settled_typ =
    (~met: option(Typ.t), ana: Typ.t, elab_syn_ty: Typ.t): Typ.t =>
  switch (met) {
  | Some(ty) => ty
  | None =>
    if (Typ.is_syn_plus(ana)) {
      elab_syn_ty;
    } else {
      ana;
    }
  };

let fixed_typ = (ctx: Ctx.t, ana: Typ.t, elab_syn_ty: Typ.t): Typ.t =>
  settled_typ(~met=Typ.meet(ctx, ana, elab_syn_ty), ana, elab_syn_ty);

/* Whether two callees of type applications are the same type function, though
   possibly at other arguments: `Result(String)` and `Result(Int)` are. */
let rec same_type_function = (ctx: Ctx.t, fn1: Typ.t, fn2: Typ.t): bool =>
  Typ.equal_up_to_aliases(ctx, fn1, fn2)
  || (
    switch (Typ.strip_wrappers(fn1).term, Typ.strip_wrappers(fn2).term) {
    | (TypParamAp(fn1, _), TypParamAp(fn2, _)) =>
      same_type_function(ctx, fn1, fn2)
    /* Only an application has a callee of its own. */
    | _ => false
    }
  );

/* How many times refined_where_consistent unrolls a type function that calls
   itself. Its argument can double each time. */
let max_refining_unrollings = 8;

/* `syn` refined by `ana` where the two agree: their meet if they have one;
   otherwise, for products of one size, arrows, lists, entries whose labels
   agree or of which only one has a label, the arguments of the constructors
   two sums share, those of one type function applied twice, or the bodies of
   two `poly`, two `abs` or two `rec` types read under one binder, each part
   refined on its own; otherwise `syn`. A recursive type is read as its
   unrolling beside a type of another form. So a binder that conflicts with
   `ana` in one part still has what `ana` expects of the others.

   `seen` holds the pairs being refined through an unrolling on the way here.
   At a pair in it, the types only repeat, and `syn` is kept as it is. A type
   function that calls itself at an argument that grows, `P((a, a))` in `P(a)`,
   never repeats: `unrollings` is how many are left, in all. */
let refined_where_consistent = (ctx: Ctx.t, ana: Typ.t, syn: Typ.t): Typ.t => {
  let unrollings = ref(max_refining_unrollings);
  let rec go =
          (~seen: list((Typ.t, Typ.t)), ctx: Ctx.t, ana: Typ.t, syn: Typ.t)
          : Typ.t =>
    switch (Typ.meet(ctx, ana, syn)) {
    | Some(ty) => ty
    | None =>
      let refine = go(~seen, ctx);
      let under_binders = (form, (ana_tp, ana_body), (syn_tp, syn_body)) =>
        switch (Typ.shared_binders(ctx, ana_tp, ana_body, syn_tp, syn_body)) {
        | Some((tp, ana_body, syn_body)) =>
          form(tp, go(~seen, Typ.bind_apart(ctx, tp), ana_body, syn_body))
          |> Typ.temp
        /* They bind different numbers of variables. */
        | None => syn
        };
      let is_recursive = ty => Option.is_some(Typ.recursive_head(ty));
      let is_application = (ty: Typ.t) =>
        switch (ty.term) {
        | TypParamAp(_) => true
        /* Every other form is none. */
        | _ => false
        };
      let is_seen = (ana, syn) =>
        List.exists(seen, ~f=((ana', syn')) =>
          Typ.fast_equal(ana', ana) && Typ.fast_equal(syn', syn)
        );
      let unapplied = ty => Typ.weak_head_normalize(~apply=false, ctx, ty);
      let by_arguments =
        switch (unapplied(ana).term, unapplied(syn).term) {
        | (TypParamAp(ana_fn, ana_arg), TypParamAp(syn_fn, syn_arg))
            when same_type_function(ctx, ana_fn, syn_fn) =>
          switch (
            List.map2(
              TypDeferral.slots(ana_arg),
              TypDeferral.slots(syn_arg),
              ~f=refine,
            )
          ) {
          | Ok([arg]) =>
            Some(TypParamAp(refine(ana_fn, syn_fn), arg) |> Typ.temp)
          | Ok(args) =>
            Some(
              TypParamAp(refine(ana_fn, syn_fn), TypTuple(args) |> Typ.temp)
              |> Typ.temp,
            )
          | Unequal_lengths => None
          }
        /* Any other two types have no arguments to compare. */
        | _ => None
        };
      switch (by_arguments) {
      | Some(ty) => ty
      | None =>
        let ana_head = Typ.weak_head_normalize(ctx, ana);
        let syn_head = Typ.weak_head_normalize(ctx, syn);
        let refined =
          switch (ana_head.term, syn_head.term) {
          | (TupLabel(ana_label, ana_ty), TupLabel(syn_label, syn_ty)) =>
            switch (Typ.meet(ctx, ana_label, syn_label)) {
            | Some(label) =>
              TupLabel(label, refine(ana_ty, syn_ty)) |> Typ.temp
            | None => syn
            }
          /* A label on one side only is all that conflicts there: it is set
             aside, as match_entries does, and the types are refined. */
          | (_, TupLabel(syn_label, syn_ty)) =>
            TupLabel(syn_label, refine(ana, syn_ty)) |> Typ.temp
          | (TupLabel(_, ana_ty), _) => refine(ana_ty, syn)
          | (Prod(anas), Prod(syns))
              when List.length(anas) == List.length(syns) =>
            /* Paired by label where they share one, as a tuple's entries are,
               and otherwise in order. The result keeps syn's order. */
            let anas =
              LabeledTuple.rearrange(
                Typ.match_tup_label, Typ.match_tup_label, syns, anas, (_, ana) =>
                ana
              );
            Prod(List.map2_exn(anas, syns, ~f=refine)) |> Typ.temp;
          | (Arrow(ana_in, ana_out), Arrow(syn_in, syn_out)) =>
            Arrow(refine(ana_in, syn_in), refine(ana_out, syn_out))
            |> Typ.temp
          | (List(ana_elem), List(syn_elem)) =>
            List(refine(ana_elem, syn_elem)) |> Typ.temp
          | (Sum(ana_ctrs), Sum(syn_ctrs)) =>
            Sum(ConstructorMap.refine(refine, ~ana=ana_ctrs, ~syn=syn_ctrs))
            |> Typ.temp
          | (Poly(ana_tp, ana_body), Poly(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => Poly(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          | (TypAbs(ana_tp, ana_body), TypAbs(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => TypAbs(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          | (Rec(ana_tp, ana_body), Rec(syn_tp, syn_body)) =>
            under_binders(
              (tp, body) => Rec(tp, body),
              (ana_tp, ana_body),
              (syn_tp, syn_body),
            )
          /* A recursive type is its unrolling, whatever form the other type
             has. */
          | (Rec(_) | TypParamAp(_), _)
          | (_, Rec(_) | TypParamAp(_))
              when
                (is_recursive(ana_head) || is_recursive(syn_head))
                && !is_seen(ana_head, syn_head)
                && (
                  !(is_application(ana_head) || is_application(syn_head))
                  || unrollings^ > 0
                ) =>
            if (is_application(ana_head) || is_application(syn_head)) {
              unrollings := unrollings^ - 1;
            };
            switch (Typ.unroll(ctx, ana_head), Typ.unroll(ctx, syn_head)) {
            | (Some(ana_unrolled), Some(syn_unrolled)) =>
              let refined =
                go(
                  ~seen=[(ana_head, syn_head), ...seen],
                  ctx,
                  ana_unrolled,
                  syn_unrolled,
                );
              Typ.fast_equal(refined, syn_unrolled) ? syn : refined;
            /* A type with no unrolling has no parts. */
            | (None, _)
            | (_, None) => syn
            };
          /* Nothing of ana is lost by keeping syn here:
             - Two forms that differ conflict as a whole: no part of one answers
               to a part of the other. Nor do the entries of products of
               different sizes line up, or the arguments of two type functions.
             - Atom, DrvQuoteTy, Label, ExplicitNonlabel, and a Var that is still
               one once normalized have no parts. ProofOf holds an expression,
               which either is the one expected or is not.
             - Unknown meets every type, so it does not get here.
             - Parens, Projector, ProdProjection and ProdExtension are normalized
               away.
             - Two signatures are kept apart whole: each is a module's type as it
               was written.
             - TypTuple is only ever the arguments of an application.
             - A recursive type gets here only where it repeats a pair in `seen`,
               or once there are no `unrollings` left. */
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
              TypAbs(_) |
              TypParamAp(_) |
              TypTuple(_) |
              ProofOf(_) |
              ProdProjection(_) |
              ProdExtension(_) |
              TypeMember(_) |
              Sig(_),
              _,
            ) => syn
          };
        /* By its names where nothing refines it. */
        Typ.fast_equal(refined, syn_head) ? syn : refined;
      };
    };
  go(~seen=[], ctx, ana, syn);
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
      TypAbs(_) |
      TypParamAp(_) |
      TypTuple(_) |
      ProofOf(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      TypeMember(_) |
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
    (~met: option(Typ.t), ty_ana: Typ.t, syn_ty: Typ.t): Message.ok_common => {
  let ana = ana_skip_explicit_nonlabel(ty_ana);
  if (Typ.is_syn_switch(ana)) {
    Message.Syn(syn_ty);
  } else {
    switch (met) {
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
    (~written_size=?, ~met: option(Typ.t), ana: Typ.t, elab_syn_ty: Typ.t)
    : option(Mark.t) =>
  switch (met) {
  | Some(_) => None
  | None =>
    Some(
      Mark.ExpectationMismatch({
        ana: ana_skip_explicit_nonlabel(ana),
        syn: ana_skip_explicit_nonlabel(elab_syn_ty),
        written_size,
      }),
    )
  };

/* The smallest part of the written type `ann` that holds everything in it
   that does not fit `ana`, with the part of ana it was expected to be. Steps
   into parentheses, lists, arrows, labels, tuples whose entries line up,
   sums with the same constructors (order-insensitive) and matching argument
   presence, the arguments of an application of the type function that ana
   applies too, and `rec`, `poly` and `abs` binders (alpha-renaming ana's
   variables to ann's and binding them abstractly), while ann and ana agree in
   form and only one of the parts within does not fit. Written-side type
   variables and aliases, projections, projectors, signatures, proof types, and
   forms that differ are marked whole. None if ann fits ana. ann is read as the
   type it stands for in statics, where an ill-kinded
   or unbound part, which has a mark of its own, is unknown; and
   `_=` entries are read as their types. With `any_kind`, ann may be a type
   function: the callee or an argument of an application. The part comes with
   the context it is written in, where the binders around it are bound. */
let rec misfit_part =
        (~any_kind=false, ctx: Ctx.t, ~ann: Typ.t, ~ana: Typ.t)
        : option((Ctx.t, Typ.t, Typ.t)) => {
  let ana = ana_skip_explicit_nonlabel(ana);
  let ann_ty = TypeDecl.read(~any_kind, ctx, ann);
  switch (Typ.meet(ctx, ann_ty, ana)) {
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
    /* Step into the bodies of two binding forms that bind as many variables:
       ana's are renamed to ann's, whose ids are kept, all at once, as one side
       can have the other's names in another order. ann's are bound abstractly
       in ctx (as Typ.meet does, so Var(t) meets only itself). None, to mark
       the whole, if that would shadow or capture, or if a variable of ana's
       has no name in ann to be read by. */
    let shadows = name =>
      Option.is_some(Ctx.lookup_tvar(ctx, name))
      || Ctx.is_base_typ(TyVar.of_written(TyVar.written(name)));
    let under_binders =
        (~typ_kind=TypKind.Type, (ann_tp, ann_body), (ana_tp, ana_body)) => {
      let free_in_ana = (~bound, name) =>
        List.mem(Typ.free_vars(~bound, ana_body), name, ~equal=TyVar.equal);
      let readable = ((ann_b, ana_b)) =>
        switch (TPat.tyvar_of_utpat(ann_b), TPat.tyvar_of_utpat(ana_b)) {
        | (Some(ann_name), _) =>
          !shadows(ann_name)
          && !free_in_ana(~bound=TPat.tyvars_of(ana_tp), ann_name)
        | (None, Some(ana_name)) => !free_in_ana(~bound=[], ana_name)
        | (None, None) => true
        };
      switch (List.zip(TPat.binders_of(ann_tp), TPat.binders_of(ana_tp))) {
      | Ok(pairs) when List.for_all(pairs, ~f=readable) =>
        let (names, renamed) =
          List.filter_map(pairs, ~f=((ann_b, ana_b)) =>
            switch (TPat.tyvar_of_utpat(ann_b), TPat.tyvar_of_utpat(ana_b)) {
            | (Some(name), Some(_)) =>
              Some(((Var(name): Typ.term) |> Typ.temp, ana_b))
            | (None, _)
            | (_, None) => None
            }
          )
          |> List.unzip;
        let ctx =
          List.fold(TPat.binders_of(ann_tp), ~init=ctx, ~f=(ctx, tp) =>
            switch (TPat.tyvar_of_utpat(tp)) {
            | Some(name) =>
              Typ.bind_named(ctx, ~name, ~typ_kind, tp, Abstract)
            | None => ctx
            }
          );
        misfit_part(
          ~any_kind,
          ctx,
          ~ann=ann_body,
          ~ana=Typ.subst_many(names, renamed, ana_body),
        );
      | Ok(_)
      | Unequal_lengths => None
      };
    };
    /* Step into the callee and the arguments of an application, as only that
       of one type function can fail to fit by them. */
    let in_application = (ann_fn, ann_arg) =>
      switch (Typ.weak_head_normalize(~apply=false, ctx, ana).term) {
      | TypParamAp(ana_fn, ana_arg)
          when
            same_type_function(ctx, ann_fn, ana_fn)
            && !TypDeferral.has_deferral(ann_arg)
            && !TypDeferral.has_deferral(ana_arg) =>
        let go = (ann, ana) => misfit_part(~any_kind=true, ctx, ~ann, ~ana);
        switch (
          List.map2(
            TypDeferral.slots(ann_arg),
            TypDeferral.slots(ana_arg),
            ~f=go,
          )
        ) {
        | Ok(parts) => only([go(ann_fn, ana_fn), ...parts])
        | Unequal_lengths => None
        };
      /* Only an application has arguments. */
      | _ => None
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
      | (TypParamAp(ann_fn, ann_arg), _) => in_application(ann_fn, ann_arg)
      | (Rec(ann_tp, ann_body), Rec(ana_tp, ana_body)) =>
        under_binders(
          ~typ_kind=Kinding.kind_of_typ(ctx, ann),
          (ann_tp, ann_body),
          (ana_tp, ana_body),
        )
      | (Poly(ann_tp, ann_body), Poly(ana_tp, ana_body))
      | (TypAbs(ann_tp, ann_body), TypAbs(ana_tp, ana_body)) =>
        under_binders((ann_tp, ann_body), (ana_tp, ana_body))
      /* Forms that differ, and written-side type variables/aliases,
         projections/extensions, projectors, signatures, and proof types, are
         marked whole. A TypTuple is only ever the arguments of an
         application. */
      | (
          List(_) | Arrow(_) | TupLabel(_) | Prod(_) | Sum(_) | Rec(_) | Poly(_) |
          TypAbs(_) |
          TypTuple(_) |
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
          TypeMember(_) |
          Sig(_),
          _,
        ) =>
        None
      };
    Some(Option.value(within, ~default=(ctx, ann, ana)));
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
    Option.to_list(misfit_part(ctx, ~ann, ~ana)) @ [(ctx, ann, ana)];
  switch (
    List.find_map(candidates, ~f=((ctx, part, ana)) =>
      append_mark_typ(
        m,
        part,
        [
          ExpectationMismatch({
            ana,
            syn:
              Typ.strip_wrappers(part)
              |> TypeDecl.read(~any_kind=true, ctx)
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
let prepend_pat_mark = (info: Info.pat, mark: Mark.t): Info.pat => {
  let marks = [mark, ...info.marks];
  let constraint_ =
    switch (info.constraint_) {
    | Coverage.Constraint.Hole(_) => info.constraint_
    | _ => Coverage.Constraint.Hole(Some(info.constraint_))
    };
  {
    ...info,
    marks,
    message: Message.Pat(Message.Default),
    constraint_,
  };
};

/* `ty`, a type of `ctx`, as elaboration embeds it in a term: in a cast or
   an ascription, on a function or a constructor, as a type argument.

   INVARIANT: a type embedded in an elaborated term means the same in the
   empty context. Evaluation reads types there, so a type name it meets is
   one it can never resolve, and a cast to it is stuck. So every name of an
   alias is resolved here, the predefined ones (`Option`, `JSON`) too, which
   evaluation does not know either. The names left are the type variables of
   the `typfun`s around the term, for which evaluation substitutes, and
   those the type binds itself. A type a module hides is unknown: there is no
   module to name it by when the program runs.

   Every rule that puts a type into an elaborated term does it through this
   function. The types statics records beside the term (`elab_syn_ty`) are
   read in `ctx` and keep their names. */
let embedded_typ = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  Typ.erase_hidden(ctx, ty);

let elab_ascription_salt = "elab-ascription";

/* `d` cast to `ty`, shown as `shown` makes of it. The cast's id derives from
   `d`'s. */
let cast =
    (~shown: Typ.t => Typ.t=Fn.id, ctx: Ctx.t, d: Exp.t, ty: Typ.t): Exp.t => {
  let ty = embedded_typ(ctx, ty) |> shown |> Typ.all_ids_temp;
  IdTagged.derived(
    ~salt=elab_ascription_salt,
    Exp.rep_id(d),
    Asc(d, ty): Exp.term,
  );
};

/* `d`, of type `t`, cast to `ty` unless the two are equal up to aliases. */
let cast_unless_equal = (ctx: Ctx.t, d: Exp.t, t: Typ.t, ty: Typ.t): Exp.t =>
  /* Settle the common case before resolving anything: equal types need no
     ascription, and comparing normalized forms expands every alias on both
     sides first. */
  if (Typ.fast_equal(ty, t) || Typ.equal_up_to_aliases(ctx, ty, t)) {
    d;
  } else {
    cast(ctx, d, ty);
  };

/* `d`, of type `t`, cast to `t'` if there is one, except to the internal `?`. */
let ascribe = (ctx: Ctx.t, d: Exp.t, t: Typ.t, t': option(Typ.t)) => {
  switch (t') {
  | Some({ term: Unknown(Internal), _ })
  | None => d
  | Some(ty) => cast_unless_equal(ctx, d, t, ty)
  };
};

/* `d`, of type `t`, cast to the signature it is coerced to. Where that hides
   a type, whoever uses the module may give it a value of any type for the
   hidden one, so its members are cast to the definitions first, even if they
   have those types already. */
let coerced =
    (ctx: Ctx.t, d: Exp.t, t: Typ.t, { filled, ty }: Typ.coercion): Exp.t =>
  Typ.equal_up_to_aliases(ctx, filled, ty)
    ? cast_unless_equal(ctx, d, t, ty)
    : cast(~shown=Typ.mark_hidden(ctx, ~hidden_by=ty), ctx, d, filled)
      |> cast(ctx, _, ty);

/* The constructor that an elaborated term is, at type arguments or not. */
let rec constructor_name = (d: Exp.t): option(Constructor.t) =>
  switch (d.term) {
  | Constructor(c, _) => Some(c)
  | TypAp(d, _)
  | Asc(d, _)
  | Parens(d)
  | Projector(_, d) => constructor_name(d)
  /* Any other form is another term. */
  | _ => None
  };

/* A constructor `d` of type [ty] that is not applied where it stands, as the
   function that it is: `fun x : ty_in -> C(x)`, named C, under a `typfun` for a
   `poly`. Any other term, and a constructor without an argument, is itself.

   A constructor holds its argument as it is, and evaluation does not look at
   it. So a constructor is only elaborated where it is applied, and there statics
   casts the argument to what it takes. By a name, in a list, given its arguments
   in part or cast to any type, it is a function like others, which looks at its
   argument by its pattern. */
let constructor_as_function = (ctx: Ctx.t, d: Exp.t, ty: Typ.t): Exp.t => {
  let derived = (salt, term: Exp.term) =>
    IdTagged.derived(~salt, Exp.rep_id(d), term);
  let name = constructor_name(d);
  let rec go = (d: Exp.t, ty: Typ.t): option(Exp.term) =>
    switch (ty.term) {
    | Arrow(ty_in, _) =>
      let var: Pat.t =
        IdTagged.derived(
          ~salt="ctr-pat",
          Exp.rep_id(d),
          Var("x"): Pat.term,
        );
      let pat =
        switch (ty_in.term) {
        | Unknown(_) => var
        /* The function casts its argument to any other type. */
        | _ =>
          IdTagged.derived(
            ~salt="ctr-pat-type",
            Exp.rep_id(d),
            Asc(var, ty_in): Pat.term,
          )
        };
      let body =
        derived("ctr-ap", Ap(Forward, d, derived("ctr-var", Var("x"))));
      Some(Fun(pat, body, Some(ty_in), name));
    | Poly(tp, body) =>
      let args =
        List.map(TPat.binders_of(tp), ~f=b =>
          switch (TPat.tyvar_of_utpat(b)) {
          | Some(x) => Var(x) |> Typ.temp
          | None => Unknown(Internal) |> Typ.temp
          }
        );
      let applied =
        derived(
          "ctr-typ-ap",
          TypAp(
            d,
            switch (args) {
            | [arg] => arg
            | args => TypTuple(args) |> Typ.temp
            },
          ),
        );
      let body = go(applied, body);
      Some(
        TypFun(
          tp,
          switch (body) {
          | Some(body) => derived("ctr-typ-body", body)
          | None => applied
          },
          name,
        ),
      );
    /* It takes no argument. */
    | _ => None
    };
  if (Option.is_some(name)) {
    let (term, rewrap) = Exp.unwrap(d);
    let inner = derived("ctr", term);
    switch (go(inner, embedded_typ(ctx, ty) |> Typ.all_ids_temp)) {
    | Some(term) => term |> rewrap
    | None => d
    };
  } else {
    d;
  };
};

/* A pattern `p` whose value is first cast to [ty]. */
let ascribe_pat = (ctx: Ctx.t, p: Pat.t, ty: Typ.t): Pat.t =>
  IdTagged.derived(
    ~salt=elab_ascription_salt,
    Pat.rep_id(p),
    Asc(p, embedded_typ(ctx, ty) |> Typ.all_ids_temp): Pat.term,
  );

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
      ~cls: Cls.t=?,
      ~mark_mismatch: bool=?,
      ~refined_by_ana: bool=?,
      ~written_size: int=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
