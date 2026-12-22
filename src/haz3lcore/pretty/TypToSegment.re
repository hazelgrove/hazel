open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
};

/* True when [def], stripped of transparent wrappers, is a `rec` type. */
let is_rec_def = (def: Typ.t): bool =>
  switch (Typ.term_of(Typ.strip_wrappers(def))) {
  | Rec(_) => true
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
  | Poly(_)
  | ProofOf(_)
  | Parens(_)
  | Projector(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* The latest type variable in [ctx] bound under [written]. */
let lookup_written = (ctx: Ctx.t, written: string): option(TyVar.t) =>
  List.find_map(
    ctx.entries,
    ~f=
      fun
      | Ctx.TVarEntry({ name, _ })
          when String.equal(TyVar.written(name), written) =>
        Some(name)
      | TVarEntry(_)
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => None,
  );

/* Finds a type alias in [ctx] whose definition equals the recursive type [t]
 * up to alpha equivalence. Prefers [tp]'s own binder name (matching even if
 * shadowed, so it stays consistent with `Var` references to that alias),
 * then an unshadowed alias with the same written name, then any other
 * unshadowed alias in [ctx]. */
let find_rec_alias = (ctx: Ctx.t, tp: TPat.t, t: Typ.t): option(TyVar.t) => {
  let matches = (def: Typ.t) => is_rec_def(def) && Typ.fast_equal(def, t);
  let lookup = (name: TyVar.t) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | Some(Singleton(def)) when matches(def) => Some(name)
    | Some(Singleton(_) | Abstract)
    | None => None
    };
  let by_binder =
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) =>
      switch (lookup(name)) {
      | Some(_) as found => found
      | None =>
        switch (lookup_written(ctx, TyVar.written(name))) {
        | Some(latest) when !TyVar.equal(latest, name) => lookup(latest)
        | Some(_)
        | None => None
        }
      }
    | None => None
    };
  switch (by_binder) {
  | Some(_) => by_binder
  | None =>
    List.find_map(
      Ctx.filter_shadowed(ctx).entries,
      ~f=
        fun
        | Ctx.TVarEntry({ name, kind: Singleton(def), _ }) when matches(def) =>
          Some(name)
        | TVarEntry(_)
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => None,
    )
  };
};

/* Extends [ctx] with [tp] as an abstract binder so recursive types inside
 * its scope do not abbreviate to an outer alias that [tp] shadows. */
let bind_rec_scope = (ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  switch (TPat.tyvar_of_utpat(tp)) {
  | Some(name) => Typ.bind_named(ctx, ~name, tp, Abstract)
  | None => ctx
  };

/* Replaces each `rec X -> ...` with the name of a type alias in scope in
 * [ctx] that stands for that exact type (equal up to alpha), so type
 * printers show a recursive alias by name (`(Int, List) -> List`) rather
 * than unrolled, while keeping hand-written or out-of-scope `rec` types in
 * full. For printing only. */
let rec abstract_rec_types = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, ty) => {
        let (term, rewrap) = Typ.unwrap(ty);
        switch (term) {
        | Rec(tp, body) =>
          switch (find_rec_alias(ctx, tp, ty)) {
          | Some(alias) => Var(alias) |> rewrap
          | None =>
            let body' = abstract_rec_types(bind_rec_scope(ctx, tp), body);
            let ty' = Rec(tp, body') |> rewrap;
            switch (find_rec_alias(ctx, tp, ty')) {
            | Some(alias) => Var(alias) |> rewrap
            | None => ty'
            };
          }
        | Poly(tp, body) =>
          Poly(tp, abstract_rec_types(bind_rec_scope(ctx, tp), body))
          |> rewrap
        | Sig(items) => Sig(abstract_rec_types_in_sig(ctx, items)) |> rewrap
        | ProofOf(_)
        | Var(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | ExplicitNonlabel
        | Label(_) => ty
        | Unknown(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | TupLabel(_)
        | Parens(_)
        | Projector(_)
        | ProdProjection(_)
        | ProdExtension(_) => continue(ty)
        };
      },
    ty,
  )
and abstract_rec_types_in_sig =
    (ctx: Ctx.t, items: list(TermBase.Sig.t)): list(TermBase.Sig.t) => {
  let ctx =
    List.fold(items, ~init=ctx, ~f=(ctx, item: TermBase.Sig.t) =>
      switch (item.term) {
      | SigType(tp, _) => bind_rec_scope(ctx, tp)
      | SigLet(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => ctx
      }
    );
  List.map(
    items,
    ~f=TermBase.Sig.map_term(~f_typ=(_, ty) => abstract_rec_types(ctx, ty)),
  );
};

/* Like [abstract_rec_types], except that an outermost `rec` is kept whole
 * (with recursive types in its body abstracted under its binder). Used when
 * showing what a type alias is equal to (`List is equal to rec List -> ...`
 * or `List :: rec List -> ...`), which would otherwise collapse to `List`. */
let rec abstract_inner_rec_types = (ctx: Ctx.t, t: Typ.t): Typ.t =>
  switch (t.term) {
  | Rec(tp, body) => {
      ...t,
      term: Rec(tp, abstract_rec_types(bind_rec_scope(ctx, tp), body)),
    }
  | Parens(inner) => {
      ...t,
      term: Parens(abstract_inner_rec_types(ctx, inner)),
    }
  | Projector(data, inner) => {
      ...t,
      term: Projector(data, abstract_inner_rec_types(ctx, inner)),
    }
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
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => abstract_rec_types(ctx, t)
  };

let abbreviate =
    (~ctx: option(Ctx.t)=?, ~keep_outer_rec=false, typ: Typ.t): Typ.t =>
  switch (ctx) {
  | None => typ
  | Some(ctx) =>
    keep_outer_rec
      ? abstract_inner_rec_types(ctx, typ) : abstract_rec_types(ctx, typ)
  };

let prepare = (~settings: ExpToSegment.Settings.t, typ: Typ.t) => {
  let (typ, _) =
    typ
    |> Typ.forget_tokens
    |> Typ.desugar_sig(Ctx.empty)
    |> ExpToSegment.parenthesize_typ(
         ~parenthesization=settings.parenthesization,
         ~show_filters=settings.show_filters,
         ~show_ascriptions=settings.show_ascriptions,
       )
    |> PadIds.pad_typ_ids
    |> Typ.uniquify_ids;
  {
    typ,
    settings,
  };
};

let to_segment = ({ typ, settings }) =>
  ExpToSegment.typ_to_pretty(~settings, typ)
  |> PrettySegment.select
  |> ExpToSegment.strip_if_incomplete(Typ(typ))
  |> ExpToSegment.uniquify_repeated_tiles;

let diff_ids = (~ctx=?, ~against: t, t: t) =>
  Typ.diff(~ctx?, against.typ, t.typ) |> Id.Set.of_list;

let ids_sufficient = (~settings: ExpToSegment.Settings.t, typ: Typ.t) => {
  let { typ, _ } = prepare(~settings, typ);
  let ok = ref(true);
  let _ =
    Typ.map_term(
      ~f_typ=
        (cont, ty) => {
          if (List.length(ty.annotation.ids) < PadIds.necessary_ids(ty)) {
            ok := false;
          };
          cont(ty);
        },
      typ,
    );
  ok^;
};

/* Shown with no context to tell renamings apart, a type prints them apart. */
let apart = (prepared: t): t => {
  ...prepared,
  typ: Typ.written_apart(prepared.typ),
};

let typ_to_segment =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~keep_outer_rec=false,
      typ: Typ.t,
    )
    : Base.segment =>
  typ
  |> abbreviate(~ctx?, ~keep_outer_rec)
  |> prepare(~settings)
  |> apart
  |> to_segment;

let typ_to_segment_shown =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~keep_outer_rec=false,
      ~together: option(list(Typ.t))=?,
      typ: Typ.t,
    )
    : (Base.segment, Id.Map.t(Typ.shown_var)) => {
  let abbr = abbreviate(~ctx?, ~keep_outer_rec);
  let typ = abbr(typ);
  let tys =
    Option.value_map(together, ~default=[typ], ~f=List.map(~f=abbr));
  let (typ, shown) = Typ.show_vars_in(~ctx?, tys, typ);
  (to_segment(prepare(~settings, typ)), shown);
};

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) => {
  let abbr = abbreviate(~ctx?);
  let prepared = prepare(~settings, abbr(typ));
  let against = prepare(~settings, abbr(against));
  (to_segment(apart(prepared)), diff_ids(~ctx?, ~against, prepared));
};
