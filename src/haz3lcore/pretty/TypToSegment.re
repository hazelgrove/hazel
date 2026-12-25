open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
};

let prepare =
    (
      ~as_shown=false,
      ~settings: ExpToSegment.Settings.t,
      ~ctx as ctx_opt: option(Ctx.t)=?,
      typ: Typ.t,
    ) => {
  let ctx = Option.value(ctx_opt, ~default=ExpToSegment.in_scope_everywhere);
  /* Applying a type function can leave an implicit `poly` outermost, and
     substituting `?` into an unlabeled tuple entry introduces `(?)`, so
     both follow `as_displayed`. */
  let shown =
    switch (
      ImplicitQuantification.display(
        ~hide=!settings.show_implicit_quantifiers && Option.is_some(ctx_opt),
        ctx,
        Naming.called_applied(ctx, typ),
      )
    ) {
    | Hidden(_, typ)
    | Shown(typ, _) => typ
    };
  let (typ, _) =
    (as_shown ? Typ.as_shown(shown) : shown)
    |> Typ.cut_to_show
    |> Typ.forget_tokens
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
    (~settings: ExpToSegment.Settings.t, ~ctx=?, typ: Typ.t): Base.segment =>
  prepare(~settings, ~ctx?, typ) |> apart |> to_segment;

let typ_to_segment_for_view =
    (~settings: ExpToSegment.Settings.t, ~ctx=?, typ: Typ.t): Base.segment =>
  prepare(~as_shown=true, ~settings, ~ctx?, typ) |> apart |> to_segment;

let typ_to_segment_shown =
    (
      ~settings: ExpToSegment.Settings.t,
      ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
      typ: Typ.t,
    )
    : (Base.segment, Id.Map.t(Typ.shown_var)) => {
  let (typ, shown) = show(typ);
  (to_segment(prepare(~as_shown=true, ~settings, typ)), shown);
};

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) => {
  /* Called by its names first, as what has a name need not be cut. */
  let displayed = ty =>
    Typ.as_shown(
      Naming.called_applied(
        Option.value(ctx, ~default=ExpToSegment.in_scope_everywhere),
        ty,
      ),
    );
  let (typ, against) =
    Typ.cut_to_compare(displayed(typ), displayed(against));
  let prepared = prepare(~settings, ~ctx?, typ);
  let against = prepare(~settings, ~ctx?, against);
  (to_segment(apart(prepared)), diff_ids(~ctx?, ~against, prepared));
};
