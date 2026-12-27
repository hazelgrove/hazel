open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
};

let prepare =
    (
      ~as_shown=false,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      typ: Typ.t,
    ) => {
  /* Applying a type function can leave an implicit `poly` outermost, and
     substituting `?` into an unlabeled tuple entry introduces `(?)`, so
     both follow `as_displayed`. */
  let shown =
    switch (ctx) {
    | Some(ctx) when !settings.show_implicit_quantifiers =>
      ImplicitQuantification.to_read_back(ctx, typ)
    | Some(_)
    | None => Typ.as_displayed(typ)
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

let shown_with_diff_ids =
    (
      ~against: option((Ctx.t, Typ.t)),
      ~settings: ExpToSegment.Settings.t,
      ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
      typ: Typ.t,
    )
    : (Base.segment, Id.Map.t(Typ.shown_var), Id.Set.t) => {
  let (typ, shown) = show(typ);
  let prepared = prepare(~as_shown=true, ~settings, typ);
  let ids =
    Option.value_map(against, ~default=Id.Set.empty, ~f=((ctx, against)) =>
      diff_ids(
        ~ctx,
        ~against=prepare(~as_shown=true, ~settings, against),
        prepared,
      )
    );
  (to_segment(prepared), shown, ids);
};

let typ_to_segment_shown = (~settings, ~show, typ) => {
  let (segment, shown, _) =
    shown_with_diff_ids(~against=None, ~settings, ~show, typ);
  (segment, shown);
};

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) => {
  let prepared = prepare(~as_shown=true, ~settings, ~ctx?, typ);
  let against = prepare(~as_shown=true, ~settings, ~ctx?, against);
  (to_segment(apart(prepared)), diff_ids(~ctx?, ~against, prepared));
};
