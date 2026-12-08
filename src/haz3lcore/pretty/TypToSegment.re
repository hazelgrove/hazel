open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
  /* For each id preparing minted for a repeated node, the id it replaces */
  replaced: Id.Map.t(Id.t),
};

let prepare = (~settings: ExpToSegment.Settings.t, typ: Typ.t) => {
  let (typ, replaced) =
    typ
    |> Typ.forget_tokens
    |> Typ.desugar_sig(Ctx.empty)
    |> ExpToSegment.parenthesize_typ(
         ~parenthesization=settings.parenthesization,
         ~show_filters=settings.show_filters,
         ~show_ascriptions=settings.show_ascriptions,
       )
    |> PadIds.pad_typ_ids
    |> ExpToSegment.uniquify_typ_ids;
  {
    typ,
    settings,
    replaced,
  };
};

let to_segment = ({typ, settings, _}) =>
  ExpToSegment.typ_to_pretty(~settings, typ)
  |> PrettySegment.select
  |> ExpToSegment.strip_if_incomplete(Typ(typ))
  |> ExpToSegment.uniquify_repeated_tiles;

let diff_ids = (~ctx=?, ~against: t, t: t) =>
  Typ.diff(~ctx?, against.typ, t.typ) |> Id.Set.of_list;

let ids_sufficient = (~settings: ExpToSegment.Settings.t, typ: Typ.t) => {
  let {typ, _} = prepare(~settings, typ);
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
    (~settings: ExpToSegment.Settings.t, typ: Typ.t): Base.segment =>
  prepare(~settings, typ) |> apart |> to_segment;

let typ_to_segment_shown =
    (
      ~settings: ExpToSegment.Settings.t,
      ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
      typ: Typ.t,
    )
    : (Base.segment, Id.Map.t(Typ.shown_var)) => {
  let (typ, shown) = show(typ);
  let prepared = prepare(~settings, typ);
  let printed =
    Id.Map.fold(
      (minted, id, printed) =>
        switch (Id.Map.find_opt(id, shown)) {
        | Some(var) => Id.Map.add(minted, var, printed)
        | None => printed
        },
      prepared.replaced,
      shown,
    );
  (to_segment(prepared), printed);
};

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) => {
  let prepared = prepare(~settings, typ);
  let against = prepare(~settings, against);
  (to_segment(apart(prepared)), diff_ids(~ctx?, ~against, prepared));
};
