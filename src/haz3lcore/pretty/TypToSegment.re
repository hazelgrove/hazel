open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
};

let prepare =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx=ExpToSegment.in_scope_everywhere,
      typ: Typ.t,
    ) => {
  let (typ, _) =
    typ
    |> Naming.called_applied(ctx)
    |> Typ.apply_written_abs
    |> Typ.forget_tokens
    /* A fold is how the editor shows a written type: a type shown in the
       inspector or a message is the one it hides (#2177) */
    |> Typ.forget_projectors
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

let typ_to_segment_shown =
    (
      ~settings: ExpToSegment.Settings.t,
      ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
      typ: Typ.t,
    )
    : (Base.segment, Id.Map.t(Typ.shown_var)) => {
  let (typ, shown) = show(typ);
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
  let prepared = prepare(~settings, ~ctx?, typ);
  let against = prepare(~settings, ~ctx?, against);
  (to_segment(apart(prepared)), diff_ids(~ctx?, ~against, prepared));
};
