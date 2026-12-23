open Language;

type t = {
  typ: Typ.t,
  settings: ExpToSegment.Settings.t,
};

/* [typ] as called where it is shown (Naming), in the form it prints in. */
let prepare = (~settings: ExpToSegment.Settings.t, typ: Typ.t) => {
  let (typ, _) =
    typ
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

/* With what is in scope everywhere, the builtins, and nothing to tell renamings
   apart by: they print apart. */
let nowhere = (~settings, typ: Typ.t): t => {
  let prepared =
    prepare(
      ~settings,
      Naming.called_here(ExpToSegment.in_scope_everywhere, typ),
    );
  {
    ...prepared,
    typ: Typ.written_apart(prepared.typ),
  };
};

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

/* [segment] with each tag in the token of its variable */
let tagged =
    ((segment: Base.segment, shown: Id.Map.t(Typ.shown_var))): Base.segment =>
  ZipperBase.MapPiece.of_segment(
    fun
    | Tile(t) as piece =>
      switch (Id.Map.find(shown, t.id)) {
      | Some({ written, tag: Some(tag), _ }) =>
        let (form, sort) = Form.classify_label(t.sort, [written ++ tag]);
        [
          Tile({
            ...t,
            form,
            sort,
          }),
        ];
      | Some({ tag: None, _ })
      | None => [piece]
      }
    | (Grout(_) | Secondary(_) | Projector(_)) as piece => [piece],
    segment,
  );

let typ_to_segment_tagged = (~settings, ~show, typ: Typ.t): Base.segment =>
  tagged(typ_to_segment_shown(~settings, ~show, typ));

let typ_to_segment =
    (~settings: ExpToSegment.Settings.t, ~ctx=?, typ: Typ.t): Base.segment =>
  switch (ctx) {
  | None => to_segment(nowhere(~settings, typ))
  | Some(ctx) =>
    typ_to_segment_tagged(~settings, ~show=Naming.show(~ctx, [typ]), typ)
  };

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Ctx.t)=?,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) =>
  switch (ctx) {
  | None =>
    let prepared = nowhere(~settings, typ);
    (
      to_segment(prepared),
      diff_ids(~against=nowhere(~settings, against), prepared),
    );
  | Some(ctx) =>
    let (typ, shown) = Naming.show(~ctx, [typ], typ);
    let prepared = prepare(~settings, typ);
    let against = prepare(~settings, Naming.called_here(ctx, against));
    (
      tagged((to_segment(prepared), shown)),
      diff_ids(~ctx, ~against, prepared),
    );
  };
