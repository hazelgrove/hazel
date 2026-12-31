open Language;

type t = {
  typ: Typ.t,
  written: Typ.t,
  settings: ExpToSegment.Settings.t,
};

let prepare =
    (
      ~as_shown=false,
      ~already_paren=false,
      ~settings: ExpToSegment.Settings.t,
      ~ctx as ctx_opt: option(Ctx.t)=?,
      typ: Typ.t,
    ) => {
  /* Applying a type function can leave an implicit `poly` outermost, and
     substituting `?` into an unlabeled tuple entry introduces `(?)`, so
     both follow `as_displayed`. */
  let shown =
    switch (ctx_opt) {
    | Some(ctx) =>
      let called = Naming.called_applied(ctx, typ);
      settings.show_implicit_quantifiers
        ? Typ.as_displayed(called)
        : ImplicitQuantification.to_read_back(ctx, called);
    /* [show] has already chosen names in the caller's scope and opened
       signatures for display. Do not read them again in builtin scope. */
    | None => Typ.as_displayed(typ)
    };
  let typ =
    (as_shown ? Typ.as_shown(shown) : shown)
    |> Typ.cut_to_show
    |> Typ.forget_tokens
    /* [show] already chose the spelling and tag of each occurrence.
       Otherwise keep sibling references until all names are chosen.
       A name may need binding outside the signature, before grouping. */
    |> (t => Option.is_some(ctx_opt) ? Typ.written_apart(t) : t);
  /* [finish] knows the parentheses added for grouping by their ids, which
     [written] lacks. So ids are made distinct before any are added. */
  let (written, _) =
    (
      settings.hide_fixpoints
        ? Typ.map_term(
            ~f_exp=
              (continue, e) =>
                ExpToSegment.hide_matching_fixpoint(continue(e)),
            typ,
          )
        : typ
    )
    |> Typ.uniquify_ids;
  let typ =
    written
    |> ExpToSegment.parenthesize_typ(
         ~already_paren,
         ~parenthesization=settings.parenthesization,
         ~show_filters=settings.show_filters,
         ~show_ascriptions=settings.show_ascriptions,
       )
    |> PadIds.pad_typ_ids;
  {
    typ,
    written,
    settings,
  };
};

let to_segment = ({ typ, written, settings }) =>
  ExpToSegment.typ_to_pretty(~settings, typ)
  |> PrettySegment.select
  |> ExpToSegment.finish(~settings, ~written=Typ(written), Typ(typ))
  |> ExpToSegment.uniquify_repeated_pieces;

let diff_ids = (~ctx: Ctx.t, ~against: t, t: t) =>
  Typ.diff(~ctx, against.typ, t.typ) |> Id.Set.of_list;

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
          /* map_term visits the name as a Var. The application tile
             needs its own id on the variant, beside the name's. */
          switch (ty.term) {
          | Sum(variants) =>
            List.iter(
              ~f=
                fun
                | ConstructorMap.Variant(_, { ids: [], _ }, _)
                | Variant(_, { ids: [_], _ }, Some(_)) => ok := false
                | Variant(_, _, _)
                | BadEntry(_) => (),
              variants,
            )
          | _ => ()
          };
          cont(ty);
        },
      typ,
    );
  ok^;
};

let typ_to_segment =
    (~settings: ExpToSegment.Settings.t, ~ctx: Ctx.t, typ: Typ.t)
    : Base.segment =>
  prepare(~settings, ~ctx, typ) |> to_segment;

let typ_to_segment_for_view =
    (~settings: ExpToSegment.Settings.t, ~ctx: Ctx.t, typ: Typ.t)
    : Base.segment =>
  prepare(~as_shown=true, ~settings, ~ctx, typ) |> to_segment;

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
  /* The tagged view has opened sibling references to their names.
     Compare the static type with the same references opened. */
  let ids =
    Option.value_map(
      against,
      ~default=Id.Set.empty,
      ~f=((ctx, against)) => {
        let against = Typ.members_as_written(against);
        diff_ids(
          ~ctx,
          ~against=prepare(~as_shown=true, ~settings, against),
          prepared,
        );
      },
    );
  (to_segment(prepared), shown, ids);
};

let typ_to_segment_with_diff_ids =
    (
      ~settings: ExpToSegment.Settings.t,
      ~ctx: Ctx.t,
      ~against: Typ.t,
      typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) => {
  let prepared = prepare(~as_shown=true, ~settings, ~ctx, typ);
  let against = prepare(~as_shown=true, ~settings, ~ctx, against);
  (to_segment(prepared), diff_ids(~ctx, ~against, prepared));
};

let typ_to_segment_shown = (~settings, ~show, typ) => {
  let (segment, shown, _) =
    shown_with_diff_ids(~against=None, ~settings, ~show, typ);
  (segment, shown);
};

let named_to_segment = (~already_paren=false, ~settings, ty) =>
  prepare(~settings, ~already_paren, ty) |> to_segment;
