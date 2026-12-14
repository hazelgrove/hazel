open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;

let settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

let relabel = (typ: Typ.t): (Typ.t, Id.Map.t(list(Id.t))) => {
  let stamps = ref(Id.Map.empty);
  let f = (continue, node: Typ.t) => {
    let ids =
      List.init(Haz3lcore.PadIds.necessary_ids(node), ~f=_ => Id.mk());
    stamps :=
      List.fold(ids, ~init=stamps^, ~f=(acc, id) =>
        Id.Map.set(acc, ~key=id, ~data=IdTagged.ids(node))
      );
    continue({
      ...node,
      annotation: {
        ...node.annotation,
        ids,
      },
    });
  };
  let typ = Typ.map_term(~f_typ=f, typ);
  (typ, stamps^);
};

let held_tint = (globals: Globals.t, stamps: list(Id.t)): option(int) => {
  let sources = globals.type_sources_of(stamps);
  List.find_map(globals.type_sources.held, ~f=(h: Globals.TypeSources.held) =>
    List.mem(sources, h.source, ~equal=Id.equal) ? Some(h.tint) : None
  );
};

let source_attrs =
    (
      ~globals: Globals.t,
      ~definition: option(Id.t),
      ~binder: option(Id.t),
      stamps: list(Id.t),
    )
    : list(Attr.t) => {
  let tint =
    switch (held_tint(globals, stamps)) {
    | Some(tint) => [
        "type-source-held",
        "type-source-" ++ Globals.TypeSources.tint_name(tint),
      ]
    | None => []
    };
  [
    clss(["type-source", ...tint]),
    Attr.on_contextmenu(evt =>
      Effect.Many([
        Effect.Stop_propagation,
        Effect.Prevent_default,
        globals.inject_global(
          OpenTypeSourceMenu(
            Float.of_int(evt##.clientX),
            Float.of_int(evt##.clientY),
            stamps,
            definition,
            binder,
          ),
        ),
      ])
    ),
    Attr.on_click(_ =>
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(ToggleTypeSource(stamps)),
      ])
    ),
  ];
};

let view =
    (~globals: Globals.t, ~ctx: Ctx.t, ~together=?, ~binder=?, typ: Typ.t)
    : Node.t => {
  let tys = Option.value(together, ~default=[typ]);
  let (typ, stamps) = relabel(typ);
  let (segment, vars) =
    Haz3lcore.TypToSegment.typ_to_segment_shown(
      ~settings,
      ~show=Typ.show_vars_in(~ctx, tys),
      typ,
    );
  let link = site => [
    Attr.class_("binding-link"),
    Attr.on_click(_ =>
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(JumpToTileInActiveEditor(site)),
      ])
    ),
  ];
  let after_tag = tag => [span_c("binder-tag", [text(tag)])];
  let sources = tile =>
    switch (Id.Map.find(stamps, tile)) {
    | Some(stamps)
        when
          !globals.inert_type_sources
          && !List.is_empty(Typ.valid_ids(stamps)) =>
      Some(Typ.valid_ids(stamps))
    | _ => None
    };
  let extras = (tile: Id.t): option(Code.extras) =>
    switch (Id.Map.find(vars, tile), sources(tile)) {
    | (Some({site: None, tag: None, _}) | None, None) => None
    | (Some({site: None, tag: None, _}) | None, Some(stamps)) =>
      Some({
        attrs: source_attrs(~globals, ~definition=None, ~binder, stamps),
        after: [],
      })
    | (Some({site, tag, _}), None) =>
      Some({
        attrs: Option.value_map(site, ~default=[], ~f=link),
        after: Option.value_map(tag, ~default=[], ~f=after_tag),
      })
    | (Some({site, tag, _}), Some(stamps)) =>
      Some({
        attrs: source_attrs(~globals, ~definition=site, ~binder, stamps),
        after: Option.value_map(tag, ~default=[], ~f=after_tag),
      })
    };
  CodeViewable.view_segment(~extras, ~globals, segment);
};
