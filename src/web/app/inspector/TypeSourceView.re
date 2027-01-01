open Virtual_dom.Vdom;
open Util.WebUtil;
open Language;

let relabel = (typ: Typ.t): (Typ.t, Id.Map.t(list(Id.t))) => {
  let stamps = ref(Id.Map.empty);
  let f = (continue, node: Typ.t) => {
    let ids =
      List.init(max(1, Haz3lcore.PadIds.necessary_ids(node)), ~f=_ =>
        Id.mk()
      );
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
  let relabelled = (ids: list(Id.t)): list(Id.t) => {
    let id = Id.mk();
    stamps := Id.Map.set(stamps^, ~key=id, ~data=ids);
    [id];
  };
  let f_label = (continue, label: Label.t) =>
    continue({
      ...label,
      annotation: {
        ...label.annotation,
        ids: relabelled(Label.ids(label)),
      },
    });
  let f_eq = (eq: IdTagged.IdTag.t) => {
    ...eq,
    ids: relabelled(eq.ids),
  };
  let typ = Typ.map_term(~f_typ=f, ~f_label, ~f_eq, typ);
  (typ, stamps^);
};

let held_tint = (globals: Globals.t, stamps: list(Id.t)): option(int) =>
  switch (globals.live.type_sources.held) {
  | [] => None
  | held =>
    let sources = globals.type_sources_of(stamps);
    List.find_map(held, ~f=(h: Globals.TypeSources.held) =>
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
    Attr.on_pointerdown_js_of_ocaml(evt =>
      switch (Pointer.Event.button(evt)) {
      | Right => Effect.Ignore
      | Left
      | MiddleWheel
      | Back
      | Forward
      | Unknown(_) => Effect.Stop_propagation
      }
    ),
    Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
    Attr.on_contextmenu_js_of_ocaml(evt => {
      Js_of_ocaml.Dom.preventDefault(evt);
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(
          OpenTypeSourceMenu(
            Js_of_ocaml.Js.to_float(evt##.clientX),
            Js_of_ocaml.Js.to_float(evt##.clientY),
            stamps,
            definition,
            binder,
          ),
        ),
      ]);
    }),
    Attr.on_click(_ =>
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(ToggleTypeSource(stamps)),
      ])
    ),
  ];
};

let view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      ~together=?,
      ~beside=?,
      ~binder=?,
      ~of_constructor=?,
      ~settings=?,
      ~lay_out=Fn.id,
      typ: Typ.t,
    )
    : Node.t => {
  let (typ, stamps) = relabel(typ);
  let decorate = (tile, definition): option(list(Attr.t)) =>
    if (globals.inert_type_sources) {
      None;
    } else {
      switch (
        Id.Map.find(stamps, tile)
        |> Option.value_map(~default=[], ~f=Typ.valid_ids)
      ) {
      | [] => None
      | stamps => Some(source_attrs(~globals, ~definition, ~binder, stamps))
      };
    };
  let shapes = tile =>
    switch (
      Id.Map.find(stamps, tile)
      |> Option.filter(~f=_ => !globals.inert_type_sources)
      |> Option.map(~f=Typ.valid_ids)
      |> Option.bind(~f=held_tint(globals))
    ) {
    | Some(tint) => [
        ["st-source", "pick-" ++ Globals.TypeSources.tint_name(tint)],
      ]
    | None => []
    };
  CodeViewable.view_linked_typ(
    ~globals,
    ~settings?,
    ~ctx,
    ~together?,
    ~beside?,
    ~decorate,
    ~of_constructor?,
    ~draw=
      (~classes as _=?, ~extras=?, ~globals, segment) =>
        CodeViewable.view_shaped(
          ~extras?,
          ~shapes,
          ~globals,
          lay_out(segment),
        ),
    typ,
  );
};
