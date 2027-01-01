open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;
open Poly;
module Readings = Haz3lcore.TypeReadings;

let errc = "error";
let warnc = "warning";
let okc = "ok";
let div_err = div(~attrs=[clss(["status", errc])]);
let div_ok = div(~attrs=[clss(["status", okc])]);
/* Unmarked, but what is written does not fit what is expected: the error is
   marked further down. */
let div_ok_or_neutral = (types: Readings.types) =>
  switch (types) {
  | Inconsistent(_) => div(~attrs=[clss(["status", "neutral"])])
  | Self(_)
  | Expected(_)
  | Equal(_)
  | Consistent(_) => div_ok
  };
let code_box_container = x => div_c("code-box-container", [x]);
/* When true, prefixes type displays with ":" (e.g. ": Int").
   Appropriate in the cursor inspector but not in the error sidebar. */
let colon_prefix = show_type_colon => show_type_colon ? [text(":")] : [];

let code = (code: string): Node.t => div_c("code", [text(code)]);

/* An inline code name wearing its sort's token color (editor.css's
   `.code .token.<Sort>`), also inside error messages. */
let token_view = (cls: string, name: string): Node.t =>
  span(
    ~attrs=[clss(["code", "code-name"])],
    [span(~attrs=[clss(["token", cls])], [text(name)])],
  );

let label_view = (label: string): Node.t =>
  token_view("Label", Haz3lcore.Token.quote_label_when_necessary(label));

let member_view = (name: string): Node.t =>
  token_view("Mod", Haz3lcore.Token.quote_label_when_necessary(name));

let name_list_view = (view: string => Node.t, names: list(string)): Node.t =>
  span(List.intersperse(List.map(~f=view, names), ~sep=text(", ")));

let label_list_view = (labels: list(string)): Node.t =>
  name_list_view(label_view, labels);

/* A type is a piece of the line of its own, as in any message: its `div` would
   break a `span` around it. */
let parts_view =
    (~note_ctx=?, ~view_type: Typ.t => Node.t, parts: list(Message.part))
    : list(Node.t) => {
  let is_type: Message.part => bool =
    fun
    | Typ(_) => true
    | Text(_)
    | Label(_)
    | Code(_) => false;
  let part_view: Message.part => Node.t =
    fun
    | Text(s) => text(s)
    | Label(l) => label_view(l)
    /* Within the line, which code's own `div` would break. */
    | Code(s) => span_c("code", [text(s)])
    | Typ(ty) => view_type(ty);
  parts
  |> List.group(~break=(a, b) => is_type(a) || is_type(b))
  |> List.map(
       ~f=
         fun
         | [Message.Typ(_) as part] => part_view(part)
         | parts => {
             let attrs =
               switch (note_ctx) {
               | None => []
               | Some(ctx) => [
                   clss(["ci-note"]),
                   Attr.title(
                     Haz3lcore.ErrorPrint.string_of_parts(ctx, parts),
                   ),
                 ]
               };
             span(~attrs, List.map(parts, ~f=part_view));
           },
     );
};

let invalid_label_view =
    (name: string, expected: list(string)): list(Node.t) =>
  switch (expected) {
  | [] => [
      span([
        text("Invalid label: "),
        label_view(name),
        text(". No labels were expected."),
      ]),
    ]
  | _ => [
      span([
        text("Invalid label: "),
        label_view(name),
        text(" is not part of the expected labels: "),
        label_list_view(expected),
      ]),
    ]
  };

let duplicate_label_view = (name: string): list(Node.t) => [
  span([text("Duplicate label: "), label_view(name)]),
];

let introduced_labels_parts =
    (~prefix: string, labels: list(LabeledTuple.label)): list(Node.t) =>
  switch (labels) {
  | [] => []
  | [a] => [text(prefix ++ " automatically adding label "), label_view(a)]
  | _ => [
      text(prefix ++ " automatically adding labels "),
      label_list_view(labels),
    ]
  };

/* Why a projection finds no field of this name, given the names there are */
let label_not_found_view =
    (holder: Mark.label_holder, name: string, labels: list(string)): Node.t => {
  let (name_view, field, found_in, none) =
    switch (holder) {
    | Tuple => (
        label_view,
        "Label ",
        " not found in tuple's labels: ",
        " not found: this tuple has no labels",
      )
    | Module => (
        member_view,
        "Member ",
        " not found in the module's members: ",
        " not found: this module has no members",
      )
    };
  div_err([
    span([
      text(field),
      name_view(name),
      ...switch (labels) {
         | [] => [text(none)]
         | [_, ..._] => [text(found_in), name_list_view(name_view, labels)]
         },
    ]),
  ]);
};

let cls_view = (ci: Info.t): Node.t => {
  let cls = ci |> Info.cls_of;
  let cls_text =
    switch (Info.projector_kind_of(ci)) {
    | Some(kind) => "Projector (" ++ ProjectorKind.show(kind) ++ ")"
    | None =>
      switch (cls) {
      | Typ(EmptyHole)
      | Exp(EmptyHole)
      | Pat(EmptyHole) => Info.is_label(ci) ? "Label Hole" : Cls.show(cls)
      | _ => Info.cls_label(ci)
      }
    };

  div_c("syntax-class", [text(cls_text)]);
};

let ctx_toggle = (~globals: Globals.t): Node.t =>
  div(
    ~attrs=[
      Attr.on_click_js_of_ocaml(_ =>
        globals.inject_global(Set(ContextInspector))
      ),
      clss(
        ["gamma"] @ (globals.settings.context_inspector ? ["visible"] : []),
      ),
    ],
    [Icons.gamma],
    //[text("Γ")],
  );

let term_view = (~globals: Globals.t, ~status, ci) => {
  /* Drv(_) sorts have verbose type-level names like "DrvJdmt"/"DrvProp"
     via Sort.to_string (needed for pretty-printing `DrvQuoteTy`). For the
     inspector header we prefer the terse form ("Jdmt", "Prop", ...),
     keeping the ALFA prefix for object-language sorts. */
  let sort_text =
    Info.is_label(ci)
      ? "Label"
      : (
        switch (Info.sort_of(ci)) {
        | Drv(s) => DrvSort.to_string_short(s)
        | s => Sort.to_string(s)
        }
      );
  let sort_class = Info.is_label(ci) ? "Label" : ci |> Info.class_of;
  div(
    ~attrs=[clss(["ci-header", sort_class, status])],
    [
      ctx_toggle(~globals),
      div_c("term-tag", [text(sort_text)]),
      div_c("divider", [text("/")]),
      cls_view(ci),
    ],
  );
};

let code_view_settings = CodeViewable.code_view_settings;

/* The bar prints on one line, and cuts off what does not fit; the panel
   over it (expanded_view) prints the same things whole, broken over lines
   and indented, so a big type -- a module's, a livelit's -- can be read.
   Which one is being drawn is the globals' inspector_expanded: the bar is
   drawn with it off (see `view`). */
let print_settings = (globals: Globals.t) =>
  globals.settings.inspector_expanded
    ? {
      ...code_view_settings,
      inline: false,
    }
    : code_view_settings;

/* The panel's width in columns of code: the window's (less padding, a
   scrollbar and the words a type follows), at least 30. */
let panel_columns = (globals: Globals.t): int =>
  max(30, CodeViewable.window_columns(globals));

/* In the panel, a term or type is laid out to the panel's width, broken
   over lines and indented, so it scrolls down and never across. A layout
   that fails leaves it on one line (see CodeViewable.lay_out). Layout
   keeps each tile's id, so [extras], looked up by tile, still find their
   tiles. */
let lay_out = (~globals: Globals.t, seg) =>
  globals.settings.inspector_expanded
    ? CodeViewable.lay_out(~width=panel_columns(globals), seg) : seg;

let view_segment = (~extras=?, ~globals: Globals.t, seg) =>
  CodeViewable.view_segment(~extras?, ~globals, lay_out(~globals, seg));

let view_any = (~globals, any: Any.t) =>
  any
  |> Haz3lcore.ExpToSegment.any_to_segment(
       ~settings=print_settings(globals),
     )
  |> view_segment(~globals)
  |> code_box_container;

/* Whether the full view is drawing: set by expanded_view while it draws.
   view_type has many callers, all drawn inside a view, so the view sets
   this rather than threading it through; false elsewhere, so the bar never
   expands. */
let expanding: ref(bool) = ref(false);

/* The expansions the full view has shown while drawing, so that one
   showing twice ("Picture is equal to [Shape]") shows once */
let expansions_shown: ref(list(string)) = ref([]);

/* The bar's toggle while the bar is drawn: the first type the bar prints
   takes it, so it sits beside the type it shows whole. `view` puts it at
   the bar's end when no type took it. */
let bar_toggle: ref(option(Node.t)) = ref(Stdlib.Option.none);

/* A type on one line, to tell whether expanding its aliases changed it */
let type_text = (typ: Typ.t): string =>
  typ
  |> Haz3lcore.TypToSegment.typ_to_segment(~settings=code_view_settings)
  |> Haz3lcore.Printer.of_segment;

/* In the full view, a type that names an alias also shows what it stands
   for, where ctx is in scope: each alias replaced by its definition, and
   the aliases in that, and so on (Typ.normalize). Only aliases are
   expanded: a type variable ctx binds otherwise, such as a recursive
   alias's own name in its definition, or one it does not bind, stays as
   it is written. None when the expansion reads as the type does, or the
   view has shown it already. */
let alias_expansion =
    (~globals: Globals.t, ~ctx: Ctx.t, typ: Typ.t): option(Typ.t) =>
  if (expanding^ && globals.settings.inspector_expanded) {
    /* normalize does not raise: past 1000 nested expansions it gives the
       type back unexpanded */
    let expanded = Typ.normalize(~expand=Ctx.is_alias(ctx), ctx, typ);
    let shown = type_text(expanded);
    if (String.equal(shown, type_text(typ))
        || List.mem(expansions_shown^, shown, ~equal=String.equal)) {
      None;
    } else {
      expansions_shown := [shown, ...expansions_shown^];
      Some(expanded);
    };
  } else {
    None;
  };

/* A type as it reads at the cursor among the types shown with it,
   [together] (by default just itself; see Typ.show_vars_in), and in the
   full view, what its aliases stand for, which is read with them. Each type
   variable the program binds is a link to where it is bound.
   [~of_constructor]: for a constructor's own type
   (CodeViewable.own_typ). */
let view_type =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      ~together=?,
      ~of_constructor=false,
      typ: Typ.t,
    )
    : Node.t => {
  let expansion = alias_expansion(~globals, ~ctx, typ);
  let together =
    switch (expansion) {
    | None => together
    | Some(expanded) =>
      Some(Option.value(together, ~default=[typ]) @ [expanded])
    };
  let view =
    TypeSourceView.view(
      ~globals,
      ~ctx,
      ~together?,
      ~of_constructor,
      ~settings=print_settings(globals),
      ~lay_out=lay_out(~globals),
    );
  let box = view(typ) |> code_box_container;
  let box =
    switch (expansion) {
    | None => box
    | Some(expanded) =>
      div(
        ~attrs=[clss(["ci-type-expanded"])],
        [
          box,
          div(
            ~attrs=[clss(["ci-alias-expansion"])],
            [text("="), view(expanded)],
          ),
        ],
      )
    };
  switch (bar_toggle^) {
  | Some(toggle) =>
    bar_toggle := None;
    div(~attrs=[clss(["ci-type-with-expand"])], [box, toggle]);
  | None => box
  };
};

let source_menu_height = 260.;
let source_menu_width = 180.;

let source_menu_view = (~globals: Globals.t): list(Node.t) =>
  switch (globals.live.type_sources.menu) {
  | None => []
  | Some(menu) =>
    let item = (label, action: Globals.Action.t) =>
      div(
        ~attrs=[
          clss(["named-menu-item"]),
          Attr.on_pointerdown_js_of_ocaml(evt => {
            Js_of_ocaml.Dom.preventDefault(evt);
            Effect.Many([
              Effect.Stop_propagation,
              globals.inject_global(CloseTypeSourceMenu),
              globals.inject_global(action),
            ]);
          }),
        ],
        [text(label)],
      );
    let held =
      List.exists(
        menu.sources,
        ~f=Globals.TypeSources.is_held(globals.live.type_sources.held),
      );
    let jumps =
      List.mapi(menu.sources, ~f=(i, source) =>
        item(
          List.length(menu.sources) > 1
            ? Printf.sprintf("jump to source %d", i + 1) : "jump to source",
          JumpToTypeSource(menu.sources, source),
        )
      );
    let binders =
      List.map(menu.binders, ~f=((binder, name)) =>
        item("jump to binder (" ++ name ++ ")", JumpToTile(binder))
      );
    let definition =
      Option.value_map(menu.definition, ~default=[], ~f=site =>
        [item("jump to type definition", JumpToTileInActiveEditor(site))]
      );
    let toggle =
      List.is_empty(menu.sources)
        ? []
        : [
          item(
            held ? "deselect type source" : "select type source",
            ToggleTypeSource(menu.sources),
          ),
        ];
    let clear =
      Globals.TypeSources.tints_held(globals.live.type_sources.held) > 1
        ? [item("deselect all type sources", ClearTypeSources)] : [];
    let items = jumps @ definition @ binders @ toggle @ clear;
    let close =
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(CloseTypeSourceMenu),
      ]);
    [
      div(
        ~attrs=[
          clss(["context-menu-backdrop"]),
          Attr.on_pointerdown_js_of_ocaml(_ => close),
          Attr.on_contextmenu_js_of_ocaml(evt => {
            Js_of_ocaml.Dom.preventDefault(evt);
            close;
          }),
        ],
        [],
      ),
      div(
        ~attrs=[
          clss([
            "type-source-menu",
            "context-menu",
            "nut-menu",
            Util.Menu.space_from(
              ~anchor_top=menu.y,
              ~anchor_bot=menu.y,
              ~anchor_left=menu.x,
              ~anchor_right=menu.x,
            )
            |> Util.Menu.fit_direction(
                 ~menu_height=source_menu_height,
                 ~menu_width=source_menu_width,
               )
            |> Util.Menu.open_class,
          ]),
          Attr.create(
            "style",
            Printf.sprintf(
              "position: fixed; left: %fpx; top: %fpx;",
              menu.x,
              menu.y,
            ),
          ),
        ],
        [
          div(
            ~attrs=[clss(["group"])],
            [
              div(
                ~attrs=[clss(["contents"])],
                List.is_empty(items)
                  ? [item("no type source here", CloseTypeSourceMenu)]
                  : items,
              ),
            ],
          ),
        ],
      ),
    ];
  };

/* A name shown as type syntax that refers to no type variable in scope: a
   sum's constructor, or the binder at the cursor. Unlike view_type, it
   neither links to a binding nor carries a tag. */
let view_typ_name = (~globals, name: string): Node.t =>
  Var(TyVar.of_written(name))
  |> Typ.fresh
  |> CodeViewable.view_typ(~globals, ~settings=code_view_settings)
  |> code_box_container;

/* What follows the types of a message where a label is at fault that they do
   not show */
let hidden_label_view =
    (~globals: Globals.t, ~ctx, ~ana=?, tys: list(Typ.t)): list(Node.t) =>
  LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys)
  |> Option.value_map(~default=[], ~f=parts =>
       parts_view(
         ~view_type=view_type(~globals, ~ctx),
         [Message.Text("; "), ...parts],
       )
     );

/* What follows a message on a value that labels were added to. */
let lifted_view =
    (
      ~view_type: Typ.t => Node.t,
      ~lifted_ty: option(Typ.t),
      ~introduced_labels: list(LabeledTuple.label),
    )
    : list(Node.t) =>
  (
    switch (lifted_ty) {
    | None => []
    | Some(lifted) => [text(" lifted to"), view_type(lifted)]
    }
  )
  @ (
    switch (introduced_labels) {
    | [] => []
    | [a] => [
        span([text("after automatically added label "), label_view(a)]),
      ]
    | _ => [
        span([
          text("after automatically added labels "),
          label_list_view(introduced_labels),
        ]),
      ]
    }
  );
let for_label_view = (label: option(LabeledTuple.label)): list(Node.t) =>
  switch (label) {
  | None => []
  | Some(l) => [span([text(" for label "), label_view(l)])]
  };

let slot_focus: ref(option(Id.t)) = ref(None: option(Id.t));

let node_slot =
    (~globals: Globals.t, (focus, side) as n: JointLive.node)
    : option(Node.t) => {
  open Util.OptUtil.Syntax;
  let* (_, m) = JointSlicing.editor^;
  let* r = SliceMap.of_map(m);
  let+ ty = SliceMap.view(r, n);
  let entry = JointSlicing.entry_at(n);
  let folds =
    switch (entry) {
    | Some(e) => e.folds
    | None => []
    };
  let held =
    List.map(globals.live.type_sources.held, ~f=(h: Globals.TypeSources.held) =>
      (h.source, Globals.TypeSources.tint_name(h.tint))
    );
  let set = want => JointSlicing.probe^(SetStatics([(focus, side, want)]));
  let shown =
    SliceType.view(
      ~globals,
      ~shown_as={
        typ: ty,
        ctx: SliceMap.ctx_at(r, focus),
        together: None,
        of_constructor: false,
      },
      ~look={
        tint: JointSlicing.tint_of(ty, held),
        demand: JointSlicing.used_here(n),
      },
      ~on_click=
        (c: SliceType.click) =>
          c.ctrl
            ? set(
                switch (entry) {
                | Some(e) => Some((e.pinned, TypFold.cycle(ty, folds, c.at)))
                | None => Some((false, []))
                },
              )
            : globals.inject_global(
                ToggleTypeSource(JointSlicing.sources_here(n, c.at)),
              ),
      ~on_menu=
        (at, x, y) =>
          globals.inject_global(
            OpenTypeSourceMenu(
              x,
              y,
              JointSlicing.sources_here(n, at),
              None,
              None,
            ),
          ),
      ~folds=[],
      ty,
    );
  let controls =
    switch (entry) {
    | Some(e) => [
        div(
          ~attrs=[
            clss(["pin-dot"] @ (e.pinned ? ["on"] : [])),
            Attr.title(
              e.pinned ? "pinned: click to unpin" : "unpinned: click to pin",
            ),
            Attr.on_pointerdown(_ =>
              Effect.Many([
                Effect.Stop_propagation,
                set(Some((!e.pinned, e.folds))),
              ])
            ),
          ],
          [],
        ),
        div(
          ~attrs=[
            clss(["probe-x"]),
            Attr.title("remove this probe"),
            Attr.on_pointerdown(_ =>
              Effect.Many([
                Effect.Stop_propagation,
                set(None: option((bool, list(TypFold.t)))),
              ])
            ),
          ],
          [text("×")],
        ),
      ]
    | None => []
    };
  div(
    ~attrs=[
      clss(
        ["type-slot", "slice-slot"]
        @ (
          switch (entry) {
          | Some(e) => [
              JointSlicing.side_class(e.side),
              ...JointSlicing.is_hovered(e) ? ["probe-hovered"] : [],
            ]
          | None => JointSlicing.class_here()
          }
        ),
      ),
      Attr.title(
        "click: type source · right-click: jump to it · ctrl-click: fold and slice",
      ),
      Attr.on_mouseenter(_ => {
        JointSlicing.released := [];
        JointSlicing.hovered := Option.map(entry, ~f=JointSlicing.key);
        JointSlicing.rerender^();
        Effect.Ignore;
      }),
      Attr.on_mouseleave(_ => {
        JointSlicing.hovered := (None: option(JointLive.node));
        JointSlicing.rerender^();
        Effect.Ignore;
      }),
    ],
    [code_box_container(shown), ...controls],
  );
};

let slice_slot = (~globals: Globals.t, side: Slicer.side): option(Node.t) =>
  Option.bind(slot_focus^, ~f=focus => node_slot(~globals, (focus, side)));

let conflicting_view =
    (~globals, ~view_type, tys: list(Typ.source)): list(Node.t) => {
  let r =
    Option.bind(JointSlicing.editor^, ~f=((_, m)) => SliceMap.of_map(m));
  let own = (s: Typ.source) =>
    Option.bind(r, ~f=SliceMap.view(_, (s.id, Syn)))
    |> Option.exists(~f=ty => Equality.semantic.typ(ty, s.ty));
  List.intersperse(
    ~sep=text(","),
    List.map(tys, ~f=(s: Typ.source) =>
      (own(s) ? node_slot(~globals, (s.id, Syn)) : None)
      |> Option.value(
           ~default=view_type(~together=Typ.of_source(tys), s.ty),
         )
    ),
  );
};

let slot_or = (~globals, side, fallback: unit => Node.t): Node.t =>
  switch (slice_slot(~globals, side)) {
  | Some(n) => n
  | None => fallback()
  };

let slot_showing =
    (~globals, side, ty: Typ.t, fallback: unit => Node.t): Node.t => {
  let shown = {
    open Util.OptUtil.Syntax;
    let* focus = slot_focus^;
    let* (_, m) = JointSlicing.editor^;
    let* r = SliceMap.of_map(m);
    SliceMap.view(r, (focus, side));
  };
  switch (shown) {
  | Some(t) when Equality.semantic.typ(t, ty) =>
    slot_or(~globals, side, fallback)
  | _ => fallback()
  };
};

let core_mark_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      cls: Cls.t,
      m: Mark.t,
    ) => {
  let view_type = view_type(~globals, ~ctx);
  let view_any = view_any(~globals);
  let shape_mismatch = (~written_size, ~ana, ~syn) =>
    LabeledTupleStaticsHelpers.shape_mismatch_message(
      ~written_size?,
      ctx,
      ~ana,
      ~syn,
    )
    |> Option.map(~f=parts_view(~view_type));
  let expectation_view =
      (~written_size: option(int), ~ana: Typ.t, ~syn: Typ.t) =>
    switch (shape_mismatch(~written_size, ~ana, ~syn), syn.term, ana.term) {
    | (Some(message), _, _) =>
      message @ lifted_view(~view_type, ~lifted_ty, ~introduced_labels)
    | (None, Label(syn_l), Label(an_label)) => [
        span([
          label_view(syn_l),
          text(" but expected label "),
          label_view(an_label),
        ]),
      ]
    | (None, _, _) =>
      let together = [syn, ana, ...Option.to_list(lifted_ty)];
      colon_prefix(show_type_colon)
      @ [
        slot_showing(~globals, Syn, syn, () =>
          view_type(~together, syn) |> code_box_container
        ),
        text("inconsistent with expected type"),
        slot_or(~globals, Ana, () =>
          view_type(~together, ana) |> code_box_container
        ),
      ]
      @ lifted_view(
          ~view_type=view_type(~together),
          ~lifted_ty,
          ~introduced_labels,
        )
      @ hidden_label_view(~globals, ~ctx, ~ana, [syn]);
    };
  (
    switch (m) {
    | BadToken(token) =>
      switch (Haz3lcore.Token.bad_token_cls(token)) {
      | BadInt => [text("Integer is too large or too small")]
      | Other => [text(sprintf("\"%s\" isn't a valid token", token))]
      }
    | BadLabel(label) => [text("Malformed label: "), view_any(label)]
    | FreeConstructor(name) => [code(name), text("not found")]
    | CtrPatMissingArg(name) => [
        code(name),
        text("needs an argument in a pattern"),
      ]

    | InvalidLabel(name, expected_labels) =>
      invalid_label_view(name, expected_labels)
    | UnexpectedLabelSort(name) => [
        span([
          text("Label "),
          label_view(name),
          text(" is here, but another sort is expected."),
        ]),
      ]
    | IsMulti => [text("Broken expression")]

    | DuplicateVar(name, _) => [text("Duplicate Variable:"), code(name)]
    | DuplicateLabel(name, _) => duplicate_label_view(name)
    | CompareFun(ty) => [text("values cannot be compared:"), view_type(ty)]
    | ExpectationMismatch({ ana, syn, written_size }) =>
      expectation_view(~written_size, ~ana, ~syn)
    | NoMeet(PolyEq, tys)
    | NoMeet(_, tys) when Typ.is_syn_switch(ana) =>
      let sources = tys;
      let tys = Typ.of_source(tys);
      [
        text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
        ...conflicting_view(
             ~globals,
             ~view_type=(~together, ty) => view_type(~together, ty),
             sources,
           ),
      ]
      @ hidden_label_view(~globals, ~ctx, tys);
    | NoMeet(wrap, _) =>
      let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
      switch (Typ.meet(ctx, ana, syn)) {
      | Some(_) => [text("Type error")]
      | None =>
        switch (ana.term, syn.term) {
        | (Label(_), _) => [
            text("Malformed label: "),
            view_any(Typ(Typ.as_shown(syn))),
          ]
        /* Only a label has a message of its own. The general one shows the
           two types, whatever their forms. */
        | _ => expectation_view(~written_size=None, ~ana, ~syn)
        }
      };
    | ExpectedSignatureName => [
        text("Expected a variable name in a signature"),
      ]
    | ExpectedTheoremName => [text("Not a valid theorem name")]
    | Free(_)
    | InexhaustiveMatch(_)
    | IsDeferral(_)
    | IsBadPartialAp(_)
    | BuiltinError(_)
    | InvalidUseMode(_)
    | IsLivelitName(_)
    | BadTrivAp(_)
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | LabelNotFound(_)
    | BadOperator(_)
    | BadLivelitModel(_)
    | Redundant
    | ExpectedConstructor
    | ExpectedStringLiteral
    | TypFreeTypeVariable(_)
    | TypVariableCalled(_)
    | TypKindMismatch(_)
    | TypParamApplyNonArrowKind(_)
    | TypParamApplyArityMismatch(_)
    | TypFunApplyArityMismatch(_)
    | TypDuplicateConstructor(_)
    | TypWantTypeFoundAp
    | TypWantProduct(_)
    | TypEntryDependsOnItself(_)
    | TypWantConstructorFoundType(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TPatShadowsType(_)
    | TPatNotAVar(_)
    | TPatParamNotAtAliasHead(_) => [text("Type error")]
    }
  )
  @ for_label_view(inferred_label);
};

let warning_view = (~globals, ~in_sidebar, warnings) => {
  /* Keep the tooltip and the styled line in the same words. */
  let words = s => (s, text(s));
  let literal = s => (s, code(s));
  /* The sidebar's notes are sentences; the inspector's end without a stop. */
  let stop = in_sidebar ? "." : "";
  let note = (warning: Warning.list_item) =>
    switch (warning) {
    | Pat(UnusedVar(name)) =>
      (in_sidebar ? [words("Warning: Variable")] : [])
      @ [literal(name), words("is unused" ++ stop)]
    | TPat(NonContractive(name)) => [
        words(in_sidebar ? "Warning: Type" : "Type"),
        (name, view_typ_name(~globals, name)),
        words("is defined as itself" ++ stop),
      ]
    | Typ(NonContractive(name)) => [
        words(in_sidebar ? "Warning: Recursive type" : "Recursive type"),
        literal("rec " ++ name),
        words("is defined as itself" ++ stop),
      ]
    };
  let (labels, nodes) = List.concat_map(warnings, ~f=note) |> List.unzip;
  let tooltip =
    in_sidebar ? [] : [Attr.title(String.concat(labels, ~sep=" "))];
  div(~attrs=[clss(["status", warnc]), ...tooltip], nodes);
};

let common_ok_view =
    (
      ~globals,
      ~show_type_colon=true,
      ~inferred_label,
      cls: Cls.t,
      { ctx, types, lifted_ty, introduced_labels, reordered, _ } as readings: Readings.t,
    ) => {
  let view_type =
    view_type(~globals, ~ctx, ~together=?Readings.together(readings));
  (
    switch (cls, types) {
    | (Exp(MultiHole) | Pat(MultiHole), _) => [
        text("Expecting operator or delimiter"),
      ]
    | (Exp(EmptyHole), Self(_)) => [text("Fillable by any expression")]
    | (Pat(EmptyHole), Self(_)) => [text("Fillable by any pattern")]
    | (Exp(EmptyHole), Expected(ana)) => [
        text("Fillable by any expression of type"),
        view_type(ana),
      ]
    | (Pat(EmptyHole), Expected(ana)) => [
        text("Fillable by any pattern of type"),
        view_type(ana),
      ]
    | (_, Self({ typ, of_constructor })) =>
      switch (typ.term) {
      | Label(l) => [label_view(l)]
      | _ =>
        colon_prefix(show_type_colon)
        @ [slot_or(~globals, Syn, () => view_type(~of_constructor, typ))]
      }
    | (_, Expected(ana)) =>
      colon_prefix(show_type_colon)
      @ [slot_or(~globals, Ana, () => view_type(ana))]
    | (_, Equal(syn)) =>
      switch (syn.term) {
      | Label(l) => [span([label_view(l), text(" is a valid label")])]
      | _ =>
        let tail = (~prefix) =>
          introduced_labels_parts(~prefix, introduced_labels)
          @ (reordered ? [text(" after reordering by labels")] : []);
        let nonempty = parts => List.is_empty(parts) ? [] : [span(parts)];
        colon_prefix(show_type_colon)
        @ [slot_showing(~globals, Syn, syn, () => view_type(syn))]
        @ (
          switch (lifted_ty) {
          | None =>
            switch (slice_slot(~globals, Ana)) {
            | None => [
                span([text("equals expected type")] @ tail(~prefix=" by")),
              ]
            | Some(expected) =>
              [text("equals expected type"), expected]
              @ nonempty(tail(~prefix="by"))
            }
          | Some(lifted) =>
            [text("equals expected type lifted to"), view_type(lifted)]
            @ nonempty(tail(~prefix="by"))
          }
        );
      }
    | (_, Consistent({ typ: syn, of_constructor }, ana)) =>
      let tail =
        introduced_labels_parts(~prefix="by", introduced_labels)
        @ (reordered ? [text(" after reordering by labels")] : []);
      (
        switch (syn.term) {
        | Label(l) => [span([label_view(l), text(" is a valid label")])]
        | _ =>
          colon_prefix(show_type_colon)
          @ [
            slot_showing(~globals, Syn, syn, () =>
              view_type(~of_constructor, syn)
            ),
            text("consistent with expected type"),
          ]
        }
      )
      @ [slot_showing(~globals, Ana, ana, () => view_type(ana))]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (List.is_empty(tail) ? [] : [span(tail)]);
    | (_, Inconsistent(syn, ana)) =>
      colon_prefix(show_type_colon)
      @ [
        view_type(syn),
        text("inconsistent with expected type"),
        view_type(ana),
      ]
      @ lifted_view(
          ~view_type=view_type(~of_constructor=false),
          ~lifted_ty,
          ~introduced_labels,
        )
      @ (reordered ? [text(" after reordering by labels")] : [])
      @ hidden_label_view(~globals, ~ctx, ~ana, [syn])
    }
  )
  @ for_label_view(inferred_label);
};

let entry_depends_on_itself = (view_type, ty) => [
  text("The type of entry"),
  view_type(ty),
  text("depends on itself"),
];

let underdetermined_typ_view =
    (~globals, ~ctx: Ctx.t, underdetermined: Message.underdetermined_typ) => {
  let view_type = view_type(~globals, ~ctx);
  switch (underdetermined) {
  | EntryDependsOnItself(ty) =>
    entry_depends_on_itself(t => view_type(t), ty)
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...List.intersperse(
           List.map(~f=ty => view_type(~together=tys, ty), tys),
           ~sep=text(","),
         ),
    ]
  | ProdProjectionMissingLabel(label, labels) => [
      span([
        text("Cannot project label "),
        label_view(label),
        text(". Valid labels are: "),
        label_list_view(labels),
      ]),
    ]
  | ProdProjectionBadArgs({ product, label }) =>
    let product_error =
      switch (product) {
      | Some(ty) => [
          text("type"),
          view_type(ty),
          text("is not a tuple type"),
        ]
      | None => []
      };
    let label_error =
      switch (label) {
      | Some({ term: Invalid(token), _ }) => [
          code(token),
          text("is not a valid label"),
        ]
      | Some({ term: EmptyHole, _ }) => [text("the label is missing")]
      | Some({ term: MultiHole(_), _ }) => [
          text("the label is not a single name"),
        ]
      | Some({ term: ExplicitNonlabel, _ }) => [
          code("_"),
          text("names no entry"),
        ]
      | Some({ term: Label(_), _ }) => []
      | None => []
      };

    [text("Cannot determine projected type because ")]
    @ (
      List.intersperse(
        [product_error, label_error] |> List.filter(~f=x => x != []),
        ~sep=[text(" and ")],
      )
      |> List.concat
    );
  };
};

let typ_ok_view = (~globals, info: Info.typ, ok: Message.ok_typ) => {
  let { ctx, cls, _ }: Info.typ = info;
  let view_type = view_type(~globals, ~ctx);
  switch (ok) {
  | Default => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label) => []
      | _ =>
        let is_variable =
          Typ.var_of(ty) |> Option.exists(~f=Info.is_type_variable(info));
        [text(is_variable ? "is a type variable" : "is a type")];
      }
    )

  | TypeAlias(name, ty_lookup) => [
      view_type(Var(name) |> Typ.temp),
      text("is equal to"),
      view_type(ty_lookup),
    ]
  | WHNormalizedTo({ unnormalized, whnormalized }) => [
      view_type(unnormalized),
      text("is equal to"),
      view_type(whnormalized),
    ]
  | Kind(kind) => [text("has kind "), code(TypKind.to_string(kind))]
  | TypeFunction(ty, kind) => [
      view_type(ty),
      text("is a type function of kind "),
      code(TypKind.to_string(kind)),
    ]
  | Variant(name, sum_ty) => [
      view_typ_name(~globals, name),
      text("is a sum type constructor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~globals, ~ctx, underdetermined)
  };
};

let typ_mark_err_view = (~globals, ~ctx: Ctx.t, m: Mark.t) => {
  let view_type = view_type(~globals, ~ctx);
  switch (m) {
  /* Here the name means no variable: view_type would prime it, to tell it from
     the one that a `typfun` calls otherwise or leaves out. */
  | TypFreeTypeVariable(name) => [
      view_typ_name(~globals, name),
      ...ImplicitQuantification.is_left_out(ctx, name)
           ? [
             text("not found; write "),
             code("typfun " ++ name ++ " -> ..."),
             text(" to bind it"),
           ]
           : [text("not found")],
    ]
  /* [called] is the variable of the `typfun` that calls [name] so. Of those
     bound since, that is the first: another can have its name further in. */
  | TypVariableCalled({ name, called }) => [
      view_typ_name(~globals, name),
      text("is called"),
      {
        let written = TyVar.of_written(called);
        let is_called = (entry: Ctx.entry) =>
          switch (entry) {
          | TVarEntry({ in_term, kind: Called(_), _ }) =>
            TyVar.equal(in_term, TyVar.of_written(name))
          | TVarEntry({ kind: Singleton(_) | Abstract, _ })
          | VarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => false
          };
        let meant =
          List.take_while(ctx.entries, ~f=entry => !is_called(entry))
          |> List.rev
          |> List.find_map(~f=(entry: Ctx.entry) =>
               switch (entry) {
               | TVarEntry({ name, in_term, kind: Abstract, _ })
                   when TyVar.equal(in_term, written) =>
                 Some(name)
               | TVarEntry(_)
               | VarEntry(_)
               | ConstructorEntry(_)
               | TheoremEntry(_)
               | LivelitEntry(_) => None
               }
             );
        view_type(Var(Option.value(meant, ~default=written)) |> Typ.temp);
      },
      text("in this definition"),
    ]
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypKindMismatch({ expected: Type, actual: Arrow(_) as actual }) => [
      text("Expected a type, found a type function of kind "),
      code(TypKind.to_string(actual)),
      text("; apply it to type arguments, e.g. "),
      code(TypKind.example_application(~name="T", actual)),
    ]
  | TypKindMismatch({ expected, actual }) => [
      text("Expected kind "),
      code(TypKind.to_string(expected)),
      text(", found "),
      code(TypKind.to_string(actual)),
    ]
  | TypParamApplyNonArrowKind(_) => [
      text("Only type functions take type arguments"),
    ]
  | TypParamApplyArityMismatch({ callee, expected, actual, _ }) => [
      code(Typ.pretty_print(callee)),
      text(" expects "),
      code(string_of_int(expected)),
      text(" argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypFunApplyArityMismatch({ expected, actual }) => [
      text("The polymorphic value takes "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypDuplicateConstructor(name) => [
      view_typ_name(~globals, name),
      text("already used in this sum"),
    ]
  | TypParseFailure => [text("Parse failure")]
  | TypEntryDependsOnItself(ty) =>
    entry_depends_on_itself(t => view_type(t), ty)
  | TypWantProduct(ty) => [
      text("Expected a tuple type, found type"),
      view_type(ty),
    ]
  | BadLabel(label) => [
      text("Malformed label: "),
      view_any(~globals, label),
    ]
  | ExpectationMismatch({ ana, syn, written_size }) =>
    switch (
      LabeledTupleStaticsHelpers.shape_mismatch_message(
        ~written_size?,
        ctx,
        ~ana,
        ~syn,
      )
    ) {
    | Some(parts) => parts_view(~view_type, parts)
    | None =>
      [
        view_type(~together=[syn, ana], syn),
        text("inconsistent with expected type"),
        view_type(~together=[syn, ana], ana),
      ]
      @ hidden_label_view(~globals, ~ctx, ~ana, [syn])
    }
  /* Not marks statics puts on a type. The marks on a label in it are on the
     label's own node. */
  | InvalidLabel(_)
  | DuplicateLabel(_)
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateVar(_) => [text("Type error")]
  };
};

let exp_mark_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      m: Mark.t,
      info: Info.exp,
      { ctx, lifted_ty, introduced_labels, suggestion, _ } as readings: Readings.t,
    ) => {
  let inferred_label = info.inferred_label;
  let view_type = view_type(~globals, ~ctx);
  let view_any = view_any(~globals);
  let ana = info.ana;
  let from_core = () =>
    core_mark_err_view(
      ~globals,
      ~show_type_colon,
      ~introduced_labels,
      ~lifted_ty,
      ~inferred_label,
      ~ctx,
      ~ana,
      cls,
      m,
    );
  let common_from_core = () => div_err(from_core());
  switch (m) {
  | Free("abs") when Typ.is_arrow(Typ.weak_head_normalize(ctx, ana)) =>
    div_err([
      code("abs"),
      text("not found; for integer absolute value, use"),
      code("abs_int"),
    ])
  | Free(name) => div_err([code(name), text("not found")])
  | InexhaustiveMatch(_, inner_marks, example) =>
    let message =
      switch (example) {
      | Exp(_) => "No pattern matches the value "
      | Pat(_)
      | Typ(_)
      | TPat(_)
      | Rul(_)
      | Drv(_)
      | Mod(_)
      | Sig(_)
      | Hyp(_)
      | MPat(_)
      | Label(_)
      | Any(_) =>
        Cls.show(cls)
        ++ " is inexhaustive. An example of a missing pattern is "
      };
    let additional =
      switch (Mark.highest(inner_marks)) {
      | Some(NoMeet(PolyEq, tys)) => Some(tys)
      | Some(NoMeet(Id | List, tys)) =>
        Typ.is_syn_switch(ana) ? Some(tys) : None
      | Some(
          BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
          InvalidUseMode(_) |
          BadTrivAp(_) |
          DotOperatorRequiresTuple |
          TupleExtensionRequiresTuples |
          LabelNotFound(_) |
          BadOperator(_) |
          BadLivelitModel(_) |
          IsLivelitName(_) |
          ExpectationMismatch(_) |
          BadToken(_) |
          BadLabel(_) |
          InvalidLabel(_) |
          UnexpectedLabelSort(_) |
          TPatShadowsType(_) |
          TPatNotAVar(_) |
          TPatParamNotAtAliasHead(_) |
          TypFreeTypeVariable(_) |
          TypVariableCalled(_) |
          TypKindMismatch(_) |
          TypParamApplyNonArrowKind(_) |
          TypParamApplyArityMismatch(_) |
          TypFunApplyArityMismatch(_) |
          TypDuplicateConstructor(_) |
          TypWantTypeFoundAp |
          TypWantProduct(_) |
          TypEntryDependsOnItself(_) |
          TypWantConstructorFoundType(_) |
          TypWantConstructorFoundAp |
          TypParseFailure |
          IsDeferral(_) |
          FreeConstructor(_) |
          CtrPatMissingArg(_) |
          CompareFun(_) |
          Redundant |
          ExpectedConstructor |
          ExpectedSignatureName |
          ExpectedTheoremName |
          ExpectedStringLiteral |
          IsMulti |
          DuplicateLabel(_) |
          DuplicateVar(_),
        )
      | None => None
      };
    switch (additional) {
    | None => div_err([text(message), view_any(example)])
    | Some(tys) =>
      div_err([
        div_err([
          text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
          ...conflicting_view(
               ~globals,
               ~view_type=(~together, ty) => view_type(~together, ty),
               tys,
             )
             @ hidden_label_view(~globals, ~ctx, Typ.of_source(tys)),
        ])
        |> code_box_container,
        text(". " ++ message),
        view_any(example),
      ])
    };
  | IsDeferral(InAp | InApNth(_)) =>
    div_err([
      text("(internal) deferral in application is not an error mark"),
    ])
  | IsDeferral(OutsideAp) =>
    div_err([text("Deferral must appear as a function argument")])
  | IsBadPartialAp(NoDeferredArgs) =>
    div_err([text("Expected at least one non-deferred argument")])
  | IsBadPartialAp(ArityMismatch({ expected, actual })) =>
    div_err([
      text(
        "Arity mismatch: expected "
        ++ string_of_int(expected)
        ++ " argument"
        ++ (expected == 1 ? "" : "s")
        ++ ", got "
        ++ string_of_int(actual)
        ++ " arguments",
      ),
    ])
  | BuiltinError(e) =>
    switch (e) {
    | MissingLabels(labels) =>
      div_err([
        span([
          text("Labels not present in tuple: "),
          label_list_view(labels),
        ]),
      ])
    | ToLvsMissingLabelsOnTuple(_) =>
      div_err([
        text(
          "All entries in the argument must have labels, but some were not provided",
        ),
      ])
    | ProjectLabelsMissingLabels(labels) =>
      div_err([
        span([
          text("Projected tuple does not have the following labels: "),
          label_list_view(labels),
        ]),
      ])
    | ArgumentMustBeTuple => div_err([text("Argument must be a tuple")])
    | AtLeast2Arguments =>
      div_err([text("Must have 2 or more direct arguments")])
    | Exactly2Arguments =>
      div_err([text("Must have exactly 2 direct arguments")])
    | ArgumentMustBeListOfTuples =>
      div_err([text("First argument must be a list of labeled tuples")])
    | PivotLabelIsNotString(ty) =>
      div_err([
        text("Pivot column must be a string, but got: "),
        view_type(ty),
      ])
    }
  | InvalidUseMode({ bad_typ, _ }) =>
    div_err([
      text("Cannot use type "),
      view_type(bad_typ) |> code_box_container,
      text(" for number operators and literals."),
    ])
  | BadTrivAp(ty) =>
    div_err([
      text("Function argument type"),
      view_type(ty),
      text("inconsistent with"),
      view_type(Prod([]) |> Typ.temp),
    ])
  | TupleExtensionRequiresTuples =>
    div_err([text("Tuple extension requires tuple")])
  | DotOperatorRequiresTuple =>
    div_err([text("Requires tuple for first argument")])
  | ExpectedStringLiteral => div_err([text("Expected a string literal")])
  | IsLivelitName({ name, _ }) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None =>
      div_err([
        text("Livelit with name"),
        code(name),
        text("not found, and also, it's a livelit"),
      ])
    | Some(_) =>
      div_err([text("(internal) livelit should not surface as error")])
    }
  | BadOperator(msg) => div_err([text("Invalid operator: "), text(msg)])
  | LabelNotFound(holder, name, labels) =>
    label_not_found_view(holder, name, labels)
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_) =>
    div_err([text("(internal) typ/tpat mark on expression")])
  | TypFunApplyArityMismatch({ expected, actual }) =>
    div_err([
      text("The polymorphic value takes "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ])
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | CtrPatMissingArg(_) =>
    div_err([text("(internal) pattern-only mark on expression")])
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  | ExpectationMismatch(_) =>
    switch (suggestion) {
    | Some(parts) =>
      let view_type = view_type(~together=?Readings.together(readings));
      div_err(
        colon_prefix(show_type_colon)
        @ parts_view(
            ~note_ctx=?show_type_colon ? Some(ctx) : None,
            ~view_type,
            parts,
          )
        @ lifted_view(~view_type, ~lifted_ty, ~introduced_labels)
        @ for_label_view(inferred_label),
      );
    | None => common_from_core()
    }
  };
};

let exp_view = (~globals, ~show_type_colon=true, info: Info.exp) => {
  let cls = info.cls;
  let readings = Readings.exp(~with_subject=!show_type_colon, info);
  let sibling_row =
    switch (info.sibling_ty) {
    | Some(agreed) when Typ.is_syn_switch(info.ana) => [
        text("expected to be consistent with"),
        view_type(~globals, ~ctx=info.ctx, agreed),
      ]
    | _ => []
    };
  switch (readings.mark) {
  | Some(m) =>
    exp_mark_err_view(~globals, ~show_type_colon, cls, m, info, readings)
  | None =>
    switch (info.message, readings.types) {
    | (Exp(AnaDeferralConsistent(_)), Expected(ana)) =>
      div_ok([
        text("Expecting type"),
        view_type(~globals, ~ctx=readings.ctx, ana),
      ])
    | _ =>
      div_ok_or_neutral(
        readings.types,
        common_ok_view(
          ~globals,
          ~show_type_colon,
          ~inferred_label=info.inferred_label,
          cls,
          readings,
        )
        @ sibling_row,
      )
    }
  };
};

let pat_marks_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      info: Info.pat,
      { ctx, lifted_ty, introduced_labels, mark, _ }: Readings.t,
    ) => {
  let marks = info.marks;
  let ana = info.ana;
  let inferred_label = info.inferred_label;
  switch (marks) {
  | [Redundant, ..._] =>
    switch (mark) {
    | None => div_err([text("Pattern is redundant")])
    | Some(m) =>
      div_err([
        div_err(
          core_mark_err_view(
            ~globals,
            ~show_type_colon,
            ~inferred_label,
            ~introduced_labels,
            ~lifted_ty,
            ~ctx,
            ~ana,
            cls,
            m,
          ),
        )
        |> code_box_container,
        text("; pattern is redundant"),
      ])
    }
  | [ExpectedConstructor, ..._] => div_err([text("Expected a constructor")])
  | _ =>
    switch (mark) {
    | None => div_err([text("(internal) pattern error but no pat syn mark")])
    | Some(m) =>
      div_err(
        core_mark_err_view(
          ~globals,
          ~show_type_colon,
          ~inferred_label,
          ~introduced_labels,
          ~lifted_ty,
          ~ctx,
          ~ana,
          cls,
          m,
        ),
      )
    }
  };
};

let pat_view = (~globals, ~show_type_colon=true, info: Info.pat) => {
  let cls = info.cls;
  let readings = Readings.pat(info);
  List.is_empty(info.marks)
    ? div_ok_or_neutral(
        readings.types,
        common_ok_view(
          ~globals,
          ~show_type_colon,
          ~inferred_label=info.inferred_label,
          cls,
          readings,
        ),
      )
    : pat_marks_err_view(~globals, ~show_type_colon, cls, info, readings);
};

let typ_view = (~globals: Globals.t, info: Info.typ): Node.t => {
  let { ctx, marks, message, _ }: Info.typ = info;
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TypOk(o)) => div_ok(typ_ok_view(~globals, info, o))
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~globals, ~ctx, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };
};

/* Where an alias's definition is read: its own name is in scope there. */
let ctx_with_alias = (ctx: Ctx.t, binder: option(TPat.t)): Ctx.t =>
  switch (Option.bind(binder, ~f=TPat.head_of)) {
  | Some((name, head, _)) =>
    let (ctx, _, _) = Typ.bind_tvar(ctx, ~name, head, Abstract);
    ctx;
  | None => ctx
  };

let tpat_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      ~binder: option(TPat.t)=?,
      _: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
    )
    : Node.t => {
  let view_type_in = view_type(~globals);
  let view_type = view_type(~globals, ~ctx);
  let kind_view = kind => [
    text("has kind "),
    code(TypKind.to_string(kind)),
  ];
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TPatOk(Message.Empty)) =>
      div_ok([text("Fillable with a new alias")])
    | Some(TPatOk(Message.Default)) => div_ok([])
    | Some(TPatOk(TypeAlias({ name, kind, definition }))) =>
      div_ok(
        [ContextInspector.alias_view(name), ...kind_view(kind)]
        @ (
          switch (definition) {
          | Some(definition) when globals.settings.inspector_expanded => [
              text("="),
              view_type_in(~ctx=ctx_with_alias(ctx, binder), definition),
            ]
          | _ => []
          }
        ),
      )
    | Some(TPatOk(TypeParameter({ name, kind }))) =>
      div_ok([
        ContextInspector.alias_view(name),
        text("is a type parameter and "),
        ...kind_view(kind),
      ])
    | Some(Pat(_) | Exp(_) | TypOk(_)) =>
      div_err([text("(internal) expected TPatOk")])
    | None => div_err([text("(internal) missing tpat ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | None => div_err([text("(internal) missing type pattern mark")])
    | Some(m) =>
      switch (m) {
      | TPatNotAVar(NotCapitalized) =>
        div_err([text("Not a valid type name")])
      | TPatNotAVar(NotAParameter) =>
        div_err([
          text("Expected a type parameter, a name such as"),
          code("a"),
        ])
      | TPatNotAVar(Other) => div_err([text("Expected an alias")])
      | TPatShadowsType(name, BaseTyp) =>
        div_err([
          text("Can't shadow base type"),
          view_type(Var(TyVar.of_written(name)) |> Typ.temp),
        ])
      | TPatShadowsType(name, TyAlias) =>
        div_err([
          text("Can't shadow existing alias"),
          view_type(Var(TyVar.of_written(name)) |> Typ.temp),
        ])
      | TPatShadowsType(name, TyVar) =>
        div_err([
          text("Can't shadow existing type variable"),
          view_type(Var(TyVar.of_written(name)) |> Typ.temp),
        ])
      | TPatParamNotAtAliasHead(_) =>
        div_err([
          text("This form is only allowed as the head of a type alias"),
        ])
      | DuplicateVar(name, _) =>
        div_err([text("Duplicate type variable"), code(name)])
      | BuiltinError(_)
      | Free(_)
      | IsBadPartialAp(_)
      | InexhaustiveMatch(_)
      | InvalidUseMode(_)
      | BadTrivAp(_)
      | DotOperatorRequiresTuple
      | TupleExtensionRequiresTuples
      | LabelNotFound(_)
      | BadOperator(_)
      | BadLivelitModel(_)
      | IsLivelitName(_)
      | ExpectationMismatch(_)
      | BadToken(_)
      | BadLabel(_)
      | InvalidLabel(_)
      | UnexpectedLabelSort(_)
      | TypFreeTypeVariable(_)
      | TypVariableCalled(_)
      | TypKindMismatch(_)
      | TypParamApplyNonArrowKind(_)
      | TypParamApplyArityMismatch(_)
      | TypFunApplyArityMismatch(_)
      | TypDuplicateConstructor(_)
      | TypWantTypeFoundAp
      | TypWantProduct(_)
      | TypEntryDependsOnItself(_)
      | TypWantConstructorFoundType(_)
      | TypWantConstructorFoundAp
      | TypParseFailure
      | IsDeferral(_)
      | FreeConstructor(_)
      | CtrPatMissingArg(_)
      | CompareFun(_)
      | NoMeet(_)
      | Redundant
      | ExpectedConstructor
      | ExpectedSignatureName
      | ExpectedTheoremName
      | ExpectedStringLiteral
      | IsMulti
      | DuplicateLabel(_) => div_err([text("Type pattern error")])
      }
    }
  };
};

let label_info_view = ({ user_term, cls, marks, dot_labels, _ }: Info.label) =>
  switch (Mark.highest(marks)) {
  | None =>
    switch (user_term.term, dot_labels) {
    | (Label(name), []) =>
      div_ok([span([text("Label "), label_view(name)])])
    | (Label(name), _) =>
      div_ok([
        span([
          text("Label "),
          label_view(name),
          text(" of a tuple with labels: "),
          label_list_view(dot_labels),
        ]),
      ])
    | (EmptyHole, _) => div_ok([text("Fillable by any label")])
    | (ExplicitNonlabel, _) => div_ok([text("Explicitly unlabeled entry")])
    | (Invalid(_) | MultiHole(_), _) => div_ok([text(Cls.show(cls))])
    }
  | Some(BadToken(token)) =>
    div_err([code(token), text("is not a valid label")])
  | Some(IsMulti) => div_err([text("Expected a single label")])
  | Some(InvalidLabel(name, expected)) =>
    div_err(invalid_label_view(name, expected))
  | Some(DuplicateLabel(name, _)) => div_err(duplicate_label_view(name))
  | Some(LabelNotFound(holder, name, labels)) =>
    label_not_found_view(holder, name, labels)
  /* `_` where a projection names a field. The terms a malformed label holds
     have this mark on their own infos, which own its tiles. */
  | Some(BadLabel(_)) => div_err([text("Invalid label")])
  /* Not marks statics puts on a label. */
  | Some(
      BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
      InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      BadOperator(_) |
      BadLivelitModel(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypDuplicateConstructor(_) |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      TypEntryDependsOnItself(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedConstructor |
      ExpectedSignatureName |
      ExpectedTheoremName |
      ExpectedStringLiteral |
      DuplicateVar(_),
    ) =>
    div_err([text("Invalid label")])
  };

let item_view = (ci: Info.t) =>
  switch (Mark.highest(Info.marks_of(ci))) {
  | None => div_ok([text(Cls.show(Info.cls_of(ci)))])
  | Some(DuplicateLabel(name, _)) => div_err(duplicate_label_view(name))
  | Some(mark) =>
    switch (ci) {
    | InfoMPat(_) => div_err([text("Invalid module name")])
    /* The command line's messages cover every mark on every other kind of info. */
    | _ =>
      div_err([text(Haz3lcore.ErrorPrint.string_of_marks(ci, [mark]))])
    }
  };

/* A well-formed label of a tuple's entry, with its value's type: `b : Int` */
let entry_view = (~globals, label: Info.label, value: Info.t): option(Node.t) => {
  open Util.OptUtil.Syntax;
  let+ (ctx, ty) =
    switch (value) {
    | _
        when
          !List.is_empty(label.marks)
          || Option.is_none(Label.name(label.user_term)) =>
      None
    | InfoExp(info) => Some((info.ctx, Statics.refined_by_ana(info)))
    | InfoPat({ ctx, ty, _ }) => Some((ctx, ty))
    | InfoTyp({ ctx, user_term, _ }) => Some((ctx, user_term))
    | InfoDrv(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => None
    };
  div_ok(
    [view_any(~globals, Label(label.user_term))]
    @ colon_prefix(true)
    @ [view_type(~globals, ~ctx, ty)],
  );
};

/* What the inspector says of the item: its types, and what is wrong. The
   bar puts it after the header (view_of_info); the panel shows it alone. */
let status_of_info = (~globals, ~entry_value: option(Info.t), ci): Node.t => {
  slot_focus := Some(Info.id_of(ci));
  let draw = () =>
    switch (ci) {
    | Secondary(_) => div([])
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_) => item_view(ci)
    | InfoLabel(info) =>
      Option.bind(entry_value, ~f=entry_view(~globals, info))
      |> Option.value(~default=label_info_view(info))
    | InfoExp(ie) => exp_view(~globals, ie)
    | InfoPat(ip) => pat_view(~globals, ip)
    | InfoTyp(info) => typ_view(~globals, info)
    | InfoTPat({ cls, marks, message, ctx, user_term, _ }) =>
      tpat_view(~globals, ~ctx, ~binder=user_term, cls, ~marks, ~message)
    | InfoDrv(ci) => DrvCursorInspector.drv_view(~globals, ci)
    };
  Exn.protect(~f=draw, ~finally=() => slot_focus := None);
};

let probe_error_tooltip = (shown: bool) =>
  shown
    ? "Stop probing this error: removes its probes."
    : "Probe this error: probes each conflicting type, sliced up to their first inconsistency.";

let probe_error_button = (ci: Info.t): list(Node.t) =>
  Info.is_error(ci)
    ? switch (JointSlicing.error_probes(Info.id_of(ci))) {
      | Some(edits) =>
        let shown = JointSlicing.error_shown(Info.id_of(ci));
        [
          div(
            ~attrs=[
              clss(["probe-error-button"] @ (shown ? ["probed"] : [])),
              Attr.title(probe_error_tooltip(shown)),
              Attr.on_pointerdown(_ =>
                Effect.Many([
                  Effect.Stop_propagation,
                  JointSlicing.probe^(SetStatics(edits)),
                ])
              ),
            ],
            [Icons.explain_this, text("Probe error")],
          ),
        ];
      | None => []
      }
    : [];

let view_of_info =
    (~globals, ~entry_value: option(Info.t), ci): list(Node.t) =>
  [status_of_info(~globals, ~entry_value, ci)]
  @ probe_error_button(ci)
  @ (
    switch (Info.warnings_of(ci)) {
    | [_, ..._] as warnings
        when globals.settings.core.display_warnings && !Info.is_error(ci) => [
        warning_view(~globals, ~in_sidebar=false, warnings),
      ]
    | []
    | [_, ..._] => []
    }
  );

let info_for_view = (~quiver: bool, cursor: Cursor.cursor('action)) =>
  switch (
    quiver && !cursor.editor_read_only
      ? Lazy.force(cursor.implied_hole) : None
  ) {
  | Some(_) as info => info
  | None => cursor.inspected
  };

/* The bar's toggle for the panel above it: shows the inspected item with
   its types whole (#2674). */
let expand_toggle = (~globals: Globals.t): Node.t => {
  let open_ = globals.settings.inspector_expanded;
  div(
    ~attrs=[
      clss(["ci-expand"] @ (open_ ? ["open"] : [])),
      Attr.title(
        open_
          ? "Close the full view" : "Show the types in full, on several lines",
      ),
      Attr.on_click(_ => globals.inject_global(Set(InspectorExpanded))),
    ],
    [],
  );
};

let hidden_errors_message = n =>
  Printf.sprintf("%d hidden error%s", n, n == 1 ? "" : "s");

let hidden_errors_view = (~own_error, folded_error_ids) =>
  switch (folded_error_ids) {
  | [] => []
  | [_, ..._] =>
    let message = hidden_errors_message(List.length(folded_error_ids));
    [
      div(
        ~attrs=[clss(["status", errc, "hidden-errors"])],
        [text(own_error ? "(+" ++ message ++ ")" : message)],
      ),
    ];
  };

let inspector_view =
    (
      ~globals: Globals.t,
      ~entry_value,
      ~projector_error: option(Haz3lcore.ProjectorBase.error),
      ~folded_error_ids,
      ci,
    ) => {
  let statics_error = Info.is_error(ci);
  let own_error = statics_error || Option.is_some(projector_error);
  /* A statics error takes precedence over the projector's own message. */
  let contents =
    switch (statics_error, projector_error, folded_error_ids) {
    | (true, _, _)
    | (false, None, []) => view_of_info(~globals, ~entry_value, ci)
    | (false, Some(err), _) => [div_err([text(err.message)])]
    | (false, None, [_, ..._]) => []
    };
  let status =
    own_error || !List.is_empty(folded_error_ids)
      ? errc
      : Info.is_warning(ci) && globals.settings.core.display_warnings
          ? warnc : okc;
  div(
    ~attrs=[Attr.id("cursor-inspector"), clss([status])],
    [term_view(~globals, ~status, ci), ...contents]
    @ hidden_errors_view(~own_error, folded_error_ids),
  );
};

let view = (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) => {
  let toggle = expand_toggle(~globals);
  bar_toggle := Some(toggle);
  /* the bar prints on one line, however the panel prints */
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      inspector_expanded: false,
    },
  };
  /* children are built first, so a type among them has taken the toggle;
     if none did, it goes at the bar's end */
  let bar_view = children => {
    let rest =
      switch (bar_toggle^) {
      | Some(toggle) =>
        bar_toggle := None;
        [toggle];
      | None => []
      };
    div(
      ~attrs=[Attr.id("bottom-bar")],
      children @ rest @ source_menu_view(~globals),
    );
  };
  let err_view = err =>
    bar_view([
      div(
        ~attrs=[Attr.id("cursor-inspector"), clss(["no-info"])],
        [div_c("icon", [Icons.magnify]), text(err)],
      ),
    ]);
  /* Look up projector error for the indicated piece */
  let projector_err =
    switch (cursor.indicated_piece, cursor.editor) {
    | (Some(Projector({ id, _ })), Some(editor)) =>
      Id.Map.find(editor.syntax.projector_errors, id)
    | (Some(Projector(_)), None)
    | (Some(Tile(_) | Grout(_) | Secondary(_)) | None, _) => None
    };
  let bar =
    switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
    | _ when !globals.settings.core.statics => div_empty
    | None => err_view("Whitespace or Comment")
    | Some(ci) =>
      bar_view([
        inspector_view(
          ~globals,
          ~entry_value=cursor.entry_value,
          ~projector_error=projector_err,
          ~folded_error_ids=cursor.folded_error_ids,
          ci,
        ),
      ])
    };
  /* with statics off no bar_view ran, so the toggle is still set: clear it,
     or the next type printed elsewhere would take it */
  bar_toggle := Stdlib.Option.none;
  bar;
};

/* The panel's height once its top edge has been dragged, in pixels. Until
   then it is as tall as what it shows, up to a limit (the CSS). Kept here,
   not in the settings: a drag sets it many times a second. */
let panel_height: ref(option(int)) = ref(Stdlib.Option.none);

/* The document's listeners while a drag of the panel's top edge lasts.
   Kept here, not in resize_grip: the panel redraws during and after a
   drag, and a new grip must still find the listeners an old one added. */
let grip_listeners: ref(list(Js_of_ocaml.Dom_html.event_listener_id)) =
  ref([]);

/* The panel's top edge: drag it to make the panel any height, up to the
   top of the window. The drag sets the panel's style directly, as the
   sidebar's resize handle does, and panel_height keeps it for redraws. */
let resize_grip = (): Node.t => {
  open Js_of_ocaml;
  let bottom = ref(0.);
  let stop_listening = () => {
    List.iter(grip_listeners^, ~f=Dom_html.removeEventListener);
    grip_listeners := [];
  };
  let handle_mousemove = (event: Js.t(Dom_html.mouseEvent)) => {
    let y = Js.to_float(event##.clientY);
    let h =
      max(60, min(int_of_float(bottom^ -. y), int_of_float(bottom^)));
    panel_height := Some(h);
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      elem##.style##.height := Js.string(string_of_int(h) ++ "px")
    | None => ()
    };
    Js._true;
  };
  let handle_mouseup = _ => {
    stop_listening();
    Js._true;
  };
  let handle_mousedown = event => {
    Dom.preventDefault(event);
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      bottom := Js.to_float(elem##getBoundingClientRect##.bottom)
    | None => ()
    };
    /* a drag whose mouseup was missed (released outside the window) has
       left its listeners: one drag listens at a time */
    stop_listening();
    grip_listeners :=
      [
        Dom_html.addEventListener(
          Dom_html.document,
          Dom_html.Event.mousemove,
          Dom_html.handler(handle_mousemove),
          Js._false,
        ),
        Dom_html.addEventListener(
          Dom_html.document,
          Dom_html.Event.mouseup,
          Dom_html.handler(handle_mouseup),
          Js._false,
        ),
      ];
    Effect.Ignore;
  };
  div(
    ~attrs=[
      clss(["ci-expanded-grip"]),
      Attr.title("Drag to resize"),
      Attr.on_mousedown_js_of_ocaml(handle_mousedown),
    ],
    [],
  );
};

/* The panel over the bar, while it is open: what the bar inspects, its
   types and terms printed whole, on several lines (#2674). It follows the
   caret, and closes from the bar's toggle. */
let expanded_view =
    (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)): Node.t =>
  switch (globals.settings.inspector_expanded, globals.settings.core.statics) {
  | (false, _) =>
    /* a dragged height is for this opening only: a smaller window later
       must not inherit a panel taller than it */
    panel_height := Stdlib.Option.none;
    div_empty;
  | (_, false) => div_empty
  | (true, true) =>
    switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
    | None => div_empty
    | Some(ci) =>
      /* the status -- the types, and what is wrong -- not the header,
         which the bar still shows */
      bar_toggle := None;
      expanding := true;
      expansions_shown := [];
      let status =
        Fun.protect(
          ~finally=() => expanding := false,
          () => status_of_info(~globals, ~entry_value=cursor.entry_value, ci),
        );
      let height =
        switch (panel_height^) {
        | Some(h) => [
            Attr.create("style", "height: " ++ string_of_int(h) ++ "px"),
          ]
        | None => []
        };
      div(
        ~attrs=[Attr.id("ci-expanded"), clss(["ci-expanded"]), ...height],
        [
          resize_grip(),
          div(~attrs=[clss(["ci-expanded-body"])], [status]),
        ],
      );
    }
  };
