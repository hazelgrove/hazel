open Haz3lcore;
open Util;
open Util.OptUtil.Syntax;
open WebUtil;
open Node;
open Poly;

/* Editor right-click context menu.
 *
 * State, rendering, and keyboard handling all live in `Util.Menu`. This
 * file is the editor-specific *contents*: builders for the rows (probe,
 * statics, goto, introduce, select term, projectors) plus caret-anchored
 * positioning. Each `*_data` builder returns a `list(Menu.item(command))`
 * for one menu section; `get_sections` assembles them in order. */

/* Backward-compatible alias so call sites that reference
 * `ContextMenu.Model.{t, action, Open, Close, Toggle}` keep working. */
module Model = Menu;

/* Menu dimensions for viewport calculations */
let menu_height_estimate = 260.0; /* px */
let menu_width_estimate = 180.0; /* px - based on min-width: 160px + padding */

/* CSS class for the editor menu's open direction. The column menu has its
 * own `cm-*` class scheme keyed to th-anchored transforms, so this mapping
 * stays local to the editor menu. */
let direction_class = (dir: Menu.open_direction): string =>
  switch (dir) {
  | { vertical: `Down, horizontal: `Right } => "open-down-right"
  | { vertical: `Down, horizontal: `Left } => "open-down-left"
  | { vertical: `Up, horizontal: `Right } => "open-up-right"
  | { vertical: `Up, horizontal: `Left } => "open-up-left"
  };

let caret_menu_gap = 0.0;

let caret_bottom_offset = (font_metrics: FontMetrics.t): float => {
  let row_height = font_metrics.row_height;
  let shadow = ShardDec.shadow_dy *. row_height;
  row_height +. shadow;
};

/* Where the menu's corner goes, in pixels from the code container's
 * origin. The menu is position: fixed (see FloatingElement): it usually
 * extends past the code's top or bottom edge, where the box a cell's code
 * scrolls in (cell.css) would clip it. */
let pos_attrs =
    (
      point: Point.t,
      font_metrics: FontMetrics.t,
      direction: Menu.open_direction,
    )
    : list(Attr.t) => {
  let left = Float.of_int(point.col) *. font_metrics.col_width;
  let caret_top = Float.of_int(point.row) *. font_metrics.row_height;
  let caret_bottom = caret_top +. caret_bottom_offset(font_metrics);
  let top =
    switch (direction.vertical) {
    | `Down => caret_bottom +. caret_menu_gap
    | `Up => caret_top -. caret_menu_gap
    };
  [
    Attr.create("data-float-anchor-class", "code-container"),
    Attr.create("data-float-local-top", Float.to_string(top)),
    Attr.create("data-float-local-left", Float.to_string(left)),
    Attr.create(
      "style",
      "position: fixed; visibility: hidden; top: 0; left: 0;",
    ),
  ];
};

/* ============================================================
 * Menu item builders
 * ============================================================ */

/* Keyboard shortcuts - platform-dependent */
module Shortcuts = {
  let manual_probe = () => Os.is_mac^ ? "⌘E" : "Ctrl+E";
  let goto_definition = "F12";
  let fold = () => Os.is_mac^ ? "⌥F" : "Alt+F";
  let type_annotation = () => Os.is_mac^ ? "⌥T" : "Alt+T";
  let livelit = () => Os.is_mac^ ? "⌥L" : "Alt+L";
  let placement = () => Os.is_mac^ ? "⌥S" : "Alt+S";
  let introduce = () => Os.is_mac^ ? "⌘I" : "Ctrl+I";
  let select_current_term = () => Os.is_mac^ ? "⌘D" : "Ctrl+D";
  let cut = () => Os.is_mac^ ? "⌘X" : "Ctrl+X";
  let copy = () => Os.is_mac^ ? "⌘C" : "Ctrl+C";
  let paste = () => Os.is_mac^ ? "⌘V" : "Ctrl+V";
};

/* What a menu row dispatches. Most rows are a plain editor action, but
 * Paste can't be: the text it inserts is only available from an async
 * system-clipboard read at click time, so the row carries the intent and
 * the view layer supplies the text (see CodeEditable.perform_from_menu). */
type command =
  | Perform(Action.t)
  | PasteFromClipboard
  /* A link to what is under the cursor. Like Paste, not an editor action:
     the URL is assembled from things the editor does not know -- which slide
     this is and what the sidebar is showing -- and written to the system
     clipboard (see CodeEditable.perform_from_menu). */
  | CopyDeepLink;

let action_item = (~shortcut=?, ~tooltip=?, ~enabled=true, label, action) =>
  Menu.action_item(
    ~decoration=?shortcut,
    ~tooltip?,
    ~enabled,
    label,
    Perform(action),
  );

let command_item = (~shortcut=?, ~tooltip=?, ~enabled=true, label, command) =>
  Menu.action_item(
    ~decoration=?shortcut,
    ~tooltip?,
    ~enabled,
    label,
    command,
  );

let probe_data =
    (
      ~can_probe: bool,
      ~is_def: bool,
      probe_status: ProbeTargets.probe_status,
      ci: option(Language.Info.t),
    )
    : list(Menu.item(command)) =>
  switch (ci) {
  | Some(InfoExp(_) | InfoPat(_)) when can_probe => [
      action_item(
        ~shortcut=Shortcuts.manual_probe(),
        if (is_def) {
          switch (probe_status) {
          | Multi => "Remove multi probe"
          | Manual(_) => "Remove probe"
          | Statics(_) => "Switch to multi probe"
          | Ephemeral(_) => "Hide probe"
          | Suppressed(_) => "Show probe"
          | Non => "Add multi probe"
          };
        } else {
          switch (probe_status) {
          | Manual(_) => "Remove probe"
          | Multi => "Remove probe"
          | Statics(_) => "Switch to probe"
          | Ephemeral(_) => "Hide probe"
          | Suppressed(_) => "Show probe"
          | Non => "Add probe"
          };
        },
        Action.Probe(ToggleManual),
      ),
    ]
  | _ => []
  };

let type_annotation_data =
    (
      ~can_type: bool,
      probe_status: ProbeTargets.probe_status,
      ci: option(Language.Info.t),
    )
    : list(Menu.item(command)) =>
  switch (ci) {
  | Some(InfoExp(_) | InfoPat(_)) when can_type => [
      action_item(
        ~shortcut=Shortcuts.type_annotation(),
        switch (probe_status) {
        | Statics(_) => "Remove type probe"
        | Manual(_)
        | Multi => "Switch to type probe"
        | Ephemeral(_)
        | Suppressed(_)
        | Non => "Add type probe"
        },
        Action.Probe(ToggleStatics),
      ),
    ]
  | _ => []
  };

let jump_to_binding_data =
    (ci: option(Language.Info.t)): list(Menu.item(command)) =>
  switch (Option.bind(ci, ~f=Language.Info.get_binding_site)) {
  | Some(_) => [
      action_item(
        ~shortcut=Shortcuts.goto_definition,
        "Goto definition",
        Action.Move(Goal(BindingSiteOfIndicatedVar)),
      ),
    ]
  | _ => []
  };

let introduce_data =
    (ci: option(Language.Info.t)): list(Menu.item(command)) =>
  switch (ci) {
  | Some(
      Language.Info.InfoExp({
        cls: Exp(EmptyHole),
        message: Language.Message.Exp(Common(Ana(Consistent({ ana, _ })))),
        ctx,
        _,
      }),
    )
      when
        Introduce.can_introduce_exp_type(Language.MatchedTyp.head(ctx, ana)) => [
      action_item(
        ~shortcut=Shortcuts.introduce(),
        "Introduce",
        Action.Introduce,
      ),
    ]
  | Some(
      Language.Info.InfoPat({
        cls: Pat(EmptyHole),
        message: Language.Message.Pat(Common(Ana(Consistent({ ana, _ })))),
        ctx,
        _,
      }),
    )
      when
        Introduce.can_introduce_pat_type(Language.MatchedTyp.head(ctx, ana)) => [
      action_item(
        ~shortcut=Shortcuts.introduce(),
        "Introduce",
        Action.Introduce,
      ),
    ]
  | _ => []
  };

/* Cut/Copy/Paste rows. Dispatch goes through CodeEditable's
 * clipboard-aware inject: Copy/Cut write the system clipboard before the
 * action is performed, and Paste asks for a system-clipboard read whose
 * result becomes the real Paste action.
 *
 * Cut/Copy gray out on an empty selection; Paste never does. The web has
 * no way to see whether the clipboard is empty short of reading it, and
 * that read is permission-gated and async (Chrome prompts once per
 * origin, Firefox and Safari on every read) — so checking on menu-open
 * would prompt on every right-click. Rich web editors (Google Docs, VS
 * Code for the Web) leave Paste enabled for the same reason and only
 * find out at click time. */
let clipboard_data =
    (~linkable: bool, z: Zipper.t): list(Menu.item(command)) => {
  let has_selection = !Selection.is_empty(z.selection);
  [
    action_item(
      ~shortcut=Shortcuts.cut(),
      ~enabled=has_selection,
      "Cut",
      Action.Cut,
    ),
    action_item(
      ~shortcut=Shortcuts.copy(),
      ~enabled=has_selection,
      "Copy",
      Action.Copy,
    ),
    command_item(~shortcut=Shortcuts.paste(), "Paste", PasteFromClipboard),
  ]
  /* Only where a link can name where it lands: the documentation deck
     addresses its slides by name, and nothing else does yet, so elsewhere
     the row would copy a link back to whatever the follower had open. */
  @ (
    linkable
      ? [
        command_item(
          ~tooltip=
            "Copy a link to this term, on this slide, with the sidebar as it is",
          "Copy URL",
          CopyDeepLink,
        ),
      ]
      : []
  );
};

let select_current_term_data = (): list(Menu.item(command)) => [
  action_item(
    ~shortcut=Shortcuts.select_current_term(),
    "Select term",
    Action.Select(Term(Current)),
  ),
];

module Projectors = {
  let target_term = (z: Zipper.t, info_map: Language.Statics.Map.t) =>
    switch (z.selection.content) {
    | [] =>
      switch (Indicated.for_index(z)) {
      | Some({ piece: Projector({ syntax, _ }), _ }) =>
        MakeTerm.for_projection(syntax)
      | _ =>
        let* info = Indicated.ci_of(z, info_map);
        Language.Info.any_of(info);
      }
    | [Projector({ syntax, _ })] => MakeTerm.for_projection(syntax)
    | seg => MakeTerm.for_projection(seg)
    };

  let is_applicable =
      (
        z: Zipper.t,
        info_map: Language.Statics.Map.t,
        ~elaborated: Language.Exp.t,
        kind: ProjectorCore.Kind.t,
      )
      : option(ProjectorCore.Kind.t) => {
    let (module P) = ProjectorInit.to_module(kind);
    let* term = target_term(z, info_map);
    switch (P.init(term, [])) {
    | Some(_) => Some(kind)
    | None =>
      if (P.elaborate_syntax) {
        switch (term) {
        | Exp(exp) =>
          let term_id = Language.Exp.rep_id(exp);
          switch (Language.Exp.find_by_id(term_id, elaborated)) {
          | Some(elab_exp) =>
            let+ _ = P.init(Exp(elab_exp), []);
            kind;
          | None => None
          };
        | _ => None
        };
      } else {
        None;
      }
    };
  };

  let indicated_kind = (z: Zipper.t): option(ProjectorCore.Kind.t) => {
    let* { piece, _ } = Indicated.for_index(z);
    switch (piece) {
    | Projector({ kind, _ }) => Some(kind)
    | _ => None
    };
  };

  let indicated_placement = (z: Zipper.t): option(ProjectorCore.Placement.t) => {
    let* { piece, _ } = Indicated.for_index(z);
    switch (piece) {
    | Projector({ placement, _ }) => Some(placement)
    | _ => None
    };
  };

  /* Dock/undock the indicated projector's primary UI to the sidebar */
  let placement_data = (z: Zipper.t): list(Menu.item(command)) =>
    switch (indicated_placement(z)) {
    | None => []
    | Some(placement) => [
        action_item(
          ~shortcut=Shortcuts.placement(),
          switch (placement) {
          | Inline => "Move to sidebar"
          | Sidebar => "Move inline"
          },
          Action.Project(TogglePlacement),
        ),
      ]
    };

  let shortcut_of =
      (
        ~chosen_livelit: option(ProjectorCore.Kind.t),
        kind: ProjectorCore.Kind.t,
      )
      : option(string) =>
    switch (kind) {
    | Fold => Some(Shortcuts.fold())
    | Statics => Some(Shortcuts.type_annotation())
    | _ when chosen_livelit == Some(kind) => Some(Shortcuts.livelit())
    | _ => None
    };

  let display_name = (kind: ProjectorCore.Kind.t): string =>
    switch (kind) {
    | Fold => "Fold"
    | Statics => "Statics"
    | Checkbox => "Checkbox"
    | Slider => "Slider"
    | SliderF => "SliderF"
    | Card => "Card"
    | TextArea => "Text"
    | Csv => "CSV"
    | Table => "Table"
    | Livelit => "Livelit"
    | HTML => "HTML"
    | Keybinding => "Keybinding"
    | Color => "Color"
    | Probe => "Probe" /* shouldn't appear in menu */
    };

  let applicable_kinds =
      (
        z: Zipper.t,
        info_map: Language.Statics.Map.t,
        ~elaborated: Language.Exp.t,
      )
      : list(ProjectorCore.Kind.t) => {
    let fold_applicable =
      is_applicable(z, info_map, ~elaborated, Fold) |> Option.to_list;
    let livelit_applicable =
      List.filter_map(
        ~f=is_applicable(z, info_map, ~elaborated),
        ProjectorCore.Kind.livelit_projectors,
      );
    ListUtil.dedup(fold_applicable @ livelit_applicable);
  };

  let actions_data =
      (
        z: Zipper.t,
        info_map: Language.Statics.Map.t,
        ~elaborated: Language.Exp.t,
      )
      : list(Menu.item(command)) => {
    let current_kind = indicated_kind(z);
    let applicable = applicable_kinds(z, info_map, ~elaborated);
    let kinds =
      switch (current_kind) {
      | Some(k) when !List.mem(applicable, k, ~equal=Poly.equal) =>
        applicable @ [k]
      | _ => applicable
      };
    let chosen_livelit =
      List.find(
        ~f=
          kind =>
            List.mem(
              ProjectorCore.Kind.livelit_projectors,
              kind,
              ~equal=Poly.equal,
            ),
        applicable,
      );

    let make_item = (kind: ProjectorCore.Kind.t): Menu.item(command) => {
      let name = display_name(kind);
      let shortcut = shortcut_of(~chosen_livelit, kind);
      let prefix =
        switch (current_kind) {
        | Some(k) when k == kind => "Remove"
        | Some(_) => "Switch to"
        | None => "Add"
        };
      action_item(
        ~shortcut?,
        prefix ++ " " ++ name,
        Action.Project(SetIndicated(Specific(kind))),
      );
    };

    List.map(~f=make_item, kinds) @ placement_data(z);
  };
};

let refractor_actions_data =
    (
      ~ci: option(Language.Info.t),
      info_map: Language.Statics.Map.t,
      z: Zipper.t,
    )
    : list(Menu.item(command)) => {
  let id = Indicated.index(z) |> Option.value(~default=Id.invalid);
  let probe_status = ProbeTargets.probe_status(id, info_map, z.refractors);
  let can_probe = ProbePerform.can_probe(id, info_map);
  let can_statics = ProbePerform.can_statics(id, info_map);
  let is_def = ProbePerform.is_definition_form(id, info_map);
  probe_data(~can_probe, ~is_def, probe_status, ci)
  @ type_annotation_data(~can_type=can_statics, probe_status, ci);
};

/* Actions contributed by the projector whose splice hosts the caret.
 * Only the innermost host is consulted: for a table nested inside a
 * table cell, the menu shows the inner table's actions. */
module SpliceHost = {
  let rec find_host =
          (splice_id: Id.t, seg: Segment.t): option(Base.projector) =>
    List.find_map(seg, ~f=(p: Base.piece) =>
      switch (p) {
      | Projector(pr) =>
        List.exists(Segment.direct_splices(pr.syntax), ~f=(s: Base.splice) =>
          Id.equal(s.id, splice_id)
        )
          ? Some(pr) : find_host(splice_id, pr.syntax)
      | Splice(s) => find_host(splice_id, s.content)
      | Tile(t) => List.find_map(t.children, ~f=find_host(splice_id))
      | Grout(_)
      | Secondary(_) => None
      }
    );

  let data =
      (
        ~syntax: CachedSyntax.t,
        ~info_map: Language.Statics.Map.t,
        ~dynamics: Language.Dynamics.Map.t,
        ~elaborated: Language.Exp.t,
        z: Zipper.t,
      )
      : list(Menu.item(command)) =>
    {
      let* splice_id = Zipper.splice_context(z);
      /* Search the full document segment from the zipper: in a splice
       * sub-editor, [syntax]'s main_splice is swapped to the splice's
       * own frame, whose segment doesn't contain the host projector. */
      let* pr = find_host(splice_id, Zipper.unselect_and_zip(z));
      let+ (idx, _) =
        List.findi(syntax.projector_list, ~f=(_, id) => Id.equal(id, pr.id));
      let (module P) = ProjectorInit.to_module(pr.kind);
      let info =
        ProjectorInfo.mk_info(
          pr,
          ~sample_focus=z.refractors.sample_focus,
          ~statics=info_map,
          ~dynamics,
          ~elaborated=Some(elaborated),
        );
      P.context_actions(pr.model, info, ~splice=splice_id)
      |> List.map(~f=({ label, action }: ProjectorBase.context_action) =>
           action_item(label, ProjectorView.handle(idx, pr.kind, action))
         );
    }
    |> Option.value(~default=[]);
};

/* ============================================================
 * Menu assembly
 * ============================================================
 * To add a new menu item:
 * 1. Create a `*_data` function returning list(Menu.item(command))
 * 2. Add it to the appropriate section in get_sections below
 * ============================================================ */

let get_sections =
    (
      ~linkable: bool,
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      ~syntax: CachedSyntax.t,
      ~dynamics: Language.Dynamics.Map.t,
      z: Zipper.t,
    )
    : list(list(Menu.item(command))) => {
  let ci = Indicated.ci_of(z, info_map);
  [
    /* Section 0: Actions from the projector hosting the caret's splice */
    SpliceHost.data(~syntax, ~info_map, ~dynamics, ~elaborated, z),
    /* Section 1: Navigation & Selection */
    jump_to_binding_data(ci) @ select_current_term_data(),
    /* Section 2: Clipboard */
    clipboard_data(~linkable, z),
    /* Section 3: Refactoring */
    introduce_data(ci),
    /* Section 4: Probes/Statics (refractors) */
    refractor_actions_data(~ci, info_map, z),
    /* Section 5: Projectors (fold, livelits) */
    Projectors.actions_data(z, info_map, ~elaborated),
  ]
  |> List.filter(~f=section => section != []);
};

/* Flatten sections by interspersing `Menu.Divider` between non-empty ones. */
let flatten_sections =
    (sections: list(list(Menu.item(command)))): list(Menu.item(command)) =>
  sections
  |> List.filter(~f=section => !List.is_empty(section))
  |> List.intersperse(~sep=[Menu.divider])
  |> List.concat;

let get_all_items =
    (
      ~linkable: bool,
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      ~syntax: CachedSyntax.t,
      ~dynamics: Language.Dynamics.Map.t,
      z: Zipper.t,
    )
    : list(Menu.item(command)) =>
  flatten_sections(
    get_sections(~linkable, ~info_map, ~elaborated, ~syntax, ~dynamics, z),
  );

/* ============================================================
 * Update + keyboard
 * ============================================================ */

module WithContext = {
  /* Menu.update is pure; render/keyboard clamp internally. The context
   * params remain in the signature to avoid churning call sites. */
  let update =
      (
        ~info_map as _: Language.Statics.Map.t,
        ~elaborated as _: Language.Exp.t,
        ~zipper as _: Zipper.t,
        action: Menu.action,
        state: Menu.t,
      )
      : Menu.t =>
    Menu.update(action, state);

  /* Adapter for ContextMenuListener.sync(~handle_key). Returns
   * `Some(effect)` for handled keys, `None` to let the editor see them. */
  let handle_listener_key =
      (
        ~linkable: bool,
        ~info_map: Language.Statics.Map.t,
        ~elaborated: Language.Exp.t,
        ~syntax: CachedSyntax.t,
        ~dynamics: Language.Dynamics.Map.t,
        ~zipper: Zipper.t,
        ~dispatch_menu: Menu.action => Ui_effect.t(unit),
        ~dispatch_action: command => Ui_effect.t(unit),
        state: Menu.t,
        key_str: string,
      )
      : option(Ui_effect.t(unit)) => {
    let items =
      get_all_items(
        ~linkable,
        ~info_map,
        ~elaborated,
        ~syntax,
        ~dynamics,
        zipper,
      );
    Menu.key_dispatcher(
      ~items,
      ~dispatch_menu,
      ~dispatch_action,
      state,
      key_str,
    );
  };
};

/* ============================================================
 * View
 * ============================================================ */

/* Pick a direction by treating the caret as a zero-size anchor at
 * (caret_left, caret_bottom) in viewport coordinates, then routing
 * through the shared `Menu.{space_from, direction_of}` helpers. */
let get_direction =
    (point: Point.t, font_metrics: FontMetrics.t): Menu.open_direction => {
  let container_opt =
    try(Some(JsUtil.get_elem_by_selector(".code-container"))) {
    | _ => None
    };
  switch (container_opt) {
  | None => {
      vertical: `Down,
      horizontal: `Right,
    }
  | Some(container) =>
    let rect = container##getBoundingClientRect;
    let caret_left =
      Js_of_ocaml.Js.to_float(rect##.left)
      +. Float.of_int(point.col)
      *. font_metrics.col_width;
    let caret_top =
      Js_of_ocaml.Js.to_float(rect##.top)
      +. Float.of_int(point.row + 1)
      *. font_metrics.row_height;
    let space =
      Menu.space_from(
        ~anchor_top=caret_top,
        ~anchor_bot=caret_top,
        ~anchor_left=caret_left,
        ~anchor_right=caret_left,
      );
    Menu.direction_of(
      ~menu_height=menu_height_estimate,
      ~menu_width=menu_width_estimate,
      space,
    );
  };
};

let view =
    (
      ~linkable: bool,
      ~inject: command => Ui_effect.t(unit),
      ~inject_menu: Menu.action => Ui_effect.t(unit),
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~font_metrics: FontMetrics.t,
      ~model: Menu.t,
      z: Haz3lcore.Zipper.t,
    )
    : Node.t => {
  let caret_point = Zipper.Caret.point(CachedSyntax.measured(syntax), z);
  let items =
    get_all_items(~linkable, ~info_map, ~elaborated, ~syntax, ~dynamics, z);
  let menu_items =
    Menu.render(
      ~inject_action=inject,
      ~inject_menu,
      ~item_class="named-menu-item",
      ~items,
      model,
    );

  if (List.is_empty(menu_items)) {
    div([]);
  } else {
    let direction = get_direction(caret_point, font_metrics);
    let dir_class = direction_class(direction);
    div(
      ~attrs=[
        Attr.classes([
          "context-menu",
          "nut-menu",
          "floating-fixed",
          dir_class,
        ]),
        ...pos_attrs(caret_point, font_metrics, direction),
      ],
      [div_c("group", [div_c("contents", menu_items)])],
    );
  };
};
