open Js_of_ocaml;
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
 * statics, goto, rename, introduce, select term, projectors) plus caret-anchored
 * positioning. Each `*_data` builder returns a `list(Menu.item(command))`
 * for one menu section; `get_sections` assembles them in order. */

/* Backward-compatible alias so call sites that reference
 * `ContextMenu.Model.{t, action, Open, Close, Toggle}` keep working. */
module Model = Menu;

let caret_line_height = (font_metrics: FontMetrics.t): float => {
  let row_height = font_metrics.row_height;
  let shadow = ShardDec.shadow_dy *. row_height;
  row_height +. shadow;
};

/* The menu hangs from the caret's line, below it or, where there is no room,
 * above it. In pixels from the code container's origin. It is position: fixed
 * (see FloatingElement): it usually extends past the code's top or bottom edge,
 * where the box a cell's code scrolls in (cell.css) would clip it. */
let pos_attrs = (point: Point.t, font_metrics: FontMetrics.t): list(Attr.t) => {
  let left = Float.of_int(point.col) *. font_metrics.col_width;
  let top = Float.of_int(point.row) *. font_metrics.row_height;
  let line_height = caret_line_height(font_metrics);
  [
    Attr.create("data-float-local-height", Float.to_string(line_height)),
    Attr.create("data-float-flip", "true"),
    Attr.create(
      "style",
      "position: fixed; visibility: hidden; top: 0; left: 0;",
    ),
    ...FloatingElement.code_anchor(~left, ~top),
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
  let introduce = () => Os.is_mac^ ? "⌘I" : "Ctrl+I";
  let select_current_term = () => Os.is_mac^ ? "⌘D" : "Ctrl+D";
  let cut = () => Os.is_mac^ ? "⌘X" : "Ctrl+X";
  let copy = () => Os.is_mac^ ? "⌘C" : "Ctrl+C";
  let paste = () => Os.is_mac^ ? "⌘V" : "Ctrl+V";

  /* Format a hotkeys-js chord (e.g. "cmd+shift+r", "ctrl+r", "F2") using
     the same convention as the static shortcuts above ("⌘⇧R", "Ctrl+R", "F2"). */
  let format_hotkey = (chord: string): string => {
    let rec split = (acc, s) =>
      switch (String.lsplit2(s, ~on='+')) {
      | Some((head, tail))
          when !String.is_empty(head) && !String.is_empty(tail) =>
        split([head, ...acc], tail)
      | Some(_)
      | None => List.rev([s, ...acc])
      };
    let fmt = part =>
      switch (String.lowercase(part)) {
      | "cmd" => KeybindingProj.mod_symbol(Meta)
      | "ctrl" => KeybindingProj.mod_symbol(Ctrl)
      | "alt" => KeybindingProj.mod_symbol(Alt)
      | "shift" => KeybindingProj.mod_symbol(Shift)
      | key => KeybindingProj.key_symbol(key)
      };
    String.concat(
      ~sep=Os.is_mac^ ? "" : "+",
      List.map(~f=fmt, split([], chord)),
    );
  };
};

/* What a menu row dispatches. Most rows are a plain editor action, but
 * Paste can't be: the text it inserts is only available from an async
 * system-clipboard read at click time, so the row carries the intent and
 * the view layer supplies the text (see CodeEditable.perform_from_menu). */
type command =
  | Perform(Action.t)
  | PasteFromClipboard
  /* Rename asks for the new name first (CodeEditable.PromptRename) */
  | RenameSymbol;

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
  | Some(InfoExp(_) | InfoPat(_) | InfoLabel(_)) when can_probe => [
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
  | Some(InfoExp(_) | InfoPat(_) | InfoLabel(_)) when can_type => [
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
    (info_map: Language.Statics.Map.t, ci: option(Language.Info.t))
    : list(Menu.item(command)) =>
  switch (Option.bind(ci, ~f=Language.Statics.Map.binding_site_of(info_map))) {
  | Some(_) => [
      action_item(
        ~shortcut=Shortcuts.goto_definition,
        "Goto definition",
        Action.Move(Goal(BindingSiteOfIndicatedVar)),
      ),
    ]
  | _ => []
  };

/* Offered wherever Rename has occurrences to rename: a binder, or a
   reference to one, all of whose occurrences are visible. */
let rename_data =
    (~overrides, info_map: Language.Statics.Map.t, z: Zipper.t)
    : list(Menu.item(command)) =>
  switch (Rename.occurrences(info_map, z)) {
  | Ok(_) => [
      command_item(
        ~shortcut=?
          Option.map(
            ShortcutAction.hotkey(~overrides, RenameSymbol),
            ~f=Shortcuts.format_hotkey,
          ),
        ShortcutAction.label(RenameSymbol),
        RenameSymbol,
      ),
    ]
  | Error(_) => []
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
        Introduce.can_introduce_exp_type(Introduce.introduced_type(ctx, ana)) => [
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
  /* As in Introduce.introduce: only these holes have an expected type to go
     by. */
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
let clipboard_data = (z: Zipper.t): list(Menu.item(command)) => {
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
  ];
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
        MakeTerm.for_projection(Piece.unparenthesize(syntax))
      | _ =>
        let* info = Indicated.ci_of(z, info_map);
        Language.Info.any_of(info);
      }
    | [Projector({ syntax, _ })] =>
      MakeTerm.for_projection(Piece.unparenthesize(syntax))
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
    switch (P.init(term)) {
    | Some(_) => Some(kind)
    | None =>
      if (P.elaborate_syntax) {
        switch (term) {
        | Exp(exp) =>
          let term_id = Language.Exp.rep_id(exp);
          switch (Language.Exp.find_by_id(term_id, elaborated)) {
          | Some(elab_exp) =>
            let+ _ = P.init(Exp(elab_exp));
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

    List.map(~f=make_item, kinds);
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

/* ============================================================
 * Menu assembly
 * ============================================================
 * To add a new menu item:
 * 1. Create a `*_data` function returning list(Menu.item(command))
 * 2. Add it to the appropriate section in get_sections below
 * ============================================================ */

let get_sections =
    (
      ~overrides,
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      z: Zipper.t,
    )
    : list(list(Menu.item(command))) => {
  let ci = Indicated.ci_of(z, info_map);
  [
    /* Section 1: Navigation & Selection */
    jump_to_binding_data(info_map, ci) @ select_current_term_data(),
    /* Section 2: Clipboard */
    clipboard_data(z),
    /* Section 3: Refactoring */
    rename_data(~overrides, info_map, z) @ introduce_data(ci),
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
      ~overrides=[],
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      z: Zipper.t,
    )
    : list(Menu.item(command)) =>
  flatten_sections(get_sections(~overrides, ~info_map, ~elaborated, z));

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
        ~info_map: Language.Statics.Map.t,
        ~elaborated: Language.Exp.t,
        ~zipper: Zipper.t,
        ~dispatch_menu: Menu.action => Ui_effect.t(unit),
        ~dispatch_action: command => Ui_effect.t(unit),
        state: Menu.t,
        key_str: string,
      )
      : option(Ui_effect.t(unit)) => {
    let items = get_all_items(~info_map, ~elaborated, zipper);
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

/* A result cell isolates its descendants, so even a fixed menu can paint
 * behind a neighbouring panel. Lift the backdrop and menu together, keeping
 * the editor ancestor that FloatingElement uses for the caret coordinates. */
module Layer =
  Attr.Hooks.Make_js_of_ocaml({
    module State = Unit;
    module Input = {
      type t = unit;
      let sexp_of_t = Sexplib0.Sexp_conv.sexp_of_unit;
      let combine = ((), ()) => ();
    };
    let init = ((), _) => ();
    let show = el =>
      if (JsUtil.connected(el)
          && Js.Optdef.test(Js.Unsafe.get(el, "showPopover"))
          && !Js.to_bool(el##matches(Js.string(":popover-open")))) {
        Js.Unsafe.meth_call(el, "showPopover", [||]) |> ignore;
        /* A closed popover has no box for the first layout pass. */
        FloatingElement.update_all();
      };
    let on_mount = `Schedule_animation_frame(((), (), el) => show(el));
    let update = (~old_input as (), ~new_input as (), (), el) => show(el);
    let destroy = ((), (), _) => ();
  });

/* Whether a press landed on the backdrop itself (not the menu) outside
 * the editor that owns the menu. */
let press_outside_editor = (evt: Js.t(Dom_html.pointerEvent)): bool =>
  switch (
    Js.Opt.to_option(evt##.target),
    Js.Opt.to_option(evt##.currentTarget),
  ) {
  | (Some(target), Some(layer)) when target == layer =>
    switch (JsUtil.find_ancestor_with_class(layer, "code-editor")) {
    | None => true
    | Some(editor) =>
      /* The editor rectangle can extend behind panels and clips. Skip
       * the backdrop and ask which editor owns the first visible hit. */
      let hits: Js.t(Js.js_array(Js.t(Dom_html.element))) =
        Js.Unsafe.meth_call(
          Dom_html.document,
          "elementsFromPoint",
          [|
            Js.Unsafe.inject(evt##.clientX),
            Js.Unsafe.inject(evt##.clientY),
          |],
        );
      switch (Js.Optdef.to_option(Js.array_get(hits, 1))) {
      | None => true
      | Some(hit) =>
        !
          Option.exists(
            Js.Opt.to_option(hit##closest(Js.string(".code-editor"))),
            ~f=phys_equal(editor),
          )
      };
    }
  | (Some(_), Some(_))
  | (Some(_), None)
  | (None, Some(_))
  | (None, None) => false
  };

/* The selected cell draws the menu, and no other. */
let element_id = "editor-context-menu";

let view =
    (
      ~overrides=[],
      ~inject: command => Ui_effect.t(unit),
      ~inject_menu: Menu.action => Ui_effect.t(unit),
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~info_map: Language.Statics.Map.t,
      ~elaborated: Language.Exp.t,
      ~font_metrics: FontMetrics.t,
      ~model: Menu.t,
      z: Haz3lcore.Zipper.t,
    )
    : Node.t => {
  let caret_point = Zipper.Caret.point(syntax.measured, z);
  let items = get_all_items(~overrides, ~info_map, ~elaborated, z);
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
    div(
      ~attrs=[
        Attr.classes(["context-menu-backdrop"]),
        Attr.create("popover", "manual"),
        Attr.create_hook("context-menu-layer", Layer.create()),
        Attr.on_wheel_js_of_ocaml(evt =>
          phys_equal(evt##.target, evt##.currentTarget)
            ? inject_menu(Menu.Close) : Virtual_dom.Vdom.Effect.Ignore
        ),
        /* The document listener closes on capture. Only clicks within
         * this editor should continue to its caret handler. */
        Attr.on_pointerdown_js_of_ocaml(evt =>
          press_outside_editor(evt)
            ? Virtual_dom.Vdom.Effect.Stop_propagation
            : Virtual_dom.Vdom.Effect.Ignore
        ),
      ],
      [
        div(
          ~attrs=[
            Attr.id(element_id),
            Attr.classes(["context-menu", "nut-menu", "floating-fixed"]),
            ...pos_attrs(caret_point, font_metrics),
          ],
          [div_c("group", [div_c("contents", menu_items)])],
        ),
      ],
    );
  };
};
