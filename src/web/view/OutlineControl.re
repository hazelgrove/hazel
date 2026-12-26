open Haz3lcore;
open Util;
open Virtual_dom.Vdom;
open Js_of_ocaml;

/* One instance per code slide. Like its program, it survives a slide
   switch. Nothing here is part of the saved program. */
type t = {
  outline: Outline.cache,
  mutable paths: EntryPath.t,
  mutable jumped: option(Id.t),
  mutable marks: OutlineTree.t,
  panel: OutlineSidebar.cache,
};
let create = (~folded, ()) => {
  outline: Outline.create(),
  paths: EntryPath.empty,
  jumped: None,
  marks: OutlineTree.empty,
  panel: OutlineSidebar.create(~folded, ()),
};

let toggle = (control, id) => OutlineSidebar.toggle(control.panel, id);
/* Until the outline is drawn there are no rows to check the folds against. */
let folded = control => {
  let folds = OutlineSidebar.folded(control.panel);
  phys_equal(control.paths, EntryPath.empty)
    ? folds
    : List.filter(folds, ~f=id =>
        !List.is_empty(EntryPath.of_piece(control.paths, id))
      );
};

let body = (~inject, ~toggle, ~problems, cell: CellEditor.Model.t, control) => {
  let editor = cell.editor.editor;
  let syntax = editor.syntax;
  let terms =
    List.is_empty(syntax.missing_shards) ? Some(syntax.terms) : None;
  let entries =
    Outline.build(
      ~root=syntax.root,
      ~terms?,
      control.outline,
      syntax.segment,
    );
  control.paths = EntryPath.update(control.paths, entries);
  control.marks =
    OutlineTree.request(
      ~syntax,
      ~paths=control.paths,
      ~problems,
      ~statics=cell.editor.statics,
      ~evaluation=cell.result,
      control.marks,
    );
  let jumped = control.jumped;
  let path = EntryPath.at_caret(~jumped?, control.paths, editor.state.zipper);
  control.jumped =
    Option.filter(control.jumped, ~f=id =>
      Option.exists(List.last(path), ~f=e => Id.equal(e.id, id))
    );
  OutlineSidebar.view(
    ~jump=
      id => {
        control.jumped = Some(id);
        inject(Globals.Action.JumpToTile(id));
      },
    ~toggle,
    ~path,
    ~marks=control.marks,
    control.panel,
    entries,
  );
};

let px = n => Int.to_string(n) ++ "px";

/* Drag locally with pointer capture. Only the final size is a settings
   change, so drawing the handle never asks the editor to recalculate. */
let resize = (~inject: Globals.Action.t => Effect.t(unit), width) => {
  let minimum = 144;
  let maximum = max(minimum, min(672, Dom_html.window##.innerWidth / 2));
  let clamp = n => max(minimum, min(maximum, n));
  let set = w => inject(Set(OutlineWidth(clamp(w))));
  let drag = (phase, evt) => {
    let p = Pointer.Event.mk(evt);
    let pointer = Pointer.Event.id_of(evt);
    switch (Js.Opt.to_option(p.current_target)) {
    | Some(handle)
        when Poly.equal(phase, `Start) && Poly.equal(p.button, Left) =>
      Dom.preventDefault(evt);
      JsUtil.setPointerCapture(handle, pointer);
      Effect.Ignore;
    | Some(handle) when JsUtil.hasPointerCapture(handle, pointer) =>
      let panel = JsUtil.get_elem_by_id("outline-sidebar");
      let w = Poly.equal(phase, `Cancel) ? width : clamp(p.loc.col);
      panel##.style##.width := Js.string(px(w));
      switch (phase) {
      | `End =>
        JsUtil.releasePointerCapture(handle, pointer);
        set(w);
      | `Start
      | `Move
      | `Cancel => Effect.Ignore
      };
    | _ => Effect.Ignore
    };
  };
  Node.div(
    ~attrs=[
      Attr.class_("outline-resize"),
      Attr.tabindex(0),
      Attr.title("Resize outline"),
      Attr.create("role", "separator"),
      Attr.create("aria-label", "Outline width"),
      Attr.create("aria-orientation", "vertical"),
      Attr.create("aria-valuemin", Int.to_string(minimum)),
      Attr.create("aria-valuemax", Int.to_string(maximum)),
      Attr.create("aria-valuenow", Int.to_string(clamp(width))),
      Attr.on_pointerdown_js_of_ocaml(drag(`Start)),
      Attr.on_pointermove_js_of_ocaml(drag(`Move)),
      Attr.on_pointerup_js_of_ocaml(drag(`End)),
      Attr.on_pointercancel_js_of_ocaml(drag(`Cancel)),
      Attr.on_keydown_js_of_ocaml(evt =>
        switch (Key.mk(KeyDown, evt).key) {
        | D(("ArrowLeft" | "ArrowRight") as key) =>
          Dom.preventDefault(evt);
          Dom_html.stopPropagation(evt);
          set(
            clamp(width) + (String.equal(key, "ArrowRight") ? 16 : (-16)),
          );
        | _ => Effect.Ignore
        }
      ),
    ],
    [],
  );
};

let view = (~globals: Globals.t, ~problems, ~toggle, cell, control) => {
  let inject = globals.inject_global;
  let visible =
    switch (globals.settings.outline_visible) {
    | Some(v) => v
    | None => Dom_html.window##.innerWidth >= 900
    };
  let width = globals.settings.outline_width;
  let title = visible ? "Hide outline" : "Show outline";
  let shortcut =
    ShortcutAction.hotkey(
      ~overrides=globals.settings.shortcut_overrides,
      FocusOutline,
    );
  let (title_attr, keys) =
    switch (shortcut) {
    | None => (Attr.title(title), Attr.empty)
    | Some(chord) =>
      let parts = String.split(chord, ~on='+');
      let format = f => String.concat(~sep="+", List.map(parts, ~f));
      /* ARIA uses the KeyboardEvent key names. */
      let aria =
        format(
          fun
          | "ctrl" => "Control"
          | "cmd" => "Meta"
          | ("left" | "right" | "up" | "down") as dir =>
            "Arrow" ++ String.capitalize(dir)
          | k => String.capitalize(k),
        );
      (
        Attr.title(
          title ++ " (" ++ format(String.capitalize) ++ " to focus)",
        ),
        Attr.create("aria-keyshortcuts", aria),
      );
    };
  let button =
    Node.button(
      ~attrs=[
        Attr.id("outline-toggle"),
        Attr.create("type", "button"),
        title_attr,
        Attr.create("aria-label", title),
        Attr.create("aria-expanded", Bool.to_string(visible)),
        keys,
        Attr.on_click(_ => inject(Set(ShowOutline(!visible)))),
      ],
      [
        Node.span([Node.text("Outline")]),
        Node.span(
          ~attrs=[Attr.class_("outline-collapse")],
          [Node.text(visible ? {js|‹|js} : {js|›|js})],
        ),
      ],
    );
  Node.div(
    ~key="outline",
    ~attrs=[
      Attr.id("outline-sidebar"),
      Attr.tabindex(-1),
      OutlineFollow.escape,
      visible
        ? Attr.create("style", "width: " ++ px(width))
        : Attr.class_("closed"),
    ],
    visible
      ? [
        button,
        body(~inject, ~toggle, ~problems, cell, Lazy.force(control)),
        resize(~inject, width),
      ]
      : [button],
  );
};
