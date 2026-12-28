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

let body =
    (
      ~zoom,
      ~open_cell,
      ~edit,
      ~overrides,
      ~inject,
      ~toggle,
      ~problems,
      cell: CellEditor.Model.t,
      control,
    ) => {
  let editor = cell.editor.editor;
  let syntax = editor.syntax;
  /* Completion sees a parsed assistant offer. Like Program.divide,
     read only the committed rows, including for menu previews. */
  let segment =
    CompletionQuery.engine_seg(
      ~syntax,
      Buffer.buffer_clear(editor.state.zipper),
    );
  let terms =
    List.is_empty(syntax.missing_shards)
    && phys_equal(segment, syntax.segment)
      ? Some(syntax.terms) : None;
  let entries =
    Outline.build(~root=syntax.root, ~terms?, control.outline, segment);
  control.paths = EntryPath.update(control.paths, entries);
  control.marks =
    OutlineTree.request(
      ~program=segment,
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
    ~zoom,
    ~open_cell,
    ~overrides,
    ~rename=id => edit(CodeEditable.Update.RenameField(Open(Some(id)))),
    ~context={
      root: syntax.root,
      program: segment,
      paths: control.paths,
      entries,
    },
    ~edit=
      (ids, op) => {
        control.jumped = (
          switch (op) {
          | Move(_) => List.hd(ids)
          | Delete
          | Duplicate => None
          }
        );
        edit(Perform(EditEntries(ids, op)));
      },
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

let view =
    (
      ~globals: Globals.t,
      ~problems,
      ~zoom,
      ~open_cell,
      ~edit,
      ~toggle,
      cell,
      control,
    ) => {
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
      visible ? PanelResize.width_attr(width) : Attr.class_("closed"),
    ],
    visible
      ? [
        button,
        body(
          ~edit,
          ~zoom,
          ~open_cell,
          ~overrides=globals.settings.shortcut_overrides,
          ~inject,
          ~toggle,
          ~problems,
          cell,
          Lazy.force(control),
        ),
        PanelResize.view(
          ~side=Left,
          ~minimum=144,
          ~maximum=min(672, Dom_html.window##.innerWidth / 2),
          ~save=w => inject(Set(OutlineWidth(w))),
          width,
        ),
      ]
      : [button],
  );
};
