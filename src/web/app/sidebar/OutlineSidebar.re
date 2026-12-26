open Virtual_dom.Vdom;
open Node;
open Util;
open Haz3lcore.Outline;

let sign: kind => string =
  fun
  | Module => {js|⛁|js}
  | Function => {js|ƒ|js}
  | Value => {js|·|js}
  | Type => {js|τ|js}
  | Theorem => {js|⊢|js}
  | Test => {js|◦|js}
  | Use => {js|↓|js}
  | Statement => ";"
  | Result => {js|⇒|js};

type display = {
  depth: int,
  parent: option(Id.t),
  expanded: option(bool),
  current: bool,
  errors: int,
  status: option(Language.TestStatus.t),
};

let row =
    (
      ~zoom,
      ~open_cell,
      ~jump: Id.t => Effect.t(unit),
      ~actions,
      ~toggle,
      { depth, parent, expanded, current, errors, status },
      entry,
    ) => {
  let glyph = sign(entry.kind);
  let kind =
    Option.value_map(entry.cls, ~default="Result", ~f=Language.Cls.show);
  let id = entry.id;
  let jump = () => jump(id);
  let arrow =
    switch (expanded) {
    | None => Node.none
    | Some(open_) =>
      span(
        ~attrs=[
          Attr.class_("outline-arrow"),
          Attr.title((open_ ? "Fold " : "Expand ") ++ entry.label),
          Attr.on_pointerdown_js_of_ocaml(evt => {
            Js_of_ocaml.Dom.preventDefault(evt);
            Effect.Ignore;
          }),
          Attr.on_click_js_of_ocaml(evt => {
            Js_of_ocaml.Dom_html.stopPropagation(evt);
            toggle();
          }),
        ],
        [text(open_ ? {js|▾|js} : {js|▸|js})],
      )
    };
  let title =
    switch (entry.kind) {
    | Use => kind ++ " (" ++ entry.label ++ ")"
    | Statement when String.equal(entry.label, "statement") => kind
    | Result => kind
    | Test when String.equal(entry.label, "test") => kind
    | Module
    | Function
    | Value
    | Type
    | Theorem
    | Test
    | Statement => kind ++ " " ++ entry.label
    };
  let (glyph, cls, title) =
    switch (status) {
    | None => (glyph, "", title)
    | Some(Pass) => ({js|✓|js}, "passing", title ++ " (passing)")
    | Some(Fail) => ({js|✗|js}, "failing", title ++ " (failing)")
    | Some(Indet) => ("?", "indeterminate", title ++ " (indeterminate)")
    };
  let title =
    switch (errors) {
    | 0 => title
    | 1 => title ++ " (1 error)"
    | n => title ++ " (" ++ Int.to_string(n) ++ " errors)"
    };
  let action = (cmd, label, icon, on_click) =>
    button(
      ~attrs=[
        Attr.class_("open-cell"),
        Attr.title(snd(OutlineCommand.label(cmd))),
        Attr.create("aria-label", label),
        Attr.on_click_js_of_ocaml(evt => {
          Js_of_ocaml.Dom_html.stopPropagation(evt);
          on_click();
        }),
      ],
      [text(icon)],
    );
  let row_id = OutlineFollow.row_id(id);
  div(
    ~key=row_id,
    ~attrs=[
      Attr.classes(["outline-row", "history-focus"]),
      Attr.id(row_id),
      Attr.tabindex(current ? 0 : (-1)),
      OutlineFollow.keys(~parent, ~expanded, ~toggle, ~jump),
      Option.value_map(expanded, ~default=Attr.empty, ~f=b =>
        Attr.create("aria-expanded", Bool.to_string(b))
      ),
      Attr.create("role", "treeitem"),
      Attr.create("aria-level", Int.to_string(depth + 1)),
      Attr.create("aria-label", title),
      Attr.title(title),
      depth == 0
        ? Attr.empty
        : Attr.create("style", "--depth: " ++ Int.to_string(depth)),
      current ? Attr.create("aria-current", "location") : Attr.empty,
      current ? OutlineFollow.reveal : Attr.empty,
      Poly.equal(entry.kind, Module)
        ? Attr.create("data-module", "true") : Attr.empty,
      Poly.equal(entry.kind, Result)
        ? Attr.create("data-result", "true")
        : Attr.create("draggable", "true"),
      OutlineEdit.click(actions, id, ~jump),
    ],
    [
      arrow,
      span(~attrs=[Attr.classes(["outline-glyph", cls])], [text(glyph)]),
      span(~attrs=[Attr.class_("outline-name")], [text(entry.label)]),
      errors == 0
        ? Node.none
        : span(
            ~attrs=[Attr.class_("outline-errors")],
            [text(Int.to_string(errors))],
          ),
      switch (entry.body) {
      | None => Node.none
      | Some(body) =>
        action(Zoom, "Zoom into " ++ entry.label, {js|↗|js}, () =>
          zoom(body)
        )
      },
      action(
        Cell, "Open " ++ entry.label ++ " as cell", {js|⊞|js}, () =>
        open_cell(id)
      ),
      Poly.equal(entry.kind, Result)
        ? Node.none : OutlineEdit.button(actions, id),
    ],
  );
};

/* Keep a whole branch as one VDOM node. While the folds and signs
   have the same revision, only a changed entry or a different marked
   descendant can require another walk down that branch. */
type branch = {
  entry,
  display,
  revision: int,
  marked: option(Id.t),
  row: Node.t,
  tree: Node.t,
};
type cache = {
  actions: OutlineEdit.t,
  mutable overrides: list((string,option(string))),
  mutable folded: Id.Map.t(unit),
  nodes: Swept.t(Id.t, branch),
  mutable revision: int,
  mutable built: int,
  mutable last: option((t, option(Id.t), OutlineTree.t, Node.t)),
};
let create = (~folded=[], ()) => {
  actions: OutlineEdit.create(),
  overrides: [],
  folded: Id.Map.of_list(List.map(folded, ~f=id => (id, ()))),
  nodes: Swept.mk(),
  last: None,
  revision: 0,
  built: 0,
};

let built = cache => cache.built;
let folded = cache => Id.Map.keys(cache.folded);
let toggle = (cache, id) => {
  cache.folded =
    Id.Map.change(
      cache.folded,
      id,
      ~f=
        fun
        | Some () => None
        | None => Some(),
    );
  cache.last = None;
};

/* Most keys change a definition's contents without changing anything
   displayed in the outline. Unchanged subtrees compare by identity. */
let same_title = (a: entry, b: entry) =>
  Id.equal(a.id, b.id)
  && Poly.equal(a.kind, b.kind)
  && Option.equal(Language.Cls.equal, a.cls, b.cls)
  && Option.equal(Id.equal, a.body, b.body)
  && String.equal(a.label, b.label);
let rec same_rows = (xs, ys) =>
  phys_equal(xs, ys)
  || List.equal(
       (x, y) =>
         phys_equal(x, y)
         || same_title(x, y)
         && same_rows(x.children, y.children),
       xs,
       ys,
     );

let view =
    (
      ~zoom=_ => Effect.Ignore,
      ~open_cell=_ => Effect.Ignore,
      ~rename=_ => Effect.Ignore,
      ~overrides=[],
      ~context=?,
      ~edit=(_, _) => Effect.Ignore,
      ~jump: Id.t => Effect.t(unit),
      ~toggle,
      ~path,
      ~marks,
      cache,
      entries,
    ) => {
  OutlineEdit.update(cache.actions, context);
  if (!Poly.equal(cache.overrides,overrides)) {
    cache.overrides = overrides;
    cache.last = None;
  };
  let handlers: OutlineEdit.handlers = {rename, zoom, open_cell, edit, overrides};
  let rec visible = (path: t): option(Id.t) =>
    switch (path) {
    | [] => None
    | [e] => Some(e.id)
    | [e, ..._] when Id.Map.mem(cache.folded, e.id) => Some(e.id)
    | [_, ...rest] => visible(rest)
    };
  let marked = visible(path);
  let same_signs =
    Option.exists(cache.last, ~f=((_, _, previous, _)) =>
      OutlineTree.same_signs(previous, marks)
    );
  switch (cache.last) {
  | Some((previous, old_mark, _, node))
      when
        same_signs
        && Option.equal(Id.equal, old_mark, marked)
        && same_rows(previous, entries) =>
    cache.last = Some((entries, marked, marks, node));
    node;
  | _ =>
    if (!same_signs) {
      cache.revision = cache.revision + 1;
    };
    Swept.next_pass(cache.nodes);
    let rec rows = (parent, depth, entries) =>
      List.map(
        entries,
        ~f=entry => {
          let old = Swept.find_opt(cache.nodes, entry.id);
          let current =
            List.exists(path, ~f=e => Id.equal(e.id, entry.id))
              ? marked : None;
          switch (old) {
          | Some(prev)
              when
                phys_equal(prev.entry, entry)
                && prev.revision == cache.revision
                && prev.display.depth == depth
                && Option.equal(Id.equal, prev.display.parent, parent)
                && Option.equal(Id.equal, current, prev.marked) =>
            prev.tree
          | _ =>
            let folded = Id.Map.mem(cache.folded, entry.id);
            let display = {
              parent,
              depth,
              expanded: List.is_empty(entry.children) ? None : Some(!folded),
              current: Option.exists(marked, ~f=Id.equal(entry.id)),
              errors: OutlineTree.errors(marks, ~folded, entry),
              status:
                Poly.equal(entry.kind, Test)
                  ? OutlineTree.test(marks, entry.id) : None,
            };
            let node =
              switch (old) {
              | Some(prev)
                  when
                    same_title(prev.entry, entry)
                    && Poly.equal(prev.display, display) =>
                prev.row
              | _ =>
                cache.built = cache.built + 1;
                row(
                  ~zoom,
                  ~open_cell,
                  ~actions=cache.actions,
                  ~jump,
                  ~toggle=() => toggle(entry.id),
                  display,
                  entry,
                );
              };
            let tree =
              switch (display.expanded) {
              | None => node
              | Some(open_) =>
                let children =
                  open_
                    ? rows(Some(entry.id), depth + 1, entry.children) : [];
                div(
                  ~key=Id.to_string(entry.id),
                  ~attrs=[Attr.create("role", "none")],
                  [node, ...children],
                );
              };
            Swept.replace(
              cache.nodes,
              entry.id,
              {
                entry,
                display,
                revision: cache.revision,
                marked: current,
                row: node,
                tree,
              },
            );
            tree;
          };
        },
      );
    let body =
      switch (entries) {
      | [] =>
        div(
          ~attrs=[Attr.class_("outline-empty")],
          [text("No definitions yet")],
        )
      | _ =>
        div(
          ~attrs=[
            Attr.class_("outline-body"),
            Attr.create("role", "tree"),
            Attr.create("aria-label", "Outline"),
            ...OutlineEdit.attrs(cache.actions, handlers),
          ],
          [
            OutlineEdit.menu(cache.actions, handlers),
            ...rows(None, 0, entries),
          ],
        )
      };
    cache.last = Some((entries, marked, marks, body));
    body;
  };
};
