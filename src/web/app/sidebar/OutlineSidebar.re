open Virtual_dom.Vdom;
open Node;
open Util;
open Haz3lcore.Outline;

let sign: kind => (string, string) =
  fun
  | Module => ({js|⛁|js}, "Module")
  | Function => ({js|ƒ|js}, "Function")
  | Value => ({js|·|js}, "Value")
  | Type => ({js|τ|js}, "Type")
  | Theorem => ({js|⊢|js}, "Theorem")
  | Test => ({js|◦|js}, "Test")
  | Use => ({js|↓|js}, "Use")
  | Statement => (";", "Statement")
  | Result => ({js|⇒|js}, "Result");

type display = {
  depth: int,
  current: bool,
  errors: int,
  status: option(Language.TestStatus.t),
};

let row =
    (
      ~inject: Globals.Action.t => Effect.t(unit),
      { depth, current, errors, status },
      entry,
    ) => {
  let (glyph, kind) = sign(entry.kind);
  let id = entry.id;
  let title =
    switch (entry.kind) {
    | Use => entry.label
    | Statement
    | Result => kind
    | Test when String.equal(entry.label, "test") => kind
    | _ => kind ++ " " ++ entry.label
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
  div(
    ~key=Id.to_string(id),
    ~attrs=[
      Attr.class_("outline-row"),
      Attr.create("role", "treeitem"),
      Attr.create("aria-level", Int.to_string(depth + 1)),
      Attr.create("aria-label", title),
      Attr.title(title),
      Attr.create("style", "--depth: " ++ Int.to_string(depth)),
      current ? Attr.create("aria-current", "location") : Attr.empty,
      current ? OutlineFollow.reveal : Attr.empty,
      Attr.on_click(_ => inject(JumpToTile(id))),
    ],
    [
      span(~attrs=[Attr.classes(["outline-glyph", cls])], [text(glyph)]),
      span(~attrs=[Attr.class_("outline-name")], [text(entry.label)]),
      errors == 0
        ? Node.none
        : span(
            ~attrs=[Attr.class_("outline-errors")],
            [text(Int.to_string(errors))],
          ),
    ],
  );
};

/* The VDOM differ can skip a row entirely if its node is unchanged. */
type cache = {
  nodes: Swept.t(Id.t, (entry, display, Node.t)),
  mutable last: option((t, option(Id.t), OutlineTree.t, Node.t)),
};
let create = () => {
  nodes: Swept.mk(),
  last: None,
};

let view = (~inject, ~marked, ~marks, cache, entries) =>
  switch (cache.last) {
  | Some((previous, old_mark, old_marks, node))
      when
        phys_equal(previous, entries)
        && phys_equal(old_marks, marks)
        && Option.equal(Id.equal, old_mark, marked) => node
  | _ =>
    Swept.next_pass(cache.nodes);
    let rec rows = (depth, entries) =>
      List.concat_map(
        entries,
        ~f=entry => {
          let display = {
            depth,
            current: Option.exists(marked, ~f=Id.equal(entry.id)),
            errors: OutlineTree.errors(marks, ~folded=false, entry),
            status:
              Poly.equal(entry.kind, Test)
                ? OutlineTree.test(marks, entry.id) : None,
          };
          let node =
            switch (Swept.find_opt(cache.nodes, entry.id)) {
            | Some((e, prev, node))
                when phys_equal(e, entry) && Poly.equal(prev, display) => node
            | _ =>
              let node = row(~inject, display, entry);
              Swept.replace(cache.nodes, entry.id, (entry, display, node));
              node;
            };
          [node, ...rows(depth + 1, entry.children)];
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
          ],
          rows(0, entries),
        )
      };
    let panel =
      div(
        ~key="outline",
        ~attrs=[Attr.id("outline-sidebar")],
        [
          div(~attrs=[Attr.class_("outline-header")], [text("Outline")]),
          body,
        ],
      );
    cache.last = Some((entries, marked, marks, panel));
    panel;
  };
