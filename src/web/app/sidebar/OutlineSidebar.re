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
  parent: option(Id.t),
  expanded: option(bool),
  current: bool,
  errors: int,
  status: option(Language.TestStatus.t),
};

let row =
    (
      ~inject: Globals.Action.t => Effect.t(unit),
      ~toggle,
      { depth, parent, expanded, current, errors, status },
      entry,
    ) => {
  let (glyph, kind) = sign(entry.kind);
  let id = entry.id;
  let jump = () => inject(JumpToTile(id));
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
  let row_id = OutlineFollow.row_id(id);
  div(
    ~key=row_id,
    ~attrs=[
      Attr.class_("outline-row"),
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
      Attr.create("style", "--depth: " ++ Int.to_string(depth)),
      current ? Attr.create("aria-current", "location") : Attr.empty,
      current ? OutlineFollow.reveal : Attr.empty,
      Attr.on_click(_ => jump()),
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
    ],
  );
};

/* The VDOM differ can skip a row entirely if its node is unchanged. */
type cache = {
  mutable folded: Id.Map.t(unit),
  nodes: Swept.t(Id.t, (entry, display, Node.t)),
  mutable last: option((t, option(Id.t), OutlineTree.t, Node.t)),
};
let create = (~folded=[], ()) => {
  folded: Id.Map.of_list(List.map(folded, ~f=id => (id, ()))),
  nodes: Swept.mk(),
  last: None,
};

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

let view =
    (
      ~inject: Globals.Action.t => Effect.t(unit),
      ~toggle,
      ~path,
      ~marks,
      cache,
      entries,
    ) => {
  let rec visible = (path: t): option(Id.t) =>
    switch (path) {
    | [] => None
    | [e] => Some(e.id)
    | [e, ..._] when Id.Map.mem(cache.folded, e.id) => Some(e.id)
    | [_, ...rest] => visible(rest)
    };
  let marked = visible(path);
  switch (cache.last) {
  | Some((previous, old_mark, old_marks, node))
      when
        phys_equal(previous, entries)
        && phys_equal(old_marks, marks)
        && Option.equal(Id.equal, old_mark, marked) => node
  | _ =>
    Swept.next_pass(cache.nodes);
    let rec rows = (parent, depth, entries) =>
      List.concat_map(
        entries,
        ~f=entry => {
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
            switch (Swept.find_opt(cache.nodes, entry.id)) {
            | Some((e, prev, node))
                when phys_equal(e, entry) && Poly.equal(prev, display) => node
            | _ =>
              let node =
                row(~inject, ~toggle=() => toggle(entry.id), display, entry);
              Swept.replace(cache.nodes, entry.id, (entry, display, node));
              node;
            };
          folded || List.is_empty(entry.children)
            ? [node]
            : [node, ...rows(Some(entry.id), depth + 1, entry.children)];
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
          rows(None, 0, entries),
        )
      };
    cache.last = Some((entries, marked, marks, body));
    body;
  };
};
