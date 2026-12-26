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

let row =
    (~inject: Globals.Action.t => Effect.t(unit), depth, current, entry) => {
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
      span(~attrs=[Attr.class_("outline-glyph")], [text(glyph)]),
      span(~attrs=[Attr.class_("outline-name")], [text(entry.label)]),
    ],
  );
};

/* The VDOM differ can skip a row entirely if its node is unchanged. */
type cache = {
  nodes: Swept.t(Id.t, (entry, int, bool, Node.t)),
  mutable last: option((t, option(Id.t), Node.t)),
};
let create = () => {
  nodes: Swept.mk(),
  last: None,
};

let view = (~inject, ~marked, cache, entries) =>
  switch (cache.last) {
  | Some((previous, old_mark, node))
      when
        phys_equal(previous, entries)
        && Option.equal(Id.equal, old_mark, marked) => node
  | _ =>
    Swept.next_pass(cache.nodes);
    let rec rows = (depth, entries) =>
      List.concat_map(
        entries,
        ~f=entry => {
          let current = Option.exists(marked, ~f=Id.equal(entry.id));
          let node =
            switch (Swept.find_opt(cache.nodes, entry.id)) {
            | Some((e, d, c, node))
                when
                  phys_equal(e, entry)
                  && d == depth
                  && Bool.equal(c, current) => node
            | _ =>
              let node = row(~inject, depth, current, entry);
              Swept.replace(
                cache.nodes,
                entry.id,
                (entry, depth, current, node),
              );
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
    cache.last = Some((entries, marked, panel));
    panel;
  };
