open Virtual_dom.Vdom;
open Haz3lcore;

let draw =
    (
      ~member=?,
      ~place: TypeOutlineView.place,
      ~globals: Globals.t,
      ~ctx,
      ~expected,
      ~actual,
      ordinary,
    ) =>
  switch (place) {
  | Panel(key, width, rows) =>
    let pair = OutlineDifference.compare(~ctx, ~expected, ~actual);
    let expanded = TypeOutlineView.comparison_open(expected, actual);
    let visible = (side: OutlineDifference.side) =>
      expanded^ ? side.full : side.focus;
    let together = [visible(pair.expected), visible(pair.actual)];
    let column = width < 74 ? width : width / 2 - 3;
    let side = (label, root, side: OutlineDifference.side) =>
      Node.div(
        ~attrs=[Attr.class_("compared-type")],
        [
          Node.div(
            ~attrs=[Attr.class_("comparison-heading")],
            [Node.text(label)],
          ),
          CodeViewable.view_linked_typ(
            ~globals,
            ~ctx,
            ~together,
            ~outline=
              Comparison(
                key ++ label ++ (expanded^ ? ":all" : ":focus"),
                column,
                max(5, rows - 2),
                side,
                root,
              ),
            visible(side),
          ),
        ],
      );
    let location = OutlineDifference.location(pair);
    let location =
      switch (member) {
      | Some(name) =>
        "type "
        ++ name
        ++ (String.is_empty(location) ? "" : " · " ++ location)
      | None => location
      };
    let note =
      String.is_empty(location)
        ? "Type mismatch" : "Type mismatch at " ++ location;
    let shared =
      pair.agree == 0
        ? []
        : [
          Node.button(
            ~attrs=[
              Attr.create("type", "button"),
              Attr.class_("agreeing"),
              Attr.create("aria-expanded", Bool.to_string(expanded^)),
              Attr.on_click(_ => {
                expanded := ! expanded^;
                Effect.Many([
                  Effect.Stop_propagation,
                  globals.inject_global(Redraw),
                ]);
              }),
            ],
            [
              Node.text(
                Int.to_string(pair.agree)
                ++ (
                  switch (pair.noun, pair.agree) {
                  | (Member, 1) => " member agrees"
                  | (Member, _) => " members agree"
                  | (Entry, 1) => " entry agrees"
                  | (Entry, _) => " entries agree"
                  }
                ),
              ),
            ],
          ),
        ];
    [
      Node.div(
        ~attrs=[Attr.class_("type-comparison")],
        [
          Node.div(
            ~attrs=[Attr.class_("comparison-message")],
            [Node.text(note)],
          ),
          Node.div(
            ~attrs=[Attr.class_("comparison-columns")],
            [
              side("Expected", expected, pair.expected),
              side("Actual", actual, pair.actual),
            ],
          ),
          ...shared,
        ],
      ),
    ];
  | Bar
  | Context(_)
  | Probe(_)
  | Scope(_)
  | Comparison(_) => ordinary()
  };
