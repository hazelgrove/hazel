open Virtual_dom.Vdom;
open Language;

/* Shared by ordinary holes and explicitly placed type-hole projectors. Native
   selection owns menu focus/navigation without editor updates on open/close. */
let view =
    (
      ~candidates: list(Typ.t),
      ~selected: option(int),
      ~on_select,
      ~applied: bool,
    ) => {
  let stop = _ => Effect.Stop_propagation;
  let attrs = [
    Attr.classes(["inferred-type-control"]),
    Attr.on_pointerdown(stop),
    Attr.on_pointerup(stop),
    Attr.on_click(stop),
    Attr.on_keydown(stop),
    Attr.on_keyup(stop),
  ];
  switch (candidates) {
  | [] => Node.text("?")
  | [ty] when !applied =>
    Node.button(
      ~attrs=
        attrs
        @ [
          Attr.type_("button"),
          Attr.title("Use inferred type"),
          Attr.on_click(_ =>
            Effect.Many([Effect.Stop_propagation, on_select(0)])
          ),
        ],
      [Node.text(Typ.pretty_print(ty))],
    )
  | _ =>
    let selected_value =
      Option.value(Option.map(selected, ~f=Int.to_string), ~default="");
    let label = applied ? "▾" : "?";
    let select =
      Node.select(
        ~attrs=
          attrs
          @ [
            Attr.classes(applied ? ["applied"] : []),
            Attr.create("aria-label", "Inferred types"),
            Attr.title("Choose an inferred type"),
            Attr.string_property("value", selected_value),
            Attr.on_change((_, value) =>
              switch (Int.of_string_opt(value)) {
              | Some(index) => on_select(index)
              | None => Effect.Ignore
              }
            ),
          ],
        [
          Node.option(
            ~attrs=[
              Attr.value(""),
              Attr.disabled,
              Attr.bool_property("selected", Option.is_none(selected)),
            ],
            [Node.text(label)],
          ),
        ]
        @ List.mapi(candidates, ~f=(index, ty) =>
            Node.option(
              ~attrs=[
                Attr.value(Int.to_string(index)),
                Attr.bool_property(
                  "selected",
                  Option.equal(Int.equal, selected, Some(index)),
                ),
              ],
              [Node.text(Typ.pretty_print(ty))],
            )
          ),
      );
    Node.span(
      ~attrs=[Attr.classes(["inferred-type-select"])],
      [
        select,
        Node.span(
          ~attrs=[
            Attr.classes(["inferred-type-caret"]),
            Attr.create("aria-hidden", "true"),
          ],
          [Node.text("▾")],
        ),
      ],
    );
  };
};
