open Haz3lcore;
//open Virtual_dom.Vdom;
open Util;
open WebUtil;

/*
 Used to display line numbering alongside cells
 */
module Model = CodeWithStatics.Model;

module View = {
  let draw = (line_numbers, (row, show_relative_numbers, selected)) => {
    /* on an empty row, the next line's number */
    let cursor_line_number =
      1 + List.count(List.take(line_numbers, row), ~f=Option.is_some);
    /* the line number (absolute or relative) with a newline, only the newline
       for a row without one */
    let to_text = (line_number: option(int)): string =>
      switch (line_number) {
      | None => "\n"
      | Some(line_number) =>
        let distance = abs(line_number - cursor_line_number);
        let shown =
          show_relative_numbers && selected && distance != 0
            ? distance : line_number;
        string_of_int(shown) ++ "\n";
      };
    let index_to_span = (i, line_number): Node.t => {
      Node.span(
        ~attrs=
          i == row && selected ? [Attr.classes(["line-numbers-bold"])] : [],
        [Text(to_text(line_number))],
      );
    };
    [
      Node.div(
        ~attrs=[Attr.classes(["code", "line-numbers"])],
        [
          Node.span(
            ~attrs=[Attr.classes(["code-text", "line-numbers-text"])],
            List.mapi(line_numbers, ~f=index_to_span),
          ),
        ],
      ),
    ];
  };

  /* The skips and row count determine every number. Only the active
     row and the numbering mode can change their presentation. */
  let drawings = PhysMemo.create();
  let view = (model: Model.t, show_relative_numbers: bool, selected: bool) => {
    let { editor: { syntax: { measured, _ }, state: { zipper, _ }, _ }, _ }: Model.t = model;
    let Point.{ row, _ } = Zipper.Caret.point(measured, zipper);
    let input =
      selected ? (row, show_relative_numbers, true) : (0, false, false);
    let numbers = Measured.line_numbers(measured);
    let slot =
      PhysMemo.find_or_add(drawings, numbers, ~compute=() => ref(None));
    switch (slot^) {
    | Some((was, nodes)) when Poly.equal(was, input) => nodes
    | _ =>
      let nodes = draw(numbers, input);
      slot := Some((input, nodes));
      nodes;
    };
  };
};
