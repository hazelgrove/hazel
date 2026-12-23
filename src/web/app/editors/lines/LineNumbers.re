open Haz3lcore;
//open Virtual_dom.Vdom;
open Util;
open WebUtil;

/*
 Used to display line numbering alongside cells
 */
module Model = CodeWithStatics.Model;

module View = {
  let view = (model: Model.t, show_relative_numbers: bool, selected: bool) => {
    let { editor: { syntax: { measured, _ }, state: { zipper, _ }, _ }, _ }: Model.t = model;
    let Point.{ row, _ } = Zipper.Caret.point(measured, zipper);
    let line_numbers = Measured.line_numbers(measured);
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
        ~attrs=[
          Attr.classes([
            "code",
            "line-numbers",
            selected ? "line-numbers-selected" : "",
          ]),
        ],
        [
          Node.span(
            ~attrs=[Attr.classes(["code-text", "line-numbers-text"])],
            List.mapi(line_numbers, ~f=index_to_span),
          ),
        ],
      ),
    ];
  };
};
