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
    let rows = List.rev(measured.piece_rows);
    let has_code = pieces => !List.is_empty(pieces);
    /* each row's line number, 0 for an empty row, which takes none */
    let line_numbers =
      List.folding_map(rows, ~init=0, ~f=(count, pieces) =>
        has_code(pieces) ? (count + 1, count + 1) : (count, 0)
      );
    /* on an empty row, the next line's number */
    let cursor_line_number =
      1 + List.count(List.take(rows, row), ~f=has_code);
    /* "\n" for an empty row, else the line number (absolute or relative) with a
       newline */
    let to_text = (line_number): string => {
      line_number == 0
        ? "\n"  // if this is a line we want to skip
        : {
          (
            if (show_relative_numbers && selected) {
              string_of_int(
                abs(line_number - cursor_line_number) == 0
                  ? line_number : abs(line_number - cursor_line_number),
              );
            } else {
              string_of_int(line_number);
            }
          )
          ++ "\n";
        };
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
