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
    /* each row's line number, 0 for an empty row, which takes none; and the
       number at the caret, on an empty row the next line's */
    let count = ref(0);
    let cursor_line_number = ref(0);
    let line_numbers =
      List.rev(Measured.piece_rows(measured))
      |> List.mapi(~f=(i, pieces) => {
           if (i == row) {
             cursor_line_number := count^ + 1;
           };
           switch (pieces) {
           | [] => 0
           | [_, ..._] =>
             incr(count);
             count^;
           };
         });
    let cursor_line_number = cursor_line_number^;
    let num_rows = List.length(line_numbers);
    /*
     Converts a row index to its display text.
     Returns "\n" for empty rows, or the line number (absolute or relative) with newline.
     */
    let index_to_text = (i, line_number): string => {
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
          ++ (i == num_rows ? "" : "\n"); // Add a line break if this is not the last row
        };
    };
    let index_to_span = (i, line_number): Node.t => {
      Node.span(
        ~attrs=
          i == row && selected ? [Attr.classes(["line-numbers-bold"])] : [],
        [Text(index_to_text(i, line_number))],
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
