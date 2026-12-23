open Alcotest;
open Haz3lcore;

/* the numbers beside the lines of a program whose fold is three rows tall:
   the two rows it runs on into take none */
let numbers = (~relative, ~caret_row=?, ()): list(string) => {
  let z =
    PersistentZipper.parse_text(
      ~source="line numbers",
      ~root=Exp,
      "let a = ^^fold(1) in\nlet b = 2 in\na",
    )
    |> Option.value_exn
    |> Move.to_start;
  let editor = Editor.Model.mk(~root=Exp, z);
  let shapes =
    Id.Map.map(editor.syntax.projectors, ~f=_ =>
      ProjectorCore.Shape.{
        horizontal: 3,
        vertical: Block(3),
      }
    );
  check(int, "one fold", 1, Id.Map.length(shapes));
  let measured = Measured.of_segment(Zipper.zip(z), shapes, Id.Map.empty);
  let measured =
    switch (caret_row) {
    | None => measured
    | Some(row) =>
      let id =
        Zipper.generalized_neighbor(Right, z) |> Option.value_exn |> Piece.id;
      let move_origin = ((i, m: Measured.measurement)) => (
        i,
        {
          ...m,
          origin: {
            ...m.origin,
            row,
          },
        },
      );
      {
        ...measured,
        tiles:
          Id.Map.update(
            measured.tiles,
            id,
            ~f=Option.value_map(~default=[], ~f=List.map(~f=move_origin)),
          ),
      };
    };
  let model =
    Web.CodeWithStatics.Model.mk({
      ...editor,
      syntax: {
        ...editor.syntax,
        measured,
      },
    });
  Web.LineNumbers.View.view(model, relative, true)
  |> List.concat_map(~f=node =>
       Virtual_dom_test_helpers.Node_helpers.(
         select(unsafe_convert_exn(node), ~selector="span span")
         |> List.map(~f=n => String.strip(inner_text(n)))
       )
     );
};

let tests = (
  "LineNumbers",
  [
    test_case("absolute", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["1", "", "", "2", "3", "4"],
        numbers(~relative=false, ()),
      )
    ),
    test_case("relative to the caret's line, which keeps its own", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["1", "", "", "1", "2", "3"],
        numbers(~relative=true, ()),
      )
    ),
    test_case("relative from an empty fold row uses the next line", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["1", "", "", "2", "1", "2"],
        numbers(~relative=true, ~caret_row=1, ()),
      )
    ),
  ],
);
