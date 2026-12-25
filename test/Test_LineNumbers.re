open Alcotest;
open Haz3lcore;

/* the numbers beside the lines of a program whose fold is three rows tall:
   the two rows it runs on into take none */
let numbers = (~caret=Move.to_start, ~relative, ()): list(string) => {
  let z =
    PersistentZipper.parse_text(
      ~source="line numbers",
      ~root=Exp,
      "let a = ^^fold(1) in\nlet b = 2 in\na",
    )
    |> Option.value_exn
    |> caret;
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
    test_case("relative to a caret below the fold", `Quick, () =>
      check(
        list(string),
        "numbers",
        ["3", "", "", "2", "1", "4"],
        numbers(~caret=Move.to_end, ~relative=true, ()),
      )
    ),
  ],
);
