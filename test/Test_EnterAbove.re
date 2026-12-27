open Haz3lcore;
open Test_Editing;

/* Cut just before an indented line. Its leading spaces tell us where
   Enter should land, but none of those spaces are typed. */
let enter_above = (program, cut, below) => {
  let lines = String.split_lines(program);
  let next = List.nth_exn(lines, cut);
  let indent = String.length(next) - String.length(String.lstrip(next));
  let z = parse_text("# comment #\n\n" ++ below);
  let z = EditorWork.perform(z, [move_point(~row=1, ~col=0, ())]);
  let z =
    List.fold(List.take(lines, cut), ~init=z, ~f=(z, line) =>
      EditorWork.perform(
        z,
        string_to_ltr_actions(String.lstrip(line) ++ "\n"),
      )
    );
  let caret = Zipper.Caret.point(CachedSyntax.init(z).measured, z);
  if (caret.col != indent || caret.row != cut + 1) {
    QCheck.Test.fail_reportf(
      "Expected column %d after row %d, got %d\n%s",
      indent,
      cut,
      caret.col,
      printer(z),
    );
  };
  true;
};

let example = (name, program, cut) =>
  Alcotest.test_case(name, `Quick, () =>
    ignore(enter_above(program, cut, "1"))
  );

let cases = (~size) => {
  open QCheck.Gen;
  let* (lines, last) = QCheck_Util.gen_block(~depth=int_bound(size));
  let* cut = int_range(1, last);
  let+ below =
    QCheck_Util.gen_program_with_fuel(~stuck=false, int_range(1, size + 1));
  (String.concat(~sep="\n", lines), cut, below);
};

let inputs = size =>
  QCheck.make(cases(~size), ~print=((program, cut, below)) =>
    Printf.sprintf("Cut after row %d of\n%s\nAbove\n%s", cut, program, below)
  );

let tests = (
  "Editing.Indentation.Above",
  [
    example(
      "signature in signature",
      "type IGrades = {\n  module Stats : {\n    let max : Int;\n    let min : Int\n  }\n} in 1",
      3,
    ),
    example(
      "module in module",
      "module M = {\n  module N = {\n    let x = 1;\n    let y = 2\n  }\n} in M",
      3,
    ),
    example("tuple", "(\n  1,\n  2\n)", 2),
    example("list", "[\n  1,\n  2\n]", 2),
    example("case", "case 1\n| _ =>\n  1 +\n  2\nend", 3),
    example("function", "fun x ->\n  x +\n  2", 2),
  ]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      ~slow_cases=inputs(5),
      "Enter above another program keeps the block's column",
      inputs(2),
      ((program, cut, below)) =>
      enter_above(program, cut, below)
    ),
);
