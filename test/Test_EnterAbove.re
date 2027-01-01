open Haz3lcore;
open Test_Editing;

/* Cut just before an indented line. Its leading spaces tell us where
   Enter should land, but none of those spaces are typed. */
let enter_above = (~nested=false, program, cut, below) => {
  let lines = String.split_lines(program);
  let next = List.nth_exn(lines, cut);
  let indent = String.length(next) - String.length(String.lstrip(next));
  let (text, row, col) =
    nested
      ? ("(\n  # comment #\n  \n  " ++ below ++ "\n)", 2, 2)
      : ("# comment #\n\n" ++ below, 1, 0);
  let z =
    EditorWork.perform(parse_text(text), [move_point(~row, ~col, ())]);
  let z =
    List.fold(List.take(lines, cut), ~init=z, ~f=(z, line) =>
      EditorWork.perform(
        z,
        string_to_ltr_actions(String.lstrip(line) ++ "\n"),
      )
    );
  let caret = Zipper.Caret.point(CachedSyntax.init(z).measured, z);
  if (caret.col != col + indent || caret.row != cut + row) {
    QCheck.Test.fail_reportf(
      "Expected column %d after row %d, got %d\n%s",
      col + indent,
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

let cases = (~size, ~in_child) => {
  open QCheck.Gen;
  let* (lines, last) = QCheck_Util.gen_block(~depth=int_bound(size));
  let* cut = int_range(1, last);
  let* nested = in_child ? bool : pure(false);
  let+ below =
    nested
      ? map(
          Test_TypingOrder.text_of,
          int_bound(size) >>= Test_TypingOrder.gen_tree(E),
        )
      : QCheck_Util.gen_program_with_fuel(
          ~stuck=false,
          int_range(1, size + 1),
        );
  (nested, String.concat(~sep="\n", lines), cut, below);
};

let inputs = (~in_child=false, size) =>
  QCheck.make(
    cases(~size, ~in_child), ~print=((nested, program, cut, below)) =>
    Printf.sprintf(
      "Cut after row %d of\n%s\nAbove%s\n%s",
      cut,
      program,
      nested ? " in parentheses" : "",
      below,
    )
  );

let middle_keywords = ["in", "then", "else"];
let delimiters = ["}", ")", "]", "end", ...middle_keywords];

/* Before a leading delimiter is typed, its line is indented like the body. */
let unfinished = depth => {
  open QCheck.Gen;
  let gen = {
    let* (lines, _) = QCheck_Util.gen_block(~depth=int_bound(depth));
    let* margin = oneof_list(["  ", "    ", ""]);
    let lines = List.map(lines, ~f=line => margin ++ line);
    let* (row, line) =
      List.filter_mapi(lines, ~f=(i, line) =>
        List.mem(delimiters, String.lstrip(line), ~equal=String.equal)
          ? Some((i, line)) : None
      )
      |> oneof_list;
    let prefix = String.concat(~sep="\n", List.take(lines, row)) ++ "\n";
    let closer = String.lstrip(line);
    let indent = String.drop_suffix(line, String.length(closer));
    pure((prefix ++ indent ++ "  ", closer, prefix ++ line));
  };
  QCheck.make(~print=((text, closer, _)) => text ++ "¦" ++ closer, gen);
};

/* Typing a leading delimiter restores its column without changing earlier lines. */
let closer_aligns = ((text, closer, expected)) => {
  let z = perform(parse_text(text), string_to_ltr_actions(closer));
  let actual = Printer.of_zipper(~holes="", ~concave_holes="", z);
  if (!String.equal(expected, actual)) {
    QCheck.Test.fail_reportf("Expected\n%s\nGot\n%s", expected, actual);
  };
  true;
};

let middle = QuickAndSlow.aim(~minimum=5, "leading in, then or else");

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
      ~quick=1,
      ~count=100,
      ~slow_cases=unfinished(4),
      ~aims=[middle],
      "A leading delimiter returns to its column and leaves earlier lines alone",
      unfinished(1),
      ((_, token, _) as input) => {
        if (List.mem(middle_keywords, token, ~equal=String.equal)) {
          QuickAndSlow.reach(middle);
        };
        closer_aligns(input);
      },
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      ~slow_cases=inputs(~in_child=true, 5),
      "Enter above another program keeps the block's column",
      inputs(2),
      ((nested, program, cut, below)) =>
      enter_above(~nested, program, cut, below)
    ),
);
