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
let delimiters = ["}", ")", "]", "end", "|", ",", ...middle_keywords];

let longer = token => {
  QCheck.Gen.(
    switch (token) {
    | "|" =>
      Token.to_list(Token.operator_chars)
      |> List.map(~f=c => token ++ c)
      |> List.filter(~f=Form.is_potential_token)
      |> oneof_list
    | "in"
    | "then"
    | "else"
    | "end" =>
      map(s => token ++ s, MenhirParser.AST.gen_ident(~minimal_idents=true))
    | _ => pure(token)
    }
  );
};

/* Cut before a delimiter and start the line at the body margin. */
let unfinished = depth => {
  open QCheck.Gen;
  let gen = {
    let* (lines, _) = QCheck_Util.gen_block(~depth=int_bound(depth));
    let* enabled = bool;
    let* margin = enabled ? pure("") : oneof_list(["  ", "    ", ""]);
    let* (row, line) =
      List.filter_mapi(
        lines,
        ~f=(i, line) => {
          let token =
            List.hd_exn(String.split(String.lstrip(line), ~on=' '));
          let width = Token.leading_spaces(line) + String.length(token);
          List.mem(delimiters, token, ~equal=String.equal)
            ? Some((i, String.prefix(line, width))) : None;
        },
      )
      |> oneof_list;
    let token = String.lstrip(line);
    let prefix =
      List.take(lines, row)
      |> List.map(~f=line => margin ++ line)
      |> String.concat(~sep="\n");
    /* With no case in the prefix a bar is ordinary text throughout. */
    let+ word =
      String.is_substring(prefix, ~substring="case ")
        ? longer(token)
        : oneof_weighted([(4, longer(token)), (1, longer("|"))]);
    (enabled, prefix, margin, line, word);
  };
  QCheck.make(
    ~print=
      ((enabled, prefix, _, _, word)) =>
        Printf.sprintf("Auto re-indent %b\n%s\n¦%s", enabled, prefix, word),
    gen,
  );
};

let text = z => Printer.of_zipper(~holes="", ~concave_holes="", z);

/* Type a word, then erase it, recording the prefix after every key. */
let keys = word => {
  let forward =
    List.zip_exn(string_to_ltr_actions(word), Token.prefixes(word));
  let back =
    List.rev_map(forward, ~f=((_, s)) =>
      (Action.Destruct(Local(Left, ByChar)), Token.rm_edge(Left, s))
    );
  forward @ back;
};

/* A leading delimiter agrees with Format, shifted by the local margin. */
let delimiter_aligns = (~prefix, ~margin, line, z) => {
  /* Use Format's indentation pass. Rewriting the whole unfinished
     program may be refused if it would change the reading. */
  let formatted =
    Zipper.unselect_and_zip(z)
    |> Indentation.reindent_segment
    |> Printer.of_segment(~holes="", ~concave_holes="")
    |> String.split_lines
    |> List.last_exn;
  if (!String.equal(formatted, line)
      || !String.equal(text(z), prefix ++ "\n" ++ margin ++ formatted)) {
    QCheck.Test.fail_reportf(
      "Expected delimiter line %S. Format gave %S. Typed\n%s",
      margin ++ line,
      formatted,
      text(z),
    );
  };
};

/* Every other prefix or extension leaves the line where Enter put it. */
let body_restored = (body, typed, z) =>
  if (!String.equal(text(z), body ++ typed)) {
    QCheck.Test.fail_reportf(
      "Restore the body after %S\nExpected\n%s\nGot\n%s",
      typed,
      body ++ typed,
      text(z),
    );
  };

/* Check the complete prefix after each insertion and deletion. */
let closer_aligns = ((enabled, prefix, margin, line, word)) => {
  let settings = {
    ...default_settings,
    Language.CoreSettings.auto_reindent: enabled,
  };
  let start = perform(~settings, parse_text(prefix), [Insert("\n")]);
  let body = text(start);
  List.fold(
    keys(word),
    ~init=start,
    ~f=(z, (action, typed)) => {
      let z = perform(~settings, z, [action]);
      if (String.equal(typed, String.lstrip(line))) {
        delimiter_aligns(~prefix, ~margin, line, z);
      } else {
        body_restored(body, typed, z);
      };
      z;
    },
  )
  |> ignore;
  true;
};

let bar = QuickAndSlow.aim(~minimum=1, "leading rule bar");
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
      ~quick=3,
      ~count=100,
      ~slow_cases=unfinished(4),
      ~aims=[middle, bar],
      "Each key aligns a leading delimiter or restores the body column",
      unfinished(1),
      ((_, _, _, line, word) as input) => {
        let token = String.lstrip(line);
        if (String.equal(token, "|")) {
          QuickAndSlow.reach(bar);
        };
        if (List.mem(middle_keywords, token, ~equal=String.equal)
            && String.is_prefix(word, ~prefix=token)) {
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
