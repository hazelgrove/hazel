open Alcotest;
open Haz3lcore;

/* Completion-triggered local re-indentation (LocalReformat, gated by
   CoreSettings.auto_reindent). Tests drive the editor with the setting
   on and check the resulting text. */

let settings = {
  ...Test_Editing.default_settings,
  Language.CoreSettings.auto_reindent: true,
};

let type_all = (s: string): list(Action.t) =>
  s
  |> Stdlib.String.to_seq
  |> Stdlib.List.of_seq
  |> List.map(~f=c => Action.Insert(String.make(1, c)));

let text_of = (z: Zipper.t): string =>
  Printer.of_segment(~holes="?", ~refractors=[], Zipper.unselect_and_zip(z));

let run = (actions: list(Action.t)): string =>
  Test_Editing.perform(~settings, Zipper.init(), actions) |> text_of;

let reformat_tests = [
  test_case(
    "closing paren re-indents multiline contents",
    `Quick,
    () => {
      /* ( newline 1 + 2 — unindented because typed flat — then ) */
      let got = run(type_all("(\n1\n+ 2)"));
      check(
        string,
        "child shifted to continuation indent",
        "(\n  1\n  + 2)",
        got,
      );
    },
  ),
  test_case(
    "dropped `in` re-indents the definition",
    `Quick,
    () => {
      /* let x = <newline> 1 + 2 <newline> then complete with in;
         the definition lines were typed flat */
      let got = run(type_all("let x =\n1\n+ 2\nin 3"));
      check(
        string,
        "definition shifted under let",
        "let x =\n  1\n  + 2\nin 3",
        got,
      );
    },
  ),
  test_case(
    "already-canonical content is a no-op",
    `Quick,
    () => {
      /* enter-indent already puts the line at +2 (continuation), so
         completing the paren must not double-shift */
      let flat = run(type_all("(1 + 2)"));
      check(string, "inline unchanged", "(1 + 2)", flat);
    },
  ),
  test_case(
    "setting off leaves indentation alone",
    `Quick,
    () => {
      /* enter-indent still fires (it is not this setting), but the
         continuation line stays un-fixed after the paren completes */
      let got =
        Test_Editing.perform(Zipper.init(), type_all("(\n1\n+ 2)"))
        |> text_of;
      check(string, "no fix when disabled", "(\n  1\n+ 2)", got);
    },
  ),
  test_case(
    "typed rule moves to arm level",
    `Quick,
    () => {
      /* Enter after an arm body, above a comment, lands at body level;
         completing `| B =>` there moves the line to the arm level */
      let got =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_with_caret(
            "case x\n| A =>\n  1¦\n# todo #\nend",
          ),
          type_all("\n| B =>\n2"),
        )
        |> text_of;
      check(
        string,
        "rule at arm level, its body below it",
        "case x\n| A =>\n  1\n| B =>\n  2\n# todo #\nend",
        got,
      );
    },
  ),
  test_case(
    "typed rule in an unclosed case keeps its indent",
    `Quick,
    () => {
      /* no `end`: the rule's indent is the user's nesting signal */
      let got =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_with_caret("case x\n| A =>\n  1\n  ¦"),
          type_all("| B =>"),
        )
        |> text_of;
      check(
        string,
        "rule stays where it was typed",
        "case x\n| A =>\n  1\n  | B =>?",
        got,
      );
    },
  ),
  test_case(
    "typed rule keeps its indent when a nested tile is incomplete",
    `Quick,
    () => {
      /* the case is closed, but the `let` inside `f(...)` is not: the
         segment is unsettled at depth, so the rule is left alone */
      let got =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_with_caret(
            "case x\n| A =>\n  f(let y = 1)\n| C =>\n  3¦\n# todo #\nend",
          ),
          type_all("\n| B =>\n2"),
        )
        |> text_of;
      check(
        string,
        "rule stays at body level",
        "case x\n| A =>\n  f(let y = 1)\n| C =>\n  3\n  | B =>\n  2\n# todo #\nend",
        got,
      );
    },
  ),
  test_case(
    "typed rule moves to arm level when nested tiles are complete",
    `Quick,
    () => {
      /* same as above with the nested `let` completed */
      let got =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_with_caret(
            "case x\n| A =>\n  f(let y = 1 in y)\n| C =>\n  3¦\n# todo #\nend",
          ),
          type_all("\n| B =>\n2"),
        )
        |> text_of;
      check(
        string,
        "rule at arm level",
        "case x\n| A =>\n  f(let y = 1 in y)\n| C =>\n  3\n| B =>\n  2\n# todo #\nend",
        got,
      );
    },
  ),
  test_case(
    "a multiline comment follows its rule to arm level",
    `Quick,
    () => {
      /* completing `=>` moves the rule from column 2 to 0; the comment
         starting on that line keeps its rows' offset from it */
      let got =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_with_caret(
            "case x\n| A =>\n  1\n  | B =¦ # a\n    b #\n  2\nend",
          ),
          type_all(">"),
        )
        |> text_of;
      check(
        string,
        "comment rows shift with the rule",
        "case x\n| A =>\n  1\n| B => # a\n  b #\n  2\nend",
        got,
      );
    },
  ),
  test_case(
    "typed rule keeps its indent with auto_reindent off",
    `Quick,
    () => {
      /* the arm-level fix is part of LocalReformat, so it is gated too */
      let got =
        Test_Editing.perform(
          Test_Editing.parse_with_caret(
            "case x\n| A =>\n  1¦\n# todo #\nend",
          ),
          type_all("\n| B =>\n2"),
        )
        |> text_of;
      check(
        string,
        "rule stays at body level",
        "case x\n| A =>\n  1\n  | B =>\n  2\n# todo #\nend",
        got,
      );
    },
  ),
  test_case(
    "unsettled child is preserved as typed",
    `Quick,
    () => {
      /* the let never gets its `in`, so the child is unsettled and no
         per-line re-derivation happens: the as-typed indentation — the
         user's completion signal — is preserved (delta here is 0) */
      let got = run(type_all("(\nlet y =\n1\n3)"));
      check(
        string,
        "unsettled child preserved as typed",
        "(\n  let y =\n    1\n   3)",
        got,
      );
    },
  ),
];

/* === Region trigger: pasted lines re-indent === */
let paste_tests = [
  test_case(
    "pasted flat lines re-indent to target depth (settled)",
    `Quick,
    () => {
      /* complete parens context; paste flat continuation lines */
      let got =
        run(Test_Editing.mk("(\n  1¦)") @ [Action.Paste("\n+ 2\n+ 3")]);
      check(
        string,
        "pasted lines at continuation indent",
        "(\n  1\n  + 2\n  + 3)",
        got,
      );
    },
  ),
  test_case(
    "pasted lines uniform-shift when buffer unsettled",
    `Quick,
    () => {
      /* parens never closed: unsettled, so pasted lines shift
         uniformly rather than being re-derived exactly */
      /* typing the linebreak auto-indents, so no literal spaces */
      let got = run(Test_Editing.mk("(\n1¦") @ [Action.Paste("\n+ 2")]);
      check(string, "shifted to match", "(\n  1\n  + 2", got);
    },
  ),
  test_case(
    "paste that completes a tile re-indents its contents",
    `Quick,
    () => {
      /* flat-typed multiline parens completed by PASTING the closer:
         the completion trigger fires exactly as if it were typed */
      let got = run(type_all("(\n1\n+ 2") @ [Action.Paste(")")]);
      check(
        string,
        "children re-indented on completion-by-paste",
        "(\n  1\n  + 2)",
        got,
      );
    },
  ),
  test_case(
    "a copied fragment's absolute indentation is re-derived on paste",
    `Quick,
    () => {
      /* copied from deep inside a let: later lines carry that depth */
      let got =
        run(
          Test_Editing.mk("let a = ¦ in a")
          @ [Action.Paste("let b =\n      1\n    in b")],
        );
      check(
        string,
        "pasted at the target's depth",
        "let a = let b =\n  1\nin b in a",
        got,
      );
    },
  ),
];

let tests = [
  ("LocalReformat", reformat_tests),
  ("LocalReformat.Paste", paste_tests),
];
