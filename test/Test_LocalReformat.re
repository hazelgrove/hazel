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
  s |> String.to_list |> List.map(~f=c => Action.Insert(String.make(1, c)));

let text_of = (z: Zipper.t): string =>
  Printer.of_segment(~holes="?", ~refractors=[], Zipper.unselect_and_zip(z));

let run = (actions: list(Action.t)): string =>
  Test_Editing.perform(~settings, Zipper.init(), actions) |> text_of;

let reformat_tests = [
  test_case(
    "Automatic indentation keeps trailing spaces inside a completed form",
    `Quick,
    () => {
      check(
        string,
        "body",
        "let x = 1  \nin 2",
        run(type_all("let x = 1  \nin 2")),
      );
      check(
        string,
        "parentheses",
        "(\n  1  \n  + 2)",
        run(type_all("(\n1  \n+ 2)")),
      );
    },
  ),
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
    "completing nested unsettled tiles together does not double-shift",
    `Quick,
    () => {
      let got = run([Action.Paste("(\n(\nlet y =\n1"), Action.Paste("))")]);
      check(
        string,
        "outer shifts +2 and inner reaches +4, not +6",
        "(\n  (\n    let y =\n    1))",
        got,
      );
    },
  ),
  test_case(
    "pasting an unfinished child and both closers keeps the outer closer flush",
    `Quick,
    () =>
    check(
      string,
      "the inner let only affects its own rows",
      "(\n  (\n    let y =\n    1)\n)",
      run([Action.Paste("(\n("), Action.Paste("\nlet y =\n1)\n)")]),
    )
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

/* Closing all the parentheses at once gives each child its own
   target. The unfinished let keeps the offset between its rows. */
let nested_paste_law = {
  let cases = QCheck.(triple(int_range(2, 4), bool, int_range(0, 3)));
  QuickAndSlow.law(
    ~quick=6,
    ~count=40,
    "nested completions preserve offsets from each child's own target",
    cases,
    ((depth, aligned, offset)) => {
      let spaces = n => String.make(n, ' ');
      let input_col = aligned ? 2 * depth : 0;
      let block = col =>
        spaces(col) ++ "let y =\n" ++ spaces(col + offset) ++ "1";
      let closers = String.make(depth, ')');
      let opening = step =>
        String.concat(List.init(depth, ~f=i => spaces(i * step) ++ "(\n"));
      let input = opening(0) ++ block(input_col);
      let expected = opening(2) ++ block(2 * depth) ++ closers;
      let got = run([Action.Paste(input), Action.Paste(closers)]);
      String.equal(expected, got)
      || QCheck.Test.fail_reportf("Expected %S, got %S", expected, got);
    },
  );
};

let tests = [
  ("LocalReformat", reformat_tests),
  ("LocalReformat.Paste", paste_tests @ nested_paste_law),
];
