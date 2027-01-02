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

/* Enter already suggests the canonical indent. Start with deliberately
   misplaced lines so only the completion trigger can repair them. */
let complete = (~before, actions) => {
  let z = Test_Editing.parse_text(before);
  check(string, "misindented before completion", before, text_of(z));
  Test_Editing.perform(~settings, z, actions) |> text_of;
};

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
      let got = complete(~before="(\n1\n    + 2", [Insert(")")]);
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
      let got = complete(~before="let x =\n    1\n+ 2\n", type_all("in 3"));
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
      /* enter-indent still fires (it is not this setting): it keeps the
         continuation line inside the open paren. With the setting off,
         completing the paren does not touch the over-indented `+ 3` */
      let got =
        Test_Editing.perform(Zipper.init(), type_all("(\n1\n+ 2\n  + 3)"))
        |> text_of;
      check(string, "no fix when disabled", "(\n  1\n  + 2\n    + 3)", got);
    },
  ),
  test_case(
    "unsettled child is preserved as typed",
    `Quick,
    () => {
      /* the let never gets its `in`, so the child is unsettled and no
         per-line re-derivation happens: the as-typed indentation — the
         user's completion signal — is preserved (delta here is 0).
         Enter after `1` stays in the definition (its `in` is pending) */
      let got = run(type_all("(\nlet y =\n1\n3)"));
      check(
        string,
        "unsettled child preserved as typed",
        "(\n  let y =\n    1\n     3)",
        got,
      );
    },
  ),
];

/* === Region trigger: pasted lines re-indent === */
let paste_tests = [
  test_case(
    "a paste restores each comment's own margin when its line moves back",
    `Quick,
    () => {
      let clipboard = "\n  #( first\nb )#\n  #( second\n c )#";
      let pasted =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_text("1"),
          [Paste(clipboard)],
        );
      check(
        string,
        "both clamped",
        "1\n#( first\nb )#\n#( second\nc )#",
        text_of(pasted),
      );
      let before_seg = Zipper.unselect_and_zip(pasted);
      let targets =
        Indentation.level_map(before_seg) |> Id.Map.map(~f=_ => 2);
      let restored =
        LocalReformat.set_lb_indents(targets, pasted)
        |> LocalReformat.follow_auto_comments(~before_seg);
      check(string, "original margins", "1" ++ clipboard, text_of(restored));
      check(
        int,
        "originals consumed",
        0,
        List.length(restored.clamped_comments),
      );
    },
  ),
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
      let got = complete(~before="(\n1\n    + 2", [Paste(")")]);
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
