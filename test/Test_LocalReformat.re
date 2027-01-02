open Alcotest;
open Haz3lcore;

/* Completion-triggered local re-indentation (LocalReformat, gated by
   CoreSettings.auto_reindent). Tests drive the editor with the setting
   on and check the resulting text. */

let settings = {
  ...Test_Editing.default_settings,
  Language.CoreSettings.auto_reindent: true,
};

let type_all = EditorKeys.typed;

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
/* Complete a nest across two pastes. The final delimiter starts its
   own row, and the unfinished definition fits on one line. */
let nested_paste = {
  open QCheck.Gen;
  let* depth = int_range(2, 4);
  let+ atom = Test_Printed.Law.exp(0);
  let start = String.concat(~sep="\n", List.init(depth, ~f=_ => "("));
  let body = "\nlet y = " ++ String.concat(atom);
  (start, body ++ String.make(depth - 1, ')') ++ "\n)");
};

/* Pasting a nest with a flush closer agrees with typing and indenting it. */
let paste_matches_typing = ((start, finish)) => {
  let pasted = run([Paste(start), Paste(finish)]);
  let typed =
    Settle.type_text(
      Token.to_list(start ++ finish),
      Zipper.init(),
      ~root=Exp,
    )
    |> Option.value_exn
    |> Test_Editing.perform(~settings, _, [Format(Indent)])
    |> text_of;
  String.equal(pasted, typed)
  || QCheck.Test.fail_reportf(
       "paste %S differs from typing and indenting %S",
       pasted,
       typed,
     );
};

let paste_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=40,
    "nested paste agrees with typing and indenting",
    QCheck.make(
      ~print=QCheck.Print.pair(QCheck.Print.string, QCheck.Print.string),
      nested_paste,
    ),
    paste_matches_typing,
  );

let indented_nest = {
  open QCheck.Gen;
  let* depth = int_range(2, 4);
  let* openers = list_size(return(depth - 1), int_range(0, 6));
  let* body_indent = oneof([return(2 * depth), int_range(0, 8)]);
  let+ cont_indent = int_range(0, 8);
  (depth, openers, body_indent, cont_indent);
};

/* Pasting closing delimiters together aligns each completed opener to its
   canonical depth and moves an unclamped inner block to its target while
   preserving its internal offset (leaving a clamped inner block untouched). */
let nested_closers_align = ((depth, openers, body_indent, cont_indent)) => {
  let spaces = n => String.make(n, ' ');
  let initial =
    String.concat(
      ~sep="\n",
      ["("]
      @ List.map(openers, ~f=n => spaces(n) ++ "(")
      @ [spaces(body_indent) ++ "let y =", spaces(cont_indent) ++ "1"],
    );
  let target = 2 * depth;
  let delta = target - body_indent;
  let (exp_body, exp_cont) =
    cont_indent + delta < 0
      ? (body_indent, cont_indent) : (target, cont_indent + delta);
  let expected =
    String.concat(
      ~sep="\n",
      ["("]
      @ List.mapi(openers, ~f=(i, _) => spaces(2 * (i + 1)) ++ "(")
      @ [
        spaces(exp_body) ++ "let y =",
        spaces(exp_cont) ++ "1" ++ String.make(depth, ')'),
      ],
    );
  let actual =
    Test_Editing.perform(
      ~settings,
      Test_Editing.parse_text(initial),
      [Move(End), Paste(String.make(depth, ')'))],
    )
    |> text_of;
  String.equal(actual, expected)
  || QCheck.Test.fail_reportf(
       "nested_closers_align: got %S, expected %S (for %S)",
       actual,
       expected,
       initial,
     );
};

let nested_closers_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=60,
    "nested closer paste aligns each level and preserves inner offsets",
    QCheck.make(
      ~print=
        QCheck.Print.quad(
          QCheck.Print.int,
          QCheck.Print.list(QCheck.Print.int),
          QCheck.Print.int,
          QCheck.Print.int,
        ),
      indented_nest,
    ),
    nested_closers_align,
  );

/* A zero-space hole marks a single position in the source. From either
   side, filling it preserves a continuation's offset from the opening #. */
let fill_hole_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=40,
    "a pasted comment keeps its offset on either side of a hole",
    QCheck.pair(QCheck.int_bound(15), QCheck.int_bound(8)),
    ((extra, offset)) => {
      let name = String.make(extra + 1, 'x');
      let prefix = "let " ++ name ++ " = ";
      let comment = n =>
        "#( foo\n" ++ String.make(n + offset, ' ') ++ "bar )# 1 in " ++ name;
      let start = Action.Paste(prefix);
      let finish = Action.Paste(comment(0));
      let expected = prefix ++ comment(Token.columns(prefix));
      let before = run([start, finish]);
      let after = run([start, Move(End), finish]);
      String.equal(expected, before)
      && String.equal(expected, after)
      || QCheck.Test.fail_reportf(
           "expected %S, got %S before the hole and %S after",
           expected,
           before,
           after,
         );
    },
  );

let paste_tests = [
  test_case(
    "copying a hole preserves the next comment's relative indentation",
    `Quick,
    () => {
      let cache = Parser.segment_cache^;
      Exn.protect(
        ~finally=() => Parser.segment_cache := cache,
        ~f=
          () => {
            let z = Test_Editing.parse_text("(1+) #( foo\n      bar )#");
            let selected =
              Test_Editing.perform(~settings, z, [Select(All)]);
            let Printer.{ segment, text, is_whole } =
              Printer.copied(~shown=false, selected);
            check(bool, "whole segment", true, is_whole);
            Parser.set_segment_cache(Some(segment), text);
            let prepared = Parser.prepare_clipboard(Zipper.init(), text);
            check(
              bool,
              "cache hit",
              true,
              Option.is_some(
                Parser.try_segment_paste(prepared, Zipper.init(), ~root=Exp),
              ),
            );
            check(string, "unchanged", text_of(z), run([Paste(prepared)]));
          },
      );
    },
  ),
  test_case("a pasted closing row belongs to the outer delimiter", `Quick, () =>
    check(
      string,
      "outer closer",
      "(\n  (\n    let y =\n    1)\n)",
      run([Paste("(\n("), Paste("\nlet y =\n1)\n)")]),
    )
  ),
  test_case(
    "settled sibling in outer paren indents when inner paren is unfinished",
    `Quick,
    () =>
    check(
      string,
      "settled sibling",
      "(\n  (\n    let y =\n    1)\n  , 2\n)",
      run([Paste("(\n  ("), Paste("\nlet y =\n1)\n, 2\n)")]),
    )
  ),
  test_case(
    "unowned pasted line after completed inner paren indents independently",
    `Quick,
    () =>
    check(
      string,
      "unowned sibling",
      "(\n  (\n    let y =\n    1)\n  + 2",
      run([Paste("(\n  ("), Paste("\nlet y =\n1)\n+ 2")]),
    )
  ),
  test_case("nested unfinished child does not clamp outer paren", `Quick, () =>
    check(
      string,
      "outer aligns despite inner col 0",
      "(\n  (\n    let y =\n    1))",
      run([Paste("(\n    (\nlet y =\n1"), Paste("))")]),
    )
  ),
  test_case(
    "a closing line aligns in a whole or split paste",
    `Quick,
    () => {
      let start = "(";
      let finish = "\nlet y = 1\n)";
      let expected = "(\n  let y = 1\n)";
      check(string, "one paste", expected, run([Paste(start ++ finish)]));
      check(
        string,
        "two pastes",
        expected,
        run([Paste(start), Paste(finish)]),
      );
    },
  ),
  test_case(
    "a pasted closer replaces the suggested indentation",
    `Quick,
    () => {
      let z = Test_Editing.parse_text("(\n  (\n    let y = 1\n      ");
      let pasted =
        Test_Editing.perform(~settings, z, [Move(End), Paste(")\n)")]);
      let expected = "(\n  (\n    let y = 1\n  )\n)";
      check(string, "closer under opener", expected, text_of(pasted));
      check(
        string,
        "Indent leaves it there",
        expected,
        Test_Editing.perform(~settings, pasted, [Format(Indent)]) |> text_of,
      );
    },
  ),
  test_case("an inner zero shift cancels the outer shift", `Quick, () =>
    check(
      string,
      "already aligned",
      "(\n  (\n    let y =\n    1))",
      run([Paste("(\n(\n    let y =\n    1"), Paste("))")]),
    )
  ),
  test_case(
    "a pasted comment starts after the last row of a string", `Quick, () =>
    check(
      string,
      "both rows at column three",
      "let x = \"a\nb\" #( foo\n   bar )# in x",
      run([Paste("let x = \"a\nb\" "), Paste("#( foo\nbar )# in x")]),
    )
  ),
  test_case(
    "a paste filling a hole aligns comments from either side",
    `Quick,
    () => {
      let start = Action.Paste("let x = ");
      let finish = Action.Paste("#( foo\nbar )# 1 in x");
      let expected = "let x = #( foo\n        bar )# 1 in x";
      check(string, "before the hole", expected, run([start, finish]));
      check(
        string,
        "after the hole",
        expected,
        run([start, Move(End), finish]),
      );
    },
  ),
  test_case(
    "a new hole before an existing comment does not start the paste",
    `Quick,
    () => {
      let text =
        run([
          Paste("let x = #( first\n        bar )# "),
          Paste("#( foo\nbar )# in x"),
        ]);
      check(
        bool,
        "second comment aligns on the continuation row",
        true,
        String.is_suffix(
          text,
          ~suffix="        bar )# #( foo\n               bar )# in x",
        ),
      );
    },
  ),
  test_case("comment offsets include pasted closing shards", `Quick, () =>
    check(
      string,
      "both rows at column twelve",
      "let x = (1) #( foo\n            bar )# in x",
      run([Paste("let x = (1"), Paste(") #( foo\n  bar )# in x")]),
    )
  ),
  test_case(
    "the first pasted comment row starts at the insertion column",
    `Quick,
    () => {
      let start = "let x = ((\"界\"";
      let finish = ")) #( foo\n   bar )# in x";
      let prefix = start ++ ")) ";
      let expected =
        prefix
        ++ "#( foo\n"
        ++ String.make(Token.columns(prefix), ' ')
        ++ "bar )# in x";
      check(
        string,
        "two shards after wide text, reindent off",
        expected,
        Test_Editing.perform(Zipper.init(), [Paste(start), Paste(finish)])
        |> text_of,
      );
    },
  ),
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
        LocalReformat.apply_targets(~full=before_seg, targets, pasted);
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
  (
    "LocalReformat.Paste",
    paste_tests @ paste_law @ nested_closers_law @ fill_hole_law,
  ),
];
