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

/* A new shape map alone cannot certify a different zipper. */
let stale_syntax = () => {
  let z = Test_Editing.perform(Zipper.init(), type_all("(\n1\n+ 2"));
  let close = syntax =>
    Test_Editing.perform_one(~settings, ~syntax, Insert(")"), z)
    |> Result.ok
    |> Option.value_exn
    |> text_of;
  let old = CachedSyntax.init(Zipper.init());
  let refreshed =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=true,
      z,
      Id.Map.empty,
      Id.Map.empty,
      old,
    );
  let expected = "(\n  1\n  + 2)";
  check(string, "pending", expected, close(CachedSyntax.mark_old(old)));
  check(string, "another zipper", expected, close(old));
  check(string, "shape refresh", expected, close(refreshed));
};

/* Editor.Update.update runs clear_buffer before Perform.go; under default
   settings (assist + statics), auto-reindent must still reuse cached
   missing_shards instead of walking the whole program on every keystroke. */
let editor_update_reuses_missing_shards = () => {
  let z = EditorWork.zipper_of(EditorWork.let_chain(999));
  let statics = CachedStatics.empty;
  let measure = (~auto_reindent, ed) => {
    let settings = {
      ...Language.CoreSettings.on,
      auto_reindent,
    };
    EditorWork.function_calls(() =>
      check(
        bool,
        "edit succeeded",
        true,
        Result.is_ok(
          Editor.Update.update(
            ~settings,
            Insert("1"),
            statics,
            Id.Map.empty,
            ed,
          ),
        ),
      )
    );
  };
  let check_overhead = (label, ed) => {
    ignore(measure(~auto_reindent=false, ed));
    let with_reindent = measure(~auto_reindent=true, ed);
    let without_reindent = measure(~auto_reindent=false, ed);
    let overhead = with_reindent - without_reindent;
    Printf.printf("LocalReformat %s overhead: %d calls\n%!", label, overhead);
    check(
      bool,
      label ++ " reuses cached missing_shards (< 200 calls)",
      true,
      overhead < 200,
    );
  };
  check_overhead("Normal", Editor.Model.mk(z, ~root=Language.Sort.Exp));
  let z_tydi =
    Zipper.set_buffer(
      z,
      ~mode=Selection.Unparsed,
      ~content=[Piece.Secondary(Secondary.mk(Id.mk(), "#x#"))],
    );
  check_overhead(
    "Buffer(Unparsed)",
    Editor.Model.mk(z_tydi, ~root=Language.Sort.Exp),
  );
};

/* Dismissing a parsed suggestion buffer can reopen a form that the buffer
   completed; Editor.Update.update and CachedSyntax.missing_shards_for must
   not reuse the pre-clear missing_shards. */
let dismissed_parsed_buffer_reindents = () => {
  let z = Test_Editing.perform(Zipper.init(), type_all("(\n1\n+ 2"));
  let closing =
    List.map(CachedSyntax.init(z).missing_shards, ~f=t => Piece.Tile(t));
  let z_parsed =
    Zipper.set_buffer(z, ~mode=Selection.Parsed, ~content=closing);
  let ed = Editor.Model.mk(z_parsed, ~root=Language.Sort.Exp);
  check(
    bool,
    "parsed buffer closes the open form in cached syntax",
    true,
    List.is_empty(ed.syntax.missing_shards),
  );
  check(
    bool,
    "missing_shards_for rejects cleared parsed buffer",
    true,
    Option.is_none(
      CachedSyntax.missing_shards_for(
        Zipper.clear_buffer(z_parsed),
        ed.syntax,
      ),
    ),
  );
  let settings = {
    ...Language.CoreSettings.on,
    auto_reindent: true,
  };
  let updated =
    Editor.Update.update(
      ~settings,
      Insert(")"),
      CachedStatics.empty,
      Id.Map.empty,
      ed,
    )
    |> Result.ok
    |> Option.value_exn;
  check(
    string,
    "closing after dismissing parsed buffer re-indents",
    "(\n  1\n  + 2)",
    text_of(updated.state.zipper),
  );
};

let reformat_tests = [
  test_case("indent a new form with stale syntax", `Quick, stale_syntax),
  test_case(
    "editor update reuses cached missing_shards under default settings",
    `Quick,
    editor_update_reuses_missing_shards,
  ),
  test_case(
    "dismissing a parsed buffer does not reuse pre-clear missing_shards",
    `Quick,
    dismissed_parsed_buffer_reindents,
  ),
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
