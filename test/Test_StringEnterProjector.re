open Alcotest;
open Haz3lcore;

let parse = Test_Editing.parse_with_caret;

/* Undo entries are slimmed (syntax and statics dropped), so a restored page
   is not physically the original; its editor state (zipper and caret) is. */
let same_editor_state = (a: Web.History.Model.t, b: Web.History.Model.t) =>
  phys_equal(
    Web.Page.Update.get_editor(a.current).editor.state,
    Web.Page.Update.get_editor(b.current).editor.state,
  );
let convert = z => {
  let elaborated = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (projected, id, offset) =
    ProjectorPerform.newline_in_string(z, ~elaborated) |> Option.value_exn;
  (Settle.go(~was=z, projected, ~root=Exp), id, offset);
};
let content = z =>
  switch (Zipper.generalized_neighbor(Right, z)) {
  | Some(Projector(pr)) =>
    check(
      bool,
      "text projector",
      true,
      ProjectorCore.Kind.equal(pr.kind, TextArea),
    );
    Piece.unparenthesize(pr.syntax)
    |> MakeTerm.for_projection
    |> Option.bind(~f=TextAreaProj.string_of)
    |> Option.value_exn;
  | _ => fail("Expected a text projector at the caret")
  };
let conversion = (name, source, expected, offset) =>
  test_case(
    name,
    `Quick,
    () => {
      let (z, _, actual_offset) = convert(parse(source));
      check(string, "text value", expected, content(z));
      check(int, "UTF-16 caret after newline", offset, actual_offset);
      /* A projected edit must survive the normal clipboard/persistence syntax. */
      let printed = Printer.of_zipper(~holes="", z);
      let reparsed = Parser.to_zipper(~root=Exp, printed) |> Option.value_exn;
      check(
        string,
        "serialized round trip",
        printed,
        Printer.of_zipper(~holes="", reparsed),
      );
    },
  );

let join_roundtrip = (name, source) =>
  test_case(
    name,
    `Quick,
    () => {
      let original = parse(source);
      let (projected, id, offset) = convert(original);
      List.iter(
        ~f=
          ((direction, position)) => {
            let restored =
              ProjectorPerform.join_text_lines(
                projected,
                id,
                position,
                position,
                direction,
              )
              |> Option.value_exn
              |> Settle.go(~was=projected, ~root=Exp);
            check(
              string,
              "source and caret restored",
              Test_Editing.printer(original),
              Test_Editing.printer(restored),
            );
          },
        [(Util.Direction.Left, offset), (Right, offset - 1)],
      );
    },
  );

/* One action, reporting failure rather than failing the test. */
let attempt = (a: Action.t, z: Zipper.t) => Test_Editing.perform_one(a, z);

/* Two-character selection ending at the caret. */
let select_left = source =>
  Test_Editing.perform(
    parse(source),
    [
      Select(Resize(Local(Left, ByChar))),
      Select(Resize(Local(Left, ByChar))),
    ],
  );

let paste = (z, text) =>
  Test_Editing.perform(
    z,
    [Action.Paste(Parser.prepare_clipboard(z, text))],
  );

let paste_case = (name, source, text, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = paste(parse(source), text);
      check(string, "pasted value", expected, content(z));
      let serialized = Printer.of_zipper(~holes="", z);
      check(
        string,
        "copy/paste round trip",
        serialized,
        Parser.to_zipper(~root=Exp, serialized)
        |> Option.value_exn
        |> Printer.of_zipper(~holes=""),
      );
    },
  );

let check_hints = (selector, element) =>
  List.iter(
    [
      "data-gramm",
      "data-gramm_editor",
      "data-enable-grammarly",
      "data-lt-active",
    ],
    ~f=name =>
    check(
      option(string),
      selector ++ " " ++ name,
      Some("false"),
      Test_ProbeDrawer.attribute(element, name),
    )
  );

/* The editor, its text projector and the instructor prompt all opt out. */
let writing_assistants = () => {
  open Test_LineNumbers;
  let model = cell({|^^text("abc")|});
  let ignore_event = _ => Ui_effect.Ignore;
  let prompt =
    Web.InstructorEditViews.prompt_view(
      ~globals=globals(~line_numbers=false),
      ~inject_explainthis=ignore_event,
      ~instructor_mode=true,
      ~is_editing=true,
      ~prompt="Write a function",
      ~on_focus_textbox=ignore_event,
      ~toggle_editing=ignore_event,
      ~update_prompt=ignore_event,
    );
  let nodes =
    html([cell_view(~line_numbers=false, ~lines=false, model), prompt]);
  List.iter(
    [".code-editor", "textarea.text-projector-input", "textarea.prompt-text"],
    ~f=selector => {
      let elements = select(selector, nodes);
      check(bool, selector, true, !List.is_empty(elements));
      List.iter(elements, ~f=check_hints(selector));
    },
  );
};

let tests = (
  "StringEnterProjector",
  [
    test_case(
      "writing assistant hints on the editor and textarea",
      `Quick,
      writing_assistants,
    ),
    paste_case(
      "multiline paste preserves leading spaces",
      "\"left¦right\"",
      "  a\n    b",
      "left  a\n    bright",
    ),
    paste_case(
      "paste normalizes Windows newlines",
      "\"¦\"",
      "a\r\nb",
      "a\nb",
    ),
    paste_case(
      "paste preserves combining characters",
      "\"é¦中\"",
      "é\n👩‍💻",
      "éé\n👩‍💻中",
    ),
    test_case(
      "multiline paste replaces either selection direction", `Quick, () => {
      List.iter(
        ~f=
          ((source, direction)) => {
            let z =
              Test_Editing.perform(
                parse(source),
                [
                  Select(Resize(Local(direction, ByChar))),
                  Select(Resize(Local(direction, ByChar))),
                ],
              );
            let z = paste(z, " X\n  Y ");
            check(
              string,
              "only selected characters replaced",
              "ab X\n  Y ef",
              content(z),
            );
          },
        [("\"ab¦cdef\"", Util.Direction.Right), ("\"abcd¦ef\"", Left)],
      )
    }),
    test_case(
      "ordinary source paste remains syntax",
      `Quick,
      () => {
        let z = paste(parse("¦"), "\"a\"\n\"b\"");
        check(
          string,
          "source",
          "\"a\"\n \"b\"",
          Printer.of_zipper(~holes="", z),
        );
      },
    ),
    test_case(
      "unrepresentable pasted text is not silently changed", `Quick, () => {
      List.iter(
        ~f=
          ((source, text)) => {
            let z = parse(source);
            let elaborated = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
            check(
              bool,
              "conversion refused",
              true,
              Option.is_none(
                ProjectorPerform.insert_text_in_string(z, text, ~elaborated),
              ),
            );
          },
        [
          ("\"¦\"", "quote \"\ntext"),
          ("\"¦\"", "literal \\n\ntext"),
          ("\"¦n\"", "text\n\\"),
        ],
      )
    }),
    test_case(
      "native Unicode boundaries and selections",
      `Quick,
      () => {
        open Js_of_ocaml;
        let area: Util.WebUtil.TextArea.t =
          Js.Unsafe.coerce(
            Js.Unsafe.obj([|
              ("value", Js.Unsafe.inject(Js.string("é\n👩‍💻"))),
              ("selectionStart", Js.Unsafe.inject(7)),
              ("selectionEnd", Js.Unsafe.inject(7)),
            |]),
          );
        check(
          bool,
          "UTF-16 end",
          true,
          Util.WebUtil.TextArea.caret_at_end(area),
        );
        Js.Unsafe.set(area, "selectionStart", 0);
        check(
          bool,
          "selected range stays inside at start",
          false,
          Util.WebUtil.TextArea.caret_at_start(area),
        );
        check(
          bool,
          "selected range stays inside at end",
          false,
          Util.WebUtil.TextArea.caret_at_end(area),
        );
        Js.Unsafe.set(area, "selectionEnd", 0);
        check(
          bool,
          "collapsed start",
          true,
          Util.WebUtil.TextArea.caret_at_start(area),
        );
      },
    ),
    join_roundtrip("Backspace/Delete round trip", "\"hello¦ world\""),
    join_roundtrip("round trip at start", "\"¦hello\""),
    join_roundtrip("round trip at end", "\"hello¦\""),
    join_roundtrip("round trip empty string", "\"¦\""),
    join_roundtrip("round trip Unicode", "\"é👩‍💻é¦中\""),
    join_roundtrip("round trip indented", "let x =\n  \"left¦right\"\nin x"),
    test_case("only removing the final linebreak converts", `Quick, () => {
      List.iter(
        ~f=
          ((text, start, finish, direction)) => {
            check(
              bool,
              "stays projected",
              true,
              Option.is_none(
                TextAreaProj.joined_string(text, start, finish, direction),
              ),
            )
          },
        [
          ("single line", 4, 4, Util.Direction.Left),
          ("a\nb\nc", 2, 2, Left),
          ("a\nb", 3, 3, Left),
          ("a\nb", 0, 0, Left),
          ("a\nb", 3, 3, Right),
          ("a\n\"b", 2, 2, Left),
          ("a\\\nn", 3, 3, Left),
        ],
      )
    }),
    test_case("selection deletion can remove the final linebreaks", `Quick, () => {
      check(
        option(pair(string, int)),
        "selection replacement",
        Some(("ad", 1)),
        TextAreaProj.joined_string("ab\nc\nd", 1, 5, Left),
      )
    }),
    test_case("joining can form a new grapheme", `Quick, () => {
      check(
        option(pair(string, int)),
        "caret after the combined grapheme",
        Some(("áb", 1)),
        TextAreaProj.joined_string("a\ńb", 2, 2, Left),
      )
    }),
    conversion("middle", "\"hello¦ world\"", "hello\n world", 6),
    conversion("start", "\"¦hello\"", "\nhello", 1),
    conversion("end", "\"hello¦\"", "hello\n", 6),
    conversion("empty", "\"¦\"", "\n", 1),
    conversion(
      "Unicode graphemes and UTF-16",
      "\"é👩‍💻é¦中\"",
      "é👩‍💻é\n中",
      9,
    ),
    conversion("existing linebreak escape", "\"a\\nb¦c\"", "a\nb\nc", 4),
    conversion("caret inside linebreak escape", "\"a\\¦nb\"", "a\n\nb", 3),
    conversion(
      "indented expression",
      "let x =\n  \"left¦right\"\nin x",
      "left\nright",
      5,
    ),
    test_case("comments and boundaries are not converted", `Quick, () => {
      List.iter(
        ~f=
          source =>
            check(
              bool,
              source,
              false,
              ProjectorPerform.can_newline_in_string(parse(source)),
            ),
        ["# a¦b #", "¦\"ab\"", "\"ab\"¦", "12¦3"],
      )
    }),
    test_case(
      "a linebreak in an expression string converts",
      `Quick,
      () => {
        /* Shift+Enter and other Insert paths, not only the Enter shortcut. */
        let z = Test_Editing.perform(parse("\"ab¦cd\""), [Insert("\n")]);
        FocusEffect.scheduled := None;
        check(string, "text value", "ab\ncd", content(z));
      },
    ),
    test_case(
      "Enter replaces a selection inside a string",
      `Quick,
      () => {
        let z = select_left("\"abcd¦ef\"");
        check(
          bool,
          "convertible",
          true,
          ProjectorPerform.can_newline_in_string(z),
        );
        let elaborated = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        let (z, _, offset) =
          ProjectorPerform.newline_in_string(z, ~elaborated)
          |> Option.value_exn;
        check(string, "text value", "ab\nef", content(z));
        check(int, "UTF-16 caret after newline", 3, offset);
      },
    ),
    test_case(
      "labels and pattern strings refuse linebreaks",
      `Quick,
      () => {
        let refused = (name, z) =>
          List.iter(
            ~f=
              a =>
                check(
                  bool,
                  name ++ ": " ++ Action.show(a),
                  true,
                  Result.is_error(attempt(a, z)),
                ),
            [Action.Insert("\n"), Paste("one\ntwo")],
          );
        List.iter(
          ~f=source => refused(source, parse(source)),
          [
            "(`my¦ label`=1, 2)",
            "let t = (abc=1) in t.`ab¦c`",
            "let (`ab¦c`=y) = (`abc`=1) in y",
            "fun (x : (`a¦b`=Int)) -> x",
            "case \"x\" | \"ab¦c\" => 1 | _ => 2 end",
            "let \"ab¦c\" = \"abc\" in 1",
          ],
        );
        refused("selection in a label", select_left("(`abcd¦e`=1)"));
      },
    ),
    test_case(
      "linebreaks next to labels are still code",
      `Quick,
      () => {
        let z =
          Test_Editing.perform(parse("(`ab`=1,¦ 2)"), [Insert("\n")]);
        check(
          string,
          "source",
          "(`ab`=1,\n   2)",
          Printer.of_zipper(~holes="", z),
        );
      },
    ),
    test_case(
      "undo retains native selection metadata",
      `Quick,
      () => {
        let initial = Test_Undo.mk_model();
        let focus =
          FocusEffect.TextAreaFocus("test-textarea", 2, 7, "backward");
        FocusEffect.input_focus := Some(focus);
        let edited = Test_Undo.apply(initial, Test_Undo.insert("x"));
        FocusEffect.scheduled := None;
        let undone = Test_Undo.apply(edited, Test_Undo.undo);
        check(
          bool,
          "same program model",
          true,
          same_editor_state(undone, initial),
        );
        check(
          bool,
          "native range and direction scheduled",
          true,
          Poly.equal(
            FocusEffect.scheduled^,
            Some(TextArea("test-textarea", 2, 7, "backward")),
          ),
        );
        FocusEffect.scheduled := None;
      },
    ),
    test_case(
      "conversion is one undoable edit with caret restoration",
      `Quick,
      () => {
        let m = Test_Undo.mk_model();
        let m = Test_Undo.apply(m, Globals(ActiveEditor(Select(All))));
        let m =
          Test_Undo.apply(m, Globals(ActiveEditor(Paste("\"abcd\""))));
        let m =
          List.fold([(), (), ()], ~init=m, ~f=(m, _) =>
            Test_Undo.apply(
              m,
              Globals(ActiveEditor(Move(Local(Left, ByChar)))),
            )
          );
        let edited =
          Test_Undo.apply(
            m,
            Globals(ActiveEditor(Project(NewlineInString))),
          );
        check(
          int,
          "one history entry",
          Test_Undo.undo_len(m) + 1,
          Test_Undo.undo_len(edited),
        );
        /* The browser recalculates syntax between edits; projector indices
         * are resolved from that refreshed cache. */
        let edited =
          Web.History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=true,
            ~dynamics=false,
            edited,
          );
        let joined =
          Test_Undo.apply(
            edited,
            Globals(ActiveEditor(Project(JoinTextLines(0, 3, 3, Left)))),
          );
        check(
          int,
          "joining adds one history entry",
          Test_Undo.undo_len(edited) + 1,
          Test_Undo.undo_len(joined),
        );
        check(
          string,
          "joining restores original text",
          Test_Undo.text_of(m),
          Test_Undo.text_of(joined),
        );
        let undo_join = Test_Undo.apply(joined, Test_Undo.undo);
        check(
          bool,
          "undo restores the multiline projector",
          true,
          same_editor_state(undo_join, edited),
        );
        let redo_join = Test_Undo.apply(undo_join, Test_Undo.redo);
        check(
          bool,
          "redo restores the joined string",
          true,
          same_editor_state(redo_join, joined),
        );
        let undone = Test_Undo.apply(edited, Test_Undo.undo);
        check(
          bool,
          "original model and caret",
          true,
          same_editor_state(undone, m),
        );
        let redone = Test_Undo.apply(undone, Test_Undo.redo);
        check(
          bool,
          "projector restored",
          true,
          same_editor_state(redone, edited),
        );
      },
    ),
    test_case(
      "keyboard focus defers to FocusEffect and survives missing DOM",
      `Quick,
      () => {
        open Js_of_ocaml;
        /* Regression: entering a TextArea via ArrowLeft/ArrowRight during
         * Update (before after_display mounts the <textarea>, or while culled)
         * previously called WebUtil.TextArea.get synchronously and raised
         * Failure("TextArea.get"). */
        let (projected, id, _) = convert(parse("\"ab¦cd\""));
        let syntax =
          CachedSyntax.mk(
            ~show_implicit_quantifiers=false,
            ~info_map=Util.Id.Map.empty,
            ~dyn_map=Language.Dynamics.Map.empty,
            projected,
          );
        let elaborated = MakeTerm.from_zip_for_sem(projected, ~root=Exp).term;
        let focus_dir = d => {
          FocusEffect.scheduled := None;
          let res =
            ProjectorPerform.go(
              syntax.term_data,
              Focus(0, TextArea, Some(d)),
              projected,
              syntax.projector_list,
              ProjectorPerform.refractor_list(projected),
              ~elaborated,
              ~root=Exp,
            );
          check(bool, "focus action succeeds", true, Result.is_ok(res));
          check(
            bool,
            "deferred edge focus scheduled",
            true,
            Poly.equal(
              FocusEffect.scheduled^,
              Some(FocusEffect.TextAreaEdge(Util.Id.cls(id), d)),
            ),
          );
        };
        focus_dir(Left);
        /* Missing DOM element (culled or not yet mounted): execute returns
         * false without raising. */
        FakePage.with_props(
          FakePage.document(),
          [
            (
              "querySelector",
              Js.Unsafe.inject(Js.wrap_callback(_ => Js.null)),
            ),
            (
              "getElementById",
              Js.Unsafe.inject(Js.wrap_callback(_ => Js.null)),
            ),
          ],
          () =>
          check(
            bool,
            "missing DOM returns false",
            false,
            FocusEffect.execute(),
          )
        );
        /* Mounted textarea: Left sets caret to start, Right sets caret to end. */
        let focused = ref(false);
        let fake_area =
          Js.Unsafe.obj([|
            ("tagName", Js.Unsafe.inject(Js.string("TEXTAREA"))),
            ("value", Js.Unsafe.inject(Js.string("ab\ncd"))),
            ("selectionStart", Js.Unsafe.inject(2)),
            ("selectionEnd", Js.Unsafe.inject(3)),
            (
              "focus",
              Js.Unsafe.inject(Js.wrap_callback(() => focused := true)),
            ),
          |]);
        let run_mounted = d => {
          focused := false;
          focus_dir(d);
          FakePage.with_props(
            FakePage.document(),
            [
              (
                "querySelector",
                Js.Unsafe.inject(
                  Js.wrap_callback(_ => Js.Opt.return(fake_area)),
                ),
              ),
              (
                "getElementById",
                Js.Unsafe.inject(Js.wrap_callback(_ => Js.null)),
              ),
            ],
            () =>
            check(
              bool,
              "mounted DOM returns true",
              true,
              FocusEffect.execute(),
            )
          );
          check(bool, "textarea focused", true, focused^);
        };
        run_mounted(Left);
        check(
          int,
          "Left start=0",
          0,
          Js.Unsafe.get(fake_area, "selectionStart"),
        );
        check(
          int,
          "Left end=0",
          0,
          Js.Unsafe.get(fake_area, "selectionEnd"),
        );
        run_mounted(Right);
        check(
          int,
          "Right start=len",
          5,
          Js.Unsafe.get(fake_area, "selectionStart"),
        );
        check(
          int,
          "Right end=len",
          5,
          Js.Unsafe.get(fake_area, "selectionEnd"),
        );
        FocusEffect.scheduled := None;
      },
    ),
  ],
);
