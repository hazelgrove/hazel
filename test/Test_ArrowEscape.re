open Alcotest;
open Haz3lcore;
open Web;

/* Keys leave the editor, or enter a projector or probe, only from a bare
   caret. With something selected they collapse the selection, also where it
   reaches the edge of the buffer (e.g. a lone projector). */

let zipper = Test_TabDispatch.padding_zipper;

let model_of = (z: Zipper.t): CodeEditable.Model.t =>
  CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, z));

let plain_key = (name: string): Util.Key.t => {
  key: D(name),
  code: name,
  sys: PC,
  shift: Up,
  meta: Up,
  ctrl: Up,
  alt: Up,
};
let arrows =
  List.map(
    ~f=plain_key,
    ["ArrowLeft", "ArrowUp", "ArrowRight", "ArrowDown"],
  );
/* What moves to the end of the line, on a Mac and on a PC. */
let cmd_right: Util.Key.t = {
  ...plain_key("ArrowRight"),
  sys: Mac,
  meta: Down,
};
let pc_end = plain_key("End");

let is_escape = (dir: Util.Direction.t, d: CodeEditable.View.key_dispatch) =>
  switch (d) {
  | Escape(side) => Util.Direction.equal(side, dir)
  | Copy
  | Cut
  | Paste
  | NothingSelected
  | Action(_)
  | Ignore => false
  };

/* A key is to be a move that leaves nothing selected and the text as it was.
   What it does instead, if it is not. */
let not_collapsing = (z: Zipper.t) => {
  let text = z => EditingPrelude.print_seg(Zipper.unselect_and_zip(z));
  let model = model_of(z);
  let before = text(z);
  key =>
    switch (CodeEditable.View.dispatch_key(model, key)) {
    | Action(Perform(Move(_)) as move) =>
      let settings = Settings.Model.init;
      let moved =
        CodeEditable.Update.update(~settings, move, model).model.editor.state.
          zipper;
      if (!Selection.is_empty(moved.selection)) {
        Some("keeps the selection");
      } else if (!String.equal(text(moved), before)) {
        Some("changes the text to " ++ text(moved));
      } else {
        None;
      };
    | Action(action) => Some("does " ++ CodeEditable.Update.show(action))
    | Escape(_) => Some("leaves the editor")
    | Copy
    | Cut
    | Paste
    | NothingSelected
    | Ignore => Some("is no move")
    };
};

/* The editor must let the configurable shortcut reach the palette. */
let token_chord_reaches_palette = () => {
  let settings = Settings.Model.init;
  let act = (model, action) =>
    CodeEditable.Update.update(~settings, action, model).model;
  let press = (model, key) =>
    switch (CodeEditable.View.dispatch_key(model, key)) {
    | Action(action) => act(model, action)
    | Escape(_)
    | Copy
    | Cut
    | Paste
    | NothingSelected
    | Ignore => fail("the editor ignores the key")
    };
  let choose = (model, id: ShortcutAction.t) => {
    let chosen = ref(None);
    let inject =
      Ui_effect.of_sync_fun(action => chosen := Some(act(model, action)));
    let cursor =
      CodeEditable.Selection.get_cursor_info(~inject, ~selection=(), model);
    List.find_exn(cursor.contextual_actions, ~f=a => Poly.equal(a.id, id)).
      update_action
    |> Option.value_exn
    |> Ui_effect.Expert.handle(~on_exn=raise);
    Option.value_exn(chosen^);
  };
  List.iter(
    [
      (ShortcutAction.ExtendSelectionLeftByToken, "left", "ArrowLeft", "hel"),
      (ExtendSelectionRightByToken, "right", "ArrowRight", "ium"),
    ],
    ~f=((id, name, arrow, selected)) => {
      check(
        option(string),
        "advertised chord",
        Some("alt+shift+" ++ name),
        ShortcutAction.default_hotkey(id),
      );
      let shift = {
        ...plain_key(arrow),
        shift: Down,
      };
      let model = press(model_of(zipper("foo + hel¦ium")), shift);
      let chord = {
        ...shift,
        alt: Down,
      };
      check(
        bool,
        "the editor lets the shortcut bubble",
        true,
        Poly.equal(CodeEditable.View.dispatch_key(model, chord), Ignore),
      );
      check(
        string,
        "palette",
        selected,
        Test_Editing.copied_text(choose(model, id).editor.state.zipper),
      );
    },
  );
};

let check_collapses = (label: string, z: Zipper.t, key: Util.Key.t) => {
  check(bool, label ++ ": selected", false, Selection.is_empty(z.selection));
  check(
    option(string),
    label ++ ", " ++ Util.Key.show(key),
    None,
    not_collapsing(z, key),
  );
};

let programs = [|
  "1 + 2",
  "\"a\" + f(x)",
  "case x | 1 => \"b\" | y => z end",
  "let x = 1 in\nlet y = \"s\" in\nx",
|];

let selection_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=300,
    "with a selection, an arrow or end of line only collapses it",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as case, last)) => {
      let (actions, z) =
        Test_RoundtripFuzz.(
          edited(programs, ~edit=n => [wide_action_of(n)], case)
        );
      /* The selection that the edits left, or else a new one. */
      let select =
        Selection.is_empty(z.selection)
          ? [Test_RoundtripFuzz.select_of(last)] : [];
      let z = List.fold_left(~f=Test_RoundtripFuzz.apply, ~init=z, select);
      QCheck.assume(!Selection.is_empty(z.selection));
      let fault = not_collapsing(z);
      List.for_all([cmd_right, pc_end, ...arrows], ~f=key =>
        switch (fault(key)) {
        | None => true
        | Some(fault) =>
          QCheck.Test.fail_reportf(
            "%s, after %s: %s %s",
            programs[start],
            String.concat(
              ~sep=", ",
              List.map(actions @ select, ~f=Action.show),
            ),
            Util.Key.show(key),
            fault,
          )
        }
      );
    },
  );

let tests = (
  "CodeEditable.dispatch_key",
  [
    test_case(
      "dispatch_key escapes on plain arrows at buffer boundaries",
      `Quick,
      () => {
        let at_start = model_of(zipper("¦1 + 2"));
        let at_end = model_of(zipper("1 + 2¦"));
        check(
          bool,
          "ArrowLeft at start escapes left",
          true,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, plain_key("ArrowLeft")),
          ),
        );
        check(
          bool,
          "ArrowUp at start escapes left",
          true,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, plain_key("ArrowUp")),
          ),
        );
        check(
          bool,
          "ArrowRight at start does not escape",
          false,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(
              at_start,
              plain_key("ArrowRight"),
            ),
          ),
        );
        check(
          bool,
          "ArrowRight at end escapes right",
          true,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(at_end, plain_key("ArrowRight")),
          ),
        );
        check(
          bool,
          "ArrowDown at end escapes right",
          true,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(at_end, plain_key("ArrowDown")),
          ),
        );
        let shift_left: Util.Key.t = {
          ...plain_key("ArrowLeft"),
          shift: Down,
        };
        check(
          bool,
          "Shift+ArrowLeft at start does not escape",
          false,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, shift_left),
          ),
        );
      },
    ),
    test_case(
      "PC token selection shortcuts reach the palette",
      `Quick,
      token_chord_reaches_palette,
    ),
    test_case(
      "dispatch_key copies and cuts only what is selected",
      `Quick,
      () => {
        let clipboard_key = (name, sys: Util.Key.sys): Util.Key.t =>
          switch (sys) {
          | Mac => {
              ...plain_key(name),
              sys,
              meta: Down,
            }
          | PC => {
              ...plain_key(name),
              sys,
              ctrl: Down,
            }
          };
        let dispatch_name = (d: CodeEditable.View.key_dispatch) =>
          switch (d) {
          | Copy => "Copy"
          | Cut => "Cut"
          | NothingSelected => "NothingSelected"
          | Escape(_) => "Escape"
          | Paste => "Paste"
          | Action(_) => "Action"
          | Ignore => "Ignore"
          };
        let expect = (label, z, copy, cut) =>
          List.iter(
            ~f=
              sys =>
                List.iter(
                  ~f=
                    ((name, expected)) =>
                      check(
                        string,
                        label ++ ": " ++ name,
                        dispatch_name(expected),
                        dispatch_name(
                          CodeEditable.View.dispatch_key(
                            model_of(z),
                            clipboard_key(name, sys),
                          ),
                        ),
                      ),
                  [("c", copy), ("x", cut)],
                ),
            [Util.Key.Mac, PC],
          );
        List.iter(
          ~f=
            program => {
              let z = zipper(program);
              expect(program, z, NothingSelected, NothingSelected);
              expect(
                program ++ ", all selected",
                Test_Editing.perform(z, [Select(All)]),
                Copy,
                Cut,
              );
            },
          ["¦678", "6¦78", "678¦", "(1, ¦2)", "1 +¦ 2"],
        );
        let (z_tydi_base, ci) =
          Test_TyDi.loaded_with_ci("let foo = 1 in (fo¦, 2)");
        let tydi_z = TyDi.set_buffer(~ci, z_tydi_base) |> Option.value_exn;
        check(
          bool,
          "TyDi suggestion occupies selection buffer",
          true,
          !Selection.is_empty(tydi_z.selection)
          && Selection.is_buffer(tydi_z.selection),
        );
        expect(
          "TyDi completion buffer",
          tydi_z,
          NothingSelected,
          NothingSelected,
        );
        let llm_z =
          Test_Editing.perform(zipper("¦ + 2"), [Buffer(Set(LLM("1")))]);
        check(
          bool,
          "LLM suggestion occupies selection buffer",
          true,
          !Selection.is_empty(llm_z.selection)
          && Selection.is_buffer(llm_z.selection),
        );
        expect(
          "LLM completion buffer",
          llm_z,
          NothingSelected,
          NothingSelected,
        );
      },
    ),
    test_case(
      "dispatch_key collapses a selected whole buffer on any arrow", `Quick, () => {
      List.iter(
        ~f=
          program => {
            let z = Test_Editing.perform(zipper(program), [Select(All)]);
            List.iter(~f=check_collapses(program, z), arrows);
          },
        ["¦1 + 2", "¦1"],
      )
    }),
    test_case(
      "dispatch_key collapses a lone selected projector on any arrow",
      `Quick,
      () => {
        let z =
          Test_Editing.perform(
            zipper("¦1"),
            [Project(SetIndicated(Specific(Fold))), Select(All)],
          );
        let is_lone_projector =
          switch (z.selection.content) {
          | [Projector(_)] => true
          | [Tile(_) | Grout(_) | Secondary(_)]
          | []
          | [_, _, ..._] => false
          };
        check(bool, "lone projector selected", true, is_lone_projector);
        let no_siblings =
          switch (Siblings.neighbors(z.relatives.siblings)) {
          | (None, None) => true
          | (Some(_), _)
          | (None, Some(_)) => false
          };
        check(bool, "no siblings around lone projector", true, no_siblings);
        List.iter(~f=check_collapses("lone projector", z), arrows);
      },
    ),
    test_case(
      "dispatch_key collapses a selection adjacent to a focusable projector",
      `Quick,
      () => {
        let is_textarea =
          fun
          | Some(Piece.Projector({ kind, _ })) =>
            ProjectorCore.Kind.equal(kind, TextArea)
          | Some(Tile(_) | Grout(_) | Secondary(_))
          | None => false;
        let is_textarea_focus = (dir: Util.Direction.t) =>
          fun
          | CodeEditable.View.Action(
              Perform(Project(Focus(_, TextArea, Some(d)))),
            ) =>
            Util.Direction.equal(d, dir)
          | CodeEditable.View.Action(_)
          | Escape(_)
          | Copy
          | Cut
          | Paste
          | NothingSelected
          | Ignore => false;

        /* Selection immediately right of a TextArea projector: plain
         * ArrowLeft must collapse the selection rather than handing off
         * keyboard focus into the projector. */
        let z_right =
          Test_Editing.perform(
            zipper("¦\"a\" + 1"),
            [
              Project(SetIndicated(Specific(TextArea))),
              Move(Local(Right, ByToken)),
              Select(Resize(Local(Right, ByToken))),
            ],
          );
        let (left_n, _) = Siblings.neighbors(z_right.relatives.siblings);
        check(bool, "left neighbor is TextArea", true, is_textarea(left_n));
        check_collapses(
          "selection right of TextArea",
          z_right,
          plain_key("ArrowLeft"),
        );

        /* Bare caret immediately right of a TextArea projector still hands
         * off keyboard focus into the projector from the right. */
        let z_bare_right =
          Test_Editing.perform(
            zipper("¦\"a\" + 1"),
            [
              Project(SetIndicated(Specific(TextArea))),
              Move(Local(Right, ByToken)),
            ],
          );
        check(
          bool,
          "bare caret right of TextArea focuses TextArea on ArrowLeft",
          true,
          is_textarea_focus(
            Right,
            CodeEditable.View.dispatch_key(
              model_of(z_bare_right),
              plain_key("ArrowLeft"),
            ),
          ),
        );

        /* Symmetrically, selection immediately left of a TextArea projector:
         * plain ArrowRight must collapse the selection. */
        let z_left =
          Test_Editing.perform(
            zipper("1 + ¦\"b\""),
            [
              Project(SetIndicated(Specific(TextArea))),
              Select(Resize(Local(Left, ByToken))),
            ],
          );
        let (_, right_n) = Siblings.neighbors(z_left.relatives.siblings);
        check(
          bool,
          "right neighbor is TextArea",
          true,
          is_textarea(right_n),
        );
        check_collapses(
          "selection left of TextArea",
          z_left,
          plain_key("ArrowRight"),
        );

        /* Bare caret immediately left of a TextArea projector still hands
         * off keyboard focus into the projector from the left. */
        let z_bare_left =
          Test_Editing.perform(
            zipper("1 + ¦\"b\""),
            [Project(SetIndicated(Specific(TextArea)))],
          );
        check(
          bool,
          "bare caret left of TextArea focuses TextArea on ArrowRight",
          true,
          is_textarea_focus(
            Left,
            CodeEditable.View.dispatch_key(
              model_of(z_bare_left),
              plain_key("ArrowRight"),
            ),
          ),
        );
      },
    ),
    test_case(
      "dispatch_key collapses a selection instead of bouncing to a row probe",
      `Quick,
      () => {
        let is_probe_focus =
          fun
          | CodeEditable.View.Action(
              Perform(Project(Focus(_, Probe, None))),
            ) =>
            true
          | CodeEditable.View.Action(_)
          | Escape(_)
          | Copy
          | Cut
          | Paste
          | NothingSelected
          | Ignore => false;
        /* Bare caret at end of line with a manual probe on the row still
         * bounces into the probe on Cmd+Right (Mac) and End (PC). */
        let z_bare_eol =
          Test_Editing.perform(
            zipper("1 ¦+ 2"),
            [Probe(ToggleManual), Move(Line(Right))],
          );
        check(
          bool,
          "manual probe present",
          false,
          List.is_empty(z_bare_eol.refractors.manuals),
        );
        check(
          bool,
          "bare caret at EOL bounces into probe on Cmd+ArrowRight",
          true,
          is_probe_focus(
            CodeEditable.View.dispatch_key(model_of(z_bare_eol), cmd_right),
          ),
        );
        check(
          bool,
          "bare caret at EOL bounces into probe on End",
          true,
          is_probe_focus(
            CodeEditable.View.dispatch_key(model_of(z_bare_eol), pc_end),
          ),
        );

        let inside =
          Test_Editing.perform(
            Test_Editing.parse_with_caret("f¦oo"),
            [Probe(ToggleManual)],
          );
        check(
          bool,
          "probe on foo",
          false,
          List.is_empty(inside.refractors.manuals),
        );
        List.iter(
          [cmd_right, pc_end],
          ~f=key => {
            check(
              bool,
              "inside the last word, go to its end",
              false,
              is_probe_focus(
                CodeEditable.View.dispatch_key(model_of(inside), key),
              ),
            );
            check_collapses(
              "inside the last word",
              Test_Editing.perform(inside, Test_Editing.sel_r(1)),
              key,
            );
          },
        );
        /* With a selection reaching end of line, Cmd+Right (Mac) and End
         * (PC) must collapse the selection instead of focusing the probe. */
        let z_selected = Test_Editing.perform(z_bare_eol, [Select(All)]);
        List.iter(
          ~f=check_collapses("probe row", z_selected),
          [cmd_right, pc_end],
        );
      },
    ),
  ]
  @ selection_law,
);
