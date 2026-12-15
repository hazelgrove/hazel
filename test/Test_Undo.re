open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (): History.Model.t => {
  let globals = Globals.Model.init();
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(~f=fst, slides);
  let scratch =
    ScratchMode.Persist.load_all(
      "scratch",
      ~settings=globals.settings.core,
      ~default_names,
      ~default_current,
    );
  let editors: Editors.Model.t = Scratch(scratch);
  let page: Page.Model.t = {
    globals,
    editors,
    explain_this: ExplainThisModel.init,
    selection: Editors.Selection.default_selection(editors),
  };
  {
    current: page,
    undo_stack: [],
    redo_stack: [],
    typing_group: 0,
  };
};

let apply = (model: History.Model.t, action: Page.Update.t): History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

let insert = (s: string): Page.Update.t =>
  Globals(ActiveEditor(Insert(s)));
let paste = (s: string): Page.Update.t => Globals(ActiveEditor(Paste(s)));
let move_right: Page.Update.t =
  Globals(ActiveEditor(Move(Local(Right, ByChar))));
let undo: Page.Update.t = Globals(Undo);
let redo: Page.Update.t = Globals(Redo);

let text_of = (model: History.Model.t): string =>
  Page.Update.get_editor(model.current).editor.state.zipper
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

let undo_len = (model: History.Model.t) => List.length(model.undo_stack);
let redo_len = (model: History.Model.t) => List.length(model.redo_stack);
let labels = entries =>
  List.map(~f=(entry: History.Model.entry) => entry.history_label, entries);

let rows = (~undo, entries) => {
  let (visible, _) = History.View.history_rows(~undo, entries);
  List.map(visible, ~f=(row: History.View.row) => (row.label, row.steps));
};

let row_list = list(pair(string, int));

let jump = (~undo, index, model: History.Model.t) => {
  let entries = undo ? model.undo_stack : model.redo_stack;
  let (visible, _) = History.View.history_rows(~undo, entries);
  apply(
    model,
    History.View.row_action(~undo, List.nth_exn(visible, index)),
  );
};

let tests = (
  "Undo",
  [
    test_case(
      "edit then undo restores the original state",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        check(
          bool,
          "insert changed the program",
          true,
          !String.equal(text_of(m1), t0),
        );
        check(int, "edit pushed one undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(string, "undo restores original text", t0, text_of(m2));
        check(
          bool,
          "undo restores the exact pre-edit model",
          true,
          phys_equal(m2.current, m0.current),
        );
        check(int, "undo stack is empty again", 0, undo_len(m2));
        check(int, "undone edit moved to redo stack", 1, redo_len(m2));
      },
    ),
    test_case(
      "undo does not undo the undo",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, insert("2"));
        check(int, "two edits pushed two undo entries", 2, undo_len(m2));
        let m3 = apply(m2, undo);
        check(
          string,
          "first undo returns to the intermediate state",
          t1,
          text_of(m3),
        );
        /* If undo were itself historic, this second undo would bounce
         * forward to the post-"2" state instead of walking further back. */
        let m4 = apply(m3, undo);
        check(
          string,
          "second undo keeps walking back to the original",
          t0,
          text_of(m4),
        );
        check(int, "undo stack is empty", 0, undo_len(m4));
        check(int, "both edits are on the redo stack", 2, redo_len(m4));
      },
    ),
    test_case(
      "undo with no history is rejected and changes nothing",
      `Quick,
      () => {
        let m0 = mk_model();
        switch (apply(m0, undo)) {
        | _ => fail("undo on an empty stack should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
      },
    ),
    test_case(
      "redo restores the undone edit",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        let m3 = apply(m2, redo);
        check(string, "redo restores the edited text", t1, text_of(m3));
        check(
          bool,
          "redo restores the exact post-edit model",
          true,
          phys_equal(m3.current, m1.current),
        );
        check(int, "redo moved the entry back to undo", 1, undo_len(m3));
        check(int, "redo stack is empty again", 0, redo_len(m3));
        switch (apply(m3, redo)) {
        | _ => fail("redo with nothing to redo should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
      },
    ),
    test_case(
      "edit labels follow their entries through undo and redo in order",
      `Quick,
      () => {
        let edited =
          mk_model() |> apply(_, insert("1")) |> apply(_, paste("2"));
        let label_list = list(option(string));
        check(
          label_list,
          "newest edit is first in undo history",
          [Some("Paste"), Some("Insert text")],
          labels(edited.undo_stack),
        );
        let undone = edited |> apply(_, undo) |> apply(_, undo);
        check(
          label_list,
          "first edit to replay is first in redo history",
          [Some("Insert text"), Some("Paste")],
          labels(undone.redo_stack),
        );
        let redone = apply(undone, redo);
        check(
          label_list,
          "redone edit kept its original label",
          [Some("Insert text")],
          labels(redone.undo_stack),
        );
        check(
          label_list,
          "the remaining redo entry kept its original label",
          [Some("Paste")],
          labels(redone.redo_stack),
        );
      },
    ),
    test_case(
      "typing makes one row while shortcuts still undo individual keys",
      `Quick,
      () => {
        let typed =
          List.fold(
            ["m", "a", "p", "(", "f", ")"], ~init=mk_model(), ~f=(m, key) =>
            apply(m, insert(key))
          );
        check(
          row_list,
          "the typed keys appear in order",
          [("Typed \"map(f)\"", 6)],
          rows(~undo=true, typed.undo_stack),
        );
        let partial = typed |> apply(_, undo) |> apply(_, undo);
        check(
          row_list,
          "remaining keys",
          [("Typed \"map(\"", 4)],
          rows(~undo=true, partial.undo_stack),
        );
        check(
          row_list,
          "redo is in typing order",
          [("Typed \"f)\"", 2)],
          rows(~undo=false, partial.redo_stack),
        );
        let restored = partial |> apply(_, redo) |> apply(_, redo);
        check(
          row_list,
          "redo rejoins the original group",
          [("Typed \"map(f)\"", 6)],
          rows(~undo=true, restored.undo_stack),
        );
        let branch = apply(partial, insert("x"));
        check(
          row_list,
          "new typing after undo starts a separate group",
          [("Typed \"x\"", 1), ("Typed \"map(\"", 5)],
          rows(~undo=true, branch.undo_stack),
        );
        check(int, "new typing discards redo", 0, redo_len(branch));
      },
    ),
    test_case(
      "navigation and paste break typing groups but viewport changes do not",
      `Quick,
      () => {
        let edited =
          mk_model()
          |> apply(_, insert("1"))
          |> apply(
               _,
               Globals(
                 UpdateVisibleRows({
                   first: 0,
                   last: 10,
                 }),
               ),
             )
          |> apply(_, insert("2"))
          |> apply(_, Globals(ActiveEditor(Move(Start))))
          |> apply(_, insert("3"))
          |> apply(_, paste("4"))
          |> apply(_, insert("5"));
        check(
          row_list,
          "row distances count all keystrokes",
          [
            ("Typed \"5\"", 1),
            ("Paste", 2),
            ("Typed \"3\"", 3),
            ("Typed \"12\"", 5),
          ],
          rows(~undo=true, edited.undo_stack),
        );
      },
    ),
    test_case(
      "row jumps include the selected group and preserve intermediate states",
      `Quick,
      () => {
        let original = mk_model();
        let first =
          original |> apply(_, insert("1")) |> apply(_, insert("2"));
        let pasted = apply(first, paste("3"));
        let edited =
          pasted |> apply(_, insert("4")) |> apply(_, insert("5"));
        let middle = jump(~undo=true, 1, edited);
        check(
          string,
          "undo through paste",
          text_of(first),
          text_of(middle),
        );
        check(
          row_list,
          "redo rows start with the paste",
          [("Paste", 1), ("Typed \"45\"", 3)],
          rows(~undo=false, middle.redo_stack),
        );
        let start = jump(~undo=true, 0, middle);
        check(
          string,
          "undo first group",
          text_of(original),
          text_of(start),
        );
        let restored = jump(~undo=false, 2, start);
        check(
          string,
          "redo all groups",
          text_of(edited),
          text_of(restored),
        );
        check(int, "redo exhausted", 0, redo_len(restored));
        let last_group = jump(~undo=true, 0, restored);
        check(
          string,
          "undo only the last group",
          text_of(pasted),
          text_of(last_group),
        );
        check(
          string,
          "single redo still restores the intermediate key",
          text_of(apply(edited, undo)),
          text_of(apply(last_group, redo)),
        );
      },
    ),
    test_case(
      "jumping across scratchpads keeps live modifiers and resets viewport",
      `Quick,
      () => {
        let first = mk_model();
        let second = apply(first, Editors(Scratch(AddSlide)));
        let edited =
          second
          |> apply(_, insert("1"))
          |> apply(_, Globals(SetMetaDown(true)))
          |> apply(
               _,
               Globals(
                 UpdateVisibleRows({
                   first: 1,
                   last: 10,
                 }),
               ),
             );
        let jumped = jump(~undo=true, 1, edited);
        check(
          string,
          "original editor",
          Editors.Model.editor_key(first.current.editors),
          Editors.Model.editor_key(jumped.current.editors),
        );
        check(
          bool,
          "modifier still held",
          true,
          jumped.current.globals.meta_down,
        );
        check(
          bool,
          "old viewport discarded",
          true,
          Option.is_none(jumped.current.globals.visible_rows),
        );
        let restored = jump(~undo=false, 1, jumped);
        check(
          string,
          "restored editor text",
          text_of(edited),
          text_of(restored),
        );
      },
    ),
    test_case(
      "invalid jump counts are rejected",
      `Quick,
      () => {
        let edited = apply(mk_model(), insert("1"));
        List.iter(
          [
            Page.Update.Globals(UndoSteps(0)),
            Globals(UndoSteps(-1)),
            Globals(UndoSteps(2)),
            Globals(RedoSteps(1)),
          ],
          ~f=action =>
          check_raises("invalid jump", Updated.InvalidAction, () =>
            ignore(apply(edited, action))
          )
        );
      },
    ),
    test_case(
      "scratchpad and settings actions have distinct history labels",
      `Quick,
      () => {
        let scratchpad = apply(mk_model(), Editors(Scratch(AddSlide)));
        let with_setting =
          apply(scratchpad, Globals(Set(ToggleLineNumbers)));
        check(
          list(option(string)),
          "history names both actions",
          [Some("Toggle line numbers"), Some("Add scratchpad")],
          labels(with_setting.undo_stack),
        );
        let undone = apply(with_setting, undo);
        check(
          list(option(string)),
          "the setting label survives undo",
          [Some("Toggle line numbers")],
          labels(undone.redo_stack),
        );
      },
    ),
    test_case(
      "code history labels agree with undoability",
      `Quick,
      () => {
        let cases: list((Haz3lcore.Action.t, option(string))) = [
          (Copy, None),
          (Move(Local(Right, ByChar)), None),
          (Select(All), None),
          (Project(RemoveIndicated), Some("Remove projector")),
          (Probe(ToggleManual), Some("Toggle manual probe")),
          (Probe(RemoveAll), Some("Remove all probes")),
          (
            Structural(Update(Definition, "f", "1")),
            Some("Update binding"),
          ),
          (Structural(Delete(Definition, "f")), Some("Delete binding")),
          (
            Structural(Insert(Before, "f", "let x = 1 in")),
            Some("Insert binding"),
          ),
          (Cut, Some("Cut")),
        ];
        List.iter(
          cases,
          ~f=((action, expected)) => {
            let label = CodeEditable.Update.history_label(action);
            check(option(string), "action label", expected, label);
            check(
              bool,
              "a label is present exactly when the action is undoable",
              Haz3lcore.Action.is_historic(action),
              Option.is_some(label),
            );
          },
        );
      },
    ),
    test_case(
      "keyboard cut uses Cut for a selection and forward delete otherwise",
      `Quick,
      () => {
        let perform_cut = (model: History.Model.t) => {
          let zipper =
            Page.Update.get_editor(model.current).editor.state.zipper;
          let action =
            CodeEditable.Update.keyboard_cut_action(zipper.selection);
          apply(model, Globals(ActiveEditor(action)));
        };
        let edited =
          mk_model() |> apply(_, insert("1")) |> apply(_, insert("2"));
        let selected = apply(edited, Globals(ActiveEditor(Select(All))));
        let cut = perform_cut(selected);
        check(
          option(string),
          "a selected range is recorded as Cut",
          Some("Cut"),
          List.hd_exn(labels(cut.undo_stack)),
        );
        check(
          string,
          "undo restores the cut text",
          text_of(edited),
          text_of(apply(cut, undo)),
        );

        let start = apply(edited, Globals(ActiveEditor(Move(Start))));
        let deleted = perform_cut(start);
        check(
          string,
          "the character to the right is removed",
          "2",
          text_of(deleted),
        );
        check(
          option(string),
          "forward deletion is recorded as Delete",
          Some("Delete"),
          List.hd_exn(labels(deleted.undo_stack)),
        );
      },
    ),
    test_case(
      "a new edit clears the redo stack",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        check(int, "undo left a redo entry", 1, redo_len(m2));
        let m3 = apply(m2, paste("2"));
        check(int, "new edit cleared the redo stack", 0, redo_len(m3));
        check(
          list(option(string)),
          "only the new edit appears in undo history",
          [Some("Paste")],
          labels(m3.undo_stack),
        );
      },
    ),
    test_case(
      "non-historic actions leave both stacks untouched",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        /* Caret movement is not historic (Action.is_historic) */
        let m3 = apply(m2, move_right);
        check(int, "move did not push an undo entry", 0, undo_len(m3));
        check(int, "move preserved the redo stack", 1, redo_len(m3));
        let m4 = apply(m3, redo);
        check(
          string,
          "redo still works after a non-historic action",
          t1,
          text_of(m4),
        );
      },
    ),
    test_case(
      "undo keeps the current font metrics",
      `Quick,
      () => {
        /* On load a slide's default is applied (historic) before the font
           is first measured, so the undo entry holds placeholder metrics */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let fm: FontMetrics.t = {
          row_height: 25.,
          col_width: 10.4,
        };
        let m2 = apply(m1, Globals(SetFontMetrics(fm)));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the measured font",
          true,
          FontMetrics.equal(m3.current.globals.font_metrics, fm),
        );
        /* Re-measure (e.g. zoom) while undone: redo keeps the new metrics,
           not the ones the redo entry was taken with */
        let fm2: FontMetrics.t = {
          row_height: 30.,
          col_width: 12.,
        };
        let m4 = apply(m3, Globals(SetFontMetrics(fm2)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept the re-measured font",
          true,
          FontMetrics.equal(m5.current.globals.font_metrics, fm2),
        );
      },
    ),
    test_case(
      "undo and redo keep the held modifier keys",
      `Quick,
      () => {
        /* Cmd+Z runs with Cmd held; the snapshot was taken with it up */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, Globals(SetMetaDown(true)));
        let m3 = apply(m2, undo);
        check(bool, "undo kept Cmd held", true, m3.current.globals.meta_down);
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.meta_down,
        );
      },
    ),
    test_case(
      "undo keeps the visible rows within the same editor",
      `Quick,
      () => {
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.visible_rows,
            Some(rows(30, 70)),
          ),
        );
      },
    ),
    test_case(
      "undo into another editor resets the visible rows",
      `Quick,
      () => {
        /* The live range belongs to the current slide; a restored state
           showing a different slide has it re-measured */
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let key = (m: History.Model.t) =>
          Editors.Model.editor_key(m.current.editors);
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          string,
          "undo went back to the first slide",
          key(m0),
          key(m3),
        );
        check(
          bool,
          "undo reset the range",
          true,
          Option.is_none(m3.current.globals.visible_rows),
        );
      },
    ),
  ],
);
