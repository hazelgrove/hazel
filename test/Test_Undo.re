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

/* Pins */

let focus_action = (a: Haz3lcore.Action.sample_focus): Page.Update.t =>
  Globals(ActiveEditor(Project(SampleFocus(a))));
/* The stack is never checked against samples during update. */
let call_stack: Language.CallStack.t = [
  {
    id: Haz3lcore.Id.mk(),
    name: Some("f"),
    fn_def_id: None,
  },
];
let pin: Page.Update.t = focus_action(TogglePin(call_stack, None));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned_stack);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m =
    apply(mk_model(), insert("1"))
    |> History.Update.calculate(
         ~schedule_action=_ => (),
         ~is_edited=true,
         ~dynamics=false,
       );
  apply(m, Globals(ActiveEditor(Probe(ToggleManual))));
};
let probe_model = (model: History.Model.t): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  snd(List.hd_exn(z.refractors.manuals)).model;
};
/* The first manual probe's model after a probe-local action, as
 * ProjectorView computes it. */
let probe_updated =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  let (module P) = Haz3lcore.ProjectorInit.to_module(Probe);
  let syntax: Haz3lcore.Base.piece =
    Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    });
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      Haz3lcore.ProjectorCore.mk(~id, Probe, syntax, entry.model),
      ~sample_focus=z.refractors.sample_focus,
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Language.Dynamics.Map.empty,
      ~elaborated=None,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  P.update(entry.model, info, action);
};
/* A probe-local action on the first manual probe, as ProjectorView sends it. */
let probe_local =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): Page.Update.t =>
  Globals(
    ActiveEditor(Project(SetModel(0, Probe, probe_updated(model, a)))),
  );
/* Whether model_step keeps SetModel(0, kind, new_model) an undo step. */
let model_step_historic =
    (
      before: CodeEditable.Model.t,
      kind: Haz3lcore.ProjectorCore.Kind.t,
      new_model: string,
    )
    : bool =>
  CodeEditable.Update.model_step(
    Project(SetModel(0, kind, new_model)),
    before,
    Updated.return(before),
  ).
    historic;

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
      "background evaluation and statics refresh preserve typing groups",
      `Quick,
      () => {
        let force_before = CodeWithStatics.StaticsDebounce.force_on_next^;
        let edited =
          mk_model()
          |> apply(_, insert("1"))
          |> apply(
               _,
               Editors(
                 Scratch(
                   CellAction(
                     ResultAction(UpdateResult(ResultFail(Timeout))),
                   ),
                 ),
               ),
             )
          |> apply(_, insert("2"))
          |> apply(_, Editors(Scratch(RefreshStatics)))
          |> apply(_, insert("3"));
        CodeWithStatics.StaticsDebounce.force_on_next := force_before;
        check(
          row_list,
          "background updates keep one row",
          [("Typed \"123\"", 3)],
          rows(~undo=true, edited.undo_stack),
        );
      },
    ),
    test_case(
      "unlabeled historic actions keep the fallback label through undo",
      `Quick,
      () => {
        let edited = mk_model() |> apply(_, insert("1")) |> apply(_, pin);
        check(bool, "sample pin was applied", true, pinned(edited));
        check(
          row_list,
          "unlabeled pin is shown as Change",
          [("Change", 1), ("Typed \"1\"", 2)],
          rows(~undo=true, edited.undo_stack),
        );
        let undone = apply(edited, undo);
        check(
          row_list,
          "redo keeps the fallback label",
          [("Change", 1)],
          rows(~undo=false, undone.redo_stack),
        );
      },
    ),
    test_case(
      "history indicates truncation only when there are more than twenty rows",
      `Quick,
      () => {
        let twenty =
          List.fold(
            List.init(20, ~f=_ => paste("1")),
            ~init=mk_model(),
            ~f=apply,
          );
        let (visible, has_more) =
          History.View.history_rows(~undo=true, twenty.undo_stack);
        check(
          int,
          "exactly twenty rows are visible",
          20,
          List.length(visible),
        );
        check(bool, "all twenty rows fit", false, has_more);
        let twenty_one = apply(twenty, paste("2"));
        let (visible, has_more) =
          History.View.history_rows(~undo=true, twenty_one.undo_stack);
        check(
          row_list,
          "the newest twenty rows are visible",
          List.init(20, ~f=i => ("Paste", i + 1)),
          List.map(visible, ~f=(row: History.View.row) =>
            (row.label, row.steps)
          ),
        );
        check(bool, "the oldest row is hidden", true, has_more);
        let undone =
          List.fold(List.init(21, ~f=_ => undo), ~init=twenty_one, ~f=apply);
        let (visible, has_more) =
          History.View.history_rows(~undo=false, undone.redo_stack);
        check(
          int,
          "the same limit applies to redo",
          20,
          List.length(visible),
        );
        check(bool, "redo indicates another entry", true, has_more);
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
            let (label, _) = CodeEditable.Update.history_metadata(action);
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
      "undo after pasting over part of a word restores the word",
      `Quick,
      () => {
        let act = (a: Haz3lcore.Action.t): Page.Update.t =>
          Globals(ActiveEditor(a));
        let m0 = mk_model();
        let m1 = apply(m0, act(Select(All)));
        let m2 = apply(m1, act(Paste("let foobar = 1 in foobar")));
        let t2 = text_of(m2);
        check(string, "program pasted", "let foobar = 1 in foobar", t2);
        let n2 = undo_len(m2);
        /* caret after `foo`, then Shift+Right three times selects `bar` */
        let left = act(Move(Local(Left, ByChar)));
        let sel_right = act(Select(Resize(Local(Right, ByChar))));
        let m3 =
          List.fold(
            [left, left, left, sel_right, sel_right, sel_right],
            ~init=m2,
            ~f=apply,
          );
        let m4 = apply(m3, act(Paste("baz")));
        check(
          string,
          "only the selected characters are replaced",
          "let foobar = 1 in foobaz",
          text_of(m4),
        );
        check(int, "the paste is one undo entry", n2 + 1, undo_len(m4));
        let m5 = apply(m4, undo);
        check(string, "undo restores the word", t2, text_of(m5));
        let m6 = apply(m5, redo);
        check(
          string,
          "redo pastes again",
          "let foobar = 1 in foobaz",
          text_of(m6),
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
    test_case(
      "unpinning is an undo step, and undoing it re-pins without touching the code",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, pin);
        check(bool, "pinned", true, pinned(m2));
        check(int, "pinning pushed an entry", 2, undo_len(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        check(int, "unpinning pushed an entry", 3, undo_len(m3));
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the pin and the focus that came with it",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(string, "and leaves the code alone", t1, text_of(m4));
        let m5 = apply(m4, redo);
        check(bool, "redo unpins again", false, pinned(m5));
        check(string, "still leaving the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "re-pinning to a different call is an undo step; undo restores the first pin",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let other: Language.CallStack.t = [
          {
            id: Haz3lcore.Id.mk(),
            name: Some("g"),
            fn_def_id: None,
          },
        ];
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin(other, None)));
        check(int, "re-pin pushed an entry", 3, undo_len(m3));
        check(
          bool,
          "pin changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the first pin",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(
          string,
          "and leaves the code alone",
          text_of(m1),
          text_of(m4),
        );
      },
    ),
    test_case(
      "Capture while pinned is a real focus move but not an undo step",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, pin);
        let capture: Language.Sample.Capture.t = {
          probe_id: Haz3lcore.Id.mk(),
          time: 1.0,
          seq: 7,
          call_stack,
          step_start: 0,
          step_end: 1,
        };
        let m3 = apply(m2, focus_action(Capture(capture, None)));
        check(
          bool,
          "focus changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        check(bool, "still pinned", true, pinned(m3));
        check(int, "pushed nothing", undo_len(m2), undo_len(m3));
      },
    ),
    test_case(
      "pin via Probe(Pin) then Reset: undo twice unpins and leaves the code alone",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 =
          apply(
            m1,
            Globals(
              ActiveEditor(Probe(Pin(call_stack, Haz3lcore.Id.mk()))),
            ),
          );
        check(bool, "pinned", true, pinned(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        let m4 = apply(m3, undo);
        check(bool, "first undo re-pins", true, pinned(m4));
        let m5 = apply(m4, undo);
        check(bool, "second undo unpins", false, pinned(m5));
        check(string, "code untouched", text_of(m1), text_of(m5));
      },
    ),
    test_case(
      "undo after pinning unpins; focus moves are not undo steps",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, focus_action(SetIndex(0)));
        let m3 = apply(m2, focus_action(Reset));
        check(int, "focus moves pushed nothing", 1, undo_len(m3));
        let m4 = apply(m3, pin);
        let m5 = apply(m4, undo);
        check(bool, "undo unpins", false, pinned(m5));
        check(string, "and leaves the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "probe actions that only change global settings are not undo steps",
      `Quick,
      () => {
        let m1 = with_probe();
        let n = undo_len(m1);
        let m2 = apply(m1, probe_local(m1, ChangeLength(0, 40)));
        let m3 = apply(m2, probe_local(m2, ToggleWindowMode));
        let m4 = apply(m3, probe_local(m3, ResetSettings));
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        /* the Shift+Esc handler's two dispatches */
        let m3 = apply(m2, probe_local(m2, ResetSettings));
        let m4 = apply(m3, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m4));
        check(int, "one step", undo_len(m2) + 1, undo_len(m4));
        check(bool, "one undo re-pins", true, pinned(apply(m4, undo)));
      },
    ),
    test_case(
      "opening or closing a probe dropdown is not an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleDropdown("d")));
        check(
          bool,
          "the model changed (repaint counter)",
          false,
          String.equal(probe_model(m1), probe_model(m2)),
        );
        let m3 = apply(m2, probe_local(m2, SetDropdown(None)));
        check(int, "pushed nothing", undo_len(m1), undo_len(m3));
        Haz3lcore.ProbeProj.Settings.reset_mode();
      },
    ),
    test_case(
      "a probe action that changes the probe is an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleAutoRich));
        check(int, "pushed an entry", undo_len(m1) + 1, undo_len(m2));
        check(
          string,
          "undo restores the probe",
          probe_model(m1),
          probe_model(apply(m2, undo)),
        );
      },
    ),
    test_case(
      "SetModel on an ephemeral probe is an undo step only if it changes the probe",
      `Quick,
      () => {
        let m1 = with_probe();
        let changed = probe_updated(m1, ToggleAutoRich);
        let before = Page.Update.get_editor(m1.current);
        let z = before.editor.state.zipper;
        /* turn the manual probe into an ephemeral (auto-probe) one */
        let (id, entry) = List.hd_exn(z.refractors.manuals);
        let zipper = {
          ...z,
          refractors: {
            ...z.refractors,
            manuals: [],
            multis: {
              ...z.refractors.multis,
              ephemerals: Haz3lcore.Id.Map.singleton(id, entry),
            },
          },
        };
        let before = {
          ...before,
          editor: {
            ...before.editor,
            state: {
              ...before.editor.state,
              zipper,
            },
          },
        };
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Probe, entry.model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Probe, changed),
        );
      },
    ),
    test_case(
      "SetModel on a syntax projector is an undo step only if it changes the model",
      `Quick,
      () => {
        /* recalculate so the syntax cache sees the new projector */
        let m1 =
          apply(
            apply(mk_model(), insert("1")),
            Globals(ActiveEditor(Project(SetIndicated(Specific(Fold))))),
          )
          |> History.Update.calculate(
               ~schedule_action=_ => (),
               ~is_edited=true,
               ~dynamics=false,
             );
        let before = Page.Update.get_editor(m1.current);
        let id = List.hd_exn(before.editor.syntax.projector_list);
        let model =
          Haz3lcore.Id.Map.find_exn(before.editor.syntax.projectors, id).
            model;
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Fold, model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Fold, model ++ " "),
        );
      },
    ),
  ],
);
