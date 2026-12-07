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

/* Evaluation results are what the newest few undo entries keep (see
   History.entries_with_results). A model has none until the page
   evaluates, so mark the current Scratch cell with a pending eval id
   (EvalResult.Model.init has none) and look for the mark in entries. */
let marker_id = Haz3lcore.Id.mk();
let map_cell =
    (f: CellEditor.Model.t => CellEditor.Model.t, m: Page.Model.t)
    : Page.Model.t =>
  switch (m.editors) {
  | Scratch(sm) => {
      ...m,
      editors:
        Scratch({
          ...sm,
          scratchpads:
            List.mapi(sm.scratchpads, ~f=(i, sp: ScratchMode.Scratchpad.t) =>
              switch (sp.kind) {
              | Code(code) when i == sm.current => {
                  ...sp,
                  kind:
                    Code({
                      ...code,
                      editor: f(code.editor),
                    }),
                }
              | Code(_)
              | Drv(_) => sp
              }
            ),
        }),
    }
  | Documentation(_)
  | Config(_)
  | Tutorial(_)
  | Exercises(_) => m
  };
let mark_results = (model: History.Model.t): History.Model.t => {
  ...model,
  current:
    map_cell(
      c =>
        {
          ...c,
          result: {
            ...c.result,
            pending_eval_ids: [marker_id],
          },
        },
      model.current,
    ),
};
let has_results = (e: Updated.t(Page.Model.t)): bool => {
  let found = ref(false);
  let _ =
    map_cell(
      c => {
        found := !List.is_empty(c.result.pending_eval_ids);
        c;
      },
      e.model,
    );
  found^;
};
let with_results = (stack: list(Updated.t(Page.Model.t))): int =>
  List.count(stack, ~f=has_results);
let edits = (m: History.Model.t, n: int): History.Model.t =>
  List.fold(List.init(n, ~f=Fn.id), ~init=m, ~f=(m, _) =>
    apply(m, insert("1"))
  );
let repeat = (m: History.Model.t, action: Page.Update.t, n: int) =>
  List.fold(List.init(n, ~f=Fn.id), ~init=m, ~f=(m, _) => apply(m, action));

let tests = (
  "Undo",
  [
    test_case(
      "undo entries don't keep syntax; it is rebuilt on restore",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let entry = List.hd_exn(m1.undo_stack).model;
        check(
          bool,
          "stored syntax is the shared stale placeholder",
          true,
          phys_equal(
            Page.Update.get_editor(entry).editor.syntax,
            Lazy.force(History.stale_syntax),
          ),
        );
        check(
          bool,
          "which calculate rebuilds",
          true,
          Page.Update.get_editor(entry).editor.syntax.old,
        );
      },
    ),
    test_case(
      "only the newest entries keep evaluation results",
      `Quick,
      () => {
        let m = edits(mark_results(mk_model()), 20);
        check(
          int,
          "entries past the newest few dropped their results",
          History.entries_with_results,
          with_results(m.undo_stack),
        );
      },
    ),
    test_case(
      "undo and redo keep the results bound on both stacks",
      `Quick,
      () => {
        let m = edits(mark_results(mk_model()), 30);
        let m = repeat(m, undo, 25);
        let m = repeat(m, redo, 25);
        check(
          bool,
          "undo stack keeps results on at most the newest few entries",
          true,
          with_results(m.undo_stack) <= History.entries_with_results,
        );
        let m = repeat(m, undo, 25);
        check(
          bool,
          "redo stack keeps results on at most the newest few entries",
          true,
          with_results(m.redo_stack) <= History.entries_with_results,
        );
        let m = apply(m, insert("1"));
        check(int, "an edit clears the redo stack", 0, redo_len(m));
        check(
          bool,
          "and the undo stack is still bounded",
          true,
          with_results(m.undo_stack) <= History.entries_with_results,
        );
      },
    ),
    test_case(
      "slimming Tutorial entries replaces every editor's syntax",
      `Quick,
      () => {
        let m = mk_model();
        let globals = m.current.globals;
        let spec = List.hd_exn(TutorialSettings.lessons);
        let editors: Editors.Model.t =
          Tutorial({
            current: 0,
            exercises: [
              TutorialMode.Model.of_spec(
                ~settings=globals.settings.core,
                ~instructor_mode=false,
                spec,
              ),
            ],
          });
        let page: Page.Model.t = {
          ...m.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        };
        let stale = Lazy.force(History.stale_syntax);
        switch (History.slim(page).editors) {
        | Tutorial({exercises: [ex], _}) =>
          check(
            bool,
            "part editors hold the placeholder",
            true,
            phys_equal(ex.editors.your_impl.syntax, stale),
          );
          check(
            bool,
            "stitched cells hold the placeholder",
            true,
            phys_equal(ex.cells.user_impl.editor.editor.syntax, stale)
            && phys_equal(ex.cells.hidden_tests.editor.editor.syntax, stale),
          );
          check(
            bool,
            "stitched cells have no statics",
            true,
            phys_equal(
              ex.cells.user_impl.editor.statics,
              Haz3lcore.CachedStatics.empty,
            ),
          );
        | _ => fail("expected one Tutorial exercise")
        };
      },
    ),
    test_case(
      "slimming Config entries replaces the syntax and honors drop_results",
      `Quick,
      () => {
        let m = mark_results(mk_model());
        let cell = ref(None);
        let _ =
          map_cell(
            c => {
              cell := Some(c);
              c;
            },
            m.current,
          );
        let cell = Option.value_exn(cell^);
        let editors: Editors.Model.t =
          Config({
            current: 0,
            configs: [(ColorScheme, cell)],
          });
        let page: Page.Model.t = {
          ...m.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        };
        let config_cell = (p: Page.Model.t) =>
          switch (p.editors) {
          | Config({configs: [(_, c)], _}) => c
          | _ => failwith("expected one Config slide")
          };
        let kept = config_cell(History.slim(page));
        check(
          bool,
          "syntax is the placeholder",
          true,
          phys_equal(
            kept.editor.editor.syntax,
            Lazy.force(History.stale_syntax),
          ),
        );
        check(
          bool,
          "results are kept by default",
          true,
          !List.is_empty(kept.result.pending_eval_ids),
        );
        check(
          bool,
          "results are dropped on request",
          true,
          List.is_empty(
            config_cell(History.slim(~drop_results=true, page)).result.
              pending_eval_ids,
          ),
        );
      },
    ),
    test_case(
      "slimming leaves Exercises entries whole",
      `Quick,
      () => {
        let m = mk_model();
        let editors: Editors.Model.t =
          Exercises({
            current: 0,
            exercises: [],
          });
        let page: Page.Model.t = {
          ...m.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        };
        check(
          bool,
          "editors are physically unchanged",
          true,
          phys_equal(History.slim(page).editors, editors),
        );
        check(
          bool,
          "also when dropping results",
          true,
          phys_equal(
            History.slim(~drop_results=true, page).editors,
            editors,
          ),
        );
      },
    ),
    test_case(
      "the undo stack is capped, whatever the old setting says",
      `Quick,
      () => {
        let m0 = mk_model();
        /* the retired developer toggle defaulted to off (uncapped) */
        check(
          bool,
          "stored setting is off",
          false,
          m0.current.globals.settings.cap_undo_stack,
        );
        let m =
          List.fold(
            List.init(History.capped_undo_stack_size + 5, ~f=Fn.id),
            ~init=m0,
            ~f=(m, _) =>
            apply(m, insert("1"))
          );
        check(
          int,
          "stack stops at the cap",
          History.capped_undo_stack_size,
          undo_len(m),
        );
      },
    ),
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
        /* entries drop derived state (see History.slim), so compare the
           editor state that undo is responsible for */
        check(
          bool,
          "undo restores the exact pre-edit editor state",
          true,
          phys_equal(
            Page.Update.get_editor(m2.current).editor.state,
            Page.Update.get_editor(m0.current).editor.state,
          ),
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
          "redo restores the exact post-edit editor state",
          true,
          phys_equal(
            Page.Update.get_editor(m3.current).editor.state,
            Page.Update.get_editor(m1.current).editor.state,
          ),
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
      "a new edit clears the redo stack",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        check(int, "undo left a redo entry", 1, redo_len(m2));
        let m3 = apply(m2, insert("2"));
        check(int, "new edit cleared the redo stack", 0, redo_len(m3));
        check(int, "new edit pushed an undo entry", 1, undo_len(m3));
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
