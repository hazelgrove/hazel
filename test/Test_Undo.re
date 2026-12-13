open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (): History.Model.t => {
  let globals = Globals.Model.init();
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(fst, slides);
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

/* the current scratchpad's statics, and the model with every code slide's
   statics set to [statics] (as after the typing debounce analyzes) */
let statics_of = (model: History.Model.t): Haz3lcore.CachedStatics.t =>
  Page.Update.get_editor(model.current).statics;
let syntax_of = (model: History.Model.t): Haz3lcore.CachedSyntax.t =>
  Page.Update.get_editor(model.current).editor.syntax;
let with_statics =
    (statics: Haz3lcore.CachedStatics.t, model: History.Model.t)
    : History.Model.t => {
  let set = (_, code: ScratchMode.Scratchpad.code) => {
    ...code,
    editor: {
      ...code.editor,
      editor: {
        ...code.editor.editor,
        statics,
      },
    },
  };
  switch (model.current.editors) {
  | Scratch(sm) => {
      ...model,
      current: {
        ...model.current,
        editors: Scratch(ScratchMode.Model.map_code(set, sm)),
      },
    }
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("the undo model starts in Scratch mode")
  };
};

let undo_len = (model: History.Model.t) => List.length(model.undo_stack);
let redo_len = (model: History.Model.t) => List.length(model.redo_stack);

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
        check(bool, "insert changed the program", true, text_of(m1) != t0);
        check(int, "edit pushed one undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(string, "undo restores original text", t0, text_of(m2));
        /* compacted snapshots: text, not physical identity, is the contract */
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
      "undo and redo show the live statics and keep the live parse caches",
      `Quick,
      () => {
        let m0 = mk_model();
        /* a physically distinct statics, standing in for an analysis */
        let analyzed = {
          ...Haz3lcore.CachedStatics.empty,
          warning_ids: [Haz3lcore.Id.mk()],
        };
        let m1 = apply(m0, insert("1")) |> with_statics(analyzed);
        let m2 = apply(m1, undo);
        check(
          bool,
          "the undone program shows the live statics until analyzed",
          true,
          statics_of(m2) === analyzed,
        );
        check(
          bool,
          "the undone program parses with the live editor's cache",
          true,
          syntax_of(m2).t_cache === syntax_of(m1).t_cache,
        );
        check(
          bool,
          "the undone program measures with the live editor's cache",
          true,
          syntax_of(m2).m_cache === syntax_of(m1).m_cache,
        );
        switch (m2.redo_stack) {
        | [{model: snapshot, _}, ..._] =>
          check(
            bool,
            "the redo snapshot drops its statics (History.compact)",
            true,
            Page.Update.get_editor(snapshot).statics
            === Haz3lcore.CachedStatics.empty,
          )
        | [] => fail("undo left no redo entry")
        };
        let m3 = apply(m2, redo);
        check(
          bool,
          "the redone program shows the live statics until analyzed",
          true,
          statics_of(m3) === analyzed,
        );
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
  ],
);
