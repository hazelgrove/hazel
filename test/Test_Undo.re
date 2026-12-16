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
        check(
          bool,
          "insert changed the program",
          true,
          !String.equal(text_of(m1), t0),
        );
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
          phys_equal(statics_of(m2), analyzed),
        );
        check(
          bool,
          "the undone program parses with the live editor's cache",
          true,
          phys_equal(syntax_of(m2).t_cache, syntax_of(m1).t_cache),
        );
        check(
          bool,
          "the undone program measures with the live editor's cache",
          true,
          phys_equal(syntax_of(m2).m_cache, syntax_of(m1).m_cache),
        );
        switch (m2.redo_stack) {
        | [{model: snapshot, _}, ..._] =>
          check(
            bool,
            "the redo snapshot drops its statics (History.compact)",
            true,
            phys_equal(
              Page.Update.get_editor(snapshot).statics,
              Haz3lcore.CachedStatics.empty,
            ),
          )
        | [] => fail("undo left no redo entry")
        };
        let m3 = apply(m2, redo);
        check(
          bool,
          "the redone program shows the live statics until analyzed",
          true,
          phys_equal(statics_of(m3), analyzed),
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
      "carry over pairs slides that share a name in order",
      `Quick,
      () => {
        /* share links can add a slide whose name is taken
           (ScratchMode.integrate_share): the second slide of a name takes
           the second live slide's statics, not the first's */
        let sm =
          switch (mk_model().current.editors) {
          | Scratch(sm) => sm
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("the undo model starts in Scratch mode")
          };
        let errors = n => List.init(n, ~f=_ => Haz3lcore.Id.mk());
        let slide = n => {
          let sp =
            List.nth_exn(
              ScratchMode.Model.map_code(
                (_, code: ScratchMode.Scratchpad.code) =>
                  {
                    ...code,
                    editor: {
                      ...code.editor,
                      editor: {
                        ...code.editor.editor,
                        statics: {
                          ...Haz3lcore.CachedStatics.empty,
                          error_ids: errors(n),
                        },
                      },
                    },
                  },
                sm,
              ).
                scratchpads,
              sm.current,
            );
          {
            ...sp,
            name: "dup",
          };
        };
        let model = (slides): ScratchMode.Model.t => {
          current: 0,
          scratchpads: slides,
        };
        let carried =
          ScratchMode.Model.with_caches_of(
            ~from=model([slide(1), slide(2)]),
            model([slide(0), slide(0)]),
          );
        let error_count = (sp: ScratchMode.Scratchpad.t) =>
          switch (sp.kind) {
          | Code({editor, _}) => List.length(editor.editor.statics.error_ids)
          | Drv(_) => fail("a code slide")
          };
        check(
          list(int),
          "each slide of the name keeps its own live statics",
          [1, 2],
          List.map(~f=error_count, carried.scratchpads),
        );
      },
    ),
    test_case(
      "undo and redo force statics instead of waiting for the debounce",
      `Quick,
      () => {
        CodeWithStatics.StaticsDebounce.force_on_next := false;
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        check(
          bool,
          "typing edit does not force statics",
          false,
          CodeWithStatics.StaticsDebounce.force_on_next^,
        );
        let m2 = apply(m1, undo);
        let undo_mode =
          CodeWithStatics.StaticsDebounce.consume(
            ~is_edited=true, ~schedule_refresh=() =>
            fail("undo was debounced")
          );
        check(
          bool,
          "undo forces statics",
          true,
          StaticsMode.equal(undo_mode, Force),
        );
        let _m3 = apply(m2, redo);
        let redo_mode =
          CodeWithStatics.StaticsDebounce.consume(
            ~is_edited=true, ~schedule_refresh=() =>
            fail("redo was debounced")
          );
        check(
          bool,
          "redo forces statics",
          true,
          StaticsMode.equal(redo_mode, Force),
        );
      },
    ),
  ],
);
