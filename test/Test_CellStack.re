open Web;
open Haz3lcore;
open Alcotest;
module U = Test_Undo;

let with_slide = (~root=Sort.Exp, ~typed=false, src, run) =>
  Test_SaveLeft.with_clean_store(
    () =>
      U.with_stub_worker((~step, ~reply as _) => {
        let editor =
          (
            typed
              ? CorpusUtil.typed_zipper(~root, src)
              : CorpusUtil.seg_of(~root, src) |> Zipper.unzip
          )
          |> Editor.Model.mk(~root)
          |> CellEditor.Model.mk;
        let slide =
          ScratchMode.Scratchpad.mk_code(~name="Cells", ~editor, ());
        let m = U.mk_model();
        let editors =
          Editors.Model.Scratch({
            current: 0,
            scratchpads: [slide],
          });
        let m = {
          ...m,
          current: {
            ...m.current,
            editors,
            selection: Editors.Selection.default_selection(editors),
          },
        };
        run(
          step,
          m,
          Outline.build(
            ~root,
            Outline.create(),
            editor.editor.editor.syntax.segment,
          ),
        );
      }),
    (),
  );

let editor = m => U.scratchpad_of(m).editor.editor;
let zipper = m => editor(m).editor.state.zipper;
let site = m => {
  let e = editor(m).editor;
  (
    U.text_of(m),
    Zipper.Caret.point(e.syntax.measured, e.state.zipper),
    e.state.col_target,
  );
};

let stack = m => U.scratchpad_of(m).stack;
let act = a => Page.Update.Editors(Scratch(Stack(a)));
let ids = m => List.map(stack(m).panes, ~f=fst);
let assert_ids = (label, expected, actual) =>
  check(
    list(string),
    label,
    List.map(expected, ~f=Id.to_string),
    List.map(actual, ~f=Id.to_string),
  );

/* What a key does in the current editor, as its key listener dispatches it. */
let dispatch = (~handoff=true, local, name) => {
  let key: Util.Key.t = {
    key: D(name),
    code: name,
    sys: PC,
    shift: Up,
    meta: Up,
    ctrl: Up,
    alt: Up,
  };
  CodeEditable.View.dispatch_key(~takes=_ => true, ~handoff, local, key);
};
let press = (step, m, name) => {
  let id = List.hd_exn(stack(m).ids);
  let local = List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal);
  switch (dispatch(~handoff=false, local, name)) {
  | Escape(d) => step(m, act(Leave(id, d)))
  | Action(a) => step(m, act(In(id, a)))
  | Copy
  | Cut
  | Paste
  | Ignore => fail(name ++ " does not move")
  };
};
let point = (row, col): CodeEditable.Update.t =>
  Perform(
    Move(
      Point(
        {
          row,
          col,
        },
        None,
      ),
    ),
  );

let arrows = () =>
  with_slide("let x = 1 in\nlet y = x + 1 in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = step(step(m, act(Open(y))), act(Open(x)));
    let at_end = step(both, act(In(x, point(0, 12))));
    let next = press(step, at_end, "ArrowRight");
    check(bool, "right goes on", true, CellStack.active(stack(next), y));
    let back = press(step, next, "ArrowLeft");
    check(bool, "left goes back", true, CellStack.active(stack(back), x));
    /* Neither the invisible end hole nor the true left edge is a token. */
    List.iter(
      [Action.ByToken, BySmart],
      ~f=by => {
        let left =
          step(next, act(In(y, Perform(Move(Local(Left, by))))));
        check(
          bool,
          "word left goes back",
          true,
          CellStack.active(stack(left), x),
        );
        let right =
          step(at_end, act(In(x, Perform(Move(Local(Right, by))))));
        check(
          bool,
          "word right goes on",
          true,
          CellStack.active(stack(right), y),
        );
      },
    );
    let down = press(step, at_end, "ArrowDown");
    check(bool, "down goes on", true, CellStack.active(stack(down), y));
    /* No editor follows the last one: the caret stays at its end. */
    let last = step(both, act(In(y, point(0, 16))));
    let stay = press(step, last, "ArrowRight");
    check(bool, "right stays", true, CellStack.active(stack(stay), y));
  });

let column = () =>
  with_slide(
    "let f = fun x ->\n  x + 100000\n  + 2 in\nlet y = f(1) + 22222 in\ny",
    (step, m, rows) => {
    let f = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = step(step(m, act(Open(y))), act(Open(f)));
    let check_point = (label, expected, m, id) => {
      let local = List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal);
      let { row, col }: Util.Point.t =
        Zipper.Caret.point(
          local.editor.syntax.measured,
          local.editor.state.zipper,
        );
      check(pair(int, int), label, expected, (row, col));
    };
    let m = step(both, act(In(f, point(0, 3))));
    let m = press(step, m, "ArrowDown");
    let m = step(m, act(In(f, Perform(Insert("1")))));
    check_point("typed", (1, 4), m, f);
    let m = press(step, m, "ArrowDown");
    check_point("down from where the typing ended", (2, 4), m, f);
    /* Through a short line, and directly to the next editor. */
    let m = step(both, act(In(f, point(1, 12))));
    let m = press(step, m, "ArrowDown");
    check_point("the short line's end", (2, 8), m, f);
    let m = press(step, m, "ArrowDown");
    check_point("the column again in the next editor", (0, 12), m, y);
  });

/* After dismissing a suggestion the rest of the line must move back
   by the same number of columns in the whole editor and in the pane. */
let dismiss = () =>
  with_slide(
    ~typed=true,
    "let x = 1 in\nlet y = 2 in 0",
    (step, m, rows) => {
      let x = List.hd_exn(rows).id;
      let at = step(step(m, act(Open(x))), act(In(x, point(0, 12))));
      let offered = press(step, press(step, at, "Delete"), "Backspace");
      check(
        string,
        "suggested",
        "n",
        Printer.of_segment(zipper(offered).selection.content),
      );
      let after = press(step, offered, "ArrowRight");
      let (_, p, _) = site(after);
      check(
        string,
        "no suggestion",
        "let x = 1 ilet y = 2 in 0",
        U.text_of(after),
      );
      check(int, "one step past i", 12, p.col);
    },
  );

/* Moving to another pane or zooming leaves the suggestion out of
   the program, just like moving in the whole editor. */
let leave_offer = jump =>
  with_slide(
    ~typed=true,
    "module A = {} in\nlet y = 2 in 0",
    (step, m, rows) => {
      let md = List.hd_exn(rows);
      let y = List.nth_exn(rows, 1).id;
      let both = step(step(m, act(Open(md.id))), act(Open(y)));
      let at = step(both, act(In(y, point(0, 12))));
      let offered = press(step, at, "Backspace");
      check(
        string,
        "suggested",
        "n",
        Printer.of_segment(zipper(offered).selection.content),
      );
      let after =
        step(
          offered,
          act(
            jump
              ? Zoom(Option.value_exn(md.body)) : In(md.id, point(0, 2)),
          ),
        );
      check(
        string,
        "changing views never accepts a suggestion",
        "module A = {} in\nlet y = 2 i 0",
        U.text_of(after),
      );
      check(
        bool,
        "current syntax",
        true,
        Segment.same_pieces(
          Zipper.unselect_and_zip(zipper(after)),
          editor(after).editor.syntax.segment,
        ),
      );
    },
  );

/* The arrows cross indentation in one step. The Delete and Backspace
   keys still remove just one space, at opposite ends of the same gap. */
let space_at_cut = () => {
  let run = (tail, col, keys) =>
    with_slide(
      ~typed=true,
      "let x = 1 in" ++ tail,
      (step, m, rows) => {
        let x = List.hd_exn(rows).id;
        let first =
          step(step(m, act(Open(x))), act(In(x, point(0, 12))));
        let expect = (m, key, text, col) => {
          let next = press(step, m, key);
          let (actual, p, _) = site(next);
          check(string, key, "let x = 1 in" ++ text, actual);
          check(int, key, 0, p.row);
          check(int, key, col, p.col);
          next;
        };
        let added = press(step, first, " ");
        let home = expect(added, "Home", " " ++ tail, col);
        check(
          bool,
          "active result",
          true,
          CellStack.active(stack(home), List.last_exn(rows).id),
        );
        keys(expect, home);
      },
    );
  run(
    " 0",
    14,
    (expect, right) => {
      let left = expect(right, "ArrowLeft", "  0", 12);
      ignore(expect(left, "ArrowRight", "  0", 14));
      ignore(expect(left, "Delete", " 0", 12));
      ignore(expect(right, "Backspace", " 0", 13));
    },
  );
  run("\n0", 13, (expect, home) => ignore(expect(home, "End", " \n0", 13)));
};

/* Insert after in. The new cell begins halfway along the line.
   Up and Down keep the column shown in the editor. */
let shared_line = () =>
  with_slide("let x = 1 in\n12345", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let first = step(step(m, act(Open(x))), act(In(x, point(0, 12))));
    let plus = press(step, first, "+");
    let (before, p, _) = site(plus);
    check(string, "plus at the cut", "let x = 1 in?+\n12345", before);
    check(int, "program column", 14, p.col);
    let down = press(step, plus, "ArrowDown");
    let (_, p, goal) = site(down);
    check(
      pair(int, int),
      "column in the new editor",
      (1, 2),
      (p.row, p.col),
    );
    check(option(int), "vertical target", Some(2), goal);
    let (_, p, _) = site(press(step, down, "ArrowUp"));
    check(pair(int, int), "first line", (0, 14), (p.row, p.col));
  });

let menu = () =>
  with_slide("let x = 1 in\nx", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let is_open = m =>
      List.Assoc.find_exn(stack(m).panes, x, ~equal=Id.equal)
      |> CodeEditable.Model.context_menu_is_open;
    let m = step(step(m, act(Open(x))), act(In(x, point(0, 9))));
    let m = step(m, act(In(x, ContextMenu(Open))));
    check(bool, "open", true, is_open(m));
    let chosen = step(m, act(In(x, Perform(Probe(ToggleManual)))));
    check(bool, "closed by a choice", false, is_open(chosen));
    let typed = step(m, act(In(x, Perform(Insert("2")))));
    check(bool, "closed by typing", false, is_open(typed));
  });

let check_probe_menu = (local_menu: CodeEditable.Model.t) => {
  check(
    bool,
    "menu open",
    true,
    CodeEditable.Model.context_menu_is_open(local_menu),
  );
  let items =
    ContextMenu.get_all_items(
      ~takes=CellEditor.Update.takes(Editable),
      ~info_map=PageStatics.of_cache(local_menu.statics),
      local_menu.editor.state.zipper,
    );
  let has_probe =
    List.exists(items, ~f=(item: Util.Menu.item(ContextMenu.command)) =>
      switch (item) {
      | Action({ action: Perform(Probe(ToggleManual)), enabled: true, _ }) =>
        true
      | Action(_)
      | Submenu(_)
      | Divider => false
      }
    );
  check(bool, "context menu offers ToggleProbe", true, has_probe);
};

let deferred_queries = () =>
  with_slide("let x = 1 + 2 in\nx", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let m = step(step(m, act(Open(x))), act(In(x, point(0, 9))));
    let settings = m.current.globals.settings;
    let whole = U.scratchpad_of(m).editor;
    let s = stack(m);
    let defer = (s, whole, action) => {
      let updated = CellStack.update(~settings, action, s, whole);
      let (s, whole) = updated.model;
      let whole =
        CellEditor.Update.calculate(
          ~settings=settings.core,
          ~autoprobe_mode=settings.autoprobe_mode,
          ~tail_probe=settings.tail_probe,
          ~is_edited=updated.is_edit,
          ~statics_mode=Defer,
          ~queue_worker=None,
          ~stitch=Fn.id,
          whole,
        );
      (CellStack.refresh(s, whole), whole);
    };
    let (s, whole) = defer(s, whole, In(x, Perform(Insert("0"))));
    let pane_of = s =>
      List.Assoc.find_exn(s.CellStack.panes, x, ~equal=Id.equal);
    check(
      bool,
      "statics deferred on whole",
      true,
      CachedStatics.outdated(whole.editor.statics),
    );
    check(
      bool,
      "statics deferred on pane",
      true,
      PageStatics.pending(PageStatics.of_cache(pane_of(s).statics)),
    );
    check(
      bool,
      "waiting for the offer",
      true,
      whole.editor.editor.awaiting_offer,
    );
    /* 0. Ordinary navigation and closing a menu leave statics deferred. */
    let (_, whole_move) =
      CellStack.update(
        ~settings,
        In(x, Perform(Move(Local(Left, ByChar)))),
        s,
        whole,
      ).
        model;
    check(
      bool,
      "move leaves statics deferred",
      true,
      CachedStatics.outdated(whole_move.editor.statics),
    );
    check(
      bool,
      "old offer cancelled",
      false,
      whole_move.editor.editor.awaiting_offer,
    );
    /* 1. Context menu catches up statics so statics-driven items appear. */
    let (s_menu, whole_menu) =
      CellStack.update(~settings, In(x, ContextMenu(Open)), s, whole).model;
    let local_menu = pane_of(s_menu);
    check(
      bool,
      "whole caught up for menu",
      false,
      CachedStatics.outdated(whole_menu.editor.statics),
    );
    check(
      bool,
      "pane caught up for menu",
      false,
      PageStatics.pending(PageStatics.of_cache(local_menu.statics)),
    );
    check_probe_menu(local_menu);
    /* 2. Expanding selection catches up statics to escalate to parent term. */
    let (s1, whole1) =
      CellStack.update(
        ~settings,
        In(x, Perform(Select(Term(Current)))),
        s,
        whole,
      ).
        model;
    let (s2, whole2) =
      CellStack.update(
        ~settings,
        In(x, Perform(Select(Term(Current)))),
        s1,
        whole1,
      ).
        model;
    check(
      bool,
      "whole caught up for expand selection",
      false,
      CachedStatics.outdated(whole2.editor.statics),
    );
    check(
      string,
      "expanded to 10 + 2",
      "10 + 2",
      Printer.of_segment(pane_of(s2).editor.state.zipper.selection.content),
    );
    /* 3. Triple-click smart selection catches up statics to escalate. */
    let (s3, whole3) =
      CellStack.update(
        ~settings,
        In(x, Perform(Select(Smart(2, Left)))),
        s,
        whole,
      ).
        model;
    let (s4, _) =
      CellStack.update(
        ~settings,
        In(x, Perform(Select(Smart(3, Left)))),
        s3,
        whole3,
      ).
        model;
    check(
      string,
      "triple-click escalated to 10 + 2",
      "10 + 2",
      Printer.of_segment(pane_of(s4).editor.state.zipper.selection.content),
    );
  });

let swallowed = () =>
  with_slide("let x = 1 in\nlet y = x + 1 in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = step(step(m, act(Open(y))), act(Open(x)));
    let at_end = step(both, act(In(x, point(0, 12))));
    let edit = (m, a) => step(m, act(In(x, Perform(a))));
    let cut = edit(at_end, Destruct(Local(Left, ByChar)));
    assert_ids("y is in x without its in", [x], ids(cut));
    assert_ids(
      "all three were visible in the unfinished cell",
      [x, y, List.last_exn(rows).id],
      ids(edit(cut, Insert("n"))),
    );
    let closed = step(cut, act(Close(x)));
    assert_ids("the last one shown closes", [], ids(closed));
  });

let undo_view = () =>
  with_slide("let x = 1 in\nlet y = x + 1 in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let m = step(step(m, act(Open(x))), act(In(x, point(0, 9))));
    let edited = step(m, act(In(x, Perform(Insert("2")))));
    let opened = step(edited, act(Open(y)));
    let undone = step(opened, Globals(Undo));
    check(string, "the edit", U.text_of(m), U.text_of(undone));
    assert_ids("undo closes nothing", [x, y], ids(undone));
    assert_ids("nor redo", [x, y], ids(step(undone, Globals(Redo))));
    let joined = step(edited, act(Join));
    assert_ids("undo opens nothing", [], ids(step(joined, Globals(Undo))));
  });

let logged = () =>
  with_slide("let x = 1 in\nlet y = x in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = step(step(m, act(Open(y))), act(Open(x)));
    let is_logged = (m, a) =>
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action=_ => (),
        act(a),
        m,
      ).
        logged;
    check(bool, "open", true, is_logged(m, Open(x)));
    check(bool, "leave", true, is_logged(both, Leave(x, Right)));
    check(bool, "close", true, is_logged(both, Close(x)));
    check(bool, "whole program", true, is_logged(both, Join));
  });

let import = () =>
  with_slide("let x = 1 in\nlet y = x in\ny", (step, m, rows) => {
    let settings = m.current.globals.settings.core;
    let save = (m: History.Model.t) =>
      Editors.Store.save(~autosave=false, m.current.editors);
    let export = () =>
      ScratchMode.Persist.export_all(
        "scratch",
        ~default_names=["Cells"],
        ~default_current=0,
      );
    save(m);
    let file = export();
    save(step(m, act(Open(List.hd_exn(rows).id))));
    ScratchMode.Persist.import_all("scratch", file);
    switch (
      ScratchMode.Persist.load_scratchpad(~settings, "scratch", "Cells").kind
    ) {
    | Code({ stack, _ }) => assert_ids("the whole program", [], stack.ids)
    | Drv(_) => fail("expected a program")
    };
  });

let page = () =>
  with_slide("let x = 1 in\nlet y = x + 1 in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = step(step(m, act(Open(y))), act(Open(x)));
    assert_ids("program order", [x, y], ids(both));
    let edit = (m, a) => step(m, act(In(x, Perform(a))));
    let before =
      edit(
        both,
        Move(
          Point(
            {
              row: 0,
              col: 9,
            },
            None,
          ),
        ),
      );
    let after = edit(before, Insert("2"));
    check(
      string,
      "whole edit",
      "let x = 12 in\nlet y = x + 1 in\ny",
      U.text_of(after),
    );
    let saved =
      stack({
        ...after,
        current: List.hd_exn(after.undo_stack).model.state,
      });
    assert_ids("remember the open ids", stack(before).ids, saved.ids);
    check(bool, "release derived editors", true, List.is_empty(saved.panes));
    let undone = step(after, Globals(Undo));
    assert_ids("undo", [x, y], ids(undone));
    check(string, "undo edit", U.text_of(before), U.text_of(undone));
    let redone = step(undone, Globals(Redo));
    assert_ids("redo", [x, y], ids(redone));
    check(string, "redo edit", U.text_of(after), U.text_of(redone));
    let moved = step(redone, act(Leave(x, Right)));
    check(bool, "arrow", true, CellStack.active(stack(moved), y));
    Editors.Store.save(~autosave=false, moved.current.editors);
    let saved =
      ScratchMode.Persist.load_scratchpad(
        ~settings=moved.current.globals.settings.core,
        "scratch",
        "Cells",
      );
    switch (saved.kind) {
    | Code(code) => assert_ids("reload", stack(moved).ids, code.stack.ids)
    | Drv(_) => fail("expected a program")
    };
  });

let jump = () =>
  with_slide("let x = true in\nlet y = x + 1 in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let opened = step(m, act(Open(y)));
    let editor = List.hd_exn(stack(opened).panes) |> snd;
    check(
      bool,
      "the error in y depends on x",
      false,
      List.is_empty(editor.statics.error_ids),
    );
    let at_use =
      step(
        opened,
        act(
          In(
            y,
            Perform(
              Move(
                Point(
                  {
                    row: 0,
                    col: 9,
                  },
                  None,
                ),
              ),
            ),
          ),
        ),
      );
    let jumped =
      step(
        at_use,
        act(In(y, Perform(Move(Goal(BindingSiteOfIndicatedVar))))),
      );
    assert_ids("F12 opens binding", [x, y], ids(jumped));
    check(
      bool,
      "binding selected",
      true,
      CellStack.active(stack(jumped), x),
    );
  });

let step_into = () =>
  with_slide("let f = fun x -> x + 1 in\nf(3)", (step, m, rows) => {
    let f = List.hd_exn(rows).id;
    let tail = List.last_exn(rows).id;
    let opened = step(m, act(Open(tail)));
    let term = U.scratchpad_of(opened).editor.editor.statics.term;
    let call =
      switch (term.term) {
      | Let(_, _, call) => Language.Exp.rep_id(call)
      /* This example has exactly one definition followed by the call. */
      | _ => fail("expected a let")
      };
    let frame: Language.CallStack.frame = {
      id: call,
      name: Some("f"),
      fn_def_id: None,
    };
    let inside =
      step(opened, act(In(tail, Perform(Probe(StepInto([], frame))))));
    assert_ids(
      "open the function and keep the call",
      [f, tail],
      ids(inside),
    );
    check(
      bool,
      "focus its parameters",
      true,
      CellStack.active(stack(inside), f),
    );
  });

/* Delete n from either side of the cut. A suggestion can still
   display n there, so read the text that is actually written. */
let repair_head = (step, both, rows: Outline.t, left, tail, key, offset) => {
  let first = List.hd_exn(rows).id;
  let second = List.nth_exn(rows, 1).id;
  let start =
    step(both, act(In(first, point(0, String.length(left) - offset))));
  let erased = press(step, start, key);
  let written =
    Printer.of_zipper(~holes="", ~concave_holes="", zipper(erased));
  if (!String.equal(String.drop_suffix(left, 1) ++ tail, written)) {
    QCheck.Test.fail_reportf("%s left [%s] at %s", key, written, left);
  };
  let restored = press(step, erased, "n");
  if (!String.equal(left ++ tail, U.text_of(restored))
      || Selection.is_buffer(zipper(restored).selection)
      || !
           List.equal(
             Id.equal,
             List.map(rows, ~f=row => row.id),
             ids(restored),
           )) {
    QCheck.Test.fail_reportf(
      "retyping n after %s lost text or a visible editor in %s",
      key,
      left,
    );
  };
  let next = press(step, restored, "ArrowRight");
  let back = press(step, next, "ArrowLeft");
  if (!CellStack.active(stack(next), second)
      || !CellStack.active(stack(back), first)
      || !Poly.equal(site(back), site(restored))) {
    QCheck.Test.fail_reportf("wrong handoff after %s in %s", key, left);
  };
};

/* Replacing the end of an in restores the open editors and both
   directions of the handoff, including the visible continuation. */
let reversal =
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    "repairing an in restores the open editors and their arrow handoff",
    QCheck.(triple(int_bound(9), int_bound(9), int_bound(4))),
    ((a, b, form)) => {
      let x = Int.to_string(a);
      let left =
        switch (form) {
        | 0 => "module M = {let x = " ++ x ++ "} in"
        | 1 => "let f(x) = x + " ++ x ++ " in"
        | 2 => "type T = + A + B in"
        | 3 => "let (x,z) = (" ++ x ++ ",0) in"
        | _ => "let x = " ++ x ++ " in"
        };
      let tail = "\nlet y = " ++ Int.to_string(b) ++ " in\ny";
      with_slide(
        left ++ tail,
        (step, m, rows) => {
          let both =
            step(
              step(m, act(Open(List.nth_exn(rows, 1).id))),
              act(Open(List.hd_exn(rows).id)),
            );
          repair_head(step, both, rows, left, tail, "Backspace", 0);
          repair_head(step, both, rows, left, tail, "Delete", 1);
        },
      );
      true;
    },
  );
/* On a split line, spaces at the start of the second pane count as
   indentation. Left and Right cross it in one step. Home and End
   straddle the content, or meet at the end of a blank line. */
let shared_indent = (m, key) => {
  open Util.OptUtil.Syntax;
  let* id = List.hd(stack(m).ids);
  let local =
    List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal).editor;
  let z = local.state.zipper;
  let from = Zipper.Caret.point(local.syntax.measured, z);
  let (_, start, _) = site(m);
  let offset = start.col - from.col;
  let* { content_start, content_end, max_col } =
    Measured.row_shape(0, local.syntax.measured);
  /* The whole editor can also cross the preceding newline on Left.
     The first line of a pane stops at its own beginning. */
  let leading = offset > 0 || key == 0 && start.row > 0;
  if (!leading
      || from.row != 0
      || content_start == 0
      || !Selection.is_empty(z.selection)) {
    None;
  } else {
    let+ col =
      switch (key) {
      | 0 when from.col > 0 && from.col <= content_start => Some(0)
      | 1 when from.col < content_start => Some(content_start)
      | 4 => Some(content_start)
      | 5 when content_end == 0 => Some(max_col)
      | _ => None
      };
    (Util.Point.mk(~row=start.row, ~col=offset + col), None);
  };
};

/* Within a pane the vertical target is a displayed column. When
   either line begins part way through a program line, place that
   target in the program to get its absolute position. */
let shared_column = (m, key) =>
  switch (key, List.hd(stack(m).ids)) {
  | (2 | 3, Some(id)) =>
    let local =
      List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal).editor;
    let z = local.state.zipper;
    let measured = local.syntax.measured;
    let point = Zipper.Caret.point(measured, _);
    let from = point(z);
    let row = from.row + (key == 2 ? (-1) : 1);
    let last = key == 2 ? List.hd_exn : List.last_exn;
    let outside = row < 0 || row >= measured.total_rows;
    if (outside
        && !Id.equal(fst(last(stack(m).panes)), id)
        || !Selection.is_empty(z.selection)) {
      None;
    } else {
      let col = Option.value(local.state.col_target, ~default=from.col);
      let target =
        switch (Measured.row_shape(row, measured)) {
        | Some({ content_start, _ }) => Int.max(col, content_start)
        | None => col
        };
      let goal = Util.Point.mk(~row, ~col=target);
      let dest = Option.value_exn(Move.to_point(~measured, ~goal, z));
      let w = editor(m).editor;
      let p =
        Program.divide(~root=Exp, ~prefer=id, Program.whole(w.state.zipper));
      let absolute =
        Zipper.Caret.point(
          w.syntax.measured,
          Option.value_exn(Program.place_editor(id, dest, p)),
        );
      let (_, start, _) = site(m);
      start.col > from.col || absolute.col > point(dest).col
        ? Some((
            absolute,
            Poly.equal(point(dest), from)
              ? local.state.col_target : Some(col),
          ))
        : None;
    };
  | _ => None
  };

/* A key at a cut can change the owner of the caret. Only navigation
   can choose a different destination, since a closed editor is skipped. */
let key_law = {
  let compared = QuickAndSlow.aim(~minimum=80, "keys compared");
  let typed = QuickAndSlow.aim(~minimum=1, "changes of text");
  let crossed = QuickAndSlow.aim("edits across cuts");
  let navigation = QuickAndSlow.aim("handoffs with different destinations");
  let rejected = QuickAndSlow.aim("paired refusals");
  let local = QuickAndSlow.aim("vertical moves on shared lines");
  let indent = QuickAndSlow.aim("indentation on shared lines");
  QuickAndSlow.law(
    ~aims=[compared, typed, crossed, navigation, rejected, local, indent],
    ~quick=1,
    ~count=80,
    "keys in the current copy edit the same site, even across a cut",
    QCheck.(
      triple(
        int_bound(80),
        int_bound(16),
        list_size(Gen.int_range(1, 8), int_bound(14)),
      )
    ),
    ((n, col, keys)) => {
      let corpus = Test_RoundtripFuzz.item_programs(~root=Exp);
      let src =
        n mod 2 == 0
          ? "let f = fun x ->\n  x + 100000\n  + 2 in\nlet y = f(1) + 22222 in\ny"
          : corpus[n / 2 mod Array.length(corpus)];
      let (src, col, keys) =
        switch (n mod 8) {
        | 0 => (src, 3, [3, 8, 3, ...keys])
        | 4 => ("let x = 1 in\n12345", 12, [14, 3, 2, ...keys])
        | 6 when n mod 32 == 22 => (
            "let x = 1 in 0",
            12,
            [10, 4, 0, 11, 4, 0, ...keys],
          )
        | 6 when n mod 16 == 6 => ("let x = 1 in 0", 12, [10, 4, 0, ...keys])
        | 6 => ("let x = 1 in\n0", 12, [10, 4, 5, ...keys])
        | _ => (src, col, keys)
        };
      with_slide(
        ~typed=true,
        src,
        (step, m, rows) => {
          let owner = (m, id) =>
            Program.divide(
              ~root=Exp,
              ~prefer=id,
              Program.whole(editor(m).editor.state.zipper),
            )
            |> Program.active
            |> Option.map(~f=(c: Program.cell) => c.id);
          let apply = (m, f) =>
            try((f(), None)) {
            | Action.Failure.Exception((Cant_destruct | Cant_move) as reason) => (
                m,
                Some(reason),
              )
            };
          let send = (m, a) =>
            step(
              m,
              Page.Update.Editors(Scratch(CellAction(MainEditor(a)))),
            );
          let rec walk = (m, w, keys) =>
            switch (keys) {
            | [] => ()
            | [k, ...ks] =>
              let names = [|
                "ArrowLeft",
                "ArrowRight",
                "ArrowUp",
                "ArrowDown",
                "Home",
                "End",
                "Backspace",
                "Delete",
                "1",
                "x",
                " ",
                "Enter",
                "(",
                "n",
                "+",
              |];
              let name = names[k];
              let whole = w =>
                switch (dispatch(editor(w), name)) {
                | Action(a) => send(w, a)
                | Escape(_)
                | Ignore => w
                | Copy
                | Paste
                | Cut => fail("unexpected clipboard key")
                };
              let id = List.hd(stack(m).ids);
              let key = Option.value(id, ~default=Id.invalid);
              let before = owner(w, key);
              let vertical = k == 2 || k == 3;
              let goal =
                vertical
                  ? shared_column(m, k) : k < 6 ? shared_indent(m, k) : None;
              let position = m => {
                let (_, p, goal) = site(m);
                Printf.sprintf(
                  "(%d,%d) goal %d",
                  p.row,
                  p.col,
                  Option.value(goal, ~default=-1),
                );
              };
              let start = position(m);
              let prior = U.text_of(w);
              let (w, right) = apply(w, () => whole(w));
              let (m, left) =
                apply(m, () =>
                  Option.is_some(id) ? press(step, m, name) : whole(m)
                );
              let edge = !Option.equal(Id.equal, before, owner(w, key));
              let check = (ok, what) =>
                if (!ok) {
                  QCheck.Test.fail_reportf(
                    "%s after %s in %s, cell [%s] whole [%s]",
                    what,
                    name,
                    prior,
                    U.text_of(m),
                    U.text_of(w),
                  );
                };
              QuickAndSlow.reach(compared);
              check(
                Poly.equal(
                  zipper(m).selection.mode,
                  zipper(w).selection.mode,
                ),
                "different selection or suggestion",
              );
              check(
                String.equal(U.text_of(m), U.text_of(w)),
                "different text",
              );
              if (!String.equal(prior, U.text_of(m))) {
                QuickAndSlow.reach(typed);
              };
              if (edge && k >= 6) {
                QuickAndSlow.reach(crossed);
              };
              Option.iter(
                List.hd(stack(m).ids),
                ~f=id => {
                  let active =
                    List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal);
                  check(
                    Option.equal(
                      Int.equal,
                      active.editor.state.col_target,
                      editor(m).editor.state.col_target,
                    ),
                    "lost column goal",
                  );
                },
              );
              switch (goal) {
              | Some(expected) =>
                let (_, p, col) = site(m);
                check(
                  Option.is_none(left) && Poly.equal(expected, (p, col)),
                  "missed the displayed column at "
                  ++ position(m)
                  ++ " from "
                  ++ start,
                );
                QuickAndSlow.reach(vertical ? local : indent);
                walk(m, step(m, act(Join)), ks);
              | None when edge && k < 6 =>
                /* A handoff visits the next open pane. Resume the whole
                   editor at that destination for the very next key. */
                QuickAndSlow.reach(navigation);
                walk(m, step(m, act(Join)), ks);
              | None =>
                check(
                  Option.equal(Action.Failure.equal, left, right),
                  "different refusal",
                );
                if (Option.is_some(left)) {
                  QuickAndSlow.reach(rejected);
                };
                check(
                  Poly.equal(site(m), site(w)),
                  "caret "
                  ++ position(m)
                  ++ " instead of "
                  ++ position(w)
                  ++ " from "
                  ++ start,
                );
                walk(m, w, ks);
              };
            };
          let first = List.hd_exn(rows);
          let open_ = step(m, act(Open(first.id)));
          let id = List.hd_exn(stack(open_).ids);
          let start = step(open_, act(In(id, point(0, col))));
          walk(start, step(start, act(Join)), keys);
        },
      );
      true;
    },
  );
};

let scrolling = () =>
  with_slide("let x = 1 in\nlet y = x in\nlet z = y in\nz", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let z = List.nth_exn(rows, 2).id;
    let both = step(step(m, act(Open(x))), act(Open(z)));
    let back =
      press(step, step(both, act(In(z, point(0, 0)))), "ArrowLeft");
    let visible = (m: History.Model.t, id) => {
      let editors = m.current.editors;
      let (key, active, open_) =
        Option.value_exn(Editors.Model.open_editors(editors));
      check(bool, "active copy", true, Id.equal(key, id));
      check(
        int,
        "only the two displayed boxes can move the caret",
        2,
        List.length(open_),
      );
      check(
        bool,
        "the measured syntax belongs to the active copy",
        true,
        phys_equal(
          active.editor.syntax,
          List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal).editor.
            syntax,
        ),
      );
      Editors.Model.editor_key(editors);
    };
    check(
      bool,
      "a new scroll baseline",
      false,
      String.equal(visible(both, z), visible(back, x)),
    );
  });

/* A measurement sent by a drawer is stored on the slide. Its copy must
   reserve that space without a second evaluation or a second drawer. */
let proof_height = () =>
  with_slide("let x = 1 in\nlet y = x in\ny", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let m = step(step(m, act(Open(x))), act(Open(y)));
    let w = U.scratchpad_of(m).editor;
    let e = w.editor.editor;
    let proof = CachedSyntax.Proofs([x]);
    let live = CachedSyntax.live_drawers([(proof, 3)], e.syntax.drawers);
    let syntax = CachedSyntax.with_drawers(e.state.zipper, live, e.syntax);
    let w = {
      ...w,
      editor: {
        ...w.editor,
        editor: {
          ...e,
          syntax,
        },
      },
    };
    let w =
      CellEditor.Update.update(
        ~settings=m.current.globals.settings,
        ~mode=Editable,
        DrawerRows(proof, 8),
        w,
      ).
        model;
    let panes = CellStack.refresh(stack(m), w).panes;
    let syntax = id =>
      List.Assoc.find_exn(panes, id, ~equal=Id.equal).editor.syntax;
    check(
      option(int),
      "space for the measured proof",
      Some(8),
      Id.Map.find(syntax(x).refractor_rows, x),
    );
    check(
      bool,
      "only where the proof stands",
      true,
      Id.Map.is_empty(syntax(y).drawers.proofs),
    );
  });

let zoom = () =>
  with_slide(
    "let a = 1 in\nmodule M = {let x = a + 2; let y = x} in\nM.y",
    (step, m, rows) => {
    let entry = List.nth_exn(rows, 1);
    let body = Option.value_exn(entry.body);
    let x = List.hd_exn(entry.children).id;
    let zoomed = step(m, act(Zoom(body)));
    assert_ids("module body", [body], ids(zoomed));
    let first = List.hd_exn(stack(zoomed).panes) |> snd;
    check(
      string,
      "only members",
      "let x = a + 2; let y = x",
      Printer.of_segment(first.editor.syntax.segment),
    );
    check(
      bool,
      "sees outer a",
      true,
      List.is_empty(first.statics.error_ids),
    );
    let divided = step(zoomed, act(Open(x)));
    assert_ids("member cell", [x], ids(divided));
    assert_ids(
      "closing the last member shows the module",
      [body],
      ids(step(divided, act(Close(x)))),
    );
    let move =
      act(
        In(
          x,
          Perform(
            Move(
              Point(
                {
                  row: 0,
                  col: 13,
                },
                None,
              ),
            ),
          ),
        ),
      );
    let after =
      step(step(divided, move), act(In(x, Perform(Insert("3")))));
    let joined = step(after, act(Join));
    assert_ids("rejoin members", [body], ids(joined));
    let out = step(joined, act(ZoomOut));
    assert_ids("back to program", [], ids(out));
    check(
      string,
      "edit in context",
      "let a = 1 in\nmodule M = {let x = a + 23; let y = x} in\nM.y",
      U.text_of(out),
    );
    check(
      string,
      "undo zoomed edit",
      U.text_of(m),
      U.text_of(step(out, Globals(Undo))),
    );
  });

let leave_and_reload = () =>
  with_slide(
    "let a = 1 in\nmodule M = {module N = {let x = a}} in\nM.N.x",
    (step, m, rows) => {
    let outer = List.nth_exn(rows, 1);
    let inner = Option.value_exn(List.hd_exn(outer.children).body);
    let zoomed = step(m, act(Zoom(inner)));
    assert_ids("nested module", [inner], ids(zoomed));
    Editors.Store.save(~autosave=false, zoomed.current.editors);
    let saved =
      ScratchMode.Persist.load_scratchpad(
        ~settings=zoomed.current.globals.settings.core,
        "scratch",
        "Cells",
      );
    let reloaded =
      U.with_editors(
        zoomed,
        Scratch({
          current: 0,
          scratchpads: [saved],
        }),
      )
      |> U.calculate_with_scheduled;
    assert_ids("reload", [inner], ids(reloaded));
    check(
      bool,
      "reload keeps the zoom",
      true,
      Option.exists(stack(reloaded).zoom, ~f=Id.equal(inner)),
    );
    let at_a =
      step(
        zoomed,
        act(
          In(
            inner,
            Perform(
              Move(
                Point(
                  {
                    row: 0,
                    col: 8,
                  },
                  None,
                ),
              ),
            ),
          ),
        ),
      );
    FocusEffect.scheduled := None;
    let jumped =
      step(
        at_a,
        act(In(inner, Perform(Move(Goal(BindingSiteOfIndicatedVar))))),
      );
    check(
      bool,
      "F12 to an outer name leaves the zoom",
      true,
      Option.is_none(stack(jumped).zoom),
    );
    assert_ids("the whole program, as after Zoom out", [], ids(jumped));
    check(
      bool,
      "the whole editor receives the next key",
      true,
      Poly.equal(FocusEffect.scheduled^, Some(Cell)),
    );
    FocusEffect.scheduled := None;
  });

let inside = (body, m) => Option.exists(stack(m).zoom, ~f=Id.equal(body));
let selected = (step, m, a) =>
  step(m, act(In(List.hd_exn(stack(m).ids), Perform(a))));
let edges = () =>
  with_slide("module M = {let x = 1} in M.x", (step, m, rows) => {
    let entry = List.hd_exn(rows);
    let body = Option.value_exn(entry.body);
    let zoom = step(m, act(Zoom(body)));
    let protect = (key, m) => {
      let after = press(step, m, key);
      check(
        bool,
        key ++ " preserves the whole zipper",
        true,
        Poly.equal(zipper(m), zipper(after)),
      );
      check(bool, key ++ " stays inside", true, inside(body, after));
    };
    let test = m => {
      protect("Backspace", m);
      protect("Delete", selected(step, m, Move(End)));
    };
    test(zoom);
    test(step(zoom, act(Open(List.hd_exn(entry.children).id))));
  });

/* Token delete leaves the token before looking left. All the keys
   which can touch a hidden brace must keep the original zipper. */
let brace_edits = () =>
  with_slide("module M = {let x = 1} in M.x", (step, m, rows) => {
    let entry = List.hd_exn(rows);
    let body = Option.value_exn(entry.body);
    let zoom = step(m, act(Zoom(body)));
    let protect = (at, action) => {
      let after = selected(step, at, action);
      check(
        bool,
        Action.show(action),
        true,
        inside(body, after) && Poly.equal(zipper(at), zipper(after)),
      );
    };
    let test = start => {
      protect(start, AdjustIndent(Left, AtBoundary));
      protect(start, Destruct(Line(Left)));
      let first = selected(step, start, Move(Local(Right, ByChar)));
      protect(first, Destruct(Local(Left, ByToken)));
      protect(
        selected(step, start, Move(End)),
        Destruct(Local(Right, ByToken)),
      );
    };
    test(zoom);
    test(step(zoom, act(Open(List.hd_exn(entry.children).id))));
  });

/* Delete only the prefix shown on the first line. */
let shared_delete = () =>
  with_slide("module M = { let x = 1 } in M.x", (step, m, rows) => {
    let body = Option.value_exn(List.hd_exn(rows).body);
    let zoom = step(m, act(Zoom(body)));
    let at =
      Fn.apply_n_times(
        ~n=5,
        m => selected(step, m, Move(Local(Right, ByChar))),
        zoom,
      );
    let after = selected(step, at, Destruct(Line(Left)));
    check(
      string,
      "Cmd+Backspace stops at the opening brace",
      "module M = {x = 1 } in M.x",
      U.text_of(after),
    );
    check(bool, "still in zoom", true, inside(body, after));
    check(
      string,
      "undo the prefix",
      U.text_of(m),
      U.text_of(step(after, Globals(Undo))),
    );
  });

/* Comment and uncomment a line that contains both hidden braces. */
let shared_comment = () =>
  with_slide("module M = {let x = 1} in M.x", (step, m, rows) => {
    let entry = List.hd_exn(rows);
    let body = Option.value_exn(entry.body);
    let zoom = step(m, act(Zoom(body)));
    let toggle = m => selected(step, m, ToggleLineComment);
    let stand_alone =
      CorpusUtil.seg_of(~root=Mod, "let x = 1")
      |> Zipper.unzip(~direction=Left)
      |> Test_Editing.perform_one(~root=Mod, ToggleLineComment)
      |> Result.ok
      |> Option.value_exn
      |> Zipper.zip;
    let inside_text =
      Printer.of_segment(~holes="?", ~refractors=[], stand_alone);
    check(
      string,
      "only the member is commented",
      "#let x = 1#",
      Printer.of_segment(~holes="", ~refractors=[], stand_alone),
    );
    let check_line = m => {
      let after = toggle(m);
      check(
        string,
        "bounded line",
        "module M = {" ++ inside_text ++ "} in M.x",
        U.text_of(after),
      );
      check(bool, "stayed in zoom", true, inside(body, after));
      check(
        string,
        "one undo",
        U.text_of(m),
        U.text_of(step(after, Globals(Undo))),
      );
      check(string, "uncomment", U.text_of(m), U.text_of(toggle(after)));
    };
    check_line(zoom);
    check_line(step(zoom, act(Open(List.hd_exn(entry.children).id))));
  });

/* Selection direction does not change which part of a shared line
   a comment can reach. Use the command on bare members as a control. */
let comment_range = () => {
  let members = "let a = 1;\nlet b = 2";
  let wrap = s => "module M = {" ++ s ++ "} in M.b";
  let raw = CorpusUtil.seg_of(~root=Mod, members) |> Zipper.unzip;
  let command = (z, a) =>
    switch (Test_Editing.perform_one(~root=Mod, a, z)) {
    | Ok(z) => z
    | Error(e) => fail(Action.Failure.show(e))
    };
  let control = command(command(raw, Select(All)), ToggleLineComment);
  let text = z =>
    Printer.of_segment(~holes="", ~refractors=[], Zipper.zip(z));
  check(string, "both members", "#let a = 1;#\n#let b = 2#", text(control));
  with_slide(
    wrap(members),
    (step, m, rows) => {
      let body = Option.value_exn(List.hd_exn(rows).body);
      let all = selected(step, step(m, act(Zoom(body))), Select(All));
      List.iter(
        [all, selected(step, all, Select(ToggleFocus))],
        ~f=at => {
          let after = selected(step, at, ToggleLineComment);
          check(
            string,
            "both braces survive",
            wrap(text(control)),
            text(zipper(after)),
          );
          check(bool, "selection stays inside", true, inside(body, after));
        },
      );
    },
  );
};

/* Dismissing an assistant offer does not select a hidden brace. */
let edge_offer = action =>
  with_slide("module M = {1} in 0", (step, m, rows) => {
    let md = List.hd_exn(rows);
    let body = Option.value_exn(md.body);
    let zoomed = step(m, act(Zoom(body)));
    let protect = at => {
      let at =
        switch (action) {
        | Action.Destruct(Local(Right, _)) => selected(step, at, Move(End))
        | _ => selected(step, at, Move(Start))
        };
      let offered = selected(step, at, Buffer(Set(LLM("7"))));
      check(
        bool,
        "assistant offer",
        true,
        Selection.non_empty_parsed_buffer(zipper(offered).selection),
      );
      let result = selected(step, offered, action);
      check(
        string,
        "hidden brace preserved",
        U.text_of(m),
        U.text_of(result),
      );
      check(
        bool,
        "offer dismissed at the same site",
        true,
        Poly.equal(site(at), site(result))
        && !Selection.is_buffer(zipper(result).selection)
        && List.for_all(stack(result).panes, ~f=((_, p)) =>
             !Selection.is_buffer(p.editor.state.zipper.selection)
           ),
      );
      check(bool, "kept zoom", true, inside(body, result));
    };
    protect(zoomed);
    protect(step(zoomed, act(Open(List.hd_exn(md.children).id))));
  });

/* A stale zoom action must not move the caret to a different kind of tile. */
let no_zoom = (step, m, id) => {
  let at_end = step(m, Page.Update.Globals(ActiveEditor(Move(End))));
  let after = step(at_end, act(Zoom(id)));
  check(
    bool,
    "same caret",
    true,
    Poly.equal(zipper(at_end), zipper(after)),
  );
  check(bool, "no zoom", true, Option.is_none(stack(after).zoom));
};

let invalid_zoom = () => {
  with_slide("(1)", (step, m, _) =>
    no_zoom(step, m, Piece.id(List.hd_exn(Zipper.zip(zipper(m)))))
  );
  with_slide("let a = 1 in a", (step, m, rows) =>
    no_zoom(step, m, List.hd_exn(rows).id)
  );
};

let unfinished = () =>
  with_slide(
    ~typed=true,
    "module M = {\n  let x = 1",
    (step, m, rows) => {
      let entry = List.hd_exn(rows);
      check(
        bool,
        "a missing right brace offers no zoom",
        true,
        Option.is_none(entry.body),
      );
      no_zoom(
        step,
        m,
        List.hd_exn(editor(m).editor.syntax.missing_shards).id,
      );
      let finished = step(m, Globals(ActiveEditor(Insert("}"))));
      let source = Zipper.zip(zipper(finished));
      let rows = Outline.build(Outline.create(), source);
      check(
        bool,
        "the real brace offers zoom",
        true,
        Option.is_some(List.hd_exn(rows).body),
      );
    },
  );

let empty_module = () => {
  let fill = (step, m) => {
    let body = Option.value_exn(stack(m).zoom);
    assert_ids("empty body is an editor", [body], ids(m));
    let filled = press(step, m, "7");
    check(
      bool,
      "still zoomed after typing",
      true,
      Option.is_some(stack(filled).zoom),
    );
    check(
      string,
      "between braces",
      "module M = {7} in 2",
      U.text_of(step(filled, act(ZoomOut))),
    );
  };
  with_slide("module M = {} in 2", (step, m, rows) => {
    let body = Option.value_exn(List.hd_exn(rows).body);
    fill(step, step(m, act(Zoom(body))));
  });
  with_slide("module M = {let x = 1} in 2", (step, m, rows) => {
    let entry = List.hd_exn(rows);
    let body = Option.value_exn(entry.body);
    let zoom = step(m, act(Zoom(body)));
    let clear = m => {
      let all = selected(step, m, Select(All));
      let cleared = press(step, all, "Backspace");
      check(string, "no members", "module M = {} in 2", U.text_of(cleared));
      check(
        bool,
        "still zoomed after clearing",
        true,
        Option.is_some(stack(cleared).zoom),
      );
      fill(step, cleared);
    };
    clear(zoom);
    clear(step(zoom, act(Open(List.hd_exn(entry.children).id))));
  });
};

module F = Test_RoundtripFuzz;

/* Measure the original brace in the whole source, independently of
   the zipper cut. An incomplete tile has no enclosing pair. */
let encloses = (body, m, z) => {
  let e = U.scratchpad_of(m).editor.editor.editor;
  let measured = e.syntax.measured;
  let here = Zipper.Caret.point(measured, z);
  !List.exists(e.syntax.missing_shards, ~f=t => Id.equal(t.id, body))
  && Option.exists(Measured.find_opt_by_id(body, measured), ~f=span =>
       Util.Point.compare(span.origin, here) < 0
       && Util.Point.compare(here, span.last) < 0
     );
};

let check_scope = (body, m) => {
  let expected = encloses(body, m, zipper(m));
  if (!Bool.equal(expected, inside(body, m))
      || !expected
      && !List.is_empty(ids(m))) {
    QCheck.Test.fail_reportf(
      "expected inside=%b at %s",
      expected,
      U.text_of(m),
    );
  };
  switch (Program.within(body, zipper(m))) {
  | Some((members, put)) when expected =>
    if (!Poly.equal(put(members), zipper(m))) {
      QCheck.Test.fail_report("cut lost the path or changed the caret");
    }
  | None when !expected => ()
  | Some(_)
  | None => QCheck.Test.fail_report("cut disagrees with the measured brace")
  };
};
/* A selection and an offer can have the same displayed text.
   Both its kind and the position of the other end matter on the next key. */
let edit_site = m => (
  site(m),
  zipper(m).selection.mode,
  Zipper.selection_anchor_point(
    editor(m).editor.syntax.measured,
    zipper(m),
  ),
);

/* Inserting a closer between members can move the following members
   out of the module. Continue typing wherever the caret ends up. */
let closer =
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    "a closer typed in a zoom has the same effect as in the program",
    QCheck.(pair(bool, triple(int_bound(6), int_bound(6), int_bound(8)))),
    ((mod_root, (before, after, digit))) => {
      let root = mod_root ? Sort.Mod : Exp;
      let (src, move, edits) =
        Test_RoundtripFuzz.stray_closer(
          ~zoom=true,
          ~root,
          ~closer="}",
          (before, after + 1, digit, false),
        );
      with_slide(
        ~root,
        src,
        (step, m, rows) => {
          let body = Option.value_exn(List.hd_exn(rows).body);
          let z = step(m, act(Zoom(body)));
          let global = (m, a) =>
            step(m, Page.Update.Globals(ActiveEditor(a)));
          let local = (m, a) =>
            switch (List.hd(stack(m).ids)) {
            | None => global(m, a)
            | Some(id) => step(m, act(In(id, Perform(a))))
            };
          let at = local(z, move);
          let whole = global(m, move);
          if (!Poly.equal(zipper(at), zipper(whole))) {
            QCheck.Test.fail_report("caret moved in " ++ src);
          };
          let (_, result) =
            List.fold(
              edits,
              ~init=(at, whole),
              ~f=((here, there), a) => {
                let actual = local(here, a);
                let expected = global(there, a);
                if (!Poly.equal(edit_site(actual), edit_site(expected))) {
                  QCheck.Test.fail_reportf(
                    "after %s in %s, expected %s and got %s",
                    Action.show(a),
                    U.text_of(here),
                    U.text_of(expected),
                    U.text_of(actual),
                  );
                };
                if (inside(body, here)) {
                  check_scope(body, actual);
                };
                (actual, expected);
              },
            );
          if (String.equal(U.text_of(result), U.text_of(m))) {
            QCheck.Test.fail_report("no closer inserted in " ++ src);
          };
        },
      );
      true;
    },
  );

/* A zoom starts on the implementation brace, even with a signature.
   Only an incomplete brace at that position may lack the button. */
let zoom_body = (m, opening, entry: Outline.entry) => {
  let syntax = editor(m).editor.syntax;
  let starts = id =>
    Option.exists(Measured.find_opt_by_id(id, syntax.measured), ~f=span =>
      Poly.equal(span.origin, opening)
    );
  let missing = List.exists(syntax.missing_shards, ~f=t => starts(t.id));
  switch (entry.body) {
  | Some(id) when !missing && starts(id) => Some(id)
  | None when missing => None
  | _ =>
    QCheck.Test.fail_report(
      "wrong or missing module brace in " ++ U.text_of(m),
    )
  };
};

/* Selection in the module reaches both hidden delimiters and excludes them. */
let selected_body = (body, before, after) => {
  let measured = editor(before).editor.syntax.measured;
  let span = Option.value_exn(Measured.find_opt_by_id(body, measured));
  let start = {
    ...span.origin,
    col: span.origin.col + 1,
  };
  let stop = {
    ...span.last,
    col: span.last.col - 1,
  };
  let (_, focus, _) = site(after);
  let anchor =
    Zipper.selection_anchor_point(
      editor(after).editor.syntax.measured,
      zipper(after),
    )
    |> Option.value(~default=focus);
  if (!String.equal(U.text_of(before), U.text_of(after))
      || !(
           Poly.equal((anchor, focus), (start, stop))
           || Poly.equal((anchor, focus), (stop, start))
         )) {
    QCheck.Test.fail_reportf(
      "Select All in %s chose %d,%d to %d,%d, expected %d,%d to %d,%d",
      U.text_of(before),
      anchor.row,
      anchor.col,
      focus.row,
      focus.col,
      start.row,
      start.col,
      stop.row,
      stop.col,
    );
  };
};

/* Invoke the actual contextual action installed in the command palette. */
let palette_select_all = (m: History.Model.t) => {
  let captured = ref(None);
  let cursor =
    Page.Selection.get_cursor_info(
      ~inject=a => Ui_effect.of_sync_fun(() => captured := Some(a), ()),
      ~selection=m.current.selection,
      m.current,
    );
  let command =
    List.find_exn(cursor.contextual_actions, ~f=(a: ContextualAction.t) =>
      Poly.equal(a.id, ShortcutAction.SelectAll)
    );
  Ui_effect.Expert.handle(
    ~on_exn=raise,
    Option.value_exn(command.update_action),
  );
  Option.value_exn(captured^);
};

/* Each route must select exactly the visible body, even before any deletion. */
let command_zoom = select_all =>
  with_slide("module M = {let x = 1} in 2", (step, m, rows) => {
    let body = Option.value_exn(List.hd_exn(rows).body);
    let zoom = step(m, act(Zoom(body)));
    let chosen = step(zoom, select_all(zoom));
    selected_body(body, zoom, chosen);
    check(bool, "selection still in zoom", true, inside(body, chosen));
    let cleared =
      step(chosen, Globals(ActiveEditor(Destruct(Local(Left, ByChar)))));
    check(
      string,
      "remove only the selection",
      "module M = {} in 2",
      U.text_of(cleared),
    );
    let undone = step(cleared, Globals(Undo));
    check(
      string,
      "one undo restores the body",
      U.text_of(m),
      U.text_of(undone),
    );
    check(bool, "undo still in zoom", true, inside(body, undone));
  });

/* A palette command is local to an open item. Joining restores whole selection. */
let command_cell = () =>
  with_slide("let x = 1 in let y = 2 in x", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let pane = step(m, act(Open(x)));
    let selected_here = selected(step, pane, Select(All));
    let chosen = step(pane, palette_select_all(pane));
    check(
      bool,
      "selection agrees with the cell key",
      true,
      Poly.equal(edit_site(selected_here), edit_site(chosen)),
    );
    let chosen_ids =
      Id.Set.of_list(Segment.ids(zipper(chosen).selection.content));
    check(bool, "x is selected", true, Id.Set.mem(chosen_ids, x));
    check(
      bool,
      "y stays outside",
      false,
      Id.Set.mem(chosen_ids, List.nth_exn(rows, 1).id),
    );
    let joined = step(chosen, act(Join));
    let whole = step(joined, palette_select_all(joined));
    check(
      string,
      "all rows after joining",
      U.text_of(m),
      CorpusUtil.text_of(zipper(whole).selection.content),
    );
  });

/* A bare deletion stops if its first character would cross a brace. */
let hidden_edge = (body, m, a: Action.t) => {
  let z = zipper(m);
  let edge = d =>
    Selection.is_empty(z.selection)
    && !Option.exists(Move.by_char(d, z), ~f=encloses(body, m));
  switch (a) {
  | Destruct(Local(Left, ByToken)) =>
    /* Inside the first token Backspace targets the previous piece. */
    edge(Left)
    || Selection.is_empty(z.selection)
    && Option.exists(Zipper.generalized_neighbor(Left, z), ~f=p =>
         Id.equal(Piece.id(p), body)
       )
  | Destruct(Local(d, _)) => edge(d)
  | Destruct(Line(Left))
  | AdjustIndent(Left, AtBoundary)
  | Cut => edge(Left)
  | _ => false
  };
};

/* Sample text operations. A movement alone has no text operation,
   so type at the chosen site instead. */
let zoom_edits = (n, ns) =>
  switch (n mod 6) {
  | 1 => [
      Action.Destruct(Local(Left, ByChar)),
      Destruct(Local(Left, ByToken)),
      AdjustIndent(Left, AtBoundary),
      Destruct(Line(Left)),
    ]
  | 2 => [
      Action.Destruct(Local(Right, ByChar)),
      Destruct(Local(Right, ByToken)),
    ]
  | 3 => [Action.Select(All), Destruct(Local(Left, ByChar)), Insert("1")]
  | _ =>
    List.concat_map(
      ns,
      ~f=i => {
        let edits =
          List.filter(
            F.wide_edit(i),
            ~f=
              fun
              | Action.Insert(_)
              | Paste(_)
              | Destruct(_)
              | Cut => true
              | _ => false,
          );
        List.is_empty(edits) ? [Action.Insert("7")] : edits;
      },
    )
  };

let zoom_law = {
  let entered = QuickAndSlow.aim(~minimum=1, "checked implementations");
  let incomplete = QuickAndSlow.aim("incomplete braces");
  let protected = QuickAndSlow.aim("protected edges");
  let compared = QuickAndSlow.aim(~minimum=1, "whole edits");
  let selected_all = QuickAndSlow.aim("body selections");
  let outside = QuickAndSlow.aim("edits after leaving");
  let refused = QuickAndSlow.aim("paired refusals");

  let apply = (initial, a: Action.t, f) =>
    try((f(), None)) {
    | Action.Failure.Exception(e) =>
      switch (a, e) {
      | (Destruct(_) | Cut, Cant_destruct) => (initial, Some(e))
      | (Paste(t), CantPaste)
      | (Insert(t), Cant_insert)
          when
            String.contains(t, '\n')
            && Zipper.within_string_or_label(zipper(initial))
            && !ProjectorPerform.can_newline_in_string(zipper(initial)) => (
          initial,
          Some(e),
        )
      | _ =>
        QCheck.Test.fail_report(
          Action.show(a) ++ " refused " ++ Action.Failure.show(e),
        )
      }
    };
  let whole = (step, m, a) =>
    step(m, Page.Update.Globals(ActiveEditor(a)));

  /* A text operation must give the same selection, goal and refusal. */
  let compare = (step, m, control, a, actual, left) => {
    let zoomed = Option.is_some(stack(m).zoom);
    let (expected, right) = apply(control, a, () => whole(step, control, a));
    if (!Option.equal(Action.Failure.equal, left, right)
        || !Poly.equal(edit_site(actual), edit_site(expected))) {
      QCheck.Test.fail_reportf(
        "%s in %s gives %s instead of %s",
        Action.show(a),
        U.text_of(m),
        U.text_of(actual),
        U.text_of(expected),
      );
    };
    if (Option.is_some(left)) {
      QuickAndSlow.reach(refused);
    };
    if (!zoomed) {
      QuickAndSlow.reach(outside);
    };
    QuickAndSlow.reach(compared);
    expected;
  };

  /* The first escaping edit and every later edit still reach the program. */
  let edit = (step, body, (m, control), a: Action.t) => {
    let zoomed = inside(body, m);
    let (actual, left) =
      apply(m, a, () => zoomed ? selected(step, m, a) : whole(step, m, a));
    let expected =
      switch (a) {
      | Select(All) when zoomed =>
        selected_body(body, m, actual);
        QuickAndSlow.reach(selected_all);
        /* The whole editor's Select All would include both braces.
           Resume the control at the independently checked range. */
        step(actual, act(ZoomOut));
      | _ when zoomed && hidden_edge(body, m, a) =>
        if (Option.is_some(left) || !Poly.equal(zipper(m), zipper(actual))) {
          QCheck.Test.fail_report(
            "crossed hidden brace in " ++ U.text_of(m),
          );
        };
        QuickAndSlow.reach(protected);
        control;
      | _ => compare(step, m, control, a, actual, left)
      };
    if (zoomed) {
      check_scope(body, actual);
    };
    (actual, expected);
  };

  /* Enter the measured implementation, select exactly the body, and
     compare each edit with the program unless it reaches a hidden brace. */
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~aims=[
      entered,
      incomplete,
      protected,
      selected_all,
      compared,
      outside,
      refused,
    ],
    "a zoom follows the caret inside the measured braces and edits the whole program",
    QCheck.(pair(bool, F.edits_of(F.item_programs(~root=Mod)))),
    ((mod_root, (i, n, ns))) => {
      let root = mod_root ? Sort.Mod : Exp;
      let examples = F.item_programs(~root=Mod);
      let text =
        switch (n mod 6) {
        | 0 => ""
        | 1
        | 2 => "let x = 1"
        /* Include unfinished members, comments, definitions and further modules. */
        | _ => examples[i]
        };
      let nested = n mod 2 == 0;
      /* The signature has its own pair of braces. Zoom must enter the
         implementation, also when this module is itself a member. */
      let signature = i mod 2 == 0 ? " : { let x : Int }" : "";
      let prefix =
        (nested ? "module Outer = {" : "") ++ "module M" ++ signature ++ " = ";
      let opening = Util.Point.mk(~row=0, ~col=String.length(prefix));
      let head = prefix ++ "{" ++ text ++ (nested ? "}}" : "}");
      let src = head ++ (mod_root ? "; 2" : " in 2");
      with_slide(
        ~root,
        ~typed=true,
        src,
        (step, m, rows) => {
          let outer = List.hd_exn(rows);
          let entry = nested ? List.hd_exn(outer.children) : outer;
          switch (zoom_body(m, opening, entry)) {
          | None => QuickAndSlow.reach(incomplete)
          | Some(body) =>
            QuickAndSlow.reach(entered);
            let zoom = step(m, act(Zoom(body)));
            if (!inside(body, zoom)) {
              QCheck.Test.fail_report("could not enter " ++ src);
            };
            let at =
              switch (n mod 6) {
              | 1 => zoom
              | 2 => selected(step, zoom, Move(End))
              /* Vary both row and column inside the local editor. */
              | _ =>
                step(
                  zoom,
                  act(
                    In(
                      body,
                      point(
                        n mod 4,
                        Option.value(List.hd(ns), ~default=0) mod 18,
                      ),
                    ),
                  ),
                )
              };
            check_scope(body, at);
            List.fold(
              zoom_edits(n, ns),
              ~init=(at, step(at, act(ZoomOut))),
              ~f=(pair, a) =>
              edit(step, body, pair, a)
            )
            |> ignore;
          };
        },
      );
      true;
    },
  );
};

/* The two known module bodies have distinct, literal boundaries.
   A cut at either boundary or inside must give exactly the written
   contents, and never include the other body. */
let check_bodies = (~root, n) => {
  let src = F.two_modules(~root);
  let z = CorpusUtil.typed_zipper(~root, src);
  let measured = CachedSyntax.init(~root, z).measured;
  let rows = Outline.build(~root, Outline.create(), Zipper.zip(z));
  let body = i => Option.value_exn(List.nth_exn(rows, i).body);
  let a = body(1);
  let b = body(2);
  let try_at = (here, there, start, stop) => {
    let col = start + 1 + n mod (stop - start);
    let goal = Util.Point.mk(~row=0, ~col);
    let at = Option.value_exn(Move.to_point(~measured, ~goal, z));
    let text = String.sub(src, ~pos=start + 1, ~len=stop - start - 1);
    switch (Program.within(here, at), Program.within(there, at)) {
    | (Some((inner, put)), None)
        when
          Poly.equal(Zipper.Caret.point(measured, at), goal)
          && Poly.equal(put(inner), at)
          && String.equal(Printer.of_segment(Zipper.zip(inner)), text) =>
      ()
    | _ =>
      QCheck.Test.fail_reportf(
        "expected only [%s] at column %d of %s",
        text,
        col,
        src,
      )
    };
  };
  try_at(a, b, String.index_exn(src, '{'), String.index_exn(src, '}'));
  try_at(b, a, String.rindex_exn(src, '{'), String.rindex_exn(src, '}'));
};

/* Check membership and put-back on each draw, then visit every
   enclosing module at a second caret in the varied corpus. */
let within_law = {
  let corpus_cuts = QuickAndSlow.aim("further enclosing modules");
  QuickAndSlow.law(
    ~quick=1,
    ~count=150,
    ~aims=[corpus_cuts],
    "within recovers each body alone and put restores the whole zipper",
    QCheck.(triple(bool, int_bound(80), int_bound(24))),
    ((mod_root, i, n)) => {
      let root = mod_root ? Sort.Mod : Exp;
      check_bodies(~root, n);
      let corpus = F.item_programs(~root);
      let src = corpus[i mod Array.length(corpus)];
      let z = CorpusUtil.typed_zipper(~root, src);
      let caret = F.position(z, n);
      List.iter(caret.relatives.ancestors, ~f=((a: Ancestor.t, _)) =>
        if (Option.is_some(
              ItemSpans.module_body(Tile(Ancestor.zip([], a))),
            )) {
          QuickAndSlow.reach(corpus_cuts);
          switch (Program.within(a.id, caret)) {
          | Some((inner, put)) when Poly.equal(put(inner), caret) => ()
          | Some(_)
          | None => QCheck.Test.fail_report("lost the path through " ++ src)
          };
        }
      );
      true;
    },
  );
};

/* The page as last drawn. Its listeners stay as they are while [m] goes
   on, as between two frames: [press] a key on one of them. */
let frame = (step, m) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  open Js_of_ocaml;
  let sent = ref([]);
  let tree =
    ScratchMode.View.view(
      ~globals=m.History.Model.current.globals,
      ~signal=_ => Ui_effect.Ignore,
      ~inject=Ui_effect.of_sync_fun(a => sent := [a, ...sent^]),
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selected=
        switch (m.current.selection) {
        | Scratch(s) => Some(s)
        | _ => fail("no scratchpad")
        },
      switch (m.current.editors) {
      | Scratch(s) => s
      | _ => fail("no scratchpad")
      },
    )
    |> Virtual_dom.Vdom.Node.div
    |> H.unsafe_convert_exn;
  let js = Js.Unsafe.inject;
  let ignore = js(Js.wrap_callback(() => ()));
  (~on=".current", ~ctrl=false, m, key) => {
    sent := [];
    H.trigger(
      H.select_first_exn(
        tree,
        ~selector=".program-cell" ++ on ++ " .code-editor",
      ),
      ~event_name="onkeydown",
      ~extra_fields=[
        ("key", js(Js.string(key))),
        ("code", js(Js.string(key))),
        ("shiftKey", js(Js._false)),
        ("ctrlKey", js(Js.bool(ctrl))),
        ("altKey", js(Js._false)),
        ("metaKey", js(Js._false)),
        ("preventDefault", ignore),
        ("stopPropagation", ignore),
      ],
    );
    List.fold(List.rev(sent^), ~init=m, ~f=(m, a) =>
      step(m, Page.Update.Editors(Scratch(a)))
    );
  };
};

let first_key = () =>
  with_slide("let x = 1 in\n0", (step, m, rows) => {
    let x = List.hd_exn(rows).id;
    let result = List.last_exn(rows).id;
    let m = step(step(m, act(Open(x))), act(In(x, point(0, 9))));
    let m = selected(step, step(m, act(Open(result))), Select(All));
    let press = frame(step, m);
    let same = (label, expected, m) =>
      check(string, label, expected, U.text_of(m));
    let sibling = press(~on=":not(.current)", m, "7");
    same("the sibling just clicked", "let x = 17 in\n0", sibling);
    let two = press(press(m, "2"), "3");
    same("two digits", "let x = 1 in\n23", two);
    same("and back", "let x = 1 in\n2", press(two, "Backspace"));
    same(
      "and left",
      "let x = 1 in\n243",
      press(press(two, "ArrowLeft"), "4"),
    );
    let all = press(~ctrl=true, two, "a");
    same("select all", "let x = 1 in\n9", press(all, "9"));
    /* Down goes into the result. The next key belongs to it. */
    let m =
      step(
        step(m, act(In(x, point(0, 12)))),
        act(In(result, point(0, 1))),
      );
    let m = step(m, act(Leave(result, Left)));
    let press = frame(step, m);
    let down = press(m, "ArrowDown");
    check(bool, "down", true, CellStack.active(stack(down), result));
    same("backspace below", "let x = 1 in\n?", press(down, "Backspace"));
    /* The menu of the current cell closes as its own keys do. */
    let is_open = m =>
      List.exists(stack(m).panes, ~f=((_, local)) =>
        CodeEditable.Model.context_menu_is_open(local)
      );
    let menu = step(m, act(In(x, ContextMenu(Open))));
    check(bool, "menu", true, is_open(menu));
    check(
      bool,
      "typing closes it",
      false,
      is_open(frame(step, menu, menu, "2")),
    );
  });

/* A key must leave both ends of the selection, the column goal and
   the active pane where they would be after a fresh rendering. */
let frame_position = m => (
  site(m),
  Zipper.selection_anchor_point(
    editor(m).editor.syntax.measured,
    zipper(m),
  ),
  List.findi(ids(m), ~f=(_, id) => CellStack.active(stack(m), id))
  |> Option.map(~f=fst),
);

/* Keys before the next frame do what they do one frame at a time. */
let one_frame = {
  let changed = QuickAndSlow.aim(~minimum=1, "keys changed text");
  let refused = QuickAndSlow.aim("deletions refused on both sides");
  let compared = QuickAndSlow.aim("keys compared");
  QuickAndSlow.law(
    ~aims=[compared, changed, refused],
    ~quick=1,
    ~count=200,
    "every prefix in one frame agrees with keys one by one",
    QCheck.(
      triple(
        int_bound(2),
        int_bound(14),
        list_size(Gen.int_range(2, 5), int_bound(11)),
      )
    ),
    ((cell, col, keys)) => {
      with_slide("let x = 1 in\nlet y = 22 in\n0", (step, m, rows) => {
        let all = List.map(rows, ~f=(e: Outline.entry) => e.id);
        let m =
          List.fold(all, ~init=m, ~f=(m, id) => step(m, act(Open(id))));
        let m = step(m, act(In(List.nth_exn(all, cell), point(0, col))));
        /* Replacing a whole cell gives it another id. */
        let m = col mod 4 == 3 ? m : selected(step, m, Select(All));
        /* Reach or leave an edge before another arrow, even on short runs. */
        let keys =
          switch (col mod 5) {
          | 0 => [9, 5, ...keys]
          | 1 => [10, 6, ...keys]
          | 2 => [8, 7, ...keys]
          | _ => keys
          };
        let tap = (press, m, k) =>
          switch (k) {
          | 0 => press(true, m, "a")
          | 1 => press(false, m, "Backspace")
          | 11 => press(false, m, "Delete")
          | 2 => press(false, m, " ")
          | 5 => press(false, m, "ArrowLeft")
          | 6 => press(false, m, "ArrowRight")
          | 7 => press(false, m, "ArrowUp")
          | 8 => press(false, m, "ArrowDown")
          | 9 => press(false, m, "Home")
          | 10 => press(false, m, "End")
          | k => press(false, m, Int.to_string(k))
          };
        let try_key = (press, m, k) =>
          try((tap(press, m, k), false)) {
          | Action.Failure.Exception(Cant_destruct) when k == 1 || k == 11 => (
              m,
              true,
            )
          };
        let frame = m => {
          let press = frame(step, m);
          (ctrl, m, key) => press(~ctrl, m, key);
        };
        let drawn = frame(m);
        let describe = m => {
          let ((text, p, col), anchor, cell) = frame_position(m);
          Printf.sprintf(
            "%S cell %d at (%d,%d), goal %d, anchor %s",
            text,
            Option.value(cell, ~default=-1),
            p.row,
            p.col,
            Option.value(col, ~default=-1),
            Option.value_map(anchor, ~default="none", ~f=pt =>
              Printf.sprintf("(%d,%d)", pt.row, pt.col)
            ),
          );
        };
        List.foldi(
          keys,
          ~init=(m, m),
          ~f=(i, (together, separate), key) => {
            let before = together;
            let (together, left) = try_key(drawn, together, key);
            let (separate, right) = try_key(frame(separate), separate, key);
            QuickAndSlow.reach(compared);
            if (left && right) {
              QuickAndSlow.reach(refused);
            };
            if (!String.equal(U.text_of(before), U.text_of(together))) {
              QuickAndSlow.reach(changed);
            };
            if (!Bool.equal(left, right)) {
              QCheck.Test.fail_report("only one frame refused a deletion");
            };
            if (!
                  Poly.equal(
                    frame_position(together),
                    frame_position(separate),
                  )) {
              QCheck.Test.fail_reportf(
                "after key %d: %s in one frame, %s one by one",
                i + 1,
                describe(together),
                describe(separate),
              );
            };
            (together, separate);
          },
        )
        |> ignore;
      });
      true;
    },
  );
};

let main = a => Page.Update.Editors(Scratch(CellAction(MainEditor(a))));
let edit_rows = (ids, op) => main(Perform(EditEntries(ids, op)));

let crossing = () =>
  with_slide(
    "module M = {let x = 1; let y = 2} in let a = 3 in let b = 4 in 0",
    (step, m, rows) => {
    let md = List.hd_exn(rows);
    let body = Option.value_exn(md.body);
    let x = List.hd_exn(md.children).id;
    let y = List.last_exn(md.children).id;
    let a = List.nth_exn(rows, 1).id;
    let b = List.nth_exn(rows, 2).id;
    let opened = step(step(m, act(Open(b))), act(Open(a)));
    let moved = step(opened, edit_rows([a], Move(Before(md.id))));
    assert_ids("open in source order", [a, b], ids(moved));
    let into = step(opened, edit_rows([a, b], Move(Into(md.id))));
    assert_ids("moved under the module", [md.id], ids(into));
    let back = step(into, Globals(Undo));
    check(string, "undo group", U.text_of(m), U.text_of(back));
    List.iter([a, b], ~f=i =>
      check(
        bool,
        "open again",
        true,
        List.mem(ids(back), i, ~equal=Id.equal),
      )
    );
    let zoom = step(m, act(Zoom(body)));
    let only_y = step(zoom, act(Open(y)));
    let elsewhere = step(only_y, edit_rows([a], Move(After(b))));
    assert_ids("unrelated move", [y], ids(elsewhere));
    assert_ids(
      "undo unrelated move",
      [y],
      ids(step(elsewhere, Globals(Undo))),
    );
    let members = step(only_y, act(Open(x)));
    assert_ids(
      "open outside zoom",
      [a],
      ids(step(members, act(Open(a)))),
    );
    let keeps = (m, chosen, op) => {
      let changed = step(m, edit_rows(chosen, op));
      check(
        bool,
        "program changed",
        false,
        String.equal(U.text_of(m), U.text_of(changed)),
      );
      check(bool, "still zoomed", true, inside(body, changed));
      check(
        bool,
        "neighbour stays open",
        true,
        List.mem(ids(changed), y, ~equal=Id.equal),
      );
      let restored = step(changed, Globals(Undo));
      check(string, "undo", U.text_of(m), U.text_of(restored));
      check(bool, "undo in zoom", true, inside(body, restored));
      assert_ids("visible again", [x, y], ids(restored));
      changed;
    };
    ignore(keeps(members, [x], Move(After(y))));
    ignore(keeps(members, [x], Duplicate));
    ignore(keeps(members, [x], Delete));
    ignore(keeps(members, [a], Move(After(b))));
    ignore(keeps(members, [md.id], Move(After(b))));
    ignore(keeps(members, [md.id], Duplicate));
    let out = keeps(members, [x], Move(After(md.id)));
    assert_ids("no stale copy", [y], ids(out));
    let emptied = step(out, edit_rows([y], Delete));
    check(bool, "empty zoom", true, inside(body, emptied));
    let restored = step(emptied, Globals(Undo));
    assert_ids("last member restored", [y], ids(restored));
    let gone = step(members, edit_rows([md.id], Delete));
    check(bool, "deleted zoom", false, inside(body, gone));
    let back = step(gone, Globals(Undo));
    check(string, "module restored", U.text_of(members), U.text_of(back));
    check(bool, "undo keeps current view", false, inside(body, back));
  });

/* The caret of a row edit and of its undo is outside the zoom. */
let edit_outside = () =>
  with_slide(
    "module M = {let x = 1; let y = 2} in let a = 3 in 0", (step, m, rows) => {
    let md = List.hd_exn(rows);
    let x = List.hd_exn(md.children).id;
    let y = List.last_exn(md.children).id;
    let a = List.nth_exn(rows, 1).id;
    let zoom = step(m, act(Zoom(Option.value_exn(md.body))));
    let only_y = step(zoom, act(Open(y)));
    let moved = step(only_y, edit_rows([a], Move(Before(md.id))));
    assert_ids("the active member stays", [y], ids(moved));
    assert_ids("also on undo", [y], ids(step(moved, Globals(Undo))));
    let both = step(only_y, act(Open(x)));
    assert_ids(
      "all that are open",
      [x, y],
      ids(step(both, edit_rows([a], Move(Before(md.id))))),
    );
    /* This undo has its caret at the end of the program. */
    let typed =
      step(
        step(m, main(Perform(Move(End)))),
        main(Perform(Insert("7"))),
      );
    let later =
      step(
        step(typed, act(Zoom(Option.value_exn(md.body)))),
        act(Open(y)),
      );
    let undone = step(later, Globals(Undo));
    check(string, "undone", U.text_of(m), U.text_of(undone));
    assert_ids("undo of an edit before the zoom", [y], ids(undone));
    let cleared = step(only_y, edit_rows([x, y], Delete));
    assert_ids(
      "the same member after emptying",
      [y],
      ids(step(cleared, Globals(Undo))),
    );
    assert_ids(
      "Open leaves the zoom",
      [a],
      ids(step(only_y, act(Open(a)))),
    );
  });

/* An edit of the program from outside its cells: the assistant's tools
   and its restored versions leave the caret elsewhere. */
let assistant = () =>
  with_slide("let a = 1 in module M = {let x = a} in 0", (step, m, rows) => {
    let body = Option.value_exn(List.nth_exn(rows, 1).body);
    let zoom = step(m, act(Zoom(body)));
    let (seg, _) =
      CorpusUtil.edit_token(
        ~keep_id=true,
        ~needle="1",
        ~repl="2",
        editor(m).editor.syntax.segment,
      );
    let load = AgentUpdate.Action.LoadSegmentIntoEditor(seg);
    let edited = step(zoom, Editors(Scratch(AgentAction(load))));
    check(
      string,
      "edited",
      "let a = 2 in module M = {let x = a} in 0",
      U.text_of(edited),
    );
    check(bool, "still zoomed", true, inside(body, edited));
  });

/* A draft is shown exactly in the selected code editor. */
let fields = (opened: History.Model.t, focus) =>
  Web.CodeEditable.View.view(
    ~globals=opened.current.globals,
    ~signal=_ => Ui_effect.Ignore,
    ~edit_mode=
      Web.EditMode.Editable({
        inject: _ => Ui_effect.Ignore,
        escape: _ => Ui_effect.Ignore,
        take_focus: _ => Ui_effect.Ignore,
        focus,
      }),
    ~takes=_ => true,
    ~lines=true,
    ~shown=true,
    ~dynamics=Language.Dynamics.Map.empty,
    editor(opened),
  )
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> Virtual_dom_test_helpers.Node_helpers.select(~selector=".rename-field")
  |> List.length;

let rename_lifecycle = () =>
  with_slide("module M = { let x = 1 } in 2", (step, m, rows) => {
    let body = Option.value_exn(List.hd_exn(rows).body);
    /* Finish the initial page calculation before comparing zippers. */
    let m = step(m, Page.Update.Globals(ActiveEditor(Move(End))));
    let opened = step(m, main(RenameField(Open(None))));
    let field = Option.value_exn(editor(opened).rename);
    check(bool, "explanation only", true, Option.is_none(field.site));
    check(int, "selected field", 1, fields(opened, Some()));
    check(int, "unselected field", 0, fields(opened, None));
    let submitted =
      step(opened, main(RenameField(Submit(field, field.name))));
    check(
      bool,
      "Enter dismisses explanation",
      true,
      Option.is_none(editor(submitted).rename),
    );
    check(
      bool,
      "opening keeps the site",
      true,
      Poly.equal(site(m), site(opened)),
    );
    check(
      bool,
      "no edit",
      true,
      Poly.equal(zipper(opened), zipper(submitted)),
    );
    let cancelled = step(opened, main(RenameField(Cancel)));
    check(
      bool,
      "same as cancel",
      true,
      Poly.equal(zipper(cancelled), zipper(submitted)),
    );
    let zoomed = step(opened, act(Zoom(body)));
    check(
      bool,
      "Zoom dismisses draft",
      true,
      Option.is_none(editor(zoomed).rename),
    );
  });

/* Returning to the slide must not reopen a draft dismissed by navigation. */
let rename_slide = () =>
  with_slide("let x = 1 in x", (step, m, _) => {
    let original = U.scratchpad_of(m);
    let first =
      ScratchMode.Scratchpad.mk_code(
        ~name="Cells",
        ~editor=original.editor,
        (),
      );
    let editors =
      Editors.Model.Scratch({
        current: 0,
        scratchpads: [first, ScratchMode.Scratchpad.blank_code("Next")],
      });
    let m = {
      ...m,
      current: {
        ...m.current,
        editors,
      },
    };
    let m = step(m, Page.Update.Globals(ActiveEditor(Move(End))));
    let opened = step(m, main(RenameField(Open(None))));
    let draft = Option.value_exn(editor(opened).rename);
    check(string, "draft for x", "x", draft.name);
    let returned =
      step(step(opened, Test_SaveLeft.slide(1)), Test_SaveLeft.slide(0));
    check(
      bool,
      "draft closed",
      true,
      Option.is_none(editor(returned).rename),
    );
    check(string, "no edit", U.text_of(m), U.text_of(returned));
  });

let rename_use = () =>
  with_slide(
    "let a = 1 in module M = {let x = a; let y = a} in a", (step, m, rows) => {
    let md = List.nth_exn(rows, 1);
    let body = Option.value_exn(md.body);
    let x = List.hd_exn(md.children).id;
    let m = step(step(m, act(Zoom(body))), act(Open(x)));
    let m = step(m, act(In(x, point(0, 8))));
    let field = a => act(In(x, RenameField(a)));
    let opened = step(m, field(Open(None)));
    let draft = Option.value_exn(editor(opened).rename);
    check(string, "outer binding", "a", draft.name);
    let refused = step(opened, field(Submit(draft, "let")));
    check(
      bool,
      "editable refusal keeps the draft",
      true,
      Option.exists(editor(refused).rename, ~f=f => Option.is_some(f.error)),
    );
    let left = step(refused, act(ZoomOut));
    check(
      bool,
      "leaving drops the draft",
      true,
      Option.is_none(editor(left).rename),
    );
    let changed = step(opened, field(Submit(draft, "n")));
    check(
      string,
      "also closed uses",
      "let n = 1 in module M = {let x = n; let y = n} in n",
      U.text_of(changed),
    );
    assert_ids("no new cells", [x], ids(changed));
    check(bool, "same module", true, inside(body, changed));
    let (_, before, _) = site(m);
    let (_, after, _) = site(changed);
    check(bool, "same position", true, Poly.equal(before, after));
    check(
      string,
      "one undo",
      U.text_of(m),
      U.text_of(step(changed, Globals(Undo))),
    );
  });

let scope = m => {
  let z = zipper(m);
  switch (stack(m).zoom) {
  | None => (Sort.Exp, z)
  | Some(id) => (Sort.Mod, fst(Option.value_exn(Program.within(id, z))))
  };
};
/* Compare the whole pane, including its last piece. One initial
   newline may be shown by the border and the end hole can be local. */
let pane_ids = (~first, ~borders, id, local: CodeEditable.Model.t, raw) => {
  let shown = local.editor.syntax.segment;
  let shown =
    Program.has_padding(id, shown) ? List.drop_last_exn(shown) : shown;
  if (Segment.same_pieces(raw, shown)) {
    Segment.ids(shown);
  } else {
    switch (raw) {
    | [br, ...rest]
        when
          !first
          && Piece.is_linebreak(br)
          && Segment.same_pieces(rest, shown) =>
      Segment.ids(borders ? raw : shown)
    | _ =>
      QCheck.Test.fail_reportf(
        "pane %s shows %s instead of %s",
        Id.str8(id),
        CorpusUtil.text_of(shown),
        CorpusUtil.text_of(raw),
      )
    };
  };
};

/* What is actually shown must cover each open cut, in order. */
let visible = (~borders=true, m) => {
  let s = stack(m);
  let (root, z) = scope(m);
  let pieces =
    switch (s.panes) {
    | [] => Segment.ids(editor(m).editor.syntax.segment)
    | [(id, local)] when inside(id, m) =>
      pane_ids(~first=true, ~borders, id, local, Zipper.unselect_and_zip(z))
    | _ =>
      let expected =
        Program.divide(~root, ~prefer=?List.hd(s.ids), Program.whole(z))
        |> Program.cells
        |> List.filter_mapi(~f=(i, c: Program.cell) =>
             List.mem(s.ids, c.id, ~equal=Id.equal) ? Some((i, c)) : None
           );
      List.map2_exn(
        expected,
        s.panes,
        ~f=((i, c: Program.cell), (id, local)) => {
          if (!Id.equal(c.id, id)) {
            QCheck.Test.fail_report("wrong open cells or order");
          };
          pane_ids(
            ~first=i == 0,
            ~borders,
            id,
            local,
            Zipper.unselect_and_zip(c.zipper),
          );
        },
      )
      |> List.concat;
    };
  Id.Set.of_list(pieces);
};

/* The horizontal space before a row belongs to its position. After
   a move that position can belong to a closed editor. No other
   former part of an editor may disappear on those grounds. */
let gap_of_closed_row = (changed, id) => {
  let (root, z) = scope(changed);
  Program.divide(~root, Program.whole(z))
  |> Program.cells
  |> List.exists(~f=(c: Program.cell) =>
       !List.mem(ids(changed), c.id, ~equal=Id.equal)
       && List.exists(
            fst(Segment.split_space_run(Zipper.zip(c.zipper))), ~f=p =>
            Id.equal(Piece.id(p), id)
          )
     );
};

/* Undo can move an item out of the module. Keeping the zoom means
   keeping every visible piece that still belongs to that scope. */
let hidden = (~undo, ~row=false, m, changed) => {
  let source =
    undo
      ? Zipper.unselect_and_zip(snd(scope(changed)))
      : editor(changed).editor.syntax.segment;
  let was = visible(~borders=false, m);
  let now = visible(changed);
  let old = Id.Set.of_list(Segment.ids(editor(m).editor.syntax.segment));
  List.find(Segment.ids(source), ~f=id =>
    (Id.Set.mem(was, id) || !undo && !Id.Set.mem(old, id))
    && !Id.Set.mem(now, id)
    && !(row && gap_of_closed_row(changed, id))
  );
};

/* When a row command closes a missing in, its former continuation
   may suddenly be a separate cell. It was already visible. */
let visible_after_row = duplicate => {
  let src = duplicate ? "let q = 7 in\n0" : "let b = 4 in\nlet q = 7 in\n0";
  with_slide(
    src,
    (step, m, rows) => {
      let q = List.nth_exn(rows, duplicate ? 0 : 1).id;
      let m = step(m, act(Open(q)));
      let m = step(m, act(Here(Perform(Move(End)))));
      let m = step(m, act(Here(Perform(Insert("7")))));
      let seen = editor(m).editor.syntax.segment;
      let token =
        List.find_exn(Segment.IDs.all(seen), ~f=id =>
          switch (Segment.find_ctx(seen, id)) {
          | Some((_, _, Tile(t))) => Tile.has_label(t, ["in7"])
          | _ => false
          }
        );
      check(bool, "in7 was visible", true, Id.Set.mem(visible(m), token));
      let op: EntryEdit.op =
        duplicate ? Duplicate : Move(Before(List.hd_exn(rows).id));
      let keeps = changed => {
        check(
          bool,
          "row command changed the text",
          false,
          String.equal(U.text_of(m), U.text_of(changed)),
        );
        check(
          bool,
          "in7 stays visible in " ++ U.text_of(changed),
          true,
          Id.Set.mem(visible(changed), token),
        );
      };
      let changed = step(m, edit_rows([q], op));
      keeps(changed);
      /* Loading the same edit through the assistant can place the
         caret in a different cell. */
      let load =
        AgentUpdate.Action.LoadSegmentIntoEditor(
          editor(changed).editor.syntax.segment,
        );
      keeps(step(m, Editors(Scratch(AgentAction(load)))));
    },
  );
};

let duplicate_last = () =>
  with_slide("module M = {x} in 0", (step, m, rows) => {
    let md = List.hd_exn(rows);
    let x = List.hd_exn(md.children).id;
    let opened =
      step(step(m, act(Zoom(Option.value_exn(md.body)))), act(Open(x)));
    let both = step(opened, edit_rows([x], Duplicate));
    check(int, "original and copy", 2, List.length(ids(both)));
    check(bool, "original in view", true, Id.Set.mem(visible(both), x));
    assert_ids("after undo", [x], ids(step(both, Globals(Undo))));
  });

let undo_out = () =>
  with_slide("let a = 1 in module M = {x} in 0", (step, m, rows) => {
    let a = List.hd_exn(rows).id;
    let md = List.nth_exn(rows, 1);
    let body = Option.value_exn(md.body);
    let x = List.hd_exn(md.children).id;
    let opened = step(step(m, act(Zoom(body))), act(Open(x)));
    let moved = step(opened, edit_rows([a], Move(Before(x))));
    check(bool, "moved into view", true, Id.Set.mem(visible(moved), a));
    let back = step(moved, Globals(Undo));
    check(string, "undo", U.text_of(m), U.text_of(back));
    check(bool, "still zoomed", true, inside(body, back));
    assert_ids("only the member is in view", [x], ids(back));
    check(
      bool,
      "visible pieces",
      true,
      Option.is_none(hidden(~undo=true, moved, back)),
    );
    check(
      bool,
      "visible on redo",
      true,
      Id.Set.mem(visible(step(back, Globals(Redo))), a),
    );
  });

/* A row command must make the same decision in both views, including
   the reason when neither editor can apply it. */
let row_decision = (before, whole, (left, right)) =>
  switch (left, right) {
  | (Ok(changed), Ok(control)) => (changed, control)
  | (Error(a), Error(b)) when EntryEdit.equal_refusal(a, b) => (
      before,
      whole,
    )
  | _ =>
    let answer = (
      fun
      | Ok(_) => "edited"
      | Error(why) => EntryEdit.describe(why)
    );
    QCheck.Test.fail_reportf(
      "row decision: cells %s, slide %s",
      answer(left),
      answer(right),
    );
  };

/* An F2 refusal must say why and leave the program, history and
   selection alone. Return the message before cancelling the field. */
let rename_row = (step, m, id, name) => {
  let opened = step(m, main(RenameField(Open(Some(id)))));
  let draft = Option.value_exn(editor(opened).rename);
  let edited = step(opened, main(RenameField(Submit(draft, name))));
  switch (editor(edited).rename) {
  | None => (edited, None)
  | Some(field) =>
    if (!Poly.equal(zipper(m), zipper(edited))
        || U.undo_len(m) != U.undo_len(edited)) {
      QCheck.Test.fail_report("refused rename changed the editor");
    };
    let why = Option.value_exn(field.error);
    if (String.is_empty(why)) {
      QCheck.Test.fail_report("empty refusal");
    };
    (step(edited, main(RenameField(Cancel))), Some(why));
  };
};

/* A new statement at the start of a module can change what an
   incremental read expects of the last member, even across a zoom. */
let last_member = () =>
  with_slide(
    "let a = 1 in module A = {let x=1;let y=2} in 0", (step, m, rows) => {
    let a = List.hd_exn(rows).id;
    let md = List.nth_exn(rows, 1);
    let x = List.hd_exn(md.children).id;
    let m = step(m, main(Perform(Move(Start))));
    let m = step(m, act(Zoom(Option.value_exn(md.body))));
    let m = step(m, act(Open(x)));
    let m = step(m, edit_rows([a], Duplicate));
    let (m, why) = rename_row(step, m, a, "fresh4");
    check(option(string), "renamed", None, why);
    let m = step(m, act(In(x, Perform(Insert("x")))));
    check(
      string,
      "written program",
      "let fresh4 = 1 in let a = 1 in module A = {x let x=1;let y=2} in 0",
      U.text_of(m),
    );
    let outline =
      Outline.build(Outline.create(), editor(m).editor.syntax.segment);
    check(
      string,
      "both definitions remain",
      "let fresh4, let a, module A [statement, let x, let y], result",
      OutlineHarness.show(outline),
    );
  });

/* The control has no cells. Address rows by source order because a
   duplicate mints different ids on each slide. Send character edits at
   the same absolute point, regardless of which view chose the point. */
let mixed = {
  let programs = F.item_programs(~root=Exp);
  let draw = F.edits_of(programs);
  let accepted = QuickAndSlow.aim(~minimum=1, "row edits accepted");
  let refused = QuickAndSlow.aim("row edits refused");
  let renames = QuickAndSlow.aim(~minimum=1, "renames accepted");
  let declined = QuickAndSlow.aim("renames refused");
  let steps = QuickAndSlow.aim(~minimum=120, "pane comparisons");
  let preserved = QuickAndSlow.aim(~minimum=1, "survivor checks");
  let edits = QuickAndSlow.aim(~minimum=1, "changed text");
  let no_action = QuickAndSlow.aim("unavailable actions");
  let rejected = QuickAndSlow.aim("paired key refusals");
  QuickAndSlow.law(
    ~aims=[
      accepted,
      refused,
      renames,
      declined,
      steps,
      preserved,
      edits,
      no_action,
      rejected,
    ],
    ~quick=1,
    ~count=120,
    "mixed edits agree with the slide and every visible cell is live",
    draw,
    ((i, n, ops)) => {
      let (src, prefix) =
        switch (n mod 4) {
        | 0 => (
            F.two_modules(~root=Exp),
            List.map([6, 7 + 16 * 2, 14 + 16 * 9, 0], ~f=i => `Draw(i)),
          )
        | 1 => (
            "let a = \nlet b = 4 in\na + b",
            [
              `Draw(7),
              `At(point(0, 8)),
              `Edit(Action.Insert("1")),
              `Edit(Insert(" ")),
              `Edit(Insert("i")),
              `Edit(Insert("n")),
              `Draw(0),
              `Redo,
            ],
          )
        | 2 when n mod 8 == 6 => (
            "let a = 3 in\nlet b = 4 in\na + b",
            [
              `Draw(7),
              `At(point(0, 12)),
              `Edit(Destruct(Local(Left, ByChar))),
              `Draw(0),
              `Redo,
            ],
          )
        | 2 => (
            "let a = 3 in\nlet b = 4 in\na + b",
            [
              `Draw(7 + 16 * 2),
              `Draw(7 + 16),
              `At(Perform(Move(End))),
              `Edit(Insert("\n")),
              `Edit(Paste("let q = 7 in")),
              `Draw(0),
              `Redo,
            ],
          )
        | _ => (programs[i], [])
        };
      /* The corpus includes unfinished programs which need the typing
         parser. Also draw compact brace pairs as pasted. */
      with_slide(
        ~typed=n mod 2 == 1,
        src,
        (step, initial, _) => {
          let outline = m =>
            Outline.build(Outline.create(), editor(m).editor.syntax.segment);
          let rows = m => OutlineHarness.flatten(outline(m));
          let paired_step = (m, here, w, there) => {
            let attempt = (m, key) =>
              try((step(m, key), None)) {
              | Action.Failure.Exception(why) => (m, Some(why))
              };
            let (m, left) = attempt(m, here);
            let (w, right) = attempt(w, there);
            switch (left, right) {
            | (None, None) => ()
            | (Some(Cant_destruct), Some(Cant_destruct))
            | (Some(Cant_move), Some(Cant_move)) =>
              QuickAndSlow.reach(rejected)
            | _ =>
              let why =
                Option.value_map(
                  ~default="applied",
                  ~f=Action.Failure.show,
                  _,
                );
              QCheck.Test.fail_reportf(
                "cell %s, slide %s",
                why(left),
                why(right),
              );
            };
            (m, w);
          };
          let rec walk = (m, w, k, ops) => {
            let (here, there) = (outline(m), outline(w));
            let left = OutlineHarness.show(here);
            let right = OutlineHarness.show(there);
            if (!String.equal(left, right)) {
              QCheck.Test.fail_reportf(
                "different outlines after step %d in %s\ncell %s\nwhole %s",
                k - 1,
                U.text_of(m),
                left,
                right,
              );
            };
            switch (ops) {
            | [] => ()
            | [draw, ...rest] =>
              let op =
                switch (draw) {
                | `Draw(i) => i
                | _ => (-1)
                };
              let fail = reason =>
                QCheck.Test.fail_reportf(
                  "%s at step %d (draw %d) of %s\ncells %s\nslide %s",
                  reason,
                  k,
                  op,
                  src,
                  U.text_of(m),
                  U.text_of(w),
                );
              let before = OutlineHarness.flatten(here);
              let paired =
                List.zip_exn(before, OutlineHarness.flatten(there));
              let pick = (xs, seed) =>
                List.nth_exn(xs, seed mod List.length(xs));
              let choice = op / 16;
              let each = f => (f(m, fst), f(w, snd));
              let view = action => (step(m, act(action)), w);
              let unavailable = () => {
                QuickAndSlow.reach(no_action);
                (m, w);
              };
              let type_at = (a: Action.t) => {
                let (_, p, _) = site(m);
                let control = step(w, main(point(p.row, p.col)));
                let a = CodeEditable.Update.Perform(a);
                let here =
                  switch (List.hd(stack(m).ids)) {
                  | None => main(a)
                  | Some(id) => act(In(id, a))
                  };
                paired_step(m, here, control, main(a));
              };
              let (changed, control) =
                try(
                  switch (op mod 16, paired) {
                  | ((-1), _) =>
                    switch (draw) {
                    | `At(a) => view(Here(a))
                    | `Edit(a) => type_at(a)
                    | `Redo => (
                        step(m, Globals(Redo)),
                        step(w, Globals(Redo)),
                      )
                    | `Draw(_) => assert(false)
                    }
                  | (0, _) when !List.is_empty(m.undo_stack) => (
                      step(m, Globals(Undo)),
                      step(w, Globals(Undo)),
                    )
                  | (0, _) => unavailable()
                  | (1, _) => view(ZoomOut)
                  | (2, _) when !List.is_empty(ids(m)) =>
                    view(Close(pick(ids(m), choice)))
                  | (2 | 3 | 4 | 5, _)
                  | (_, []) =>
                    type_at(Insert(choice mod 2 == 0 ? "7" : "x"))
                  | (6, _) =>
                    let bodies = List.filter_map(before, ~f=e => e.body);
                    List.is_empty(bodies)
                      ? unavailable() : view(Zoom(pick(bodies, choice)));
                  | (7 | 8, _) =>
                    /* A jump can accept a pending completion. */
                    let (a, b) = pick(paired, choice);
                    paired_step(
                      m,
                      act(Open(a.id)),
                      w,
                      main(Perform(Move(Goal(TileId(b.id))))),
                    );
                  | (9 | 10, _) =>
                    let target = pick(paired, choice);
                    let ((edited, left), (control, right)) =
                      each((m, get) =>
                        rename_row(
                          step,
                          m,
                          get(target).id,
                          "fresh" ++ Int.to_string(k),
                        )
                      );
                    if (!Option.equal(String.equal, left, right)) {
                      fail("different rename decisions");
                    };
                    QuickAndSlow.reach(
                      Option.is_none(left) ? renames : declined,
                    );
                    (edited, control);
                  | (tag, _) =>
                    let target = pick(paired, choice);
                    let dest = pick(paired, choice / List.length(paired));
                    let answers =
                      each((m, get) => {
                        let d = get(dest).id;
                        let op: EntryEdit.op =
                          switch (tag) {
                          | 11 => Delete
                          | 12 => Duplicate
                          | 13 => Move(Into(d))
                          | 14 => Move(After(d))
                          | _ => Move(Before(d))
                          };
                        let ids =
                          if (choice mod 3 == 1 && List.length(paired) > 1) {
                            [
                              /* Adjacent choices, including refused cuts across levels. */
                              get(target).id,
                              get(pick(paired, choice + 1)).id,
                            ];
                          } else {
                            [get(target).id];
                          };
                        try(Ok(step(m, edit_rows(ids, op)))) {
                        | Action.Failure.Exception(Entry_edit_failure(why)) =>
                          if (EntryEdit.equal_refusal(why, NotSiblings)
                              && List.length(ids) == 1) {
                            fail(
                              "a single row cannot have different parents",
                            );
                          };
                          Error(why);
                        };
                      });
                    QuickAndSlow.reach(
                      Result.is_ok(fst(answers)) ? accepted : refused,
                    );
                    row_decision(m, w, answers);
                  }
                ) {
                | exn => fail(Exn.to_string(exn))
                };
              if (!String.equal(U.text_of(changed), U.text_of(control))) {
                QCheck.Test.fail_reportf(
                  "step %d, draw %d in %s gives %s instead of %s",
                  k,
                  op,
                  src,
                  U.text_of(changed),
                  U.text_of(control),
                );
              };
              QuickAndSlow.reach(steps);
              if (!String.equal(U.text_of(m), U.text_of(changed))) {
                QuickAndSlow.reach(edits);
              };
              ignore(visible(changed));
              let tag = op mod 16;
              let stays = !List.mem([1, 2, 6, 7, 8], tag, ~equal=Int.equal);
              if (!List.is_empty(ids(m)) && stays) {
                /* Undo, redo and row commands can restore or duplicate a
                   closed row. Keep the survivors within the current scope. */
                QuickAndSlow.reach(preserved);
                let survivors =
                  tag == 0 || tag >= 9 || Poly.equal(draw, `Redo);
                Option.iter(
                  hidden(~undo=survivors, ~row=tag >= 11, m, changed), ~f=id =>
                  fail(
                    "hid a visible or inserted piece "
                    ++ Id.str8(id)
                    ++ " in "
                    ++ U.text_of(changed),
                  )
                );
              };
              if (!List.mem([1, 6, 7, 8], op mod 16, ~equal=Int.equal)) {
                Option.iter(stack(m).zoom, ~f=id =>
                  if (List.exists(rows(changed), ~f=e =>
                        Option.exists(e.body, ~f=Id.equal(id))
                      )
                      && !inside(id, changed)) {
                    fail("lost live zoom");
                  }
                );
                /* What was open and is still an item of this level is
                   visible, if perhaps in the cell of an unfinished form
                   before it. Draw 2 closes a cell itself. */
                let level =
                  switch (stack(changed).zoom) {
                  | None =>
                    Outline.build(
                      Outline.create(),
                      editor(changed).editor.syntax.segment,
                    )
                  | Some(body) =>
                    List.find(rows(changed), ~f=e =>
                      Option.exists(e.body, ~f=Id.equal(body))
                    )
                    |> Option.value_map(~default=[], ~f=(e: Outline.entry) =>
                         e.children
                       )
                  };
                if (op
                    mod 16 != 2
                    && Option.equal(
                         Id.equal,
                         stack(m).zoom,
                         stack(changed).zoom,
                       )) {
                  List.iter(ids(m), ~f=id =>
                    if (List.exists(level, ~f=e => Id.equal(e.id, id))
                        && !
                             List.exists(
                               stack(changed).panes, ~f=((_, local)) =>
                               Option.is_some(
                                 Segment.find_ctx(
                                   local.editor.syntax.segment,
                                   id,
                                 ),
                               )
                             )) {
                      fail("closed a live cell");
                    }
                  );
                };
              };
              walk(changed, control, k + 1, rest);
            };
          };
          let ops = prefix @ List.map(ops, ~f=i => `Draw(i));
          /* Mount both editors before a first rename asks for binding info. */
          let initial = step(initial, main(Perform(Move(Start))));
          walk(initial, initial, 1, ops);
        },
      );
      true;
    },
  );
};

let clipboard = () =>
  with_slide("123", (step, m, rows) => {
    open Js_of_ocaml;
    let writes = ref([]);
    let write =
      Js.wrap_callback(text => writes := [Js.to_string(text), ...writes^]);
    let clipboard =
      Js.Unsafe.obj([|("writeText", Js.Unsafe.inject(write))|]);
    let m = step(m, act(Open(List.last_exn(rows).id)));
    let press = frame(step, m);
    FakePage.with_props(
      Js.Unsafe.get(Js.Unsafe.global, "navigator"),
      [("clipboard", Js.Unsafe.inject(clipboard))],
      () => {
        let all = press(~ctrl=true, m, "a");
        let copy = press(~ctrl=true, all, "c");
        check(list(string), "copy", ["123"], writes^);
        check(string, "unchanged", U.text_of(m), U.text_of(copy));
        let cut = press(~ctrl=true, copy, "x");
        check(list(string), "cut", ["123", "123"], writes^);
        check(string, "removed", "?", U.text_of(cut));
      },
    );
  });

let replace = () =>
  with_slide("module M = {let x = 1; let y = x} in M.y", (step, m, rows) => {
    let md = List.hd_exn(rows);
    let opened = step(m, act(Open(md.id)));
    let zoomed =
      step(
        step(m, act(Zoom(Option.value_exn(md.body)))),
        act(Open(List.hd_exn(md.children).id)),
      );
    let data =
      U.scratchpad_of(m).editor
      |> CellEditor.Model.persist
      |> CellEditor.Model.sexp_of_persistent
      |> Sexplib.Sexp.to_string;
    let whole = m => {
      assert_ids("no saved cells", [], stack(m).ids);
      assert_ids("no panes", [], ids(m));
      check(bool, "no zoom", true, Option.is_none(stack(m).zoom));
    };
    List.iter([opened, zoomed], ~f=before => {
      List.iter(
        [
          ScratchMode.Update.ResetCurrent,
          FinishImportScratchpad(Some(data)),
        ],
        ~f=a => {
          let after = step(before, Editors(Scratch(a)));
          whole(after);
          let restored = step(after, Globals(Undo));
          check(
            string,
            "previous program",
            U.text_of(before),
            U.text_of(restored),
          );
          whole(restored);
        },
      )
    });
  });

let activate = () =>
  with_slide("module M = {let x = 1} in M.x", (step, m, _) => {
    module H = Virtual_dom_test_helpers.Node_helpers;
    open Js_of_ocaml;
    Editors.Store.save(~autosave=false, m.current.editors);
    let m = step(m, Editors(SwitchMode(Config)));
    let m = step(m, MakeActive(Configuration(Cell(MainEditor))));
    let m = step(m, Editors(SwitchMode(Scratch)));
    let m = step(m, Globals(Set(ShowOutline(true))));
    let active = (m: History.Model.t) =>
      switch (m.current.selection) {
      | Scratch(Cell(MainEditor)) => true
      | _ => false
      };
    check(bool, "back from Configuration", false, active(m));
    let after = ref(m);
    let page =
      Page.View.main_view(
        ~get_log_and=_ => (),
        ~log_model={
          messages: [],
          is_playing: false,
          current_step: 0,
          total_steps: 0,
          show_details: false,
        },
        ~cursor=Cursor.empty,
        ~inject=Ui_effect.of_sync_fun(a => after := step(after^, a)),
        m.current,
      )
      |> Virtual_dom.Vdom.Node.div
      |> H.unsafe_convert_exn;
    let click = (label, zoom) => {
      after := m;
      H.select_first_exn(page, ~selector="[aria-label='" ++ label ++ "']")
      |> H.trigger(
           ~event_name="onclick",
           ~extra_fields=[
             (
               "stopPropagation",
               Js.Unsafe.inject(Js.wrap_callback(() => ())),
             ),
           ],
         );
      check(bool, label, true, active(after^));
      check(bool, "opened", true, !List.is_empty(ids(after^)));
      check(bool, "zoom", zoom, Option.is_some(stack(after^).zoom));
    };
    click("Open M as cell", false);
    click("Zoom into M", true);
  });

/* Read the same mounted outline before, during and after the offer. */
let outline_names = (control, m: History.Model.t) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let globals = m.current.globals;
  Web.OutlineControl.view(
    ~globals={
      ...globals,
      settings: {
        ...globals.settings,
        outline_visible: Some(true),
      },
    },
    ~problems=
      Haz3lcore.ProblemCollection.{
        checking: None,
        groups: [],
        counts: [],
      },
    ~zoom=_ => Ui_effect.Ignore,
    ~open_cell=_ => Ui_effect.Ignore,
    ~edit=_ => Ui_effect.Ignore,
    ~toggle=_ => Ui_effect.Ignore,
    U.scratchpad_of(m).editor,
    control,
  )
  |> H.unsafe_convert_exn
  |> H.select(~selector=".outline-name")
  |> List.map(~f=n => String.strip(H.inner_text(n)));
};

/* An offered binding becomes a row only on acceptance. */
let offered_rows = () =>
  with_slide("let x = 1 in 0", (step, m, _) => {
    let panel = lazy(Web.OutlineControl.create(~folded=[], ()));
    let key = (m, a) => step(m, Page.Update.Globals(ActiveEditor(a)));
    let at = key(m, Move(Start));
    let original = outline_names(panel, at);
    check(list(string), "original rows", ["x", "result"], original);
    let offered = key(at, Buffer(Set(LLM("let y = 2 in "))));
    check(
      bool,
      "live suggestion",
      true,
      Selection.non_empty_parsed_buffer(zipper(offered).selection),
    );
    check(list(string), "pending", original, outline_names(panel, offered));
    let accepted = key(offered, Buffer(Accept));
    let names = outline_names(panel, accepted);
    check(list(string), "accepted", ["y", "x", "result"], names);
    check(
      list(string),
      "cold",
      names,
      outline_names(
        lazy(Web.OutlineControl.create(~folded=[], ())),
        accepted,
      ),
    );
  });

let tests = (
  "Cell stack",
  [
    test_case(
      "outline edits and undo keep the current scope",
      `Slow,
      crossing,
    ),
    test_case("word and line deletes at hidden braces", `Quick, brace_edits),
    test_case(
      "line deletion starts at the visible edge",
      `Quick,
      shared_delete,
    ),
    test_case("line comment stays inside zoom", `Quick, shared_comment),
    test_case(
      "a comment on a selection up to both braces",
      `Quick,
      comment_range,
    ),
    test_case("a pending offer is not an outline edit", `Quick, offered_rows),
    test_case("the assistant's edits keep the zoom", `Quick, assistant),
    test_case("an edit outside the zoom", `Quick, edit_outside),
    test_case(
      "rename at a member use edits closed definitions",
      `Quick,
      rename_use,
    ),
    test_case(
      "a draft belongs to the selected editor",
      `Quick,
      rename_lifecycle,
    ),
    test_case("switching slides closes the draft", `Quick, rename_slide),
    test_case("zoom needs a module brace", `Quick, invalid_zoom),
    test_case("an unfinished brace offers no zoom", `Quick, unfinished),
    test_case(
      "backspace and delete stop before hidden braces",
      `Quick,
      edges,
    ),
    test_case("global Select All inside a zoom", `Quick, () =>
      command_zoom(_ => Page.Update.Globals(ActiveEditor(Select(All))))
    ),
    test_case("palette Select All inside a zoom", `Quick, () =>
      command_zoom(palette_select_all)
    ),
    test_case(
      "palette selection in a cell and after joining",
      `Quick,
      command_cell,
    ),
    test_case(
      "clear and refill, including a one-member cell",
      `Quick,
      empty_module,
    ),
    test_case("listener before the first selected frame", `Quick, first_key),
  ]
  @ one_frame
  @ mixed
  @ [
    test_case("undo moves a member out of the zoom", `Quick, undo_out),
    test_case(
      "duplicate the last statement in a zoom",
      `Quick,
      duplicate_last,
    ),
  ]
  @ within_law
  @ zoom_law
  @ reversal
  @ key_law
  @ [
    test_case(
      "active copy and open editors for scrolling",
      `Quick,
      scrolling,
    ),
    test_case(
      "a proof reserves its measured rows just once",
      `Quick,
      proof_height,
    ),
    test_case("zoom, edit a member, zoom out", `Quick, zoom),
    test_case(
      "zoom: nested, reload, F12 to outside",
      `Quick,
      leave_and_reload,
    ),
    test_case("edits, arrows, undo and reload", `Quick, page),
    test_case("arrow keys at the edges of an editor", `Quick, arrows),
    test_case("up and down keep to a column", `Quick, column),
    test_case("an action closes the context menu", `Quick, menu),
    test_case(
      "deferred menu and smart selection catch up whole statics",
      `Quick,
      deferred_queries,
    ),
    test_case("an unfinished in closes no editor", `Quick, swallowed),
    test_case("undo leaves open what is open", `Quick, undo_view),
    test_case("the log has what opens and closes", `Quick, logged),
    test_case("an import opens whole programs", `Quick, import),
    test_case("step into a closed function", `Quick, step_into),
    test_case("a type error and a jump across cells", `Quick, jump),
    test_case("select all and copy or cut in one frame", `Quick, clipboard),
    test_case("reset and import forget cells and zoom", `Quick, replace),
    test_case(
      "outline activates the program after Configuration",
      `Slow,
      activate,
    ),
  ]
  @ closer
  @ [
    test_case(
      "Right dismisses a completion in the whole editor",
      `Quick,
      dismiss,
    ),
    test_case("click leaves an unfinished suffix alone", `Quick, () =>
      leave_offer(false)
    ),
    test_case("zoom leaves an unfinished suffix alone", `Quick, () =>
      leave_offer(true)
    ),
    test_case("Backspace at the brace with an offer", `Quick, () =>
      edge_offer(Destruct(Local(Left, ByChar)))
    ),
    test_case("Delete at the brace with an offer", `Quick, () =>
      edge_offer(Destruct(Local(Right, ByChar)))
    ),
    test_case("Cut at the brace with an offer", `Quick, () =>
      edge_offer(Cut)
    ),
    test_case("a cell starts halfway along the line", `Quick, shared_line),
    test_case(
      "inserting a statement keeps later members",
      `Quick,
      last_member,
    ),
    test_case("duplicate reveals the continuation", `Quick, () =>
      visible_after_row(true)
    ),
    test_case("indentation of a shared line", `Quick, space_at_cut),
    test_case("move reveals the continuation", `Quick, () =>
      visible_after_row(false)
    ),
  ],
);
