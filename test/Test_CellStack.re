open Web;
open Haz3lcore;
open Alcotest;
module U = Test_Undo;

let with_slide = (~typed=false, src, run) =>
  Test_SaveLeft.with_clean_store(
    () =>
      U.with_stub_worker((~step, ~reply as _) => {
        let editor =
          (
            typed
              ? CorpusUtil.typed_zipper(src)
              : CorpusUtil.seg_of(src) |> Zipper.unzip
          )
          |> Editor.Model.mk(~root=Exp)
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
            Outline.create(),
            editor.editor.editor.syntax.segment,
          ),
        );
      }),
    (),
  );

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
let dispatch = (local, name) => {
  let key: Util.Key.t = {
    key: D(name),
    code: name,
    sys: PC,
    shift: Up,
    meta: Up,
    ctrl: Up,
    alt: Up,
  };
  CodeEditable.View.dispatch_key(~takes=_ => true, local, key);
};
let press = (step, m, name) => {
  let id = List.hd_exn(stack(m).ids);
  let local = List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal);
  switch (dispatch(local, name)) {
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
      whole.editor.statics.outdated,
    );
    check(
      bool,
      "statics deferred on pane",
      true,
      pane_of(s).statics.outdated,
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
      whole_move.editor.statics.outdated,
    );
    /* 1. Context menu catches up statics so statics-driven items appear. */
    let (s_menu, whole_menu) =
      CellStack.update(~settings, In(x, ContextMenu(Open)), s, whole).model;
    let local_menu = pane_of(s_menu);
    check(
      bool,
      "whole caught up for menu",
      false,
      whole_menu.editor.statics.outdated,
    );
    check(
      bool,
      "pane caught up for menu",
      false,
      local_menu.statics.outdated,
    );
    let items =
      ContextMenu.get_all_items(
        ~takes=CellEditor.Update.takes(Editable),
        ~info_map=local_menu.statics.info_map,
        ~elaborated=local_menu.statics.elaborated,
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
      whole2.editor.statics.outdated,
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
    assert_ids("both again", [x, y], ids(edit(cut, Insert("n"))));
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

/* Open a pair of definitions. Repeatedly invalidate and finish the
   first head. Navigation must reach the editor that disappeared. */
let reversal =
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    "repairing an in restores the open editors and their arrow handoff",
    QCheck.(pair(int_bound(9), int_bound(9))),
    ((a, b)) => {
      let line = (x, i) => "let " ++ x ++ " = " ++ Int.to_string(i) ++ " in";
      let left = line("x", a);
      with_slide(
        left ++ "\n" ++ line("y", b) ++ "\ny",
        (step, m, rows) => {
          let x = List.hd_exn(rows).id;
          let y = List.nth_exn(rows, 1).id;
          let start =
            step(
              step(step(m, act(Open(y))), act(Open(x))),
              act(In(x, point(0, String.length(left)))),
            );
          let restored = press(step, press(step, start, "Backspace"), "n");
          if (!String.equal(U.text_of(start), U.text_of(restored))
              || !List.equal(Id.equal, ids(start), ids(restored))) {
            QCheck.Test.fail_report(
              "the open editors or text changed after retyping n",
            );
          };
          if (!
                CellStack.active(
                  stack(press(step, restored, "ArrowRight")),
                  y,
                )) {
            QCheck.Test.fail_report(
              "right arrow did not enter the restored editor",
            );
          };
        },
      );
      true;
    },
  );
/* Use the same DOM keys in both editors. Coordinates in the comparison
   are always the whole slide's. Stop when a move would cross a cut,
   where the next *open* editor may be several definitions away. */
let key_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    "keys in the current copy agree with the whole editor until its edge",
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
      let (col, keys) =
        n mod 4 == 0 ? (3, [3, 8, 3, ...keys]) : (col, keys);
      with_slide(
        ~typed=true,
        src,
        (step, m, rows) => {
          /* CrashHandling leaves the editor in place for inapplicable
             actions, e.g. Backspace at the very start. */
          let step = (m, a) =>
            try(step(m, a)) {
            | Action.Failure.Exception(_) => m
            };
          let editor = m => U.scratchpad_of(m).editor.editor;
          let site = m => {
            let e = editor(m).editor;
            (
              U.text_of(m),
              Zipper.Caret.point(e.syntax.measured, e.state.zipper),
              e.state.col_target,
            );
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
              let id = List.hd_exn(stack(m).ids);

              let w =
                switch (dispatch(editor(w), name)) {
                | Action(a) => send(w, a)
                | Escape(_)
                | Ignore => w
                | Copy
                | Paste
                | Cut => fail("unexpected clipboard key")
                };
              let m = press(step, m, name);
              let caret = editor(w).editor.state.zipper;
              let edge =
                switch (
                  Program.active(
                    Program.divide(
                      ~root=Exp,
                      ~prefer=id,
                      Program.whole(caret),
                    ),
                  )
                ) {
                | None => true
                | Some(c) => !Id.equal(c.id, id)
                };
              if (!edge) {
                let active =
                  List.Assoc.find_exn(
                    stack(m).panes,
                    List.hd_exn(stack(m).ids),
                    ~equal=Id.equal,
                  );
                if (!Poly.equal(site(m), site(w))
                    || !
                         Option.equal(
                           Int.equal,
                           active.editor.state.col_target,
                           editor(w).editor.state.col_target,
                         )) {
                  QCheck.Test.fail_reportf(
                    "after %s in %s, cell [%s] whole [%s]",
                    name,
                    src,
                    U.text_of(m),
                    U.text_of(w),
                  );
                };
                walk(m, w, ks);
              };
            };
          switch (rows) {
          | [] => ()
          | [first, ..._] =>
            let open_ = step(m, act(Open(first.id)));
            let id = List.hd_exn(stack(open_).ids);
            let start = step(open_, act(In(id, point(0, col))));
            walk(start, step(start, act(Join)), keys);
          };
        },
      );
      true;
    },
  );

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

let tests = (
  "Cell stack",
  reversal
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
  ],
);
