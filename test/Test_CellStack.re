open Web;
open Haz3lcore;
open Alcotest;
module U = Test_Undo;
module Frames = Test_EditSequence;

/* The public page route and its real undo stack. Recompute types
   synchronously. Refusing a required action is a test failure. */
let step = (m, a) => Frames.finish(Frames.update(m, a));
let act = a => Page.Update.Editors(Scratch(Stack(a)));
let key = (m, a) => step(m, Globals(ActiveEditor(a)));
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
let click = (m, id, row, col) => step(m, act(In(id, point(row, col))));
let show = (m, id) => step(m, act(Open(id)));
let code = (m: History.Model.t) =>
  switch (m.current.editors) {
  | Scratch({ scratchpads: [{ kind: Code(c), _ }], _ })
  | Documentation({ scratchpads: [{ kind: Code(c), _ }], _ }) => c
  /* This fixture installs exactly one code slide in Scratch or Documentation.
     Any other page would compare against a different program. */
  | _ => fail("expected one program")
  };
let stack = m => code(m).stack;
let ids = m => List.map(stack(m).panes, ~f=fst);
let visible = (m, want) =>
  check(
    list(string),
    "open in source order",
    List.map(want, ~f=id => Id.to_string(id)),
    List.map(ids(m), ~f=id => Id.to_string(id)),
  );
let pane = (m, id) =>
  List.Assoc.find_exn(stack(m).panes, id, ~equal=Id.equal);
let editor = m => code(m).editor.editor;
let zipper = m => editor(m).editor.state.zipper;
let site = m => {
  let e = editor(m).editor;
  (
    Zipper.Caret.point(e.syntax.measured, e.state.zipper),
    e.state.col_target,
  );
};

let standalone = (~doc=false, ~assist=false, model) => {
  let globals = Globals.Model.init();
  let settings = {
    ...globals.settings,
    core: {
      ...globals.settings.core,
      assist,
      statics: true,
    },
  };
  let editor = CellEditor.Model.mk(model);
  let slide = ScratchMode.Scratchpad.mk_code(~name="Cells", ~editor, ());
  let deck: ScratchMode.Model.t = {
    scratchpads: [slide],
    current: 0,
  };
  let editors: Editors.Model.t = doc ? Documentation(deck) : Scratch(deck);
  let m: History.Model.t = {
    undo_stack: [],
    redo_stack: [],
    current: {
      globals: {
        ...globals,
        settings,
      },
      editors,
      explain_this: ExplainThisModel.init,
      selection: Editors.Selection.default_selection(editors),
    },
  };
  Frames.finish(Updated.return(m));
};
let page = (~root=Sort.Exp, ~doc=false, ~assist=false, source) =>
  standalone(~doc, ~assist, Editor.Model.mk(~root, Zipper.unzip(source)));
let with_slide = (~doc=false, ~assist=false, text, run) => {
  let source = OutlineHarness.seg(text);
  run(page(~doc, ~assist, source), Outline.build(Outline.create(), source));
};

let arrows = () =>
  with_slide("let x = 1 in\nlet y = x + 1 in\ny", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let at = click(show(show(m, y), x), x, 0, 12);
    List.iter(
      [Action.ByChar, ByToken, BySmart],
      ~f=by => {
        let next = key(at, Move(Local(Right, by)));
        check(bool, "across to y", true, CellStack.active(stack(next), y));
        check(
          int,
          "leading break is outside the pane",
          1,
          fst(site(next)).row,
        );
        let back = key(next, Move(Local(Left, by)));
        check(bool, "across to x", true, CellStack.active(stack(back), x));
        check(
          bool,
          "the same column",
          true,
          Poly.equal(site(at), site(back)),
        );
      },
    );
    let down = key(at, Move(Vertical(Down, ByChar)));
    check(int, "down retains column", 12, fst(site(down)).col);
    check(bool, "down to y", true, CellStack.active(stack(down), y));
  });
let jump = () =>
  List.iter([false, true], ~f=doc =>
    with_slide(
      ~doc,
      "let x = true in\nlet y = x + 1 in\ny",
      (m, rows) => {
        let x = List.hd_exn(rows).id;
        let y = List.nth_exn(rows, 1).id;
        let opened = show(m, y);
        visible(opened, [y]);
        check(
          bool,
          "typing in the context of x",
          false,
          List.is_empty(pane(opened, y).statics.error_ids),
        );
        let jumped =
          key(
            click(opened, y, 0, 9),
            Move(Goal(BindingSiteOfIndicatedVar)),
          );
        visible(jumped, [x, y]);
        check(
          bool,
          "F12 activates x",
          true,
          CellStack.active(stack(jumped), x),
        );
        let selected =
          key(
            click(jumped, x, 0, 8),
            Select(Resize(Local(Right, ByToken))),
          );
        let edited = key(selected, Insert("2"));
        check(
          string,
          "only true changed",
          "let x = 2 in\nlet y = x + 1 in\ny",
          U.text_of(edited),
        );
        check(
          int,
          "error disappears",
          0,
          List.length(editor(edited).statics.error_ids),
        );
      },
    )
  );
let undo = () =>
  with_slide("let x = 1 in\nlet y = x in\ny", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let edited = key(click(show(m, x), x, 0, 9), Insert("2"));
    let opened = show(edited, y);
    let prior = step(opened, Globals(Undo));
    check(string, "undo program", U.text_of(m), U.text_of(prior));
    visible(prior, [x, y]);
    let again = step(prior, Globals(Redo));
    check(string, "redo program", U.text_of(edited), U.text_of(again));
    visible(again, [x, y]);
    visible(step(step(opened, act(Join)), Globals(Undo)), []);
    let only = step(opened, act(Close(y)));
    visible(only, [x]);
    visible(step(only, act(Close(x))), []);
  });

/* Every open pane shows exactly its cut of the whole program, in
   order. Only its first newline can be supplied by the border. */
let pane_pieces =
    (
      ~root,
      ~borders,
      ~first,
      c: Program.cell,
      (id, local: CodeEditable.Model.t),
    ) => {
  if (!Sort.equal(root, local.editor.root)) {
    QCheck.Test.fail_reportf(
      "pane %s has root %s, expected %s",
      Id.str8(id),
      Sort.show(local.editor.root),
      Sort.show(root),
    );
  };
  let shown = local.editor.syntax.segment;
  let raw = Zipper.unselect_and_zip(c.zipper);
  let z = local.editor.state.zipper;
  if (!Id.equal(c.id, id)
      || !Poly.equal(Zipper.unselect_and_zip(z), shown)
      || !Poly.equal(c.zipper.refractors, z.refractors)) {
    QCheck.Test.fail_reportf(
      "pane %s has stale syntax, probes or position",
      Id.str8(id),
    );
  };
  if (Poly.equal(raw, shown)) {
    Segment.ids(shown);
  } else {
    switch (raw) {
    | [br, ...rest]
        when !first && Piece.is_linebreak(br) && Poly.equal(rest, shown) =>
      Segment.ids(borders ? raw : shown)
    | _ =>
      QCheck.Test.fail_reportf(
        "pane %s shows %s instead of %s",
        Id.str8(id),
        OutlineHarness.text(shown),
        OutlineHarness.text(raw),
      )
    };
  };
};

let cuts = (s: CellStack.t, e: Editor.t) => {
  let prefer = List.hd(s.ids);
  let z = e.state.zipper;
  switch (s.zoom) {
  | None => (Program.divide(~root=e.root, ~prefer?, z), Fn.id)
  | Some(id) =>
    let (body, restore) = Option.value_exn(Program.within(id, z));
    let p =
      CellStack.active(s, id) || List.is_empty(Zipper.zip(body))
        ? Program.single(id, body)
        : Program.divide(~root=Mod, ~prefer?, body);
    (p, restore);
  };
};
/* Projecting marks together must give each pane precisely the marks
   that the whole slide locates on a piece that pane draws. */
let displayed_marks = (w: CodeEditable.Model.t, p: CodeEditable.Model.t) => {
  let s = w.editor.syntax;
  let local = p.editor.syntax;
  let here = id =>
    Option.is_some(Measured.find_opt_by_id(id, local.measured));
  let expected =
    List.filter(~f=id =>
      Option.exists(
        ErrorSites.located(
          ~info_map=w.statics.info_map,
          ~measured=s.measured,
          id,
        ),
        ~f=here,
      )
    );
  let agrees = (all, some) => List.equal(Id.equal, expected(all), some);
  if (!(
        agrees(w.statics.error_ids, p.statics.error_ids)
        && agrees(w.statics.warning_ids, p.statics.warning_ids)
        && Poly.equal(
             List.filter(s.missing_shards, ~f=(t: Tile.t) => here(t.id)),
             local.missing_shards,
           )
        && Id.Map.equal(
             (==),
             Id.Map.filter_keys(s.refractor_rows, ~f=here),
             local.refractor_rows,
           )
      )) {
    QCheck.Test.fail_reportf(
      "wrong marks or drawers in %s",
      OutlineHarness.text(local.segment),
    );
  };
};
let displayed = (~borders, m) => {
  let s = stack(m);
  let (cuts, _) = cuts(s, editor(m).editor);
  let raw =
    Program.cells(cuts)
    |> List.filter_mapi(~f=(i, c: Program.cell) =>
         List.mem(s.ids, c.id, ~equal=Id.equal) ? Some((i, c)) : None
       );
  if (List.length(raw) != List.length(s.panes)
      || List.length(s.ids) != List.length(s.panes)) {
    QCheck.Test.fail_report("the open ids and displayed panes disagree");
  };
  if (List.is_empty(s.ids)) {
    Segment.ids(editor(m).editor.syntax.segment) |> Id.Set.of_list;
  } else {
    List.map2_exn(
      raw,
      s.panes,
      ~f=((i, c), pane) => {
        displayed_marks(editor(m), snd(pane));
        let root = Option.is_some(s.zoom) ? Sort.Mod : editor(m).editor.root;
        pane_pieces(~root, ~borders, ~first=i == 0, c, pane);
      },
    )
    |> List.concat
    |> Id.Set.of_list;
  };
};

/* Every formerly visible piece that survives anywhere, and every
   new piece of the displayed scope, must still be on screen. */
let contents = (m: History.Model.t) =>
  List.concat_map(stack(m).panes, ~f=((_, pane)) =>
    MakeTerm.semantic_source(pane.editor.state.zipper)
  );
let retained = (before, after) => {
  let program = m => MakeTerm.semantic_source(zipper(m));
  /* Revealing a fold or undoing a comment also reveals pieces that
     must be on screen. Include the text that just reappeared. */
  let was = Id.Set.of_list(Segment.ids(program(before)));
  let visible = displayed(~borders=false, before);
  let now = displayed(~borders=true, after);
  let whole = program(after);
  let scope =
    switch (stack(after).zoom) {
    | None => whole
    | Some(id) =>
      switch (Segment.find_ctx(whole, id)) {
      | Some((_, _, Tile({ children, _ }))) => List.concat(children)
      | _ => QCheck.Test.fail_report("missing zoom body")
      }
    };
  let missing = (pieces, wanted) =>
    List.exists(Segment.ids(pieces), ~f=id =>
      wanted(id) && !Id.Set.mem(now, id)
    );
  if (missing(whole, Id.Set.mem(visible))
      || missing(scope, id => !Id.Set.mem(was, id))) {
    QCheck.Test.fail_reportf(
      "visible text before %s, now %s in %s",
      OutlineHarness.text(contents(before)),
      OutlineHarness.text(contents(after)),
      OutlineHarness.text(whole),
    );
  };
};

/* A border has no character. It never grants permission to edit
   the next definition or the newline represented by the border. */
let edge = (side, ()) =>
  with_slide("let x = 1 in\nlet y = 2 in\nx + y", (m, rows) => {
    let left = Util.Direction.equal(side, Left);
    let id = List.nth_exn(rows, left ? 1 : 0).id;
    let at = key(show(m, id), Move(left ? Start : End));
    let stop = a => {
      let next = key(at, a);
      check(string, Action.show(a), U.text_of(m), U.text_of(next));
      check(bool, "same caret", true, Poly.equal(site(at), site(next)));
      check(int, "no undo entry", U.undo_len(at), U.undo_len(next));
      visible(next, [id]);
    };
    List.iter([Action.ByChar, ByToken, BySmart], ~f=by =>
      stop(Destruct(Local(side, by)))
    );
    if (left) {
      stop(Cut);
      stop(Destruct(Line(Left)));
      stop(AdjustIndent(Left, AtBoundary));
    };
  });

let comment = () =>
  with_slide("let x = 1 in 0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let commented = key(show(m, x), ToggleLineComment);
    check(
      string,
      "the result is still code",
      "#let x = 1 in# 0",
      U.text_of(commented),
    );
    let unwrapped = step(commented, Globals(Undo));
    check(string, "undo the comment", U.text_of(m), U.text_of(unwrapped));
    retained(commented, unwrapped);
  });

/* Folding takes a whole term, including the continuation of a let. */
let fold_edge = () =>
  with_slide("let x = 1 in x", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let shown = show(m, x);
    let fold = Action.Project(SetIndicated(Specific(Fold)));
    let whole = key(key(m, Move(Start)), fold);
    check(
      bool,
      "the whole fold would take the result",
      true,
      String.is_substring(U.text_of(whole), ~substring="in x)"),
    );
    switch (Frames.update(shown, Globals(ActiveEditor(fold)))) {
    | exception (Action.Failure.Exception(Cant_project)) => ()
    | _ => fail("a fold crossed the border")
    };
    let one = key(click(shown, x, 0, 9), fold);
    check(
      string,
      "the operand fits",
      "let x = ^^fold(1) in x",
      U.text_of(one),
    );
  });

let prefix = () =>
  with_slide("let x = 1 in let y = 2 in x + y", (m, rows) => {
    let y = List.nth_exn(rows, 1).id;
    let at = key(show(m, y), Move(End));
    let erased = key(at, Destruct(Line(Left)));
    check(
      string,
      "erase y up to the pane border",
      "let x = 1 in x + y",
      U.text_of(erased),
    );
  });

let indented = () =>
  with_slide("module M = {\n  let x = 1;\n  let y = x\n} in M", (m, rows) => {
    let entry = List.hd_exn(rows);
    let y = List.nth_exn(entry.children, 1).id;
    let z = step(m, act(Zoom(Option.value_exn(entry.body))));
    let at = click(show(z, y), y, 0, 2);
    List.iter(
      [Action.ByChar, ByToken, BySmart],
      ~f=by => {
        let after = key(at, Destruct(Local(Left, by)));
        let indent =
          switch (by) {
          | ByToken => ""
          | ByChar
          | BySmart => " "
          };
        check(
          string,
          "stop at the border, even after spaces",
          "module M = {\n  let x = 1;\n" ++ indent ++ "let y = x\n} in M",
          U.text_of(after),
        );
      },
    );
  });

let split = () =>
  with_slide("let q = 7 in\n0", (m, rows) => {
    let q = List.hd_exn(rows).id;
    let typed = key(click(show(m, q), q, 0, 12), Insert("7"));
    let at = key(m, Move(Point(Util.Point.mk(~row=0, ~col=12), None)));
    let control = key(at, Insert("7"));
    check(string, "new continuation", U.text_of(control), U.text_of(typed));
    check(
      bool,
      "in7 on screen",
      true,
      String.is_substring(
        OutlineHarness.text(contents(typed)),
        ~substring="in7",
      ),
    );
    retained(show(m, q), typed);
    let again = key(typed, Destruct(Local(Left, ByChar)));
    check(
      string,
      "restore the delimiter",
      U.text_of(key(control, Destruct(Local(Left, ByChar)))),
      U.text_of(again),
    );
  });

let pending = () =>
  with_slide("let x = 1 + 2 in x", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let opened = click(show(m, x), x, 0, 9);
    let settings = opened.current.globals.settings;
    let edit =
      Frames.update(opened, Globals(ActiveEditor(Insert("0")))).model;
    let whole =
      CellEditor.Update.calculate(
        ~settings=settings.core,
        ~is_edited=true,
        ~statics_mode=Defer,
        ~queue_worker=None,
        ~stitch=Fn.id,
        code(edit).editor,
      );
    let panes = CellStack.refresh(stack(edit), whole);
    check(
      bool,
      "types pending",
      true,
      Option.is_some(whole.editor.statics.catch_up),
    );
    let current = (s, w) =>
      CellStack.update(
        ~settings,
        Here(Perform(Select(Term(Current)))),
        s,
        w,
      ).
        model;
    let (s, w) = current(panes, whole);
    let (s, w) = current(s, w);
    check(
      bool,
      "caught up on the whole program",
      true,
      Option.is_none(w.editor.statics.catch_up),
    );
    let selection =
      Option.value_exn(CellStack.current(s)).editor.state.zipper.selection;
    check(
      string,
      "second expansion",
      "10 + 2",
      OutlineHarness.text(selection.content),
    );
    let (s, w) =
      CellStack.update(~settings, Here(ContextMenu(Open)), panes, whole).
        model;
    check(
      bool,
      "menu caught up on the program",
      true,
      Option.is_none(w.editor.statics.catch_up),
    );
    check(
      bool,
      "menu on active pane",
      true,
      CodeEditable.Model.context_menu_is_open(
        Option.value_exn(CellStack.current(s)),
      ),
    );
  });
let dismiss = () =>
  with_slide(
    ~assist=true,
    "let x = 1 in\nlet y = 2 in 0",
    (m, rows) => {
      let x = List.hd_exn(rows).id;
      let at = key(m, Move(Point(Util.Point.mk(~row=0, ~col=12), None)));
      let joined = key(at, Destruct(Local(Right, ByChar)));
      let cut = click(show(joined, x), x, 0, 12);
      let offered = key(cut, Destruct(Local(Left, ByChar)));
      check(
        string,
        "suggested n",
        "n",
        OutlineHarness.text(zipper(offered).selection.content),
      );
      let z = zipper(offered);
      Test_Program.roundtrip(z, Program.divide(~root=Exp, z));
      retained(cut, offered);
      let whole = step(offered, act(Join));
      let after = key(offered, Move(Local(Right, ByChar)));
      let control = key(whole, Move(Local(Right, ByChar)));
      check(
        bool,
        "same move",
        true,
        Poly.equal(site(control), site(after)),
      );
      check(
        string,
        "unaccepted",
        "let x = 1 ilet y = 2 in 0",
        U.text_of(after),
      );
      check(int, "right moves one column", 12, fst(site(after)).col);
    },
  );

let reload = () =>
  Test_SaveLeft.with_clean_store(
    () =>
      with_slide("let x = 1 in\nlet y = x + 1 in\ny", (m, rows) => {
        let x = List.hd_exn(rows).id;
        let y = List.nth_exn(rows, 1).id;
        let save = (m: History.Model.t) =>
          Editors.Store.save(~autosave=false, m.current.editors);
        let load = () => Frames.finish(Updated.return(History.Model.load()));
        save(m);
        let file =
          ScratchMode.Persist.export_all(
            "scratch",
            ~default_names=["Cells"],
            ~default_current=0,
          );
        let both = show(show(m, y), x);
        save(both);
        let again = load();
        visible(again, [x, y]);
        check(
          bool,
          "active after loading",
          true,
          CellStack.active(stack(again), x),
        );
        let edit = key(click(again, x, 0, 9), Insert("2"));
        let before = step(edit, Globals(Undo));
        check(string, "undo after reload", U.text_of(m), U.text_of(before));
        let redo = step(before, Globals(Redo));
        let moved = key(key(redo, Move(End)), Move(Local(Right, ByChar)));
        check(
          bool,
          "arrow after redo",
          true,
          CellStack.active(stack(moved), y),
        );
        save(moved);
        let restored = load();
        visible(restored, [x, y]);
        check(
          bool,
          "last visited",
          true,
          CellStack.active(stack(restored), y),
        );
        check(
          string,
          "saved edit",
          "let x = 12 in\nlet y = x + 1 in\ny",
          U.text_of(restored),
        );
        ScratchMode.Persist.import_all("scratch", file);
        visible(load(), []);
      }),
    (),
  );

/* Keep the old key listeners through a click and the following keys. */
let frame = (~require_action=false, m) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let sent = ref([]);
  let current = ref(m.History.Model.current);
  let dispatch =
    Page.View.dispatch(
      ~current=Ui_effect.of_sync_fun(() => Some(current^), ()),
      ~inject=Ui_effect.of_sync_fun(a => sent := [a, ...sent^]),
    );
  let tree =
    ScratchMode.View.view(
      ~globals=m.History.Model.current.globals,
      ~signal=_ => Ui_effect.Ignore,
      ~inject=a => dispatch(Editors(Scratch(a))),
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selected=
        switch (m.current.selection) {
        | Scratch(s) => Some(s)
        | Exercises(_)
        | Tutorial(_)
        | Configuration(_)
        | Assistant => fail("no scratchpad")
        },
      switch (m.current.editors) {
      | Scratch(s) => s
      | Documentation(_)
      | Exercises(_)
      | Tutorial(_)
      | Config(_) => fail("no scratchpad")
      },
    )
    |> Virtual_dom.Vdom.Node.div
    |> H.unsafe_convert_exn;
  (~on=".current", ~ctrl=false, ~shift=false, ~menu=false, m, key) => {
    sent := [];
    current := m.History.Model.current;
    if (menu) {
      H.select(tree, ~selector=".named-menu-item")
      |> List.find_exn(~f=row =>
           String.is_prefix(H.inner_text(row), ~prefix=key)
         )
      |> H.trigger(
           ~event_name="onpointerdown",
           ~extra_fields=FakePage.key_fields(key),
         );
    } else {
      FakePage.keydown(
        ~ctrl,
        ~shift,
        H.select_first_exn(
          tree,
          ~selector=
            List.is_empty(ids(m))
              ? ".code-editor" : ".program-cell" ++ on ++ " .code-editor",
        ),
        key,
      );
    };
    if (require_action && List.is_empty(sent^)) {
      QCheck.Test.fail_reportf("no key listener handled %s", key);
    };
    List.fold(List.rev(sent^), ~init=m, ~f=step);
  };
};

/* Plain editing keys must dispatch an action. A clipboard listener can
   instead finish its work by writing straight to the clipboard. */
let press = (m, k) => {
  let send = frame(~require_action=true, m);
  send(m, k);
};

/* Up and down keep the requested column through a short line and
   across cells. Typing supplies a new one. */
let columns = "let f = fun x ->\n  x + 100000\n  + 2 in\nlet y = f(1) + 22222 in\ny";
let column = () =>
  with_slide(
    columns,
    (m, rows) => {
      let f = List.hd_exn(rows).id;
      let y = List.nth_exn(rows, 1).id;
      let both = show(show(m, y), f);
      let at = (m, id, row, col) => {
        let local = pane(m, id).editor;
        let p = Zipper.Caret.point(local.syntax.measured, local.state.zipper);
        check(bool, "current", true, CellStack.active(stack(m), id));
        check(pair(int, int), "local caret", (row, col), (p.row, p.col));
      };
      let edited = press(press(click(both, f, 0, 3), "ArrowDown"), "1");
      at(edited, f, 1, 4);
      at(press(edited, "ArrowDown"), f, 2, 4);
      let short = press(click(both, f, 1, 12), "ArrowDown");
      at(short, f, 2, 8);
      let down = press(short, "ArrowDown");
      at(down, y, 0, 12);
      at(press(press(down, "ArrowUp"), "ArrowUp"), f, 1, 12);
    },
  );

/* The caret and scroll origin belong to the current copy even if an
   intervening definition is closed. */
let scrolling = () =>
  with_slide("let x = 1 in\nlet y = x in\nlet z = y in\nz", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let z = List.nth_exn(rows, 2).id;
    let both = click(show(show(m, x), z), z, 0, 0);
    let check_copy = (m: History.Model.t, id) => {
      let editors = m.current.editors;
      let (key, active, open_) =
        Option.value_exn(Editors.Model.open_editors(editors));
      check(bool, "active copy", true, Id.equal(key, id));
      check(int, "displayed copies", 2, List.length(open_));
      check(
        bool,
        "measured syntax",
        true,
        phys_equal(active.editor.syntax, pane(m, id).editor.syntax),
      );
      Editors.Model.editor_key(editors);
    };
    let back = press(both, "ArrowLeft");
    check(
      bool,
      "new scroll baseline",
      false,
      String.equal(check_copy(both, z), check_copy(back, x)),
    );
    check(
      bool,
      "last editor",
      true,
      CellStack.active(
        stack(press(click(both, z, 0, 12), "ArrowRight")),
        z,
      ),
    );
  });

let logged = () =>
  with_slide("let x = 1 in\nlet y = x in\ny", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let send = (m, a) => {
      let change = Frames.update(m, act(a));
      check(bool, CellStack.show_action(a), true, change.logged);
      Frames.finish(change);
    };
    let both = click(send(send(m, Open(y)), Open(x)), x, 0, 12);
    let next = send(both, In(x, Perform(Move(Local(Right, ByChar)))));
    check(bool, "handoff", true, CellStack.active(stack(next), y));
    visible(send(next, Close(x)), [y]);
    visible(send(next, Join), []);
  });

let first_key = () =>
  with_slide("let x = 1 in\n0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let result = List.last_exn(rows).id;
    let both = show(click(show(m, x), x, 0, 9), result);
    let at = key(both, Select(All));
    let send = frame(at);
    let clicked = click(at, x, 0, 9);
    let left = send(~on=":not(.current)", clicked, "ArrowLeft");
    check(
      bool,
      "move after the click",
      true,
      CellStack.active(stack(left), x),
    );
    check(int, "use the clicked column", 8, fst(site(left)).col);
    let changed = send(~on=":not(.current)", clicked, "7");
    check(
      string,
      "a key before the next draw",
      "let x = 17 in\n0",
      U.text_of(changed),
    );
    let two = send(send(at, "2"), "3");
    check(
      string,
      "letters replace the result",
      "let x = 1 in\n23",
      U.text_of(two),
    );
    let again = send(send(two, "ArrowLeft"), "4");
    check(
      string,
      "using the new caret",
      "let x = 1 in\n243",
      U.text_of(again),
    );
    let next = send(send(~ctrl=true, two, "a"), "9");
    check(
      string,
      "only the result selected",
      "let x = 1 in\n9",
      U.text_of(next),
    );
  });

let across = () =>
  with_slide("let x = 1 in\n0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let result = List.last_exn(rows).id;
    let both = key(show(show(m, x), result), Move(Start));
    let send = frame(both);
    let left = send(click(both, result, 0, 1), "ArrowLeft");
    check(
      bool,
      "no handoff from an old edge",
      true,
      CellStack.active(stack(left), result),
    );
    check(int, "at the new left edge", 0, fst(site(left)).col);
    let at = click(both, x, 0, 12);
    let next = send(~on=":not(.current)", at, "ArrowRight");
    check(
      bool,
      "reached the result",
      true,
      CellStack.active(stack(next), result),
    );
    let typed = send(~on=":not(.current)", next, "7");
    check(
      string,
      "the key follows the caret",
      "let x = 1 in\n70",
      U.text_of(typed),
    );
  });
let mark = () =>
  with_slide("let x = 1 + true in\nlet y = 2 in 0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let at = click(show(m, x), x, 0, 11);
    let folded = key(at, Project(SetIndicated(Specific(Fold))));
    let both = show(folded, y);
    let errors = id => List.length(pane(both, id).statics.error_ids);
    check(
      int,
      "one error in the program",
      1,
      List.length(editor(both).statics.error_ids),
    );
    check(int, "one error inside the fold", 1, errors(x));
    check(int, "no error in y", 0, errors(y));
  });
let probe = () =>
  with_slide("let x = 1 in\nlet y = 2 in 0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let at = click(show(m, x), x, 0, 9);
    let menu = step(at, act(In(x, ContextMenu(Open))));
    let is_open = m => CodeEditable.Model.context_menu_is_open(pane(m, x));
    check(bool, "open", true, is_open(menu));
    let typed = step(menu, act(In(x, Perform(Insert("2")))));
    check(bool, "typing closes the menu", false, is_open(typed));
    let on = step(menu, act(In(x, Perform(Probe(ToggleManual)))));
    check(bool, "choice closes the menu", false, is_open(on));
    let manual = zipper(on).refractors.manuals;
    check(int, "one probe", 1, List.length(manual));
    let typed = key(click(show(on, y), y, 0, 9), Insert("7"));
    retained(on, typed);
    check(
      bool,
      "same manual probe",
      true,
      Poly.equal(manual, zipper(typed).refractors.manuals),
    );
    List.iter([Action.Probe(RemoveAll), Reparse], ~f=a =>
      check(
        bool,
        "replacing y keeps x's probe",
        true,
        Poly.equal(manual, zipper(key(typed, a)).refractors.manuals),
      )
    );
  });

/* Compare the pane with a direct click in the uncut program. Starting
   either way the edit must succeed and change its one written operand. */
let same_editor = (~past=([], []), label, source, whole, cell) => {
  let old = Id.Set.of_list(Segment.IDs.all(source));
  let (a, b, c, d) =
    Test_Program.observed(~past=fst(past), old, zipper(whole));
  let (e, f, g, h) =
    Test_Program.observed(~past=snd(past), old, zipper(cell));
  let differs = (x, y) => !Poly.equal(x, y);
  /* Equal text can hide a different partner for a closing brace. */
  let pieces = m => Test_TypingOrder.canonical_ids(Zipper.zip(zipper(m)));
  let field =
    if (differs(a, e)) {
      "program";
    } else if (differs(b, f)) {
      "caret or selection";
    } else if (differs(c, g)) {
      "piece ids";
    } else if (differs(d, h)) {
      "probes";
    } else if (differs(pieces(whole), pieces(cell))) {
      "piece structure";
    } else if (differs(site(whole), site(cell))) {
      "editor point or column";
    } else {
      "";
    };
  if (!String.is_empty(field)) {
    QCheck.Test.fail_reportf(
      "different %s (whole %s, cell %s) after %s\nwhole %s\ncell %s",
      field,
      Util.Point.show(fst(site(whole))),
      Util.Point.show(fst(site(cell))),
      label,
      OutlineHarness.text(Zipper.zip(zipper(whole))),
      OutlineHarness.text(Zipper.zip(zipper(cell))),
    );
  };
};

/* A call can lead out of the pane. It must open the function and
   record the same probes and pin as stepping in the full editor. */
let follow_call = (m, opened, tail) => {
  let call =
    Id.Map.to_alist(editor(m).statics.info_map)
    |> List.find_map(
         ~f=
           fun
           | (
               _,
               Language.Info.InfoExp({
                 user_term: { term: Ap(_), _ } as app,
                 _,
               }),
             ) =>
             Some(Language.Exp.rep_id(app))
           /* The fixture calls one function. Only an application can identify
              the call frame used for Step Into. */
           | _ => None,
       )
    |> Option.value_exn;
  let frame: Language.CallStack.frame = {
    id: call,
    name: Some("f"),
    fn_def_id: None,
  };
  let a: Action.t = Probe(StepInto([], frame));
  let expected = key(m, a);
  let actual = step(opened, act(In(tail, Perform(a))));
  same_editor("step into f", Zipper.zip(zipper(m)), expected, actual);
  check(
    bool,
    "call pinned",
    true,
    Poly.equal(
      zipper(actual).refractors.sample_focus.pinned_stack,
      Some([frame]),
    ),
  );
  actual;
};

let step_into = () =>
  with_slide("let f = fun x -> x + 1 in\nf(3)", (m, rows) => {
    let f = List.hd_exn(rows).id;
    let tail = List.last_exn(rows).id;
    let inside = follow_call(m, show(m, tail), tail);
    visible(inside, [f, tail]);
    check(
      bool,
      "focus the function",
      true,
      CellStack.active(stack(inside), f),
    );
  });

let required_edit = (source, whole, here, (anchor, focus, op)) => {
  let drag = m =>
    Fn.apply_n_times(
      ~n=abs(focus - anchor),
      m =>
        key(
          m,
          Select(Resize(Local(anchor < focus ? Right : Left, ByChar))),
        ),
      m,
    );
  let here = drag(here);
  let whole = drag(whole);
  same_editor("start of edit", source, whole, here);
  let a: Action.t = EditorPrograms.number_edit(focus, op);
  let expected = key(whole, a);
  let actual = key(here, a);
  same_editor(Action.show(a), source, expected, actual);
  retained(here, actual);
  if (String.equal(U.text_of(actual), U.text_of(whole))) {
    QCheck.Test.fail_reportf("unchanged after %s", Action.show(a));
  };
  let undo = m => step(m, Globals(Undo));
  let redo = m => step(m, Globals(Redo));
  let undone = undo(actual);
  let redone = redo(undone);
  same_editor("undo", source, whole, undone);
  same_editor("redo", source, expected, redone);
  (actual, undone, redone);
};

/* The result remains part of the program even with an unclosed tail. */
let targeted = ((members, above, below, (anchor, focus, op))) => {
  let gap = "let a = 1 in\n";
  let name =
    members
      ? "module B : { let y : Int } = { module C = { let y = " : "let y = ";
  let row = 1 + above mod 4;
  let end_ = members ? " } } in\n" : " in\n";
  let tail = below mod 3 == 0 ? "module M = { let a = " : "0";
  let src =
    String.concat(List.init(row, ~f=_ => gap))
    ++ name
    ++ "1234"
    ++ end_
    ++ tail;
  let source = OutlineHarness.seg(src);
  let m = page(source);
  let rows = Outline.build(Outline.create(), source);
  let id = List.nth_exn(rows, row).id;
  let col = String.length(name) + anchor;
  let opened = show(m, id);
  let whole =
    key(
      m,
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
  let here = click(opened, id, 0, col);
  ignore(required_edit(source, whole, here, (anchor, focus, op)));
  true;
};

let direct =
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "an edit and its undo and redo match the whole program at the same written site",
    QCheck.(
      quad(
        bool,
        int_bound(8),
        int_bound(8),
        EditorPrograms.number_selection,
      )
    ),
    targeted,
  );

/* Keep both refusals observable. In particular, a refused whole-program
   key does not excuse a different refusal in a pane. */
let tried = f =>
  switch (f()) {
  | exception Updated.InvalidAction => Error("invalid action")
  | exception (Action.Failure.Exception(e)) => Error(Action.Failure.show(e))
  | update => Ok(update)
  };
let attempt = (m, a) =>
  Result.map(tried(() => Frames.update(m, a)), ~f=u => Frames.finish(u));

/* A second slide starts with the same written pieces. It never opens a
   pane. Keep the intended address separately so that a bad placement
   cannot become the starting point of the next comparison. */
module Mixed = {
  type view = {
    plain: History.Model.t,
    zoom: option(Id.t),
    focus: option(Id.t),
  };
  let cut = v =>
    cuts(
      CellStack.restore(~zoom=?v.zoom, Option.to_list(v.focus)),
      editor(v.plain).editor,
    );

  let active = v => {
    let (p, _) = cut(v);
    Program.editor(p, Program.active(p));
  };

  /* The cut of the intended whole-program address tells us the local
     selection, including which side of a shared edge owns it. */
  let destination = (v, plain) => {
    let gone =
      Option.exists(v.zoom, ~f=id =>
        Option.is_none(Program.within(id, zipper(plain)))
      );
    let closed = {
      plain,
      zoom: None,
      focus: None,
    };
    if (gone || Option.is_none(v.focus)) {
      closed;
    } else {
      let v = {
        ...v,
        plain,
      };
      let (p, _) = cut(v);
      {
        ...v,
        focus: Some(Program.active(p).id),
      };
    };
  };

  /* The two runs can mint different ids. A new pane must start at
     the same piece, and an old pane must still have its own identity. */
  let position = (source, m, id) =>
    List.mem(Segment.IDs.all(source), id, ~equal=Id.equal)
      ? `Original(id)
      : `New(
          List.findi(Segment.IDs.all(Zipper.zip(zipper(m))), ~f=(_, p) =>
            Id.equal(p, id)
          )
          |> Option.map(~f=fst),
        );

  /* A header without its continuation need not parse on its own. Measure
     its written pieces afresh using the shapes from the control program. */
  let measured = (v, segment) => {
    let syntax = editor(v.plain).editor.syntax;
    Measured.of_segment(segment, syntax.shape_map, syntax.refractor_rows);
  };
  /* The same program point can lie on the edge of two different panes. */
  let focused = (label, source, v, actual) => {
    let s = stack(actual);
    let address = (m, focus) => Option.map(focus, ~f=position(source, m));
    if (!Option.equal(Id.equal, v.zoom, s.zoom)
        || !
             Poly.equal(
               address(v.plain, v.focus),
               address(actual, List.hd(s.ids)),
             )
        || !
             Poly.equal(
               actual.current.selection,
               Editors.Selection.Scratch(Cell(MainEditor)),
             )) {
      QCheck.Test.fail_reportf(
        "%s wanted pane %s, got %s in %s",
        label,
        Option.value_map(v.focus, ~f=Id.str8, ~default="none"),
        Option.value_map(List.hd(s.ids), ~f=Id.str8, ~default="none"),
        U.text_of(actual),
      );
    };
  };
  let local_caret = (label, v, actual) => {
    switch (v.focus, CellStack.current(stack(actual))) {
    | (None, None) => ()
    | (Some(_), Some(local)) =>
      let (z, segment, _) = active(v);
      let state = local.editor.state;
      if (!
            Poly.equal(
              Test_Program.endpoints(measured(v, segment), z),
              Test_Program.endpoints(
                local.editor.syntax.measured,
                state.zipper,
              ),
            )
          || !Poly.equal(state.col_target, snd(site(v.plain)))) {
        QCheck.Test.fail_reportf(
          "%s left a different caret or selection in the pane of %s",
          label,
          U.text_of(actual),
        );
      };
    | _ => QCheck.Test.fail_reportf("%s lost the focused editor", label)
    };
  };

  /* The program, editor focus and visible selection all agree. */
  let landed = (~past=?, label, source, v, actual) => {
    same_editor(~past?, label, source, v.plain, actual);
    focused(label, source, v, actual);
    local_caret(label, v, actual);
  };

  let relocated = (v, z, col_target) => {
    let model = Editor.Model.mk(~root=editor(v.plain).editor.root, z);
    standalone({
      ...model,
      state: {
        zipper: z,
        col_target,
      },
    });
  };
  /* Run the command on a fresh buffer cut out of the control program.
     Put the result at its own address, with no call to CellStack.update. */
  let in_view = (~settle=false, v, a) => {
    let w = editor(v.plain);
    let (p, restore) = cut(v);
    let (z, segment, border) = Program.editor(p, Program.active(p));
    let here = Id.Set.mem(Id.Set.of_list(Segment.ids(segment)));
    let syntax = w.editor.syntax;
    let local = {
      ...w.editor,
      root: Option.is_none(v.zoom) ? w.editor.root : Sort.Mod,
      syntax: {
        ...syntax,
        segment,
        measured: measured(v, segment),
        selection_ids: Selection.selection_ids(z.selection),
        refractor_rows: Id.Map.filter_keys(syntax.refractor_rows, ~f=here),
        missing_shards:
          List.filter(syntax.missing_shards, ~f=(t: Tile.t) => here(t.id)),
      },
      state: {
        ...w.editor.state,
        zipper: z,
      },
    };
    switch (
      Editor.Update.update(
        ~settings=v.plain.current.globals.settings.core,
        a,
        w.statics,
        w.dynamics,
        local,
      )
    ) {
    | Error(e) => Error(Action.Failure.show(e))
    | Ok(changed) =>
      let z =
        changed.state.zipper
        |> border
        |> Program.place(p)
        |> Option.value_exn
        |> restore;
      let z =
        settle && List.length(Program.cells(p)) > 1
          ? Settle.go(~root=w.editor.root, ~was=zipper(v.plain), z) : z;
      Ok(relocated(v, z, changed.state.col_target));
    };
  };

  /* An inner caret has a token even when a projector shares its column. */
  let edge = (z: Zipper.t, d) =>
    Selection.is_empty(z.selection)
    && Zipper.equal_caret(z.caret, Outer)
    && Option.is_none(Zipper.generalized_neighbor(d, z));
  let stops = (z, a: Action.t) =>
    switch (a) {
    | Destruct(Local(d, _) | Line(d)) => edge(z, d)
    | Cut => Selection.nothing_selected(z.selection)
    | AdjustIndent(_, AtBoundary) => edge(z, Left)
    | AdjustIndent(_, Always)
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Project(_)
    | Move(_)
    | Select(_)
    | Unselect
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Probe(_)
    | Format(_)
    | ToggleLineComment
    | Structural(_) => false
    };

  /* A fold must fit in the view even if its first token is visible. */
  let fits = (m, shown) => {
    let w = editor(m).editor;
    switch (
      Select.current_term(
        w.syntax.term_data,
        ~defs_exclude_bodies=false,
        ~case_rules=false,
        zipper(m),
      )
    ) {
    | None => true
    | Some(term) =>
      let visible = Segment.IDs.all(shown) |> Id.Set.of_list;
      List.for_all(
        Segment.IDs.all(term.selection.content),
        ~f=Id.Set.mem(visible),
      );
    };
  };

  /* Only the pane's selection or indicated token can be probed. Probe
     ranges still belong to terms of the original program. */
  let probe = (v, action) => {
    let w = editor(v.plain);
    let (p, restore) = cut(v);
    let (z, _, border) = Program.editor(p, Program.active(p));
    let changed =
      ProbePerform.go(~statics=w.statics, ~syntax=w.editor.syntax, action, z);
    let placed =
      changed |> border |> Program.place(p) |> Option.value_exn |> restore;
    Ok(relocated(v, placed, None));
  };

  let expected = (v, a: Action.t) => {
    let whole = () => attempt(v.plain, Globals(ActiveEditor(a)));
    if (Option.is_none(v.focus)) {
      whole();
    } else {
      let (z, shown, _) = active(v);
      switch (a) {
      | _ when stops(z, a) => Ok(v.plain)
      | Move(Goal(_)) => whole()
      | Move(_)
      | Select(_)
      | Unselect
      | Format(_)
      | AdjustIndent(_, Always)
      | ApplyCompletion(All | One(_)) => in_view(v, a)
      | ToggleLineComment => in_view(~settle=true, v, a)
      | Probe((ToggleManual | ToggleAuto) as which) => probe(v, which)
      | Project(SetIndicated(_))
          when Selection.is_empty(z.selection) && !fits(v.plain, shown) =>
        Error(Action.Failure.show(Cant_project))
      | AdjustIndent(_, AtBoundary)
      | ApplyCompletion(Next)
      | Probe(ToggleStatics | StepInto(_) | Pin(_) | RemoveAll)
      | Reparse
      | Buffer(_)
      | Paste(_)
      | Copy
      | Cut
      | Project(_)
      | Destruct(_)
      | Insert(_)
      | Put_down
      | Introduce
      | Structural(_) => whole()
      };
    };
  };

  /* The control starts with only the visited item open. After a key
     an item can stay closed only if all its pieces were hidden before. */
  let still_hidden = (v, hidden) =>
    switch (v.focus) {
    | None => Id.Set.empty
    | Some(id) =>
      let (p, _) = cut(v);
      Program.cells(p)
      |> List.concat_map(~f=(c: Program.cell) => {
           let ids = Segment.ids(Zipper.zip(c.zipper));
           !Id.equal(c.id, id) && List.for_all(ids, ~f=Id.Set.mem(hidden))
             ? ids : [];
         })
      |> Id.Set.of_list;
    };

  /* Project the requested local column onto the target line of the
     plain slide. Neighbours may share a line or be many lines apart. */
  let landing = (v, forward, pieces, col) => {
    let span = piece =>
      Measured.find_p(piece, editor(v.plain).editor.syntax.measured);
    let start = span(List.hd_exn(pieces)).origin;
    let last = span(List.last_exn(pieces)).last;
    let at = forward ? start : last;
    let target =
      switch (col) {
      | None => at
      | Some(n) =>
        let goal = n + (at.row == start.row ? start.col : 0);
        {
          ...at,
          col: at.row == last.row ? min(goal, last.col) : goal,
        };
      };
    let plain = key(v.plain, Move(Point(target, None)));
    Option.is_some(col) ? relocated(v, zipper(plain), col) : plain;
  };

  /* At a shared edge a change of pane can leave the point unchanged. */
  let across = (~col=?, v, hidden, d) => {
    let (p, _) = cut(v);
    let forward = Util.Direction.equal(d, Right);
    let cells = Program.cells(~keep=(id, _) => !Id.Set.mem(hidden, id), p);
    let ordered = forward ? cells : List.rev(cells);
    let at = Program.active(p).id;
    switch (
      List.drop_while(ordered, ~f=(c: Program.cell) => !Id.equal(c.id, at))
    ) {
    | [_, c, ..._] =>
      let (_, pieces, _) = Program.editor(p, c);
      Some({
        ...v,
        plain: landing(v, forward, pieces, col),
        focus: Some(c.id),
      });
    | [_] => Option.is_some(col) ? None : Some(v)
    | [] => QCheck.Test.fail_report("missing source pane")
    };
  };

  let handoff = (v, hidden, a: Action.t) =>
    switch (v.focus, a) {
    | (Some(_), Move(Local(d, _))) =>
      let (z, _, _) = active(v);
      edge(z, d) ? across(v, hidden, d) : None;
    | (Some(_), Move(Vertical(dir, ByChar))) =>
      let (z, segment, _) = active(v);
      let layout = measured(v, segment);
      let point = Zipper.Caret.point(layout, z);
      let col = Option.value(snd(site(v.plain)), ~default=point.col);
      switch (dir) {
      | Up
      | Down when !Selection.is_empty(z.selection) => None
      | Up when point.row == 0 => across(~col, v, hidden, Left)
      | Down when point.row + 1 == Measured.total_rows(layout) =>
        across(~col, v, hidden, Right)
      | Up
      | Down => None
      };
    | (None, _)
    | (
        Some(_),
        Move(
          Start | End | Line(_) | Point(_) | Goal(_) |
          Vertical(_, BySmart | ByToken),
        ) |
        Reparse |
        Buffer(_) |
        Paste(_) |
        Copy |
        Cut |
        Project(_) |
        Select(_) |
        Unselect |
        Destruct(_) |
        Insert(_) |
        Put_down |
        ApplyCompletion(_) |
        Introduce |
        Probe(_) |
        Format(_) |
        AdjustIndent(_) |
        ToggleLineComment |
        Structural(_),
      ) =>
      None
    };

  type state = {
    want: view,
    hidden: Id.Set.t,
    actual: History.Model.t,
    saved: option(view),
    past: (list(Id.t), list(Id.t)),
  };
  let initial = (~zoom=?, source, focus, plain, actual) => {
    let want =
      destination(
        {
          plain,
          zoom,
          focus: Some(focus),
        },
        plain,
      );
    landed("opening", source, want, actual);
    {
      want,
      actual,
      hidden: still_hidden(want, Id.Set.of_list(Segment.ids(source))),
      saved: None,
      past: ([], []),
    };
  };
  type counts = {
    accepted: QuickAndSlow.aim,
    changed: QuickAndSlow.aim,
    refused: QuickAndSlow.aim,
    moves: QuickAndSlow.aim,
    undos: QuickAndSlow.aim,
  };
  let counts = () => {
    accepted: QuickAndSlow.aim(~minimum=50, "accepted keys"),
    changed:
      QuickAndSlow.aim(~minimum=50, "keys changing the written program"),
    refused: QuickAndSlow.aim("paired refusals"),
    moves:
      QuickAndSlow.aim(
        ~minimum=1,
        "positions compared after moves or selections",
      ),
    undos: QuickAndSlow.aim(~minimum=1, "undo and redo"),
  };
  let aims = c => [c.accepted, c.changed, c.refused, c.moves, c.undos];
  let outcome =
    fun
    | Ok(m) => "accepted " ++ U.text_of(m)
    | Error(e) => e;

  let succeeded =
      (c, source, { want, actual, saved, past, hidden }, a, next, after) => {
    let label = Action.show(a);
    let plain = next.plain;
    let remember = (m, prior) =>
      Segment.IDs.all(Zipper.zip(zipper(m))) @ prior;
    let past = (
      remember(want.plain, fst(past)),
      remember(actual, snd(past)),
    );
    landed(~past, label, source, next, after);
    retained(actual, after);
    QuickAndSlow.reach(c.accepted);
    if (!String.equal(U.text_of(want.plain), U.text_of(plain))) {
      QuickAndSlow.reach(c.changed);
    };
    switch (a) {
    | Move(_)
    | Select(_)
    | Unselect => QuickAndSlow.reach(c.moves)
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Cut
    | Project(_)
    | Destruct(_)
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Structural(_) => ()
    };
    let historic = Action.is_historic(a) && !phys_equal(plain, want.plain);
    let saved = historic ? Some(want) : saved;
    {
      want: next,
      hidden: still_hidden(next, hidden),
      actual: after,
      saved,
      past,
    };
  };

  /* The border always accepts a stop. These actions need no operand and
     must succeed even if both editors otherwise give the same error. */
  let required = (v, a: Action.t) =>
    switch (a) {
    | Move(Start | End)
    | Select(All)
    | Unselect
    | AdjustIndent(_, Always)
    | Probe(_) => true
    | Move(_)
    | Select(_)
    | AdjustIndent(_, AtBoundary)
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Cut
    | Project(_)
    | Destruct(_)
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Format(_)
    | ToggleLineComment
    | Structural(_) =>
      Option.is_some(v.focus)
      && {
        let (z, _, _) = active(v);
        stops(z, a);
      }
    };

  /* Check both addresses after every action, including a refusal. */
  let advance =
      (
        ~send=(m, a) => attempt(m, Globals(ActiveEditor(a))),
        c,
        source,
        state,
        a,
      ) => {
    let { want, actual, past, _ } = state;
    let label = Action.show(a);
    let reference =
      switch (handoff(want, state.hidden, a)) {
      | Some(next) => Ok(next)
      | None => Result.map(expected(want, a), ~f=destination(want))
      };
    switch (reference, send(actual, a)) {
    | (Ok(next), Ok(after)) => succeeded(c, source, state, a, next, after)
    | (Error(x), Error(y)) when String.equal(x, y) && !required(want, a) =>
      QuickAndSlow.reach(c.refused);
      landed(~past, label, source, want, actual);
      state;
    | (expected, actual) =>
      QCheck.Test.fail_reportf(
        "expected %s, got %s for %s in %s",
        outcome(Result.map(expected, ~f=v => v.plain)),
        outcome(actual),
        label,
        U.text_of(want.plain),
      )
    };
  };

  /* History is checked against the snapshots immediately before the
     last undoable key and before undo. A visit is not an undo step. */
  let check_history = (c, source, { want, actual, saved, past, _ }) =>
    switch (saved) {
    | None =>
      if (!List.is_empty(actual.undo_stack)) {
        QCheck.Test.fail_report("an unexpected undo step");
      }
    | Some(old) =>
      let back = step(actual, Globals(Undo));
      let prior =
        Option.is_none(want.focus)
          ? {
            ...want,
            plain: old.plain,
          }
          : old;
      landed(~past, "undo", source, prior, back);
      retained(actual, back);
      let redo = step(back, Globals(Redo));
      landed(~past, "redo", source, want, redo);
      retained(back, redo);
      QuickAndSlow.reach(c.undos);
    };
};

/* Every key must reach the independent whole-program and pane addresses.
   Undo returns to the position before the last edit, redo to the last visit. */
let history = {
  let counts = Mixed.counts();
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~slow_cases=EditorPrograms.edits(~root=Exp, `Slow),
    ~aims=Mixed.aims(counts),
    "mixed keys in a pane keep the edit, both carets and the focused pane",
    EditorPrograms.edits(~root=Exp, `Quick),
    ((source, offset, actions)) => {
      let id =
        switch (Outline.build(Outline.create(), source)) {
        | [] =>
          Program.active(Program.divide(~root=Exp, zipper(page(source)))).
            id
        | rows => List.nth_exn(rows, offset mod List.length(rows)).id
        };
      let plain = key(page(source), Move(Goal(TileId(id))));
      let first = Mixed.initial(source, id, plain, show(page(source), id));
      let after =
        List.fold(
          [
            Action.Move(End),
            Move(Start),
            ...(offset mod 2 == 0 ? [Action.Move(Goal(TileId(id)))] : [])
               @ actions,
          ],
          ~init=first,
          ~f=Mixed.advance(counts, source),
        );
      Mixed.check_history(counts, source, after);
      true;
    },
  );
};

let key_cases = length => {
  let openers = [
    columns,
    "let a = 1 in\n\n#between#\nlet b = a in\nb",
    "let a = ^^slider(42) in\nlet b = ^^fold(a) in\nb",
    "module M = {\n  let a = 1\n  let b = 2\n} in M.b",
    ...Test_Program.fragments(~root=Exp),
  ];
  let names = [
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
  ];
  QCheck.(
    triple(
      oneof_list(openers),
      int_bound(16),
      list_size(Gen.int_range(1, length), oneof_list(names)),
    )
  )
  |> QCheck.set_print(((text, col, keys)) =>
       Printf.sprintf(
         "%s at %d with %s",
         text,
         col,
         String.concat(~sep=",", keys),
       )
     );
};

let rendered_key = (counts, source, state: Mixed.state, name) => {
  let send = (m, _) => tried(() => press(m, name));
  let k = Test_ArrowEscape.plain_key(name);
  switch (
    CodeEditable.Selection.handle_key_event(
      ~selection=(),
      editor(state.want.plain),
      k,
    )
  ) {
  | Some(Perform(a)) => Mixed.advance(~send, counts, source, state, a)
  | _ => QCheck.Test.fail_reportf("no editor action for %s", name)
  };
};

let first_click = (source, col) => {
  let id = List.hd_exn(Outline.build(Outline.create(), source)).id;
  /* A click exactly halfway across a projector rounds in the
     direction of travel. Start both visits at the same binding. */
  let at = key(page(source), Move(Goal(TileId(id))));
  let plain = key(at, Move(Point(Util.Point.mk(~row=0, ~col), None)));
  let here = click(show(page(source), id), id, 0, col);
  Mixed.initial(source, id, plain, here);
};

/* A key sent to the rendered editor must land where the same action
   does on the control slide, including at a pane's boundary. */
let key_law = {
  let c = Mixed.counts();
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    ~slow_cases=key_cases(8),
    ~aims=Mixed.aims(c),
    "keys in the rendered pane reach the control caret",
    key_cases(2),
    ((text, col, keys)) => {
      let source = OutlineHarness.seg(text);
      let first = first_click(source, col);
      let last = List.fold(keys, ~init=first, ~f=rendered_key(c, source));
      Mixed.check_history(c, source, last);
      true;
    },
  );
};

/* The typed lines supply the two addresses. None of the control moves
   ask the stack which definition the previous key reached. */
module Neighbours = {
  type t = {
    source: Segment.t,
    slide: History.Model.t,
    zoom: option(Id.t),
    x: Id.t,
    y: Id.t,
    header: int,
    width: int,
    newline: bool,
    ending: string,
    commented: string,
  };

  let open_both = (zoomed, newline, number) => {
    let header = zoomed ? "module M = {" : "";
    let ending = zoomed ? ";" : " in";
    let first = "let x = " ++ Int.to_string(number) ++ ending;
    let gap = newline ? "\n" : " ";
    let last = zoomed ? " let z = 0} in M.z" : " 0";
    let rest = gap ++ "let y = 5678" ++ ending ++ last;
    let source = OutlineHarness.seg(header ++ first ++ rest);
    let slide = page(source);
    let rows = Outline.build(Outline.create(), source);
    let entry = List.hd_exn(rows);
    let zoom = entry.body;
    let bindings = zoomed ? entry.children : rows;
    let x = List.hd_exn(bindings).id;
    let y = List.nth_exn(bindings, 1).id;
    let at =
      zoomed
        ? step(page(source), act(Zoom(Option.value_exn(zoom))))
        : page(source);
    let both = show(show(at, y), x);
    visible(both, [x, y]);
    (
      {
        source,
        slide,
        zoom,
        x,
        y,
        header: String.length(header),
        width: String.length(first),
        newline,
        ending,
        commented: header ++ "#" ++ first ++ "#" ++ rest,
      },
      both,
    );
  };

  let address = (t, id, col) =>
    Id.equal(id, t.x)
      ? Util.Point.mk(~row=0, ~col=t.header + col)
      : t.newline
          ? Util.Point.mk(~row=1, ~col)
          : Util.Point.mk(~row=0, ~col=t.header + t.width + col);

  let control = (t, id, col): Mixed.view => {
    plain: key(t.slide, Move(Point(address(t, id, col), None))),
    zoom: t.zoom,
    focus: Some(id),
  };
  let visit = (~vertical=false, t, label, id, col, actual) => {
    let v = control(t, id, col);
    let want =
      vertical
        ? {
          ...v,
          plain: Mixed.relocated(v, zipper(v.plain), Some(col)),
        }
        : v;
    Mixed.landed(label, t.source, want, actual);
    visible(actual, [t.x, t.y]);
    want;
  };

  /* A horizontal crossing keeps the side chosen at a shared column.
     Vertical crossings remember the column within the pane. */
  let cross = (t, both, by, col) => {
    let edge = key(both, Move(End));
    ignore(visit(t, "end", t.x, t.width, edge));
    let next = key(edge, Move(Local(Right, by)));
    let start = visit(t, "right", t.y, 0, next);
    List.iter(
      [Action.Destruct(Line(Left)), AdjustIndent(Left, AtBoundary)],
      ~f=a => {
        let stopped = key(next, a);
        Mixed.landed(Action.show(a), t.source, start, stopped);
        check(
          int,
          "no history at the edge",
          U.undo_len(next),
          U.undo_len(stopped),
        );
      },
    );
    let back = key(next, Move(Local(Left, by)));
    ignore(visit(t, "left", t.x, t.width, back));
    let at = click(back, t.y, 0, col);
    ignore(visit(t, "inactive click", t.y, col, at));
    let up = key(at, Move(Vertical(Up, ByChar)));
    ignore(visit(~vertical=true, t, "up", t.x, col, up));
    let down = key(up, Move(Vertical(Down, ByChar)));
    ignore(visit(~vertical=true, t, "down", t.y, col, down));
    down;
  };

  /* An edit explicitly addressed to the inactive pane uses its own caret. */
  let inactive = (t, m, col) => {
    let a = Action.Insert("9");
    let v = control(t, t.x, col);
    let after = step(m, act(In(t.x, Perform(a))));
    Mixed.landed(
      "inactive insertion",
      t.source,
      {
        ...v,
        plain: key(v.plain, a),
      },
      after,
    );
    retained(m, after);
  };

  /* A paste into the selected number must open every new definition. */
  let paste = (t, m, col) => {
    let select = m => key(m, Select(Term(Current)));
    let at = select(m);
    let v = control(t, t.y, col);
    let selected = {
      ...v,
      plain: select(v.plain),
    };
    Mixed.landed("select the number", t.source, selected, at);
    let a =
      Action.Paste(
        "5" ++ t.ending ++ "\nlet p = 6" ++ t.ending ++ "\nlet q = 7",
      );
    let want = Mixed.destination(selected, key(selected.plain, a));
    let pasted = key(at, a);
    Mixed.landed("paste", t.source, want, pasted);
    retained(at, pasted);
    let back = step(pasted, Globals(Undo));
    Mixed.landed("undo paste", t.source, selected, back);
    retained(pasted, back);
    let redone = step(back, Globals(Redo));
    Mixed.landed("redo paste", t.source, want, redone);
    retained(back, redone);
  };

  /* Erasing a pane's only line selects exactly that line in the
     whole program, even when the pane shares a row with its neighbours. */
  let erase = (t, m) => {
    let edge = key(m, Move(End));
    let width =
      (t.newline ? 0 : 1) + String.length("let y = 5678" ++ t.ending);
    let v = visit(t, "end of second pane", t.y, width, edge);
    let start = address(t, t.y, 0);
    let selected =
      key(v.plain, Select(Resize(Point(start, Some(ByChar)))));
    let plain = key(selected, Destruct(Local(Left, ByChar)));
    let erased = key(edge, Destruct(Line(Left)));
    Mixed.landed(
      "erase the line",
      t.source,
      Mixed.destination(v, plain),
      erased,
    );
    retained(edge, erased);
    let back = step(erased, Globals(Undo));
    Mixed.landed("restore the line", t.source, v, back);
    retained(erased, back);
  };

  /* A declaration hidden in a comment is new to the screen on undo. */
  let reveal = (t, both) => {
    let at = key(both, Move(Start));
    let v = visit(t, "start", t.x, 0, at);
    let hidden = key(at, ToggleLineComment);
    check(
      string,
      "comment only the first pane",
      t.commented,
      U.text_of(hidden),
    );
    switch (Mixed.expected(v, ToggleLineComment)) {
    | Ok(plain) =>
      Mixed.landed("comment", t.source, Mixed.destination(v, plain), hidden)
    | Error(e) =>
      QCheck.Test.fail_reportf("comment refused in the control: %s", e)
    };
    retained(at, hidden);
    let back = step(hidden, Globals(Undo));
    Mixed.landed("undo the comment", t.source, v, back);
    retained(hidden, back);
  };

  /* Both sides of a shared column and both sides of a hidden newline
     must land on the intended definition, even through an edit and undo. */
  let law =
    QuickAndSlow.law(
      ~quick=1,
      ~count=24,
      "crossings, paste and line edits keep the intended pane and position",
      QCheck.(triple(bool, int_range(1000, 9999), int_bound(2))),
      ((zoomed, n, i)) => {
        List.iter(
          [false, true],
          ~f=newline => {
            let (t, both) = open_both(zoomed, newline, n);
            let col = 10 + i mod 2;
            let by = List.nth_exn([Action.ByChar, BySmart, ByToken], i);
            let here = cross(t, both, by, col);
            inactive(t, here, col);
            paste(t, here, col);
            erase(t, here);
            reveal(t, both);
          },
        );
        true;
      },
    );
};

/* Completion still recognizes y after the n disappears. Keep both
   panes and their written text through the repair and arrow handoff. */
let restore_lines = (~first="1", ~second="x + 1", ()) => {
  let suffix = "\nlet y = " ++ second ++ " in\ny";
  let left = "let x = " ++ first ++ " i";
  with_slide(
    left ++ "n" ++ suffix,
    (m, rows) => {
      let x = List.hd_exn(rows).id;
      let y = List.nth_exn(rows, 1).id;
      let col = String.length(left) + 1;
      let both = click(show(show(m, y), x), x, 0, col);
      let plain = key(m, Move(Point(Util.Point.mk(~row=0, ~col), None)));
      let cut = press(both, "Backspace");
      check(string, "n was deleted", left ++ suffix, U.text_of(cut));
      same_editor(
        "unfinished in",
        Zipper.zip(zipper(m)),
        press(plain, "Backspace"),
        cut,
      );
      retained(both, cut);
      visible(cut, [x, y]);
      let only = step(cut, act(Close(x)));
      visible(only, [y]);
      visible(step(only, act(Close(y))), []);
      let fixed = press(cut, "n");
      check(string, "n restored", U.text_of(m), U.text_of(fixed));
      retained(cut, fixed);
      visible(fixed, [x, y]);
      let next = press(fixed, "ArrowRight");
      check(
        bool,
        "right enters restored pane",
        true,
        CellStack.active(stack(next), y),
      );
    },
  );
};

let reversal =
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    "repairing an in restores the open editors and their arrow handoff",
    QCheck.(pair(nat_small, nat_small)),
    ((a, b)) => {
      restore_lines(~first=Int.to_string(a), ~second=Int.to_string(b), ());
      true;
    },
  );

/* A pane key goes through the whole editor once. Count the work of
   reading and checking it in independently constructed programs. */
let work = f => {
  let counts = () => [
    TypingWork.total^,
    TypingWork.cut_checks^,
    Segment.tiles_remolded^,
    Segment.pieces_searched^,
    Reassociate.runs_cut^,
    Language.IdTagged.built^,
    Language.TypWalk.work^,
  ];
  let before = counts();
  let out = f();
  (out, List.map2_exn(counts(), before, ~f=(a, b) => a - b));
};
/* An open pane can save visits. It may not read, construct or
   check any more than the same key in an independently built slide. */
let per_key = (start, actions) =>
  List.fold_map(
    actions,
    ~init=start,
    ~f=(before, a) => {
      let (after, cost) = work(() => key(before, a));
      let z = zipper(after);
      let anchor =
        Zipper.selection_anchor_point(
          editor(after).editor.syntax.measured,
          z,
        );
      (
        after,
        (
          Action.show(a),
          (U.text_of(after), site(after), anchor, z.selection.mode),
          cost,
        ),
      );
    },
  )
  |> snd;
let no_extra_work = (name, whole, local) =>
  List.iter2_exn(
    whole,
    local,
    ~f=((a, expected, baseline), (_, actual, cost)) => {
      let label = name ++ " " ++ a;
      check(bool, label ++ " effect", true, Poly.equal(expected, actual));
      if (!List.for_all2_exn(cost, baseline, ~f=(<=))) {
        check(list(int), label ++ " work", baseline, cost);
      };
    },
  );
let offer_work = () => {
  let run = opened =>
    with_slide(
      ~assist=true,
      "let x = 1 in\nlet y = 2 in 0",
      (m, rows) => {
        let x = List.hd_exn(rows).id;
        let at = key(m, Move(Point(Util.Point.mk(~row=0, ~col=12), None)));
        let joined = key(at, Destruct(Local(Right, ByChar)));
        let site = opened ? click(show(joined, x), x, 0, 12) : joined;
        per_key(
          site,
          [Destruct(Local(Left, ByChar)), Move(Local(Right, ByChar))],
        );
      },
    );
  let whole = run(false);
  no_extra_work("a suggested n", whole, run(true));
};
let key_work = () => {
  let definition = i => "let x" ++ Int.to_string(i) ++ " = 1 in\n";
  let program = String.concat(List.init(41, ~f=definition)) ++ "x20";
  let run = panes =>
    with_slide(
      program,
      (m, rows) => {
        let site = List.nth_exn(rows, 20).id;
        let at =
          panes
            ? click(
                show(show(m, List.hd_exn(rows).id), site),
                site,
                0,
                11,
              )
            : key(m, Move(Point(Util.Point.mk(~row=20, ~col=11), None)));
        let (after, cost) = work(() => key(at, Insert("2")));
        check(
          bool,
          "edited the middle item",
          true,
          String.is_substring(U.text_of(after), ~substring="x20 = 12"),
        );
        cost;
      },
    );
  let whole = run(false);
  let cells = run(true);
  Stdio.printf(
    "cost %s\n",
    String.concat(~sep=",", List.map(whole, ~f=Int.to_string)),
  );
  check(
    list(int),
    "visits, checks, remolded, searched, joined, nodes, types",
    whole,
    cells,
  );
};
/* Opening a nested row targets its containing pane. Persist that
   pane once, even after visiting another row and closing it again. */
let nested_open = (text, ()) =>
  Test_SaveLeft.with_clean_store(
    () =>
      with_slide(
        text,
        (m, rows) => {
          let owner = List.hd_exn(rows);
          let nested = List.hd_exn(owner.children);
          let next = List.nth_exn(rows, 1).id;
          let opened = show(m, nested.id);
          visible(opened, [owner.id]);
          let back = step(show(opened, next), act(Close(next)));
          visible(back, [owner.id]);
          Editors.Store.save(~autosave=true, back.current.editors);
          let restored = stack(History.Model.load());
          List.iter([stack(opened), stack(back), restored], ~f=s =>
            check(
              list(string),
              "only a pane id",
              [Id.to_string(owner.id)],
              List.map(s.ids, ~f=id => Id.to_string(id)),
            )
          );
        },
      ),
    (),
  );

/* Replacing the first piece gives the pane a new id. Undo must restore
   the old identity, even if the restored caret is also the previous end. */
let undo_first = () =>
  with_slide("let x = 1 in x", (m, rows) => {
    let result = List.last_exn(rows).id;
    let at = key(show(m, result), Move(Start));
    let changed = key(at, Paste("1"));
    check(
      bool,
      "new first piece",
      false,
      CellStack.active(stack(changed), result),
    );
    let prior = step(changed, Globals(Undo));
    check(string, "restored", U.text_of(at), U.text_of(prior));
    check(bool, "same pane", true, CellStack.active(stack(prior), result));
    check(bool, "same site", true, Poly.equal(site(prior), site(at)));
    let redo = step(prior, Globals(Redo));
    check(
      bool,
      "pasted pane",
      true,
      CellStack.active(stack(redo), List.hd_exn(stack(changed).ids)),
    );
  });

/* RefractorShift only measures a pane when its drawer heights change. */
let drawer_heights = () =>
  with_slide("let x = 1 + 2 in\nlet y = 3 + 4 in\ny", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let both = show(show(m, x), y);
    let whole = code(both).editor;
    let drawers = heights => {
      let syntax =
        Test_RefractorShift.syntax_with(
          zipper(both),
          Id.Map.of_alist_exn(heights),
        );
      {
        ...whole,
        editor: {
          ...whole.editor,
          editor: {
            ...whole.editor.editor,
            syntax,
          },
        },
      };
    };
    let before = drawers([(x, 3), (y, 2)]);
    let initial = CellStack.refresh(stack(both), before);
    let local = (s: CellStack.t, id) =>
      List.Assoc.find_exn(s.panes, id, ~equal=Id.equal).editor.syntax;
    let check_pane = (id, s, heights) => {
      let syntax = local(s, id);
      let expected = Id.Map.of_alist_exn(heights);
      check(
        bool,
        "only the local heights",
        true,
        Id.Map.equal((==), expected, syntax.refractor_rows),
      );
      /* Measured gives its synthetic final newline a fresh id. */
      let positions = (layout: Measured.t) => (
        layout.rows,
        List.map(Segment.ids(syntax.segment), ~f=id =>
          Measured.find_opt_by_id(id, layout)
        ),
      );
      let fresh =
        Measured.of_segment(syntax.segment, syntax.shape_map, expected);
      check(
        bool,
        "same as a fresh layout",
        true,
        Poly.equal(positions(syntax.measured), positions(fresh)),
      );
      let old = local(initial, id).refractor_rows;
      check(
        bool,
        "map identity signals a height change",
        Id.Map.equal((==), old, expected),
        phys_equal(old, syntax.refractor_rows),
      );
    };
    List.iter(
      [
        (before, [(y, 2)]),
        (drawers([(x, 3), (y, 2)]), [(y, 2)]),
        (drawers([(x, 3), (y, 4)]), [(y, 4)]),
        (drawers([(x, 3)]), []),
      ],
      ~f=((w, expected)) => {
        let s = CellStack.refresh(initial, w);
        check_pane(x, s, [(x, 3)]);
        check_pane(y, s, expected);
      },
    );
  });

/* Simulate just navigator.clipboard. Use the real listeners on the old
   DOM node and finish every action in the live slide. */
let clipboard = (read, run) => {
  open Js_of_ocaml;
  let writes = ref([]);
  let write = text => writes := [Js.to_string(text), ...writes^];
  let restore =
    Js.Unsafe.fun_call(
      Js.Unsafe.pure_js_expr(
        {|(function (read,write) {
      const hadNavigator = "navigator" in globalThis;
      const nav = hadNavigator ? globalThis.navigator : (globalThis.navigator = {});
      const previous = Object.getOwnPropertyDescriptor(nav, "clipboard");
      const api = {writeText: write, readText: () => ({then: f => f(read)})};
      Object.defineProperty(nav, "clipboard", {value:api, configurable:true});
      return function () {
        if (previous) Object.defineProperty(nav, "clipboard", previous);
        else delete nav.clipboard;
        if (!hadNavigator) delete globalThis.navigator;
      };
    })|},
      ),
      [|
        Js.Unsafe.inject(Js.string(read)),
        Js.Unsafe.inject(Js.wrap_callback(write)),
      |],
    );
  let finally = () => ignore(Js.Unsafe.fun_call(restore, [||]));
  let result = Exn.protect(~finally, ~f=run);
  (result, List.rev(writes^));
};
let cross_to = (result, run) =>
  with_slide(
    "let x = 1 in\n" ++ result,
    (m, rows) => {
      let x = List.hd_exn(rows).id;
      let y = List.last_exn(rows).id;
      let at = click(show(show(m, y), x), x, 0, 12);
      let send = frame(at);
      let across = send(at, "ArrowRight");
      check(bool, "second pane", true, CellStack.active(stack(across), y));
      run(send, across);
    },
  );
let fast_cut = () =>
  cross_to("12", (send, at) => {
    let selected = send(~shift=true, at, "ArrowRight");
    let (after, writes) =
      clipboard("", () => {
        let copied = send(~ctrl=true, selected, "c");
        send(~ctrl=true, copied, "x");
      });
    check(string, "cut one character", "let x = 1 in\n2", U.text_of(after));
    check(list(string), "copied what was cut", ["1", "1"], writes);
  });
let fast_paste = () =>
  cross_to("\"ab\"", (send, at) => {
    let inside = send(at, "ArrowRight");
    let (after, _) = clipboard("  hi", () => send(~ctrl=true, inside, "v"));
    check(
      string,
      "kept spaces inside a string",
      "let x = 1 in\n\"  hiab\"",
      U.text_of(after),
    );
  });

/* Go through the page's actual controls and effects. A row's title or
   its highlight cannot tell us which pane will receive the next key. */
module H = Virtual_dom_test_helpers.Node_helpers;
let page_events = (m: History.Model.t, actions) => {
  /* Like the page, keep one dispatcher for rows reused on the next draw. */
  let sent = ref([]);
  let inject = Ui_effect.of_sync_fun(a => sent := [a, ...sent^]);
  List.fold(
    actions,
    ~init=m,
    ~f=(m, send) => {
      sent := [];
      let current = m.History.Model.current;
      let cursor =
        Page.Selection.get_cursor_info(
          ~inject,
          ~selection=current.selection,
          current,
        );
      let nodes =
        Page.View.main_view(
          ~get_log_and=_ => (),
          ~log_model=Frames.empty_log_model,
          ~inject,
          ~cursor,
          current,
        );
      send(H.unsafe_convert_exn(Virtual_dom.Vdom.Node.div(nodes)));
      if (List.is_empty(sent^)) {
        fail("the control sent no action");
      };
      List.fold(List.rev(sent^), ~init=m, ~f=step);
    },
  );
};
let outline = (m, actions) =>
  page_events(step(m, Globals(Set(ShowOutline(true)))), actions);
let page_button = (name, page) => {
  open Js_of_ocaml;
  let selector = "button[aria-label=\"" ++ name ++ "\"]";
  H.User_actions.click_on(
    H.select_first_exn(page, ~selector),
    ~extra_event_fields=[
      ("stopPropagation", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
    ],
  );
};
let open_row = name => page_button("Open " ++ name ++ " as cell");
let zoom_m = page_button("Zoom into M");
let jump_row = (name, page) => {
  let row =
    H.select(page, ~selector=".outline-row")
    |> List.find_exn(~f=row =>
         String.equal(
           H.inner_text(H.select_first_exn(row, ~selector=".outline-name")),
           name,
         )
       );
  H.User_actions.click_on(row);
};

/* Select all and copy (or cut) must see exactly the destination item,
   even if the previous pane ends at the very same caret position. */
let selected_pane = (~cut=false, m, text) => {
  let send = frame(m);
  let (after, copied) =
    clipboard("", () => {
      let selected = send(~ctrl=true, m, "a");
      send(~ctrl=true, selected, cut ? "x" : "c");
    });
  check(list(string), "whole destination pane", [text], copied);
  after;
};

/* A pane's keys are queued, so its listener can be older than the
   selection. Whether anything is selected is asked when they run. */
let queued_selection = () =>
  with_slide("let x = 12 in\n0", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let bare = click(show(m, x), x, 0, 9);
    let selected = key(bare, Select(All));
    let send = (drawn, m, k) => {
      let ctrl = List.mem(["a", "c", "x"], k, ~equal=String.equal);
      frame(drawn, ~ctrl, m, k);
    };
    let run = (drawn, keys) =>
      clipboard("", () => List.fold(keys, ~init=drawn, ~f=send(drawn)));
    let whole = "let x = 12 in";
    let (copied, text) = run(bare, ["a", "c"]);
    check(list(string), "select and copy", [whole], text);
    check(string, "copy keeps the code", U.text_of(m), U.text_of(copied));
    let (cut, text) = run(bare, ["a", "x"]);
    check(list(string), "select and cut", [whole], text);
    check(string, "cut deletes the pane's text", "\n0", U.text_of(cut));
    let (deleted, _) = run(bare, ["a", "Delete"]);
    check(string, "as Delete does", U.text_of(deleted), U.text_of(cut));
    let nothing = (name, drawn, before) =>
      List.iter(
        ["c", "x"],
        ~f=k => {
          let (after, text) = run(drawn, before @ [k]);
          let name = name ++ ", " ++ k;
          check(list(string), name ++ ": clipboard", [], text);
          check(
            string,
            name ++ ": code",
            U.text_of(drawn),
            U.text_of(after),
          );
          check(
            int,
            name ++ ": no undo entry",
            U.undo_len(drawn),
            U.undo_len(after),
          );
        },
      );
    nothing("bare caret", bare, []);
    nothing("selection dropped in the same frame", selected, ["ArrowLeft"]);
    let offered = key(click(bare, x, 0, 10), Buffer(Set(LLM("+3"))));
    check(
      bool,
      "suggestion",
      true,
      Selection.non_empty_parsed_buffer(zipper(offered).selection),
    );
    nothing("suggestion", offered, []);
    let disabled = m => {
      module H = Virtual_dom_test_helpers.Node_helpers;
      let { editor, statics, _ }: CodeEditable.Model.t = pane(m, x);
      ContextMenu.view(
        ~inject=_ => Ui_effect.Ignore,
        ~inject_menu=_ => Ui_effect.Ignore,
        ~syntax=editor.syntax,
        ~info_map=statics.info_map,
        ~elaborated=statics.elaborated,
        ~font_metrics=FontMetrics.init,
        ~model=ContextMenu.Model.opened,
        editor.state.zipper,
      )
      |> H.unsafe_convert_exn
      |> H.select(~selector=".disabled")
      |> List.length;
    };
    /* A row takes the selection that is live when it is clicked, also
       after the caret has left the pane that drew the menu. */
    let tail = List.last_exn(rows).id;
    let menu =
      step(
        key(show(show(m, tail), x), Select(All)),
        act(Here(ContextMenu(Open))),
      );
    let row = (~read="", live, k) =>
      clipboard(read, () => frame(menu, ~menu=true, live, k));
    let (copied_row, text) = row(menu, "Copy");
    check(list(string), "copy row: clipboard", [whole], text);
    check(
      bool,
      "copy row: closes menu",
      false,
      CodeEditable.Model.context_menu_is_open(pane(copied_row, x)),
    );
    let (cut, text) = row(menu, "Cut");
    check(list(string), "cut row: clipboard", [whole], text);
    check(string, "cut row: code", "\n0", U.text_of(cut));
    let left = click(menu, tail, 0, 0);
    List.iter(
      ["Cut", "Copy"],
      ~f=k => {
        let (after, text) = row(left, k);
        check(list(string), k ++ " in another pane: clipboard", [], text);
        check(
          string,
          k ++ " in another pane: code",
          U.text_of(m),
          U.text_of(after),
        );
        check(
          bool,
          k ++ " in another pane: keeps active pane",
          true,
          CellStack.active(stack(after), tail),
        );
      },
    );
    let (pasted, _) = row(~read="9", left, "Paste");
    check(
      string,
      "paste in another pane: code",
      "let x = 12 in\n90",
      U.text_of(pasted),
    );
    check(
      bool,
      "paste in another pane: keeps active pane",
      true,
      CellStack.active(stack(pasted), tail),
    );
    /* Paste prepares the clipboard against the live caret, so leading
       whitespace is kept when the caret moved into a string literal. */
    with_slide("let x = 12 in\n\"ab\"", (m, rows) => {
      let x = List.hd_exn(rows).id;
      let tail = List.last_exn(rows).id;
      let menu =
        step(
          key(show(show(m, tail), x), Select(All)),
          act(Here(ContextMenu(Open))),
        );
      let in_string = click(menu, tail, 0, 2);
      let (after, _) =
        clipboard("  z", () => frame(menu, ~menu=true, in_string, "Paste"));
      check(
        string,
        "paste row keeps spaces in a live string pane",
        "let x = 12 in\n\"a  zb\"",
        U.text_of(after),
      );
      check(
        bool,
        "paste row stays in live string pane",
        true,
        CellStack.active(stack(after), tail),
      );
    });
    check(int, "menu with a selection", 0, disabled(selected));
    check(int, "menu with a bare caret", 2, disabled(bare));
    check(int, "menu with a suggestion", 2, disabled(offered));
  });
let jump_cut = (result, ()) =>
  with_slide(
    "1;" ++ result,
    (m, _) => {
      let at = outline(m, [open_row("statement"), jump_row("result")]);
      let after = selected_pane(~cut=true, at, result);
      check(
        string,
        "cut leaves the statement and a hole",
        "1;?",
        U.text_of(after),
      );
      check(
        string,
        "undo",
        "1;" ++ result,
        U.text_of(step(after, Globals(Undo))),
      );
    },
  );

let jump_test = (~zoom, ~open_cell, ()) => {
  let item = "test true end==()" ++ (zoom ? ";" : "");
  let text = "();" ++ item ++ (zoom ? "42" : "");
  with_slide(
    zoom ? "module M = {" ++ text ++ "} in M" : text,
    (m, _) => {
      let visit =
        open_cell
          ? [open_row("true")] : [open_row("statement"), jump_row("true")];
      let at = outline(m, zoom ? [zoom_m, ...visit] : visit);
      ignore(selected_pane(at, item));
    },
  );
};

let jump_problem = () =>
  with_slide("();x", (m, _) => {
    let at =
      key(
        outline(m, [open_row("statement")]),
        Move(Goal(NextProblem(Right))),
      );
    ignore(selected_pane(at, "x"));
  });

let zoom_button = () =>
  with_slide("module M = {let a = 1} in M", (m, _) =>
    ignore(selected_pane(outline(m, [zoom_m]), "let a = 1"))
  );

let draw_stack = (~globals, panes, whole) =>
  CellStack.View.view(
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~stack_action=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~selected=None,
    panes,
    whole,
  )
  |> Virtual_dom.Vdom.Node.div
  |> H.unsafe_convert_exn;

/* As with scrolling past the active expression, hiding the first
   definition cannot promote the next waiting expression. */
let pending_panes = () =>
  with_slide("let x = 1 in let y = 2 in x + y", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let check_waiting = (opened, expected) => {
      let whole =
        CellEditor.Update.calculate(
          ~settings=Language.CoreSettings.on,
          ~is_edited=true,
          ~queue_worker=Some(_ => WorkerClient.new_request_id()),
          ~stitch=Fn.id,
          CellEditor.Model.mk(editor(opened).editor),
        );
      let panes = CellStack.refresh(stack(opened), whole);
      let page = draw_stack(~globals=opened.current.globals, panes, whole);
      let has = (node, selector) =>
        !List.is_empty(H.select(node, ~selector));
      check(
        list(pair(bool, bool)),
        "pending and active in source order",
        expected,
        List.map(H.select(page, ~selector=".program-cell"), ~f=node =>
          (
            has(node, ".incremental-pending"),
            has(node, ".incremental-active"),
          )
        ),
      );
    };
    let only = show(m, y);
    check_waiting(show(only, x), [(true, true), (true, false)]);
    check_waiting(only, [(true, false)]);
  });

let probe_overlays = () =>
  with_slide("let x = 1 in\nlet y = 2 in\n^^fold(x + y)", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let result = List.last_exn(rows).id;
    let place = (m, id) =>
      key(click(show(m, id), id, 0, 9), Probe(ToggleManual));
    let both = place(place(m, x), y);
    let opened = show(step(both, act(Close(x))), result);
    check(
      int,
      "both probes still placed",
      2,
      List.length(zipper(opened).refractors.manuals),
    );
    let before = ProjectorView.ViewCache.candidates^;
    let page =
      draw_stack(
        ~globals=opened.current.globals,
        stack(opened),
        code(opened).editor,
      );
    let has = (node, selector) => !List.is_empty(H.select(node, ~selector));
    check(
      list(pair(bool, bool)),
      "a probe on y and a fold on the result",
      [(true, false), (false, true)],
      List.map(H.select(page, ~selector=".program-cell"), ~f=node =>
        (
          has(node, ".refractors .projector"),
          has(node, ".projectors .projector"),
        )
      ),
    );
    check(
      int,
      "only the two visible candidates",
      2,
      ProjectorView.ViewCache.candidates^ - before,
    );
  });

let evaluate_slide = (~result=EvalResult.Model.init, m) =>
  CellEditor.Update.calculate(
    ~settings=Language.CoreSettings.on,
    ~is_edited=true,
    ~queue_worker=None,
    ~stitch=Fn.id,
    {
      ...CellEditor.Model.mk(editor(m).editor),
      result,
    },
  );

/* Reuse is computed for the whole slide. Toggling its tint after an edit
   must paint only definitions whose results were reused. */
let reuse_overlays = () =>
  with_slide("let x = 1 in\nlet y = 2 in\nx + y", (m, rows) => {
    let x = List.hd_exn(rows).id;
    let y = List.nth_exn(rows, 1).id;
    let opened = show(show(m, x), y);
    let edited = key(click(opened, y, 0, 9), Insert("3"));
    let before = evaluate_slide(opened);
    let whole = evaluate_slide(~result=before.result, edited);
    let panes = CellStack.refresh(stack(edited), whole);
    let globals = edited.current.globals;
    let painted = show_incremental_deco => {
      let page =
        draw_stack(
          ~globals={
            ...globals,
            settings: {
              ...globals.settings,
              show_incremental_deco,
            },
          },
          panes,
          whole,
        );
      List.map(H.select(page, ~selector=".program-cell"), ~f=node =>
        !List.is_empty(H.select(node, ~selector=".incremental-frozen"))
      );
    };
    check(list(bool), "only x reused", [true, false], painted(true));
    check(list(bool), "tint disabled", [false, false], painted(false));
  });

/* Draw two tests, leaving another closed. Count lookups in the overlay
   itself so a scan of the whole result in each pane fails this check. */
let test_overlays = () =>
  with_slide("test true end;test false end;test true end;42", (m, rows) => {
    let first = List.hd_exn(rows).id;
    let second = List.nth_exn(rows, 1).id;
    let opened = show(show(m, first), second);
    let globals = opened.current.globals;
    let whole = evaluate_slide(opened);
    let results =
      Option.value_exn(EvalResult.Model.test_results(whole.result));
    check(int, "all tests ran", 3, results.total);
    let panes = CellStack.refresh(stack(opened), whole);
    let before = EvalResult.View.report_visits^;
    let page = draw_stack(~globals, panes, whole);
    let count = (node, selector) => List.length(H.select(node, ~selector));
    check(
      list(pair(int, int)),
      "one mark in each open pane",
      [(1, 0), (0, 1)],
      List.map(H.select(page, ~selector=".program-cell"), ~f=node =>
        (count(node, ".test-result.Pass"), count(node, ".test-result.Fail"))
      ),
    );
    check(int, "one footer", 1, count(page, ".cell-result"));
    check(
      int,
      "one tile lookup per visible test",
      2,
      EvalResult.View.report_visits^ - before,
    );
  });

let from_evaluation = () =>
  List.iter(
    [
      ([], open_row("M")),
      ([], zoom_m),
      ([zoom_m], page_button("Zoom out to program")),
      ([zoom_m, open_row("a")], page_button("Show whole module")),
      ([open_row("M")], page_button("Show whole program")),
      ([open_row("M")], page_button("Close cell")),
    ],
    ~f=((setup, button)) =>
    with_slide("module M = {let a = 7;let b = a + 2} in M.b", (m, _) => {
      let selected =
        step(
          outline(m, setup),
          MakeActive(Scratch(Cell(Result(Evaluation())))),
        );
      let at = page_events(selected, [button]);
      check(
        bool,
        "source receives the next command",
        true,
        Poly.equal(
          at.current.selection,
          Editors.Selection.Scratch(Cell(MainEditor)),
        ),
      );
    })
  );

/* Opening a pane leads to a destination and reserves a margin around it.
   Crossing into the next pane is a step. */
let pane_scroll = () =>
  with_slide("let x = 1 in\nlet y = 2 in\n0", (m, rows) => {
    let id = i => List.nth_exn(rows, i).id;
    let scroll = (m, a) => Frames.update(m, act(a)).scroll;
    let both = show(show(m, id(1)), id(0));
    check(bool, "open", true, Poly.equal(scroll(m, Open(id(0))), Jump));
    let at_end = click(both, id(0), 0, String.length("let x = 1 in"));
    let cross: CellStack.action =
      Here(Perform(Move(Local(Right, ByChar))));
    check(
      bool,
      "the key crosses",
      true,
      CellStack.active(stack(step(at_end, act(cross))), id(1)),
    );
    check(bool, "cross", true, Poly.equal(scroll(at_end, cross), Always));
  });

let jump_member = () =>
  with_slide("module M = {let a = 1;let b = 2} in M", (m, _) => {
    let at = outline(m, [zoom_m, open_row("a"), jump_row("b")]);
    ignore(selected_pane(at, "let b = 2"));
  });

/* Undo follows the slide through a rename and a move. Neither its
   old position nor a reused name gives a replacement its open panes. */
let slide_pair = name =>
  with_slide("1", (m, rows) => {
    let slide = m =>
      ScratchMode.Scratchpad.{
        name,
        kind: Code(code(m)),
        dormant: false,
      };
    (m.current, slide(m), slide(show(m, List.hd_exn(rows).id)));
  });
let slide_history = () => {
  let (page, a, opened) = slide_pair("A");
  let (_, b, moved) = slide_pair("B");
  let (_, c, _) = slide_pair("C");
  let (_, _, replacement) = slide_pair("C");
  let (_, closed, d) = slide_pair("D");
  let deck = scratchpads => {
    ...page,
    editors:
      Scratch({
        current: 0,
        scratchpads,
      }),
  };
  let saved =
    History.Model.{
      state: deck([a, b, c, d]),
      focus: None,
    };
  let current =
    deck([
      opened,
      replacement,
      {
        ...moved,
        name: "Renamed",
      },
      closed,
    ]);
  let back =
    U.apply(
      {
        current,
        undo_stack: [Updated.return(saved)],
        redo_stack: [],
      },
      U.undo,
    );
  let panes = (slide: ScratchMode.Scratchpad.t) =>
    switch (slide.kind) {
    | Code(c) => List.map(c.stack.ids, ~f=id => Id.to_string(id))
    | Drv(_) => fail("unexpected derivation")
    };
  switch (back.current.editors) {
  | Scratch(s) =>
    check(
      list(list(string)),
      "same slide, moved slide, replacement, closed slide",
      List.map([opened, moved, c, closed], ~f=panes),
      List.map(s.scratchpads, ~f=panes),
    )
  | Documentation(_)
  | Exercises(_)
  | Tutorial(_)
  | Config(_) => fail("lost scratchpad")
  };
};

let tests = (
  "Cell stack",
  [
    test_case(
      "an open edit costs no extra typing visits or term construction",
      `Slow,
      key_work,
    ),
    test_case("up and down keep to a column", `Quick, column),
    test_case(
      "active copy and open editors for scrolling",
      `Quick,
      scrolling,
    ),
    test_case("step into a closed function", `Quick, step_into),
    test_case("the log has what opens and closes", `Quick, logged),
    test_case("arrows cross open definitions", `Quick, arrows),
    test_case("F12 follows x in Scratch and Documentation", `Quick, jump),
    test_case("views survive undo and redo", `Quick, undo),
    test_case("keep the new continuation", `Quick, split),
    test_case("delete and replace the n of in", `Quick, () => restore_lines()),
    test_case(
      "selection and menu catch up on the whole program",
      `Quick,
      pending,
    ),
    test_case("dismiss a suggested n and move", `Quick, dismiss),
    test_case(
      "remember opened cells, clear on file replacement",
      `Quick,
      reload,
    ),
    test_case("keys before the next frame", `Quick, first_key),
  ]
  @ direct
  @ history
  @ reversal
  @ key_law
  @ [
    test_case("cross a border before the next frame", `Quick, across),
    test_case("a mark inside a fold", `Quick, mark),
    test_case("keep a probe in a sibling pane", `Quick, probe),
    test_case("undo a comment across a cell boundary", `Quick, comment),
    test_case("work while suggesting and dropping n", `Quick, offer_work),
    test_case("delete stops at the next definition", `Quick, edge(Right)),
    test_case("backspace stops at the border newline", `Quick, edge(Left)),
    test_case("erase only this pane's prefix", `Quick, prefix),
    test_case(
      "indented backspace cannot join hidden lines",
      `Quick,
      indented,
    ),
    test_case("fold only a term that fits", `Quick, fold_edge),
    test_case(
      "open a member from the slide",
      `Quick,
      nested_open(
        "module M = { let a = 1; let b = 2 } in\nlet z = M.a in\nz",
      ),
    ),
    test_case(
      "open a local let from the slide",
      `Quick,
      nested_open(
        "let f = fun a ->\n  let inner = a + 1 in\n  inner * 2\nin\nf(3)",
      ),
    ),
    test_case("undo the first piece at a shared edge", `Quick, undo_first),
    test_case("only remeasure a drawer that changed", `Quick, drawer_heights),
    test_case("copy and cut in the same frame as crossing", `Quick, fast_cut),
    test_case("paste inside a string in the same frame", `Quick, fast_paste),
  ]
  @ Neighbours.law
  @ [
    test_case(
      "open a pane with a margin, cross without",
      `Quick,
      pane_scroll,
    ),
    test_case(
      "copy and cut judge the selection when they run",
      `Quick,
      queued_selection,
    ),
    test_case("cut after jump across a shared edge", `Quick, jump_cut("2")),
    test_case("cut after jump past a space", `Quick, jump_cut(" 2")),
    test_case(
      "open a test in a result",
      `Quick,
      jump_test(~zoom=false, ~open_cell=true),
    ),
    test_case(
      "jump to a test in a result",
      `Quick,
      jump_test(~zoom=false, ~open_cell=false),
    ),
    test_case(
      "jump to a test in a module",
      `Quick,
      jump_test(~zoom=true, ~open_cell=false),
    ),
    test_case(
      "test overlays visit only local reports",
      `Quick,
      test_overlays,
    ),
    test_case(
      "only the first waiting expression is active",
      `Quick,
      pending_panes,
    ),
    test_case(
      "draw only local probes and projectors",
      `Quick,
      probe_overlays,
    ),
    test_case(
      "show reuse only in the unchanged pane",
      `Quick,
      reuse_overlays,
    ),
    test_case("pane buttons from the evaluation", `Quick, from_evaluation),
    test_case("zoom then jump between members", `Quick, jump_member),
    test_case("jump to a problem in the next pane", `Quick, jump_problem),
    test_case(
      "Zoom opens the body, without its declaration",
      `Quick,
      zoom_button,
    ),
    test_case(
      "undo follows a moved slide but not a reused name",
      `Quick,
      slide_history,
    ),
  ],
);
