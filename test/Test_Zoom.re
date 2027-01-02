open Web;
open Haz3lcore;
open Alcotest;
open Test_CellStack;

/* A zoom goes to the implementation and keeps the slide as the owner
   of the program, even when only one member is open. */
let inside = (m, id) => Option.exists(stack(m).zoom, ~f=Id.equal(id));
let enter = (m, entry: Outline.entry) => {
  let body = Option.value_exn(entry.body);
  let z = step(m, act(Zoom(body)));
  visible(z, [body]);
  check(bool, "entered the module", true, inside(z, body));
  (body, z);
};
let leave = m => step(m, act(ZoomOut));
let open_one = (z, entry: Outline.entry) => {
  let x = List.hd_exn(entry.children).id;
  let only = show(z, x);
  visible(only, [x]);
  (x, only);
};

let step_into = () => {
  with_slide("module M = {let f(x) = x + 1; let y = f(3)} in M.y", (m, rows) => {
    let md = List.hd_exn(rows);
    let (body, z) = enter(m, md);
    let f = List.hd_exn(md.children).id;
    let y = List.last_exn(md.children).id;
    let at = follow_call(m, show(z, y), y);
    visible(at, [f, y]);
    check(
      bool,
      "still in M at f",
      true,
      inside(at, body) && CellStack.active(stack(at), f),
    );
  });
  with_slide(
    "let f = fun x -> x + 1 in\nmodule M = {let y = f(3)} in M.y", (m, rows) => {
    let md = List.nth_exn(rows, 1);
    let (body, z) = enter(m, md);
    let at = follow_call(m, z, body);
    visible(at, []);
    check(
      bool,
      "outside M at f",
      true,
      Option.is_none(stack(at).zoom) && fst(site(at)).row == 0,
    );
  });
};
let edit = () =>
  with_slide(
    "let a = 1 in\nmodule M = {let x = a + 2; let y = x} in\nM.y", (m, rows) => {
    let entry = List.nth_exn(rows, 1);
    let (body, z) = enter(m, entry);
    check(
      string,
      "members",
      "let x = a + 2; let y = x",
      OutlineHarness.text(contents(z)),
    );
    check(
      bool,
      "a from outside the module",
      true,
      List.is_empty(pane(z, body).statics.error_ids),
    );
    let (x, only) = open_one(z, entry);
    visible(step(only, act(Close(x))), [body]);
    let typed = key(click(only, x, 0, 13), Insert("3"));
    let joined = step(typed, act(Join));
    visible(joined, [body]);
    visible(step(joined, Globals(Undo)), [body]);
    let out = leave(joined);
    visible(out, []);
    check(
      string,
      "changed just the 2",
      "let a = 1 in\nmodule M = {let x = a + 23; let y = x} in\nM.y",
      U.text_of(out),
    );
    check(
      string,
      "undo from outside",
      U.text_of(m),
      U.text_of(step(out, Globals(Undo))),
    );
    let jump =
      key(click(only, x, 0, 9), Move(Goal(BindingSiteOfIndicatedVar)));
    visible(jump, []);
    check(int, "reached a", 0, fst(site(jump)).row);
  });
/* A signature can precede the = or follow the implementation.
   Editing through either spelling must leave the signature alone. */
let signature = (before, after, ()) =>
  with_slide(
    before ++ "{ let x = 1 }" ++ after,
    (m, rows) => {
      let (body, z) = enter(m, List.hd_exn(rows));
      check(
        string,
        "implementation braces",
        " let x = 1 ",
        OutlineHarness.text(contents(z)),
      );
      let changed = key(click(z, body, 0, 10), Insert("7"));
      check(
        string,
        "implementation only",
        before ++ "{ let x = 17 }" ++ after,
        U.text_of(changed),
      );
      check(bool, "same body", true, inside(changed, body));
    },
  );

/* A click queued before a change must validate the target on arrival. */
let stale = () => {
  let same = (m, id) => {
    let at = key(m, Move(End));
    let after = step(at, act(Zoom(id)));
    check(bool, "same caret", true, Poly.equal(zipper(at), zipper(after)));
    visible(after, []);
  };
  List.iter(["(1)", "let a = 1 in a"], ~f=text =>
    with_slide(text, (m, _) =>
      same(m, Piece.id(List.hd_exn(Zipper.zip(zipper(m)))))
    )
  );
  let source =
    Test_Editing.mk_zipper("module M = {\n  let x = 1¦")
    |> MakeTerm.semantic_source;
  let rows = Outline.build(Outline.create(), source);
  let entry = List.hd_exn(rows);
  check(bool, "unfinished", true, Option.is_none(entry.body));
  let m = page(source);
  let brace =
    List.find_exn(editor(m).editor.syntax.missing_shards, ~f=t =>
      Poly.equal(t.form, Compound(ModBody))
    );
  same(m, brace.id);
  let done_ = key(key(m, Move(End)), Insert("}"));
  let rows =
    Outline.build(
      Outline.create(),
      MakeTerm.semantic_source(zipper(done_)),
    );
  ignore(enter(done_, List.hd_exn(rows)));
};

/* Reuse the same row through a change to just its body. */
let button = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let panel = OutlineSidebar.create();
  let source = OutlineHarness.seg("module M = {} in 0");
  let md = List.hd_exn(Outline.build(Outline.create(), source));
  let show = body =>
    OutlineSidebar.view(
      ~jump=_ => Ui_effect.Ignore,
      ~toggle=_ => Ui_effect.Ignore,
      ~marks=OutlineTree.empty,
      ~path=[],
      panel,
      [
        {
          ...md,
          body,
        },
      ],
    )
    |> H.unsafe_convert_exn
    |> H.select(~selector=".outline-row .open-cell")
    |> List.length;
  check(int, "unfinished", 1, show(None));
  check(int, "closed", 2, show(md.body));
  check(int, "reopened", 1, show(None));
};

/* At an actual edge, clear an outstanding offer and leave the
   written brace and caret alone, also in an individual member. */
let both = (program, test) =>
  with_slide(
    program,
    (m, rows) => {
      let entry = List.hd_exn(rows);
      let (body, z) = enter(m, entry);
      test(body, z);
      test(body, snd(open_one(z, entry)));
    },
  );
let edges = () =>
  both("module M = {let x = 1} in M.x", (body, z) => {
    let stop = (m, a) => {
      let after = key(m, a);
      check(
        bool,
        Action.show(a),
        true,
        inside(after, body) && Poly.equal(zipper(m), zipper(after)),
      );
    };
    let at = key(z, Move(Start));
    let end_ = key(at, Move(End));
    check(
      bool,
      "Backspace stays",
      true,
      Poly.equal(zipper(at), zipper(press(at, "Backspace"))),
    );
    check(
      bool,
      "Delete stays",
      true,
      Poly.equal(zipper(end_), zipper(press(end_, "Delete"))),
    );
    List.iter(
      [Action.ByChar, BySmart, ByToken],
      ~f=by => {
        stop(at, Destruct(Local(Left, by)));
        stop(end_, Destruct(Local(Right, by)));
      },
    );
    stop(at, AdjustIndent(Left, AtBoundary));
    stop(at, Destruct(Line(Left)));
    stop(at, Cut);
  });
let inner = () =>
  both("module M = {let x = 1} in M.x", (_, z) => {
    let at = key(key(z, Move(Start)), Move(Local(Right, ByChar)));
    let whole = leave(at);
    List.iter(
      [Util.Direction.Right, Left],
      ~f=d => {
        let a = Action.Destruct(Local(d, ByToken));
        let control = key(whole, a);
        check(
          bool,
          "the token under the caret can be deleted",
          false,
          String.equal(U.text_of(control), U.text_of(z)),
        );
        same_editor(
          "token inside the body",
          MakeTerm.semantic_source(zipper(at)),
          control,
          key(at, a),
        );
      },
    );
  });
let offer = () =>
  both("module M = {1} in 0", (body, z) => {
    List.iter(
      [
        (Action.Destruct(Local(Left, ByChar)), Action.Start),
        (Destruct(Local(Right, ByChar)), End),
        (Cut, Start),
      ],
      ~f=((a, edge)) => {
        let at = key(z, Move(edge));
        let offered = key(at, Buffer(Set(LLM("7"))));
        check(
          bool,
          "7 offered",
          true,
          Selection.non_empty_parsed_buffer(zipper(offered).selection),
        );
        let result = key(offered, a);
        check(string, "braces", U.text_of(at), U.text_of(result));
        check(
          bool,
          "same site, no offer",
          true,
          inside(result, body)
          && Poly.equal(site(at), site(result))
          && !Selection.is_buffer(zipper(result).selection)
          && List.for_all(stack(result).panes, ~f=((_, p)) =>
               !Selection.is_buffer(p.editor.state.zipper.selection)
             ),
        );
      },
    )
  });
let line = () =>
  both("module M = { let x = 1 } in M.x", (body, z) => {
    let at = click(z, List.hd_exn(ids(z)), 0, 5);
    let changed = key(at, Destruct(Line(Left)));
    check(
      string,
      "bounded prefix",
      "module M = {x = 1 } in M.x",
      U.text_of(changed),
    );
    check(bool, "still zoomed", true, inside(changed, body));
    check(
      string,
      "undo returns the prefix",
      U.text_of(z),
      U.text_of(step(changed, Globals(Undo))),
    );
  });
let line_comment = () =>
  both("module M = {let x = 1} in M.x", (body, z) => {
    let raw =
      OutlineHarness.seg(~root=Mod, "let x = 1")
      |> Zipper.unzip(~direction=Left);
    let control =
      Test_Program.perform(~root=Mod, ToggleLineComment, raw) |> Zipper.zip;
    check(
      string,
      "comment inside braces",
      "# let x = 1",
      Printer.of_segment(~holes="", ~refractors=[], control),
    );
    let changed = key(z, ToggleLineComment);
    check(
      string,
      "the same comment in context",
      "module M = {" ++ OutlineHarness.text(control) ++ "\n} in M.x",
      U.text_of(changed),
    );
    check(bool, "still zoomed", true, inside(changed, body));
    check(
      string,
      "uncomment",
      U.text_of(z),
      U.text_of(key(changed, ToggleLineComment)),
    );
  });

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

/* Both the palette and the global action select exactly the text
   between the braces, not the full program named by the editor. */
let select_all = () =>
  both("module M = {let x = 1} in 2", (body, z) => {
    List.iter(
      [
        Page.Update.Globals(ActiveEditor(Select(All))),
        palette_select_all(z),
      ],
      ~f=a => {
        let chosen = step(z, a);
        let at = fst(site(chosen));
        let other =
          Zipper.selection_anchor_point(
            editor(chosen).editor.syntax.measured,
            zipper(chosen),
          )
          |> Option.value_exn;
        check(
          pair(int, int),
          "selected columns",
          (12, 21),
          (min(at.col, other.col), max(at.col, other.col)),
        );
        let erased = press(chosen, "Backspace");
        check(
          string,
          "only the members",
          "module M = {} in 2",
          U.text_of(erased),
        );
        check(bool, "same module", true, inside(erased, body));
        let restored = step(erased, Globals(Undo));
        check(string, "one undo", U.text_of(z), U.text_of(restored));
        check(bool, "still zoomed", true, inside(restored, body));
        visible(restored, ids(z));
        visible(step(restored, Globals(Redo)), ids(erased));
        visible(erased, [body]);
        let filled = press(erased, "7");
        check(string, "refill", "module M = {7} in 2", U.text_of(filled));
        check(bool, "still zoomed on refill", true, inside(filled, body));
        check(
          string,
          "on leaving",
          "module M = {7} in 2",
          U.text_of(leave(filled)),
        );
        let again = step(step(filled, Globals(Undo)), Globals(Undo));
        visible(again, ids(z));
      },
    )
  });
let empty = () =>
  with_slide("module M = {} in 2", (m, rows) => {
    let (body, z) = enter(m, List.hd_exn(rows));
    let filled = press(z, "7");
    check(string, "after typing", "module M = {7} in 2", U.text_of(filled));
    check(bool, "kept the opening brace", true, inside(filled, body));
    let back = step(filled, Globals(Undo));
    check(string, "after undo", U.text_of(m), U.text_of(back));
    check(bool, "zoom restored", true, inside(back, body));
  });

/* Compare with positions measured on the original program, without
   cutting the zipper. The two braces remain outside the selection. */
let span = (m, body) =>
  Option.value_exn(
    Measured.find_opt_by_id(body, editor(m).editor.syntax.measured),
  );
let selected_body = (m, body) => {
  let span = span(m, body);
  let start = {
    ...span.origin,
    col: span.origin.col + 1,
  };
  let stop = {
    ...span.last,
    col: span.last.col - 1,
  };
  let chosen = key(m, Select(All));
  let focus = fst(site(chosen));
  let anchor =
    Zipper.selection_anchor_point(
      editor(chosen).editor.syntax.measured,
      zipper(chosen),
    )
    |> Option.value(~default=focus);
  if (!Poly.equal((start, stop), (anchor, focus))
      && !Poly.equal((stop, start), (anchor, focus))) {
    QCheck.Test.fail_reportf(
      "selected outside the members of %s",
      U.text_of(m),
    );
  };
};

/* A required edit inside the literal changes the written operand,
   with the same undo and redo in the program, literal and member. */
let direct = {
  let check =
      (
        (
          (at_mod, nested, signed, member),
          (multi, unfinished),
          (anchor, focus, op),
        ),
      ) => {
    let root = at_mod ? Sort.Mod : Exp;
    let outer = nested ? "module A = {" : "";
    let header = signed ? "module B : {let x : Int} = {" : "module B = {";
    let prefix = outer ++ header;
    let line = multi ? "let a = 0;\n" : "";
    let tail = unfinished ? "module C = {let t = " : "0";
    let text =
      prefix
      ++ line
      ++ "let x = 1234;let y = x}"
      ++ (nested ? "}" : "")
      ++ (at_mod ? "; " : " in ")
      ++ tail;
    let source = OutlineHarness.seg(~root, text);
    let m = page(~root, source);
    let item = List.hd_exn(Outline.build(~root, Outline.create(), source));
    let entry = nested ? List.hd_exn(item.children) : item;
    let (body, z) = enter(m, entry);
    if (!
          Poly.equal(
            span(m, body).origin,
            Util.Point.mk(~row=0, ~col=String.length(prefix) - 1),
          )) {
      QCheck.Test.fail_reportf("wrong brace in %s", text);
    };
    selected_body(z, body);
    let x = List.nth_exn(entry.children, multi ? 1 : 0).id;
    let row = multi ? 1 : 0;
    let col = 8 + anchor;
    let site =
      Util.Point.mk(~row, ~col=col + (multi ? 0 : String.length(prefix)));
    let there = key(m, Move(Point(site, None)));
    let here =
      member ? click(show(z, x), x, 0, col) : click(z, body, row, col);
    let (actual, undone, redone) =
      required_edit(source, there, here, (anchor, focus, op));
    List.iter(
      [actual, undone, redone],
      ~f=after => {
        if (!inside(after, body)) {
          QCheck.Test.fail_reportf("lost zoom in %s", text);
        };
        visible(after, [member ? x : body]);
      },
    );
    true;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "an edit in the implementation matches the same written point in the program",
    QCheck.(
      triple(
        quad(bool, bool, bool, bool),
        pair(bool, bool),
        EditorPrograms.number_selection,
      )
    ),
    check,
  );
};

/* A zoomed key must not build or check its term a second time. */
let key_work = () => {
  let run = (suffix, view) =>
    with_slide(
      "module M = {let x = 1" ++ suffix ++ "} in M.x",
      (m, rows) => {
        let entry = List.hd_exn(rows);
        let at =
          switch (view) {
          | `Whole =>
            key(m, Move(Point(Util.Point.mk(~row=0, ~col=21), None)))
          | `Body =>
            let (body, z) = enter(m, entry);
            click(z, body, 0, 9);
          | `Member =>
            let (x, z) = open_one(snd(enter(m, entry)), entry);
            click(z, x, 0, 9);
          };
        let (after, cost) = work(() => key(at, Insert("2")));
        check(
          bool,
          "edited x",
          true,
          String.is_substring(U.text_of(after), ~substring="x = 12"),
        );
        cost;
      },
    );
  List.iter(
    [";let y = 2", "\nlet y = 2"],
    ~f=suffix => {
      let whole = run(suffix, `Whole);
      compare_work("zoomed body" ++ suffix, whole, run(suffix, `Body));
      compare_work("member" ++ suffix, whole, run(suffix, `Member));
      Stdio.printf(
        "counts %s\n",
        String.concat(~sep=",", List.map(whole, ~f=Int.to_string)),
      );
    },
  );
};

/* A complete pair of written braces encloses the caret exactly when
   its zoom survives. Check the enclosing path and its inverse too. */
let scope = (body, m) => {
  let syntax = editor(m).editor.syntax;
  let here = fst(site(m));
  let expected =
    !List.exists(syntax.missing_shards, ~f=t => Id.equal(t.id, body))
    && Option.is_some(Measured.shards(body, syntax.measured))
    && Option.exists(Measured.find_opt_by_id(body, syntax.measured), ~f=span =>
         Util.Point.compare(span.origin, here) < 0
         && Util.Point.compare(here, span.last) < 0
       );
  if (!Bool.equal(expected, inside(m, body))
      || !expected
      && !List.is_empty(ids(m))) {
    QCheck.Test.fail_reportf(
      "expected inside=%b at %d,%d in %s",
      expected,
      here.row,
      here.col,
      U.text_of(m),
    );
  };
  switch (Program.within(body, zipper(m))) {
  | Some((members, put))
      when expected && Poly.equal(put(members), zipper(m)) =>
    ()
  | None when !expected => ()
  | _ =>
    QCheck.Test.fail_reportf(
      "the cut disagrees with the measured program %s",
      U.text_of(m),
    )
  };
};

/* Protect a brace only when the deletion reaches that very piece. For comments a line
   meeting either brace ends there, just as in the standalone body. */
let reference = (m, a: Action.t) =>
  switch (stack(m).zoom) {
  | None => `Program
  | Some(body) =>
    let span = span(m, body);
    let z = zipper(m);
    let here = fst(site(m));
    let from =
      Zipper.selection_anchor_point(editor(m).editor.syntax.measured, z)
      |> Option.value(~default=here);
    /* A projector can occupy zero columns. Its neighbour on the
       deletion side, not just the column, decides which piece goes. */
    let edge = d =>
      switch (z.caret) {
      | Outer =>
        Option.exists(Zipper.generalized_neighbor(d, z), ~f=p =>
          Id.equal(Piece.id(p), body)
        )
      | Inner(_) =>
        span.origin.row == span.last.row
        && span.origin.col
        + 2 == span.last.col
        && Option.exists(Zipper.caret_token(z), ~f=Token.is_empty_module)
      };
    let bare = Selection.is_empty(z.selection);
    switch (a) {
    | ToggleLineComment when bare && edge(Left) && edge(Right) => `Stop
    | ToggleLineComment
        when
          CellStack.active(stack(m), body)
          && (
            min(here.row, from.row) == span.origin.row
            || max(here.row, from.row) == span.last.row
          ) =>
      `Members(body)
    | Destruct(Local(d, _)) when bare && edge(d) => `Stop
    | Cut when bare && edge(Left) => `Stop
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Cut
    | Project(_)
    | Move(_)
    | Select(_)
    | Unselect
    | Destruct(_)
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Structural(_) => `Program
    };
  };

/* Judge line commands on the visible members and put the result
   back in the original context to compare the entire written source. */
let on_members = (m, body, a, next) => {
  let (members, put) = Option.value_exn(Program.within(body, zipper(m)));
  switch (Comment.go(members, ~root=Mod)) {
  | Some(changed) =>
    /* The standalone members have no closing delimiter. In a module
       the last line note must stop before the right brace. */
    let expected =
      switch (Relatives.neighbor(~skip_gaps=true, Right, changed.relatives)) {
      | None =>
        let padding = Segment.closing_padding(Zipper.zip(changed));
        put({
          ...changed,
          relatives: Relatives.prepend(Right, padding, changed.relatives),
        });
      | Some(_) => put(changed)
      };
    let text = z => MakeTerm.semantic_source(z) |> OutlineHarness.text;
    let location = z => {
      let measured = CachedSyntax.init(z).measured;
      (
        text(z),
        Zipper.Caret.point(measured, z),
        Zipper.selection_anchor_point(measured, z),
        z.selection.mode,
        z.selection.focus,
      );
    };
    if (!Poly.equal(location(expected), location(zipper(next)))) {
      QCheck.Test.fail_reportf(
        "bounded %s gave %s instead of %s",
        Action.show(a),
        text(zipper(next)),
        text(expected),
      );
    };
  | None when phys_equal(m, next) => ()
  | None =>
    QCheck.Test.fail_reportf(
      "different refusal of bounded %s",
      Action.show(a),
    )
  };
};
/* The reference visit is a point just inside the written brace, or a
   direct jump in the plain program. Check each subsequent setup move too. */
let start = (~root=Sort.Exp, ~member=false, ~nested=false, source) => {
  let entry = List.hd_exn(Outline.build(~root, Outline.create(), source));
  let md = nested ? List.last_exn(entry.children) : entry;
  let (body, z) = enter(page(~root, source), md);
  let whole = page(~root, source);
  let origin = span(whole, body).origin;
  let at =
    key(
      whole,
      Move(
        Point(
          {
            ...origin,
            col: origin.col + 1,
          },
          None,
        ),
      ),
    );
  let first = Mixed.initial(~zoom=body, source, body, at, z);
  scope(body, z);
  if (!member) {
    first;
  } else {
    let (id, opened) = open_one(z, md);
    Mixed.initial(
      ~zoom=body,
      source,
      id,
      key(whole, Move(Goal(TileId(id)))),
      opened,
    );
  };
};

let history_law = (~slow_cases, title, cases, setup) => {
  let counts = Mixed.counts();
  let stops = QuickAndSlow.aim("brace stops");
  let comments = QuickAndSlow.aim("bounded comments");
  let single = (source, state: Mixed.state, a) => {
    let m = state.actual;
    let next = Mixed.advance(counts, source, state, a);
    switch (reference(m, a)) {
    | `Program => ()
    | `Stop =>
      QuickAndSlow.reach(stops);
      if (!Poly.equal(zipper(m), zipper(next.actual))) {
        QCheck.Test.fail_reportf(
          "%s crossed a brace in %s",
          Action.show(a),
          U.text_of(m),
        );
      };
    | `Members(body) =>
      QuickAndSlow.reach(comments);
      on_members(m, body, a, next.actual);
    };
    Option.iter(stack(m).zoom, ~f=body => scope(body, next.actual));
    next;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~slow_cases,
    ~aims=[stops, comments, ...Mixed.aims(counts)],
    title,
    cases,
    sample => {
      let (source, first, actions) = setup(sample);
      let last = List.fold(actions, ~init=first, ~f=single(source));
      Mixed.check_history(counts, source, last);
      true;
    },
  );
};

let generated = ((source, offset, actions)) => {
  let first =
    start(~nested=offset mod 2 == 1, ~member=offset mod 4 >= 2, source);
  let approach =
    offset mod 3 == 0
      ? [Action.Move(Start)]
      : List.init(offset mod 7, ~f=_ => Action.Move(Local(Left, ByToken)));
  (source, first, [Action.Move(End), ...approach @ actions]);
};

/* These spellings exercise a gap, missing right side, comments between
   members, missing separator and projectors in a still closed body. */
let bodies = [|
  "",
  "let x = 1",
  "let x = 1;\nlet y = ",
  "#before#\nlet x = 1;\n#between#\nlet y = x",
  "let x = 1\nlet y = 2",
  "let x = ^^slider(42);\nlet y = ^^fold(x)",
  "module N = {let y = 3};\n test N.y == 3 end",
|];

let clicks = speed => {
  module F = Test_RoundtripFuzz;
  let example = ((mod_root, nested, ((i, n, keys), col))) => {
    let root = mod_root ? Sort.Mod : Exp;
    let module_ = "module M = {" ++ bodies[i] ++ "}";
    let head = nested ? "module Outer = {" ++ module_ ++ "}" : module_;
    let text = head ++ (mod_root ? "; 2" : " in 2");
    let row = n mod 4;
    let at = Action.Move(Point(Util.Point.mk(~row, ~col), None));
    let keys =
      switch (speed) {
      | `Quick => List.take(keys, 1)
      | `Slow => keys
      };
    (root, nested, text, [at, ...keys]);
  };
  QCheck.(
    map(
      example,
      triple(bool, bool, pair(F.edits_of(bodies), int_bound(17))),
    )
  )
  |> QCheck.set_print(((root, _, text, actions)) =>
       String.concat(
         ~sep="\n",
         [Sort.show(root), text, F.show_actions(actions)],
       )
     );
};

let clicked = ((root, nested, text, actions)) => {
  let source = OutlineHarness.seg(~root, text);
  (source, start(~root, ~nested, source), actions);
};

/* A zoomed edit, selection or move has the same address in a second
   program. The measured braces also check the extent of the view. */
let histories =
  history_law(
    ~slow_cases=EditorPrograms.in_module(`Slow),
    "mixed edits agree on the full program, both carets and the focused member",
    EditorPrograms.in_module(`Quick),
    generated,
  );

/* Clicking in a zoom at either root keeps the same agreement even
   when the body is empty or an unfinished member changes its extent. */
let clicked_histories =
  history_law(
    ~slow_cases=clicks(`Slow),
    "a zoom at either root follows the caret and edits the program",
    clicks(`Quick),
    clicked,
  );

/* Undo an edit made outside the zoom. Keep the member the user has
   since opened, including its module and the caret inside that module. */
let restore = () =>
  Test_SaveLeft.with_clean_store(
    () =>
      with_slide(
        "let a = 1 in\nmodule M = {module N = {let x = a; let y = x}} in M.N.y",
        (m, rows) => {
        let inner = List.hd_exn(List.nth_exn(rows, 1).children);
        let y = List.nth_exn(inner.children, 1).id;
        let changed =
          key(
            key(m, Move(Point(Util.Point.mk(~row=0, ~col=9), None))),
            Insert("2"),
          );
        let (body, z) = enter(changed, inner);
        let opened = show(z, y);
        let before = step(opened, Globals(Undo));
        check(string, "outer edit undone", U.text_of(m), U.text_of(before));
        let again = step(before, Globals(Redo));
        check(
          string,
          "outer edit redone",
          U.text_of(changed),
          U.text_of(again),
        );
        Editors.Store.save(~autosave=false, again.current.editors);
        let reloaded = Frames.finish(Updated.return(History.Model.load()));
        List.iter(
          [before, again, reloaded],
          ~f=after => {
            check(bool, "same inner module", true, inside(after, body));
            visible(after, [y]);
            scope(body, after);
          },
        );
      }),
    (),
  );

let f12 = m => {
  let prior = FocusEffect.scheduled^;
  Exn.protect(
    ~finally=() => FocusEffect.scheduled := prior,
    ~f=
      () => {
        FocusEffect.scheduled := None;
        let actual = press(m, "F12");
        check(
          bool,
          "schedule cell focus",
          true,
          Poly.equal(FocusEffect.scheduled^, Some(Cell)),
        );
        actual;
      },
  );
};

/* Leave a reloaded inner module by following its free name. The next
   key belongs to the same binding as in a whole slide. */
let leave_and_reload = () =>
  Test_SaveLeft.with_clean_store(
    () =>
      with_slide(
        "let a = 1 in\nmodule M = {module N = {let x = a}} in\nM.N.x",
        (m, rows) => {
        let inner = List.hd_exn(List.nth_exn(rows, 1).children);
        let (body, z) = enter(m, inner);
        Editors.Store.save(~autosave=false, z.current.editors);
        let back = Frames.finish(Updated.return(History.Model.load()));
        visible(back, [body]);
        scope(body, back);
        let source = Zipper.zip(zipper(m));
        let origin = span(m, body).origin;
        let point = Util.Point.mk(~row=origin.row, ~col=origin.col + 9);
        let whole = key(m, Move(Point(point, None)));
        let here = click(back, body, 0, 8);
        same_editor("at the use of a", source, whole, here);
        let expected = key(whole, Move(Goal(BindingSiteOfIndicatedVar)));
        let actual = f12(here);
        visible(actual, []);
        check(bool, "outside", true, Option.is_none(stack(actual).zoom));
        check(int, "at outer binding", 0, fst(site(actual)).row);
        same_editor("F12 from N", source, expected, actual);
        same_editor(
          "next key",
          source,
          key(expected, Insert("b")),
          press(actual, "b"),
        );
      }),
    (),
  );

let separators = limit =>
  QCheck.(
    quad(
      bool,
      bool,
      pair(int_bound(limit), int_bound(limit)),
      int_bound(9),
    )
  );

/* A typed closing brace can move the next member outside the
   module. Compare there and after each digit sent to the new site. */
let closer =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~slow_cases=separators(6),
    "typing a closer between members and continuing agrees with the whole",
    separators(1),
    ((mod_root, at_separator, (above, below), n)) => {
      let root = mod_root ? Sort.Mod : Exp;
      let member = i =>
        (at_separator ? "  let x" : "let x") ++ Int.to_string(i) ++ " = 0";
      let count = above + 1 + below + (at_separator ? 1 : 0);
      let lines =
        List.init(count, ~f=i => member(i) ++ ";\n") |> String.concat;
      let text =
        "module M = {\n"
        ++ lines
        ++ "let a = 1\n}"
        ++ (mod_root ? at_separator ? "; 3" : "" : " in M.a");
      let source = OutlineHarness.seg(~root, text);
      let m = page(~root, source);
      let entry =
        List.hd_exn(Outline.build(~root, Outline.create(), source));
      let (body, z) = enter(m, entry);
      let row = above + 2;
      let col = at_separator ? String.length(member(above + 1)) : 0;
      let here = click(z, body, row, col);
      let whole = key(m, Move(Point(Util.Point.mk(~row, ~col), None)));
      same_editor("before the closer", source, whole, here);
      let run = ((here, whole), a) => {
        let expected = key(whole, a);
        let actual = key(here, a);
        same_editor(Action.show(a), source, expected, actual);
        retained(here, actual);
        if (inside(here, body)) {
          scope(body, actual);
        };
        (actual, expected);
      };
      let closed = run((here, whole), Action.Insert("}"));
      let braces = m => String.count(U.text_of(m), ~f=Char.equal('}'));
      if (braces(fst(closed)) != braces(m) + 1) {
        QCheck.Test.fail_report("no closing brace was typed");
      };
      ignore(
        List.fold(
          [Action.Insert(Int.to_string(n)), Insert("2")],
          ~init=closed,
          ~f=run,
        ),
      );
      true;
    },
  );

/* A new right side can absorb the following let until its semicolon
   is typed. Compare the two editors at every intermediate spelling. */
let interrupted = () => {
  let source =
    OutlineHarness.seg("module M = {\n  let a = 1;\n  let c = 3\n} in M.c");
  let m = page(source);
  let (body, zoom) =
    enter(m, List.hd_exn(Outline.build(Outline.create(), source)));
  let at = click(zoom, body, 1, 12);
  let whole = key(m, Move(Point(Util.Point.mk(~row=1, ~col=12), None)));
  same_editor("after a", source, whole, at);
  let run = ((plain, zoom), a) => {
    let next = key(plain, a);
    let here = key(zoom, a);
    same_editor(Action.show(a), source, next, here);
    retained(zoom, here);
    check(bool, "still zoomed", true, inside(here, body));
    (next, here);
  };
  let (_, here) =
    List.fold(
      [
        Action.Insert(Token.linebreak),
        ...Test_Editing.string_to_ltr_actions("let b =2;"),
      ],
      ~init=(whole, at),
      ~f=run,
    );
  check(
    string,
    "a new sibling",
    "module M = {\n  let a = 1;\n  let b =2;\n  let c = 3\n} in M.c",
    U.text_of(here),
  );
};

/* The gap in {} accepts indentation and the next key stays inside it. */
let empty_indent = () =>
  with_slide("module M = {} in M", (m, rows) => {
    let (body, z) = enter(m, List.hd_exn(rows));
    let whole = key(m, Move(Point(Util.Point.mk(~row=0, ~col=12), None)));
    let at = key(key(whole, Insert(" ")), Insert(" "));
    let after = key(z, AdjustIndent(Right, Always));
    check(bool, "same zoom", true, inside(after, body));
    check(int, "two columns", fst(site(at)).col, fst(site(after)).col);
    check(
      string,
      "indented inside",
      "module M = {  ?} in M",
      U.text_of(after),
    );
    let outdent = key(after, AdjustIndent(Left, Always));
    check(bool, "still inside after outdent", true, inside(outdent, body));
    check(
      string,
      "typed after outdent",
      "module M = {7} in M",
      U.text_of(key(outdent, Insert("7"))),
    );
    let filled = key(after, Insert("7"));
    check(
      string,
      "typed inside",
      "module M = {  7} in M",
      U.text_of(filled),
    );
    same_editor(
      "type after indent",
      Zipper.zip(zipper(m)),
      key(at, Insert("7")),
      filled,
    );
    let undo = m => step(m, Globals(Undo));
    let before = undo(undo(filled));
    check(bool, "still inside", true, inside(before, body));
    same_editor("before indent", Zipper.zip(zipper(m)), whole, before);
  });

let empty_comment = () =>
  with_slide("module M = {} in 0", (m, rows) => {
    let (body, z) = enter(m, List.hd_exn(rows));
    List.iter(
      [
        Action.ToggleLineComment,
        AdjustIndent(Left, Always),
        Format(Indent),
        Format(Spacing),
        Format(Pretty),
      ],
      ~f=a => {
        let after = key(z, a);
        check(string, Action.show(a), U.text_of(m), U.text_of(after));
        check(bool, "same zoom", true, inside(after, body));
        same_editor(Action.show(a), Zipper.zip(zipper(m)), z, after);
      },
    );
  });
let probe_delete = () =>
  with_slide("module M = {1} in 0", (m, rows) => {
    let (body, z) = enter(m, List.hd_exn(rows));
    let at = key(key(z, Select(All)), Paste("^^probe()"));
    let a = Action.Destruct(Local(Left, ByChar));
    let expected = key(leave(at), a);
    let after = key(at, a);
    check(int, "one probe", 1, List.length(zipper(at).refractors.manuals));
    check(
      int,
      "past the brace and the probed hole",
      span(at, body).origin.col + 2,
      fst(site(at)).col,
    );
    check(
      string,
      "the probe goes and the braces stay",
      "module M = {} in 0",
      U.text_of(after),
    );
    same_editor(
      "backspace after a probe",
      MakeTerm.semantic_source(zipper(at)),
      expected,
      after,
    );
  });

/* Reuse of the measured pieces must include a selection, where
   assembling again would walk the neighbours a second time. */
let visit_keys = (actions, ()) => {
  let run = view =>
    with_slide("module M = {let x = 1234; let y = 0} in M.x", (m, rows) => {
      let entry = List.hd_exn(rows);
      let at =
        switch (view) {
        | `Whole =>
          key(m, Move(Point(Util.Point.mk(~row=0, ~col=21), None)))
        | `Member =>
          let (x, z) = open_one(snd(enter(m, entry)), entry);
          click(z, x, 0, 9);
        | `Body =>
          let (id, z) = enter(m, entry);
          click(z, id, 0, 9);
        | `Slide => click(show(m, entry.id), entry.id, 0, 21)
        };
      per_key(at, actions);
    });
  let whole = run(`Whole);
  List.iter(
    [("body", `Body), ("member", `Member), ("top", `Slide)],
    ~f=((name, view)) =>
    no_extra_work(name, whole, run(view))
  );
};
let select_one = Action.Select(Resize(Local(Right, ByChar)));
let sequence =
  visit_keys([
    Insert("8"),
    Destruct(Local(Left, ByChar)),
    Destruct(Local(Right, ByChar)),
    select_one,
    Insert("7"),
    Move(Local(Left, ByChar)),
    Paste("99"),
    Probe(ToggleManual),
  ]);

/* Wrapping a selection that ends inside the let keyword must still
   draw a usable editor after every key, including the opening brace. */
let wrap_keyword = (view, ()) => {
  let text = "let y = 1 in y";
  let zoom = Poly.equal(view, `Zoom);
  let program = zoom ? "module M = {" ++ text ++ "} in M" : text;
  with_slide(
    program,
    (m, rows) => {
      let entry = List.hd_exn(rows);
      let initial =
        switch (view) {
        | `Slide =>
          key(m, Move(Point(Util.Point.mk(~row=0, ~col=4), None)))
        | `Pane => click(show(m, entry.id), entry.id, 0, 4)
        | `Zoom =>
          let (body, z) = enter(m, entry);
          click(z, body, 0, 4);
        };
      List.iter(
        [2, 4],
        ~f=n => {
          let select = m => frame(m, ~shift=true, m, "ArrowLeft");
          let selected = Fn.apply_n_times(~n, select, initial);
          check(
            int,
            "the selection reached the keyword",
            fst(site(initial)).col - n,
            fst(site(selected)).col,
          );
          let after = frame(selected, ~shift=true, selected, "{");
          let _next_frame = frame(after);
          let wrapped = n == 2 ? "le {t } y = 1 in y" : "{let? } y = 1 in y";
          check(
            string,
            "braces around the selected letters",
            zoom ? "module M = {" ++ wrapped ++ "} in M" : wrapped,
            U.text_of(after),
          );
        },
      );
    },
  );
};
/* Buffer commands mean this editor. Run the same command on the
   members on their own, then compare all three parts of the slide. */
let bounded = (before, members, after, action, ()) =>
  with_slide(
    before ++ members ++ after,
    (m, rows) => {
      let entry = List.find_exn(rows, ~f=r => Option.is_some(r.body));
      let (body, z) = enter(m, entry);
      let plain = page(~root=Mod, OutlineHarness.seg(~root=Mod, members));
      let run = m => key(key(m, Move(Start)), action);
      let expected = U.text_of(run(plain));
      check(
        bool,
        "the command changes the members",
        false,
        String.equal(expected, U.text_of(plain)),
      );
      let actual = run(z);
      check(
        string,
        Action.show(action),
        before ++ expected ++ after,
        U.text_of(actual),
      );
      check(bool, "still in the same module", true, inside(actual, body));
    },
  );

let indent = d =>
  bounded(
    "  module M = {",
    " let a = 1 ",
    "} in M",
    AdjustIndent(d, Always),
  );
let spacing =
  bounded(
    "let   outside   =   ?   in\nmodule M = {",
    "\n  let   a =     1\n",
    "} in\nM.a + outside",
    Format(Spacing),
  );
let complete =
  bounded(
    "module M = {",
    " let a = if true ",
    "} in if true",
    ApplyCompletion(All),
  );

let manuals = m => zipper(m).refractors.manuals;
let with_probes = run =>
  with_slide(
    "let f(x) = x + 2 in\nmodule M = {\n  let a = f(3)\n} in\nM.a", (m, rows) => {
    let probe = m => key(m, Probe(ToggleManual));
    let out =
      probe(key(m, Move(Point(Util.Point.mk(~row=0, ~col=16), None))));
    check(int, "outside", 1, List.length(manuals(out)));
    let (body, z) = enter(out, List.nth_exn(rows, 1));
    let both = probe(click(z, body, 1, 11));
    check(int, "outside and inside", 2, List.length(manuals(both)));
    run(out, both, List.nth_exn(rows, 1));
  });

/* Remove every probe in the editor and keep the very same probes outside. */
let remove_probes = () =>
  with_probes((out, both, _) => {
    let id =
      List.find_map(manuals(both), ~f=((id, _)) =>
        Id.Map.find_exn(editor(both).statics.info_map, id)
        |> Language.Sample.Focus.cur_var_ap
      )
      |> Option.value_exn;
    let call = Language.CallStack.extend(id, []);
    let pinned = key(both, Probe(Pin(call, id)));
    let focus = m => zipper(m).refractors.sample_focus;
    check(
      bool,
      "span pinned",
      true,
      Option.is_some(focus(pinned).pinned_span),
    );
    let left = key(pinned, Probe(RemoveAll));
    check(
      bool,
      "stack released",
      true,
      Option.is_none(focus(left).pinned_stack),
    );
    check(
      bool,
      "span released",
      true,
      Option.is_none(focus(left).pinned_span),
    );
    check(
      bool,
      "only the outside probe",
      true,
      Poly.equal(manuals(out), manuals(left)),
    );
  });

/* Press the bar's button with automatic probes enabled. It sends
   page actions as well as the command to the active editor. */
let clear_button = m => {
  let m = step(m, Globals(Set(SetAutoprobe(All))));
  page_events(
    m,
    [
      node => {
        let button =
          H.select_first_exn(node, ~selector="#sample-focus-bar .clear-all");
        H.trigger(button, ~event_name="onpointerdown");
      },
    ],
  );
};

let probe_targets = m =>
  List.map(manuals(m), ~f=fst)
  @ Id.Map.keys(zipper(m).refractors.multis.ids);

let cleared = m =>
  List.iter([Action.Probe(RemoveAll), Reparse], ~f=a =>
    check(int, Action.show(a), 0, List.length(probe_targets(key(m, a))))
  );

/* A deleted target is never a probe in a neighbour. */
let deleted_probe = (zoomed, toggle, ()) => {
  let program = zoomed ? "module M = {1} in M" : "1";
  with_slide(
    program,
    (m, rows) => {
      let entry = List.hd_exn(rows);
      let opened = zoomed ? snd(enter(m, entry)) : show(m, entry.id);
      let placed = key(key(opened, Move(End)), Probe(toggle));
      let old = List.hd_exn(probe_targets(placed));
      let changed = key(key(placed, Select(All)), Insert("x"));
      let written = Segment.IDs.all(Zipper.zip(zipper(changed)));
      check(
        bool,
        "the target is gone",
        false,
        List.mem(written, old, ~equal=Id.equal),
      );
      check(
        bool,
        "still in the editor",
        true,
        Option.is_some(CellStack.current(stack(changed))),
      );
      cleared(changed);
    },
  );
};

/* Selecting several members can probe the body as a whole. */
let body_probe = () =>
  with_slide("module M = {let x = 1; let y = 2} in M", (m, rows) => {
    let entry = List.hd_exn(rows);
    let (body, z) = enter(m, entry);
    let on = key(key(z, Select(All)), Probe(ToggleManual));
    let anchors = m => List.map(probe_targets(m), ~f=Id.to_string);
    check(
      list(string),
      "anchored at braces",
      [Id.to_string(body)],
      anchors(on),
    );
    let (_, only) = open_one(on, entry);
    check(
      list(string),
      "keep it in a member",
      anchors(on),
      anchors(key(only, Probe(RemoveAll))),
    );
    cleared(on);
  });

let automatic = () =>
  with_probes((with_x, both, entry) => {
    let mode = m => m.History.Model.current.globals.settings.autoprobe_mode;
    let all = clear_button(leave(both));
    check(
      bool,
      "whole slide turns off auto probes",
      true,
      AutoProbe.equal(mode(all), Off),
    );
    check(
      int,
      "whole slide clears every probe",
      0,
      List.length(manuals(all)),
    );
    List.iter(
      [both, snd(open_one(both, entry))],
      ~f=m => {
        let after = clear_button(m);
        check(
          bool,
          "keep the automatic mode outside the view",
          true,
          AutoProbe.equal(mode(after), All),
        );
        check(
          bool,
          "keep only the outside manual probe",
          true,
          Poly.equal(manuals(with_x), manuals(after)),
        );
      },
    );
  });

let saved = (m: History.Model.t) => {
  let settings = m.current.globals.settings;
  switch (
    ScratchMode.Persist.load_scratchpad(~settings, "scratch", "Cells").kind
  ) {
  | Code(c) => c.stack
  | Drv(_) => fail("expected a code slide")
  };
};

/* Main arms the save alarm only for is_edit. Each view change must
   survive that save without adding a step to the program's history. */
let autosave = () =>
  Test_SaveLeft.with_clean_store(
    () =>
      with_slide("module M = {let a = 1; let b = 2} in M", (m, rows) => {
        let entry = List.hd_exn(rows);
        let body = Option.value_exn(entry.body);
        let a = List.hd_exn(entry.children).id;
        let b = List.last_exn(entry.children).id;
        let actions: list(CellStack.action) = [
          Zoom(body),
          Open(a),
          Open(b),
          Close(a),
          Join,
          ZoomOut,
          Open(entry.id),
          Join,
        ];
        let one = (m, action) => {
          let u = Frames.update(m, act(action));
          let after = Frames.finish(u);
          if (u.is_edit) {
            Editors.Store.save(~autosave=true, after.current.editors);
          };
          let previous = saved(after);
          let state = (s: CellStack.t) => (s.zoom, s.ids);
          check(
            bool,
            "view changed",
            false,
            Poly.equal(state(stack(m)), state(stack(after))),
          );
          check(
            bool,
            "saved " ++ CellStack.show_action(action),
            true,
            Poly.equal(state(stack(after)), state(previous)),
          );
          check(int, "no program undo step", 0, U.undo_len(after));
          after;
        };
        ignore(List.fold(actions, ~init=m, ~f=one));
      }),
    (),
  );

/* Undo restores the caret just before the undone edit. At a shared
   boundary its pane is part of that address. Keep both panes open. */
let edge_history = (edit_b, ()) =>
  with_slide("module M = {\n  let a = 1;\n  let b = 2\n} in M", (m, rows) => {
    let entry = List.hd_exn(rows);
    let (_, z) = enter(m, entry);
    let a = List.hd_exn(entry.children).id;
    let b = List.last_exn(entry.children).id;
    let at_end = (m, id) => key(show(m, id), Move(End));
    let at_a = at_end(z, a);
    let after_a = key(at_a, Insert(" "));
    let at_b = at_end(after_a, b);
    let live = edit_b ? key(at_b, Insert(" ")) : at_b;
    let before = edit_b ? at_b : at_a;
    let check_site = (expected, actual) => {
      visible(actual, [a, b]);
      check(string, "program", U.text_of(expected), U.text_of(actual));
      check(
        bool,
        "same program position",
        true,
        Poly.equal(site(expected), site(actual)),
      );
      check(
        bool,
        "same pane",
        true,
        CellStack.active(stack(actual), List.hd_exn(stack(expected).ids)),
      );
    };
    let undone = step(live, Globals(Undo));
    check_site(before, undone);
    check_site(live, step(undone, Globals(Redo)));
  });

let fold_at = (m, id) =>
  key(
    key(m, Move(Goal(TileId(id)))),
    Project(SetIndicated(Specific(Fold))),
  );

let folded = run =>
  with_slide("module M = { let a = 1 } in M", (m, rows) => {
    let entry = List.hd_exn(rows);
    let f = fold_at(m, Option.value_exn(entry.body));
    check(
      string,
      "folded",
      "module M = ^^fold({ let a = 1 }) in M",
      U.text_of(f),
    );
    let src = MakeTerm.semantic_source(zipper(f));
    let row = List.hd_exn(Outline.build(Outline.create(), src));
    run(m, entry, f, row);
  });

/* Folding hides code, not its definition or the definitions it contains. */
let folded_rows = () =>
  folded((_, entry, _, row) => {
    check(string, "same names", "M [a]", OutlineHarness.show([row]));
    check(
      bool,
      "same body",
      true,
      Option.equal(Id.equal, entry.body, row.body),
    );
    check(
      bool,
      "same target",
      true,
      Id.equal(
        List.hd_exn(entry.children).id,
        List.hd_exn(row.children).id,
      ),
    );
  });

/* Each destination behind a fold must work. Undo puts the fold back. */
let through_fold = (action, ()) =>
  folded((m, entry, f, row) => {
    let a = List.hd_exn(entry.children).id;
    let after =
      switch (action) {
      | `Zoom => snd(enter(f, row))
      | `Jump => step(f, Globals(JumpToTile(a)))
      | `Open => show(f, a)
      };
    check(string, "exposed", U.text_of(m), U.text_of(after));
    switch (action) {
    | `Zoom =>
      check(
        string,
        "members",
        " let a = 1 ",
        OutlineHarness.text(contents(after)),
      )
    | `Open
    | `Jump =>
      visible(after, Poly.equal(action, `Open) ? [entry.id] : []);
      let there = step(m, Globals(JumpToTile(a)));
      check(bool, "at a", true, Poly.equal(site(there), site(after)));
    };
    check(
      string,
      "undo restores fold",
      U.text_of(f),
      U.text_of(step(after, Globals(Undo))),
    );
  });

/* Opening the inner implementation exposes the two folds leading to
   it, while a folded sibling and the original probe survive the trip. */
let nested_folds = () =>
  with_slide(
    "module M = {module N = {let a = 1}; module P = {}} in M", (m, rows) => {
    let entry = List.hd_exn(rows);
    let n = List.hd_exn(entry.children);
    let brace = (e: Outline.entry) => Option.value_exn(e.body);
    let p = fold_at(m, brace(List.last_exn(entry.children)));
    let probed =
      key(key(p, Move(Goal(TileId(brace(n))))), Probe(ToggleManual));
    let probes = m => zipper(m).refractors.manuals;
    check(
      int,
      "on the inner implementation",
      1,
      List.length(probes(probed)),
    );
    let both = fold_at(fold_at(probed, brace(n)), brace(entry));
    let src = MakeTerm.semantic_source(zipper(both));
    let folded = List.hd_exn(Outline.build(Outline.create(), src));
    check(
      string,
      "all names",
      "M [N [a], P]",
      OutlineHarness.show([folded]),
    );
    let (_, after) = enter(both, List.hd_exn(folded.children));
    check(
      string,
      "only P still folded",
      U.text_of(probed),
      U.text_of(after),
    );
    check(
      bool,
      "same probe",
      true,
      Poly.equal(probes(probed), probes(after)),
    );
    check(
      string,
      "one undo",
      U.text_of(both),
      U.text_of(step(after, Globals(Undo))),
    );
  });

/* Hidden braces affect the indentation level of a visible line.
   Only a visible line break can be consumed. */
let backspace = (members, member, by, ()) => {
  let source = OutlineHarness.seg("module M = {" ++ members ++ "} in M");
  let entry = List.hd_exn(Outline.build(Outline.create(), source));
  let (body, z) = enter(page(source), entry);
  let (id, here) = member ? open_one(z, entry) : (body, z);
  let at = Util.Point.mk(~row=1, ~col=2);
  let plain = key(page(source), Move(Point(at, None)));
  let pane = click(here, id, 1, 2);
  same_editor("placement", source, plain, pane);
  let erase = m => key(m, Destruct(Local(Left, by)));
  let expected = erase(plain);
  check(
    bool,
    "a visible indent was removed",
    false,
    String.equal(U.text_of(plain), U.text_of(expected)),
  );
  let actual = erase(pane);
  same_editor("Backspace", source, expected, actual);
  check(bool, "kept the zoom", true, inside(actual, body));
};

/* Opening a quote retypes its contents in the surrounding grammar. */
let unwrap = (member, edge, action, ()) => {
  let source = OutlineHarness.seg("module M = {\"}\"} in M");
  let next = Mixed.advance(Mixed.counts(), source);
  let at = next(start(~member, source), Move(edge));
  let after = next(at, action);
  check(
    string,
    "removed the quotes",
    "module M = {}} in M",
    OutlineHarness.text(Zipper.zip(zipper(after.actual))),
  );
};

/* Retyping the braces inside this comment can change their partners
   without changing any of the printed text. */
let uncomment = () => {
  let source = OutlineHarness.seg("module M = {{1}} in M");
  let next = Mixed.advance(Mixed.counts(), source);
  let first = start(source);
  let typed = next(first, Insert("("));
  let comment = next(typed, ToggleLineComment);
  check(
    bool,
    "commented",
    true,
    String.contains(U.text_of(comment.actual), '#'),
  );
  let after = next(comment, Destruct(Local(Left, ByChar)));
  check(
    bool,
    "unwrapped",
    false,
    String.contains(U.text_of(after.actual), '#'),
  );
};

/* Typing beyond a separator opens another pane. Its left edge and
   its predecessor's right edge have the same program address. */
let typed_pane = () => {
  let source = OutlineHarness.seg("module M = {let x = 1; let y = 2} in M");
  let next = Mixed.advance(Mixed.counts(), source);
  let first = start(~member=true, source);
  let x = List.hd_exn(ids(first.actual));
  let typed = next(next(first, Move(End)), Insert("1"));
  let panels = ids(typed.actual);
  check(int, "the typed pane and x", 2, List.length(panels));
  let crossing = next(typed, Move(Start));
  let back = next(crossing, Move(Local(Left, ByChar)));
  check(bool, "into x", true, CellStack.active(stack(back.actual), x));
  let returned = next(back, Move(Local(Right, ByToken)));
  check(
    bool,
    "back to the new item",
    true,
    CellStack.active(stack(returned.actual), List.last_exn(panels)),
  );
};

/* Count the refresh after inserting a digit in the first member.
   Also stress the distribution of marks with one of each per item. */
module Refresh = {
  let series = n => {
    let member = i =>
      "let x" ++ Int.to_string(i) ++ " = " ++ Int.to_string(i + 1);
    let text =
      "module M = {"
      ++ String.concat(~sep=";", List.init(n, ~f=member))
      ++ "} in M.x0";
    let seg = Option.value_exn(FastParse.of_text(~root=Exp, text));
    let top = List.hd_exn(Outline.build(Outline.create(), seg));
    let ids = List.map(top.children, ~f=r => r.id);
    check(int, "members", n, List.length(ids));
    let at = Zipper.unzip(seg);
    let goal =
      Util.Point.mk(
        ~row=0,
        ~col=String.length("module M = {" ++ member(0)),
      );
    let z =
      Option.value_exn(
        Move.to_point(~measured=CachedSyntax.init(at).measured, ~goal, at),
      );
    let after =
      switch (
        Test_Editing.perform_one(
          ~statics=CachedStatics.empty,
          Insert("1"),
          z,
        )
      ) {
      | Ok(after) => after
      | Error(_) => fail("first insert refused")
      };
    check(
      bool,
      "first value edited",
      true,
      String.is_substring(
        OutlineHarness.text(Zipper.unselect_and_zip(after)),
        ~substring="x0 = 11;",
      ),
    );
    (Option.value_exn(top.body), ids, z, after);
  };

  let model = (ids, z) => {
    let editor = Editor.Model.mk(~root=Exp, z);
    let w = CellEditor.Model.mk(editor);
    let rows = Id.Map.of_alist_exn(List.map(ids, ~f=id => (id, 2)));
    let missing_shards =
      List.map(ids, ~f=id =>
        Option.value_exn(TermData.root_tile(id, editor.syntax.term_data))
      );
    let syntax = {
      ...editor.syntax,
      refractor_rows: rows,
      missing_shards,
      measured:
        Measured.of_program_segment(
          editor.syntax.segment,
          editor.syntax.shape_map,
          rows,
        ),
    };
    let statics = {
      ...w.editor.statics,
      error_ids: ids,
      warning_ids: List.rev(ids),
    };
    {
      ...w,
      editor: {
        ...w.editor,
        editor: {
          ...editor,
          syntax,
        },
        statics,
      },
    };
  };

  let same =
      (
        chosen,
        dense,
        changed: CellEditor.Model.t,
        s: CellStack.t,
        fresh: CellStack.t,
      ) => {
    check(
      bool,
      "same panes",
      true,
      List.equal(Id.equal, chosen, List.map(s.panes, ~f=fst)),
    );

    List.iter2_exn(
      s.panes,
      fresh.panes,
      ~f=((id, p), (_, q)) => {
        displayed_marks(changed.editor, p);
        let syn = p.editor.syntax;
        let want = dense ? [id] : [];
        let here = List.equal(Id.equal, want);
        check(
          bool,
          "local marks and drawers",
          true,
          here(p.statics.error_ids)
          && here(p.statics.warning_ids)
          && here(List.map(syn.missing_shards, ~f=t => t.id))
          && here(Id.Map.keys(syn.refractor_rows)),
        );
        check(
          bool,
          "same as fresh",
          true,
          Poly.equal(
            (syn.segment, syn.measured.rows),
            (q.editor.syntax.segment, q.editor.syntax.measured.rows),
          ),
        );
      },
    );
  };
  let readings = () =>
    CellStack.Work.[closed^, drawers^, marks^, layouts^, zips^];
  let counts = (n, ()) => {
    let (zoom, ids, z, after) = series(n);
    let measure = dense => {
      let marks = dense ? ids : [];
      let before = model(marks, z);
      let changed = model(marks, after);
      List.map(
        [1, 5],
        ~f=k => {
          let chosen = List.take(ids, k);
          let empty = CellStack.restore(~zoom, chosen);
          let initial = CellStack.refresh(empty, before);
          let first = readings();
          let s = CellStack.refresh(initial, changed);
          let costs = List.map2_exn(readings(), first, ~f=(-));
          Stdio.printf(
            "n=%d panes=%d dense=%b closed,drawer,mark,layout,zip=%s\n",
            n,
            k,
            dense,
            String.concat(~sep=",", List.map(costs, ~f=Int.to_string)),
          );
          same(chosen, dense, changed, s, CellStack.refresh(empty, changed));
          let size =
            List.sum((module Int), s.panes, ~f=((_, p)) =>
              List.length(Segment.ids(p.editor.syntax.segment))
            );
          /* A member has four outer pieces and three inside its binder.
             Each synthetic list has one mark per member. */
          (costs, [4 * n, dense ? size : 0, 3 * List.length(marks), 1, 0]);
        },
      );
    };
    let runs = measure(false) @ measure(true);
    List.iter(
      runs,
      ~f=((costs, bound)) => {
        check(int, "one changed layout", 1, List.nth_exn(costs, 3));
        if (!List.for_all2_exn(costs, bound, ~f=(<=))) {
          check(
            list(int),
            "one pass over the closed spine and marks, one changed pane",
            bound,
            costs,
          );
        };
      },
    );
  };
};

let tests = (
  "Module zoom",
  [
    test_case(
      "zoom, reload and F12 from a nested module",
      `Quick,
      leave_and_reload,
    ),
    test_case("indent an empty module", `Quick, empty_indent),
    test_case("step into a member or an outer function", `Quick, step_into),
    test_case("edit a member and jump out to a", `Quick, edit),
    test_case(
      "skip the signature",
      `Quick,
      signature("module M : { let x : Int } = ", " in M.x"),
    ),
    test_case("stale or unfinished destinations", `Quick, stale),
    test_case("a real brace enables zoom at once", `Quick, button),
    test_case("the stop at both hidden braces", `Quick, edges),
    test_case("delete the token under an inner caret", `Quick, inner),
    test_case("dismiss an offer at either brace", `Quick, offer),
    test_case("delete to the opening brace", `Quick, line),
    test_case("comment only the visible line", `Quick, line_comment),
    test_case(
      "select the visible body with either command",
      `Quick,
      select_all,
    ),
    test_case("type in an empty module and undo", `Quick, empty),
    test_case("one edit inside a module costs one check", `Slow, key_work),
  ]
  @ direct
  @ histories
  @ clicked_histories
  @ [
    test_case(
      "keep the inner member through undo, redo and reload",
      `Quick,
      restore,
    ),
  ]
  @ closer
  @ [
    test_case("a new member before c", `Quick, interrupted),
    test_case("empty comment", `Quick, empty_comment),
    test_case("backspace after a probe", `Quick, probe_delete),
    test_case(
      "no second assembly for Shift+Right",
      `Quick,
      visit_keys([select_one]),
    ),
    test_case("compare key work at the same site", `Slow, sequence),
    test_case("wrap part of let in the slide", `Quick, wrap_keyword(`Slide)),
    test_case("wrap part of let in a pane", `Quick, wrap_keyword(`Pane)),
    test_case("wrap part of let while zoomed", `Quick, wrap_keyword(`Zoom)),
    test_case("outdent only inside the zoom", `Quick, indent(Left)),
    test_case("indent only inside the zoom", `Quick, indent(Right)),
    test_case("format only inside the zoom", `Quick, spacing),
    test_case("complete only inside the zoom", `Quick, complete),
    test_case("remove probes only inside the zoom", `Quick, remove_probes),
    test_case("save zoom, open, close and join", `Quick, autosave),
    test_case(
      "undo at a's shared edge after visiting b",
      `Quick,
      edge_history(false),
    ),
    test_case(
      "undo an edit in b after editing a",
      `Quick,
      edge_history(true),
    ),
    test_case(
      "signature after the implementation",
      `Quick,
      signature("module M = (", " : { let x : Int }) in M.x"),
    ),
    test_case(
      "a let with a signed module",
      `Quick,
      signature("let m = ((", ") : { let x : Int }) in m.x"),
    ),
    test_case(
      "nested signatures",
      `Quick,
      signature(
        "module M = ((",
        " : { let x : Int }) : { let x : Int }) in M.x",
      ),
    ),
    test_case("folded module still has a member", `Quick, folded_rows),
    test_case("zoom through a fold", `Quick, through_fold(`Zoom)),
    test_case("jump through a fold", `Quick, through_fold(`Jump)),
    test_case("open through a fold", `Quick, through_fold(`Open)),
    test_case("two enclosing folds and one sibling", `Quick, nested_folds),
    test_case("folds in the parsed outline", `Quick, () =>
      folded((_, _, f, _) =>
        ignore(Test_OutlinePaths.history(~root=Exp, zipper(f)))
      )
    ),
    test_case("refresh after an edit among ten", `Quick, Refresh.counts(10)),
    test_case("refresh after an edit among 100", `Slow, Refresh.counts(100)),
    test_case(
      "refresh after an edit among 1000",
      `Slow,
      Refresh.counts(1000),
    ),
    test_case(
      "backspace at the first member",
      `Quick,
      backspace("\n  let x = 1", false, ByChar),
    ),
    test_case(
      "backspace in the open member",
      `Quick,
      backspace("\n  let x = 1", true, ByChar),
    ),
    test_case(
      "one indent unit in the zoom",
      `Quick,
      backspace("\n  let x = 1", false, BySmart),
    ),
    test_case(
      "comment indentation in the zoom",
      `Quick,
      backspace("#(x\n  y)# let x = 1", false, ByChar),
    ),
    test_case(
      "indent before an empty body",
      `Quick,
      backspace("\n  ", false, ByChar),
    ),
    test_case(
      "clearing here keeps the global automatic probes",
      `Quick,
      automatic,
    ),
    test_case(
      "clear a replaced probe in a pane",
      `Quick,
      deleted_probe(false, ToggleManual),
    ),
    test_case(
      "clear a replaced multi probe in a pane",
      `Quick,
      deleted_probe(false, ToggleAuto),
    ),
    test_case(
      "clear a replaced probe in a zoom",
      `Quick,
      deleted_probe(true, ToggleManual),
    ),
    test_case(
      "clear a replaced multi probe in a zoom",
      `Quick,
      deleted_probe(true, ToggleAuto),
    ),
    test_case(
      "remove the probe on all members only in the full body",
      `Quick,
      body_probe,
    ),
    test_case(
      "Backspace opens a quoted closing brace",
      `Quick,
      unwrap(false, End, Destruct(Local(Left, ByChar))),
    ),
    test_case(
      "Delete opens a quoted closing brace",
      `Quick,
      unwrap(false, Start, Destruct(Local(Right, ByChar))),
    ),
    test_case(
      "unquote in an open member",
      `Quick,
      unwrap(true, End, Destruct(Local(Left, ByChar))),
    ),
    test_case(
      "Backspace retypes a comment in its enclosing module",
      `Quick,
      uncomment,
    ),
    test_case(
      "Cut on a visible token in a member",
      `Quick,
      unwrap(true, End, Cut),
    ),
    test_case(
      "Shift Backspace on a visible token in a zoom",
      `Quick,
      unwrap(false, End, AdjustIndent(Left, AtBoundary)),
    ),
    test_case("cross a pane opened by typing", `Quick, typed_pane),
  ],
);
