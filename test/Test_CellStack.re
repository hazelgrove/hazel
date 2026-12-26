open Web;
open Haz3lcore;
open Alcotest;
module U = Test_Undo;

let with_slide = (src, run) =>
  Test_SaveLeft.with_clean_store(
    () =>
      U.with_stub_worker((~step, ~reply as _) => {
        let editor =
          CorpusUtil.seg_of(src)
          |> Zipper.unzip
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
                    row: 1,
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
  });

/* Inserting a closer between members can move the following members
   out of the module. Continue typing wherever the caret ends up. */
let closer =
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    "a closer typed in a zoom has the same effect as in the program",
    QCheck.(triple(int_bound(6), int_bound(6), int_bound(8))),
    ((before, after, digit)) => {
      let (src, move, edits) =
        Test_RoundtripFuzz.stray_closer(before, after, digit);
      with_slide(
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
          let site = m =>
            U.scratchpad_of(m).editor.editor.editor.state.zipper;
          let whole = global(m, move);
          if (!Poly.equal(site(at), site(whole))) {
            QCheck.Test.fail_report("caret moved in " ++ src);
          };
          let expected = U.text_of(List.fold(edits, ~init=whole, ~f=global));
          let actual = U.text_of(List.fold(edits, ~init=at, ~f=local));
          if (String.equal(expected, U.text_of(m))
              || !String.equal(expected, actual)) {
            QCheck.Test.fail_report(
              src ++ "\nwhole\n" ++ expected ++ "\nzoomed\n" ++ actual,
            );
          };
        },
      );
      true;
    },
  );
let tests = (
  "Cell stack",
  [
    test_case("zoom, edit a member, zoom out", `Quick, zoom),
    test_case(
      "zoom: nested, reload, F12 to outside",
      `Quick,
      leave_and_reload,
    ),
    test_case("edits, arrows, undo and reload", `Quick, page),
    test_case("step into a closed function", `Quick, step_into),
    test_case("a type error and a jump across cells", `Quick, jump),
  ]
  @ closer,
);
