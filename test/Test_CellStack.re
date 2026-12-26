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

let tests = (
  "Cell stack",
  [
    test_case("edits, arrows, undo and reload", `Quick, page),
    test_case("step into a closed function", `Quick, step_into),
    test_case("a type error and a jump across cells", `Quick, jump),
  ],
);
