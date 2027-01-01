/* A model of the undo and redo stacks. Save the actual state before
   an action. On navigation check the restored state, including the
   identity of every piece, offsets at both ends of the selection,
   spaces held by holes, goal column, folds and probes. */
open Haz3lcore;
open Web;
open Test_EditSequence;

let state = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state;

/* The inline suggestion is a comment with a generated id. Compare the
   text a Tab would take. Recalculation can allocate a fresh id. */
let snapshot = m => {
  let s = state(m);
  let suggestion = TyDi.get_unparsed_buffer(s.zipper);
  let code = {
    ...s,
    zipper: Zipper.clear_unparsed_buffer(s.zipper),
  };
  (suggestion, Perform.sexp_of_state(code));
};

let expect = (which, expected, actual) => {
  let (offer, before) = snapshot(expected);
  let (restored, after) = snapshot(actual);
  if (!Sexp.equal(before, after)) {
    wrong(
      "history",
      which ++ " state",
      Printf.sprintf(
        "before %s\nafter %s",
        Sexp.to_string(before),
        Sexp.to_string(after),
      ),
    );
  };
  if (!Option.equal(String.equal, offer, restored)) {
    wrong(
      "history",
      which ++ " suggestion",
      Printf.sprintf(
        "before %s\nafter %s",
        Option.value(offer, ~default="(none)"),
        Option.value(restored, ~default="(none)"),
      ),
    );
  };
};

let historic = (before, key) =>
  switch (key) {
  | Edit(Copy | Move(_) | Select(_) | Unselect)
  | Undo
  | Redo => false
  | Tab =>
    let z = zipper(before);
    Selection.is_buffer(z.selection)
    || Option.is_some(CompletionQuery.tab_action(z))
    || Zipper.can_put_down(z);
  | Edit(_)
  | PasteClipboard => true
  };

/* Moving dismisses an inline suggestion even when the caret is already at the edge. */
let move_dismisses = (key, after) =>
  switch (key) {
  | Edit(Move(_)) =>
    Option.iter(TyDi.get_unparsed_buffer(zipper(after)), ~f=text =>
      wrong(
        "history",
        "move kept an inline suggestion",
        show_key(key) ++ " left " ++ text,
      )
    )
  | _ => ()
  };

let start = () => {
  let past = ref([]);
  let future = ref([]);
  /* These histories visit one scratchpad or several tutorial lessons. */
  let editor = (m: History.Model.t) =>
    Editors.Model.editor_key(m.current.editors);
  let restore = (which, from, dest, before, after) =>
    switch (from^) {
    | [] => expect(which ++ " at the end", before, after)
    | [saved, ..._] when !String.equal(editor(before), editor(saved)) =>
      if (!phys_equal(before, after)) {
        wrong("history", which, "blocked action changed history");
      }
    | [saved, ...rest] =>
      expect(which, saved, after);
      from := rest;
      dest := [before, ...dest^];
    };
  (before, key, _clipboard, after) => {
    move_dismisses(key, after);
    switch (key) {
    | Undo => restore("undo", past, future, before, after)
    | Redo => restore("redo", future, past, before, after)
    | Edit(_)
    | Tab
    | PasteClipboard =>
      if (!phys_equal(before, after) && historic(before, key)) {
        past := [before, ...past^];
        future := [];
      }
    };
    let length = (which, expected, actual) =>
      if (List.length(expected) != List.length(actual)) {
        wrong(
          "history",
          which ++ " depth",
          Printf.sprintf(
            "expected %d, got %d",
            List.length(expected),
            List.length(actual),
          ),
        );
      };
    length("undo", past^, after.undo_stack);
    length("redo", future^, after.redo_stack);
  };
};

let restores =
  Alcotest.test_case(
    "History around Tab, accept-all, a probe and a fold",
    `Quick,
    () => {
      let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
      let wrap =
        type_keys("if a") @ [Edit(Select(All)), Edit(Insert("("))];
      List.iter([Tab, Edit(ApplyCompletion(All))], ~f=accept =>
        replay(wrap @ [accept, Undo, Redo, Undo, backspace, Undo, accept])
      );
      replay([
        Edit(Paste("1 + 2")),
        Edit(Select(All)),
        Edit(Probe(ToggleManual)),
        Edit(Project(SetIndicated(Specific(Fold)))),
        Undo,
        Undo,
        Redo,
        Redo,
      ]);
    },
  );

let restored_offer =
  Alcotest.test_case(
    "Undo and redo restore the suggestion that Tab would take",
    `Quick,
    () => {
      let word = type_keys("th");
      let dismissed = word @ [left, Edit(Move(Local(Right, ByChar)))];
      let play = (keys, expected) => {
        let observe = start();
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              observe(before, key, clipboard, after);
              if (Poly.equal(key, Tab)) {
                let z = Zipper.clear_buffer(zipper(after));
                Alcotest.(check(string))(
                  "text after Tab",
                  expected,
                  Printer.of_zipper(~holes="", ~concave_holes="", z),
                );
              };
            },
          keys,
        );
      };
      play(word @ [Tab, Undo, Tab], "theorem ");
      play(word @ [Edit(Move(Local(Right, ByChar))), Tab], "th");
      play(dismissed @ [Edit(Insert("x")), Undo, Tab], "th");
      play(dismissed @ [Undo, Redo, Tab], "th");
    },
  );

let probe_cursor =
  Alcotest.test_case(
    "Undo and redo restore the probe cursor around a projector",
    `Quick,
    () => {
      let play = (setup, kind) => {
        let observe = start();
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              let z = zipper(after);
              switch (key) {
              | Edit(Project(_)) =>
                Alcotest.(check(bool))(
                  "projected with an automatic probe",
                  true,
                  !phys_equal(before, after)
                  && !Util.Id.Map.is_empty(z.refractors.multis.ephemerals),
                )
              | _ => ()
              };
              observe(before, key, clipboard, after);
            },
          setup
          @ [
            Edit(Project(SetIndicated(Specific(kind)))),
            Edit(Insert("[")),
            Undo,
            Redo,
            Undo,
            Undo,
            Redo,
            Redo,
          ],
        );
      };
      let literal = (text, kind) => {
        let len = Token.length(text);
        play(
          [
            Edit(Paste(text ++ " +\n 2")),
            click(at(len + 1)),
            Edit(Probe(ToggleAuto)),
            Edit(Select(PointToPoint((at(len), at(0))))),
          ],
          kind,
        );
      };
      literal("1", Slider);
      literal("true", Checkbox);
      literal("\"a\"", TextArea);
      play(
        [
          Edit(Paste("1 :#")),
          Edit(Probe(ToggleAuto)),
          Edit(Select(All)),
          Edit(Copy),
          left,
          PasteClipboard,
          click(at(2)),
          Edit(Insert("\n")),
        ],
        Fold,
      );
    },
  );

/* Formatting can reassemble the selected delimiters into one tile.
   Collapsing either way must still land inside the original delimiter. */
let formatted_selection =
  Alcotest.test_case(
    "A formatted selection keeps the offset inside its boundary word",
    `Quick,
    () => {
      let pretty = Edit(Format(Pretty));
      let up = Edit(Move(Vertical(Up, ByChar)));
      let replay = keys => run(~observe=start(), ~attempt=_ => (), keys);
      replay(
        type_keys("if true then else ")
        @ [
          click(at(12)),
          Edit(Insert("\n")),
          Edit(Select(All)),
          Edit(Move(Local(Right, ByToken))),
          up,
          shift(End),
          pretty,
          up,
        ],
      );
      let collapse = (text, col, range, dir, edits, token, offset) => {
        let observe = start();
        let arrow = Edit(Move(Local(dir, ByChar)));
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              observe(before, key, clipboard, after);
              if (Poly.equal(key, arrow)) {
                let z = zipper(after);
                Alcotest.(check(option(string)))(
                  "word",
                  Some(token),
                  Zipper.caret_token(z),
                );
                Alcotest.(check(bool))(
                  "offset",
                  true,
                  Poly.equal(z.caret, Inner(offset)),
                );
              };
            },
          [Edit(Paste(text)), click(at(col)), shift(range), pretty]
          @ edits
          @ [arrow],
        );
      };
      collapse("if true then else ", 10, End, Left, [Undo, Redo], "then", 1);
      collapse("if true then 2 else 3", 17, Start, Right, [], "else", 1);
      collapse("let x = 1 in x", 11, Start, Right, [], "in", 0);
      collapse(
        "if true then else ",
        10,
        End,
        Left,
        [Edit(Paste("x")), Undo],
        "then",
        1,
      );
      List.iter([Tab, Edit(Put_down)], ~f=accept =>
        collapse(
          "(if true then else ",
          11,
          End,
          Left,
          [accept, Undo, Redo, Undo],
          "then",
          1,
        )
      );
    },
  );

module TutorialHistory = {
  open Test_SaveLeft;

  let histories = {
    QCheck.Gen.(
      QCheck.make(
        ~print=QCheck.Print.list(Law.show_step),
        ~shrink=QCheck.Shrink.list,
        {
          let* last = int_range(1, 2);
          list_size(int_range(4, 25), oneof_weighted(Law.editing(last)));
        },
      )
    );
  };

  let slides = (m: History.Model.t) =>
    switch (m.current.editors) {
    | Tutorial(t) => t
    | _ => QCheck.Test.fail_report("history left Tutorial")
    };

  /* Navigation may change only the lesson in view, including its caret. */
  let only_current = (before, after) => {
    let (a, b) = (slides(before), slides(after));
    if (a.current != b.current) {
      QCheck.Test.fail_report("undo or redo switched lessons");
    };
    List.iteri(List.zip_exn(a.exercises, b.exercises), ~f=(i, (e, other)) =>
      if (i != a.current && !phys_equal(e, other)) {
        QCheck.Test.fail_reportf("undo or redo changed hidden lesson %d", i);
      }
    );
  };

  /* A successful undo followed by redo gives back the same lesson. */
  let round_trip = (before, undone) => {
    let redone = run(undone, redo);
    only_current(undone, redone);
    expect("undo then redo", before, redone);
    if (!Poly.equal(before.current.selection, redone.current.selection)) {
      QCheck.Test.fail_report("undo then redo changed the active cell");
    };
  };

  let take = (observe, m, step: Law.step) => {
    let play = (key: Test_EditSequence.key, action) => {
      let after = run(m, action);
      observe(m, key, "", after);
      after;
    };
    switch (step) {
    | Edit(n) =>
      let text = Int.to_string(n);
      let edited = play(Edit(Paste(text)), Globals(ActiveEditor(Paste(text))));
      if (String.equal(Test_Undo.text_of(m), Test_Undo.text_of(edited))) {
        QCheck.Test.fail_report("paste did not change the lesson");
      };
      edited;
    | GoTo(i) =>
      let next = run(m, lesson(i));
      if (slides(next).current != i) {
        QCheck.Test.fail_report("did not reach the requested lesson");
      };
      next;
    | Undo =>
      let after = play(Undo, undo);
      only_current(m, after);
      if (!phys_equal(m, after)) {
        round_trip(m, after);
      };
      after;
    | Redo =>
      let after = play(Redo, redo);
      only_current(m, after);
      after;
    | Save
    | Add(_)
    | Reply | Rename(_) | Delete | Panel(_) | GoToMode(_) => assert(false)
    };
  };
  let holds = steps =>
    TestStore.with_clean_store(
      () => {
        ignore(
          List.fold(steps, ~init=open_in(Tutorial), ~f=take(start())),
        );
        true;
      },
      (),
    );

  let tests =
    QuickAndSlow.law(
      ~quick=8,
      ~count=200,
      ~parts=4,
      "Undo and redo affect only the shown lesson and undo then redo restores it",
      histories,
      holds,
    );
};

let tests = (
  "History Law",
  [
    restores,
    restored_offer,
    probe_cursor,
    ...law(
         ~start,
         ~kinds=["history"],
         "Undo and redo restore every editor state",
       ),
  ]
  @ [formatted_selection]
  @ TutorialHistory.tests,
);
