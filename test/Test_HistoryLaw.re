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

let start = () => {
  let past = ref([]);
  let future = ref([]);
  let restore = (which, from, dest, before, after) =>
    switch (from^) {
    | [] => expect(which ++ " at the end", before, after)
    | [saved, ...rest] =>
      expect(which, saved, after);
      from := rest;
      dest := [before, ...dest^];
    };
  (before, key, _clipboard, after) => {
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

module Fold = {
  let edit = (m, action) =>
    Test_Undo.apply(m, Globals(ActiveEditor(action)));
  let program = m => Zipper.unselect_and_zip(~erase_buffer=true, zipper(m));
  let text = m => PersistentZipper.to_string(zipper(m));

  let click = (~double, id, m) =>
    switch (CodeEditable.View.release_fold(~editable=true, ~double, [id])) {
    | None => Test_Undo.apply(m, Globals(Redraw))
    | Some(action) => edit(m, action)
    };

  /* Each click changes which preview is visible and preserves the program,
     its printed text and both history stacks. */
  let preview = (id, before) => {
    let was = FoldProj.Preview.is_open(id);
    let focused = edit(before, Project(Focus(0, Fold, None)));
    let after = click(~double=false, id, focused);

    if (Bool.equal(was, FoldProj.Preview.is_open(id))
        || !Segment.equal(program(before), program(after))
        || !String.equal(text(before), text(after))
        || !phys_equal(before.undo_stack, after.undo_stack)
        || !phys_equal(before.redo_stack, after.redo_stack)) {
      QCheck.Test.fail_report("A preview changes only the view and caret");
    };
    after;
  };

  /* Double click restores all the original pieces, with an empty selection
     and the caret before the first one. */
  let remove = (id, original, folded) => {
    let after = click(~double=true, id, folded);
    let z = zipper(after);
    if (!Segment.equal(program(original), program(after))
        || !String.equal(text(original), text(after))
        || !Haz3lcore.Selection.is_empty(z.selection)
        || !Poly.equal(z.caret, Outer)
        || Option.is_some(Zipper.generalized_neighbor(Left, z))) {
      QCheck.Test.fail_report("Removal restores the program at its start");
    };
    after;
  };

  /* One undo restores the folded editor and consumes just the removal. */
  let undo = (folded: History.Model.t, removed) => {
    let after = Test_Undo.apply(removed, Globals(Undo));
    if (!Poly.equal(snapshot(folded), snapshot(after))
        || !phys_equal(folded.undo_stack, after.undo_stack)) {
      QCheck.Test.fail_report("One undo restores the fold");
    };
  };

  let setup = source => {
    let original = Test_Undo.mk_model(~source, ());
    let folded =
      edit(
        edit(original, Select(All)),
        Project(SetIndicated(Specific(Fold))),
      )
      |> History.Update.calculate(
           ~schedule_action=_ => (),
           ~is_edited=true,
           ~dynamics=false,
         );
    let id =
      switch (program(folded)) {
      | [Projector({ kind: Fold, id, _ })] => id
      | _ =>
        QCheck.Test.fail_report("Setup did not fold the generated program")
      };
    /* Start with work in both stacks so a click clearing redo is visible. */
    let restored =
      Test_Undo.apply(edit(folded, Insert(" ")), Globals(Undo));
    (id, original, restored);
  };

  let holds = ((source, count)) => {
    let (id, original, folded) = setup(source);
    let before = Fn.apply_n_times(~n=count, preview(id), folded);
    undo(before, remove(id, original, before));
    FoldProj.Preview.finish_frame();
    true;
  };

  let cases = programs =>
    QCheck.make(
      ~print=
        ((source, clicks)) =>
          Printf.sprintf("%d clicks on %s", clicks, source),
      QCheck.Gen.(pair(programs, int_range(2, 6))),
    );

  let tests =
    QuickAndSlow.law(
      ~quick=3,
      ~count=60,
      ~slow_cases=cases(QCheck_Util.gen_program(~stuck=true)),
      "Fold previews preserve code and history, undo reverses removal",
      cases(
        QCheck_Util.gen_program_sized(
          ~stuck=true,
          QCheck.Gen.int_range(1, 3),
        ),
      ),
      holds,
    );
};

/* Delete the newline from either side, including when the two probes
   have identical values. Copying a slide must keep the chosen renderer. */
let join_inputs = {
  open QCheck.Gen;
  let gen = {
    let* values = list_size(int_range(2, 5), int_bound(3));
    let+ row = int_bound(List.length(values) - 2)
    and+ backwards = bool;
    (values, row, backwards);
  };
  QCheck.make(
    ~print=
      QCheck.Print.triple(
        QCheck.Print.list(QCheck.Print.int),
        QCheck.Print.int,
        QCheck.Print.bool,
      ),
    gen,
  );
};

let table = n => Printf.sprintf("[(x=%d)]", n);
let lines = (~join=?, values) =>
  List.mapi(values, ~f=(i, n) =>
    if (Poly.equal(join, Some(i))) {
      table(n) ++ ";";
    } else {
      "^^probe_table("
      ++ table(n)
      ++ ")"
      ++ (i + 1 == List.length(values) ? "" : ";\n");
    }
  )
  |> String.concat(~sep="");

/* Line motion counts source lines even where an open drawer occupies
   several screen rows. */
let join_keys = (source, row, backwards) => {
  let last = Edit(Move(Line(Right)));
  let next = Edit(Move(Local(Right, ByChar)));
  let to_row = List.init(row, ~f=_ => [last, next]) |> List.concat;
  let join =
    backwards
      ? [next, backspace] : [Edit(Destruct(Local(Right, ByChar)))];
  [Edit(Paste(source)), Edit(Move(Start))]
  @ to_row
  @ [last]
  @ join
  @ [Undo, Redo];
};

/* Every surviving probe keeps its place and renderer in a fresh copy. */
let copy_probes = (m: History.Model.t, expected) => {
  let copy =
    Editor.Model.refresh_ids(Page.Update.get_editor(m.current).editor);
  Alcotest.(check(string))(
    "copied probes",
    expected,
    Editor.Model.to_string(copy),
  );
};

let deletes = QuickAndSlow.aim(~minimum=10, "forward Deletes");
let backspaces = QuickAndSlow.aim(~minimum=10, "Backspaces");

/* Only the rightmost probe on a joined line survives. Undo restores both. */
let join_probes = ((values, row, backwards)) => {
  QuickAndSlow.reach(backwards ? backspaces : deletes);
  let source = lines(values);
  let joined = lines(~join=row, values);
  let observe = start();
  run(
    ~attempt=_ => (),
    ~observe=
      (before, key, clipboard, after) => {
        observe(before, key, clipboard, after);
        let expected =
          switch (key) {
          | Edit(Destruct(_))
          | Redo => joined
          | Edit(Paste(_) | Move(_))
          | Undo => source
          /* Only the keys in join_keys have an expected state in this trace. */
          | _ => Alcotest.fail("unexpected key: " ++ show_key(key))
          };
        Alcotest.(check(string))(
          show_key(key),
          expected,
          PersistentZipper.to_string(zipper(after)),
        );
        copy_probes(after, expected);
      },
    join_keys(source, row, backwards),
  );
  true;
};

let probe_join_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=80,
    ~aims=[deletes, backspaces],
    "joining probed rows, undo and redo keep the right probes in a copy",
    join_inputs,
    join_probes,
  );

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
  @ Fold.tests
  @ probe_join_law,
);
