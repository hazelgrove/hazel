open Alcotest;
open Haz3lcore;
open Web;

let apply = Test_Undo.apply;
let zipper = Test_Undo.zipper;
let edit = Test_Undo.edit;
let back: Page.Update.t = Globals(Navigate(Left));
let forward: Page.Update.t = Globals(Navigate(Right));
let go = (m, keys) => List.fold(keys, ~init=m, ~f=apply);
let program = m => Zipper.zip(Zipper.clear_buffer(zipper(m)));

let pad = (name, z) =>
  ScratchMode.Scratchpad.mk_code(
    ~name,
    ~editor=CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp)),
    (),
  );

let start = z => {
  let m = Test_Undo.mk_model();
  let editors: Editors.Model.t =
    Scratch({
      current: 0,
      scratchpads: [pad("A", z)],
    });
  {
    ...m,
    current: {
      ...m.current,
      editors,
    },
  };
};

let jump = (m, i) => {
  let pieces = Segment.ids(program(m));
  let target = List.nth_exn(pieces, i mod List.length(pieces));
  apply(m, edit(Move(Goal(TileId(target)))));
};

/* Page.Update.get_editor always reads user_impl in an exercise, even when
   the jump actually landed in another cell. Inspect the selected editor. */
let selected = (m: History.Model.t) => {
  let cursor =
    Editors.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=m.current.selection,
      m.current.editors,
    );
  Option.value_exn(cursor.editor).state.zipper;
};

let same_place = (name, expected, actual) => {
  let a = Zipper.unselect(Zipper.clear_buffer(selected(expected)));
  let b = Zipper.clear_buffer(selected(actual));
  /* Step Into also places a manual probe. Its printed wrapper is not code. */
  let print = (z: Zipper.t) =>
    Test_Editing.printer({
      ...z,
      refractors: Refractors.init,
    });
  check(string, name, print(a), print(b));
  check(
    bool,
    name,
    true,
    Sexp.equal(
      Segment.sexp_of_t(Zipper.zip(a)),
      Segment.sexp_of_t(Zipper.zip(b)),
    )
    && Selection.is_empty(b.selection)
    && CaretBase.equal(a.caret, b.caret)
    && Relatives.tokens_before(a.relatives)
    == Relatives.tokens_before(b.relatives),
  );
};

/* Each Back visits the place the jump left, with exactly the current program. */
let back_preserves_program = m => {
  let returned = apply(m, back);
  check(
    bool,
    "Back preserves the program and all piece ids",
    true,
    Sexp.equal(
      Segment.sexp_of_t(program(m)),
      Segment.sexp_of_t(program(returned)),
    ),
  );
  returned;
};

let previous_stop = (m, expected) => {
  let returned = back_preserves_program(m);
  same_place("Back visits the previous caret", expected, returned);
  returned;
};

/* Retracing n jumps in either direction visits the same stops in reverse. */
let round_trip = (initial, targets) => {
  let (last, previous) =
    List.fold(
      targets,
      ~init=(initial, []),
      ~f=((m, stops), i) => {
        let next = jump(m, i);
        let moved =
          !
            String.equal(
              Test_Editing.printer(zipper(m)),
              Test_Editing.printer(zipper(next)),
            );
        (next, moved ? [m, ...stops] : stops);
      },
    );
  let first = List.fold(previous, ~init=last, ~f=previous_stop);
  let destinations = List.tl_exn(List.rev([last, ...previous]));
  check(
    bool,
    "no repeated Back stops",
    true,
    phys_equal(first, apply(first, back)),
  );
  let again =
    List.fold(
      destinations,
      ~init=first,
      ~f=(m, expected) => {
        let m = apply(m, forward);
        same_place("Forward visits the next caret", expected, m);
        m;
      },
    );
  check(
    bool,
    "no repeated Forward stops",
    true,
    phys_equal(again, apply(again, forward)),
  );
};

/* Inserting text before the old caret preserves its piece and inner offset. */
let follows_edit = (initial, prefix) => {
  let old = zipper(initial);
  let piece = z =>
    Zipper.generalized_neighbor(Right, z) |> Option.value_exn |> Piece.id;
  let left = jump(initial, 0);
  let changed = go(left, [edit(Move(Start)), edit(Paste(prefix))]);
  let returned = back_preserves_program(changed);
  let z = zipper(returned);
  check(
    bool,
    "the edit shifted the caret",
    true,
    Relatives.tokens_before(z.relatives)
    > Relatives.tokens_before(old.relatives),
  );
  check(
    bool,
    "Back follows the same piece and offset",
    true,
    Id.equal(piece(old), piece(z)) && CaretBase.equal(old.caret, z.caret),
  );
};

type between_edit =
  | Paste_prefix
  | Append_char
  | Local_move
  | Undo_redo
  | Disabled_buffer;

let show_between_edit =
  fun
  | Paste_prefix => "paste_prefix"
  | Append_char => "append_char"
  | Local_move => "local_move"
  | Undo_redo => "undo_redo"
  | Disabled_buffer => "disabled_buffer";

let apply_between_edit = (prefix: string, kind: between_edit, m: History.Model.t) =>
  switch (kind) {
  | Paste_prefix => go(m, [edit(Move(Start)), edit(Paste(prefix))])
  | Append_char => go(m, [edit(Move(End)), Test_Undo.insert(" ")])
  | Local_move => apply(m, edit(Move(Local(Right, ByChar))))
  | Undo_redo =>
    let edited = go(m, [edit(Move(End)), Test_Undo.insert(" ")]);
    go(edited, [Test_Undo.undo, Test_Undo.redo]);
  | Disabled_buffer =>
    let buffered = apply(m, edit(Buffer(Set(LLM("999")))));
    buffered.current.globals.settings.core.assist
      ? apply(buffered, Globals(Set(Assist))) : buffered;
  };

/* After jumps with random edits between them, walking Back all the way and
   then Forward all the way preserves the program at every step and ends at
   the exact caret where Back began. */
let round_trip_through_edits = (initial, prefix, steps) => {
  let final =
    List.fold(
      steps,
      ~init=initial,
      ~f=(m, (target, between)) =>
        apply_between_edit(prefix, between, jump(m, target)),
    );
  let rec walk_back = (count, m) => {
    let next = back_preserves_program(m);
    phys_equal(next, m) ? (count, m) : walk_back(count + 1, next);
  };
  let rec walk_forward = (count, m) => {
    let next = apply(m, forward);
    check(
      bool,
      "Forward preserves the program and all piece ids",
      true,
      Sexp.equal(
        Segment.sexp_of_t(program(m)),
        Segment.sexp_of_t(program(next)),
      ),
    );
    phys_equal(next, m) ? (count, m) : walk_forward(count + 1, next);
  };
  let (back_steps, earliest) = walk_back(0, final);
  let (forward_steps, ended) = walk_forward(0, earliest);
  check(
    int,
    "Forward retraces the same number of stops as Back",
    back_steps,
    forward_steps,
  );
  same_place(
    "Back then Forward through edits ends where Back began",
    final,
    ended,
  );
};

let between_gen =
  QCheck.Gen.oneof_list([
    Paste_prefix,
    Append_char,
    Local_move,
    Undo_redo,
    Disabled_buffer,
  ]);

let draw = (~prefix, body) => {
  QCheck.Gen.(
    map3(
      (body, steps, prefix) =>
        ("let number = 42 in (" ++ body ++ ")", steps, prefix),
      body,
      list_size(int_range(1, 5), pair(nat_small, between_gen)),
      prefix,
    )
  );
};

let describe = ((source, steps, prefix)) =>
  Printf.sprintf(
    "%S, steps %s, prefix %S",
    source,
    QCheck.Print.list(
      QCheck.Print.pair(QCheck.Print.int, show_between_edit),
      steps,
    ),
    prefix,
  );

let spaces =
  QCheck.Gen.map(n => String.make(n, ' '), QCheck.Gen.int_range(1, 6));
let small =
  QCheck.make(
    ~print=describe,
    draw(~prefix=spaces, Test_EditSequence.source()),
  );
/* Existing paste examples move the old anchor across lines and into new
   enclosing forms. The line break keeps the old first word separate. */
let forms =
  QCheck.Gen.map(
    s => s ++ "\n",
    QCheck.Gen.oneof_list(List.concat(Test_EditSequence.same_forms)),
  );
let large =
  QCheck.make(
    ~print=describe,
    draw(
      ~prefix=QCheck.Gen.oneof([spaces, forms]),
      Programs.gen(
        ~one_result=true,
        {
          ...Programs.running,
          size: 2,
          stuck: true,
          shadows: true,
        },
      ),
    ),
  );

let initial = source =>
  apply(
    start(Test_Editing.parse_text(source)),
    edit(Test_Editing.move_point(~col=6, ())),
  );

let law = ((source, steps, prefix)) => {
  let initial = initial(source);
  let targets = List.map(steps, ~f=fst);
  round_trip(initial, targets);
  follows_edit(initial, prefix);
  round_trip_through_edits(initial, prefix, steps);
  true;
};

let branching = () => {
  let m = start(Test_Editing.mk_zipper("1 + num¦b§er"));
  let left = jump(m, 0);
  let returned = apply(left, back);
  same_place("selection collapses at its focus", m, returned);
  let moved = apply(returned, edit(Move(End)));
  same_place("moving preserves Forward", left, apply(moved, forward));
  let branch = jump(moved, 2);
  check(
    bool,
    "new jump clears Forward",
    true,
    phys_equal(branch, apply(branch, forward)),
  );
  same_place("Back leaves out ordinary moves", moved, apply(branch, back));
};

let undo_redo = () => {
  let m = start(Test_Editing.mk_zipper("a¦bc + 1"));
  let jumped = jump(m, 0);
  let edited = go(jumped, [edit(Move(End)), Test_Undo.insert("2")]);
  let restored = go(edited, [Test_Undo.undo, Test_Undo.redo, back]);
  check(
    string,
    "edits survive Back",
    "a¦bc + 12",
    Test_Editing.printer(zipper(restored)),
  );
  check(
    bool,
    "Back leaves both edit stacks alone",
    true,
    Test_Undo.undo_len(restored) == 1 && Test_Undo.redo_len(restored) == 0,
  );
  let undone = apply(restored, Test_Undo.undo);
  check(
    string,
    "Undo reverses typing",
    "abc + 1¦",
    Test_Editing.printer(zipper(undone)),
  );
};

let slides =
  TestStore.with_clean_store(() => {
    let m = start(Test_Editing.mk_zipper("a¦bc"));
    let pads =
      List.map(["a¦bc", "d¦ef", "g¦hi"], ~f=s =>
        pad(s, Test_Editing.mk_zipper(s))
      );
    let scratch = (current, scratchpads) =>
      Editors.Model.Scratch({
        current,
        scratchpads,
      });
    let m = {
      ...m,
      current: {
        ...m.current,
        editors: scratch(0, pads),
      },
    };
    let past = go(m, [Test_SaveLeft.slide(1), Test_SaveLeft.slide(2)]);
    let returned = apply(past, back);
    same_place(
      "Back switches slides",
      apply(m, Test_SaveLeft.slide(1)),
      returned,
    );
    same_place(
      "Forward returns to the slide",
      past,
      apply(returned, forward),
    );
    let remaining = List.filteri(pads, ~f=(i, _) => i != 1);
    let deleted = {
      ...past,
      current: {
        ...past.current,
        editors: scratch(1, remaining),
      },
    };
    same_place("a deleted slide is passed over", m, apply(deleted, back));
  });

let cells = () => {
  let spec =
    CodeExercise.blank_spec(
      ~title="t",
      ~module_name="t",
      ~point_distribution={
        test_validation: 10,
        mutation_testing: 40,
        impl_grading: 50,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  let spec = {
    ...spec,
    prelude: Test_Editing.mk_zipper("1¦"),
    your_impl: Test_Editing.mk_zipper("ab¦c"),
  };
  let m = Test_Undo.mk_model();
  let ex =
    CodeExerciseMode.Model.of_spec(
      ~settings=m.current.globals.settings,
      ~instructor_mode=false,
      spec,
    );
  let editors: Editors.Model.t =
    Exercises({
      current: 0,
      exercises: [Code(ex)],
    });
  let cell = pos =>
    Editors.Selection.Exercises(Code(Cell(pos, MainEditor)));
  let m = {
    ...m,
    current: {
      ...m.current,
      editors,
      selection: cell(YourImpl),
    },
  };
  let target = List.hd_exn(Segment.ids(Zipper.zip(spec.prelude)));
  let jumped = apply(m, Globals(JumpToTile(target)));
  let expect = (pos, m: History.Model.t) =>
    check(
      bool,
      "active exercise cell",
      true,
      Poly.equal(m.current.selection, cell(pos)),
    );
  expect(Prelude, jumped);
  let returned = apply(jumped, back);
  expect(YourImpl, returned);
  same_place("previous cell caret", m, returned);
  let again = apply(returned, forward);
  expect(Prelude, again);
  same_place("Forward restores the problem caret", jumped, again);
};

let checked = text => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  apply(start(Test_Editing.parse_text(text)), edit(Move(End)))
  |> History.Update.calculate(
       ~schedule_action=_ => (),
       ~is_edited=true,
       ~dynamics=false,
     );
};

let step_into = () => {
  let m = checked("let f(x: Int) = x + 1 in f(2)");
  let info = Page.Update.get_editor(m.current).statics.info_map;
  let id =
    Id.Map.fold(info, ~init=None, ~f=(~key as id, ~data as ci, acc) =>
      switch (ci) {
      | Language.Info.InfoExp({ user_term: { term: Ap(_, _, _), _ }, _ }) =>
        Some(id)
      | _ => acc
      }
    )
    |> Option.value_exn;
  let frame: Language.CallStack.frame = {
    id,
    name: Some("f"),
    fn_def_id: None,
  };
  let into = apply(m, edit(Probe(StepInto([], frame))));
  check(
    bool,
    "Step Into leaves the call",
    true,
    Relatives.tokens_before(zipper(into).relatives)
    < Relatives.tokens_before(zipper(m).relatives),
  );
  let returned = apply(into, back);
  check(bool, "Back keeps the pin", true, Test_Undo.pinned(returned));
  same_place("Back returns to the call", m, returned);
  same_place(
    "Forward returns to the function",
    into,
    apply(returned, forward),
  );
};

let deleted_cell =
  TestStore.with_clean_store(() => {
    open Test_DerivationSelection;
    let m = start(Test_Editing.mk_zipper("a¦bc"));
    let drv = ScratchMode.Scratchpad.blank_drv(~settings=settings.core, "D");
    let first = pad("A", zipper(m));
    let last = pad("C", Test_Editing.mk_zipper("d¦ef"));
    let scratch = (current, tree) =>
      Editors.Model.Scratch({
        current,
        scratchpads: [
          first,
          {
            ...drv,
            kind: Drv(tree),
          },
          last,
        ],
      });
    let m = {
      ...m,
      current: {
        ...m.current,
        editors: scratch(0, deep_pad()),
      },
    };
    let past =
      go(
        m,
        [
          Test_SaveLeft.slide(1),
          MakeActive(Scratch(Drv(InCell(premise_of_goal, MainEditor)))),
          Test_SaveLeft.slide(2),
        ],
      );
    let before = apply(past, back);
    check(
      bool,
      "live premise can be visited",
      true,
      Poly.equal(
        before.current.selection,
        Scratch(Drv(InCell(premise_of_goal, MainEditor))),
      ),
    );
    let changed = {
      ...past,
      current: {
        ...past.current,
        editors: scratch(2, blank_pad()),
      },
    };
    same_place("missing premise is skipped", m, apply(changed, back));
  });

let configuration =
  TestStore.with_clean_store(() => {
    let m = Test_Undo.mk_model();
    let cell = s =>
      CellEditor.Model.mk(
        Editor.Model.mk(Test_Editing.mk_zipper(s), ~root=Exp),
      );
    let editors: Editors.Model.t =
      Config({
        current: 0,
        configs: [(ColorScheme, cell("a¦bc")), (Shortcuts, cell("de¦f"))],
      });
    let m = {
      ...m,
      current: {
        ...m.current,
        editors,
        selection: Editors.Selection.default_selection(editors),
      },
    };
    let show: Page.Update.t = Editors(ShowConfig(Shortcuts));
    let shown = go(m, [show, show]);
    let previous = apply(shown, back);
    same_place(
      "opening the same configuration twice is one jump",
      m,
      previous,
    );
    same_place("Forward reopens Shortcuts", shown, apply(previous, forward));
  });

let nearest = () => {
  let original = Test_Editing.mk_zipper("1 ¦  + 2");
  let away = jump(start(original), 0);
  let deleted =
    go(
      away,
      [
        edit(Move(Start)),
        edit(Move(Local(Right, ByToken))),
        edit(Move(Local(Right, ByToken))),
        edit(Destruct(Local(Right, ByToken))),
      ],
    );
  check(
    string,
    "deleting the right space",
    "1 ¦ + 2",
    Test_Editing.printer(zipper(deleted)),
  );
  let returned = apply(apply(deleted, edit(Move(End))), back);
  same_place("Back lands after the surviving left space", deleted, returned);
};

let return_goal_fallbacks = () => {
  let goal = (~before: Zipper.t, z: Zipper.t) =>
    CaretPreserving.return_goal(
      ~before=before.relatives,
      ~caret=before.caret,
      z,
    );
  /* Non-Tile pieces (Secondary whitespace and Grout holes) key with empty shards. */
  let with_hole = Test_Editing.mk_zipper("1 + ¦ ?");
  check(
    bool,
    "return_goal handles Secondary and Grout pieces",
    true,
    Option.is_some(goal(~before=with_hole, with_hole)),
  );
  /* Deleting the right token falls back to the surviving left token. */
  let before_two = Test_Editing.mk_zipper("1 + ¦2");
  let without_two =
    Test_Editing.perform(before_two, [Destruct(Local(Right, ByToken))]);
  check(
    bool,
    "return_goal falls back to surviving left token",
    true,
    switch (goal(~before=before_two, without_two)) {
    | Some(Action.AtToken(_, Outer)) => true
    | Some(
        AtToken(_, Inner(_)) | Hole(_) | NextProblem(_) | TileId(_) |
        BindingSiteOfIndicatedVar,
      )
    | None => false
    },
  );
  /* Deleting both immediate neighbors searches outward to the next surviving token. */
  let without_both =
    Test_Editing.perform(without_two, [Destruct(Local(Left, ByToken))]);
  check(
    bool,
    "return_goal walks outward past two deleted neighbors",
    true,
    switch (goal(~before=before_two, without_both)) {
    | Some(Action.AtToken(_, Outer)) => true
    | Some(
        AtToken(_, Inner(_)) | Hole(_) | NextProblem(_) | TileId(_) |
        BindingSiteOfIndicatedVar,
      )
    | None => false
    },
  );
  /* When no piece id from before survives, return_goal returns None. */
  let fresh = Test_Editing.mk_zipper("¦9");
  check(
    bool,
    "return_goal returns None when all tokens were replaced",
    true,
    Option.is_none(goal(~before=before_two, fresh)),
  );
  /* Shortening a token past a saved Inner offset clamps to the end of that token. */
  let m = start(Test_Editing.mk_zipper("abc¦de + 1"));
  let away = jump(m, 0);
  let shortened =
    go(
      away,
      [
        edit(Move(Start)),
        edit(Move(Local(Right, ByToken))),
        edit(Destruct(Local(Left, ByChar))),
        edit(Destruct(Local(Left, ByChar))),
        edit(Destruct(Local(Left, ByChar))),
        edit(Move(End)),
      ],
    );
  check(
    string,
    "shortened token program",
    "ab + 1¦",
    Test_Editing.printer(zipper(shortened)),
  );
  let returned = apply(shortened, back);
  check(
    string,
    "Back clamps Inner caret to end of shortened token",
    "ab¦ + 1",
    Test_Editing.printer(zipper(returned)),
  );
};

let definition = edit(Move(Goal(BindingSiteOfIndicatedVar)));
let problem = d => edit(Move(Goal(NextProblem(d))));

/* A failed command may collapse the selection but must leave Forward intact. */
let missed = action => {
  let use = checked("let x = 1 in x");
  let binder = apply(use, definition);
  let origin = apply(binder, back);
  same_place("Back after F12", use, origin);
  let literal =
    go(
      origin,
      [
        edit(Test_Editing.move_point(~col=8, ())),
        edit(Select(Resize(Local(Right, ByChar)))),
      ],
    );
  check(
    bool,
    "selected 1",
    false,
    Selection.is_empty(zipper(literal).selection),
  );
  let after = apply(literal, action);
  same_place("miss leaves Forward alone", binder, apply(after, forward));
};

let repeated_problem = () => {
  let m = apply(checked("1 +"), edit(Move(Start)));
  let hole = apply(m, problem(Left));
  check(
    bool,
    "reached the hole",
    true,
    Relatives.tokens_before(zipper(hole).relatives) > 0,
  );
  let again = apply(hole, problem(Left));
  same_place("one hole", hole, again);
  same_place("one departure", m, apply(again, back));
};

let created =
  TestStore.with_clean_store(() => {
    let m = start(Test_Editing.mk_zipper("1¦"));
    List.iter(
      [ScratchMode.Update.AddSlide, AddDrvSlide],
      ~f=add => {
        let fresh = apply(m, Editors(Scratch(add)));
        check(
          int,
          "created slide",
          1,
          Test_SaveLeft.scratchpads(fresh).current,
        );
        let previous = apply(fresh, back);
        same_place("Back after creating a scratchpad", m, previous);
        let again = apply(previous, forward);
        check(
          int,
          "Forward to the new slide",
          1,
          Test_SaveLeft.scratchpads(again).current,
        );
        let target =
          Editors.Selection.default_selection(fresh.current.editors);
        same_place(
          "new slide caret",
          apply(fresh, MakeActive(target)),
          again,
        );
      },
    );
  });

/* F12 really visits the binder, and Back returns to the use. */
let from_definition = n => {
  let text = "let x = " ++ Int.to_string(n) ++ " in x";
  let use = checked(text);
  let binder = apply(use, definition);
  check(
    string,
    "F12 reaches the binder",
    "let ¦x = " ++ Int.to_string(n) ++ " in x",
    Test_Editing.printer(zipper(binder)),
  );
  let returned = apply(binder, back);
  same_place("F12 records the use", use, returned);
  (binder, returned);
};

/* Undo can reload the old page, but cannot revive its navigation lists. */
let mode_reset = ((n, retraced)) =>
  TestStore.with_clean_store(
    () => {
      ScratchMode.Persist.import_all(
        "doc",
        Lazy.force(Test_LivePage.empty_slide),
      );
      let (binder, returned) = from_definition(n);
      let (origin, direction) =
        retraced ? (returned, forward) : (binder, back);
      let switched = apply(origin, Test_SaveLeft.switch_mode(Documentation));
      check(
        string,
        "switched modes",
        "Documentation",
        Editors.Model.mode_string(switched.current.editors),
      );
      let restored = apply(switched, Test_Undo.undo);
      same_place("Undo restores the old page", origin, restored);
      check(
        bool,
        "mode change cleared navigation",
        true,
        phys_equal(restored, apply(restored, direction)),
      );
      true;
    },
    (),
  );

let mode_cases =
  QCheck.make(
    ~print=QCheck.Print.(pair(int, bool)),
    QCheck.Gen.(pair(nat_small, bool)),
  );

let bounded = () => {
  let m = start(Test_Editing.mk_zipper("ab¦c + 1"));
  let repeat = (n, f, m) => List.fold(List.range(0, n), ~init=m, ~f);
  let last = List.length(Segment.ids(program(m))) - 1;
  let jumped = repeat(51, (m, i) => jump(m, i mod 2 == 0 ? 0 : last), m);
  let previous = repeat(50, (m, _) => apply(m, back), jumped);
  same_place("the first stop was dropped", jump(m, 0), previous);
  check(
    bool,
    "the 51st Back does nothing",
    true,
    phys_equal(previous, apply(previous, back)),
  );
};

let completion_buffer_disabled = () => {
  let m = start(Test_Editing.mk_zipper("1 + ab¦c"));
  let jumped = jump(m, 0);
  let buffered = apply(jumped, edit(Buffer(Set(LLM("999")))));
  let disabled = apply(buffered, Globals(Set(Assist)));
  check(
    bool,
    "completion is disabled with a visible buffer",
    true,
    !disabled.current.globals.settings.core.assist
    && Selection.is_buffer(zipper(disabled).selection)
    && !Selection.is_empty(zipper(disabled).selection),
  );
  let returned = back_preserves_program(disabled);
  same_place("Back discards the buffer and returns to origin", m, returned);
};

let undo_redo_across_mode_clears_jumps =
  TestStore.with_clean_store(() => {
    ScratchMode.Persist.import_all(
      "doc",
      Lazy.force(Test_LivePage.empty_slide),
    );
    let m = start(Test_Editing.mk_zipper("ab¦c + 1"));
    let doc = apply(m, Test_SaveLeft.switch_mode(Documentation));
    let doc_pasted = apply(doc, edit(Paste("1 + 2")));
    let doc_jumped = jump(doc_pasted, 0);
    check(
      bool,
      "jump recorded in Documentation",
      false,
      phys_equal(doc_jumped, apply(doc_jumped, back)),
    );
    let doc_undone = apply(doc_jumped, Test_Undo.undo);
    let scratch_undone = apply(doc_undone, Test_Undo.undo);
    let doc_redone = go(scratch_undone, [Test_Undo.redo, Test_Undo.redo]);
    check(
      bool,
      "cross-mode Undo clears jump history",
      true,
      phys_equal(doc_redone, apply(doc_redone, back)),
    );
    let scratch_again = go(doc_redone, [Test_Undo.undo, Test_Undo.undo]);
    let scratch_jumped = jump(scratch_again, 0);
    check(
      bool,
      "jump recorded in Scratch",
      false,
      phys_equal(scratch_jumped, apply(scratch_jumped, back)),
    );
    let doc_after_redo = apply(scratch_jumped, Test_Undo.redo);
    let scratch_after_undo = apply(doc_after_redo, Test_Undo.undo);
    check(
      bool,
      "cross-mode Redo clears jump history",
      true,
      phys_equal(scratch_after_undo, apply(scratch_after_undo, back)),
    );
  });

let dormant_after_undo =
  TestStore.with_clean_store(() => {
    let m = Test_Undo.mk_model();
    let settings = m.current.globals.settings.core;
    let pad_a = pad("A", Test_Editing.mk_zipper("a¦bc"));
    let pad_b = pad("B", Test_Editing.mk_zipper("d¦ef"));
    ScratchMode.Persist.save_current(
      ~autosave=false,
      "scratch",
      {
        current: 0,
        scratchpads: [pad_a, pad_b],
      },
    );
    ScratchMode.Persist.save_current(
      ~autosave=false,
      "scratch",
      {
        current: 1,
        scratchpads: [pad_a, pad_b],
      },
    );
    ScratchMode.Persist.save_meta(
      "scratch",
      {
        current: 0,
        names: ["A", "B"],
      },
    );
    let loaded =
      ScratchMode.Persist.load_all(
        "scratch",
        ~settings,
        ~default_names=["A", "B"],
        ~default_current=0,
      );
    let m = {
      ...m,
      current: {
        ...m.current,
        editors: Scratch(loaded),
      },
    };
    let edited_a = apply(m, Test_Undo.insert("1"));
    let on_b =
      go(
        edited_a,
        [Test_SaveLeft.slide(1), edit(Move(Local(Right, ByChar)))],
      );
    let back_on_a = apply(on_b, Test_SaveLeft.slide(0));
    let undone = apply(back_on_a, Test_Undo.undo);
    check(
      bool,
      "Undo restores dormant placeholder for B",
      true,
      List.nth_exn(Test_SaveLeft.scratchpads(undone).scratchpads, 1).dormant,
    );
    let returned = apply(undone, back);
    check(
      int,
      "Back switches to hydrated B",
      1,
      Test_SaveLeft.scratchpads(returned).current,
    );
    same_place("Back lands on B's saved caret", on_b, returned);
  });

let tutorial_and_documentation =
  TestStore.with_clean_store(() => {
    let m = Test_Undo.mk_model();
    let doc_pads = [
      pad("D1", Test_Editing.mk_zipper("a¦bc")),
      pad("D2", Test_Editing.mk_zipper("d¦ef")),
    ];
    let doc = {
      ...m,
      current: {
        ...m.current,
        editors:
          Documentation({
            current: 0,
            scratchpads: doc_pads,
          }),
      },
    };
    let doc1 = apply(doc, Test_SaveLeft.slide(1));
    let doc_back = apply(doc1, back);
    same_place("Back returns to first documentation slide", doc, doc_back);
    same_place(
      "Forward returns to second documentation slide",
      doc1,
      apply(doc_back, forward),
    );
    let lesson_index = (m: History.Model.t) =>
      switch (m.current.editors) {
      | Tutorial(t) => t.current
      | _ => fail("expected Tutorial mode")
      };
    let tut0 = Test_SaveLeft.open_in(Tutorial);
    let tut1 =
      apply(
        tut0,
        Editors(Tutorial(Tutorial(TutorialMode.Update.MoveToNextExercise))),
      );
    check(
      bool,
      "MoveToNextExercise advances lesson",
      true,
      lesson_index(tut1) != lesson_index(tut0),
    );
    let tut_back = apply(tut1, back);
    check(
      int,
      "Back returns to first lesson",
      lesson_index(tut0),
      lesson_index(tut_back),
    );
    same_place("Back restores first lesson caret", tut0, tut_back);
    let tut_fwd = apply(tut_back, forward);
    check(
      int,
      "Forward returns to second lesson",
      lesson_index(tut1),
      lesson_index(tut_fwd),
    );
    let tut_prev =
      apply(
        tut_fwd,
        Editors(Tutorial(Tutorial(TutorialMode.Update.MoveToPrevExercise))),
      );
    check(
      int,
      "MoveToPrevExercise steps back to first lesson",
      lesson_index(tut0),
      lesson_index(tut_prev),
    );
    check(
      int,
      "Back returns to lesson left via MoveToPrevExercise",
      lesson_index(tut1),
      lesson_index(apply(tut_prev, back)),
    );
  });

let readonly_prelude_f12_records_jump = () => {
  let prelude_code = "let x = 1 in x¦";
  let check_mode = (name, editors, selection) => {
    let m = Test_Undo.mk_model();
    let base =
      {
        ...m,
        current: {
          ...m.current,
          globals: {
            ...m.current.globals,
            settings: {
              ...m.current.globals.settings,
              instructor_mode: false,
            },
          },
          editors,
          selection,
        },
      }
      |> (
        m => {
          ...m,
          current:
            Page.Update.calculate(
              ~schedule_action=_ => (),
              ~is_edited=true,
              ~dynamics=false,
              m.current,
            ),
        }
      );
    /* Seed an existing Forward entry by jumping once and pressing Back. */
    let seed_jump = apply(base, definition);
    check(
      string,
      name ++ ": F12 in read-only prelude reaches binder",
      "let ¦x = 1 in x",
      Test_Editing.printer(selected(seed_jump)),
    );
    let back_to_use = apply(seed_jump, back);
    same_place(
      name ++ ": Back returns to use in read-only prelude",
      base,
      back_to_use,
    );
    check(
      bool,
      name ++ ": Forward is populated after Back",
      false,
      phys_equal(back_to_use, apply(back_to_use, forward)),
    );
    /* A fresh F12 jump records a new stop and clears Forward. */
    let jumped_again = apply(back_to_use, definition);
    check(
      bool,
      name ++ ": fresh F12 clears Forward",
      true,
      phys_equal(jumped_again, apply(jumped_again, forward)),
    );
    same_place(
      name ++ ": Back returns after fresh F12",
      back_to_use,
      apply(jumped_again, back),
    );
  };
  let drv_spec = {
    ...DerivationExercise.blank_spec(~title="drv", ~module_name="Drv"),
    prelude: Test_Editing.mk_zipper(prelude_code),
  };
  let base_settings = Test_Undo.mk_model().current.globals.settings;
  let drv_ex =
    DerivationExerciseMode.Model.of_spec(
      ~settings=base_settings.core,
      ~instructor_mode=false,
      drv_spec,
    );
  check_mode(
    "DerivationExercise",
    Exercises({
      current: 0,
      exercises: [Derivation(drv_ex)],
    }),
    Exercises(Derivation(InCell(Prelude, MainEditor))),
  );
  let code_spec = {
    ...
      CodeExercise.blank_spec(
        ~title="code",
        ~module_name="Code",
        ~point_distribution={
          test_validation: 10,
          mutation_testing: 40,
          impl_grading: 50,
        },
        ~required_tests=0,
        ~provided_tests=0,
        ~num_wrong_impls=0,
      ),
    prelude: Test_Editing.mk_zipper(prelude_code),
  };
  let code_ex =
    CodeExerciseMode.Model.of_spec(
      ~settings=base_settings,
      ~instructor_mode=false,
      code_spec,
    );
  check_mode(
    "CodeExercise",
    Exercises({
      current: 0,
      exercises: [Code(code_ex)],
    }),
    Exercises(Code(Cell(Prelude, MainEditor))),
  );
};

let tests = (
  "Jump history",
  [
    test_case("nearest surviving neighbour", `Quick, nearest),
    test_case(
      "return_goal fallbacks and shortened token",
      `Quick,
      return_goal_fallbacks,
    ),
    test_case("bounded at fifty", `Quick, bounded),
    test_case("branch from a selected token", `Quick, branching),
    test_case(
      "completion buffer with assist disabled",
      `Quick,
      completion_buffer_disabled,
    ),
    test_case(
      "cross-mode undo and redo clear jump history",
      `Quick,
      undo_redo_across_mode_clears_jumps,
    ),
    test_case(
      "Back hydrates a dormant scratchpad restored by Undo",
      `Quick,
      dormant_after_undo,
    ),
    test_case(
      "tutorial lessons and documentation slides",
      `Quick,
      tutorial_and_documentation,
    ),
    test_case("independent undo and redo", `Quick, undo_redo),
    test_case("skip a deleted slide", `Quick, slides),
    test_case("a problem in another exercise cell", `Quick, cells),
    test_case("configuration menu", `Quick, configuration),
    test_case("Back from a call frame", `Quick, step_into),
    test_case("skip a deleted premise", `Quick, deleted_cell),
    test_case(
      "read-only prelude F12 records jump and clears Forward",
      `Quick,
      readonly_prelude_f12_records_jump,
    ),
    test_case("failed F12", `Quick, () => missed(definition)),
    test_case("no problems", `Quick, () => missed(problem(Right))),
    test_case("missing call frame", `Quick, () =>
      missed(edit(Probe(StepInto([], List.hd_exn(Test_Undo.call_stack)))))
    ),
    test_case("one problem twice", `Quick, repeated_problem),
    test_case("new slide", `Quick, created),
    ...QuickAndSlow.law(
         ~quick=2,
         ~count=10,
         "Switching modes clears F12 history",
         mode_cases,
         mode_reset,
       )
       @ QuickAndSlow.law(
           ~quick=3,
           ~count=60,
           ~slow_cases=large,
           "Return after jumps and edits",
           small,
           law,
         ),
  ],
);
