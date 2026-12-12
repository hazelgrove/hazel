open Alcotest;
open Web;

/* A derivation selection names a cell by position. Switching to a smaller
   derivation pad or exercise, or reshaping the tree, can leave it pointing
   at a cell that isn't there; the cursor lookup that Page.calculate runs
   after every update must then find no editor instead of raising. */

let settings = Settings.Model.init;

let blank_pad = (): DerivationExerciseMode.Model.t =>
  switch (ScratchMode.Scratchpad.blank_drv(~settings=settings.core, "D").kind) {
  | Drv(m) => m
  | Code(_) => fail("blank_drv made a code scratchpad")
  };

let map_editors = (f, m: DerivationExerciseMode.Model.t) =>
  DerivationExerciseMode.Update.update(
    ~settings,
    ~schedule_action=_ => (),
    ~scratch_mode=true,
    MapEditor(f),
    m,
  ).
    model;

/* The goal with one premise, then two abbreviations ahead of it: the goal
   is now tree 2, and its premise is at Trees(2, Children(0, Value)). */
let deep_pad = () =>
  blank_pad()
  |> map_editors(
       DerivationExercise.add_premise(
         ~pos=DerivationExercise.Trees(0, Value),
         ~index=0,
       ),
     )
  |> map_editors(DerivationExercise.add_abbr(~index=0))
  |> map_editors(DerivationExercise.add_abbr(~index=0));

let premise_of_goal = DerivationExercise.Trees(2, Children(0, Value));

let selects_an_editor = (pos, m: DerivationExerciseMode.Model.t) =>
  Option.is_some(
    DerivationExerciseMode.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=InCell(pos, MainEditor),
      m,
    ).
      editor,
  );

/* The selection is fine on the pad it was made on. */
let deep_selection_reaches_its_cell = () =>
  check(
    bool,
    "the premise's cell is selected",
    true,
    selects_an_editor(premise_of_goal, deep_pad()),
  );

/* Issue 3153: the same selection on a fresh pad, whose only tree is the
   goal, used to raise from DerivationExercise.get_stitched. */
let deep_selection_on_fresh_pad = () =>
  check(
    bool,
    "no cell is selected",
    false,
    selects_an_editor(premise_of_goal, blank_pad()),
  );

/* A tree that exists but has no node at the selected path. */
let missing_path_on_fresh_pad = () =>
  check(
    bool,
    "no cell is selected",
    false,
    selects_an_editor(
      DerivationExercise.Trees(0, Children(0, Value)),
      blank_pad(),
    ),
  );

/* Popping the goal's premise out to an abbreviation leaves an
   abbreviation leaf, which has no cell, where the premise was (issue
   2278 is the same crash after this kind of tree-shape edit). */
let abbreviation_leaf_selects_nothing = () => {
  let m =
    blank_pad()
    |> map_editors(
         DerivationExercise.add_premise(
           ~pos=DerivationExercise.Trees(0, Value),
           ~index=0,
         ),
       )
    |> map_editors(
         DerivationExercise.pop_premise(
           ~pos=DerivationExercise.Trees(0, Children(0, Value)),
         ),
       );
  check(
    bool,
    "no cell is selected",
    false,
    selects_an_editor(DerivationExercise.Trees(1, Children(0, Value)), m),
  );
};

/* Prelude and Setup are on every pad. */
let prelude_on_fresh_pad = () =>
  check(
    bool,
    "the Prelude cell is selected",
    true,
    selects_an_editor(DerivationExercise.Prelude, blank_pad()),
  );

let setup_on_fresh_pad = () =>
  check(
    bool,
    "the Setup cell is selected",
    true,
    selects_an_editor(DerivationExercise.Setup, blank_pad()),
  );

/* Worker results are routed back by position to whatever pad is current,
   so one requested on the deep pad can land on a fresh pad that has no
   cell there. It used to raise from DerivationExercise.get_stitched; now
   it is dropped. */
let late_result_on_fresh_pad = () => {
  let m = blank_pad();
  let updated =
    DerivationExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ~scratch_mode=true,
      Editor(
        premise_of_goal,
        ResultAction(
          UpdateResult(Language.ProgramResult.ResultFail(Timeout)),
        ),
      ),
      m,
    );
  check(bool, "the pad is unchanged", true, phys_equal(updated.model, m));
};

let tests = (
  "DerivationSelection",
  [
    test_case(
      "a deep selection reaches its cell",
      `Quick,
      deep_selection_reaches_its_cell,
    ),
    test_case(
      "a deep selection on a fresh pad selects nothing",
      `Quick,
      deep_selection_on_fresh_pad,
    ),
    test_case(
      "a missing path on a fresh pad selects nothing",
      `Quick,
      missing_path_on_fresh_pad,
    ),
    test_case(
      "an abbreviation leaf selects nothing",
      `Quick,
      abbreviation_leaf_selects_nothing,
    ),
    test_case(
      "Prelude on a fresh pad is selected",
      `Quick,
      prelude_on_fresh_pad,
    ),
    test_case("Setup on a fresh pad is selected", `Quick, setup_on_fresh_pad),
    test_case(
      "a late worker result on a fresh pad is dropped",
      `Quick,
      late_result_on_fresh_pad,
    ),
  ],
);
