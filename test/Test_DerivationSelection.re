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

/* get_derivation_info_at reads the verified tree, which Page.calculate
   refreshes after every update by spawning a worker; the tests refresh it
   directly instead. */
let verified = (m: DerivationExerciseMode.Model.t) => {
  ...m,
  verified_tree: DerivationExerciseMode.verified_tree(m.editors, m.cells),
};

let has_info = (pos, m) =>
  Option.is_some(
    DerivationExerciseMode.Model.get_derivation_info_at(pos, m),
  );

/* The goal's premise on the pad it was made on has verification info. */
let info_on_deep_pad = () =>
  check(
    bool,
    "the premise has info",
    true,
    has_info(premise_of_goal, verified(deep_pad())),
  );

/* The same position on a fresh pad names no node: no info, and no raise. */
let info_on_fresh_pad = () =>
  check(
    bool,
    "no info",
    false,
    has_info(premise_of_goal, verified(blank_pad())),
  );

/* An abbreviation leaf has no cell, but it is a node of the verified tree,
   so it has info. */
let info_on_abbreviation_leaf = () => {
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
       )
    |> verified;
  check(
    bool,
    "the abbreviation leaf has info",
    true,
    has_info(DerivationExercise.Trees(1, Children(0, Value)), m),
  );
};

/* Prelude and Setup are not derivation nodes. */
let info_on_prelude_and_setup = () => {
  let m = verified(blank_pad());
  check(bool, "no Prelude info", false, has_info(Prelude, m));
  check(bool, "no Setup info", false, has_info(Setup, m));
};

/* A rule just chosen in the editor, before the verified tree catches up,
   is shown with its spec. */
let info_shows_a_rule_chosen_since_verification = () => {
  let m = verified(deep_pad());
  let (image, rule) =
    List.find_map_exn(Language.RuleImage.all, ~f=image =>
      Language.RuleImage.to_rule(m.editors.rule_set, image)
      |> Option.map(~f=rule => (image, rule))
    );
  let m = {
    ...m,
    editors:
      DerivationExercise.switch_rule(
        m.editors,
        ~pos=premise_of_goal,
        ~rule=Some(image),
      ),
  };
  check(
    option(string),
    "the chosen rule is shown",
    Some(Language.Rule.show(rule)),
    DerivationExerciseMode.Model.get_derivation_info_at(premise_of_goal, m)
    |> Option.bind(~f=(info: DrvGrading.VerifiedTree.info) => info.rule)
    |> Option.map(~f=(r: DrvGrading.VerifiedTree.rule) =>
         Language.Rule.show(r.rule)
       ),
  );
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
    test_case("a premise has derivation info", `Quick, info_on_deep_pad),
    test_case(
      "a deep position on a fresh pad has no derivation info",
      `Quick,
      info_on_fresh_pad,
    ),
    test_case(
      "an abbreviation leaf has derivation info",
      `Quick,
      info_on_abbreviation_leaf,
    ),
    test_case(
      "Prelude and Setup have no derivation info",
      `Quick,
      info_on_prelude_and_setup,
    ),
    test_case(
      "a rule chosen since verification is shown",
      `Quick,
      info_shows_a_rule_chosen_since_verification,
    ),
  ],
);
