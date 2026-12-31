open Alcotest;
open Web;

/* A derivation selection names a cell by position. Switching to a smaller
   derivation pad or exercise, or reshaping the tree, can leave it pointing
   at a cell that isn't there. Lookups by such a position must find nothing
   instead of raising, and the page then moves its selection to a cell. */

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
  let untouched_by_result = (m: DerivationExerciseMode.Model.t) =>
    phys_equal(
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
      ).
        model,
      m,
    );
  check(
    bool,
    "a result for a live cell is applied",
    false,
    untouched_by_result(deep_pad()),
  );
  check(
    bool,
    "a result for a missing cell is dropped",
    true,
    untouched_by_result(blank_pad()),
  );
};

/* `calculate` re-evaluates the current cells and makes a blank one where the
   old model has none. `MapEditor` already rebuilds `cells` to match
   `editors`, so pair the deep pad's editors with a fresh pad's cells to get a
   real shape mismatch. Dynamics are off so no Web Worker is spawned under
   Node. */
let calculate_fills_missing_cells = () => {
  let stale = {
    ...blank_pad(),
    editors: deep_pad().editors,
  };
  let has_cell = (m: DerivationExerciseMode.Model.t) =>
    Option.is_some(
      DerivationExercise.get_stitched_opt(premise_of_goal, m.cells),
    );
  check(bool, "the stale cells lack the premise", false, has_cell(stale));
  let calculated =
    DerivationExerciseMode.Update.calculate(
      ~settings={
        ...settings.core,
        dynamics: false,
      },
      ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
      ~is_edited=true,
      ~schedule_action=_ => (),
      stale,
    );
  check(bool, "the missing cell is filled in", true, has_cell(calculated));
};

/* `Tree.nth_opt` is total: `None` for a path the tree does not have. */
let tree_nth_opt = () => {
  let t = Util.Tree.(Node(1, [Node(2, []), Node(3, [Node(4, [])])]));
  let nth = pos => Util.Tree.nth_opt(t, pos);
  check(option(int), "root", Some(1), nth(Value));
  check(option(int), "child", Some(2), nth(Children(0, Value)));
  check(
    option(int),
    "grandchild",
    Some(4),
    nth(Children(1, Children(0, Value))),
  );
  check(
    option(int),
    "child index too large",
    None,
    nth(Children(2, Value)),
  );
  check(option(int), "negative index", None, nth(Children(-1, Value)));
  check(
    option(int),
    "path runs past a leaf",
    None,
    nth(Children(0, Children(0, Value))),
  );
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

/* The page holds the selection apart from the editors, so these go through
   Page.Update to see where an edit leaves it. */
let page_update = (action: Page.Update.t, page: Page.Model.t): Page.Model.t =>
  Page.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    page,
  ).
    model;

let with_clean_store = f => {
  HazelDB.kv_clear();
  Exn.protect(~f, ~finally=HazelDB.kv_clear);
};

let goal = DerivationExercise.Trees(0, Value);
let first_premise = DerivationExercise.Trees(0, Children(0, Value));

/* A mode showing a derivation: how to reach it, edit its tree and name a
   selection in it. */
type derivation_mode = {
  enter: Page.Model.t => Page.Model.t,
  edit: (DerivationExercise.eds => DerivationExercise.eds) => Page.Update.t,
  select: DerivationExercise.pos => Editors.Selection.t,
};

let scratch = {
  enter: page =>
    page
    |> page_update(Editors(SwitchMode(Scratch)))
    |> page_update(Editors(Scratch(AddDrvSlide))),
  edit: f => Editors(Scratch(DrvAction(MapEditor(f)))),
  select: pos => Scratch(Drv(InCell(pos, MainEditor))),
};

let exercises = {
  enter: page => {
    let page = page |> page_update(Editors(SwitchMode(Exercises)));
    switch (page.editors) {
    | Exercises(m) =>
      let is_derivation = (exercise: ExercisesMode.Model.exercise) =>
        switch (exercise) {
        | Derivation(_) => true
        | Code(_)
        | Theorem(_) => false
        };
      let (i, _) =
        List.findi_exn(m.exercises, ~f=(_, e) => is_derivation(e));
      page_update(Editors(Exercises(SwitchExercise(i))), page);
    | Scratch(_)
    | Documentation(_)
    | Config(_)
    | Tutorial(_) => fail("not in Exercises mode")
    };
  },
  edit: f => Editors(Exercises(Derivation(MapEditor(f)))),
  select: pos => Exercises(Derivation(InCell(pos, MainEditor))),
};

/* Give the goal a premise, select `pos`, apply `edit`, and check that the
   selection is then at `expected`. */
let check_selection = (mode, ~pos, ~edit, ~expected) =>
  with_clean_store(() => {
    let page =
      OneLessonPage.first()
      |> mode.enter
      |> page_update(
           mode.edit(DerivationExercise.add_premise(~pos=goal, ~index=0)),
         )
      |> page_update(MakeActive(mode.select(pos)))
      |> page_update(edit);
    check(
      string,
      "the selection",
      Editors.Selection.show(mode.select(expected)),
      Editors.Selection.show(page.selection),
    );
  });

let deleting_the_selected_premise = (mode, ()) =>
  check_selection(
    mode,
    ~pos=first_premise,
    ~edit=mode.edit(DerivationExercise.del_premise(~pos=first_premise)),
    ~expected=goal,
  );

/* The popped premise becomes a tree of its own ahead of the goal, at the
   index the selection names, so the selection follows it. */
let popping_out_the_selected_premise = () =>
  check_selection(
    scratch,
    ~pos=first_premise,
    ~edit=scratch.edit(DerivationExercise.pop_premise(~pos=first_premise)),
    ~expected=goal,
  );

let adding_a_pad_with_a_premise_selected = () =>
  check_selection(
    scratch,
    ~pos=first_premise,
    ~edit=Editors(Scratch(AddDrvSlide)),
    ~expected=goal,
  );

/* An edit that leaves the selected cell in place leaves the selection too. */
let adding_a_second_premise = () =>
  check_selection(
    scratch,
    ~pos=first_premise,
    ~edit=scratch.edit(DerivationExercise.add_premise(~pos=goal, ~index=1)),
    ~expected=first_premise,
  );

/* Deletion clamps the old selection before the button can select Setup. */
let deleting_only_tree = () =>
  with_clean_store(() => {
    let page =
      OneLessonPage.first()
      |> scratch.enter
      |> page_update(
           scratch.edit(DerivationExercise.add_premise(~pos=goal, ~index=0)),
         )
      |> page_update(MakeActive(scratch.select(first_premise)));
    let history: History.Model.t = {
      current: page,
      undo_stack: [],
      redo_stack: [],
    };
    let deleted =
      Test_Undo.apply(
        history,
        scratch.edit(DerivationExercise.del_premise(~pos=goal)),
      );
    let selected = (m: History.Model.t, pos) =>
      check(
        string,
        "active editor",
        Editors.Selection.show(scratch.select(pos)),
        Editors.Selection.show(m.current.selection),
      );
    selected(deleted, Setup);
    selected(Test_Undo.apply(deleted, Globals(Undo)), first_premise);
  });

let tests = (
  "DerivationSelection",
  [
    test_case("delete the only tree and undo", `Quick, deleting_only_tree),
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
    test_case(
      "calculate fills in missing cells",
      `Quick,
      calculate_fills_missing_cells,
    ),
    test_case("Tree.nth_opt is total", `Quick, tree_nth_opt),
    test_case(
      "deleting the selected premise moves the selection to the goal",
      `Quick,
      deleting_the_selected_premise(scratch),
    ),
    test_case(
      "the same in Exercises mode",
      `Quick,
      deleting_the_selected_premise(exercises),
    ),
    test_case(
      "popping out the selected premise selects it in its new tree",
      `Quick,
      popping_out_the_selected_premise,
    ),
    test_case(
      "a new pad moves a premise selection to its goal",
      `Quick,
      adding_a_pad_with_a_premise_selected,
    ),
    test_case(
      "adding a second premise keeps the selection",
      `Quick,
      adding_a_second_premise,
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
