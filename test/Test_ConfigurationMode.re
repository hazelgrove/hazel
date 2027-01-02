open Alcotest;
open Haz3lcore;

/* The config slides are GENERATED (see ColorConfiguration / ShortcutConfiguration)
   rather than parsed from committed .hz text, which makes one mistake easy and
   invisible: building a term with a module-level FreshGrammar value shares one
   id across every occurrence. Statics does not care — the program still checks —
   but the editor collapses the duplicates into a single tile with N shards and
   Highlight.of_tile fails at render time. These pin both the symptom and the
   cause, since neither shows up in a type-level test. */

let pieces_of = (config_type): Base.segment => {
  let source = Web.ConfigurationMode.Model.default_source(config_type);
  Zipper.zip(PersistentZipper.unpersist(source, ~root=Exp));
};

/* Editor invariant: a tile has exactly one more shard than it has children. */
let rec bad_tiles = (seg: Base.segment): list(string) =>
  List.concat_map(
    ~f=
      (p: Base.piece) =>
        switch (p) {
        | Tile(t) =>
          let here =
            List.length(t.shards) != List.length(t.children) + 1
              ? [
                String.concat(Tile.label(t))
                ++ " shards="
                ++ string_of_int(List.length(t.shards))
                ++ " children="
                ++ string_of_int(List.length(t.children)),
              ]
              : [];
          here @ List.concat_map(~f=bad_tiles, t.children);
        | _ => []
        },
    seg,
  );

let well_formed = (config_type, ()) => {
  let seg = pieces_of(config_type);
  let name = Web.ConfigurationMode.Model.config_name_of_type(config_type);
  check(
    list(string),
    name ++ ": no tile has a shard/children mismatch",
    [],
    bad_tiles(seg),
  );
  check(
    int,
    name ++ ": no duplicated piece ids",
    0,
    PieceIds.duplicate_ids(seg),
  );
};

/* ── Color theme cache ────────────────────────────────────────────────

   The cache is only ever read when the key computed at startup, from the
   store, equals the key written at evaluation time, from the live model. So
   the whole thing rests on `theme_key` surviving `unpersist` -> `persist`.
   If it does not, the cache silently never hits: no error, no warning, just
   the slow path forever. That is worth pinning explicitly. */
module CM = Web.ConfigurationMode;

let colors_key = CM.Model.persistence_key(ColorScheme);

let key_round_trips = (label, p) =>
  check(
    string,
    label ++ ": theme key survives unpersist -> persist",
    CM.theme_key(p),
    CM.theme_key(
      CM.Model.persist(
        CM.Model.unpersist(~settings=Language.CoreSettings.on, p),
      ),
    ),
  );

/* An untouched slide persists as None, so the key must be stable across a
   reload that never opens Config mode. */
let default_key_round_trips = () =>
  key_round_trips("untouched", CM.StoreConfig.default());

/* A user-edited slide persists as Some(..); the key has to round-trip the
   serialized zipper too, not just the None. */
let edited_source = () => {
  let text = Web.ColorConfiguration.source.backup_text;
  let edited =
    Str.replace_first(
      Str.regexp_string("^^check(false)"),
      "^^check(true)",
      text,
    );
  check(
    bool,
    "the edit actually changed the source",
    true,
    !String.equal(edited, text),
  );
  Haz3lcore.PersistentZipper.of_slide_text(edited);
};

let normalize = p =>
  CM.Model.persist(
    CM.Model.unpersist(~settings=Language.CoreSettings.on, p),
  );

/* Normalized once, because that is the shape both the store and the cache
   actually hold — each is written by `persist`. */
let edited_persistent = () =>
  normalize((
    0,
    [
      (
        colors_key,
        Some(
          Web.CellEditor.Model.from_persistent_zipper(
            ~root=Exp,
            edited_source(),
          ),
        ),
      ),
    ],
  ));

let edited_key_round_trips = () =>
  key_round_trips("edited", edited_persistent());

/* And the two must not collide, or a dark-mode user gets served the light
   theme out of the cache. */
let edited_key_differs = () =>
  check(
    bool,
    "an edited slide keys differently from the built-in one",
    true,
    !
      String.equal(
        CM.theme_key(edited_persistent()),
        CM.theme_key(CM.StoreConfig.default()),
      ),
  );

/* A theme cached by another build must not pass for this one's: the key
   starts with the committed table's stamp, where the head script looks. */
let key_starts_with_the_table_stamp = () =>
  check(
    string,
    "the key's first part is the table's stamp",
    Lazy.force(Web.ColorConfiguration.table_stamp),
    CM.theme_key(CM.StoreConfig.default())
    |> String.split(~on=':')
    |> List.hd_exn,
  );

/* The inline <head> script in index.html parses this format too, so the
   values that actually occur — parens, commas, spaces, percent, hash — have
   to survive it. Newline is the delimiter precisely because no CSS color
   value can contain one. */
let theme_cache_round_trips = () => {
  let vars = [
    ("BR1", "oklch(0.85 0.07 90)"),
    ("SHADOW", "color-mix(in oklab, oklch(0.5 0.1 90) 33%, transparent)"),
    ("NONE", "transparent"),
    ("HEX", "#a1b2c3"),
  ];
  check(
    option(pair(string, list(pair(string, string)))),
    "encode -> decode is the identity",
    Some(("k1:k2", vars)),
    CM.decode_theme(CM.encode_theme(~key="k1:k2", vars)),
  );
};

/* Cheap but load-bearing: the startup theme is only complete if the slide
   really produces every variable the stylesheets consume. */
let startup_theme_is_complete = () => {
  let produced =
    List.map(
      ~f=fst,
      Web.ColorConfiguration.theme_of_slide(
        CM.colors_source(CM.StoreConfig.default()),
      ),
    );
  let declared = Web.ColorConfiguration.all_targets;
  check(
    list(string),
    "the startup theme defines every declared color",
    [],
    List.filter(
      ~f=n => !List.mem(produced, n, ~equal=String.equal),
      declared,
    ),
  );
};

/* Which slides the committed table answers for. An older build may have
   stored an unchanged slide as text of its own, which must still count as
   the committed one; any other slide must get its own colors, or none. */
let the_table_is_only_for_the_committed_slide = () => {
  module CC = Web.ColorConfiguration;
  check(
    bool,
    "a stored copy that was not changed counts as committed",
    true,
    CC.is_committed(
      PersistentZipper.persist(
        PersistentZipper.unpersist(CC.source, ~root=Exp),
      ),
    ),
  );
  check(
    bool,
    "an edited slide does not",
    false,
    CC.is_committed(edited_source()),
  );
  check(
    list(pair(string, string)),
    "a slide that is no theme gets no colors from the table",
    [],
    CC.theme_of_slide(PersistentZipper.of_slide_text("1 + 1")),
  );
};

/* ── The theme follows the model, not the event ────────────────────────

   `ConfigurationMode.Update.update` paints the theme when an evaluation ARRIVES. Undo
   installs a whole `Page.Model.t` from the history stack and never replays the
   actions that produced it, so no `UpdateResult` is sent and nothing repaints
   -- the buffer and the printed result went back while the document kept the
   colors of a future that had been undone. `Update.calculate` reconciles
   against the model instead, and it reads the value through
   `EvalResult.Model.get_value`.

   That accessor is the hinge. If it ever stops returning what `UpdateResult`
   carried -- a `Calc` change, a different result wrapper -- the reconcile
   turns into a no-op and undo silently stops repainting again, with nothing
   failing. So pin the two against each other. */
let evaluated = (result: Language.Exp.t): Web.EvalResult.Model.t => {
  let updated =
    Web.EvalResult.Update.update(
      ~settings=Web.Settings.Model.init,
      UpdateResult(
        ResultOk({
          result,
          state: Language.EvaluatorState.empty,
        }),
      ),
      Web.EvalResult.Model.init,
    );
  updated.model;
};

let value_read_back_matches_the_event = () => {
  let result = Language.Exp.fresh(EmptyHole);
  check(
    bool,
    "get_value returns the very value UpdateResult carried",
    true,
    Web.EvalResult.Model.get_value(evaluated(result))
    |> Option.exists(~f=v => phys_equal(v, result)),
  );
};

/* Tiny user programs stand in for the two long built-in slides. */
let small_slides = () => (
  0,
  List.mapi(CM.Model.all_of_config_type, ~f=(i, slide) =>
    (
      CM.Model.persistence_key(slide),
      Some(
        Web.CellEditor.Model.from_persistent_zipper(
          ~root=Exp,
          {
            format: Haz3lcore.PersistentZipper.current_format,
            zipper: "",
            backup_text: Int.to_string(i + 1),
          },
        ),
      ),
    )
  ),
);

/* The page handles the answer to its request number `answers`, when the open
   slide waits for number `asked`. What is sent to the rest of the page. */
let handle_answer =
    (~slide=CM.Model.ColorScheme, ~asked, ~answers, result: Language.Exp.t)
    : list(Web.Settings.Update.t) => {
  let sent = ref([]);
  let model =
    CM.Model.switch_config(
      slide,
      CM.Model.unpersist(~settings=Language.CoreSettings.on, small_slides()),
    );
  let waits = (cell: Web.CellEditor.Model.t) => {
    ...cell,
    result: {
      ...cell.result,
      asked: Some(asked),
    },
  };
  let _ =
    CM.Update.update(
      ~schedule_action=_ => (),
      ~apply_settings=a => sent := [a, ...sent^],
      ~settings=Web.Settings.Model.init,
      CellAction(
        ResultAction(
          Answer(
            answers,
            UpdateResult(
              ResultOk({
                result,
                state: Language.EvaluatorState.empty,
              }),
            ),
          ),
        ),
      ),
      {
        ...model,
        configs:
          List.map(model.configs, ~f=((t, cell)) => (t, waits(cell))),
      },
    );
  sent^;
};
let cached_theme = () => Util.JsUtil.get_local_storage("HAZEL_THEME");

/* Every evaluation of the slide arrives here, those of a half-finished edit
   included, and such a slide may be no theme at all. The cached theme has to
   survive it, or a reload before the slide is repaired loses the colors. */
let a_non_theme_keeps_the_cached_theme = () => {
  Test_HazelDB.fake_storage();
  let cached =
    CM.encode_theme(~key="k", [("ui-bkg", "oklch(18% 0.02 250)")]);
  Util.JsUtil.set_local_storage("HAZEL_THEME", cached);
  let _ = handle_answer(~asked=1, ~answers=1, Language.Exp.fresh(EmptyHole));
  check(
    option(string),
    "the cache still holds the last theme",
    Some(cached),
    cached_theme(),
  );
};

let slide_models = () => {
  let load = CM.Model.unpersist(~settings=Language.CoreSettings.on);
  let defaults = CM.StoreConfig.default();
  let original = load(defaults);
  let zipper = (cell: Web.CellEditor.Model.t) =>
    cell.editor.editor.state.zipper;
  let colors = CM.Model.get_current_config(original) |> snd |> zipper;
  /* The slide starts with comments. Put the caret on the first let. */
  let seg = Zipper.zip(colors);
  let multi =
    Move.jump_to_id_indicated(
      colors,
      Segment.root_id(Segment.skel(seg), seg),
    )
    |> Option.value_exn
    |> Test_Editing.perform_one(Probe(ToggleManual))
    |> Result.ok
    |> Option.value_exn;
  check(
    bool,
    "multi on Colors",
    false,
    Id.Map.is_empty(multi.refractors.multis.ids),
  );
  let cell = Web.CellEditor.Model.mk(Editor.Model.mk(multi, ~root=Exp));
  let (_, stored) =
    CM.Model.persist({
      ...original,
      configs: [(ColorScheme, cell)],
    });
  check(
    bool,
    "save the multi alone",
    true,
    Option.is_some(snd(List.hd_exn(stored))),
  );
  let edit = ((ct, cell)) => {
    let z = zipper(cell);
    let edited =
      ZipperBase.MapPiece.go(
        fun
        | Projector(p) => [
            Projector({
              ...p,
              model: p.model ++ " ",
            }),
          ]
        | piece => [piece],
        z,
      );
    check(bool, "edited projectors", false, phys_equal(z, edited));
    check(
      string,
      "same text",
      PersistentZipper.to_string(z),
      PersistentZipper.to_string(edited),
    );
    (ct, Web.CellEditor.Model.mk(Editor.Model.mk(edited, ~root=Exp)));
  };
  let edited = {
    ...original,
    configs: List.map(original.configs, ~f=edit),
  };
  let saved = CM.Model.persist(edited);
  List.iter(snd(saved), ~f=((name, cell)) =>
    check(bool, name, true, Option.is_some(cell))
  );
  check(
    bool,
    "unchanged defaults",
    true,
    Poly.equal(defaults, CM.Model.persist(original)),
  );
  let programs = (m: CM.Model.t) =>
    List.map(m.configs, ~f=((_, cell)) =>
      PersistentZipper.persist(zipper(cell)).zipper
    );
  check(
    bool,
    "saved models survive reload",
    true,
    Poly.equal(programs(edited), programs(load(saved))),
  );
};

/* ── The config editor is selected in Configuration mode ──────────────

   The page keeps one selection, and a selection from another mode reaches
   no editor: keys go nowhere, and cursor actions (Reparse, Problems
   next/previous) find nothing, until the user clicks into the editor. */
let ignore_inject = _ => Ui_effect.Ignore;

let selects_an_editor = (selection, editors: Web.Editors.Model.t) =>
  Option.is_some(
    Web.Editors.Selection.get_cursor_info(
      ~inject=ignore_inject,
      ~selection,
      editors,
    ).
      editor,
  );

/* A reload in Configuration mode starts from default_selection. */
let reload_selects_config_editor = () => {
  let editors: Web.Editors.Model.t =
    Config(
      CM.Model.unpersist(
        ~settings=Language.CoreSettings.on,
        CM.StoreConfig.default(),
      ),
    );
  check(
    bool,
    "the default selection reaches the config editor",
    true,
    selects_an_editor(
      Web.Editors.Selection.default_selection(editors),
      editors,
    ),
  );
};

module D = Test_DerivationSelection;

module Focus = Haz3lcore.FocusEffect;

let with_page = f => {
  let prior = Focus.scheduled^;
  Fun.protect(
    ~finally=() => Focus.scheduled := prior,
    () => D.with_clean_store(f),
  );
};

let check_focus = () =>
  check(
    bool,
    "cell focus scheduled",
    true,
    Poly.equal(Focus.scheduled^, Some(Focus.Cell)),
  );

let scratch_page = () =>
  OneLessonPage.first()
  |> D.page_update(Editors(SwitchMode(Scratch)))
  |> D.page_update(MakeActive(Scratch(Cell(MainEditor))));

let apply = (action, page) => D.page_update(Editors(action), page);

/* Switching into Configuration mode replaces the old mode's selection. */
let switch_selects_config_editor = (action: Web.Editors.Update.t, ()) =>
  with_page(() => {
    let page = D.page_update(MakeActive(Assistant), scratch_page());
    Focus.scheduled := None;
    let page = apply(action, page);
    check(
      bool,
      "in Configuration mode",
      true,
      switch (page.editors) {
      | Config(_) => true
      | Scratch(_)
      | Documentation(_)
      | Exercises(_)
      | Tutorial(_) => false
      },
    );
    check(
      bool,
      "the selection reaches the config editor",
      true,
      selects_an_editor(page.selection, page.editors),
    );
    check_focus();
  });

/* ── The selection follows mode, scratchpad and exercise switches ───── */

/* A selection that still fits is kept: Scratch and Documentation share
   their selection type, so a switch between them keeps what was clicked. */
let fitting_selection_is_kept = () => {
  /* Give both modes a derivation pad. Resetting to Setup would lose the
     selected goal, whereas a code pad's main cell is already its default. */
  let page = D.scratch.enter(OneLessonPage.first());
  switch (page.editors) {
  | Scratch(m) => Web.Editors.Store.save(Documentation(m))
  | Documentation(_)
  | Exercises(_)
  | Config(_)
  | Tutorial(_) => fail("expected a scratchpad")
  };
  let page = D.page_update(MakeActive(D.scratch.select(D.goal)), page);
  Focus.scheduled := None;
  let next = apply(SwitchMode(Documentation), page);
  check_focus();
  check(
    bool,
    "scratch cell fits documentation",
    true,
    Web.Editors.Selection.fits(page.selection, next.editors),
  );
  check(
    string,
    "same cell",
    Web.Editors.Selection.show(page.selection),
    Web.Editors.Selection.show(next.selection),
  );
  check(
    bool,
    "documentation editor",
    true,
    selects_an_editor(next.selection, next.editors),
  );
};

/* A code selection must give way to Setup on the first derivation exercise. */
let exercise_kind_switch = () => {
  let code =
    apply(SwitchMode(Exercises), scratch_page())
    |> D.page_update(
         MakeActive(
           Exercises(Code(Cell(YourTestsValidation, MainEditor))),
         ),
       );
  check(
    bool,
    "starts in code",
    true,
    selects_an_editor(code.selection, code.editors),
  );
  let page = D.exercises.enter(code);
  check(
    string,
    "derivation setup",
    Web.Editors.Selection.show(D.exercises.select(Setup)),
    Web.Editors.Selection.show(page.selection),
  );
  check(
    bool,
    "exercise editor",
    true,
    selects_an_editor(page.selection, page.editors),
  );
};

/* Leaving Exercises for Scratch replaces the Exercises selection. */
let exercises_to_scratch_selects_editor = () => {
  let page = apply(SwitchMode(Exercises), scratch_page());
  let page =
    D.page_update(
      MakeActive(Exercises(Code(Cell(YourTestsValidation, MainEditor)))),
      page,
    );
  let page = apply(SwitchMode(Scratch), page);
  check(
    bool,
    "the selection reaches the scratch editor",
    true,
    selects_an_editor(page.selection, page.editors),
  );
};

/* Exercises starts on a cell a student can edit, not the read-only
   Prelude, so typed keys land somewhere. */
let exercises_selects_editable_cell = () => {
  let page = apply(SwitchMode(Exercises), scratch_page());
  check(
    bool,
    "the selection reaches an exercise editor",
    true,
    selects_an_editor(page.selection, page.editors),
  );
  let editable_by_students =
    switch (page.selection) {
    | Exercises(Code(Cell(pos, _))) =>
      Web.CodeExercise.is_editable(pos, ~instructor_mode=false)
    | Exercises(Code(TextBox) | Derivation(_) | TheoremExercise(_))
    | Scratch(_)
    | Tutorial(_)
    | Configuration(_)
    | Assistant =>
      fail(
        "expected a code exercise cell: "
        ++ Web.Editors.Selection.show(page.selection),
      )
    };
  check(bool, "a student can edit it", true, editable_by_students);
};

/* Moving from a code scratchpad to a derivation one replaces the code cell
   selection, which reaches no editor there, with the pad's first cell. */
let derivation_pad_selects_editor = () => {
  let page = apply(Scratch(AddDrvSlide), scratch_page());
  check(
    bool,
    "on a derivation scratchpad",
    true,
    switch (page.editors) {
    | Scratch(m) =>
      switch (List.nth_exn(m.scratchpads, m.current).kind) {
      | Drv(_) => true
      | Code(_) => false
      }
    | Documentation(_)
    | Exercises(_)
    | Config(_)
    | Tutorial(_) => false
    },
  );
  check(
    bool,
    "the selection reaches a derivation cell",
    true,
    selects_an_editor(page.selection, page.editors),
  );
};

/* An update within the mode must not take focus from a text box or the assistant. */
let sidebar_focus = (mode, box, action, ()) =>
  with_page(() => {
    Test_SidebarDefaults.small_config();
    let page = apply(SwitchMode(mode), scratch_page());
    List.iter(
      [box, Web.Editors.Selection.Assistant],
      ~f=selection => {
        let active = D.page_update(MakeActive(selection), page);
        Focus.scheduled := None;
        let updated = apply(action, active);
        check(
          string,
          "same selection",
          Web.Editors.Selection.show(selection),
          Web.Editors.Selection.show(updated.selection),
        );
        check(
          bool,
          "no editor focus requested",
          true,
          Option.is_none(Focus.scheduled^),
        );
        check(
          bool,
          "no cell cursor",
          false,
          selects_an_editor(updated.selection, updated.editors),
        );
        check(
          bool,
          "no derivation",
          true,
          Option.is_none(
            Web.Editors.Selection.get_derivation_info(
              ~selection=updated.selection,
              updated.editors,
            ),
          ),
        );
      },
    );
  });

/* Each exercise kind must accept its own cell and reject the other two. */
let exercise_cells = () => {
  let page = apply(SwitchMode(Exercises), scratch_page());
  let visits =
    List.map([`Code, `Derivation, `Theorem], ~f=kind =>
      apply(
        Exercises(SwitchExercise(Test_SaveLeft.index_of_kind(kind))),
        page,
      )
    );
  List.iteri(visits, ~f=(i, active) =>
    List.iteri(
      visits,
      ~f=(j, source) => {
        let selection = source.selection;
        let name = Web.Editors.Selection.show(selection);
        check(
          bool,
          "fits " ++ name,
          Int.equal(i, j),
          Web.Editors.Selection.fits(selection, active.editors),
        );
        check(
          bool,
          "cursor " ++ name,
          Int.equal(i, j),
          selects_an_editor(selection, active.editors),
        );
        if (!Int.equal(i, j)) {
          check(
            bool,
            "no stale derivation " ++ name,
            true,
            Option.is_none(
              Web.Editors.Selection.get_derivation_info(
                ~selection,
                active.editors,
              ),
            ),
          );
        };
      },
    )
  );
};

/* After any sequence of mode switches the selected editor is reachable. */
let switches_reach_editor = modes =>
  with_page(() => {
    Test_SidebarDefaults.small_config();
    let visit = (page, mode) => {
      let page = apply(SwitchMode(mode), page);
      check(
        bool,
        Web.EditorMode.show(mode),
        true,
        selects_an_editor(page.selection, page.editors),
      );
      page;
    };
    let _ = List.fold(modes, ~init=scratch_page(), ~f=visit);
    true;
  });

let switches =
  QCheck.make(
    ~print=QCheck.Print.list(Web.EditorMode.show),
    /* The mode menu dispatches on change. Tutorial rejects a repeat visit. */
    QCheck.Gen.(
      map(
        List.remove_consecutive_duplicates(~equal=Web.EditorMode.equal),
        list_size(int_range(1, 4), Programs.pick(Web.EditorMode.all)),
      )
    ),
  );

/* An answer can come after an undo, or after the next edit. What it says is
   then of another text than the slide has. */
let an_old_answer_is_not_applied = () => {
  Test_HazelDB.fake_storage();
  let shows = color =>
    cached_theme()
    |> Option.exists(
         ~f=
           String.is_substring(
             ~substring=Web.ColorConfiguration.C.to_css(color),
           ),
       );
  let (now, old) = Web.ColorConfiguration.C.(Rgb(1, 2, 3), Rgb(4, 5, 6));
  let _ =
    handle_answer(
      ~asked=2,
      ~answers=2,
      Test_ColorConfiguration.uniform_value(now),
    );
  check(bool, "its own colors", true, shows(now));
  let _ =
    handle_answer(
      ~asked=2,
      ~answers=1,
      Test_ColorConfiguration.uniform_value(old),
    );
  check(
    pair(bool, bool),
    "and not the old ones after",
    (true, false),
    (shows(now), shows(old)),
  );
  let sent = answers =>
    Language.Exp.fresh(EmptyHole)
    |> handle_answer(~slide=Shortcuts, ~asked=2, ~answers)
    |> List.length;
  check(pair(int, int), "nor old shortcuts", (1, 0), (sent(2), sent(1)));
};

let tests = [
  (
    "Editors.selection",
    [
      test_case(
        "tutorial update leaves sidebar focus alone",
        `Quick,
        sidebar_focus(
          Tutorial,
          Tutorial(TextBox),
          Tutorial(SwitchExercise(0)),
        ),
      ),
      test_case(
        "configuration update leaves sidebar focus alone",
        `Quick,
        sidebar_focus(
          Config,
          Configuration(TextBox),
          Configuration(SwitchConfig(0)),
        ),
      ),
      test_case("exercise cells belong to one kind", `Quick, () =>
        with_page(exercise_cells)
      ),
      test_case("Exercises code to derivation", `Quick, () =>
        with_page(exercise_kind_switch)
      ),
      test_case(
        "a fitting selection is kept (Scratch -> Documentation)", `Quick, () =>
        with_page(fitting_selection_is_kept)
      ),
      test_case("Exercises -> Scratch selects the scratch editor", `Quick, () =>
        with_page(exercises_to_scratch_selects_editor)
      ),
      test_case("Exercises starts on a cell students can edit", `Quick, () =>
        with_page(exercises_selects_editable_cell)
      ),
      test_case(
        "a new derivation scratchpad selects a derivation cell", `Quick, () =>
        with_page(derivation_pad_selects_editor)
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=1,
        ~count=15,
        "switches reach an editor",
        switches,
        switches_reach_editor,
      ),
  ),
  (
    /* Each visit loads the complete configuration, including Colors. */
    "ConfigurationMode.selection",
    [
      test_case(
        "reload in Configuration mode selects the config editor",
        `Slow,
        reload_selects_config_editor,
      ),
      test_case(
        "SwitchMode(Config) selects the config editor",
        `Slow,
        switch_selects_config_editor(SwitchMode(Config)),
      ),
      test_case(
        "ShowConfig selects the config editor",
        `Slow,
        switch_selects_config_editor(ShowConfig(ColorScheme)),
      ),
    ],
  ),
  (
    "ConfigurationMode.ids",
    [
      test_case(
        "a hole cannot reuse a tile's id",
        `Quick,
        () => {
          let tile =
            Parser.to_segment(~root=Exp, "1")
            |> Option.value_exn
            |> List.hd_exn;
          let hole = Piece.mk_grout(~id=Piece.id(tile), Convex);
          check(
            int,
            "one conflict",
            1,
            PieceIds.duplicate_ids([tile, hole]),
          );
        },
      ),
    ],
  ),
  (
    "ConfigurationMode.models",
    [test_case("save model-only changes", `Slow, slide_models)],
  ),
  (
    "ConfigurationMode.default_source",
    List.map(
      ~f=
        config_type =>
          test_case(
            Web.ConfigurationMode.Model.config_name_of_type(config_type)
            ++ " source is well-formed",
            `Quick,
            well_formed(config_type),
          ),
      Web.ConfigurationMode.Model.all_of_config_type,
    ),
  ),
  (
    "ConfigurationMode.theme_key",
    [
      test_case(
        "untouched slide round-trips",
        `Quick,
        default_key_round_trips,
      ),
      /* Slow: each loads the edited Colors slide through the store */
      test_case("edited slide round-trips", `Slow, edited_key_round_trips),
      test_case("edited slide keys differently", `Slow, edited_key_differs),
      test_case("cache format round-trips", `Quick, theme_cache_round_trips),
      test_case(
        "the key starts with the table's stamp",
        `Quick,
        key_starts_with_the_table_stamp,
      ),
      test_case(
        "startup theme is complete",
        `Quick,
        startup_theme_is_complete,
      ),
      test_case(
        "the table is only for the committed slide",
        `Quick,
        the_table_is_only_for_the_committed_slide,
      ),
    ],
  ),
  (
    "ConfigurationMode.reconcile",
    [
      test_case(
        "value read back matches the event",
        `Quick,
        value_read_back_matches_the_event,
      ),
      test_case(
        "a slide that is no theme keeps the cached one",
        `Quick,
        a_non_theme_keeps_the_cached_theme,
      ),
      test_case(
        "an old answer is not applied",
        `Quick,
        an_old_answer_is_not_applied,
      ),
    ],
  ),
];
