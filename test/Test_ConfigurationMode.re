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

let rec ids_of = (seg: Base.segment): list(Id.t) =>
  List.concat_map(
    ~f=
      (p: Base.piece) =>
        switch (p) {
        | Tile(t) => [t.id, ...List.concat_map(~f=ids_of, t.children)]
        | Grout(g) => [g.id]
        | Secondary(s) => [s.id]
        | Projector(pr) => [pr.id]
        },
    seg,
  );

let duplicate_ids = (seg: Base.segment): int => {
  let ids = ids_of(seg);
  List.length(ids)
  - List.length(List.dedup_and_sort(~compare=Id.compare, ids));
};

let well_formed = (config_type, ()) => {
  let seg = pieces_of(config_type);
  let name = Web.ConfigurationMode.Model.config_name_of_type(config_type);
  check(
    list(string),
    name ++ ": no tile has a shard/children mismatch",
    [],
    bad_tiles(seg),
  );
  check(int, name ++ ": no duplicated piece ids", 0, duplicate_ids(seg));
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

let one_shortcut_override = (): Language.Exp.t => {
  module G = Language.IdTagged.FreshGrammar.Exp;
  G.tuple_entries([
    G.labeled(
      "Projection",
      G.tuple_entries([
        G.labeled(
          Web.ShortcutAction.label(Fold),
          Language.BuiltinsADT.Shortcut.exp_of_binding(Unbound),
        ),
      ]),
    ),
  ]);
};

let pending_shortcuts = () =>
  check(
    int,
    "interim () sends no shortcut override update",
    0,
    handle_answer(
      ~slide=Shortcuts,
      ~asked=1,
      ~answers=1,
      Language.Exp.fresh(Tuple([])),
    )
    |> List.length,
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
    one_shortcut_override()
    |> handle_answer(~slide=Shortcuts, ~asked=2, ~answers)
    |> List.length;
  check(pair(int, int), "nor old shortcuts", (1, 0), (sent(2), sent(1)));
};
let shortcut_conflict_alerts = () =>
  Test_Keyboard.on(
    PC,
    () => {
      module H = Virtual_dom_test_helpers.Node_helpers;
      let cell =
        Web.CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp));
      let globals =
        Web.Globals.Model.init(
          ~settings={
            ...Web.Settings.Model.init,
            core: {
              ...Web.Settings.Model.init.core,
              dynamics: false,
            },
            shortcut_overrides: [
              (Web.ShortcutAction.label(Fold), Some("alt+j")),
              (Web.ShortcutAction.label(Statics), Some("alt+j")),
            ],
          },
          (),
        );
      let render = current => {
        let model: CM.Model.t =
          CM.Update.calculate(
            ~settings=globals.settings.core,
            ~autoprobe_mode=Off,
            ~is_edited=true,
            ~schedule_action=_ => (),
            {
              current,
              configs: [(ColorScheme, cell), (Shortcuts, cell)],
            },
          );
        Virtual_dom.Vdom.Node.div(
          CM.View.view(
            ~globals,
            ~signal=_ => Ui_effect.Ignore,
            ~inject=_ => Ui_effect.Ignore,
            ~selected=None,
            model,
          ),
        )
        |> H.unsafe_convert_exn
        |> H.select(~selector="[role=alert]")
        |> List.map(~f=H.inner_text);
      };
      check(
        list(string),
        "ColorScheme shows no shortcut alerts",
        [],
        render(0),
      );
      check(
        list(string),
        "Shortcuts renders conflict alerts",
        ["Alt+J runs Fold. Choose another key for Statics."],
        render(1),
      );
    },
  );

let tests = [
  (
    "ConfigurationMode.models",
    [
      test_case(
        "pending shortcuts keep active bindings",
        `Slow,
        pending_shortcuts,
      ),
      test_case("save model-only changes", `Slow, slide_models),
      test_case(
        "Shortcuts view renders conflict alerts",
        `Quick,
        shortcut_conflict_alerts,
      ),
    ],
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
