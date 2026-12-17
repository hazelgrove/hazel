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
  let (_, source) = Web.ConfigurationMode.Model.default_source(config_type);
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
                String.concat(~sep="", Tile.label(t))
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
      Web.ColorConfiguration.vars_of_source(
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

/* ── The theme follows the model, not the event ────────────────────────

   `perform_side_effect` paints the theme when an evaluation ARRIVES. Undo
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
    switch (Web.EvalResult.Model.get_value(evaluated(result))) {
    | Some(v) => phys_equal(v, result)
    | None => false
    },
  );
};

/* ── The coding agent works on config slides ──────────────────────────

   Configuration mode used to fall through to the agent panel's "not
   available here" placeholder, together with Tutorial and Exercises. Config
   slides are plain cell editors, like Scratch code slides, so the agent runs
   there: each slide has its own agent, and its edits land in that slide. */
let config_model = () =>
  CM.Model.unpersist(
    ~settings=Language.CoreSettings.on,
    CM.StoreConfig.default(),
  );

let update = (action: CM.Update.t, model: CM.Model.t) =>
  CM.Update.update(
    ~schedule_action=_ => (),
    ~schedule_global=_ => (),
    ~settings=Web.Settings.Model.init,
    action,
    model,
  ).
    model;

/* An agent action from the current slide's panel, as AgentView routes it */
let agent_update = (action: Web.Agent.Update.Action.t, model: CM.Model.t) =>
  update(
    AgentAction(CM.Model.get_current_config_type(model), action),
    model,
  );

let chat_title = (agent: Web.Agent.Model.t): string =>
  Web.ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system).
    title;

let agent_available_in_config = () => {
  let model = config_model();
  let (_, slide) = CM.Model.get_current_slide(model);
  check(
    bool,
    "the panel targets the current config slide's editor and agent",
    true,
    switch (Web.AgentView.availability(Config(model))) {
    | Available({editor, agent, _}) =>
      phys_equal(editor, slide.editor) && phys_equal(agent, slide.agent)
    | Excluded(_) => false
    },
  );
};

let agent_excluded_on_derivation_slides = () => {
  let drv =
    Web.ScratchMode.Scratchpad.blank_drv(
      ~settings=Language.CoreSettings.on,
      "Derivation 1",
    );
  check(
    bool,
    "a derivation slide is a named exclusion",
    true,
    switch (
      Web.AgentView.availability(
        Scratch({
          current: 0,
          scratchpads: [drv],
        }),
      )
    ) {
    | Excluded(Derivation) => true
    | Excluded(Tutorial | Exercises)
    | Available(_) => false
    },
  );
};

let agent_edits_land_in_config_editor = () => {
  let model = config_model();
  let segment =
    switch (Parser.to_zipper(~root=Exp, "1 + 2")) {
    | Some(z) => Zipper.zip(z)
    | None => fail("could not parse the replacement program")
    };
  let model' = agent_update(LoadSegmentIntoEditor(segment), model);
  check(
    string,
    "the agent's program replaces the current config slide's",
    "1 + 2",
    CM.Model.get_current_config(model')
    |> snd
    |> Web.CellEditor.Model.to_string,
  );
};

let agent_is_per_slide = () => {
  let model = config_model();
  let disabled = (slide: CM.Model.slide) =>
    List.mem(
      slide.agent.prompting.disabled_tool_names,
      "insert_after",
      ~equal=String.equal,
    );
  let model' = agent_update(SetToolEnabled("insert_after", false), model);
  check(
    list(bool),
    "only the current slide's agent changes",
    List.mapi(~f=(i, _) => i == model.current, model.configs),
    List.map(~f=((_, slide)) => disabled(slide), model'.configs),
  );
};

/* Agent replies arrive asynchronously. One that arrives after you switched
   slides still belongs to the slide that asked: it used to land on the
   current slide instead, raising "Chat not found" for chat-addressed
   replies (dropping the reply and leaving the asking agent waiting). */
let agent_reply_follows_its_slide = () => {
  let model = config_model();
  let (asker, slide) = CM.Model.get_current_slide(model);
  let chat = slide.agent.chat_system.current;
  let switched = update(SwitchConfig(1 - model.current), model);
  let (other, _) = CM.Model.get_current_slide(switched);
  let replied =
    update(
      AgentAction(asker, HandleChatNamingResponse("Greener comments", chat)),
      switched,
    );
  check(
    string,
    "the reply lands on the slide that asked",
    "Greener comments",
    chat_title(CM.Model.get_slide(asker, replied).agent),
  );
  check(
    bool,
    "the current slide's agent is untouched",
    true,
    phys_equal(
      CM.Model.get_slide(other, replied).agent,
      CM.Model.get_slide(other, switched).agent,
    ),
  );
  check(
    int,
    "the current slide stays current",
    switched.current,
    replied.current,
  );
};

/* Conversations persist on their own keys (config:<slide>:agent) and come
   back on load; the StoreConfig blob, rewritten on every autosave, carries
   no conversation. */
let agent_persists_apart_from_config = () => {
  let title = "Config agent persistence round trip";
  let model = config_model();
  let (asker, slide) = CM.Model.get_current_slide(model);
  let named =
    agent_update(
      HandleChatNamingResponse(title, slide.agent.chat_system.current),
      model,
    );
  CM.AgentStore.save(named);
  CM.StoreConfig.save(CM.Model.persist(named));
  let reloaded = config_model() |> CM.AgentStore.load;
  check(
    string,
    "the conversation comes back on its slide",
    title,
    chat_title(CM.Model.get_slide(asker, reloaded).agent),
  );
  check(
    bool,
    "the StoreConfig blob does not carry it",
    false,
    String.is_substring(
      CM.StoreConfig.load()
      |> CM.StoreConfig.sexp_of_t
      |> Sexplib.Sexp.to_string,
      ~substring=title,
    ),
  );
};

let tests = [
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
      /* Slow: it analyzes the whole Colors slide (see
         Test_ColorConfiguration) */
      test_case(
        "startup theme is complete",
        `Slow,
        startup_theme_is_complete,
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
    ],
  ),
  (
    "ConfigurationMode.agent",
    [
      test_case(
        "agent is available in Configuration",
        `Quick,
        agent_available_in_config,
      ),
      test_case(
        "agent is excluded on derivation slides",
        `Quick,
        agent_excluded_on_derivation_slides,
      ),
      test_case(
        "agent edits land in the config editor",
        `Quick,
        agent_edits_land_in_config_editor,
      ),
      test_case(
        "agent reply follows its slide",
        `Quick,
        agent_reply_follows_its_slide,
      ),
      test_case(
        "agent persists apart from the config blob",
        `Quick,
        agent_persists_apart_from_config,
      ),
      test_case(
        "each config slide has its own agent",
        `Quick,
        agent_is_per_slide,
      ),
    ],
  ),
];
