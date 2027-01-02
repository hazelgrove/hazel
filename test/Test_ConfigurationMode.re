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

/* Routing is independent of the large built-in settings programs. */
let config_model = (): CM.Model.t => {
  current: 0,
  dormant_agents: [],
  configs:
    List.map(CM.Model.all_of_config_type, ~f=ct =>
      (
        ct,
        CM.Model.mk_slide(
          Web.CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp)),
        ),
      )
    ),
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
  let waits = (slide: CM.Model.slide): CM.Model.slide => {
    ...slide,
    editor: {
      ...slide.editor,
      result: {
        ...slide.editor.result,
        asked: Some(asked),
      },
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
          List.map(model.configs, ~f=((t, slide)) => (t, waits(slide))),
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
      configs: [(ColorScheme, CM.Model.mk_slide(cell))],
    });
  check(
    bool,
    "save the multi alone",
    true,
    Option.is_some(snd(List.hd_exn(stored))),
  );
  let edit = ((ct, { editor: cell, _ }: CM.Model.slide)) => {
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
    (
      ct,
      CM.Model.mk_slide(
        Web.CellEditor.Model.mk(Editor.Model.mk(edited, ~root=Exp)),
      ),
    );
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
    List.map(m.configs, ~f=((_, { editor: cell, _ }: CM.Model.slide)) =>
      PersistentZipper.persist(zipper(cell)).zipper
    );
  check(
    bool,
    "saved models survive reload",
    true,
    Poly.equal(programs(edited), programs(load(saved))),
  );
};

/* ── The coding agent works on config slides ──────────────────────────

   Configuration mode used to fall through to the agent panel's "not
   available here" placeholder, together with Tutorial and Exercises. Config
   slides are plain cell editors, like Scratch code slides, so the agent runs
   there: each slide has its own agent, and its edits land in that slide. */
let update = (action: CM.Update.t, model: CM.Model.t) =>
  CM.Update.update(
    ~schedule_action=_ => (),
    ~apply_settings=_ => (),
    ~settings={
      ...Web.Settings.Model.init,
      core: {
        ...Web.Settings.Model.init.core,
        dynamics: false,
      },
    },
    action,
    model,
  ).
    model;

/* An agent action from the current slide's panel, as AgentView routes it */
let agent_update = (action: Web.Agent.Update.Action.t, model: CM.Model.t) =>
  switch (Web.AgentView.availability(Config(model))) {
  | Available(target) =>
    switch (target.action(action)) {
    | Configuration(a) => update(a, model)
    /* Only Configuration can deliver the panel action to this settings slide. */
    | _ => fail("wrong mode")
    }
  | Excluded(_) => fail("missing panel")
  };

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
    | Available({ editor, agent, _ }) =>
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

let background_edit = () => {
  let model = config_model();
  let asker = CM.Model.get_current_config_type(model);
  let switched = update(SwitchConfig(1), model);
  let segment =
    Parser.to_zipper(~root=Exp, "1 + 2") |> Option.value_exn |> Zipper.zip;
  let edited =
    update(AgentAction(asker, LoadSegmentIntoEditor(segment)), switched);
  let slide = CM.Model.get_slide(asker, edited);
  check(
    string,
    "edited program",
    "1 + 2",
    Web.CellEditor.Model.to_string(slide.editor),
  );
  check(
    bool,
    "background program checked",
    false,
    Id.Map.is_empty(slide.editor.editor.statics.info_map),
  );
};

let editor_update = (a, m) => {
  let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
  Web.Editors.Update.update(
    ~globals,
    ~apply_settings=_ => (),
    ~schedule_action=_ => (),
    a,
    m,
  ).
    model;
};

let background_worker = (~navigate=false, ~undo=false, model, ct, segment) => {
  let m = ref(model);
  let current = CM.Model.get_current_slide(m^) |> snd;
  let rec send = a => {
    m :=
      CM.Update.update(
        ~schedule_action=send,
        ~apply_settings=
          _ =>
            if (undo) {
              fail("applied undone settings");
            },
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        a,
        m^,
      ).
        model;
  };
  send(AgentAction(ct, LoadSegmentIntoEditor(segment)));
  if (undo) {
    m := model;
  };
  if (navigate) {
    ignore(editor_update(ShowConfig(ct), Config(m^)));
  };
  Test_ScratchAgent.finish_worker();
  check(
    bool,
    "visible slide unchanged",
    true,
    phys_equal(current, CM.Model.get_current_slide(m^) |> snd),
  );
  m^;
};

/* Restoring a snapshot does not deliver a fresh result for its hidden theme. */
let restore_hidden_colors = () => {
  Test_HazelDB.fake_storage();
  let paint = dark => {
    let result = Test_ColorConfiguration.uniform_value(~dark, Transparent);
    let model = config_model();
    let model = {
      ...model,
      configs:
        List.map(model.configs, ~f=((ct, slide: CM.Model.slide)) =>
          (
            ct,
            {
              ...slide,
              editor: {
                ...slide.editor,
                result: {
                  ...slide.editor.result,
                  asked: Some(1),
                },
              },
            },
          )
        ),
    };
    update(
      CellAction(
        ResultAction(
          Answer(
            1,
            UpdateResult(
              ResultOk({
                result,
                state: Language.EvaluatorState.empty,
              }),
            ),
          ),
        ),
      ),
      model,
    );
  };
  let cache = () =>
    Util.JsUtil.get_local_storage("HAZEL_THEME") |> Option.value_exn;
  let restored = update(SwitchConfig(1), paint(false));
  let original = cache();
  ignore(paint(true));
  check(
    bool,
    "different theme painted",
    false,
    String.equal(original, cache()),
  );
  ignore(
    CM.Update.calculate(
      ~settings={
        ...Language.CoreSettings.on,
        dynamics: false,
      },
      ~autoprobe_mode=Off,
      ~schedule_action=_ => (),
      ~is_edited=false,
      restored,
    ),
  );
  check(string, "restored theme applied from Shortcuts", original, cache());
};

let hidden_colors = () => {
  Test_HazelDB.fake_storage();
  Util.JsUtil.set_local_storage("HAZEL_THEME", "");
  let model =
    background_worker(
      update(SwitchConfig(1), config_model()),
      ColorScheme,
      pieces_of(ColorScheme),
    );
  let cached =
    Util.JsUtil.get_local_storage("HAZEL_THEME")
    |> Option.bind(~f=CM.decode_theme);
  check(
    option(string),
    "hidden theme applied",
    Some(CM.theme_key(CM.Model.persist(model))),
    Option.map(cached, ~f=fst),
  );
};

let background_result = (~undo, ()) => {
  let segment =
    Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Zipper.zip;
  let model =
    background_worker(
      ~navigate=!undo,
      ~undo,
      config_model(),
      Shortcuts,
      segment,
    );
  let ed = CM.Model.get_slide(Shortcuts, model).editor;
  check(
    bool,
    "only the live result reached Shortcuts",
    !undo,
    Web.AgentSend.eval_settled(ed.result),
  );
};

let undo_title = () => {
  let m = config_model();
  let added = agent_update(ChatSystemAction(NewChat("s", "d")), m);
  let id =
    (CM.Model.get_current_slide(added) |> snd).agent.chat_system.current;
  let after = agent_update(HandleChatNamingResponse("obsolete", id), m);
  check(
    bool,
    "old chat ignored",
    true,
    phys_equal(
      (CM.Model.get_current_slide(after) |> snd).agent,
      (CM.Model.get_current_slide(m) |> snd).agent,
    ),
  );
};

let agent_is_per_slide = () => {
  let model = update(SwitchConfig(1), config_model());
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

/* A delayed title reaches the original chat, even after another chat opens. */
let title_follows_chat = (ct, id, title, after) => {
  let slide = CM.Model.get_slide(ct, after);
  let chat = Web.ChatSystem.Utils.find_chat(id, slide.agent.chat_system);
  String.equal(chat.title, title)
  || QCheck.Test.fail_report("title_follows_chat");
};

/* A title changes neither the visible slide nor any other chat or editor. */
let only_title = (ct, id, before: CM.Model.t, after: CM.Model.t) => {
  let old = CM.Model.get_slide(ct, before).agent.chat_system;
  let now = CM.Model.get_slide(ct, after).agent.chat_system;
  let previous = Web.ChatSystem.Utils.find_chat(id, old);
  let changed = Web.ChatSystem.Utils.find_chat(id, now);
  before.current == after.current
  && Id.equal(old.current, now.current)
  && Poly.equal(old.ui, now.ui)
  && Id.Map.equal(
       Poly.equal,
       old.chat_map,
       Id.Map.set(
         now.chat_map,
         ~key=id,
         ~data={
           ...changed,
           title: previous.title,
         },
       ),
     )
  && List.for_all(
       before.configs,
       ~f=((kind, slide)) => {
         let next = CM.Model.get_slide(kind, after);
         phys_equal(slide.editor, next.editor)
         && (Poly.equal(ct, kind) || phys_equal(slide.agent, next.agent));
       },
     )
  || QCheck.Test.fail_report("only_title");
};

let reply_law = {
  let index = QCheck.int_bound(List.length(CM.Model.all_of_config_type) - 1);
  let cases =
    QCheck.(list_size(Gen.int_range(1, 6), triple(index, index, bool)));
  let deliver = (model, (ask, visit, new_chat)) => {
    let m = update(SwitchConfig(ask), model);
    let (ct, slide) = CM.Model.get_current_slide(m);
    let id = slide.agent.chat_system.current;
    let title = chat_title(slide.agent) ++ "!";
    let reply =
      switch (Web.AgentView.availability(Config(m))) {
      | Available(target) =>
        target.action(HandleChatNamingResponse(title, id))
      | Excluded(_) => fail("missing assistant")
      };
    let m =
      new_chat ? agent_update(ChatSystemAction(NewChat("s", "d")), m) : m;
    let before = update(SwitchConfig(visit), m);
    switch (editor_update(reply, Config(before))) {
    | Config(after) =>
      ignore(
        title_follows_chat(ct, id, title, after)
        && only_title(ct, id, before, after),
      );
      after;
    /* A title update must leave Configuration active, whatever other modes exist. */
    | _ => fail("reply changed mode")
    };
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    "titles follow chats across Configuration slides",
    cases,
    steps => {
      ignore(List.fold(steps, ~init=config_model(), ~f=deliver));
      true;
    },
  );
};

let reply_after_mode_change = () => {
  let scratch = Web.Editors.Model.Scratch(Test_ScratchAgent.scratch_model());
  let config = Web.Editors.Model.Config(config_model());
  let deliver = (from, destination) =>
    switch (Web.AgentView.availability(from)) {
    | Available(target) =>
      let chat = target.agent.chat_system.current;
      let action = target.action(HandleChatNamingResponse("late", chat));
      check(
        bool,
        "departed mode leaves destination alone",
        true,
        phys_equal(destination, editor_update(action, destination)),
      );
    | Excluded(_) => fail("missing assistant")
    };
  deliver(scratch, config);
  deliver(config, scratch);
};

let show_config = (ct, from) => {
  let shown = editor_update(ShowConfig(ct), from);
  switch (shown) {
  | Config(m) => m
  /* ShowConfig must leave the requested settings slide visible in every mode. */
  | _ => fail("expected Configuration")
  };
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
  CM.AgentStore.save(~autosave=false, named);
  CM.StoreConfig.save(CM.Model.persist(named));
  let inactive =
    show_config(Shortcuts, Scratch(Test_ScratchAgent.scratch_model()));
  check(int, "opened Shortcuts directly", 1, inactive.current);
  check(
    bool,
    "unopened chat not loaded",
    false,
    String.equal(
      title,
      chat_title(CM.Model.get_slide(asker, inactive).agent),
    ),
  );
  CM.AgentStore.save(~autosave=false, inactive);
  let reloaded = update(SwitchConfig(0), inactive);
  let via_menu = show_config(asker, Config(inactive));
  check(
    string,
    "opening via ShowConfig also loads the chat",
    title,
    chat_title(CM.Model.get_slide(asker, via_menu).agent),
  );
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

/* Configuration slide names survive replay, but the recreated chats have
   fresh IDs. No command for an absent chat may change the live panel. */
let missing_chat = () => {
  let original = config_model();
  let (_, slide) = CM.Model.get_current_slide(original);
  let id = slide.agent.chat_system.current;
  let fresh = config_model();
  let agent = m => (CM.Model.get_current_slide(m) |> snd).agent;
  List.iter(
    [
      Web.Agent.Update.Action.ChatSystemAction(SwitchChat(id)),
      ChatSystemAction(ChatAction(SwitchView(Workbench), id)),
      RequestForcedCompaction(id),
      RunSlashCommandCost(id),
    ],
    ~f=action =>
    check(
      bool,
      "unknown chat ignored",
      true,
      phys_equal(agent(fresh), agent(agent_update(action, fresh))),
    )
  );
};

let settings_context = () => {
  open Web;
  /* An Int checks on its own, but the Shortcuts slide requires a tuple. */
  let segment =
    Parser.to_zipper(~root=Exp, "1 + 2") |> Option.value_exn |> Zipper.zip;
  let m =
    update(
      AgentAction(Shortcuts, LoadSegmentIntoEditor(segment)),
      config_model(),
    );
  let { editor, agent }: CM.Model.slide = CM.Model.get_slide(Shortcuts, m);
  let id = agent.chat_system.current;
  let session_mode = Settings.Model.init.agent_globals.session_mode;
  let sent =
    Agent.Utils.update_context(
      ~session_mode,
      ~test_results=?EvalResult.Model.test_results(editor.result),
      agent,
      editor.editor,
      id,
    );
  let chat = ChatSystem.Utils.find_chat(id, sent.chat_system);
  let context = Option.value_exn(chat.context).content;
  let errors = ErrorPrint.all(editor.editor.statics.info_map);
  check(
    bool,
    "send includes the settings error",
    true,
    String.is_substring(context, ~substring=List.hd_exn(errors)),
  );
  check(
    string,
    "copy and compaction match the send",
    context,
    Agent.Utils.llm_context_snapshot_text(
      ~session_mode,
      ~cell_result=editor.result,
      editor.editor,
      chat,
    ),
  );
};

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

let reset_keeps_background_config_eval = () => {
  let segment =
    Parser.to_zipper(~root=Exp, "test true end")
    |> Option.value_exn
    |> Zipper.zip;
  let m = ref(config_model());
  let rec send = a =>
    m :=
      CM.Update.update(
        ~schedule_action=send,
        ~apply_settings=_ => (),
        ~settings={
          ...Web.Settings.Model.init,
          core: Language.CoreSettings.on,
        },
        a,
        m^,
      ).
        model;
  Web.WorkerClient.cancel();
  send(AgentAction(Shortcuts, LoadSegmentIntoEditor(segment)));
  send(ResetCurrent);
  Test_ScratchAgent.finish_worker();
  let results =
    Web.EvalResult.Model.test_results(
      CM.Model.get_slide(Shortcuts, m^).editor.result,
    );
  check(
    option(int),
    "background config slide still received its test result after resetting current slide",
    Some(1),
    Option.map(results, ~f=r => r.passing),
  );
};

/* Configuration slides check against an expected type. Copy/compaction
   snapshots must report the same diagnostics as normal send context. */
let config_context_snapshot_includes_type_errors = () => {
  let z = Parser.to_zipper(~root=Exp, "1 + 2") |> Option.value_exn;
  let cell =
    Web.CellEditor.Update.calculate(
      ~settings={
        ...Language.CoreSettings.on,
        dynamics: false,
      },
      ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
      ~is_edited=true,
      ~statics_mode=Web.StaticsMode.Force,
      ~queue_worker=None,
      ~stitch=Fn.id,
      ~ana=?CM.Model.expected_type(Shortcuts),
      Web.CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp)),
    );
  let agent = Web.Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let updated_agent =
    Web.Agent.Utils.update_context(
      ~session_mode=Web.AgentGlobals.Model.Edit,
      ~test_results=?Web.EvalResult.Model.test_results(cell.result),
      agent,
      cell.editor,
      chat_id,
    );
  let chat =
    Web.ChatSystem.Utils.find_chat(chat_id, updated_agent.chat_system);
  let sent_context =
    Web.Chat.Utils.get(chat)
    |> List.find_map(~f=(m: Web.Message.Model.t) =>
         switch (m.role) {
         | System(Context) => Some(m.content)
         | User
         | Agent(_)
         | ToolResult(_)
         | System(
             ApiFailure | DeveloperNotes | Prompt | RetryNote |
             ResponseCancelled |
             SlashCommandOutput(_) |
             CompactionSummary(_),
           ) =>
           None
         }
       )
    |> Option.value_exn;
  let copied_context =
    Web.Agent.Utils.llm_context_snapshot_text(
      ~session_mode=Web.AgentGlobals.Model.Edit,
      ~cell_result=cell.result,
      cell.editor,
      chat,
    );
  check(
    bool,
    "sent context reports type inconsistency",
    true,
    String.is_substring(sent_context, ~substring="Int"),
  );
  check(
    string,
    "copied snapshot matches sent context",
    sent_context,
    copied_context,
  );
};

/* Structural edits on a configuration slide must check both sides against
   the slide's expected type, rejecting edits that introduce settings errors. */
let config_structural_edit_rejects_type_error = () => {
  let z =
    Parser.to_zipper(~root=Exp, "let shortcuts = 1 in ?") |> Option.value_exn;
  let cell =
    Web.CellEditor.Update.calculate(
      ~settings={
        ...Language.CoreSettings.on,
        dynamics: false,
      },
      ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
      ~is_edited=true,
      ~statics_mode=Web.StaticsMode.Force,
      ~queue_worker=None,
      ~stitch=Fn.id,
      ~ana=?CM.Model.expected_type(Shortcuts),
      Web.CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp)),
    );
  check(
    list(string),
    "initial shortcuts slide has no static errors",
    [],
    ErrorPrint.all(cell.editor.statics.info_map),
  );
  let agent = Web.Agent.Utils.init();
  let chat_id = agent.chat_system.current;
  let res =
    Web.AgentToolCallHandler.update(
      ~settings=Web.Settings.Model.init,
      EditorAction(Update(Body, "shortcuts", "1 + 2")),
      agent,
      cell.editor,
      chat_id,
    );
  check(
    bool,
    "update_body introducing a settings type error is rejected",
    true,
    Result.is_error(res),
  );
  /* An overlay tool earlier in the same multi-tool turn must keep [ana]. */
  let (agent', probed) =
    switch (
      Web.AgentToolCallHandler.update(
        ~settings=Web.Settings.Model.init,
        ProbeAction(PlaceProbe(["shortcuts"])),
        agent,
        cell.editor,
        chat_id,
      )
    ) {
    | Ok(pair) => pair
    | Error(_) => fail("expected probe placement to succeed")
    };
  let after_probe =
    Web.AgentToolCallHandler.update(
      ~settings=Web.Settings.Model.init,
      EditorAction(Update(Body, "shortcuts", "1 + 2")),
      agent',
      probed,
      chat_id,
    );
  check(
    bool,
    "update_body after place_probe in the same turn still rejects settings type error",
    true,
    Result.is_error(after_probe),
  );
};

let tests = [
  (
    "ConfigurationMode.agent",
    [
      test_case(
        "resetting current config keeps background evaluation",
        `Quick,
        reset_keeps_background_config_eval,
      ),
      test_case("settings context", `Quick, settings_context),
      test_case(
        "copied context snapshot includes settings type errors",
        `Quick,
        config_context_snapshot_includes_type_errors,
      ),
      test_case(
        "structural edit rejects settings type error",
        `Quick,
        config_structural_edit_rejects_type_error,
      ),
      test_case("replay with a missing chat", `Quick, missing_chat),
      test_case("reply after mode change", `Quick, reply_after_mode_change),
      test_case("restore hidden Colors", `Quick, restore_hidden_colors),
      test_case("hidden Colors repaints", `Slow, hidden_colors),
      test_case("title after undo", `Quick, undo_title),
      test_case(
        "worker result follows its slide",
        `Quick,
        background_result(~undo=false),
      ),
      test_case(
        "undo before shortcuts arrive",
        `Quick,
        background_result(~undo=true),
      ),
      test_case("background edit is checked", `Quick, background_edit),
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
        "agent persists apart from the config blob",
        `Quick,
        TestStore.with_clean_store(agent_persists_apart_from_config),
      ),
      test_case(
        "each config slide has its own agent",
        `Quick,
        agent_is_per_slide,
      ),
    ]
    @ reply_law,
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
