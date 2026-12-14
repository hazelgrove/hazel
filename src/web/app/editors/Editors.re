open Util;

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type mode =
    | Scratch
    | Documentation
    | World
    | Exercises
    | Config
    | Tutorial;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Scratch(ScratchMode.Model.t)
    | Documentation(ScratchMode.Model.t)
    /* the world tree: the library, Documentation and Scratch as one
       program (WorldDeck) */
    | World(ScratchMode.Model.t)
    | Exercises(ExercisesMode.Model.t)
    | Config(ConfigurationMode.Model.t)
    | Tutorial(TutorialsMode.Model.t);

  let mode_of: t => mode =
    fun
    | Scratch(_) => Scratch
    | Documentation(_) => Documentation
    | World(_) => World
    | Config(_) => Config
    | Tutorial(_) => Tutorial
    | Exercises(_) => Exercises;

  /* the library a mode's programs see: an edit (LibraryDoc) applies in the
     decks; Exercises and Tutorial are baked editors over the shipped one */
  let library_scope: mode => Language.Builtins.scope =
    fun
    | Scratch
    | Documentation
    | World => Edited
    | Exercises
    | Config
    | Tutorial => Shipped;

  /* set before a mode's model loads: loading checks its programs */
  let enter = (m: mode): unit => Language.Builtins.scope := library_scope(m);

  let mode_string: t => string =
    fun
    | Scratch(_) => "Scratch"
    | Documentation(_) => "Documentation"
    | World(_) => "World"
    | Config(_) => "Configuration"
    | Tutorial(_) => "Tutorial"
    | Exercises(_) => "Exercises";

  /* Viewport culling measures ONE code container (the first cell not opted
     out via CellEditor ~cull=false) and keeps one row range, so it is only
     supported when the mode renders a single probe-bearing editor: Code
     scratchpads and Tutorial (whose instructor-only hidden-tests cell opts
     out). Drv scratchpads and Exercises render several cells and stay
     unculled. */
  let supports_viewport_culling: t => bool =
    fun
    | Scratch(m)
    | Documentation(m)
    | World(m) =>
      switch (List.nth(m.scratchpads, m.current)) {
      | Some(sp) =>
        switch (sp.kind) {
        | Code(_) => true
        | Drv(_) => false
        }
      | None => false
      }
    | Tutorial(_) => true
    | Config(_)
    | Exercises(_) => false;

  /* Identity of the editor Page.Update.get_editor returns: stable across
     frames of the same editor, distinct across slides/exercises/modes. For
     after-display caches (RefractorShift) and culling-range resets. */
  let editor_key = (model: t): string => {
    /* a divided program's editor is its active cell; its culling scope,
       the first cell's body, moves when a cell opens above it */
    let cell = (m: ScratchMode.Model.t) =>
      switch (ScratchMode.Model.current_program(m)) {
      | Some(Divided(d)) =>
        (
          switch (Divided.active(d)) {
          | Some((id, side)) =>
            ":"
            ++ Haz3lcore.Id.to_string(id)
            ++ (Poly.equal(side, Divided.Header) ? ":h" : ":b")
          | None => ":cells"
          }
        )
        ++ (
          switch (Divided.cells(d)) {
          | [first, ..._] => "@" ++ Haz3lcore.Id.to_string(first.e_id)
          | [] => ""
          }
        )
      | _ => ""
      };
    switch (model) {
    | Scratch(m) => "scratch:" ++ string_of_int(m.current) ++ cell(m)
    | Documentation(m) =>
      "documentation:" ++ string_of_int(m.current) ++ cell(m)
    | World(m) => "world:" ++ string_of_int(m.current) ++ cell(m)
    | Tutorial(m) => "tutorial:" ++ string_of_int(m.current)
    | Config(m) => "config:" ++ string_of_int(m.current)
    | Exercises(m) => "exercises:" ++ string_of_int(m.current)
    };
  };

  /* Auxiliary classes on the main div, so CSS can target derivation-kind
     scratchpads inside the unified Scratch/Documentation modes. */
  let extra_main_classes = (model: t): list(string) => {
    let scratchpad_kind_class = (m: ScratchMode.Model.t) => {
      let current = List.nth_exn(m.scratchpads, m.current);
      switch (current.kind) {
      | Code(_) => []
      | Drv(_) => ["Derivations"]
      };
    };
    switch (model) {
    | Scratch(m)
    | Documentation(m)
    | World(m) => scratchpad_kind_class(m)
    | Tutorial(_)
    | Exercises(_)
    /* config slides are always Code, never derivations */
    | Config(_) => []
    };
  };
};

/* Legacy-friendly wrapper for the Store.Mode key. Old persisted values
   may read as "Derivations"; we accept that during deserialization and
   coerce to Scratch. */
module StoreMode = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Model.mode;
  let key_string = Store.key_to_string(Store.Mode);
  let default = (): Model.mode => Tutorial;

  let serialize = (data: t) => data |> sexp_of_t |> Sexplib.Sexp.to_string;

  let deserialize = (data: string, default: t) =>
    switch (Sexplib.Sexp.of_string(data)) {
    | sexp =>
      switch (t_of_sexp(sexp)) {
      | m => m
      | exception _ =>
        /* Legacy: was "Derivations" or otherwise unparseable; fall back. */
        switch (sexp) {
        | Sexplib.Sexp.Atom("Derivations") => Model.Scratch
        | _ =>
          print_endline("Could not deserialize " ++ key_string ++ ".");
          default;
        }
      }
    | exception _ =>
      print_endline("Could not deserialize " ++ key_string ++ ".");
      default;
    };

  let save = (data: t): unit =>
    HazelDB.kv_save(key_string, serialize(data));

  let load = (): t =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => deserialize(data, default())
    | None =>
      switch (Store.legacy_get(key_string)) {
      | None => default()
      | Some(data) => deserialize(data, default())
      }
    };
};

module Store = {
  let scratch_defaults = () => {
    let (current, slides) = Lazy.force(Init.startup).scratch;
    (current, List.map(~f=fst, slides));
  };

  let doc_defaults = () => {
    let (current, slides) = Lazy.force(Init.startup).documentation;
    (
      current,
      List.map(~f=fst, slides) @ Init.documentation_drv_slide_names(),
    );
  };

  let load_scratch = (~settings) => {
    let (default_current, default_names) = scratch_defaults();
    ScratchMode.Persist.load_all(
      "scratch",
      ~settings,
      ~default_names,
      ~default_current,
    )
    |> SlideDeck.integrate_share(~settings);
  };

  let load_documentation = (~settings) => {
    let (default_current, default_names) = doc_defaults();
    ScratchMode.Persist.load_all(
      "doc",
      ~settings,
      ~default_names,
      ~default_current,
      ~shipped=default_names,
    );
  };

  let load_config = (~settings) =>
    ConfigurationMode.StoreConfig.load()
    |> ConfigurationMode.Model.unpersist(~settings);

  let load = (~settings, ~instructor_mode) => {
    WorldDeck.adopt_world_copies();
    let has_share_params =
      Option.is_some(JsUtil.QueryParams.get_param("name"))
      && Option.is_some(JsUtil.QueryParams.get_param("share"));

    if (has_share_params) {
      Model.enter(Scratch);
      Model.Scratch(load_scratch(~settings));
    } else {
      let mode = StoreMode.load();
      Model.enter(mode);
      switch (mode) {
      | Scratch => Model.Scratch(load_scratch(~settings))
      | Documentation => Model.Documentation(load_documentation(~settings))
      | World =>
        Model.World(WorldSummaries.on_load(WorldDeck.load(~settings)))
      | Tutorial =>
        Model.Tutorial(
          TutorialsMode.Store.load(~settings, ~instructor_mode)
          |> TutorialsMode.Model.unpersist(~settings, ~instructor_mode),
        )
      | Exercises =>
        Model.Exercises(
          ExercisesMode.Store.load(~settings, ~instructor_mode)
          |> ExercisesMode.Model.unpersist(~settings, ~instructor_mode),
        )
      | Config => Model.Config(load_config(~settings))
      };
    };
  };

  let save = (~instructor_mode, model: Model.t) => {
    switch (model) {
    | Model.Scratch(m) =>
      StoreMode.save(Scratch);
      ScratchMode.Persist.save_current("scratch", m);
    | Model.Documentation(m) =>
      StoreMode.save(Documentation);
      ScratchMode.Persist.save_current("doc", m);
    | Model.World(m) =>
      StoreMode.save(World);
      WorldDeck.save(m);
    | Model.Tutorial(m) =>
      StoreMode.save(Tutorial);
      TutorialsMode.Store.save(~instructor_mode, m);
    | Model.Exercises(m) =>
      StoreMode.save(Exercises);
      ExercisesMode.Store.save(~instructor_mode, m);
    | Model.Config(m) =>
      StoreMode.save(Config);
      ConfigurationMode.StoreConfig.save(ConfigurationMode.Model.persist(m));
    };
  };

  let reset = (~settings, ~instructor_mode) => {
    StoreMode.save(Tutorial);
    HazelDB.kv_clear();
    let _ = TutorialsMode.Store.reset(~settings, ~instructor_mode);
    let _ = ExercisesMode.Store.reset(~settings, ~instructor_mode);
    load(~settings, ~instructor_mode);
  };
};

module Update = {
  open Updated;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | SwitchMode(Model.mode)
    /* Switch to Config mode showing a particular config slide. */
    | ShowConfig(ConfigurationMode.Model.config_type)
    // Scratch & Documentation
    | Scratch(ScratchMode.Update.t)
    | Configuration(ConfigurationMode.Update.t)
    | Tutorial(TutorialsMode.Update.t)
    // Exercises
    | Exercises(ExercisesMode.Update.t);

  let update =
      (
        ~globals: Globals.t,
        ~schedule_action: t => unit,
        ~schedule_global: Globals.Update.t => unit,
        action: t,
        model: Model.t,
      ) => {
    Model.enter(
      switch (action) {
      | SwitchMode(m) => m
      | ShowConfig(_) => Config
      | Scratch(_)
      | Configuration(_)
      | Tutorial(_)
      | Exercises(_) => Model.mode_of(model)
      },
    );
    switch (action, model) {
    | (Scratch(action), Scratch(m)) =>
      let* scratch =
        ScratchMode.Update.update(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~deck=ScratchModel.Scratch,
          ~settings=globals.settings,
          action,
          m,
        );
      Model.Scratch(scratch);
    | (Configuration(action), Config(m)) =>
      let* config =
        ConfigurationMode.Update.update(
          ~schedule_action=a => schedule_action(Configuration(a)),
          ~schedule_global,
          ~settings=globals.settings,
          action,
          m,
        );
      Model.Config(config);
    | (Scratch(action), Documentation(m)) =>
      let* scratch =
        ScratchMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~deck=ScratchModel.Documentation,
          action,
          m,
        );
      Model.Documentation(scratch);
    | (Scratch(action), World(m)) =>
      let* scratch =
        ScratchMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~deck=ScratchModel.World,
          action,
          m,
        );
      Model.World(scratch);
    | (Tutorial(action), Tutorial(m)) =>
      let* exercises =
        TutorialsMode.Update.update(
          ~globals,
          ~schedule_action=a => schedule_action(Tutorial(a)),
          action,
          m,
        );
      Model.Tutorial(exercises);
    | (Exercises(action), Exercises(m)) =>
      let* m' =
        ExercisesMode.Update.update(
          ~globals,
          ~schedule_action=a => schedule_action(Exercises(a)),
          action,
          m,
        );
      Model.Exercises(m');
    | (Tutorial(_), Exercises(_))
    | (Tutorial(_), Scratch(_))
    | (Tutorial(_), Documentation(_))
    | (Tutorial(_), World(_))
    | (Tutorial(_), Config(_))
    | (Scratch(_), Exercises(_))
    | (Scratch(_), Tutorial(_))
    | (Scratch(_), Config(_))
    | (Exercises(_), Scratch(_))
    | (Exercises(_), Config(_))
    | (Exercises(_), Tutorial(_))
    | (Exercises(_), Documentation(_))
    | (Exercises(_), World(_))
    | (Configuration(_), _) => model |> raise_invalid_action
    | (SwitchMode(Scratch), Scratch(_))
    | (SwitchMode(Documentation), Documentation(_))
    | (SwitchMode(World), World(_))
    | (SwitchMode(Config), Config(_))
    | (SwitchMode(Exercises), Exercises(_)) => model |> return_quiet
    | (SwitchMode(Scratch), _) =>
      Model.Scratch(Store.load_scratch(~settings=globals.settings.core))
      |> return
    | (SwitchMode(Documentation), _) =>
      Model.Documentation(
        Store.load_documentation(~settings=globals.settings.core),
      )
      |> return
    | (SwitchMode(World), _) =>
      Model.World(
        WorldSummaries.on_load(
          WorldDeck.load(~settings=globals.settings.core),
        ),
      )
      |> return
    | (SwitchMode(Config), _) =>
      Model.Config(Store.load_config(~settings=globals.settings.core))
      |> return
    | (ShowConfig(config_type), _) =>
      let config =
        switch (model) {
        | Config(m) => m
        | _ => Store.load_config(~settings=globals.settings.core)
        };
      Model.Config(
        ConfigurationMode.Model.switch_config(config_type, config),
      )
      |> return;
    | (SwitchMode(Tutorial), Tutorial(_)) => model |> raise_invalid_action
    | (SwitchMode(Tutorial), _) =>
      Model.Tutorial(
        TutorialsMode.Store.load(
          ~settings=globals.settings.core,
          ~instructor_mode=globals.settings.instructor_mode,
        )
        |> TutorialsMode.Model.unpersist(
             ~settings=globals.settings.core,
             ~instructor_mode=globals.settings.instructor_mode,
           ),
      )
      |> return
    | (SwitchMode(Exercises), _) =>
      Model.Exercises(
        ExercisesMode.Store.load(
          ~settings=globals.settings.core,
          ~instructor_mode=globals.settings.instructor_mode,
        )
        |> ExercisesMode.Model.unpersist(
             ~settings=globals.settings,
             ~instructor_mode=globals.settings.instructor_mode,
           ),
      )
      |> return
    };
  };

  /* the decks read the app's settings, the other modes their core and
     auto-probe mode */
  let calculate = (~settings: Settings.t, ~is_edited, ~schedule_action, model) => {
    let autoprobe_mode = settings.autoprobe_mode;
    switch (model) {
    | Model.Scratch(m) =>
      Model.Scratch(
        ScratchMode.Update.calculate(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~settings,
          ~is_edited,
          ~deck=ScratchModel.Scratch,
          m,
        ),
      )
    | Model.Documentation(m) =>
      Model.Documentation(
        ScratchMode.Update.calculate(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~settings,
          ~is_edited,
          ~deck=ScratchModel.Documentation,
          m,
        ),
      )
    | Model.World(m) =>
      Model.World(
        ScratchMode.Update.calculate(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~settings,
          ~is_edited,
          ~deck=ScratchModel.World,
          m,
        ),
      )
    | Model.Config(m) =>
      Model.Config(
        ConfigurationMode.Update.calculate(
          ~schedule_action=a => schedule_action(Configuration(a)),
          ~settings=settings.core,
          ~autoprobe_mode,
          ~is_edited,
          m,
        ),
      )
    | Model.Tutorial(m) =>
      Model.Tutorial(
        TutorialsMode.Update.calculate(
          ~schedule_action=a => schedule_action(Tutorial(a)),
          ~settings=settings.core,
          ~autoprobe_mode,
          ~is_edited,
          m,
        ),
      )
    | Model.Exercises(m) =>
      Model.Exercises(
        ExercisesMode.Update.calculate(
          ~schedule_action=a => schedule_action(Exercises(a)),
          ~settings=settings.core,
          ~autoprobe_mode,
          ~is_edited,
          m,
        ),
      )
    };
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Scratch(ScratchMode.Selection.t)
    | Exercises(ExercisesMode.Selection.t)
    | Tutorial(TutorialMode.Selection.t)
    | Configuration(ConfigurationMode.Selection.t)
    | Assistant;
  /* Assistant = user has focus in the sidebar (e.g. agent panel text box) */

  let get_cursor_info =
      (
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection: t,
        editors: Model.t,
      )
      : cursor(Update.t) => {
    switch (selection, editors) {
    | (Scratch(selection), Scratch(m)) =>
      let ci =
        ScratchMode.Selection.get_cursor_info(
          ~inject=a => inject(Scratch(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Scratch(a);
    | (Scratch(selection), Documentation(m))
    | (Scratch(selection), World(m)) =>
      let ci =
        ScratchMode.Selection.get_cursor_info(
          ~inject=a => inject(Scratch(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Scratch(a);
    | (Configuration(selection), Config(m)) =>
      let ci =
        ConfigurationMode.Selection.get_cursor_info(
          ~inject=a => inject(Configuration(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Configuration(a);
    | (Assistant, _) => empty
    | (Tutorial(selection), Tutorial(m)) =>
      let ci =
        TutorialsMode.Selection.get_cursor_info(
          ~inject=a => inject(Tutorial(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Tutorial(a);
    | (Exercises(selection), Exercises(m)) =>
      let ci =
        ExercisesMode.Selection.get_cursor_info(
          ~inject=a => inject(Exercises(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Exercises(a);
    | (Scratch(_), Tutorial(_))
    | (Scratch(_), Exercises(_))
    | (Exercises(_), Scratch(_))
    | (Exercises(_), Documentation(_))
    | (Exercises(_), World(_))
    | (Exercises(_), Tutorial(_))
    | (Tutorial(_), Scratch(_))
    | (Tutorial(_), Exercises(_))
    | (Tutorial(_), Documentation(_))
    | (Tutorial(_), World(_))
    | (Configuration(_), _)
    | (_, Config(_)) => empty
    };
  };

  let jump_to_tile =
      (~settings, tile, model: Model.t): option((Update.t, t)) =>
    switch (model) {
    | Scratch(m) =>
      ScratchMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Scratch(x), Scratch(y)))
    | Config(m) =>
      ConfigurationMode.Selection.jump_to_tile(tile, m)
      |> Option.map(~f=((x, y)) =>
           (Update.Configuration(x), Configuration(y))
         )
    | Documentation(m)
    | World(m) =>
      ScratchMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Scratch(x), Scratch(y)))
    | Tutorial(m) =>
      TutorialsMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Tutorial(x), Tutorial(y)))
    | Exercises(m) =>
      ExercisesMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Exercises(x), Exercises(y)))
    };

  /* a stack's (ensure-entry action, new selection, follow-ups) */
  let scratch_across = ((a, s, ks)) => (
    Update.Scratch(a),
    Scratch(s),
    List.map(~f=k => Update.Scratch(k), ks),
  );

  /* cross-cell jump-to-definition and step into in stacks */
  let stack_jump_override =
      (action: Update.t, model: Model.t)
      : option((Update.t, t, list(Update.t))) =>
    switch (action, model) {
    | (Scratch(sa), Scratch(m))
    | (Scratch(sa), Documentation(m)) =>
      ScratchMode.Selection.stack_jump_override(sa, m)
      |> Option.map(~f=scratch_across)
    | _ => None
    };

  /* a jump to a tile in no open cell */
  let closed_jump =
      (tile: Haz3lcore.Id.t, model: Model.t)
      : option((Update.t, t, list(Update.t))) =>
    switch (model) {
    | Scratch(m)
    | Documentation(m) =>
      ScratchMode.Selection.closed_jump(tile, m)
      |> Option.map(~f=scratch_across)
    | _ => None
    };

  /* the selection an outline add/ensure lands on */
  let stack_add_selection = (action: Update.t, model: Model.t): option(t) =>
    switch (action, model) {
    | (Scratch(sa), Scratch(m))
    | (Scratch(sa), Documentation(m)) =>
      ScratchMode.Selection.stack_add_selection(sa, m)
      |> Option.map(~f=s => Scratch(s))
    | _ => None
    };

  /* after an update, the selection follows the program between one
     editor and open cells */
  let follow = (~before: Model.t, selection: t, after: Model.t): t =>
    switch (selection, before, after) {
    | (Scratch(sel), Scratch(_), Scratch(a))
    | (Scratch(sel), Documentation(_), Documentation(a)) =>
      Scratch(ScratchMode.Selection.follow(sel, a))
    | _ => selection
    };

  let default_selection =
    fun
    | Model.Scratch(_) => Scratch(Cell(MainEditor))
    | Model.Documentation(_)
    | Model.World(_) => Scratch(Cell(MainEditor))
    | Model.Config(_) => Scratch(Cell(MainEditor))
    | Model.Tutorial(_) => Tutorial(Cell(Tutorial.YourImpl, MainEditor))
    | Model.Exercises(_) =>
      Exercises(Code(Cell(CodeExercise.Prelude, MainEditor)));

  /* Selection-aware variant of Model.get_derivation_info: reports the
     derivation context only when the user's current focus is inside a
     derivation tree cell. Callers driving cursor-dependent UI (highlight
     maps, sidebar) should prefer this over the Model version, which reads
     the stale `model.pos`. */
  let get_derivation_info = (~selection: t, editors: Model.t) =>
    switch (selection, editors) {
    | (Scratch(sel), Scratch(m))
    | (Scratch(sel), Documentation(m)) =>
      ScratchMode.Selection.get_derivation_info(~selection=sel, m)
    | (Exercises(sel), Exercises(m)) =>
      ExercisesMode.Selection.get_derivation_info(~selection=sel, m)
    | _ => None
    };
};

module View = {
  open Virtual_dom.Vdom;
  open Node;

  type signal =
    | MakeActive(Selection.t);

  let view =
      (
        ~globals,
        ~selection: option(Selection.t),
        ~signal,
        ~inject,
        ~inject_explainthis: ExplainThisUpdate.update => 'b,
        editors: Model.t,
      ) =>
    switch (editors) {
    // Add in the line numbering for Scratch editor
    | Scratch(m) =>
      ScratchMode.View.view(
        ~signal=
          fun
          | MakeActive(s) => signal(MakeActive(Scratch(s))),
        ~globals,
        ~selected=
          switch (selection) {
          | Some(Scratch(s)) => Some(s)
          | _ => None
          },
        ~inject=a => Update.Scratch(a) |> inject,
        ~inject_explainthis,
        m,
      )
    // Add in the line numbering for Documentation editor
    | Documentation(m)
    | World(m) =>
      ScratchMode.View.view(
        ~signal=
          fun
          | MakeActive(s) => signal(MakeActive(Scratch(s))),
        ~globals,
        ~selected=
          switch (selection) {
          | Some(Scratch(s)) => Some(s)
          | _ => None
          },
        ~inject=a => Update.Scratch(a) |> inject,
        ~inject_explainthis,
        m,
      )
    | Config(m) =>
      ConfigurationMode.View.view(
        ~signal=
          fun
          | MakeActive(s) => signal(MakeActive(Configuration(s))),
        ~globals,
        ~selected=
          switch (selection) {
          | Some(Configuration(s)) => Some(s)
          | _ => None
          },
        ~inject=a => Update.Configuration(a) |> inject,
        m,
      )
    | Tutorial(m) =>
      TutorialsMode.View.view(
        ~signal=
          fun
          | MakeActive(s) => signal(MakeActive(Tutorial(s))),
        ~globals,
        ~selection=
          switch (selection) {
          | Some(Tutorial(s)) => Some(s)
          | _ => None
          },
        ~inject=a => Update.Tutorial(a) |> inject,
        ~inject_explainthis: ExplainThisUpdate.update => 'b,
        m,
      )
    | Exercises(m) =>
      ExercisesMode.View.view(
        ~take_focus=
          fun
          | s => signal(MakeActive(Exercises(s))),
        ~globals,
        ~selection=
          switch (selection) {
          | Some(Exercises(s)) => Some(s)
          | _ => None
          },
        ~inject=a => Update.Exercises(a) |> inject,
        ~inject_explainthis: ExplainThisUpdate.update => 'b,
        m,
      )
    };

  let file_menu = (~globals, ~inject, editors: Model.t) =>
    switch (editors) {
    | Scratch(s) =>
      ScratchMode.View.file_menu(
        ~globals,
        ~inject=x => inject(Update.Scratch(x)),
        s,
      )
    | Config(s) =>
      ConfigurationMode.View.file_menu(
        ~globals,
        ~inject=x => inject(Update.Configuration(x)),
        s,
      )
    | Documentation(s)
    | World(s) =>
      ScratchMode.View.file_menu(
        ~globals,
        ~inject=x => inject(Update.Scratch(x)),
        s,
      )
    | Tutorial(e) =>
      TutorialsMode.View.file_menu(
        ~globals,
        ~inject=x => inject(Update.Tutorial(x)),
        e,
      )
    | Exercises(e) =>
      ExercisesMode.View.file_menu(
        ~globals,
        ~inject=x => inject(Update.Exercises(x)),
        e,
      )
    };

  let top_bar =
      (~globals: Globals.t, ~inject: Update.t => 'a, ~editors: Model.t) => {
    let mode_menu = {
      div(
        ~attrs=[Attr.class_("mode-name"), Attr.title("Toggle Mode")],
        [
          select(
            ~attrs=[
              Attr.on_change(_ =>
                fun
                | "Scratch" => inject(Update.SwitchMode(Scratch))
                | "Documentation" => inject(Update.SwitchMode(Documentation))
                | "World" => inject(Update.SwitchMode(World))
                | "Tutorial" =>
                  // Default the sidebar to the task reference panel so
                  // tutorial users see the reference material on entry.
                  Ui_effect.Many([
                    inject(Update.SwitchMode(Tutorial)),
                    globals.inject_global(
                      Set(Sidebar(SwitchPanel(TaskReference))),
                    ),
                  ])
                | "Exercises" => inject(Update.SwitchMode(Exercises))
                | "Configuration" => inject(Update.SwitchMode(Config))
                | _ => failwith("Invalid mode")
              ),
            ],
            List.map(
              ~f=
                s =>
                  EditorModeView.option_view(
                    String.equal(
                      switch (editors) {
                      | Scratch(_) => "Scratch"
                      | Documentation(_) => "Documentation"
                      | World(_) => "World"
                      | Tutorial(_) => "Tutorial"
                      | Exercises(_) => "Exercises"
                      | Config(_) => "Configuration"
                      },
                      s,
                    ),
                    s,
                  ),
              [
                "Scratch",
                "Documentation",
                "World",
                "Tutorial",
                "Configuration",
                "Exercises",
              ],
            ),
          ),
        ],
      );
    };
    let contents =
      switch (editors) {
      | Scratch(m) =>
        ScratchMode.View.top_bar(
          ~globals,
          ~deck=ScratchModel.Scratch,
          ~inject=a => Update.Scratch(a) |> inject,
          m,
        )
      | Documentation(m) =>
        ScratchMode.View.top_bar(
          ~globals,
          ~deck=ScratchModel.Documentation,
          ~inject=a => Update.Scratch(a) |> inject,
          m,
        )
      | World(m) =>
        ScratchMode.View.top_bar(
          ~globals,
          ~deck=ScratchModel.World,
          ~inject=a => Update.Scratch(a) |> inject,
          m,
        )
      | Config(m) =>
        ConfigurationMode.View.top_bar(
          ~inject=a => Update.Configuration(a) |> inject,
          m,
        )
      | Tutorial(m) =>
        TutorialsMode.View.top_bar(
          ~globals,
          ~inject=a => Update.Tutorial(a) |> inject,
          m,
        )
      | Exercises(m) =>
        ExercisesMode.View.top_bar(
          ~globals,
          ~inject=a => Update.Exercises(a) |> inject,
          m,
        )
      };
    div(
      ~attrs=[Attr.id("editor-mode")],
      [text("/"), mode_menu, text("/")] @ contents,
    );
  };
};
