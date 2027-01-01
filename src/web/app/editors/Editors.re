open Util;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type mode =
    EditorMode.t = | Scratch | Documentation | Exercises | Config | Tutorial;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Scratch(ScratchMode.Model.t)
    | Documentation(ScratchMode.Model.t)
    | Exercises(ExercisesMode.Model.t)
    | Config(ConfigurationMode.Model.t)
    | Tutorial(TutorialsMode.Model.t);

  let mode_of: t => mode =
    fun
    | Scratch(_) => Scratch
    | Documentation(_) => Documentation
    | Exercises(_) => Exercises
    | Config(_) => Config
    | Tutorial(_) => Tutorial;

  let mode_string: t => string =
    fun
    | Scratch(_) => "Scratch"
    | Documentation(_) => "Documentation"
    | Config(_) => "Configuration"
    | Tutorial(_) => "Tutorial"
    | Exercises(_) => "Exercises";

  /* Only a code slide owns an outline and a stack of open panes. */
  let code_slide = (model: t) =>
    switch (model) {
    | Scratch(m)
    | Documentation(m) =>
      Option.bind(List.nth(m.scratchpads, m.current), ~f=sp =>
        switch (sp.kind) {
        | Code(code) => Some(code)
        | Drv(_) => None
        }
      )
    | Tutorial(_)
    | Config(_)
    | Exercises(_) => None
    };
  /* RefractorShift and viewport culling measure the active copy's
     container. Only the open editors can change its position on screen. */
  let open_editors = model =>
    Option.bind(code_slide(model), ~f=({ stack, _ }) =>
      Option.map(
        List.find(stack.panes, ~f=((id, _)) => CellStack.active(stack, id)),
        ~f=((id, editor)) =>
        (id, editor, List.map(stack.panes, ~f=snd))
      )
    );
  /* Only one editor on the page may opt into viewport culling. */
  /* Whether the page keeps the range of visible rows (globals.live.visible_rows):
     while automatic probes are on or code waits for evaluation, both of which
     draw much for each row. The range is measured on ONE code container (the
     first cell not opted out via CellEditor ~cull=false), so only modes that
     render a single probe-bearing editor have it: Code scratchpads and
     Tutorial (whose instructor-only hidden-tests cell opts out). Drv
     scratchpads and Exercises render several cells and stay unculled. */
  let tracks_visible_rows = (~settings: Settings.t, model: t): bool => {
    let tracks = (cell: CellEditor.Model.t) =>
      !
        Haz3lcore.AutoProbe.equal(
          settings.autoprobe_mode,
          Haz3lcore.AutoProbe.Off,
        )
      || !Id.Map.is_empty(EvalResult.Model.pending_eval_ids(cell.result));
    switch (model) {
    | Scratch(_)
    | Documentation(_) =>
      Option.exists(code_slide(model), ~f=c => tracks(c.editor))
    | Tutorial(m) =>
      tracks(TutorialsMode.Model.get_current(m).cells.user_impl)
    | Config(_)
    | Exercises(_) => false
    };
  };

  /* Identity of the editor that owns the viewport: stable across
     frames of the same editor, distinct across slides/exercises/modes. For
     after-display caches (RefractorShift) and culling-range resets. */
  let slide_key: t => string =
    fun
    | Scratch(m) => "scratch:" ++ string_of_int(m.current)
    | Documentation(m) => "documentation:" ++ string_of_int(m.current)
    | Tutorial(m) => "tutorial:" ++ string_of_int(m.current)
    | Config(m) => "config:" ++ string_of_int(m.current)
    | Exercises(m) => "exercises:" ++ string_of_int(m.current);

  let active_cell = model =>
    Option.bind(code_slide(model), ~f=c => List.hd(c.stack.ids));
  let editor_key = model => {
    let key = slide_key(model);
    /* The requested copy may still be waiting for refresh. */
    switch (active_cell(model)) {
    | None => key
    | Some(id) => key ++ "/" ++ Util.Id.to_string(id)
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
    | Documentation(m) => scratchpad_kind_class(m)
    | Tutorial(_)
    | Exercises(_)
    /* config slides are always Code, never derivations */
    | Config(_) => []
    };
  };

  /* Map over every editor a mode holds: [cell] runs on every
     [CellEditor.Model.t], and [editor] runs on every [Haz3lcore.Editor.t]
     (both inside cells and in stitched modes' part-editor records).
     What a mode computed from its editors is out of date afterwards, so its
     map_editors empties that for [calculate] to fill, and names every field of
     its record so that a new one has to be considered.
     Exhaustive over all modes, slide kinds, and exercise kinds so
     mode-agnostic passes (such as undo history slimming) cover new modes
     automatically. */
  let map_editors =
      (
        ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t=Fn.id,
        ~cell: CellEditor.Model.t => CellEditor.Model.t=Fn.id,
        model: t,
      )
      : t => {
    let cell = c => c |> cell |> CellEditor.Model.map_editor(editor);
    switch (model) {
    | Scratch(m) => Scratch(ScratchMode.Model.map_editors(~editor, ~cell, m))
    | Documentation(m) =>
      Documentation(ScratchMode.Model.map_editors(~editor, ~cell, m))
    | Config(m) => Config(ConfigurationMode.Model.map_editors(~cell, m))
    | Tutorial(m) =>
      Tutorial(TutorialsMode.Model.map_editors(~editor, ~cell, m))
    | Exercises(m) =>
      Exercises(ExercisesMode.Model.map_editors(~editor, ~cell, m))
    };
  };
};

/* Legacy-friendly wrapper for the Store.Mode key. Old persisted values
   may read as "Derivations"; we accept that during deserialization and
   coerce to Scratch. */
module StoreMode = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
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
    );
  };

  let load_documentation = (~settings) => {
    let (default_current, default_names) = doc_defaults();
    ScratchMode.Persist.load_all(
      "doc",
      ~settings,
      ~default_names,
      ~default_current,
    );
  };

  let load_config = (~settings) =>
    ConfigurationMode.StoreConfig.load()
    |> ConfigurationMode.Model.unpersist(~settings);

  let has_share = () =>
    Option.is_some(JsUtil.QueryParams.get_param("share"));
  let clear_share = () => JsUtil.QueryParams.remove_params(["name", "share"]);

  let load = (~settings, ~instructor_mode) => {
    /* A link that can be read stays in the address: Main takes it out once
       the scratchpad it opened is saved. */
    switch (ScratchMode.read_share()) {
    | Some((name, text)) =>
      Model.Scratch(
        load_scratch(~settings)
        |> ScratchMode.add_shared(~settings, ~name, ~text),
      )
    | None =>
      if (has_share()) {
        clear_share();
      };
      let mode = StoreMode.load();
      switch (mode) {
      | Scratch => Model.Scratch(load_scratch(~settings))
      | Documentation => Model.Documentation(load_documentation(~settings))
      | Tutorial =>
        Model.Tutorial(
          TutorialsMode.Store.load()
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

  let save = (~autosave=false, model: Model.t) => {
    switch (model) {
    | Model.Scratch(m) =>
      StoreMode.save(Scratch);
      ScratchMode.Persist.save_current(~autosave, "scratch", m);
    | Model.Documentation(m) =>
      StoreMode.save(Documentation);
      ScratchMode.Persist.save_current(~autosave, "doc", m);
    | Model.Tutorial(m) =>
      StoreMode.save(Tutorial);
      TutorialsMode.Store.save(m);
    | Model.Exercises(m) =>
      StoreMode.save(Exercises);
      ExercisesMode.Store.save(m);
    | Model.Config(m) =>
      StoreMode.save(Config);
      ConfigurationMode.StoreConfig.save(ConfigurationMode.Model.persist(m));
    };
  };

  /* Save before removing the link, so even an immediate reload finds
     the scratchpad it opened. */
  let link_followed = model =>
    if (has_share()) {
      save(model);
      clear_share();
    };

  /* What leaves the screen is saved. Autosave covers only what is on screen,
     so this runs wherever `to_` replaces `from` there: after each update
     below, and on undo and redo. */
  let save_left = (~from: Model.t, to_: Model.t) =>
    if (!phys_equal(from, to_)) {
      switch (from, to_) {
      | (Scratch(from), Scratch(to_)) =>
        ScratchMode.Persist.save_left("scratch", ~from, to_)
      | (Documentation(from), Documentation(to_)) =>
        ScratchMode.Persist.save_left("doc", ~from, to_)
      | (Tutorial(from), Tutorial(to_)) =>
        TutorialsMode.Store.save_left(~from, to_)
      | (Exercises(from), Exercises(to_)) =>
        ExercisesMode.Store.save_left(~from, to_)
      /* Autosave saves every config slide, on screen or not. */
      | (Config(_), Config(_)) => ()
      /* `_` is any mode but `from`'s, which the cases above took: that mode is
         gone from the screen, whatever replaced it. */
      | (
          Scratch(_) | Documentation(_) | Tutorial(_) | Exercises(_) | Config(_),
          _,
        ) =>
        save(from)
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

  [@deriving (show({ with_path: false }), sexp, yojson)]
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

  /* The path to the cell can disappear before its answer is applied.
     Classify every route before lookup so adding one requires a decision. */
  let cancelled_cell = (action: CellEditor.Update.t) =>
    switch (action) {
    | ResultAction(Answer(id, _)) => WorkerClient.is_abandoned(id)
    | DrawerRows(_, _)
    | MainEditor(_)
    | ResultAction(
        ToggleStepper | ProbeStepperAction(_) | StepperAction(_) |
        EvalEditorAction(_) |
        UpdateResult(_) |
        StartStreamingEval |
        MergeStreamingEval(_) |
        TheoremsAction(_),
      ) =>
      false
    };

  let cancelled = (action: t) =>
    switch (action) {
    | Scratch(CellAction(a))
    | Configuration(CellAction(a))
    | Tutorial(Tutorial(Editor(_, a)))
    | Exercises(Exercise(Editor(_, a)))
    | Exercises(TheoremExercise(Prelude(a) | Lemmas(a) | Theorem(a))) =>
      cancelled_cell(a)
    | Scratch(DrvAction(d))
    | Exercises(Derivation(d)) =>
      switch (d) {
      | Editor(_, a) => cancelled_cell(a)
      | MapEditor(_)
      | Instructor(_)
      | RefreshStatics => false
      }
    | SwitchMode(_)
    | ShowConfig(_)
    | Scratch(
        Stack(_) | FoldOutline(_) | RefreshStatics | AgentAction(_) |
        SwitchSlide(_) |
        ResetCurrent |
        InitImportScratchpad(_) |
        FinishImportScratchpad(_) |
        Export |
        Encode |
        AddSlide |
        AddDrvSlide |
        RenameSlide |
        DeleteSlide,
      )
    | Configuration(SwitchConfig(_) | ResetCurrent | RefreshStatics)
    | Tutorial(
        SwitchExercise(_) | ExportModule | ExportSubmission |
        ExportTransitionary |
        Tutorial(
          RefreshStatics | ResetEditor(_) | ResetTutorial | MoveToNextExercise |
          MoveToPrevExercise |
          Change_report_view,
        ),
      )
    | Exercises(
        SwitchExercise(_) | ResetExercise | ExportModule | ExportSubmission |
        ExportTransitionary |
        Exercise(RefreshStatics | ResetEditor(_) | Instructor(_)) |
        TheoremExercise(Instructor(_) | RefreshStatics),
      ) =>
      false
    };

  let update_model =
      (
        ~globals: Globals.t,
        ~schedule_action: t => unit,
        ~apply_settings: Settings.Update.t => unit,
        action: t,
        model: Model.t,
      ) => {
    switch (action, model) {
    | _ when cancelled(action) => return_quiet(model)
    | (Scratch(action), Scratch(m)) =>
      let* scratch =
        ScratchMode.Update.update(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~is_documentation=false,
          ~settings=globals.settings,
          action,
          m,
        );
      Model.Scratch(scratch);
    | (Configuration(action), Config(m)) =>
      let* config =
        ConfigurationMode.Update.update(
          ~schedule_action=a => schedule_action(Configuration(a)),
          ~apply_settings,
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
          ~is_documentation=true,
          action,
          m,
        );
      Model.Documentation(scratch);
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
    | (Scratch(CellAction(ResultAction(Answer(_, _)))), _) =>
      model |> return_quiet
    | (Tutorial(_), Exercises(_))
    | (Tutorial(_), Scratch(_))
    | (Tutorial(_), Documentation(_))
    | (Tutorial(_), Config(_))
    | (Scratch(_), Exercises(_))
    | (Scratch(_), Tutorial(_))
    | (Scratch(_), Config(_))
    | (Exercises(_), Scratch(_))
    | (Exercises(_), Config(_))
    | (Exercises(_), Tutorial(_))
    | (Exercises(_), Documentation(_))
    | (Configuration(_), _) => model |> raise_invalid_action
    | (SwitchMode(Scratch), Scratch(_))
    | (SwitchMode(Documentation), Documentation(_))
    | (SwitchMode(Config), Config(_))
    | (SwitchMode(Exercises), Exercises(_)) => model |> return_quiet
    | (SwitchMode(Tutorial), Tutorial(_)) => model |> raise_invalid_action
    | (SwitchMode(mode), _) =>
      WorkerClient.cancel();
      (
        switch (mode) {
        | Scratch =>
          Model.Scratch(Store.load_scratch(~settings=globals.settings.core))
        | Documentation =>
          Model.Documentation(
            Store.load_documentation(~settings=globals.settings.core),
          )
        | Config =>
          Model.Config(Store.load_config(~settings=globals.settings.core))
        | Tutorial =>
          Model.Tutorial(
            TutorialsMode.Store.load()
            |> TutorialsMode.Model.unpersist(
                 ~settings=globals.settings.core,
                 ~instructor_mode=globals.settings.instructor_mode,
               ),
          )
        | Exercises =>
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
        }
      )
      |> return;
    | (ShowConfig(config_type), Config(m)) =>
      let next = ConfigurationMode.Model.switch_config(config_type, m);
      if (next.current != m.current) {
        WorkerClient.cancel();
      };
      Model.Config(next) |> return;
    | (ShowConfig(config_type), _) =>
      WorkerClient.cancel();
      let config = Store.load_config(~settings=globals.settings.core);
      Model.Config(
        ConfigurationMode.Model.switch_config(config_type, config),
      )
      |> return;
    };
  };

  let update =
      (~globals: Globals.t, ~schedule_action, ~apply_settings, action, model) => {
    let evaluating = Option.is_some(WorkerClient.latest_request^);
    let updated =
      update_model(
        ~globals,
        ~schedule_action,
        ~apply_settings,
        action,
        model,
      );
    Store.save_left(~from=model, updated.model);
    /* Slide switches cancel the worker during update, before calculate
       queues the next batch. Even choosing the same slide can cancel it.
       Any pending cells kept in this mode must ask again when shown. */
    if (evaluating && Option.is_none(WorkerClient.latest_request^)) {
      let retry = (cell: CellEditor.Model.t) => {
        ...cell,
        result:
          EvalResult.Model.ask_again(
            ~statics=cell.editor.statics,
            cell.result,
          ),
      };
      {
        ...updated,
        model: Model.map_editors(~cell=retry, updated.model),
      };
    } else {
      updated;
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode,
        ~tail_probe=false,
        ~is_edited,
        ~schedule_action,
        model,
      ) => {
    switch (model) {
    | Model.Scratch(m) =>
      Model.Scratch(
        ScratchMode.Update.calculate(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~is_edited,
          m,
        ),
      )
    | Model.Documentation(m) =>
      Model.Documentation(
        ScratchMode.Update.calculate(
          ~schedule_action=a => schedule_action(Scratch(a)),
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~is_edited,
          m,
        ),
      )
    | Model.Config(m) =>
      Model.Config(
        ConfigurationMode.Update.calculate(
          ~schedule_action=a => schedule_action(Configuration(a)),
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          m,
        ),
      )
    | Model.Tutorial(m) =>
      Model.Tutorial(
        TutorialsMode.Update.calculate(
          ~schedule_action=a => schedule_action(Tutorial(a)),
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          m,
        ),
      )
    | Model.Exercises(m) =>
      Model.Exercises(
        ExercisesMode.Update.calculate(
          ~schedule_action=a => schedule_action(Exercises(a)),
          ~settings,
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
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Scratch(ScratchMode.Selection.t)
    | Exercises(ExercisesMode.Selection.t)
    | Tutorial(TutorialMode.Selection.t)
    | Configuration(ConfigurationMode.Selection.t)
    | Assistant;
  /* Assistant = user has focus in the sidebar (e.g. agent panel text box) */

  /* A selection paired with the editors of its mode. This is the one
     place that lists which selection belongs to which mode, so a new mode
     or selection kind is a compile error here and nowhere else. */
  module Resolved = {
    type t =
      | Scratch(ScratchMode.Selection.t, ScratchMode.Model.t)
      | Exercises(ExercisesMode.Selection.t, ExercisesMode.Model.t)
      | Tutorial(TutorialMode.Selection.t, TutorialsMode.Model.t)
      | Configuration(
          ConfigurationMode.Selection.t,
          ConfigurationMode.Model.t,
        )
      /* the sidebar has focus: no editor in any mode */
      | Assistant
      /* left over from another mode: it reaches no editor, so no cell is
         selected and cursor actions (Reparse, Problems next/previous)
         find nothing */
      | OtherMode;
  };

  let resolve = (selection: t, editors: Model.t): Resolved.t =>
    switch (selection, editors) {
    | (Scratch(s), Scratch(m) | Documentation(m)) => Scratch(s, m)
    | (Exercises(s), Exercises(m)) => Exercises(s, m)
    | (Tutorial(s), Tutorial(m)) => Tutorial(s, m)
    | (Configuration(s), Config(m)) => Configuration(s, m)
    | (Assistant, _) => Assistant
    | (Scratch(_), Exercises(_) | Tutorial(_) | Config(_))
    | (Exercises(_), Scratch(_) | Documentation(_) | Tutorial(_) | Config(_))
    | (Tutorial(_), Scratch(_) | Documentation(_) | Exercises(_) | Config(_))
    | (
        Configuration(_),
        Scratch(_) | Documentation(_) | Exercises(_) | Tutorial(_),
      ) =>
      OtherMode
    };

  /* Whether [selection] can point into [editors]: it belongs to their mode,
     and to the kind of exercise or scratchpad shown (a code cell selection
     reaches no editor on a derivation one). Page.Update replaces a
     selection that doesn't fit with default_selection. */
  let fits = (~switched=false, selection: t, editors: Model.t): bool =>
    switch (resolve(selection, editors)) {
    | Scratch(s, m) => ScratchMode.Selection.fits(s, m)
    | Exercises(s, m) => ExercisesMode.Selection.fits(s, m)
    /* every tutorial and config slide has the same cells */
    | Tutorial(_)
    | Configuration(_) => true
    /* Sidebar focus survives its own updates, but leaves with the mode. */
    | Assistant => !switched
    | OtherMode => false
    };

  /* A tree edit can remove a cell, and a new result can remove a drawer. */
  let clamp = (~selection: t, editors: Model.t): t =>
    switch (resolve(selection, editors)) {
    | Scratch(s, m) => Scratch(ScratchMode.Selection.clamp(~selection=s, m))
    | Exercises(s, m) =>
      Exercises(ExercisesMode.Selection.clamp(~selection=s, m))
    | Tutorial(_)
    | Configuration(_)
    | Assistant
    | OtherMode => selection
    };

  let get_cursor_info =
      (
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection: t,
        editors: Model.t,
      )
      : cursor(Update.t) => {
    switch (resolve(selection, editors)) {
    | Scratch(selection, m) =>
      let ci =
        ScratchMode.Selection.get_cursor_info(
          ~inject=a => inject(Scratch(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Scratch(a);
    | Configuration(selection, m) =>
      let ci =
        ConfigurationMode.Selection.get_cursor_info(
          ~inject=a => inject(Configuration(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Configuration(a);
    | Tutorial(selection, m) =>
      let ci =
        TutorialsMode.Selection.get_cursor_info(
          ~inject=a => inject(Tutorial(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Tutorial(a);
    | Exercises(selection, m) =>
      let ci =
        ExercisesMode.Selection.get_cursor_info(
          ~inject=a => inject(Exercises(a)),
          ~selection,
          m,
        );
      let+ a = ci;
      Update.Exercises(a);
    | Assistant
    | OtherMode => empty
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
    | Documentation(m) =>
      ScratchMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Scratch(x), Scratch(y)))
    | Tutorial(m) =>
      TutorialsMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Tutorial(x), Tutorial(y)))
    | Exercises(m) =>
      ExercisesMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.Exercises(x), Exercises(y)))
    };

  /* The cell a fresh visit to the mode selects: the first one the user can
     edit in the slide, scratchpad or exercise shown. */
  let default_selection =
    fun
    | Model.Scratch(m)
    | Model.Documentation(m) =>
      Scratch(ScratchMode.Selection.default_selection(m))
    | Model.Config(_) => Configuration(Cell(MainEditor))
    | Model.Tutorial(_) => Tutorial(Cell(Tutorial.YourImpl, MainEditor))
    | Model.Exercises(m) =>
      Exercises(ExercisesMode.Selection.default_selection(m));

  /* Selection-aware variant of Model.get_derivation_info: reports the
     derivation context only when the user's current focus is inside a
     derivation tree cell. Callers driving cursor-dependent UI (highlight
     maps, sidebar) should prefer this over the Model version, which reads
     the stale `model.pos`. */
  let get_derivation_info = (~selection: t, editors: Model.t) =>
    switch (resolve(selection, editors)) {
    | Scratch(sel, m) =>
      ScratchMode.Selection.get_derivation_info(~selection=sel, m)
    | Exercises(sel, m) =>
      ExercisesMode.Selection.get_derivation_info(~selection=sel, m)
    /* tutorial and config slides are code, never derivations; the sidebar
       and a selection from another mode have no derivation either */
    | Tutorial(_)
    | Configuration(_)
    | Assistant
    | OtherMode => None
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
    | Documentation(m) =>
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
    | Documentation(s) =>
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
    let current_mode = Model.mode_string(editors);
    let mode_menu = {
      div(
        ~attrs=[Attr.class_("mode-name"), Attr.title("Toggle Mode")],
        [
          select(
            ~attrs=[
              /* as in EditorModeView.indicator_select: `selected` on an
                 option does not move a live select */
              Attr.string_property("value", current_mode),
              Attr.on_change_js_of_ocaml(_ =>
                fun
                | "Scratch" => inject(Update.SwitchMode(Scratch))
                | "Documentation" => inject(Update.SwitchMode(Documentation))
                | "Tutorial" => inject(Update.SwitchMode(Tutorial))
                | "Exercises" => inject(Update.SwitchMode(Exercises))
                | "Configuration" => inject(Update.SwitchMode(Config))
                | _ => failwith("Invalid mode")
              ),
            ],
            List.map(
              ~f=
                s =>
                  EditorModeView.option_view(
                    String.equal(current_mode, s),
                    s,
                  ),
              [
                "Scratch",
                "Documentation",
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
          ~is_documentation=false,
          ~inject=a => Update.Scratch(a) |> inject,
          m,
        )
      | Documentation(m) =>
        ScratchMode.View.top_bar(
          ~globals,
          ~is_documentation=true,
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
