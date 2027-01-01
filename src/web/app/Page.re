/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Js_of_ocaml;
open Virtual_dom.Vdom;
open Node;
open Util;
open Poly;

/* The top-level UI component of Hazel */

/* This file follows conventions in [docs/ui-architecture.md] */

[@deriving (show({ with_path: false }), sexp, yojson)]
type selection = Editors.Selection.t;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    globals: Globals.Model.t,
    editors: Editors.Model.t,
    explain_this: ExplainThisModel.t,
    selection,
  };

  let equal = phys_equal;

  let tutorial_reference_of =
      (editors: Editors.Model.t): option(TutorialReferencePanel.context) =>
    switch (editors) {
    | Tutorial(t) =>
      TutorialReferencePanel.of_lesson(
        TutorialsMode.Model.get_current(t).editors,
      )
    | Scratch(_)
    | Documentation(_)
    | Exercises(_)
    | Config(_) => None
    };

  /* The page itself if nothing changes, so that undo gives back the very
     state it was taken from. */
  let with_live = (live: Globals.Live.t, page: t): t =>
    Globals.Live.equal(live, page.globals.live)
      ? page
      : {
        ...page,
        globals: {
          ...page.globals,
          live,
        },
      };

  /* Keep what belongs to the live page when replacing the whole model — on
     undo/redo, import, log import, or crash recovery. The culling range is
     the one exception: it belongs to the live editor, so it is kept only
     when the new state shows the same editor and tracks the range; otherwise
     it is reset to None for View.follow_rows to re-measure, as
     Page.Update.update_model does on a slide or mode switch. Without
     [live_rows] the new state keeps its own range: an import or a crash
     recovery can change what the same editor holds. */
  let keep_environment = (~live_rows=true, ~from: t, state: t): t => {
    let visible_rows =
      if (!live_rows) {
        state.globals.live.visible_rows;
      } else if (Editors.Model.tracks_visible_rows(
                   ~settings=state.globals.settings,
                   state.editors,
                 )
                 && String.equal(
                      Editors.Model.editor_key(from.editors),
                      Editors.Model.editor_key(state.editors),
                    )) {
        from.globals.live.visible_rows;
      } else {
        None;
      };
    with_live(
      {
        ...from.globals.live,
        visible_rows,
      },
      state,
    );
  };

  let reset = () => {
    let globals = Globals.Model.init();
    let settings = globals.settings;
    let instructor_mode = globals.settings.instructor_mode;
    let editors =
      Editors.Store.reset(~settings=settings.core, ~instructor_mode);
    {
      globals,
      editors,
      explain_this: ExplainThisModel.init,
      selection: Editors.Selection.default_selection(editors),
    };
  };
};

module Store = {
  let load = (): Model.t => {
    let globals = Globals.Model.load();
    let editors =
      Editors.Store.load(
        ~settings=globals.settings.core,
        ~instructor_mode=globals.settings.instructor_mode,
      );
    let explain_this = ExplainThisModel.Store.load();
    {
      editors,
      globals,
      explain_this,
      selection: Editors.Selection.default_selection(editors),
    };
  };

  let save = (~autosave=false, m: Model.t): unit => {
    Editors.Store.save(~autosave, m.editors);
    Globals.Model.save(m.globals);
    ExplainThisModel.Store.save(m.explain_this);
  };

  /* An export reads the store, so the page is saved first. */
  let export_submission =
      (~get_log_and: (string => unit) => unit, m: Model.t, ~filename: string)
      : unit => {
    save(m);
    let settings = m.globals.settings;
    get_log_and(log =>
      JsUtil.download_json(
        filename,
        Export.export_all(
          ~settings=settings.core,
          ~instructor_mode=settings.instructor_mode,
          ~log,
        ),
      )
    );
  };
};

module Update = {
  open Updated;

  let get_editor = (model: Model.t): CodeEditable.Model.t => {
    let get_scratchpad_editor = (m: ScratchMode.Model.t) => {
      let sp = List.nth_exn(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({ editor, _ }) => editor.editor
      /* For Drv scratch slides, expose the Setup editor so the sidebar's
         problem panel reflects errors from Setup only and ignores problems
         inside the derivation trees themselves. */
      | Drv(dm) => dm.cells.setup.editor
      };
    };
    switch (model.editors) {
    | Scratch(m) => get_scratchpad_editor(m)
    | Documentation(m) => get_scratchpad_editor(m)
    | Tutorial(m) => TutorialsMode.Model.get_current(m).cells.user_impl.editor
    | Exercises(m) => ExercisesMode.Model.get_editor(m)
    | Config(m) => (List.nth_exn(m.configs, m.current) |> snd).editor
    };
  };

  /* The editors of the cells shown (but for a tutorial's hidden tests, the
     last cell, shown to instructors), for the Problems sidebar and for
     RefractorShift, paired with display labels.
     `None` labels indicate no section header. */
  let get_problem_editors =
      (model: Model.t): list((option(string), list(CellEditor.Model.t))) => {
    let scratchpad_editors =
        (m: ScratchMode.Model.t)
        : list((option(string), list(CellEditor.Model.t))) => {
      let sp = List.nth_exn(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({ editor: cell, _ }) => [(None, [cell])]
      | Drv(dm) =>
        /* Scratch/documentation Drv slides don't render the Prelude. */
        DerivationExerciseMode.Model.get_problem_editors(
          ~scratch_mode=true,
          dm,
        )
      };
    };
    switch (model.editors) {
    | Scratch(m) => scratchpad_editors(m)
    | Documentation(m) => scratchpad_editors(m)
    | Tutorial(m) => [
        (None, [TutorialsMode.Model.get_current(m).cells.user_impl]),
      ]
    | Exercises(m) =>
      ExercisesMode.Model.get_problem_editors(
        ~instructor_mode=model.globals.settings.instructor_mode,
        m,
      )
    | Config(m) => [(None, [List.nth_exn(m.configs, m.current) |> snd])]
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type benchmark_action =
    | Start
    | Finish;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Globals(Globals.Update.t)
    | Editors(Editors.Update.t)
    | ExplainThis(ExplainThisUpdate.update)
    | MakeActive(selection)
    | Benchmark(benchmark_action)
    | Refresh
    | Start
    | Save;

  let equal = phys_equal;

  let update_settings = (action, model: Model.t) => {
    let tutorial_reference_available =
      Option.is_some(Model.tutorial_reference_of(model.editors));
    let* settings =
      Settings.Update.update(
        ~mode=Editors.Model.mode_of(model.editors),
        ~tutorial_reference_available,
        ~action,
        ~settings=model.globals.settings,
      );
    {
      ...model,
      globals: {
        ...model.globals,
        settings,
      },
    };
  };

  /* A Shortcuts answer and its bindings belong to one history state.
     Queuing a settings action would let undo run in between. Preserve
     autosave without making the answer a separate undo step. */
  let update_editors = (~globals, ~schedule_action, action, model: Model.t) => {
    let page = ref(return_quiet(model));
    let apply_settings = action =>
      page := update_settings(action, page^.model);
    let updated =
      Editors.Update.update(
        ~globals,
        ~schedule_action=a => schedule_action(Editors(a)),
        ~apply_settings,
        action,
        model.editors,
      );
    {
      ...updated,
      is_edit: updated.is_edit || page^.is_edit,
      recalculate: updated.recalculate || page^.recalculate,
      model: {
        ...page^.model,
        editors: updated.model,
      },
    };
  };

  let update_global =
      (
        ~import_log,
        ~schedule_action: t => unit,
        ~globals: Globals.Model.t,
        action: Globals.Update.t,
        model: Model.t,
      ) => {
    let jump_to_tile = id => {
      let jump =
        Editors.Selection.jump_to_tile(
          ~settings=model.globals.settings,
          id,
          model.editors,
        );
      switch (jump) {
      | None => model |> Updated.raise_invalid_action
      | Some((action, selection)) =>
        let* model =
          update_editors(~globals, ~schedule_action, action, model);
        /* The jump moves the model selection to the target cell but not DOM
           focus (which stays on the clicked sidebar row). Schedule a focus
           of the now-active cell after render so the editor receives
           keystrokes and the caret (gated on :focus) shows there. */
        Haz3lcore.FocusEffect.schedule_cell();
        {
          ...model,
          selection,
        };
      };
    };
    switch (action) {
    /* Measuring the font happens at load, again when web fonts settle (the
       #font-specimen size observer), and on zoom, none of which is the user
       moving the caret. New metrics move the caret, so keep it in view if it
       was; but a caret the user has scrolled away from stays where it is
       (an unconditional scroll here jumped the view back to it, and a click
       aimed below landed on something else). */
    | SetFontMetrics(fm) =>
      /* Drawn with the metrics as they were */
      ProjectorView.ViewCache.clear();
      Haz3lcore.TableRenderer.forget_cells();
      model
      |> Model.with_live({
           ...model.globals.live,
           font_metrics: fm,
         })
      |> Updated.return_quiet(~scroll=IfCaretVisible);
    | Set(action) => update_settings(action, model)
    | SetAgentGlobals(agent_globals_action) =>
      let agent_globals =
        AgentGlobals.Update.update(
          agent_globals_action, model.globals.settings.agent_globals, action =>
          schedule_action(Globals(SetAgentGlobals(action)))
        );
      {
        ...model,
        globals: {
          ...model.globals,
          settings: {
            ...model.globals.settings,
            agent_globals,
          },
        },
      }
      |> Updated.return(~scroll=Never);
    | JumpToTile(id) => jump_to_tile(id)
    | JumpToTileInActiveEditor(id) =>
      let cursor_info =
        Editors.Selection.get_cursor_info(
          ~inject=_ => Ui_effect.Ignore,
          ~selection=model.selection,
          model.editors,
        );
      let move =
        switch (cursor_info.editor) {
        | Some(editor)
            when
              Option.is_some(
                Haz3lcore.TermData.root_piece(id, editor.syntax.term_data),
              ) =>
          cursor_info.editor_action(Move(Goal(TileId(id))))
        | _ => None
        };
      switch (move) {
      | None => jump_to_tile(id)
      | Some(action) =>
        let* model =
          update_editors(~globals, ~schedule_action, action, model);
        /* DOM focus stays on the clicked link; return it to the editor */
        Haz3lcore.FocusEffect.schedule_editor();
        model;
      };
    | InitImportAll(file) =>
      JsUtil.read_file(file, data =>
        schedule_action(Globals(FinishImportAll(data)))
      );
      model |> return_quiet;
    | SetMetaDown(meta_down) =>
      model
      |> Model.with_live({
           ...model.globals.live,
           meta_down,
         })
      |> return_quiet
    | SetSettingsFilter(settings_filter) =>
      model
      |> Model.with_live({
           ...model.globals.live,
           settings_filter,
         })
      |> return_quiet
    | UpdateVisibleRows(visible_rows) =>
      model
      |> Model.with_live({
           ...model.globals.live,
           visible_rows,
         })
      |> return_quiet
    | Redraw =>
      {
        ...model,
        globals: model.globals,
      }
      |> return_quiet
    | FinishImportAll(None) => model |> return_quiet
    | FinishImportAll(Some(data)) =>
      /* A file need not replace everything that is open. */
      Store.save(model);
      switch (
        Export.import_all(
          ~import_log,
          data,
          ~exercise_specs=ExerciseSettings.exercises,
          ~tutorial_lessons=TutorialSettings.lessons,
        )
      ) {
      | exception (Settings.Store.Unsupported_format(message)) =>
        Dom_html.window##alert(Js.string(message));
        return_quiet(model);
      | () =>
        /* the imported color scheme: the theme is applied at startup, not
           by whichever mode is open */
        ConfigurationMode.apply_theme_at_startup();
        /* Not the live culling range: the imported program may be shorter,
           and the range would hide its probes until the scroll position
           caught up. */
        let imported = Store.load();
        WorkerClient.cancel();
        imported
        |> Model.keep_environment(~live_rows=false, ~from=model)
        |> return;
      };
    | ExportForInit =>
      let (filename, contents) =
        switch (model.editors) {
        | Config(model) =>
          let (config_type, cell) =
            List.nth_exn(model.configs, model.current);
          let name = ConfigurationMode.Model.config_name_of_type(config_type);
          /* Config slides are text-backed like the doc slides: export the
             committed-.hz form, matching the scratch export below. */
          let persisted =
            Haz3lcore.PersistentZipper.persist(
              cell.editor.editor.state.zipper,
            );
          (
            (name |> StringUtil.sanitize_filename) ++ ".hz",
            persisted.backup_text,
          );
        | Scratch(model)
        | Documentation(model) =>
          let current = List.nth_exn(model.scratchpads, model.current);
          let (ext, contents) =
            switch (current.kind) {
            | Code({ editor, _ }) =>
              /* Slides are text-backed: export the committed-.hz form
                 (marker-printed content + one final newline). */
              (
                ".hz",
                Haz3lcore.PersistentZipper.persist(
                  editor.editor.editor.state.zipper,
                ).
                  backup_text,
              )
            | Drv(m) => (
                ".ml",
                DerivationExercise.export_doc_slide_module(m.editors),
              )
            };
          let filename = (current.name |> StringUtil.sanitize_filename) ++ ext;
          (filename, contents);
        | Tutorial(model) =>
          let current = TutorialsMode.Model.get_current(model);
          let filename = current.editors.module_name ++ ".ml";
          let contents =
            Tutorial.export_module(
              current.editors.module_name,
              { eds: current.editors },
            );
          (filename, contents);
        | Exercises(model) =>
          let current = List.nth_exn(model.exercises, model.current);
          let filename =
            ExercisesMode.Model.get_exercise_module_name(current) ++ ".ml";
          let contents = ExercisesMode.Model.export_exercise_module(current);
          (filename, contents);
        };
      JsUtil.download_string_file(
        ~filename,
        ~content_type="text/plain",
        ~contents,
      );
      model |> return_quiet;
    | ActiveEditor(action) =>
      let cursor_info =
        Editors.Selection.get_cursor_info(
          ~inject=_ => Ui_effect.Ignore,
          ~selection=model.selection,
          model.editors,
        );
      switch (cursor_info.editor_action(action)) {
      | None => model |> return_quiet
      | Some(action) =>
        update_editors(
          ~globals=model.globals,
          ~schedule_action,
          action,
          model,
        )
      };
    | Log(_)
    | Undo
    | Redo
    | RethrowException
    | ClearException
    | RestoreLastKnownGood =>
      failwith(
        "Undo/Redo/Log import/RethrowException/ClearException/RestoreLastKnownGood are handled in higher-level modules",
      )
    };
  };

  let update_model =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      ) => {
    let globals = {
      ...model.globals,
      export_submission: Store.export_submission(~get_log_and, model),
    };
    switch (action) {
    | Globals(action) =>
      update_global(~globals, ~import_log, ~schedule_action, action, model)
    | Editors(action) =>
      let* updated =
        update_editors(~globals, ~schedule_action, action, model);
      let editors = updated.editors;
      /* Keep a compatible selection. The final clamp below still checks
         the path inside a derivation after the edit. */
      let switched =
        !
          EditorMode.equal(
            Editors.Model.mode_of(model.editors),
            Editors.Model.mode_of(editors),
          );
      let keep = Editors.Selection.fits(~switched, model.selection, editors);
      if (switched || !keep) {
        Haz3lcore.FocusEffect.schedule_cell();
      };
      let selection =
        keep ? model.selection : Editors.Selection.default_selection(editors);
      let updated = {
        ...updated,
        selection,
      };
      /* A different editor (mode/slide/exercise switch) invalidates the
       * culling range: stale bounds would hide its projectors until the next
       * scroll. View.follow_rows measures anew where they are tracked. */
      Editors.Model.editor_key(updated.editors)
      != Editors.Model.editor_key(model.editors)
        ? Model.with_live(
            {
              ...updated.globals.live,
              visible_rows: None,
            },
            updated,
          )
        : updated;
    | ExplainThis(action) =>
      let* explain_this =
        ExplainThisUpdate.set_update(model.explain_this, action);
      {
        ...model,
        explain_this,
      };
    | MakeActive(selection) =>
      {
        ...model,
        selection,
      }
      |> Updated.return(~is_edit=false, ~scroll=Never, ~historic=false)
    | Benchmark(Start) =>
      List.iter(~f=a => schedule_action(Editors(a)), Benchmark.actions_1);
      schedule_action(Benchmark(Finish));
      Benchmark.start();
      model |> Updated.return_quiet;
    | Benchmark(Finish) =>
      Benchmark.finish();
      model |> Updated.return_quiet;
    | Refresh => model |> Updated.return_quiet(~recalculate=true)
    | Start => model |> return(~historic=false) // Triggers recalculation at the start
    | Save =>
      print_endline("Saving...");
      Store.save(~autosave=true, model);
      model |> return_quiet;
    };
  };

  /* A change of slide can remove the focused drawer during update,
     a new result during calculate. In either case the browser loses
     its focus when the drawer goes. Give it to the new editor. */
  let clamp_selection = (selection, editors) => {
    let active = Editors.Selection.clamp(~selection, editors);
    switch (selection, active) {
    | (Scratch(Cell(Result(_))), Scratch(Cell(MainEditor))) =>
      Haz3lcore.FocusEffect.schedule_editor()
    | _ => ()
    };
    active;
  };

  let update = (~import_log, ~get_log_and, ~schedule_action, action, model) => {
    let* model =
      update_model(
        ~import_log,
        ~get_log_and,
        ~schedule_action,
        action,
        model,
      );
    /* The selection is held apart from the editors it points into, so any
       edit or slide switch may strand it. */
    let model = {
      ...model,
      selection: clamp_selection(model.selection, model.editors),
    };
    /* Synchronize after every update, including startup and mode changes.
       Only Probes lessons apply overrides; leaving restores user settings. */
    let lesson =
      switch (model.editors) {
      | Tutorial(t) => Some(TutorialsMode.Model.get_current(t).editors)
      | _ => None
      };
    TutorialSlideInit.maybe_apply_on_change(
      ~autoprobe=model.globals.settings.autoprobe_mode,
      ~set_autoprobe=m => schedule_action(Globals(Set(SetAutoprobe(m)))),
      lesson,
    );
    model;
  };

  let calculate =
      (~schedule_action, ~is_edited, ~dynamics: bool, model: Model.t) => {
    /* Sync debug-panel gating here (settings aren't reachable at the
       WorkerClient.request call sites nor the per-frame instrumentation sites);
       each collector only runs while its panel is open. */
    let sidebar = model.globals.settings.sidebar;
    let debug_panel_open = title =>
      model.globals.settings.show_debug_panel
      && SidebarModel.Settings.is_debug_expanded(title, sidebar);
    WorkerMetrics.sync(
      ~enabled=debug_panel_open(WorkerMessagingSection.title),
    );
    WorkerMetrics.set_encodings(sidebar.worker_encodings);
    EvalMetrics.sync(~enabled=debug_panel_open(EvaluationSection.title));
    PerfMetrics.sync(
      ~enabled=
        debug_panel_open(StaticsSection.title)
        || debug_panel_open(EditorSection.title)
        || debug_panel_open(FrameSection.title),
    );
    /* Everything below is one frame for the telemetry panels. */
    PerfMetrics.time_frame(() => {
      let editors =
        Haz3lcore.CachedStatics.Walks.during(
          ~key=Editors.Model.editor_key(model.editors), () =>
          Editors.Update.calculate(
            ~settings=
              dynamics
                ? model.globals.settings.core
                : {
                  ...model.globals.settings.core,
                  dynamics: false,
                },
            ~autoprobe_mode=model.globals.settings.autoprobe_mode,
            ~tail_probe=model.globals.settings.tail_probe,
            ~schedule_action=a => schedule_action(Editors(a)),
            ~is_edited,
            model.editors,
          )
        );
      /* Only drawers can disappear during the calculation. */
      let selection =
        switch (model.selection) {
        | Scratch(Cell(Result(_))) =>
          clamp_selection(model.selection, editors)
        | selection => selection
        };
      /* Compute cursor info against the POST-calculate editors: some modes
         (e.g. CodeExerciseMode, DerivationExerciseMode) only resync their
         stitched `cells` during calculate, not during update. Reading cursor
         info from `model.editors` (pre-calculate) would see stale cell state
         and yield the wrong ExplainThis highlights for a click/move-only
         action, which doesn't trigger a full statics rebuild. */
      let cursor_info =
        PerfMetrics.time_cursor(() =>
          Editors.Selection.get_cursor_info(
            ~inject=_ => Ui_effect.Ignore,
            ~selection,
            editors,
          )
        );
      /* When the user's cursor is inside a derivation tree cell, the
         deduction-specific highlight map takes precedence over the generic
         ExplainThis one. We consult the live selection here (rather than
         Editors.Model.get_derivation_info, which reads the stale `model.pos`
         inside DerivationExerciseMode) so that focus on Prelude/Setup doesn't
         get misclassified as focus on the derivation.

         Only the winning map is computed. Each of these runs the whole of
         ExplainThis.decide, so computing the generic one unconditionally and then
         discarding it cost a full pass on every frame with a derivation focused. */
      let derivation_info =
        Editors.Selection.get_derivation_info(~selection, editors);
      let tutorial_reference_available =
        Option.is_some(Model.tutorial_reference_of(editors));
      let color_highlights =
        PerfMetrics.time_colors(() =>
          switch (derivation_info) {
          | Some(_) =>
            ExplainThis.get_color_map_deduction(
              ~globals=model.globals,
              ~mode=Editors.Model.mode_of(editors),
              ~tutorial_reference_available,
              ~explainThisModel=model.explain_this,
              derivation_info,
            )
          | None =>
            ExplainThis.get_color_map(
              ~globals=model.globals,
              ~mode=Editors.Model.mode_of(editors),
              ~tutorial_reference_available,
              ~explainThisModel=model.explain_this,
              ~indicated=Cursor.indicated_id(cursor_info),
              cursor_info.info,
            )
          }
        );
      let globals = Globals.Update.calculate(color_highlights, model.globals);
      /* The visible rows are known from the first view that asks for them, or
         it would draw everything: by what the page shows now, which
         View.follow_rows corrects after the view. Rows that are not followed
         any more would soon be the wrong ones. */
      let tracked =
        Editors.Model.tracks_visible_rows(
          ~settings=globals.settings,
          editors,
        );
      let visible_rows =
        switch (globals.live.visible_rows) {
        | Some(_) as rows when tracked => rows
        | None when tracked =>
          JsUtil.code_viewport_geometry()
          |> Globals.VisibleRows.of_viewport(
               ~font_metrics=globals.live.font_metrics,
             )
        | Some(_)
        | None => None
        };
      {
        ...model,
        selection,
        globals: {
          ...globals,
          live: {
            ...globals.live,
            visible_rows,
          },
        },
        editors,
      };
    });
  };
};

module Selection = {
  open Cursor;

  type t = selection;
  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection: t, model: Model.t)
      : cursor(Editors.Update.t) => {
    let of_shortcut = ContextualAction.of_shortcut;
    let outline =
      switch (Editors.Model.code_slide(model.editors)) {
      | None => []
      | Some(_) =>
        let show = inject(Globals(Set(ShowOutline(true))));
        [of_shortcut(~action=OutlineFollow.enter(~show), FocusOutline)];
      };
    Editors.Selection.get_cursor_info(
      ~inject=a => inject(Editors(a)),
      ~selection,
      model.editors,
    )
    |> Cursor.with_actions([
         /* Undo / Redo */
         of_shortcut(~action=inject(Globals(Undo)), Undo),
         of_shortcut(~action=inject(Globals(Redo)), Redo),
         /* Settings */
         of_shortcut(~action=inject(Globals(Set(Statics))), ToggleStatics),
         of_shortcut(
           ~action=inject(Globals(Set(Assist))),
           ToggleCompletion,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(DisplayWarnings))),
           ToggleWarnings,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(SecondaryIcons))),
           ToggleShowWhitespace,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(SelectionChunkiness))),
           ToggleCharacterLevelMouse,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Benchmark))),
           TogglePrintBenchmarks,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(ShowDebugPanel))),
           ToggleDebugSidebar,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Dynamics))),
           ToggleDynamics,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Elaborate))),
           ToggleShowElaboration,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowFnBodies)))),
           ToggleShowFunctionBodies,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowCaseClauses)))),
           ToggleShowCaseClauses,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowFixpoints)))),
           ToggleShowFixpoints,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowAscriptionSteps)))),
           ToggleShowAscriptionSteps,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowLookups)))),
           ToggleShowLookupSteps,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowFilters)))),
           ToggleShowStepperFilters,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Evaluation(ShowHiddenSteps)))),
           ToggleShowHiddenSteps,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(Sidebar(ToggleShow)))),
           ToggleShowSidebar,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(ExplainThis(ToggleShowFeedback)))),
           ToggleShowDocsFeedback,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(CompletionDisplay(Quiver)))),
           CompletionDisplayQuiver,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(CompletionDisplay(Flag)))),
           CompletionDisplayFlag,
         ),
         of_shortcut(
           ~action=inject(Globals(Set(CompletionDisplay(Hidden)))),
           CompletionDisplayNone,
         ),
         /* Export / Diagnostics */
         of_shortcut(~action=inject(Globals(ExportForInit)), ExportForInit),
         of_shortcut(~action=inject(Benchmark(Start)), RunBenchmark),
         ...outline,
       ]);
  };
};

module View = {
  /* Copy is a view effect, never replayed. The page query runs in the
     same queue as the moves and selections preceding the shortcut. */
  let dispatch =
      (~current: Ui_effect.t(option(Model.t)), ~inject, action: Update.t) =>
    switch (action) {
    | Editors(Scratch(Stack(Here(Perform((Copy | Cut) as op))))) =>
      Effect.bind(
        current,
        ~f=
          fun
          | None => Effect.Ignore
          | Some(page: Model.t) => {
              let live =
                switch (Editors.Model.open_editors(page.editors)) {
                | Some((_, editor, _)) => editor
                | None => Update.get_editor(page)
                };
              /* A pane can receive Select All and Cut before another frame.
                 Both the clipboard guard and the deletion need that selection. */
              let z = live.editor.state.zipper;
              if (Haz3lcore.Selection.is_empty(z.selection)) {
                Effect.Ignore;
              } else {
                let copy = CodeEditable.View.copy_selection(~shown=false, z);
                if (op == Haz3lcore.Action.Cut) {
                  let delete =
                    CodeEditable.Update.Perform(
                      Destruct(Local(Right, ByChar)),
                    );
                  Effect.Many([
                    copy,
                    inject(Update.Editors(Scratch(Stack(Here(delete))))),
                  ]);
                } else {
                  copy;
                };
              };
            },
      )
    /* Only a clipboard read needs a snapshot without updating the model.
       Forward every other action unchanged to the page update. */
    | _ => inject(action)
    };
  let handlers = (~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    let handle_key_event = (key: Key.t): Effect.t(unit) => {
      let meta_down = key.meta == Down;
      let meta_effects =
        Bool.equal(model.globals.live.meta_down, meta_down)
          ? [] : [inject(Globals(SetMetaDown(meta_down)))];
      /* Page-level keys only. Editor-specific keys are handled by
       * each editor's own Key.listener and won't bubble here
       * (they call Stop_propagation). */
      let page_action =
        switch (key) {
        | {
            key: D("F7"),
            sys: Mac | PC,
            shift: Down,
            meta: Up,
            ctrl: Up,
            alt: Up,
            _,
          } =>
          Some(Update.Benchmark(Start))
        | {
            key: D("Z" | "z"),
            sys: Mac,
            shift: Down,
            meta: Down,
            ctrl: Up,
            alt: Up,
            _,
          }
        | {
            key: D("Z" | "z"),
            sys: PC,
            shift: Down,
            meta: Up,
            ctrl: Down,
            alt: Up,
            _,
          } =>
          Some(Update.Globals(Redo))
        | {
            key: D("Z" | "z"),
            sys: Mac,
            shift: Up,
            meta: Down,
            ctrl: Up,
            alt: Up,
            _,
          }
        | {
            key: D("Z" | "z"),
            sys: PC,
            shift: Up,
            meta: Up,
            ctrl: Down,
            alt: Up,
            _,
          } =>
          Some(Update.Globals(Undo))
        /* Cmd+P (Mac) / Ctrl+P (PC) toggles auto-probe mode.
           Lost in the keyboard-handling refactor; re-added at the page
           level since the toggle dispatches Globals(Set(AutoprobeMode)),
           matching the deferral comment in ProbeProj.re. */
        | {
            key: D("P" | "p"),
            sys: Mac,
            shift: Up,
            meta: Down,
            ctrl: Up,
            alt: Up,
            _,
          }
        | {
            key: D("P" | "p"),
            sys: PC,
            shift: Up,
            meta: Up,
            ctrl: Down,
            alt: Up,
            _,
          } =>
          Some(Update.Globals(Set(AutoprobeMode)))
        | _ => None
        };
      Effect.(
        switch (page_action) {
        | None => meta_effects == [] ? Ignore : Many(meta_effects)
        | Some(action) =>
          Many(
            [Prevent_default, Stop_propagation, inject(action)]
            @ meta_effects,
          )
        }
      );
    };
    [
      Key.listener(~f=handle_key_event),
      /* A press on plain text leaves focus on #page itself. Don't move it
         on from here: that would cancel the text selection being started. */
      /* Focus can also leave for the command palette, which is outside #page:
         the window then has no blur, and #page doesn't hear the release. */
      Attr.on_blur_js_of_ocaml(_ =>
        model.globals.live.meta_down
          ? Effect.Many([inject(Globals(SetMetaDown(false)))])
          : Effect.Ignore
      ),
    ];
  };

  let nut_menu =
      (
        ~globals: Globals.t,
        ~inject: Editors.Update.t => 'a,
        ~editors: Editors.Model.t,
      ) => {
    NutMenu.(
      Widgets.(
        div(
          ~attrs=[Attr.class_("nut-menu")],
          [
            button(
              Icons.gear,
              _ =>
                globals.inject_global(Set(Sidebar(SwitchPanel(Settings)))),
              ~tooltip="Settings",
            ),
            submenu(
              ~tooltip="File",
              ~icon=Icons.disk,
              Editors.View.file_menu(~globals, ~inject, editors),
            ),
            button(
              Icons.command_palette_terminal,
              _ => {
                NinjaKeys.open_command_palette();
                Effect.Ignore;
              },
              ~tooltip="Command Palette (" ++ Keyboard.meta() ++ " + k)",
            ),
            link(
              Icons.github,
              "https://github.com/hazelgrove/hazel",
              ~tooltip="Hazel on GitHub",
            ),
            link(Icons.info, "https://hazel.org", ~tooltip="Hazel Homepage"),
          ],
        )
      )
    );
  };

  /* Unobtrusive identification of the running build (branch@commit), shown
   * in the top-right corner so it's clear which build you're looking at
   * when juggling multiple branches. */
  let build_info_view = {
    let link = (href, content) =>
      a(
        ~attrs=[
          Attr.create("href", href),
          Attr.create("target", "_blank"),
          Attr.create("rel", "noopener noreferrer"),
          /* anchors are draggable by default, which makes a drag start a
             link-drag instead of a text selection; disable so the build
             info can be selected and copied */
          Attr.create("draggable", "false"),
        ],
        [text(content)],
      );
    div(
      ~attrs=[
        Attr.id("build-info"),
        Attr.class_("build-info"),
        /* click-focusable (like #side-bar): keeps #page from blurring on
           mousedown here, which would re-focus the clipboard shim and
           destroy the text selection being started */
        Attr.tabindex(-1),
      ],
      /* single span so the label is one inline formatting context —
         text selection across flex items is unreliable */
      [
        span(
          ~attrs=[
            Attr.class_("build-info-label"),
            Attr.create("title", "Hazel build: " ++ BuildMeta.label),
          ],
          [
            link(
              "https://github.com/hazelgrove/hazel/tree/" ++ BuildInfo.branch,
              BuildInfo.branch,
            ),
            text("@"),
            link(
              "https://github.com/hazelgrove/hazel/commit/"
              ++ BuildInfo.commit_sha,
              BuildInfo.commit_short,
            ),
            text(BuildMeta.suffix),
          ]
          /* open PR for this branch, when the gh CLI was available at
             build time to detect one */
          @ (
            switch (BuildInfo.pr_number, BuildInfo.pr_url) {
            | (Some(n), Some(url)) => [
                text(" · "),
                link(url, "#" ++ string_of_int(n)),
              ]
            | _ => []
            }
          ),
        ),
      ],
    );
  };

  let top_bar = (~globals, ~inject: Update.t => Ui_effect.t(unit), ~editors) =>
    div(
      ~attrs=[Attr.id("top-bar")],
      [
        div(
          ~attrs=[Attr.class_("wrap")],
          [a(~attrs=[Attr.class_("nut-icon")], [Icons.hazelnut])],
        ),
        nut_menu(~globals, ~inject=a => inject(Editors(a)), ~editors),
        div(
          ~attrs=[Attr.class_("wrap")],
          [div(~attrs=[Attr.id("title")], [text("hazel")])],
        ),
        div(
          ~attrs=[Attr.class_("wrap")],
          [
            Editors.View.top_bar(
              ~globals,
              ~inject=a => inject(Editors(a)),
              ~editors,
            ),
          ],
        ),
        build_info_view,
      ],
    );

  /* Calculate can still see the previous slide. Once the view is drawn,
     a missing scroll container means the whole editor fits, so clear any
     previous range, even if the editor key stayed the same. */
  let follow =
      (~scrolled=?, { globals, editors, _ }: Model.t): option(Update.t) =>
    if (Editors.Model.tracks_visible_rows(~settings=globals.settings, editors)) {
      let rows =
        JsUtil.code_viewport_geometry(~scrolled?, ())
        |> Globals.VisibleRows.of_viewport(
             ~font_metrics=globals.live.font_metrics,
           );
      Globals.VisibleRows.changed(globals.live.visible_rows, rows)
        ? Some(Update.Globals(UpdateVisibleRows(rows))) : None;
    } else {
      None;
    };

  /* A visible-row change already redraws the bar. Otherwise a resize
     can be the only reason to refit the displayed call path. */
  let follow_rows = page =>
    switch (follow(page)) {
    | None when SampleFocusBar.needs_reflow() => Some(Update.Globals(Redraw))
    | action => action
    };

  let main_view =
      (
        ~get_log_and: (string => unit) => unit,
        ~log_model,
        ~inject: Update.t => Ui_effect.t(unit),
        ~cursor: Cursor.cursor(Editors.Update.t),
        { globals, editors, explain_this: explainThisModel, selection } as model: Model.t,
      ) => {
    let log_count = LogCount.get();
    let globals = {
      ...globals,
      inject_global: x => inject(Globals(x)),
      export_submission: Store.export_submission(~get_log_and, model),
      get_log_count: _ =>
        failwith("get_log_count is deprecated, use Log.get_count_sync"),
    };
    /* the slide program's dynamics, at the inspector's right end */
    let dynamics =
      switch (editors) {
      | Scratch(m)
      | Documentation(m) =>
        switch (List.nth(m.scratchpads, m.current)) {
        | Some({ kind: Code({ editor, _ }), dormant: false, _ })
            when Language.CoreSettings.evaluating(globals.settings.core) =>
          let tail = globals.settings.tail_probe;
          Some(
            CellEditor.View.dynamics(
              ~tail,
              ~toggle_tail=inject(Globals(Set(TailProbe))),
              editor,
            ),
          );
        | Some({ kind: Code(_) | Drv(_), _ })
        | None => None
        }
      | Config(_)
      | Tutorial(_)
      | Exercises(_) => None
      };
    let bottom_bar = CursorInspector.view(~globals, ~dynamics?, cursor);

    /* Both panels use the same collection for the current slide. */
    let problem_collection =
      Haz3lcore.ProblemCollection.make(
        ~display_warnings=
          Language.CoreSettings.showing_warnings(globals.settings.core),
        List.map(
          ~f=
            ((label, cells: list(CellEditor.Model.t))) =>
              Haz3lcore.ProblemCollection.{
                label,
                sources:
                  List.map(
                    ~f=
                      (cell: CellEditor.Model.t) =>
                        Haz3lcore.ProblemCollection.{
                          statics: cell.editor.statics,
                          runtime_errors:
                            EvalResult.Model.runtime_errors(cell.result),
                          syntax: cell.editor.editor.syntax,
                        },
                    cells,
                  ),
              },
          Update.get_problem_editors(model),
        ),
      );
    let outline =
      switch (Editors.Model.code_slide(editors)) {
      | None => Node.none
      | Some({ editor, outline, _ }) =>
        let enter = action =>
          Effect.Many([
            inject(MakeActive(Scratch(Cell(MainEditor)))),
            inject(Editors(Scratch(Stack(action)))),
          ]);
        OutlineControl.view(
          ~globals,
          ~problems=problem_collection,
          ~zoom=id => enter(Zoom(id)),
          ~open_cell=id => enter(Open(id)),
          ~toggle=id => inject(Editors(Scratch(FoldOutline(id)))),
          editor,
          outline,
        );
      };
    let tutorial_reference = Model.tutorial_reference_of(editors);
    let sidebar =
      Sidebar.view(
        ~globals,
        ~explain_this_inject=
          (action: ExplainThisUpdate.update) => inject(ExplainThis(action)),
        ~explainThisModel,
        ~editors_inject=(a: Editors.Update.t) => inject(Editors(a)),
        ~editors,
        ~selection=model.selection,
        ~editor=Update.get_editor(model),
        ~problem_collection,
        ~signal=
          fun
          | MakeActive(s: Selection.t) => inject(MakeActive(s)),
        ~log_model,
        ~log_count,
        ~cursor,
        ~tutorial_reference,
      );
    let editors_view =
      Editors.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(selection) => inject(MakeActive(selection)),
        ~inject=a => inject(Editors(a)),
        ~inject_explainthis=a => inject(ExplainThis(a)),
        ~selection=Some(selection),
        model.editors,
      );

    /* Closure cursor bar - shows call stack breadcrumbs when probes are active */
    let current_editor = Update.get_editor(model);
    let indicated_id =
      Haz3lcore.Indicated.index(current_editor.editor.state.zipper);
    let closure_cursor_bar =
      SampleFocusBar.view(
        ~globals,
        ~scoped=Option.is_some(Editors.Model.active_cell(editors)),
        ~refractors=current_editor.editor.state.zipper.refractors,
        ~info_map=current_editor.statics.info_map,
        ~indicated_id,
      );

    let on_scroll = (evt: Js.t(Dom_html.event)) =>
      Option.value_map(
        follow(~scrolled=?Js.Opt.to_option(evt##.currentTarget), model),
        ~default=Effect.Ignore,
        ~f=inject,
      );

    let contents = [
      FontSpecimen.view,
      top_bar(~globals, ~inject, ~editors),
      closure_cursor_bar,
      div(
        ~attrs=[
          Attr.id("main"),
          Attr.classes(
            [Editors.Model.mode_string(editors)]
            @ Editors.Model.extra_main_classes(editors),
          ),
          Attr.on_scroll_js_of_ocaml(on_scroll),
        ],
        editors_view,
      ),
      outline,
      sidebar,
      bottom_bar,
      div(
        ~attrs=[Attr.id("copy-toast"), Attr.create("role", "status")],
        [],
      ),
      ContextInspector.view(~globals, cursor.info),
    ];
    /* The fixed page is its own stacking context. A preview inside it
       would receive neither clicks nor scrolls through the palette. */
    [
      div(~attrs=[Attr.id("page-layout")], contents),
      HoverRuleSpec.view(~globals),
    ];
  };

  let view =
      (
        ~log_model,
        ~get_log_and,
        ~inject: Update.t => Ui_effect.t(unit),
        model: Model.t,
      ) => {
    ProjectorView.ViewCache.new_frame();
    /* projector views can only dispatch external_actions, so toggles that
     * update global Settings call out through these refs */
    Haz3lcore.ProbeProj.Settings.on_sticky_toggle :=
      (() => inject(Globals(Set(SampleStickyInPlace))));
    OpenMenu.redraw := (() => inject(Globals(Redraw)));
    let cursor =
      Selection.get_cursor_info(~inject, ~selection=model.selection, model);
    NinjaKeys.initialize(
      ~overrides=model.globals.settings.shortcut_overrides,
      cursor.contextual_actions,
    );
    /* incr_dom makes the root focusable. Keep the focus target and its
       keyboard handlers together, outside the fixed grid. */
    div(
      ~attrs=[Attr.id("page"), ...handlers(~inject, model)],
      main_view(~log_model, ~get_log_and, ~cursor, ~inject, model),
    );
  };
};
