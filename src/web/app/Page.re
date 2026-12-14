open Js_of_ocaml;
open Virtual_dom.Vdom;
open Node;
open Util;

/* The top-level UI component of Hazel */

/* This file follows conventions in [docs/ui-architecture.md] */

[@deriving (show({with_path: false}), sexp, yojson)]
type selection = Editors.Selection.t;

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    globals: Globals.Model.t,
    editors: Editors.Model.t,
    explain_this: ExplainThisModel.t,
    selection,
  };

  let equal = (===);

  let reset = (~font_metrics=?, ()) => {
    let globals = Globals.Model.init(~font_metrics?, ());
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

  let save = (m: Model.t): unit => {
    Editors.Store.save(
      ~instructor_mode=m.globals.settings.instructor_mode,
      m.editors,
    );
    /* (^report(51)) timed for the check, with ScratchPersist's parts */
    Util.BenchMarks.time("save: the settings", () =>
      Globals.Model.save(m.globals)
    );
    Util.BenchMarks.time("save: explain this", () =>
      ExplainThisModel.Store.save(m.explain_this)
    );
  };
};

/* undo and redo restore programs; what each slide shows stays, and so do
   its editors' incremental caches, which hit for what the step didn't
   change (snapshots drop theirs: History.compact), and their statics and
   runs, shown until the typing debounce analyzes the restored program */
let carry_over = (~from: Model.t, m: Model.t): Model.t => {
  let carry = (a, b) =>
    ScratchMode.Model.with_views_of(~from=a, b)
    |> ScratchMode.Model.with_caches_of(~from=a);
  switch (from.editors, m.editors) {
  | (Scratch(a), Scratch(b)) => {
      ...m,
      editors: Scratch(carry(a, b)),
    }
  | (Documentation(a), Documentation(b)) => {
      ...m,
      editors: Documentation(carry(a, b)),
    }
  | _ => m
  };
};

module Update = {
  open Updated;

  let get_editor = (model: Model.t): CodeEditable.Model.t => {
    let get_scratchpad_editor = (m: ScratchMode.Model.t) => {
      let sp = List.nth(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({program: Whole(editor), _}) => editor.editor
      /* divided: the cell with the caret */
      | Code({program: Divided(d), _}) => Divided.active_editor(d).editor
      /* For Drv scratch slides, expose the Setup editor so the sidebar's
         problem panel reflects errors from Setup only and ignores problems
         inside the derivation trees themselves. */
      | Drv(dm) => dm.cells.setup.editor
      };
    };
    switch (model.editors) {
    | Scratch(m) => get_scratchpad_editor(m)
    | Documentation(m) => get_scratchpad_editor(m)
    | Tutorial(m) => List.nth(m.exercises, m.current).cells.user_impl.editor
    | Exercises(m) => ExercisesMode.Model.get_editor(m)
    | Config(m) => (List.nth(m.configs, m.current) |> snd).editor
    };
  };

  /* Editors feeding the Problems sidebar, paired with display labels.
     `None` labels indicate no section header. */
  let get_problem_editors =
      (model: Model.t): list((option(string), list(CodeEditable.Model.t))) => {
    let scratchpad_editors =
        (m: ScratchMode.Model.t)
        : list((option(string), list(CodeEditable.Model.t))) => {
      let sp = List.nth(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({program: Whole(editor), _}) => [(None, [editor.editor])]
      | Code({program: Divided(d), _}) =>
        /* open cells report their own problems */
        let cells = Divided.cells(d);
        let stack: list((option(string), list(CodeEditable.Model.t))) =
          List.map(
            (e: ScratchCell.t) =>
              (
                Some(
                  Option.value(ScratchCell.header_name(e), ~default="cell"),
                ),
                /* header too: binder and signature errors live there.
                   a ⇒ or `;` cell shows none, and its empty one is a hole */
                (
                  switch (e.e_kind) {
                  | Def(_)
                  | Members => [e.e_header.editor]
                  | Headless(_)
                  | Run(_) => []
                  }
                )
                @ [e.e_body.editor],
              ),
            cells,
          );
        /* cells first: the panel dedups by id, so a problem shows in its
           cell and "elsewhere" gets the rest */
        stack @ [(Some("elsewhere"), [Divided.outside_editor(d)])];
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
        (None, [List.nth(m.exercises, m.current).cells.user_impl.editor]),
      ]
    | Exercises(m) =>
      ExercisesMode.Model.get_problem_editors(
        ~instructor_mode=model.globals.settings.instructor_mode,
        m,
      )
    | Config(m) => [
        (None, [(List.nth(m.configs, m.current) |> snd).editor]),
      ]
    };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type benchmark_action =
    | Start
    | Finish;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Globals(Globals.Update.t)
    | Editors(Editors.Update.t)
    | ExplainThis(ExplainThisUpdate.update)
    | MakeActive(selection)
    | Benchmark(benchmark_action)
    | Refresh
    /* (^ticket(722)) a livelit's transient event: draw again, nothing else (AppBridge.livelit_repaint) */
    | LivelitRepaint
    | Start
    | Save;

  let equal = (===);

  /* a jump into a cell that isn't open, or to another cell's binder or
     function: the item opens now; once its cell is there, the follow-ups
     run in the pane holding the target (the caret's move, or the step
     into), which takes the focus */
  let jump_across = (~schedule_action, (ensure, selection, then_)) => {
    List.iter(a => schedule_action(Editors(a)), then_);
    Haz3lcore.FocusEffect.schedule_cell_top();
    (ensure, selection);
  };

  /* turning the program value on in a stack opens the ⇒ cell, where the
     value shows (the ⇓ button and the settings both come here) */
  let open_tail_cell = (editors: Editors.Model.t): option(Editors.Update.t) =>
    switch (editors) {
    | Scratch(m)
    | Documentation(m) =>
      switch (ScratchMode.Model.current_program(m)) {
      | Some(Divided(_) as p) =>
        Program.tail_row(p)
        |> Option.map(id =>
             Editors.Update.Scratch(Workspace(FocusEnsure(id)))
           )
      | _ => None
      }
    | Tutorial(_)
    | Exercises(_)
    | Config(_) => None
    };

  let update_global =
      (
        ~import_log,
        ~schedule_action: t => unit,
        ~globals: Globals.Model.t,
        action: Globals.Update.t,
        model: Model.t,
      ) => {
    // AppStore effect context: msgs re-enter through AppViewMsg; cmds run
    // through CmdRunner.
    let schedule_app_msg = (id, m) =>
      schedule_action(Globals(AppViewMsg(id, m)));
    let run_app_cmd = (ctx: Haz3lcore.CmdRunner.context, cmd) =>
      Bonsai.Effect.Expert.handle(Haz3lcore.CmdRunner.run(ctx, cmd));
    /* The store is an input to projector views that their memo cache can't
       see (ProjectorView.ViewCache); the counter is how it participates. */
    let with_apps = (model: Model.t, apps): Model.t => {
      Haz3lcore.AppBridge.bump();
      {
        ...model,
        globals: {
          ...model.globals,
          apps,
        },
      };
    };
    switch (action) {
    /* Measuring the font happens at load, again when web fonts settle (the
       #font-specimen size observer), and on zoom, none of which is the user
       moving the caret. New metrics move the caret, so keep it in view if it
       was; but a caret the user has scrolled away from stays where it is
       (an unconditional scroll here jumped the view back to it, and a click
       aimed below landed on something else). */
    /* (^ticket(1018)) the same metrics again (as measured before the first
       frame, Main.measure_font_metrics): the model as it is, so the code
       views, which compare metrics by identity, are kept */
    | SetFontMetrics(fm) when fm == model.globals.font_metrics =>
      model |> Updated.return_quiet
    | SetFontMetrics(fm) =>
      {
        ...model,
        globals: {
          ...model.globals,
          font_metrics: fm,
        },
      }
      |> Updated.return_quiet(~scroll=IfCaretVisible)
    | Set(action) =>
      let* settings =
        Settings.Update.update(~action, ~settings=model.globals.settings);
      switch (action) {
      | TailProbe when settings.tail_probe =>
        Option.iter(
          a => schedule_action(Editors(a)),
          open_tail_cell(model.editors),
        )
      | _ => ()
      };
      {
        ...model,
        globals: {
          ...model.globals,
          settings,
          visible_rows:
            Globals.VisibleRows.tracked(settings)
              ? model.globals.visible_rows : None,
        },
      };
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
    | JumpToTile(id) =>
      switch (Editors.Selection.closed_jump(id, model.editors)) {
      | Some(across) =>
        let (ensure, selection) = jump_across(~schedule_action, across);
        let* editors =
          Editors.Update.update(
            ~globals,
            ~schedule_action=a => schedule_action(Editors(a)),
            ~schedule_global=a => schedule_action(Globals(a)),
            ensure,
            model.editors,
          );
        {
          ...model,
          editors,
          selection,
        };
      | None =>
        let jump =
          Editors.Selection.jump_to_tile(
            ~settings=model.globals.settings,
            id,
            model.editors,
          );
        switch (jump) {
        | None => model |> Updated.raise_invalid_action
        | Some((action, selection)) =>
          let* editors =
            Editors.Update.update(
              ~globals,
              ~schedule_action=a => schedule_action(Editors(a)),
              ~schedule_global=a => schedule_action(Globals(a)),
              action,
              model.editors,
            );
          /* the jump moves the selection, not DOM focus: focus the cell
             after render so it takes keys and shows the caret (gated on
             :focus), unless the jump came from the outline; a target out
             of view comes near the top */
          Haz3lcore.FocusEffect.schedule_cell_caret_top();
          {
            ...model,
            editors,
            selection,
          };
        };
      }
    | InitImportAll(file) =>
      JsUtil.read_file(file, data =>
        schedule_action(Globals(FinishImportAll(data)))
      );
      model |> return_quiet;
    | SetMetaDown(meta_down) =>
      model.globals.meta_down == meta_down
        ? model |> return_quiet
        : {
            ...model,
            globals: {
              ...model.globals,
              meta_down,
            },
          }
          |> return_quiet
    | UpdateDrawerWidth(cols) =>
      Haz3lcore.ProbeProj.Settings.set_drawer_width(cols);
      model |> Updated.return_quiet(~recalculate=true);
    | RelayoutDrawers => model |> Updated.return_quiet(~recalculate=true)
    | SetSettingsFilter(settings_filter) =>
      {
        ...model,
        globals: {
          ...model.globals,
          settings_filter,
        },
      }
      |> return_quiet
    | UpdateVisibleRows(visible_rows) =>
      {
        ...model,
        globals: {
          ...model.globals,
          visible_rows: Some(visible_rows),
        },
      }
      |> return_quiet
    | AppViewMsg(id, msg) =>
      model
      |> with_apps(
           _,
           AppStore.dispatch(
             ~schedule_msg=schedule_app_msg,
             ~run_cmd=run_app_cmd,
             id,
             msg,
             model.globals.apps,
           ),
         )
      |> return_quiet
    /* Init doubles as rebind: memos re-derive from the incoming closures;
       the model survives when the new view accepts it (live-edit keeps app
       state). See AppStore.init. */
    | InitAppView(id, source_result, init_model, update_fn, view_fn, subs_fn) =>
      model
      |> with_apps(
           _,
           AppStore.init(
             ~schedule_msg=schedule_app_msg,
             id,
             ~source_result,
             ~init_model,
             ~update_fn,
             ~view_fn,
             ~subs_fn=Some(subs_fn),
             ~checkpoint=AppBridgeInstall.take_checkpoint(id),
             model.globals.apps,
           ),
         )
      |> return_quiet
    | ToggleContextUnfold(key) =>
      let unfolded = model.globals.context_unfolded;
      {
        ...model,
        globals: {
          ...model.globals,
          context_unfolded:
            List.mem(key, unfolded)
              ? List.filter(k => k != key, unfolded) : [key, ...unfolded],
        },
      }
      |> return_quiet;
    | SetContextMenu(context_menu) =>
      {
        ...model,
        globals: {
          ...model.globals,
          context_menu,
        },
      }
      |> return_quiet
    | FinishImportAll(None) => model |> return_quiet
    | FinishImportAll(Some(data)) =>
      Export.import_all(
        ~import_log,
        data,
        ~exercise_specs=ExerciseSettings.exercises,
        ~tutorial_specs=Lazy.force(TutorialSettings.lessons),
      );
      Store.load() |> return;
    | ExportForInit =>
      let (filename, contents) =
        switch (model.editors) {
        | Config(model) =>
          let (config_type, cell) = List.nth(model.configs, model.current);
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
          let current = List.nth(model.scratchpads, model.current);
          let (ext, contents) =
            switch (current.kind) {
            | Code({program, _}) =>
              /* Slides are text-backed: export the committed-.hz form
                 (marker-printed content + one final newline). */
              (
                ".hz",
                Haz3lcore.PersistentZipper.persist(
                  Program.whole(program).editor.editor.state.zipper,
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
              {eds: current.editors},
            );
          (filename, contents);
        | Exercises(model) =>
          let current = List.nth(model.exercises, model.current);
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
        let* editors =
          Editors.Update.update(
            ~globals=model.globals,
            ~schedule_action=a => schedule_action(Editors(a)),
            ~schedule_global=a => schedule_action(Globals(a)),
            action,
            model.editors,
          );
        {
          ...model,
          editors,
        };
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
      export_all: Export.export_all,
      get_log_and,
    };
    switch (action) {
    | Globals(action) =>
      update_global(~globals, ~import_log, ~schedule_action, action, model)
    | Editors(action) =>
      let (action, selection) =
        switch (Editors.Selection.stack_jump_override(action, model.editors)) {
        /* a stack cell's jump to a binder, or step into a function, in
           another definition */
        | Some(across) => jump_across(~schedule_action, across)
        | None =>
          /* an outline add selects and focuses the new cell (focus also
             scrolls it into view) */
          switch (
            Editors.Selection.stack_add_selection(action, model.editors)
          ) {
          | Some(s) =>
            Haz3lcore.FocusEffect.schedule_cell_top();
            (action, s);
          | None => (action, model.selection)
          }
        };
      let* editors =
        Editors.Update.update(
          ~globals,
          ~schedule_action=a => schedule_action(Editors(a)),
          ~schedule_global=a => schedule_action(Globals(a)),
          action,
          model.editors,
        );
      /* A different editor (mode/slide/exercise switch) invalidates the
       * culling range: stale bounds would hide its projectors until the next
       * scroll. Main.seed_visible_rows re-seeds where culling applies. */
      let globals =
        Editors.Model.editor_key(editors)
        != Editors.Model.editor_key(model.editors)
          ? {
            ...model.globals,
            visible_rows: None,
          }
          : model.globals;
      let selection =
        Editors.Selection.follow(~before=model.editors, selection, editors);
      {
        ...model,
        editors,
        globals,
        selection,
      };
    | ExplainThis(action) =>
      let* explain_this =
        ExplainThisUpdate.set_update(model.explain_this, action);
      {
        ...model,
        explain_this,
      };
    | MakeActive(selection) =>
      // TODO(gc): run AppStore.gc against the live syntax ids here once they
      // are cheap to obtain; nothing reclaims store entries today.
      {
        ...model,
        selection,
      }
      |> Updated.return(~is_edit=false, ~scroll=Never, ~historic=false)
    | Benchmark(Start) =>
      List.iter(a => schedule_action(Editors(a)), Benchmark.actions_1);
      schedule_action(Benchmark(Finish));
      Benchmark.start();
      model |> Updated.return_quiet;
    | Benchmark(Finish) =>
      Benchmark.finish();
      model |> Updated.return_quiet;
    | Refresh => model |> Updated.return_quiet(~recalculate=true)
    /* a new record, so the page's view runs again (Bonsai compares the model by ===); every editor in it the same,
       so their memos hold; Main.apply skips the calculate phase for it */
    | LivelitRepaint =>
      {
        ...model,
        selection: model.selection,
      }
      |> Updated.return_quiet
    | Start => model |> return(~historic=false) // Triggers recalculation at the start
    | Save =>
      print_endline("Saving...");
      Store.save(model);
      model |> return_quiet;
    };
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
        Editors.Update.calculate(
          ~settings=
            dynamics
              ? model.globals.settings
              : {
                ...model.globals.settings,
                core: {
                  ...model.globals.settings.core,
                  dynamics: false,
                },
              },
          ~schedule_action=a => schedule_action(Editors(a)),
          ~is_edited,
          model.editors,
        );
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
            ~selection=model.selection,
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
        Editors.Selection.get_derivation_info(
          ~selection=model.selection,
          editors,
        );
      let color_highlights =
        PerfMetrics.time_colors(() =>
          switch (derivation_info) {
          | Some(_) =>
            ExplainThis.get_color_map_deduction(
              ~globals=model.globals,
              ~explainThisModel=model.explain_this,
              derivation_info,
            )
          | None =>
            ExplainThis.get_color_map(
              ~globals=model.globals,
              ~explainThisModel=model.explain_this,
              cursor_info.info,
            )
          }
        );
      let globals = Globals.Update.calculate(color_highlights, model.globals);
      {
        ...model,
        globals,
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
       ]);
  };
};

/* Whether Cmd is held, for the Cmd-hover underline. Document capture sees
   every key first: the page's own listener misses keys a handler stops,
   like Cmd+C in the editor. A window blur ends it: the release happens
   elsewhere. */
module MetaListener = {
  /* bare Cmd only, so chords don't light the underline */
  let held = (~meta: bool, ~ctrl: bool, ~alt: bool, ~shift: bool): bool =>
    meta && !ctrl && !alt && !shift;

  let dispatch: ref(bool => unit) = ref(_ => ());
  let installed = ref(false);
  let state = ref(false);
  let set = (down: bool): unit =>
    if (down != state^) {
      state := down;
      dispatch^(down);
    };
  let on_key = (e: Js.t(Dom_html.keyboardEvent)): Js.t(bool) => {
    set(
      held(
        ~meta=Key.meta_held(e),
        ~ctrl=Key.ctrl_held(e),
        ~alt=Key.alt_held(e),
        ~shift=Key.shift_held(e),
      ),
    );
    Js._true;
  };
  let sync = (dispatch': bool => unit): unit => {
    dispatch := dispatch';
    if (! installed^) {
      installed := true;
      let listen = (target, event, f, capture) =>
        ignore(
          Dom_html.addEventListener(
            target,
            event,
            Dom_html.handler(f),
            Js.bool(capture),
          ),
        );
      listen(Dom_html.document, Dom_html.Event.keydown, on_key, true);
      listen(Dom_html.document, Dom_html.Event.keyup, on_key, true);
      /* the window's own blur only: in capture it'd see every element's */
      listen(
        Dom_html.window,
        Dom_html.Event.blur,
        _ => {
          set(false);
          Js._true;
        },
        false,
      );
    };
  };
};

/* (^report(51); Matthew, 2026-11-09: "it runs in its own thread,
   independent of anything else, and doesn't hold up anything. It's not
   incremental, it's just asynchronous", and "no memoization, but
   isolation, instead") The sidebar's outline is not built in the page's
   view. Each view leaves the outline it would build ([make]); it is built
   in a task of its own after the browser has painted, from the latest
   one, and the view draws the last outline built. When that is a new
   outline, the page is asked to draw again. A browser gives a page one
   thread for its DOM, so this is a task of that thread, not another
   thread: an input that comes while it runs waits for it, but no view
   and no paint does. (After a click on the Witch, build 12, the outline
   was built three times inside the page's views, 44 to 51 ms each.)
   [stale] says an action other than this redraw has come since the last
   build was asked for (Main.apply sets it); without it each build's
   redraw would ask for the next build, forever. An action that comes
   while a build waits asks for one more. A livelit's own redraw does not set it
   either: it changes nothing the outline reads. */
/* (Node has a None of its own, an empty node: hence Stdlib.Option.None) */
module OutlineAsync = {
  let shown: ref(option(Node.t)) = ref(Stdlib.Option.None);
  let latest: ref(option(unit => Node.t)) = ref(Stdlib.Option.None);
  let stale = ref(true);
  let scheduled = ref(false);
  let build = () => {
    scheduled := false;
    switch (latest^) {
    | None => ()
    | Some(make) =>
      latest := Stdlib.Option.None;
      let built = Util.BenchMarks.time("outline, on its own", make);
      /* (^report(51)) the outline's memo gives back the very node when
         nothing it shows has changed: then no redraw of the page */
      let changed =
        switch (shown^) {
        | Some(old) => old !== built
        | Stdlib.Option.None => true
        };
      shown := Some(built);
      if (changed) {
        switch (Haz3lcore.AppBridge.livelit_repaint^) {
        | Some(f) => Effect.Expert.handle_non_dom_event_exn(f())
        | None => ()
        };
      };
    };
  };
  /* the last outline built; [make] builds the next, after the paint, if
     an action has come since */
  let get = (make: unit => Node.t): Node.t => {
    latest := Some(make);
    if (stale^ && ! scheduled^) {
      stale := false;
      scheduled := true;
      ignore(
        Dom_html.window##requestAnimationFrame(
          Js.wrap_callback(_ => ignore(Dom_html.setTimeout(build, 0.))),
        ),
      );
    };
    switch (shown^) {
    | Some(n) => n
    | None => div([])
    };
  };
};

module View = {
  let handlers = (~inject: Update.t => Ui_effect.t(unit)) => {
    MetaListener.sync(down =>
      Bonsai.Effect.Expert.handle(inject(Globals(SetMetaDown(down))))
    );
    let handle_key_event = (key: Key.t): Effect.t(unit) => {
      /* Skip page-level shortcuts when the user is typing in a form
         element (e.g. an <input>/<textarea>/<select> rendered by a
         HazelDOM sidebar app). (dev's #2649 took out the clipboard shim,
         a textarea that needed page handling and was carved out here.) */
      let target_is_input =
        switch (key.target_tag) {
        | Some("INPUT" | "TEXTAREA" | "SELECT") => true
        | _ => false
        };
      /* Page-level keys only. Editor-specific keys are handled by
       * each editor's own Key.handler and won't bubble here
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
        | Some(action) when !target_is_input =>
          Many([Prevent_default, Stop_propagation, inject(action)])
        | _ => Ignore
        }
      );
    };
    [Key.listener(~f=handle_key_event)];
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

  let main_view =
      (
        ~get_log_and: (string => unit) => unit,
        ~log_model,
        ~inject: Update.t => Ui_effect.t(unit),
        ~cursor: Cursor.cursor(Editors.Update.t),
        {globals, editors, explain_this: explainThisModel, selection} as model: Model.t,
      ) => {
    let log_count = LogCount.get();
    let globals = {
      ...globals,
      inject_global: x => inject(Globals(x)),
      get_log_and,
      get_log_count: _ =>
        failwith("get_log_count is deprecated, use Log.get_count_sync"),
      export_all: Export.export_all,
      slide_name:
        switch (editors) {
        | Documentation(m) =>
          List.nth_opt(ScratchMode.Model.scratchpad_names(m), m.current)
        | _ => None
        },
    };
    /* Point the core-side app bridge at this frame's store + inject, so
       inline app projectors (HTMLProj) can reach the AppStore. */
    AppBridgeInstall.install(~globals);
    Haz3lcore.AppBridge.livelit_repaint := Some(() => inject(LivelitRepaint));
    /* the slide program's dynamics, at the inspector's right end */
    let dynamics =
      switch (editors) {
      | Scratch(m)
      | Documentation(m) when globals.settings.core.dynamics =>
        ScratchMode.Model.current_program(m)
        |> Option.map(p => {
             let tail = globals.settings.tail_probe;
             EvalResult.View.dynamics(
               ~tail,
               ~stopped=
                 tail
                 && EvalResult.Model.stopped(
                      ~tail=Program.tail_target(p),
                      Program.result(p),
                    )
                 != None,
               ~toggle_tail=inject(Globals(Set(TailProbe))),
               Program.result(p),
             );
           })
      | _ => None
      };
    let bottom_bar =
      Util.BenchMarks.time("view: bottom bar", () =>
        CursorInspector.view(~globals, ~dynamics?, cursor)
      );
    let tutorial_reference =
      switch (editors) {
      | Tutorial(t) =>
        TutorialReferencePanel.of_lesson(
          TutorialsMode.Model.get_current(t).editors,
        )
      | _ => None
      };
    let sidebar =
      Util.BenchMarks.time("view: sidebar", () =>
        Sidebar.view(
          ~globals,
          ~explain_this_inject=
            (action: ExplainThisUpdate.update) =>
              inject(ExplainThis(action)),
          ~explainThisModel,
          ~editors_inject=(a: Editors.Update.t) => inject(Editors(a)),
          ~editors,
          ~selection=model.selection,
          ~editor=Update.get_editor(model),
          ~problem_editors=Update.get_problem_editors(model),
          ~signal=
            fun
            | MakeActive(s: Selection.t) => inject(MakeActive(s)),
          ~log_model,
          ~log_count,
          ~cursor,
          ~tutorial_reference,
        )
      );
    /* culling bounds apply only where the mode supports them (one
       cull-scope cell); elsewhere every cell renders unculled */
    let editors_globals =
      Editors.Model.supports_viewport_culling(model.editors)
        ? globals
        : {
          ...globals,
          visible_rows: None,
        };
    let editors_view =
      Util.BenchMarks.time("view: editors", () =>
        Editors.View.view(
          ~globals=editors_globals,
          ~signal=
            fun
            | MakeActive(selection) => inject(MakeActive(selection)),
          ~inject=a => inject(Editors(a)),
          ~inject_explainthis=a => inject(ExplainThis(a)),
          ~selection=Some(selection),
          model.editors,
        )
      );

    /* Closure cursor bar - shows call stack breadcrumbs when probes are active */
    let current_editor = Update.get_editor(model);
    let deck: option(OutlineControl.deck) =
      switch (model.editors) {
      | Scratch(m) => Some(("scratch", m))
      | Documentation(m) => Some(("doc", m))
      | _ => None
      };
    /* (^report(51)) timed: after an edit on the Witch the main view spent
       7 to 10 ms between the editors and the sample focus bar with no mark
       (run 42818821410) */
    let outline_mark =
      Util.BenchMarks.time("view: outline mark", () =>
        OutlineControl.mark(~deck, ~zipper=current_editor.editor.state.zipper)
      );
    OutlineFollow.mark := outline_mark;
    let outline_marks =
      create(
        "style",
        switch (outline_mark) {
        | Some(k) => [text(OutlineFollow.css(k))]
        | None => []
        },
      );
    let outline =
      Util.BenchMarks.time("view: outline asked for", () =>
        OutlineAsync.get(() =>
          OutlineControl.view(
            ~arrows=globals.settings.outline_arrows,
            ~deck,
            ~statics=current_editor.statics,
            ~segment=
              Haz3lcore.CachedSyntax.segment(current_editor.editor.syntax),
            ~inject=a => inject(Editors(Scratch(Outline(a)))),
            ~inject_workspace=a => inject(Editors(Scratch(Workspace(a)))),
            ~jump=id => globals.inject_global(JumpToTile(id)),
            ~leave=Effect.of_sync_fun(() => JsUtil.focus_active_editor(), ()),
            ~statics_on=globals.settings.core.statics,
          )
        )
      );
    let indicated_id =
      Haz3lcore.Indicated.index(current_editor.editor.state.zipper);
    let closure_cursor_bar =
      Util.BenchMarks.time("view: sample focus bar", () =>
        SampleFocusBar.view(
          ~globals,
          ~refractors=current_editor.editor.state.zipper.refractors,
          ~info_map=current_editor.statics.info_map,
          ~indicated_id,
        )
      );

    /* Track the range only while something culls by it and only for
     * single-code-editor modes. Measured against the editor's own container so
     * it's correct whether the editor fills #main or sits below prompt cells. */
    let on_scroll = (_evt: Js.t(Dom_html.event)) => {
      let culling_enabled =
        Editors.Model.supports_viewport_culling(editors)
        && Globals.VisibleRows.tracked(globals.settings);
      if (!culling_enabled) {
        Effect.Ignore;
      } else {
        switch (JsUtil.code_viewport_geometry()) {
        | None => Effect.Ignore
        | Some((scroll_top, client_height)) =>
          let new_visible =
            Globals.VisibleRows.compute(
              ~scroll_top,
              ~client_height,
              ~row_height=globals.font_metrics.row_height,
              (),
            );
          Globals.VisibleRows.changed(globals.visible_rows, new_visible)
            ? inject(Globals(UpdateVisibleRows(new_visible)))
            : Effect.Ignore;
        };
      };
    };

    [
      top_bar(~globals, ~inject, ~editors),
      closure_cursor_bar,
      div(
        ~attrs=[
          Attr.id("main"),
          Attr.classes(
            [Editors.Model.mode_string(editors)]
            @ Editors.Model.extra_main_classes(editors),
          ),
          Attr.on_scroll(on_scroll),
        ],
        editors_view,
      ),
      sidebar,
      outline,
      outline_marks,
      bottom_bar,
      Util.BenchMarks.time("view: expanded inspector", () =>
        CursorInspector.expanded_view(~globals, cursor)
      ),
      Util.BenchMarks.time("view: context inspector", () =>
        ContextInspector.view(~globals, cursor.info)
      ),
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
    /* projector views can only dispatch external_actions, so toggles that
     * update global Settings call out through these refs */
    Haz3lcore.ProbeProj.Settings.on_sticky_toggle :=
      (() => inject(Globals(Set(SampleStickyInPlace))));
    let cursor =
      Util.BenchMarks.time("view: cursor info", () =>
        Selection.get_cursor_info(~inject, ~selection=model.selection, model)
      );
    Util.BenchMarks.time("view: ninja keys", () =>
      NinjaKeys.initialize(
        ~overrides=model.globals.settings.shortcut_overrides,
        cursor.contextual_actions,
      )
    );
    div(
      ~attrs=[Attr.id("page"), ...handlers(~inject)],
      [FontSpecimen.view]
      @ Util.BenchMarks.time("view: main view", () =>
          main_view(~log_model, ~get_log_and, ~cursor, ~inject, model)
        ),
    );
  };
};
