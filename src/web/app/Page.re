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
    action_explorer: ActionExplorer.Model.t,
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
      action_explorer: ActionExplorer.Model.init,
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
      action_explorer: ActionExplorer.Model.init,
    };
  };

  let save = (m: Model.t): unit => {
    Editors.Store.save(
      ~instructor_mode=m.globals.settings.instructor_mode,
      m.editors,
    );
    Globals.Model.save(m.globals);
    ExplainThisModel.Store.save(m.explain_this);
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
    | Tutorial(m) =>
      List.nth_exn(m.exercises, m.current).cells.user_impl.editor
    | Exercises(m) => ExercisesMode.Model.get_editor(m)
    | Config(m) => (List.nth_exn(m.configs, m.current) |> snd).editor
    };
  };

  /* Editors feeding the Problems sidebar, paired with display labels.
     `None` labels indicate no section header. */
  let get_problem_editors =
      (model: Model.t): list((option(string), list(CodeEditable.Model.t))) => {
    let scratchpad_editors =
        (m: ScratchMode.Model.t)
        : list((option(string), list(CodeEditable.Model.t))) => {
      let sp = List.nth_exn(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({ editor, _ }) => [(None, [editor.editor])]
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
        (
          None,
          [List.nth_exn(m.exercises, m.current).cells.user_impl.editor],
        ),
      ]
    | Exercises(m) =>
      ExercisesMode.Model.get_problem_editors(
        ~instructor_mode=model.globals.settings.instructor_mode,
        m,
      )
    | Config(m) => [
        (None, [(List.nth_exn(m.configs, m.current) |> snd).editor]),
      ]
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
    | ActionExplorer(ActionExplorer.Update.t)
    | MakeActive(selection)
    | Benchmark(benchmark_action)
    | Refresh
    | Start
    | Save;

  let equal = phys_equal;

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
        let* editors =
          Editors.Update.update(
            ~globals,
            ~schedule_action=a => schedule_action(Editors(a)),
            ~schedule_global=a => schedule_action(Globals(a)),
            action,
            model.editors,
          );
        /* The jump moves the model selection to the target cell but not DOM
           focus (which stays on the clicked sidebar row). Schedule a focus
           of the now-active cell after render so the editor receives
           keystrokes and the caret (gated on :focus) shows there. */
        Haz3lcore.FocusEffect.schedule_cell();
        {
          ...model,
          editors,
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
      {
        ...model,
        globals: {
          ...model.globals,
          font_metrics: fm,
        },
      }
      |> Updated.return_quiet(~scroll=IfCaretVisible)
    | Set(action) =>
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
        let* editors =
          Editors.Update.update(
            ~globals,
            ~schedule_action=a => schedule_action(Editors(a)),
            ~schedule_global=a => schedule_action(Globals(a)),
            action,
            model.editors,
          );
        /* DOM focus stays on the clicked link; return it to the editor */
        Haz3lcore.FocusEffect.schedule_editor();
        {
          ...model,
          editors,
        };
      };
    | InitImportAll(file) =>
      JsUtil.read_file(file, data =>
        schedule_action(Globals(FinishImportAll(data)))
      );
      model |> return_quiet;
    | SetMetaDown(meta_down) =>
      Bool.equal(model.globals.meta_down, meta_down)
        ? model |> return_quiet
        : {
            ...model,
            globals: {
              ...model.globals,
              meta_down,
            },
          }
          |> return_quiet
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
    | FinishImportAll(None) => model |> return_quiet
    | FinishImportAll(Some(data)) =>
      Export.import_all(
        ~import_log,
        data,
        ~exercise_specs=ExerciseSettings.exercises,
        ~tutorial_specs=TutorialSettings.lessons,
      );
      /* the imported color scheme: the theme is applied at startup, not
         by whichever mode is open */
      ConfigurationMode.apply_theme_at_startup();
      Store.load() |> return;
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

  /* Action Explorer helpers */
  let resolve_action_explorer_path =
      (path: string, model: Model.t): list(Haz3lcore.Id.t) =>
    if (String.length(String.strip(path)) == 0) {
      [];
    } else {
      let editor = get_editor(model);
      let zipper = editor.editor.state.zipper;
      let info_map =
        Language.(
          fst(
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Operators.default_mode)),
              Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term,
            ),
          )
        );
      switch (Haz3lcore.HighLevelNodeMap.build(zipper, info_map)) {
      | None => []
      | Some(node_map) =>
        switch (Haz3lcore.HighLevelNodeMap.path_to_id_opt(node_map, path)) {
        | Some(id) => [id]
        | None => []
        }
      };
    };

  let execute_action_explorer =
      (model: Model.t): result(Editors.Model.t, string) =>
    switch (ActionExplorer.Model.to_structural_action(model.action_explorer)) {
    | None => Error("No action configured.")
    | Some(a) =>
      let code_ed: CodeEditable.Model.t = get_editor(model);
      let z = code_ed.editor.state.zipper;
      let syntax = Haz3lcore.CachedSyntax.init(z);
      switch (Haz3lcore.CompositionGo.Public.go(~syntax, ~z, ~a)) {
      | Ok(new_zipper) =>
        /* Rebuild CodeEditable.Model.t with new zipper */
        let new_code_ed: CodeEditable.Model.t = {
          ...code_ed,
          editor: {
            ...code_ed.editor,
            state: {
              ...code_ed.editor.state,
              zipper: new_zipper,
            },
          },
        };
        /* TODO: stubbed — see merge brief.
           The dev branch reshaped Scratchpad.t: `{ name; kind = Code({editor; agent}) | Drv(_) }`.
           Updating the inner CodeEditable.Model.t requires unwrapping
           through `kind = Code(code)` and `code.editor: CellEditor.Model.t`.
           Drv scratchpads are not handled here. */
        let update_pad =
            (s: ScratchMode.Scratchpad.t): ScratchMode.Scratchpad.t =>
          switch (s.kind) {
          | Code(code) => {
              ...s,
              kind:
                Code({
                  ...code,
                  editor: {
                    ...code.editor,
                    editor: new_code_ed,
                  },
                }),
            }
          | Drv(_) => s
          };
        switch (model.editors) {
        | Scratch(m) =>
          let scratchpads =
            List.mapi(
              ~f=
                (i, s: ScratchMode.Scratchpad.t) =>
                  i == m.current ? update_pad(s) : s,
              m.scratchpads,
            );
          Ok(
            Editors.Model.Scratch({
              ...m,
              scratchpads,
            }),
          );
        | Documentation(m) =>
          let scratchpads =
            List.mapi(
              ~f=
                (i, s: ScratchMode.Scratchpad.t) =>
                  i == m.current ? update_pad(s) : s,
              m.scratchpads,
            );
          Ok(
            Documentation({
              ...m,
              scratchpads,
            }),
          );
        | _ =>
          Error(
            "Action Explorer only supported in Scratch/Documentation modes.",
          )
        };
      | Error(failure) => Error(Haz3lcore.Action.Failure.show(failure))
      };
    };

  let execute_read_action =
      (model: Model.t): result((string, list(Haz3lcore.Id.t)), string) =>
    switch (ActionExplorer.Model.to_read_action(model.action_explorer)) {
    | None => Error("No read action configured.")
    | Some(read_action) =>
      let code_ed: CodeEditable.Model.t = get_editor(model);
      let z = code_ed.editor.state.zipper;
      switch (read_action) {
      | Select(selector_str) =>
        /* Run selector query directly to get both text and IDs */
        let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        switch (Haz3lcore.Selector.query(selector_str, term)) {
        | [] => Error("No match for selector: " ++ selector_str)
        | matches =>
          let ids =
            List.map(
              ~f=(m: Haz3lcore.Selector.match_result) => m.focused_id,
              matches,
            );
          let results = List.map(~f=Haz3lcore.Selector.print_match, matches);
          Ok((String.concat(~sep="\n", results), ids));
        };
      | GetCanonical(selector_str)
      | SelectorGetStatics(selector_str)
      | SelectorGetContext(selector_str) =>
        /* Run via read_dispatch, then resolve selector for highlighting */
        let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        switch (
          Haz3lcore.CompositionGo.Public.read_dispatch(
            ~action=read_action,
            ~z,
          )
        ) {
        | Ok(result_text) =>
          let ids =
            try(
              Haz3lcore.Selector.query(selector_str, term)
              |> List.map(~f=(m: Haz3lcore.Selector.match_result) =>
                   m.focused_id
                 )
            ) {
            | _ => []
            };
          Ok((result_text, ids));
        | Error(failure) => Error(Haz3lcore.Action.Failure.show(failure))
        };
      | _ =>
        switch (
          Haz3lcore.CompositionGo.Public.read_dispatch(
            ~action=read_action,
            ~z,
          )
        ) {
        | Ok(result_text) =>
          /* Resolve the path for highlighting via HighLevelNodeMap */
          let ids =
            resolve_action_explorer_path(model.action_explorer.path, model);
          Ok((result_text, ids));
        | Error(failure) => Error(Haz3lcore.Action.Failure.show(failure))
        }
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
      {
        ...model,
        editors,
        globals,
      };
    | ExplainThis(action) =>
      let* explain_this =
        ExplainThisUpdate.set_update(model.explain_this, action);
      {
        ...model,
        explain_this,
      };
    | ActionExplorer(Execute) =>
      switch (model.action_explorer.action_kind) {
      | Read
      | SelectorRead =>
        switch (execute_read_action(model)) {
        | Ok((result_text, ids)) =>
          {
            ...model,
            action_explorer: {
              ...model.action_explorer,
              result_msg: Some(result_text),
              highlight_ids: ids,
            },
            globals: {
              ...model.globals,
              action_highlights: ids,
            },
          }
          |> Updated.return(~is_edit=false, ~scroll=Never)
        | Error(msg) =>
          {
            ...model,
            action_explorer: {
              ...model.action_explorer,
              result_msg: Some(msg),
            },
          }
          |> Updated.return(~is_edit=false, ~scroll=Never)
        }
      | _ =>
        switch (execute_action_explorer(model)) {
        | Ok(editors) =>
          let ae = {
            ...model.action_explorer,
            result_msg: Some("Action applied successfully."),
            highlight_ids: [],
          };
          {
            ...model,
            editors,
            action_explorer: ae,
            globals: {
              ...model.globals,
              action_highlights: [],
            },
          }
          |> Updated.return(~is_edit=true);
        | Error(msg) =>
          {
            ...model,
            action_explorer: {
              ...model.action_explorer,
              result_msg: Some(msg),
            },
          }
          |> Updated.return(~is_edit=false, ~scroll=Never)
        }
      }
    | ActionExplorer(SetPath(path) as action) =>
      let ae =
        ActionExplorer.Update.update(~action, ~model=model.action_explorer);
      let ids = resolve_action_explorer_path(path, model);
      {
        ...model,
        action_explorer: {
          ...ae,
          highlight_ids: ids,
        },
        globals: {
          ...model.globals,
          action_highlights: ids,
        },
      }
      |> Updated.return(~is_edit=false, ~scroll=Never, ~historic=false);
    | ActionExplorer(SetSelector(selector) as action) =>
      let ae =
        ActionExplorer.Update.update(~action, ~model=model.action_explorer);
      /* Live-resolve selector for highlighting */
      let ids =
        if (String.length(String.strip(selector)) > 0) {
          let editor = get_editor(model);
          let z = editor.editor.state.zipper;
          let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
          try(
            Haz3lcore.Selector.query(selector, term)
            |> List.map(~f=(m: Haz3lcore.Selector.match_result) =>
                 m.focused_id
               )
          ) {
          | _ => []
          };
        } else {
          [];
        };
      {
        ...model,
        action_explorer: {
          ...ae,
          highlight_ids: ids,
        },
        globals: {
          ...model.globals,
          action_highlights: ids,
        },
      }
      |> Updated.return(~is_edit=false, ~scroll=Never, ~historic=false);
    | ActionExplorer(action) =>
      let ae =
        ActionExplorer.Update.update(~action, ~model=model.action_explorer);
      {
        ...model,
        action_explorer: ae,
      }
      |> Updated.return(~is_edit=false, ~scroll=Never, ~historic=false);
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
    /* The selection is held apart from the editors it points into, so any
       edit or slide switch may strand it. */
    let model = {
      ...model,
      selection:
        Editors.Selection.clamp(~selection=model.selection, model.editors),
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
        Editors.Update.calculate(
          ~settings=
            dynamics
              ? model.globals.settings.core
              : {
                ...model.globals.settings.core,
                dynamics: false,
              },
          ~autoprobe_mode=model.globals.settings.autoprobe_mode,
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

module View = {
  let handlers = (~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    let handle_key_event = (key: Key.t): Effect.t(unit) => {
      let meta_down = key.meta == Down;
      let meta_effects =
        Bool.equal(model.globals.meta_down, meta_down)
          ? [] : [inject(Globals(SetMetaDown(meta_down)))];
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
      Attr.on_blur_js_of_ocaml(_ =>
        model.globals.meta_down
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

  let main_view =
      (
        ~get_log_and: (string => unit) => unit,
        ~log_model,
        ~inject: Update.t => Ui_effect.t(unit),
        ~cursor: Cursor.cursor(Editors.Update.t),
        { globals, editors, explain_this: explainThisModel, selection, _ } as model: Model.t,
      ) => {
    let log_count = LogCount.get();
    let globals = {
      ...globals,
      inject_global: x => inject(Globals(x)),
      get_log_and,
      get_log_count: _ =>
        failwith("get_log_count is deprecated, use Log.get_count_sync"),
      export_all: Export.export_all,
    };
    let bottom_bar = CursorInspector.view(~globals, cursor);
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
        ~problem_editors=Update.get_problem_editors(model),
        ~signal=
          fun
          | MakeActive(s: Selection.t) => inject(MakeActive(s)),
        ~log_model,
        ~log_count,
        ~cursor,
        ~tutorial_reference,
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
      Editors.View.view(
        ~globals=editors_globals,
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
        ~refractors=current_editor.editor.state.zipper.refractors,
        ~info_map=current_editor.statics.info_map,
        ~indicated_id,
      );

    /* Cull only in auto-probe mode (hundreds of probe views) and only for
     * single-code-editor modes. Measured against the editor's own container so
     * it's correct whether the editor fills #main or sits below prompt cells. */
    let on_scroll = (_evt: Js.t(Dom_html.event)) => {
      let culling_enabled =
        Editors.Model.supports_viewport_culling(editors)
        && globals.settings.autoprobe_mode != Haz3lcore.AutoProbe.Off;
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

    let action_explorer_bar =
      globals.settings.show_action_explorer
        ? [
          ActionExplorer.View.view(
            ~inject=a => inject(ActionExplorer(a)),
            model.action_explorer,
          ),
        ]
        : [];

    [top_bar(~globals, ~inject, ~editors)]
    @ action_explorer_bar
    @ [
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
      sidebar,
      bottom_bar,
      ContextInspector.view(~globals, cursor.info),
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
      Selection.get_cursor_info(~inject, ~selection=model.selection, model);
    NinjaKeys.initialize(
      ~overrides=model.globals.settings.shortcut_overrides,
      cursor.contextual_actions,
    );
    div(
      ~attrs=[Attr.id("page"), ...handlers(~inject, model)],
      [FontSpecimen.view]
      @ main_view(~log_model, ~get_log_and, ~cursor, ~inject, model),
    );
  };
};
