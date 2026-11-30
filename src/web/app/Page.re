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
    cursor_inspector: CursorInspector.Model.t,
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
      cursor_inspector: CursorInspector.Model.init,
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
      cursor_inspector: CursorInspector.Model.init,
      selection: Editors.Selection.default_selection(editors),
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
      let sp = List.nth(m.scratchpads, m.current);
      switch (sp.kind) {
      | Code({editor, _}) => editor.editor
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
    };
  };

  type code_sync_result = {
    code: CodeEditable.Model.t,
    changed: bool,
  };

  type editors_sync_result = {
    editors: Editors.Model.t,
    changed: bool,
    visited: bool,
  };

  let map_scratch_code_model =
      (
        f: CodeEditable.Model.t => code_sync_result,
        model: ScratchMode.Model.t,
      )
      : (ScratchMode.Model.t, bool, bool) => {
    let scratchpad = List.nth(model.scratchpads, model.current);
    switch (scratchpad.kind) {
    | ScratchMode.Scratchpad.Code({editor, agent}) =>
      let result = f(editor.editor);
      let editor = {
        ...editor,
        editor: result.code,
      };
      let scratchpad = {
        ...scratchpad,
        kind:
          ScratchMode.Scratchpad.Code({
            editor,
            agent,
          }),
      };
      (
        {
          ...model,
          scratchpads:
            ListUtil.put_nth(model.current, scratchpad, model.scratchpads),
        },
        result.changed,
        true,
      );
    | ScratchMode.Scratchpad.Drv(_) => (model, false, false)
    };
  };

  let map_active_code_model =
      (f: CodeEditable.Model.t => code_sync_result, editors: Editors.Model.t)
      : editors_sync_result => {
    switch (editors) {
    | Editors.Model.Scratch(model) =>
      let (model, changed, visited) = map_scratch_code_model(f, model);
      {
        editors: Editors.Model.Scratch(model),
        changed,
        visited,
      };
    | Editors.Model.Documentation(model) =>
      let (model, changed, visited) = map_scratch_code_model(f, model);
      {
        editors: Editors.Model.Documentation(model),
        changed,
        visited,
      };
    | Editors.Model.Tutorial(model) =>
      let exercise = List.nth(model.exercises, model.current);
      let cell = exercise.cells.user_impl;
      let result = f(cell.editor);
      let cell = {
        ...cell,
        editor: result.code,
      };
      let exercise = {
        ...exercise,
        editors:
          Tutorial.put_main_editor(
            ~selection=Tutorial.YourImpl,
            exercise.editors,
            result.code.editor,
          ),
        cells: Tutorial.put_stitched(Tutorial.YourImpl, exercise.cells, cell),
      };
      {
        editors:
          Editors.Model.Tutorial({
            ...model,
            exercises:
              ListUtil.put_nth(model.current, exercise, model.exercises),
          }),
        changed: result.changed,
        visited: true,
      };
    | Editors.Model.Exercises(model) =>
      let current = List.nth(model.exercises, model.current);
      switch (current) {
      | ExercisesMode.Model.Code(exercise) =>
        let cell = exercise.cells.user_impl;
        let result = f(cell.editor);
        let cell = {
          ...cell,
          editor: result.code,
        };
        let exercise = {
          ...exercise,
          editors:
            CodeExercise.put_main_editor(
              ~selection=CodeExercise.YourImpl,
              exercise.editors,
              result.code.editor,
            ),
          cells:
            CodeExercise.put_stitched(
              CodeExercise.YourImpl,
              exercise.cells,
              cell,
            ),
        };
        {
          editors:
            Editors.Model.Exercises({
              ...model,
              exercises:
                ListUtil.put_nth(
                  model.current,
                  ExercisesMode.Model.Code(exercise),
                  model.exercises,
                ),
            }),
          changed: result.changed,
          visited: true,
        };
      | ExercisesMode.Model.Derivation(exercise) =>
        let cell = exercise.cells.setup;
        let result = f(cell.editor);
        let cell = {
          ...cell,
          editor: result.code,
        };
        let exercise = {
          ...exercise,
          editors:
            DerivationExercise.put_main_editor(
              ~selection=DerivationExercise.Setup,
              exercise.editors,
              result.code.editor,
            ),
          cells:
            DerivationExercise.put_stitched(
              DerivationExercise.Setup,
              exercise.cells,
              cell,
            ),
        };
        {
          editors:
            Editors.Model.Exercises({
              ...model,
              exercises:
                ListUtil.put_nth(
                  model.current,
                  ExercisesMode.Model.Derivation(exercise),
                  model.exercises,
                ),
            }),
          changed: result.changed,
          visited: true,
        };
      | ExercisesMode.Model.Theorem(exercise) =>
        let cell = exercise.cells.theorem;
        let result = f(cell.editor);
        let cell = {
          ...cell,
          editor: result.code,
        };
        let exercise = {
          ...exercise,
          cells: {
            ...exercise.cells,
            theorem: cell,
          },
        };
        {
          editors:
            Editors.Model.Exercises({
              ...model,
              exercises:
                ListUtil.put_nth(
                  model.current,
                  ExercisesMode.Model.Theorem(exercise),
                  model.exercises,
                ),
            }),
          changed: result.changed,
          visited: true,
        };
      };
    };
  };

  let sync_explain_folds =
      (
        ~refresh_cursor_inspector=true,
        ~reslice: bool,
        ~cursor_info: option(Language.Info.t),
        ~previous_cursor_inspector: CursorInspector.Model.t,
        model: Model.t,
      )
      : (Model.t, bool) => {
    let cursor_inspector =
      if (refresh_cursor_inspector) {
        switch (cursor_info) {
        | Some(ci) =>
          CursorInspector.Model.refresh_for_info(ci, model.cursor_inspector)
        | None => CursorInspector.Model.init
        };
      } else {
        model.cursor_inspector;
      };
    if (!reslice
        || !CursorInspector.Model.has_active(previous_cursor_inspector)
        && !CursorInspector.Model.has_active(cursor_inspector)) {
      (
        {
          ...model,
          cursor_inspector,
        },
        false,
      );
    } else {
      let sync_code = (code: CodeEditable.Model.t): code_sync_result => {
        /* TODO: remember the folds applied by type slicing so this can
           preserve unrelated user folds instead of unfolding every fold. */
        let unfolded = CursorInspector.ProgramFolds.remove_all(code);
        let code = unfolded.model;
        let applied =
          CursorInspector.ProgramFolds.apply_type_slice(
            ~info_map=code.statics.info_map,
            ~fallback_ci=cursor_info,
            ~cursor_inspector,
            code,
          );
        {
          code: applied.model,
          changed: unfolded.changed || applied.changed,
        };
      };
      let result = map_active_code_model(sync_code, model.editors);
      (
        {
          ...model,
          editors: result.editors,
          cursor_inspector,
        },
        result.visited && result.changed,
      );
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
    | CursorInspector(CursorInspector.Update.t)
    | MakeActive(selection)
    | Benchmark(benchmark_action)
    | Refresh
    | Start
    | Save;

  let equal = (===);

  let update_global =
      (
        ~import_log,
        ~schedule_action: t => unit,
        ~globals: Globals.Model.t,
        action: Globals.Update.t,
        model: Model.t,
      ) => {
    switch (action) {
    | SetFontMetrics(fm) =>
      {
        ...model,
        globals: {
          ...model.globals,
          font_metrics: fm,
        },
      }
      |> Updated.return_quiet(~scroll_active=true)
    | Set(action) =>
      let* settings =
        Settings.Update.update(~action, ~settings=model.globals.settings);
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
      |> Updated.return(~scroll_active=false);
    | JumpToTile(id) =>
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
            action,
            model.editors,
          );
        {
          ...model,
          editors,
          selection,
        };
      };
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
      Store.load() |> return;
    | ExportForInit =>
      let (filename, contents) =
        switch (model.editors) {
        | Scratch(model)
        | Documentation(model) =>
          let current = List.nth(model.scratchpads, model.current);
          let filename =
            (current.name |> StringUtil.sanitize_filename) ++ ".ml";
          let contents =
            switch (current.kind) {
            | Code({editor, _}) =>
              let serialized =
                Haz3lcore.(
                  [%derive.show: (string, PersistentSegment.t)]((
                    current.name,
                    editor.editor.editor.state.zipper
                    |> PersistentSegment.persist,
                  ))
                );
              "let out : string * Haz3lcore.PersistentSegment.t = "
              ++ serialized;
            | Drv(m) => DerivationExercise.export_doc_slide_module(m.editors)
            };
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

  let update =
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
      let updated =
        update_global(~globals, ~import_log, ~schedule_action, action, model);
      let cursor_info =
        Editors.Selection.get_cursor_info(
          ~inject=_ => Ui_effect.Ignore,
          ~selection=updated.model.selection,
          updated.model.editors,
        );
      let (model, _folds_changed) =
        sync_explain_folds(
          ~reslice=false,
          ~cursor_info=cursor_info.info,
          ~previous_cursor_inspector=model.cursor_inspector,
          updated.model,
        );
      {
        ...updated,
        model,
        recalculate: updated.recalculate,
      };
    | Editors(action) =>
      let updated_editors =
        Editors.Update.update(
          ~globals,
          ~schedule_action=a => schedule_action(Editors(a)),
          action,
          model.editors,
        );
      /* Reset visible_rows when switching to modes without viewport culling,
       * otherwise stale culling bounds hide projectors incorrectly */
      let globals =
        switch (action) {
        | SwitchMode(Tutorial | Exercises) => {
            ...model.globals,
            visible_rows: None,
          }
        | _ => model.globals
        };
      let model = {
        ...model,
        editors: updated_editors.model,
        globals,
      };
      let cursor_info =
        Editors.Selection.get_cursor_info(
          ~inject=_ => Ui_effect.Ignore,
          ~selection=model.selection,
          model.editors,
        );
      let (model, _folds_changed) =
        sync_explain_folds(
          ~reslice=false,
          ~cursor_info=cursor_info.info,
          ~previous_cursor_inspector=model.cursor_inspector,
          model,
        );
      let model = {
        ...model,
        cursor_inspector:
          switch (action) {
          | Scratch(
              ScratchMode.Update.CellAction(
                CellEditor.Update.ResultAction(
                  EvalResult.Update.UpdateResult(_),
                ),
              ),
            ) =>
            model.cursor_inspector
          | _ => CursorInspector.Model.set_focus_main(model.cursor_inspector)
          },
      };
      {
        ...updated_editors,
        model,
        recalculate: updated_editors.recalculate,
      };
    | ExplainThis(action) =>
      let* explain_this =
        ExplainThisUpdate.set_update(model.explain_this, action);
      {
        ...model,
        explain_this,
      };
    | CursorInspector(action) =>
      let previous_cursor_inspector = model.cursor_inspector;
      let cursor_info =
        Editors.Selection.get_cursor_info(
          ~inject=_ => Ui_effect.Ignore,
          ~selection=model.selection,
          model.editors,
        );
      let editor = get_editor(model);
      let anchor_info =
        switch (
          action,
          CursorInspector.Model.anchor_id(model.cursor_inspector),
        ) {
        | (ExplainError, Some(id))
            when CursorInspector.Model.has_active(model.cursor_inspector) =>
          Language.Statics.Map.lookup(id, editor.statics.info_map)
        | _ => None
        };
      let toggle_info =
        switch (
          anchor_info,
          CursorInspector.selection_root_info(
            ~info_map=editor.statics.info_map,
            editor.editor.state.zipper,
          ),
        ) {
        | (Some(_) as ci, _)
        | (None, Some(_) as ci) => ci
        | (None, None) => cursor_info.info
        };
      let updated_cursor_inspector =
        CursorInspector.Update.update(
          ~settings=model.globals.settings,
          ~cursor_info=toggle_info,
          action,
          model.cursor_inspector,
        );
      let just_activated =
        !CursorInspector.Model.has_active(previous_cursor_inspector)
        && CursorInspector.Model.has_active(updated_cursor_inspector.model);
      let cursor_inspector = {
        ...updated_cursor_inspector.model,
        anchor_caret:
          just_activated
            ? CursorInspector.caret_anchor(editor.editor.state.zipper)
            : updated_cursor_inspector.model.anchor_caret,
      };
      let model = {
        ...model,
        cursor_inspector,
      };
      let (model, _folds_changed) =
        sync_explain_folds(
          ~refresh_cursor_inspector=false,
          ~reslice=true,
          ~cursor_info=toggle_info,
          ~previous_cursor_inspector,
          model,
        );
      if (CursorInspector.Model.has_active(previous_cursor_inspector)
          && !CursorInspector.Model.has_active(model.cursor_inspector)) {
        CodeWithStatics.StaticsDebounce.force_on_next := true;
      };
      {
        ...updated_cursor_inspector,
        model,
        recalculate: updated_cursor_inspector.recalculate,
      };
    | MakeActive(selection) =>
      {
        ...model,
        selection,
      }
      |> Updated.return(~is_edit=false, ~scroll_active=false)
    | Benchmark(Start) =>
      List.iter(a => schedule_action(Editors(a)), Benchmark.actions_1);
      schedule_action(Benchmark(Finish));
      Benchmark.start();
      model |> Updated.return_quiet;
    | Benchmark(Finish) =>
      Benchmark.finish();
      model |> Updated.return_quiet;
    | Refresh => model |> Updated.return_quiet(~recalculate=true)
    | Start => model |> return // Triggers recalculation at the start
    | Save =>
      print_endline("Saving...");
      Store.save(model);
      model |> return_quiet;
    };
  };

  let can_undo = (action: t) => {
    switch (action) {
    | Globals(action) => Globals.Update.can_undo(action)
    | Editors(action) => Editors.Update.can_undo(action)
    | ExplainThis(action) => ExplainThisUpdate.can_undo(action)
    | CursorInspector(action) => CursorInspector.Update.can_undo(action)
    | MakeActive(_)
    | Benchmark(_) => false
    | Refresh => false
    | Start => false
    | Save => false
    };
  };

  let calculate =
      (~schedule_action, ~is_edited, ~dynamics: bool, model: Model.t) => {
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
      Editors.Selection.get_cursor_info(
        ~inject=_ => Ui_effect.Ignore,
        ~selection=model.selection,
        editors,
      );
    let color_highlights =
      ExplainThis.get_color_map(
        ~globals=model.globals,
        ~explainThisModel=model.explain_this,
        cursor_info.info,
      );
    /* When the user's cursor is inside a derivation tree cell, the
       deduction-specific highlight map takes precedence over the generic
       ExplainThis one. We consult the live selection here (rather than
       Editors.Model.get_derivation_info, which reads the stale `model.pos`
       inside DerivationExerciseMode) so that focus on Prelude/Setup doesn't
       get misclassified as focus on the derivation. */
    let derivation_info =
      Editors.Selection.get_derivation_info(
        ~selection=model.selection,
        editors,
      );
    let color_highlights =
      switch (derivation_info) {
      | Some(_) =>
        ExplainThis.get_color_map_deduction(
          ~globals=model.globals,
          ~explainThisModel=model.explain_this,
          derivation_info,
        )
      | None => color_highlights
      };
    let code =
      get_editor({
        ...model,
        editors,
      });
    let color_highlights =
      switch (
        CursorInspector.SourcePick.colors(
          ~info_map=code.statics.info_map,
          ~root=CursorInspector.ProgramFolds.root_exp(code),
          ~ci=cursor_info.info,
          model.cursor_inspector,
        )
      ) {
      | [] => color_highlights
      | picks =>
        Some(
          List.fold_left(
            (map, (id, c)) => Util.Id.Map.add(id, c, map),
            Option.value(color_highlights, ~default=Util.Id.Map.empty),
            picks,
          ),
        )
      };
    let globals = Globals.Update.calculate(color_highlights, model.globals);
    {
      ...model,
      globals,
      editors,
    };
  };
};

module Selection = {
  open Cursor;

  type t = selection;
  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection: t, model: Model.t)
      : cursor(Editors.Update.t) => {
    let meta = Keyboard.meta();
    let mk = ContextualAction.mk;
    Editors.Selection.get_cursor_info(
      ~inject=a => inject(Editors(a)),
      ~selection,
      model.editors,
    )
    |> Cursor.with_actions([
         /* Undo / Redo */
         mk(
           ~mdIcon="undo",
           ~hotkey=meta ++ "+z",
           ~action=inject(Globals(Undo)),
           "Undo",
         ),
         mk(
           ~mdIcon="redo",
           ~hotkey=meta ++ "+shift+z",
           ~action=inject(Globals(Redo)),
           "Redo",
         ),
         /* Settings */
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Statics))),
           "Toggle Statics",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Assist))),
           "Toggle Completion",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(SecondaryIcons))),
           "Toggle Show Whitespace",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Benchmark))),
           "Toggle Print Benchmarks",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Dynamics))),
           "Toggle Dynamics",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Elaborate))),
           "Toggle Show Elaboration",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowFnBodies)))),
           "Toggle Show Function Bodies",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowCaseClauses)))),
           "Toggle Show Case Clauses",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowFixpoints)))),
           "Toggle Show fixpoints",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowAscriptionSteps)))),
           "Toggle Show Ascription Steps",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowLookups)))),
           "Toggle Show Lookup Steps",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowFilters)))),
           "Toggle Show Stepper Filters",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Evaluation(ShowHiddenSteps)))),
           "Toggle Show Hidden Steps",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(Sidebar(ToggleShow)))),
           "Toggle Show Sidebar",
         ),
         mk(
           ~section="Settings",
           ~mdIcon="tune",
           ~action=inject(Globals(Set(ExplainThis(ToggleShowFeedback)))),
           "Toggle Show Docs Feedback",
         ),
         /* Export / Diagnostics */
         mk(
           ~mdIcon="download",
           ~section="Export",
           ~action=inject(Globals(ExportForInit)),
           "Export For Init",
         ),
         mk(
           ~mdIcon="timer",
           ~section="Diagnostics",
           ~hotkey="F7",
           ~action=inject(Benchmark(Start)),
           "Run Benchmark",
         ),
       ]);
  };
};

module View = {
  let is_input_field = (elId: option(string)) => {
    switch (elId) {
    | Some("title-input-box")
    | Some("module-name-input")
    | Some("prompt-input-box")
    | Some("test-required-input")
    | Some("point-max-input")
    | Some("agent-api-key-input") => true
    | Some(id) when String.starts_with(~prefix="hint-input", id) => true
    | Some(id) when String.starts_with(~prefix="syntax-hint-input", id) =>
      true
    | Some(id) when String.starts_with(~prefix="impl-hint-input", id) => true
    | _ => false
    };
  };

  let selection_has_refractors =
      (
        refractors: Haz3lcore.Zipper.Refractor.t,
        selection: Haz3lcore.Segment.t,
      )
      : bool =>
    if (List.is_empty(refractors.manuals)) {
      false;
    } else {
      let ids = Haz3lcore.Segment.ids(selection);
      List.exists(
        id =>
          List.exists(((id2, _)) => Id.equal(id, id2), refractors.manuals),
        ids,
      );
    };

  let copy = (cursor: Cursor.cursor(Editors.Update.t)): unit => {
    let str = (cursor.selected_text |> Option.value(~default=() => ""))();
    let should_set =
      switch (cursor.editor, cursor.selection) {
      | (Some(editor), Some(selection)) =>
        /* If the selection contains refractors, we forgo the segment cache
         * for the sake of preserving refractors in the copy via expanding
         * their text invocation form, i.e. ^^refractor_name(<syntax>) */
        !selection_has_refractors(editor.state.zipper.refractors, selection)
      | _ => true
      };
    should_set
      ? Haz3lcore.Parser.set_segment_cache(cursor.selection, str) : ();
    JsUtil.copy(str);
  };

  let handlers =
      (
        ~inject: Update.t => Ui_effect.t(unit),
        ~cursor: Cursor.cursor(Editors.Update.t),
        model: Model.t,
      ) => {
    let handle_key_event = (key: Key.t): Effect.t(unit) => {
      let meta_down = key.meta == Down;
      let meta_effects =
        model.globals.meta_down == meta_down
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
      Attr.on_blur(_ => {
        JsUtil.focus_clipboard_shim();
        model.globals.meta_down
          ? Effect.Many([inject(Globals(SetMetaDown(false)))])
          : Effect.Ignore;
      }),
      Attr.on_focus(_ => {
        JsUtil.focus_clipboard_shim();
        Effect.Ignore;
      }),
      Attr.on_copy(evt => {
        let target = Js.Opt.to_option(evt##.target);
        switch (target) {
        | Some(el) =>
          let elId = Js.Opt.to_option(Js.Unsafe.coerce(el)##.id);
          if (is_input_field(elId)) {
            ();
          } else {
            let el = Js.Unsafe.coerce(el);
            if (JsUtil.has_ancestor_class(el, "system-message")
                || JsUtil.has_ancestor_class(el, "agent-message")) {
              ();
            } else {
              copy(cursor);
            };
          };
        | None => ()
        };
        Effect.Ignore;
      }),
      Attr.on_cut(evt => {
        let target = Js.Opt.to_option(evt##.target);
        switch (target) {
        | Some(el) =>
          let elId = Js.Opt.to_option(Js.Unsafe.coerce(el)##.id);
          if (is_input_field(elId)) {
            Effect.Ignore;
          } else {
            copy(cursor);
            switch (cursor.editor_action(Destruct(Right))) {
            | Some(action) => inject(Editors(action))
            | None => Effect.Ignore
            };
          };
        | None => Effect.Ignore
        };
      }),
    ]
    @ [
      Attr.on_paste(evt => {
        let target = Js.Opt.to_option(evt##.target);
        switch (target) {
        | Some(el) =>
          let elId = Js.Opt.to_option(Js.Unsafe.coerce(el)##.id);
          if (is_input_field(elId)) {
            Effect.Ignore;
          } else {
            let text =
              Js.to_string(evt##.clipboardData##getData(Js.string("text")));
            let action =
              Haz3lcore.Action.Paste(Util.StringUtil.trim_leading(text));
            Dom.preventDefault(evt);
            switch (cursor.editor_action(action)) {
            | None => Effect.Ignore
            | Some(action) => inject(Editors(action))
            };
          };
        | None => Effect.Ignore
        };
      }),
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
            submenu(
              ~tooltip="Settings",
              ~icon=Icons.gear,
              NutMenu.settings_menu(~globals),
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

  let autoprobe_indicator = (~globals: Globals.t, ~inject) => [
    Widgets.toggle(
      ~tooltip="Auto-probe mode active (Cmd/Ctrl+P to toggle)",
      "🔬",
      globals.settings.autoprobe_mode,
      _ =>
      inject(Update.Globals(Set(AutoprobeMode)))
    ),
  ];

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
      ],
    );

  let main_view =
      (
        ~get_log_and: (string => unit) => unit,
        ~log_model,
        ~inject: Update.t => Ui_effect.t(unit),
        ~cursor: Cursor.cursor(Editors.Update.t),
        {
          globals,
          editors,
          explain_this: explainThisModel,
          cursor_inspector,
          selection,
        } as model: Model.t,
      ) => {
    let log_count = LogCount.get();
    let globals = {
      ...globals,
      inject_global: x => inject(Globals(x)),
      get_log_and,
      get_log_count: _ =>
        failwith("get_log_count is deprecated, use Log.get_count_sync"),
      export_all: Export.export_all,
      slice_anchor: CursorInspector.Model.slice_anchor(cursor_inspector),
      slice_anchor_term:
        CursorInspector.Model.has_active(cursor_inspector)
          ? CursorInspector.Model.anchor_id(cursor_inspector) : None,
    };
    let cursor = {
      ...cursor,
      info:
        CursorInspector.secondary_info(~model=cursor_inspector, cursor.info),
    };
    let anchor_info =
      switch (CursorInspector.Model.anchor_id(cursor_inspector)) {
      | Some(id) =>
        Language.Statics.Map.lookup(
          id,
          Update.get_editor(model).statics.info_map,
        )
      | None => None
      };
    let alias_ctx =
      Option.map(
        AliasFold.body_ctx(
          ~info_map=Update.get_editor(model).statics.info_map,
        ),
        cursor.info,
      );
    CursorInspector.fold_ctx := alias_ctx;
    let bottom_bar =
      CursorInspector.view(
        ~globals,
        ~model=cursor_inspector,
        ~inject=a => inject(CursorInspector(a)),
        ~anchor_info,
        cursor,
      );
    let sidebar =
      Sidebar.view(
        ~globals,
        ~explain_this_inject=
          (action: ExplainThisUpdate.update) => inject(ExplainThis(action)),
        ~explainThisModel,
        ~type_slicing_focuses=
          CursorInspector.type_slicing_focuses(cursor_inspector),
        ~editors_inject=(a: Editors.Update.t) => inject(Editors(a)),
        ~editors,
        ~selection=model.selection,
        ~editor=Update.get_editor(model),
        ~signal=
          fun
          | MakeActive(s: Selection.t) => inject(MakeActive(s)),
        ~log_model,
        ~log_count,
        ~cursor,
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
        ~refractors=current_editor.editor.state.zipper.refractors,
        ~info_map=current_editor.statics.info_map,
        ~indicated_id,
      );

    /* Scroll handler for viewport culling. Only enabled for Scratch and
     * Documentation modes where there's a single editor filling the
     * scrollable area. Tutorial and Exercises have multiple editors. */
    let on_scroll = (evt: Js.t(Dom_html.event)) => {
      let culling_enabled =
        switch (editors) {
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Exercises(_) => false
        };
      if (!culling_enabled) {
        Effect.Ignore;
      } else {
        let container =
          Js.Opt.to_option(evt##.currentTarget)
          |> Option.map(Js.Unsafe.coerce);
        switch (container) {
        | None => Effect.Ignore
        | Some(c) =>
          let new_visible =
            Globals.VisibleRows.compute(
              ~scroll_top=float_of_int(c##.scrollTop),
              ~client_height=float_of_int(c##.clientHeight),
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
      bottom_bar,
      CursorInspector.expanded_view(
        ~globals,
        ~model=cursor_inspector,
        ~inject=a => inject(CursorInspector(a)),
        ~anchor_info,
        cursor,
      ),
      ContextInspector.view(
        ~globals,
        ~alias_ctx?,
        ~pick=
          CursorInspector.context_pick(~model=cursor_inspector, ~inject=a =>
            inject(CursorInspector(a))
          ),
        cursor.info,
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
    let cursor =
      Selection.get_cursor_info(~inject, ~selection=model.selection, model);
    NinjaKeys.initialize(cursor.contextual_actions);
    div(
      ~attrs=[Attr.id("page"), ...handlers(~cursor, ~inject, model)],
      [FontSpecimen.view, JsUtil.clipboard_shim]
      @ main_view(~log_model, ~get_log_and, ~cursor, ~inject, model),
    );
  };
};
