open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  /* `focus` is the DOM focus when the entry was made.

     `gone_chats` are those of the slides `state` has and the page it was taken
     for does not (deleted, or an addition undone). `state` holds no chats, and
     storage holds them by name, which another slide may take. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    gone_chats: list((string, Agent.Persistent.t)),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    undo_stack: [],
    redo_stack: [],
  };

  let reset = (~font_metrics=?, ()) => {
    current: Page.Model.reset(~font_metrics?, ()),
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo/redo keep the live environment (font metrics, held modifiers,
     settings search, viewport) rather than the snapshot's: a snapshot from
     before the first font measurement, or before a zoom, holds stale
     metrics. The culling range belongs to the live editor, so it is kept only
     when the restored state shows the same editor; otherwise it is reset to
     None for Main.seed_visible_rows to re-measure, as Page.update_model does
     on a slide or mode switch.

     The assistant's state is always the present one: an entry holds none (see
     `entry_state`). So is which title, module name and prompt editors are open.

     They also keep the live panel choices and explanation choices: changing
     them takes no undo step, so the snapshot's are only out of date. */
  let keep_environment = (~from: Model.state, state: Model.state): Model.state => {
    let (f, g) = (from.globals, state.globals);
    let settings =
      Settings.Model.keep_non_undoable(~from=f.settings, g.settings);
    let visible_rows =
      String.equal(
        Editors.Model.editor_key(from.editors),
        Editors.Model.editor_key(state.editors),
      )
        ? f.visible_rows : None;
    let editors =
      Editors.Model.with_present_chats(~from=from.editors, state.editors)
      |> Editors.Model.with_present_editing(~from=from.editors);
    phys_equal(settings, g.settings)
    && phys_equal(from.explain_this, state.explain_this)
    && String.equal(f.settings_filter, g.settings_filter)
    && phys_equal(editors, state.editors)
    && FontMetrics.equal(f.font_metrics, g.font_metrics)
    && Bool.equal(f.meta_down, g.meta_down)
    && Option.equal(Globals.VisibleRows.equal, visible_rows, g.visible_rows)
      ? state
      : {
        ...state,
        editors,
        explain_this: from.explain_this,
        globals: {
          ...g,
          settings_filter: f.settings_filter,
          settings,
          font_metrics: f.font_metrics,
          meta_down: f.meta_down,
          visible_rows,
        },
      };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let entry_state = (state: Model.state): Model.state => {
    ...state,
    editors: Editors.Model.without_chats(state.editors),
  };

  /* The viewport key distinguishes slides, except when a neighbour
     takes the same index. View ids survive ordinary edits and renaming
     a slide. Compare them at each position that can gain or lose a cell. */
  let same_cells = (a, b) => {
    let view = (cell: CellEditor.Model.t) => cell.editor.view_id;
    let tree = (m: DerivationExerciseMode.Model.t) =>
      `Drv(
        DerivationExercise.map_stitched((_, cell) => view(cell), m.cells),
      );
    let cells = (editors: Editors.Model.t) =>
      switch (editors) {
      | Scratch(m)
      | Documentation(m) =>
        switch (List.nth_exn(m.scratchpads, m.current).kind) {
        | Code({ editor, _ }) => `Code(view(editor))
        | Drv(m) => tree(m)
        }
      | Exercises(m) =>
        switch (ExercisesMode.Model.get_current(m)) {
        | Code(m) =>
          `Exercise(
            CodeExercise.map_stitched((_, cell) => view(cell), m.cells),
          )
        | Derivation(m) => tree(m)
        | Theorem(_) => `Fixed
        }
      | Tutorial(_)
      | Config(_) => `Fixed
      };
    String.equal(Editors.Model.editor_key(a), Editors.Model.editor_key(b))
    && Poly.equal(cells(a), cells(b));
  };

  let navigate = (~schedule_action, ~focus, ~undo, model: Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    switch (source) {
    | [] =>
      print_endline(undo ? "Cannot undo" : "Cannot redo");
      model |> Updated.raise_invalid_action;
    | [{ model: entry, _ } as x, ...rest] =>
      WorkerClient.cancel(
        ~keep=same_cells(model.current.editors, entry.state.editors),
        (),
      );
      Haz3lcore.FocusEffect.restore(entry.focus);
      let current = keep_environment(~from=model.current, entry.state);
      let current = {
        ...current,
        editors: Editors.Model.with_chats(entry.gone_chats, current.editors),
      };
      /* This replaces the page without Editors.Update.update. */
      Editors.Store.save_left(~from=model.current.editors, current.editors);
      let left =
        Model.{
          state: entry_state(model.current),
          focus,
          gone_chats:
            Editors.Model.gone_chats(
              ~from=model.current.editors,
              current.editors,
            ),
        };
      Page.Update.sync_tutorial_settings(~schedule_action, current);
      let destination = [
        {
          ...x,
          /* no longer the drag's, even if redone while it goes on */
          drag: None,
          model: left,
        },
        ...destination,
      ];
      {
        ...x,
        model:
          Model.{
            current,
            undo_stack: undo ? rest : destination,
            redo_stack: undo ? destination : rest,
          },
      };
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let focus = Haz3lcore.FocusEffect.capture();
    switch (action) {
    | Globals(Undo | Redo)
        when SlideCommands.behind_command(() => schedule_action(action)) =>
      Updated.return_quiet(model)
    | Globals(Undo) => navigate(~schedule_action, ~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~schedule_action, ~focus, ~undo=false, model)
    /* An undo entry holds the page, not what the store has for the other
       modes and the slides not opened, all of which an import replaces. So
       what came before it cannot be brought back. */
    | Globals(FinishImportAll(Some(_))) =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      print_endline("Import All cannot be undone: undo history cleared");
      {
        ...current,
        model: {
          current: current.model,
          undo_stack: [],
          redo_stack: [],
        },
      };
    | action =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      switch (current.drag, model.undo_stack) {
      | _ when !current.historic => {
          ...current,
          model: {
            ...model,
            current: current.model,
          },
        }
      /* a drag goes on: its step stays, unless it is back where it began */
      | (Some({ id, after, _ }), [{ drag: Some(first), _ }, ...rest])
          /* after an undo, the last step may be an earlier one of its own */
          when Id.equal(id, first.id) && List.is_empty(model.redo_stack) => {
          ...current,
          model: {
            current: current.model,
            undo_stack:
              String.equal(after, first.before) ? rest : model.undo_stack,
            redo_stack: [],
          },
        }
      | (Some(_) | None, _) =>
        let new_stack = [
          {
            ...current,
            model:
              Model.{
                state: entry_state(model.current),
                focus,
                gone_chats:
                  Editors.Model.gone_chats(
                    ~from=model.current.editors,
                    current.model.editors,
                  ),
              },
          },
          ...model.undo_stack,
        ];
        let undo_stack =
          if (model.current.globals.settings.cap_undo_stack) {
            List.filteri(~f=(i, _) => i < capped_undo_stack_size, new_stack);
          } else {
            new_stack;
          };
        {
          ...current,
          model: {
            current: current.model,
            undo_stack,
            redo_stack: [],
          },
        };
      };
    };
  };

  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        model: Model.t,
      )
      : Model.t => {
    let current =
      model.current
      |> Page.Update.calculate(~schedule_action, ~is_edited, ~dynamics);
    /* Undo/redo depth for the Editor & Memory panel. Ordered after the calculate
       above, which syncs PerfMetrics' gating for this frame. */
    PerfMetrics.record_history(
      ~undo=model.undo_stack,
      ~redo=model.redo_stack,
    );
    {
      current,
      undo_stack: model.undo_stack,
      redo_stack: model.redo_stack,
    };
  };
};

module View = {
  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    Page.View.view(~get_log_and, ~inject, model.current);
  };
};
