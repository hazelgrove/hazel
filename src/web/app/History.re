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

  /* Every change of the page, by an action or by a step through history, passes
     here, so this is where what leaves it is kept. What is no longer on screen
     is stored, as autosave covers only what is: the code
     (Editors.Store.save_left), and the chats of every slide loaded. The
     instructor mode is that of the page arrived at, whose lessons are saved:
     undoing the toggle must not save them without their instructor-only
     cells. With `records`, the chats of slides that no longer exist are
     returned, for the history entry. Import All alone does not pass here: it
     saves the page first, and its file's slides are then the stored ones. */
  let leave =
      (~records: bool, ~from: Model.state, now: Model.state)
      : list((string, Agent.Persistent.t)) =>
    if (phys_equal(from.editors, now.editors)) {
      [];
    } else {
      if (!Editors.Model.same_chat_slides(from.editors, now.editors)) {
        Editors.Store.save_chats(from.editors);
      };
      Editors.Store.save_left(
        ~instructor_mode=now.globals.settings.instructor_mode,
        ~from=from.editors,
        now.editors,
      );
      let gone =
        records
          ? Editors.Model.gone_chats(~from=from.editors, now.editors) : [];
      /* A mode switch or a reload may read the stored slide list before the
         next autosave, so it follows the page's at once, with the slide now on
         screen under its name. */
      if (!List.is_empty(gone)
          || !Editors.Model.same_slide_names(from.editors, now.editors)) {
        Editors.Store.save_slides(now.editors);
      };
      gone;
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
      /* An evaluation in flight is for the state being left, and its reply
         would land on the restored one. If the restored state's own result is
         still pending, EvalResult.calculate requests it again. */
      WorkerClient.cancel();
      Haz3lcore.FocusEffect.restore(entry.focus);
      let current = keep_environment(~from=model.current, entry.state);
      let current = {
        ...current,
        editors: Editors.Model.with_chats(entry.gone_chats, current.editors),
      };
      let gone_chats = leave(~records=true, ~from=model.current, current);
      let left =
        Model.{
          state: entry_state(model.current),
          focus,
          gone_chats,
        };
      Page.Update.sync_tutorial_settings(
        ~imported=false,
        ~schedule_action,
        current,
      );
      let destination = [
        {
          ...x,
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
    | Globals(Undo) => navigate(~schedule_action, ~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~schedule_action, ~focus, ~undo=false, model)
    /* An undo entry holds the page, not what the store has for the other
       modes and the slides not opened, all of which an import replaces. So
       what came before it cannot be brought back. The page was saved before
       the import, and is not to be written over it. */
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
      let gone_chats =
        leave(~records=current.historic, ~from=model.current, current.model);
      if (current.historic) {
        let new_stack = [
          {
            ...current,
            model:
              Model.{
                state: entry_state(model.current),
                focus,
                gone_chats,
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
      } else {
        {
          ...current,
          model: {
            current: current.model,
            undo_stack: model.undo_stack,
            redo_stack: model.redo_stack,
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
