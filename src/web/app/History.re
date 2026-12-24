open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  /* `focus` is the DOM focus when the entry was made. `full_import` says the
     entry is an import, which replaces even settings that normally follow the
     live UI; it stays with the entry as it moves between both stacks.
     `user_autoprobe` is the user's own auto-probe choice at that time, which
     `state` does not have while a Probes lesson replaces it.

     `stored_work` is set on a redo entry of an import: the slides and
     exercises not open in `state` exist only in storage, which autosave writes
     over once the import is undone.

     `gone_chats` are those of the slides `state` has and the page it was taken
     for does not (deleted, or an addition undone). `state` holds no chats, and
     storage holds them by name, which another slide may take. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    full_import: bool,
    user_autoprobe: Haz3lcore.AutoProbe.t,
    stored_work: option(list((string, string))),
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

     Undoing an ordinary edit also keeps the live panel choices and
     explanation choices: changing them takes no undo step, so the snapshot's
     are only out of date. An import did replace them, so undoing one puts them
     back. */
  let keep_environment =
      (~from: Model.state, ~full_import, state: Model.state): Model.state => {
    let (f, g) = (from.globals, state.globals);
    let settings =
      full_import
        ? Settings.Model.without_hover(g.settings)
        : Settings.Model.keep_non_undoable(~from=f.settings, g.settings);
    let visible_rows =
      String.equal(
        Editors.Model.editor_key(from.editors),
        Editors.Model.editor_key(state.editors),
      )
        ? f.visible_rows : None;
    let editors =
      Editors.Model.with_present_chats(
        ~from=from.editors,
        ~full_import,
        state.editors,
      )
      |> Editors.Model.with_present_editing(~from=from.editors);
    let explain_this = full_import ? state.explain_this : from.explain_this;
    phys_equal(settings, g.settings)
    && phys_equal(explain_this, state.explain_this)
    && String.equal(f.settings_filter, g.settings_filter)
    && phys_equal(editors, state.editors)
    && FontMetrics.equal(f.font_metrics, g.font_metrics)
    && Bool.equal(f.meta_down, g.meta_down)
    && Option.equal(Globals.VisibleRows.equal, visible_rows, g.visible_rows)
      ? state
      : {
        ...state,
        editors,
        explain_this,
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

  let user_autoprobe = (state: Model.state): Haz3lcore.AutoProbe.t =>
    TutorialSlideInit.user_autoprobe(
      ~autoprobe=state.globals.settings.autoprobe_mode,
    );

  /* Every change of the page, by an action or by a step through history, passes
     here, so this is where slides that leave it have their chats kept: stored
     if the slide is no longer on screen, and returned, for the history entry,
     if it no longer exists. An import's own action stores nothing, as the
     file's chats are stored by then; non-historic actions, and an import and
     its undo and redo, record no gone chats. */
  let leave =
      (
        ~stores: bool,
        ~records: bool,
        ~from: Editors.Model.t,
        editors: Editors.Model.t,
      )
      : list((string, Agent.Persistent.t)) =>
    if (phys_equal(from, editors)) {
      [];
    } else {
      if (stores && !Editors.Model.same_chat_slides(from, editors)) {
        Editors.Store.save_chats(from);
      };
      let gone = records ? Editors.Model.gone_chats(~from, editors) : [];
      /* A mode switch or a reload may read the stored slide list before the
         next autosave, so it follows the page's at once, with the slide now on
         screen under its name. An import's list stays the import's. */
      if (records
          && (
            !List.is_empty(gone)
            || !Editors.Model.same_slide_names(from, editors)
          )) {
        Editors.Store.save_slides(editors);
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
      let stored_work =
        undo && entry.full_import ? Some(Editors.Store.stored_work()) : None;
      Option.iter(entry.stored_work, ~f=Editors.Store.put_back);
      let current =
        keep_environment(
          ~from=model.current,
          ~full_import=entry.full_import,
          entry.state,
        );
      let current = {
        ...current,
        editors: Editors.Model.with_chats(entry.gone_chats, current.editors),
      };
      let gone_chats =
        leave(
          ~stores=true,
          ~records=!entry.full_import,
          ~from=model.current.editors,
          current.editors,
        );
      let left =
        Model.{
          state: entry_state(model.current),
          focus,
          full_import: entry.full_import,
          user_autoprobe: user_autoprobe(model.current),
          stored_work,
          gone_chats,
        };
      Page.Update.sync_tutorial_settings(
        ~replaces_settings=entry.full_import,
        ~user_autoprobe=
          entry.full_import
            ? entry.user_autoprobe : current.globals.settings.autoprobe_mode,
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
    let user_autoprobe = user_autoprobe(model.current);
    switch (action) {
    | Globals(Undo) => navigate(~schedule_action, ~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~schedule_action, ~focus, ~undo=false, model)
    | action =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let full_import = Page.Update.is_full_import(action);
      let gone_chats =
        leave(
          ~stores=!full_import,
          ~records=current.historic && !full_import,
          ~from=model.current.editors,
          current.model.editors,
        );
      if (current.historic) {
        let new_stack = [
          {
            ...current,
            model:
              Model.{
                state: entry_state(model.current),
                focus,
                full_import,
                user_autoprobe,
                stored_work: None,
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
