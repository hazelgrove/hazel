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

     `stored_work` is set on an entry of an import: the slides and exercises
     not open in `state` exist only in storage, which the import, or autosave
     once it is undone, writes over.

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

  let reset = () => {
    current: Page.Model.reset(),
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo/redo keep the live environment (Page.Model.keep_environment) rather
     than the snapshot's.

     The assistant's state is always the present one: an entry holds none (see
     `entry_state`). So is which title, module name and prompt editors are open.

     Undoing an ordinary edit also keeps the live panel choices and
     explanation choices: changing them takes no undo step, so the snapshot's
     are only out of date. An import did replace them, so undoing one puts them
     back. */
  let keep_environment =
      (~from: Model.state, ~full_import, state: Model.state): Model.state => {
    let (f, g) = (from.globals.settings, state.globals.settings);
    let settings =
      full_import
        ? {
          let g = Settings.Model.without_hover(g);
          /* no import has a key (see Keyless), so the present one stays */
          let same_key = phys_equal(f.agent_globals, g.agent_globals);
          same_key
            ? g
            : {
              ...g,
              agent_globals: {
                ...g.agent_globals,
                api_key: f.agent_globals.api_key,
              },
            };
        }
        : Settings.Model.keep_non_undoable(~from=f, g);
    let editors =
      Editors.Model.with_present_chats(
        ~from=from.editors,
        ~full_import,
        state.editors,
      )
      |> Editors.Model.with_present_editing(~from=from.editors);
    let explain_this = full_import ? state.explain_this : from.explain_this;
    let state =
      phys_equal(settings, g)
      && phys_equal(explain_this, state.explain_this)
      && phys_equal(editors, state.editors)
        ? state
        : {
          ...state,
          editors,
          explain_this,
          globals: {
            ...state.globals,
            settings,
          },
        };
    Page.Model.keep_environment(~from, state);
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
      records ? Editors.Model.gone_chats(~from, editors) : [];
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
        entry.full_import ? Some(Editors.Store.stored_work()) : None;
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
      /* What an import's entry needs is in `stored_work`. */
      if (!entry.full_import) {
        Editors.Store.save_left(~from=model.current.editors, current.editors);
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
          /* no longer the drag's, even if redone while it goes on */
          drag: undo ? None : x.drag,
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
      let full_import = Page.Update.is_full_import(action);
      let stored_work =
        if (full_import) {
          Page.Store.save(model.current);
          Some(Editors.Store.stored_work());
        } else {
          None;
        };
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let gone_chats =
        leave(
          ~stores=!full_import,
          ~records=current.historic && !full_import,
          ~from=model.current.editors,
          current.model.editors,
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
                full_import,
                user_autoprobe,
                stored_work,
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
