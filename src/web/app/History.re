open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    /* Only a removed slide has no live conversation to come back to. */
    removed: option((string, Agent.Persistent.t)),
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

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let snapshot = (~focus, ~next: Model.state, state: Model.state): Model.entry => {
    let (editors, removed) =
      Editors.Model.snapshot(~next=next.editors, state.editors);
    {
      state: {
        ...state,
        editors,
      },
      focus,
      removed,
    };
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
      WorkerClient.cancel();
      Haz3lcore.FocusEffect.restore(entry.focus);
      SampleAnchor.restore_focus();
      let current =
        Page.Update.restore(
          ~schedule_action,
          ~from=model.current,
          ~removed=entry.removed,
          entry.state,
        );
      let left = snapshot(~focus, ~next=current, model.current);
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
    | Globals(Undo) => navigate(~schedule_action, ~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~schedule_action, ~focus, ~undo=false, model)
    /* An undo entry holds the page, not what the store has for the other
       modes and the slides not opened, all of which an import replaces. So
       what came before it cannot be brought back. A file that cannot be read
       replaces nothing. */
    | Globals(FinishImportAll(Some(_))) =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      if (current.historic) {
        print_endline("Import All cannot be undone: undo history cleared");
        {
          ...current,
          model: {
            current: current.model,
            undo_stack: [],
            redo_stack: [],
          },
        };
      } else {
        {
          /* A rejected import leaves the stored pages intact. */
          ...current,
          model: {
            ...model,
            current: current.model,
          },
        };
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
            model: snapshot(~focus, ~next=current.model, model.current),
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
