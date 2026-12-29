open Util;

let capped_undo_stack_size = 250;

/* Keep the most recent undo/redo entries warm (full derived caches, preserving
   instant zero-recompute undo and phys_equal); compact older entries to keep
   only their zippers (~20x smaller) and recompute on restore. */
let warm_undo_entries = 8;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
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

  /* Clear any transient completion buffer captured on the undo/redo stack so
     restoring a snapshot never resurrects a dismissed LLM suggestion or a
     stale TyDi ghost. Leaves [state] physically unchanged when no buffer is
     open so immediate undo preserves phys_equal. */
  let clear_restored_buffer = (state: Model.state): Model.state =>
    if (Haz3lcore.Selection.is_buffer(
          Page.Update.get_editor(state).editor.state.zipper.selection,
        )) {
      switch (
        Page.Update.update(
          ~import_log=_ => (),
          ~get_log_and=_ => (),
          ~schedule_action=_ => (),
          Globals(ActiveEditor(Buffer(Clear))),
          state,
        )
      ) {
      | exception (
                    Haz3lcore.Action.Failure.Exception(_) |
                    Updated.InvalidAction
                  ) => state
      | u => u.model
      };
    } else {
      state;
    };

  let compact_entry = (x: Updated.t(Model.entry)): Updated.t(Model.entry) => {
    ...x,
    model: {
      ...x.model,
      state: {
        ...x.model.state,
        editors: Editors.Model.compact(x.model.state.editors),
      },
    },
  };

  /* Compact the entry crossing the warm window boundary in O(warm_undo_entries):
     entries beyond that boundary were already compacted on earlier pushes. */
  let compact_older =
      (stack: list(Updated.t(Model.entry))): list(Updated.t(Model.entry)) => {
    let rec go = (i, xs) =>
      switch (xs) {
      | [] => []
      | [hd, ...tl] when i == warm_undo_entries => [
          compact_entry(hd),
          ...tl,
        ]
      | [hd, ...tl] => [hd, ...go(i + 1, tl)]
      };
    go(0, stack);
  };

  /* Undo and redo replace the page without Editors.Update.update. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    let state = clear_restored_buffer(state);
    Editors.Store.save_left(~from=from.editors, state.editors);
    Page.Model.keep_environment(~from, state);
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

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
    | Globals(Undo) =>
      switch (model.undo_stack) {
      | [] =>
        print_endline("Cannot undo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack: rest,
            redo_stack:
              compact_older([
                {
                  ...x,
                  model:
                    Model.{
                      state: model.current,
                      focus,
                    },
                },
                ...model.redo_stack,
              ]),
          },
        };
      }
    | Globals(Redo) =>
      switch (model.redo_stack) {
      | [] =>
        print_endline("Cannot redo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack:
              compact_older([
                {
                  ...x,
                  model:
                    Model.{
                      state: model.current,
                      focus,
                    },
                },
                ...model.undo_stack,
              ]),
            redo_stack: rest,
          },
        };
      }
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
      if (current.historic) {
        let new_stack =
          compact_older([
            {
              ...current,
              model:
                Model.{
                  state: model.current,
                  focus,
                },
            },
            ...model.undo_stack,
          ]);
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
