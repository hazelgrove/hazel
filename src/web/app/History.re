open Util;

let capped_undo_stack_size = 250;

/* An undo entry is a whole page model (its state) plus the focus to
   restore. Restoring one rebuilds the state's syntax (marked stale) and
   statics (missing), so entries drop them. The newest few keep their
   evaluation results, so undoing recent edits doesn't re-evaluate; older
   entries drop those too. */
let entries_with_results = 8;

let slim_editor = (e: Haz3lcore.Editor.t): Haz3lcore.Editor.t => {
  ...e,
  syntax: Lazy.force(CodeWithStatics.Model.stale_syntax),
};

/* Dropping results keeps what is shown without being calculated again: test
   results (EvalResult.Model.drop_results) and proof selections
   (StepperBase.Stepper.drop_caches). */
let slim_cell =
    (~drop_results: bool, c: CellEditor.Model.t): CellEditor.Model.t => {
  editor: {
    ...c.editor,
    statics: Haz3lcore.CachedStatics.empty,
    dynamics: drop_results ? Language.Dynamics.Map.empty : c.editor.dynamics,
  },
  result:
    drop_results
      ? EvalResult.Model.drop_results(c.result)
      : EvalResult.Model.ask_again(c.result),
};

/* Slim every editor and cell in the page through one mode-agnostic pass.
   Restoring an entry runs calculate on the active slide/exercise, which
   rebuilds stale syntax and empty statics from the zippers; non-current
   slides/exercises keep the placeholder until switched to, when their
   switch action triggers calculate (and, for dormant scratchpads,
   Persist.hydrate_current). */
let slim = (~drop_results=false, m: Page.Model.t): Page.Model.t => {
  ...m,
  editors:
    Editors.Model.map_editors(
      ~editor=slim_editor,
      ~cell=slim_cell(~drop_results),
      m.editors,
    ),
};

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

/* Push an entry onto an undo or redo stack. Pushing shifts every older entry
   down one place, so the one that lands at index entries_with_results drops
   its results; entries further down already have. The stack is then capped. */
let push_entry =
    (entry: Updated.t(Model.entry), stack: list(Updated.t(Model.entry)))
    : list(Updated.t(Model.entry)) =>
  [entry, ...stack]
  |> List.filteri(~f=(i, _) => i < capped_undo_stack_size)
  |> List.mapi(~f=(i, e: Updated.t(Model.entry)) =>
       i == entries_with_results
         ? {
           ...e,
           model: {
             ...e.model,
             state: slim(~drop_results=true, e.model.state),
           },
         }
         : e
     );

module Update = {
  open Updated;

  /* Undo and redo replace the page without Editors.Update.update. What the
     worker still evaluates is of the page left, and would be shown on this
     one. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    WorkerClient.cancel();
    SampleAnchor.restore_focus();
    /* The page snapshot predates work on other lessons, including
       caret moves and test results. Save only after putting them back. */
    let state =
      switch (from.editors, state.editors) {
      | (Tutorial(live), Tutorial(saved)) =>
        let lesson = TutorialsMode.Model.get_current(saved);
        {
          ...state,
          editors: Tutorial(TutorialsMode.Model.put_current(live, lesson)),
        };
      | (
          Tutorial(_) | Scratch(_) | Documentation(_) | Config(_) | Exercises(_),
          _,
        ) => state
      };
    Editors.Store.save_left(~from=from.editors, state.editors);
    Page.Model.keep_environment(~from, state);
  };

  let refused = (message, model) => {
    JsUtil.show_history_toast(message);
    return_quiet(model);
  };

  /* Only a move between two tutorial lessons is blocked. Undo can
     still reach another mode or undo adding or deleting a scratchpad. */
  let other_lesson = (from: Model.state, state: Model.state) =>
    switch (from.editors, state.editors) {
    | (Tutorial(a), Tutorial(b)) => a.current != b.current
    | (
        Tutorial(_) | Scratch(_) | Documentation(_) | Config(_) | Exercises(_),
        _,
      ) =>
      false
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
      | [] => refused("Nothing to undo", model)
      | [x, ..._] when other_lesson(model.current, x.model.state) =>
        refused("The next undo is on another slide", model)
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack: rest,
            redo_stack:
              push_entry(
                {
                  ...x,
                  model:
                    Model.{
                      state: slim(model.current),
                      focus,
                    },
                },
                model.redo_stack,
              ),
          },
        };
      }
    | Globals(Redo) =>
      switch (model.redo_stack) {
      | [] => refused("Nothing to redo", model)
      | [x, ..._] when other_lesson(model.current, x.model.state) =>
        refused("The next redo is on another slide", model)
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
            undo_stack:
              push_entry(
                {
                  ...x,
                  model:
                    Model.{
                      state: slim(model.current),
                      focus,
                    },
                },
                model.undo_stack,
              ),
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
        let undo_stack =
          push_entry(
            {
              ...current,
              model:
                Model.{
                  state: slim(model.current),
                  focus,
                },
            },
            model.undo_stack,
          );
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
