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
   results, result selections (EvalResult.Model.for_history) and proof selections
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
      : EvalResult.Model.for_history(~statics=c.editor.statics, c.result),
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

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let snapshot = (~focus, ~next: Model.state, state: Model.state): Model.entry => {
    let (editors, removed) =
      Editors.Model.snapshot(~next=next.editors, state.editors);
    {
      state:
        slim({
          ...state,
          editors,
        }),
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
      let destination =
        push_entry(
          {
            ...x,
            model: left,
          },
          destination,
        );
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
    /* Undo and redo restore snapshots. All other actions go through Page,
       which tells us whether to record the previous state. */
    | action =>
      let updated =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let* current = updated;
      switch (action) {
      /* Only a successful import replaces stored pages outside the snapshot,
         so the earlier history cannot be restored. */
      | Globals(FinishImportAll(Some(_))) when updated.is_edit =>
        print_endline("Import All cannot be undone: undo history cleared");
        Model.{
          current,
          undo_stack: [],
          redo_stack: [],
        };
      /* Page owns the history decision for every other update, including
         a rejected import, which returns a quiet update. */
      | _ =>
        if (updated.historic) {
          let undo_stack =
            push_entry(
              {
                ...updated,
                model: snapshot(~focus, ~next=current, model.current),
              },
              model.undo_stack,
            );
          Model.{
            current,
            undo_stack,
            redo_stack: [],
          };
        } else {
          {
            ...model,
            current,
          };
        }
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
