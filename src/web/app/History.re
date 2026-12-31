open Util;

/* Counts steps, each of which may hold many edits (UndoStep). */
let capped_undo_stack_size = 250;

/* An undo entry is a whole page model (its state) plus the focus to
   restore. Restoring one rebuilds the state's syntax (marked stale), so
   entries drop it. The newest few keep their statics and evaluation results,
   so undoing recent edits neither checks nor evaluates the program before it
   shows; older entries drop those too. */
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
    statics: drop_results ? Haz3lcore.CachedStatics.empty : c.editor.statics,
    dynamics: drop_results ? Language.Dynamics.Map.empty : c.editor.dynamics,
  },
  result:
    drop_results
      ? EvalResult.Model.drop_results(c.result)
      : EvalResult.Model.ask_again(c.result),
};

/* Slim every editor and cell in the page through one mode-agnostic pass.
   Restoring an entry runs calculate on the active slide/exercise, which
   rebuilds stale syntax and missing statics from the zippers; non-current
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
    /* before the step on the undo stack, after it on the redo stack */
    state,
    /* The slide on which the entry can be restored: where its step ended on
       the undo stack, where it began on the redo stack. They differ if the
       step added or deleted a slide. */
    editor_key: string,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    step: UndoStep.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
    /* The end of the newest undo step, while an edit may still join it */
    tail: option(UndoStep.tail),
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    undo_stack: [],
    redo_stack: [],
    tail: None,
  };

  let reset = () => {
    current: Page.Model.reset(),
    undo_stack: [],
    redo_stack: [],
    tail: None,
  };
};

/* Push an entry onto an undo or redo stack. Pushing shifts every older entry
   down one place, so the one that lands at index entries_with_results drops
   its statics and results; entries further down already have. The stack is
   then capped. */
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
    Editors.Store.save_left(~from=from.editors, state.editors);
    Page.Model.keep_environment(~from, state);
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  /* Undo and redo stay within the mode and slide they are asked in: a step
     made elsewhere is refused, and waits until the user is back there. An
     entry is a whole page, so restoring one from another mode would drop the
     mode being left, with the text typed there since. */
  let same_slide = (entry: Model.entry, current: Model.state): bool =>
    String.equal(
      entry.editor_key,
      Editors.Model.editor_key(current.editors),
    );

  /* Leaving a cell ends the run even if the user comes straight back.
     A hover or worker reply can update the page without moving the caret. */
  let continues = (m: Model.t, next: Updated.t(Model.state)) =>
    switch (m.tail, m.undo_stack, next.edit) {
    | (Some(_), [entry, ..._], None) =>
      Poly.equal(m.current.selection, next.model.selection)
      && (
        phys_equal(m.current.editors, next.model.editors)
        || same_slide(entry.model, next.model)
      )
    | _ => false
    };

  let navigate = (~focus, ~undo, model: Model.t): Updated.t(Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    switch (source) {
    | [{ model: entry, _ } as x, ...rest]
        when same_slide(entry, model.current) =>
      Haz3lcore.FocusEffect.restore(entry.focus);
      let current = restore(~from=model.current, entry.state);
      let left =
        Model.{
          state: slim(model.current),
          editor_key: Editors.Model.editor_key(current.editors),
          focus,
          step: entry.step,
        };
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
        /* Whatever the step was: the statics an entry keeps may be behind its
           text, and an edit is what has them computed again. */
        is_edit: true,
        model:
          Model.{
            current,
            undo_stack: undo ? rest : destination,
            redo_stack: undo ? destination : rest,
            tail: None,
          },
      };
    | [_, ..._]
    | [] =>
      print_endline(undo ? "Cannot undo" : "Cannot redo");
      model |> Updated.raise_invalid_action;
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        ~now: float,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let focus = Haz3lcore.FocusEffect.capture();
    switch (action) {
    | Globals(Undo) => navigate(~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~focus, ~undo=false, model)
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
          tail: None,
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
          switch (model.undo_stack, model.tail, current.edit) {
          | ([newest, ...older], Some(tail), Some(edit))
              when UndoStep.joins(~now, ~step=newest.model.step, ~tail, edit) => [
              {
                ...newest,
                model: {
                  ...newest.model,
                  step: UndoStep.extend(newest.model.step, edit),
                },
              },
              ...older,
            ]
          | (_, _, edit) =>
            push_entry(
              {
                ...current,
                edit: None,
                model:
                  Model.{
                    state: slim(model.current),
                    editor_key:
                      Editors.Model.editor_key(current.model.editors),
                    focus,
                    step:
                      Option.value_map(
                        edit,
                        ~default=UndoStep.Other,
                        ~f=UndoStep.did,
                      ),
                  },
              },
              model.undo_stack,
            )
          };
        {
          ...current,
          model: {
            current: current.model,
            undo_stack,
            redo_stack: [],
            tail: Option.map(current.edit, ~f=UndoStep.tail(~now)),
          },
        };
      } else {
        {
          ...current,
          model: {
            ...model,
            current: current.model,
            tail: continues(model, current) ? model.tail : None,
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
      ...model,
      current,
    };
  };
};

module View = {
  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    Page.View.view(~get_log_and, ~inject, model.current);
  };
};
