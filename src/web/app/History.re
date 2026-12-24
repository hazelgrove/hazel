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
   results (EvalResult.Model.drop_results) and the editor of a proof step with
   an open box (StepperBase.Stepper.drop_caches). */
let slim_cell =
    (~drop_results: bool, c: CellEditor.Model.t): CellEditor.Model.t => {
  editor: {
    ...c.editor,
    statics: drop_results ? Haz3lcore.CachedStatics.empty : c.editor.statics,
    dynamics: drop_results ? Language.Dynamics.Map.empty : c.editor.dynamics,
  },
  result: drop_results ? EvalResult.Model.drop_results(c.result) : c.result,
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

  /* `focus` is the DOM focus when the entry was made.

     `gone_chats` are those of the slides `state` has and the page it was taken
     for does not (deleted, or an addition undone). `state` holds no chats, and
     storage holds them by name, which another slide may take. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    /* before the step on the undo stack, after it on the redo stack */
    state,
    /* The slide on which the entry can be restored: where its step ended on
       the undo stack, where it began on the redo stack. They differ if the
       step added or deleted a slide. */
    editor_key: string,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    gone_chats: list((string, Agent.Persistent.t)),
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

  /* Undo/redo keep the live environment (Page.Model.keep_environment), and
     the assistant's state, which is always the present one: an entry holds none
     (see `entry_state`). So is which title, module name and prompt editors are
     open. They also keep the live panel choices and explanation choices:
     changing them takes no undo step, so the snapshot's are only out of
     date. */
  let keep_environment = (~from: Model.state, state: Model.state): Model.state => {
    let settings =
      Settings.Model.keep_non_undoable(
        ~from=from.globals.settings,
        state.globals.settings,
      );
    let editors =
      Editors.Model.with_present_chats(~from=from.editors, state.editors)
      |> Editors.Model.with_present_editing(~from=from.editors);
    (
      phys_equal(settings, state.globals.settings)
      && phys_equal(from.explain_this, state.explain_this)
      && phys_equal(editors, state.editors)
        ? state
        : {
          ...state,
          editors,
          explain_this: from.explain_this,
          globals: {
            ...state.globals,
            settings,
          },
        }
    )
    |> Page.Model.keep_environment(~from);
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
      if (now.globals.settings.instructor_mode
          && !from.globals.settings.instructor_mode) {
        Editors.Store.save_lessons(now.editors);
      };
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

  /* Undo and redo stay within the mode and slide they are asked in: a step
     made elsewhere is refused, and waits until the user is back there. An
     entry is a whole page, so restoring one from another mode would drop the
     mode being left, with the text typed there since. */
  let same_slide = (entry: Model.entry, current: Model.state): bool =>
    String.equal(
      entry.editor_key,
      Editors.Model.editor_key(current.editors),
    );

  let navigate =
      (~schedule_action, ~focus, ~undo, model: Model.t): Updated.t(Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    switch (source) {
    | [{ model: entry, _ } as x, ...rest]
        when same_slide(entry, model.current) =>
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
          state: slim(entry_state(model.current)),
          editor_key: Editors.Model.editor_key(current.editors),
          focus,
          step: entry.step,
          gone_chats,
        };
      Page.Update.sync_tutorial_settings(
        ~imported=false,
        ~schedule_action,
        current,
      );
      let destination =
        push_entry(
          {
            ...x,
            /* no longer the drag's, even if redone while it goes on */
            drag: None,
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
      let gone_chats =
        leave(~records=current.historic, ~from=model.current, current.model);
      switch (current.drag, model.undo_stack) {
      | _ when !current.historic => {
          ...current,
          model: {
            ...model,
            current: current.model,
            /* a caret move */
            tail: Option.is_some(current.edit) ? None : model.tail,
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
            tail: None,
          },
        }
      | (Some(_) | None, _) =>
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
                    state: slim(entry_state(model.current)),
                    editor_key:
                      Editors.Model.editor_key(current.model.editors),
                    focus,
                    step:
                      Option.value_map(
                        edit,
                        ~default=UndoStep.Other,
                        ~f=UndoStep.did,
                      ),
                    gone_chats,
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
