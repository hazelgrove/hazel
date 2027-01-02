open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type snapshot = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    target: snapshot,
    departed: option(snapshot),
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

  let same_mode = (a: Model.state, b: Model.state) =>
    EditorMode.equal(
      Editors.Model.mode_of(a.editors),
      Editors.Model.mode_of(b.editors),
    );

  /* Normally the live page is the other end of the top edit. Once we
     leave its mode that page is no longer available. Remember it on
     the edit itself, even if we visit several modes before returning. */
  let other_end = (here: Model.snapshot, edit: Model.entry) =>
    switch (edit.departed) {
    | None => here
    | Some(saved) =>
      switch (
        Editors.Model.resume(~saved=saved.state.editors, here.state.editors)
      ) {
      | None => saved
      | Some(editors) => {
          ...here,
          state: {
            ...here.state,
            editors,
          },
        }
      }
    };

  let leave =
      (here: Model.snapshot, next, stack: list(Updated.t(Model.entry))) =>
    switch (stack) {
    | [x, ...rest] when !same_mode(here.state, next) =>
      let departed = Some(other_end(here, x.model));
      [
        {
          ...x,
          model: {
            ...x.model,
            departed,
          },
        },
        ...rest,
      ];
    | []
    | [_, ..._] => stack
    };

  /* Undo and redo bypass Editors.Update. Save the mode we leave, then
     account for any off-screen slides changed in the mode we restore.
     Protect the next opposite edit before covering it with this one. */
  let restore = (here: Model.snapshot, x: Updated.t(Model.entry), stack) => {
    let state = x.model.target.state;
    let target = other_end(here, x.model);
    /* Even the same editor can have a request for different code, for
       example after leaving its mode and returning before Redo. */
    WorkerClient.cancel();
    Haz3lcore.FocusEffect.restore(x.model.target.focus);
    SampleAnchor.restore_focus();
    Editors.Store.save_left(~from=here.state.editors, state.editors);
    if (!same_mode(here.state, target.state)) {
      Editors.Store.save_left(~from=target.state.editors, state.editors);
    };
    /* Keep lesson bookkeeping and sample settings in sync. The snapshot
       already has the Auto Probe choice, including any manual change. */
    ignore(Page.Model.sync_lesson(~from=here.state, state.editors));
    let current = Page.Model.keep_environment(~from=here.state, state);
    let reverse = {
      ...x,
      model:
        Model.{
          target,
          departed: None,
        },
    };
    (current, [reverse, ...leave(here, state, stack)]);
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let navigate = (~here: Model.snapshot, ~undo: bool, model: Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    switch (source) {
    | [] =>
      print_endline(undo ? "Cannot undo" : "Cannot redo");
      model |> Updated.raise_invalid_action;
    | [x, ...rest] =>
      let (current, destination) = restore(here, x, destination);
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
    let here =
      Model.{
        state: model.current,
        focus: Haz3lcore.FocusEffect.capture(),
      };
    switch (action) {
    | Globals(Undo) => navigate(~here, ~undo=true, model)
    | Globals(Redo) => navigate(~here, ~undo=false, model)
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
          let new_stack = [
            {
              ...updated,
              model:
                Model.{
                  target: here,
                  departed: None,
                },
            },
            ...model.undo_stack,
          ];
          let undo_stack =
            if (model.current.globals.settings.cap_undo_stack) {
              List.filteri(
                ~f=(i, _) => i < capped_undo_stack_size,
                new_stack,
              );
            } else {
              new_stack;
            };
          Model.{
            current,
            undo_stack,
            redo_stack: [],
          };
        } else {
          Model.{
            current,
            undo_stack: leave(here, current, model.undo_stack),
            redo_stack: leave(here, current, model.redo_stack),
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
