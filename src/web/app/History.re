open Util;

let capped_undo_stack_size = 250;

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
    jumps: JumpHistory.t,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    jumps: JumpHistory.empty,
    undo_stack: [],
    redo_stack: [],
  };

  let reset = () => {
    current: Page.Model.reset(),
    jumps: JumpHistory.empty,
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo and redo replace the page without Editors.Update.update. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    SampleAnchor.restore_focus();
    Editors.Store.save_left(~from=from.editors, state.editors);
    Page.Model.keep_environment(~from, state);
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let travel =
      (~import_log, ~get_log_and, ~schedule_action, direction, model: Model.t) =>
    switch (JumpHistory.travel(direction, model.current, model.jumps)) {
    | None => return_quiet(model)
    | Some(({ change, selection, move }, jumps)) =>
      let page =
        switch (change) {
        | None => return_quiet(model.current)
        | Some(action) =>
          Page.Update.update_model(
            ~import_log,
            ~get_log_and,
            ~schedule_action,
            Editors(action),
            model.current,
          )
        };
      let moved =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          Editors(move),
          {
            ...page.model,
            selection,
          },
        );
      Haz3lcore.FocusEffect.schedule_cell();
      {
        ...moved,
        historic: false,
        jump: false,
        is_edit: moved.is_edit || page.is_edit,
        scroll: Always,
        model: {
          ...model,
          current: moved.model,
          jumps,
        },
      };
    };

  let navigate = (~focus, ~undo, model: Model.t) => {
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
      let current = restore(~from=model.current, entry.state);
      let left =
        Model.{
          state: model.current,
          focus,
        };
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
            ...model,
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
    | Globals(Navigate(direction)) =>
      travel(~import_log, ~get_log_and, ~schedule_action, direction, model)
    | Globals(Undo) => navigate(~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~focus, ~undo=false, model)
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
          jumps: JumpHistory.empty,
          undo_stack: [],
          redo_stack: [],
        };
      /* Page owns the history decision for every other update, including
         a rejected import, which returns a quiet update. */
      | _ =>
        let jumps =
          if (updated.jump) {
            JumpHistory.record(~from=model.current, current, model.jumps);
          } else {
            /* Switching modes unloads the entire set of editors. */
            switch (action) {
            | Editors(SwitchMode(_) | ShowConfig(_))
                when
                  !
                    Poly.equal(
                      Editors.Model.mode_of(model.current.editors),
                      Editors.Model.mode_of(current.editors),
                    ) => JumpHistory.empty
            | _ => model.jumps
            };
          };
        if (updated.historic) {
          let new_stack = [
            {
              ...updated,
              model:
                Model.{
                  state: model.current,
                  focus,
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
            jumps,
            undo_stack,
            redo_stack: [],
          };
        } else {
          {
            ...model,
            current,
            jumps,
          };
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
