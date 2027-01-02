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

  /* Switching modes unloads the entire set of editors. */
  let jumps_for = (~from: Model.state, ~to_: Model.state, jumps) =>
    Poly.equal(
      Editors.Model.mode_of(from.editors),
      Editors.Model.mode_of(to_.editors),
    )
      ? jumps : JumpHistory.empty;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let navigate =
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
      navigate(~import_log, ~get_log_and, ~schedule_action, direction, model)
    | Globals(Undo) =>
      switch (model.undo_stack) {
      | [] =>
        print_endline("Cannot undo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        let current = restore(~from=model.current, x.model.state);
        {
          ...x,
          model: {
            current,
            jumps: jumps_for(~from=model.current, ~to_=current, model.jumps),
            undo_stack: rest,
            redo_stack: [
              {
                ...x,
                model:
                  Model.{
                    state: model.current,
                    focus,
                  },
              },
              ...model.redo_stack,
            ],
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
        let current = restore(~from=model.current, x.model.state);
        {
          ...x,
          model: {
            current,
            jumps: jumps_for(~from=model.current, ~to_=current, model.jumps),
            undo_stack: [
              {
                ...x,
                model:
                  Model.{
                    state: model.current,
                    focus,
                  },
              },
              ...model.undo_stack,
            ],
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
          jumps: JumpHistory.empty,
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
      let jumps =
        if (current.jump) {
          JumpHistory.record(~from=model.current, current.model, model.jumps);
        } else {
          jumps_for(~from=model.current, ~to_=current.model, model.jumps);
        };
      if (current.historic) {
        let new_stack = [
          {
            ...current,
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
            List.filteri(~f=(i, _) => i < capped_undo_stack_size, new_stack);
          } else {
            new_stack;
          };
        {
          ...current,
          model: {
            current: current.model,
            jumps,
            undo_stack,
            redo_stack: [],
          },
        };
      } else {
        {
          ...current,
          model: {
            current: current.model,
            jumps,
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
