open Util;

let capped_undo_stack_size = 250;

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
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

  let reset = (~font_metrics=?, ()) => {
    current: Page.Model.reset(~font_metrics?, ()),
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo and redo stay in the current mode, and on the current lesson
     (tutorial or exercise slide). Scratch and documentation slides are
     parts of one document: adding or deleting one stays undoable. */
  let same_slide = (a: Model.state, b: Model.state): bool =>
    switch (a.editors, b.editors) {
    | (Tutorial(_), Tutorial(_))
    | (Exercises(_), Exercises(_)) =>
      String.equal(
        Editors.Model.editor_key(a.editors),
        Editors.Model.editor_key(b.editors),
      )
    | (Scratch(_), Scratch(_))
    | (Documentation(_), Documentation(_))
    | (Config(_), Config(_)) => true
    /* Different modes: a mode's entries are never restored from another */
    | (
        Scratch(_) | Documentation(_) | Exercises(_) | Config(_) | Tutorial(_),
        _,
      ) =>
      false
    };

  /* Entries are whole pages, so restoring one would also roll back the
     other slides' carets and evaluation results (their ✔). Both states are
     on the same slide (same_slide), so s.current is in range for f. */
  let keep_other_slides =
      (~from: Model.state, state: Model.state): Model.state =>
    switch (from.editors, state.editors) {
    | (Tutorial(f), Tutorial(s)) => {
        ...state,
        editors:
          Tutorial({
            ...s,
            exercises:
              ListUtil.put_nth(
                s.current,
                List.nth_exn(s.exercises, s.current),
                f.exercises,
              ),
          }),
      }
    | (Exercises(f), Exercises(s)) => {
        ...state,
        editors:
          Exercises({
            ...s,
            exercises:
              ListUtil.put_nth(
                s.current,
                List.nth_exn(s.exercises, s.current),
                f.exercises,
              ),
          }),
      }
    | (
        Scratch(_) | Documentation(_) | Exercises(_) | Config(_) | Tutorial(_),
        _,
      ) => state
    };

  /* Take the newest entry for the current slide (or mode), leaving the rest
     of the stack in order. */
  let take_for_slide =
      (stack: list(Updated.t(Model.entry)), current: Model.state)
      : option((Updated.t(Model.entry), list(Updated.t(Model.entry)))) => {
    let rec go = (seen, rest: list(Updated.t(Model.entry))) =>
      switch (rest) {
      | [] => None
      | [x, ...xs] =>
        if (same_slide(x.model.state, current)) {
          Some((x, List.rev_append(seen, xs)));
        } else {
          go([x, ...seen], xs);
        }
      };
    go([], stack);
  };

  /* Undo/redo keep the live environment (font metrics, held modifiers,
     viewport, settings and the settings filter) rather than the snapshot's:
     a snapshot from before the first font measurement, or before a zoom,
     holds stale metrics, and settings changes are not undo steps
     (Settings.Update). The culling range belongs to the live editor, so it
     is kept only when the restored state shows the same editor; otherwise it
     is reset to None for Main.seed_visible_rows to re-measure, as
     Page.update_model does on a slide or mode switch. */
  let keep_environment = (~from: Model.state, state: Model.state): Model.state => {
    let (f, g) = (from.globals, state.globals);
    let visible_rows =
      String.equal(
        Editors.Model.editor_key(from.editors),
        Editors.Model.editor_key(state.editors),
      )
        ? f.visible_rows : None;
    FontMetrics.equal(f.font_metrics, g.font_metrics)
    && Bool.equal(f.meta_down, g.meta_down)
    && Option.equal(Globals.VisibleRows.equal, visible_rows, g.visible_rows)
    && phys_equal(f.settings, g.settings)
    && String.equal(f.settings_filter, g.settings_filter)
      ? state
      : {
        ...state,
        globals: {
          ...g,
          font_metrics: f.font_metrics,
          meta_down: f.meta_down,
          visible_rows,
          settings_filter: f.settings_filter,
          settings: f.settings,
        },
      };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Page.Update.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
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
      switch (take_for_slide(model.undo_stack, model.current)) {
      | Some((x, rest)) =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        let settings_changed =
          !
            phys_equal(
              model.current.globals.settings,
              x.model.state.globals.settings,
            );
        {
          ...x,
          is_edit: x.is_edit || settings_changed,
          recalculate: x.recalculate || settings_changed,
          model: {
            current:
              x.model.state
              |> keep_other_slides(~from=model.current)
              |> keep_environment(~from=model.current),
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
      | None => model |> Updated.return_quiet
      }
    | Globals(Redo) =>
      switch (take_for_slide(model.redo_stack, model.current)) {
      | Some((x, rest)) =>
        Haz3lcore.FocusEffect.restore(x.model.focus);
        let settings_changed =
          !
            phys_equal(
              model.current.globals.settings,
              x.model.state.globals.settings,
            );
        {
          ...x,
          is_edit: x.is_edit || settings_changed,
          recalculate: x.recalculate || settings_changed,
          model: {
            current:
              x.model.state
              |> keep_other_slides(~from=model.current)
              |> keep_environment(~from=model.current),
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
      | None => model |> Updated.return_quiet
      }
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
