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

  /* The same lazy outline follows a slide through edits and renames.
     Compare corresponding positions on the ordinary undo path. If a
     slide moved, index by identity once without opening dormant slides.
     A replacement with the same name cannot inherit the old view. */
  let stack_lookup = (slides: list(ScratchMode.Scratchpad.t)) => {
    let displaced =
      lazy({
        let index = PhysMemo.create();
        let lookup = (outline, default) =>
          PhysMemo.find_or_add(index, outline, ~compute=() => default);
        List.iter(slides, ~f=slide =>
          switch (slide.kind) {
          | Drv(_) => ()
          | Code(c) => ignore(lookup(c.outline, Some(c.stack)))
          }
        );
        outline => lookup(outline, None);
      });
    (remaining: list(ScratchMode.Scratchpad.t), outline) =>
      switch (remaining) {
      | [{ kind: Code(c), _ }, ..._] when phys_equal(c.outline, outline) =>
        Some(c.stack)
      | _ => Lazy.force(displaced, outline)
      };
  };

  let keep_cells = (from: Editors.Model.t, saved: Editors.Model.t) => {
    let merge = (live: ScratchMode.Model.t, prior: ScratchMode.Model.t, pack) => {
      let changed = ref(false);
      let stack_for = stack_lookup(live.scratchpads);
      let (_, scratchpads) =
        List.fold_mapi(
          prior.scratchpads, ~init=live.scratchpads, ~f=(i, remaining, old) =>
          (
            List.drop(remaining, 1),
            switch (old.kind) {
            | Drv(_) => old
            | Code(code) =>
              switch (stack_for(remaining, code.outline)) {
              | Some(stack)
                  when
                    !phys_equal(stack, code.stack)
                    && !(
                         List.is_empty(stack.ids)
                         && List.is_empty(code.stack.ids)
                       ) =>
                changed := true;
                let stack =
                  i == prior.current
                    ? CellStack.restore_focus(~saved=code.stack, stack)
                    : stack;
                {
                  ...old,
                  kind:
                    Code({
                      ...code,
                      stack,
                      editor: CellStack.keep_zoom(stack, code.editor),
                    }),
                };
              | _ => old
              }
            },
          )
        );
      changed^
        ? pack({
            ...prior,
            scratchpads,
          })
        : saved;
    };
    switch (from, saved) {
    | (Scratch(live), Scratch(prior)) =>
      merge(live, prior, m => Scratch(m))
    | (Documentation(live), Documentation(prior)) =>
      merge(live, prior, m => Documentation(m))
    /* Only these two decks own pane stacks. Across modes the live deck
       cannot identify a slide in the saved mode. */
    | _ => saved
    };
  };

  /* Undo and redo replace the page without Editors.Update.update. */
  let restore = (~from: Model.state, state: Model.state): Model.state => {
    SampleAnchor.restore_focus();
    let editors = keep_cells(from.editors, state.editors);
    let state =
      phys_equal(editors, state.editors)
        ? state
        : {
          ...state,
          editors,
        };
    Editors.Store.save_left(~from=from.editors, state.editors);
    /* Both panel widths and visibility are view preferences. Restoring
       an edit must leave them as the user set them. */
    let { sidebar_width, outline_width, outline_visible, _ }: Settings.Model.t =
      from.globals.settings;
    let prior = state.globals.settings;
    let state =
      Int.equal(prior.sidebar_width, sidebar_width)
      && Int.equal(prior.outline_width, outline_width)
      && Option.equal(Bool.equal, prior.outline_visible, outline_visible)
        ? state
        : {
          ...state,
          globals: {
            ...state.globals,
            settings: {
              ...prior,
              sidebar_width,
              outline_width,
              outline_visible,
            },
          },
        };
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
        {
          ...x,
          model: {
            current: restore(~from=model.current, x.model.state),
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
