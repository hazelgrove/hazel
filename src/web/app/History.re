open Util;

/* compacted snapshots still hold zippers, frozen ctxs and master
   segments: a deep stack runs out of memory on large programs */
let capped_undo_stack_size = 250;

/* snapshots drop derived caches (syntax, statics, eval states), which
   would pin memory per edit; restore rebuilds them from the zipper:
   syntax via the mark_old dummy, statics on the next edited calculate,
   results by re-evaluating. (Ported from Andrew's 6010128b7d on the
   modular editors: here, every slider edit of Full Body pinned about
   87 MB, as the stack was uncapped by default.) */
let dummy_syntax =
  lazy(
    Haz3lcore.CachedSyntax.mark_old(
      Haz3lcore.CachedSyntax.init(
        Haz3lcore.Zipper.unzip(
          ~direction=Left,
          [
            Haz3lcore.Piece.Grout({
              id: Haz3lcore.Id.mk(),
              shape: Convex,
            }),
          ],
        ),
      ),
    )
  );

let compact_cell = (c: CellEditor.Model.t): CellEditor.Model.t => {
  editor: {
    editor: {
      ...c.editor.editor,
      syntax: Lazy.force(dummy_syntax),
    },
    statics: Haz3lcore.CachedStatics.empty,
    dynamics: Language.Dynamics.Map.empty,
    context_menu: c.editor.context_menu,
  },
  /* what autosave keeps (stepper position, theorem progress) survives
     undo; the value re-evaluates */
  result: EvalResult.Model.unpersist(EvalResult.Model.persist(c.result)),
};

let compact_scratch = (m: ScratchMode.Model.t): ScratchMode.Model.t => {
  ...m,
  scratchpads:
    List.map(
      (sp: ScratchMode.Scratchpad.t) =>
        switch (sp.kind) {
        | Code({editor, _} as code) => {
            ...sp,
            kind:
              Code({
                ...code,
                editor: compact_cell(editor),
              }),
          }
        | Drv(_) => sp
        },
      m.scratchpads,
    ),
};

let compact = (m: Page.Model.t): Page.Model.t => {
  ...m,
  editors:
    switch (m.editors) {
    | Scratch(sm) => Scratch(compact_scratch(sm))
    | Documentation(sm) => Documentation(compact_scratch(sm))
    | (Tutorial(_) | Exercises(_) | Config(_)) as e => e
    },
};

/* the newest entry of each stack stays whole, so the latest undo or redo
   restores without rebuilding (on Full Body, compacted, about an edit's
   time); it is compacted when the next one is pushed above it. One page
   model more, at most two. */
let compact_head =
    (stack: list(Updated.t(Page.Model.t))): list(Updated.t(Page.Model.t)) =>
  switch (stack) {
  | [] => []
  | [x, ...rest] => [
      {
        ...x,
        model: compact(x.model),
      },
      ...rest,
    ]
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

  let reset = (~font_metrics=?, ()) => {
    current: Page.Model.reset(~font_metrics?, ()),
    undo_stack: [],
    redo_stack: [],
  };
};

module Update = {
  open Updated;

  /* Undo/redo keep the live environment (font metrics, held modifiers,
     viewport) rather than the snapshot's: a snapshot from before the first
     font measurement, or before a zoom, holds stale metrics. The culling
     range belongs to the live editor, so it is kept only when the restored
     state shows the same editor; otherwise it is reset to None for
     Main.seed_visible_rows to re-measure, as Page.update_model does on a
     slide or mode switch. */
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
      ? state
      : {
        ...state,
        globals: {
          ...g,
          font_metrics: f.font_metrics,
          meta_down: f.meta_down,
          visible_rows,
        },
      };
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
            current: keep_environment(~from=model.current, x.model.state),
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
              ...compact_head(model.redo_stack),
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
            current: keep_environment(~from=model.current, x.model.state),
            undo_stack: [
              {
                ...x,
                model:
                  Model.{
                    state: model.current,
                    focus,
                  },
              },
              ...compact_head(model.undo_stack),
            ],
            redo_stack: rest,
          },
        };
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
          ...compact_head(model.undo_stack),
        ];
        /* capped even when cap_undo_stack is off */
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
