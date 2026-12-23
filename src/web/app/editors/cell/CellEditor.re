open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open Poly;

/* A "Cell" with user-editable text at the top, and evaluation results at the bottom. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: CodeEditable.Model.t,
    result: EvalResult.Model.t,
  };

  let mk = editor => {
    editor: {
      editor,
      statics: CachedStatics.empty,
      dynamics: Language.Dynamics.Map.empty,
      context_menu: None,
    },
    result: EvalResult.Model.init,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    editor: CodeEditable.Model.persistent,
    result: EvalResult.Model.persistent,
  };

  let persist = (model: t): persistent => {
    editor: model.editor |> CodeEditable.Model.persist,
    result: model.result |> EvalResult.Model.persist,
  };

  let unpersist = (~settings as _=?, { editor, result }: persistent): t => {
    editor: CodeEditable.Model.unpersist(editor),
    result: EvalResult.Model.unpersist(result),
  };

  /* A cell holding a slide's stored source, with an un-run result.
     Slide sources are text-backed zippers (see PersistentZipper). */
  let from_persistent_zipper = (~root, zipper: PersistentZipper.t): persistent => {
    editor: zipper |> Editor.Model.mk_persistent(~root),
    result: EvalResult.Model.init |> EvalResult.Model.persist,
  };

  let to_string = (model: t) => model.editor |> CodeEditable.Model.to_string;

  /* [model] with [from]'s incremental caches (CachedSyntax.with_caches_of) */
  let with_caches_of = (~from: t, model: t): t => {
    ...model,
    editor: {
      ...model.editor,
      editor: {
        ...model.editor.editor,
        syntax:
          CachedSyntax.with_caches_of(
            ~from=from.editor.editor.syntax,
            model.editor.editor.syntax,
          ),
      },
    },
  };

  /* [model] showing [from]'s statics and run until it's analyzed, as
     after a keystroke: an undone or redone program waits for the typing
     debounce. Its persisted result (stepper, theorems) stays its own.
     Each field named, so a new one is placed here */
  let with_statics_of = (~from: t, model: t): t => {
    editor: {
      ...model.editor,
      statics: from.editor.statics,
      dynamics: from.editor.dynamics,
    },
    result: {
      cached_settings: from.result.cached_settings,
      elab: from.result.elab,
      cached_targets: from.result.cached_targets,
      result: from.result.result,
      dynamics: from.result.dynamics,
      incr_eval: from.result.incr_eval,
      predicted_reuse: from.result.predicted_reuse,
      streaming_outbox: from.result.streaming_outbox,
      streaming_state: from.result.streaming_state,
      pending_eval_ids: from.result.pending_eval_ids,
      display: model.result.display,
      theorems: model.result.theorems,
    },
  };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor(CodeEditable.Update.t)
    | ResultAction(EvalResult.Update.t);

  let update = (~settings, action, model: Model.t) => {
    switch (action) {
    | MainEditor(action) =>
      let* editor =
        CodeEditable.Update.update(~settings, action, model.editor);
      {
        ...model,
        editor,
      };
    | ResultAction(action) =>
      let updated =
        EvalResult.Update.update(
          ~settings={
            ...settings,
            core: {
              ...settings.core,
              assist: false,
            },
          },
          action,
          model.result,
        );
      /* If the editor has pending_probe_cursor, force recalculation so
         resolve_pending_probe_cursor can run with the new dynamics */
      let needs_recalc =
        Option.is_some(
          model.editor.editor.state.zipper.refractors.pending_probe_cursor,
        );
      {
        ...updated,
        recalculate: updated.recalculate || needs_recalc,
        model: {
          ...model,
          result: updated.model,
        },
      };
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~is_edited,
        ~statics_mode=StaticsMode.Normal,
        ~compositional=false,
        ~queue_worker,
        ~stitch,
        ~ana=?,
        { editor, result }: Model.t,
      )
      : Model.t => {
    /* both passes make the same choices, but for the edit and its
       statics mode */
    let calc = (~is_edited, ~statics_mode=?, result, editor) =>
      CodeEditable.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~statics_mode?,
        ~compositional,
        ~stitch,
        ~ana?,
        ~dynamics=EvalResult.Model.dynamics(result),
        ~is_dynamic_term=false,
        editor,
      );
    /* First pass: calculate editor with current dynamics (may be stale) */
    let editor = calc(~is_edited, ~statics_mode, result, editor);
    /* Save probe results reference before result calculation */
    let probes_before = EvalResult.Model.probe_results(result);
    /* Calculate result (may produce new dynamics from worker) */
    let result =
      EvalResult.Update.calculate(
        ~settings={
          ...settings,
          assist: false,
        },
        ~queue_worker,
        ~is_edited,
        editor |> CodeEditable.Model.get_statics,
        result,
      );
    /* Detect if dynamics changed (ensures cursor aligns with render-time dynamics).
     * Compare inner maps, not Option wrappers (Option.map creates new Some each call) */
    let probes_after = EvalResult.Model.probe_results(result);
    let dynamics_changed =
      switch (probes_before, probes_after) {
      | (None, None) => false
      | (Some(a), Some(b)) => !phys_equal(a, b)
      | _ => true
      };
    /* Second pass: if there's a pending focus, pending_probe_cursor waiting
       for dynamics, or dynamics changed since the first pass */
    let has_pending_focus =
      Option.is_some(
        editor.editor.state.zipper.refractors.sample_focus.pending_focus,
      );
    let has_pending_cursor =
      Option.is_some(
        editor.editor.state.zipper.refractors.pending_probe_cursor,
      );
    let needs_second_pass =
      has_pending_focus || has_pending_cursor || dynamics_changed;
    {
      /* not an edit, just resolving pending focus/cursor */
      editor:
        needs_second_pass ? calc(~is_edited=false, result, editor) : editor,
      result,
    };
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor
    | Result(EvalResult.Selection.t);

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    switch (selection) {
    | MainEditor =>
      let+ ci =
        CodeEditable.Selection.get_cursor_info(
          ~inject=a => inject(MainEditor(a)),
          ~selection=(),
          model.editor,
        );
      Update.MainEditor(ci);
    | Result(selection) =>
      let+ ci =
        EvalResult.Selection.get_cursor_info(
          ~inject=a => inject(ResultAction(a)),
          ~selection,
          model.result,
        );
      Update.ResultAction(ci);
    };
  };

  let jump_to_tile = (tile, model: Model.t): option((Update.t, t)) => {
    CodeEditable.Selection.jump_to_tile(tile, model.editor)
    |> Option.map(~f=x => (Update.MainEditor(x), MainEditor));
  };
};

module View = {
  type event =
    | MakeActive(Selection.t);

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Selection.t),
        ~caption: option(Node.t)=?,
        ~result_kind=?,
        ~locked=false,
        ~lines=false,
        /* opt out for cells that are not the viewport-culling scope */
        ~cull=true,
        /* opt out for cells that are as wide as their code, which then has
           nowhere to scroll */
        ~scroll_code=true,
        model: Model.t,
      ) => {
    let result = model.result;
    let result_inject = a => inject(ResultAction(a));
    let (footer, overlays) =
      EvalResult.View.view(
        ~globals={
          ...globals,
          settings: {
            ...globals.settings,
            core: {
              ...globals.settings.core,
              assist: false,
            },
          },
        },
        ~signal=
          fun
          | MakeActive(a) => signal(MakeActive(Result(a)))
          | JumpTo(id) =>
            Effect.Many([
              signal(MakeActive(MainEditor)),
              inject(MainEditor(Perform(Move(Goal(TileId(id)))))),
            ]),
        ~inject=result_inject,
        ~selected={
          switch (selected) {
          | Some(Result(a)) => Some(a)
          | _ => None
          };
        },
        ~result_kind?,
        ~locked,
        result,
      );
    let editor =
      CodeEditable.View.view(
        ~globals,
        ~signal=
          locked
            ? _ => Ui_effect.Ignore
            : fun
              | MakeActive => signal(MakeActive(MainEditor)),
        ~edit_mode=
          locked
            ? EditMode.ReadOnly
            : Editable({
                inject: action => inject(MainEditor(action)),
                escape: _ => Ui_effect.Ignore,
                take_focus: _ => Ui_effect.Ignore,
                focus: selected == Some(MainEditor) ? Some() : None,
              }),
        ~overlays=overlays(model.editor.editor),
        ~lines,
        ~cull,
        ~dynamics=EvalResult.Model.dynamics(model.result),
        ~predicted_reuse=EvalResult.Model.predicted_reuse(model.result),
        ~pending_eval_ids=EvalResult.Model.pending_eval_ids(model.result),
        ~show_active_eval=EvalResult.Model.eval_is_pending(model.result),
        model.editor,
      );
    div(
      ~attrs=[Attr.classes(["cell", locked ? "locked" : "unlocked"])],
      Option.to_list(caption)
      @ [
        /* The code scrolls sideways in this box (cell.css), so a long line
         * widens neither the cell nor the result views in the footer. */
        scroll_code
          ? div(
              ~attrs=[Attr.class_(Util.JsUtil.CodeScroll.class_name)],
              [editor],
            )
          : editor,
      ]
      @ footer,
    );
  };
};
