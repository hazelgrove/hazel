open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open Poly;

/* A "Cell" with user-editable text at the top, and evaluation results at the bottom. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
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
  [@deriving (show({with_path: false}), sexp, yojson)]
  type persistent = {
    editor: CodeEditable.Model.persistent,
    result: EvalResult.Model.persistent,
  };

  let persist = (model: t): persistent => {
    editor: model.editor |> CodeEditable.Model.persist,
    result: model.result |> EvalResult.Model.persist,
  };

  let unpersist = (~settings as _=?, {editor, result}: persistent): t => {
    editor: CodeEditable.Model.unpersist(editor),
    result: EvalResult.Model.unpersist(result),
  };

  let unpersist_with =
      (
        ~settings as _=?,
        ~t_cache=?,
        ~m_cache=?,
        ~zipper,
        {editor, result}: persistent,
      )
      : t => {
    editor:
      CodeEditable.Model.unpersist_with(
        ~t_cache?,
        ~m_cache?,
        ~zipper,
        editor,
      ),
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
     debounce. Its persisted result (stepper, theorems) stays its own */
  let with_statics_of = (~from: t, model: t): t => {
    editor: {
      ...model.editor,
      statics: from.editor.statics,
      dynamics: from.editor.dynamics,
    },
    result: {
      ...from.result,
      display: model.result.display,
      theorems: model.result.theorems,
    },
  };

  let map_zipper = (f: Zipper.t => Zipper.t, model: t): t => {
    ...model,
    editor: {
      ...model.editor,
      editor: {
        ...model.editor.editor,
        state: {
          ...model.editor.editor.state,
          zipper: f(model.editor.editor.state.zipper),
        },
      },
    },
  };

  /* a cell's samples: its own and, for a stack cell, the whole program's,
     which win on conflict (they saw real call sites) */
  let samples =
      (~program: option(Language.Dynamics.Map.t), result: EvalResult.Model.t)
      : Language.Dynamics.Map.t => {
    let own = EvalResult.Model.dynamics(result);
    switch (program) {
    | Some(program) => Id.Map.union((_, m, _) => Some(m), program, own)
    | None => own
    };
  };
};

module Update = {
  open Updated;

  [@deriving (show({with_path: false}), sexp, yojson)]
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

  let stepping = (editor: CodeEditable.Model.t) =>
    editor.editor.state.zipper.refractors.stepping
    |> Option.map(~f=(st: Haz3lcore.ProjectorBase.stepping) => st.span);

  /* a stepping drawer takes the rows its stepper needs; true when they
     changed, which the layout must pick up */
  let fit_steps =
      (~settings, result: EvalResult.Model.t, cell: Model.t): (Model.t, bool) => {
    let z = cell.editor.editor.state.zipper;
    switch (z.refractors.stepping, result.probe_steps) {
    | (Some(st), Some(ps)) when ps.span == st.span =>
      let rows = ProbeSteps.rows(~settings, ps);
      rows == st.rows
        ? (cell, false)
        : (
          Model.map_zipper(
            z =>
              Zipper.update_refractors(z, r =>
                {
                  ...r,
                  stepping:
                    Some({
                      ...st,
                      rows,
                    }),
                }
              ),
            cell,
          ),
          true,
        );
    | _ => (cell, false)
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~tail_probe=false,
        ~proofs=Haz3lcore.AutoProbePerform.NoProofs,
        ~is_edited,
        ~statics_mode=StaticsMode.Normal,
        ~compositional=false,
        ~ctx=?,
        ~hide_prim_at=[],
        ~projected: option(Haz3lcore.CachedStatics.t)=?,
        ~extra_dynamics: option(Language.Dynamics.Map.t)=?,
        /* probes outside the program, in code it runs (the library's) */
        ~extra_targets: option(Language.Sample.targets)=?,
        /* the statics the run reads, and how they were cut from these
           (a world's: what its view needs) */
        ~run:
           Haz3lcore.CachedStatics.t =>
           (Haz3lcore.CachedStatics.t, option(Haz3lcore.WorldTree.run))=s =>
                                                                    (s, None),
        ~show_value=?,
        ~queue_worker,
        ~stitch,
        ~ana=?,
        {editor, result}: Model.t,
      )
      : Model.t => {
    /* both passes make the same choices, but for the edit and its
       statics mode */
    let calc = (~is_edited, ~statics_mode=?, result, editor) =>
      CodeEditable.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~tail_probe,
        ~proofs,
        ~is_edited,
        ~statics_mode?,
        ~compositional,
        ~ctx?,
        ~hide_prim_at,
        ~projected?,
        ~stitch,
        ~ana?,
        ~dynamics=Model.samples(~program=extra_dynamics, result),
        ~is_dynamic_term=false,
        editor,
      );
    /* First pass: calculate editor with current dynamics (may be stale) */
    let editor = calc(~is_edited, ~statics_mode, result, editor);
    /* Save probe results reference before result calculation */
    let probes_before = EvalResult.Model.probe_results(result);
    /* Calculate result (may produce new dynamics from worker) */
    let (run_statics, run) = run(editor |> CodeEditable.Model.get_statics);
    let result =
      EvalResult.Update.calculate(
        ~settings={
          ...settings,
          assist: false,
        },
        ~queue_worker,
        ~show_value?,
        ~is_edited,
        ~stepping=stepping(editor),
        ~extra_targets?,
        ~run?,
        run_statics,
        result,
      );
    let (cell, steps_resized) =
      fit_steps(
        ~settings,
        result,
        {
          editor,
          result,
        },
      );
    let editor = cell.editor;
    let proofs_resized =
      !Id.Map.is_empty(editor.editor.state.zipper.refractors.proofs)
      && Theorems.fit(~settings, result.theorems);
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
      has_pending_focus
      || has_pending_cursor
      || dynamics_changed
      || steps_resized
      || proofs_resized;
    needs_second_pass
      ? {
        ...cell,
        /* not an edit, just resolving pending focus/cursor */
        editor: calc(~is_edited=false, result, editor),
      }
      : cell;
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({with_path: false}), sexp, yojson)]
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
        /* stack cells: the whole program's result, and where it takes
           actions. It shows as this cell's (its own never evaluates while
           stacked): samples, test markers, drawers */
        ~master:
           option(
             (EvalResult.Model.t, EvalResult.Update.t => Ui_effect.t(unit)),
           )=?,
        /* arrow-key at the buffer's edge: hosts (e.g. the editor
           stack) route the caret to a neighboring pane */
        ~escape: Util.Direction.t => Ui_effect.t(unit)=_ => Ui_effect.Ignore,
        ~escape_vertical:
           option((Haz3lcore.Action.vertical, int) => Ui_effect.t(unit))=None,
        /* opt out for cells that are not the viewport-culling scope */
        ~cull=true,
        /* drawn over the code, beside its result's */
        ~overlays: list(Node.t)=[],
        model: Model.t,
      ) => {
    let (result, result_inject) =
      switch (master) {
      | Some(m) => m
      | None => (model.result, (a => inject(ResultAction(a))))
      };
    let (footer, result_overlays) =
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
    /* a stepping drawer in this editor renders its result's stepper */
    Haz3lcore.ProbeProj.Settings.steps_view :=
      (
        id =>
          switch (result.probe_steps) {
          | Some(ps) when Id.equal(ps.span.probe_id, id) =>
            ProbeSteps.view(
              ~globals,
              ~inject=a => result_inject(ProbeStepperAction(a)),
              ~focus=f => result_inject(ProbeStepperFocus(f)),
              ~close=inject(MainEditor(Perform(Probe(HideSteps)))),
              ~stepped=
                switch (
                  Haz3lcore.TermData.segment(
                    ps.span.probe_id,
                    model.editor.editor.syntax.term_data,
                  )
                ) {
                | Some(seg) =>
                  ProbeSteps.one_line(
                    Haz3lcore.Printer.of_segment(
                      ~holes="?",
                      ~indent="",
                      ~is_single_line=true,
                      seg,
                    ),
                  )
                | None => ""
                },
              ps,
            )
          | _ => None
          }
      );
    /* the ⇓ drawer, when the program stopped before its last line */
    let tail = model.editor.editor.state.zipper.refractors.tail_target;
    let stop = EvalResult.Model.stopped(~tail, result);
    Option.iter(~f=id => EvalResult.Model.note_stop(id, stop), tail);
    Haz3lcore.ProbeProj.Settings.value_fallback :=
      (
        id =>
          Poly.equal(tail, Some(id))
            ? Option.map(~f=EvalResult.View.stopped_view(~globals), stop)
            : None
      );
    Haz3lcore.ProofProj.Settings.view :=
      (
        id =>
          Theorems.View.view_one(
            ~globals,
            ~inject=a => result_inject(TheoremsAction(a)),
            result.theorems,
            id,
          )
      );
    div(
      ~attrs=[Attr.classes(["cell", locked ? "locked" : "unlocked"])],
      Option.to_list(caption)
      @ [
        CodeEditable.View.view(
          ~globals,
          ~signal=
            locked
              ? _ => Ui_effect.Ignore
              : fun
                | MakeActive =>
                  Ui_effect.Many(
                    [signal(MakeActive(MainEditor))]
                    /* the program takes focus back from a drawer's step */
                    @ (
                      switch (result.probe_steps) {
                      | Some({focus: Some(_), _}) => [
                          result_inject(ProbeStepperFocus(None)),
                        ]
                      | _ => []
                      }
                    )
                    @ (
                      switch (result.theorems.focus) {
                      | Some(_) => [
                          result_inject(TheoremsAction(TheoremFocus(None))),
                        ]
                      | None => []
                      }
                    ),
                  ),
          ~edit_mode=
            locked
              ? EditMode.ReadOnly
              : Editable({
                  inject: action => inject(MainEditor(action)),
                  escape,
                  escape_vertical,
                  take_focus: _ => Ui_effect.Ignore,
                  focus: selected == Some(MainEditor) ? Some() : None,
                }),
          ~overlays=result_overlays(model.editor.editor) @ overlays,
          ~lines,
          ~cull,
          ~dynamics=
            Model.samples(
              ~program=
                Option.map(
                  ~f=((r, _)) => EvalResult.Model.dynamics(r),
                  master,
                ),
              model.result,
            ),
          ~pending_eval_ids=EvalResult.Model.pending_eval_ids(model.result),
          ~show_active_eval=EvalResult.Model.eval_is_pending(model.result),
          model.editor,
        ),
      ]
      @ footer,
    );
  };
};
