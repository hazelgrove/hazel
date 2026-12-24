open Util;
open OptUtil.Syntax;
open Language;
open Poly;

/* The `root` field records the sort of this editor's root context. We
   can't recover it from the zipper alone: an empty zipper has no surviving
   ancestors to infer sort from. Two places need it:
     1. Ancestors.sort falls back to `root` when the ancestor stack is
        empty, which remolding and regrouting rely on to pick Drv(Exp)
        molds inside derivation editors.
     2. Editor.Model.mk(~root) propagates this sort to the term builder so
        the initial zipper is constructed with the correct sort. */
module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Perform.state;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    root: Sort.t,
    state,
    [@opaque]
    syntax: CachedSyntax.t, /* Calculated */
    /* True after an edit that left the caret at a completion site while
     * statics may still be debounced; cleared on non-edit actions (Move,
     * Escape, Select, ...) or once fresh statics have been applied. */
    tydi_pending: bool,
  };

  let mk = (zipper: Zipper.t, ~root): t => {
    root,
    state: {
      zipper,
      col_target: None,
    },
    syntax: CachedSyntax.init(zipper),
    tydi_pending: false,
  };

  /* A copy whose pieces have fresh ids; see Zipper.refresh_ids. */
  let refresh_ids = (model: t): t =>
    mk(Zipper.refresh_ids(model.state.zipper), ~root=model.root);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    root: Sort.t,
    zipper: PersistentZipper.t,
  };

  let persist = (model: t): persistent => {
    root: model.root,
    zipper: model.state.zipper |> PersistentZipper.persist,
  };

  let unpersist = (p: persistent): t =>
    p.zipper |> PersistentZipper.unpersist(~root=p.root) |> mk(~root=p.root);

  let mk_persistent = (zipper: PersistentZipper.t, ~root): persistent => {
    root,
    zipper,
  };

  let to_string = (model: t): string =>
    model.state.zipper |> PersistentZipper.to_string;

  let trailing_hole_ctx =
      (ed: t, info_map: Language.Statics.Map.t): option(Ctx.t) => {
    let* grout =
      ed.state.zipper
      |> Zipper.unselect_and_zip
      |> Segment.convex_grout
      |> List.last;
    Language.Statics.Map.ctx_of(grout.id, info_map);
  };
};

module Update = {
  type t = Action.t;

  let update_col_target =
      (~measured: Measured.t, a: Action.t, state: Model.state): Model.state => {
    let col_target =
      switch (a) {
      | Move(Vertical(Up | Down, _))
      | Select(Resize(Vertical(Up | Down, _))) =>
        switch (state.col_target) {
        | Some(col) => Some(col)
        | None => Some(Zipper.Caret.point(measured, state.zipper).col)
        }
      | _ => None
      };
    {
      ...state,
      col_target,
    };
  };

  let should_clear_buffer =
      (~settings: Language.CoreSettings.t, ~a: Action.t, state: Model.state) => {
    /* We clear the TyDi (unparsed) buffer on every action except Accept.
     * For the LLM (parsed) buffer, we accept resize actions to permit
     * incremental acceptance token-by-token or line-by-line. */
    let is_local_resize = (a: Action.t) =>
      switch (a) {
      | Select(Resize(Local(_))) => true
      | _ => false
      };
    settings.assist
    && settings.statics
    && Selection.is_buffer(state.zipper.selection)
    && a != Buffer(Accept)
    && !(
         Selection.non_empty_parsed_buffer(state.zipper.selection)
         && is_local_resize(a)
       );
  };

  let clear_buffer =
      (
        ~settings: Language.CoreSettings.t,
        ~old_zipper: Zipper.t,
        ~old_statics: CachedStatics.t,
        ~old_dynamics: Dynamics.Map.t,
        ~a: Action.t,
        state: Model.state,
        syntax: CachedSyntax.t,
      )
      : (Model.state, CachedSyntax.t) =>
    if (should_clear_buffer(~settings, ~a, state)) {
      let syntax =
        if (Selection.non_empty_parsed_buffer(old_zipper.selection)) {
          /* If a buffer clear happens above then we must recalculate the
             syntax cache as otherwise the measured, in particular caret_point,
             will be looking for tiles inside the buffer, for example if we try
             to click or move down to dismiss a completion.*/
          CachedSyntax.calculate(
            state.zipper,
            old_statics.info_map,
            old_dynamics,
            ~elaborated=Some(old_statics.elaborated),
            syntax,
          );
        } else {
          syntax;
        };
      (
        {
          ...state,
          zipper: Buffer.buffer_clear(state.zipper),
        },
        CachedSyntax.mark_old(syntax),
      );
    } else {
      (state, syntax);
    };

  let should_pend_tydi =
      (~settings: Language.CoreSettings.t, ~a: Action.t, z: Zipper.t): bool =>
    settings.assist
    && settings.statics
    && Action.is_edit(a)
    && (
      switch (a) {
      | Buffer(Clear | Set(LLM(_)))
      | Copy
      | Move(_)
      | Select(_)
      | Unselect(_) => false
      | Buffer(Accept | Set(TyDi))
      | Reparse
      | Paste(_)
      | Cut
      | Project(_)
      | Destruct(_)
      | Insert(_)
      | Put_down
      | ApplyCompletion(_)
      | Introduce
      | Probe(_)
      | Format(_)
      | AdjustIndent(_, _)
      | ToggleLineComment
      | Structural(_) => true
      }
    )
    && TyDi.can_offer(z);

  let update =
      (
        ~settings: Language.CoreSettings.t,
        a: Action.t,
        old_statics: CachedStatics.t,
        old_dynamics: Dynamics.Map.t,
        { state, syntax, root, tydi_pending: _ }: Model.t,
      )
      : Action.Result.t(Model.t) => {
    open Result.Syntax;

    /* 1. Clear the autocomplete buffer when relevant */
    let (state, syntax) =
      clear_buffer(
        ~settings,
        ~old_zipper=state.zipper,
        ~old_statics,
        ~old_dynamics,
        ~a,
        state,
        syntax,
      );

    /* 2. Record target column if moving up/down */
    let state = update_col_target(~measured=syntax.measured, a, state);

    /* 3. Update the zipper */
    let+ zipper =
      Perform.go(~settings, ~statics=old_statics, ~syntax, a, state, ~root);

    /* No edit, but the model of a projector in the code is part of it. Those of
     * probes are among the cache's `sources`. */
    let syntax =
      switch (a) {
      | Project(SetModel(_, kind, _, _) | ResetModel(_, kind, _))
          when !ProjectorCore.Kind.is_refractor(kind) =>
        CachedSyntax.mark_old(syntax)
      /* others that change the code are edits, for which `calculate` does it */
      | _ => syntax
      };

    Model.{
      root,
      state: {
        ...state,
        zipper:
          Zipper.update_refractors(zipper, r =>
            {
              ...r,
              line_edited: Action.is_program_edit(a),
            }
          ),
      },
      syntax,
      tydi_pending: should_pend_tydi(~settings, ~a, zipper),
    };
  };

  let calculate =
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: AutoProbe.t,
        ~is_edited,
        ~statics_fresh=?,
        /* the run that new_dynamics come from */
        ~run: Dynamics.run,
        statics: CachedStatics.t,
        new_dynamics: Dynamics.Map.t,
        { syntax, state, root, tydi_pending }: Model.t,
      )
      : Model.t => {
    let statics_fresh =
      switch (statics_fresh) {
      | Some(b) => b
      | None => !phys_equal(statics.info_map, syntax.sources.statics)
      };

    /* 1. Recalculate the autocomplete buffer if necessary: on edits, and
     * once when debounced statics catch up to an earlier edit whose caret
     * is still at a completion site (tydi_pending).
     * Uses ci_for_completion (which prefers the left-neighbor tile,
     * falling back to ci_of) so that the automatic post-edit buffer
     * recompute is consistent with Perform.go's explicit
     * Buffer(Set(TyDi)) path. */
    let (zipper, buffer_changed) =
      if (settings.assist
          && settings.statics
          && (is_edited || tydi_pending && statics_fresh)) {
        let base_z =
          is_edited
            ? state.zipper : Zipper.clear_unparsed_buffer(state.zipper);
        let next_z =
          TyDi.can_offer(base_z)
            ? Buffer.set_tydi_buffer(
                Indicated.ci_for_completion(base_z, statics.info_map),
                base_z,
              )
            : base_z;
        let changed =
          !
            Option.equal(
              String.equal,
              TyDi.get_unparsed_buffer(state.zipper),
              TyDi.get_unparsed_buffer(next_z),
            );
        changed ? (next_z, true) : (state.zipper, false);
      } else {
        (state.zipper, false);
      };
    let tydi_pending =
      tydi_pending && !statics_fresh && settings.assist && settings.statics;

    /* 2. Recalculate syntax cache. `CachedSyntax.calculate` detects
     * input changes (its `sources`) and chooses
     * between full `mk`, shape-only refresh, or cheap selection-only
     * update — so callers don't need to plumb "statics changed" signals.
     * When late statics change the completion buffer, mark syntax old so
     * the buffer piece enters segment and measured; otherwise keep syntax
     * reusable so no-suggestion refreshes skip full CachedSyntax.mk. */
    let syntax =
      is_edited || buffer_changed ? CachedSyntax.mark_old(syntax) : syntax;
    let syntax =
      CachedSyntax.calculate(
        zipper,
        statics.info_map,
        new_dynamics,
        ~elaborated=Some(statics.elaborated),
        syntax,
      );

    /* 3. Probe effects: collision cleanup, auto-probe placement,
     *    step-into focus resolution, and cursor reset. May mutate
     *    refractors (manuals/ephemerals). */
    let zipper =
      ProbeFocus.editor_effects(
        ~autoprobe_mode,
        ~run,
        ~syntax,
        ~info_map=statics.info_map,
        ~dynamics=new_dynamics,
        zipper,
      );

    /* 4. Those can have moved the sample focus or placed probes, and the view
     * draws the drawers as they are now. */
    let syntax =
      CachedSyntax.calculate(
        zipper,
        statics.info_map,
        new_dynamics,
        ~elaborated=Some(statics.elaborated),
        syntax,
      );

    Model.{
      root,
      state: {
        ...state,
        zipper,
      },
      syntax,
      tydi_pending,
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
