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
    /* The last edit still owns the caret and awaits a checked offer. */
    awaiting_offer: bool,
    [@opaque]
    syntax: CachedSyntax.t /* Calculated */
  };

  /* Use the samples behind the drawn editor, including while the next
     evaluation is still pending. */
  let shown = (e: t) =>
    ProbeFocus.shown_of(~dynamics=e.syntax.sources.dynamics, e.state.zipper);

  let mk = (zipper: Zipper.t, ~root): t => {
    root,
    state: {
      zipper,
      col_target: None,
    },
    awaiting_offer: false,
    syntax: CachedSyntax.init(~root, zipper),
  };

  /* A copy to live beside the original: its pieces have fresh ids, and a
     completion that was not accepted stays behind. */
  let refresh_ids = (model: t): t =>
    mk(
      Zipper.refresh_ids(Buffer.buffer_clear(model.state.zipper)),
      ~root=model.root,
    );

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
        ~root,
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
            ~root,
            ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
            state.zipper,
            PageStatics.of_cache(old_statics),
            old_dynamics,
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

  let update =
      (
        ~check_rename=?,
        ~settings: Language.CoreSettings.t,
        a: Action.t,
        old_statics: CachedStatics.t,
        old_dynamics: Dynamics.Map.t,
        { state, syntax, root, _ }: Model.t,
      )
      : Action.Result.t(Model.t) => {
    open Result.Syntax;

    /* 1. Clear the autocomplete buffer when relevant */
    let (state, syntax) =
      clear_buffer(
        ~settings,
        ~root,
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
      Perform.go(
        ~check_rename?,
        ~settings,
        ~statics=old_statics,
        ~syntax,
        ~missing_shards=?syntax.old ? None : Some(syntax.missing_shards),
        a,
        state,
        ~root,
      );

    /* No edit, but the model of a projector in the code is part of it. Those of
     * probes are among the cache's `sources`. */
    let syntax =
      switch (a) {
      | Project(SetModel(_, kind, _, _) | ResetModel(_, kind, _))
          when !ProjectorCore.Kind.is_refractor(kind) =>
        CachedSyntax.mark_old(syntax)
      /* A second action can reach calculate first, without the edit
         flag. The syntax still belongs to the previous zipper. */
      | _ when Action.is_edit(a) => CachedSyntax.mark_old(syntax)
      | _ => syntax
      };

    Model.{
      root,
      awaiting_offer: false,
      state: {
        ...state,
        zipper:
          Zipper.update_refractors(zipper, r =>
            {
              ...r,
              line_edited: Action.is_program_edit(a),
              stepping: Action.is_program_edit(a) ? None : r.stepping,
            }
          ),
      },
      syntax,
    };
  };

  let calculate =
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: AutoProbe.t,
        ~tail_probe=false,
        ~is_edited,
        /* the run that new_dynamics come from */
        ~run: Dynamics.run,
        statics: CachedStatics.t,
        new_dynamics: Dynamics.Map.t,
        { syntax, state, root, awaiting_offer }: Model.t,
      )
      : Model.t => {
    /* 1. Recalculate the autocomplete buffer if necessary.
     * Uses ci_for_completion (which prefers the left-neighbor tile,
     * falling back to ci_of) so that the automatic post-edit buffer
     * recompute is consistent with Perform.go's explicit
     * Buffer(Set(TyDi)) path. TyDi reads the zip the syntax then takes,
     * when it sets no buffer, so their completions share the memo. */
    let source = PageStatics.of_cache(statics);
    /* ProbeFocus consumes line_edited before the check arrives. Keep
       the offer independently until a key moves or dismisses it. */
    let waiting = PageStatics.pending(source);
    let tydi =
      settings.assist
      && settings.statics
      && (is_edited || awaiting_offer && !waiting);
    let segment =
      tydi && state.zipper.selection.mode != Buffer(Unparsed)
        ? Some(Zipper.unselect_and_zip(state.zipper)) : None;
    let zipper =
      tydi
        ? Buffer.set_tydi_buffer(
            ~root,
            ~seg=?segment,
            Indicated.ci_for_completion(~preview=true, state.zipper, source),
            state.zipper,
          )
        : state.zipper;
    let segment = phys_equal(zipper, state.zipper) ? segment : None;

    /* 2. Recalculate syntax cache. `CachedSyntax.calculate` detects
     * input changes (its `sources`) and chooses
     * between full `mk`, shape-only refresh, or cheap selection-only
     * update — so callers don't need to plumb "statics changed" signals. */
    /* The displayed segment includes the suggestion. A delayed answer
       can change it without another edit. */
    let syntax =
      is_edited || !phys_equal(zipper, state.zipper)
        ? CachedSyntax.mark_old(syntax) : syntax;
    let syntax =
      CachedSyntax.calculate(
        ~root,
        ~segment?,
        ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
        zipper,
        source,
        new_dynamics,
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
        ~info_map=source,
        ~dynamics=new_dynamics,
        zipper,
      );

    let zipper =
      AutoProbePerform.update_tail(
        ~on=tail_probe && settings.dynamics,
        ~autoprobe_mode,
        ~syntax,
        ~info_map=source,
        zipper,
      );

    /* A stepper closes with its probe, which auto-probe and the program's
       drawer remove here, and any other action before. */
    let zipper =
      switch (zipper.refractors.stepping) {
      | Some({ probe_id, _ })
          when !SampleFocusPerform.has_probe(probe_id, zipper) =>
        Zipper.update_refractors(zipper, r =>
          {
            ...r,
            stepping: None,
          }
        )
      | Some(_)
      | None => zipper
      };

    /* 4. Those can have moved the sample focus or placed probes, and the view
     * draws the drawers as they are now. */
    let syntax =
      CachedSyntax.calculate(
        ~root,
        ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
        zipper,
        source,
        new_dynamics,
        syntax,
      );

    Model.{
      root,
      awaiting_offer: waiting && (tydi || awaiting_offer),
      state: {
        ...state,
        zipper,
      },
      syntax,
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
