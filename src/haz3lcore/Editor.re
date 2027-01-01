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
    /* A successful action replaces the previous request. Only a new edit
       triggers probe effects. A deferred edit still awaits its completion. */
    pending_edit: [
      | `Idle
      | `Edited
      | `Awaiting_statics
    ],
    /* Share the term index from before the first edit with retained
       samples. Like syntax, this is editor-local and never persisted. */
    [@opaque]
    sample_source: option((Dynamics.Map.t, Id.Map.t(Any.t))),
    [@opaque]
    syntax: CachedSyntax.t /* Calculated */
  };

  let mk = (zipper: Zipper.t, ~root): t => {
    root,
    state: {
      zipper,
      col_target: None,
    },
    pending_edit: `Idle,
    sample_source: None,
    syntax: CachedSyntax.init(zipper),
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
    CoreSettings.completing(settings)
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
            ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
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

  let update =
      (
        ~scope=?,
        ~settings: Language.CoreSettings.t,
        a: Action.t,
        old_statics: CachedStatics.t,
        old_dynamics: Dynamics.Map.t,
        { state, syntax, root, sample_source, pending_edit }: Model.t,
      )
      : Action.Result.t(Model.t) => {
    open Result.Syntax;

    /* 1. Clear the autocomplete buffer when relevant */
    let before = state.zipper;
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
      switch (
        Perform.go(
          ~scope?,
          ~settings,
          ~statics=old_statics,
          ~syntax,
          a,
          state,
          ~root,
        )
      ) {
      /* A move at the edge still dismisses the inline suggestion,
         including one waiting for statics. Otherwise the next refresh
         could restore it after the user moved away. */
      | Error(Cant_move)
          when
            pending_edit == `Awaiting_statics
            || before.selection.mode == Buffer(Unparsed)
            && !Selection.is_buffer(state.zipper.selection) =>
        Ok(state.zipper)
      | result => result
      };

    let zipper =
      switch (a) {
      | Probe(_) => zipper
      | _
          when
            Action.is_edit(a) && Option.is_some(zipper.refractors.stepping) =>
        Zipper.update_refractors(zipper, r =>
          {
            ...r,
            stepping: None,
          }
        )
      | _ => zipper
      };
    Model.{
      root,
      state: {
        ...state,
        zipper,
      },
      syntax,
      sample_source,
      /* Clear is an edit for recalculation, but dismisses even an offer
         that is still waiting for statics. */
      pending_edit:
        Action.is_edit(a) && a != Buffer(Clear) ? `Edited : `Idle,
    };
  };

  let calculate =
      (
        ~settings: Language.CoreSettings.t,
        ~autoprobe_mode: AutoProbe.t,
        ~tail_probe=false,
        ~is_edited,
        statics: CachedStatics.t,
        new_dynamics: Dynamics.Map.t,
        { syntax, state, root, pending_edit, sample_source }: Model.t,
      )
      : Model.t => {
    /* Recalculating the page on undo or redo also sets is_edited.
       Only a fresh edit in this editor should request a suggestion or
       move the probe cursor to the indicated term. */
    let edited_here = pending_edit == `Edited && is_edited;
    let due =
      CoreSettings.completing(settings)
      && (edited_here || pending_edit == `Awaiting_statics);
    let deferred = Option.is_some(statics.catch_up);
    let pending_edit = due && deferred ? `Awaiting_statics : `Idle;
    let zipper =
      if (due && (edited_here || !deferred)) {
        /* A stale offer can disappear. Keep its piece and cached measurements
           if the same suffix is still offered. */
        let base = Zipper.clear_unparsed_buffer(state.zipper);
        let next =
          Buffer.set_tydi_buffer(
            Indicated.ci_for_completion(base, statics.info_map),
            base,
          );
        Option.equal(
          String.equal,
          TyDi.get_unparsed_buffer(state.zipper),
          TyDi.get_unparsed_buffer(next),
        )
          ? state.zipper : next;
      } else {
        state.zipper;
      };

    /* 2. Recalculate syntax cache. `CachedSyntax.calculate` detects
     * input changes (info_map/dyn_map/elaborated refs) and chooses
     * between full `mk`, shape-only refresh, or cheap selection-only
     * update — so callers don't need to plumb "statics changed" signals. */
    let before = syntax.semantic_terms;
    let syntax =
      is_edited || !phys_equal(zipper, state.zipper)
        ? CachedSyntax.mark_old(syntax) : syntax;
    let syntax =
      CachedSyntax.calculate(
        ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
        zipper,
        statics.info_map,
        new_dynamics,
        ~elaborated=Some(statics.elaborated),
        syntax,
      );

    /* 3. Probe effects: collision cleanup, auto-probe regeneration,
     *    step-into focus resolution, and cursor reset. May mutate
     *    refractors (manuals/ephemerals). */
    let zipper =
      ProbeFocus.editor_effects(
        ~is_edited=edited_here,
        ~syntax,
        ~info_map=statics.info_map,
        ~dynamics=new_dynamics,
        zipper,
      );

    /* 4. Handle auto probe (Off/Caret/All — see AutoProbe.t). */
    let zipper =
      switch (autoprobe_mode) {
      | Off =>
        AutoProbePerform.clear_autoprobe(
          ~syntax,
          ~info_map=statics.info_map,
          zipper,
        )
      | Caret
      | All =>
        let z =
          AutoProbePerform.update_autoprobe(
            ~mode=autoprobe_mode,
            ~syntax,
            ~info_map=statics.info_map,
            zipper,
          );
        /* Resolve pending_probe_cursor again since update_autoprobe
           may have set it after editor_effects already ran */
        ProbeFocus.resolve_pending_probe_cursor(
          ~dynamics=new_dynamics,
          ~syntax,
          ~info_map=statics.info_map,
          z,
        );
      };

    /* Pending evaluation reuses the same map. Even a second alignment
       pass can select a sample from a call deleted by an earlier edit. */
    let sample_source =
      switch (sample_source) {
      | Some((samples, _)) when phys_equal(samples, new_dynamics) => sample_source
      | None
      | Some(_) =>
        edited_here && !Id.Map.is_empty(new_dynamics)
          ? Some((new_dynamics, Lazy.force(before))) : None
      };
    let focus = zipper.refractors.sample_focus;
    let zipper =
      (edited_here || Option.is_some(sample_source))
      && (
        !List.is_empty(focus.call_stack)
        || Option.is_some(focus.pinned_stack)
      )
        ? ProbeFocus.after_edit(
            ~sample_terms=?Option.map(sample_source, ~f=snd),
            ~before=Lazy.force(before),
            ~after=Lazy.force(syntax.semantic_terms),
            zipper,
          )
        : zipper;
    /* Follow the last expression of the checked program. Moving its
       probe to an unchecked id would force a check and a worker request
       on each key. Turning the drawer off still removes it at once. */
    let on = tail_probe && Language.CoreSettings.evaluating(settings);
    let zipper =
      on
      && Option.is_some(statics.catch_up)
      /* Changing probes forces an immediate check in CodeWithStatics.
         Move the tail with them before the check takes its targets. */
      && !CachedStatics.probes_differ(zipper, statics)
        ? zipper
        : AutoProbePerform.update_tail(
            ~on,
            ~syntax,
            ~info_map=statics.info_map,
            zipper,
          );

    /* A stepper closes with its probe, which auto-probe and the program's
       drawer remove here, and any other action before. */
    let zipper =
      switch (zipper.refractors.stepping) {
      | Some({ probe_id, _ }) when !ProbePerform.has_probe(probe_id, zipper) =>
        Zipper.update_refractors(zipper, r =>
          {
            ...r,
            stepping: None,
          }
        )
      | Some(_)
      | None => zipper
      };

    /* Measure the probes that survived the focus and automatic probe updates. */
    let syntax =
      CachedSyntax.calculate(
        ~show_implicit_quantifiers=settings.show_implicit_quantifiers,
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
      sample_source,
      pending_edit,
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
