/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * collision cleanup, dead-pin drop, ephemeral regeneration, and
 * sample-focus resolution/alignment against the latest dynamics.
 *
 * WHAT A LINE SHOWS (Sample.Selection)
 *
 * A line shows its sample from one call of its function, the same call for all
 * lines of that function, or ⊖ if that call did not come to it. Which function
 * a call is of, the samples say (Sample.Selection.calls_that_ran), not the
 * focus: an edit can make its calls calls of others.
 *
 *   on the path   | The path is the calls that lead to where you are, and
 *                 | those below it that you clicked or visited, up to the
 *                 | first of a function shown already. They are shown; of a
 *                 | function called twice on the way to where you are, the
 *                 | inner call.
 *   below it      | Beneath the root: the first call to run of each function
 *                 | that is not shown yet, and only inside calls that are
 *                 | shown. Those beneath the end of the path come first, then
 *                 | those beneath the call before it, up to the root.
 *   beside it     | Not beneath the root: none, so ⊖.
 *   ⊖ clicked, or | The focus goes to its first sample beneath the root, or else
 *     come to by  | beneath the nearest call around the root that has one there:
 *     an arrow    | you stay in the same test, or as near as the line comes.
 *
 * The root is
 *   no focus      | the top level: every call is below it
 *   a focus       | the call where you are
 *   a call        | that call, although where you are, and its line, is where
 *     clicked     | it is called; but not a recursive call of a function that
 *     where it is | is shown where you are
 *     called      |
 *   under a pin   | the pinned call, or the call inside it where you are. Only
 *                 | the samples of the pinned call and of calls beneath it are
 *                 | shown at all; the other lines show ⍟, except those whose
 *                 | evaluation contains the pinned call, and its own, which
 *                 | keeps the samples of its other calls and shows the
 *                 | pinned one; or, in a recursive function, the call that
 *                 | is made there inside the pinned one.
 *
 * THE LIFE OF A FOCUS (Refractors.sample_focus)
 *
 * Set by
 *   - the user, by hand: a click on a sample, the arrow keys, the focus bar,
 *     Step into
 *   - a request (Refractors.pending_probe_cursor), when it is resolved
 * Ends when
 *   - a finished run has no sample of the focused call. The caret's line then
 *     requests a new one; under a pin, the pinned call becomes the focus.
 *     Calls remembered deeper on its path end the same way, one by one.
 *   - no probes are left, or the probes are cleared
 * A call that an edit makes a call of another function stays the focused one.
 *
 * It is on a line (Sample.Focus.is_on) if a sample there was clicked and you
 * are still in its call. The focus bar moves you away and leaves the sample
 * remembered, for coming back; a finished run in which the line has no sample
 * in that call forgets it.
 *
 * Nothing else moves the focus: not a caret move, nor an edit elsewhere.
 *
 * THE LIFE OF A PIN (sample_focus.pinned_stack)
 *
 * Set by the user: Pin, or Step into. Ends when the user unpins it, clears the
 * focus or takes away the probe of the pinned call, when no probes are left, or
 * when a finished run has no sample of the pinned call. It does not matter how
 * the probe is taken away (ProbePerform.changing_probes): switched off, hidden,
 * replaced by the type or by another probe on its line, or gone with Auto Probe
 * when that is turned off. While it lasts, only
 * its samples are shown, and "where you are" is never outside the pinned call
 * (Sample.Focus.shown_stack): pinning a call that the path does not run through
 * moves the focus to it, as Step into does.
 *
 * THE LIFE OF A REQUEST to move the focus (Refractors.pending_probe_cursor)
 *
 *               | automatic (Fill_gap)         | the user's (Explicit)
 *   ------------+------------------------------+--------------------------
 *   set by      | an edit, for the caret's     | adding a probe, showing a
 *               | line; Auto Probe, when it is | hidden one again, focusing
 *               | turned on or follows the     | one that does not have the
 *               | caret, for its lines; a      | focus
 *               | focus that ended, for the    |
 *               | caret's line                 |
 *   asks for    | its lines, the caret's first,| its probes from the top
 *               | then from the top            |
 *               | in the order chosen when it is set: moving the caret later
 *               | changes nothing
 *               | Lines that statics find      |
 *               | after an edit join it, if it |
 *               | still waits, and else ask    |
 *               | for nothing.                 |
 *   met by      | a finished run: its first    | any run, finished or
 *               | line with samples takes the  | stopped: its first probe
 *               | focus if it is a gap (⊖), or | with samples takes the
 *               | if there is no focus         | focus
 *   ends unmet  | with the first finished run that had all its probes; when
 *               | the user moves the focus or pins or unpins by hand;
 *               |                              | when no probe of it is left,
 *               |                              | or no expression of theirs
 *   under a pin | none is set                  | only the samples that the
 *               |                              | pin shows count
 *   a later one | an edit's or the user's      | is dropped if automatic,
 *               | replaces it, others join it, | and else replaces it
 *               | their lines last             |
 *
 * And a third (If_lost), set by unpinning, for the caret's line. The first
 * run, finished or stopped, ends it, which is at once unless one is under
 * way: no other run need follow an unpinning. The line takes the focus only
 * if there is none, or that run has no sample of the focused call. By hand it
 * ends as the others do, and any later one replaces it.
 *
 * All requests are for probes: focusing a fold or a slider sets none.
 *
 * The caret's line is the probe on the caret's row, put there by the user or by
 * Auto Probe, wherever the caret is on the row (ProbePerform.caret_line).
 *
 * A click on a sample is a move by hand; that the click focuses its probe as
 * well, and brings the caret and so Auto Probe there, asks for nothing more.
 *
 * A run counts only if it is of the program as it now is (Dynamics.run), not
 * while it is running or yet to start. One that stopped is not finished: a
 * sample missing from it says nothing, and it realigns no focus by itself.
 *
 * WHEN A RUN ENDS, these are settled in this order, each by its table and by
 * what the ones before have left:
 *
 *   1. the pin     | finished runs only
 *   2. the focus   | finished runs only. If its call is gone, the pinned call
 *                  | becomes the focus if a pin is left; else there is none
 *   3. the request | so one that asks for a gap, or for a focus that is lost,
 *                  | finds that there is none
 *   4. the caret's | if the focus ended in 2, 3 has not set another, and no
 *      line        | request waits: now it asks for the focus
 *
 * Only what changes the program is an edit (Action.is_program_edit): not
 * pinning, unpinning, stepping into a call or changing probes; and not undo
 * and redo. These restore the editor's whole state, so the focus, the pin and
 * a request still waiting are those of that state. */
open Language;

let resolve_pending_focus = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.sample_focus.pending_focus) {
  | None => z
  | Some({ probe_id, target_stack }) =>
    switch (Dynamics.Map.lookup(probe_id, dynamics)) {
    | None => z
    | Some(samples) =>
      let z' =
        SampleFocusPerform.resolve_pending_focus(z, samples, target_stack);
      if (Option.is_none(z'.refractors.sample_focus.pending_focus)) {
        FocusEffect.schedule(probe_id);
      };
      z';
    }
  };

/* Whether the probe already shows a sample under the current focus, rather
 * than ⊖: the Single-mode test of ProbeProj.select_samples. The samples are
 * those the pin shows. */
let shows_aligned_sample =
    (
      ~ap_id: option(Id.t),
      ~probe_id: Id.t,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
      samples: list(Sample.t),
    )
    : bool =>
  Option.is_some(
    Sample.Selection.most_aligned_index(
      ~ap_id,
      ~below=
        Sample.Selection.below_of(
          ~cursor=z.refractors.sample_focus,
          ~probe_id,
          dynamics,
        ),
      z.refractors.sample_focus,
      samples,
    ),
  );

/* No focus at all: nothing has been selected or captured yet, or the focused
 * call is gone. The lines then share the choice made from the top level, and
 * an automatic request sets a focus rather than only filling gaps. */
let has_focus = (z: Zipper.t): bool =>
  Option.is_some(z.refractors.sample_focus.anchor)
  || !List.is_empty(z.refractors.sample_focus.call_stack);

/* A probe that a run can still sample: a manual one is kept when its
 * expression is deleted. */
let is_left = (~info_map: Statics.Map.t, id: Id.t, z: Zipper.t): bool =>
  SampleFocusPerform.has_probe(id, z) && Id.Map.mem(info_map, id);

/* Whether this run can meet or end the pending request; see THE LIFE OF A
 * REQUEST. A probe that a finished run did not have, because it was just
 * added, is in the next one. */
let request_due =
    (~run: Dynamics.run, ~info_map: Statics.Map.t, z: Zipper.t): bool =>
  switch (z.refractors.pending_probe_cursor, run) {
  | (None, _)
  | (Some(_), Unsettled) => false
  | (Some({ kind: Explicit | If_lost, _ }), Stopped)
  | (Some({ kind: If_lost, _ }), Finished(_)) => true
  | (Some({ kind: Fill_gap, _ }), Stopped) => false
  | (Some({ kind: Explicit | Fill_gap, ids }), Finished(targets)) =>
    List.for_all(ids, ~f=id =>
      Id.Map.mem(targets, id) || !is_left(~info_map, id, z)
    )
  };

/* Whether all calls of a path ran. */
let has_run = (~dynamics: Dynamics.Map.t, path: CallStack.t): bool =>
  List.length(Sample.Selection.calls_that_ran(~all=dynamics, path))
  == List.length(path);

let is_focus_lost = (~dynamics: Dynamics.Map.t, z: Zipper.t): bool => {
  let focus = z.refractors.sample_focus;
  !has_run(~dynamics, Sample.Focus.focused_call(focus));
};

/* Meet the pending request, or end it, if this run can; see THE LIFE OF A
 * REQUEST. */
let resolve_pending_probe_cursor =
    (
      ~run: Dynamics.run,
      ~dynamics: Dynamics.Map.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let clear = SampleFocusPerform.clear_pending_probe_cursor;
  let sample_focus = z.refractors.sample_focus;
  let ap_id_of = probe_id =>
    Option.bind(
      Statics.Map.lookup(probe_id, info_map),
      ~f=Sample.Focus.cur_var_ap,
    );
  /* Under a pin, only samples inside the pinned call can take the focus:
     capturing one outside it would leave the pinned lines with nothing to
     show. */
  let samples_shown = (probe_id): list(Sample.t) =>
    Sample.Selection.filter_by_pin(
      ~ap_id=ap_id_of(probe_id),
      ~pinned=sample_focus.pinned_stack,
      ~pinned_interval=ProjectorInfo.pinned_interval(~sample_focus, dynamics),
      Dynamics.Map.lookup(probe_id, dynamics) |> Option.value(~default=[]),
    );
  let capture = (probe_id, samples) =>
    switch (
      Sample.Selection.most_aligned_sample(
        ~ap_id=ap_id_of(probe_id),
        ~below=
          Sample.Selection.below_of(
            ~cursor=sample_focus,
            ~probe_id,
            dynamics,
          ),
        ~cursor=sample_focus,
        samples,
      )
    ) {
    | Some(sample) =>
      SampleFocusPerform.capture(
        z,
        Sample.capture_of_sample(sample),
        ap_id_of(probe_id),
      )
    | None => z
    };
  switch (z.refractors.pending_probe_cursor) {
  | None => z
  /* none of its probes is left. (An automatic one may still get the lines
     that statics find.) */
  | Some({ ids, kind: Explicit })
      when !List.exists(~f=id => is_left(~info_map, id, z), ids) =>
    clear(z)
  | Some(_) when !request_due(~run, ~info_map, z) => z
  | Some({ ids, kind }) =>
    let first_with_samples =
      List.find_map(ids, ~f=id =>
        switch (samples_shown(id)) {
        | [_, ..._] as samples when is_left(~info_map, id, z) =>
          Some((id, samples))
        | _ => None
        }
      );
    switch (first_with_samples, kind) {
    | (_, If_lost) when has_focus(z) && !is_focus_lost(~dynamics, z) =>
      clear(z)
    | (None, If_lost) => SampleFocusPerform.reset(z)
    | (Some((probe_id, samples)), Explicit | If_lost) =>
      capture(probe_id, samples) |> clear
    | (Some((probe_id, samples)), Fill_gap) =>
      let shows_sample =
        shows_aligned_sample(
          ~ap_id=ap_id_of(probe_id),
          ~probe_id,
          ~dynamics,
          z,
          samples,
        );
      (has_focus(z) && shows_sample ? z : capture(probe_id, samples))
      |> clear;
    | (None, Explicit | Fill_gap) =>
      /* only a finished run says that none of them ran */
      switch (run) {
      | Finished(_) => clear(z)
      | Stopped
      | Unsettled => z
      }
    };
  };
};

/* An automatic request for the caret's line. */
let request_caret_line = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  switch (ProbePerform.caret_line(~syntax, z)) {
  | Some(id) => SampleFocusPerform.set_pending_probe(~kind=Fill_gap, [id], z)
  | None => z
  };

/* An edit's request, for the line edited, the caret's. While
 * statics are deferred it may not be there yet; the request then waits with no
 * line, for those that the refresh finds. */
let request_edited_line = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  z.refractors.line_edited
    ? z
      |> SampleFocusPerform.set_pending_probe(
           ~kind=Fill_gap,
           ~replace=true,
           Option.to_list(ProbePerform.caret_line(~syntax, z)),
         )
      |> Zipper.update_refractors(_, r =>
           {
             ...r,
             line_edited: false,
           }
         )
    : z;

/* Unpinning's request, for the caret's line. */
let request_if_lost = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.pending_probe_cursor) {
  | Some({ kind: If_lost, ids: [] }) =>
    switch (ProbePerform.caret_line(~syntax, z)) {
    | Some(id) =>
      SampleFocusPerform.set_pending_probe(~kind=If_lost, [id], z)
    | None => z
    }
  | Some({ kind: If_lost | Explicit | Fill_gap, _ })
  | None => z
  };

/* Auto Probe's lines, and what they request. */
let update_auto_lines =
    (
      ~autoprobe_mode: AutoProbe.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> (
    switch (autoprobe_mode) {
    | Off => Fn.id
    | (Caret | All) as mode =>
      /* first, so that the lines of an anchor that is gone keep their state */
      AutoProbePerform.update_autoprobe(~mode, ~syntax, ~info_map)
    }
  )
  |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
  |> request_if_lost(~syntax)
  |> request_edited_line(~syntax)
  |> ProbePerform.new_lines_join_request(
       ~syntax,
       ~before=z.refractors.multis.ephemerals,
     );

/* See THE LIFE OF A PIN, above. A dead pin would darken every probe (⍟). */
let drop_dead_pin = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  SampleFocusPerform.update_pinned_call(
    z,
    Option.filter(~f=has_run(~dynamics)),
  );

/* See THE LIFE OF A FOCUS, above. A call that is gone must also leave the
 * remembered part of the path: calls on the path count as shown, so its
 * function's lines would all show ⊖. The calls that are left are of the
 * functions that this run says; the focus bar names them. */
let drop_dead_focus = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t => {
  let focus = z.refractors.sample_focus;
  let path = Sample.Selection.calls_that_ran(~all=dynamics, focus.call_stack);
  let focused = Sample.Focus.focused_call(focus);
  let is_at_call_site = List.length(focused) > focus.index + 1;
  /* the clicked sample; an edit can keep the call away from its line */
  let anchor =
    Option.filter(focus.anchor, ~f=anchor =>
      List.is_suffix(path, ~suffix=anchor.stack, ~equal=CallStack.equal_frame)
      && (
        List.is_empty(anchor.stack)
        || is_at_call_site
        || Dynamics.Map.lookup(anchor.probe_id, dynamics)
        |> Option.value(~default=[])
        |> List.exists(~f=(s: Sample.t) =>
             CallStack.equal(s.call_stack, anchor.stack)
           )
      )
    );
  /* at the top level with nothing left on the path, there is no focus either */
  let is_lost =
    has_focus(z)
    && (
      List.length(path) < List.length(focused)
      || List.is_empty(path)
      && Option.is_none(anchor)
    );
  if (is_lost) {
    SampleFocusPerform.update(z, _ =>
      switch (focus.pinned_stack) {
      | Some(pinned) => SampleFocusPerform.focus_on_pinned(pinned, focus)
      | None => {
          ...Sample.Focus.init,
          pending_focus: focus.pending_focus,
        }
      }
    );
  } else if (CallStack.equal_with_functions(path, focus.call_stack)
             && Bool.equal(
                  Option.is_some(anchor),
                  Option.is_some(focus.anchor),
                )) {
    z;
  } else {
    let focus = {
      ...focus,
      call_stack: path,
    };
    SampleFocusPerform.update(z, _ =>
      Option.is_some(focus.anchor) && Option.is_none(anchor)
        ? {
          ...focus,
          anchor: None,
          time: None,
          step_range: None,
        }
        : focus
    );
  };
};

/* See WHEN A RUN ENDS, above. */
let settle =
    (
      ~run: Dynamics.run,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let resolve = resolve_pending_probe_cursor(~run, ~dynamics, ~info_map);
  switch (run) {
  | Unsettled => z
  | Stopped => resolve(z)
  | Finished(_) =>
    let settled =
      z |> drop_dead_pin(~dynamics) |> drop_dead_focus(~dynamics) |> resolve;
    has_focus(z)
    && !has_focus(settled)
    && Option.is_none(settled.refractors.pending_probe_cursor)
      ? settled |> request_caret_line(~syntax) |> resolve : settled;
  };
};

let editor_effects =
    (
      ~autoprobe_mode: AutoProbe.t,
      ~run: Dynamics.run,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> ProbePerform.changing_probes(
       ~syntax,
       ~info_map,
       ProbePerform.remove_colliding_probes(~syntax),
     )
  |> update_auto_lines(~autoprobe_mode, ~syntax, ~info_map)
  |> resolve_pending_focus(~dynamics)
  |> settle(~run, ~dynamics, ~syntax, ~info_map)
  |> ProbePerform.maybe_reset_cursor;
