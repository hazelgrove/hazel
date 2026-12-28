/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * probes on entries moved to their values, collision cleanup, dead-pin drop,
 * ephemeral regeneration, and sample-focus resolution/alignment against the
 * latest dynamics.
 *
 * WHAT A LINE SHOWS (Shown.of_run)
 *
 * What the user chose is stored: the call where they are, and those below it
 * that they came from; the probe whose sample they clicked; the pinned call
 * (Sample.Focus). Everything else is worked out from that and the run.
 *
 * A line shows its sample from one call of its function, the same call for all
 * lines of that function, or ⊖ if that call did not come to it. Which function
 * a call is of, this run says: an edit can make a call one of another function.
 *
 *   the chosen    | A line whose sample was clicked shows its sample in the
 *     sample      | call where the focus bar stands. This is what it is for the
 *                 | focus to be on a line.
 *   on the path   | The path is the calls that lead to where you are, and
 *                 | those below it that you clicked or visited, up to the
 *                 | first of a function shown already. They are shown; of a
 *                 | function called twice on the way to where you are, the
 *                 | inner call.
 *   below it      | Beneath the root: the first call to run of each function
 *                 | that is not shown yet, and only inside calls that are
 *                 | shown. A call of a function with probed lines counts also
 *                 | if it came to none of them: nothing beneath it is shown.
 *                 | Those beneath the end of the path come first, then those
 *                 | beneath the call before it, up to the root.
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
 *   under a pin   | the pinned call, or where you are inside it or inside a
 *                 | call made for one of its arguments. Only the samples of
 *                 | the pinned call, of its arguments and of calls beneath it
 *                 | are shown at all; the other lines show ⍟,
 *                 | except those whose evaluation contains the pinned call, and
 *                 | its own, which keeps the samples of its other calls.
 *
 * THE LIFE OF A FOCUS (Refractors.sample_focus)
 *
 * Set by
 *   - the user, by hand: a click on a sample, the arrow keys, the focus bar,
 *     Step into
 *   - a request (Refractors.pending_probe_cursor), when it is resolved
 * Ends when
 *   - the focused call is not in a finished run: the clicked one, or the one
 *     where you are. The caret's line then requests a new one; under a pin, the
 *     pinned call becomes the focus. Calls remembered deeper on its path end the
 *     same way, one by one.
 *   - at the top level with no path left, the line that was clicked has no
 *     sample. While Auto Probe follows the caret and is at another definition,
 *     the line has no probe, and that says nothing: the focus stays. But if a
 *     call was remembered that is gone, it ends: the line may be in a function,
 *     and then has no sample at the top level.
 *   - there is no path, and the probe of the line that was clicked is taken away
 *     (in any way in which that would end a pin)
 *   - the probes are cleared, or none are left; but not while Auto Probe follows
 *     the caret, which can be at a definition without lines, as a type's
 * A call is in a run if a sample was taken in it or beneath it, or is its
 * result, or if it is or leads to the pinned call and the run made that; an
 * application that comes to no call, as a constructor's or one whose
 * argument does not match, is none. One that an edit makes a call of another
 * function stays the focused one; one that it makes no call at all is gone.
 *
 * The focus bar moves you, and leaves the clicked line and the deeper calls
 * remembered, for coming back.
 *
 * Nothing else moves the focus: not a caret move, nor an edit elsewhere.
 *
 * THE LIFE OF A PIN (Sample.Focus.pinned)
 *
 * Set by the user: Pin, or Step into. Ends when the user unpins it, clears the
 * focus or takes away the probe of the pinned call, when no probes are left (as
 * for a focus), or when a finished run did not make the pinned call. The run itself says whether
 * it did (Sample.mk_pinned), so it does not matter where the probes are: a call
 * without any in it keeps its pin. It does not matter how the probe is taken
 * away (ProbePerform.changing_probes): switched off, hidden, replaced by the
 * type or by another probe on its line, or gone with Auto Probe when that is
 * turned off. But Auto Probe following the caret to another definition takes
 * nothing away: one pins a call to look at its lines, and the caret has to go
 * there. While it lasts, only its samples are shown, and "where you are" is
 * never outside the pinned call and the calls of its arguments (Shown.here), as
 * the focus bar shows; the sign of the pin is always on the bar. Pinning a call that the path does not run through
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
 *               | if there is no focus         | focus. At once, if it is for
 *               |                              | one line that has the focus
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
 * And a third (If_lost), set by unpinning, and when the focus ends with the
 * probe of its line and no request waits, for the caret's line. The first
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

/* Only probes that show samples per call take part in sample focus; a type
 * probe (Statics) collects samples for dynamic type inference, not focus.
 * Keep [dynamics] physically unchanged when none is present, for Shown.of_run's
 * memoization. */
let focus_dynamics = (~dynamics: Dynamics.Map.t, z: Zipper.t): Dynamics.Map.t =>
  List.fold(
    z.refractors.manuals,
    ~init=dynamics,
    ~f=(acc, (id, entry: Refractors.entry)) =>
    !ProjectorCore.Kind.shows_samples_per_call(entry.kind)
    && Id.Map.mem(acc, id)
      ? Id.Map.remove(acc, id) : acc
  );

let shown_of = (~dynamics: Dynamics.Map.t, z: Zipper.t): Shown.t =>
  Shown.of_run(z.refractors.sample_focus, focus_dynamics(~dynamics, z));

let is_set = (z: Zipper.t): bool =>
  Sample.Focus.is_set(z.refractors.sample_focus);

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

/* Whether the focus is on nothing. The table says of which line that has no
 * sample this cannot be told yet: Auto Probe has left it, or it is in the next
 * run. */
let is_lost =
    (
      ~run: Dynamics.run,
      ~autoprobe_mode: AutoProbe.t,
      ~info_map: Statics.Map.t,
      ~shown: Shown.t,
      z: Zipper.t,
    )
    : bool => {
  let is_left_by_auto_probe = id =>
    AutoProbe.equal(autoprobe_mode, Caret)
    && List.is_empty(shown.focus.calls)
    && !SampleFocusPerform.has_probe(id, z)
    && Statics.Map.lookup(id, info_map)
    |> Option.exists(~f=info =>
         !
           List.exists([id, ...Info.ancestors_of(info)], ~f=id =>
             List.mem(z.refractors.autoprobe_target, id, ~equal=Id.equal)
           )
       );
  let is_in_next_run = id =>
    switch (run) {
    | Finished(targets) =>
      is_left(~info_map, id, z) && !Id.Map.mem(targets, id)
    | Stopped
    | Unsettled => false
    };
  is_set(z)
  && !shown.is_on_something
  && (
    shown.focus.index >= 0
    || Sample.Focus.is_at_call_site(shown.focus)
    || !
         Option.exists(shown.focus.probe, ~f=id =>
           is_left_by_auto_probe(id) || is_in_next_run(id)
         )
  );
};

/* Meet the pending request, or end it, if this run can; see THE LIFE OF A
 * REQUEST. */
let resolve_pending_probe_cursor =
    (
      ~run: Dynamics.run,
      ~autoprobe_mode: AutoProbe.t,
      ~dynamics: Dynamics.Map.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let clear = SampleFocusPerform.clear_pending_probe_cursor;
  let shown = shown_of(~dynamics, z);
  let capture = sample =>
    SampleFocusPerform.capture(z, Sample.capture_of_sample(sample));
  switch (z.refractors.pending_probe_cursor, run) {
  | (None, _) => z
  /* a line that has the focus, as after a click on its sample */
  | (Some({ ids: [id], kind: Explicit }), _)
      when Shown.has_focus(id, shown) =>
    clear(z)
  | (Some(_), Unsettled) => z
  /* none of its probes is left. (An automatic one may still get the lines
     that statics find.) */
  | (Some({ ids, kind: Explicit }), Stopped | Finished(_))
      when !List.exists(~f=id => is_left(~info_map, id, z), ids) =>
    clear(z)
  | (Some(_), Stopped | Finished(_)) when !request_due(~run, ~info_map, z) => z
  | (Some({ ids, kind }), Stopped | Finished(_)) =>
    /* under a pin, only of the samples that it leaves */
    let first_with_samples =
      List.filter(ids, ~f=id => is_left(~info_map, id, z))
      |> List.find_map(~f=id =>
           Option.bind(Shown.line(id, shown), ~f=line =>
             Option.map(line.goes_to, ~f=sample => (line, sample))
           )
         );
    switch (first_with_samples, kind) {
    | (_, If_lost)
        when
          is_set(z) && !is_lost(~run, ~autoprobe_mode, ~info_map, ~shown, z) =>
      clear(z)
    | (None, If_lost) => SampleFocusPerform.reset(z)
    | (Some(({ index: Some(_), _ }, _)), Fill_gap) when is_set(z) =>
      clear(z)
    | (Some((_, sample)), Explicit | If_lost | Fill_gap) =>
      capture(sample) |> clear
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
let request_caret_line =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  switch (ProbePerform.caret_line(~syntax, ~info_map, z)) {
  | Some(id) => SampleFocusPerform.set_pending_probe(~kind=Fill_gap, [id], z)
  | None => z
  };

/* An edit's request, for the line edited, the caret's. While
 * statics are deferred it may not be there yet; the request then waits with no
 * line, for those that the refresh finds. */
let request_edited_line =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  z.refractors.line_edited
    ? z
      |> SampleFocusPerform.set_pending_probe(
           ~kind=Fill_gap,
           ~replace=true,
           Option.to_list(ProbePerform.caret_line(~syntax, ~info_map, z)),
         )
      |> Zipper.update_refractors(_, r =>
           {
             ...r,
             line_edited: false,
           }
         )
    : z;

/* An If_lost request is for the caret's line. */
let request_if_lost =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.pending_probe_cursor) {
  | Some({ kind: If_lost, ids: [] }) =>
    switch (ProbePerform.caret_line(~syntax, ~info_map, z)) {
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
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> (
    switch (autoprobe_mode) {
    | Off => AutoProbePerform.clear_autoprobe(~syntax, ~info_map)
    | (Caret | All) as mode =>
      /* first, so that the lines of an anchor that is gone keep their state */
      AutoProbePerform.update_autoprobe(
        ~mode, ~syntax, ~info_map, ~has_focus=id =>
        Shown.has_focus(id, shown_of(~dynamics, z))
      )
    }
  )
  |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
  |> request_if_lost(~syntax, ~info_map)
  |> request_edited_line(~syntax, ~info_map)
  |> ProbePerform.new_lines_join_request(
       ~syntax,
       ~info_map,
       ~before=z.refractors.multis.ephemerals,
     );

/* See THE LIFE OF A PIN, above. A dead pin would darken every probe (⍟). */
let drop_dead_pin = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  shown_of(~dynamics, z).has_pinned_call
    ? z : SampleFocusPerform.update_pinned_call(z, _ => None);

/* See THE LIFE OF A FOCUS, above. */
let drop_dead_focus =
    (
      ~run: Dynamics.run,
      ~autoprobe_mode: AutoProbe.t,
      ~dynamics: Dynamics.Map.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let { calls, _ }: Sample.Focus.t = z.refractors.sample_focus;
  let shown = shown_of(~dynamics, z);
  if (is_lost(~run, ~autoprobe_mode, ~info_map, ~shown, z)) {
    SampleFocusPerform.lose_focus(z);
  } else if (shown.n_ran < List.length(calls)) {
    SampleFocusPerform.update(z, focus =>
      {
        ...focus,
        calls: List.drop(calls, List.length(calls) - shown.n_ran),
      }
    );
  } else {
    z;
  };
};

/* See WHEN A RUN ENDS, above. If the run settles nothing, the same zipper. */
let settle =
    (
      ~run: Dynamics.run,
      ~autoprobe_mode: AutoProbe.t,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let resolve =
    resolve_pending_probe_cursor(~run, ~autoprobe_mode, ~dynamics, ~info_map);
  switch (run) {
  | Unsettled
  | Stopped => resolve(z)
  | Finished(_) =>
    let settled =
      z
      |> drop_dead_pin(~dynamics)
      |> drop_dead_focus(~run, ~autoprobe_mode, ~dynamics, ~info_map)
      |> resolve;
    is_set(z)
    && !is_set(settled)
    && Option.is_none(settled.refractors.pending_probe_cursor)
      ? settled |> request_caret_line(~syntax, ~info_map) |> resolve : settled;
  };
};

/* What a run settles need not have come with it: turning Auto Probe off can
 * leave a focus on nothing. */
let is_due = (~run, ~autoprobe_mode, ~dynamics, ~syntax, ~info_map, z) =>
  !
    phys_equal(
      settle(~run, ~autoprobe_mode, ~dynamics, ~syntax, ~info_map, z),
      z,
    );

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
  /* no change by the user: a focus and a request go along, and a pin stays */
  |> ProbePerform.move_probes_to_values(~info_map)
  |> ProbePerform.changing_probes(
       ~syntax,
       ~info_map,
       ProbePerform.remove_colliding_probes(~syntax),
     )
  |> update_auto_lines(~autoprobe_mode, ~syntax, ~info_map, ~dynamics)
  |> settle(~run, ~autoprobe_mode, ~dynamics, ~syntax, ~info_map)
  |> ProbePerform.maybe_reset_cursor(~autoprobe_mode);
