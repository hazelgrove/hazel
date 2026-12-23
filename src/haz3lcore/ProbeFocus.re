/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * collision cleanup, dead-pin drop, ephemeral regeneration, and
 * sample-focus resolution/alignment against the latest dynamics.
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
 * Nothing else moves it: not a caret move, nor an edit elsewhere.
 *
 * THE LIFE OF A PIN (sample_focus.pinned_stack)
 *
 * Set by the user: Pin, or Step into. Ends when the user unpins it or removes
 * the probe of the pinned call, or when a finished run has no sample of the
 * pinned call. While it lasts, only its samples are shown, and "where you
 * are" is never above the pinned call (Sample.Focus.shown_stack).
 *
 * THE LIFE OF A REQUEST to move the focus (Refractors.pending_probe_cursor)
 *
 *               | automatic (Fill_gap)         | the user's (Explicit)
 *   ------------+------------------------------+--------------------------
 *   set by      | an edit, for the line edited;| adding or focusing a
 *               | Auto Probe, for the lines it | probe, showing a hidden
 *               | adds; a focus that ended,    | one again
 *               | for the caret's line         |
 *   asks for    | its lines in order, chosen when it is set, the caret's
 *               | first. Moving the caret later changes nothing.
 *   met by      | a finished run: its first    | any run, finished or
 *               | line with samples takes the  | stopped: its first line
 *               | focus if it is a gap (⊖), or | with samples takes the
 *               | if there is no focus         | focus
 *   ends unmet  | with the first finished run that had all its probes; when
 *               | none of them is left; when the user moves the focus by hand
 *   a pin       | ends it, and none is set     | limits it to the samples
 *               |                              | that the pin shows
 *   replaced by | either kind                  | an explicit one only
 *
 * A run counts only if it is of the program as it now is (Dynamics.run): not
 * one that is running or is yet to start, nor in the pass of an edit, whose
 * samples are from before it. One that stopped is not finished: a sample
 * missing from it says nothing.
 *
 * Undo and redo are no edits: they restore the editor's whole state, so the
 * focus, the pin and a request still waiting are those of that state. */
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

let caret_nearest_ephemeral =
    (~syntax: CachedSyntax.t, z: Zipper.t): option(Id.t) => {
  switch (Indicated.index(z)) {
  | Some(piece_id) when Id.Map.mem(z.refractors.multis.ephemerals, piece_id) =>
    Some(piece_id)
  | _ =>
    let caret_pt = Zipper.Caret.point(syntax.measured, z);
    Id.Map.to_alist(z.refractors.multis.ephemerals)
    |> List.find_map(~f=((id, _)) =>
         switch (
           TermData.extreme_measures(id, syntax.term_data, syntax.measured)
         ) {
         | Some((start_pt, end_pt))
             when
               start_pt.row == caret_pt.row
               && caret_pt.col >= start_pt.col
               && caret_pt.col <= end_pt.col
               + 1 =>
           Some(id)
         | _ => None
         }
       );
  };
};

/* Whether the probe already shows a sample under the current focus, rather
 * than ⊖: the Single-mode test of ProbeProj.select_samples. The caller passes
 * samples already filtered by any pin, so the filter here only drops print
 * samples. */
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
      Sample.Selection.filter_by_pin(~ap_id, ~pinned=None, samples),
    ),
  );

/* No focus at all: nothing has been selected or captured yet, or the focused
 * call is gone. The lines then share the choice made from the top level, and
 * an automatic request sets a focus rather than only filling gaps. */
let has_focus = (z: Zipper.t): bool =>
  Option.is_some(z.refractors.sample_focus.anchor)
  || !List.is_empty(z.refractors.sample_focus.call_stack);

let clear_pending_probe_cursor = (z: Zipper.t): Zipper.t =>
  Zipper.update_refractors(z, r =>
    {
      ...r,
      pending_probe_cursor: None,
    }
  );

/* Whether this run settles the pending request; see THE LIFE OF A REQUEST. A
 * probe that the run did not have, because it was just added, is in the next
 * one. */
let request_due = (~run: Dynamics.run, z: Zipper.t): bool =>
  switch (z.refractors.pending_probe_cursor, run) {
  | (None, _)
  | (Some(_), Unsettled) => false
  | (Some({ kind: Explicit, _ }), Stopped | Finished(_)) => true
  | (Some({ kind: Fill_gap, _ }), Stopped) => false
  | (Some({ kind: Fill_gap, ids }), Finished(targets)) =>
    List.for_all(ids, ~f=id =>
      Id.Map.mem(targets, id) || !ProbePerform.has_probe(id, z)
    )
  };

/* A pending request that is due → its first probe with samples, caret-nearest
 * first. Automatic requests (Refractors.pending_probe_cursor) move the focus
 * only to fill a gap: when that probe already shows an aligned sample, nothing
 * moves, unless there is no focus at all, which they then set. The
 * caret-nearest probe is automatic even when injected into an explicit
 * request, which then falls through to its own probes. A pin drops automatic
 * requests, but still resolves explicit ones. */
let resolve_pending_probe_cursor =
    (
      ~run: Dynamics.run,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* A pending cursor whose ids no longer name a live probe can never resolve; clear it, else it wedges (suppresses alignment, forces the double-calculate pass every action). */
  let z =
    switch (z.refractors.pending_probe_cursor) {
    | Some({ ids, _ })
        when !List.exists(~f=id => ProbePerform.has_probe(id, z), ids) =>
      clear_pending_probe_cursor(z)
    | Some({ kind: Fill_gap, _ }) when !ProbePerform.auto_focus(z) =>
      clear_pending_probe_cursor(z)
    | _ => z
    };
  switch (z.refractors.pending_probe_cursor) {
  | None => z
  | Some(_) when !request_due(~run, z) => z
  | Some({ ids, kind }) =>
    /* Prioritize caret-nearest probe; each candidate carries its own
     * kind (the caret's, injected, fills a gap only). */
    let tag = id => (id, kind);
    let candidates =
      switch (caret_nearest_ephemeral(~syntax, z)) {
      | Some(nearest) when List.mem(ids, nearest, ~equal=Id.equal) => [
          tag(nearest),
          ...List.map(
               ~f=tag,
               List.filter(~f=i => !Id.equal(i, nearest), ids),
             ),
        ]
      | Some(nearest) => [(nearest, Fill_gap), ...List.map(~f=tag, ids)]
      | None => List.map(~f=tag, ids)
      };

    let rec resolve = candidates =>
      switch (candidates) {
      | [] =>
        /* no line has samples */
        switch (kind) {
        | Fill_gap => clear_pending_probe_cursor(z)
        | Explicit => z
        }
      | [(probe_id, candidate_kind: Refractors.request_kind), ...rest] =>
        switch (Dynamics.Map.lookup(probe_id, dynamics)) {
        | None
        | Some([]) => resolve(rest)
        | Some(samples) =>
          let ap_id =
            Option.bind(
              Statics.Map.lookup(probe_id, info_map),
              ~f=Sample.Focus.cur_var_ap,
            );
          /* Under a pin, only samples inside the pinned evaluation can take
             the focus: capturing one outside it would leave the pinned
             lines with nothing to show. */
          let sample_focus = z.refractors.sample_focus;
          /* pinned as auto_focus reads it: a pin always sets the stack */
          let samples =
            ProbePerform.auto_focus(z)
              ? samples
              : Sample.Selection.filter_by_pin(
                  ~ap_id,
                  ~pinned=sample_focus.pinned_stack,
                  ~pinned_interval=
                    ProjectorInfo.pinned_interval(~sample_focus, dynamics),
                  samples,
                );
          /* a gap-filling candidate that shows an aligned sample has no
             gap to fill */
          let no_gap =
            switch (candidate_kind) {
            | Explicit => false
            | Fill_gap =>
              has_focus(z)
              && shows_aligned_sample(
                   ~ap_id,
                   ~probe_id,
                   ~dynamics,
                   z,
                   samples,
                 )
            };
          if (no_gap) {
            switch (kind) {
            | Fill_gap => clear_pending_probe_cursor(z)
            | Explicit => resolve(rest)
            };
          } else {
            switch (
              List.is_empty(samples)
                ? None
                : Sample.Selection.most_aligned_sample(
                    ~ap_id,
                    ~below=
                      Sample.Selection.below_of(
                        ~cursor=z.refractors.sample_focus,
                        ~probe_id,
                        dynamics,
                      ),
                    ~cursor=z.refractors.sample_focus,
                    samples,
                  )
            ) {
            | Some(sample) =>
              SampleFocusPerform.capture(
                z,
                Sample.capture_of_sample(sample),
                ap_id,
              )
              |> clear_pending_probe_cursor
            | None => clear_pending_probe_cursor(z)
            };
          };
        }
      };
    resolve(candidates);
  };
};

/* The usual automatic request, for the caret's line, unless another is
 * pending. */
let request_caret_line = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  if (Option.is_some(z.refractors.pending_probe_cursor)
      || !ProbePerform.auto_focus(z)) {
    z;
  } else {
    switch (caret_nearest_ephemeral(~syntax, z)) {
    | Some(id) => ProbePerform.set_pending_probe(~kind=Fill_gap, [id], z)
    | None => z
    };
  };

/* When grout ID preservation keeps the same id across a structural edit,
 * add_ids_from_multi_term won't set pending_probe_cursor; align to the
 * caret-nearest ephemeral instead. Indicated.index gives a piece id, ephemerals
 * key on term ids — try a direct match, then fall back to spatial proximity.
 * Automatic: the edited line moves the focus only if it shows ⊖. */
let align_to_indicated_probe =
    (~is_edited: bool, ~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  is_edited ? request_caret_line(~syntax, z) : z;

/* How many of the outermost frames these stacks have in common, and whether
 * those are all of the sample's. */
let shared_depth = (path: CallStack.t, stack: CallStack.t): (int, bool) => {
  let n_path = List.length(path);
  let n_stack = List.length(stack);
  let n = min(n_path, n_stack);
  /* `shared` frames in common, further in than these two */
  let rec walk = (shared, path: CallStack.t, stack: CallStack.t) =>
    switch (path, stack) {
    | ([], _)
    | (_, []) => shared
    | ([f, ...path], [g, ...stack]) =>
      walk(Id.equal(f.id, g.id) ? shared + 1 : 0, path, stack)
    };
  let shared =
    walk(0, List.drop(path, n_path - n), List.drop(stack, n_stack - n));
  (shared, shared == n_stack);
};

/* How many of a path's calls ran, from the outermost in, as the samples show:
 * a call ran if a sample was taken in it or beneath it, or is of its result
 * where it is called. (A call that ran was called, so its callers ran too.)
 * Judged on eval RESULTS, not statics: stacks contain library (builtin) frame
 * ids absent from UI statics, and samples and stacks both come from the
 * worker.
 *
 * One pass over the samples: a path is as long as the recursion is deep, and
 * so is the list of samples. Memoized on physical identity: every pass asks
 * for the focus's path and the pin, caret moves included, and the inputs are
 * ref-stable. */
let sampled_depth_memo:
  ref(option((Dynamics.Map.t, list((CallStack.t, int))))) =
  ref(None);
let sampled_depth = (~dynamics: Dynamics.Map.t, path: CallStack.t): int => {
  let known =
    switch (sampled_depth_memo^) {
    | Some((d, known)) when phys_equal(d, dynamics) => known
    | Some(_)
    | None => []
    };
  switch (List.Assoc.find(known, path, ~equal=phys_equal)) {
  | Some(depth) => depth
  | None =>
    let from_outermost = Array.of_list(List.rev(path));
    let depth_by = (s: Sample.t): int => {
      let (shared, is_whole_stack) = shared_depth(path, s.call_stack);
      let is_result =
        is_whole_stack
        && shared < Array.length(from_outermost)
        && Id.equal(s.syntax_id, from_outermost[shared].id);
      is_result ? shared + 1 : shared;
    };
    let depth =
      Id.Map.fold(
        dynamics, ~init=0, ~f=(~key as _, ~data as samples, depth) =>
        List.fold(samples, ~init=depth, ~f=(depth, s) =>
          max(depth, depth_by(s))
        )
      );
    sampled_depth_memo :=
      Some((dynamics, [(path, depth), ...List.take(known, 1)]));
    depth;
  };
};

/* Drop a pinned call stack once no sample matches it (call site deleted/
 * unreached) — a dead pin darkens every probe (⍟), since recovery is gated on
 * auto_focus. Skipped on empty dynamics. */
let drop_dead_pin = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  SampleFocusPerform.update_pinned_call(z, p =>
    switch (p) {
    | Some(stack)
        when
          !Id.Map.is_empty(dynamics)
          && sampled_depth(~dynamics, stack) < List.length(stack) =>
      None
    | Some(_)
    | None => p
    }
  );

/* See THE LIFE OF A FOCUS, above. A call that is gone must also leave the
 * remembered part of the path: calls on the path count as shown, so its
 * function's lines would all show ⊖. */
let drop_dead_focus =
    (~dynamics: Dynamics.Map.t, ~syntax: CachedSyntax.t, z: Zipper.t)
    : Zipper.t => {
  let focus = z.refractors.sample_focus;
  let n_path = sampled_depth(~dynamics, focus.call_stack);
  let n_dead = List.length(focus.call_stack) - n_path;
  if (n_dead == 0) {
    z;
  } else {
    let path = List.drop(focus.call_stack, n_dead);
    let kept: Sample.Focus.t =
      if (n_path >= List.length(Sample.Focus.focused_call(focus))) {
        let anchored =
          Option.exists(focus.anchor, ~f=anchor =>
            List.is_suffix(
              path,
              ~suffix=anchor.stack,
              ~equal=CallStack.equal_frame,
            )
          );
        let focus = {
          ...focus,
          call_stack: path,
        };
        anchored
          ? focus
          : {
            ...focus,
            anchor: None,
            time: None,
            step_range: None,
          };
      } else {
        let none = {
          ...Sample.Focus.init,
          pending_focus: focus.pending_focus,
        };
        switch (focus.pinned_stack) {
        | None => none
        /* as Step into leaves it */
        | Some(pinned) => {
            ...none,
            call_stack: pinned,
            index: List.length(pinned) - 1,
            pinned_stack: Some(pinned),
          }
        };
      };
    let z = SampleFocusPerform.update(z, _ => kept);
    has_focus(z) ? z : request_caret_line(~syntax, z);
  };
};

/* What only the samples of the program as it now is can decide: whether the
 * focus still stands, and focus requests. An edit's own pass runs on the
 * dynamics from before the edit, so its request waits for a later pass, as it
 * does while the run is Unsettled. */
let settle =
    (
      ~is_edited: bool,
      ~run: Dynamics.run,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let resolve =
    resolve_pending_probe_cursor(~run, ~dynamics, ~syntax, ~info_map);
  switch (is_edited ? Dynamics.Unsettled : run) {
  | Unsettled => z
  | Stopped => resolve(z)
  | Finished(_) => z |> drop_dead_focus(~dynamics, ~syntax) |> resolve
  };
};

let editor_effects =
    (
      ~is_edited: bool,
      ~run: Dynamics.run,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> ProbePerform.remove_colliding_probes(~syntax)
  |> drop_dead_pin(~dynamics)
  |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
  |> align_to_indicated_probe(~is_edited, ~syntax)
  |> resolve_pending_focus(~dynamics)
  |> settle(~is_edited, ~run, ~dynamics, ~syntax, ~info_map)
  |> ProbePerform.maybe_reset_cursor;
