/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * collision cleanup, dead-pin drop, ephemeral regeneration, and
 * sample-focus resolution/alignment against the latest dynamics.
 *
 * THE LIFE OF A REQUEST to move the focus (Refractors.pending_probe_cursor)
 *
 * Made by
 *   - an edit, for the caret's line. Statics may have to catch up with the
 *     edit before its new lines are known; until then the request names no
 *     live probe, and it takes them on when they appear.
 *   - Auto Probe, for the lines it adds
 *   - the user, who adds or clicks a probe, or steps into a call
 * Met by the first run (Dynamics.run) of the program as it now is that had its
 * probes, once that has Finished or Stopped: of their samples, the focus moves
 * to the one that aligns best with it. An Unsettled run meets none: it has yet
 * to finish, or its samples are from before an edit or a new probe.
 * Also ends when
 *   - that run has no samples of its probes: their code never ran
 *   - none of its probes is left
 *   - another request replaces it
 *   - the user sets the focus by hand: picks a sample, pins, chooses a level,
 *     clears the focus or steps into a call. An edit from before that asks
 *     no more, not even for lines that statics find later. */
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

let cursor_is_aligned_uncached =
    (~dynamics: Dynamics.Map.t, z: Zipper.t): bool => {
  let cursor = z.refractors.sample_focus;
  if (List.is_empty(cursor.call_stack)) {
    true;
  } else {
    let all_probe_ids =
      List.map(~f=fst, Id.Map.to_alist(z.refractors.multis.ephemerals))
      @ List.map(~f=fst, z.refractors.manuals);
    List.exists(
      ~f=
        id =>
          switch (Dynamics.Map.lookup(id, dynamics)) {
          | Some([_, ..._] as samples) =>
            Option.is_some(
              Sample.Selection.most_aligned_index(
                ~ap_id=None,
                cursor,
                samples,
              ),
            )
          | _ => false
          },
      all_probe_ids,
    );
  };
};

/* Memoize the O(probes x samples) verdict on physical identity (runs every Editor.calculate incl. caret moves; inputs ref-stable). */
let cia_key:
  ref(
    option(
      (
        Dynamics.Map.t,
        Id.Map.t(Refractors.entry),
        list((Id.t, Refractors.entry)),
        Sample.Focus.t,
        bool,
      ),
    ),
  ) =
  ref(None);

let cursor_is_aligned = (~dynamics: Dynamics.Map.t, z: Zipper.t): bool => {
  let cursor = z.refractors.sample_focus;
  let ephemerals = z.refractors.multis.ephemerals;
  let manuals = z.refractors.manuals;
  switch (cia_key^) {
  | Some((d, e, m, c, verdict))
      when
        phys_equal(d, dynamics)
        && phys_equal(e, ephemerals)
        && phys_equal(m, manuals)
        && Sample.Focus.equal(c, cursor) => verdict
  | _ =>
    let verdict = cursor_is_aligned_uncached(~dynamics, z);
    cia_key := Some((dynamics, ephemerals, manuals, cursor, verdict));
    verdict;
  };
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

/* Whether this run settles the pending request; see THE LIFE OF A REQUEST. A
 * probe that a finished run did not have was just added: the next one has it. */
let request_due = (~run: Dynamics.run, z: Zipper.t): bool =>
  switch (z.refractors.pending_probe_cursor, run) {
  | (None, _)
  | (Some(_), Unsettled) => false
  | (Some(_), Stopped) => true
  | (Some(ids), Finished(targets)) =>
    List.for_all(ids, ~f=id =>
      Id.Map.mem(targets, id) || !ProbePerform.has_probe(id, z)
    )
  };

/* Give up a due request none of whose probes has samples: while it stands, the
 * focus aligns to nothing else. */
let drop_unsampled_request =
    (~run: Dynamics.run, ~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t => {
  let has_samples = id =>
    switch (Dynamics.Map.lookup(id, dynamics)) {
    | Some([_, ..._]) => true
    | Some([])
    | None => false
    };
  switch (z.refractors.pending_probe_cursor) {
  | Some(ids) when request_due(~run, z) && !List.exists(~f=has_samples, ids) =>
    SampleFocusPerform.end_request(z)
  | Some(_)
  | None => z
  };
};

/* Case 1: a pending cursor → first pending id with samples. Case 2: no pending
 * but the cursor went stale (structural edit) → caret-nearest probe. A pin skips
 * case 2 (preserve pinned context) but still resolves case 1. */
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
    | Some(ids)
        when !List.exists(~f=id => ProbePerform.has_probe(id, z), ids) =>
      SampleFocusPerform.end_request(z)
    | _ => z
    };
  let target_ids =
    switch (z.refractors.pending_probe_cursor) {
    | Some(ids) => request_due(~run, z) ? Some(ids) : None
    | None =>
      if (cursor_is_aligned(~dynamics, z) || !ProbePerform.auto_focus(z)) {
        None;
      } else {
        let all_ids =
          List.map(~f=fst, Id.Map.to_alist(z.refractors.multis.ephemerals))
          @ List.map(~f=fst, z.refractors.manuals);
        switch (all_ids) {
        | [] => None
        | _ => Some(all_ids)
        };
      }
    };

  switch (target_ids) {
  | None => z
  | Some(ids) =>
    /* Prioritize caret-nearest probe */
    let ids =
      switch (caret_nearest_ephemeral(~syntax, z)) {
      | Some(nearest) when List.mem(ids, nearest, ~equal=Id.equal) => [
          nearest,
          ...List.filter(~f=i => !Id.equal(i, nearest), ids),
        ]
      | Some(nearest) => [nearest, ...ids]
      | None => ids
      };

    let first_with_samples =
      List.find_map(
        ~f=
          id =>
            switch (Dynamics.Map.lookup(id, dynamics)) {
            | Some([_, ..._] as s) => Some((id, s))
            | Some([])
            | None => None
            },
        ids,
      );
    switch (first_with_samples) {
    | Some((probe_id, samples)) =>
      let ap_id =
        Option.bind(
          Statics.Map.lookup(probe_id, info_map),
          ~f=Sample.Focus.cur_var_ap,
        );
      let selected =
        Sample.Selection.most_aligned_sample(
          ~ap_id,
          ~cursor=z.refractors.sample_focus,
          samples,
        );
      switch (selected) {
      | Some(sample) =>
        let z =
          SampleFocusPerform.capture(
            z,
            Sample.capture_of_sample(sample),
            ap_id,
          );
        SampleFocusPerform.end_request(z);
      | None => SampleFocusPerform.end_request(z)
      };
    | None => z
    };
  };
};

/* When grout ID preservation keeps the same id across a structural edit,
 * add_ids_from_multi_term won't set pending_probe_cursor; align to the
 * caret-nearest ephemeral instead. Indicated.index gives a piece id, ephemerals
 * key on term ids — try a direct match, then fall back to spatial proximity. */
let align_to_indicated_probe =
    (~is_edited: bool, ~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  if (!is_edited
      || Option.is_some(z.refractors.pending_probe_cursor)
      || !ProbePerform.auto_focus(z)
      || Id.Map.is_empty(z.refractors.multis.ids)) {
    z;
  } else {
    /* no line there yet: the request takes on the lines found later */
    ProbePerform.set_pending_probe(
      Option.to_list(caret_nearest_ephemeral(~syntax, z)),
      z,
    );
  };

/* Lines new in an edit's own pass are a new request. Lines that turn up later
 * are ones that statics have only now found, so they belong to the request of
 * the edit before, if that still stands and has no probe left. */
let add_auto_lines =
    (
      ~is_edited: bool,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let request = z.refractors.pending_probe_cursor;
  let z = ProbePerform.add_ids_from_multi_term(~syntax, ~info_map, z);
  let takes_new_lines =
    is_edited
    || Option.exists(request, ~f=ids =>
         !List.exists(ids, ~f=id => ProbePerform.has_probe(id, z))
       );
  takes_new_lines
    ? z
    : Zipper.update_refractors(z, r =>
        {
          ...r,
          pending_probe_cursor: request,
        }
      );
};

/* Drop a pinned call stack once no sample matches it (call site deleted/
 * unreached) — a dead pin darkens every probe (⍟), since recovery is gated on
 * auto_focus. Checked against eval RESULTS, not statics: pinned stacks contain
 * builtin/worker-minted ids absent from UI statics, and samples+pins both come
 * from the worker (process-consistent). Skipped on empty dynamics. */
let drop_dead_pin = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  SampleFocusPerform.update_pinned_call(z, p =>
    switch (p) {
    | Some(stack) when !Id.Map.is_empty(dynamics) =>
      let pinned_ids = CallStack.ids_of_stack(stack);
      let (head_id, tail_ids) =
        switch (pinned_ids) {
        | [hd, ...tl] => (Some(hd), tl)
        | [] => (None, [])
        };
      let alive = (s: Sample.t) => {
        let s_ids = CallStack.ids_of_stack(s.call_stack);
        List.is_suffix(s_ids, ~suffix=pinned_ids, ~equal=Id.equal)
        || Option.equal(Id.equal, Some(s.syntax_id), head_id)
        && List.equal(Id.equal, s_ids, tail_ids);
      };
      Id.Map.exists(dynamics, ~f=samples => List.exists(~f=alive, samples))
        ? Some(stack) : None;
    | x => x
    }
  );

/* What only the samples of the program as it now is can decide: requests to
 * move the focus, and whether it is still aligned. */
let settle =
    (
      ~run: Dynamics.run,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  switch (run) {
  | Unsettled => z
  | Stopped
  | Finished(_) =>
    z
    |> drop_unsampled_request(~run, ~dynamics)
    |> resolve_pending_probe_cursor(~run, ~dynamics, ~syntax, ~info_map)
  };

/* A pin is dropped only on a finished run's samples: until then the pinned
 * call may just not have run yet. */
let judge_pin =
    (~run: Dynamics.run, ~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  switch (run) {
  | Unsettled
  | Stopped => z
  | Finished(_) => drop_dead_pin(~dynamics, z)
  };

/* resolve_pending_focus is not left to settle: it needs an exact call-stack
 * match, so partial samples cannot mislead it. */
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
  |> judge_pin(~run, ~dynamics)
  |> add_auto_lines(~is_edited, ~syntax, ~info_map)
  |> align_to_indicated_probe(~is_edited, ~syntax)
  |> resolve_pending_focus(~dynamics)
  |> settle(~run, ~dynamics, ~syntax, ~info_map)
  |> ProbePerform.maybe_reset_cursor;
