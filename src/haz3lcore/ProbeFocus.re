/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * collision cleanup, dead-pin drop, ephemeral regeneration, and
 * sample-focus resolution/alignment against the latest dynamics. */
open Util;
open Language;

let resolve_pending_focus = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  switch (z.refractors.sample_focus.pending_focus) {
  | None => z
  | Some({probe_id, target_stack}) =>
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
                ~below=
                  Sample.Selection.below_of(~cursor, ~probe_id=id, dynamics),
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

/* No focus at all: nothing has been selected or captured yet. Then no line
 * shows ⊖, but each shows its own first sample, possibly from different
 * calls, so an automatic request sets a focus rather than only filling
 * gaps. */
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

/* Case 1: a pending request → its first probe with samples, caret-nearest
 * first. Automatic requests (Refractors.pending_probe_cursor) move the focus
 * only to fill a gap: when that probe already shows an aligned sample, nothing
 * moves, unless there is no focus at all, which they then set. The
 * caret-nearest probe is automatic even when injected into an explicit
 * request, which then falls through to its own probes. Case 2: no
 * pending but the cursor went stale (structural edit) → caret-nearest probe.
 * A pin skips case 2 (preserve pinned context) and drops automatic requests,
 * but still resolves explicit ones. */
let resolve_pending_probe_cursor =
    (
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* A pending cursor whose ids no longer name a live probe can never resolve; clear it, else it wedges (suppresses alignment, forces the double-calculate pass every action). */
  let z =
    switch (z.refractors.pending_probe_cursor) {
    | Some({ids, _})
        when !List.exists(~f=id => ProbePerform.has_probe(id, z), ids) =>
      clear_pending_probe_cursor(z)
    | Some({kind: Fill_gap, _}) when !ProbePerform.auto_focus(z) =>
      clear_pending_probe_cursor(z)
    | _ => z
    };
  let request =
    switch (z.refractors.pending_probe_cursor) {
    | Some({ids, kind}) => Some((ids, kind))
    | None =>
      if (cursor_is_aligned(~dynamics, z) || !ProbePerform.auto_focus(z)) {
        None;
      } else {
        /* Nothing is aligned, so there is always a gap to fill. */
        let all_ids =
          List.map(~f=fst, Id.Map.to_alist(z.refractors.multis.ephemerals))
          @ List.map(~f=fst, z.refractors.manuals);
        switch (all_ids) {
        | [] => None
        | _ => Some((all_ids, Explicit))
        };
      }
    };

  switch (request) {
  | None => z
  | Some((ids, kind: Refractors.request_kind)) =>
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
      | [] => z /* nothing has samples yet; stay pending */
      | [(probe_id, candidate_kind: Refractors.request_kind), ...rest] =>
        switch (Dynamics.Map.lookup(probe_id, dynamics)) {
        | None
        | Some([]) => resolve(rest)
        | Some(samples) =>
          let ap_id =
            switch (Statics.Map.lookup(probe_id, info_map)) {
            | Some(statics) => Sample.Focus.cur_var_ap(statics)
            | None => None
            };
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

/* When grout ID preservation keeps the same id across a structural edit,
 * add_ids_from_multi_term won't set pending_probe_cursor; align to the
 * caret-nearest ephemeral instead. Indicated.index gives a piece id, ephemerals
 * key on term ids — try a direct match, then fall back to spatial proximity.
 * Automatic: the edited line moves the focus only if it shows ⊖. */
let align_to_indicated_probe =
    (~is_edited: bool, ~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t =>
  if (!is_edited
      || Option.is_some(z.refractors.pending_probe_cursor)
      || !ProbePerform.auto_focus(z)) {
    z;
  } else {
    switch (caret_nearest_ephemeral(~syntax, z)) {
    | Some(id) => ProbePerform.set_pending_probe(~kind=Fill_gap, [id], z)
    | None => z
    };
  };

/* Drop a pinned call stack once no sample matches it (call site deleted/
 * unreached) — a dead pin darkens every probe (⍟), since recovery is gated on
 * auto_focus. Checked against eval RESULTS, not statics: pinned stacks contain
 * library (builtin) frame ids absent from UI statics, and samples+pins both
 * come from the worker. Skipped on empty dynamics. */
let drop_dead_pin = (~dynamics: Dynamics.Map.t, z: Zipper.t): Zipper.t =>
  Id.Map.is_empty(dynamics)
    ? z
    : SampleFocusPerform.drop_pin_when(
        z,
        stack => {
          let pinned_ids = CallStack.ids_of_stack(stack);
          let (head_id, tail_ids) =
            switch (pinned_ids) {
            | [hd, ...tl] => (Some(hd), tl)
            | [] => (None, [])
            };
          let alive = (s: Sample.t) => {
            let s_ids = CallStack.ids_of_stack(s.call_stack);
            ListUtil.is_suffix_of(pinned_ids, s_ids)
            || Option.equal(Id.equal, Some(s.syntax_id), head_id)
            && List.equal(Id.equal, s_ids, tail_ids);
          };
          !
            Id.Map.exists(dynamics, ~f=samples =>
              List.exists(~f=alive, samples)
            );
        },
      );

/* Focus requests resolve only on dynamics of the program as it now is: not
 * in an edit's pass, which runs on the dynamics from before the edit, and not
 * while `dynamics_current` is false (a re-run is pending or streaming, or the
 * statics it waits on are deferred). The request waits for a later pass. */
let resolve_when_current =
    (
      ~is_edited: bool,
      ~dynamics_current: bool,
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  is_edited || !dynamics_current
    ? z : resolve_pending_probe_cursor(~dynamics, ~syntax, ~info_map, z);

/* A pin is judged dead on the same dynamics a request resolves on: stale or
 * partial samples (an edit's pass, a re-run still pending or streaming, a
 * result whose samples are not yet materialized) can lack a call the
 * program still makes. */
let drop_dead_pin_when_current =
    (
      ~is_edited: bool,
      ~dynamics_current: bool,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  is_edited || !dynamics_current ? z : drop_dead_pin(~dynamics, z);

let editor_effects =
    (
      ~is_edited: bool,
      ~dynamics_current: bool,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> ProbePerform.remove_colliding_probes(~syntax)
  |> drop_dead_pin_when_current(~is_edited, ~dynamics_current, ~dynamics)
  |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
  |> align_to_indicated_probe(~is_edited, ~syntax)
  |> resolve_pending_focus(~dynamics)
  |> resolve_when_current(
       ~is_edited,
       ~dynamics_current,
       ~dynamics,
       ~syntax,
       ~info_map,
     )
  |> ProbePerform.maybe_reset_cursor;
