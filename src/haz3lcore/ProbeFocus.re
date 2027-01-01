/* Per-calculate probe upkeep (`editor_effects`, from Editor.calculate):
 * probes on entries moved to their values, collision cleanup, dead-pin drop,
 * ephemeral regeneration, and sample-focus resolution/alignment against the
 * latest dynamics. */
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
      Refractors.focus_probe_ids(z.refractors),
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
  | Some(piece_id)
      when
        Id.Map.mem(z.refractors.multis.ephemerals, piece_id)
        && Refractors.chooses_focus(piece_id, z.refractors) =>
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
               Refractors.chooses_focus(id, z.refractors)
               && start_pt.row == caret_pt.row
               && caret_pt.col >= start_pt.col
               && caret_pt.col <= end_pt.col
               + 1 =>
           Some(id)
         | _ => None
         }
       );
  };
};

/* Case 1: a pending cursor → first pending id with samples. Case 2: no pending
 * but the cursor went stale (structural edit) → caret-nearest probe. A pin skips
 * case 2 (preserve pinned context) but still resolves case 1. */
let resolve_pending_probe_cursor =
    (
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* A pending cursor whose ids no longer name a live probe that chooses the focus can never resolve; clear it, else it wedges (suppresses alignment, forces the double-calculate pass every action). */
  let z =
    switch (z.refractors.pending_probe_cursor) {
    | Some(ids)
        when
          !
            List.exists(
              ~f=id => Refractors.chooses_focus(id, z.refractors),
              ids,
            ) =>
      Zipper.update_refractors(z, r =>
        {
          ...r,
          pending_probe_cursor: None,
        }
      )
    | _ => z
    };
  let (target_ids, is_pending) =
    switch (z.refractors.pending_probe_cursor) {
    | Some(ids) => (
        Some(
          List.filter(~f=Refractors.chooses_focus(_, z.refractors), ids),
        ),
        true,
      )
    | None =>
      if (cursor_is_aligned(~dynamics, z) || !ProbePerform.auto_focus(z)) {
        (None, false);
      } else {
        switch (Refractors.focus_probe_ids(z.refractors)) {
        | [] => (None, false)
        | ids => (Some(ids), false)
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
        Zipper.update_refractors(z, r =>
          {
            ...r,
            pending_probe_cursor: None,
          }
        );
      | None =>
        Zipper.update_refractors(z, r =>
          {
            ...r,
            pending_probe_cursor: None,
          }
        )
      };
    | None => if (is_pending) {z} else {z}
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
      || !ProbePerform.auto_focus(z)) {
    z;
  } else {
    switch (caret_nearest_ephemeral(~syntax, z)) {
    | Some(id) => ProbePerform.set_pending_probe([id], z)
    | None => z
    };
  };

/* A frame from a library or another cell was never in this editor. Only
   retire calls present before the edit or when these samples were taken.
   The term map includes folded syntax and is current even when statics
   and the worker are still catching up. */
let after_edit = (~sample_terms=?, ~before, ~after, z: Zipper.t) => {
  /* Cutting just the head of f(2) can leave the application ID on (2). */
  let is_call = (terms: TermMap.t, id) =>
    switch (Id.Map.find(terms, id)) {
    /* A bare module item shares its expression's IDs. */
    | Some(Mod({ term: ModExp(e), _ }))
    | Some(Exp(e)) =>
      switch (e.term) {
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_) => true
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Constructor(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | LabelLit(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | FixF(_)
      | TyAlias(_)
      | Use(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_)
      | ModuleExp(_) => false
      }
    /* No other item or sort records an expression frame at its own ID. */
    | Some(_)
    | None => false
    };
  let removed =
    List.exists(~f=(frame: CallStack.frame) =>
      !is_call(after, frame.id)
      && (
        is_call(before, frame.id)
        || Option.exists(sample_terms, ~f=terms => is_call(terms, frame.id))
      )
    );
  let focus = z.refractors.sample_focus;
  let z =
    Option.exists(focus.pinned_stack, ~f=removed)
      ? SampleFocusPerform.update_pinned_call(z, _ => None) : z;
  if (removed(focus.call_stack)) {
    SampleFocusPerform.update(z, f =>
      {
        ...Sample.Focus.init,
        pinned_stack: f.pinned_stack,
        pinned_span: f.pinned_span,
      }
    );
  } else {
    z;
  };
};

/* Drop a pinned call stack once no sample matches it (call site deleted/
 * unreached) — a dead pin darkens every probe (⍟), since recovery is gated on
 * auto_focus. Checked against eval RESULTS, not statics: pinned stacks contain
 * library (builtin) frame ids absent from UI statics, and samples+pins both
 * come from the worker. Skipped on empty dynamics. */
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

let editor_effects =
    (
      ~is_edited: bool,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      ~dynamics: Dynamics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> ProbePerform.move_probes_to_values(~info_map)
  |> ProbePerform.remove_colliding_probes(~syntax)
  |> drop_dead_pin(~dynamics)
  |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
  |> align_to_indicated_probe(~is_edited, ~syntax)
  |> resolve_pending_focus(~dynamics)
  |> resolve_pending_probe_cursor(~dynamics, ~syntax, ~info_map)
  |> ProbePerform.maybe_reset_cursor;
