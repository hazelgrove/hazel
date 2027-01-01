open Util;
open OptUtil.Syntax;
open Language;
open ProbeTargets;

/* The caret's line: the probe drawn on the caret's row, wherever the caret is
 * on it, whether the user or Auto Probe put it there. A probe is drawn on its
 * term's last row, and a row has one. On another row of such a term, the probe
 * of the term that the caret is at. */
let caret_line =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t)
    : option(Id.t) => {
  let row = Zipper.Caret.point(syntax.measured, z).row;
  let is_on_row = id =>
    TermData.extreme_measures(id, syntax.term_data, syntax.measured)
    |> Option.exists(~f=((_, end_pt: Point.t)) => end_pt.row == row);
  Option.first_some(
    List.find(SampleFocusPerform.probes(z), ~f=is_on_row),
    indicated(~info_map, z)
    |> Option.filter(~f=id => SampleFocusPerform.has_probe(id, z)),
  );
};

/* The order in which an automatic request tries lines: the caret's, then the
 * others from the top. */
let request_order =
    (
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
      ids: list(Id.t),
    )
    : list(Id.t) => {
  let sorted = sort_ids_lexically(~syntax, ids);
  switch (caret_line(~syntax, ~info_map, z)) {
  | Some(id) when List.mem(ids, id, ~equal=Id.equal) => [
      id,
      ...List.filter(~f=id' => !Id.equal(id, id'), sorted),
    ]
  | Some(_)
  | None => sorted
  };
};

/* Carry over the ephemeral entry's model; a fresh default would visibly reset
 * the probe once the ephemeral is filtered out on the next rebuild. */
let promote_to_manual = (id: Id.t, z: Zipper.t): Zipper.t => {
  let model =
    Id.Map.find(z.refractors.multis.ephemerals, id)
    |> Option.map(~f=(e: Refractors.entry) => e.model);
  Zipper.add_manual(~model?, id, Probe, z);
};

let has_no_probes = (z: Zipper.t): bool =>
  List.is_empty(SampleFocusPerform.probes(z))
  && Id.Map.is_empty(z.refractors.multis.ids);

/* Only at the end of a pass (ProbeFocus.editor_effects): an action that
 * replaces a probe has none for a moment. Nor while Auto Probe follows the
 * caret: it is at a definition without lines, and has taken nothing away. */
let maybe_reset_cursor = (~autoprobe_mode: AutoProbe.t, z: Zipper.t): Zipper.t =>
  has_no_probes(z) && !AutoProbe.equal(autoprobe_mode, Caret)
    ? SampleFocusPerform.reset(z) : z;

let rm_multi =
    (~drill: bool=true, ~info_map: Statics.Map.t, id: Id.t, z: Zipper.t)
    : Zipper.t => {
  /* drill=false removes the id directly (must match how it was added). */
  let target_ids = drill ? target_subterm_ids(id, info_map) : [id];
  let without = map =>
    Id.Map.filter_keys(map, ~f=id =>
      !List.mem(target_ids, id, ~equal=Id.equal)
    );
  Zipper.update_refractors(z, refractors =>
    {
      ...refractors,
      multis: {
        ids: without(refractors.multis.ids),
        suppressed: without(refractors.multis.suppressed),
        ephemerals: without(refractors.multis.ephemerals),
      },
    }
  );
};

let rm_manual = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  Zipper.update_manuals(
    List.filter(~f=((id, _)) => !List.mem(ids, id, ~equal=Id.equal)),
    z,
  );

/* Statics may lag an edit. Only look inside projectors if both indexes
   miss: a folded comment has neither a term nor a visible measurement.
   Nested projectors have their own entries in syntax.projectors. */
let live_target = (~syntax: CachedSyntax.t, id) =>
  Id.Map.mem(syntax.term_data, id)
  || Option.is_some(Measured.find_opt_by_id(id, syntax.measured))
  || Id.Map.exists(syntax.projectors, ~f=p =>
       Segment.exists_deep(
         ~f=piece => Id.equal(Piece.id(piece), id),
         [p.syntax],
       )
     );

/* A saved program can have a probe on a labeled entry, and an edit can make an
 * entry of a probed expression: put it on the value, with its state, unless
 * the value has one of its own. The focus and a request that waits go along. A
 * pin is a call, by the ids of applications, so it needs no change. */
let move_probes_to_values = (~info_map: Statics.Map.t, z: Zipper.t): Zipper.t => {
  let to_value = id => entry_to_value(id, info_map);
  let is_on_entry = ((id, _)) => !Id.equal(id, to_value(id));
  let move = manuals =>
    List.fold_left(
      manuals,
      ~init=[],
      ~f=(moved, (id, entry)) => {
        let has = List.Assoc.mem(_, to_value(id), ~equal=Id.equal);
        is_on_entry((id, entry)) && (has(manuals) || has(moved))
          ? moved : [(to_value(id), entry), ...moved];
      },
    )
    |> List.rev;
  (
    List.exists(z.refractors.manuals, ~f=is_on_entry)
      ? Zipper.update_manuals(move, z) : z
  )
  |> SampleFocusPerform.move_probes(~f=to_value);
};

/* After edits, probes can reflow onto the same line; keep the rightmost, drop the rest. */
let remove_colliding_probes = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t => {
  let (row_to_probes, departed) =
    List.fold_right(
      ~f=
        ((probe_id, _), (acc, departed)) =>
          switch (
            TermData.extreme_measures(
              probe_id,
              syntax.term_data,
              syntax.measured,
            )
          ) {
          | Some((_, end_pt)) =>
            let existing =
              IntMap.find_opt(end_pt.row, acc) |> Option.value(~default=[]);
            (
              IntMap.add(
                end_pt.row,
                [(probe_id, end_pt.col), ...existing],
                acc,
              ),
              departed,
            );
          | None when live_target(~syntax, probe_id) => (acc, departed)
          | None => (acc, [probe_id, ...departed])
          },
      z.refractors.manuals,
      ~init=(IntMap.empty, []),
    );

  let ids_to_remove =
    IntMap.fold(
      (_, probes, acc) =>
        switch (probes) {
        | []
        | [_] => acc
        | _ =>
          let sorted =
            List.sort(~compare=((_, a), (_, b)) => compare(b, a), probes);
          let to_remove = List.tl_exn(sorted) |> List.map(~f=fst);
          to_remove @ acc;
        },
      row_to_probes,
      departed,
    );

  let z = List.is_empty(ids_to_remove) ? z : rm_manual(ids_to_remove, z);
  /* A request can outlive one of its targets during deferred statics.
     Automatic requests may be empty until their lines are known. */
  switch (z.refractors.pending_probe_cursor) {
  | Some({ ids, kind } as request)
      when !List.for_all(ids, ~f=live_target(~syntax)) =>
    let ids = List.filter(ids, ~f=live_target(~syntax));
    switch (kind, ids) {
    | (Explicit, []) => SampleFocusPerform.clear_pending_probe_cursor(z)
    | _ =>
      Zipper.update_refractors(z, r =>
        {
          ...r,
          pending_probe_cursor:
            Some({
              ...request,
              ids,
            }),
        }
      )
    };
  | _ => z
  };
};

let add_manual_targets =
    (~syntax: CachedSyntax.t, target_ids: list(Id.t), z: Zipper.t): Zipper.t => {
  /* Get ending rows for all new probe targets */
  let target_end_rows =
    target_ids
    |> List.filter_map(~f=id =>
         TermData.extreme_measures(id, syntax.term_data, syntax.measured)
         |> Option.map(~f=((_, end_pt: Point.t)) => end_pt.row)
       );

  let conflicting_ids =
    List.fold_right(
      ~f=
        ((probe_id, _), acc) =>
          switch (
            TermData.extreme_measures(
              probe_id,
              syntax.term_data,
              syntax.measured,
            )
          ) {
          | Some((_, end_pt))
              when List.mem(target_end_rows, end_pt.row, ~equal=Int.equal) => [
              probe_id,
              ...acc,
            ]
          | _ => acc
          },
      z.refractors.manuals,
      ~init=[],
    );

  let z = rm_manual(conflicting_ids, z);
  let z =
    List.fold_left(
      ~f=(z, id) => Zipper.add_manual(id, Probe, z),
      ~init=z,
      target_ids,
    );

  SampleFocusPerform.set_pending_probe(
    ~kind=Explicit,
    sort_ids_lexically(~syntax, target_ids),
    z,
  );
};

let add_manual =
    (~syntax: CachedSyntax.t, id: Id.t, info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  switch (target_subterm_ids(id, info_map)) {
  | [] =>
    /* Not probeable: a pending_probe_cursor that never resolves would suppress alignment and force CellEditor's double-calculate pass. */
    z
  | target_ids => add_manual_targets(~syntax, target_ids, z)
  };

let toggle_manual =
    (~syntax: CachedSyntax.t, id: Id.t, ~info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  switch (probe_status(id, info_map, z.refractors)) {
  | Multi => rm_multi(~info_map, id, z) |> add_manual(~syntax, id, info_map)
  | Statics(ids) => rm_manual(ids, z) |> add_manual(~syntax, id, info_map)
  | Manual(ids) => rm_manual(ids, z)
  | Ephemeral(_)
  | Suppressed(_)
  | Non => add_manual(~syntax, id, info_map, z)
  };

let add_suppression = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  Zipper.update_suppressed(
    suppressed =>
      List.fold_left(
        ~f=(map, id) => Id.Map.set(map, ~key=id, ~data=()),
        ~init=suppressed,
        ids,
      ),
    z,
  );

let rm_suppression = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  Zipper.update_suppressed(
    suppressed =>
      Id.Map.filteri(suppressed, ~f=(~key as id, ~data as _) =>
        !List.mem(ids, id, ~equal=Id.equal)
      ),
    z,
  );

/* Showing a hidden autoprobe line again is adding a probe: request the focus
 * explicitly, as add_manual does (its reappearance alone would only fill a
 * gap). */
let show_suppressed = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  rm_suppression(ids, z)
  |> SampleFocusPerform.set_pending_probe(~kind=Explicit, ids);

let add_ids_from_multi_term =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t => {
  /* Prune anchors before rebuilding their ephemerals and suppressions. */
  let anchors =
    Id.Map.filter_keys(z.refractors.multis.ids, ~f=live_target(~syntax));
  let all_ids =
    List.concat_map(
      ~f=ids_from_term(~syntax, ~info_map),
      Id.Map.keys(anchors),
    );
  let z =
    Zipper.update_refractors(z, r =>
      {
        ...r,
        multis: {
          ...r.multis,
          ids: anchors,
          suppressed:
            Id.Map.filter_keys(r.multis.suppressed, ~f=id =>
              List.mem(all_ids, id, ~equal=Id.equal)
            ),
        },
      }
    );
  let manual_ids = List.map(~f=fst, z.refractors.manuals);
  let ids =
    List.filter(
      ~f=
        id =>
          !List.mem(manual_ids, id, ~equal=Id.equal)
          && !Id.Map.mem(z.refractors.multis.suppressed, id),
      all_ids,
    );
  /* the ⇓ toggle's probe outlives the rebuild; a manual probe on the
     same term wins */
  let tail =
    switch (z.refractors.tail_target) {
    | Some(id) when !List.mem(manual_ids, id, ~equal=Id.equal) => [id]
    | _ => []
    };
  let manual_end_rows =
    List.filter_map(
      ~f=
        ((id, _)) =>
          TermData.extreme_measures(id, syntax.term_data, syntax.measured)
          |> Option.map(~f=((_, end_loc: Measured.Point.t)) => end_loc.row),
      z.refractors.manuals,
    );
  let ids =
    List.filter(
      ~f=
        id =>
          TermData.extreme_measures(id, syntax.term_data, syntax.measured)
          |> Option.for_all(~f=((_, end_loc: Measured.Point.t)) =>
               !List.mem(manual_end_rows, end_loc.row, ~equal=Int.equal)
             ),
      ids,
    );
  /* Showing the program value adds a display. Only newly probed terms
     can replace a pending choice of call, even on the same check. */
  let displays =
    ids @ List.filter(tail, ~f=id => !List.mem(ids, id, ~equal=Id.equal));
  let old_ephemerals = z.refractors.multis.ephemerals;
  /* Preserve surviving ephemeral entries; a fresh mk_entry per id would wipe per-probe state (e.g. drawer_mode). */
  let new_ephemeral_map =
    List.fold_left(
      ~f=
        (map, id) =>
          switch (Id.Map.find(old_ephemerals, id)) {
          | Some(existing) => Id.Map.set(map, ~key=id, ~data=existing)
          | None =>
            /* the ⇓ probe opens as a drawer */
            let model =
              List.mem(tail, id, ~equal=Id.equal)
                ? Some(ProbeProj.tail_model) : None;
            Id.Map.set(
              map,
              ~key=id,
              ~data=Refractors.mk_entry(~model?, Probe),
            );
          },
      ~init=Id.Map.empty,
      displays,
    );
  /* Keep the previous ephemerals ref when unchanged: a fresh map makes CachedSyntax rebuild Measured (O(program)) every frame (gates on `multis.ephemerals !==`). */
  let z =
    if (Id.Map.equal(
          Refractors.equal_entry,
          new_ephemeral_map,
          old_ephemerals,
        )) {
      z;
    } else {
      Zipper.update_ephemerals(_ => new_ephemeral_map, z);
    };
  z;
};

/* A change of the probes by the user, or by an edit that puts two on one line:
 * it ends the pin if it takes away the probe of the pinned call, in whatever
 * way, and leaves none there. The clicked line is forgotten likewise, unless a
 * call was clicked there, which stays the focus; if that was all there was, the
 * focus ends. Auto Probe's lines follow only in the next pass,
 * so they are looked up ahead, before the change too: a line that an edit has
 * taken away is not this change's doing. */
let changing_probes =
    (
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      change: Zipper.t => Zipper.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  let changed = change(z);
  let has = (id, z) =>
    SampleFocusPerform.has_probe(
      id,
      add_ids_from_multi_term(~syntax, ~info_map, z),
    );
  let is_left = id => has(id, changed) || !has(id, z);
  if (phys_equal(changed, z)) {
    z;
  } else {
    let changed =
      SampleFocusPerform.update_pinned_call(
        changed,
        Option.filter(~f=pinned
          /* Removing a probe at a live call unpins it. Deleting its
             syntax drops the probe, but the pin waits for the run to
             settle (ProbeFocus.drop_dead_pin). */
          =>
            List.hd(pinned)
            |> Option.for_all(~f=id =>
                 !live_target(~syntax, id) || is_left(id)
               )
          ),
      );
    let focus = changed.refractors.sample_focus;
    Option.for_all(focus.probe, ~f=is_left)
    || Sample.Focus.is_at_call_site(focus)
      ? changed : SampleFocusPerform.forget_line(changed);
  };
};

/* The Auto Probe lines that were not there before join an automatic request
 * that waits. Without one they ask for nothing: statics find an edit's lines
 * some time after it, and by then the user may have ended its request. */
let new_lines_join_request =
    (
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      ~before: Id.Map.t(Refractors.entry),
      z: Zipper.t,
    )
    : Zipper.t =>
  switch (z.refractors.pending_probe_cursor) {
  | Some({ kind: Fill_gap, _ }) =>
    let new_ids =
      Id.Map.keys(z.refractors.multis.ephemerals)
      |> List.filter(~f=id => !Id.Map.mem(before, id));
    switch (new_ids) {
    | [] => z
    | [_, ..._] =>
      SampleFocusPerform.set_pending_probe(
        ~kind=Fill_gap,
        request_order(~syntax, ~info_map, z, new_ids),
        z,
      )
    };
  | Some({ kind: Explicit | If_lost, _ })
  | None => z
  };

let add_multi =
    (
      id: Id.t,
      ~drill: bool=true,
      ~request: option(Refractors.request_kind),
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* drill=false probes the id directly, no subterm drilling (auto probe stays on the top-level def). */
  let target_ids = drill ? target_subterm_ids(id, info_map) : [id];
  let z =
    Zipper.update_refractors(z, refractors =>
      {
        ...refractors,
        multis: {
          ...refractors.multis,
          ids:
            List.fold_left(
              ~f=(map, id) => Id.Map.set(map, ~key=id, ~data=()),
              ~init=z.refractors.multis.ids,
              target_ids,
            ),
        },
      }
    )
    |> add_ids_from_multi_term(~syntax, ~info_map);

  switch (request) {
  | None => z
  | Some(kind) =>
    /* same target_ids as multis.ids, so ephemeral ids match for sample lookup */
    let ephemeral_ids =
      List.concat_map(~f=ids_from_term(~syntax, ~info_map), target_ids);
    let ids =
      switch (kind) {
      | Fill_gap => request_order(~syntax, ~info_map, z, ephemeral_ids)
      | Explicit
      | If_lost => sort_ids_lexically(~syntax, ephemeral_ids)
      };
    SampleFocusPerform.set_pending_probe(~kind, ids, z);
  };
};

let toggle_multi =
    (~syntax: CachedSyntax.t, id: Id.t, info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  switch (probe_status(id, info_map, z.refractors)) {
  | Multi => rm_multi(~info_map, id, z)
  | Manual(ids)
  | Statics(ids) =>
    rm_manual(ids, z)
    |> add_multi(id, ~request=Some(Explicit), ~syntax, ~info_map)
  | Ephemeral(_)
  | Suppressed(_)
  | Non =>
    /* Use same gating as manual probes: if target_subterm_ids returns [],
       the term is not probeable. */
    switch (target_subterm_ids(id, info_map)) {
    | [] => z /* Can't probe this (type, type pattern, label, etc.) */
    | _ => add_multi(id, ~request=Some(Explicit), ~syntax, ~info_map, z)
    }
  };

/* A definition can span several lines. Toggle one probe per line. */
let is_definition_form = (id: Id.t, info_map: Statics.Map.t): bool =>
  switch (Statics.Map.lookup(id, info_map)) {
  | Some(
      InfoExp({
        user_term:
          { term: Let(_) | ModuleExp(_) | Test(_) | HintedTest(_), _ },
        _,
      }),
    )
  | Some(
      InfoMod({
        user_term: { term: ModLet(_) | ModuleMod(_) | ModRenamed(_), _ },
        _,
      }),
    ) =>
    true
  | _ => false
  };

/* Unified probe toggle: on definitions and tests, adds/removes multi
   probes; on other terms, adds/removes manual probes. This merges the
   previously separate ToggleManual/ToggleMulti actions into a single
   context-sensitive action behind one keyboard shortcut (Cmd+E). */
let toggle_probe =
    (~syntax: CachedSyntax.t, id: Id.t, ~info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  if (is_definition_form(id, info_map)) {
    /* Definition form: use multi probe */
    switch (probe_status(id, info_map, z.refractors)) {
    | Multi => rm_multi(~info_map, id, z)
    | Manual(ids) => rm_manual(ids, z)
    | Statics(ids) =>
      rm_manual(ids, z)
      |> add_multi(id, ~request=Some(Explicit), ~syntax, ~info_map)
    | Ephemeral(ids) => add_suppression(ids, z)
    | Suppressed(ids) => show_suppressed(ids, z)
    | Non =>
      switch (target_subterm_ids(id, info_map)) {
      | [] => z
      | _ => add_multi(id, ~request=Some(Explicit), ~syntax, ~info_map, z)
      }
    };
  } else if (Option.equal(Id.equal, z.refractors.tail_target, Some(id))) {
    /* Ctrl+E toggles the user's probe here. Only the value switch can
       suppress the program drawer. */
    toggle_manual(
      ~syntax,
      id,
      ~info_map,
      z,
    );
  } else {
    /* Non-definition: use manual probe */
    switch (probe_status(id, info_map, z.refractors)) {
    | Manual(ids) => rm_manual(ids, z) |> add_suppression(ids)
    | Multi => rm_multi(~info_map, id, z)
    | Statics(ids) => rm_manual(ids, z) |> add_manual(~syntax, id, info_map)
    | Ephemeral(ids) => add_suppression(ids, z)
    | Suppressed(ids) => show_suppressed(ids, z)
    | Non => add_manual(~syntax, id, info_map, z)
    };
  };

/* For function-sugar (`let f(args) = body`, or curried `let f(x)(y) = body`),
   params live in the surface binder outside the body's rows, so return their
   pattern ids (one per argument group) to anchor separately.
   Desugaring inserts Fun parents. Climb past them to the enclosing let
   expression or module item. */
let function_sugar_param_anchors =
    (info_map: Statics.Map.t, def_id: Id.t): list(Id.t) => {
  let anchors = {
    let* ci = Statics.Map.lookup(def_id, info_map);
    /* A call in the continuation belongs to its caller. Only the
       definition itself receives the written value parameters. */
    let anchor = (pat, def: Exp.t) =>
      if (Id.equal(def_id, Exp.rep_id(def))) {
        SugaredLet.detect(pat)
        |> Option.map(~f=((_, args, _)) =>
             List.map(SugaredLet.value_params(args), ~f=Pat.rep_id)
           );
      } else {
        None;
      };
    let rec climb = (ancs: list(Id.t)): option(list(Id.t)) =>
      switch (ancs) {
      | [] => None
      | [anc_id, ...rest] =>
        switch (Statics.Map.lookup(anc_id, info_map)) {
        | Some(InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ }))
        | Some(
            InfoMod({
              user_term:
                { term: ModLet(pat, def) | ModRenamed(_, pat, def), _ },
              _,
            }),
          ) =>
          anchor(pat, def)
        | Some(
            InfoExp({ user_term: { term: ModuleExp(mp, def, _), _ }, _ }),
          )
        | Some(InfoMod({ user_term: { term: ModuleMod(mp, def), _ }, _ })) =>
          anchor(MPat.to_pat(mp), def)
        | _ => climb(rest)
        }
      };
    climb(Info.ancestors_of(ci));
  };
  Option.value(anchors, ~default=[]);
};

/* Step into the call that a sample is the result of: when f(x) is called 5
 * times, that one, not all five. (So it is in the sample's menu and not in the
 * term's.) The function's lines get probes, the call is pinned, and the caret
 * goes to the function's parameters. */
let step_into_call =
    (
      ~syntax: CachedSyntax.t,
      ~caller: list(Id.t),
      ~frame: CallStack.frame,
      info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : option(Zipper.t) => {
  let ap_id = frame.id;
  /* Tier 1 (static): resolve the fn via its name's let-binding (fn position is a let-bound var). */
  let static_body_id = {
    let* ci_ap = Statics.Map.lookup(ap_id, info_map);
    let* binding_id =
      switch (ci_ap) {
      | InfoExp({
          user_term: { term: Ap(_, { term: Var(_), _ } as fun_expr, _), _ },
          _,
        }) =>
        let* ci_var =
          Statics.Map.lookup(IdTagged.rep_id(fun_expr), info_map);
        Info.get_binding_site(ci_var);
      | _ => None
      };
    Statics.Map.enclosing_let_of_binding(~statics=info_map, ~binding_id);
  };
  /* Tier 2 (dynamic): fall back to the frame's recorded fn_def_id, for higher-order calls where the static binding site is only a parameter. */
  let* body_id =
    switch (static_body_id) {
    | Some(id) => Some(id)
    | None => frame.fn_def_id
    };
  let* ci_body = Statics.Map.lookup(body_id, info_map);

  /* Promote any multi probe on ap_id to manual so it persists across the jump. */
  let z =
    switch (probe_status(ap_id, info_map, z.refractors)) {
    | Manual(_)
    | Statics(_) => z
    | Multi
    | Ephemeral(_)
    | Suppressed(_)
    | Non => promote_to_manual(ap_id, z)
    };

  let z =
    switch (probe_status(body_id, info_map, z.refractors)) {
    | Multi
    | Manual(_)
    | Statics(_)
    | Ephemeral(_) => z
    | Suppressed(_)
    | Non =>
      add_multi(body_id, ~request=Some(Explicit), ~syntax, ~info_map, z)
    };

  /* Function-sugar params live in the surface binder, not under body_id; anchor the param patterns too. */
  let param_anchors = function_sugar_param_anchors(info_map, body_id);
  let z =
    List.fold_left(param_anchors, ~init=z, ~f=(z: Zipper.t, args_id) =>
      switch (probe_status(args_id, info_map, z.refractors)) {
      | Multi
      | Manual(_)
      | Statics(_)
      | Ephemeral(_) => z
      | Suppressed(_)
      | Non =>
        add_multi(args_id, ~request=Some(Explicit), ~syntax, ~info_map, z)
      }
    );

  let jump_target =
    switch (param_anchors, ci_body) {
    | ([args_id, ..._], _) => args_id
    | ([], InfoExp({ user_term: { term: Fun(pat, _, _, _), _ }, _ })) =>
      IdTagged.rep_id(pat)
    | ([], _) => body_id
    };

  let z =
    /* also ends the request that adding the probes above made */
    SampleFocusPerform.move_by_hand(z, _ =>
      SampleFocusPerform.focus_on_pinned([ap_id, ...caller])
    );

  /* Schedule focus back to the main editor after render */
  FocusEffect.schedule_editor();

  Move.jump_to_tile(z, jump_target);
};

/* An item of a module has no type, but what it defines does: its type probe is
   there, as its value probe is. */
let can_statics = (id: Id.t, info_map: Statics.Map.t): bool => {
  let id = ProbeTargets.entry_to_value(id, info_map);
  let typable = id => Info.is_typable_term(Statics.Map.lookup(id, info_map));
  switch (Statics.Map.lookup(id, info_map)) {
  | Some(InfoMod(_)) =>
    switch (statics_targets(id, info_map)) {
    | [] => false
    | targets => List.for_all(~f=typable, targets)
    }
  | _ => typable(id)
  };
};

/* Type annotations don't support auto mode or pins. */
let toggle_statics =
    (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let target_ids = statics_targets(id, info_map);
    let add_statics = z =>
      List.fold_left(
        ~f=(z, id) => Zipper.add_manual(id, Statics, z),
        ~init=z,
        target_ids,
      );
    switch (probe_status(id, info_map, z.refractors)) {
    | Statics(ids) => rm_manual(ids, z)
    | Manual(ids) => rm_manual(ids, z) |> add_statics
    | Multi => rm_multi(~info_map, id, z) |> add_statics
    | Ephemeral(_)
    | Suppressed(_)
    | Non => add_statics(z)
    };
  };

/** Ensure statics overlays are on for this binding; idempotent if already statics. */
let place_statics_at =
    (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let target_ids = statics_targets(id, info_map);
    let add_statics = z =>
      List.fold_left(
        ~f=(z, tid) => Zipper.add_manual(tid, Statics, z),
        ~init=z,
        target_ids,
      );
    switch (probe_status(id, info_map, z.refractors)) {
    | Statics(_) => z
    | Manual(ids) => rm_manual(ids, z) |> add_statics
    | Multi => rm_multi(~info_map, id, z) |> add_statics
    | Ephemeral(_)
    | Suppressed(_)
    | Non => add_statics(z)
    };
  };

let rm_manual_kind =
    (kind: ProjectorCore.Kind.t, ids: list(Id.t), z: Zipper.t): Zipper.t =>
  Zipper.update_manuals(
    manuals =>
      List.filter(
        ~f=
          ((mid, entry: Refractors.entry)) =>
            !(
              List.mem(ids, mid, ~equal=Id.equal)
              && ProjectorCore.Kind.equal(entry.kind, kind)
            ),
        manuals,
      ),
    z,
  );

/** Remove only runtime probe manual entries for targets of this path; leaves statics intact. */
let remove_probe_at =
    (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t => {
  let target_ids = target_subterm_ids(id, info_map);
  rm_manual_kind(Probe, target_ids, z);
};

/** Remove only statics manual entries for targets of this path; leaves probes intact. */
let remove_statics_at =
    (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  rm_manual_kind(Statics, statics_targets(id, info_map), z);

/* The term a toggle acts on: the selected one, and else the indicated one.
   No position indicates the + of n+m, so it has to be selected. */
let toggle_target =
    (~syntax: CachedSyntax.t, z: Zipper.t): option((Id.t, Zipper.t)) =>
  switch (z.selection.content) {
  | [] => Indicated.index(z) |> Option.map(~f=id => (id, z))
  | [_, ..._] as selected =>
    TermData.get_root_id_using_ranges(
      selected,
      syntax.term_data,
      syntax.measured,
    )
    |> Option.map(~f=id => (id, Move.unselect_at_focus(z)))
  };

let go =
    (
      ~statics as { info_map, _ }: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      a: Action.probe,
      z: Zipper.t,
    )
    : Zipper.t =>
  z
  |> changing_probes(~syntax, ~info_map, z =>
       switch (a) {
       | ToggleManual =>
         switch (toggle_target(~syntax, z)) {
         | Some((id, z)) => toggle_probe(~syntax, id, ~info_map, z)
         | None => z
         }
       | ToggleAuto =>
         switch (Indicated.index(z)) {
         | Some(id) => toggle_multi(~syntax, id, info_map, z)
         | None => z
         }
       | ToggleStatics =>
         switch (toggle_target(~syntax, z)) {
         | Some((id, z)) => toggle_statics(id, info_map, z)
         | None => z
         }
       | StepInto(caller, frame) =>
         step_into_call(~syntax, ~caller, ~frame, info_map, z)
         |> Option.value(~default=z)
       | Pin([]) => z
       | Pin([ap_id, ..._] as call) =>
         /* Promote any multi probe to manual so a new pin persists across cursor movement;
            unpinning should not promote an ephemeral probe. */
         let is_unpinning =
           Option.equal(
             List.equal(Id.equal),
             z.refractors.sample_focus.pinned,
             Some(call),
           );
         let z =
           if (is_unpinning) {
             z;
           } else {
             switch (probe_status(ap_id, info_map, z.refractors)) {
             | Manual(_)
             | Statics(_) => z
             | Multi
             | Ephemeral(_)
             | Suppressed(_)
             | Non => promote_to_manual(ap_id, z)
             };
           };
         SampleFocusPerform.toggle_pin_call(z, call);
       | ShowSteps(span) =>
         Zipper.update_refractors(z, r =>
           {
             ...r,
             stepping: Some(span),
           }
         )
       | HideSteps =>
         Zipper.update_refractors(z, r =>
           {
             ...r,
             stepping: None,
           }
         )
       | RemoveAll =>
         z
         |> Zipper.update_manuals(_ => [])
         |> Zipper.update_refractors(_, r =>
              {
                ...r,
                multis: {
                  ...r.multis,
                  ids: Id.Map.empty,
                  suppressed: Id.Map.empty,
                },
              }
            )
         |> SampleFocusPerform.reset
       }
     );

let refractor_kind = (id: Id.t, z: Zipper.t): option(ProjectorCore.Kind.t) =>
  Refractors.kind_at(id, z.refractors);

let can_probe = (id: Id.t, info_map: Statics.Map.t): bool =>
  !List.is_empty(target_subterm_ids(id, info_map));
