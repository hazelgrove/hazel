open Util;
open OptUtil.Syntax;
open Language;
open ProbeTargets;

/* Nothing moves the focus by itself under a pin: see set_pending_probe, which
 * all automatic requests go through. */
let auto_focus = (z: Zipper.t): bool =>
  Option.is_none(z.refractors.sample_focus.pinned_stack);

let probes = (z: Zipper.t): list(Id.t) =>
  List.filter_map(z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
    ProjectorCore.Kind.equal(entry.kind, Probe) ? Some(id) : None
  )
  @ Id.Map.keys(z.refractors.multis.ephemerals);

let has_probe = (id: Id.t, z: Zipper.t): bool =>
  List.mem(probes(z), id, ~equal=Id.equal);

/* See THE LIFE OF A REQUEST in ProbeFocus.re. An automatic request (Fill_gap)
 * never replaces a pending explicit one, which would make that request
 * conditional; it joins a pending automatic one. */
let set_pending_probe =
    (
      ~kind: Refractors.request_kind=Explicit,
      ~replace: bool=false,
      ids: list(Id.t),
      z: Zipper.t,
    )
    : Zipper.t => {
  let set = ids =>
    Zipper.update_refractors(z, r =>
      {
        ...r,
        pending_probe_cursor:
          Some({
            ids,
            kind,
          }),
      }
    );
  switch (kind, z.refractors.pending_probe_cursor) {
  | (Explicit, _) => set(ids)
  | (Fill_gap, _) when !auto_focus(z) => z
  | (Fill_gap, Some({ kind: Explicit, _ })) => z
  | (Fill_gap, Some({ kind: Fill_gap, ids: waiting })) when !replace =>
    /* Also those with no probe now: Auto Probe may be at another definition
       for a while, and one that has none when the run finishes is passed
       over. */
    let is_new = id => !List.mem(waiting, id, ~equal=Id.equal);
    set(waiting @ List.filter(~f=is_new, ids));
  | (Fill_gap, Some({ kind: Fill_gap | If_lost, _ }) | None)
  | (If_lost, _) => set(ids)
  };
};

/* The caret's line: the probe drawn on the caret's row, wherever the caret is
 * on it, whether the user or Auto Probe put it there. A probe is drawn on its
 * term's last row, and a row has one. On another row of such a term, the probe
 * of the term that the caret is at. */
let caret_line = (~syntax: CachedSyntax.t, z: Zipper.t): option(Id.t) => {
  let row = Zipper.Caret.point(syntax.measured, z).row;
  let is_on_row = id =>
    TermData.extreme_measures(id, syntax.term_data, syntax.measured)
    |> Option.exists(~f=((_, end_pt: Point.t)) => end_pt.row == row);
  Option.first_some(
    List.find(probes(z), ~f=is_on_row),
    Indicated.index(z) |> Option.filter(~f=id => has_probe(id, z)),
  );
};

/* The order in which an automatic request tries lines: the caret's, then the
 * others from the top. */
let request_order =
    (~syntax: CachedSyntax.t, z: Zipper.t, ids: list(Id.t)): list(Id.t) => {
  let sorted = sort_ids_lexically(~syntax, ids);
  switch (caret_line(~syntax, z)) {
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

/* Drop the pin if the pinned call is one of these, which have lost their
 * probe. */
let rm_pin = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  SampleFocusPerform.update_pinned_call(
    z,
    Option.filter(~f=(pinned: CallStack.t) =>
      switch (pinned) {
      | [{ id, _ }, ..._] => !List.mem(ids, id, ~equal=Id.equal)
      | [] => true
      }
    ),
  );

let has_no_probes = (z: Zipper.t): bool =>
  List.is_empty(z.refractors.manuals)
  && Id.Map.is_empty(z.refractors.multis.ids);

/* Only at the end of a pass (ProbeFocus.editor_effects): an action that
 * replaces a probe has none for a moment. */
let maybe_reset_cursor = (z: Zipper.t): Zipper.t =>
  has_no_probes(z) ? SampleFocusPerform.reset(z) : z;

let rm_multi =
    (
      ~drill: bool=true,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      id: Id.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* drill=false removes the id directly (must match how it was added). */
  let target_ids = drill ? target_subterm_ids(id, info_map) : [id];
  let lines = List.concat_map(~f=ids_from_term(~syntax, ~info_map));
  /* the lines that had a probe; without this probe, some may keep one because
     another multi probe has them too */
  let had_probe = Id.Map.mem(z.refractors.multis.ephemerals);
  let z =
    Zipper.update_refractors(z, refractors =>
      {
        ...refractors,
        multis: {
          ids:
            Id.Map.filteri(
              z.refractors.multis.ids, ~f=(~key as id, ~data as _) =>
              !List.mem(target_ids, id, ~equal=Id.equal)
            ),
          suppressed:
            Id.Map.filteri(
              z.refractors.multis.suppressed, ~f=(~key as id, ~data as _) =>
              !List.mem(target_ids, id, ~equal=Id.equal)
            ),
          ephemerals:
            Id.Map.filteri(
              z.refractors.multis.ephemerals, ~f=(~key as id', ~data as _) =>
              !List.mem(target_ids, id', ~equal=Id.equal)
            ),
        },
      }
    );

  let still = lines(Id.Map.keys(z.refractors.multis.ids));
  let lost = id =>
    had_probe(id)
    && !List.mem(still, id, ~equal=Id.equal)
    && !List.Assoc.mem(z.refractors.manuals, id, ~equal=Id.equal);
  rm_pin(List.filter(~f=lost, lines(target_ids)), z);
};

let rm_manual = (ids: list(Id.t), z: Zipper.t): Zipper.t =>
  Zipper.update_manuals(
    map =>
      List.filter(
        ~f=((id, _)) => !List.mem(ids, id, ~equal=Id.equal),
        map,
      ),
    z,
  )
  |> (z => rm_pin(List.filter(~f=id => !has_probe(id, z), ids), z));

/* After edits, probes can reflow onto the same line; keep the rightmost, drop the rest. */
let remove_colliding_probes = (~syntax: CachedSyntax.t, z: Zipper.t): Zipper.t => {
  let row_to_probes =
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
          | Some((_, end_pt)) =>
            let existing =
              IntMap.find_opt(end_pt.row, acc) |> Option.value(~default=[]);
            IntMap.add(
              end_pt.row,
              [(probe_id, end_pt.col), ...existing],
              acc,
            );
          | None => acc
          },
      z.refractors.manuals,
      ~init=IntMap.empty,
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
      [],
    );

  /* 3. Remove colliding probes */
  rm_manual(ids_to_remove, z);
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

  set_pending_probe(sort_ids_lexically(~syntax, target_ids), z);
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
  | Multi =>
    rm_multi(~syntax, ~info_map, id, z) |> add_manual(~syntax, id, info_map)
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
  rm_suppression(ids, z) |> set_pending_probe(ids);

let add_ids_from_multi_term =
    (~syntax: CachedSyntax.t, ~info_map: Statics.Map.t, z: Zipper.t): Zipper.t => {
  let auto_ids =
    Id.Map.to_alist(z.refractors.multis.ids) |> List.map(~f=fst);
  let all_ids =
    List.concat_map(~f=ids_from_term(~syntax, ~info_map), auto_ids);
  let z =
    Zipper.update_suppressed(
      suppressed =>
        Id.Map.filteri(suppressed, ~f=(~key as id, ~data as _) =>
          List.mem(all_ids, id, ~equal=Id.equal)
        ),
      z,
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
  let old_ephemerals = z.refractors.multis.ephemerals;
  /* Preserve surviving ephemeral entries; a fresh mk_entry per id would wipe per-probe state (e.g. drawer_mode). */
  let new_ephemeral_map =
    List.fold_left(
      ~f=
        (map, id) =>
          switch (Id.Map.find(old_ephemerals, id)) {
          | Some(existing) => Id.Map.set(map, ~key=id, ~data=existing)
          | None =>
            Id.Map.set(map, ~key=id, ~data=Refractors.mk_entry(Probe))
          },
      ~init=Id.Map.empty,
      ids,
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

/* The Auto Probe lines that were not there before join an automatic request
 * that waits. Without one they ask for nothing: statics find an edit's lines
 * some time after it, and by then the user may have ended its request. */
let new_lines_join_request =
    (
      ~syntax: CachedSyntax.t,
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
      set_pending_probe(
        ~kind=Fill_gap,
        request_order(~syntax, z, new_ids),
        z,
      )
    };
  | Some({ kind: Explicit | If_lost, _ })
  | None => z
  };

/* ~kind=Fill_gap makes the pending cursor request automatic (the
 * autoprobe re-anchoring); explicit probe toggles leave it Explicit. */
let add_multi =
    (
      id: Id.t,
      ~drill: bool=true,
      ~set_pending_cursor: bool=true,
      ~kind: Refractors.request_kind=Explicit,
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

  if (set_pending_cursor) {
    /* same target_ids as multis.ids, so ephemeral ids match for sample lookup */
    let ephemeral_ids =
      List.concat_map(~f=ids_from_term(~syntax, ~info_map), target_ids);
    let ids =
      switch (kind) {
      | Fill_gap => request_order(~syntax, z, ephemeral_ids)
      | Explicit
      | If_lost => sort_ids_lexically(~syntax, ephemeral_ids)
      };
    set_pending_probe(~kind, ids, z);
  } else {
    z;
  };
};

let toggle_multi =
    (~syntax: CachedSyntax.t, id: Id.t, info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  switch (probe_status(id, info_map, z.refractors)) {
  | Multi => rm_multi(~syntax, ~info_map, id, z)
  | Manual(ids)
  | Statics(ids) => rm_manual(ids, z) |> add_multi(id, ~syntax, ~info_map)
  | Ephemeral(_)
  | Suppressed(_)
  | Non =>
    /* Use same gating as manual probes: if target_subterm_ids returns [],
       the term is not probeable. */
    switch (target_subterm_ids(id, info_map)) {
    | [] => z /* Can't probe this (type, type pattern, label, etc.) */
    | _ => add_multi(id, ~syntax, ~info_map, z)
    }
  };

/* Definition forms (Let/Test): the unified probe action uses a multi probe (per-line expansion) rather than manual. */
let is_definition_form = (id: Id.t, info_map: Statics.Map.t): bool =>
  switch (Statics.Map.lookup(id, info_map)) {
  | Some(InfoExp({ user_term: { term: Let(_, _, _), _ }, _ })) => true
  | Some(
      InfoExp({ user_term: { term: Test(_) | HintedTest(_, _), _ }, _ }),
    ) =>
    true
  | _ => false
  };

/* Unified probe toggle: on definition forms (Let, Test), adds/removes multi
   probes; on other terms, adds/removes manual probes. This merges the
   previously separate ToggleManual/ToggleMulti actions into a single
   context-sensitive action behind one keyboard shortcut (Cmd+E). */
let toggle_probe =
    (~syntax: CachedSyntax.t, id: Id.t, ~info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  if (is_definition_form(id, info_map)) {
    /* Definition form: use multi probe */
    switch (probe_status(id, info_map, z.refractors)) {
    | Multi => rm_multi(~syntax, ~info_map, id, z)
    | Manual(ids) => rm_manual(ids, z)
    | Statics(ids) => rm_manual(ids, z) |> add_multi(id, ~syntax, ~info_map)
    | Ephemeral(ids) => add_suppression(ids, z)
    | Suppressed(ids) => show_suppressed(ids, z)
    | Non =>
      switch (target_subterm_ids(id, info_map)) {
      | [] => z
      | _ => add_multi(id, ~syntax, ~info_map, z)
      }
    };
  } else {
    /* Non-definition: use manual probe */
    switch (probe_status(id, info_map, z.refractors)) {
    | Manual(ids) => rm_manual(ids, z) |> add_suppression(ids)
    | Multi => rm_multi(~syntax, ~info_map, id, z)
    | Statics(ids) => rm_manual(ids, z) |> add_manual(~syntax, id, info_map)
    | Ephemeral(ids) => add_suppression(ids, z)
    | Suppressed(ids) => show_suppressed(ids, z)
    | Non => add_manual(~syntax, id, info_map, z)
    };
  };

/* STEP-INTO: Sample-Level Navigation Through Execution Traces
 *
 * Step-into operates at the SAMPLE level, not the syntax level. When f(x) is
 * called 5 times during evaluation, stepping into from a specific sample takes
 * you to the function body while maintaining your position in that particular
 * execution trace - you see the body's evaluation for THAT invocation, not all
 * invocations blended together.
 *
 * This is why step-into lives in the sample context menu (environment dropdown)
 * rather than the syntax context menu - being in that dropdown means you've
 * already selected a specific sample, so step-into uses that sample's exact
 * call_stack to maintain execution context.
 *
 * WHY THIS IS COMPLEX:
 *
 * 1. CALL STACK SEMANTICS: When stepping into ap_id from a sample with
 *    call_stack=[a,b,c], the new stack is [ap_id,a,b,c]. This matches what
 *    samples inside the function body will have (the evaluator adds ap_id
 *    when RecordStackFrame is processed).
 *
 * 2. TIMING: Even when samples are available (probe_all on), the projector
 *    DOM element won't exist until after a view cycle. Both probe_all on/off
 *    cases need deferred focus - the difference is just whether we're also
 *    waiting for the worker to return samples.
 *
 * 3. TWO-PASS CALCULATION: In CellEditor.calculate, Editor.calculate runs
 *    BEFORE EvalResult.calculate. The second pass (when pending_focus is set)
 *    ensures resolve_pending_focus sees fresh dynamics after worker results.
 *
 * 4. SAMPLE ID VS JUMP TARGET: For function literals, we distinguish between:
 *    - jump_target (pattern ID): where cursor goes for UX
 *    - sample_probe_id (inner body ID): where samples are stored in dynamics
 *    target_subterm_ids(Fun) returns [inner_body, pattern], and samples are
 *    stored under inner_body. pending_focus uses sample_probe_id for lookup.
 *
 * STEP-INTO FLOW:
 * 1. User clicks "Step Into" on a sample in ProbeProj context menu
 * 2. ProbeProj dispatches Probe(StepInto(sample, ap_id))
 * 3. step_into_sample (below) sets pending_focus with probe_id and target_stack
 * 4. If probe_all enabled, an ephemeral probe is added at target, triggering eval
 * 5. CellEditor.calculate runs:
 *    a. First pass: Editor.calculate → resolve_pending_focus (may have stale dynamics)
 *    b. EvalResult.calculate processes worker results, updating dynamics
 *    c. Second pass (if pending_focus still set): resolve_pending_focus with fresh dynamics
 * 6. When resolve_pending_focus finds a matching sample:
 *    a. SampleFocusPerform.resolve_pending_focus updates sample_focus, clears pending_focus
 *    b. FocusEffect.schedule(probe_id) schedules DOM focus
 * 7. Main.re's after_display hook calls FocusEffect.execute()
 * 8. execute() calls elem##focus, triggering CSS :focus styles on the probe
 *
 * KEY FILES:
 * - ProbeProj.re: UI, step_into_sample action dispatch
 * - ProbePerform.re: step_into_sample, resolve_pending_focus
 * - SampleFocusPerform.re: cursor update operations (sample matching)
 * - CellEditor.re: Two-pass calculation for timing
 * - Sample.re: pending_focus type in Cursor.t
 * - Main.re: after_display calls FocusEffect.execute()
 */

/* For function-sugar (`let f(args) = body`, or curried `let f(x)(y) = body`),
   params live in the surface binder outside the body's rows, so return their
   pattern ids (one per argument group) to anchor separately.
   Climb to the enclosing Let (not parent_term_of: desugaring inserts Fun parents). */
let function_sugar_param_anchors =
    (info_map: Statics.Map.t, def_id: Id.t): list(Id.t) => {
  let anchors = {
    let* ci = Statics.Map.lookup(def_id, info_map);
    let rec climb = (ancs: list(Id.t)): option(list(Id.t)) =>
      switch (ancs) {
      | [] => None
      | [anc_id, ...rest] =>
        switch (Statics.Map.lookup(anc_id, info_map)) {
        | Some(InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ })) =>
          /* Anchor params only when def_id is THIS let's def (the fn body); if it's the `in` body (a call site) the params are someone else's. Stop at the first let either way. */
          if (Id.equal(def_id, IdTagged.rep_id(def))) {
            FunctionSugar.detect(pat)
            |> Option.map(~f=((_, args, _)) =>
                 List.map(args, ~f=Pat.rep_id)
               );
          } else {
            None;
          }
        | _ => climb(rest)
        }
      };
    climb(Info.ancestors_of(ci));
  };
  Option.value(anchors, ~default=[]);
};

/* Step-into is sample-level: a sample with call_stack [a,b,c] gives the body
 * stack [ap_id,a,b,c]. Sets pending_focus; CellEditor's second calculate pass
 * (once worker dynamics land) resolves it and FocusEffect schedules DOM focus. */
let step_into_call_stack =
    (
      ~syntax: CachedSyntax.t,
      ~call_stack: CallStack.t,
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
    | Non => add_multi(body_id, ~syntax, ~info_map, z)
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
      | Non => add_multi(args_id, ~syntax, ~info_map, z)
      }
    );

  /* Use the real captured frame (name + dynamic fn_def_id), not a synthesized id-only one, so the pin/focus is precise. */
  let new_stack: CallStack.t = [frame, ...call_stack];

  /* jump_target = params (cursor for UX); samples live under body_id. */
  let (jump_target, _sample_probe_id) =
    switch (param_anchors, ci_body) {
    | ([args_id, ..._], _) => (args_id, body_id)
    | (
        [],
        InfoExp({ user_term: { term: Fun(pat, inner_body, _, _), _ }, _ }),
      ) =>
      let pat_id = IdTagged.rep_id(pat);
      let inner_body_id = IdTagged.rep_id(inner_body);
      (pat_id, inner_body_id);
    | ([], _) => (body_id, body_id)
    };

  let z =
    /* also ends the request that adding the probes above made */
    SampleFocusPerform.move_by_hand(z, focus =>
      {
        ...SampleFocusPerform.focus_on_pinned(new_stack, focus),
        pending_focus: None,
      }
    );

  /* Schedule focus back to the main editor after render */
  FocusEffect.schedule_editor();

  Move.jump_to_id_indicated(z, jump_target);
};

let can_statics = (id: Id.t, info_map: Statics.Map.t): bool =>
  Info.is_typable_term(Statics.Map.lookup(id, info_map));

/* Type annotations don't support auto mode or pins. */
let toggle_statics =
    (~syntax: CachedSyntax.t, id: Id.t, info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let target_ids = target_subterm_ids(id, info_map);
    let add_statics = z =>
      List.fold_left(
        ~f=(z, id) => Zipper.add_manual(id, Statics, z),
        ~init=z,
        target_ids,
      );
    switch (probe_status(id, info_map, z.refractors)) {
    | Statics(ids) => rm_manual(ids, z)
    | Manual(ids) => rm_manual(ids, z) |> add_statics
    | Multi => rm_multi(~syntax, ~info_map, id, z) |> add_statics
    | Ephemeral(_)
    | Suppressed(_)
    | Non => add_statics(z)
    };
  };

/** Ensure statics overlays are on for this binding; idempotent if already statics. */
let place_statics_at =
    (~syntax: CachedSyntax.t, id: Id.t, info_map: Statics.Map.t, z: Zipper.t)
    : Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let target_ids = target_subterm_ids(id, info_map);
    let add_statics = z =>
      List.fold_left(
        ~f=(z, tid) => Zipper.add_manual(tid, Statics, z),
        ~init=z,
        target_ids,
      );
    switch (probe_status(id, info_map, z.refractors)) {
    | Statics(_) => z
    | Manual(ids) => rm_manual(ids, z) |> add_statics
    | Multi => rm_multi(~syntax, ~info_map, id, z) |> add_statics
    | Ephemeral(_)
    | Suppressed(_)
    | Non => add_statics(z)
    };
  };

/** Remove only statics manual entries for targets of this path; leaves probes intact. */
let remove_statics_at =
    (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t => {
  let target_ids = target_subterm_ids(id, info_map);
  Zipper.update_manuals(
    manuals =>
      List.filter(
        ~f=
          ((mid, entry: Refractors.entry)) =>
            !(
              List.mem(target_ids, mid, ~equal=Id.equal)
              && ProjectorCore.Kind.equal(entry.kind, Statics)
            ),
        manuals,
      ),
    z,
  );
};

let go =
    (
      ~statics as { info_map, _ }: CachedStatics.t,
      ~syntax: CachedSyntax.t,
      a: Action.probe,
      z: Zipper.t,
    )
    : Zipper.t =>
  switch (a) {
  | ToggleManual =>
    switch (z.selection.content) {
    | [] =>
      switch (Indicated.index(z)) {
      | None => z
      | Some(id) => toggle_probe(~syntax, id, ~info_map, z)
      }
    | _ =>
      switch (
        TermData.get_root_id_using_ranges(
          z.selection.content,
          syntax.term_data,
          syntax.measured,
        )
      ) {
      | Some(id) =>
        let z = Zipper.unselect(z);
        toggle_probe(~syntax, id, ~info_map, z);
      | None => z
      }
    }
  | ToggleAuto =>
    switch (Indicated.index(z)) {
    | Some(id) => toggle_multi(~syntax, id, info_map, z)
    | None => z
    }
  | ToggleStatics =>
    switch (Indicated.index(z)) {
    | Some(id) => toggle_statics(~syntax, id, info_map, z)
    | None => z
    }
  | StepInto(call_stack, frame) =>
    step_into_call_stack(~syntax, ~call_stack, ~frame, info_map, z)
    |> Option.value(~default=z)
  | Pin(call_stack, ap_id) =>
    /* Promote any multi probe to manual so the pin persists across cursor movement. */
    let z =
      switch (probe_status(ap_id, info_map, z.refractors)) {
      | Manual(_)
      | Statics(_) => z
      | Multi
      | Ephemeral(_)
      | Suppressed(_)
      | Non => promote_to_manual(ap_id, z)
      };
    SampleFocusPerform.toggle_pin_call(z, call_stack);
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
  };

let refractor_kind = (id: Id.t, z: Zipper.t): option(ProjectorCore.Kind.t) => {
  Option.first_some(
    List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal),
    Id.Map.find(z.refractors.multis.ephemerals, id),
  )
  |> Option.map(~f=(entry: Refractors.entry) => entry.kind);
};

let can_probe = (id: Id.t, info_map: Statics.Map.t): bool =>
  !List.is_empty(target_subterm_ids(id, info_map));
