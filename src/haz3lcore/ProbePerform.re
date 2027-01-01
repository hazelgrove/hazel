open Util;
open OptUtil.Syntax;
open Language;
open ProbeTargets;

let set_pending_probe = (ids: list(Id.t), z: Zipper.t): Zipper.t => {
  Zipper.update_refractors(z, r =>
    {
      ...r,
      pending_probe_cursor: Some(ids),
    }
  );
};

/* Automatic focus paths (ephemeral capture, post-edit alignment, stale-cursor
 * fallback) are honored only in auto mode; pinning switches to manual and
 * suppresses them. New automatic paths MUST gate on `auto_focus(z)`. */
let auto_focus = (z: Zipper.t): bool =>
  Option.is_none(z.refractors.sample_focus.pinned_stack);

let has_probe = (id: Id.t, z: Zipper.t): bool =>
  Option.is_some(List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal))
  || Id.Map.mem(z.refractors.multis.ephemerals, id);

/* Carry over the ephemeral entry's model; a fresh default would visibly reset
 * the probe once the ephemeral is filtered out on the next rebuild. */
let promote_to_manual = (id: Id.t, z: Zipper.t): Zipper.t => {
  let model =
    Id.Map.find(z.refractors.multis.ephemerals, id)
    |> Option.map(~f=(e: Refractors.entry) => e.model);
  Zipper.add_manual(~model?, id, Probe, z);
};

let maybe_rm_pin = (ids: list(Id.t)): (Zipper.t => Zipper.t) =>
  z =>
    SampleFocusPerform.update_pinned_call(z, p =>
      switch (p) {
      | Some([{ id: hd_id, _ }, ..._] as call_stack) =>
        List.mem(ids, hd_id, ~equal=Id.equal) && !has_probe(hd_id, z)
          ? None : Some(call_stack)
      | x => x
      }
    );

let has_no_focus_probes = (z: Zipper.t): bool =>
  Id.Map.is_empty(z.refractors.multis.ids)
  && List.is_empty(Refractors.focus_probe_ids(z.refractors));

/* Without a probe that chooses the focus, a call left in it could neither
 * follow an edit nor be changed. */
let maybe_reset_cursor = (z: Zipper.t): Zipper.t =>
  has_no_focus_probes(z) ? SampleFocusPerform.reset(z) : z;

let rm_multi =
    (
      ~drill: bool=true,
      ~reset: bool=true,
      ~syntax: CachedSyntax.t,
      ~info_map: Statics.Map.t,
      id: Id.t,
      z: Zipper.t,
    )
    : Zipper.t => {
  /* drill=false removes the id directly (must match how it was added). */
  let target_ids = drill ? target_subterm_ids(id, info_map) : [id];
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
    )
    |> maybe_rm_pin(
         List.concat_map(~f=ids_from_term(~syntax, ~info_map), target_ids),
       );
  /* skip reset when reset=false (clear_autoprobe), to avoid a style flash */
  reset ? maybe_reset_cursor(z) : z;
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
  |> maybe_rm_pin(ids)
  |> maybe_reset_cursor;

/* A saved program can have a probe on a labeled entry: put it on the value. */
let move_probes_to_values = (~info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  List.fold_left(
    ~f=
      (z, (id, entry)) => {
        let value_id = ProbeTargets.entry_to_value(id, info_map);
        Id.equal(id, value_id)
          ? z
          : Zipper.update_manuals(
              manuals =>
                List.Assoc.add(
                  List.Assoc.remove(manuals, id, ~equal=Id.equal),
                  value_id,
                  entry,
                  ~equal=Id.equal,
                ),
              z,
            );
      },
    ~init=z,
    z.refractors.manuals,
  );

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
      List.filter(z.refractors.manuals, ~f=((_, e: Refractors.entry)) =>
        !ProjectorCore.Kind.equal(e.kind, Statics)
      ),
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
      List.filter(z.refractors.manuals, ~f=((_, e: Refractors.entry)) =>
        !ProjectorCore.Kind.equal(e.kind, Statics)
      ),
      ~init=[],
    );

  let z = rm_manual(conflicting_ids, z);
  let z =
    List.fold_left(
      ~f=(z, id) => Zipper.add_manual(id, Probe, z),
      ~init=z,
      target_ids,
    );

  let sorted_ids = sort_ids_lexically(~syntax, target_ids);
  set_pending_probe(sorted_ids, z);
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
  /* Gated on auto_focus: in manual focus mode, don't auto-capture new ephemerals. */
  let new_ids = List.filter(~f=id => !Id.Map.mem(old_ephemerals, id), ids);
  switch (new_ids) {
  | [] => z
  | _ when !auto_focus(z) => z
  | _ =>
    let sorted = sort_ids_lexically(~syntax, new_ids);
    set_pending_probe(sorted, z);
  };
};

let add_multi =
    (
      id: Id.t,
      ~drill: bool=true,
      ~set_pending_cursor: bool=true,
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
    let sorted_ids = sort_ids_lexically(~syntax, ephemeral_ids);
    set_pending_probe(sorted_ids, z);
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
    | Suppressed(ids) => rm_suppression(ids, z)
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
    | Suppressed(ids) => rm_suppression(ids, z)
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
    SampleFocusPerform.update(z, _ => {
      {
        ...z.refractors.sample_focus,
        call_stack: new_stack,
        index: List.length(call_stack),
        pinned_stack: Some(new_stack),
        pending_focus: None,
        anchor: None,
        pinned_span: None,
      }
    });

  /* Schedule focus back to the main editor after render */
  FocusEffect.schedule_editor();

  Move.jump_to_tile(z, jump_target);
};

let can_statics = (id: Id.t, info_map: Statics.Map.t): bool =>
  Info.is_typable_term(
    Statics.Map.lookup(ProbeTargets.entry_to_value(id, info_map), info_map),
  );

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

let statics_probes = (id: Id.t, z: Zipper.t): option(list(TypeProj.probe)) =>
  switch (List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)) {
  | Some(entry: Refractors.entry)
      when ProjectorCore.Kind.equal(entry.kind, Statics) =>
    Some(TypeProj.decode(entry.model))
  | _ => None
  };

let put_statics = (id: Id.t, ps: list(TypeProj.probe), z: Zipper.t) =>
  switch (ps) {
  | [] => rm_manual([id], z)
  | _ =>
    let entry: Refractors.entry = {
      kind: Statics,
      model: TypeProj.encode(ps),
    };
    Zipper.update_manuals(
      m =>
        List.Assoc.mem(m, id, ~equal=Id.equal)
          ? List.map(m, ~f=((i, e)) =>
              Id.equal(i, id) ? (i, entry) : (i, e)
            )
          : [(id, entry), ...m],
      z,
    );
  };

let clear_other_kind = (id: Id.t, z: Zipper.t): Zipper.t =>
  switch (List.Assoc.find(z.refractors.manuals, id, ~equal=Id.equal)) {
  | Some(entry: Refractors.entry)
      when !ProjectorCore.Kind.equal(entry.kind, Statics) =>
    rm_manual([id], z)
  | _ => z
  };

let probe_side: Action.statics_side => TypeProj.side =
  fun
  | Has => Self
  | Expects => Expected;

let statics_side_shown =
    (id: Id.t, side: Action.statics_side, refractors: Refractors.t): bool =>
  switch (List.Assoc.find(refractors.manuals, id, ~equal=Id.equal)) {
  | Some({ kind: Statics, model }) =>
    List.exists(TypeProj.decode(model), ~f=(p: TypeProj.probe) =>
      TypeProj.equal_side(p.side, probe_side(side))
    )
  | _ => false
  };

let toggle_statics_side =
    (
      id: Id.t,
      side: Action.statics_side,
      info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let info = Statics.Map.lookup(id, info_map);
    let s = TypeProj.effective(info, probe_side(side));
    let z = clear_other_kind(id, z);
    let ps = statics_probes(id, z) |> Option.value(~default=[]);
    let ps =
      List.exists(ps, ~f=(p: TypeProj.probe) =>
        TypeProj.equal_side(TypeProj.effective(info, p.side), s)
      )
        ? List.filter(ps, ~f=(p: TypeProj.probe) =>
            !TypeProj.equal_side(TypeProj.effective(info, p.side), s)
          )
        : ps @ [TypeProj.mk(s)];
    put_statics(id, ps, z);
  };

let next_in_cycle =
    (info: option(Info.t), side: TypeProj.side): option(TypeProj.side) => {
  let rec after = (sides: list(TypeProj.side)) =>
    switch (sides) {
    | [] => None
    | [s, ...rest] =>
      TypeProj.equal_side(s, side) ? List.hd(rest) : after(rest)
    };
  after(TypeProj.sides(info));
};

let cycle_statics = (id: Id.t, info_map: Statics.Map.t, z: Zipper.t): Zipper.t =>
  if (!can_statics(id, info_map)) {
    z;
  } else {
    let info = Statics.Map.lookup(id, info_map);
    let z = clear_other_kind(id, z);
    let ps: list(TypeProj.probe) =
      switch (statics_probes(id, z)) {
      | None
      | Some([]) =>
        TypeProj.sides(info)
        |> List.hd
        |> Option.map(~f=TypeProj.mk)
        |> Option.to_list
      | Some([p]) =>
        next_in_cycle(info, TypeProj.effective(info, p.side))
        |> Option.map(~f=(side): TypeProj.probe =>
             {
               ...p,
               side,
               folds: [],
             }
           )
        |> Option.to_list
      | Some([_, _, ..._]) => []
      };
    put_statics(id, ps, z);
  };

let remove_dynamic_type = (id: Id.t, z: Zipper.t): Zipper.t =>
  switch (statics_probes(id, z)) {
  | None => z
  | Some(ps) =>
    put_statics(
      id,
      List.filter(ps, ~f=(p: TypeProj.probe) =>
        !TypeProj.equal_side(p.side, Dynamic)
      ),
      z,
    )
  };

let set_statics =
    (
      edits: list((Id.t, Slicer.side, option((bool, list(TypFold.t))))),
      info_map: Statics.Map.t,
      z: Zipper.t,
    )
    : Zipper.t =>
  List.fold(
    edits,
    ~init=z,
    ~f=(z, (id, side, want)) => {
      let info = Statics.Map.lookup(id, info_map);
      let matches = (p: TypeProj.probe) =>
        Option.equal(
          Slicer.equal_side,
          TypeProj.to_side(TypeProj.effective(info, p.side)),
          Some(side),
        );
      let ps = statics_probes(id, z) |> Option.value(~default=[]);
      let others = List.filter(ps, ~f=p => !matches(p));
      switch (want) {
      | None => put_statics(id, others, z)
      | Some((pinned, folds)) when can_statics(id, info_map) =>
        let p: TypeProj.probe = {
          side: TypeProj.of_side(side),
          pinned,
          folds,
        };
        put_statics(
          id,
          List.exists(ps, ~f=matches)
            ? List.map(ps, ~f=q => matches(q) ? p : q) : ps @ [p],
          clear_other_kind(id, z),
        );
      | Some(_) => z
      };
    },
  );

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
    | Some((id, z)) => toggle_statics(~syntax, id, info_map, z)
    | None => z
    }
  | ToggleStaticsSide(side) =>
    switch (Indicated.index(z)) {
    | Some(id) => toggle_statics_side(id, side, info_map, z)
    | None => z
    }
  | CycleStatics =>
    switch (Indicated.index(z)) {
    | Some(id) => cycle_statics(id, info_map, z)
    | None => z
    }
  | RemoveDynamicType(id) => remove_dynamic_type(id, z)
  | SetStatics(edits) => set_statics(edits, info_map, z)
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
    /* Pin actions carry no sample (the pinned CALL may not itself be
     * probed); the span ref comes from stack decomposition, opened=None. */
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

let refractor_kind = (id: Id.t, z: Zipper.t): option(ProjectorCore.Kind.t) =>
  Refractors.kind_at(id, z.refractors);

let can_probe = (id: Id.t, info_map: Statics.Map.t): bool =>
  !List.is_empty(target_subterm_ids(id, info_map));
