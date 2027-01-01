/* Which term ids a probe gesture at a piece targets, the probe status of
 * those targets, and the memoized per-row multi-probe expansion. Pure
 * queries over statics/syntax; ProbePerform applies them. */
open Language;

/* A labeled entry of a tuple is no term, so it is never evaluated: at its `=`
 * or its label, a probe is on its value. A sugared function header (`f(x)`,
 * `f@<a>`) is desugared before evaluation, so a probe on it is on its name.
 * Any other id is itself. */
let rec entry_to_value = (id: Id.t, info_map: Statics.Map.t): Id.t => {
  let next =
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(InfoLabel(_)) =>
      Statics.Map.parent_term_of(info_map, id)
      |> Option.bind(~f=Any.value_at_label(id))
      |> Option.map(~f=Any.rep_id)
    | Some(InfoPat({ user_term, _ }))
        when Option.is_some(SugaredLet.detect(user_term)) =>
      Some(Pat.rep_id(SugaredLet.binder(user_term)))
    | info =>
      info
      |> Option.bind(~f=Info.any_of)
      |> Option.bind(~f=Any.value_at_eq(id))
      |> Option.map(~f=Any.rep_id)
    };
  switch (next) {
  | Some(next_id) when !Id.equal(next_id, id) =>
    entry_to_value(next_id, info_map)
  | Some(_)
  | None => id
  };
};

/* The term at the caret, as probes see it */
let indicated = (~info_map: Statics.Map.t, z: Zipper.t): option(Id.t) =>
  Indicated.index(z) |> Option.map(~f=id => entry_to_value(id, info_map));

let rec targets =
        (~accept, ~drill_let=true, id: Id.t, info_map: Statics.Map.t) => {
  let id = entry_to_value(id, info_map);
  /* Stop at the bound value, even if it starts with another binding.
     A function written with arguments on its binder also probes them. */
  let definition = (~pat=?, def) => {
    let ids = targets(~accept, ~drill_let=false, Exp.rep_id(def), info_map);
    switch (Option.bind(pat, ~f=SugaredLet.detect)) {
    | Some((_, args, _)) =>
      ids @ List.map(SugaredLet.value_params(args), ~f=Pat.rep_id)
    | None => ids
    };
  };
  let binding = (~pat=?, binding, def) =>
    switch (Statics.Map.parent_term_of(info_map, Exp.rep_id(binding))) {
    /* A test probes its result. */
    | Some(Exp({ term: Test(_) | HintedTest(_, _), _ })) => [
        Exp.rep_id(binding),
      ]
    | _ => definition(~pat?, def)
    };
  switch (Statics.Map.lookup(id, info_map)) {
  | Some(InfoExp({ user_term: { term: Fun(pat, body, _, _), _ }, _ })) => [
      IdTagged.rep_id(body),
      IdTagged.rep_id(pat),
    ]
  | Some(InfoExp({ user_term: { term: Let(pat, def, _), _ } as e, _ }))
      when drill_let =>
    binding(~pat, e, def)
  | Some(
      InfoExp({ user_term: { term: ModuleExp(mp, def, _), _ } as e, _ }),
    )
      when drill_let =>
    binding(~pat=MPat.to_pat(mp), e, def)
  | Some(InfoMod({ user_term: item, _ })) =>
    switch (Mod.def(item)) {
    | Some(Exp(def)) =>
      switch (item.term) {
      | ModLet(pat, _) => definition(~pat, def)
      | ModuleMod(mp, _) => definition(~pat=MPat.to_pat(mp), def)
      | ModRenamed(_)
      | ModVal(_) => definition(def)
      | ModExp(_) => targets(~accept, Exp.rep_id(def), info_map)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | ModType(_) => []
      }
    | Some(
        Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) | Sig(_) | Hyp(_) |
        MPat(_) |
        Label(_) |
        Any(_),
      )
    | None => []
    }

  | Some(InfoExp({ user_term: { term: Var(_), _ } as v, _ })) =>
    switch (Statics.Map.parent_term_of(info_map, IdTagged.rep_id(v))) {
    | Some(Exp({ term: Ap(_, f_expr, _), _ } as ap))
        when Poly.equal(f_expr, v) => [
        IdTagged.rep_id(ap),
      ]
    | Some(Exp({ term: DeferredAp(f_expr, _), _ } as dap))
        when Poly.equal(f_expr, v) =>
      switch (Statics.Map.parent_term_of(info_map, IdTagged.rep_id(dap))) {
      | Some(Exp({ term: Ap(_, f_expr, _), _ } as ap))
          when Poly.equal(f_expr, dap) => [
          IdTagged.rep_id(ap),
        ]
      | _ => [id]
      }
    | _ => [id]
    }
  | Some(InfoExp({ user_term: { term: DeferredAp(_), _ } as v, _ })) =>
    switch (Statics.Map.parent_term_of(info_map, IdTagged.rep_id(v))) {
    | Some(Exp({ term: Ap(_, f_expr, _), _ } as ap))
        when Poly.equal(f_expr, v) => [
        IdTagged.rep_id(ap),
      ]
    | _ => [id]
    }
  | info when !accept(info) => []
  /* rep_id: multi-tile forms (tuples, lists, case) must match between probe_map and the evaluator. */
  | Some(InfoExp({ user_term, _ })) => [IdTagged.rep_id(user_term)]
  | Some(InfoPat({ user_term, _ })) => [Pat.rep_id(user_term)]
  | _ => [id]
  };
};

/* A declaration can show its type without ever being evaluated. */
let target_subterm_ids = (~drill_let=?, id, info_map) =>
  targets(
    ~accept=MultiProbe.can_sample(info_map),
    ~drill_let?,
    id,
    info_map,
  );
let statics_targets = (id, info_map) =>
  targets(~accept=Info.is_typable_term, id, info_map);

type probe_status =
  | Manual(list(Id.t))
  | Statics(list(Id.t))
  | Multi
  | Ephemeral(list(Id.t))
  | Suppressed(list(Id.t))
  | Non;

let probe_status =
    (id: Id.t, info_map: Statics.Map.t, refractors: Zipper.Refractor.t)
    : probe_status => {
  /* Look for either kind, including a type on a signature member. */
  let target_ids = statics_targets(id, info_map);
  /* ANY (not ALL) target id: else a cleaned-up sibling target (remove_colliding_probes dropping a single-line fun's pat probe) makes the toggle re-add forever instead of removing. */
  let manual_entries =
    List.filter_map(
      ~f=id => List.Assoc.find(refractors.manuals, id, ~equal=Id.equal),
      target_ids,
    );
  if (!List.is_empty(manual_entries)) {
    let all_statics =
      List.for_all(
        ~f=
          (entry: Refractors.entry) =>
            ProjectorCore.Kind.equal(entry.kind, Statics),
        manual_entries,
      );
    all_statics ? Statics(target_ids) : Manual(target_ids);
  } else if (List.exists(
               ~f=
                 id =>
                   Id.Map.mem(refractors.multis.ids, id)
                   /* Auto Probe's own anchor is not the user's to remove
                      (it would come back at once, the focus gone): it counts
                      as the line it is */
                   && !
                        List.mem(
                          refractors.autoprobe_target,
                          id,
                          ~equal=Id.equal,
                        ),
               target_ids,
             )) {
    Multi;
  } else {
    let ephemeral_ids =
      List.filter(
        ~f=id => Id.Map.mem(refractors.multis.ephemerals, id),
        target_ids,
      );
    if (!List.is_empty(ephemeral_ids)) {
      Ephemeral(ephemeral_ids);
    } else {
      let suppressed_ids =
        List.filter(
          ~f=id => Id.Map.mem(refractors.multis.suppressed, id),
          target_ids,
        );
      if (!List.is_empty(suppressed_ids)) {
        Suppressed(suppressed_ids);
      } else {
        Non;
      };
    };
  };
};

/* Memoize the O(program) per-row multi-probe expansion. It's a pure function
 * of the immutable syntax/statics snapshots + anchor id, so we key on physical
 * identity of those refs (O(1)) and drop the table when any ref changes — a
 * stable-syntax run (pure caret moves) serves every anchor from cache. Single
 * global entry, so multiple editors invalidate each other (correct). */
let expansion_inputs:
  ref(option((TermData.t, TermMap.t, Measured.t, Statics.Map.t))) =
  ref(None);
let expansion_results: ref(list((Id.t, list(Id.t)))) = ref([]);

let ids_from_term =
    (~syntax: CachedSyntax.t, ~info_map, id: Id.t): list(Id.t) => {
  let inputs_stable =
    Option.exists(
      expansion_inputs^, ~f=((term_data, terms, measured, prev_info_map)) =>
      phys_equal(term_data, syntax.term_data)
      && phys_equal(terms, syntax.terms)
      && phys_equal(measured, syntax.measured)
      && phys_equal(prev_info_map, info_map)
    );
  if (!inputs_stable) {
    expansion_inputs :=
      Some((syntax.term_data, syntax.terms, syntax.measured, info_map));
    expansion_results := [];
  };
  switch (List.Assoc.find(expansion_results^, id, ~equal=Id.equal)) {
  | Some(result) => result
  | None =>
    let result =
      MultiProbe.ids_to_multiprobe(
        id,
        syntax.term_data,
        syntax.terms,
        syntax.measured,
        info_map,
      )
      |> Option.to_list
      |> List.concat
      |> List.filter_map(~f=Fun.id);
    expansion_results := [(id, result), ...expansion_results^];
    result;
  };
};

let sort_ids_lexically =
    (~syntax: CachedSyntax.t, ids: list(Id.t)): list(Id.t) => {
  let with_positions =
    List.filter_map(
      ~f=
        id =>
          TermData.extreme_measures(id, syntax.term_data, syntax.measured)
          |> Option.map(~f=((start_pt: Measured.Point.t, _)) =>
               (id, start_pt.row, start_pt.col)
             ),
      ids,
    );
  let sorted =
    List.sort(
      ~compare=
        ((_, r1, c1), (_, r2, c2)) =>
          switch (Int.compare(r1, r2)) {
          | 0 => Int.compare(c1, c2)
          | n => n
          },
      with_positions,
    );
  List.map(~f=((id, _, _)) => id, sorted);
};
