/* Which term ids a probe gesture at a piece targets, the probe status of
 * those targets, and the memoized per-row multi-probe expansion. Pure
 * queries over statics/syntax; ProbePerform applies them. */
open Language;

/* A labeled entry of a tuple is no term, so it is never evaluated: at its `=`
 * or its label, a probe is on its value. Any other id is itself. */
let rec entry_to_value = (id: Id.t, info_map: Statics.Map.t): Id.t => {
  let value =
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(InfoLabel(_)) =>
      Statics.Map.parent_term_of(info_map, id)
      |> Option.bind(~f=Any.value_at_label(id))
    | info =>
      info
      |> Option.bind(~f=Info.any_of)
      |> Option.bind(~f=Any.value_at_eq(id))
    };
  switch (value) {
  | Some(value) => entry_to_value(Any.rep_id(value), info_map)
  | None => id
  };
};

let written_params = pat =>
  SugaredLet.detect(pat)
  |> Option.map(~f=((_, args, _)) =>
       List.map(SugaredLet.value_params(args), ~f=Pat.rep_id)
     );

let rec targets =
        (~accept, ~drill_let=true, id: Id.t, info_map: Statics.Map.t) => {
  let id = entry_to_value(id, info_map);
  /* Stop at the bound value, even if it starts with another binding.
     A function written with arguments on its binder also probes them. */
  let definition = (~pat=?, def) => {
    let ids = targets(~accept, ~drill_let=false, Exp.rep_id(def), info_map);
    ids @ Option.value(Option.bind(pat, ~f=written_params), ~default=[]);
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
               ~f=id => Id.Map.mem(refractors.multis.ids, id),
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

/* Resolve a named call just as Go to Definition does, then look for
   the binding's defining expression. A parameter has no such expression. */
let static_callee_body_id = (statics: Statics.Map.t, info) => {
  open Util.OptUtil.Syntax;
  let* head = Sample.Focus.named_call_head(info);
  let* fn = Statics.Map.lookup(Exp.rep_id(head), statics);
  let* binding_id = Statics.Map.binding_site_of(statics, fn);
  Statics.Map.enclosing_let_of_binding(~statics, ~binding_id);
};

/* For function-sugar (`let f(args) = body`, or curried `let f(x)(y) = body`),
   params live in the surface binder outside the body's rows, so return their
   pattern ids (one per argument group) to anchor separately.
   Desugaring inserts Fun parents. Climb past them to the enclosing let
   expression or module item. */
let function_sugar_param_anchors =
    (info_map: Statics.Map.t, def_id: Id.t): list(Id.t) => {
  open Util.OptUtil.Syntax;
  let anchors = {
    let* ci = Statics.Map.lookup(def_id, info_map);
    /* A call in the continuation belongs to its caller. Only the
       definition itself receives the written value parameters. */
    let anchor = (pat, def: Exp.t) =>
      if (Id.equal(def_id, Exp.rep_id(def))) {
        written_params(pat);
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
        /* Only a declaration whose right hand side is def_id can own these parameters. Other ancestors cannot terminate the search. */
        | _ => climb(rest)
        }
      };
    climb(Info.ancestors_of(ci));
  };
  Option.value(anchors, ~default=[]);
};

type step_target = {
  body_id: Id.t,
  param_anchors: list(Id.t),
  jump_target: Id.t,
  body_target: Id.t,
};

/* A parameter can refer to a recorded user function even when its name
   shadows a builtin. Library definitions have no local syntax. Folds keep
   the statics of their contents, but hide them from the caret. */
let step_target = (~measured, ~info_map, app_id, fn_def_id) => {
  open Util.OptUtil.Syntax;
  let static_id =
    Statics.Map.lookup(app_id, info_map)
    |> Option.bind(~f=static_callee_body_id(info_map));
  /* A literal or a declaration with written parameters defines the
     function here. Any other expression can produce a function defined
     elsewhere, so follow the recording when it points into this editor. */
  let recorded_definition = {
    let* id = fn_def_id;
    let* _ = Statics.Map.lookup_exp(id, info_map);
    let* static = static_id;
    let* { user_term, _ } = Statics.Map.lookup_exp(static, info_map);
    switch (Exp.strip_wrappers(user_term).term) {
    | Fun(_) => None
    /* Only a literal carries its own parameter. All other forms need
       the declaration to supply written parameters. */
    | _ =>
      Option.some_if(
        List.is_empty(function_sugar_param_anchors(info_map, static)),
        id,
      )
    };
  };
  let* body_id =
    Option.first_some(
      recorded_definition,
      Option.first_some(static_id, fn_def_id),
    );
  let* info = Statics.Map.lookup(body_id, info_map);
  let param_anchors = function_sugar_param_anchors(info_map, body_id);
  /* A wrapper around a literal is not its parameter. For a sugared
     binding the written parameters belong to the outer definition. */
  let (body_id, body_target) =
    switch (info) {
    | InfoExp({ user_term, _ }) =>
      let def =
        List.is_empty(param_anchors)
          ? Exp.strip_wrappers(user_term) : user_term;
      switch (def.term) {
      | Fun(pat, _, _, _) => (Exp.rep_id(def), Pat.rep_id(pat))
      /* Only a function literal supplies its own parameter pattern. */
      | _ => (body_id, body_id)
      };
    /* Non-expression entries have no defining expression to unwrap. */
    | _ => (body_id, body_id)
    };
  let jump_target =
    Option.value(List.hd(param_anchors), ~default=body_target);
  let* _ = Measured.find_opt_by_id(jump_target, measured);
  Some({
    body_id,
    param_anchors,
    jump_target,
    body_target,
  });
};

let can_step_into = (~measured, ~info_map, app_id, fn_def_id) =>
  Option.is_some(step_target(~measured, ~info_map, app_id, fn_def_id));
