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
  | None => FunctionSugar.sample_id(id, info_map)
  };
};

let written_params = pat =>
  SugaredLet.detect(pat)
  |> Option.map(~f=((_, args, _)) =>
       SugaredLet.value_params_with_sites(args)
     );

let param_anchors = params =>
  List.map(params, ~f=(param: SugaredLet.value_parameter) =>
    Pat.rep_id(param.pattern)
  );

let rec targets =
        (~accept, ~drill_let=true, id: Id.t, info_map: Statics.Map.t) => {
  let id = entry_to_value(id, info_map);
  /* Stop at the bound value, even if it starts with another binding.
     A function written with arguments on its binder also probes them. */
  let definition = (~pat=?, def) => {
    let ids = targets(~accept, ~drill_let=false, Exp.rep_id(def), info_map);
    ids
    @ Option.value_map(
        Option.bind(pat, ~f=written_params),
        ~default=[],
        ~f=param_anchors,
      );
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
   params live in the surface binder outside the body's rows, so keep their
   patterns for probes and their written sites for the caret.
   Desugaring inserts Fun parents. Climb past them to the enclosing let
   expression or module item. */
let enclosing_sugar = (info_map: Statics.Map.t, id: Id.t) => {
  open Util.OptUtil.Syntax;
  let* ci = Statics.Map.lookup(id, info_map);
  let anchor = (pat, def) => {
    let+ params = written_params(pat);
    (Exp.rep_id(def), params);
  };
  let rec climb = (ancs: list(Id.t)) =>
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
      | Some(InfoExp({ user_term: { term: ModuleExp(mp, def, _), _ }, _ }))
      | Some(InfoMod({ user_term: { term: ModuleMod(mp, def), _ }, _ })) =>
        anchor(MPat.to_pat(mp), def)
      /* Only a declaration can own written parameters. Other ancestors cannot terminate the search. */
      | _ => climb(rest)
      }
    };
  climb(Info.ancestors_of(ci));
};

/* A call in the continuation belongs to its caller. Only the
   definition itself receives the written value parameters. */
let function_sugar_params = (info_map, def_id) =>
  switch (enclosing_sugar(info_map, def_id)) {
  | Some((body, params)) when Id.equal(body, def_id) => params
  | Some(_)
  | None => []
  };

let function_sugar_param_anchors = (info_map, def_id) =>
  param_anchors(function_sugar_params(info_map, def_id));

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
  let definition = id => {
    let* { user_term, _ } = Statics.Map.lookup_exp(id, info_map);
    let def = Exp.strip_wrappers(user_term);
    switch (def.term) {
    | Fun(pat, _, _, _) =>
      let param = Pat.rep_id(pat);
      if (Option.is_some(Measured.find_opt_by_id(param, measured))) {
        Some((Exp.rep_id(def), [], Some(param)));
      } else {
        /* A recorded Fun can come from a header like f(). Match its
           generated pattern, so a hidden literal cannot borrow the
           parameter of a function that returned it. */
        let* (body, params) = enclosing_sugar(info_map, Exp.rep_id(def));
        let* written =
          List.find(params, ~f=p => Id.equal(Pat.rep_id(p.pattern), param));
        Some((body, [written], None));
      };
    /* Only a literal supplies a parameter inside the expression. */
    | _ => Some((id, [], None))
    };
  };
  /* Written parameters belong to the named binding. A recording of
     the literal returned by let make(x) = fun y -> ... binds only y. */
  let binding = {
    let* id = static_id;
    switch (function_sugar_params(info_map, id)) {
    | [] => definition(id)
    | [_, ..._] as params => Some((id, params, None))
    };
  };
  let* (body_id, params, literal_param) =
    switch (binding) {
    /* An indirect binding can select any function or none at all.
       Only a local recording identifies a body to enter. */
    | None
    | Some((_, [], None)) => Option.bind(fn_def_id, ~f=definition)
    | Some((_, [_, ..._], _))
    | Some((_, [], Some(_))) => binding
    };
  let body_target = Option.value(literal_param, ~default=body_id);
  let jump_target =
    Option.value_map(List.hd(params), ~default=body_target, ~f=p => p.site);
  let* _ = Measured.find_opt_by_id(jump_target, measured);
  Some({
    body_id,
    param_anchors: param_anchors(params),
    jump_target,
    body_target,
  });
};

let can_step_into = (~measured, ~info_map, app_id, fn_def_id) =>
  Option.is_some(step_target(~measured, ~info_map, app_id, fn_def_id));
