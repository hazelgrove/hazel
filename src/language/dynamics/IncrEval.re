open Util;

/* Cache used by the incremental evaluator to skip re-evaluating sub-expressions
 * whose elaboration and free-variable dependencies haven't changed since the
 * previous run. Function bodies are a "deferred boundary": ids inside a closure
 * body are never cached (so calling a function twice re-runs the body). */

[@deriving (show({with_path: false}), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(option(string))
  /* The type matters: the match casts the value to it, so changing the
   * ascription changes what the variable is bound to. `pat_provenance` sees
   * the elaborated pattern, whose ascribed type is normalized by `Statics`
   * (`Typ.normalize`), so editing a type alias that the ascription names
   * changes this projection and invalidates reuse. */
  | Ascribed(Typ.t);

[@deriving (show({with_path: false}), sexp, yojson)]
type flag =
  | Clean
  | Dirty;

[@deriving (show({with_path: false}), sexp, yojson)]
type provenance = {
  source: Id.t,
  path: list(projection),
  flag,
};

/* StringMap rather than VarMap: remove_pat_bindings runs at every binder
 * over a map seeded with the whole builtins env, so lookups/removals must
 * not walk an assoc list. */
[@deriving (show({with_path: false}), sexp, yojson)]
type reuse_map = Maps.StringMap.t(provenance);

let empty_reuse_map: reuse_map = Maps.StringMap.empty;

[@deriving (show({with_path: false}), sexp, yojson)]
type entry('state) = {
  /* A lowered module can share its id with a generated variable, so
   * the full static elaboration still matters at that variable. */
  prev_elab: Exp.t,
  /* The actual input also includes rewrites after statics recorded the
   * node, notably a FixF around the definition or a distributed cast. */
  prev_input: DHExp.t,
  prev_reuse_map: reuse_map,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t('state) = {
  entries: Id.Map.t(entry('state)),
  /* Steps of the evaluation that produced this cache. */
  steps: int,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type current('state) = {
  id: Id.t,
  state: 'state,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type outbox('state) = {
  completed: t('state),
  current: option(current('state)),
};

let empty: t('state) = {
  entries: Id.Map.empty,
  steps: 0,
};

let empty_outbox: outbox('state) = {
  completed: empty,
  current: None,
};

let outbox_of_completed = (completed: t('state)): outbox('state) => {
  completed,
  current: None,
};

let is_empty = (incr: t('state)): bool => Id.Map.is_empty(incr.entries);

let outbox_is_empty = (outbox: outbox('state)): bool =>
  is_empty(outbox.completed) && Option.is_none(outbox.current);

let add_entry =
    (id: Id.t, entry: entry('state), incr: t('state)): t('state) => {
  ...incr,
  entries: Id.Map.set(incr.entries, ~key=id, ~data=entry),
};

let add_outbox_entry =
    (id: Id.t, entry: entry('state), outbox: outbox('state))
    : outbox('state) => {
  ...outbox,
  completed: add_entry(id, entry, outbox.completed),
};

let set_outbox_current =
    (~id: Id.t, ~state: 'state, outbox: outbox('state)): outbox('state) => {
  ...outbox,
  current:
    Some({
      id,
      state,
    }),
};

let add_stream = (stream: t('state), incr: t('state)): t('state) => {
  ...incr,
  entries:
    Id.Map.add_all(
      incr.entries, stream.entries, ~combine=(~key as _, _old, new_) =>
      new_
    ),
};

let merge_outbox =
    (stream: outbox('state), outbox: outbox('state)): outbox('state) => {
  completed: add_stream(stream.completed, outbox.completed),
  /* A slice that only finished completed entries (or only stepped through
   * non-program ids) may omit current. Keep the prior in-flight publish so
   * mid-stream UI state does not flicker away between slices. */
  current:
    switch (stream.current) {
    | Some(_) as current => current
    | None => outbox.current
    },
};

let copy_descendant_entries =
    (~root_id: Id.t, ~root: Exp.t, ~prev: t('state), incr: t('state))
    : t('state) => {
  let acc = ref(incr);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    let sub_id = Exp.rep_id(e);
    if (!Id.equal(sub_id, root_id)) {
      switch (Id.Map.find(prev.entries, sub_id)) {
      | Some(sub_entry) => acc := add_entry(sub_id, sub_entry, acc^)
      | None => ()
      };
    };
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, root);
  acc^;
};

/* Surface ids covered by cache entries: each entry short-circuits a subtree,
 * so expand via prev_elab rather than using only the map keys. Used by the
 * pending-eval worklist (to drop settled ids) and by the frozen debug tint
 * (to paint a reuse prediction). */
let visible_ids = (incr: t('state)): list(Id.t) => {
  let acc = ref([]);
  let collect_subtree = (root: Exp.t): unit => {
    let f_exp = (continue, e: Exp.t): Exp.t => {
      acc := [Exp.rep_id(e), ...acc^];
      continue(e);
    };
    let _ = TermBase.Exp.map_term(~f_exp, root);
    ();
  };
  Id.Map.iter(incr.entries, ~f=entry => collect_subtree(entry.prev_elab));
  acc^;
};

/* Ids the UI should paint as "frozen" for a reuse plan / prediction. */
let frozen_ids = (~incr: t('state)): list(Id.t) => visible_ids(incr);

/* A ProofOf cast compares its expressions with Exp.fast_equal, including
 * binder names. Use those same settings for types and also keep the
 * display annotations of casts that survive evaluation, e.g. [?] vs [??]. */
let equal_cast_type = {
  let trace = t => {
    let annotations = Equality.annotation_trace(Typ(t));
    /* Plain parentheses add nodes but no display information. If there
     * are annotations, keep the entire trace, including their positions. */
    List.exists(annotations, ~f=(a: IdTagged.annotation_entry) =>
      Option.is_some(a.lexeme) || !List.is_empty(a.masks)
    )
      ? annotations : [];
  };
  IdTagged.with_annotation_trace(~trace, ~eq=Exp.fast_equal_eq.typ);
};

/* Every use of a binding shares the ascribed types in its provenance.
 * Memoize only within one walk. Type ids alone are unsafe keys because
 * an edit or substitution can preserve them. */
module CastPairs =
  Stdlib.Hashtbl.Make({
    type t = (Typ.t, Typ.t);
    let equal = ((a, b), (c, d)) => phys_equal(a, c) && phys_equal(b, d);
    let hash = Stdlib.Hashtbl.hash;
  });

let memoize_cast_equality = equal => {
  let memo = CastPairs.create(16);
  (a, b) =>
    phys_equal(a, b)
    || (
      switch (CastPairs.find_opt(memo, (a, b))) {
      | Some(same) => same
      | None =>
        let same = equal(a, b);
        CastPairs.add(memo, (a, b), same);
        same;
      }
    );
};

let equal_projection =
    (~equal_type=equal_cast_type, a: projection, b: projection): bool =>
  switch (a) {
  | Ascribed(t1) =>
    switch (b) {
    | Ascribed(t2) => equal_type(t1, t2)
    | TupleIndex(_)
    | ListIndex(_)
    | ConsHead
    | ConsTail
    | ConstructorArg(_)
    | TupleLabel(_) => false
    }
  | TupleIndex(_)
  | ListIndex(_)
  | ConsHead
  | ConsTail
  | ConstructorArg(_)
  | TupleLabel(_) => Poly.equal(a, b)
  };

let equal_provenance = (~equal_type, a: provenance, b: provenance): bool =>
  Poly.equal(a.flag, b.flag)
  && Id.equal(a.source, b.source)
  && (
    phys_equal(a.path, b.path)
    || List.equal(equal_projection(~equal_type), a.path, b.path)
  );

let make_clean = (reuse_map: reuse_map): reuse_map =>
  Maps.StringMap.map(reuse_map, ~f=(prov: provenance) =>
    {
      ...prov,
      flag: Clean,
    }
  );

let equal_reuse_map =
    (~equal_type=equal_cast_type, a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(equal_provenance(~equal_type), a, b);

/* `$hole` is a statics-only sentinel for unused-variable warnings. It is not
 * a runtime dependency, so it should not participate in reuse provenance. */
let is_runtime_dependency = (name: string): bool =>
  !String.equal(name, "$hole");

let restrict_to_co_ctx = (reuse_map: reuse_map, co_ctx: CoCtx.t): reuse_map =>
  List.fold_left(
    ~f=
      (projected, (name, _)) =>
        if (!is_runtime_dependency(name)) {
          projected;
        } else {
          switch (Maps.StringMap.find(reuse_map, name)) {
          | Some(prov) =>
            Maps.StringMap.set(projected, ~key=name, ~data=prov)
          | None => projected
          };
        },
    ~init=empty_reuse_map,
    VarMap.to_list(co_ctx),
  );

let reuse_map_for_co_ctx =
    (reuse_map: reuse_map, co_ctx: CoCtx.t): option(reuse_map) =>
  List.fold_left(
    ~f=
      (acc, (name, _)) =>
        if (!is_runtime_dependency(name)) {
          acc;
        } else {
          switch (acc) {
          | None => None
          | Some(projected) =>
            switch (Maps.StringMap.find(reuse_map, name)) {
            | Some({flag: Clean, _} as prov) =>
              Some(Maps.StringMap.set(projected, ~key=name, ~data=prov))
            /* Snapshots are always clean. Reject any dirty dependency
             * before comparing even the other bindings' paths. */
            | Some({flag: Dirty, _})
            | None => None
            }
          };
        },
    ~init=Some(empty_reuse_map),
    VarMap.to_list(co_ctx),
  );

// For builtins
let clean_reuse_map_of_env = (env: Environment.t(Exp.t)): reuse_map =>
  env
  |> Environment.to_list
  |> List.fold_left(
       ~f=
         (acc, (name, _)) =>
           Maps.StringMap.set(
             acc,
             ~key=name,
             ~data={
               source: Id.invalid,
               path: [],
               flag: Clean,
             },
           ),
       ~init=empty_reuse_map,
     );

let remove_pat_bindings = (pat: Pat.t, reuse_map: reuse_map): reuse_map =>
  List.fold_left(
    ~f=(acc, name) => Maps.StringMap.remove(acc, name),
    ~init=reuse_map,
    Pat.bound_vars(pat),
  );

let pat_label = (pat: Pat.t): option(string) =>
  switch (pat.term) {
  | Label(name) => Some(name)
  | _ => None
  };

let pat_provenance = (~source_id: Id.t, ~flag: flag, pat: Pat.t): reuse_map => {
  let rec go =
          (path: list(projection), pat: Pat.t): list((string, provenance)) =>
    switch (pat.term) {
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Invalid(_)
    | Atom(_)
    | Label(_)
    | ExplicitNonlabel
    | Constructor(_) => []
    | Var(name) => [
        (
          name,
          {
            source: source_id,
            path: List.rev(path),
            flag,
          },
        ),
      ]
    | Parens(p)
    | Projector(_, p) => go(path, p)
    | Asc(p, t) => go([Ascribed(t), ...path], p)
    | TupLabel(label, p) => go([TupleLabel(pat_label(label)), ...path], p)
    | Ap(ctr, p) =>
      switch (Pat.ctr_name(ctr)) {
      | Some(name) => go([ConstructorArg(name), ...path], p)
      | None => go(path, p)
      }
    | Tuple(ps) =>
      let arity = List.length(ps);
      ps
      |> List.mapi(~f=(i, p) => go([TupleIndex(arity, i), ...path], p))
      |> List.concat;
    | ListLit(ps) =>
      let arity = List.length(ps);
      ps
      |> List.mapi(~f=(i, p) => go([ListIndex(arity, i), ...path], p))
      |> List.concat;
    | Cons(hd, tl) =>
      go([ConsHead, ...path], hd) @ go([ConsTail, ...path], tl)
    };
  go([], pat) |> Maps.StringMap.of_list;
};

let with_pat_provenance =
    (~source_id: Id.t, ~flag: flag, pat: Pat.t, reuse_map: reuse_map)
    : reuse_map =>
  /* Domains are disjoint: remove_pat_bindings removes exactly the names
   * pat_provenance produces. Prefer the pattern's entry regardless. */
  Maps.StringMap.add_all(
    remove_pat_bindings(pat, reuse_map),
    pat_provenance(~source_id, ~flag, pat),
    ~combine=(~key as _, _outer, from_pat) =>
    from_pat
  );

let update_maps_after_binding =
    (~rhs_reused: bool, ~source_id: Id.t, pat: Pat.t, ~reuse_map: reuse_map)
    : reuse_map => {
  let flag = rhs_reused ? Clean : Dirty;
  with_pat_provenance(~source_id, ~flag, pat, reuse_map);
};

/* The incremental cache works only outside calls: no entry is recorded,
   reused, or used to update the reuse map inside a function call. Every
   site that depends on this rule asks this predicate (reuse_check below;
   Evaluator's eval_1 for body_reuse_map, eval_4_reuse's shortcut and
   eval_5_state_merge's isolated state for entries to record and replay),
   so changing the rule here changes it everywhere. */
let caches_here = (call_stack: CallStack.t): bool =>
  List.is_empty(call_stack);

let make_reuse_check = (~prev: t('state), ~eval_info: EvalInfo.t) => {
  let equal_type = memoize_cast_equality(equal_cast_type);
  (~call_stack: CallStack.t, ~reuse_map: reuse_map, ~id: Id.t, exp: DHExp.t) => {
    open OptUtil.Syntax;

    let* () =
      OptUtil.some_if(caches_here(call_stack) && !is_empty(prev), ());
    let* entry = Id.Map.find(prev.entries, id);
    let* info = EvalInfo.find_opt(id, eval_info);

    let* current_reuse_map = reuse_map_for_co_ctx(reuse_map, info.co_ctx);
    let* () =
      OptUtil.some_if(
        equal_reuse_map(~equal_type, entry.prev_reuse_map, current_reuse_map),
        (),
      );

    let same = (a, b) =>
      phys_equal(a, b) || Exp.fast_equal_with_annotations(a, b);
    let* () = OptUtil.some_if(same(entry.prev_elab, info.elab_term), ());
    /* Usually these are the same pair we just compared. */
    let* () =
      OptUtil.some_if(
        phys_equal(entry.prev_input, entry.prev_elab)
        && phys_equal(exp, info.elab_term)
        || same(entry.prev_input, exp),
        (),
      );

    let* () =
      OptUtil.some_if(
        EvalInfo.equal_probe_targets(
          entry.prev_probe_targets,
          info.probe_targets,
        ),
        (),
      );

    Some(entry);
  };
};
