open Util;

/* Cache used by the incremental evaluator to skip re-evaluating sub-expressions
 * whose elaboration and free-variable dependencies haven't changed since the
 * previous run. Function bodies are a "deferred boundary": ids inside a closure
 * body are never cached (so calling a function twice re-runs the body). */

[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(option(string))
  /* The binding went through `p : ty`; the ascription changes the bound
     value, so the type is part of the provenance. */
  | Ascribed(Typ.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type flag =
  | Clean
  | Dirty;

[@deriving (show({ with_path: false }), sexp, yojson)]
type provenance = {
  source: Id.t,
  path: list(projection),
  flag,
};

/* StringMap rather than VarMap: remove_pat_bindings runs at every binder
 * over a map seeded with the whole builtins env, so lookups/removals must
 * not walk an assoc list. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type reuse_map = Maps.StringMap.t(provenance);

let empty_reuse_map: reuse_map = Maps.StringMap.empty;

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry('state) = {
  prev_elab: Exp.t,
  prev_reuse_map: reuse_map,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('state) = {
  entries: Id.Map.t(entry('state)),
  /* Steps of the evaluation that produced this cache. */
  steps: int,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type current('state) = {
  id: Id.t,
  state: 'state,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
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
    /* Module items carry surface ids of their own. */
    let f_mod = (continue, item: Mod.t): Mod.t => {
      acc := [Mod.rep_id(item), ...acc^];
      continue(item);
    };
    let _ = TermBase.Exp.map_term(~f_exp, ~f_mod, root);
    ();
  };
  Id.Map.iter(incr.entries, ~f=entry => collect_subtree(entry.prev_elab));
  acc^;
};

/* Ids the UI should paint as "frozen" for a reuse plan / prediction. */
let frozen_ids = (~incr: t('state)): list(Id.t) => visible_ids(incr);

let equal_projection = (a: projection, b: projection): bool =>
  switch (a, b) {
  | (TupleIndex(i1, n1), TupleIndex(i2, n2))
  | (ListIndex(i1, n1), ListIndex(i2, n2)) =>
    Int.equal(i1, i2) && Int.equal(n1, n2)
  | (ConsHead, ConsHead)
  | (ConsTail, ConsTail) => true
  | (ConstructorArg(c1), ConstructorArg(c2)) => String.equal(c1, c2)
  | (TupleLabel(l1), TupleLabel(l2)) => Option.equal(String.equal, l1, l2)
  | (Ascribed(t1), Ascribed(t2)) => Typ.fast_equal(t1, t2)
  | (TupleIndex(_), _)
  | (ListIndex(_), _)
  | (ConsHead, _)
  | (ConsTail, _)
  | (ConstructorArg(_), _)
  | (TupleLabel(_), _)
  | (Ascribed(_), _) => false
  };

let equal_provenance = (a: provenance, b: provenance): bool =>
  Id.equal(a.source, b.source)
  && List.equal(equal_projection, a.path, b.path)
  && Poly.equal(a.flag, b.flag);

let make_clean = (reuse_map: reuse_map): reuse_map =>
  Maps.StringMap.map(reuse_map, ~f=(prov: provenance) =>
    {
      ...prov,
      flag: Clean,
    }
  );

let equal_reuse_map = (a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(equal_provenance, a, b);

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
    CoCtx.to_list(co_ctx),
  );

let reuse_map_for_co_ctx =
    (reuse_map: reuse_map, co_ctx: CoCtx.t): option(reuse_map) =>
  List.fold_left(
    ~f=
      (acc, (name, _)) =>
        if (!is_runtime_dependency(name)) {
          acc;
        } else {
          OptUtil.Syntax.(
            {
              let* projected = acc;
              let+ prov = Maps.StringMap.find(reuse_map, name);
              Maps.StringMap.set(projected, ~key=name, ~data=prov);
            }
          );
        },
    ~init=Some(empty_reuse_map),
    CoCtx.to_list(co_ctx),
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
    | Asc(p, ty) => go([Ascribed(ty), ...path], p)
    | TupLabel(label, p) => go([TupleLabel(pat_label(label)), ...path], p)
    | Ap(ctr, p) =>
      switch (Pat.ctr_name(ctr)) {
      | Some(name) => go([ConstructorArg(name), ...path], p)
      | None => go(path, p)
      }
    | Tuple(ps) =>
      let arity = List.length(ps);
      List.concat_mapi(ps, ~f=(i, p) =>
        go([TupleIndex(arity, i), ...path], p)
      );
    | ListLit(ps) =>
      let arity = List.length(ps);
      List.concat_mapi(ps, ~f=(i, p) =>
        go([ListIndex(arity, i), ...path], p)
      );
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

/* Whether two elaborations are the same, words included. The one at each
   binding of a program holds that at the next, so each is compared but for its
   body, and with what was found of the body: all of a program's together cost
   what the first does.
   VALID for good: it depends on the two objects alone. */
let compared: ObjectTable.t(Exp.t, (Exp.t, bool)) = ObjectTable.create();
let same_elab = (was: Exp.t, now: Exp.t): bool => {
  let no_body = Exp.temp(EmptyHole);
  /* [above]: the pairs passed on the way, the innermost first, each with
     whether the two are the same but for their bodies */
  let settle = (above, same) =>
    List.fold_left(
      ~f=
        (same, (was, now, same_around)) => {
          let same = same && Lazy.force(same_around);
          ObjectTable.set(compared, was, (now, same));
          same;
        },
      ~init=same,
      above,
    );
  let rec go = (above, was, now) => {
    Work.step(1);
    if (phys_equal(was, now)) {
      settle(above, true);
    } else {
      switch (ObjectTable.find(compared, was)) {
      | Some((with_, same)) when phys_equal(with_, now) =>
        settle(above, same)
      | Some(_)
      | None =>
        switch (Exp.spine_body(was), Exp.spine_body(now)) {
        | (Some((was_body, was_with)), Some((now_body, now_with))) =>
          let same_around =
            lazy(
              Exp.fast_equal_with_annotations(
                was_with(no_body),
                now_with(no_body),
              )
            );
          go([(was, now, same_around), ...above], was_body, now_body);
        | (None, _)
        | (_, None) =>
          settle(
            [
              (was, now, lazy(Exp.fast_equal_with_annotations(was, now))),
              ...above,
            ],
            true,
          )
        }
      };
    };
  };
  go([], was, now);
};

let reuse_check =
    (
      ~call_stack: CallStack.t,
      ~prev: t('state),
      ~reuse_map: reuse_map,
      ~eval_info: EvalInfo.t,
      ~id: Id.t,
    )
    : option(entry('state)) => {
  open OptUtil.Syntax;

  let* () = Option.some_if(caches_here(call_stack) && !is_empty(prev), ());
  let* entry = Id.Map.find(prev.entries, id);
  let* info = EvalInfo.find_opt(id, eval_info);

  let* current_reuse_map = reuse_map_for_co_ctx(reuse_map, info.co_ctx);
  let* () =
    Option.some_if(
      equal_reuse_map(entry.prev_reuse_map, current_reuse_map),
      (),
    );

  let* () = Option.some_if(same_elab(entry.prev_elab, info.elab_term), ());

  let* () =
    Option.some_if(
      EvalInfo.equal_probe_targets(
        entry.prev_probe_targets,
        info.probe_targets,
      ),
      (),
    );

  Some(entry);
};
