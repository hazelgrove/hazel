open Util;

/* Cache used by the incremental evaluator to skip re-evaluating sub-expressions
 * whose elaboration and free-variable dependencies haven't changed since the
 * previous run. Only what is evaluated in its place in the program is cached
 * (Transition.stays_in_place). So the body of a function or a type function
 * never is, and calling it twice runs it twice. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(Label.status)
  /* A value takes the type it is ascribed (Ascriptions). */
  | Ascribed(Typ.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type scope_age =
  | Current
  | Earlier;

/* A module expands to nested lets. Projecting every one would copy
   all the members before it, so share the scope and the free names
   from statics. Closed expressions need neither. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type dependencies =
  | Closed
  | Projected(reuse_map)
  | InScope(scope_age, reuse_map, CoCtx.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry('state) = {
  prev_program_term: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_program_term does not show. */
  prev_ascribed: option(Typ.t),
  dependencies,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('state) = {
  entries: Id.Map.t(entry('state)),
  /* Which scopes of the previous cache we are carrying forward. */
  carried_from: option(scope_age),
  /* The expressions whose entries that evaluation took from the cache before
     it instead of evaluating them. What is inside one of them is not named
     here, even if its own entry is kept. */
  reused: Id.Map.t(unit),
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
  carried_from: None,
  reused: Id.Map.empty,
  steps: 0,
};

let empty_outbox: outbox('state) = {
  completed: empty,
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

let add_reused =
    (id: Id.t, entry: entry('state), incr: t('state)): t('state) => {
  ...add_entry(id, entry, incr),
  reused: Id.Map.set(incr.reused, ~key=id, ~data=()),
};

let add_outbox_entry =
    (id: Id.t, entry: entry('state), outbox: outbox('state))
    : outbox('state) => {
  ...outbox,
  completed: add_entry(id, entry, outbox.completed),
};

let add_outbox_reused =
    (id: Id.t, entry: entry('state), outbox: outbox('state))
    : outbox('state) => {
  ...outbox,
  completed: add_reused(id, entry, outbox.completed),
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

/* An entry of `stream` replaces one of `incr`. */
let add_stream = (stream: t('state), incr: t('state)): t('state) => {
  ...incr,
  entries:
    Id.Map.merge_skewed(
      incr.entries, stream.entries, ~combine=(~key as _, _old, new_) =>
      new_
    ),
};

let merge_outbox =
    (stream: outbox('state), outbox: outbox('state)): outbox('state) => {
  completed: {
    ...add_stream(stream.completed, outbox.completed),
    reused:
      Id.Map.merge_skewed(
        outbox.completed.reused,
        stream.completed.reused,
        ~combine=(~key as _, (), ()) =>
        ()
      ),
  },
  /* A slice that only finished completed entries (or only stepped through
   * non-program ids) may omit current. Keep the prior in-flight publish so
   * mid-stream UI state does not flicker away between slices. */
  current:
    switch (stream.current) {
    | Some(_) as current => current
    | None => outbox.current
    },
};

/* An entry covers the program below it, including expressions without an
 * entry of their own. Each entry is rooted at its own id (Info.program),
 * including inserted casts. Stop at another entry: either this batch walks
 * it separately or an earlier batch already did. Evaluation publishes a
 * result after its children, or only the root on reuse: copied descendants
 * go into the cache, not the stream. */
let ids_under =
    (~finished=empty, entries: Id.Map.t(entry('state))): list(Id.t) => {
  let acc = ref([]);
  Id.Map.iteri(
    entries,
    ~f=(~key as root_id, ~data as entry) => {
      let f_exp = (continue, e: Exp.t): Exp.t => {
        let id = Exp.rep_id(e);
        acc := [id, ...acc^];
        Id.equal(id, root_id)
        || !(Id.Map.mem(entries, id) || Id.Map.mem(finished.entries, id))
          ? continue(e) : e;
      };
      ignore(TermBase.Exp.map_term(~f_exp, entry.prev_program_term));
    },
  );
  acc^;
};

/* What has a result: the pending-eval worklist drops these. */
let visible_ids = (~finished, incr: t('state)): list(Id.t) =>
  ids_under(~finished, incr.entries);

/* What was not evaluated again: the frozen debug tint paints these. */
let frozen_ids = (incr: t('state)): list(Id.t) =>
  ids_under(
    Id.Map.filteri(incr.entries, ~f=(~key as id, ~data as _) =>
      Id.Map.mem(incr.reused, id)
    ),
  );

/* Whether a projection of an entry's reuse map is the one there is now.
 *
 * A type is compared as those in the program are: a result shows it as it is
 * written, so types of one meaning are not enough.
 *
 * [PERF] Every read of a variable asks this of its type, so reuse_check gives
 * a `same_typ` that remembers. */
let equal_projection =
    (~same_typ: (Typ.t, Typ.t) => bool, previous: projection, now: projection)
    : bool =>
  switch (previous, now) {
  | (TupleIndex(n1, i1), TupleIndex(n2, i2))
  | (ListIndex(n1, i1), ListIndex(n2, i2)) => n1 == n2 && i1 == i2
  | (ConsHead, ConsHead)
  | (ConsTail, ConsTail) => true
  | (ConstructorArg(c1), ConstructorArg(c2)) => String.equal(c1, c2)
  | (TupleLabel(l1), TupleLabel(l2)) => Label.equal_status(l1, l2)
  | (Ascribed(t1), Ascribed(t2)) => same_typ(t1, t2)
  | (
      TupleIndex(_) | ListIndex(_) | ConsHead | ConsTail | ConstructorArg(_) |
      TupleLabel(_) |
      Ascribed(_),
      TupleIndex(_) | ListIndex(_) | ConsHead | ConsTail | ConstructorArg(_) |
      TupleLabel(_) |
      Ascribed(_),
    ) =>
    false
  };

let equal_provenance =
    (~same_typ: (Typ.t, Typ.t) => bool, a: provenance, b: provenance): bool =>
  Id.equal(a.source, b.source)
  && equal_flag(a.flag, b.flag)
  && List.equal(equal_projection(~same_typ), a.path, b.path);

let clean = (prov: provenance) =>
  switch (prov.flag) {
  | Clean => prov
  | Dirty => {
      ...prov,
      flag: Clean,
    }
  };

let make_clean = (reuse_map: reuse_map): reuse_map =>
  Maps.StringMap.map(reuse_map, ~f=clean);

let equal_reuse_map =
    (~same_typ: (Typ.t, Typ.t) => bool, a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(equal_provenance(~same_typ), a, b);

/* The map for these names only. Where an expression is evaluated in its place,
 * the map has the names that the environment has: it starts with those, and
 * each step that binds a name there records its pattern (RecordPatMatch). So a
 * name missing here is not bound, and an entry holds only while that stays so:
 * equal_reuse_map tells a missing name from one that is there. Such names are
 * variables that nothing binds, `$e` and `$v` in the pattern of a filter, and
 * names from the co_ctx that a probe captures: `$hole`, or that of a recursive
 * definition at the definition itself. */
let restrict_to_co_ctx = (reuse_map: reuse_map, co_ctx: CoCtx.t): reuse_map =>
  List.fold_left(
    ~f=
      (projected, (name, _)) =>
        switch (Maps.StringMap.find(reuse_map, name)) {
        | Some(prov) => Maps.StringMap.set(projected, ~key=name, ~data=prov)
        | None => projected
        },
    ~init=empty_reuse_map,
    VarMap.to_list(co_ctx),
  );

let project_previous = (map, co_ctx) =>
  make_clean(restrict_to_co_ctx(map, co_ctx));

/* Keep small dependencies on their own, including expressions like x + y
   that would otherwise keep a whole scope alive. Never count the list. */
let dependencies = (map, co_ctx) =>
  switch (VarMap.to_list(co_ctx)) {
  | [] => Closed
  | [_]
  | [_, _] => Projected(project_previous(map, co_ctx))
  | [_, _, _, ..._] => InScope(Current, map, co_ctx)
  };

/* A cache shares scopes from at most two runs. Direct hits and new results
   use this run. For skipped descendants keep the first run encountered,
   either the last evaluation or the one it carried. A conflict costs a
   cache miss if we later enter that subtree. Projecting instead would
   visit all preceding members at every skipped let in a module. */
let carry = (id, entry, incr) =>
  switch (entry.dependencies) {
  | Closed
  | Projected(_) => add_entry(id, entry, incr)
  | InScope(age, map, co_ctx) =>
    let keep = cache => {
      let entry =
        switch (age) {
        | Earlier => entry
        | Current => {
            ...entry,
            dependencies: InScope(Earlier, map, co_ctx),
          }
        };
      add_entry(id, entry, cache);
    };
    switch (incr.carried_from) {
    | None =>
      keep({
        ...incr,
        carried_from: Some(age),
      })
    | Some(source) => equal_scope_age(source, age) ? keep(incr) : incr
    };
  };

let copy_descendant_entries =
    (~root_id: Id.t, ~root: Exp.t, ~prev: t('state), incr: t('state))
    : t('state) => {
  let acc = ref(incr);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    let sub_id = Exp.rep_id(e);
    if (!Id.equal(sub_id, root_id)) {
      switch (Id.Map.find(prev.entries, sub_id)) {
      | Some(sub_entry) => acc := carry(sub_id, sub_entry, acc^)
      | None => ()
      };
    };
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, root);
  acc^;
};

/* Usually the two co-contexts list the same names in the same order.
   Compare their projections as we go, stopping at the first dirty binding.
   If the order or the names differ, compare as maps as before. */
let same_dependencies = (~same_typ, entry, reuse_map, co_ctx) => {
  let matches = previous =>
    equal_reuse_map(
      ~same_typ,
      previous,
      restrict_to_co_ctx(reuse_map, co_ctx),
    );
  switch (entry.dependencies) {
  | Closed => matches(empty_reuse_map)
  | Projected(previous) => matches(previous)
  | InScope(_, prev_reuse_map, prev_co_ctx) =>
    let rec go = (before, now) =>
      switch (before, now) {
      | ([], []) => true
      | ([(x, _), ...xs], [(y, _), ...ys]) when String.equal(x, y) =>
        let same =
          Option.equal(
            (prev: provenance, current) =>
              equal_provenance(~same_typ, clean(prev), current),
            Maps.StringMap.find(prev_reuse_map, x),
            Maps.StringMap.find(reuse_map, y),
          );
        same && go(xs, ys);
      | ([_, ..._], [_, ..._])
      | ([_, ..._], [])
      | ([], [_, ..._]) =>
        matches(project_previous(prev_reuse_map, prev_co_ctx))
      };
    go(VarMap.to_list(prev_co_ctx), VarMap.to_list(co_ctx));
  };
};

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

let pat_provenance = (~source_id: Id.t, ~flag: flag, pat: Pat.t): reuse_map => {
  let rec go =
          (path: list(projection), pat: Pat.t): list((string, provenance)) =>
    switch (pat.term) {
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Invalid(_)
    | Atom(_)
    | LabelLit(_)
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
    | Ap(ctr, p) =>
      switch (Pat.ctr_name(ctr)) {
      | Some(name) => go([ConstructorArg(name), ...path], p)
      | None => go(path, p)
      }
    | Tuple(ps) =>
      let arity = List.length(ps);
      List.concat_mapi(
        ps,
        ~f=(i, entry) => {
          let path = [TupleIndex(arity, i), ...path];
          switch (entry) {
          | Grammar.Labeled(_, l, p) =>
            go([TupleLabel(Label.status(l)), ...path], p)
          | Unlabeled(p) => go(path, p)
          };
        },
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
  Maps.StringMap.merge_skewed(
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

let reuse_check =
    (
      ~same: Equality.equality,
      ~prev: t('state),
      ~reuse_map: reuse_map,
      ~program: EvalInfo.entry,
      ~ascribed: option(Typ.t),
      ~id: Id.t,
    )
    : option(entry('state)) => {
  open OptUtil.Syntax;

  let* () = Option.some_if(!is_empty(prev), ());
  let* entry = Id.Map.find(prev.entries, id);

  let* () =
    Option.some_if(
      same.exp(entry.prev_program_term, program.program_term),
      (),
    );

  let* () =
    Option.some_if(
      Option.equal(same.typ, entry.prev_ascribed, ascribed),
      (),
    );

  let* () =
    Option.some_if(
      EvalInfo.equal_probe_targets(
        entry.prev_probe_targets,
        program.probe_targets,
      ),
      (),
    );

  let* () =
    Option.some_if(
      same_dependencies(~same_typ=same.typ, entry, reuse_map, program.co_ctx),
      (),
    );

  /* The projections agree. Share this run's environment in both the
     cache and the outbox, so the entry cannot pin an old one. */
  Some({
    ...entry,
    dependencies: dependencies(reuse_map, program.co_ctx),
  });
};
