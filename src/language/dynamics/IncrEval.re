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

[@deriving (show({ with_path: false }), sexp, yojson)]
type dependencies = {
  scope: reuse_map,
  names: CoCtx.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry('state) = {
  prev_program_term: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_program_term does not show. */
  prev_ascribed: option(Typ.t),
  prev_dependencies: dependencies,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('state) = {
  entries: Id.Map.t(entry('state)),
  /* The expressions whose entries that evaluation took from the cache before
     it instead of evaluating them. What is inside one of them is not named
     here, though its own entry is kept. */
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

let copy_descendant_entries =
    (~root_id: Id.t, ~root: Exp.t, ~prev: t('state), incr: t('state))
    : t('state) => {
  let acc = ref(incr);
  /* A module item can start a cached suffix. */
  let copy = (continue, e: IdTagged.t(_)) => {
    let sub_id = IdTagged.rep_id(e);
    if (!Id.equal(sub_id, root_id)) {
      switch (Id.Map.find(prev.entries, sub_id)) {
      | Some(sub_entry) => acc := add_entry(sub_id, sub_entry, acc^)
      | None => ()
      };
    };
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp=copy, ~f_mod=copy, root);
  acc^;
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
  let covered = id =>
    Id.Map.mem(entries, id) || Id.Map.mem(finished.entries, id);
  /* Module items carry surface ids of their own. */
  let f_mod = (continue, item: Mod.t): Mod.t => {
    acc := [Mod.rep_id(item), ...acc^];
    continue(item);
  };
  Id.Map.iteri(
    entries,
    ~f=(~key as root_id, ~data as entry) => {
      let f_exp = (continue, e: Exp.t): Exp.t => {
        let id = Exp.rep_id(e);
        acc := [id, ...acc^];
        if (!Id.equal(id, root_id) && covered(id)) {
          e;
        } else {
          switch (e.term) {
          | Module(items) =>
            /* The next cached suffix has its own walk, just like a
               nested let. Stop before its first item. */
            let items =
              List.take_while(items, ~f=item =>
                Option.for_all(Mod.suffix_id(item), ~f=id =>
                  Id.equal(id, root_id) || !covered(id)
                )
              );
            continue({
              ...e,
              term: (Module(items): Exp.term),
            });
          | _ => continue(e)
          };
        };
      };
      ignore(TermBase.Exp.map_term(~f_exp, ~f_mod, entry.prev_program_term));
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

let same_origin =
    (~same_typ: (Typ.t, Typ.t) => bool, a: provenance, b: provenance): bool =>
  Id.equal(a.source, b.source)
  && List.equal(equal_projection(~same_typ), a.path, b.path);

let equal_reuse_map =
    (~same_typ: (Typ.t, Typ.t) => bool, a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(
    (x, y) => equal_flag(x.flag, y.flag) && same_origin(~same_typ, x, y),
    a,
    b,
  );

/* Keep the scope and the names by reference without walking either.
   Closed terms and single reads need no whole scope. In particular, a
   module of constants would otherwise send the scope after each member
   and all the builtins back from the worker (PerfBudgets.module_cache_test). */
let closed = {
  scope: empty_reuse_map,
  names: [],
};
let remember_dependencies = ({ scope, names } as deps) =>
  switch (names) {
  | [] => closed
  | [(name, _)] =>
    switch (Maps.StringMap.find(scope, name)) {
    | None => closed
    | Some(binding) => {
        scope: Maps.StringMap.set(empty_reuse_map, ~key=name, ~data=binding),
        names: [(name, [])],
      }
    }
  | [_, _, ..._] => deps
  };

/* Only the current dirty flags matter: a binding evaluated afresh when
   the entry was made can have been reused this time. */
let dependencies_hold = (~same_typ, before, now) => {
  let same_binding = name =>
    switch (
      Maps.StringMap.find(before.scope, name),
      Maps.StringMap.find(now.scope, name),
    ) {
    | (None, None) => true
    | (Some(old), Some(current)) =>
      equal_flag(current.flag, Clean) && same_origin(~same_typ, old, current)
    | (Some(_), None)
    | (None, Some(_)) => false
    };
  /* Info.program can include extra names. When the lists differ, compare
     the sets of bound names, ignoring order, repetitions and missing names
     (including $e and $v in filters). */
  let bound = ({ scope, names }) =>
    List.fold(names, ~init=String.Set.empty, ~f=(set, (name, _)) =>
      Maps.StringMap.mem(scope, name) ? Set.add(set, name) : set
    );
  let rec check = (xs, ys) =>
    switch (xs, ys) {
    | ([], []) => true
    | ([(x, _), ...xs], [(y, _), ...ys]) when String.equal(x, y) =>
      same_binding(x) && check(xs, ys)
    | _ =>
      let names = bound(before);
      Set.equal(names, bound(now)) && Set.for_all(names, ~f=same_binding);
    };
  check(before.names, now.names);
};

let clean_bindings = (env: Environment.t(Exp.t)): reuse_map =>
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

/* Every evaluation starts with the same clean bindings for the same
   immutable environment. Only nonempty environments are JS objects. */
let clean_reuse_map_of_env = {
  let maps = ObjectTable.create();
  fun
  | Environment.Empty => empty_reuse_map
  | (E(_) | Fact(_)) as env =>
    ObjectTable.find_or_add(maps, env, () => clean_bindings(env));
};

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
    | TypeParams(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Invalid(_)
    | Atom(_)
    | LabelLit(_)
    | Qualified(_)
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

/* A change can propagate through a chain of definitions. Test the reads
   of the definition first: finding a dirty one among the reads of the
   whole remaining body at every let can take quadratic work. let_finish
   includes these names in the let except for recursive bindings
   (ProgramEntries checks this). An inserted cast can leave those names
   in the definition's entry. Leave them to the full comparison. */
let definition_is_dirty = (eval_info, scope, pat, rhs) =>
  Option.exists(
    EvalInfo.find_opt(Exp.rep_id(rhs), eval_info),
    ~f=def => {
      let dirty = ((name, _)) =>
        Option.exists(Maps.StringMap.find(scope, name), ~f=p =>
          equal_flag(p.flag, Dirty)
        );
      Option.exists(List.find(def.co_ctx, ~f=dirty), ~f=((name, _)) =>
        !List.mem(Pat.bound_vars(pat), name, ~equal=String.equal)
      );
    },
  );

let reuse_check =
    (
      ~same: Equality.equality,
      ~prev: t('state),
      ~scope: reuse_map,
      ~eval_info: EvalInfo.t,
      ~program: EvalInfo.entry,
      ~ascribed: option(Typ.t),
      ~id: Id.t,
    )
    : option(entry('state)) => {
  open OptUtil.Syntax;

  let* () = Option.some_if(!is_empty(prev), ());
  let* entry = Id.Map.find(prev.entries, id);
  let same_program = () =>
    same.exp(entry.prev_program_term, program.program_term)
    && Option.equal(same.typ, entry.prev_ascribed, ascribed)
    && EvalInfo.equal_probe_targets(
         entry.prev_probe_targets,
         program.probe_targets,
       );
  let same_bindings = () =>
    dependencies_hold(
      ~same_typ=same.typ,
      entry.prev_dependencies,
      {
        scope,
        names: program.co_ctx,
      },
    );
  /* Reject dirty inputs before comparing potentially large annotations
     (nested modules). At a let check the definition first, leaving the
     reads of the entire remaining body until the program matches. */
  let holds =
    switch (program.program_term.term) {
    | Let(pat, rhs, _) =>
      !definition_is_dirty(eval_info, scope, pat, rhs)
      && same_program()
      && same_bindings()
    /* Every expression needs both checks. Only Let has the extra
       rejection above, so the general order is safe for any other form. */
    | _ => same_bindings() && same_program()
    };
  Option.some_if(holds, entry);
};
