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
type entry('state) = {
  prev_program_term: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_program_term does not show. */
  prev_ascribed: option(Typ.t),
  prev_reuse_map: reuse_map,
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
    (
      ~selected=?,
      ~root_id: Id.t,
      ~root: Exp.t,
      ~prev: t('state),
      incr: t('state),
    )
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
  /* Keep the selection itself, but a receiver that was allowed to
     change cannot supply a whole value on a later edit. */
  let f_exp =
    switch (selected) {
    | None => copy
    | Some(check) => (
        (continue, e) => copy(check(e) ? Fn.id : continue, e)
      )
    };
  let _ = TermBase.Exp.map_term(~f_exp, ~f_mod=copy, root);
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

let equal_reuse_map =
    (~same_typ: (Typ.t, Typ.t) => bool, a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(equal_provenance(~same_typ), a, b);

/* The scope and co-context are local to one evaluation. Only the
   clean bindings go in the cache. Keep missing names too while
   projecting: a later binding for one of them changes the projection.
   Where the cache works, RecordPatMatch keeps the scope in step with
   the environment. Missing names include unbound variables, $e and
   $v in filters, and names captured by probes. */
type projected = {
  scope: reuse_map,
  names: CoCtx.uses,
  bindings: reuse_map,
  unbound: String.Set.t,
  dirty: CoCtx.uses,
};

let bindings = projected => projected.bindings;
let is_dirty = projected => !List.is_empty(projected.dirty);

/* We can extend a projection when the new names are a prefix (possibly
   empty) on the shared tail, and no name of the tail changed binding.
   A shadowed definition outside that tail does not matter. The scope
   diff skips shared subtrees of the two maps. */
let extension = (prev, scope, names) => {
  let rec prefix = (acc, rest) =>
    if (phys_equal(rest, prev.names)) {
      Some(acc);
    } else {
      switch (rest) {
      | [] => None
      | [head, ...tail] => prefix([head, ...acc], tail)
      };
    };
  open OptUtil.Syntax;
  let* added = prefix([], names);
  let unchanged =
    Maps.StringMap.fold_symmetric_diff(
      prev.scope,
      scope,
      ~data_equal=phys_equal,
      ~init=true,
      ~f=(ok, (name, _)) =>
      ok
      && !Maps.StringMap.mem(prev.bindings, name)
      && !Set.mem(prev.unbound, name)
    );
  Option.some_if(
    unchanged,
    ((prev.bindings, prev.unbound, prev.dirty), added),
  );
};

let project = (~parent, scope, names) => {
  let (init, added) =
    Option.value(
      Option.bind(parent, ~f=prev => extension(prev, scope, names)),
      ~default=((empty_reuse_map, String.Set.empty, []), names),
    );
  let (bindings, unbound, dirty) =
    List.fold(
      added, ~init, ~f=((bindings, unbound, dirty), (name, _) as use) =>
      switch (Maps.StringMap.find(scope, name)) {
      | None => (bindings, Set.add(unbound, name), dirty)
      | Some(p) => (
          Maps.StringMap.set(bindings, ~key=name, ~data=clean(p)),
          unbound,
          equal_flag(p.flag, Dirty) ? [use, ...dirty] : dirty,
        )
      }
    );
  {
    scope,
    names,
    bindings,
    unbound,
    dirty,
  };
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

/* Check a path in the previous program against the current binding.
   Remember common prefixes: missing M.N.x can lead straight to checking
   M.N. The table lives for just this evaluation. */
type selections = {
  lookup: (Environment.t(Exp.t), Exp.t) => option((Id.t, string, Exp.t)),
  suffixes:
    ObjectTable.t(
      list(CoCtx.entry),
      (string, Exp.t, option(Id.Map.t(unit))),
    ),
  /* Names captured by any probe in a subtree, shared across dirty names
     and enclosing expressions during one evaluation. */
  captures: ObjectTable.t(MerkleSet.t((Id.t, Binding.s)), String.Set.t),
};

let selections = (): selections => {
  let table = ObjectTable.create();
  let rec lookup = (env, e) => {
    let e = Exp.strip_wrappers(e);
    switch (ObjectTable.find(table, e)) {
    | Some((scope, result)) when phys_equal(scope, env) => result
    | None
    | Some(_) =>
      let result = resolve(env, e);
      ObjectTable.set(table, e, (env, result));
      result;
    };
  }
  and resolve = (env, e: Exp.t) => {
    OptUtil.Syntax.(
      switch (e.term) {
      | Var(name) =>
        let+ value = Environment.lookup(env, name);
        (Exp.rep_id(e), name, value);
      | Dot(receiver, label) =>
        let* (id, name, value) = lookup(env, receiver);
        switch (Unboxing.select(value, label)) {
        | Selected(v) => Some((id, name, v))
        | Rows(_)
        | Unresolved => None
        };
      /* Only a variable followed by dots depends on lookup and selection
         alone. Other forms can require evaluation of the receiver. */
      | _ => None
      }
    );
  };
  {
    lookup,
    suffixes: ObjectTable.create(),
    captures: ObjectTable.create(),
  };
};

/* CoCtx.union shares the last list of uses. A let and its body can thus
   ask about the same suffix, even in different environments. Within this
   evaluation the previous entries are fixed and a direct path depends
   only on the value bound to its root. Remember both hits and misses
   under that name and value. Stop at the first changed use. */
let check_uses = (~select, ~env, ~name, ~check, uses) => {
  open OptUtil.Syntax;
  let* value = Environment.lookup(env, name);
  let rec walk = (pending, uses) =>
    switch (uses) {
    | [] => (pending, Some(Id.Map.empty))
    | [use, ...rest] =>
      switch (ObjectTable.find(select.suffixes, uses)) {
      | Some((x, v, result))
          when String.equal(x, name) && phys_equal(v, value) => (
          pending,
          result,
        )
      | None
      | Some(_) =>
        switch (check(use)) {
        | None => (pending, None)
        | Some(dot) => walk([(uses, dot), ...pending], rest)
        }
      }
    };
  let (pending, result) = walk([], uses);
  List.fold(
    pending,
    ~init=result,
    ~f=(tail, (uses, dot)) => {
      let result =
        Option.map(tail, ~f=ids => Id.Map.set(ids, ~key=dot, ~data=()));
      ObjectTable.set(select.suffixes, uses, (name, value, result));
      result;
    },
  );
};

/* Reject a changed read before comparing and copying the whole term.
   A names-only co-context has no witness for its reads. */
let unchanged_reads = (~select: selections, ~prev, ~env, dirty) => {
  open OptUtil.Syntax;
  let check = (name, use: CoCtx.entry) => {
    let* dot = use.selected_by;
    let* entry = Id.Map.find(prev.entries, dot);
    switch (entry.prev_program_term.term) {
    | Dot(_) =>
      let* (id, x, v) = select.lookup(env, entry.prev_program_term);
      Option.some_if(
        Id.equal(use.id, id)
        && String.equal(name, x)
        && phys_equal(v, entry.value),
        dot,
      );
    /* An edit can leave the id on another expression. Its old value
       says nothing about which member the dot selected. */
    | _ => None
    };
  };
  OptUtil.fold_left_opt(
    (ids, (name, uses)) =>
      switch (uses) {
      | [] => None
      | [use] =>
        let+ dot = check(name, use);
        Id.Map.set(ids, ~key=dot, ~data=());
      | [_, _, ..._] =>
        let+ dots =
          check_uses(~select, ~env, ~name, ~check=check(name), uses);
        Id.Map.merge_skewed(ids, dots, ~combine=(~key as _, (), ()) => ());
      },
    dirty,
    Id.Map.empty,
  );
};

let union_small_to_large = (a: String.Set.t, b: String.Set.t): String.Set.t =>
  if (Set.is_empty(a)) {
    b;
  } else if (Set.is_empty(b) || phys_equal(a, b)) {
    a;
  } else {
    let (small, large) = Set.length(a) <= Set.length(b) ? (a, b) : (b, a);
    Set.fold(small, ~init=large, ~f=Set.add);
  };

let captured_names = (~select: selections, probes) => {
  let remember = ObjectTable.find_or_add(select.captures);
  MerkleSet.fold_tree(
    ~remember,
    ~empty=String.Set.empty,
    ~leaf=
      ((_, bindings)) =>
        switch (bindings) {
        | [] => String.Set.empty
        | [b] => String.Set.singleton(b.name)
        | [_, _, ..._] =>
          List.fold(bindings, ~init=String.Set.empty, ~f=(acc, b: Binding.t) =>
            Set.add(acc, b.name)
          )
        },
    ~branch=union_small_to_large,
    probes,
  );
};

/* A probe on a receiver, or one that captures the binding, sees the whole value. */
let observes = (~select, dirty, probes: EvalInfo.probe_targets) =>
  switch (probes) {
  | ProbeAll(_) => true
  | ProbeTargets({ probe_ids }) =>
    let captured = captured_names(~select, probe_ids);
    !Set.is_empty(captured)
    && List.exists(dirty, ~f=((name, _)) => Set.mem(captured, name));
  };

/* Equal programs can have different ids. Require the checked dots to
   belong to this previous term and to be all it reads of the dirty
   bindings. Stop copying at their receivers. */
let checked_descendants = (~dirty, ~dots, ~prev, ~root_id, ~root, cache) =>
  switch (dirty) {
  | [] => Some(copy_descendant_entries(~root_id, ~root, ~prev, cache))
  | [_, ..._] =>
    let waiting = ref(dots);
    let without_dots = (continue, e: Exp.t): Exp.t =>
      switch (e.term) {
      | Dot(_) when Id.Map.mem(waiting^, Exp.rep_id(e)) =>
        waiting := Id.Map.remove(waiting^, Exp.rep_id(e));
        {
          ...e,
          term: EmptyHole,
        };
      | _ => continue(e) // Any other node can have a dot inside.
      };
    let rest = Exp.map_term(~f_exp=without_dots, root);
    let is_dirty_name =
      switch (dirty) {
      | [(name, _)] => String.equal(name)
      | []
      | [_, _, ..._] =>
        let names = String.Set.of_list(List.map(dirty, ~f=fst));
        Set.mem(names);
      };
    if (Id.Map.is_empty(waiting^)
        && !List.exists(Exp.free_vars(rest), ~f=is_dirty_name)) {
      let selected = e => Id.Map.mem(dots, Exp.rep_id(e));
      Some(
        copy_descendant_entries(~selected, ~root_id, ~root, ~prev, cache),
      );
    } else {
      None;
    };
  };

/* A dirty binding may be read only through selections. Each must have
   run in place and still select the very same value. The binding has
   already run, including whatever its members read. Normal selection
   sees the last export and can fail on an unfinished member. A closure
   includes its environment. Passing the binding itself (e.g. to a
   functor), capturing it in a probe, recording a theorem's environment,
   or deferring the read into a function body needs the whole binding.

   Under these conditions lookup and selection give the same input to
   the rest of the computation and have no observations of their own,
   so the result and samples can be replayed. The receiver may differ.
   Its entry must not be copied for the next edit. */
let reuse_check =
    (
      ~same: Equality.equality,
      ~prev: t('state),
      ~projected: projected,
      ~select,
      ~observes_env: 'state => bool,
      ~env,
      ~cache,
      ~program: EvalInfo.entry,
      ~ascribed: option(Typ.t),
      ~id: Id.t,
    )
    : option((entry('state), t('state))) => {
  open OptUtil.Syntax;

  let* () = Option.some_if(!is_empty(prev), ());
  let* entry = Id.Map.find(prev.entries, id);
  let dirty = projected.dirty;
  let* () =
    Option.some_if(!is_dirty(projected) || !observes_env(entry.state), ());
  let* dots = unchanged_reads(~select, ~prev, ~env, dirty);
  let* () =
    Option.some_if(
      !is_dirty(projected)
      || !observes(~select, dirty, program.probe_targets),
      (),
    );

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
      equal_reuse_map(
        ~same_typ=same.typ,
        entry.prev_reuse_map,
        projected.bindings,
      ),
      (),
    );
  let+ cache =
    checked_descendants(
      ~dots,
      ~dirty,
      ~prev,
      ~root_id=id,
      ~root=entry.prev_program_term,
      cache,
    );
  (entry, add_reused(id, entry, cache));
};
