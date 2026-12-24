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
  /* A value takes the type it is ascribed (Ascriptions). Once the type is
     found equal to a previous run's, that one replaces it (equal_projection). */
  | Ascribed(ref(Typ.t));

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
  prev_elab: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_elab does not show. */
  prev_ascribed: option(Typ.t),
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

/* An entry of `stream` replaces one of `incr`. Merged from the smaller side:
   the evaluator and ReusePass do this at every level of a program, where an
   entry would otherwise be added again at each level it is nested. */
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

/* Whether a projection of an entry's reuse map is the one there is now.
 *
 * A type is compared as those in the program are: a result shows it as it is
 * written, so types of one meaning are not enough.
 *
 * [PERF] Every read of a variable asks this of its type, so equal types
 * become one object: the type there is now gives way to the entry's. The
 * other reads then see that it is the same object, and so do those of the
 * next run, whose entries record it. So a binding's type is compared in full
 * once in each pass, however many expressions read the variable. */
let equal_projection = (previous: projection, now: projection): bool =>
  switch (previous, now) {
  | (TupleIndex(n1, i1), TupleIndex(n2, i2))
  | (ListIndex(n1, i1), ListIndex(n2, i2)) => n1 == n2 && i1 == i2
  | (ConsHead, ConsHead)
  | (ConsTail, ConsTail) => true
  | (ConstructorArg(c1), ConstructorArg(c2)) => String.equal(c1, c2)
  | (TupleLabel(l1), TupleLabel(l2)) => Label.equal_status(l1, l2)
  | (Ascribed(t1), Ascribed(t2)) =>
    phys_equal(t1^, t2^)
    || Exp.fast_equal_typ_with_annotations(t1^, t2^)
    && {
      t2 := t1^;
      true;
    }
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

let equal_provenance = (a: provenance, b: provenance): bool =>
  Id.equal(a.source, b.source)
  && equal_flag(a.flag, b.flag)
  && List.equal(equal_projection, a.path, b.path);

let make_clean = (reuse_map: reuse_map): reuse_map =>
  Maps.StringMap.map(reuse_map, ~f=(prov: provenance) =>
    {
      ...prov,
      flag: Clean,
    }
  );

let equal_reuse_map = (a: reuse_map, b: reuse_map): bool =>
  Maps.StringMap.equal(equal_provenance, a, b);

/* The map for these names only. Where an expression is evaluated in its place,
 * the map has the names that the environment has: it starts with those, and
 * each step that binds a name there records its pattern (RecordPatMatch). So a
 * name missing here is not bound, and an entry holds only while that stays so:
 * equal_reuse_map tells a missing name from one that is there. Such names are
 * variables that nothing binds, `$e` and `$v` in the pattern of a filter, and
 * names from the co_ctx that a probe captures: `$hole`, or that of a recursive
 * definition at the definition itself. */
let restrict_to_vars = (reuse_map: reuse_map, vars: list(Var.t)): reuse_map =>
  List.fold_left(
    ~f=
      (projected, name) =>
        switch (Maps.StringMap.find(reuse_map, name)) {
        | Some(prov) => Maps.StringMap.set(projected, ~key=name, ~data=prov)
        | None => projected
        },
    ~init=empty_reuse_map,
    vars,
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
    | Asc(p, t) => go([Ascribed(ref(t)), ...path], p)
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

type same_elab = (Exp.t, Exp.t) => bool;

/* For measuring: which comparison the reuse check makes, by the environment
   variable HAZEL_REUSE_CHECK. */
type reuse_check_variant =
  /* before #3385 and #2673 */
  | Plain
  /* #3385 */
  | Remembering
  /* #2673: the hash, and pairs remembered as long as the program runs */
  | Hashed
  /* the hash, then #3385's memory */
  | Hash_then_remembering
  /* #2673, with its pairs remembered for one evaluation */
  | Hashed_per_evaluation;

let same_elab_of = (variant: reuse_check_variant): same_elab =>
  switch (variant) {
  | Plain => Exp.fast_equal_with_annotations
  | Remembering => Exp.fast_equal_with_annotations_remembering()
  | Hashed => Exp.fast_equal_hashed_with_annotations
  | Hash_then_remembering =>
    let remembering = Exp.fast_equal_with_annotations_remembering();
    ((a, b) => Util.ValueHash.same(a, b) || remembering(a, b));
  | Hashed_per_evaluation => Exp.hashed()
  };

let reuse_check_variant: reuse_check_variant =
  switch (Stdlib.Sys.getenv_opt("HAZEL_REUSE_CHECK")) {
  | Some("plain") => Plain
  | Some("hashed") => Hashed
  | Some("hash-then-remembering") => Hash_then_remembering
  | Some("hashed-per-evaluation") => Hashed_per_evaluation
  | Some("remembering")
  | None => Remembering
  | Some(other) => failwith("HAZEL_REUSE_CHECK: " ++ other)
  };

let same_elab = (): same_elab => same_elab_of(reuse_check_variant);

let reuse_check =
    (
      ~same_elab: same_elab,
      ~prev: t('state),
      ~reuse_map: reuse_map,
      ~eval_info: EvalInfo.t,
      ~ascribed: option(Typ.t),
      ~id: Id.t,
    )
    : option(entry('state)) => {
  open OptUtil.Syntax;

  let* () = Option.some_if(!is_empty(prev), ());
  let* entry = Id.Map.find(prev.entries, id);
  let* info = EvalInfo.find_opt(id, eval_info);

  let* () =
    Option.some_if(
      equal_reuse_map(
        entry.prev_reuse_map,
        restrict_to_vars(reuse_map, info.names),
      ),
      (),
    );

  let* () =
    Option.some_if(same_elab(entry.prev_elab, info.program_term), ());

  let* () =
    Option.some_if(
      Option.equal(
        Exp.fast_equal_typ_with_annotations,
        entry.prev_ascribed,
        ascribed,
      ),
      (),
    );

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
