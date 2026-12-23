open Util;

/* The probe targets inside an expression of the program, itself included,
   each with what a sample there captures: what a reused result has samples
   of. With every probe on (settings.probe_all) these are nearly all its ids. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets = MerkleSet.t((Id.t, Sample.capture_spec));

let equal_probe_targets: (probe_targets, probe_targets) => bool = MerkleSet.equal;

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  /* The expression of the elaborated program at the id: the one evaluated
     there. Info's elab_term is another thing: what the rule for the
     expression made of it, before the ones around it label it, name it or
     put something else at its id. */
  program_term: Exp.t,
  /* The names program_term reads. Not Info's co_ctx, for the same reason. */
  free_vars: list(Var.t),
  /* The names explicit probes inside program_term capture from the
     environment, free in program_term. */
  probe_vars: list(Var.t),
  probe_targets,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Id.Map.t(entry),
  targets: Sample.targets /* IDs of expressions/patterns to sample */
};

let empty: t = {
  statics: Id.Map.empty,
  targets: Sample.no_targets,
};

let find_opt = (id: Id.t, map: t): option(entry) =>
  Id.Map.find(map.statics, id);

/* Observation and stream publication key only on PROPER program
 * structure — ids of the elaborated program the user wrote. Stepped
 * intermediates (administrative structure: Id.invalid temps, fresh ids
 * minted mid-evaluation) are never program nodes. */
let is_program_node = (id: Id.t, map: t): bool =>
  Id.Map.mem(map.statics, id);

/* Statics presence (not targets) is what enables incr-entry snapshots
 * and reuse_check hits. */
let has_statics = (map: t): bool => !Id.Map.is_empty(map.statics);

/* For callers (CLI, tests) that evaluate without statics. */
let of_targets = (targets: Sample.targets): t => {
  ...empty,
  targets,
};

/* The probe targets inside each expression of `program`, by its id, from the
   ids that `program` has. Not from the statics of what the user wrote: a probed
   expression can be missing here, as relabeling a tuple gives its fields new
   ids. Terms are compared without their ids, so this is what tells that one is
   back. None at an id that expressions with different targets share. */
let probe_targets_in =
    (~targets: Sample.targets, program: Exp.t)
    : Id.Map.t(option(probe_targets)) => {
  let found = ref(Id.Map.empty);
  /* The targets found so far in the term being walked. */
  let inside = ref(MerkleSet.empty);
  let walk = (id, continue, t) => {
    let outside = inside^;
    inside := MerkleSet.empty;
    let t = continue(t);
    switch (Id.Map.find(targets, id)) {
    | Some(spec) =>
      inside := MerkleSet.union(MerkleSet.singleton((id, spec)), inside^)
    | None => ()
    };
    let here = inside^;
    inside := MerkleSet.union(outside, here);
    (here, t);
  };
  let f_exp = (continue, e: Exp.t) => {
    let id = Exp.rep_id(e);
    let (here, e) = walk(id, continue, e);
    let data =
      switch (Id.Map.find(found^, id)) {
      | None => Some(here)
      | Some(Some(other)) when equal_probe_targets(other, here) =>
        Some(other)
      | Some(Some(_) | None) => None
      };
    found := Id.Map.set(found^, ~key=id, ~data);
    e;
  };
  let f_pat = (continue, p: Pat.t) =>
    snd(walk(Pat.rep_id(p), continue, p));
  ignore(Exp.map_term(~f_exp, ~f_pat, program));
  found^;
};

let of_info_map =
    (~targets: Sample.targets, ~program: Exp.t, info_map: StaticsBase.Map.t)
    : t => {
  /* None at an id that two different expressions share: no one term is
     evaluated there. */
  let terms: ref(Id.Map.t(option((Exp.t, String.Set.t, String.Set.t)))) =
    ref(Id.Map.empty);
  let extra_vars =
    Id.Map.is_empty(targets)
      ? None
      : Some(
          (e: Exp.t) =>
            switch (Id.Map.find(targets, Exp.rep_id(e))) {
            | Some(spec) => List.map(spec.refs, ~f=(b: Binding.t) => b.name)
            | None => []
            },
        );
  Exp.iter_with_free_vars(
    ~extra_vars?,
    program,
    ~f=(program_term, names, probe_names) => {
      let id = Exp.rep_id(program_term);
      if (Option.is_some(StaticsBase.Map.lookup_exp(id, info_map))) {
        let data =
          switch (Id.Map.find(terms^, id)) {
          | None => Some((program_term, names, probe_names))
          | Some(Some((other, _, other_probe_names)) as term)
              when
                Exp.fast_equal_with_annotations(other, program_term)
                && Set.equal(other_probe_names, probe_names) => term
          | Some(Some(_) | None) => None
          };
        terms := Id.Map.set(terms^, ~key=id, ~data);
      };
    },
  );
  /* [PERF] Mostly there are no probes, and so no second walk. */
  let probe_targets_at =
    if (Id.Map.is_empty(targets)) {
      _ => Some(MerkleSet.empty);
    } else {
      let found = probe_targets_in(~targets, program);
      id => Option.join(Id.Map.find(found, id));
    };
  {
    statics:
      Id.Map.filter_mapi(terms^, ~f=(~key as id, ~data as term) =>
        Option.map2(
          term,
          probe_targets_at(id),
          ~f=((program_term, names, probe_names), probe_targets) =>
          {
            program_term,
            free_vars: Set.to_list(names),
            probe_vars: Set.to_list(probe_names),
            probe_targets,
          }
        )
      ),
    targets,
  };
};
