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
  /* The names that what is recorded for program_term depends on: those it
     reads, and those that the probes inside capture. Probes take theirs from
     the co_ctx of what the user wrote, which has names that program_term
     does not: a module used only for a type of it, say. */
  names: list(Var.t),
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
   ids that `program` has. Not from the statics of what the user wrote, which
   also has what elaboration leaves out. Terms are compared without their ids,
   so this is what tells that another expression is probed. None at an id that
   expressions with different targets share. */
let probe_targets_in =
    (~targets: Sample.targets, program: Exp.t)
    : Id.Map.t(option(probe_targets)) => {
  let found = ref(Id.Map.empty);
  /* The targets found so far in the term being walked. */
  let inside = ref(MerkleSet.empty);
  let enter = _ => {
    let outside = inside^;
    inside := MerkleSet.empty;
    outside;
  };
  let leave = (id, outside) => {
    switch (Id.Map.find(targets, id)) {
    | Some(spec) =>
      inside := MerkleSet.union(MerkleSet.singleton((id, spec)), inside^)
    | None => ()
    };
    let here = inside^;
    inside := MerkleSet.union(outside, here);
    here;
  };
  let leave_exp = (e: Exp.t, outside) => {
    let id = Exp.rep_id(e);
    let here = leave(id, outside);
    let data =
      switch (Id.Map.find(found^, id)) {
      | None => Some(here)
      | Some(Some(other)) when equal_probe_targets(other, here) =>
        Some(other)
      | Some(Some(_) | None) => None
      };
    found := Id.Map.set(found^, ~key=id, ~data);
  };
  let f_pat = (continue, p: Pat.t) => {
    let outside = enter(p);
    let p = continue(p);
    ignore(leave(Pat.rep_id(p), outside));
    p;
  };
  let rec f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | Let(_) =>
      TermBase.walk_lets(
        ~enter,
        ~last=e => ignore(f_exp(continue, e)),
        ~after_body=
          (p, def) => {
            ignore(Exp.map_term(~f_exp, ~f_pat, def));
            ignore(Pat.map_term(~f_exp, ~f_pat, p));
          },
        ~leave=leave_exp,
        e,
      );
      e;
    | _ =>
      let outside = enter(e);
      ignore(continue(e));
      leave_exp(e, outside);
      e;
    };
  ignore(Exp.map_term(~f_exp, ~f_pat, program));
  found^;
};

let of_info_map =
    (~targets: Sample.targets, ~program: Exp.t, info_map: StaticsBase.Map.t)
    : t => {
  /* None at an id that two different expressions share: no one term is
     evaluated there. */
  let terms: ref(Id.Map.t(option((Exp.t, String.Set.t)))) =
    ref(Id.Map.empty);
  let captured = (e: Exp.t): list(Var.t) =>
    switch (Id.Map.find(targets, Exp.rep_id(e))) {
    | Some({ refs }) => List.map(refs, ~f=(b: Binding.t) => b.name)
    | None => []
    };
  Exp.iter_with_free_vars(
    ~also_reads=captured,
    program,
    ~f=(program_term, names) => {
      let id = Exp.rep_id(program_term);
      if (Option.is_some(StaticsBase.Map.lookup_exp(id, info_map))) {
        let data =
          switch (Id.Map.find(terms^, id)) {
          | None => Some((program_term, names))
          | Some(Some((other, _)) as term)
              when Exp.fast_equal_with_annotations(other, program_term) => term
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
          ~f=((program_term, names), probe_targets) =>
          {
            program_term,
            names: Set.to_list(names),
            probe_targets,
          }
        )
      ),
    targets,
  };
};
