open Util;

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll
  | ProbeTargets(SubexpProbeTargets.t);

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll, ProbeAll) => true
  | (ProbeTargets(a), ProbeTargets(b)) => SubexpProbeTargets.equal(a, b)
  | (ProbeAll, ProbeTargets(_))
  | (ProbeTargets(_), ProbeAll) => false
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  /* The expression of the elaborated program at the id: the one evaluated
     there. Info's elab_term is another thing: what the rule for the
     expression made of it, before the ones around it label it, name it or
     put something else at its id. */
  program_term: Exp.t,
  /* The names program_term reads. Not Info's co_ctx, for the same reason. */
  free_vars: list(Var.t),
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

let of_info_map =
    (
      ~probe_all: bool,
      ~targets: Sample.targets,
      ~program: Exp.t,
      info_map: StaticsBase.Map.t,
    )
    : t => {
  /* None at an id that two different expressions share: no one term is
     evaluated there. */
  let entries: ref(Id.Map.t(option((Exp.t, String.Set.t, Info.exp)))) =
    ref(Id.Map.empty);
  Exp.iter_with_free_vars(
    program,
    ~f=(program_term, names) => {
      let id = Exp.rep_id(program_term);
      switch (StaticsBase.Map.lookup_exp(id, info_map)) {
      | None => ()
      | Some(info) =>
        let entry =
          switch (Id.Map.find(entries^, id)) {
          | None => Some((program_term, names, info))
          | Some(Some((other, _, _)) as entry)
              when Exp.fast_equal_with_annotations(other, program_term) => entry
          | Some(Some(_) | None) => None
          };
        entries := Id.Map.set(entries^, ~key=id, ~data=entry);
      };
    },
  );
  /* A probed expression can be missing from the program: relabeling a tuple
     gives its fields new ids. Terms are compared without their ids, so
     whether it is there has to be part of what is compared, or a result
     without its sample is reused where it is back. */
  let missing_targets =
    Id.Map.fold(
      targets,
      ~init=SubexpProbeTargets.empty,
      ~f=(~key as id, ~data as _, missing) => {
        let is_missing =
          Option.is_some(StaticsBase.Map.lookup_exp(id, info_map))
          && !Id.Map.mem(entries^, id);
        SubexpProbeTargets.add_self(~is_probed=is_missing, id, missing);
      },
    );
  {
    statics:
      Id.Map.filter_map(
        entries^,
        ~f=
          Option.map(~f=((program_term, names, info: Info.exp)) =>
            {
              program_term,
              free_vars: Set.to_list(names),
              probe_targets:
                probe_all
                  ? ProbeAll
                  : ProbeTargets(
                      SubexpProbeTargets.union_all([
                        missing_targets,
                        info.probe_targets,
                      ]),
                    ),
            }
          ),
      ),
    targets,
  };
};
