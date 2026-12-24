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
  elab_term: Exp.t,
  co_ctx: CoCtx.t,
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

/* A term's entry is found by the id of its elaboration too, which is what the
   program runs there. That is an id of its own where statics puts a cast
   around the term, as it does around a partial application. Else what is bound
   to it would count as new in each run. */
let with_elab_ids = (statics: Id.Map.t(entry)): Id.Map.t(entry) =>
  Id.Map.fold(
    statics,
    ~init=statics,
    ~f=(~key as _, ~data as entry, statics) => {
      let id = Exp.rep_id(entry.elab_term);
      Id.Map.mem(statics, id)
        ? statics : Id.Map.set(statics, ~key=id, ~data=entry);
    },
  );

let of_info_map =
    (~probe_all: bool, ~targets: Sample.targets, info_map: StaticsBase.Map.t)
    : t => {
  statics:
    Id.Map.filter_map(info_map, ~f=info =>
      switch (info) {
      | Info.InfoExp({ elab_term, co_ctx, probe_targets, _ }) =>
        Some({
          elab_term,
          co_ctx,
          probe_targets: probe_all ? ProbeAll : ProbeTargets(probe_targets),
        })
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => None
      }
    )
    |> with_elab_ids,
  targets,
};
