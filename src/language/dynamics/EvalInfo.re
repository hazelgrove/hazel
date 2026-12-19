open Util;

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({with_path: false}), sexp, yojson)]
type probe_targets =
  | ProbeAll(list(Id.t))
  | ProbeTargets(SubexpProbeTargets.t, list(Id.t));

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll(a), ProbeAll(b)) => List.equal(Id.equal, a, b)
  | (ProbeTargets(a, fa), ProbeTargets(b, fb)) =>
    SubexpProbeTargets.equal(a, b) && List.equal(Id.equal, fa, fb)
  | (ProbeAll(_), ProbeTargets(_))
  | (ProbeTargets(_), ProbeAll(_)) => false
  };

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  elab_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};

[@deriving (show({with_path: false}), sexp, yojson)]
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
    (~probe_all: bool, ~targets: Sample.targets, info_map: StaticsBase.Map.t)
    : t => {
  let full =
    Id.Map.fold(
      targets,
      ~init=[],
      ~f=(~key as id, ~data as spec: Sample.capture_spec, acc) =>
      spec.full ? [id, ...acc] : acc
    );
  /* a term holding a full-capture probe gets a witness of its own, so
     its samples are retaken rather than replayed with elided values */
  let witness = (pt: SubexpProbeTargets.t) =>
    probe_all
      ? ProbeAll(full)
      : ProbeTargets(
          pt,
          List.filter(full, ~f=id => MerkleSet.mem(id, pt.probe_ids)),
        );
  {
    statics:
      Id.Map.filter_map(info_map, ~f=info =>
        switch (info) {
        | Info.InfoExp({elab_term, co_ctx, probe_targets, _}) =>
          Some({
            elab_term,
            co_ctx,
            probe_targets: witness(probe_targets),
          })
        | InfoDrv(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoMPat(_)
        | Secondary(_) => None
        }
      ),
    targets,
  };
};
