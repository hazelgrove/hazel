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

/* A cast that statics puts around a term is a part of the term's elaboration,
   as the one around a partial application is. It is what the program runs
   there, and has an id of its own, so the term's entry is found by that too.
   Else what is bound to it would count as new in each run. */
let with_casts = (statics: Id.Map.t(entry)): Id.Map.t(entry) =>
  Id.Map.fold(statics, ~init=statics, ~f=(~key as _, ~data as entry, statics) =>
    switch (entry.elab_term) {
    | { term: Asc(_), _ } as cast
        when !Id.Map.mem(statics, Exp.rep_id(cast)) =>
      Id.Map.set(statics, ~key=Exp.rep_id(cast), ~data=entry)
    /* any other elaboration has the term's own id */
    | _ => statics
    }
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
    |> with_casts,
  targets,
};
