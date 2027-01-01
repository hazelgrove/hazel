open Util;

/* Reuse observations only with the same sites and the same captures.
   A stepper needs the functions that an ordinary value can omit. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type probe_targets =
  | ProbeAll(SubexpProbeTargets.t)
  | ProbeTargets(SubexpProbeTargets.t)
  | Stepping(bool, SubexpProbeTargets.t, list(Util.Id.t));

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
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

/* Observation and stream publication key only on PROPER program
 * structure — ids of the elaborated program the user wrote. Stepped
 * intermediates (administrative structure: Id.invalid temps, fresh ids
 * minted mid-evaluation) have no entry. */
let find_opt = (id: Id.t, map: t): option(entry) =>
  Id.Map.find(map.statics, id);

/* Statics presence (not targets) is what enables incr-entry snapshots
 * and reuse_check hits. */
let has_statics = (map: t): bool => !Id.Map.is_empty(map.statics);

/* For callers (CLI, tests) that evaluate without statics. */
let of_targets = (targets: Sample.targets): t => {
  ...empty,
  targets,
};

/* Copies what statics says of the program (Info.program). */
let of_info_map =
    (~probe_all: bool, ~targets: Sample.targets, info_map: StaticsBase.Map.t)
    : t => {
  /* Retake only the stepped site and enclosing expressions, including
     implicit type abstractions and casts. */
  let full =
    Id.Map.fold(
      targets,
      ~init=Id.Map.empty,
      ~f=(~key as id, ~data as spec: Sample.capture_spec, acc) =>
      switch (spec.full, Id.Map.find(info_map, id)) {
      | (true, Some(info)) =>
        List.fold(
          [id, ...Info.all_ancestors_of(info)], ~init=acc, ~f=(acc, key) =>
          Id.Map.add_multi(acc, ~key, ~data=id)
        )
      | _ => acc
      }
    );
  /* A cast or fixpoint wrapped around the expression has a fresh id.
     Its cache entry depends on exactly the sites of the wrapped program. */
  let entry_of = (program: Info.program, program_term) => {
    program_term,
    co_ctx: program.co_ctx,
    /* These keys travel back in every worker answer. Only an entry
       around a stepped site needs extra information. */
    probe_targets:
      switch (Id.Map.find(full, Exp.rep_id(program.program_term))) {
      | Some(ids) => Stepping(probe_all, program.probe_targets, ids)
      | None =>
        probe_all
          ? ProbeAll(program.probe_targets)
          : ProbeTargets(program.probe_targets)
      },
  };
  let with_inserted = ref([]);
  /* A ModuleStep runs just the remaining items. Share each suffix
     with the checked module, and its projected names with the preceding
     suffix. The caller adds back earlier exports, so only names read by
     the suffix matter. Keep the enclosing module's probes as a bound. */
  let suffixes = ref([]);
  let record_suffixes = (program, items) => {
    let names = CoCtx.program_names(CoCtx.empty);
    let rec go = items =>
      switch (items) {
      | [] => ()
      | [item, ...rest] =>
        switch (StaticsBase.Map.lookup(Mod.rep_id(item), info_map)) {
        | Some(InfoMod({ co_ctx, _ })) =>
          let entry = entry_of(program, Mod.suffix(items));
          suffixes :=
            [
              {
                ...entry,
                co_ctx: names(co_ctx),
              },
              ...suffixes^,
            ];
        /* A bare expression item has only the expression's info. */
        | _ => ()
        };
        go(rest);
      };
    go(items);
  };
  let statics =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | Info.InfoExp({ program, _ }) =>
        /* The module has an entry at each separator too. Keep them all,
           but the remaining items belong to the same module at each id. */
        switch (program.program_term.term) {
        | Module([_, ...rest]) when Id.equal(id, Info.id_of(info)) =>
          record_suffixes(program, rest)
        | _ => ()
        };
        if (!List.is_empty(program.inserted)) {
          with_inserted := [program, ...with_inserted^];
        };
        Some(entry_of(program, program.program_term));
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | InfoHyp(_)
      | Secondary(_) => None
      }
    );
  let statics =
    List.fold(suffixes^, ~init=statics, ~f=(statics, entry) =>
      Id.Map.set(statics, ~key=Exp.rep_id(entry.program_term), ~data=entry)
    );
  let statics =
    List.fold(with_inserted^, ~init=statics, ~f=(statics, program) =>
      List.fold(program.inserted, ~init=statics, ~f=(statics, e) =>
        Id.Map.set(statics, ~key=Exp.rep_id(e), ~data=entry_of(program, e))
      )
    );
  {
    /* All temporary terms share Id.invalid, so with an entry there the cache
       would answer for any of them. A `case` without rules does not have that
       id (MakeTerm.re). */
    statics: Id.Map.remove(statics, Id.invalid),
    targets,
  };
};
