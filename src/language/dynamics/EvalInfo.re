open Util;

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll(SubexpProbeTargets.t)
  | ProbeTargets(SubexpProbeTargets.t);

let equal_probe_targets = (a: probe_targets, b: probe_targets): bool =>
  switch (a, b) {
  | (ProbeAll(a), ProbeAll(b))
  | (ProbeTargets(a), ProbeTargets(b)) => SubexpProbeTargets.equal(a, b)
  | (ProbeAll(_), ProbeTargets(_))
  | (ProbeTargets(_), ProbeAll(_)) => false
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Id.Map.t(entry),
  targets: Sample.targets, /* IDs of expressions/patterns to sample */
  /* Capture only the predicate's free bindings, including functions. */
  [@default Id.Map.empty]
  failed_test_targets: Sample.targets,
};

let empty: t = {
  statics: Id.Map.empty,
  targets: Sample.no_targets,
  failed_test_targets: Sample.no_targets,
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
  let full =
    Id.Map.fold(
      targets,
      ~init=[],
      ~f=(~key as id, ~data as spec: Sample.capture_spec, acc) =>
      if (spec.full) {
        switch (Id.Map.find(info_map, id)) {
        | Some(Info.InfoExp({ program, _ })) => [
            (id, List.map(VarMap.to_list(program.co_ctx), ~f=fst)),
            ...acc,
          ]
        | _ => acc
        };
      } else {
        acc;
      }
    );
  let entry_of = ({ co_ctx, probe_targets, _ }: Info.program, program_term) => {
    program_term,
    co_ctx,
    probe_targets: {
      let probe_targets =
        List.fold(full, ~init=probe_targets, ~f=(pt, key) =>
          MerkleSet.mem(key, pt.probe_ids)
            ? SubexpProbeTargets.mark_full(pt) : pt
        );
      probe_all ? ProbeAll(probe_targets) : ProbeTargets(probe_targets);
    },
  };
  let with_inserted = ref([]);
  /* A ModuleStep runs just the remaining items. Share each suffix
     with the checked module, and its projected names with the preceding
     suffix. The caller adds back earlier exports, so only names read by
     the suffix matter. Keep the enclosing module's probes as a bound. */
  let suffixes = ref([]);
  let record_suffixes = (program, items) => {
    let names = CoCtx.program_names([]);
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
    failed_test_targets:
      Id.Map.fold(
        info_map, ~init=Sample.no_targets, ~f=(~key as _, ~data, acc) =>
        switch (data) {
        | Info.InfoExp({ elab_term, _ }) =>
          switch (elab_term.term) {
          | Test(predicate)
          | HintedTest(predicate, _) =>
            let id = Exp.rep_id(predicate);
            let spec: Sample.capture_spec = {
              refs: StaticsBase.Map.refs_in(info_map, id),
              full: true,
            };
            Id.Map.set(acc, ~key=id, ~data=spec);
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | LabelLit(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Let(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | FixF(_)
          | TyAlias(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Filter(_)
          | Closure(_)
          | Parens(_)
          | Projector(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => acc
          }
        | InfoDrv(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoLabel(_)
        | InfoMPat(_)
        | Secondary(_) => acc
        }
      ),
  };
};
