open Util;

/* Witness for incremental-eval cache invalidation when probing changes.
 * `ProbeAll` means every probeable subexpression is targeted (settings.probe_all). */
[@deriving (show({with_path: false}), sexp, yojson)]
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

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  elab_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};

[@deriving (show({with_path: false}), sexp, yojson)]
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
    if (List.exists(full, ~f=id => MerkleSet.mem(id, pt.probe_ids))) {
      ProbeTargets(SubexpProbeTargets.mark_full(pt));
    } else {
      probe_all ? ProbeAll : ProbeTargets(pt);
    };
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
    failed_test_targets:
      Id.Map.fold(
        info_map, ~init=Sample.no_targets, ~f=(~key as _, ~data, acc) =>
        switch (data) {
        | Info.InfoExp({elab_term, _}) =>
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
          | Label(_)
          | ExplicitNonlabel
          | TupLabel(_)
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
        | InfoMPat(_)
        | Secondary(_) => acc
        }
      ),
  };
};
