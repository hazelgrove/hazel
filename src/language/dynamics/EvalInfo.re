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

/* The term with this id in `d`, after what statics puts around it: casts, and
   the fixpoint of a definition that has one. None if `d` is something else: the
   elaboration of `type T = Int in e` is that of `e`, whose entry is another. */
let rec casts_and_term = (id: Id.t, d: Exp.t): option(list(Exp.t)) =>
  Id.equal(Exp.rep_id(d), id)
    ? Some([d])
    : (
      switch (d.term) {
      | Asc(inner, _)
      | FixF(_, inner, _) =>
        casts_and_term(id, inner) |> Option.map(~f=List.cons(d))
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
      | TyAlias(_)
      | Use(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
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
      | Module(_)
      | ModuleExp(_) => None
      }
    );

/* What the program runs at the id of a term is that term, without the casts
   that its elab_term has around it. Each of those has an id of its own, and
   its entry there. Else what is bound to a partial application, which has a
   cast around it, would count as new in each run. */
let with_casts = (statics: Id.Map.t(entry)): Id.Map.t(entry) =>
  Id.Map.fold(statics, ~init=statics, ~f=(~key, ~data as entry, statics) =>
    switch (casts_and_term(key, entry.elab_term)) {
    | None
    | Some([_]) => statics
    | Some(terms) =>
      List.fold(
        terms,
        ~init=statics,
        ~f=(statics, elab_term) => {
          let id = Exp.rep_id(elab_term);
          Id.equal(id, key) || !Id.Map.mem(statics, id)
            ? Id.Map.set(
                statics,
                ~key=id,
                ~data={
                  ...entry,
                  elab_term,
                },
              )
            : statics;
        },
      )
    }
  );

let of_info_map =
    (~probe_all: bool, ~targets: Sample.targets, info_map: StaticsBase.Map.t)
    : t => {
  statics:
    Id.Map.filter_map(info_map, ~f=info =>
      switch (info) {
      | Info.InfoExp({ elab_term, elab_in_program, co_ctx, probe_targets, _ }) =>
        Some({
          elab_term: Option.value(elab_in_program, ~default=elab_term),
          co_ctx,
          probe_targets:
            probe_all
              ? ProbeAll(probe_targets) : ProbeTargets(probe_targets),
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
