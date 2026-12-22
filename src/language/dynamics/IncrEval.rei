[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(option(string))
  /* The binding went through `p : ty`; the ascription changes the bound
     value, so the type is part of the provenance. */
  | Ascribed(Typ.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type flag =
  | Clean
  | Dirty;
[@deriving (show({ with_path: false }), sexp, yojson)]
type provenance = {
  source: Util.Id.t,
  path: list(projection),
  flag,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type reuse_map = Util.Maps.StringMap.t(provenance);
let empty_reuse_map: reuse_map;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry('state) = {
  prev_elab: Exp.t,
  prev_reuse_map: reuse_map,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('state) = {
  entries: Util.Id.Map.t(entry('state)),
  steps: int,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type current('state) = {
  id: Util.Id.t,
  state: 'state,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type outbox('state) = {
  completed: t('state),
  current: option(current('state)),
};
let empty: t('state);
let empty_outbox: outbox('state);
let outbox_of_completed: t('state) => outbox('state);
let is_empty: t('state) => bool;
let outbox_is_empty: outbox('state) => bool;
let add_entry: (Util.Id.t, entry('state), t('state)) => t('state);
let add_outbox_entry:
  (Util.Id.t, entry('state), outbox('state)) => outbox('state);
let set_outbox_current:
  (~id: Util.Id.t, ~state: 'state, outbox('state)) => outbox('state);
let add_stream: (t('state), t('state)) => t('state);
let merge_outbox: (outbox('state), outbox('state)) => outbox('state);
let copy_descendant_entries:
  (~root_id: Util.Id.t, ~root: Exp.t, ~prev: t('state), t('state)) =>
  t('state);
let visible_ids: t('state) => list(Util.Id.t);
let frozen_ids: (~incr: t('state)) => list(Util.Id.t);
let equal_provenance: (provenance, provenance) => bool;
let make_clean: reuse_map => reuse_map;
let equal_reuse_map: (reuse_map, reuse_map) => bool;
let restrict_to_co_ctx: (reuse_map, CoCtx.t) => reuse_map;
let clean_reuse_map_of_env: Environment.t(Exp.t) => reuse_map;
let pat_provenance: (~source_id: Util.Id.t, ~flag: flag, Pat.t) => reuse_map;
let update_maps_after_binding:
  (~rhs_reused: bool, ~source_id: Util.Id.t, Pat.t, ~reuse_map: reuse_map) =>
  reuse_map;
/* The incremental cache works only outside calls: no entry is recorded,
   reused, or used to update the reuse map inside a function call. Every
   site that depends on this rule asks this predicate (reuse_check below;
   Evaluator's eval_1 for body_reuse_map, eval_4_reuse's shortcut and
   eval_5_state_merge's isolated state for entries to record and replay),
   so changing the rule here changes it everywhere. */
let caches_here: CallStack.t => bool;
let reuse_check:
  (
    ~call_stack: CallStack.t,
    ~prev: t('state),
    ~reuse_map: reuse_map,
    ~eval_info: EvalInfo.t,
    ~id: Util.Id.t
  ) =>
  option(entry('state));

/* Whether a co_ctx name is one evaluation depends on: `$hole` is a
   statics-only sentinel for unused-variable warnings. */
let is_runtime_dependency: string => bool;
