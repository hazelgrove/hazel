[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(Label.status)
  /* A value takes the type it is ascribed (Ascriptions). A reference, so that
     types found equal can become one object (equal_reuse_map). */
  | Ascribed(ref(Typ.t));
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
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_elab does not show. */
  prev_ascribed: option(Typ.t),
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
/* Whether an entry's reuse map, given first, is the one there is now. Types
   of the second that are equal to the entry's are replaced by those, so that
   comparing them again costs nothing. */
let equal_reuse_map: (reuse_map, reuse_map) => bool;
let restrict_to_vars: (reuse_map, list(Var.t)) => reuse_map;
let clean_reuse_map_of_env: Environment.t(Exp.t) => reuse_map;
let pat_provenance: (~source_id: Util.Id.t, ~flag: flag, Pat.t) => reuse_map;
let update_maps_after_binding:
  (~rhs_reused: bool, ~source_id: Util.Id.t, Pat.t, ~reuse_map: reuse_map) =>
  reuse_map;
/* Whether an expression's elaboration is what it was. The elaboration of a
   program contains that of every expression in it, and on the way to an edit
   each of them is asked about, so what was compared for one is remembered for
   those inside it. */
type same_elab = (Exp.t, Exp.t) => bool;

/* A new one, that remembers nothing yet: for one evaluation and the reuse pass
   before it. */
type reuse_check_variant =
  | Plain
  | Remembering
  | Hashed
  | Hash_then_remembering
  | Hashed_per_evaluation;
let same_elab_of: reuse_check_variant => same_elab;
let reuse_check_variant: reuse_check_variant;
let same_elab: unit => same_elab;

/* The previous run's entry for an expression, if it still holds. `ascribed` is
   the type of the ascription pushed into it, if one was. To be asked
   only of an expression evaluated in its place (Transition.stays_in_place):
   what is checked is the program there, so an entry must not depend on
   anything else, such as an argument. Evaluator (`in_place`) and ReusePass
   keep to that: elsewhere no entry is recorded or reused, and the reuse map
   is not kept up. And the term that is checked at an id is the one evaluated
   there, with the names that one depends on: EvalInfo takes both from the
   elaborated program. */
let reuse_check:
  (
    ~same_elab: same_elab,
    ~prev: t('state),
    ~reuse_map: reuse_map,
    ~eval_info: EvalInfo.t,
    ~ascribed: option(Typ.t),
    ~id: Util.Id.t
  ) =>
  option(entry('state));
