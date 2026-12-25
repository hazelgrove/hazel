[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | TupleIndex(int, int)
  | ListIndex(int, int)
  | ConsHead
  | ConsTail
  | ConstructorArg(string)
  | TupleLabel(Label.status)
  /* A value takes the type it is ascribed (Ascriptions). */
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
  prev_program_term: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_program_term does not show. */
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
let equal_provenance:
  (~same_typ: (Typ.t, Typ.t) => bool=?, provenance, provenance) => bool;
let make_clean: reuse_map => reuse_map;
/* Whether an entry's reuse map, given first, is the one there is now.
   ~same_typ compares the types of variables: by default,
   Exp.fast_equal_typ_with_annotations; reuse_check gives one that remembers. */
let equal_reuse_map:
  (~same_typ: (Typ.t, Typ.t) => bool=?, reuse_map, reuse_map) => bool;
let restrict_to_vars: (reuse_map, list(Var.t)) => reuse_map;
let clean_reuse_map_of_env: Environment.t(Exp.t) => reuse_map;
let pat_provenance: (~source_id: Util.Id.t, ~flag: flag, Pat.t) => reuse_map;
let update_maps_after_binding:
  (~rhs_reused: bool, ~source_id: Util.Id.t, Pat.t, ~reuse_map: reuse_map) =>
  reuse_map;
/* Whether a term of the elaborated program is what it was. The program contains
   every expression in it, and on the way to an edit each of them is asked
   about, so what was compared for one is remembered for those inside it. And
   the type of a variable is asked about at every read of it. */
type same_program_term = {
  exp: (Exp.t, Exp.t) => bool,
  typ: (Typ.t, Typ.t) => bool,
};

/* A new one, that remembers nothing yet: for one evaluation and the reuse pass
   before it. */
let same_program_term: unit => same_program_term;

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
    ~same_program_term: same_program_term,
    ~prev: t('state),
    ~reuse_map: reuse_map,
    ~eval_info: EvalInfo.t,
    ~ascribed: option(Typ.t),
    ~id: Util.Id.t
  ) =>
  option(entry('state));
