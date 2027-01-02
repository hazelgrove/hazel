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
/* The bindings at an expression, and how they came about. `bind` is the
   scope inside a pattern that makes the given bindings. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type scope = {
  bindings: reuse_map,
  depth: int,
  has_dirty: bool,
  binder: option(binder),
}
and binder = {
  added: reuse_map,
  around: scope,
};
let empty_scope: scope;
let bind: (reuse_map, scope) => scope;
[@deriving (show({ with_path: false }), sexp, yojson)]
type dependencies = {
  scope,
  names: CoCtx.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry('state) = {
  prev_program_term: Exp.t,
  /* The type of the ascription that was pushed into the expression, if one
     was. That rebuilds it under its own id (Ascriptions), so the result
     depends on the type, which prev_program_term does not show. */
  prev_ascribed: option(Typ.t),
  prev_dependencies: dependencies,
  prev_probe_targets: EvalInfo.probe_targets,
  value: DHExp.t,
  state: 'state,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('state) = {
  entries: Util.Id.Map.t(entry('state)),
  /* The expressions whose entries that evaluation took from the cache before
     it instead of evaluating them. What is inside one of them is not named
     here, though its own entry is kept. */
  reused: Util.Id.Map.t(unit),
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
let is_empty: t('state) => bool;
let outbox_is_empty: outbox('state) => bool;
let add_entry: (Util.Id.t, entry('state), t('state)) => t('state);
let add_outbox_entry:
  (Util.Id.t, entry('state), outbox('state)) => outbox('state);
let add_outbox_reused:
  (Util.Id.t, entry('state), outbox('state)) => outbox('state);
let set_outbox_current:
  (~id: Util.Id.t, ~state: 'state, outbox('state)) => outbox('state);
let add_stream: (t('state), t('state)) => t('state);
let merge_outbox: (outbox('state), outbox('state)) => outbox('state);
/* Add an entry reused in `scope`, and those of all in it, from `prev`,
   returning the rebased root entry alongside the updated cache. */
let keep_entries:
  (
    ~id: Util.Id.t,
    ~scope: scope,
    ~prev: t('state),
    entry('state),
    t('state)
  ) =>
  (entry('state), t('state));
let visible_ids: (~finished: t('state), t('state)) => list(Util.Id.t);
let frozen_ids: t('state) => list(Util.Id.t);
/* Whether two reuse maps bind the same names in the same way. */
let equal_reuse_map:
  (~same_typ: (Typ.t, Typ.t) => bool, reuse_map, reuse_map) => bool;
let clean_reuse_map_of_env: Environment.t(Exp.t) => scope;
let pat_provenance: (~source_id: Util.Id.t, ~flag: flag, Pat.t) => reuse_map;
let update_maps_after_binding:
  (~rhs_reused: bool, ~source_id: Util.Id.t, Pat.t, ~reuse_map: scope) => scope;
/* Keep just what the next evaluation needs, without walking the names. */
let remember_dependencies: dependencies => dependencies;
/* A name read whose binding has another source or path than before, or is
   dirty in the current scope. None if the dependencies still hold. */
let changed_dependency:
  (~same_typ: (Typ.t, Typ.t) => bool, dependencies, dependencies) =>
  option(string);

/* What the checks of one evaluation tell each other, so that a chain of
   lets is not searched at each of them for the same changed binding. */
type stale;
let nothing_stale: unit => stale;

/* The previous run's entry for an expression, if it still holds. `program` is
   what the program has there now, and `ascribed` the type of the ascription
   pushed into it, if one was. `same` says whether terms are what they were. The
   program at an expression has in it that at each expression inside, all asked
   about on the way to an edit, and the type of a variable is asked about at
   each read. So `same` is Equality.syntactic_with_annotations_remembering, one
   for each evaluation.

   To be asked only of an expression evaluated in its place
   (Transition.stays_in_place): what is checked is the program there, so an
   entry must not depend on anything else, such as an argument. Evaluator
   (`in_place`) keeps to that: elsewhere no entry is recorded or reused, and
   the reuse map is not kept up. And the term that is checked at an id is the
   one evaluated there, with the names that one depends on: EvalInfo takes both
   from the Info at the id, where statics keeps to that (Statics.in_program). */
let reuse_check:
  (
    ~same: Equality.equality,
    ~stale: stale,
    ~prev: t('state),
    ~scope: scope,
    ~eval_info: EvalInfo.t,
    ~program: EvalInfo.entry,
    ~ascribed: option(Typ.t),
    ~id: Util.Id.t
  ) =>
  option(entry('state));
