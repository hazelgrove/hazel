let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;

/* Whether a value of unknown type is lifted into the one-field record
   `(l=...)` when a cast to it, or a pattern for it, meets the value. */
let lifts_into: (LabeledTuple.label, DHExp.t) => bool;
