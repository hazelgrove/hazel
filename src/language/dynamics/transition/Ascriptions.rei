let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;

/* Whether a term has the form of a value, rather than one that is none yet,
   such as a call or a hole */
let has_value_form: DHExp.t => bool;
