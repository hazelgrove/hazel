let transition:
  (~recursive: bool=?, ~depth: int=?, DHExp.t) =>
  option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;

/* has_type: what each value is already known to have, by type hash. */
let forget_known_types: unit => unit;
let known_to_have: (DHExp.t, Typ.t) => bool;
let remember_has: (Obj.t, TypHash.t) => unit;
