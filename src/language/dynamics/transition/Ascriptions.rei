let drop_explicit_nonlabel:
  list(TupleEntry.t(DHExp.t)) => option(list(TupleEntry.t(DHExp.t)));
let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;
/* The argument of a call of `fn` that is stuck, cast to the type that `fn` takes
   if that shows, or gives, the labels it asks for */
let cast_to_labels: (~fn: DHExp.t, DHExp.t) => option(DHExp.t);

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;
