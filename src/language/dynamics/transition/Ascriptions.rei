let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* [ty] with its recursive structure exposed, as statics finds a sum
   (Typ.unfold_recursive); None for a self-loop. */
let unroll: Typ.t => option(Typ.t);

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;
