let unchanged: (list(DHExp.t), list(DHExp.t)) => bool;
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;
