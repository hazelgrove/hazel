/* Sets the builtin context compact type references resolve in, and clears
   the memos that depend on it. Evaluator calls it once at load time. */
let set_ctx: Ctx.t => unit;

let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* Whether [ty_rec], resolved and unrolled, is consistent with [ty]. A
   self-loop has no unrolling and is consistent with nothing. */
let known_to_have: (DHExp.t, Typ.t) => bool;
let unrolled_consistent: (Ctx.t, Typ.t, Typ.t) => bool;
/* [compute ()], remembered by the two types' Merkle hashes. */
let consistent_by_hash: (Typ.t, Typ.t, unit => bool) => bool;
