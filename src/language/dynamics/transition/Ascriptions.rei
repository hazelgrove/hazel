let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;

/* The builtin context ascription types are resolved in; set once at load. */
let ctx_ref: ref(Ctx.t);
let set_ctx: Ctx.t => unit;

/* Whether [ty_rec], resolved in the context and unrolled, is consistent with
   [ty]. A self-loop has no unrolling and is consistent with nothing. */
let unrolled_consistent: (Ctx.t, Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;
