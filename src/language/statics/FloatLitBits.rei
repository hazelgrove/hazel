/* The float literals of a statics memo key (expected type, context
   bindings, expression), in a fixed traversal order that walks each shared
   environment node once (see FloatLitBits.re), so the cost is linear in the
   size of the key as a DAG rather than as a tree.

   `bits` is the `FloatUtil.bits` of each float literal reached; `envs` has
   one entry per environment, type with terms or Known part reached,
   recording whether it was walked
   there or had already been walked. Two keys equal under polymorphic
   compare and with equal `envs` take the same path, so they get `bits` of
   equal length that differ exactly where a float literal differs in
   identity, i.e. 0.0 vs -0.0 (polymorphic compare already tells apart
   other floats, and, like `FloatUtil.same`, takes every NaN as one). Keys
   that differ only in how they share environments may get different
   `envs`: a spurious cache miss, never a wrong hit. */
type t = {
  bits: list(int64),
  envs: list(int),
};

let of_key: (~ana: TermBase.typ_t, ~ctx: Ctx.t, TermBase.exp_t) => t;

/* Whether any float literal reached is 0.0 or -0.0. Keys equal under
   polymorphic compare agree on the presence of zero, even when its sign
   differs. Sharing closure environments differently can change how often
   a literal is collected, so even zero-free keys may have different
   `bits` lists. */
let has_signed_zero: t => bool;

/* Exact annotated keys, including the sign of zero in subterms and paths. */
let same_type: (TermBase.typ_t, TermBase.typ_t) => bool;
let same_entry: (Ctx.entry, Ctx.entry) => bool;
let same_pat: (TermBase.pat_t, TermBase.pat_t) => bool;
let same_tpat: (TermBase.tpat_t, TermBase.tpat_t) => bool;
let same_exp: (TermBase.exp_t, TermBase.exp_t) => bool;
