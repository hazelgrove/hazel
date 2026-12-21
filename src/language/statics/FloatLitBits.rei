/* The float literals of a statics memo key (expected type, context
   bindings, expression), in a fixed traversal order that walks each shared
   environment node once (see FloatLitBits.re), so the cost is linear in the
   size of the key as a DAG rather than as a tree.

   `bits` is the `FloatUtil.bits` of each float literal reached; `envs` has
   one entry per environment node reached, recording whether it was walked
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

/* Whether any float literal reached is 0.0 or -0.0: the only literals that
   polymorphic compare takes as equal to one with other bits (NaNs it takes
   as equal too, and `FloatUtil.bits` takes them as one). So two keys equal
   under polymorphic compare, where one has no signed zero, have the same
   `bits`. */
let has_signed_zero: t => bool;
