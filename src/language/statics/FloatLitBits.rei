/* The `FloatUtil.bits` of every float literal in a statics memo key
   (expected type, context bindings, expression), in a fixed traversal order.
   Two keys equal under polymorphic compare have the same shape, so they get
   lists of equal length that differ exactly where a float literal differs in
   identity, i.e. 0.0 vs -0.0 (polymorphic compare already tells apart other
   floats, and, like `FloatUtil.same`, takes every NaN as one). */
let of_key:
  (~ana: TermBase.typ_t, ~ctx: Ctx.t, TermBase.exp_t) => list(int64);
