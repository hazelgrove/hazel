module Fresh = IdTagged.FreshGrammar;
module C = BuiltinsADT.Color;
let map_oklch:
  (((float, float, float)) => (float, float, Core.Float.t), C.t) => C.t;
let mix: (C.t, C.t, float) => C.t;
/* Oklch lightness of a color; Transparent (alone or faded) is 0. */
let lightness: C.t => float;
let color_fn: BuiltinFun.color_fn => BuiltinsUtil.fn;
