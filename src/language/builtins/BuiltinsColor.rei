module Fresh = IdTagged.FreshGrammar;
module C = BuiltinsADT.Color;
let map_oklch:
  (((float, float, float)) => (float, float, Core.Float.t), C.t) => C.t;
let mix: (C.t, C.t, float) => C.t;
let builtins: list(BuiltinsUtil.fn);
