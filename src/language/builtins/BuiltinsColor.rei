module Fresh = IdTagged.FreshGrammar;
module C = BuiltinsADT.Color;
let ty: Grammar.typ_term(IdTagged.IdTag.t);
let clamp: (float, Stdlib.Float.t, float) => Stdlib.Float.t;
let wrap_hue: Core.Float.t => Core.Float.t;
let components: C.t => option((float, float, float));
let map_oklch:
  (((float, float, float)) => (float, float, Core.Float.t), C.t) => C.t;
let lightness: C.t => float;
let mix_hue: (float, float, float) => Core.Float.t;
let mix: (C.t, C.t, float) => C.t;
let color_unary: (Var.t, (C.t, float) => C.t) => BuiltinsUtil.fn;
let builtins: list(BuiltinsUtil.fn);
