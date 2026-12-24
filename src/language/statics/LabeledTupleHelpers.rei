let align_exp_if_needed:
  (Ctx.t, ~actual_ty: Typ.t=?, Typ.t, Exp.t) => Exp.t;
let derive_label_inference_info:
  (list(option(string)), list(option(string))) => Info.label_inference('a);
