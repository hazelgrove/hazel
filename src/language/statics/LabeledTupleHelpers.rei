let align_exp: (Ctx.t, Typ.t, Exp.t) => Exp.t;
let is_aligned_exp: (Ctx.t, Typ.t, Exp.t) => bool;
let align_exp_if_needed: (Ctx.t, Typ.t, Exp.t) => Exp.t;
let derive_label_inference_info:
  (list(option(string)), list(option(string))) => Info.label_inference('a);
let autolabel_singleton_pat:
  (
    ~analyze_original: (~ana: 'a, Pat.t, 'b) => (Info.pat, 'c, 'd),
    ~analyze_elaborated: (~ana: 'e, Pat.t, 'd) => (Info.pat, 'f, 'g),
    ~store_info: (Pat.t, Info.pat, 'g) => 'h,
    Pat.t,
    ~inner_ty: 'a,
    ~ana: 'e,
    ~label: LabeledTuple.label,
    'b
  ) =>
  (Info.pat, Pat.t, 'h);
