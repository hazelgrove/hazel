let align_exp_if_needed: (Ctx.t, Typ.t, Exp.t) => Exp.t;
let derive_label_inference_info:
  (list(option(string)), list(option(string))) => Info.label_inference('a);
let autolabel_singleton_pat:
  (
    ~analyze: (Pat.t, 'm) => (Info.pat, Pat.t, 'm),
    ~recorded_info: (Pat.t, 'm) => option(Info.pat),
    ~store_info: (Pat.t, Info.pat, 'm) => 'm,
    Pat.t,
    ~label: LabeledTuple.label,
    'm
  ) =>
  (Info.pat, Pat.t, 'm);
