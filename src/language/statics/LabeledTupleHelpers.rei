let derive_label_inference_info:
  (list(option(string)), list(option(string))) => Info.label_inference('a);
let autolabel_singleton_pat:
  (
    ~analyze_original: (~ana: 'a, Pat.t, 'b) => (Info.pat, 'c, 'd),
    ~analyze_elaborated: (~ana: 'e, Pat.t, 'd) => (Info.pat, Pat.t, 'g),
    ~store_info: (Pat.t, Info.pat, 'g) => 'h,
    Pat.t,
    ~inner_ty: 'a,
    ~ana: 'e,
    ~label: LabeledTuple.label,
    'b
  ) =>
  (Info.pat, Pat.t, 'h);
