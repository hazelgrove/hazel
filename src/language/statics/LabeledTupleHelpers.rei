let derive_label_inference_info:
  (
    ~matched: list(Util.Id.t),
    list(option(string)),
    list(option(string))
  ) =>
  Info.label_inference('a);
