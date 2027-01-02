let sort_classes: option(Language.Info.t) => list(string);
let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
