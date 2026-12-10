let ids_from_info:
  (~info_map: Language.Statics.Map.t, Language.Info.t) => list(Haz3lcore.Id.t);
let compute_caret_ids:
  (~info_map: Language.Statics.Map.t, Haz3lcore.Zipper.t) =>
  list(Haz3lcore.Id.t);
let highlight_of_id:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Id.t
  ) =>
  list(Util.WebUtil.Node.t);
let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~info_map: Language.Statics.Map.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
