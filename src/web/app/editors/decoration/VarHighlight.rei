let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~info_map: Language.Statics.Map.t,
    /* Whether the frame drawn places an id. */
    ~in_frame: Util.Id.t => bool=?,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
