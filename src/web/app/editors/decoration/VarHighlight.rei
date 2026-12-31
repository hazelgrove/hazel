let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~info_map: Haz3lcore.PageStatics.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
