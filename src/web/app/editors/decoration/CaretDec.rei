module Profile: {
  type t = {
    side: Util.Direction.t,
    origin: Util.Point.t,
    shape: option(Util.Direction.t),
  };
};
let top_edge: (Util.Direction.t, option(Util.Direction.t)) => (float, float);
let caret_base_path:
  (Util.Direction.t, option(Util.Direction.t)) => list(Util.SvgUtil.Path.cmd);
let side_of: Haz3lcore.Zipper.t => Util.Direction.t;
let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~caret_witnesses: list((Util.Id.t, (Util.Id.t, int, int)))=?,
    ~font_metrics: FontMetrics.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
