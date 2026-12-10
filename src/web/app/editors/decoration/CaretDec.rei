module Profile: {
  type t = {
    side: Util.Direction.t,
    origin: Util.Point.t,
    shape: option(Util.Direction.t),
  };
};
let caret_width: float;
let top_edge: (Util.Direction.t, option(Util.Direction.t)) => (float, float);
let caret_base_path:
  (Util.Direction.t, option(Util.Direction.t)) => list(Util.SvgUtil.Path.cmd);
let main:
  (~font_metrics: FontMetrics.t, ~profile: Profile.t) =>
  Virtual_dom.Vdom.Node.t;
let side_of: Haz3lcore.Zipper.t => Util.Direction.t;
let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
