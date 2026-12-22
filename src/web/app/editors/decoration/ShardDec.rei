type tip = option(Haz3lcore.Nib.Shape.t);
type shard_dims = {
  font_metrics: FontMetrics.t,
  measurement: Haz3lcore.Measured.measurement,
  tips: (tip, tip),
};
let tip_width: float;
let shadow_dy: float;
let tips_of_shapes:
  ((Haz3lcore.Nib.Shape.t, Haz3lcore.Nib.Shape.t)) => (tip, tip);
let shape_adjust: (Util.Direction.t, option(Util.Direction.t)) => float;
let caret_run: option(Util.Direction.t) => float;
let chevron:
  (option(Util.Direction.t), Util.Direction.t) => list(Util.SvgUtil.Path.cmd);
let chonky_path_base:
  (
    (option(Util.Direction.t), option(Util.Direction.t)),
    float,
    float,
    float
  ) =>
  list(Util.SvgUtil.Path.cmd);
let offset_of: option(Util.Direction.t) => float;
let simple:
  (
    shard_dims,
    ~absolute: bool=?,
    ~attr: list(Virtual_dom.Vdom.Attr.t)=?,
    list(string)
  ) =>
  Virtual_dom.Vdom.Node.t;
let relative: shard_dims => Virtual_dom.Vdom.Node.t;
/* Tab-shaped backing: chevrons on the top line, body hanging [rows] lines
   below. */
let relative_tab: (shard_dims, ~rows: int) => Virtual_dom.Vdom.Node.t;
