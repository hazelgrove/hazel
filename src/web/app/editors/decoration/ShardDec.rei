type tip = option(Haz3lcore.Nib.Shape.t);
type shard_dims = {
  font_metrics: FontMetrics.t,
  measurement: Haz3lcore.Measured.measurement,
  tips: (tip, tip),
};
let tip_width: float;
let tip_height: float;
let concave_offset: float;
let convex_offset: float;
let shadow_dy: float;
let tips_of_shapes:
  ((Haz3lcore.Nib.Shape.t, Haz3lcore.Nib.Shape.t)) => (tip, tip);
let shape_adjust: (Util.Direction.t, option(Util.Direction.t)) => float;
let caret_run: option(Util.Direction.t) => float;
let chevronf: (float, float) => list(Util.SvgUtil.Path.cmd);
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
let length_of:
  (int, option(Util.Direction.t), option(Util.Direction.t)) => float;
let offset_of: option(Util.Direction.t) => float;
let path:
  ((option(Util.Direction.t), option(Util.Direction.t)), int, int) =>
  list(Util.SvgUtil.Path.cmd);
let simple:
  (
    shard_dims,
    ~absolute: bool=?,
    ~attr: list(Virtual_dom.Vdom.Attr.t)=?,
    list(string)
  ) =>
  Virtual_dom.Vdom.Node.t;
let relative: shard_dims => Virtual_dom.Vdom.Node.t;
