let shard_svg:
  (
    ~start_shape: ShardDec.tip,
    Haz3lcore.Measured.measurement,
    Haz3lcore.Piece.t
  ) =>
  (Haz3lcore.Measured.measurement, (ShardDec.tip, ShardDec.tip));
let multiline_shard:
  (
    int,
    Haz3lcore.Measured.measurement,
    (option(Haz3lcore.Nib.Shape.t), option(Haz3lcore.Nib.Shape.t))
  ) =>
  list(
    option(
      (
        Haz3lcore.Measured.measurement,
        (option(Haz3lcore.Nib.Shape.t), option(Haz3lcore.Nib.Shape.t)),
      ),
    ),
  );
let rows_of_segment:
  (
    ~trim_ws: bool=?,
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~shape_init: ShardDec.tip,
    Haz3lcore.Segment.t
  ) =>
  list((Haz3lcore.Measured.measurement, (ShardDec.tip, ShardDec.tip)));
type row_data = {
  row_num: int,
  left_col: int,
  right_col: int,
  left_tip: option(Util.Direction.t),
  right_tip: option(Util.Direction.t),
};
let row_data_of:
  (Haz3lcore.Measured.measurement, (ShardDec.tip, ShardDec.tip)) => row_data;
let left_x: row_data => float;
let right_x: row_data => float;
let group_consecutive: list(row_data) => list(list(row_data));
let outline_path:
  (~origin_col: float, ~origin_row: int, list(row_data)) =>
  list(Util.SvgUtil.Path.cmd);
type bbox = {
  min_col: float,
  max_col: float,
  min_row: int,
  max_row: int,
};
let bbox_of: list(row_data) => option(bbox);
let sweep_width_ratio: float;
let svg_of_group:
  (
    ~font_metrics: FontMetrics.t,
    ~clss: list(string),
    ~sweep: bool=?,
    list(row_data)
  ) =>
  option(Util.WebUtil.Node.t);
let clip_char_selection:
  (~measured: Haz3lcore.Measured.t, Haz3lcore.Zipper.t, list(row_data)) =>
  list(row_data);
let of_segment:
  (
    ~trim_ws: bool=?,
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~font_metrics: FontMetrics.t,
    ~shape_init: ShardDec.tip,
    ~clss: list(string),
    ~sweep: bool=?,
    Haz3lcore.Segment.t
  ) =>
  list(Util.WebUtil.Node.t);
let selection:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~font_metrics: FontMetrics.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
let selection_expanded:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~font_metrics: FontMetrics.t,
    ~term_data: Haz3lcore.TermData.t,
    Haz3lcore.Zipper.t
  ) =>
  Util.WebUtil.Node.t;
let indicated_refractor:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~font_metrics: FontMetrics.t,
    ~kind: Haz3lcore.ProjectorCore.Kind.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let color:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~font_metrics: FontMetrics.t,
    ~sweep: bool=?,
    list(string),
    Haz3lcore.Id.t
  ) =>
  list(Util.WebUtil.Node.t);
let colors:
  (
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    option(ColorSteps.colorMap)
  ) =>
  Util.WebUtil.Node.t;
let incr_eval:
  (
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~pending_eval_ids: list(Haz3lcore.Id.t)=?,
    ~show_active_eval: bool=?,
    ~show_frozen: bool=?,
    Language.EvaluatorState.incr_eval
  ) =>
  Util.WebUtil.Node.t;
