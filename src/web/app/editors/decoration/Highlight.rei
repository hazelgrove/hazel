type row_data = {
  row_num: int,
  left_col: int,
  right_col: int,
  left_tip: option(Util.Direction.t),
  right_tip: option(Util.Direction.t),
};
/* A segment's rows, with blank rows bridged from their neighbours. */
let rows_of_segment:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~shape_init: ShardDec.tip,
    Haz3lcore.Segment.t
  ) =>
  list((Haz3lcore.Measured.measurement, (ShardDec.tip, ShardDec.tip)));
/* The rows a selection's backing covers, clipped to the boundaries of a
   char-level selection. */
let selection_rows:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    Haz3lcore.Zipper.t
  ) =>
  list(row_data);
type bbox = {
  min_col: float,
  max_col: float,
  min_row: int,
  max_row: int,
};
/* path_attrs applies to each painted path, excluding empty space in its box. */
let of_segment:
  (
    ~measured: Haz3lcore.Measured.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~font_metrics: FontMetrics.t,
    ~shape_init: ShardDec.tip,
    ~clss: list(string),
    ~sweep: bool=?,
    ~path_attrs: list(Virtual_dom.Vdom.Attr.t)=?,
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
/* path_attrs applies to each painted path, excluding empty space in its box. */
let color:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~font_metrics: FontMetrics.t,
    ~sweep: bool=?,
    ~path_attrs: list(Virtual_dom.Vdom.Attr.t)=?,
    list(string),
    Haz3lcore.Id.t
  ) =>
  list(Util.WebUtil.Node.t);
/* path_attrs applies to each painted path, excluding empty space in its box. */
let colors:
  (
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~path_attrs: Haz3lcore.Id.t => list(Virtual_dom.Vdom.Attr.t)=?,
    option(ColorSteps.colorMap)
  ) =>
  Util.WebUtil.Node.t;
/* Which waiting code to highlight. With `visible`, only what touches those
   rows. */
type pending = {
  /* in the order of the text */
  inactive: list(Haz3lcore.Id.t),
  /* the first in the text of all that wait, if it is to be shown as active
     and is visible */
  active: option(Haz3lcore.Id.t),
};
let pending:
  (
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~visible: option(Globals.VisibleRows.t),
    ~show_active: bool,
    Language.EvalWorklist.t
  ) =>
  pending;
let incr_eval:
  (
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~pending_eval_ids: Language.EvalWorklist.t=?,
    ~visible: Globals.VisibleRows.t=?,
    ~show_active_eval: bool=?,
    ~show_frozen: bool=?,
    Language.EvaluatorState.incr_eval
  ) =>
  Util.WebUtil.Node.t;
