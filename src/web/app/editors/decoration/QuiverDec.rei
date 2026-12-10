type positioned_insertion = {
  idx: int,
  row: int,
  col: int,
  shape: option(Util.Direction.t),
  owned: bool,
  delimiters: list(Haz3lcore.CanonicalCompletion.delimiter_info),
};
let chip_font_scale: float;
let matches_droppable:
  (
    option((Util.Id.t, int)),
    list(Haz3lcore.CanonicalCompletion.delimiter_info)
  ) =>
  bool;
let rest_position:
  (
    ~idx: int,
    ~seg: Haz3lcore.Segment.t,
    Haz3lcore.Measured.t,
    Haz3lcore.CanonicalCompletion.insertion
  ) =>
  option(positioned_insertion);
let padding_nodes:
  (~font_metrics: FontMetrics.t, ~shape: Haz3lcore.Grout.shape=?, string) =>
  list(Virtual_dom.Vdom.Node.t);
let delimiter_nodes:
  (
    ~font_metrics: FontMetrics.t,
    ~on_apply: option(Util.Id.t => Ui_effect.t(unit)),
    ~head_padding: option((string, string))=?,
    list(Haz3lcore.CanonicalCompletion.delimiter_info)
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let flagpole_top: (~row: int, ~row_height: float) => float;
let flagpole_geometry:
  (
    ~font_metrics: FontMetrics.t,
    ~row: int,
    ~col: int,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t)))
  ) =>
  DecUtil.fdims;
let flagpole_view:
  (
    ~font_metrics: FontMetrics.t,
    ~row: int,
    ~col: int,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t))),
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let chip_view:
  (
    ~font_metrics: FontMetrics.t,
    ~row: int,
    ~col: int,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t))),
    ~live: bool,
    ~at_caret: bool,
    list(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let delimiters_len: list(Haz3lcore.CanonicalCompletion.delimiter_info) => int;
let coalesce_overlaps:
  (~font_metrics: FontMetrics.t, list(positioned_insertion)) =>
  list(positioned_insertion);
let bubbles:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~caret_pos: option((int, int)),
    ~owned: list(Haz3lcore.CanonicalCompletion.insertion),
    Haz3lcore.Segment.t
  ) =>
  list(positioned_insertion);
let view:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~flagpole: bool=?,
    ~head_padding: option((string, string))=?,
    ~droppable: option((Util.Id.t, int))=?,
    ~caret_pos: option((int, int))=?,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t)))=?,
    ~on_apply: option(Util.Id.t => Ui_effect.t(unit))=?,
    ~owned: list(Haz3lcore.CanonicalCompletion.insertion),
    Haz3lcore.Segment.t
  ) =>
  Virtual_dom.Vdom.Node.t;
