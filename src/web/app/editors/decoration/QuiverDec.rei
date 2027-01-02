type positioned_insertion = {
  idx: int,
  row: int,
  col: int,
  shape: option(Util.Direction.t),
  owned: bool,
  delimiters: list(Haz3lcore.CanonicalCompletion.delimiter_info),
};
let chip_font_scale: float;
let flagpole_geometry:
  (
    ~font_metrics: FontMetrics.t,
    ~row: int,
    ~col: int,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t)))
  ) =>
  DecUtil.fdims;
let delimiters_len: list(Haz3lcore.CanonicalCompletion.delimiter_info) => int;
let bubbles:
  (
    ~measured: Haz3lcore.Measured.t,
    ~font_metrics: FontMetrics.t,
    ~caret_pos: option((int, int)),
    ~owned: list(Haz3lcore.CanonicalCompletion.insertion),
    ~probed: list(Util.Id.t)=?,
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
    ~probed: list(Util.Id.t)=?,
    Haz3lcore.Segment.t
  ) =>
  Virtual_dom.Vdom.Node.t;
