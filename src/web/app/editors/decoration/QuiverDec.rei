let flagpole_geometry:
  (
    ~font_metrics: FontMetrics.t,
    ~row: int,
    ~col: int,
    ~caret_form: option((Util.Direction.t, option(Util.Direction.t)))
  ) =>
  DecUtil.fdims;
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
    ~assist: list(Haz3lcore.CanonicalCompletion.insertion),
    ~owned: list(Haz3lcore.CanonicalCompletion.insertion),
    ~engine_seg: Haz3lcore.Segment.t,
    Haz3lcore.Segment.t
  ) =>
  Virtual_dom.Vdom.Node.t;
