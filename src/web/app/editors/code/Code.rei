let is_ref: (string, Haz3lcore.Sort.t) => bool;
let of_delim':
  Core.Memo.fn(
    (string, int, Haz3lcore.Sort.t, bool, bool, bool, bool, FontMetrics.t),
    Virtual_dom.Vdom.Node.t,
  );
let secondary_text: (string, string) => Util.WebUtil.Node.t;
let comment_text:
  (~font_metrics: FontMetrics.t, string, string) => Util.WebUtil.Node.t;
let whitespace_token: (int, int) => string;
let no_classes: Util.Id.t => list('a);
type extras = {
  attrs: list(Util.WebUtil.Attr.t),
  after: list(Virtual_dom.Vdom.Node.t),
};
let no_extras: Util.Id.t => option(extras);
let view:
  (
    ~classes: Util.Id.t => list(string)=?,
    ~extras: Util.Id.t => option(extras)=?,
    ~measured: Haz3lcore.Measured.t,
    ~settings: Settings.Model.t,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~refractor_rows: Util.Id.Map.t(int),
    ~font_metrics: FontMetrics.t,
    ~term_data: Haz3lcore.TermData.t,
    ~refine_sort: (Util.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
    ~buffer_ids: list(Util.Id.t),
    Haz3lcore.Segment.t
  ) =>
  list(Util.WebUtil.Node.t);
