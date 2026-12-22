let of_delim':
  Core.Memo.fn(
    (
      string,
      int,
      Haz3lcore.Sort.t,
      bool,
      bool,
      bool,
      bool,
      int,
      FontMetrics.t,
    ),
    Virtual_dom.Vdom.Node.t,
  );
type extras = {
  attrs: list(Util.WebUtil.Attr.t),
  after: list(Virtual_dom.Vdom.Node.t),
};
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
    ~ghost_marks: list((Util.Id.t, option(int)))=?,
    ~typed_lens: list(((Util.Id.t, int), int))=?,
    Haz3lcore.Segment.t
  ) =>
  list(Util.WebUtil.Node.t);
