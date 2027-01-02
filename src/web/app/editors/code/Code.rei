let of_delim':
  Core.Memo.fn(
    (string, int, Haz3lcore.Sort.t, bool, bool, bool, bool, FontMetrics.t),
    Virtual_dom.Vdom.Node.t,
  );
type extras = {
  attrs: list(Util.WebUtil.Attr.t),
  after: list(Virtual_dom.Vdom.Node.t),
};
/* Observe each drawing during the synchronous call to f. */
let observing:
  ((Haz3lcore.Segment.t, Haz3lcore.Measured.t) => unit, ~f: unit => 'a) => 'a;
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
