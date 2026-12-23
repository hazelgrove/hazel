type segment =
  | Text(string)
  | Grapheme(string, Util.Unicode.Width.t)
  | Invisible(string, Util.Unicode.Width.t);
let segments_for_token: string => list(segment);
let render:
  (~font_metrics: FontMetrics.t, string) => list(Virtual_dom.Vdom.Node.t);
