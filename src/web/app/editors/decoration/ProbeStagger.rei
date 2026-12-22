let row_ends_attr: Haz3lcore.Measured.t => Virtual_dom.Vdom.Attr.t;
type item = {
  row: int,
  origin_col: int,
  el: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
  w_px: float,
  h_px: float,
};
let update: (~font_metrics: FontMetrics.t) => unit;
