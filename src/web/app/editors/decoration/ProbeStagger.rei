let offside_offset: int;
let stack_gap: int;
let row_ends_attr_name: string;
let row_ends_attr: Haz3lcore.Measured.t => Virtual_dom.Vdom.Attr.t;
let row_ends_of_container:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => array(int);
type item = {
  row: int,
  origin_col: int,
  el: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
  w_px: float,
  h_px: float,
};
let items_of_container:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => list(item);
let solve_container:
  (
    ~font_metrics: FontMetrics.t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)
  ) =>
  unit;
let update: (~font_metrics: FontMetrics.t) => unit;
