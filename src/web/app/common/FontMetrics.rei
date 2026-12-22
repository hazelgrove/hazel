[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  row_height: float,
  col_width: float,
};
let init: t;
let get_goal:
  (
    ~font_metrics: t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
    Util.Point.t
  ) =>
  Util.Point.t;
