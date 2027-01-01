[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  row_height: float,
  col_width: float,
  short_rows: list((int, float)),
};
let init: t;
let plain: t => t;
let with_short_rows: (list(Haz3lcore.UnderlineLanes.short_row), t) => t;
let short_row: (t, int) => option(float);
let top_of: (t, float) => float;
/* The caret position nearest to a place in the code, and the side of it that the
   place is on */
let get_goal_and_side:
  (
    ~font_metrics: t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
    Util.Point.t
  ) =>
  (Util.Point.t, Util.Direction.t);
let get_goal:
  (
    ~font_metrics: t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
    Util.Point.t
  ) =>
  Util.Point.t;
