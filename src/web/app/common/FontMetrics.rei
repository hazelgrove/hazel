[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  row_height: float,
  col_width: float,
};
let init: t;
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
/* The character cell under a place in the code, rather than the nearest
   caret boundary. */
let get_cell:
  (
    ~font_metrics: t,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
    Util.Point.t
  ) =>
  Util.Point.t;
