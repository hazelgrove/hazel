open Util;
open Js_of_ocaml;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  row_height: float,
  col_width: float,
};

let init = {
  row_height: 10.,
  col_width: 10.,
};

let get_goal_and_side =
    (~font_metrics: t, text_box: Js.t(Dom_html.element), loc: Point.t)
    : (Point.t, Direction.t) => {
  open Float;
  let x_rel =
    of_int(loc.col) -. Js.to_float(text_box##getBoundingClientRect##.left);
  let y_rel =
    of_int(loc.row) -. Js.to_float(text_box##getBoundingClientRect##.top);
  let row = to_int(y_rel /. font_metrics.row_height);
  let col = x_rel /. font_metrics.col_width;
  let nearest = round(col);
  (
    {
      row,
      col: to_int(nearest),
    },
    col < nearest ? Left : Right,
  );
};

let get_goal = (~font_metrics, text_box, loc): Point.t =>
  fst(get_goal_and_side(~font_metrics, text_box, loc));

let get_cell =
    (~font_metrics: t, text_box: Js.t(Dom_html.element), loc: Point.t)
    : Point.t => {
  open Float;
  let x_rel =
    of_int(loc.col) -. Js.to_float(text_box##getBoundingClientRect##.left);
  let y_rel =
    of_int(loc.row) -. Js.to_float(text_box##getBoundingClientRect##.top);
  {
    row: to_int(round_down(y_rel /. font_metrics.row_height)),
    col: to_int(round_down(x_rel /. font_metrics.col_width)),
  };
};
