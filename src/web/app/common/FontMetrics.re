open Util;
open Js_of_ocaml;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  row_height: float,
  col_width: float,
  short_rows: list((int, float)),
};

let init = {
  row_height: 10.,
  col_width: 10.,
  short_rows: [],
};

let plain = (metrics: t): t => {
  ...metrics,
  short_rows: [],
};

let with_short_rows =
    (rows: list(Haz3lcore.UnderlineLanes.short_row), metrics: t): t => {
  ...metrics,
  short_rows:
    List.map(rows, ~f=(r: Haz3lcore.UnderlineLanes.short_row) =>
      (r.row, r.height)
    ),
};

let short_row = (metrics: t, row: int): option(float) =>
  List.Assoc.find(metrics.short_rows, row, ~equal=Int.equal);

let top_of = ({ row_height, short_rows, _ }: t, row: float): float =>
  List.fold(
    short_rows,
    ~init=row *. row_height,
    ~f=(top, (short, height)) => {
      let covered =
        Float.clamp_exn(row -. float_of_int(short), ~min=0., ~max=1.);
      top +. covered *. (height -. row_height);
    },
  );

let row_at = (metrics: t, y: float): int => {
  let rec from = (shift, rows) =>
    switch (rows) {
    | [(short, height), ...rest] =>
      let top = top_of(metrics, float_of_int(short));
      if (Float.(y < top)) {
        Float.to_int((y +. shift) /. metrics.row_height);
      } else if (Float.(y < top +. height)) {
        short;
      } else {
        from(shift +. metrics.row_height -. height, rest);
      };
    | [] => Float.to_int((y +. shift) /. metrics.row_height)
    };
  from(0., metrics.short_rows);
};

let get_goal_and_side =
    (~font_metrics: t, text_box: Js.t(Dom_html.element), loc: Point.t)
    : (Point.t, Direction.t) => {
  open Float;
  let x_rel =
    of_int(loc.col) -. Js.to_float(text_box##getBoundingClientRect##.left);
  let y_rel =
    of_int(loc.row) -. Js.to_float(text_box##getBoundingClientRect##.top);
  let row = row_at(font_metrics, y_rel);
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
