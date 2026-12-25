/* A law for the connecting lines drawn by Web.Arms between two delimiters on
 * different rows (issue 1889). */
open Alcotest;
open Util;
open Haz3lcore;

let shard_at = ((row, col)): Measured.Shards.shard => (
  0,
  Measured.{
    origin: Point.mk(~row, ~col),
    last: Point.mk(~row, ~col=col + 3),
  },
);

/* The points a connector passes through, relative to the first delimiter. */
let points = (path: SvgUtil.Path.t): list((float, float)) =>
  path
  |> List.fold_left(
       ~init=[],
       ~f=(points, cmd: SvgUtil.Path.cmd) => {
         let (x, y) = List.hd(points) |> Option.value(~default=(0., 0.));
         let next =
           switch (cmd) {
           | M(p) => (p.x, p.y)
           | H(h) => (h.x, y)
           | V(v) => (x, v.y)
           | L_(d) => (x +. d.dx, y +. d.dy)
           | Z
           | M_(_)
           | L(_)
           | H_(_)
           | V_(_)
           | A_(_) => fail("command not expected in a connector")
           };
         [next, ...points];
       },
     )
  |> List.rev;

/* A connector never goes back up and ends at the next delimiter; there is none
 * only if the two delimiters touch: consecutive rows, both at min_col. */
let check_connector = (~min_col, ~first_col, ~rows, ~last_col) => {
  let case =
    Printf.sprintf(
      "min_col %d, from column %d down %d rows to column %d",
      min_col,
      first_col,
      rows,
      last_col,
    );
  let touch = rows == 1 && first_col == min_col && last_col == min_col;
  switch (
    Web.Arms.inner_lines(
      ~shard_rows=[
        [shard_at((0, first_col))],
        [shard_at((rows, last_col))],
      ],
      ~hx=0.192,
      ~min_col,
    )
  ) {
  | [] => check(bool, case ++ ": no connector, so they touch", true, touch)
  | [(_, path)] =>
    check(bool, case ++ ": a connector, so they don't touch", false, touch);
    let points = points(path);
    let ys = List.map(~f=snd, points);
    check(
      bool,
      case ++ ": never goes back up",
      true,
      List.is_sorted(ys, ~compare=Float.compare),
    );
    let (x, y) = List.last_exn(points);
    check(
      bool,
      case ++ ": ends at the next delimiter",
      true,
      Float.equal(x, Float.of_int(last_col - first_col))
      && Float.(y >= of_int(rows) && y <= of_int(rows) + 1.),
    );
  | _ => fail(case ++ ": more than one connector")
  };
};

/* Every small position, so no random generator is needed. */
let test_connectors = () =>
  for (min_col in 0 to 3) {
    for (first_col in min_col to min_col + 3) {
      for (last_col in min_col to min_col + 3) {
        for (rows in 1 to 3) {
          check_connector(~min_col, ~first_col, ~rows, ~last_col);
        };
      };
    };
  };

let tests = (
  "Arms",
  [test_case("connectors at every small position", `Quick, test_connectors)],
);
