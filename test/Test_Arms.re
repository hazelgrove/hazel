/* A law for the connecting lines drawn by Web.Arms between two points on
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

/* The three connectors of a term: from its left edge to its first delimiter,
 * from one delimiter to the next, and from its last delimiter to its right
 * edge. `first` and `last` below are the two ends of whichever it is. */
type kind =
  | Left
  | Inner
  | Right;

let connectors = (kind, ~min_col, ~first: Point.t, ~last: Point.t) => {
  let hx = 0.192;
  switch (kind) {
  | Left =>
    Web.Arms.l_path(~flip=false, ~hx, ~min_col, ~first, ~last)
    |> Option.to_list
    |> List.map(~f=((_, path)) => points(path))
  | Inner =>
    Web.Arms.inner_lines(
      ~shard_rows=[
        [shard_at((first.row, first.col))],
        [shard_at((last.row, last.col))],
      ],
      ~hx,
      ~min_col,
    )
    |> List.map(~f=((_, path)) => points(path))
  | Right =>
    /* The last point is the tip of the closing hook, which turns back up. */
    Web.Arms.r_path(~hx, ~min_col, ~first, ~last)
    |> Option.to_list
    |> List.map(~f=((_, path)) => points(path) |> List.drop_last_exn)
  };
};

/* A connector never goes back up, goes left only under the first line (so it
 * strikes through nothing there), and ends at its other end. There is none only
 * between two delimiters that touch: consecutive rows, both at min_col. */
let check_connector = (kind, ~min_col, ~first_col, ~rows, ~last_col) => {
  let case =
    Printf.sprintf(
      "%s, min_col %d, from column %d down %d rows to column %d",
      switch (kind) {
      | Left => "left"
      | Inner => "inner"
      | Right => "right"
      },
      min_col,
      first_col,
      rows,
      last_col,
    );
  let touch =
    switch (kind) {
    | Inner => rows == 1 && first_col == min_col && last_col == min_col
    | Left
    | Right => false
    };
  switch (
    connectors(
      kind,
      ~min_col,
      ~first=Point.mk(~row=0, ~col=first_col),
      ~last=Point.mk(~row=rows, ~col=last_col),
    )
  ) {
  | [] => check(bool, case ++ ": no connector, so they touch", true, touch)
  | [points] =>
    check(bool, case ++ ": a connector, so they don't touch", false, touch);
    let ys = List.map(~f=snd, points);
    check(
      bool,
      case ++ ": never goes back up",
      true,
      List.is_sorted(ys, ~compare=Float.compare),
    );
    check(
      bool,
      case ++ ": goes left only under the first line",
      true,
      List.for_all(
        List.zip_exn(List.drop_last_exn(points), List.tl_exn(points)),
        ~f=(((x0, y0), (x1, y1))) =>
        !(Float.equal(y0, y1) && Float.(x1 < x0)) || Float.equal(y0, 1.)
      ),
    );
    let (x, y) = List.last_exn(points);
    check(
      bool,
      case ++ ": ends at its other end",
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
          let at = check_connector(~min_col, ~first_col, ~rows, ~last_col);
          at(Left);
          at(Inner);
          /* A right connector leaves from the end of a delimiter, so never
           * from min_col. */
          if (first_col > min_col) {
            at(Right);
          };
        };
      };
    };
  };

let tests = (
  "Arms",
  [test_case("connectors at every small position", `Quick, test_connectors)],
);
