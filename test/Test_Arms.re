/* Tests for the indication arm paths drawn by Web.Arms. */
open Alcotest;
open Util;
open Haz3lcore;

let shard_at = (~row, ~col): Measured.Shards.shard => (
  0,
  Measured.{
    origin: Point.mk(~row, ~col),
    last: Point.mk(~row, ~col=col + 3),
  },
);

let vertical_count = (~hx=0.192, ~min_col, shard_rows) =>
  Web.Arms.inner_lines(~shard_rows, ~hx, ~min_col)
  |> List.filter(~f=((_, path)) =>
       path
       |> List.exists(~f=cmd =>
            switch (cmd) {
            | SvgUtil.Path.V(_) => true
            | Z
            | M(_)
            | M_(_)
            | L(_)
            | L_(_)
            | H(_)
            | H_(_)
            | V_(_)
            | A_(_) => false
            }
          )
     )
  |> List.length;

/* Issue 1889: shards on consecutive rows that both sit at min_col touch,
 * so there is nothing for a C-connector to connect. */
let test_touching_rows = () => {
  let shard_rows = [
    [shard_at(~row=0, ~col=0)],
    [shard_at(~row=1, ~col=0)],
    [shard_at(~row=2, ~col=0)],
  ];
  check(
    int,
    "no connector between touching shards at min_col",
    0,
    List.length(Web.Arms.inner_lines(~hx=0.192, ~min_col=0, ~shard_rows)),
  );
};

/* A case rule body indented under the arm: the connector still spans the
 * gap between the rows. */
let test_indented_rows = () =>
  check(
    int,
    "connector drawn when the lower shard is indented",
    1,
    vertical_count(
      ~min_col=0,
      [[shard_at(~row=0, ~col=0)], [shard_at(~row=1, ~col=2)]],
    ),
  );

let test_gap_rows = () =>
  check(
    int,
    "connector drawn across a multi-row gap at min_col",
    1,
    vertical_count(
      ~min_col=0,
      [[shard_at(~row=0, ~col=0)], [shard_at(~row=2, ~col=0)]],
    ),
  );

/* Only one side touching min_col: when the upper shard is indented and the
 * lower sits at min_col on the next row, a horizontal connector suffices
 * (no vertical drop or chamfer hooks); when the lower shard is indented, a
 * C-connector with a vertical stroke spans the row. */
let test_half_touching = () => {
  let upper_indented = [
    [shard_at(~row=0, ~col=2)],
    [shard_at(~row=1, ~col=0)],
  ];
  check(
    int,
    "one connector drawn when first is indented and last at min_col",
    1,
    List.length(
      Web.Arms.inner_lines(~hx=0.192, ~min_col=0, ~shard_rows=upper_indented),
    ),
  );
  check(
    int,
    "no vertical stroke when first is indented and last at min_col",
    0,
    vertical_count(~min_col=0, upper_indented),
  );
  check(
    int,
    "connector drawn when first at min_col and last indented",
    1,
    vertical_count(
      ~min_col=0,
      [[shard_at(~row=0, ~col=0)], [shard_at(~row=1, ~col=2)]],
    ),
  );
};

/* Touching is relative to min_col, not column 0. */
let test_nonzero_min_col = () => {
  let touching = [[shard_at(~row=0, ~col=2)], [shard_at(~row=1, ~col=2)]];
  check(
    int,
    "no connector between touching shards at min_col 2",
    0,
    List.length(
      Web.Arms.inner_lines(~hx=0.192, ~min_col=2, ~shard_rows=touching),
    ),
  );
  check(
    int,
    "connector drawn when shards are right of min_col 2",
    1,
    vertical_count(
      ~min_col=2,
      [[shard_at(~row=0, ~col=4)], [shard_at(~row=1, ~col=4)]],
    ),
  );
};

let tests = (
  "Arms",
  [
    test_case("touching rows at min_col", `Quick, test_touching_rows),
    test_case("indented lower shard", `Quick, test_indented_rows),
    test_case("multi-row gap at min_col", `Quick, test_gap_rows),
    test_case("half-touching adjacent rows", `Quick, test_half_touching),
    test_case("nonzero min_col", `Quick, test_nonzero_min_col),
  ],
);
