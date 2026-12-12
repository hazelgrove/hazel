/* Tests for the indication arm paths drawn by Web.Arms. */
open Alcotest;
open Util;
open Haz3lcore;

let shard_at = (~row, ~col): Measured.Shards.shard => (
  0,
  Measured.mk_measurement(
    Point.mk(~row, ~col),
    Point.mk(~row, ~col=col + 3),
  ),
);

let vertical_count = (~hx=0.192, ~min_col, shard_rows) =>
  Web.Arms.inner_lines(~shard_rows, ~hx, ~min_col)
  |> List.filter(~f=((_, path)) =>
       path
       |> List.exists(~f=cmd =>
            switch (cmd) {
            | SvgUtil.Path.V(_) => true
            | _ => false
            }
          )
     )
  |> List.length;

/* Issue 1889: shards on consecutive rows that both sit at min_col touch,
 * so there is nothing for a C-connector to connect. */
let test_touching_rows = () =>
  check(
    int,
    "no connector between touching shards at min_col",
    0,
    vertical_count(
      ~min_col=0,
      [
        [shard_at(~row=0, ~col=0)],
        [shard_at(~row=1, ~col=0)],
        [shard_at(~row=2, ~col=0)],
      ],
    ),
  );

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

let tests = (
  "Arms",
  [
    test_case("touching rows at min_col", `Quick, test_touching_rows),
    test_case("indented lower shard", `Quick, test_indented_rows),
    test_case("multi-row gap at min_col", `Quick, test_gap_rows),
  ],
);
