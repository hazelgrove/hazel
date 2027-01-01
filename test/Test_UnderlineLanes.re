/* Lanes for stacked probe underlines. */

open Alcotest;
open Haz3lcore;

let ids = Stdlib.List.init(5, _ => Id.mk());

let line = (row, left, right): UnderlineLanes.underline => {
  row,
  left,
  right,
};

let nested = [
  line(0, 0, 20),
  line(0, 2, 12),
  line(0, 4, 8),
  line(0, 5, 7),
  line(0, 14, 18),
];

let first = (n: int, xs: list('a)): list('a) => List.take(xs, n);

let lanes = (n: int): list(int) =>
  Stdlib.List.combine(first(n, ids), first(n, nested))
  |> UnderlineLanes.place
  |> Stdlib.List.map(((_, _, lane)) => lane);

let reserved = (~drawers=Id.Map.empty, n: int): list((int, int)) => {
  let rows =
    Stdlib.List.combine(first(n, ids), first(n, nested))
    |> UnderlineLanes.place
    |> UnderlineLanes.reserve(drawers);
  ids
  |> Stdlib.List.mapi((i, id) => (i, Id.Map.find(rows, id)))
  |> Stdlib.List.filter_map(((i, r)) => Stdlib.Option.map(r => (i, r), r));
};

let tests = (
  "UnderlineLanes",
  [
    test_case("overlapping lines take separate lanes", `Quick, () =>
      check(list(int), "lanes", [0, 1, 2, 3, 1], lanes(5))
    ),
    test_case("a new probe never moves an earlier line", `Quick, () =>
      Stdlib.List.iter(
        n => check(list(int), "prefix", lanes(n), first(n, lanes(n + 1))),
        [1, 2, 3, 4],
      )
    ),
    test_case("lines that only touch share a lane", `Quick, () =>
      check(
        bool,
        "meet",
        false,
        UnderlineLanes.meet(line(0, 0, 5), line(0, 5, 9)),
      )
    ),
    test_case("a line on an error starts below the error's", `Quick, () =>
      check(
        list(int),
        "lanes",
        [1, 2, 0],
        Stdlib.List.combine(
          first(3, ids),
          [line(0, 0, 20), line(0, 2, 6), line(0, 21, 24)],
        )
        |> UnderlineLanes.place(~row_lines=[line(0, 1, 5)])
        |> Stdlib.List.map(((_, _, lane)) => lane),
      )
    ),
    test_case(
      "marks on neighbouring lines stay apart",
      `Quick,
      () => {
        let drawn =
          Stdlib.List.combine(
            first(2, ids),
            [line(0, 0, 20), line(0, 6, 14)],
          )
          |> UnderlineLanes.place
          |> UnderlineLanes.lanes(~count=_ => 1);
        let of_ = i =>
          Stdlib.Option.get(Id.Map.find(drawn, Stdlib.List.nth(ids, i)));
        check(
          float(0.001),
          "first mark stays in the middle",
          10.,
          of_(0).mark,
        );
        check(
          bool,
          "marks apart",
          true,
          Stdlib.(>=)(
            Stdlib.Float.abs(of_(1).mark -. of_(0).mark),
            UnderlineLanes.mark_cols,
          ),
        );
      },
    ),
    test_case("shards on one row join into one line", `Quick, () =>
      check(
        list(pair(int, int)),
        "rows",
        [(0, 20)],
        UnderlineLanes.join_rows([line(0, 0, 3), line(0, 17, 20)])
        |> Stdlib.List.map((u: UnderlineLanes.underline) =>
             (u.left, u.right)
           ),
      )
    ),
    test_case(
      "a third stacked line reserves one row",
      `Quick,
      () => {
        check(list(pair(int, int)), "two", [], reserved(2));
        check(list(pair(int, int)), "three", [(2, 1)], reserved(3));
        check(list(pair(int, int)), "all", [(3, 1)], reserved(5));
      },
    ),
    test_case(
      "an open drawer already leaves room",
      `Quick,
      () => {
        let drawers = Id.Map.singleton(Stdlib.List.hd(ids), 4);
        check(
          list(pair(int, int)),
          "drawer",
          [(0, 4)],
          reserved(~drawers, 5),
        );
      },
    ),
  ],
);
