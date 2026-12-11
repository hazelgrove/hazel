open Alcotest;
open Haz3lcore;

/* `above_locus_delta_rows` totals the row growth of probe drawers whose
   anchor sits above the caret. refractor_rows holds nonzero entries only, so
   a drawer opening or closing is a key appearing or disappearing. */

let id_a = Id.mk_str("a");
let id_b = Id.mk_str("b");
let id_c = Id.mk_str("c");

/* Anchors at rows 1, 2 and 5, as secondary pieces. */
let measured: Measured.t = {
  let at = (row): Measured.measurement => {
    origin: {
      row,
      col: 0,
    },
    last: {
      row,
      col: 1,
    },
  };
  {
    ...Measured.empty,
    secondary:
      Id.Map.of_alist_exn([
        (id_a, at(1)),
        (id_b, at(2)),
        (id_c, at(5)),
      ]),
  };
};

let delta = (~locus_row, prev, curr) =>
  Web.RefractorShift.above_locus_delta_rows(
    ~prev=Id.Map.of_alist_exn(prev),
    ~curr=Id.Map.of_alist_exn(curr),
    ~measured,
    ~locus_row,
  );

let tests = (
  "RefractorShift",
  [
    test_case("a drawer opening above the caret counts its rows", `Quick, () =>
      check(int, "delta", 3, delta(~locus_row=3, [], [(id_a, 3)]))
    ),
    test_case("a drawer closing above the caret counts negatively", `Quick, () =>
      check(int, "delta", -2, delta(~locus_row=3, [(id_a, 2)], []))
    ),
    test_case(
      "a drawer growing or shrinking counts the difference", `Quick, () =>
      check(
        int,
        "delta",
        1,
        delta(
          ~locus_row=3,
          [(id_a, 2), (id_b, 4)],
          [(id_a, 5), (id_b, 2)],
        ),
      )
    ),
    test_case("drawers at or below the caret row are ignored", `Quick, () =>
      check(
        int,
        "delta",
        0,
        delta(~locus_row=2, [(id_b, 1)], [(id_b, 4), (id_c, 7)]),
      )
    ),
    test_case(
      "unchanged drawers and unmeasured ids contribute nothing", `Quick, () =>
      check(
        int,
        "delta",
        0,
        delta(
          ~locus_row=9,
          [(id_a, 2), (Id.mk_str("gone"), 1)],
          [(id_a, 2)],
        ),
      )
    ),
  ],
);
