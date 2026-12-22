open Alcotest;
open Haz3lcore;

/* `above_locus_delta_rows` totals the row growth of probe drawers whose
   term ends above the locus row (a drawer follows its term's last row).
   refractor_rows holds nonzero entries only, so a drawer opening or closing
   is a key appearing or disappearing. */

let id_a = Id.mk_str("a");
let id_b = Id.mk_str("b");
let id_c = Id.mk_str("c");
let id_d = Id.mk_str("d");
let id_e = Id.mk_str("e");

/* Terms on rows 1, 2 and 5, and two spanning rows 2-5 and 2-4, as
   secondary pieces. */
let measured: Measured.t = {
  let span = (first, last): Measured.measurement => {
    origin: {
      row: first,
      col: 0,
    },
    last: {
      row: last,
      col: 1,
    },
  };
  let at = row => span(row, row);
  {
    ...Measured.empty,
    secondary:
      Id.Map.of_alist_exn([
        (id_a, at(1)),
        (id_b, at(2)),
        (id_c, at(5)),
        (id_d, span(2, 5)),
        (id_e, span(2, 4)),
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
    test_case("a drawer opening above the locus counts its rows", `Quick, () =>
      check(int, "delta", 3, delta(~locus_row=3, [], [(id_a, 3)]))
    ),
    test_case("a drawer closing above the locus counts negatively", `Quick, () =>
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
    test_case("drawers at or below the locus row are ignored", `Quick, () =>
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
    test_case(
      "the term's last row decides, not its first",
      `Quick,
      () => {
        check(
          int,
          "ends on the locus row",
          0,
          delta(~locus_row=5, [], [(id_d, 4)]),
        );
        check(
          int,
          "ends just above",
          4,
          delta(~locus_row=5, [], [(id_e, 4)]),
        );
      },
    ),
    test_case(
      "a focused probe is brought back by however far it moved",
      `Quick,
      () => {
        let check_probe = (msg, expected, moved) =>
          check(
            float(0.001),
            msg,
            expected,
            Web.RefractorShift.shift(
              ~anchor=Probe,
              ~moved,
              ~delta_rows=() => 4,
              ~row_height=25.,
            ),
          );
        check_probe("no scroll anchoring", 100., 100.);
        check_probe("the browser scrolled by all of it", 0., 0.);
        check_probe("the browser scrolled by whole pixels", 0.69, 0.69);
        check_probe("the browser scrolled too far", -20., -20.);
      },
    ),
    test_case(
      "a caret goes down its code by what the drawers grew",
      `Quick,
      () => {
        let check_code = (msg, expected, moved) =>
          check(
            float(0.001),
            msg,
            expected,
            Web.RefractorShift.shift(
              ~anchor=Code,
              ~moved,
              ~delta_rows=() => 4,
              ~row_height=25.,
            ),
          );
        check_code("no scroll anchoring", 100., 0.);
        check_code("the browser scrolled by all of it", 0., -100.);
      },
    ),
  ],
);
