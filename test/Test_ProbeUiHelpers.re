open Alcotest;
open Haz3lcore;

/* Pure helpers behind the probe drawer's menus and scroll compensation:
   Menu.fit_direction, MenuListener.transition and
   RefractorShift.above_locus_delta_rows. */

/* --- Menu.fit_direction --- */

let space = (~above, ~below, ~left, ~right): Util.Menu.available_space => {
  above,
  below,
  left,
  right,
};

let dir_str = (d: Util.Menu.open_direction): string =>
  (
    switch (d.vertical) {
    | `Down => "down"
    | `Up => "up"
    }
  )
  ++ "-"
  ++ (
    switch (d.horizontal) {
    | `Right => "right"
    | `Left => "left"
    }
  );

let check_fit = (msg, ~above, ~below, ~left, ~right, expected) =>
  check(
    string,
    msg,
    expected,
    dir_str(
      Util.Menu.fit_direction(
        ~menu_height=200.,
        ~menu_width=180.,
        space(~above, ~below, ~left, ~right),
      ),
    ),
  );

let fit_tests = [
  test_case("fit_direction: room on both axes opens down-right", `Quick, () =>
    check_fit(
      "roomy",
      ~above=500.,
      ~below=500.,
      ~left=500.,
      ~right=500.,
      "down-right",
    )
  ),
  test_case("fit_direction: near the bottom edge flips up", `Quick, () =>
    check_fit(
      "bottom",
      ~above=500.,
      ~below=50.,
      ~left=500.,
      ~right=500.,
      "up-right",
    )
  ),
  test_case("fit_direction: near the right edge flips left", `Quick, () =>
    check_fit(
      "right",
      ~above=500.,
      ~below=500.,
      ~left=500.,
      ~right=50.,
      "down-left",
    )
  ),
  test_case("fit_direction: bottom-right corner flips both", `Quick, () =>
    check_fit(
      "corner",
      ~above=500.,
      ~below=50.,
      ~left=500.,
      ~right=50.,
      "up-left",
    )
  ),
  test_case(
    "fit_direction: near the top and left edges stays down-right", `Quick, () =>
    check_fit(
      "top-left",
      ~above=10.,
      ~below=500.,
      ~left=10.,
      ~right=500.,
      "down-right",
    )
  ),
  test_case("fit_direction: exactly fitting counts as fitting", `Quick, () =>
    check_fit(
      "exact",
      ~above=500.,
      ~below=200.,
      ~left=500.,
      ~right=180.,
      "down-right",
    )
  ),
  test_case(
    "fit_direction: too big for both sides takes the roomier side",
    `Quick,
    () => {
      check_fit(
        "more room above and left",
        ~above=150.,
        ~below=100.,
        ~left=120.,
        ~right=60.,
        "up-left",
      );
      check_fit(
        "more room below and right",
        ~above=100.,
        ~below=150.,
        ~left=60.,
        ~right=120.,
        "down-right",
      );
    },
  ),
  test_case(
    "fit_direction: too big for both sides and equal keeps down-right",
    `Quick,
    () =>
    check_fit(
      "tie",
      ~above=100.,
      ~below=100.,
      ~left=100.,
      ~right=100.,
      "down-right",
    )
  ),
];

/* --- RefractorShift.above_locus_delta_rows --- */

/* Probes whose terms span the given rows; the rule reads the term's LAST
   row (a drawer follows it). */
let id_a = Id.mk();
let id_b = Id.mk();
let id_c = Id.mk();
let id_missing = Id.mk();

let measured_with = (rows: list((Id.t, int, int))): Measured.t => {
  ...Measured.empty,
  secondary:
    List.fold(rows, ~init=Id.Map.empty, ~f=(acc, (id, first_row, last_row)) =>
      Id.Map.set(
        acc,
        ~key=id,
        ~data=
          Measured.mk_measurement(
            {
              row: first_row,
              col: 0,
            },
            {
              row: last_row,
              col: 5,
            },
          ),
      )
    ),
};

let rows_map = (l: list((Id.t, int))): Id.Map.t(int) =>
  List.fold(l, ~init=Id.Map.empty, ~f=(acc, (id, n)) =>
    Id.Map.set(acc, ~key=id, ~data=n)
  );

let delta = (~prev, ~curr, ~measured, ~locus_row) =>
  Web.RefractorShift.above_locus_delta_rows(
    ~prev=rows_map(prev),
    ~curr=rows_map(curr),
    ~measured=measured_with(measured),
    ~locus_row,
  );

let shift_tests = [
  test_case("above_locus: no change is zero", `Quick, () =>
    check(
      int,
      "unchanged",
      0,
      delta(
        ~prev=[(id_a, 3)],
        ~curr=[(id_a, 3)],
        ~measured=[(id_a, 0, 1)],
        ~locus_row=5,
      ),
    )
  ),
  test_case("above_locus: a drawer growing above counts", `Quick, () =>
    check(
      int,
      "grew",
      2,
      delta(
        ~prev=[(id_a, 3)],
        ~curr=[(id_a, 5)],
        ~measured=[(id_a, 0, 1)],
        ~locus_row=5,
      ),
    )
  ),
  test_case("above_locus: a drawer shrinking above is negative", `Quick, () =>
    check(
      int,
      "shrank",
      -2,
      delta(
        ~prev=[(id_a, 5)],
        ~curr=[(id_a, 3)],
        ~measured=[(id_a, 0, 1)],
        ~locus_row=5,
      ),
    )
  ),
  test_case("above_locus: a drawer below the locus is ignored", `Quick, () =>
    check(
      int,
      "below",
      0,
      delta(
        ~prev=[(id_a, 3)],
        ~curr=[(id_a, 8)],
        ~measured=[(id_a, 7, 9)],
        ~locus_row=5,
      ),
    )
  ),
  test_case(
    "above_locus: a drawer on the locus row is not above it", `Quick, () =>
    check(
      int,
      "same row",
      0,
      delta(
        ~prev=[],
        ~curr=[(id_a, 4)],
        ~measured=[(id_a, 5, 5)],
        ~locus_row=5,
      ),
    )
  ),
  test_case(
    "above_locus: the term's last row decides, not its first",
    `Quick,
    () => {
      /* starts above the locus, ends at it */
      check(
        int,
        "spans the locus",
        0,
        delta(
          ~prev=[],
          ~curr=[(id_a, 4)],
          ~measured=[(id_a, 2, 5)],
          ~locus_row=5,
        ),
      );
      /* ends one row above the locus */
      check(
        int,
        "ends just above",
        4,
        delta(
          ~prev=[],
          ~curr=[(id_a, 4)],
          ~measured=[(id_a, 2, 4)],
          ~locus_row=5,
        ),
      );
    },
  ),
  test_case(
    "above_locus: opening and closing drawers",
    `Quick,
    () => {
      check(
        int,
        "opened (key appears)",
        6,
        delta(
          ~prev=[],
          ~curr=[(id_a, 6)],
          ~measured=[(id_a, 0, 0)],
          ~locus_row=5,
        ),
      );
      check(
        int,
        "closed (key disappears)",
        -6,
        delta(
          ~prev=[(id_a, 6)],
          ~curr=[],
          ~measured=[(id_a, 0, 0)],
          ~locus_row=5,
        ),
      );
    },
  ),
  test_case(
    "above_locus: sums drawers above, skipping those below", `Quick, () =>
    check(
      int,
      "sum",
      1,
      delta(
        ~prev=[(id_a, 2), (id_b, 3)],
        ~curr=[(id_a, 5), (id_b, 1), (id_c, 9)],
        ~measured=[(id_a, 0, 1), (id_b, 2, 3), (id_c, 6, 6)],
        ~locus_row=5,
      ),
    )
  ),
  test_case(
    "above_locus: a drawer missing from the measurement is ignored", `Quick, () =>
    check(
      int,
      "unmeasured",
      0,
      delta(~prev=[], ~curr=[(id_missing, 4)], ~measured=[], ~locus_row=5),
    )
  ),
];

/* --- MenuListener.transition --- */

let transition_str = (t: Util.MenuListener.transition): string =>
  switch (t) {
  | Activate => "activate"
  | Refresh => "refresh"
  | Deactivate => "deactivate"
  | Ignore => "ignore"
  };

let check_transition = (msg, ~active, ~owner, ~menu_open, expected) =>
  check(
    string,
    msg,
    expected,
    transition_str(
      Util.MenuListener.transition(~active, ~owner, ~menu_open),
    ),
  );

let listener_tests = [
  test_case(
    "menu listener: opening a menu activates its owner",
    `Quick,
    () => {
      check_transition(
        "none active",
        ~active=None,
        ~owner="a",
        ~menu_open=true,
        "activate",
      );
      check_transition(
        "another active",
        ~active=Some("b"),
        ~owner="a",
        ~menu_open=true,
        "activate",
      );
    },
  ),
  test_case(
    "menu listener: the open owner refreshes, then closes",
    `Quick,
    () => {
      check_transition(
        "still open",
        ~active=Some("a"),
        ~owner="a",
        ~menu_open=true,
        "refresh",
      );
      check_transition(
        "closed",
        ~active=Some("a"),
        ~owner="a",
        ~menu_open=false,
        "deactivate",
      );
    },
  ),
  /* A dimmed Many-mode table preview renders after the live table with no
     menu open; it must not drop the live table's click-outside and keys. */
  test_case(
    "menu listener: a closed rendering leaves another's open menu alone",
    `Quick,
    () => {
      check_transition(
        "other owner open",
        ~active=Some("live"),
        ~owner="preview",
        ~menu_open=false,
        "ignore",
      );
      check_transition(
        "nothing open",
        ~active=None,
        ~owner="preview",
        ~menu_open=false,
        "ignore",
      );
    },
  ),
];

let tests = (
  "ProbeUiHelpers",
  List.concat([fit_tests, shift_tests, listener_tests]),
);
