open Alcotest;

/* Pure helpers behind the probe drawer's menus: Menu.fit_direction and
   MenuListener.transition. */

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

let tests = ("ProbeUiHelpers", List.concat([fit_tests, listener_tests]));
