open Alcotest;

/* Pure helpers behind the probe drawer's menus: Menu.fit_direction and
   MenuListener's state. */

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

/* --- MenuListener.transition and State --- */

let transition_str = (t: Util.MenuListener.transition): string =>
  switch (t) {
  | Activate => "activate"
  | Refresh => "refresh"
  | Deactivate => "deactivate"
  | Ignore => "ignore"
  };

let column_menu = (name: string): Util.MenuListener.owner =>
  "column-menu " ++ name;
let sample_menu: Util.MenuListener.owner = "sample-context-menu";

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
        ~owner=column_menu("a"),
        ~menu_open=true,
        "activate",
      );
      check_transition(
        "another active",
        ~active=Some(column_menu("b")),
        ~owner=column_menu("a"),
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
        ~active=Some(column_menu("a")),
        ~owner=column_menu("a"),
        ~menu_open=true,
        "refresh",
      );
      check_transition(
        "closed",
        ~active=Some(column_menu("a")),
        ~owner=column_menu("a"),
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
        ~active=Some(column_menu("live")),
        ~owner=column_menu("preview"),
        ~menu_open=false,
        "ignore",
      );
      check_transition(
        "nothing open",
        ~active=None,
        ~owner=column_menu("preview"),
        ~menu_open=false,
        "ignore",
      );
    },
  ),
];

let key = (name: string): Util.Key.t => {
  key: D(name),
  code: name,
  sys: PC,
  shift: Up,
  meta: Up,
  ctrl: Up,
  alt: Up,
};

/* A table's column menu, opened at time 0, whose Enter runs its first
   item (Drop Column). Effects are strings. */
let open_column_menu = (~owner) => {
  let s = Util.MenuListener.State.create();
  let _: (Util.MenuListener.transition, option(unit => string)) =
    Util.MenuListener.State.sync(
      s,
      ~now=0.0,
      ~owner,
      ~menu_open=true,
      ~on_close=() => "close",
      ~handle_key=
        Some(
          k => {
            switch (Util.Key.chord(k)) {
            | Some(([], "Enter")) => Some("drop")
            | _ => None
            }
          },
        ),
    );
  s;
};

let effect = option(string);

/* Render a menu's owner; what this closes. */
let render = (s, ~owner: Util.MenuListener.owner, ~menu_open) =>
  Util.MenuListener.State.sync(
    s,
    ~now=0.0,
    ~owner,
    ~menu_open,
    ~on_close=() => "close " ++ owner,
    ~handle_key=None,
  )
  |> snd;

let state_tests = [
  test_case(
    "menu listener: a menu that opens closes the one open, of any kind",
    `Quick,
    () =>
    List.iter(
      [column_menu("t2"), sample_menu],
      ~f=owner => {
        let s = Util.MenuListener.State.create();
        let close = render(s, ~owner=column_menu("t1"), ~menu_open=true);
        check(bool, "nothing to close", true, Option.is_none(close));
        let close = render(s, ~owner, ~menu_open=true);
        /* the first is still open until its close effect has run */
        let again = render(s, ~owner=column_menu("t1"), ~menu_open=true);
        check(bool, "the first can't win back", true, Option.is_none(again));
        check(
          effect,
          "closes the first",
          Some("close column-menu t1"),
          Option.map(close, ~f=close => close()),
        );
        check(
          bool,
          "the second is the one open",
          true,
          Poly.equal(Util.MenuListener.State.owner(s), Some(owner)),
        );
        let _ = render(s, ~owner=column_menu("t1"), ~menu_open=false);
        check(
          effect,
          "the first opens again, and closes the second",
          Some("close " ++ owner),
          render(s, ~owner=column_menu("t1"), ~menu_open=true)
          |> Option.map(~f=close => close()),
        );
      },
    )
  ),
  /* Many mode keys the live table by sample; switching to One renders the
     same table under the probe's key, which never deactivates the old one. */
  test_case(
    "menu listener: a click outside lets go even if the owner's key changes",
    `Quick,
    () => {
      let s = open_column_menu(~owner=column_menu("p-s0"));
      check(
        effect,
        "click outside closes",
        Some("close"),
        Util.MenuListener.State.close(
          s,
          ~now=() => 100.0,
          ~menu_in_dom=() => true,
        ),
      );
      check_transition(
        "renders as One",
        ~active=Util.MenuListener.State.owner(s),
        ~owner=column_menu("p"),
        ~menu_open=false,
        "ignore",
      );
      check(
        effect,
        "Enter passes through",
        None,
        Util.MenuListener.State.key(
          s,
          ~menu_in_dom=() => false,
          key("Enter"),
        ),
      );
    },
  ),
  test_case(
    "menu listener: a menu that left the page is dropped on the next key",
    `Quick,
    () => {
      let s = open_column_menu(~owner=column_menu("p"));
      check(
        effect,
        "menu gone",
        None,
        Util.MenuListener.State.key(
          s,
          ~menu_in_dom=() => false,
          key("Enter"),
        ),
      );
      check(
        bool,
        "no owner",
        true,
        Option.is_none(Util.MenuListener.State.owner(s)),
      );
      check(
        effect,
        "a later menu-shaped element doesn't revive it",
        None,
        Util.MenuListener.State.key(
          s,
          ~menu_in_dom=() => true,
          key("Enter"),
        ),
      );
    },
  ),
  test_case(
    "menu listener: the opening click doesn't close the menu",
    `Quick,
    () => {
      let s = open_column_menu(~owner=column_menu("p"));
      check(
        effect,
        "within grace",
        None,
        Util.MenuListener.State.close(
          s,
          ~now=() => 10.0,
          ~menu_in_dom=() => true,
        ),
      );
      check(
        effect,
        "still handles keys",
        Some("drop"),
        Util.MenuListener.State.key(
          s,
          ~menu_in_dom=() => true,
          key("Enter"),
        ),
      );
    },
  ),
  test_case(
    "menu listener: an outside click after unmount skips the close effect",
    `Quick,
    () => {
      let s = open_column_menu(~owner=column_menu("p"));
      check(
        effect,
        "no close effect",
        None,
        Util.MenuListener.State.close(
          s,
          ~now=() => 100.0,
          ~menu_in_dom=() => false,
        ),
      );
      check(
        bool,
        "no owner",
        true,
        Option.is_none(Util.MenuListener.State.owner(s)),
      );
    },
  ),
  test_case(
    "menu listener: with no menu open, clicks and keys don't look for one",
    `Quick,
    () => {
      let s = Util.MenuListener.State.create();
      let looked = () => failwith("looked for a menu");
      check(
        effect,
        "click",
        None,
        Util.MenuListener.State.close(s, ~now=looked, ~menu_in_dom=looked),
      );
      check(
        effect,
        "key",
        None,
        Util.MenuListener.State.key(s, ~menu_in_dom=looked, key("Enter")),
      );
    },
  ),
];

let tests = (
  "ProbeUiHelpers",
  List.concat([fit_tests, listener_tests, state_tests]),
);
