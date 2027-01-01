open Alcotest;
open Web;

/* settings saved before the settings panel existed lack its fold state:
   they still load, with Stepper and Developer folded */
let old_blob = () => {
  let rec drop = (s: Sexplib.Sexp.t): Sexplib.Sexp.t =>
    switch (s) {
    | List(items) =>
      List(
        List.filter_map(
          ~f=
            (item: Sexplib.Sexp.t) =>
              switch (item) {
              | List([Atom("settings_folded"), ..._]) => None
              | other => Some(drop(other))
              },
          items,
        ),
      )
    | atom => atom
    };
  let old = drop(Settings.Model.sexp_of_persistent(Settings.Model.init));
  let text = Sexplib.Sexp.to_string(old);
  let rec has = (i, needle) =>
    i
    + String.length(needle) <= String.length(text)
    && (
      String.equal(
        String.sub(text, ~pos=i, ~len=String.length(needle)),
        needle,
      )
      || has(i + 1, needle)
    );
  check(bool, "no fold state saved", false, has(0, "settings_folded"));
  let loaded = Settings.Model.persistent_of_sexp(old);
  check(
    list(string),
    "Stepper and Developer start folded",
    ["Stepper", "Developer"],
    loaded.sidebar.settings_folded,
  );
};

let buttons_keep_focus = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let globals = Globals.Model.init();
  let panel =
    SettingsPanel.view(
      ~globals={
        ...globals,
        inject_global: _ => Virtual_dom.Vdom.Effect.Ignore,
      },
      ~editors_inject=_ =>
      Virtual_dom.Vdom.Effect.Ignore
    )
    |> H.unsafe_convert_exn;
  List.iter(
    [
      ".settings-section-header",
      ".settings-toggle",
      ".segment",
      ".settings-button",
    ],
    ~f=selector =>
    H.select_first_exn(panel, ~selector)
    |> FakePage.check_mousedown_keeps_focus
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("buttons preserve focus", `Quick, buttons_keep_focus),
    test_case("settings saved before the panel load", `Quick, old_blob),
  ],
);
