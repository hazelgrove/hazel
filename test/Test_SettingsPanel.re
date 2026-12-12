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
      String.sub(text, i, String.length(needle)) == needle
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

/* settings saved while the undo cap was a setting carry its retired
   field: they still load, keeping the rest */
let retired_field = () => {
  let saved =
    switch (
      Settings.Model.sexp_of_persistent({
        ...Settings.Model.init,
        line_numbers: true,
      })
    ) {
    | List(items) =>
      Sexplib.Sexp.List([
        List([Atom("cap_undo_stack"), Atom("true")]),
        ...items,
      ])
    | atom => atom
    };
  let loaded = Settings.Model.persistent_of_sexp(saved);
  check(bool, "the rest of the settings kept", true, loaded.line_numbers);
};

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case("settings with a retired field load", `Quick, retired_field),
  ],
);
