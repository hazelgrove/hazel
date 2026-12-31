open Alcotest;
open Web;

/* Old settings keep saved choices and default only the missing fields. */
let old_blob = () => {
  let rec drop = (s: Sexplib.Sexp.t): Sexplib.Sexp.t =>
    switch (s) {
    | List(items) =>
      List(
        List.filter_map(
          ~f=
            (item: Sexplib.Sexp.t) =>
              switch (item) {
              | List([Atom("settings_folded" | "tail_probe"), ..._]) => None
              | other => Some(drop(other))
              },
          items,
        ),
      )
    | atom => atom
    };
  let saved =
    Settings.Model.sexp_of_persistent({
      ...Settings.Model.init,
      line_numbers: true,
      tail_probe: false,
    });
  let old = drop(saved);
  let text = Sexplib.Sexp.to_string(old);
  let has = substring => String.is_substring(text, ~substring);
  check(bool, "no fold state saved", false, has("settings_folded"));
  check(bool, "no value switch saved", false, has("tail_probe"));
  let loaded = Settings.Model.persistent_of_sexp(old);
  check(bool, "keep line numbers", true, loaded.line_numbers);
  check(bool, "show the value by default", true, loaded.tail_probe);
  check(
    bool,
    "keep a saved off switch",
    false,
    Settings.Model.persistent_of_sexp(saved).tail_probe,
  );
  check(
    list(string),
    "Stepper and Developer start folded",
    ["Stepper", "Developer"],
    loaded.sidebar.settings_folded,
  );
};

let tests = (
  "SettingsPanel",
  [test_case("settings saved before the panel load", `Quick, old_blob)],
);
