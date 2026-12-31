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

/* Auto-probe modes round-trip, but neither a Boolean nor On names a mode. */
let probe_modes = () => {
  module Mode = Haz3lcore.AutoProbe;
  List.iter(Mode.[Off, Caret, All], ~f=mode =>
    check(
      testable(Mode.pp, Mode.equal),
      "saved mode",
      mode,
      Mode.t_of_sexp(Mode.sexp_of_t(mode)),
    )
  );
  List.iter(["true", "false", "On"], ~f=name =>
    switch (Mode.t_of_sexp(Sexplib.Sexp.Atom(name))) {
    | exception (Sexplib.Conv.Of_sexp_error(_)) => ()
    | _ => fail("accepted auto-probe mode " ++ name)
    }
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case("only current auto-probe modes load", `Quick, probe_modes),
  ],
);
