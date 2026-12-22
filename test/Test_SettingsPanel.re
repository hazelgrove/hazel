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

/* settings saved while Cmd+S had a setting of its own (format_shortcut) load
   without it and keep everything else */
let removed_format_shortcut = () => {
  let saved = {
    ...Settings.Model.init,
    captions: false,
    core: {
      ...Settings.Model.init.core,
      auto_reindent: false,
    },
    shortcut_overrides: [
      ("Undo", Some("cmd+u")),
      ("Re-indent", Some("cmd+j")),
      ("Fold", None),
    ],
  };
  let with_format_shortcut = (field: Sexplib.Sexp.t): Sexplib.Sexp.t =>
    switch (field) {
    | List([Atom("core"), List(core)]) =>
      List([
        Atom("core"),
        List([List([Atom("format_shortcut"), Atom("Breaks")]), ...core]),
      ])
    | Atom(_)
    | List(_) => field
    };
  let text =
    switch (Settings.Store.sexp_of_t(saved)) {
    | List(fields) =>
      Sexplib.Sexp.to_string(
        List(List.map(~f=with_format_shortcut, fields)),
      )
    | Atom(_) => fail("settings should serialize to a record")
    };
  check(
    bool,
    "the saved text has the removed setting",
    true,
    String.is_substring(text, ~substring="(format_shortcut Breaks)"),
  );
  let loaded = Settings.Store.deserialize(text, Settings.Model.init);
  check(
    string,
    "every other setting loads as saved",
    Settings.Store.serialize(saved),
    Settings.Store.serialize(loaded),
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case(
      "settings saved with the format shortcut load",
      `Quick,
      removed_format_shortcut,
    ),
  ],
);
