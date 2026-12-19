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

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case(
      "legacy undo preference preserves instructor settings",
      `Quick,
      () => {
        let saved = {
          ...Settings.Model.init,
          instructor_mode: true,
          captions: false,
        };
        let legacy: Sexplib.Sexp.t =
          switch (Settings.Model.sexp_of_persistent(saved)) {
          | List(fields) =>
            List([List([Atom("cap_undo_stack"), Atom("true")]), ...fields])
          | Atom(_) => fail("expected a settings record")
          };
        let loaded =
          Settings.Store.deserialize(
            Sexplib.Sexp.to_string(legacy),
            Settings.Model.init,
          );
        check(bool, "instructor mode", true, loaded.instructor_mode);
        check(bool, "captions", false, loaded.captions);
        let action = Settings.Update.t_of_sexp(Atom("CapUndoStack"));
        let replay = Settings.Update.update(~action, ~settings=loaded);
        check(
          bool,
          "obsolete toggle ignored",
          true,
          phys_equal(replay.model, loaded),
        );
        check(bool, "no history entry", false, replay.historic);
      },
    ),
  ],
);
