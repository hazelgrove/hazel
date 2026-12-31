open Alcotest;
open Web;

/* Only the current format can install a saved settings record. */
let settings_format = () => {
  let settings = {
    ...Settings.Model.init,
    captions: false,
  };
  let payload = Settings.Model.sexp_of_persistent(settings);
  let load = data => {
    HazelDB.kv_save(Settings.Store.key_string, Sexplib.Sexp.to_string(data));
    Settings.Store.load();
  };
  Exn.protect(
    ~f=
      () => {
        check(bool, "unversioned", true, load(payload).captions);
        check(
          bool,
          "wrong version",
          true,
          load(List([Atom("999"), payload])).captions,
        );
        let current = load(Settings.Store.sexp_of_t(settings));
        check(bool, "current", false, current.captions);
        check(
          list(string),
          "initial folds",
          ["Stepper", "Developer"],
          current.sidebar.settings_folded,
        );
      },
    ~finally=() => HazelDB.kv_clear(),
  );
};

let tests = (
  "SettingsPanel",
  [test_case("only current settings load", `Quick, settings_format)],
);
