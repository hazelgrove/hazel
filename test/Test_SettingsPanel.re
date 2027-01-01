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

let switch_action = settings => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let globals = Globals.Model.init(~settings, ());
  let actions = ref([]);
  let globals = {
    ...globals,
    live: {
      ...globals.live,
      settings_filter: "Incremental evaluation",
    },
    inject_global: action =>
      Ui_effect.of_sync_fun(() => actions := [action, ...actions^], ()),
  };
  let panel =
    SettingsPanel.view(~globals, ~editors_inject=_ => Ui_effect.Ignore)
    |> H.unsafe_convert_exn;
  let button = H.select_first_exn(panel, ~selector=".settings-toggle");
  check(
    string,
    "switch label",
    "Incremental evaluation",
    H.inner_text(H.select_first_exn(button, ~selector=".settings-name")),
  );
  H.trigger(button, ~event_name="onclick", ~extra_fields=[]);
  switch (actions^) {
  | [Globals.Action.Set(action)] => action
  /* We replay only Set. Accepting any other dispatch could hide a side effect. */
  | _ => fail("expected one settings action")
  };
};

let incremental_switch = () => {
  let initial = Settings.Model.init;
  let toggle = settings =>
    Settings.Update.update(
      ~mode=Scratch,
      ~tutorial_reference_available=false,
      ~action=switch_action(settings),
      ~settings,
    ).
      model;
  let off = toggle(initial);
  check(bool, "on by default", true, initial.core.incremental_eval);
  check(
    bool,
    "only incremental evaluation changed",
    true,
    Poly.equal(
      {
        ...initial,
        core: {
          ...initial.core,
          incremental_eval: false,
        },
      },
      off,
    ),
  );
  check(
    bool,
    "second click restores settings",
    true,
    Poly.equal(initial, toggle(off)),
  );
};

/* A rejected settings import must not overwrite the current switch. */
let settings_format = () => {
  let initial = Settings.Model.init;
  let off = {
    ...initial,
    core: {
      ...initial.core,
      incremental_eval: false,
    },
  };
  HazelDB.kv_clear();
  Exn.protect(
    ~finally=HazelDB.kv_clear,
    ~f=() => {
      Settings.Store.import(Settings.Store.serialize(off));
      check(
        bool,
        "switch round trip",
        false,
        Settings.Store.load().core.incremental_eval,
      );
      List.iter(
        [
          "()",
          "(",
          Printf.sprintf(
            "((format %d))",
            Haz3lcore.PersistentZipper.current_format,
          ),
          "((format 1))",
          Printf.sprintf(
            "((format %d))",
            Haz3lcore.PersistentZipper.current_format + 1,
          ),
        ],
        ~f=data => {
          check_raises(
            "reject unsupported format",
            Settings.Store.Unsupported_format(
              Printf.sprintf(
                "Unsupported settings format. Expected format %d.",
                Haz3lcore.PersistentZipper.current_format,
              ),
            ),
            () =>
            Settings.Store.import(data)
          );
          check(
            bool,
            "switch unchanged",
            false,
            Settings.Store.load().core.incremental_eval,
          );
        },
      );
    },
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("Settings format", `Quick, settings_format),
    test_case("Incremental evaluation switch", `Quick, incremental_switch),
    test_case("settings saved before the panel load", `Quick, old_blob),
  ],
);
