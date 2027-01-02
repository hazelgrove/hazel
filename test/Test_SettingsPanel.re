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
let settings_format =
  TestStore.with_clean_store(() => {
    let initial = Settings.Model.init;
    let off = {
      ...initial,
      core: {
        ...initial.core,
        incremental_eval: false,
      },
    };
    Settings.Store.import(Settings.Store.serialize(off));
    check(
      bool,
      "switch round trip",
      false,
      Settings.Store.load().core.incremental_eval,
    );
    /* The fields must decode successfully if the version check is removed. */
    let with_header = (settings, header) =>
      String.substr_replace_first(
        Settings.Store.serialize(settings),
        ~pattern="(format 2)",
        ~with_=header,
      );
    List.iter(
      [
        with_header(initial, ""),
        with_header(initial, "(format 1)"),
        with_header(initial, "(format 3)"),
        "(",
        "((format 2))",
      ],
      ~f=data => {
        check_raises(
          "reject unsupported format",
          Settings.Store.Unsupported_format(
            "Unsupported settings format. Expected format 2.",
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
    HazelDB.kv_save(
      Settings.Store.key_string,
      with_header(off, "(format 1)"),
    );
    check(
      bool,
      "incompatible local preferences use defaults",
      true,
      Settings.Store.load().core.incremental_eval,
    );
    check(
      string,
      "export writes the current format after fallback",
      Settings.Store.serialize(initial),
      Settings.Store.export(),
    );
  });

let tests = (
  "SettingsPanel",
  [
    test_case("buttons preserve focus", `Quick, buttons_keep_focus),
    test_case("Settings format", `Quick, settings_format),
    test_case("Incremental evaluation switch", `Quick, incremental_switch),
    test_case("settings saved before the panel load", `Quick, old_blob),
  ],
);
