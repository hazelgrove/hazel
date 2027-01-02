open Alcotest;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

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
    let off =
      Settings.Update.update(
        ~mode=Scratch,
        ~tutorial_reference_available=false,
        ~action=Sidebar(Problems(ToggleCollapsed("", Runtime))),
        ~settings=off,
      ).
        model;
    Settings.Store.import(Settings.Store.serialize(off));
    check(
      bool,
      "runtime section stays collapsed",
      true,
      SidebarModel.Settings.is_collapsed(
        "",
        Runtime,
        Settings.Store.load().sidebar.problems,
      ),
    );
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
        ~pattern="(format 3)",
        ~with_=header,
      );
    List.iter(
      [
        with_header(initial, ""),
        with_header(initial, "(format 1)"),
        with_header(initial, "(format 2)"),
        with_header(initial, "(format 4)"),
        "(",
        "((format 3))",
      ],
      ~f=data => {
        check_raises(
          "reject unsupported format",
          Settings.Store.Unsupported_format(
            "Unsupported settings format. Expected format 3.",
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
      with_header(off, "(format 2)"),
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

let waiting_row_aria_description = () => {
  let evaluation = statics => {
    let settings = {
      ...Settings.Model.init,
      core: {
        ...Settings.Model.init.core,
        statics,
      },
    };
    let globals: Globals.t = {
      ...Globals.Model.init(~settings, ()),
      inject_global: _ => Ui_effect.Ignore,
    };
    SettingsPanel.view(~globals, ~editors_inject=_ => Ui_effect.Ignore)
    |> H.unsafe_convert_exn
    |> H.select(~selector=".settings-toggle")
    |> List.find_exn(~f=button =>
         H.select_first_exn(button, ~selector=".settings-name")
         |> H.inner_text
         |> String.equal("Evaluation")
       );
  };
  let attr = (node: H.t, key: string): option(string) =>
    switch (node) {
    | H.Element({ attributes, _ }) =>
      List.Assoc.find(attributes, ~equal=String.equal, key)
    | H.Text(_)
    | H.Widget => fail("expected a toggle button element")
    };
  let waiting_el = evaluation(false);
  let expected_note = NutMenu.waiting_note(["Types"]);
  check(bool, "there is a note", true, Option.is_some(expected_note));
  check(
    bool,
    "has waiting class",
    true,
    H.has_class(waiting_el, ~cls="waiting"),
  );
  check(
    option(string),
    "aria-checked stays true",
    Some("true"),
    attr(waiting_el, "aria-checked"),
  );
  check(
    option(string),
    "title has waiting note",
    expected_note,
    attr(waiting_el, "title"),
  );
  check(
    option(string),
    "aria-description has waiting note",
    expected_note,
    attr(waiting_el, "aria-description"),
  );
  let active_el = evaluation(true);
  check(
    bool,
    "active row has no waiting class",
    false,
    H.has_class(active_el, ~cls="waiting"),
  );
  check(
    option(string),
    "active row has no title",
    None,
    attr(active_el, "title"),
  );
  check(
    option(string),
    "active row has no aria-description",
    None,
    attr(active_el, "aria-description"),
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
    test_case("Settings format", `Quick, settings_format),
    test_case("Incremental evaluation switch", `Quick, incremental_switch),
    test_case("buttons preserve focus", `Quick, buttons_keep_focus),
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case(
      "view: waiting toggle sets aria-description and title",
      `Quick,
      waiting_row_aria_description,
    ),
  ],
);
