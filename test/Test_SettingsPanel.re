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

let waiting_row_aria_description = () => {
  let globals = Globals.Model.init(~settings=Settings.Model.init, ());
  let attr = (node: H.t, key: string): option(string) =>
    switch (node) {
    | H.Element({ attributes, _ }) =>
      List.Assoc.find(attributes, ~equal=String.equal, key)
    | H.Text(_)
    | H.Widget => fail("expected a toggle button element")
    };
  let waiting_row =
    NutMenu.toggle(
      ~needs=[("Types", false)],
      "Evaluation",
      true,
      Dynamics,
      "Evaluate the program and enable probes",
    );
  let waiting_el =
    SettingsPanel.row_view(~globals, waiting_row) |> H.unsafe_convert_exn;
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
  let active_row =
    NutMenu.toggle(
      ~needs=[("Types", true)],
      "Evaluation",
      true,
      Dynamics,
      "Evaluate the program and enable probes",
    );
  let active_el =
    SettingsPanel.row_view(~globals, active_row) |> H.unsafe_convert_exn;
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

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case(
      "row_view: waiting toggle sets aria-description and title",
      `Quick,
      waiting_row_aria_description,
    ),
  ],
);
