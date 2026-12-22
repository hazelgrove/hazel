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

/* settings saved by dev, whose `show_incremental_deco` was the reuse-tint
   toggle (stored off): they load, with eval progress on */
let dev_blob = () => {
  let rec swap = (s: Sexplib.Sexp.t): Sexplib.Sexp.t =>
    switch (s) {
    | List([Atom("show_eval_progress"), _]) =>
      List([Atom("show_incremental_deco"), Atom("false")])
    | List([Atom("captions"), _]) =>
      List([Atom("captions"), Atom("false")])
    | List(items) => List(List.map(~f=swap, items))
    | atom => atom
    };
  let loaded =
    Settings.Model.persistent_of_sexp(
      swap(Settings.Model.sexp_of_persistent(Settings.Model.init)),
    );
  check(bool, "eval progress on", true, loaded.show_eval_progress);
  check(bool, "the rest kept", false, loaded.captions);
};

/* the settings modular-editors adds each get one row */
let own_rows_once = () => {
  let globals = {
    ...Globals.Model.init(),
    inject_global: _ => Virtual_dom.Vdom.Effect.Ignore,
  };
  let rows =
    SettingsPanel.sections(~globals, ~editors_inject=_ =>
      Virtual_dom.Vdom.Effect.Ignore
    )
    |> List.concat_map(~f=(s: NutMenu.section) => s.s_rows);
  let count = setting =>
    List.length(
      List.filter(
        ~f=
          (row: NutMenu.row) =>
            switch (row) {
            | Toggle(t) => Poly.equal(t.setting, setting)
            | _ => false
            },
        rows,
      ),
    );
  List.iter(
    ~f=((name, setting)) => check(int, name, 1, count(setting)),
    [("Eval progress", Settings.Update.ShowPendingEval)],
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("settings saved before the panel load", `Quick, old_blob),
    test_case("settings saved by dev load", `Quick, dev_blob),
    test_case(
      "modular-editors' settings get a row each",
      `Quick,
      own_rows_once,
    ),
  ],
);
