open Alcotest;
open Web;

module CoreSettings = Language.CoreSettings;

let update = (action, settings) =>
  Settings.Update.update(
    ~mode=Scratch,
    ~tutorial_reference_available=false,
    ~action,
    ~settings,
  ).model;

/* Evaluation turned off by the user, Types on */
let evaluation_off = () => {
  let s = update(Dynamics, Settings.Model.init);
  check(bool, "setup: Evaluation off", false, s.core.dynamics);
  check(bool, "setup: Types on", true, s.core.statics);
  s;
};

let types_round_trip_keeps_evaluation_on = () => {
  let off = update(Statics, Settings.Model.init);
  check(bool, "Types off", false, off.core.statics);
  check(bool, "Evaluation stays chosen", true, off.core.dynamics);
  check(bool, "but does not run", false, CoreSettings.evaluating(off.core));
  let on = update(Statics, off);
  check(bool, "Types on", true, on.core.statics);
  check(
    bool,
    "Evaluation runs again",
    true,
    CoreSettings.evaluating(on.core),
  );
};

let types_round_trip_keeps_evaluation_off = () => {
  let off = update(Statics, evaluation_off());
  check(bool, "Types off", false, off.core.statics);
  let on = update(Statics, off);
  check(bool, "Types on", true, on.core.statics);
  check(bool, "Evaluation still off", false, on.core.dynamics);
};

let evaluation_waiting_for_types = () => {
  let off = update(Statics, Settings.Model.init);
  let clicked = update(Dynamics, off);
  check(bool, "turns Types on", true, clicked.core.statics);
  check(bool, "keeps Evaluation on", true, clicked.core.dynamics);
  let both_off = update(Statics, evaluation_off());
  let clicked = update(Dynamics, both_off);
  check(
    bool,
    "turning Evaluation on turns Types on",
    true,
    clicked.core.statics,
  );
  check(bool, "and Evaluation", true, clicked.core.dynamics);
};

let types_round_trip_keeps_completion = () => {
  let off = update(Statics, Settings.Model.init);
  check(bool, "Code completion stays chosen", true, off.core.assist);
  check(bool, "but does not run", false, CoreSettings.completing(off.core));
  check(bool, "back on", true, update(Statics, off).core.assist);
  let no_assist = update(Assist, Settings.Model.init);
  check(bool, "setup: Code completion off", false, no_assist.core.assist);
  let round_trip = update(Statics, update(Statics, no_assist));
  check(bool, "Code completion still off", false, round_trip.core.assist);
  let clicked = update(Assist, off);
  check(bool, "clicking it turns Types on", true, clicked.core.statics);
  check(bool, "and keeps it on", true, clicked.core.assist);
};

let developer_toggles_wait_for_types = () => {
  let dev = Settings.Model.init |> update(Elaborate) |> update(ProbeAll);
  check(
    bool,
    "setup: elaborating",
    true,
    CoreSettings.elaborating(dev.core),
  );
  check(
    bool,
    "setup: probing all",
    true,
    CoreSettings.probing_all(dev.core),
  );
  let off = update(Statics, dev);
  check(bool, "no elaboration", false, CoreSettings.elaborating(off.core));
  check(bool, "no probe all", false, CoreSettings.probing_all(off.core));
  let on = update(Statics, off);
  check(bool, "elaboration back", true, CoreSettings.elaborating(on.core));
  check(bool, "probe all back", true, CoreSettings.probing_all(on.core));
};

let probe_all_waiting_for_evaluation = () => {
  let probing = update(ProbeAll, Settings.Model.init);
  check(
    bool,
    "setup: probing all",
    true,
    CoreSettings.probing_all(probing.core),
  );
  /* Types on, Evaluation off, Probe all on: clicking Probe all turns
     Evaluation back on and keeps Probe all on. */
  let eval_off = update(Dynamics, probing);
  check(bool, "Types stays on", true, eval_off.core.statics);
  check(bool, "Evaluation off", false, eval_off.core.dynamics);
  check(bool, "Probe all stays chosen", true, eval_off.core.probe_all);
  check(
    bool,
    "but does not probe",
    false,
    CoreSettings.probing_all(eval_off.core),
  );
  let clicked = update(ProbeAll, eval_off);
  check(bool, "clicking turns Evaluation on", true, clicked.core.dynamics);
  check(bool, "Types stays on", true, clicked.core.statics);
  check(bool, "Probe all stays on", true, clicked.core.probe_all);
  check(
    bool,
    "probing all runs again",
    true,
    CoreSettings.probing_all(clicked.core),
  );
  /* Both Types and Evaluation off while Probe all is on */
  let both_off = update(Statics, eval_off);
  check(
    bool,
    "does not probe when both are off",
    false,
    CoreSettings.probing_all(both_off.core),
  );
  let clicked_both = update(ProbeAll, both_off);
  check(bool, "clicking turns Types on", true, clicked_both.core.statics);
  check(
    bool,
    "clicking turns Evaluation on",
    true,
    clicked_both.core.dynamics,
  );
  check(bool, "and keeps Probe all on", true, clicked_both.core.probe_all);
  /* Clicking Probe all while active turns it off */
  let turned_off = update(ProbeAll, clicked_both);
  check(bool, "Probe all turns off", false, turned_off.core.probe_all);
};

let waiting_note_text = () => {
  check(option(string), "empty", None, NutMenu.waiting_note([]));
  check(
    option(string),
    "single missing dep",
    Some("Needs Types. Click to turn Types on."),
    NutMenu.waiting_note(["Types"]),
  );
  check(
    option(string),
    "single Evaluation dep",
    Some("Needs Evaluation. Click to turn Evaluation on."),
    NutMenu.waiting_note(["Evaluation"]),
  );
  check(
    option(string),
    "plural missing deps",
    Some("Needs Types and Evaluation. Click to turn them on."),
    NutMenu.waiting_note(["Types", "Evaluation"]),
  );
};

let toggle_waiting_state = () => {
  let waiting_of = row =>
    switch (row) {
    | NutMenu.Toggle({waiting_for, _}) => waiting_for
    | NutMenu.Choice(_, _, _)
    | NutMenu.Action(_, _, _) => fail("expected a Toggle row")
    };
  check(
    list(string),
    "inactive toggle is never waiting",
    [],
    waiting_of(
      NutMenu.toggle(
        ~needs=[("Types", false), ("Evaluation", false)],
        "Probe all",
        false,
        ProbeAll,
        "desc",
      ),
    ),
  );
  check(
    list(string),
    "active toggle with satisfied deps is not waiting",
    [],
    waiting_of(
      NutMenu.toggle(
        ~needs=[("Types", true), ("Evaluation", true)],
        "Probe all",
        true,
        ProbeAll,
        "desc",
      ),
    ),
  );
  check(
    list(string),
    "active toggle reports only missing deps",
    ["Evaluation"],
    waiting_of(
      NutMenu.toggle(
        ~needs=[("Types", true), ("Evaluation", false)],
        "Probe all",
        true,
        ProbeAll,
        "desc",
      ),
    ),
  );
  let waiting_rows =
      (settings: Settings.Model.t): list((string, list(string))) => {
    let globals = Globals.Model.init(~settings, ());
    let sections = [
      NutMenu.semantics(~globals),
      NutMenu.developer(~globals),
    ];
    List.concat_map(sections, ~f=(sec: NutMenu.section) =>
      List.filter_map(sec.s_rows, ~f=row =>
        switch (row) {
        | NutMenu.Toggle({name, waiting_for: [_, ..._] as waiting_for, _}) =>
          Some((name, waiting_for))
        | NutMenu.Toggle({waiting_for: [], _})
        | NutMenu.Choice(_, _, _)
        | NutMenu.Action(_, _, _) => None
        }
      )
    );
  };
  let pair = pair(string, list(string));
  check(
    list(pair),
    "default settings: no row is waiting",
    [],
    waiting_rows(Settings.Model.init),
  );
  let types_off = update(Statics, Settings.Model.init);
  check(
    list(pair),
    "Types off: Warnings, Code completion, Evaluation wait for Types",
    [
      ("Warnings", ["Types"]),
      ("Code completion", ["Types"]),
      ("Evaluation", ["Types"]),
    ],
    waiting_rows(types_off),
  );
  let dev = Settings.Model.init |> update(Elaborate) |> update(ProbeAll);
  let dev_eval_off = update(Dynamics, dev);
  check(
    list(pair),
    "Evaluation off with Probe all on: only Probe all waits for Evaluation",
    [("Probe all", ["Evaluation"])],
    waiting_rows(dev_eval_off),
  );
  let dev_both_off = update(Statics, dev_eval_off);
  let rows_both_off = waiting_rows(dev_both_off);
  check(
    list(pair),
    "Types and Evaluation off: Probe all waits for both",
    [
      ("Warnings", ["Types"]),
      ("Code completion", ["Types"]),
      ("Elaboration", ["Types"]),
      ("Probe all", ["Types", "Evaluation"]),
    ],
    rows_both_off,
  );
  let probe_all_waiting =
    List.Assoc.find_exn(rows_both_off, ~equal=String.equal, "Probe all");
  check(
    option(string),
    "Probe all plural waiting note",
    Some("Needs Types and Evaluation. Click to turn them on."),
    NutMenu.waiting_note(probe_all_waiting),
  );
};

let warnings_wait_for_types = () => {
  let off = update(Statics, Settings.Model.init);
  check(bool, "Warnings stay chosen", true, off.core.display_warnings);
  check(
    bool,
    "but are not shown",
    false,
    CoreSettings.showing_warnings(off.core),
  );
  check(
    bool,
    "back on",
    true,
    CoreSettings.showing_warnings(update(Statics, off).core),
  );
  let no_warnings = update(DisplayWarnings, Settings.Model.init);
  check(
    bool,
    "setup: Warnings off",
    false,
    no_warnings.core.display_warnings,
  );
  let round_trip = update(Statics, update(Statics, no_warnings));
  check(bool, "Warnings still off", false, round_trip.core.display_warnings);
  let clicked = update(DisplayWarnings, off);
  check(bool, "clicking them turns Types on", true, clicked.core.statics);
  check(bool, "and keeps them on", true, clicked.core.display_warnings);
};

let tests = (
  "Settings",
  [
    test_case(
      "Update.update: Types off and on keeps Evaluation on",
      `Quick,
      types_round_trip_keeps_evaluation_on,
    ),
    test_case(
      "Update.update: Types off and on keeps Evaluation off",
      `Quick,
      types_round_trip_keeps_evaluation_off,
    ),
    test_case(
      "Update.update: Evaluation while Types is off turns Types on",
      `Quick,
      evaluation_waiting_for_types,
    ),
    test_case(
      "Update.update: Types off and on keeps Code completion",
      `Quick,
      types_round_trip_keeps_completion,
    ),
    test_case(
      "Update.update: Elaboration and Probe all wait for Types",
      `Quick,
      developer_toggles_wait_for_types,
    ),
    test_case(
      "Update.update: Probe all waiting for Evaluation turns Evaluation on",
      `Quick,
      probe_all_waiting_for_evaluation,
    ),
    test_case(
      "Update.update: Types off and on keeps Warnings",
      `Quick,
      warnings_wait_for_types,
    ),
    test_case(
      "NutMenu.waiting_note: singular and plural notes",
      `Quick,
      waiting_note_text,
    ),
    test_case(
      "NutMenu.toggle: waiting_for across semantics and developer rows",
      `Quick,
      toggle_waiting_state,
    ),
  ],
);
