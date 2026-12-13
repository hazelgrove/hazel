open Alcotest;
open Web;

module CoreSettings = Language.CoreSettings;

let update = (action, settings) =>
  Settings.Update.update(~action, ~settings).model;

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
      "Update.update: Types off and on keeps Warnings",
      `Quick,
      warnings_wait_for_types,
    ),
  ],
);
