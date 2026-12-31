open Alcotest;
open Web;

module CoreSettings = Language.CoreSettings;

let update = (action, settings) =>
  Settings.Update.update(
    ~mode=Scratch,
    ~tutorial_reference_available=false,
    ~action,
    ~settings,
  ).
    model;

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

let types_round_trip_keeps_completion = () => {
  let off = update(Statics, Settings.Model.init);
  check(bool, "Code completion stays chosen", true, off.core.assist);
  check(bool, "but does not run", false, CoreSettings.completing(off.core));
  check(bool, "back on", true, update(Statics, off).core.assist);
  let no_assist = update(Assist, Settings.Model.init);
  check(bool, "setup: Code completion off", false, no_assist.core.assist);
  let round_trip = update(Statics, update(Statics, no_assist));
  check(bool, "Code completion still off", false, round_trip.core.assist);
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

let toggle_waiting_state = () => {
  let waiting_of = row =>
    switch (row) {
    | NutMenu.Toggle({ waiting_for, _ }) => waiting_for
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
        | NutMenu.Toggle({ name, waiting_for: [_, ..._] as waiting_for, _ }) =>
          Some((name, waiting_for))
        | NutMenu.Toggle({ waiting_for: [], _ })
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
  check(
    list(pair),
    "Types and Evaluation off: Probe all waits for both",
    [
      ("Warnings", ["Types"]),
      ("Code completion", ["Types"]),
      ("Elaboration", ["Types"]),
      ("Probe all", ["Types", "Evaluation"]),
    ],
    waiting_rows(dev_both_off),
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
};

/* How many evaluations the editor asks for as [actions] change the settings
   one by one, counted after each. The program itself never changes. */
let evaluation_requests = (actions: list(Settings.Update.t)): list(int) => {
  let requests = ref(0);
  let calculate = (settings: Settings.Model.t, cell) =>
    CellEditor.Update.calculate(
      ~settings=settings.core,
      ~is_edited=false,
      ~statics_mode=StaticsMode.Force,
      ~queue_worker=Some(_ => incr(requests)),
      ~stitch=x => x,
      cell,
    );
  let zipper =
    Haz3lcore.Parser.to_zipper("let a = 1 in a + 1", ~root=Exp)
    |> Option.value_exn;
  let cell =
    CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, zipper))
    |> calculate(Settings.Model.init);
  let (_, counts) =
    List.fold_map(
      actions,
      ~init=(Settings.Model.init, cell),
      ~f=((settings, cell), action) => {
        let settings = update(action, settings);
        let cell = calculate(settings, cell);
        ((settings, cell), requests^);
      },
    );
  counts;
};

let types_off_stops_evaluation = () => {
  check(
    list(int),
    "none while Types is off, one more when it is back on",
    [1, 2],
    evaluation_requests([Statics, Statics]),
  );
  check(
    list(int),
    "none after Types comes back if Evaluation was turned off",
    [1, 1, 1],
    evaluation_requests([Dynamics, Statics, Statics]),
  );
};

/* `with_targets` keeps the targets while what they were computed from is
   unchanged: under Probe all that includes whether Evaluation is in effect. */
let probe_all_targets_follow_evaluation = () => {
  let zipper =
    Haz3lcore.Parser.to_zipper("let a = 1 in a + 1", ~root=Exp)
    |> Option.value_exn;
  let probing = update(ProbeAll, Settings.Model.init);
  let waiting = update(Dynamics, probing);
  let count = (s: Haz3lcore.CachedStatics.t) =>
    Language.Id.Map.length(s.targets);
  let statics =
    Haz3lcore.CachedStatics.init(
      ~settings=probing.core,
      ~stitch=x => x,
      ~is_dynamic_term=false,
      ~root=Exp,
      zipper,
    );
  let refresh = (settings: Settings.Model.t) =>
    Haz3lcore.CachedStatics.with_targets(~settings=settings.core, zipper);
  check(bool, "setup: everything is targeted", true, count(statics) > 0);
  let off = refresh(waiting, statics);
  check(int, "no targets with Evaluation off", 0, count(off));
  check(
    int,
    "all back with Evaluation on",
    count(statics),
    count(refresh(probing, off)),
  );
};

let turning_evaluation_on_turns_types_on = () => {
  let both_off = update(Statics, evaluation_off());
  let on = update(Dynamics, both_off);
  check(bool, "Evaluation runs", true, CoreSettings.evaluating(on.core));
};

/* The panel and palette both send the same toggle action. */
let clicking_while_types_is_off = () => {
  let settings: list((string, Settings.Update.t, CoreSettings.t => bool)) = [
    ("Evaluation", Dynamics, CoreSettings.evaluating),
    ("Code completion", Assist, CoreSettings.completing),
    ("Warnings", DisplayWarnings, CoreSettings.showing_warnings),
    ("Elaboration", Elaborate, CoreSettings.elaborating),
    ("Probe all", ProbeAll, CoreSettings.probing_all),
  ];
  let types_off =
    Settings.Model.init
    |> update(Elaborate)
    |> update(ProbeAll)
    |> update(Statics);
  List.iter(
    settings,
    ~f=((name, action, in_effect)) => {
      check(bool, name ++ " waits", false, in_effect(types_off.core));
      let clicked = update(action, types_off);
      check(bool, name ++ " leaves Types off", false, clicked.core.statics);
      check(
        bool,
        name ++ " stays off when Types returns",
        false,
        in_effect(update(Statics, clicked).core),
      );
      let resumed = update(action, clicked);
      check(
        bool,
        name ++ " second click enables",
        true,
        in_effect(resumed.core),
      );
      let again = update(action, resumed);
      check(bool, name ++ " turns off", false, in_effect(again.core));
      check(bool, name ++ " leaves Types on", true, again.core.statics);
    },
  );
};

let clicking_probe_all_while_evaluation_is_off = () => {
  let evaluation_off =
    Settings.Model.init |> update(ProbeAll) |> update(Dynamics);
  check(bool, "Types on", true, evaluation_off.core.statics);
  check(bool, "Probe all still chosen", true, evaluation_off.core.probe_all);
  check(
    bool,
    "but waiting",
    false,
    CoreSettings.probing_all(evaluation_off.core),
  );
  List.iter(
    [evaluation_off, update(Statics, evaluation_off)],
    ~f=waiting => {
      let clicked = update(ProbeAll, waiting);
      check(
        testable(CoreSettings.pp, Poly.equal),
        "only Probe all changes",
        {
          ...waiting.core,
          probe_all: false,
        },
        clicked.core,
      );
      let resumed = update(ProbeAll, clicked);
      check(
        bool,
        "second click enables both prerequisites",
        true,
        CoreSettings.probing_all(resumed.core),
      );
    },
  );
  check(
    list(int),
    "cancelling Probe all does not start evaluation",
    [2, 2, 2, 3],
    evaluation_requests([ProbeAll, Dynamics, ProbeAll, ProbeAll]),
  );
};

let waiting_note_text = () => {
  check(option(string), "empty", None, NutMenu.waiting_note([]));
  check(
    option(string),
    "single missing dep",
    Some("Needs Types. Click to turn this setting off."),
    NutMenu.waiting_note(["Types"]),
  );
  check(
    option(string),
    "single Evaluation dep",
    Some("Needs Evaluation. Click to turn this setting off."),
    NutMenu.waiting_note(["Evaluation"]),
  );
  check(
    option(string),
    "plural missing deps",
    Some("Needs Types and Evaluation. Click to turn this setting off."),
    NutMenu.waiting_note(["Types", "Evaluation"]),
  );
};

/* Changing Types preserves every other setting in either direction. */
let types_only_changes_types = (core: CoreSettings.t) => {
  let next =
    update(
      Statics,
      {
        ...Settings.Model.init,
        core,
      },
    );
  check(
    testable(CoreSettings.pp, Poly.equal),
    "Types changes only Types",
    {
      ...core,
      statics: !core.statics,
    },
    next.core,
  );
};

/* All combinations of Types and the five choices that depend on it. */
let all_choices = () =>
  for (mask in 0 to 63) {
    let bit = n => mask land 1 lsl n != 0;
    types_only_changes_types({
      ...Settings.Model.init.core,
      statics: bit(0),
      dynamics: bit(1),
      assist: bit(2),
      display_warnings: bit(3),
      elaborate: bit(4),
      probe_all: bit(5),
    });
  };

let source = text =>
  Haz3lcore.Parser.to_zipper(text, ~root=Exp)
  |> Option.value_exn
  |> Haz3lcore.Editor.Model.mk(~root=Exp);

/* The first request on resume must match fresh statics for the edited source. */
let resume_during_debounce = (on: Settings.Model.t, action) => {
  let requests = ref([]);
  let calculate =
      (~is_edited=true, settings: Settings.Model.t, statics_mode, cell) =>
    CellEditor.Update.calculate(
      ~settings=settings.core,
      ~is_edited,
      ~statics_mode,
      ~queue_worker=Some(req => requests := [req.expr, ...requests^]),
      ~stitch=Fn.id,
      cell,
    );
  let off = update(action, on);
  let cell =
    CellEditor.Model.mk(source("1"))
    |> calculate(on, Force)
    |> calculate(off, Force);
  let edited = source("2");
  let cell = {
    ...cell,
    editor: {
      ...cell.editor,
      editor: edited,
    },
  };
  let _ =
    cell
    |> calculate(off, Defer)
    |> calculate(~is_edited=false, update(action, off), Normal);
  let fresh =
    Haz3lcore.CachedStatics.init(
      ~settings=on.core,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      ~root=Exp,
      edited.state.zipper,
    );
  switch (requests^) {
  | [resumed, initial] =>
    let equal = Language.Exp.fast_equal_with_annotations;
    check(bool, "source changed", false, equal(initial, fresh.elaborated));
    check(
      bool,
      "first request is the edit",
      true,
      equal(fresh.elaborated, resumed),
    );
  | _ => fail("expected initial and resumed requests")
  };
};

/* A forced refresh on a single scratch cell must leave no timer behind. */
let one_refresh = () => {
  module D = CodeWithStatics.StaticsDebounce;
  let off = update(Dynamics, Settings.Model.init);
  let editor =
    CellEditor.Model.mk(source("1"))
    |> CellEditor.Update.calculate(
         ~settings=off.core,
         ~is_edited=true,
         ~statics_mode=Force,
         ~queue_worker=None,
         ~stitch=Fn.id,
       );
  let pad = ScratchMode.Scratchpad.mk_code(~editor, ~name="test", ());
  let saved = (
    D.timer_id^,
    D.force_on_next^,
    Util.AgentPulse.projector_commit^,
  );
  D.timer_id := None;
  D.force_on_next := false;
  Util.AgentPulse.projector_commit := false;
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.cancel();
        D.force_on_next := true;
        ignore(D.consume(~is_edited=false, ~schedule_refresh=() => ()));
        let (timer, force, projector) = saved;
        D.timer_id := timer;
        D.force_on_next := force;
        Util.AgentPulse.projector_commit := projector;
      },
    ~f=
      () => {
        let _ =
          ScratchMode.Update.calculate(
            ~settings=update(Dynamics, off).core,
            ~is_edited=true,
            ~autoprobe_mode=Off,
            ~schedule_action=_ => (),
            {
              current: 0,
              scratchpads: [pad],
            },
          );
        check(bool, "no second refresh scheduled", false, D.pending());
      },
  );
};

let tests = (
  "Settings",
  [
    test_case("Scratch: one refresh on resume", `Quick, one_refresh),
    test_case("Update.update: Types changes only Types", `Quick, all_choices),
    test_case(
      "CellEditor: resume during debounce",
      `Quick,
      () => {
        resume_during_debounce(Settings.Model.init, Statics);
        resume_during_debounce(Settings.Model.init, Dynamics);
        resume_during_debounce(
          update(Elaborate, Settings.Model.init),
          Dynamics,
        );
      },
    ),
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
      "Update.update: Types off and on keeps Code completion",
      `Quick,
      types_round_trip_keeps_completion,
    ),
    test_case(
      "Update.update: Types off and on keeps Warnings",
      `Quick,
      warnings_wait_for_types,
    ),
    test_case(
      "Update.update: Elaboration and Probe all wait for Types",
      `Quick,
      developer_toggles_wait_for_types,
    ),
    test_case(
      "CellEditor.Update.calculate: Types off stops evaluation",
      `Quick,
      types_off_stops_evaluation,
    ),
    test_case(
      "CachedStatics.with_targets: Probe all targets follow Evaluation",
      `Quick,
      probe_all_targets_follow_evaluation,
    ),
    test_case(
      "Update.update: turning Evaluation on turns Types on",
      `Quick,
      turning_evaluation_on_turns_types_on,
    ),
    test_case(
      "NutMenu.toggle: waiting_for across semantics and developer rows",
      `Quick,
      toggle_waiting_state,
    ),
    test_case(
      "Update.update: clicking a setting that waits for Types",
      `Quick,
      clicking_while_types_is_off,
    ),
    test_case(
      "Update.update: clicking Probe all while it waits for Evaluation",
      `Quick,
      clicking_probe_all_while_evaluation_is_off,
    ),
    test_case(
      "NutMenu.waiting_note: explains how to cancel a waiting setting",
      `Quick,
      waiting_note_text,
    ),
  ],
);
