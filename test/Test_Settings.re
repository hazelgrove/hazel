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

let toggles = settings => {
  let globals = Globals.Model.init(~settings, ());
  [NutMenu.semantics(~globals), NutMenu.developer(~globals)]
  |> List.concat_map(~f=(section: NutMenu.section) => section.s_rows)
  |> List.filter_map(~f=row =>
       switch (row) {
       | NutMenu.Toggle(item) => Some(item)
       | Choice(_, _, _)
       | Action(_, _, _) => None
       }
     );
};

/* A switch shows the saved choice and waits exactly while it cannot run. */
let shows_choice = (row: NutMenu.setting_item, chosen, effective) => {
  check(bool, row.name ++ " checked", chosen, row.active);
  check(
    bool,
    row.name ++ " in effect",
    effective,
    row.active && List.is_empty(row.waiting_for),
  );
  if (!chosen) {
    check(list(string), row.name ++ " unchecked", [], row.waiting_for);
  };
};

/* Clearing changes only the choice. Checking also enables what it needs. */
let click_changes_only_choice_and_prerequisites =
    (
      settings: Settings.Model.t,
      row: NutMenu.setting_item,
      chosen,
      toggled: CoreSettings.t,
    ) => {
  let expected =
    if (chosen) {
      toggled;
    } else if (String.equal(row.name, "Probe all")) {
      {
        ...toggled,
        statics: true,
        dynamics: true,
      };
    } else {
      {
        ...toggled,
        statics: true,
      };
    };
  check(
    testable(CoreSettings.pp, Poly.equal),
    row.name ++ " click",
    expected,
    update(row.setting, settings).core,
  );
};

let check_rows = (core: CoreSettings.t) => {
  let settings = {
    ...Settings.Model.init,
    core,
  };
  let rows = toggles(settings);
  let verify = (name, chosen, effective, toggled) => {
    let row =
      List.find_exn(rows, ~f=(r: NutMenu.setting_item) =>
        String.equal(r.name, name)
      );
    shows_choice(row, chosen, effective);
    click_changes_only_choice_and_prerequisites(
      settings,
      row,
      chosen,
      toggled,
    );
  };
  verify(
    "Types",
    core.statics,
    core.statics,
    {
      ...core,
      statics: !core.statics,
    },
  );
  verify(
    "Evaluation",
    core.dynamics,
    CoreSettings.evaluating(core),
    {
      ...core,
      dynamics: !core.dynamics,
    },
  );
  verify(
    "Warnings",
    core.display_warnings,
    CoreSettings.showing_warnings(core),
    {
      ...core,
      display_warnings: !core.display_warnings,
    },
  );
  verify(
    "Code completion",
    core.assist,
    CoreSettings.completing(core),
    {
      ...core,
      assist: !core.assist,
    },
  );
  verify(
    "Elaboration",
    core.elaborate,
    CoreSettings.elaborating(core),
    {
      ...core,
      elaborate: !core.elaborate,
    },
  );
  verify(
    "Probe all",
    core.probe_all,
    CoreSettings.probing_all(core),
    {
      ...core,
      probe_all: !core.probe_all,
    },
  );
};

let toggle_waiting_state = () => {
  let waiting_rows = settings =>
    toggles(settings)
    |> List.filter_map(~f=(row: NutMenu.setting_item) =>
         List.is_empty(row.waiting_for)
           ? None : Some((row.name, row.waiting_for))
       );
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

/* Only explicit probes remain while waiting. Resuming restores the same
   target IDs and captured bindings as fresh statics. */
let probe_all_targets_follow_evaluation = (text, explicit) => {
  let zipper =
    Haz3lcore.Parser.to_zipper(text, ~root=Exp) |> Option.value_exn;
  let probing = update(ProbeAll, Settings.Model.init);
  let waiting = update(Dynamics, probing);
  let fresh = (settings: Settings.Model.t) =>
    Haz3lcore.CachedStatics.init(
      ~settings=settings.core,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      ~root=Exp,
      zipper,
    );
  let refresh = (settings: Settings.Model.t) =>
    Haz3lcore.CachedStatics.with_targets(~settings=settings.core, zipper);
  let statics = fresh(probing);
  let off = refresh(waiting, statics);
  let resumed = refresh(probing, off);
  let count = (s: Haz3lcore.CachedStatics.t) =>
    Language.Id.Map.length(s.targets);
  check(
    bool,
    "setup: ambient targets present",
    true,
    count(statics) > explicit,
  );
  check(int, "only explicit targets while waiting", explicit, count(off));
  check(
    bool,
    "waiting targets match fresh statics",
    true,
    Language.Sample.equal_targets(off.targets, fresh(waiting).targets),
  );
  check(
    bool,
    "resumed targets match fresh statics",
    true,
    Language.Sample.equal_targets(statics.targets, resumed.targets),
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

/* All combinations of Types and the five choices that depend on it. */
let all_choices = () =>
  for (mask in 0 to 63) {
    let bit = n => mask land 1 lsl n != 0;
    check_rows({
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

/* The first request on resume must match fresh statics for the current source. */
let resume_during_debounce = (~edit, on: Settings.Model.t, action) => {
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
  let original = source("1");
  let cell =
    CellEditor.Model.mk(original)
    |> calculate(on, Force)
    |> calculate(off, Force);
  let back = update(action, off);
  let current =
    if (edit) {
      /* An ordinary calculation resumes with a source edit pending. */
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
        |> calculate(~is_edited=false, back, Normal);
      edited;
    } else {
      /* The off refresh finished. The setting click itself is deferred. */
      let _ = calculate(back, Defer, cell);
      original;
    };
  let fresh =
    Haz3lcore.CachedStatics.init(
      ~settings=on.core,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      ~root=Exp,
      current.state.zipper,
    );
  switch (requests^) {
  | [resumed, initial] =>
    let equal = Language.Exp.fast_equal_with_annotations;
    check(
      bool,
      "fresh program is not the placeholder",
      false,
      equal(Haz3lcore.CachedStatics.empty.elaborated, fresh.elaborated),
    );
    check(bool, "source unchanged", !edit, equal(initial, fresh.elaborated));
    check(
      bool,
      "first request uses the current program",
      true,
      equal(fresh.elaborated, resumed),
    );
  | _ => fail("expected initial and resumed requests")
  };
};

/* A forced refresh on resume must leave no timer behind, in single-cell or stitched modes. */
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
  let theorem_model: TheoremExerciseMode.Model.t = {
    id: Util.Id.invalid,
    title: "test",
    module_name: "Test",
    prompt: "",
    max_points: 0,
    cells: {
      prelude: editor,
      lemmas: editor,
      theorem: editor,
    },
    editing_flags: TheoremExerciseMode.Model.editing_flags_false,
  };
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
        let on = update(Dynamics, off).core;
        let _ =
          ScratchMode.Update.calculate(
            ~settings=on,
            ~is_edited=true,
            ~autoprobe_mode=Off,
            ~schedule_action=_ => (),
            {
              current: 0,
              scratchpads: [pad],
            },
          );
        check(
          bool,
          "scratch: no second refresh scheduled",
          false,
          D.pending(),
        );
        let _ =
          TheoremExerciseMode.Update.calculate(
            ~settings=on,
            ~is_edited=true,
            ~autoprobe_mode=Off,
            ~schedule_action=_ => (),
            theorem_model,
          );
        check(
          bool,
          "stitched: no second refresh scheduled",
          false,
          D.pending(),
        );
      },
  );
};

let tests = (
  "Settings",
  [
    test_case("Scratch: one refresh on resume", `Quick, one_refresh),
    test_case(
      "Settings rows preserve choices and enable prerequisites",
      `Quick,
      all_choices,
    ),
    test_case("CellEditor: resume during debounce", `Quick, () => {
      List.iter(
        [false, true],
        ~f=edit => {
          resume_during_debounce(~edit, Settings.Model.init, Statics);
          resume_during_debounce(~edit, Settings.Model.init, Dynamics);
          resume_during_debounce(
            ~edit,
            update(Elaborate, Settings.Model.init),
            Dynamics,
          );
        },
      )
    }),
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
      () => {
        probe_all_targets_follow_evaluation("let a = 1 in a + 1", 0);
        probe_all_targets_follow_evaluation("let a = 1 in ^^probe(a + 1)", 1);
      },
    ),
    test_case(
      "Missing prerequisites across Semantics and Developer rows",
      `Quick,
      toggle_waiting_state,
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
