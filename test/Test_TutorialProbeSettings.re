open Alcotest;
open Haz3lcore;
open Web;

let lesson = title => OneLessonPage.lesson(title);

let with_settings = f => {
  let saved = ProbeProj.Settings.s^;
  let autoprobe = ref(AutoProbe.Caret);
  let set_autoprobe = mode => autoprobe := mode;
  let enter = spec =>
    TutorialSlideInit.maybe_apply_on_change(~autoprobe=autoprobe^, spec)
    |> Option.iter(~f=set_autoprobe);
  ProbeProj.Settings.go(SetWindow(Many));
  ProbeProj.Settings.go(SetSampleBase(Calls));
  Exn.protect(
    ~finally=
      () => {
        enter(None);
        ProbeProj.Settings.s := saved;
      },
    ~f=() => f(autoprobe, enter),
  );
};

let check_settings = (label, autoprobe, expected_auto, window, colors) => {
  check(
    bool,
    label ++ " auto-probe",
    true,
    AutoProbe.equal(autoprobe^, expected_auto),
  );
  check(
    bool,
    label ++ " samples",
    true,
    Poly.equal(ProbeProj.Settings.s^.window, window),
  );
  check(
    bool,
    label ++ " colors",
    true,
    Poly.equal(ProbeProj.Settings.s^.sample_base, colors),
  );
};

let start_at_arithmetic = () => {
  let arithmetic =
    List.find_exn(TutorialSettings.lessons, ~f=l =>
      String.equal(l.title, "Probes / Arithmetic and Holes")
    );
  TutorialsMode.StoreTutorialKey.save(arithmetic.id);
};

let tests = (
  "TutorialProbeSettings",
  [
    test_case("other folders leave settings unchanged", `Quick, () =>
      with_settings((autoprobe, enter) => {
        TutorialText.all()
        |> List.filter(~f=s => !Tutorial.is_probes_lesson(s))
        |> List.iter(~f=(s: Tutorial.spec) => {
             enter(Some(s));
             check_settings(s.title, autoprobe, Caret, Many, Calls);
           })
      })
    ),
    test_case(
      "manual choices survive updates, but not lesson re-entry", `Quick, () =>
      with_settings((autoprobe, enter) => {
        let arithmetic = lesson("Probes / Arithmetic and Holes");
        enter(Some(arithmetic));
        check_settings("initial", autoprobe, Off, Single, Simple);
        autoprobe := All;
        ProbeProj.Settings.go(SetWindow(Many));
        ProbeProj.Settings.go(SetSampleBase(Hybrid));
        enter(Some(arithmetic));
        check_settings("same lesson", autoprobe, All, Many, Hybrid);
        enter(Some(lesson("Probes / Folding over a List")));
        check_settings("fold", autoprobe, All, Many, Simple);
        enter(Some(arithmetic));
        check_settings("re-enter", autoprobe, Off, Single, Simple);
      })
    ),
    test_case("leaving Probes restores the original settings", `Quick, () =>
      with_settings((autoprobe, enter) => {
        enter(Some(lesson("Probes / Arithmetic and Holes")));
        enter(Some(lesson("Probes / Bonus - Sample Colors")));
        check_settings("colors lesson", autoprobe, All, Many, Hybrid);
        enter(Some(lesson("Basics / Holes")));
        check_settings("back to Basics", autoprobe, Caret, Many, Calls);
        /* A second visit saves the user's new choices, not the first visit's. */
        autoprobe := Off;
        ProbeProj.Settings.go(SetWindow(Single));
        enter(Some(lesson("Probes / Folding over a List")));
        enter(None);
        check_settings("outside tutorials", autoprobe, Off, Single, Calls);
      })
    ),
    test_case(
      "undo out of Probes keeps the restored Auto Probe choice",
      `Quick,
      TestStore.with_clean_store(() =>
        with_settings((_autoprobe, _enter) => {
          start_at_arithmetic();
          let scratch = Test_Undo.mk_model();
          let changed =
            Test_Undo.apply(scratch, Globals(Set(SetAutoprobe(All))));
          let lesson =
            Test_Undo.apply(changed, Editors(SwitchMode(Tutorial)));
          let undone = Test_Undo.apply(lesson, Test_Undo.undo);
          check_settings(
            "on return",
            ref(undone.current.globals.settings.autoprobe_mode),
            Off,
            Many,
            Calls,
          );
          let refreshed = Test_Undo.apply(undone, Refresh);
          check_settings(
            "after undo",
            ref(refreshed.current.globals.settings.autoprobe_mode),
            Off,
            Many,
            Calls,
          );
        })
      ),
    ),
    test_case(
      "a Probes lesson preserves redo on entry and exit",
      `Quick,
      TestStore.with_clean_store(() =>
        with_settings((_autoprobe, _enter) => {
          start_at_arithmetic();
          let visit = (page, mode) => {
            let updated =
              History.Update.update(
                ~import_log=_ => (),
                ~get_log_and=_ => (),
                ~schedule_action=
                  _ => fail("navigation scheduled a separate action"),
                Editors(SwitchMode(mode)),
                page,
              );
            check(
              int,
              "no undo entry",
              0,
              Test_Undo.undo_len(updated.model),
            );
            check(int, "redo remains", 1, Test_Undo.redo_len(updated.model));
            updated.model;
          };
          let edited =
            Test_Undo.apply(Test_Undo.mk_model(), Test_Undo.insert("8"));
          let before = Test_Undo.apply(edited, Test_Undo.undo);
          let lesson = visit(before, Tutorial);
          let scratch = visit(lesson, Scratch);
          let restored = Test_Undo.apply(scratch, Test_Undo.redo);
          check(string, "Scratch edit", "8", Test_Undo.text_of(restored));
        })
      ),
    ),
    test_case("page startup initializes a saved Probes lesson", `Quick, () =>
      with_settings((autoprobe, _enter) => {
        let model =
          OneLessonPage.of_lesson(
            ~settings={
              ...Settings.Model.init,
              autoprobe_mode: autoprobe^,
            },
            lesson("Probes / Arithmetic and Holes"),
          );
        let started =
          Page.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => fail("startup scheduled a separate action"),
            Start,
            model,
          );
        check(
          bool,
          "startup applies auto-probe Off",
          true,
          AutoProbe.equal(started.model.globals.settings.autoprobe_mode, Off),
        );
        check(
          bool,
          "startup resets samples",
          true,
          Poly.equal(ProbeProj.Settings.s^.window, Single),
        );
        check(
          bool,
          "startup resets colors",
          true,
          Poly.equal(ProbeProj.Settings.s^.sample_base, Simple),
        );
      })
    ),
  ],
);
