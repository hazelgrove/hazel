open Alcotest;
open Haz3lcore;
open Web;

let lesson = title => OneLessonPage.lesson(title);

let with_settings = f => {
  let saved = ProbeProj.Settings.s^;
  let autoprobe = ref(AutoProbe.Caret);
  let set_autoprobe = mode => autoprobe := mode;
  let enter = spec =>
    TutorialSlideInit.maybe_apply_on_change(
      ~autoprobe=autoprobe^,
      ~set_autoprobe,
      spec,
    );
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
    test_case("page startup initializes a saved Probes lesson", `Quick, () =>
      with_settings((autoprobe, _enter) => {
        let settings = {
          ...Settings.Model.init,
          autoprobe_mode: autoprobe^,
        };
        let model =
          OneLessonPage.of_lesson(
            ~settings,
            lesson("Probes / Arithmetic and Holes"),
          );
        let requested = ref([]);
        let initial: History.Model.t = {
          current: model,
          undo_stack: [],
          redo_stack: [],
        };
        let update = (page, action) =>
          History.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=a => requested := [a, ...requested^],
            action,
            page,
          );
        let started = update(initial, Start);
        let ready =
          List.fold(
            List.rev(requested^),
            ~init=started.model,
            ~f=(page, action) => {
              let result = update(page, action);
              check(
                bool,
                "the log already has the arrival",
                false,
                result.logged,
              );
              result.model;
            },
          );
        check(
          bool,
          "startup sets auto-probe Off",
          true,
          AutoProbe.equal(ready.current.globals.settings.autoprobe_mode, Off),
        );
        check(
          int,
          "startup adds no undo step",
          0,
          List.length(ready.undo_stack),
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
