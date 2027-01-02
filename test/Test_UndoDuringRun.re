open Alcotest;
open Web;
open Test_Undo;
open PlayedWorker;

/* Cells that go for good while they run are not evaluated on: else the page
 * would wait for their programs too. An exercise and a log
 * take long to open. */
let cells_that_go = {
  let exercise: list(Page.Update.t) = [
    Globals(Set(InstructorMode)),
    Editors(SwitchMode(Exercises)),
    Editors(Exercises(Exercise(Instructor(AddBuggyImplementation)))),
  ];
  let map_drv = (f): Page.Update.t =>
    Editors(Scratch(DrvAction(MapEditor(f))));
  let derivation: list(Page.Update.t) = [
    Editors(Scratch(AddDrvSlide)),
    map_drv(DerivationExercise.add_abbr(~index=0)),
  ];
  let import =
    lazy(
      Test_SaveLeft.with_clean_store(
        Test_SaveLeft.file_without_documentation,
        (),
      )
    );
  let cases:
    list((string, speed_level, list(Page.Update.t), unit => Page.Update.t)) = [
    (
      "a mutant is deleted",
      `Quick,
      exercise,
      () =>
        Editors(
          Exercises(Exercise(Instructor(DeleteBuggyImplementation(0)))),
        ),
    ),
    (
      "an exercise is reset",
      `Slow,
      exercise,
      () => Editors(Exercises(ResetExercise)),
    ),
    (
      "a tree is deleted",
      `Quick,
      derivation,
      () => map_drv(DerivationExercise.del_premise(~pos=Trees(0, Value))),
    ),
    (
      "a derivation is reset",
      `Quick,
      derivation,
      () => Editors(Scratch(ResetCurrent)),
    ),
    ("another mode", `Slow, exercise, () => Editors(SwitchMode(Scratch))),
    (
      "an import",
      `Quick,
      derivation,
      () => Globals(FinishImportAll(Some(Lazy.force(import)))),
    ),
    (
      "a log's import",
      `Slow,
      derivation,
      () => Globals(Log(FinishImport(Some(Lazy.force(import))))),
    ),
  ];
  List.map(
    ~f=
      ((what, speed, before, action)) =>
        test_case(
          "Cells in flight go for good: " ++ what,
          speed,
          () => {
            let action = action();
            with_page((page, ~run as _, ~finish as _) => {
              List.iter(before, ~f=act(page));
              fire_timer(page);
              let in_flight = () =>
                switch (WorkerClient.latest_request^) {
                | None => []
                | Some({ request: { batch, _ }, _ }) =>
                  List.map(batch, ~f=fst)
                };
              let gone = keys => {
                let here = List.map(cells(page), ~f=fst);
                List.filter(keys, ~f=k =>
                  !List.mem(here, k, ~equal=String.equal)
                );
              };
              let ran = in_flight();
              act(page, action);
              check(bool, "some ran", false, List.is_empty(gone(ran)));
              check(list(string), "none does now", [], gone(in_flight()));
            });
          },
        ),
    cases,
  );
};

let tests = (
  "Undo during a run",
  [
    test_case(
      "Revert after an unreadable import can finish the run", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1 + 1");
        refresh(page);
        let in_flight = () => Option.is_some(WorkerClient.latest_request^);
        check(bool, "in flight before", true, in_flight());
        let on_error_screen = action =>
          switch (apply_one(page, action)) {
          | () => fail("expected the import error screen")
          | exception (Crashed(_)) => ()
          };
        on_error_screen(Globals(FinishImportAll(Some("("))));
        check(bool, "in flight after", true, in_flight());
        complete(page);
        on_error_screen(Queue.dequeue_exn(page.scheduled));
        check(bool, "worker finished", false, in_flight());
        check_shown("answer dropped", ("1 + 1", "pending"), page);
        act(page, Globals(ClearException));
        finish();
        check_shown("after revert", ("1 + 1", "2"), page);
      })
    ),
    test_case(
      "The undone program's result is not the restored one's", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        finish();
        check_shown("before", ("1", "1"), page);
        type_(page, "2");
        refresh(page);
        run();
        check_shown("the edit runs", ("12", "pending"), page);
        act(page, undo);
        refresh(page);
        finish();
        check_shown("after undo", ("1", "1"), page);
        act(page, redo);
        refresh(page);
        finish();
        check_shown("after redo", ("12", "12"), page);
      })
    ),
    test_case(
      "A restored state whose run was overtaken gets its result", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run();
        check_shown("it runs", ("1", "pending"), page);
        type_(page, "2");
        refresh(page);
        finish();
        check_shown("the next edit's result", ("12", "12"), page);
        act(page, undo);
        refresh(page);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* Its request was answered, but to the state with the pin. */
    test_case(
      "A restored state whose run has ended since gets its result", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run();
        act(page, pin);
        finish();
        check_shown("with the pin", ("1", "1"), page);
        act(page, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* Not undo, but the page drops the run in the same way. */
    test_case(
      "A slide left while it runs gets its result on coming back", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        let slide =
          switch (history(page).current.editors) {
          | Scratch({ current, _ }) => current
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("not in Scratch mode")
          };
        type_(page, "1");
        refresh(page);
        run();
        act(page, Editors(Scratch(AddSlide)));
        fire_timer(page);
        finish();
        check_shown("another slide", ("?", "another value"), page);
        act(page, Editors(Scratch(SwitchSlide(slide))));
        fire_timer(page);
        finish();
        check_shown("back", ("1", "1"), page);
        /* and between two that are there, each leaving the other's run */
        let other = slide + 1;
        type_(page, "2");
        refresh(page);
        act(page, Editors(Scratch(SwitchSlide(other))));
        fire_timer(page);
        type_(page, "3");
        refresh(page);
        act(page, Editors(Scratch(SwitchSlide(slide))));
        fire_timer(page);
        finish();
        check_shown("the first", ("12", "12"), page);
        act(page, Editors(Scratch(SwitchSlide(other))));
        fire_timer(page);
        finish();
        check_shown("the other", ("3", "3"), page);
      })
    ),
    /* The result comes in between the undo key and the page's handling it. */
    test_case("A result on its way to the undone state is dropped", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        finish();
        type_(page, "2");
        refresh(page);
        run();
        Queue.enqueue(page.scheduled, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    test_case(
      "Undo behind a Shortcuts answer restores the bindings and redo",
      `Slow,
      () =>
      with_page((page, ~run as _, ~finish) => {
        let bindings = () =>
          history(page).current.globals.settings.shortcut_overrides;
        let cleared_program =
          Language.IdTagged.FreshGrammar.Exp.(
            tuple_entries(
              List.map(ShortcutAction.populated_sections, ~f=s =>
                labeled(
                  ShortcutAction.section_label(s),
                  tuple_entries(
                    List.map(ShortcutAction.in_section(s), ~f=a =>
                      labeled(
                        ShortcutAction.label(a),
                        Language.BuiltinsADT.Shortcut.exp_of_binding(Unbound),
                      )
                    ),
                  ),
                )
              ),
            )
          )
          |> Haz3lcore.ExpToSegment.exp_to_segment(
               ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
               ~settings=
                 Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
             )
          |> Haz3lcore.Printer.of_segment;
        act(page, Editors(ShowConfig(Shortcuts)));
        fire_timer(page);
        finish();
        let original = bindings();
        let cleared = List.map(original, ~f=((name, _)) => (name, None));
        act(page, Test_SaveLeft.config_cell);
        check(bool, "built-in bindings", false, List.is_empty(original));
        check(
          bool,
          "built-in slide binds some keys",
          true,
          List.exists(original, ~f=((_, key)) => Option.is_some(key)),
        );
        act(page, Globals(ActiveEditor(Select(All))));
        act(page, Globals(ActiveEditor(Paste(cleared_program))));
        let edited_text = text_of(history(page));
        refresh(page);
        complete(page);
        Queue.enqueue(page.scheduled, undo);
        let autosave = ref(false);
        apply_one(
          ~on_edit=() => autosave := true,
          page,
          Queue.dequeue_exn(page.scheduled),
        );
        check(
          list(pair(string, option(string))),
          "the answer clears the bindings",
          cleared,
          bindings(),
        );
        check(bool, "save the new bindings", true, autosave^);
        settle(page);
        check(
          list(pair(string, option(string))),
          "restored bindings",
          original,
          bindings(),
        );
        check(int, "can redo the paste", 1, redo_len(history(page)));
        act(page, redo);
        check(
          string,
          "redone program",
          edited_text,
          text_of(history(page)),
        );
        check(
          list(pair(string, option(string))),
          "redone bindings",
          cleared,
          bindings(),
        );
      })
    ),
    /* Leaving a configuration slide while it runs must abandon its request so
       returning to it asks again instead of staying pending forever. */
    test_case(
      "A config slide left while it runs gets its result on coming back",
      `Slow,
      () =>
      with_page((page, ~run, ~finish) => {
        let config_status = () =>
          switch (history(page).current.editors) {
          | Config(m) =>
            let (_, c) = ConfigurationMode.Model.get_current_config(m);
            switch (Util.Calc.get_value(c.result.result)) {
            | ResultOk(_) => "ok"
            | ResultFail(_) => "fail"
            | ResultPending(_) => "pending"
            };
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_) => fail("not in Config mode")
          };
        ConfigurationMode.StoreConfig.save(
          Test_ConfigurationMode.small_slides(),
        );
        act(page, Editors(SwitchMode(Config)));
        fire_timer(page);
        run();
        check(
          string,
          "first config slide running",
          "pending",
          config_status(),
        );
        act(page, Editors(Configuration(SwitchConfig(1))));
        fire_timer(page);
        finish();
        check(string, "second config slide finished", "ok", config_status());
        act(page, Editors(Configuration(SwitchConfig(0))));
        fire_timer(page);
        finish();
        check(string, "back on first config slide", "ok", config_status());
      })
    ),
    /* A failure before the acknowledgement arrives (e.g. ACK timeout) must clear the
       previous version's probe/test dynamics rather than leaving them beside
       the error. */
    test_case(
      "A failure before the acknowledgement clears stale dynamics from the old program",
      `Quick,
      () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "test 1 == 1 end");
        refresh(page);
        finish();
        check(
          option(int),
          "passing test before edit",
          Some(1),
          Option.map(EvalResult.Model.test_results(cell(page).result), ~f=t =>
            t.passing
          ),
        );
        type_(page, "; 2");
        refresh(page);
        switch (WorkerClient.latest_request^) {
        | None => fail("expected in-flight request")
        | Some({ request, callbacks, _ }) =>
          WorkerClient.latest_request := None;
          callbacks.on_timeout(request.batch);
        };
        settle(page);
        check_shown("failed", ("test 1 == 1 end; 2", "failed"), page);
        check(
          option(int),
          "no stale test results from old version",
          None,
          Option.map(EvalResult.Model.test_results(cell(page).result), ~f=t =>
            t.passing
          ),
        );
      })
    ),
    /* Restoring a last_known_good snapshot captured while a run was pending
       must cancel the worker so the restored cell re-asks instead of staying
       pending forever. */
    test_case(
      "RestoreLastKnownGood re-asks an abandoned pending run", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run();
        check_shown("before the snapshot", ("1", "pending"), page);
        /* The page is known to be good once it is on the screen. */
        Test_EditSequence.with_fake_dom(() =>
          ignore(
            CrashHandling.View.view(
              ~get_log_and=_ => (),
              ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
              page.model,
            ),
          )
        );
        type_(page, "2");
        refresh(page);
        finish();
        check_shown("the edit", ("12", "12"), page);
        act(page, Globals(RestoreLastKnownGood));
        finish();
        check_shown("restored", ("1", "1"), page);
      })
    ),
    /* In student mode, TheoremExerciseMode's Prelude is read-only to the user
       but still receives evaluation results from the worker. */
    test_case(
      "TheoremExerciseMode accepts Prelude results in student mode", `Slow, () =>
      with_page((page, ~run as _, ~finish) => {
        act(page, Editors(SwitchMode(Exercises)));
        let thm_idx = Test_SaveLeft.index_of_kind(`Theorem);
        act(page, Editors(Exercises(SwitchExercise(thm_idx))));
        act(page, Editors(Exercises(TheoremExercise(RefreshStatics))));
        finish();
        let prelude =
          List.Assoc.find_exn(cells(page), "prelude", ~equal=String.equal);
        check(
          bool,
          "prelude has a value",
          true,
          Option.is_some(EvalResult.Model.get_value(prelude.result)),
        );
      })
    ),
  ]
  @ cells_that_go,
);
