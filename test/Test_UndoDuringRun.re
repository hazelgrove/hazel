open Alcotest;
open Web;
open Test_Undo;

/* Undo and redo while the worker evaluates, and leaving a slide: the page
 * (History, with the mode's own calculate), the real WorkerClient and the real
 * worker, whose message loop the test runs slice by slice. */

type page = {
  mutable model: History.Model.t,
  scheduled: Queue.t(Page.Update.t),
};

/* One action, update and calculate, as Main applies it. */
let apply_one = (page: page, action: Page.Update.t) => {
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  page.model =
    History.Update.calculate(
      ~schedule_action,
      ~is_edited=updated.is_edit,
      ~dynamics=true,
      updated.model,
    );
};
let rec settle = page =>
  switch (Queue.dequeue(page.scheduled)) {
  | Some(action) =>
    apply_one(page, action);
    settle(page);
  | None => ()
  };
let act = (page, action) => {
  apply_one(page, action);
  settle(page);
};

/* The statics debounce fires. */
let refresh = page => act(page, Editors(Scratch(RefreshStatics)));

/* The store is empty, as a slide that is left is kept there. f gets the page,
 * a way to run some slices and hand the page what they post,
 * and one to run all that are left. */
let with_page = f =>
  Test_SaveLeft.with_clean_store(
    () =>
      Test_WorkerServer.Loop.with_client((~receive) => {
        let page = {
          model: mk_model(),
          scheduled: Queue.create(),
        };
        let run = n => {
          for (_ in 1 to n) {
            if (Test_WorkerServer.Loop.queued^ > 0) {
              Test_WorkerServer.Loop.run_slice();
            };
          };
          receive();
          settle(page);
        };
        let finish = () => {
          ignore(Test_WorkerServer.Loop.drain());
          receive();
          settle(page);
        };
        Exn.protect(
          ~f=() => f(page, ~run, ~finish),
          ~finally=
            () => {
              /* no timer fires while tests run */
              CodeWithStatics.StaticsDebounce.timer_id := None;
              CodeWithStatics.StaticsDebounce.force_on_next := false;
            },
        );
      }),
    (),
  );

let cell = (page: page): CellEditor.Model.t =>
  switch (page.model.current.editors) {
  | Scratch(m) =>
    switch (List.nth_exn(m.scratchpads, m.current).kind) {
    | Code({ editor, _ }) => editor
    | Drv(_) => fail("a derivation slide")
    }
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("not in Scratch mode")
  };

/* The program, and the value the page has for it. */
let shown = (page): (string, string) => (
  text_of(page.model),
  switch (Util.Calc.get_value(cell(page).result.result)) {
  | ResultOk({ result: { term: Atom(Int(n)), _ }, _ }) =>
    Bigint.to_string(n)
  | ResultOk(_) => "another value"
  | ResultFail(_) => "failed"
  | ResultPending(_) => "pending"
  },
);

let check_shown = (msg, expected, page) =>
  check(pair(string, string), msg, expected, shown(page));

let type_ = (page, text) =>
  String.iter(text, ~f=c => act(page, insert(String.of_char(c))));

let tests = (
  "Undo during a run",
  [
    /* An import cancels what runs only once the file is read. */
    test_case("An unreadable import leaves the run alone", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1 + 1");
        refresh(page);
        let in_flight = () => Option.is_some(WorkerClient.latest_request^);
        check(bool, "in flight before", true, in_flight());
        switch (
          act(
            page,
            Globals(FinishImportAll(Some(Keyless.File.of_string("(")))),
          )
        ) {
        | () => fail("read a file that is none")
        | exception (Yojson.Json_error(_)) => ()
        };
        check(bool, "in flight after", true, in_flight());
        finish();
        check_shown("finished", ("1 + 1", "2"), page);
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
        run(1);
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
        run(1);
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
        run(1);
        act(page, pin);
        finish();
        check_shown("with the pin", ("1", "1"), page);
        act(page, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* A drawer's fold is an undo step, but no edit: the run goes on under it,
       and undoing the fold drops the run, as undoing an edit does. */
    test_case("A fold during a run, undone and redone", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        let local = a => act(page, probe_local(page.model, a));
        let (open_, folds) = (
          () => probe(page.model).drawer_mode,
          () => List.length(probe(page.model).folds),
        );
        type_(page, "1");
        refresh(page);
        act(page, Globals(ActiveEditor(Probe(ToggleManual))));
        finish();
        type_(page, "2");
        refresh(page);
        run(1);
        check_shown("the edit runs", ("12", "pending"), page);
        let asked = WorkerClient.upcoming_request();
        local(SetDrawerMode(true));
        local(
          SetFold(
            {
              up: [],
              part: Some(List),
            },
            true,
          ),
        );
        check(pair(bool, int), "opened", (true, 1), (open_(), folds()));
        check(int, "no run for it", asked, WorkerClient.upcoming_request());
        finish();
        check_shown("the same run's result", ("12", "12"), page);
        act(page, undo);
        check(pair(bool, int), "undone", (true, 0), (open_(), folds()));
        finish();
        check_shown("after undo", ("12", "12"), page);
        act(page, undo);
        check(pair(bool, int), "closed", (false, 0), (open_(), folds()));
        finish();
        check_shown("after both", ("12", "12"), page);
        act(page, undo);
        refresh(page);
        finish();
        check_shown("after the edit's", ("1", "1"), page);
        for (_ in 1 to 3) {
          act(page, redo);
        };
        refresh(page);
        finish();
        check(pair(bool, int), "redone", (true, 1), (open_(), folds()));
        check_shown("after redo", ("12", "12"), page);
      })
    ),
    /* Not undo, but the page drops the run in the same way. */
    test_case(
      "A slide left while it runs gets its result on coming back", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        let slide =
          switch (page.model.current.editors) {
          | Scratch({ current, _ }) => current
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("not in Scratch mode")
          };
        type_(page, "1");
        refresh(page);
        run(1);
        act(page, Editors(Scratch(AddSlide)));
        finish();
        check_shown("another slide", ("?", "another value"), page);
        act(page, Editors(Scratch(SwitchSlide(slide))));
        finish();
        check_shown("back", ("1", "1"), page);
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
        run(1);
        Queue.enqueue(page.scheduled, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* Leaving a configuration slide while it runs must abandon its request so
       returning to it asks again instead of staying pending forever. */
    test_case(
      "A config slide left while it runs gets its result on coming back",
      `Quick,
      () =>
      with_page((page, ~run, ~finish) => {
        let config_status = () =>
          switch (page.model.current.editors) {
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
        act(page, Editors(SwitchMode(Config)));
        run(1);
        check(
          string,
          "first config slide running",
          "pending",
          config_status(),
        );
        act(page, Editors(Configuration(SwitchConfig(1))));
        finish();
        check(string, "second config slide finished", "ok", config_status());
        act(page, Editors(Configuration(SwitchConfig(0))));
        finish();
        check(string, "back on first config slide", "ok", config_status());
      })
    ),
    /* A failure before ReusePlan arrives (e.g. ACK timeout) must clear the
       previous version's probe/test dynamics rather than leaving them beside
       the error. */
    test_case(
      "A failure before ReusePlan clears stale dynamics from the old program",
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
    /* Deleting a mutant whose key is in flight must cancel the old request so
       WorkerClient.supersede does not carry the deleted mutant into the next
       batch. */
    test_case(
      "Deleting a running mutant does not carry its key into the next request",
      `Quick,
      () =>
      with_page((page, ~run, ~finish) => {
        act(page, Globals(Set(InstructorMode)));
        act(page, Editors(SwitchMode(Exercises)));
        finish();
        act(
          page,
          Editors(Exercises(Exercise(Instructor(AddBuggyImplementation)))),
        );
        run(1);
        let keys_before =
          switch (WorkerClient.latest_request^) {
          | Some({ request: { batch, _ }, _ }) => List.map(batch, ~f=fst)
          | None => fail("expected in-flight request after add mutant")
          };
        let n_mutants =
          switch (page.model.current.editors) {
          | Exercises(m) =>
            switch (ExercisesMode.Model.get_current(m)) {
            | Code(ex) => List.length(ex.cells.hidden_bugs)
            | Derivation(_)
            | Theorem(_) => fail("not a code exercise")
            }
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Config(_) => fail("not in Exercises mode")
          };
        let last_key =
          CodeExercise.key_for_statics(HiddenBugs(n_mutants - 1));
        check(
          bool,
          "added mutant is in flight",
          true,
          List.mem(keys_before, last_key, ~equal=String.equal),
        );
        act(
          page,
          Editors(
            Exercises(
              Exercise(
                Instructor(DeleteBuggyImplementation(n_mutants - 1)),
              ),
            ),
          ),
        );
        let keys_after =
          switch (WorkerClient.latest_request^) {
          | Some({ request: { batch, _ }, _ }) => List.map(batch, ~f=fst)
          | None => []
          };
        check(
          bool,
          "deleted mutant key is no longer in flight",
          false,
          List.mem(keys_after, last_key, ~equal=String.equal),
        );
      })
    ),
    /* Restoring a last_known_good snapshot captured while a run was pending
       must cancel the worker so the restored cell re-asks instead of staying
       pending forever. */
    test_case(
      "RestoreLastKnownGood re-asks an abandoned pending run", `Quick, () =>
      Test_WorkerServer.Loop.with_client((~receive) => {
        open Js_of_ocaml;
        let model =
          ref(
            CrashHandling.Model.{
              model: {
                current: mk_model(),
                future_log: [],
                past_log: [],
                replay_messages: [],
                replay_toggle: false,
              },
            },
          );
        let scheduled = Queue.create();
        let apply_one = action => {
          let schedule_action = Queue.enqueue(scheduled);
          let updated =
            CrashHandling.Update.update(
              ~import_log=_ => (),
              ~get_log_and=_ => (),
              ~schedule_action,
              action,
              model^,
            );
          model :=
            CrashHandling.Update.calculate(
              ~schedule_action,
              ~is_edited=updated.is_edit,
              ~dynamics=true,
              model^,
              updated.model,
            );
        };
        let rec settle = () =>
          switch (Queue.dequeue(scheduled)) {
          | Some(action) =>
            apply_one(action);
            settle();
          | None => ()
          };
        let act = action => {
          apply_one(action);
          settle();
        };
        let run = n => {
          for (_ in 1 to n) {
            if (Test_WorkerServer.Loop.queued^ > 0) {
              Test_WorkerServer.Loop.run_slice();
            };
          };
          receive();
          settle();
        };
        let finish = () => {
          ignore(Test_WorkerServer.Loop.drain());
          receive();
          settle();
        };
        let cell_status = () =>
          switch (model^.model.current.current.editors) {
          | Scratch(m) =>
            switch (List.nth_exn(m.scratchpads, m.current).kind) {
            | Code({ editor, _ }) =>
              switch (Util.Calc.get_value(editor.result.result)) {
              | ResultOk({ result: { term: Atom(Int(n)), _ }, _ }) =>
                Bigint.to_string(n)
              | ResultOk(_) => "another value"
              | ResultFail(_) => "failed"
              | ResultPending(_) => "pending"
              }
            | Drv(_) => fail("a derivation slide")
            }
          | Documentation(_)
          | Tutorial(_)
          | Exercises(_)
          | Config(_) => fail("not in Scratch mode")
          };
        let doc = Js.Unsafe.get(Js.Unsafe.global, "document");
        let orig_get_by_id = Js.Unsafe.get(doc, "getElementById");
        Exn.protect(
          ~f=
            () => {
              act(insert("1"));
              act(Editors(Scratch(RefreshStatics)));
              run(1);
              check(
                string,
                "pending before snapshot",
                "pending",
                cell_status(),
              );
              Js.Unsafe.set(
                doc,
                "getElementById",
                Js.Unsafe.inject(
                  Js.wrap_callback(_ =>
                    Js.Unsafe.obj([|
                      ("style", Js.Unsafe.inject(Js.Unsafe.obj([||]))),
                    |])
                  ),
                ),
              );
              ignore(
                CrashHandling.View.view(
                  ~get_log_and=_ => (),
                  ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
                  model^,
                ),
              );
              Js.Unsafe.set(doc, "getElementById", orig_get_by_id);
              act(insert("2"));
              act(Editors(Scratch(RefreshStatics)));
              finish();
              check(string, "new edit finished", "12", cell_status());
              act(Globals(RestoreLastKnownGood));
              finish();
              check(string, "restored cell evaluated", "1", cell_status());
            },
          ~finally=
            () => {
              Js.Unsafe.set(doc, "getElementById", orig_get_by_id);
              CrashHandling.current_exception := None;
              CodeWithStatics.StaticsDebounce.timer_id := None;
              CodeWithStatics.StaticsDebounce.force_on_next := false;
            },
        );
      })
    ),
    /* In student mode, TheoremExerciseMode's Prelude is read-only to the user
       but still receives evaluation results from the worker. */
    test_case(
      "TheoremExerciseMode accepts Prelude results in student mode", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        act(page, Editors(SwitchMode(Exercises)));
        let thm_idx =
          switch (page.model.current.editors) {
          | Exercises(m) =>
            switch (
              List.findi(m.exercises, ~f=(_, ex) =>
                switch (ex) {
                | Theorem(_) => true
                | Code(_)
                | Derivation(_) => false
                }
              )
            ) {
            | Some((idx, _)) => idx
            | None => fail("no theorem exercise in ExercisesMode")
            }
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Config(_) => fail("not in Exercises mode")
          };
        act(page, Editors(Exercises(SwitchExercise(thm_idx))));
        finish();
        let prelude_status =
          switch (page.model.current.editors) {
          | Exercises(m) =>
            switch (ExercisesMode.Model.get_current(m)) {
            | Theorem(t) =>
              switch (Util.Calc.get_value(t.cells.prelude.result.result)) {
              | ResultOk(_) => "ok"
              | ResultFail(_) => "failed"
              | ResultPending(_) => "pending"
              }
            | Code(_)
            | Derivation(_) => fail("not a theorem exercise")
            }
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Config(_) => fail("not in Exercises mode")
          };
        check(
          string,
          "prelude finished in student mode",
          "ok",
          prelude_status,
        );
      })
    ),
  ],
);
