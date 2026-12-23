open Alcotest;
open Js_of_ocaml;
open Web;
open Test_Undo;

/* The page sends its real worker requests. Play back the evaluator's
   answers through WorkerClient on the step chosen by the test. */

type page = {
  mutable model: CrashHandling.Model.t,
  scheduled: Queue.t(Page.Update.t),
};
let history = (page: page): History.Model.t => page.model.model.current;

/* The page would show the crash screen. */
exception Crashed(string);

/* One action, update and calculate, as Main applies it. */
let apply_one = (page: page, action: Page.Update.t) => {
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    CrashHandling.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  page.model =
    CrashHandling.Update.calculate(
      ~schedule_action,
      ~is_edited=updated.is_edit,
      ~dynamics=true,
      page.model,
      updated.model,
    );
  switch (CrashHandling.current_exception^) {
  | None => ()
  | Some(Update(msg) | Calculate(msg) | View(msg)) =>
    CrashHandling.current_exception := None;
    raise(Crashed(msg));
  };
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

let receive = message =>
  ignore(
    Js.Unsafe.meth_call(
      WorkerClient.get_worker(),
      "onmessage",
      [|
        Js.Unsafe.obj([|
          (
            "data",
            Js.Unsafe.inject(WorkerServer.Active.encode_response(message)),
          ),
        |]),
      |],
    ),
  );

let with_page = f =>
  Test_SaveLeft.with_clean_store(
    () => {
      let request = ref(None);
      let on_request = (_, message) => {
        let WorkerServer.ClientMessage.Evaluate(r) =
          WorkerServer.Active.decode_request(message);
        request := Some(r);
      };
      Js.Unsafe.set(
        Js.Unsafe.global,
        "on_worker_request",
        Js.wrap_callback(on_request),
      );
      let saved = CrashHandling.last_known_good^;
      let page = {
        model: {
          model: {
            current: mk_model(),
            future_log: [],
            past_log: [],
            replay_messages: [],
            replay_toggle: false,
          },
        },
        scheduled: Queue.create(),
      };
      let run = _ => {
        let req = Option.value_exn(request^);
        receive(Ack({ request_id: req.request_id }));
        settle(page);
      };
      let finish = () => {
        Option.iter(
          request^,
          ~f=req => {
            request := None;
            receive(
              Result({
                request_id: req.request_id,
                response:
                  List.map(req.batch, ~f=((k, v)) =>
                    (k, WorkerServer.evaluate_sync(v))
                  ),
                eval_time: Time_ns.Span.zero,
              }),
            );
          },
        );
        settle(page);
      };
      Exn.protect(
        ~f=() => f(page, ~run, ~finish),
        ~finally=
          () => {
            CrashHandling.last_known_good := saved;
            WorkerClient.cancel();
            Js.Unsafe.set(
              Js.Unsafe.global,
              "on_worker_request",
              Js.Unsafe.inject(Js.undefined),
            );
            CodeWithStatics.StaticsDebounce.timer_id := None;
            CodeWithStatics.StaticsDebounce.force_on_next := false;
          },
      );
    },
    (),
  );

let cell = (page: page): CellEditor.Model.t =>
  switch (history(page).current.editors) {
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
  text_of(history(page)),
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
          switch (history(page).current.editors) {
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
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run(1);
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
      "TheoremExerciseMode accepts Prelude results in student mode", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        act(page, Editors(SwitchMode(Exercises)));
        let thm_idx = Test_SaveLeft.index_of_kind(`Theorem);
        act(page, Editors(Exercises(SwitchExercise(thm_idx))));
        act(page, Editors(Exercises(TheoremExercise(RefreshStatics))));
        finish();
        let done_ =
          switch (history(page).current.editors) {
          | Exercises(m) =>
            switch (ExercisesMode.Model.get_current(m)) {
            | Theorem(t) => !EvalResult.Model.eval_is_pending(t.cells.prelude.result)
            | Code(_)
            | Derivation(_) => fail("not a theorem exercise")
            }
          | _ => fail("not in Exercises mode")
          };
        check(bool, "prelude finished in student mode", true, done_);
      })
    ),
  ],
);
