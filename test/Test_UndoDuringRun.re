open Alcotest;
open Js_of_ocaml;
open Web;
open Test_Undo;

/* The page sends its real worker requests. Play back the evaluator's
   answers through WorkerClient on the step chosen by the test. */

type page = {
  mutable model: CrashHandling.Model.t,
  scheduled: Queue.t(Page.Update.t),
  request: ref(option(WorkerServer.Request.t)),
};
let history = (page: page): History.Model.t => page.model.model.current;

/* The page would show the crash screen. */
exception Crashed(string);

/* One action, update and calculate, as Main applies it. */
let apply_one = (~after_update=_ => (), page: page, action: Page.Update.t) => {
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    CrashHandling.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  after_update({
    ...page,
    model: updated.model,
  });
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
let refresh_statics = (page): Page.Update.t =>
  switch (history(page).current.editors) {
  | Exercises(m) =>
    Editors(
      Exercises(
        switch (ExercisesMode.Model.get_current(m)) {
        | Code(_) => Exercise(RefreshStatics)
        | Theorem(_) => TheoremExercise(RefreshStatics)
        | Derivation(_) => Derivation(RefreshStatics)
        },
      ),
    )
  | Tutorial(_) => Editors(Tutorial(Tutorial(RefreshStatics)))
  | Config(_) => Editors(Configuration(RefreshStatics))
  | Scratch(_)
  | Documentation(_) => Editors(Scratch(RefreshStatics))
  };
let refresh = page => act(page, refresh_statics(page));
let fire_timer = page =>
  if (CodeWithStatics.StaticsDebounce.pending()) {
    refresh(page);
  };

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

let start = page =>
  Option.iter(page.request^, ~f=req =>
    receive(Ack({ request_id: req.request_id }))
  );
let complete = page =>
  Option.iter(
    page.request^,
    ~f=req => {
      page.request := None;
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

let with_page = f =>
  Test_SaveLeft.with_clean_store(
    () => {
      WorkerClient.cancel();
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
        request,
      };
      let run = _ => {
        start(page);
        settle(page);
      };
      let finish = () => {
        complete(page);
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
            Option.iter(CodeWithStatics.StaticsDebounce.timer_id^,
              ~f=id => Dom_html.window##clearTimeout(id));
            CodeWithStatics.StaticsDebounce.timer_id := None;
            CodeWithStatics.StaticsDebounce.force_on_next := false;
          },
      );
    },
    (),
  );

/* The cells of the open slide or exercise, by the worker's keys. */
let cells = (page: page): list((string, CellEditor.Model.t)) => {
  let derivation = (m: DerivationExerciseMode.Model.t) => {
    let cells = ref([]);
    DerivationExercise.map_stitched(
      (pos, cell) =>
        cells :=
          [(DerivationExercise.key_for_statics(pos), cell), ...cells^],
      m.cells,
    )
    |> ignore;
    cells^;
  };
  switch (history(page).current.editors) {
  | Scratch(m)
  | Documentation(m) =>
    switch (List.nth_exn(m.scratchpads, m.current).kind) {
    | Code({ editor, _ }) => [("", editor)]
    | Drv(m) => derivation(m)
    }
  | Exercises(m) =>
    switch (ExercisesMode.Model.get_current(m)) {
    | Code(m) =>
      let cells = ref([]);
      CodeExercise.map_stitched(
        (pos, cell) =>
          cells := [(CodeExercise.key_for_statics(pos), cell), ...cells^],
        m.cells,
      )
      |> ignore;
      cells^;
    | Derivation(m) => derivation(m)
    | Theorem({ cells: { prelude, lemmas, theorem }, _ }) => [
        ("prelude", prelude),
        ("lemmas", lemmas),
        ("theorem", theorem),
      ]
    }
  | Tutorial(m) =>
    let { user_impl, hidden_tests }: Tutorial.stitched(CellEditor.Model.t) =
      TutorialsMode.Model.get_current(m).cells;
    [
      (Tutorial.key_for_statics(YourImpl), user_impl),
      (Tutorial.key_for_statics(HiddenTests), hidden_tests),
    ];
  | Config(m) => [("", snd(ConfigurationMode.Model.get_current_config(m)))]
  };
};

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

/* What a user and the worker do, in any order. The page applies an answer only
 * at an `Apply`, so that one can wait while the user undoes. */
type step =
  | Digit(int)
  | Refresh /* the statics debounce fires */
  | Slice /* the worker starts */
  | Receive /* the page gets what the worker has posted */
  | Apply /* the page applies the first action that waits */
  | Undo
  | Redo
  | Pin
  | Evaluation /* turned on or off */
  | Slide(int)
  | New_slide
  | Mode(EditorMode.t)
  | Finish;

let show_step =
  fun
  | Digit(n) => Printf.sprintf("Digit(%d)", n)
  | Refresh => "Refresh"
  | Slice => "Slice"
  | Receive => "Receive"
  | Apply => "Apply"
  | Undo => "Undo"
  | Redo => "Redo"
  | Pin => "Pin"
  | Evaluation => "Evaluation"
  | Slide(n) => Printf.sprintf("Slide(%d)", n)
  | New_slide => "New_slide"
  | Mode(mode) => Printf.sprintf("Mode(%s)", EditorMode.show(mode))
  | Finish => "Finish";

/* The digits typed go to a number at the end, which is the program's value. */
let programs = [
  "",
  "let f(n) = n * 2 in f(3); ",
  /* The worker takes several slices for it. */
  "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in fib(9); ",
  "test 1 == 1 end; ",
];

let sessions = {
  open QCheck.Gen;
  let step =
    oneof_weighted([
      (18, map(n => Digit(n), int_range(1, 9))),
      (18, return(Refresh)),
      (12, return(Slice)),
      (12, return(Receive)),
      (12, return(Apply)),
      (18, return(Undo)),
      (8, return(Redo)),
      (2, return(Pin)),
      (4, return(Evaluation)),
      (8, map(n => Slide(n), int_bound(2))),
      (4, return(New_slide)),
      /* rare, as an exercise's cells take long */
      (1, map(m => Mode(m), oneof_list([EditorMode.Scratch, Exercises]))),
      (6, return(Finish)),
    ]);
  QCheck.make(
    ~print=
      ((program, steps)) =>
        Printf.sprintf(
          "%S, then %s",
          program,
          String.concat(~sep=", ", List.map(steps, ~f=show_step)),
        ),
    ~shrink=
      ((program, steps), yield) =>
        QCheck.Shrink.list(steps, steps => yield((program, steps))),
    pair(oneof_list(programs), list_size(int_range(4, 20), step)),
  );
};

/* A cell never shows the value of another program than its own, and once
 * everything has run it shows a value. `seen` has the programs and values that
 * were found right. */
let check_cells = (page, ~seen, ~settled) => {
  let evaluates = history(page).current.globals.settings.core.dynamics;
  List.iter(
    cells(page),
    ~f=((key, { editor, result, _ }: CellEditor.Model.t)) => {
      let { elaborated, info_map, targets, catch_up, _ }: Haz3lcore.CachedStatics.t =
        editor.statics;
      switch (EvalResult.Model.get_value(result)) {
      /* the statics' debounce holds back the run as well */
      | Some(_) when Option.is_some(catch_up) => ()
      | Some(_) when !evaluates =>
        fail(key ++ " has a value, but evaluation is off")
      | Some(value)
          when
            List.exists(seen^, ~f=((e, v)) =>
              phys_equal(e, elaborated) && phys_equal(v, value)
            ) =>
        ()
      | Some(value) =>
        let own =
          WorkerServer.evaluate_sync({
            expr: elaborated,
            eval_info_map:
              Language.EvalInfo.of_info_map(
                ~probe_all=false,
                ~targets,
                info_map,
              ),
            prev: Language.IncrEval.empty,
          });
        switch (own) {
        | Ok((own, _)) when Language.Exp.fast_equal(value, own) =>
          seen := [(elaborated, value), ...seen^]
        | Ok(_)
        | Error(_) => fail(key ++ " has the value of another program")
        };
      | None =>
        if (settled && evaluates) {
          fail(key ++ " waits for ever");
        }
      };
    },
  );
};

let ends_with_its_own_result = ((program, steps)) => {
  with_page((page, ~run as _, ~finish) => {
    let seen = ref([]);
    let apply_next = () =>
      Option.iter(Queue.dequeue(page.scheduled), ~f=a => apply_one(page, a));
    /* An answer can have a cell ask again: see that all is said. */
    let rec finish_all = () => {
      finish();
      if (Option.is_some(page.request^)) {
        finish_all();
      };
    };
    let settle_all = () => {
      refresh(page);
      finish_all();
      check_cells(page, ~seen, ~settled=true);
    };
    let take =
      fun
      | Digit(n) => apply_one(page, insert(Int.to_string(n)))
      | Refresh => apply_one(page, refresh_statics(page))
      | Slice => start(page)
      | Receive => complete(page)
      | Apply => apply_next()
      | Undo => apply_one(page, undo)
      | Redo => apply_one(page, redo)
      | Pin => apply_one(page, pin)
      | Evaluation => apply_one(page, Globals(Set(Dynamics)))
      | Slide(n) =>
        switch (history(page).current.editors) {
        | Scratch({ scratchpads, _ }) when n < List.length(scratchpads) =>
          apply_one(page, Editors(Scratch(SwitchSlide(n))))
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Exercises(_)
        | Config(_) => ()
        }
      | New_slide => apply_one(page, Editors(Scratch(AddSlide)))
      | Mode(mode) => apply_one(page, Editors(SwitchMode(mode)))
      | Finish => settle_all();
    act(page, Globals(ActiveEditor(Paste(program))));
    type_(page, "1");
    List.iter(
      steps,
      ~f=step => {
        take(step);
        check_cells(page, ~seen, ~settled=false);
      },
    );
    settle_all();
    /* and so with the states that undo brings back from while they ran */
    for (_ in 1 to 3) {
      apply_one(page, undo);
      settle_all();
    };
  });
  true;
};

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
    /* An import cancels what runs only once the file is read. */
    test_case("An unreadable import leaves the run alone", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1 + 1");
        refresh(page);
        let in_flight = () => Option.is_some(WorkerClient.latest_request^);
        check(bool, "in flight before", true, in_flight());
        switch (act(page, Globals(FinishImportAll(Some("("))))) {
        | () => fail("read a file that is none")
        | exception (Crashed(_)) => ()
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
        run(1);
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
        fire_timer(page);
        run(1);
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
            | Theorem(t) =>
              !EvalResult.Model.eval_is_pending(t.cells.prelude.result)
            | Code(_)
            | Derivation(_) => fail("not a theorem exercise")
            }
          | _ => fail("not in Exercises mode")
          };
        check(bool, "prelude finished in student mode", true, done_);
      })
    ),
  ]
  @ cells_that_go
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=500,
      "However runs are overtaken and undone, a cell gets its own result",
      sessions,
      ends_with_its_own_result,
    ),
);
