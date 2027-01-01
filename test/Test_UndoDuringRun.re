open Alcotest;
open Web;
open Test_Undo;

/* Undo and redo while the worker evaluates, and leaving a slide: the page as
 * Main has it (CrashHandling around History, with the mode's own calculate),
 * the real WorkerClient and the real worker, whose message loop the test runs
 * slice by slice. */

type page = {
  mutable model: CrashHandling.Model.t,
  scheduled: Queue.t(Page.Update.t),
  /* the page gets what the worker has posted, and applies nothing yet */
  receive: unit => unit,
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
let refresh_statics = (page): Page.Update.t =>
  switch (history(page).current.editors) {
  | Exercises(_) => Editors(Exercises(Exercise(RefreshStatics)))
  | Scratch(_)
  | Documentation(_) => Editors(Scratch(RefreshStatics))
  | Tutorial(_) => Editors(Tutorial(Tutorial(RefreshStatics)))
  | Config(_) => Editors(Configuration(RefreshStatics))
  };
let refresh = page => act(page, refresh_statics(page));

/* f gets the page, a way to run some slices and hand the page what they post,
 * and one to run all that are left. */
let with_page = f =>
  Test_SaveLeft.with_clean_store(
    () =>
      Test_WorkerServer.Loop.with_client((~receive) => {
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
          receive,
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
        /* What comes before the pause that ends an edit is dropped, and asked
           for again after it. */
        let finish = () => {
          let drain = () => {
            ignore(Test_WorkerServer.Loop.drain());
            receive();
            settle(page);
          };
          drain();
          refresh(page);
          drain();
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

let open_configs = (page, ~current=?, programs) => {
  let model = with_configs(~current?, history(page), programs);
  page.model = {
    model: {
      ...page.model.model,
      current: model,
    },
  };
  act(page, MakeActive(Configuration(Cell(MainEditor))));
};

/* What a user and the worker do, in any order. The page applies an answer only
 * at an `Apply`, so that one can wait while the user undoes. */
type step =
  | Digit(int)
  | Refresh /* the statics debounce fires */
  | Slice /* the worker runs one */
  | Receive /* the page gets what the worker has posted */
  | Apply /* the page applies the first action that waits */
  | Undo
  | Redo
  | Pin
  | Evaluation /* turned on or off */
  | Slide(int) /* or configuration */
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

type start =
  | Program(string)
  | Configs;

/* The digits typed go to a number at the end, which is the program's value, or
   into the key of a shortcut. */
let starts = [
  Program(""),
  Program("let f(n) = n * 2 in f(3); "),
  /* The worker takes several slices for it. */
  Program(
    "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in fib(9); ",
  ),
  Program("test 1 == 1 end; "),
  Configs,
];
/* The real Shortcuts slide, as a table of any other type has no value; but
   without its projectors, which the caret would pass. It is at the end of the
   key of Undo. */
let open_shortcuts = page => {
  let program =
    String.substr_replace_all(
      ConfigurationMode.Model.default_source(Shortcuts).backup_text,
      ~pattern="^^keybinding(",
      ~with_="(",
    );
  open_configs(page, ~current=1, ["1", program]);
  let key = {|"z|};
  let undo = String.substr_index_exn(program, ~pattern="Undo = ");
  let upto = String.substr_index_exn(program, ~pos=undo, ~pattern=key);
  let before = String.prefix(program, upto + String.length(key));
  let point: Util.Point.t = {
    row: String.count(before, ~f=Char.equal('\n')),
    col: String.length(List.last_exn(String.split(before, ~on='\n'))),
  };
  act(page, Globals(ActiveEditor(Move(Point(point, None)))));
};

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
  /* An edit comes between a result and its turn: rare among single steps. */
  let overtaken_run =
    map(
      n =>
        [Digit(n), Refresh, Slice, Slice, Slice, Receive]
        @ [Digit(n), Apply, Apply],
      int_range(1, 9),
    );
  let steps =
    map(
      List.concat,
      list_size(
        int_range(3, 15),
        oneof_weighted([
          (12, map(step => [step], step)),
          (1, overtaken_run),
        ]),
      ),
    );
  QCheck.make(
    ~print=
      ((start, steps)) =>
        Printf.sprintf(
          "%s, then %s",
          switch (start) {
          | Program(program) => Printf.sprintf("%S", program)
          | Configs => "the configuration slides"
          },
          String.concat(~sep=", ", List.map(steps, ~f=show_step)),
        ),
    ~shrink=
      ((start, steps), yield) =>
        QCheck.Shrink.list(steps, steps => yield((start, steps))),
    pair(oneof_list(starts), steps),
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
      let { elaborated, info_map, targets, _ }: Haz3lcore.CachedStatics.t =
        editor.statics;
      switch (EvalResult.Model.get_value(result)) {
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
                ~pinned=None,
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

let overrides = page =>
  history(page).current.globals.settings.shortcut_overrides;

/* The table of shortcuts is that of the open slide's value. Without a value,
 * what the worker and the page do by themselves leaves it alone. */
let check_shortcuts = (page, ~before, ~by_user) => {
  let expected =
    switch (Editors.Model.shortcut_overrides(history(page).current.editors)) {
    | Some(_) as own => own
    | None => by_user ? None : Some(before)
    };
  Option.iter(
    expected,
    ~f=
      check(
        list(pair(string, option(string))),
        "the table of shortcuts",
        _,
        overrides(page),
      ),
  );
};

/* While an edit waits for its check, what comes is of the program before it,
 * and no cell takes it. */
let check_waiting = (page, ~before: list((string, CellEditor.Model.t))) =>
  List.iter(
    cells(page), ~f=((key, { editor, result }: CellEditor.Model.t)) =>
    if (Option.is_some(editor.statics.catch_up)) {
      let old = List.Assoc.find(before, key, ~equal=String.equal);
      let value = EvalResult.Model.get_value;
      if (!
            Option.equal(
              phys_equal,
              value(result),
              Option.bind(old, ~f=old => value(old.result)),
            )) {
        fail(key ++ " has a value that an edit overtook");
      };
    }
  );

let overtaken =
  QuickAndSlow.aim(~minimum=20, "results came while an edit waited");

let ends_with_its_own_result = ((start, steps)) => {
  with_page((page, ~run as _, ~finish) => {
    let seen = ref([]);
    let apply_next = () => {
      switch (Queue.peek(page.scheduled)) {
      | Some(
          Editors(
            Scratch(CellAction(ResultAction(Answer(_, UpdateResult(_))))) |
            Configuration(
              CellAction(ResultAction(Answer(_, UpdateResult(_)))),
            ),
          ),
        )
          when
            List.exists(cells(page), ~f=((_, cell: CellEditor.Model.t)) =>
              Option.is_some(cell.editor.statics.catch_up)
            ) =>
        QuickAndSlow.reach(overtaken)
      | _ => ()
      };
      Option.iter(Queue.dequeue(page.scheduled), ~f=apply_one(page));
    };
    /* An answer can have a cell ask again: see that all is said. */
    let rec finish_all = () => {
      finish();
      if (Test_WorkerServer.Loop.queued^ > 0) {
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
      | Slice =>
        if (Test_WorkerServer.Loop.queued^ > 0) {
          Test_WorkerServer.Loop.run_slice();
        }
      | Receive => page.receive()
      | Apply => apply_next()
      | Undo => apply_one(page, undo)
      | Redo => apply_one(page, redo)
      | Pin => apply_one(page, pin)
      | Evaluation => apply_one(page, Globals(Set(Dynamics)))
      | Slide(n) =>
        switch (history(page).current.editors) {
        | Scratch({ scratchpads, _ }) when n < List.length(scratchpads) =>
          apply_one(page, Editors(Scratch(SwitchSlide(n))))
        | Config({ configs, _ }) when n < List.length(configs) =>
          apply_one(page, Editors(Configuration(SwitchConfig(n))))
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Exercises(_)
        | Config(_) => ()
        }
      | New_slide =>
        switch (history(page).current.editors) {
        | Config(_) => ()
        | Scratch(_)
        | Documentation(_)
        | Tutorial(_)
        | Exercises(_) => apply_one(page, Editors(Scratch(AddSlide)))
        }
      | Mode(mode) => apply_one(page, Editors(SwitchMode(mode)))
      | Finish => settle_all();
    let by_user =
      fun
      | Slice
      | Receive
      | Apply
      | Refresh => false
      | Finish
      | Digit(_)
      | Undo
      | Redo
      | Pin
      | Evaluation
      | Slide(_)
      | New_slide
      | Mode(_) => true;
    switch (start) {
    | Program(program) => act(page, Globals(ActiveEditor(Paste(program))))
    | Configs => open_shortcuts(page)
    };
    type_(page, "1");
    List.iter(
      steps,
      ~f=step => {
        let before = overrides(page);
        let cells_before = cells(page);
        take(step);
        if (!by_user(step)) {
          check_waiting(page, ~before=cells_before);
        };
        check_cells(page, ~seen, ~settled=false);
        check_shortcuts(page, ~before, ~by_user=by_user(step));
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
  let import = import_json(Settings.Model.init);
  let cases: list((string, speed_level, list(Page.Update.t), Page.Update.t)) = [
    (
      "a mutant is deleted",
      `Quick,
      exercise,
      Editors(
        Exercises(Exercise(Instructor(DeleteBuggyImplementation(0)))),
      ),
    ),
    (
      "an exercise is reset",
      `Slow,
      exercise,
      Editors(Exercises(ResetExercise)),
    ),
    (
      "a tree is deleted",
      `Quick,
      derivation,
      map_drv(DerivationExercise.del_premise(~pos=Trees(0, Value))),
    ),
    (
      "a derivation is reset",
      `Quick,
      derivation,
      Editors(Scratch(ResetCurrent)),
    ),
    ("another mode", `Slow, exercise, Editors(SwitchMode(Scratch))),
    (
      "an import",
      `Quick,
      derivation,
      Globals(FinishImportAll(Some(import))),
    ),
    (
      "a log's import",
      `Slow,
      derivation,
      Globals(Log(FinishImport(Some(import)))),
    ),
  ];
  List.map(
    ~f=
      ((what, speed, before, action)) =>
        test_case("Cells in flight go for good: " ++ what, speed, () =>
          with_page((page, ~run as _, ~finish as _) => {
            List.iter(before, ~f=act(page));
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
          })
        ),
    cases,
  );
};

let tests = (
  "Undo during a run",
  [
    /* An import cancels what runs, and ends the undo history, only once the
       file is read. */
    test_case("An unreadable import leaves the run alone", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1 + 1");
        refresh(page);
        let in_flight = () => Option.is_some(WorkerClient.latest_request^);
        check(bool, "in flight before", true, in_flight());
        let steps = () => undo_len(history(page));
        let before = steps();
        act(page, Globals(FinishImportAll(Some("("))));
        check(bool, "in flight after", true, in_flight());
        check(bool, "there is something to undo", true, before > 0);
        check(int, "and still is", before, steps());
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
        let local = a => act(page, probe_local(history(page), a));
        let (open_, folds) = (
          () => probe(history(page)).drawer_mode,
          () => List.length(probe(history(page)).folds),
        );
        type_(page, "1");
        refresh(page);
        act(page, Globals(ActiveEditor(Probe(ToggleManual))));
        finish();
        type_(page, "2");
        refresh(page);
        run(1);
        check_shown("the edit runs", ("12", "pending"), page);
        let asked = () =>
          Option.map(WorkerClient.latest_request^, ~f=latest =>
            latest.request.request_id
          );
        let before = asked();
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
        check(option(int), "no run for it", before, asked());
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
        finish();
        check_shown("another slide", ("?", "another value"), page);
        act(page, Editors(Scratch(SwitchSlide(slide))));
        finish();
        check_shown("back", ("1", "1"), page);
        /* and between two that are there, each leaving the other's run */
        let other = slide + 1;
        type_(page, "2");
        refresh(page);
        act(page, Editors(Scratch(SwitchSlide(other))));
        type_(page, "3");
        refresh(page);
        act(page, Editors(Scratch(SwitchSlide(slide))));
        finish();
        check_shown("the first", ("12", "12"), page);
        act(page, Editors(Scratch(SwitchSlide(other))));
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
        open_configs(page, ["1", "2"]);
        refresh(page);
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
    /* The cell waits for the edit's check, so it drops the answer: the table
       has to stay with it. */
    test_case(
      "A result that an edit overtakes does not change the shortcuts",
      `Quick,
      () =>
      with_page((page, ~run as _, ~finish) => {
        let undo_key = () =>
          List.Assoc.find(overrides(page), "Undo", ~equal=String.equal);
        let check_key = (msg, expected) =>
          check(option(option(string)), msg, expected, undo_key());
        open_shortcuts(page);
        refresh(page);
        check_key("while it runs", None);
        type_(page, "1");
        ignore(Test_WorkerServer.Loop.drain());
        page.receive();
        settle(page);
        check_key("before the check of the edit", None);
        finish();
        check_key(
          "after it",
          Some(Some(Util.Os.is_mac^ ? "cmd+z1" : "ctrl+z1")),
        );
      })
    ),
    /* A run that fails before it has sent anything (the worker did not take
       it) must clear the previous version's probes and tests rather than leave
       them beside the error. */
    test_case(
      "A failure before the first samples clears those of the old program",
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
        module Js = Js_of_ocaml.Js;
        let doc = Js.Unsafe.get(Js.Unsafe.global, "document");
        let get_element = Js.Unsafe.get(doc, "getElementById");
        let element =
          Js.Unsafe.obj([|
            ("style", Js.Unsafe.inject(Js.Unsafe.obj([||]))),
          |]);
        Js.Unsafe.set(
          doc,
          "getElementById",
          Js.Unsafe.inject(Js.wrap_callback(_ => element)),
        );
        Exn.protect(
          ~finally=() => Js.Unsafe.set(doc, "getElementById", get_element),
          ~f=
            () =>
              ignore(
                CrashHandling.View.view(
                  ~get_log_and=_ => (),
                  ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
                  page.model,
                ),
              ),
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
  ]
  @ cells_that_go
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=500,
      ~aims=[overtaken],
      "However runs are overtaken and undone, a cell gets its own result",
      sessions,
      ends_with_its_own_result,
    ),
);
