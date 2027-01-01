open Alcotest;
open Web;
open Test_Undo;
module SlicedWorker = {
  open PlayedWorker;
  /* Use the same page and cells as Late results, but run the actual
     worker one slice at a time, with delivery and application separate. */
  let with_page = f =>
    PlayedWorker.with_page((page, ~run as _, ~finish as _) =>
      Test_WorkerServer.Loop.with_client((~receive) => {
        let run = n => {
          for (_ in 1 to n) {
            if (Test_WorkerServer.Loop.queued^ > 0) {
              Test_WorkerServer.Loop.run_slice();
            };
          };
          receive();
          settle(page);
        };
        let drain = () => {
          ignore(Test_WorkerServer.Loop.drain());
          receive();
          settle(page);
        };
        let finish = () => {
          drain();
          refresh(page);
          drain();
        };
        f(page, ~run, ~finish, ~receive);
      })
    );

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
        (
          1,
          map(m => Mode(m), oneof_list([EditorMode.Scratch, Exercises])),
        ),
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
      switch (
        Editors.Model.shortcut_overrides(history(page).current.editors)
      ) {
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
    with_page((page, ~run as _, ~finish, ~receive) => {
      let seen = ref([]);
      let apply_next = () => {
        switch (Queue.peek(page.scheduled)) {
        | Some(
            Editors(
              Scratch(
                CellAction(ResultAction(Answer(_, UpdateResult(_)))),
              ) |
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
        | Receive => receive()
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
      | Program(program) =>
        act(page, Globals(ActiveEditor(Paste(program))))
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

  let tests =
    [
      /* The cell waits for the edit's check, so it drops the answer: the table
         has to stay with it. */
      test_case(
        "A result that an edit overtakes does not change the shortcuts",
        `Quick,
        () =>
        with_page((page, ~run as _, ~finish, ~receive) => {
          let undo_key = () =>
            List.Assoc.find(overrides(page), "Undo", ~equal=String.equal);
          let check_key = (msg, expected) =>
            check(option(option(string)), msg, expected, undo_key());
          open_shortcuts(page);
          refresh(page);
          check_key("while it runs", None);
          type_(page, "1");
          ignore(Test_WorkerServer.Loop.drain());
          receive();
          settle(page);
          check_key("before the check of the edit", None);
          finish();
          check_key(
            "after it",
            Some(Some(Util.Os.is_mac^ ? "cmd+z1" : "ctrl+z1")),
          );
        })
      ),
      test_case("A fold during a run, undone and redone", `Quick, () =>
        with_page((page, ~run, ~finish, ~receive as _) => {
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
    ]
    @ QuickAndSlow.law(
        ~quick=2,
        ~aims=[overtaken],
        ~count=500,
        "However runs are overtaken and undone, a cell gets its own result",
        sessions,
        ends_with_its_own_result,
      );
};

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
    test_case("An unreadable import leaves the run alone", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1 + 1");
        refresh(page);
        let in_flight = () => Option.is_some(WorkerClient.latest_request^);
        check(bool, "in flight before", true, in_flight());
        let steps = () => undo_len(history(page));
        let before = steps();
        module Js = Js_of_ocaml.Js;
        let alert = Js.wrap_callback((_: Js.t(Js.js_string)) => ());
        FakePage.with_props(
          FakePage.window, [("alert", Js.Unsafe.inject(alert))], () =>
          act(page, Globals(FinishImportAll(Some("("))))
        );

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
        /* The first run could not look for a pin made while it ran.
           Its missing call requires one run under the pin. */
        if (Option.is_some(WorkerClient.latest_request^)) {
          finish();
        };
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
        act(page, Editors(ShowConfig(Shortcuts)));
        fire_timer(page);
        finish();
        let original = bindings();
        act(page, Test_SaveLeft.config_cell);
        check(bool, "built-in bindings", false, List.is_empty(original));
        act(page, Globals(ActiveEditor(Select(All))));
        act(page, Globals(ActiveEditor(Paste("2"))));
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
          bool,
          "the answer clears the bindings",
          true,
          List.is_empty(bindings()),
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
        check(string, "redone program", "2", text_of(history(page)));
        check(bool, "redone bindings", true, List.is_empty(bindings()));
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
  @ cells_that_go
  @ SlicedWorker.tests,
);
