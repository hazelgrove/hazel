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
  record: (History.Model.t, Page.Update.t, History.Model.t) => unit,
  /* the page gets what the worker has posted, and applies nothing yet */
  receive: unit => unit,
};
let history = (page: page): History.Model.t => page.model.model.current;

/* The page would show the crash screen. */
exception Crashed(string);

/* One action, update and calculate, as Main applies it. */
let apply_one = (page: page, action: Page.Update.t) => {
  /* Slides show the value in a drawer. Check the value's worker reply
     here, before the page consumes it without building a result editor. */
  switch (action) {
  | Editors(
      Scratch(
        CellAction(
          ResultAction(
            Answer(request_id, SlideValue({ result: exp, _ }, reply)),
          ),
        ),
      ),
    ) =>
    open Haz3lcore;
    let value =
      PageReply.receive(
        ~request_id,
        reply,
        {
          ...CachedStatics.empty,
          requested: request_id,
        },
      );
    open Haz3lcore;
    let expected =
      CachedStatics.init_from_term(
        ~settings={
          ...history(page).current.globals.settings.core,
          assist: false,
        },
        ~is_dynamic_term=true,
        exp,
      );
    if (Option.is_none(value.relations)
        || !
             Poly.equal(
               PageStatics.marks(PageStatics.of_cache(expected)),
               PageStatics.marks(PageStatics.of_cache(value)),
             )) {
      fail("the value lost its worker check");
    };

  | _ => ()
  };
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    CrashHandling.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  /* Use the logger's decision, after the input gate but before replacing
     the old model. A held action is logged only when it really runs. */
  if (updated.logged) {
    page.record(
      history(page),
      switch (action) {
      | Released(key) => key
      | key => key
      },
      updated.model.model.current,
    );
  };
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
  | Documentation(_)
  | Tutorial(_)
  | Config(_) => Editors(Scratch(RefreshStatics))
  };
let refresh = page => act(page, refresh_statics(page));

/* Applying an answer can start another run, e.g. to find a call
   pinned while the first request was in flight. */
let rec finish_all = finish => {
  finish();
  if (Test_WorkerServer.Loop.queued^ > 0) {
    finish_all(finish);
  };
};

/* f gets the page, a way to run some slices and hand the page what they post,
 * and one to run all that are left. */
let with_page =
    (
      ~tail_probe=true,
      ~transmit=?,
      ~dispatch=?,
      ~order=?,
      ~record=(_, _, _) => (),
      f,
    ) =>
  Test_SaveLeft.with_clean_store(
    () =>
      Test_WorkerServer.Loop.with_client(
        ~transmit?,
        ~dispatch?,
        ~order?,
        (~receive) => {
          let page = {
            model: {
              model: {
                current: mk_model(~tail_probe, ()),
                future_log: [],
                past_log: [],
                replay_messages: [],
                replay_toggle: false,
              },
            },
            scheduled: Queue.create(),
            record,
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
        },
      ),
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

/* The page can receive an answer and wait to apply it until after undo.
   A request to apply when nothing can be delivered instead types a key. */
type step =
  | Digit(int)
  | Backspace
  | Delete
  | Ask
  | Refresh /* the statics debounce fires */
  | Slice /* the worker runs one */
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
  | Backspace => "Backspace"
  | Delete => "Left, Delete"
  | Ask => "select term"
  | Refresh => "Refresh"
  | Slice => "Slice"
  | Receive => "Receive"
  | Apply => "Apply or type 2"
  | Undo => "Undo"
  | Redo => "Redo"
  | Pin => "Pin"
  | Evaluation => "Evaluation"
  | Slide(n) => Printf.sprintf("Slide(%d)", n)
  | New_slide => "New_slide"
  | Mode(mode) => Printf.sprintf("Mode(%s)", EditorMode.show(mode))
  | Finish => "Finish";

/* Start with an integer result, optionally preceded by a longer run. */
let programs = [
  "",
  "let f(n) = n * 2 in f(3); ",
  /* The worker takes several slices for it. */
  "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in fib(9); ",
  "test 1 == 1 end; ",
];

let sessions = (~short=false, ()) => {
  open QCheck.Gen;
  let step =
    oneof_weighted([
      (18, map(n => Digit(n), int_range(1, 9))),
      (5, return(Backspace)),
      (5, return(Delete)),
      (6, return(Ask)),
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
        short ? 0 : 1,
        map(
          m => Mode(m),
          oneof_list([EditorMode.Scratch, Exercises, Documentation]),
        ),
      ),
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
    pair(
      short ? return("") : oneof_list(programs),
      list_size(int_range(4, short ? 5 : 20), step),
    ),
  );
};

let check_source = (h: History.Model.t, editor: CodeWithStatics.Model.t) =>
  Haz3lcore.CachedStatics.init(
    ~settings=h.current.globals.settings.core,
    ~is_dynamic_term=false,
    ~root=editor.editor.root,
    ~stitch=Fn.id,
    editor.editor.state.zipper,
  );

let local_check = (page, editor) => check_source(history(page), editor);

/* Check the marks and the inspector against a check of the actual zipper. */
let check_slide = (h, editor: CodeWithStatics.Model.t, ~settled) => {
  open Haz3lcore;
  let fresh = check_source(h, editor);
  if (CachedStatics.outdated(editor.statics)) {
    if (settled) {
      fail("a slide never received its check");
    };
  } else {
    let z = editor.editor.state.zipper;
    let display = statics => {
      let source = PageStatics.of_cache(statics);
      (
        PageStatics.marks(source),
        Option.map(Indicated.ci_of(z, source), ~f=Language.Info.cls_of),
      );
    };
    if (!Poly.equal(display(fresh), display(editor.statics))) {
      fail("marks or inspector from another program");
    };
  };
  fresh;
};

/* While waiting for types, a cell cannot show progress on those types. */
let check_progress = (statics, result: EvalResult.Model.t, ~evaluates) => {
  open Haz3lcore;
  if (CachedStatics.outdated(statics)) {
    let progress =
      EvalResult.Model.pending_eval_ids(
        ~statics=PageStatics.of_cache(statics),
        result,
      );
    if (!Util.Id.Map.is_empty(progress)) {
      fail("progress for a check that has not arrived");
    };
  };
  if (!evaluates) {
    switch (
      EvalResult.Model.shown(
        ~dynamics=evaluates,
        Util.Calc.get_value(result.result),
      )
    ) {
    | Nothing => ()
    | Message(_)
    | Editor(_) => fail("evaluation is off but a result is shown")
    };
  };
};

/* A settled slide has the tests and samples of a cold local run. */
let check_observations =
    (term, state: Language.EvaluatorState.t, result: EvalResult.Model.t) =>
  switch (Util.Calc.get_value(result.result)) {
  | ResultOk({ state: actual, _ }) =>
    Test_Evaluator_Prelude.check_same_samples(
      "slide samples",
      Test_Evaluator_Prelude.ids_in(term),
      state.probes,
      actual.probes,
    );
    check(
      bool,
      "slide tests",
      true,
      Poly.equal(
        Language.TestMap.to_list(state.tests),
        Language.TestMap.to_list(actual.tests),
      ),
    );
  | _ => fail("no settled slide samples")
  };

/* During a local debounce a retained calculation must match the last
   checked term. On a worker slide the reference is always the live source.
   Only reuse a judgment on the identical immutable term and value. */
let check_cells = (page, ~seen, ~settled) => {
  let evaluates = history(page).current.globals.settings.core.dynamics;
  List.iter(
    cells(page),
    ~f=((key, { editor, result, _ }: CellEditor.Model.t)) => {
      let slide =
        Poly.equal(WorkerClient.slide_mode^, Slides) && String.is_empty(key);
      let current =
        slide
          ? check_slide(history(page), editor, ~settled) : editor.statics;
      check_progress(editor.statics, result, ~evaluates);
      switch (EvalResult.Model.get_value(result)) {
      | Some(_) when !evaluates =>
        fail(key ++ " has a value, but evaluation is off")
      | Some(value)
          when
            !(slide && settled)
            && List.exists(seen^, ~f=((e, v)) =>
                 phys_equal(e, current.elaborated) && phys_equal(v, value)
               ) =>
        ()
      | Some(value) =>
        let own =
          WorkerProgram.of_statics(
            ~prev=Language.IncrEval.empty,
            ~targets=current.targets,
            ~pinned=result.cached_pinned,
            current,
          );
        switch (WorkerServer.evaluate_sync(own)) {
        | Ok((own, state)) when Language.Exp.fast_equal(value, own) =>
          if (slide && settled) {
            check_observations(current.term, state, result);
          };
          seen := [(current.elaborated, value), ...seen^];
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

/* Documentation asks for a name where Scratch picks the next one. */
let with_named_slides = f => {
  open Js_of_ocaml;
  let prompt = Js.Unsafe.get(Dom_html.window, "prompt");
  let n = ref(0);
  Js.Unsafe.set(
    Dom_html.window,
    "prompt",
    Js.wrap_callback((_, _) => {
      incr(n);
      Js.string("Worker example " ++ Int.to_string(n^));
    }),
  );
  Exn.protect(
    ~finally=() => Js.Unsafe.set(Dom_html.window, "prompt", prompt),
    ~f=() => with_page(f),
  );
};

let ends_with_its_own_result = ((program, steps)) => {
  with_named_slides((page, ~run as _, ~finish) => {
    let seen = ref([]);
    /* Give the answer a chance to arrive before asking for an empty frame.
       A frame with nothing to do still allows the next key. */
    let progress = () => {
      if (Test_WorkerServer.Loop.queued^ > 0) {
        Test_WorkerServer.Loop.run_slice();
      };
      page.receive();
    };
    let apply_next = () => {
      if (Queue.is_empty(page.scheduled)) {
        progress();
      };
      switch (Queue.dequeue(page.scheduled)) {
      | Some(action) => apply_one(page, action)
      | None => apply_one(page, insert("2"))
      };
    };
    let settle_all = () => {
      refresh(page);
      finish_all(finish);
      check_cells(page, ~seen, ~settled=true);
    };
    let take =
      fun
      | Digit(n) => apply_one(page, insert(Int.to_string(n)))
      | Backspace => apply_one(page, delete(Left))
      | Delete => {
          apply_one(
            page,
            Globals(ActiveEditor(Move(Local(Left, ByChar)))),
          );
          check_cells(page, ~seen, ~settled=false);
          apply_one(page, delete(Right));
        }
      | Ask =>
        apply_one(page, Globals(ActiveEditor(Select(Term(Current)))))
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
        | Scratch({ scratchpads, _ })
        | Documentation({ scratchpads, _ }) when n < List.length(scratchpads) =>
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

/* Drive History.navigate, including the stop it sends on the wire.
   Restore a completed or pending cell and sometimes branch there. */
let history_posts =
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    "undo and redo keep the source and the finished cache until loss or restart",
    QCheck.(
      list_size(Gen.int_range(1, 5), triple(bool, bool, int_bound(5)))
    ),
    steps => {
      let full = ref(true);
      let drop = ref(false);
      let last = ref(None);
      let cache = ref(None);
      let transmit = (send, request: WorkerProgram.posted) => {
        switch (request.batch) {
        | [(_, ({ program: Pieces(update, _), _ }, prev))] =>
          switch (update) {
          | Load(_) =>
            if (! full^) {
              QCheck.Test.fail_report("unexpected full source");
            };
            full := false;
          | Change(_, _) =>
            let prev =
              switch (prev) {
              | Some(Resume(n)) => Some(n)
              | None
              | Some(Samples(_)) => None
              };
            if (! full^ && !Option.equal(Int.equal, cache^, prev)) {
              QCheck.Test.fail_report("lost the restored cell's cache");
            };
          };
          last := Some(request.request_id);
        /* A single Scratch cell is the only input to these runs. */
        | _ => QCheck.Test.fail_report("expected a single source")
        };
        if (drop^) {
          drop := false;
          full := true;
        } else {
          send(request);
        };
      };
      with_page(
        ~transmit,
        (page, ~run, ~finish) => {
          let expected = ref("");
          let enter = digit => {
            expected := expected^ ++ digit;
            type_(page, digit);
            refresh(page);
          };
          let settle_run = () => {
            page.receive();
            finish();
            let (text, value) = shown(page);
            check(string, "history preserved every digit", expected^, text);
            if (full^ || !String.equal(expected^, value)) {
              QCheck.Test.fail_report(
                "missing source or wrong result for " ++ text,
              );
            };
            cache := last^;
          };
          /* Start as the page does, with a calculated blank cell. */
          refresh(page);
          finish();
          cache := last^;
          enter("1");
          settle_run();
          List.iter(
            steps,
            ~f=((slice, again, fault)) => {
              let before = expected^;
              enter("2");
              if (slice) {
                run(1);
              };
              act(page, undo);
              if (again) {
                act(page, redo);
                refresh(page);
              } else {
                expected := before;
              };
              /* Whichever way history went, fork from the restored state. */
              drop := fault == 0;
              enter("3");
              if (fault == 0) {
                enter("4");
              };
              if (fault == 1) {
                full := true;
                Test_WorkerServer.Loop.restart();
              };
              settle_run();
            },
          );
        },
      );
      true;
    },
  );

/* Compare the real action queue, including the resulting caret, with a
   page refreshed between every key. Let a worker finish in any gap. */
let signed = rhs =>
  "module M : { let size : Int } = { let offset = 3; let size = "
  ++ rhs
  ++ " } in M.size";
let open_members = page => {
  open Haz3lcore;
  let rows =
    Outline.build(Outline.create(), cell(page).editor.editor.syntax.segment);
  let m = List.hd_exn(rows);
  let stack = a => act(page, Editors(Scratch(Stack(a))));
  stack(Zoom(Option.value_exn(m.body)));
  List.iter(m.children, ~f=e => stack(Open(e.id)));
  let size = List.last_exn(m.children).id;
  let local =
    List.Assoc.find_exn(
      scratchpad_of(history(page)).stack.panes,
      size,
      ~equal=Id.equal,
    );
  let col =
    Printer.of_segment(local.editor.syntax.segment)
    |> String.rstrip
    |> String.length;
  stack(
    In(
      size,
      Perform(
        Move(
          Point(
            {
              row: 0,
              col,
            },
            None,
          ),
        ),
      ),
    ),
  );
  size;
};
let check_open = page => {
  let stack = scratchpad_of(history(page)).stack;
  if (Option.is_none(stack.zoom) || List.length(stack.panes) != 2) {
    fail("lost zoom or an open member");
  };
};
/* Ignore page-specific ids in a member action, but keep its meaning. */
let input_key = (action: Page.Update.t) =>
  switch (action) {
  | Globals(ActiveEditor(a)) => Some(CodeEditable.Update.Perform(a))
  | Editors(Scratch(CellAction(MainEditor(a)) | Stack(In(_, a)))) =>
    Some(a)
  | _ => None
  };

let key_name = (key: CodeEditable.Update.t) =>
  switch (key) {
  | RenameField(Open(_)) => "open rename"
  | RenameField(Submit(field, name)) =>
    "rename " ++ field.name ++ " to " ++ name
  | Perform(Probe(Pin(_))) => "pin"
  | Perform(Probe(StepInto(_))) => "step into"
  | Perform(Project(SampleFocus(_))) => "sample"
  | _ => CodeEditable.Update.show(key)
  };

/* The tasks in these rows require a check, even if the input gate
   forgets to ask for one. A later Tab may also put down a piece. */
let requires_check = (~task, ~first_tab, key: CodeEditable.Update.t) =>
  switch (key) {
  | RenameField(Open(_) | Submit(_))
  | Perform(Select(Term(Current)) | Introduce | Probe(_) | Move(Goal(_))) =>
    true
  | TAB =>
    let completion = (task == 0 || task == 10) && first_tab^;
    first_tab := false;
    completion;
  | Perform(Insert(" ")) => task == 5
  | _ => false
  };

/* Use the frame the user can point to before a new check starts. */
let sample_command = (~step, page) => {
  open Language;
  let samples = cell(page).editor.editor.syntax.sources.dynamics;
  let sample =
    Util.Id.Map.data(samples)
    |> List.concat
    |> List.find_exn(~f=(s: Sample.t) => Option.is_some(s.frame));
  let frame = Option.value_exn(sample.frame);
  let stack = CallStack.ids_of_stack(sample.call_stack);
  let call =
    CallStack.ids_of_stack(Option.value_exn(Sample.call_of(sample)));
  CodeEditable.Update.Perform(
    Probe(step ? StepInto(stack, frame) : Pin(call)),
  );
};

/* Both actions pin that exact call. Stepping must also leave the
   call on the last line and land in the definition on the first. */
let check_call = (key: CodeEditable.Update.t, after: History.Model.t) => {
  open Haz3lcore;
  let editor = Page.Update.get_editor(after.current).editor;
  let z = editor.state.zipper;
  let pinned = call =>
    if (!
          Option.equal(
            List.equal(Id.equal),
            Some(call),
            z.refractors.sample_focus.pinned,
          )) {
      fail("did not pin the selected call");
    };
  switch (key) {
  | Perform(Probe(Pin(call))) => pinned(call)
  | Perform(Probe(StepInto(stack, frame))) =>
    pinned([frame.id, ...stack]);
    let point = Zipper.Caret.point(editor.syntax.measured, z);
    check(int, "jump to definition", 0, point.row);
  | _ => ()
  };
};

/* Force the reference check on this very calculate pass. A refresh
   after a deferred pass has already let the probes move once. */
let immediate = (page, action) => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  act(page, action);
  if (Haz3lcore.CachedStatics.outdated(cell(page).editor.statics)) {
    fail("the reference deferred a check");
  };
};

let finished = h =>
  switch (CellEditor.Update.run(scratchpad_of(h).editor)) {
  | Finished(_) => true
  | Unsettled
  | Stopped => false
  };

/* Compare each logged input with the immediate page, including its
   program and caret before application. Settings can overtake a wait. */
let record_input =
    (
      ~task,
      ~first_tab,
      ~visible,
      ~sources,
      trace,
      h: History.Model.t,
      action,
      after,
    ) => {
  open Haz3lcore;
  let model = Page.Update.get_editor(h.current);
  let z = model.editor.state.zipper;
  /* A new projector has no earlier measured size. Compare the source
     position until it settles, then the rendered endpoints as well. */
  let remember = name => {
    let z = Zipper.clear_unparsed_buffer(z);
    let source = MakeTerm.semantic_source(z);
    sources := [Segment.IDs.all(source), ...sources^];
    if (Poly.equal(WorkerClient.slide_mode^, Slides) && finished(h)) {
      visible := [List.length(trace^), ...visible^];
    };
    let measured = Measured.of_segment(source, Id.Map.empty, Id.Map.empty);
    let point = Util.Point.show(Zipper.Caret.point(measured, z));
    let anchor =
      Option.value_map(
        Zipper.selection_anchor_point(measured, z),
        ~default="",
        ~f=Util.Point.show,
      );
    trace :=
      [
        name
        ++ point
        ++ anchor
        ++ " in "
        ++ Printer.of_segment(~holes="?", source),
        ...trace^,
      ];
  };
  switch (input_key(action)) {
  | Some(key) =>
    if (Poly.equal(WorkerClient.slide_mode^, Slides)
        && (
          requires_check(~task, ~first_tab, key)
          || CodeEditable.Update.reads_statics(key, model)
        )) {
      if (model.statics.check_failed || CachedStatics.outdated(model.statics)) {
        fail("command before the matching check: " ++ key_name(key));
      };
      ignore(check_slide(h, model, ~settled=true));
    };
    check_call(key, after);
    remember(key_name(key));
  | None =>
    switch (action) {
    | Globals(Undo | Redo)
    | Editors(Scratch(AddSlide | SwitchSlide(_))) =>
      remember(Page.Update.show(action))
    | _ => ()
    }
  };
};

/* Compare a line as drawn. A run looking for a pin can additionally
   report a call at Id.invalid. Sample.mk_pinned is not a probe and
   has no line. It must still produce the same focus and bar. */
let line_reading = (line: Language.Shown.line) => {
  let sample = (s: Language.Sample.t) => QCheck_Util.show_core_exp(s.value);
  Printf.sprintf(
    "%s/%s/%s/%b/%b",
    String.concat(~sep=",", List.map(line.samples, ~f=sample)),
    Option.value_map(line.index, ~f=Int.to_string, ~default="-"),
    Option.value_map(line.goes_to, ~f=sample, ~default="-"),
    line.has_focus,
    line.is_reachable,
  );
};

/* Compare both the visible probes and the chosen calls by their
   positions in the source, independent of the two sets of ids. */
let probe_reading = (~sources, z, probes, shown: Language.Shown.t) => {
  open Haz3lcore;
  let source = Segment.IDs.all(MakeTerm.semantic_source(z));
  let position = id =>
    switch (List.findi(source, ~f=(_, piece) => Id.equal(piece, id))) {
    | Some((i, _)) => Int.to_string(i)
    | None =>
      /* A manual probe survives deletion for undo. It must still
         name the same earlier piece, and cannot have a sample now. */
      if (!List.Assoc.mem(z.refractors.manuals, id, ~equal=Id.equal)
          || Option.exists(Language.Shown.line(id, shown), ~f=line =>
               !List.is_empty(line.samples) || Option.is_some(line.goes_to)
             )) {
        fail("a live probe or call outside the program");
      };
      List.find_mapi_exn(sources, ~f=(ago, pieces) =>
        List.find_mapi(pieces, ~f=(i, p) =>
          Id.equal(id, p)
            ? Some(Printf.sprintf("deleted %d/%d", ago, i)) : None
        )
      );
    };
  let lines =
    Id.Map.keys(probes)
    |> List.map(~f=id => {
         let draws =
           Option.value_map(
             Language.Shown.line(id, shown),
             ~default="-",
             ~f=line_reading,
           );
         (position(id), draws);
       })
    |> List.sort(~compare=Poly.compare)
    |> List.map(~f=((i, draws)) => i ++ "=" ++ draws)
    |> String.concat(~sep=" ");
  let path = ids => List.map(ids, ~f=position) |> String.concat(~sep=",");
  Option.iter(Language.Shown.line(Id.invalid, shown), ~f=line =>
    if (!List.is_empty(line.samples)
        || Option.is_some(line.goes_to)
        || line.has_focus
        || line.is_reachable
        || Option.is_some(line.index)) {
      fail("a pin appeared as a line");
    }
  );
  let pin = Option.value_map(shown.focus.pinned, ~f=path, ~default="-");
  let bar = path(Language.CallStack.ids_of_stack(shown.bar));
  Printf.sprintf(
    "%s pin %s bar %s at %d/%d, found %b",
    lines,
    pin,
    bar,
    shown.focus.index,
    shown.bar_from,
    shown.has_pinned_call,
  );
};

let split_checks = messages =>
  List.partition_tf(messages, ~f=(m: WorkerServer.ServerMessage.t) =>
    switch (m) {
    | Checked(_) => true
    | NeedFull(_)
    | Ack(_)
    | Checking(_)
    | Stream(_)
    | Result(_)
    | Coverage(_) => false
    }
  );

/* A browser can run a slice before taking the next posted request,
   or process another input between two replies from the same slice. */
type cut =
  | Together
  | Before_check
  | Before_result;

let before_cut = (cut, m: WorkerServer.ServerMessage.t) =>
  switch (cut, m) {
  | (Before_check, Checked(_))
  | (Before_result, Result(_)) => false
  | _ => true
  };

/* Each row starts with a program, a key that changes it, and a
   command. The two sample commands use the frame on the actual page. */
let command_task = which =>
  if (which == 12 || which == 13) {
    (
      "let f = fun x -> x + 1 in\n^^probe(f(3)) + 4",
      "1",
      sample_command(~step=which == 12),
    );
  } else {
    let (source, first, cmd) =
      switch (which) {
      | 10 => (
          signed("let m = (length=1,x=2) in m.l"),
          "e",
          CodeEditable.Update.TAB,
        )
      | 11 => (
          signed("offset"),
          " ",
          CodeEditable.Update.RenameField(Open(None)),
        )
      | 0 => ("let m = (length=1,x=2) in m.l", "e", CodeEditable.Update.TAB)
      | 1 => (
          "let xy = 1 in x",
          "y",
          Perform(Move(Goal(BindingSiteOfIndicatedVar))),
        )
      | 2 => ("let y = 1 in y + ", "2", Perform(Probe(ToggleManual)))
      | 3 => ("let x = 1 in x + ", "1", Perform(Select(Term(Current))))
      | 4 => ("let f : Int -> Int = ", "?", Perform(Introduce))
      | 5 => ("^slide", "r", Perform(Insert(" ")))
      | 8
      | 9 => (
          "let f(x) =\n x + 1 in\nlet y = f(3) + 1 in\ny + ",
          "2",
          Perform(Move(Local(Left, ByChar))),
        )
      | 6 => (
          "let f(x) = x + 1 in f(2) + ",
          "1",
          Perform(Probe(ToggleAuto)),
        )
      | _ => (
          "let x = 1 in x + tru",
          "e",
          Perform(Move(Goal(NextProblem(Right)))),
        )
      };
    (source, first, _ => cmd);
  };

let begin_row = (~which, ~take: (int, Page.Update.t) => unit, ~drain, page) => {
  let (source, first, command) = command_task(which);
  if (which == 9) {
    take(0, Globals(Set(Dynamics)));
  };
  if (which == 8 || which == 9) {
    take(0, Globals(Set(SetAutoprobe(All))));
  };
  take(0, Globals(ActiveEditor(Paste(source))));
  if (which == 12 || which == 13) {
    drain(12);
  };
  let command = command(page);
  if (which == 10 || which == 11) {
    let size = open_members(page);
    let key = a => Page.Update.Editors(Scratch(Stack(In(size, a))));
    take(1, key(Perform(Insert(first))));
    take(2, key(which == 11 ? RenameField(Open(Some(size))) : command));
    if (which == 11) {
      drain(12);
      let field = Option.value_exn(cell(page).editor.rename);
      check(string, "named member", "size", field.name);
      take(2, key(RenameField(Submit(field, "count"))));
      let text = text_of(history(page));
      if (String.is_substring(text, ~substring="size")
          || !String.is_substring(text, ~substring="M.count")) {
        fail("signature link lost in " ++ text);
      };
    };
  } else {
    take(1, insert(first));
    take(2, Editors(Scratch(CellAction(MainEditor(command)))));
  };
};

/* A key to apply after the command, even if its check is still pending. */
let following_key = (n): Page.Update.t =>
  switch (n) {
  | 10 => Editors(Scratch(CellAction(MainEditor(TAB))))
  | 11 => Globals(ActiveEditor(Move(Goal(BindingSiteOfIndicatedVar))))
  | 12 => Globals(ActiveEditor(Move(Local(Left, ByChar))))
  | 13 => Globals(ActiveEditor(Probe(ToggleManual)))
  | 14 => insert("+")
  | 15 => Globals(ActiveEditor(Select(Term(Current))))
  | 16 => undo
  | 17 => redo
  | 24 => delete(Left)
  | 25 => delete(Right)
  | _ => insert(Int.to_string(n))
  };

/* Settings take effect immediately, even while a command waits.
   Replay each switch between the same two inputs. */
let key_schedule =
    (~remote, ~visible, ~switches, ~deliveries, ~trace, ~drain, page) => {
  let toggle = apply => {
    let enabled = () => history(page).current.globals.settings.core.dynamics;
    let before = enabled();
    apply(page, Page.Update.Globals(Set(Dynamics)));
    check(bool, "evaluation switched", !before, enabled());
  };
  let rec replay_switches = () =>
    switch (Queue.peek(switches)) {
    | Some((at, ready)) when at == List.length(trace^) =>
      ignore(Queue.dequeue_exn(switches));
      if (ready) {
        drain(12);
      };
      toggle(immediate);
      replay_switches();
    | _ => ()
    };
  let gap = i =>
    if (Int.bit_and(deliveries, Int.shift_left(1, i)) != 0) {
      drain(12);
    };
  let take = (i, action) =>
    if (remote) {
      act(page, action);
      gap(i);
    } else {
      replay_switches();
      if (List.mem(visible^, List.length(trace^), ~equal=Int.equal)) {
        drain(12);
      };
      immediate(page, action);
    };
  let switch_at = i =>
    if (remote) {
      Queue.enqueue(
        switches,
        (List.length(trace^), finished(history(page))),
      );
      toggle(act);
      gap(i);
    };
  (take, switch_at, replay_switches);
};

/* Submit the remaining keys. Some land between two worker replies. */
let follow_row =
    (
      ~remote,
      ~keys,
      ~split,
      ~deliver_requests,
      ~take: (int, Page.Update.t) => unit,
      ~toggle,
      page,
    ) => {
  let slide =
    switch (history(page).current.editors) {
    | Scratch({ current, _ }) => current
    | _ => fail("expected scratch")
    };
  List.iteri(
    keys,
    ~f=(i, n) => {
      settle(page);
      switch (n) {
      | 18 =>
        take(i + 3, Editors(Scratch(AddSlide)));
        take(i + 3, Editors(Scratch(SwitchSlide(slide))));
      | 19 => toggle(i + 3)
      | 20
      | 22
      | 23 when !remote => take(i + 3, insert("2"))
      | 21 when !remote => take(i + 3, insert("3"))
      | 20
      | 22
      | 23 =>
        /* Arrival schedules a refresh. Before the frame applies
           it, another key is already behind it in Bonsai's FIFO. */
        deliver_requests();
        ignore(Test_WorkerServer.Loop.drain());
        split := n == 22 ? Before_result : n == 23 ? Before_check : Together;
        page.receive();
        Queue.enqueue(page.scheduled, insert("2"));
      | 21 => Queue.enqueue(page.scheduled, insert("3"))
      | _ => take(i + 3, following_key(n))
      };
    },
  );
};

let check_member_edit = (~which, ~keys, page) => {
  if ((which == 10 || which == 11) && List.equal(Int.equal, keys, [14, 16])) {
    check_open(page);
  };
  if (which == 10
      && List.equal(Int.equal, keys, [14, 16])
      && !String.is_substring(text_of(history(page)), ~substring="m.length")) {
    fail("no completion before undo in " ++ text_of(history(page)));
  };
};

let click_sample = (~enter, page) => {
  let samples = cell(page).editor.editor.syntax.sources.dynamics;
  let sample =
    Util.Id.Map.to_alist(samples)
    |> List.concat_map(~f=snd)
    |> List.find_exn(~f=(s: Language.Sample.t) =>
         !List.is_empty(s.call_stack)
       );
  enter(
    page,
    Page.Update.Globals(
      ActiveEditor(
        Project(
          SampleFocus(Capture(Language.Sample.capture_of_sample(sample))),
        ),
      ),
    ),
  );
};

/* A value has to account for every requested probe, even one added
   by an earlier answer or by clicking a call. */
let check_targets = (page, probes) =>
  switch (EvalResult.Model.run(cell(page).result)) {
  | Finished(targets) =>
    Util.Id.Map.iter_keys(probes, ~f=id =>
      if (!Util.Id.Map.mem(targets, id)) {
        fail("finished run forgot a requested probe");
      }
    )
  | _ => fail("no finished run for the settled command")
  };

/* Take one reading of the settled program, calls and rendered caret. */
let read_row = (~remote, ~sources, ~click_call, page) => {
  let editor = cell(page).editor;
  if (Haz3lcore.CachedStatics.outdated(editor.statics)) {
    fail("unanswered check");
  };
  let z = editor.editor.state.zipper;
  let probes = Haz3lcore.CachedStatics.probe_ids_of_zipper(z);
  if (!Util.Id.Map.equal(Unit.equal, probes, editor.statics.probe_ids)) {
    fail("worker missed probes added during display");
  };
  if (history(page).current.globals.settings.core.dynamics) {
    check_targets(page, probes);
  };
  let shown = Haz3lcore.Editor.Model.shown(editor.editor);
  if (click_call && List.is_empty(shown.bar)) {
    fail("no call bar after clicking a sample");
  };
  if (remote && !List.is_empty(shown.bar)) {
    let fresh = local_check(page, editor);
    List.iter(shown.bar, ~f=(frame: Language.CallStack.frame) =>
      List.iter([frame.id, ...Option.to_list(frame.fn_def_id)], ~f=id =>
        if (Util.Id.Map.mem(fresh.info_map, id)
            && !Util.Id.Map.mem(editor.statics.info_map, id)) {
          fail("missing call on sample bar");
        }
      )
    );
  };
  /* A livelit's expansion introduces a projector. The plain
     text printer removes its id, so read both endpoints from
     the editor that actually draws them. */
  let measured = editor.editor.syntax.measured;
  let caret = Haz3lcore.Zipper.Caret.point(measured, z);
  let anchor = Haz3lcore.Zipper.selection_anchor_point(measured, z);
  probe_reading(~sources, z, probes, shown)
  ++ " "
  ++ Util.Point.show(caret)
  ++ Option.value_map(anchor, ~default="", ~f=Util.Point.show)
  ++ " "
  ++ Haz3lcore.Printer.of_zipper(~holes="?", z);
};

/* Deliver requests, replies and keys through the actual page loop. */
let run_row = (~visible, ~switches, ~remote, (which, keys, deliveries)) => {
  let split = ref(Together);
  let later = ref([]);
  let order = messages => {
    let messages = later^ @ messages;
    later := [];
    let (messages, rest) =
      List.split_while(messages, ~f=before_cut(split^));
    later := rest;
    split := Together;
    let (checks, others) = split_checks(messages);
    remote && Int.bit_and(deliveries, 128) != 0
      ? others @ checks @ checks : messages;
  };
  let sources = ref([]);
  let answer = ref("");
  let trace = ref([]);
  let pending = Queue.create();
  let dispatch = send =>
    if (remote && Int.bit_and(deliveries, 256) != 0) {
      Queue.enqueue(pending, send);
    } else {
      send();
    };
  let deliver_requests = () => {
    while (!Queue.is_empty(pending)) {
      if (Test_WorkerServer.Loop.queued^ > 0) {
        Test_WorkerServer.Loop.run_slice();
      };
      Queue.dequeue_exn(pending, ());
    };
  };
  WorkerClient.slide_mode := remote ? Slides : Local;
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;

        SlideCheck.reset();
      },
    ~f=
      () =>
        with_page(
          ~order,
          ~dispatch,
          ~record=
            record_input(
              ~task=which,
              ~first_tab=ref(true),
              ~visible,
              ~sources,
              trace,
            ),
          (page, ~run as _, ~finish) => {
            let rec drain = budget => {
              if (budget == 0) {
                fail("worker requests never stopped");
              };
              deliver_requests();
              finish();
              if (Test_WorkerServer.Loop.queued^ > 0
                  || !Queue.is_empty(pending)) {
                drain(budget - 1);
              };
            };
            let (take, toggle, replay_switches) =
              key_schedule(
                ~remote,
                ~visible,
                ~switches,
                ~deliveries,
                ~trace,
                ~drain,
                page,
              );
            begin_row(~which, ~take, ~drain, page);
            follow_row(
              ~remote,
              ~keys,
              ~split,
              ~deliver_requests,
              ~take,
              ~toggle,
              page,
            );
            settle(page);
            if (!remote) {
              replay_switches();
              check(
                bool,
                "all setting changes seen",
                true,
                Queue.is_empty(switches),
              );
            };
            drain(12);
            if (remote) {
              check(bool, "no withheld result", true, List.is_empty(later^));
              check_cells(page, ~seen=ref([]), ~settled=true);
            };
            check_member_edit(~which, ~keys, page);
            let click_call = which == 8 && List.is_empty(keys);
            if (click_call) {
              click_sample(~enter=remote ? act : immediate, page);
              drain(12);
            };
            answer := read_row(~remote, ~sources=sources^, ~click_call, page);
          },
        ),
  );
  if ((which == 12 || which == 13)
      && !
           List.exists(
             trace^,
             ~f=String.is_prefix(~prefix=which == 12 ? "step into" : "pin"),
           )) {
    fail("the command on the sample was never applied");
  };
  if (List.length(trace^) < 2) {
    fail("no logged edits");
  };
  String.concat(~sep="\n", List.rev([answer^, ...trace^]));
};

/* Check every key at the same source and caret, and every displayed
   sample and call after settlement. Give the immediate page the same
   opportunity to see an evaluation and the same settings at each input. */
let ordered = row => {
  /* A held command may see an evaluation while waiting for its check.
     Record which inputs actually had a finished run before them. Let
     the immediate page finish its own evaluations in those same gaps. */
  let visible = ref([]);
  let switches = Queue.create();
  let actual = run_row(~visible, ~switches, ~remote=true, row);
  let expected = run_row(~visible, ~switches, ~remote=false, row);
  if (!String.equal(expected, actual)) {
    QCheck.Test.fail_reportf("immediate %s, worker %s", expected, actual);
  };
  true;
};

/* A setting changed behind a waiting Tab asks anew about the same program,
   and Tab waits for that answer. */
let setting_behind_command = () => {
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;

        SlideCheck.reset();
      },
    ~f=
      () =>
        with_page((page, ~run as _, ~finish) => {
          act(
            page,
            Globals(ActiveEditor(Paste("let m = (length=1,x=2) in m.l"))),
          );
          act(page, insert("e"));
          act(page, Editors(Scratch(CellAction(MainEditor(TAB)))));
          act(page, insert("+"));
          act(page, Globals(Set(Dynamics)));
          finish();
          check(
            bool,
            "Tab, then the key behind it",
            true,
            String.is_substring(
              text_of(history(page)),
              ~substring="m.length+",
            ),
          );
        }),
  );
};

/* An editor that comes back has its own marks. They stay in view while the
   worker is asked again. */
let marks_come_back = () => {
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;
        SlideCheck.reset();
      },
    ~f=
      () =>
        with_page((page, ~run as _, ~finish) => {
          open Haz3lcore;
          let two_marks = msg => {
            let statics = cell(page).editor.statics;
            let shown =
              PageStatics.display_marks(PageStatics.of_cache(statics));
            check(
              pair(bool, int),
              msg,
              (true, 2),
              (CachedStatics.outdated(statics), List.length(shown.errors)),
            );
          };
          let slide =
            switch (history(page).current.editors) {
            | Scratch({ current, _ }) => current
            | Documentation(_)
            | Tutorial(_)
            | Exercises(_)
            | Config(_) => fail("expected scratch")
            };
          act(page, Globals(ActiveEditor(Paste("other + bad + 1"))));
          finish();
          act(page, insert("2"));
          finish();
          act(page, undo);
          two_marks("after undo");
          finish();
          act(page, redo);
          two_marks("after redo");
          finish();
          act(page, Editors(Scratch(AddSlide)));
          finish();
          act(page, Editors(Scratch(SwitchSlide(slide))));
          two_marks("back on the slide");
        }),
  );
};

let with_slide_worker = f => {
  let saved = WorkerClient.slide_mode^;
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        SlideCheck.reset();
        WorkerClient.slide_mode := saved;
      },
    ~f,
  );
};

/* A pair for the paste must actually be delivered together. */
let checks_after_results = (~paired, ~result_first, messages) => {
  let (checks, others) = split_checks(messages);
  List.iter(checks, ~f=check =>
    switch (check) {
    | WorkerServer.ServerMessage.Checked({ request_id, reply: Some(_), _ }) =>
      if (List.exists(others, ~f=(m: WorkerServer.ServerMessage.t) =>
            switch (m) {
            | Result(r) => r.request_id == request_id
            | _ => false
            }
          )) {
        paired := true;
      }
    | _ => ()
    }
  );
  result_first ? others @ checks : messages;
};
/* Watch the chosen sample on the page after the paste. */
let first_sample = (~local=false, ~result_first=false, source) =>
  with_slide_worker(() => {
    if (local) {
      WorkerClient.slide_mode := Local;
    };
    let paired = ref(false);
    let sample = ref(None);
    let enter = local ? immediate : act;
    with_page(
      ~order=checks_after_results(~paired, ~result_first),
      (page, ~run as _, ~finish) => {
        enter(page, Globals(Set(SetAutoprobe(All))));
        finish_all(finish);
        paired := false;
        enter(page, Globals(ActiveEditor(Paste(source))));
        finish_all(finish);
        if (!local) {
          check(bool, "check and value for the paste", true, paired^);
        };
        let editor = cell(page).editor.editor;
        let shown = Haz3lcore.Editor.Model.shown(editor);
        sample :=
          Option.map(shown.chosen, ~f=s => QCheck_Util.show_core_exp(s.value));
      },
    );
    Option.value_exn(sample^);
  });

/* A check can add an automatic probe. Whichever reply arrives first,
   choose the same sample as an immediate check. Assuming that the
   first line always wins disagrees with the local page on 1; then 2. */
let automatic_focus = source => {
  let expected = first_sample(~local=true, source);
  check(string, "check first", expected, first_sample(source));
  check(
    string,
    "value first",
    expected,
    first_sample(~result_first=true, source),
  );
};

/* An edit of the last line must not move the probe on x to
   f(x), even while the check is pending. */
let parameter_probe = (~during=?, ()) =>
  with_slide_worker(() =>
    with_page((page, ~run as _, ~finish) => {
      let editor = () => cell(page).editor.editor;
      let probes = () => editor().state.zipper.refractors.multis.ephemerals;
      act(page, Globals(Set(SetAutoprobe(All))));
      act(page, Globals(ActiveEditor(Paste("let f(x) =\n0 in\n1"))));
      finish_all(finish);
      let parameter =
        Util.Id.Map.keys(probes())
        |> List.find_exn(~f=id =>
             String.equal(Test_TailProbe.text(editor().syntax, id), "x")
           );
      let check_x = () => {
        check(
          bool,
          "probe on x",
          true,
          Util.Id.Map.mem(probes(), parameter),
        );
        check(
          string,
          "same parameter",
          "x",
          Test_TailProbe.text(editor().syntax, parameter),
        );
      };
      act(page, insert("+"));
      check(
        bool,
        "waiting",
        true,
        Haz3lcore.CachedStatics.outdated(cell(page).editor.statics),
      );
      check_x();
      Option.iter(
        during,
        ~f=setting => {
          act(page, Globals(Set(setting)));
          check(
            bool,
            "drawer off",
            true,
            Option.is_none(editor().state.zipper.refractors.tail_target),
          );
          check_x();
          act(page, Globals(Set(setting)));
          check_x();
        },
      );
      finish_all(finish);
      check_x();
      check(
        bool,
        "drawer back",
        true,
        Option.is_some(editor().state.zipper.refractors.tail_target),
      );
    })
  );

/* Resending an accepted edit must preserve the base of its samples. */
let duplicate_edit = () =>
  with_slide_worker(() => {
    let double = ref(false);
    let posts = ref(0);
    let transmit = (send, r: WorkerProgram.posted) => {
      send(r);
      if (double^) {
        incr(posts);
        if (posts^ == 1) {
          send(r);
        };
      };
    };
    with_page(
      ~transmit,
      (page, ~run as _, ~finish) => {
        act(page, Globals(ActiveEditor(Paste("let x = 1 in x + 1"))));
        finish_all(finish);
        act(page, Globals(ActiveEditor(Move(End))));
        finish_all(finish);
        double := true;
        act(page, insert("1"));
        finish_all(finish);
        check(int, "the accepted edit needs no new base", 1, posts^);
        check_shown("latest value", ("let x = 1 in x + 11", "12"), page);
        check_cells(page, ~seen=ref([]), ~settled=true);
      },
    );
  });

/* A delivered result cannot cancel recovery of its missing type check. */
let lost_check = () =>
  with_slide_worker(() =>
    Test_WorkerServer.Loop.with_timers(advance => {
      let lost = ref(None);
      let received = ref(false);
      let order = messages =>
        List.filter(messages, ~f=(message: WorkerServer.ServerMessage.t) =>
          switch (message) {
          | Checked({ request_id, reply: Some(_), _ })
              when Option.is_none(lost^) =>
            lost := Some(request_id);
            false;
          | Result({ request_id, _ })
              when Option.equal(Int.equal, lost^, Some(request_id)) =>
            received := true;
            true;
          | _ => true
          }
        );
      with_page(
        ~order,
        (page, ~run as _, ~finish) => {
          act(page, insert("1"));
          finish_all(finish);
          check(
            bool,
            "received the result without its check",
            true,
            received^,
          );
          /* A replacement worker gets its own fresh message loop. */
          WorkerServer.install_message_handler();
          advance(501.);
          settle(page);
          finish_all(finish);
          check(string, "typed one", "1", text_of(history(page)));
          check_cells(page, ~seen=ref([]), ~settled=true);
        },
      );
    })
  );

/* Losing only Result ends in a visible timeout, with the check intact
   and without silently evaluating the program a second time. */
let lost_result = () => {
  let sends = ref(0);
  let dropped = ref(0);
  let transmit = (send, request) => {
    incr(sends);
    send(request);
  };
  let order = messages =>
    List.filter(messages, ~f=(msg: WorkerServer.ServerMessage.t) =>
      switch (msg) {
      | Result(_) =>
        incr(dropped);
        false;
      | _ => true
      }
    );
  with_slide_worker(() =>
    Test_WorkerServer.Loop.with_timers(advance =>
      with_page(
        ~transmit,
        ~order,
        (page, ~run as _, ~finish) => {
          act(page, insert("1"));
          finish_all(finish);
          check(int, "one lost result", 1, dropped^);
          let statics = cell(page).editor.statics;
          check(
            bool,
            "current check",
            false,
            Haz3lcore.CachedStatics.outdated(statics),
          );
          advance(float_of_int(WorkerClient.eval_timeout_ms) +. 1.);
          settle(page);
          finish_all(finish);
          check(int, "no repeated evaluation", 1, sends^);
          check(
            int,
            "retained revision",
            statics.revision,
            cell(page).editor.statics.revision,
          );
          check(
            bool,
            "still current",
            false,
            Haz3lcore.CachedStatics.outdated(cell(page).editor.statics),
          );
          switch (Util.Calc.get_value(cell(page).result.result)) {
          | ResultFail(Timeout) => ()
          | _ => fail("the missing evaluation did not time out")
          };
        },
      )
    )
  );
};

let with_notices = f => {
  let messages = ref([]);
  let visible = ref(None);
  let saved = SlideCommands.notice^;
  SlideCommands.notice :=
    (
      text => {
        messages := [text, ...messages^];
        visible := Some(text);
        () => visible := None;
      }
    );
  Exn.protect(
    ~finally=() => SlideCommands.notice := saved,
    ~f=() => f(~messages, ~visible),
  );
};

/* These two keys straddle the command deadline in the browser queue. */
let waiting_tab = page => {
  act(page, Globals(ActiveEditor(Paste("let m = (length=1,x=2) in m.l"))));
  act(page, insert("e"));
  let before = text_of(history(page));
  act(page, Editors(Scratch(CellAction(MainEditor(TAB)))));
  act(page, insert("+"));
  Queue.enqueue(page.scheduled, insert("2"));
  before;
};

/* A check by 1999 ms must run Tab once. At 2000 ms without an answer
   skip exactly Tab and explain why. Neither outcome may lose the queue. */
let tab_deadline = (~silent=false, ~answered, ()) =>
  with_slide_worker(() =>
    with_notices((~messages, ~visible) =>
      Test_WorkerServer.Loop.with_timers(advance =>
        with_page(
          ~transmit=
            (send, request) =>
              if (!silent) {
                send(request);
              },
          (page, ~run as _, ~finish) => {
            let before = waiting_tab(page);
            advance(299.);
            check(list(string), "no early notice", [], messages^);
            advance(1.);
            let queued = "Checking types. Your keys are queued.";
            check(option(string), "show the wait", Some(queued), visible^);
            advance(1699.);
            check(
              string,
              "keys still held",
              before,
              text_of(history(page)),
            );
            if (answered) {
              finish_all(finish);
            };
            advance(1.);
            settle(page);
            finish_all(finish);
            let skipped = "Still checking types. Skipped one command.";
            check(
              list(string),
              "one notice per event",
              answered ? [queued] : [skipped, queued],
              messages^,
            );
            check(
              option(string),
              "dismiss the wait",
              answered ? None : Some(skipped),
              visible^,
            );
            check(
              string,
              "following keys in order",
              "let m = (length=1,x=2) in m."
              ++ (answered ? "length" : "le")
              ++ "+2",
              text_of(history(page)),
            );
          },
        )
      )
    )
  );

/* The page keeps the entire undo stack while a real worker loop owns
   the checked walk. Count live caches, including anything reachable
   through closures, replies, samples and suspended continuations. */
let retained_walk = () => {
  module Loop = Test_WorkerServer.Loop;
  let (tag, living) = Test_TypesByDefinition.walk_counter();
  let seen = ref(0);
  let on_walk = walk => {
    incr(seen);
    tag(walk);
  };
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;
        SlideCheck.reset();
      },
    ~f=
      () =>
        with_page((page, ~run as _, ~finish) => {
          WorkerServer.install_message_handler(~on_walk, ());
          let change = action => {
            let before = seen^;
            act(page, action);
            finish();
            if (seen^ <= before) {
              fail("no new worker walk");
            };
            check(
              bool,
              "page has no definition walk",
              true,
              Option.is_none(cell(page).editor.statics.definitions),
            );
          };
          change(
            Globals(ActiveEditor(Paste("let a = 1 in let b = a in b + 2"))),
          );
          for (i in 1 to 10) {
            change(insert(Int.to_string(i mod 10)));
            change(undo);
          };
          check(int, "only the current walk after undo", 1, living());
          Loop.restart(~on_walk, ());
          check(int, "the retired worker releases its walk", 0, living());
          change(redo);
          change(undo);
          check(int, "only the new worker's last walk", 1, living());
        }),
  );
};

/* A hidden page can miss every animation frame from typing through a
   slide switch. On return only the current question may reach the worker.
   A value and check in the same frame must schedule just one action. */
let suspended = () => {
  let frames = Queue.create();
  let timers = Queue.create();
  let drain = queue =>
    while (!Queue.is_empty(queue)) {
      Queue.dequeue_exn(queue, ());
    };
  let frame = SlideCheck.after_frame^;
  let timer = SlideCheck.after_ms^;
  let held = ref([]);
  let hold_result = ref(false);
  let order = messages =>
    if (hold_result^) {
      let (values, rest) =
        List.partition_tf(messages, ~f=(m: WorkerServer.ServerMessage.t) =>
          switch (m) {
          | Result(_) => true
          | NeedFull(_)
          | Ack(_)
          | Checking(_)
          | Checked(_)
          | Stream(_)
          | Coverage(_) => false
          }
        );
      held := held^ @ values;
      rest;
    } else {
      let all = held^ @ messages;
      held := [];
      all;
    };
  let sent = ref(0);
  WorkerClient.slide_mode := Slides;
  SlideCheck.after_frame := (f => Queue.enqueue(frames, f));
  SlideCheck.after_ms := ((_, f) => Queue.enqueue(timers, f));
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;
        SlideCheck.reset();
        SlideCheck.after_frame := frame;
        SlideCheck.after_ms := timer;
      },
    ~f=
      () =>
        with_page(
          ~order,
          ~transmit=
            (send, r) => {
              incr(sent);
              send(r);
            },
          (page, ~run as _, ~finish) => {
            let slide =
              switch (history(page).current.editors) {
              | Scratch({ current, _ }) => current
              | Documentation(_)
              | Tutorial(_)
              | Exercises(_)
              | Config(_) => fail("expected scratch")
              };
            let resume = () => {
              drain(frames);
              ignore(Test_WorkerServer.Loop.drain());
              page.receive();
              drain(frames);
              drain(timers);
              check(
                int,
                "one action for both replies",
                1,
                Queue.length(page.scheduled),
              );
              settle(page);
            };
            type_(page, "12");
            act(page, Editors(Scratch(AddSlide)));
            type_(page, "34");
            check(int, "no frames", 0, sent^);
            resume();
            check(int, "only the last question", 1, sent^);
            check_shown("on showing the tab", ("34", "34"), page);
            act(page, Editors(Scratch(SwitchSlide(slide))));
            resume();
            check_shown("back to the first slide", ("12", "12"), page);
            /* A busy tab can fire the timer after Checked, just
               before Result, with no frame between the messages. */
            hold_result := true;
            let baseline = sent^;
            type_(page, "5");
            drain(frames);
            type_(page, "6");
            drain(frames);
            type_(page, "7");
            drain(frames);
            drain(timers);
            check(int, "skip the overtaken question", baseline + 2, sent^);
            finish();
            check(bool, "held a value", false, List.is_empty(held^));
            drain(timers);
            hold_result := false;
            page.receive();
            check(
              int,
              "value ready for the next frame",
              1,
              Queue.length(page.scheduled),
            );
            drain(frames);
            check(int, "still one render", 1, Queue.length(page.scheduled));
            settle(page);
            check_shown(
              "the worker received the whole burst",
              ("12567", "12567"),
              page,
            );
          },
        ),
  );
};

let mark_deadline = (~members=false, ()) => {
  open Haz3lcore;
  let timer = SlideCheck.after_ms^;
  let alarms = Queue.create();
  WorkerClient.slide_mode := Slides;
  SlideCheck.after_ms :=
    (
      (ms, f) =>
        if (ms == 175) {
          Queue.enqueue(alarms, f);
        } else {
          f();
        }
    );
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := Local;
        SlideCheck.reset();
        SlideCheck.after_ms := timer;
      },
    ~f=
      () =>
        with_page((page, ~run as _, ~finish) => {
          let visible = () =>
            List.length(
              PageStatics.display_marks(
                PageStatics.of_cache(cell(page).editor.statics),
              ).
                errors,
            );
          act(
            page,
            Globals(
              ActiveEditor(
                Paste(members ? signed("other + bad") : "other + bad"),
              ),
            ),
          );
          if (members) {
            ignore(open_members(page));
            check_open(page);
          };
          finish();
          check(int, "start", 2, visible());
          /* At 5 Hz let the mark expire at 175 ms and deliver each
             answer before the next key. Only replies may change rows. */
          module H = Virtual_dom_test_helpers.Node_helpers;
          let globals = Globals.Model.init(~settings=Settings.Model.init, ());
          let outline = Outline.create();
          let marks = ref(OutlineTree.empty);
          let snapshot = () => {
            let editor = cell(page).editor;
            let cursor = CodeWithStatics.Model.get_cursor_info(editor);
            let make = () =>
              ProblemCollection.make(
                ~display_warnings=true,
                [
                  {
                    label: None,
                    sources: [
                      {
                        statics: editor.statics,
                        syntax: editor.editor.syntax,
                      },
                    ],
                  },
                ],
              );
            let (collection, inspected) =
              SlideCheck.problems(~make, ~inspected=cursor.inspected, editor);
            let rows =
              ProblemSidebar.view(
                ~globals,
                ~cursor={
                  ...Cursor.empty,
                  inspected,
                },
                ~collection,
              )
              |> H.unsafe_convert_exn
              |> H.to_string_html;
            if (members) {
              let e = editor.editor;
              let entries = Outline.build(outline, e.syntax.segment);
              let program =
                CompletionQuery.engine_seg(~syntax=e.syntax, e.state.zipper);
              let paths = EntryPath.update(EntryPath.empty, entries);
              marks :=
                OutlineTree.request(
                  ~program,
                  ~paths,
                  ~problems=collection,
                  ~statics=editor.statics,
                  ~evaluation=cell(page).result,
                  marks^,
                );
              let m = List.hd_exn(entries);
              check(
                int,
                "folded module",
                2,
                OutlineTree.errors(marks^, ~folded=true, m),
              );
              check(
                int,
                "open member",
                2,
                OutlineTree.errors(
                  marks^,
                  ~folded=false,
                  List.last_exn(m.children),
                ),
              );
            };
            ((collection.checking, collection.counts), rows);
          };
          let last = ref(snapshot());
          let counts = ref(0);
          let lists = ref(0);
          let observe = () => {
            let (badge, rows) as now = snapshot();
            if (!Poly.equal(badge, fst(last^))) {
              incr(counts);
            };
            if (!String.equal(rows, snd(last^))) {
              incr(lists);
            };
            last := now;
          };

          for (_i in 1 to 10) {
            type_(page, "q");
            observe();
            if (Queue.is_empty(alarms)) {
              fail("no mark deadline in " ++ text_of(history(page)));
            };
            Queue.dequeue_exn(alarms, ());
            settle(page);
            observe();
            check(int, "no changes until the reply", _i - 1, lists^);
            finish();
            observe();
          };
          check(int, "no count changes", 0, counts^);
          check(int, "only answers change rows", 10, lists^);
          type_(page, "qr");
          check(int, "no intervening blink", 2, visible());
          check(
            bool,
            "no command answers",
            true,
            CachedStatics.outdated(cell(page).editor.statics),
          );
          check(
            int,
            "edits share the first deadline",
            1,
            Queue.length(alarms),
          );
          Queue.dequeue_exn(alarms, ());
          settle(page);
          check(int, "only the changed mark expires", 1, visible());
          type_(page, "s");
          check(int, "further typing does not revive the mark", 1, visible());
          finish();
          check(int, "new answer", 2, visible());
        }),
  );
};

/* Each row starts the page twice, once for immediate checks and once
   with a worker. The first generated row alone can exceed the quick
   budget. The quick Undo and silent-worker examples cover both ways a
   waiting completion can release the keys behind it. */
let command_rows =
  QCheck.(
    triple(
      int_bound(13),
      map(
        xs => [14, ...xs],
        list_size(
          Gen.int_range(1, 5),
          oneof_weighted([
            (5, int_bound(17)),
            (2, always(18)),
            (2, always(19)),
            (2, always(20)),
            (2, always(22)),
            (2, always(23)),
            (1, always(24)),
            (1, always(25)),
            (1, always(21)),
          ]),
        ),
      )
      |> set_print(Print.(list(int))),
      /* Keep whole bursts behind a command as well as random gaps. */
      oneof_weighted([
        (1, always(0)),
        (1, always(256)),
        (3, int_bound(511)),
      ]),
    )
  )
  |> QCheck.set_print(QCheck.Print.(triple(int, list(int), int)));

/* Compare the exact same evaluation with and without caret questions.
   Count calls to the worker's slice entry point, including preparation. */
let no_extra_slices = ((moves, interval)) => {
  module Loop = Test_WorkerServer.Loop;
  let measure = count => {
    let slices = ref(0);
    WorkerClient.slide_mode := Slides;
    Exn.protect(
      ~finally=
        () => {
          WorkerClient.slide_mode := Local;
          SlideCheck.reset();
        },
      ~f=
        () =>
          with_page((page, ~run as _, ~finish as _) => {
            act(
              page,
              Globals(
                ActiveEditor(
                  Paste("let y = 1 in length(range(1, 3000)) + y"),
                ),
              ),
            );
            let position = () => {
              let e = cell(page).editor.editor;
              Haz3lcore.Zipper.Caret.point(e.syntax.measured, e.state.zipper);
            };
            let progress = () =>
              EvalResult.Model.pending_eval_ids(
                ~statics=
                  Haz3lcore.PageStatics.of_cache(cell(page).editor.statics),
                cell(page).result,
              );
            let hidden = () =>
              if (!Util.Id.Map.is_empty(progress())) {
                fail("showed progress before the check");
              };
            hidden();
            for (i in 1 to count) {
              for (_ in 1 to interval) {
                Loop.run_slice();
                incr(slices);
              };
              page.receive();
              settle(page);
              if (i == 1 && Util.Id.Map.is_empty(progress())) {
                fail("missing progress after the check");
              };
              let before = position();
              let request = cell(page).editor.statics.requested;
              act(
                page,
                i mod 2 == 1
                  ? Globals(ActiveEditor(Move(Local(Left, ByChar))))
                  : move_right,
              );
              let after = position();
              check(
                int,
                "one character",
                before.col + (i mod 2 == 1 ? (-1) : 1),
                after.col,
              );
              check(
                bool,
                "a new question",
                true,
                cell(page).editor.statics.requested > request,
              );
              hidden();
            };
            slices := slices^ + Loop.drain();
            page.receive();
            settle(page);
            check(
              bool,
              "answered the last question",
              false,
              Haz3lcore.CachedStatics.outdated(cell(page).editor.statics),
            );
            check(
              bool,
              "completed the run",
              true,
              Option.is_some(EvalResult.Model.get_value(cell(page).result)),
            );
          }),
    );
    slices^;
  };
  let ordinary = measure(0);
  let moved = measure(moves);
  if (ordinary != moved) {
    QCheck.Test.fail_reportf("%d slices became %d", ordinary, moved);
  };
  true;
};
let expedite = () => {
  let timers = Queue.create();
  let old = SlideCheck.after_ms^;
  let sent = ref(0);
  SlideCheck.after_ms := ((_, f) => Queue.enqueue(timers, f));
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        SlideCheck.after_ms := old;
        SlideCheck.reset();
        WorkerClient.slide_mode := Local;
      },
    ~f=
      () =>
        with_page(
          ~transmit=
            (send, r) => {
              incr(sent);
              send(r);
            },
          (page, ~run as _, ~finish) => {
            act(
              page,
              Globals(ActiveEditor(Paste("let m = (length=1,x=2) in m."))),
            );
            finish();
            act(page, insert("l"));
            let before = sent^;
            act(page, insert("e"));
            check(int, "overtaken edit deferred", before, sent^);
            act(page, Editors(Scratch(CellAction(MainEditor(TAB)))));
            check(int, "waiting Tab posts immediately", before + 1, sent^);
            Queue.iter(timers, ~f=f => f());
            check(int, "timer does not post twice", before + 1, sent^);
            finish();
          },
        ),
  );
};
let bad_answer = repair => {
  let old = SlideCommands.notice^;
  let notices = ref([]);
  SlideCommands.notice :=
    (
      text => {
        notices := [text, ...notices^];
        () => ();
      }
    );
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        SlideCheck.reset();
        WorkerClient.slide_mode := Local;
        SlideCommands.notice := old;
      },
    ~f=
      () => {
        let count = ref(0);
        let order = messages =>
          List.map(messages, ~f=(msg: WorkerServer.ServerMessage.t) =>
            switch (msg) {
            | Checked({ request_id, key, reply }) =>
              incr(count);
              if (count^ != 2) {
                msg;
              } else {
                let reply =
                  repair
                    ? Option.map(reply, ~f=r =>
                        Haz3lcore.PageReply.difference(((-10), r), r)
                      )
                    : None;
                WorkerServer.ServerMessage.Checked({
                  request_id,
                  key,
                  reply,
                });
              };
            | _ => msg
            }
          );
        with_page(
          ~order,
          (page, ~run as _, ~finish) => {
            act(
              page,
              Globals(ActiveEditor(Paste("let m = (length=1,x=2) in m.l"))),
            );
            finish();
            act(page, insert("e"));
            act(page, Editors(Scratch(CellAction(MainEditor(TAB)))));
            if (repair) {
              finish();
              finish();
              check(int, "one full retry", 3, count^);
              check(
                bool,
                "Tab completes after recovery",
                true,
                String.is_substring(
                  text_of(history(page)),
                  ~substring="m.length",
                ),
              );
            } else {
              finish();
              let editor = cell(page).editor;
              check(
                option(string),
                "terminal inspector",
                Some("This program could not be checked."),
                Haz3lcore.PageStatics.checking(
                  Haz3lcore.PageStatics.of_cache(editor.statics),
                ),
              );
              check(
                bool,
                "no command timer needed",
                true,
                !List.is_empty(notices^),
              );
              let before = editor.editor.state.zipper;
              notices := [];
              act(
                page,
                Globals(ActiveEditor(Move(Goal(NextProblem(Right))))),
              );
              check(
                bool,
                "failed next problem explains why",
                true,
                !List.is_empty(notices^),
              );
              check(
                bool,
                "failed next problem stays put",
                true,
                Haz3lcore.Zipper.equal(
                  before,
                  cell(page).editor.editor.state.zipper,
                ),
              );
              act(page, insert("+"));
              check(
                bool,
                "input unblocked",
                true,
                String.is_substring(
                  text_of(history(page)),
                  ~substring="m.le+",
                ),
              );
            };
          },
        );
      },
  );
};
let without_worker = () => {
  let saved = WorkerClient.slide_mode^;
  WorkerClient.slide_mode := Unavailable;
  Exn.protect(
    ~finally=() => WorkerClient.slide_mode := saved,
    ~f=
      () =>
        with_page(
          ~transmit=(_, _) => fail("requested an unavailable worker"),
          (page, ~run as _, ~finish as _) => {
            /* Each nonzero step around the five modes visits every mode. */
            let modes: array(Editors.Model.mode) = [|
              Scratch,
              Tutorial,
              Documentation,
              Exercises,
              Config,
            |];
            for (step in 1 to 4) {
              for (i in 1 to 5) {
                let mode = modes[i * step mod 5];
                act(page, Editors(SwitchMode(mode)));
                check(
                  bool,
                  Editors.Model.show_mode(mode),
                  true,
                  Poly.equal(
                    mode,
                    Editors.Model.mode_of(history(page).current.editors),
                  ),
                );
              };
            };
          },
        ),
  );
};
/* The same commands as CellStack's local catch-up test. Withhold the
   check until both the command and any following key are queued. */
let pane_queries = mode => {
  open Haz3lcore;
  let old = WorkerClient.slide_mode^;
  WorkerClient.slide_mode := mode;
  let remote = Poly.equal(mode, Slides);
  Exn.protect(
    ~finally=
      () => {
        WorkerClient.slide_mode := old;
        SlideCheck.reset();
      },
    ~f=
      () =>
        List.iter(
          [
            [CodeEditable.Update.ContextMenu(Open)],
            [
              Perform(Select(Term(Current))),
              Perform(Select(Term(Current))),
            ],
            [
              Perform(Select(Smart(2, Left))),
              Perform(Select(Smart(3, Left))),
            ],
          ],
          ~f=commands =>
          with_page((page, ~run as _, ~finish) => {
            act(page, Globals(ActiveEditor(Paste("let x = 1 + 2 in\nx"))));
            finish_all(finish);
            let x =
              List.hd_exn(
                Outline.build(
                  Outline.create(),
                  cell(page).editor.editor.syntax.segment,
                ),
              ).
                id;
            let stack = a => act(page, Editors(Scratch(Stack(a))));
            let key = a => stack(In(x, a));
            let pane = () =>
              List.Assoc.find_exn(
                scratchpad_of(history(page)).stack.panes,
                x,
                ~equal=Id.equal,
              );
            let selected = () =>
              Printer.of_segment(
                pane().editor.state.zipper.selection.content,
              );
            stack(Open(x));
            key(
              Perform(
                Move(
                  Point(
                    {
                      row: 0,
                      col: 9,
                    },
                    None,
                  ),
                ),
              ),
            );
            finish_all(finish);
            key(Perform(Insert("0")));
            check(
              bool,
              "edit awaiting check",
              !Poly.equal(mode, Unavailable),
              CachedStatics.outdated(cell(page).editor.statics),
            );
            List.iter(commands, ~f=key);
            if (remote) {
              check(
                bool,
                "whole still waiting",
                true,
                CachedStatics.outdated(cell(page).editor.statics),
              );
              check(
                bool,
                "menu waits",
                false,
                CodeEditable.Model.context_menu_is_open(pane()),
              );
              check(string, "selection waits", "", selected());
              finish_all(finish);
            };
            check(
              bool,
              "whole checked",
              false,
              CachedStatics.outdated(cell(page).editor.statics),
            );
            check(
              bool,
              "cell checked",
              false,
              CachedStatics.outdated(pane().statics),
            );
            check(
              bool,
              "source of check",
              remote,
              Option.is_some(pane().statics.relations),
            );
            switch (commands) {
            | [ContextMenu(_)] => Test_CellStack.check_probe_menu(pane())
            | _ => check(string, "expanded selection", "10 + 2", selected())
            };
          })
        ),
  );
};

let tests = (
  "Undo during a run",
  [
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      QCheck.Test.make(
        ~name="caret moves add no slices",
        ~count=6,
        QCheck.(pair(int_range(1, 6), int_range(1, 20))),
        no_extra_slices,
      ),
    ),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      QCheck.Test.make(
        ~name="commands and following keys keep their order",
        ~count=60,
        command_rows,
        ordered,
      ),
    ),
  ]
  @ [
    test_case("An open cell waits for menu and selection answers", `Slow, () =>
      pane_queries(Slides)
    ),
    test_case(
      "An open cell catches up locally for menu and selection", `Slow, () =>
      pane_queries(Local)
    ),
    test_case("Menu and selection in an open cell without a worker", `Slow, () =>
      pane_queries(Unavailable)
    ),
    test_case("Problems and outline counts in a signed module", `Slow, () =>
      mark_deadline(~members=true, ())
    ),
    test_case("Tab and undo in one of two open cells", `Slow, () =>
      ignore(ordered((10, [14, 16], 0)))
    ),
    test_case("F2 in one of two open cells", `Slow, () =>
      ignore(ordered((11, [14, 16], 128)))
    ),
    test_case("every mode switch without a worker", `Slow, without_worker),
    test_case("turning evaluation off after placing a probe", `Slow, () =>
      ignore(ordered((2, [14, 19], 16)))
    ),
    test_case("Tab expedites an overtaken question", `Slow, expedite),
    test_case("failed check ends the command", `Slow, () =>
      bad_answer(false)
    ),
    test_case("wrong base retries once", `Slow, () => bad_answer(true)),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "slide answers follow undo, settings and changes of slide",
      sessions(~short=QuickAndSlow.is_quick_run, ()),
      inputs => {
        WorkerClient.slide_mode := Slides;
        Exn.protect(
          ~finally=
            () => {
              WorkerClient.slide_mode := Local;

              SlideCheck.reset();
            },
          ~f=() => ends_with_its_own_result(inputs),
        );
      },
    )
  @ [
    test_case(
      "Typing across slides with animation frames suspended",
      `Slow,
      suspended,
    ),
    test_case("A late answer expires just the changed piece", `Slow, () =>
      mark_deadline()
    ),
    test_case(
      "Skip only the waiting command when the worker is silent",
      `Quick,
      tab_deadline(~silent=true, ~answered=false),
    ),
    test_case(
      "A setting changed while Tab waits does not skip it",
      `Quick,
      setting_behind_command,
    ),
    test_case(
      "Marks stay when undo or a slide brings back their program",
      `Quick,
      marks_come_back,
    ),
    test_case("Undo behind a completion undoes the last typed key", `Quick, () =>
      ignore(ordered((0, [14, 16], 0)))
    ),
    test_case(
      "One live worker walk across edits, undo and restart",
      `Slow,
      retained_walk,
    ),
    test_case(
      "New automatic probes receive samples with no further key",
      `Slow,
      () => {
        ignore(ordered((9, [], 128)));
        ignore(ordered((8, [], 128)));
      },
    ),
    test_case(
      "Immediate Tab when the worker cannot start",
      `Quick,
      () => {
        let saved = WorkerClient.slide_mode^;
        WorkerClient.slide_mode := Unavailable;
        Exn.protect(
          ~finally=() => WorkerClient.slide_mode := saved,
          ~f=
            () =>
              with_page((page, ~run as _, ~finish as _) => {
                act(
                  page,
                  Globals(
                    ActiveEditor(Paste("let m = (length=1,x=2) in m.l")),
                  ),
                );
                act(page, insert("e"));
                act(page, Editors(Scratch(CellAction(MainEditor(TAB)))));
                type_(page, "+1");
                check_shown(
                  "the checked offer and the local value",
                  ("let m = (length=1,x=2) in m.length+1", "2"),
                  page,
                );
              }),
        );
      },
    ),
    test_case(
      "Replace a worker stopped during the current check",
      `Quick,
      () => {
        let stopped = ref(true);
        let order = messages =>
          ! stopped^
            ? messages
            : List.filter(
                messages, ~f=(message: WorkerServer.ServerMessage.t) =>
                switch (message) {
                | Ack(_)
                | Checking(_) => true
                | NeedFull(_)
                | Checked(_)
                | Stream(_)
                | Result(_)
                | Coverage(_) => false
                }
              );
        WorkerClient.slide_mode := Slides;
        Exn.protect(
          ~finally=
            () => {
              WorkerClient.slide_mode := Local;
              SlideCheck.reset();
            },
          ~f=
            () =>
              Test_WorkerServer.Loop.with_timers(advance =>
                with_page(
                  ~order,
                  (page, ~run as _, ~finish) => {
                    act(page, insert("1"));
                    finish();
                    check_shown(
                      "worker went silent",
                      ("1", "pending"),
                      page,
                    );
                    WorkerServer.install_message_handler();
                    stopped := false;
                    advance(60001.);
                    finish();
                    check_shown("no new key needed", ("1", "1"), page);
                    check(
                      bool,
                      "restored check",
                      false,
                      Haz3lcore.CachedStatics.outdated(
                        cell(page).editor.statics,
                      ),
                    );
                  },
                )
              ),
        );
      },
    ),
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
        finish_all(finish);
        check_shown("with the pin", ("1", "1"), page);
        act(page, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* A drawer's fold is an undo step, but no edit: the run goes on under it,
       and undoing the fold drops the run, as undoing an edit does. */
    test_case("A fold during a run, undone and redone", `Quick, () =>
      with_page(
        ~tail_probe=false,
        (page, ~run, ~finish) => {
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
        },
      )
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
    /* A failure before the worker's Ack (e.g. ACK timeout) must clear the
       previous version's probe/test dynamics rather than leaving them beside
       the error. */
    test_case(
      "A failure before the Ack clears stale dynamics from the old program",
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
    /* For the first half a second a run sends nothing (first_stream_ms). The
       probes and tests of the last one stay until then, or until the result,
       so that they do not blink at every edit; those of a run that failed
       without sending any are not left beside the error. */
    test_case(
      "Probes and tests stay after an edit until the run sends its own",
      `Slow,
      () =>
      with_page((page, ~run, ~finish) => {
        let first_stream_ms = 500.;
        Test_WorkerServer.Loop.now := 0.;
        let results = () => {
          let result = cell(page).result;
          /* The manual argument probe can stream before the call
             returns. Its result drawer keeps the previous answer. */
          let tail =
            cell(page).editor.editor.state.zipper.refractors.tail_target;
          let displayed = EvalResult.Model.dynamics(~tail, result);
          let id = Option.value_exn(tail);
          let ordinary =
            Util.Id.Map.remove(displayed, id)
            |> Util.Id.Map.data
            |> List.concat;
          let drawer =
            Util.Id.Map.find(displayed, id) |> Option.value(~default=[]);
          let samples =
            ordinary
            @ drawer
            |> List.map(~f=({ value, _ }: Language.Sample.t) =>
                 switch (value.term) {
                 | Atom(Int(n)) => Bigint.to_string(n)
                 | _ => "another value"
                 }
               );
          let tests =
            switch (EvalResult.Model.test_results(result)) {
            | Some({ total: 1, passing: 1, _ }) => "passing"
            | Some({ total: 1, failing: 1, _ }) => "failing"
            | Some(_) => "not one test"
            | None => "blank"
            };
          (snd(shown(page)), samples @ [tests]);
        };
        let check_results = (msg, expected) =>
          check(pair(string, list(string)), msg, expected, results());
        act(
          page,
          Globals(
            ActiveEditor(
              Paste(
                "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in let go(n) = test n == 0 end; fib(n) in go(^^probe(0))",
              ),
            ),
          ),
        );
        /* before the 0 */
        for (_ in 1 to 2) {
          act(page, Globals(ActiveEditor(Move(Local(Left, ByChar)))));
        };
        refresh(page);
        finish();
        check_results("the first run", ("0", ["0", "0", "passing"]));

        /* a run that has the worker's Ack, and has begun */
        let edit = () => {
          type_(page, "1");
          refresh(page);
          check_results("asked", ("pending", ["0", "0", "passing"]));
          run(0);
          check_results("taken", ("pending", ["0", "0", "passing"]));
          run(2);
          check_results("begun", ("pending", ["0", "0", "passing"]));
        };
        edit();
        Test_WorkerServer.Loop.now := first_stream_ms;
        run(1);
        check_results(
          "the first stream",
          ("pending", ["10", "0", "failing"]),
        );
        finish();
        check_results("the result", ("55", ["10", "55", "failing"]));

        act(page, undo);
        refresh(page);
        finish();
        check_results("undone", ("0", ["0", "0", "passing"]));
        edit();
        switch (WorkerClient.latest_request^) {
        | None => fail("expected in-flight request")
        | Some({ request, callbacks, _ }) =>
          WorkerClient.latest_request := None;
          callbacks.on_timeout(request.batch);
        };
        settle(page);
        check_results("failed before it sent any", ("failed", ["blank"]));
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
  @ [
    test_case("recover a missing check after the result", `Quick, lost_check),
    test_case(
      "duplicate an accepted edit of a capture",
      `Quick,
      duplicate_edit,
    ),
  ]
  @ [
    test_case("lose only the evaluation", `Quick, lost_result),
    test_case(
      "receive the answer after skipping Tab",
      `Quick,
      tab_deadline(~answered=false),
    ),
    test_case(
      "answer just before the command deadline",
      `Quick,
      tab_deadline(~answered=true),
    ),
  ]
  @ history_posts
  @ cells_that_go
  @ QuickAndSlow.law(
      /* Keep both quick sessions on the short integer program. Opening
         exercise pages and running longer prefixes belongs in the 500
         full sessions, which include all modes and up to 20 steps. */
      ~quick=2,
      ~count=500,
      ~slow_cases=sessions(),
      "However runs are overtaken and undone, a cell gets its own result",
      sessions(~short=true, ()),
      ends_with_its_own_result,
    )
  @ [
    test_case("Step into a sample while the check waits", `Slow, () =>
      ignore(ordered((12, [], 256)))
    ),
    test_case("Pin a sample before the next key", `Slow, () =>
      ignore(ordered((13, [14, 16], 128)))
    ),
    test_case("A partial result cannot decide the automatic focus", `Quick, () =>
      automatic_focus("1;\n2")
    ),
    test_case("The automatic focus is independent of reply order", `Slow, () =>
      List.iter(
        ["1;\n2", "[1,\n2]", "let x = 1 in\nx + "],
        ~f=automatic_focus,
      )
    ),
    test_case("Keep the parameter probe while the drawer moves", `Quick, () =>
      parameter_probe()
    ),
    test_case("Toggle the drawer while waiting", `Quick, () =>
      parameter_probe(~during=TailProbe, ())
    ),
    test_case("Toggle evaluation while waiting", `Quick, () =>
      parameter_probe(~during=Dynamics, ())
    ),
  ],
);
