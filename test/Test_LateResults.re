open Web;
open Test_Undo;
open PlayedWorker;

/* Check before Calculate has a chance to hide what Update just did. */
let unchanged = (page, action) => {
  let before = all_cells(page);
  apply_one(
    ~after_update=
      page => {
        List.iter2_exn(before, all_cells(page), ~f=((key, old), (_, now)) =>
          if (!phys_equal(old.result, now.result)) {
            Alcotest.fail(key ++ " changed for a late or repeated answer");
          }
        )
      },
    page,
    action,
  );
};

let with_reply = f =>
  with_page((page, ~run as _, ~finish as _) => {
    type_(page, "1");
    refresh(page);
    start(page);
    complete(page);
    let ack = Queue.dequeue_exn(page.scheduled);
    let value = Queue.dequeue_exn(page.scheduled);
    f(page, ack, value);
  });

let examples =
  Alcotest.[
    test_case("An answer is spent once", `Quick, () =>
      with_reply((page, _, value) => {
        act(page, value);
        unchanged(page, value);
      })
    ),
    test_case("An acknowledgement after the answer", `Quick, () =>
      with_reply((page, ack, value) => {
        act(page, value);
        unchanged(page, ack);
      })
    ),
    test_case("A repeated acknowledgement", `Quick, () =>
      with_reply((page, ack, _) => {
        act(page, ack);
        unchanged(page, ack);
      })
    ),
    test_case("A reply while waiting to check the next edit", `Quick, () =>
      with_reply((page, ack, value) => {
        type_(page, "2");
        unchanged(page, ack);
        unchanged(page, value);
      })
    ),
    test_case("A queued answer after reset or scratch import", `Quick, () =>
      with_reply((page, _, value) => {
        let saved =
          CellEditor.Model.persist(cell(page))
          |> CellEditor.Model.sexp_of_persistent
          |> Sexplib.Sexp.to_string;
        act(page, Editors(Scratch(ResetCurrent)));
        unchanged(page, value);
        fire_timer(page);
        complete(page);
        let empty = Queue.dequeue_exn(page.scheduled);
        act(page, Editors(Scratch(FinishImportScratchpad(Some(saved)))));
        unchanged(page, empty);
        fire_timer(page);
        complete(page);
        settle(page);
        check_shown("imported", ("1", "1"), page);
      })
    ),
    test_case("A reply after deleting its cell", `Quick, () =>
      with_page((page, ~run as _, ~finish as _) => {
        act(page, Globals(Set(InstructorMode)));
        act(page, Editors(SwitchMode(Exercises)));
        let instructor = a =>
          Page.Update.Editors(Exercises(Exercise(Instructor(a))));
        act(page, instructor(AddBuggyImplementation));
        refresh(page);
        start(page);
        let waiting = Queue.to_list(page.scheduled);
        Queue.clear(page.scheduled);
        let i =
          switch (history(page).current.editors) {
          | Exercises(m) =>
            switch (ExercisesMode.Model.get_current(m)) {
            | Code(m) => List.length(m.cells.hidden_bugs) - 1
            | Derivation(_)
            | Theorem(_) => fail("expected code exercise")
            }
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Config(_) => fail("expected exercise")
          };
        if (List.is_empty(waiting)) {
          fail("no acknowledgement queued before deletion");
        };
        act(page, instructor(DeleteBuggyImplementation(i)));
        List.iter(waiting, ~f=unchanged(page));
      })
    ),
    test_case("Undo to a deferred check after its timer fired", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1");
        act(page, pin);
        fire_timer(page);
        finish();
        act(page, undo);
        fire_timer(page);
        finish();
        check_shown("unpin", ("1", "1"), page);
      })
    ),
  ];

open LateHistory;

/* The page installs the timeout closure itself. Record it along with
   postMessage, so playing its expiry also runs the real client cleanup.
   Debounce is a separate input. No wall clock runs during the play. */
let with_timers = f => {
  module Js = Js_of_ocaml.Js;
  /* WorkerClient gives a timer that fired late a grace period. Time
     spent checking or drawing on the test machine cannot decide that. */
  let time = ref(0.);
  let now = Js.Unsafe.inject(Js.wrap_callback(() => Js.float(time^)));
  let timeout = ref(() => failwith("no evaluation timer"));
  let set_timer = (callback, delay) => {
    if (delay == WorkerClient.eval_timeout_ms) {
      let due = time^ +. float_of_int(delay);
      timeout :=
        (
          () => {
            time := Float.max(time^, due);
            ignore(Js.Unsafe.fun_call(callback, [||]));
          }
        );
    };
    1;
  };
  let slide = ref(0);
  let next = (_, _) => {
    incr(slide);
    Js.string("Test slide " ++ Int.to_string(slide^));
  };
  FakePage.with_props(
    FakePage.window,
    [
      ("setTimeout", Js.Unsafe.inject(Js.wrap_callback(set_timer))),
      ("clearTimeout", Js.Unsafe.inject(Js.wrap_callback(_ => ()))),
      ("confirm", Js.Unsafe.inject(Js.wrap_callback(_ => Js._true))),
      ("prompt", Js.Unsafe.inject(Js.wrap_callback(next))),
    ],
    () =>
    FakePage.with_props(
      Js.Unsafe.get(Js.Unsafe.global, "performance"), [("now", now)], () =>
      f(timeout)
    )
  );
};

let aim = what => QuickAndSlow.aim(~minimum=1, what);
let late = aim("late");
let crossed = aim("crossed");
let twice = aim("twice");
let never = aim("never");
let gone = aim("after deletion");
let starts = aim("acknowledgements");
let partials = aim("partial results");
let successes = aim("final results");
let failures = aim("failures");
let timeouts = aim("timeouts");
let docs = aim("documentation starts");
let exercises = aim("exercise starts");
let interrupted =
  QuickAndSlow.aim(
    ~minimum=8,
    "histories undoing to an interrupted run without editing",
  );
let aims = [
  late,
  crossed,
  twice,
  never,
  gone,
  starts,
  partials,
  successes,
  failures,
  timeouts,
  docs,
  exercises,
  interrupted,
];
let count = QuickAndSlow.reach;

type origin =
  | Scratchpad(EditorMode.t, string)
  | ExerciseAt(int)
  | Other;

type job = {
  wire: WorkerServer.Request.t,
  sent: int,
  settings: Language.CoreSettings.t,
  /* A batch can carry a cell that asked under an earlier number. */
  owners: list((string, option(int))),
  origin,
  expiry: unit => unit,
  answers:
    Lazy.t(
      list(
        (
          string,
          (
            list(WorkerServer.ServerMessage.stream_update),
            WorkerServer.Response.value,
          ),
        ),
      ),
    ),
};

type message = {
  job,
  reply,
  actions: list(Page.Update.t),
  keys: list(string),
};

let origin = page => {
  let editors = history(page).current.editors;
  switch (editors) {
  | Scratch(m)
  | Documentation(m) =>
    Scratchpad(
      Editors.Model.mode_of(editors),
      List.nth_exn(m.scratchpads, m.current).name,
    )
  | Exercises(m) => ExerciseAt(m.current)
  | Config(_)
  | Tutorial(_) => Other
  };
};

let nth = (xs, n, f) =>
  switch (xs) {
  | [] => ()
  | [_, ..._] => f(List.nth_exn(xs, Int.rem(n, List.length(xs))))
  };
let remove = (x, xs) => List.filter(xs, ~f=y => !phys_equal(x, y));
let lookup = (xs, key) => List.Assoc.find(xs, key, ~equal=String.equal);

let check_view = page => {
  Edit.view_page(history(page));
  List.iter(
    cells(page),
    ~f=((_, c)) => {
      let z = c.editor.editor.state.zipper;
      /* Force an independent check without firing the page's timer or
         installing the result. An unchecked edit is still a real state. */
      Option.iter(c.editor.statics.catch_up, ~f=check => ignore(check(z)));
      Edit.check_caret(z);
      Edit.check_ids(z);
      switch (c.result.display) {
      | Evaluation(Calculated(Some((_, display)))) =>
        Edit.check_ids(display.editor.state.zipper)
      | Evaluation(Pending | Calculated(None))
      | Stepper(_) => ()
      };
    },
  );
};

/* Have the livelit render a slider and make its own SetSyntax, as on
   a drag. A shrink can remove the paste that supplied the slider. */
let drag = (page, n) => {
  let z = Edit.zipper(history(page));
  switch (Test_LivelitProj.infos_at(z)) {
  | [({ kind: Livelit, _ } as p, info)] =>
    let sent = ref(None);
    let slider =
      Test_LivelitProj.view_of(~on_syntax=s => sent := Some(s), info, p);
    Virtual_dom_test_helpers.Node_helpers.(
      FakePage.control_hazel(
        select_first_exn(slider, ~selector="input"),
        [],
        "oninput",
        Int.to_string(n),
      )
    );
    Some(
      Test_Undo.edit(
        Project(SetSyntax(0, Livelit, Option.value_exn(sent^))),
      ),
    );
  /* Only the single slider fixture above supplies the input to drag. */
  | _ => None
  };
};

let terminal =
  fun
  | Final
  | Timeout
  | Failure => true
  | Ack
  | Partial => false;
let same_program = Language.Equality.for_evaluation(~remember=false, ()).exp;

/* Only an answer to the still pending program at this cell may change it. */
let belongs_to_cell =
    (settings: Language.CoreSettings.t, msg, key, c: CellEditor.Model.t) => {
  let statics = c.editor.statics;
  let require = (ok, reason) =>
    if (!ok) {
      failwith(
        "late "
        ++ show_reply(msg.reply)
        ++ " changed cell "
        ++ key
        ++ " ("
        ++ reason
        ++ ")",
      );
    };
  let owner = lookup(msg.job.owners, key) |> Option.join;
  require(List.mem(msg.keys, key, ~equal=String.equal), "wrong key");
  require(
    Option.is_some(owner) && Option.equal(Int.equal, owner, c.result.asked),
    "wrong or spent number",
  );
  require(Option.is_none(statics.catch_up), "unchecked edit");
  require(
    settings.dynamics
    && Language.CoreSettings.eq_ignoring_stepper_modals(
         settings,
         msg.job.settings,
       ),
    "changed settings",
  );
  let input = lookup(msg.job.wire.batch, key) |> Option.value_exn;
  require(
    same_program(statics.elaborated, input.expr),
    "different checked program",
  );
  require(
    Language.Sample.equal_targets(
      statics.targets,
      input.eval_info_map.targets,
    ),
    "different sample targets",
  );
  switch (Util.Calc.get_value(c.result.result)) {
  | ResultPending(AwaitingWorkerAck) => ()
  | ResultPending(Evaluating) =>
    require(!Poly.equal(msg.reply, Ack), "repeated ack")
  | ResultOk(_)
  | ResultFail(_) => require(false, "finished")
  };
};

let active = job =>
  Option.exists(WorkerClient.latest_request^, ~f=live =>
    live.request.request_id == job.wire.request_id
  );
/* A carried key has its original number. A received final can
   still finish the cell after the client forgets the request.
   Neither an old wire message nor a queued ack can finish it. */
let can_finish = (jobs, waiting) => {
  let running = List.find(jobs, ~f=active);

  (key, id) => {
    let owns = job =>
      Option.equal(
        Int.equal,
        lookup(job.owners, key) |> Option.join,
        Some(id),
      );
    Option.exists(running, ~f=owns)
    || List.exists(waiting, ~f=msg => terminal(msg.reply) && owns(msg.job));
  };
};
/* Every running cell has a request, a final reply in the queue or a check due. */
let running_can_finish = (page, live) => {
  let visible = cells(page);
  List.iter(visible, ~f=((key, c)) =>
    if (EvalResult.Model.eval_is_pending(c.result)) {
      switch (c.result.asked) {
      | Some(id) when live(key, id) => ()
      | None
          when
            Option.is_some(c.editor.statics.catch_up)
            && CodeWithStatics.StaticsDebounce.pending() =>
        ()
      | Some(_)
      | None =>
        failwith("cell " ++ key ++ " is Running with no way to finish")
      };
    }
  );
  List.iter(all_cells(page), ~f=((key, c)) =>
    if (!List.Assoc.mem(visible, key, ~equal=String.equal)
        && EvalResult.Model.eval_is_pending(c.result)) {
      switch (c.result.asked) {
      | Some(id) when !WorkerClient.is_abandoned(id) && !live(key, id) =>
        failwith("hidden cell " ++ key ++ " is Running with no way to finish")
      | Some(_)
      | None => ()
      };
    }
  );
};

/* Once all the replies and checks have run, no cell is still waiting. */
let settled = page => {
  let visible = cells(page);
  List.iter(
    visible,
    ~f=((key, c)) => {
      if (Option.is_some(c.editor.statics.catch_up)) {
        failwith(key ++ " lost its check");
      };
      if (Option.is_some(c.result.asked)
          || EvalResult.Model.eval_is_pending(c.result)) {
        failwith(key ++ " still Running after all replies");
      };
    },
  );
  List.iter(all_cells(page), ~f=((key, c)) =>
    if (!List.Assoc.mem(visible, key, ~equal=String.equal)) {
      switch (c.result.asked) {
      | Some(id) when !WorkerClient.is_abandoned(id) =>
        failwith("hidden cell " ++ key ++ " still waiting after all replies")
      | Some(_)
      | None => ()
      };
    }
  );
};

/* There are two queues. A message can arrive after a newer request,
   or be received on time and wait in the action queue over an edit.
   In particular the client clears latest_request BEFORE a final action. */
let schedule = (page: page, timeout, source) => {
  let edits = ref(0);
  let injected = ref([]);
  let jobs: ref(list(job)) = ref([]);
  let waiting: ref(list(message)) = ref([]);
  let delivered: ref(list(message)) = ref([]);
  let latest = ref(0);
  let settings = () => history(page).current.globals.settings.core;
  /* Exercise incremental reuse even for the small repaste examples.
     As in Test_WorkerServer, vary only the cost used by the worker gate.
     FreshPage still runs with an empty cache. */
  let replay = (v: WorkerServer.Request.value) =>
    evaluate({
      ...v,
      prev: {
        ...v.prev,
        steps: max(v.prev.steps, WorkerServer.incremental_min_prev_steps),
      },
    });
  let posted = () => {
    Option.iter(
      page.request^,
      ~f=wire => {
        page.request := None;
        let here = all_cells(page);
        if (List.contains_dup(
              List.map(wire.batch, ~f=fst),
              ~compare=String.compare,
            )) {
          failwith("two programs for one cell in the worker request");
        };
        let owners =
          List.map(wire.batch, ~f=((key, _)) =>
            switch (lookup(here, key)) {
            | None => failwith("worker asked for an absent cell " ++ key)
            | Some(c) => (key, c.result.asked)
            }
          );
        let answers =
          lazy(List.map(wire.batch, ~f=((key, v)) => (key, replay(v))));
        jobs :=
          [
            {
              wire,
              owners,
              sent: edits^,
              origin: origin(page),
              expiry: timeout^,
              answers,
              settings: settings(),
            },
            ...jobs^,
          ];
      },
    );
  };
  let rec apply = (~after_update=?, action) => {
    apply_one(~after_update?, ~on_edit=() => incr(edits), page, action);
    posted();
    check_view(page);
    Option.iter(Queue.dequeue(page.scheduled), ~f=a => apply(a));
  };
  let check = () =>
    if (CodeWithStatics.StaticsDebounce.pending()) {
      apply(refresh_statics(page));
    };
  /* Leaving a slide does not by itself count as deleting it. */
  let missing = (job, key) => {
    let here = history(page).current.editors;
    switch (job.origin, here) {
    | (Scratchpad(mode, name), Scratch(m) | Documentation(m)) =>
      Poly.equal(mode, Editors.Model.mode_of(here))
      && !List.exists(m.scratchpads, ~f=p => String.equal(name, p.name))
    | (ExerciseAt(n), Exercises(m)) =>
      n == m.current && Option.is_none(lookup(cells(page), key))
    /* Switching away leaves the old cells in storage. */
    | (ExerciseAt(_) | Other, Scratch(_) | Documentation(_))
    | (Scratchpad(_) | Other, Exercises(_))
    | (_, Config(_) | Tutorial(_)) => false
    };
  };
  let deliver = (msg, ~duplicate) => {
    let id = msg.job.wire.request_id;
    List.iter(
      msg.keys,
      ~f=key => {
        count(
          switch (msg.reply) {
          | Ack => starts
          | Partial => partials
          | Final => successes
          | Timeout => timeouts
          | Failure => failures
          },
        );
        if (edits^ > msg.job.sent) {
          count(late);
        };
        if (id < latest^) {
          count(crossed);
        };
        if (duplicate) {
          count(twice);
        };
        if (missing(msg.job, key)) {
          count(gone);
        };
      },
    );
    latest := max(latest^, id);
    List.iter(
      msg.actions,
      ~f=action => {
        let before = all_cells(page);
        apply(
          ~after_update=
            after =>
              List.iter2_exn(
                before, all_cells(after), ~f=((key, old), (_, now)) =>
                if (!phys_equal(old.result, now.result)) {
                  belongs_to_cell(settings(), msg, key, old);
                  let r = Util.Calc.get_value(now.result.result);
                  switch (msg.reply, r) {
                  | (Timeout, ResultFail(Timeout as err))
                  | (
                      Failure,
                      ResultFail(UnknownException("played failure") as err),
                    ) =>
                    injected := [(r, err), ...injected^]
                  | (Ack | Partial, ResultPending(Evaluating))
                  | (Final, ResultOk(_) | ResultFail(_)) => ()
                  /* No other outcome can acknowledge this particular reply. */
                  | _ =>
                    failwith("wrong phase after " ++ show_reply(msg.reply))
                  };
                }
              ),
          action,
        );
      },
    );
    if (!duplicate && !List.is_empty(msg.actions)) {
      delivered := [msg, ...delivered^];
    };
  };
  let hear = (reply, n, job) => {
    let { request_id, batch }: WorkerServer.Request.t = job.wire;
    let keys = List.map(batch, ~f=fst);
    let send = response =>
      receive(
        Result({
          request_id,
          response,
          eval_time: Time_ns.Span.zero,
        }),
      );
    let keys =
      switch (reply) {
      | Ack =>
        receive(Ack({ request_id: request_id }));
        keys;
      | Timeout =>
        job.expiry();
        keys;
      | Final =>
        send(
          List.map(Lazy.force(job.answers), ~f=((key, (_, result))) =>
            (key, result)
          ),
        );
        keys;
      | Failure =>
        send(
          List.map(keys, ~f=key =>
            (
              key,
              Error(
                Language.ProgramResult.UnknownException("played failure"),
              ),
            )
          ),
        );
        keys;
      | Partial =>
        let streams =
          List.concat_map(
            Lazy.force(job.answers), ~f=((key, (updates, _))) =>
            List.rev_map(updates, ~f=update => (key, update))
          );
        let sent = ref([]);
        nth(
          streams,
          n,
          ((key, update)) => {
            receive(
              Stream({
                request_id,
                key,
                update,
              }),
            );
            sent := [key];
          },
        );
        sent^;
      };
    let msg = {
      reply,
      job,
      actions: Queue.to_list(page.scheduled),
      keys,
    };
    Queue.clear(page.scheduled);
    if (terminal(reply)) {
      jobs := remove(job, jobs^);
    };
    if (List.is_empty(msg.actions)) {
      deliver(msg, ~duplicate=false);
    } else {
      waiting := [msg, ...waiting^];
    };
  };
  let take = msg => {
    waiting := remove(msg, waiting^);
    deliver(msg, ~duplicate=false);
  };
  let lose = job => {
    List.iter(job.wire.batch, ~f=_ => count(never));
    /* A lost reply to the live request has a real consequence. */
    if (active(job)) {
      hear(Timeout, 0, job);
    } else {
      jobs := remove(job, jobs^);
    };
  };
  /* Never request a refresh just to make the law pass. A check can
     only fire if the page set its timer. */
  let rec drain = fuel => {
    if (fuel == 0) {
      failwith("the page does not settle");
    };
    check();
    switch (waiting^, jobs^) {
    | ([msg, ..._], _) =>
      take(msg);
      drain(fuel - 1);
    | ([], [job, ..._]) =>
      hear(Final, 0, job);
      drain(fuel - 1);
    | ([], []) =>
      if (Option.is_some(WorkerClient.latest_request^)) {
        failwith("a request was not posted");
      };
      settled(page);
    };
  };
  let finish = () => {
    drain(4 * (List.length(jobs^) + List.length(waiting^)) + 20);
    let errors =
      List.filter_map(
        cells(page),
        ~f=((key, c)) => {
          let result = Util.Calc.get_value(c.result.result);
          List.find_map(injected^, ~f=((r, err)) =>
            phys_equal(result, r) ? Some((key, err)) : None
          );
        },
      );
    FreshPage.compare(~errors, page);
    if (!List.is_empty(errors)) {
      /* Also compare with a successful run after a played outage.
         The preceding checks come first, before retrying anything. */
      apply(Globals(Set(Dynamics)));
      apply(Globals(Set(Dynamics)));
      drain(20);
      FreshPage.compare(~errors=[], page);
    };
  };
  let clipboard = ref("");
  let instructor = a =>
    apply(Editors(Exercises(Exercise(Instructor(a)))));
  let focus = n =>
    switch (history(page).current.editors) {
    | Exercises(m) =>
      let e = ExercisesMode.Model.get_current(m);
      let selection: Page.Update.t =
        switch (e) {
        | Code(_) when Int.rem(n, 2) == 1 =>
          MakeActive(Exercises(Code(Cell(YourTestsTesting, MainEditor))))
        | Code(_)
        | Theorem(_)
        | Derivation(_) => Test_SaveLeft.answer(Test_SaveLeft.kind_of(e))
        };
      apply(selection);
    | Scratch(_)
    | Documentation(_)
    | Tutorial(_)
    | Config(_) => ()
    };
  let change = add =>
    switch (history(page).current.editors) {
    | Exercises(m) =>
      switch (ExercisesMode.Model.get_current(m)) {
      | Code(c) =>
        if (add) {
          instructor(AddBuggyImplementation);
        } else if (!List.is_empty(c.cells.hidden_bugs)) {
          instructor(
            DeleteBuggyImplementation(List.length(c.cells.hidden_bugs) - 1),
          );
        }
      | Derivation(_)
      | Theorem(_) => ()
      }
    | Scratch(_)
    | Documentation(_) =>
      apply(Editors(Scratch(add ? AddSlide : DeleteSlide)))
    | Config(_)
    | Tutorial(_) => ()
    };
  let counted_undo = ref(false);
  let run =
    fun
    | Key(Undo) => {
        /* Undo of an edit arms a check. Count the harder case, when
           the restored snapshot already had no reply left and there
           is no edit to help. Observe it before Calculate can reask. */
        let before = edits^;
        let live = can_finish(jobs^, waiting^);
        let restored = after =>
          if (edits^ == before
              && ! counted_undo^
              && List.exists(cells(after), ~f=((key, c)) =>
                   Option.exists(c.result.asked, ~f=id => !live(key, id))
                 )) {
            count(interrupted);
            counted_undo := true;
          };
        apply(~after_update=restored, Globals(Undo));
      }
    | Key(k) => apply(Edit.action(clipboard, history(page), k))
    | Pin => apply(Test_Undo.pin)
    | Slider(n) => Option.iter(drag(page, n), ~f=a => apply(a))
    | Auto(mode) => apply(Globals(Set(SetAutoprobe(mode))))
    | Dynamics => apply(Globals(Set(Dynamics)))
    | ProbeAll => apply(Globals(Set(ProbeAll)))
    | Mode(m) => apply(Editors(SwitchMode(m)))
    | Slide(n) =>
      switch (history(page).current.editors) {
      | Scratch(m)
      | Documentation(m) =>
        apply(
          Editors(
            Scratch(SwitchSlide(Int.rem(n, List.length(m.scratchpads)))),
          ),
        )
      | Exercises(m) =>
        apply(
          Editors(
            Exercises(
              SwitchExercise(Int.rem(n, List.length(m.exercises))),
            ),
          ),
        );
        focus(n);
      | Config(_)
      | Tutorial(_) => ()
      }
    | Add => change(true)
    | Delete => change(false)
    | Cell(n) => focus(n)
    | Check => check()
    | Hear(kind, n) => nth(jobs^, n, hear(kind, n))
    | Apply(n) => nth(waiting^, n, take)
    | Again(n) => nth(delivered^, n, msg => deliver(msg, ~duplicate=true))
    | Lose(n) => nth(jobs^, n, lose)
    | Drain => finish();
  switch (source) {
  | Scratch => ()
  | Documentation(i) =>
    count(docs);
    apply(Editors(SwitchMode(Documentation)));
    run(Slide(i));
  | Exercise =>
    count(exercises);
    apply(Globals(Set(InstructorMode)));
    apply(Editors(SwitchMode(Exercises)));
    focus(0);
  };
  apply(refresh_statics(page));
  (run, finish, () => can_finish(jobs^, waiting^));
};

/* Each step preserves a way to finish. Draining the queues leaves the
   same observations as evaluating the current source on a fresh page. */
let play = (~after=_ => (), { source, steps, _ }: LateHistory.t) =>
  with_timers(timeout =>
    with_page((page, ~run as _, ~finish as _) => {
      let (run, finish, live) = schedule(page, timeout, source);
      List.iter(
        steps,
        ~f=step => {
          let before = page.model;
          run(step);
          running_can_finish(page, live());
          if (phys_equal(before, page.model)) {
            check_view(page);
          };
        },
      );
      finish();
      if (!history(page).current.globals.settings.core.dynamics) {
        run(Dynamics);
        finish();
      };
      after(page);
      true;
    })
  );

let replay = (name, speed, generate) =>
  Alcotest.test_case(
    name,
    speed,
    () => {
      let history = generate(QuickAndSlow.seed);
      print_endline(show(history));
      ignore(play(history));
    },
  );

/* Keep both field reports intact even if a particular seed of the random
   law misses them. Only the click positions and the timing are drawn. */
let reports = {
  QCheck.Gen.[
    replay(
      "gradebook, ending in undo",
      `Slow,
      from(
        {
          let* gestures = gradebook_keys;
          let+ steps = interleave(gestures);
          (Documentation(Lazy.force(gradebook)), steps);
        },
      ),
    ),
    replay(
      "typing in front of the rows probe",
      `Slow,
      from(
        {
          let+ steps = interleave(rows_keys);
          (Scratch, steps);
        },
      ),
    ),
    Alcotest.test_case(
      "moving a livelit over a queued answer",
      `Quick,
      () => {
        let seed = QuickAndSlow.seed;
        let rand = Stdlib.Random.State.make([|seed|]);
        let n = generate1(~rand, int_bound(49));
        let after = page => {
          let text =
            Haz3lcore.PersistentZipper.to_string(
              Edit.zipper(history(page)),
            );
          if (!
                String.is_substring(
                  text,
                  ~substring="^slider(" ++ Int.to_string(n) ++ ")",
                )) {
            Alcotest.fail("the slider did not move: " ++ text);
          };
        };
        ignore(
          play(
            ~after,
            {
              source: Scratch,
              seed,
              steps: slider_keys(n),
            },
          ),
        );
      },
    ),
  ];
};

let select = (~row=0, i, j) => {
  let at = col => Util.Point.mk(~row, ~col);
  Key(Edit(Select(PointToPoint((at(i), at(j))))));
};

let example = (~speed=`Quick, ~after=?, name, steps) =>
  Alcotest.test_case(name, speed, () =>
    ignore(
      play(
        ~after?,
        {
          source: Scratch,
          seed: QuickAndSlow.seed,
          steps,
        },
      ),
    )
  );

let repaste = (~prefix="", ~suffix="", text) => {
  let i = String.length(prefix);
  [
    paste(prefix ++ text ++ suffix),
    Drain,
    select(i, i + String.length(text)),
    paste(text),
  ];
};

/* The comparison with a fresh page needs a real definition link to compare. */
let has_definition_link = page => {
  let samples =
    EvalResult.Model.probe_results(cell(page).result)
    |> Option.value_exn
    |> Util.Id.Map.data
    |> List.concat;
  if (!
        List.exists(samples, ~f=s =>
          Option.is_some(Test_Evaluator_ProbeCallStack.frame_fn_def_id(s))
        )) {
    Alcotest.fail("no definition link from the probed call");
  };
};

let regressions = [
  example(
    "A pending cursor moves an automatic probe before dispatch",
    [
      paste("1;2"),
      Check,
      Auto(All),
      select(0, 2),
      paste("3;"),
      Hear(Ack, 0),
      Apply(0),
    ],
  ),
  example(
    "Turning evaluation off clears probes and test reports",
    [paste("test ^^probe(1) == 1 end"), Drain, Dynamics],
  ),
  example(
    "Switching off with a run pending clears its worklist",
    [paste("1 + 2"), Check, Hear(Ack, 0), Dynamics, Apply(0)],
  ),
  example(
    "Repasting a test replaces its result site",
    repaste("test 1 == 1 end"),
  ),
  example(
    ~after=
      page =>
        Alcotest.check(
          Alcotest.bool,
          "the unchanged definition was reused",
          true,
          Test_Evaluator_Incremental.has_reuse(
            EvalResult.Model.latest_incr_eval(cell(page).result),
          ),
        ),
    "An unchanged parent no longer owns a replaced test",
    repaste(~prefix="let x = 1 + 2 in ", "test x == 3 end"),
  ),
  example("Repasting a hinted test", repaste({|hint "a" test false end|})),
  example("Repasting a theorem", repaste("theorem t = true in 1")),
  example(
    "Probe all follows a repasted expression",
    [ProbeAll, ...repaste(~prefix="let x = ", ~suffix=" in x + 2", "5")],
  ),
  example(
    "Probe all follows a repasted pattern",
    [ProbeAll, ...repaste(~prefix="let ", ~suffix=" = 5 in x + 2", "x")],
  ),
  example(
    "Repasting a variable updates a probe's captured binding",
    repaste(~prefix="let ", ~suffix=" = 5 in ^^probe(x + 2)", "x"),
  ),
  example(
    ~speed=`Slow,
    "Repasting a call changes the probe stack",
    [
      paste("let f = fun x -> ^^probe(x) in\nf(1)"),
      Drain,
      select(~row=1, 0, 4),
      paste("f(1)"),
    ],
  ),
  example(
    ~speed=`Slow,
    ~after=has_definition_link,
    "Repasting a function moves the definition linked from its call",
    repaste(~prefix="let f = ", ~suffix=" in\n^^probe(f(1))", "fun x -> x"),
  ),
  example(
    "A queued answer for the same text at new tiles",
    [
      paste("test 1 == 1 end"),
      Check,
      Hear(Final, 0),
      Key(Edit(Select(All))),
      paste("test 1 == 1 end"),
      Check,
      Apply(0),
    ],
  ),
];

let tests = (
  "Late results",
  [replay("one history by QCHECK_SEED", `Slow, draw), ...examples]
  @ reports
  @ regressions
  @ QuickAndSlow.law(
      ~quick=1,
      ~slow_cases=histories,
      ~count=96,
      ~parts=24,
      ~aims,
      "every reply belongs to its checked cell and the page settles",
      short_histories,
      history =>
      play(history)
    )
  @ [
    replay(
      "Caret probes on the theorem exercise (history 155998191)", `Slow, _ =>
      draw(155998191)
    ),
    Alcotest.test_case(
      "Rechecking a theorem leaves its finished run alone", `Slow, () =>
      with_page((page, ~run as _, ~finish) => {
        act(page, Editors(SwitchMode(Exercises)));
        let index = Test_SaveLeft.index_of_kind(`Theorem);
        act(page, Editors(Exercises(SwitchExercise(index))));
        List.iter(
          [Haz3lcore.AutoProbe.Caret, All, Off],
          ~f=mode => {
            act(page, Globals(Set(SetAutoprobe(mode))));
            refresh(page);
            finish();
            refresh(page);
            if (Option.is_some(page.request^)) {
              Alcotest.fail(
                "another request with automatic probes "
                ++ Haz3lcore.AutoProbe.show(mode),
              );
            };
          },
        );
      })
    ),
    replay("All probes on brownGetAcne (history 300884132)", `Slow, _ =>
      draw(300884132)
    ),
  ],
);
