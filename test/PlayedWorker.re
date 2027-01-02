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
let apply_one =
    (
      ~on_edit=() => (),
      ~after_update=_ => (),
      page: page,
      action: Page.Update.t,
    ) => {
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    CrashHandling.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  if (updated.is_edit) {
    on_edit();
  };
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
  | Some(Update(msg) | Calculate(msg) | View(msg)) => raise(Crashed(msg))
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
/* A bounded play of the worker on the request decoded from postMessage.
   Keep real outbox updates, including the flush before the result. A
   smaller first slice lets a short program show intermediate samples. */
let evaluate = (v: WorkerServer.Request.value) => {
  open Language;
  /* Play the worker's deadline in units of work. A single transition
     can copy a whole term when closing a probe environment. Count nodes
     as in Test_PerfBudgets and check often, independently of when the
     worker would flush a stream. The fresh page uses this budget too. */
  let before = IdTagged.built^;
  let rec run = (acc, evaluation) => {
    let drained = evaluation => {
      let stream = Evaluator.drain_streaming_outbox(evaluation);
      IncrEval.outbox_is_empty(stream) ? acc : [stream, ...acc];
    };
    switch (Evaluator.run_yielding_slice(~step_budget=100, evaluation)) {
    | _ when IdTagged.built^ - before >= 100_000 => (
        acc,
        Error(ProgramResult.Timeout),
      )
    | EvaluationYielded(next) =>
      let steps = Evaluator.yielding_step_count(next);
      let acc = steps mod 5000 == 100 ? drained(next) : acc;
      steps >= 1_000_000
        ? (acc, Error(ProgramResult.Timeout)) : run(acc, next);
    | EvaluationCompleted((value, state)) => (
        drained(evaluation),
        Ok((value, EvaluatorState.clear_transient(state))),
      )
    | exception (EvaluatorError.Exception(reason)) => (
        acc,
        Error(ProgramResult.EvaulatorError(reason)),
      )
    };
  };
  switch (WorkerServer.start_evaluation(v)) {
  | Yielding(evaluation) => run([], evaluation)
  | CompletedImmediately(Error(UnknownException(s))) => failwith(s)
  | CompletedImmediately(value) => ([], value)
  };
};

let complete = (~errors=[], page) =>
  Option.iter(
    page.request^,
    ~f=req => {
      page.request := None;
      receive(
        Result({
          request_id: req.request_id,
          response:
            List.map(req.batch, ~f=((k, v)) =>
              (
                k,
                switch (List.Assoc.find(errors, k, ~equal=String.equal)) {
                | Some(err) => Error(err)
                | None => snd(evaluate(v))
                },
              )
            ),
          eval_time: Time_ns.Span.zero,
        }),
      );
    },
  );

let with_page = f =>
  TestStore.with_clean_store(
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
      let saved_exception = CrashHandling.current_exception^;
      let page = {
        model: Test_LivePage.wrap(mk_model().current),
        scheduled: Queue.create(),
        request,
      };
      let run = () => {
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
            CrashHandling.current_exception := saved_exception;
            WorkerClient.cancel();
            Js.Unsafe.set(
              Js.Unsafe.global,
              "on_worker_request",
              Js.Unsafe.inject(Js.undefined),
            );
            CodeWithStatics.StaticsDebounce.force_on_next := true;
            ignore(
              CodeWithStatics.StaticsDebounce.consume(
                ~is_edited=false, ~schedule_refresh=() =>
                ()
              ),
            );
          },
      );
    },
    (),
  );

/* The cells of the open slide or exercise, by the worker's keys. */
let map_cells = (f, editors: Editors.Model.t): Editors.Model.t => {
  let derivation = (m: DerivationExerciseMode.Model.t) => {
    ...m,
    cells:
      DerivationExercise.map_stitched(
        (pos, c) => f(DerivationExercise.key_for_statics(pos), c),
        m.cells,
      ),
  };
  let scratch = (m: ScratchMode.Model.t) => {
    let pad = List.nth_exn(m.scratchpads, m.current);
    let kind: ScratchMode.Scratchpad.kind =
      switch (pad.kind) {
      | Code(c) =>
        Code({
          ...c,
          editor: f(Util.Id.to_string(pad.id), c.editor),
        })
      | Drv(m) => Drv(derivation(m))
      };
    {
      ...m,
      scratchpads:
        Util.ListUtil.put_nth(
          m.current,
          {
            ...pad,
            kind,
          },
          m.scratchpads,
        ),
    };
  };
  switch (editors) {
  | Scratch(m) => Scratch(scratch(m))
  | Documentation(m) => Documentation(scratch(m))
  | Exercises(m) =>
    let exercise: ExercisesMode.Model.exercise =
      switch (ExercisesMode.Model.get_current(m)) {
      | Code(c) =>
        Code({
          ...c,
          cells:
            CodeExercise.map_stitched(
              (pos, c) => f(CodeExercise.key_for_statics(pos), c),
              c.cells,
            ),
        })
      | Derivation(m) => Derivation(derivation(m))
      | Theorem(t) =>
        let { prelude, lemmas, theorem }: TheoremExerciseMode.Model.cells =
          t.cells;
        Theorem({
          ...t,
          cells: {
            prelude: f("prelude", prelude),
            lemmas: f("lemmas", lemmas),
            theorem: f("theorem", theorem),
          },
        });
      };
    Exercises({
      ...m,
      exercises: Util.ListUtil.put_nth(m.current, exercise, m.exercises),
    });
  | Tutorial(m) =>
    let tutorial = TutorialsMode.Model.get_current(m);
    Tutorial(
      TutorialsMode.Model.put_current(
        m,
        {
          ...tutorial,
          cells:
            Tutorial.map_stitched(
              (pos, c) => f(Tutorial.key_for_statics(pos), c),
              tutorial.cells,
            ),
        },
      ),
    );
  | Config(m) =>
    let (ty, slide) = ConfigurationMode.Model.get_current_slide(m);
    Config({
      ...m,
      configs:
        Util.ListUtil.put_nth(
          m.current,
          (
            ty,
            {
              ...slide,
              editor:
                f(ConfigurationMode.Model.persistence_key(ty), slide.editor),
            },
          ),
          m.configs,
        ),
    });
  };
};

let cells = page => {
  let seen = ref([]);
  ignore(
    map_cells(
      (key, cell) => {
        seen := [(key, cell), ...seen^];
        cell;
      },
      history(page).current.editors,
    ),
  );
  seen^;
};

/* Every non-dormant cell in the current mode that can own a worker key,
   including background code and config slides whose evaluations stay live
   across slide navigation. */
let all_cells = page => {
  let editors = history(page).current.editors;
  switch (editors) {
  | Scratch(m)
  | Documentation(m) =>
    let current_drv =
      switch (List.nth_exn(m.scratchpads, m.current).kind) {
      | Drv(_) => cells(page)
      | Code(_) => []
      };
    let code_slides =
      List.filter_map(m.scratchpads, ~f=(sp: ScratchMode.Scratchpad.t) =>
        switch (sp.kind) {
        | Code({ editor, _ }) when !sp.dormant =>
          Some((Util.Id.to_string(sp.id), editor))
        | Code(_)
        | Drv(_) => None
        }
      );
    current_drv @ code_slides;
  | Config(m) =>
    List.map(m.configs, ~f=((ct, slide: ConfigurationMode.Model.slide)) =>
      (ConfigurationMode.Model.persistence_key(ct), slide.editor)
    )
  | Exercises(_)
  | Tutorial(_) => cells(page)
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
