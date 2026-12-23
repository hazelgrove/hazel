open Alcotest;
open Language;
open Test_Evaluator_ProbeFocus;

/* Random sessions in a live cell, against the tables in ProbeFocus.re: the
 * user types, undoes, moves the caret, adds and removes probes, clicks
 * samples, pins and steps into calls, while statics are deferred and runs
 * stream, time out and finish at random moments, or are overtaken by the next
 * edit's. After each step the promises of the tables are checked, by this
 * file's own reading of them.
 *
 * There is one worker, as on the page: requests go through WorkerClient, and
 * this file runs the evaluation and calls back with what the worker would
 * post. What it posts reaches the cell at once or some steps later.
 *
 * A failure prints the program, the seed and the steps. */

/* What the focus may still do, by what happened since it was last settled. */
type outlook = {
  /* the focus that the user, or a request since, has set */
  focus: Sample.Focus.t,
  /* its call is gone, so any request may set another */
  lost: bool,
  /* lines that may take the focus if they are gaps: edited, or new */
  may_fill: list(Id.t),
  /* lines the user asked for, and whether one has had the focus */
  asked: list(Id.t),
  met: bool,
  /* the last line edited, with nothing since that would leave its gap */
  must_fill: option(Id.t),
  /* the pin was taken away, with no request since: a lost focus must be put
     right by the next run, also by one that stopped */
  unpinned: bool,
};

/* Everything undo restores. */
type state = {
  cell: Web.CellEditor.Model.t,
  outlook,
};

/* The worker's evaluation of the last request. */
type running = {
  request: Web.WorkerClient.latest,
  mutable evaluation: Evaluator.yielding_evaluation,
  mutable steps_left: int,
};

type session = {
  mutable now: state,
  /* with whether the action they take back was an edit, as the page has it */
  mutable undo: list((state, bool)),
  mutable redo: list((state, bool)),
  mutable steps: list(string),
  /* a setting of the page, so undo leaves it */
  mutable mode: Haz3lcore.AutoProbe.t,
  mutable worker: option(running),
  /* the worker's answers that the page has yet to apply */
  answers: Queue.t(Web.EvalResult.Update.t),
  rng: Random.State.t,
};

type step =
  /* the focus, or the pin, is what the user has now set */
  | By_hand
  | Reset
  | Unpin
  | Edit
  | Restore
  /* the user asks for this probe's samples */
  | Ask(Id.t)
  | Toggle_probe
  | Other;

let live = (s: session): Live.t => {
  queued: ref([]),
  cell: s.now.cell,
};

let zipper = (s: session) => cell_zipper(s.now.cell);

let manuals = (cell): list(Id.t) =>
  List.map(cell_zipper(cell).refractors.manuals, ~f=fst);
let probes = (cell): list(Id.t) =>
  manuals(cell)
  @ Id.Map.keys(cell_zipper(cell).refractors.multis.ephemerals);

/* The user's probe added, or this line changed or asked for with its whole
   definition, between these. */
let shown_since = (before, now, id): bool => {
  let line = cell =>
    Id.Map.find(cell_zipper(cell).refractors.multis.ephemerals, id);
  let is_manual = cell => List.mem(manuals(cell), id, ~equal=Id.equal);
  let definitions = cell =>
    Id.Map.keys(cell_zipper(cell).refractors.multis.ids);
  is_manual(now)
  && !is_manual(before)
  || !List.equal(Id.equal, definitions(before), definitions(now))
  || !
       Option.equal(
         Haz3lcore.Refractors.equal_entry,
         line(before),
         line(now),
       );
};

let ids = CallStack.ids_of_stack;
let mem = List.mem(~equal=Id.equal);

/* Slow and plain: a call ran if a sample was taken in or beneath it, or is
   its result. The top level always did, also when a run stopped before its
   first sample. */
let ran = (ed: editor, call: CallStack.t): bool => {
  let call = ids(call);
  List.is_empty(call)
  || Id.Map.exists(
       ed.dynamics,
       ~f=
         List.exists(~f=(s: Sample.t) => {
           let stack = ids(s.call_stack);
           List.is_suffix(stack, ~suffix=call, ~equal=Id.equal)
           || List.equal(Id.equal, [s.syntax_id, ...stack], call);
         }),
     );
};

let run = Web.CellEditor.Update.run;

let same_place = (a: Sample.Focus.t, b: Sample.Focus.t) =>
  Sample.Focus.equal(
    a,
    {
      ...b,
      pinned_stack: a.pinned_stack,
    },
  );

let has_focus = (f: Sample.Focus.t) =>
  Option.is_some(f.anchor) || !List.is_empty(f.call_stack);

let with_focus = (z: Haz3lcore.Zipper.t, focus) =>
  Haz3lcore.SampleFocusPerform.update(z, _ => focus);

let value = (cell: Web.CellEditor.Model.t) =>
  Web.EvalResult.Model.get_value(cell.result);

/* Evaluated here, all at once. */
let value_of_program = (cell: Web.CellEditor.Model.t): option(Exp.t) => {
  let statics = cell.editor.statics;
  switch (
    WorkerServer.evaluate_sync({
      expr: statics.elaborated,
      eval_info_map:
        EvalInfo.of_info_map(
          ~probe_all=probe_all^,
          ~targets=statics.targets,
          statics.info_map,
        ),
      prev: IncrEval.empty,
    })
  ) {
  | Ok((value, _)) => Some(value)
  | Error(_) => None
  };
};

/* After a step from `before` to the state now. */
let check_step = (s: session, step: step, before: state) => {
  let t = live(s);
  let ed = Live.editor(t);
  let focus = Live.focus(t);
  let request = Live.request(t);
  let run = run(s.now.cell);
  let promise = (msg, ok) => check(bool, msg, true, ok);

  let live_probes = probes(s.now.cell);
  let was: outlook = before.outlook;
  /* Auto Probe asks for all its lines when it comes to another definition */
  let has_followed =
    !
      List.equal(
        Id.equal,
        ed.z.refractors.autoprobe_target,
        cell_zipper(before.cell).refractors.autoprobe_target,
      );
  let new_probes =
    List.filter(live_probes, ~f=id =>
      has_followed || !mem(probes(before.cell), id)
    );
  let caret_line =
    Haz3lcore.ProbePerform.caret_nearest_ephemeral(~syntax=ed.syntax, ed.z);
  let none = {
    focus,
    lost: false,
    may_fill: [],
    asked: [],
    met: false,
    must_fill: None,
    unpinned: false,
  };
  let was =
    switch (step) {
    /* the pin of another call replaces the pin */
    | Unpin when Option.is_some(focus.pinned_stack) =>
      promise("no request after a new pin", Option.is_none(request));
      none;
    | By_hand
    | Reset =>
      promise("no request after a move by hand", Option.is_none(request));
      none;
    | Unpin =>
      promise(
        "unpinning asks only for a lost focus",
        switch (request) {
        | Some({ kind: If_lost, _ })
        | None => true
        | Some({ kind: Explicit | Fill_gap, _ }) => false
        },
      );
      {
        ...none,
        focus: before.outlook.focus,
        unpinned: true,
      };
    /* under a pin an edit requests nothing */
    | Edit when Option.is_some(focus.pinned_stack) => {
        ...was,
        must_fill: None,
      }
    | Edit => {
        ...was,
        may_fill: Option.to_list(caret_line) @ new_probes @ was.may_fill,
        must_fill: caret_line,
      }
    | Ask(id) =>
      let has_it =
        Option.exists(was.focus.anchor, ~f=a => Id.equal(a.probe_id, id));
      has_it
        ? was
        : {
          ...was,
          asked: [id],
          met: false,
          must_fill: None,
        };
    | Toggle_probe => {
        ...was,
        may_fill: new_probes @ was.may_fill,
        asked:
          switch (request) {
          | Some({ kind: Explicit, ids }) => ids
          | Some({ kind: Fill_gap | If_lost, _ }) => []
          /* met at once, if the last run sampled it (as with probe_all) */
          | None when same_place(was.focus, focus) => []
          | None =>
            Option.to_list(focus.anchor)
            |> List.filter_map(~f=(a: Sample.span_ref) =>
                 shown_since(before.cell, s.now.cell, a.probe_id)
                 /* asked for before, and met by this step's refresh */
                 || mem(was.asked, a.probe_id)
                   ? Some(a.probe_id) : None
               )
          },
        met: false,
        must_fill: None,
      }
    | Restore
    | Other => {
        ...was,
        may_fill: new_probes @ was.may_fill,
      }
    };

  /* a later request has replaced unpinning's */
  let was =
    switch (request) {
    | Some({ kind: Explicit | Fill_gap, _ }) => {
        ...was,
        unpinned: false,
      }
    | Some({ kind: If_lost, _ })
    | None => was
    };

  /* Statics: every edit's refresh comes, and nothing else defers them */
  let outdated = (cell: Web.CellEditor.Model.t) =>
    cell.editor.statics.outdated;
  if (outdated(s.now.cell)) {
    promise("a refresh waits for statics left behind", Live.refresh_waits^);
    promise(
      "only an edit leaves statics behind",
      outdated(before.cell)
      || (
        switch (step) {
        | Edit
        | Toggle_probe
        | Restore => true
        | By_hand
        | Reset
        | Unpin
        | Ask(_)
        | Other => false
        }
      ),
    );
  };

  switch (run) {
  | Finished(_)
  | Stopped =>
    promise(
      "a run that has ended is of the program as it now is",
      Option.is_none(s.worker) && !outdated(s.now.cell),
    )
  | Unsettled =>
    promise(
      "what is waited for is under way",
      outdated(s.now.cell)
      || Option.is_some(s.worker)
      || !Queue.is_empty(s.answers),
    )
  };
  switch (run) {
  | Finished(_) when !phys_equal(value(s.now.cell), value(before.cell)) =>
    promise(
      "the result is the program's",
      Option.equal(
        Exp.fast_equal,
        value(s.now.cell),
        value_of_program(s.now.cell),
      ),
    )
  | Finished(_)
  | Stopped
  | Unsettled => ()
  };

  /* THE LIFE OF A PIN */
  switch (
    cell_zipper(before.cell).refractors.sample_focus.pinned_stack,
    step,
  ) {
  | (
      Some([frame, ..._] as pinned),
      By_hand | Edit | Ask(_) | Toggle_probe | Other,
    )
      when Option.is_none(focus.pinned_stack) =>
    promise(
      "a pin ends only with its probe, or its call in a finished run",
      (
        switch (run) {
        | Finished(_) => !ran(ed, pinned)
        | Stopped
        | Unsettled => false
        }
      )
      || List.is_empty(live_probes)
      || mem(probes(before.cell), frame.id)
      && !mem(live_probes, frame.id)
      /* Auto Probe's line may take the place of the probe removed */
      || mem(manuals(before.cell), frame.id)
      && !mem(manuals(s.now.cell), frame.id),
    )
  | _ => ()
  };
  switch (run, focus.pinned_stack) {
  | (Finished(_), Some(pinned)) =>
    promise("the pinned call ran", ran(ed, pinned));
    /* with the focus on it, or on a call around it */
    if (List.is_suffix(
          ids(pinned),
          ~suffix=ids(Sample.Focus.focused_call(focus)),
          ~equal=Id.equal,
        )
        && List.is_suffix(
             ids(focus.call_stack),
             ~suffix=ids(pinned),
             ~equal=Id.equal,
           )) {
      List.iter(live_probes, ~f=id =>
        promise(
          "the pinned call's lines show it",
          Option.is_some(snd(selection(ed, ed.z, id)))
          || !
               List.exists(fst(selection(ed, ed.z, id)), ~f=sample =>
                 List.equal(Id.equal, ids(sample.call_stack), ids(pinned))
               ),
        )
      );
    };
  | _ => ()
  };

  /* THE LIFE OF A FOCUS */
  let finished =
    switch (run) {
    | Finished(_) => true
    | Stopped
    | Unsettled => false
    };
  let outlook =
    if (same_place(was.focus, focus)) {
      was;
    } else if (List.is_empty(live_probes)) {
      promise("no probes, no focus", !has_focus(focus));
      none;
    } else {
      let anchor = Option.map(focus.anchor, ~f=a => a.probe_id);
      let is_one_of = l => Option.exists(anchor, ~f=mem(l));
      let dead = !ran(ed, Sample.Focus.focused_call(was.focus));
      let path_dead = !ran(ed, was.focus.call_stack);
      if (is_one_of(was.asked)) {
        promise(
          "a run has met the user's request",
          switch (run) {
          | Finished(_)
          | Stopped => true
          | Unsettled => false
          },
        );
        {
          ...none,
          met: true,
          asked: was.asked,
        };
      } else {
        let stopped =
          switch (run) {
          | Stopped => true
          | Finished(_)
          | Unsettled => false
          };
        promise(
          "only a finished run moves the focus by itself",
          finished || was.unpinned && stopped && dead,
        );
        /* at the top level, with no call left on the path: no focus either */
        let nothing_left =
          path_dead && List.is_empty(Sample.Focus.focused_call(was.focus));
        if (dead || nothing_left) {
          {
            ...was,
            focus,
            lost: true,
          };
        } else if (path_dead
                   && List.equal(
                        Id.equal,
                        ids(Sample.Focus.focused_call(focus)),
                        ids(Sample.Focus.focused_call(was.focus)),
                      )) {
          {
            /* a call remembered below the focus is forgotten */

            ...was,
            focus,
          };
        } else if (was.lost) {
          {
            ...was,
            focus,
          };
        } else {
          promise("not under a pin", Option.is_none(focus.pinned_stack));
          promise("only to a line edited or new", is_one_of(was.may_fill));
          let was_gap =
            Option.exists(anchor, ~f=id =>
              Option.is_none(
                snd(selection(ed, with_focus(ed.z, was.focus), id)),
              )
            );
          promise("only into a gap", was_gap || !has_focus(was.focus));
          {
            ...was,
            focus,
          };
        };
      };
    };

  switch (run) {
  | Finished(_)
  | Stopped when outlook.unpinned =>
    promise(
      "unpinning leaves no lost focus",
      !has_focus(focus) || ran(ed, Sample.Focus.focused_call(focus)),
    )
  | Finished(_)
  | Stopped
  | Unsettled => ()
  };
  if (finished) {
    promise("a finished run leaves no request", Option.is_none(request));
    /* what was asked for, and could be shown, was */
    let has_samples = id =>
      mem(live_probes, id) && !List.is_empty(fst(selection(ed, ed.z, id)));
    promise(
      "the user's request was met",
      outlook.met || !List.exists(outlook.asked, ~f=has_samples),
    );
    if (List.is_empty(outlook.asked) && Option.is_none(focus.pinned_stack)) {
      Option.iter(outlook.must_fill, ~f=id =>
        promise(
          "the line edited shows a sample",
          !has_samples(id) || Option.is_some(snd(selection(ed, ed.z, id))),
        )
      );
    };
    /* the lines shown of each function belong to one call */
    if (has_focus(focus)) {
      let calls =
        List.filter_map(live_probes, ~f=id =>
          switch (selection(ed, ed.z, id)) {
          | (
              _,
              Some({
                call_stack: [{ fn_def_id: Some(f), _ }, ..._] as call,
                _,
              }),
            ) =>
            Some((f, ids(call)))
          | _ => None
          }
        );
      List.iter(calls, ~f=((f, call)) =>
        List.iter(calls, ~f=((g, other)) =>
          promise(
            "one call of each function",
            !Id.equal(f, g) || List.equal(Id.equal, call, other),
          )
        )
      );
    };
    s.now = {
      ...s.now,
      outlook: none,
    };
  } else {
    s.now = {
      ...s.now,
      outlook,
    };
  };
};

/* Steps */

let int = (s, n) => Random.State.int(s.rng, n);
let pick = (s, l) => List.nth_exn(l, int(s, List.length(l)));

/* More steps than any of these programs takes, unless an edit made it
   endless. */
let budget = 5000;

/* Requests go out as the page sends them, and the worker drops what it was
   doing for each. */
let send = (s: session, request: WorkerServer.Request.value) => {
  Web.EvalRequest.request(
    [("", request)],
    ~pos_of_key=Fn.id,
    ~dispatch=(_, answer) => Queue.enqueue(s.answers, answer),
    ~on_timeout=(timeout, _) => Queue.enqueue(s.answers, timeout),
  );
  let latest = Option.value_exn(Web.WorkerClient.latest_request^);
  latest.callbacks.on_ack([
    WorkerServer.predict_reuse_for_request(("", request)),
  ]);
  s.worker =
    Some({
      request: latest,
      evaluation:
        Evaluator.start_yielding_evaluation(
          ~eval_info=request.eval_info_map,
          ~env=Builtins.env_init,
          request.expr,
        ),
      steps_left: budget,
    });
};

let arrive = (s: session, { queued, cell }: Live.t) => {
  List.iter(List.rev(queued^), ~f=send(s));
  s.now = {
    ...s.now,
    cell,
  };
};

let take = (s: session, step, name, f: Live.t => Live.t) => {
  let before = s.now;
  s.steps = [name, ...s.steps];
  arrive(s, f(live(s)));
  check_step(s, step, before);
};

/* The page applies the worker's answers, one at a time. */
let rec apply_answers = (s: session) =>
  switch (Queue.dequeue(s.answers)) {
  | None => ()
  | Some(answer) =>
    let name =
      switch (answer) {
      | UpdateResult(_, ResultFail(_)) => "a timeout"
      | UpdateResult(_, _) => "a result"
      | UpdateStreamingEval(_, _) => "a reuse plan"
      | MergeStreamingEval(_, _) => "partial results"
      | ToggleStepper
      | StepperAction(_)
      | EvalEditorAction(_)
      | TheoremsAction(_) => fail("not an answer")
      };
    take(s, Other, "the page gets " ++ name, t =>
      Live.calculate(
        ~autoprobe_mode=s.mode,
        ~is_edited=false,
        {
          ...t,
          cell: on_result(answer, t.cell),
        },
      )
    );
    apply_answers(s);
  };

let act = (s: session, step, name, action: Haz3lcore.Action.t) => {
  let before = s.now;
  let is_edit = Haz3lcore.Action.is_edit(action);
  switch (
    Web.CellEditor.Update.update(
      ~settings=Web.Settings.Model.init,
      MainEditor(Perform(action)),
      before.cell,
    )
  ) {
  | exception (Haz3lcore.Action.Failure.Exception(_)) => ()
  | updated =>
    if (updated.historic) {
      s.undo = [(before, is_edit), ...s.undo];
      s.redo = [];
    };
    /* the page defers statics after an edit; a refresh can come at once */
    let defer = is_edit && int(s, 2) == 0;
    take(s, step, name, t =>
      Live.calculate(
        ~autoprobe_mode=s.mode,
        ~statics_mode=?
          is_edit ? Some(defer ? Web.StaticsMode.Defer : Force) : None,
        ~is_edited=is_edit,
        {
          ...t,
          cell: updated.model,
        },
      )
    );
  };
};

let restore = (s: session, name, state, ~is_edit) => {
  s.steps = [name, ...s.steps];
  s.now = state;
  let before = s.now;
  /* as History does */
  Web.WorkerClient.cancel();
  s.worker = None;
  arrive(
    s,
    Live.calculate(
      ~autoprobe_mode=s.mode,
      ~statics_mode=is_edit ? Defer : Normal,
      ~is_edited=is_edit,
      live(s),
    ),
  );
  check_step(s, Restore, before);
};

let refresh = (s: session) =>
  if (Live.refresh_waits^) {
    take(
      s,
      Other,
      "refresh statics",
      Live.calculate(
        ~autoprobe_mode=s.mode,
        ~statics_mode=Force,
        ~is_edited=false,
      ),
    );
  };

/* The worker goes on for a while; what it posts may wait for the page. */
let answer = (s: session, how) => {
  switch (s.worker) {
  | None => ()
  | Some({ request: { request, callbacks, _ }, _ } as running) =>
    let ended = () => {
      Web.WorkerClient.latest_request := None;
      s.worker = None;
    };
    let time_out = () => {
      ended();
      callbacks.on_timeout(request.batch);
    };
    let run = steps =>
      switch (
        Evaluator.run_yielding_slice(~step_budget=steps, running.evaluation)
      ) {
      | EvaluationCompleted(value) =>
        ended();
        callbacks.on_result([("", Ok(value))]);
      | EvaluationYielded(evaluation) =>
        running.evaluation = evaluation;
        running.steps_left = running.steps_left - steps;
        if (running.steps_left <= 0) {
          time_out();
        } else {
          callbacks.on_stream(
            "",
            Evaluator.drain_streaming_outbox(evaluation),
          );
        };
      | exception _ =>
        ended();
        /* it fails again, and this puts it as the worker does */
        callbacks.on_result(
          List.map(request.batch, ~f=((key, value)) =>
            (key, WorkerServer.evaluate_sync(value))
          ),
        );
      };
    switch (how) {
    | `Stream =>
      let steps = 1 + int(s, 400);
      s.steps = [
        Printf.sprintf("the worker runs %d steps", steps),
        ...s.steps,
      ];
      run(steps);
    | `Time_out => time_out()
    | `Finish => run(running.steps_left)
    };
  };
  if (int(s, 4) > 0) {
    apply_answers(s);
  };
};

let set_mode = (s: session) => {
  s.mode = pick(s, [Haz3lcore.AutoProbe.Off, Caret, All, All]);
  take(
    s,
    Other,
    "Auto Probe " ++ Haz3lcore.AutoProbe.show(s.mode),
    t => {
      let pass = Live.calculate(~autoprobe_mode=s.mode, ~is_edited=false);
      let runs = List.length(t.queued^);
      /* probes turned off are drawn once more (clear_autoprobe) */
      let t = pass(pass(t));
      check(
        bool,
        "one run has all of Auto Probe's lines",
        true,
        Haz3lcore.AutoProbe.equal(s.mode, Off)
        || List.length(t.queued^) <= runs
        + 1,
      );
      t;
    },
  );
};

/* A random sample that some line shows or could show under the pin. */
let sample = (s: session, ok): option((Id.t, Sample.t)) => {
  let ed = Live.editor(live(s));
  switch (
    List.concat_map(probes(s.now.cell), ~f=id =>
      List.filter_map(fst(selection(ed, ed.z, id)), ~f=sample =>
        ok(sample) ? Some((id, sample)) : None
      )
    )
  ) {
  | [] => None
  | samples => Some(pick(s, samples))
  };
};

let caret = (s: session, row, col) =>
  act(
    s,
    Other,
    Printf.sprintf("caret to %d:%d", row, col),
    Move(Point(Live.point(row, col), None)),
  );

let text = cell =>
  cell_zipper(cell)
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

let random_place = (s: session) => {
  let lines = String.split(text(s.now.cell), ~on='\n');
  let row = int(s, List.length(lines));
  (row, int(s, String.length(List.nth_exn(lines, row)) + 1));
};

let key = (s: session, c) =>
  act(s, Edit, "type " ++ String.escaped(c), Insert(c));

/* Edits that mostly leave a program that runs: in and after a number, or of
   a whole call. */
let edit = (s: session) => {
  let lines = String.split(text(s.now.cell), ~on='\n');
  let places =
    List.concat_mapi(lines, ~f=(row, line) =>
      List.filter_map(List.range(1, String.length(line) + 1), ~f=col =>
        Char.is_digit(line.[col - 1]) ? Some((row, col)) : None
      )
    );
  let calls =
    List.filter_mapi(lines, ~f=(row, line) =>
      switch (String.split(line, ~on='(')) {
      | [f, arg]
          when
            String.for_all(f, ~f=Char.is_alpha)
            && !String.is_empty(f)
            && String.length(arg) > 1
            && Char.is_digit(arg.[String.length(arg) - 1 - 1]) =>
        Some((row, f, String.length(line)))
      | _ => None
      }
    );
  if (!List.is_empty(calls) && int(s, 4) == 0) {
    let (row, f, length) = pick(s, calls);
    act(
      s,
      Other,
      Printf.sprintf("select the call on row %d", row),
      Select(PointToPoint((Live.point(row, 0), Live.point(row, length)))),
    );
    act(s, Edit, "delete", Destruct(Local(Left, ByChar)));
    if (int(s, 3) > 0) {
      String.iter(Printf.sprintf("%s(%d)", f, int(s, 9)), ~f=c =>
        key(s, String.of_char(c))
      );
    };
  } else if (!List.is_empty(places)) {
    let (row, col) = pick(s, places);
    caret(s, row, col);
    switch (int(s, 5)) {
    | 0 => act(s, Edit, "delete", Destruct(Local(Left, ByChar)))
    | 1 =>
      List.iter([" ", "+", " ", Int.to_string(int(s, 10))], ~f=key(s))
    | 2 => key(s, "\n")
    | _ => key(s, Int.to_string(int(s, 10)))
    };
  };
};

let focus_probe = (s: session, step, id) => {
  let idx =
    List.findi(
      Haz3lcore.ProjectorPerform.refractor_list(zipper(s)), ~f=(_, id') =>
      Id.equal(id, id')
    );
  Option.iter(idx, ~f=((idx, _)) =>
    act(s, step, "focus a probe", Project(Focus(idx, Probe, None)))
  );
};

let is_call = (sample: Sample.t) => Option.is_some(sample.frame);

let step = (s: session) => {
  let ed = Live.editor(live(s));
  let focus = zipper(s).refractors.sample_focus;
  /* of a function of the program, which one can step into */
  let is_own_call = (sample: Sample.t) =>
    Option.bind(sample.frame, ~f=frame => frame.fn_def_id)
    |> Option.exists(~f=Id.Map.mem(ed.info_map));
  switch (int(s, 100)) {
  | n when n < 3 => set_mode(s)
  | n when n < 14 =>
    let (row, col) = random_place(s);
    caret(s, row, col);
  | n when n < 32 => edit(s)
  | n when n < 44 =>
    Option.iter(
      sample(s, _ => true),
      ~f=((id, sample)) => {
        let name =
          Printf.sprintf(
            "click %s",
            Test_Evaluator_Probes.format_sample_value(sample.value),
          );
        act(
          s,
          By_hand,
          name,
          Project(
            SampleFocus(
              Capture(Sample.capture_of_sample(sample), ap_id_of(ed, id)),
            ),
          ),
        );
        /* the page's other half of a click */
        focus_probe(s, By_hand, id);
      },
    )
  | n when n < 50 =>
    let i = int(s, List.length(focus.call_stack) + 1) - 1;
    act(
      s,
      By_hand,
      Printf.sprintf("focus bar %d", i),
      Project(SampleFocus(SetIndex(i))),
    );
  | n when n < 51 => act(s, Reset, "reset", Project(SampleFocus(Reset)))
  | n when n < 55 =>
    switch (focus.pinned_stack) {
    | Some(pinned) =>
      act(s, Unpin, "unpin", Project(SampleFocus(TogglePin(pinned))))
    | None =>
      Option.iter(
        sample(s, sample => !List.is_empty(sample.call_stack)),
        ~f=((_, sample)) =>
        act(
          s,
          By_hand,
          "pin the call around "
          ++ Test_Evaluator_Probes.format_sample_value(sample.value),
          Project(SampleFocus(TogglePin(sample.call_stack))),
        )
      )
    }
  | n when n < 58 =>
    Option.iter(sample(s, is_call), ~f=((id, sample)) =>
      act(
        s,
        /* the pinned call again: unpins it */
        Option.is_some(focus.pinned_stack) ? Unpin : By_hand,
        "pin the call with result "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        Probe(
          Pin(
            CallStack.extend(~callee=sample.frame, id, sample.call_stack),
            id,
          ),
        ),
      )
    )
  | n when n < 62 =>
    Option.iter(sample(s, is_own_call), ~f=((id, sample)) =>
      switch (CallStack.extend(~callee=sample.frame, id, sample.call_stack)) {
      | [frame, ...callers] =>
        act(
          s,
          By_hand,
          "step into the call with result "
          ++ Test_Evaluator_Probes.format_sample_value(sample.value),
          Probe(StepInto(callers, frame)),
        )
      | [] => ()
      }
    )
  | n when n < 64 =>
    switch (probes(s.now.cell)) {
    | [] => ()
    | ids =>
      let id = pick(s, ids);
      focus_probe(s, Ask(id), id);
    }
  | n when n < 69 =>
    let (row, col) = random_place(s);
    caret(s, row, col);
    act(s, Toggle_probe, "toggle a probe", Probe(ToggleManual));
  | n when n < 75 =>
    switch (s.undo) {
    | [] => ()
    | [(state, is_edit), ...rest] =>
      s.undo = rest;
      s.redo = [(s.now, is_edit), ...s.redo];
      restore(s, "undo", state, ~is_edit);
    }
  | n when n < 79 =>
    switch (s.redo) {
    | [] => ()
    | [(state, is_edit), ...rest] =>
      s.redo = rest;
      s.undo = [(s.now, is_edit), ...s.undo];
      restore(s, "redo", state, ~is_edit);
    }
  | n when n < 86 => answer(s, `Stream)
  | n when n < 88 => answer(s, `Time_out)
  | n when n < 93 => refresh(s)
  | _ => answer(s, `Finish)
  };
};

let session = (~seed, ~steps, code) => {
  let { cell, _ }: Live.t = Live.load(~probe_all=seed mod 4 == 0, code);
  let s = {
    now: {
      cell,
      outlook: {
        focus: cell_zipper(cell).refractors.sample_focus,
        lost: false,
        may_fill: [],
        asked: [],
        met: false,
        must_fill: None,
        unpinned: false,
      },
    },
    undo: [],
    redo: [],
    steps: [],
    mode: All,
    worker: None,
    answers: Queue.create(),
    rng: Random.State.make([|seed|]),
  };
  try(
    {
      for (_ in 1 to steps) {
        step(s);
      };
      apply_answers(s);
      refresh(s);
      answer(s, `Finish);
      apply_answers(s);
      /* the promises of a finished or stopped run hold at the end */
      check(
        bool,
        "the last run has ended",
        true,
        switch (run(s.now.cell)) {
        | Finished(_)
        | Stopped => true
        | Unsettled => false
        },
      );
      Web.WorkerClient.cancel();
    }
  ) {
  | exn =>
    /* print where, then fail as before */
    Stdlib.prerr_endline(
      Printf.sprintf(
        "seed %d, in\n%s\nnow\n%s\nafter\n  %s",
        seed,
        code,
        text(s.now.cell),
        String.concat(~sep="\n  ", List.rev(s.steps)),
      ),
    );
    raise(exn);
  };
};

let programs = [
  ("clamp", clamp),
  ("clamp, a line that never runs", clamp_no_negative),
  ("two calls in f", two_calls_in_f),
  ("recursion", fact),
  ("recursion on its own line", fact_let),
  ("nested map", nested_map),
];

let env_int = (name, default) =>
  Option.value_map(Stdlib.Sys.getenv_opt(name), ~default, ~f=Int.of_string);

/* HAZEL_FOCUS_SESSIONS=500 HAZEL_FOCUS_SEED=1000 for a longer search */
let tests = (
  "Evaluator.ProbeFocusRandom",
  List.map(programs, ~f=((name, code)) =>
    test_case(
      name,
      `Quick,
      () => {
        let first = env_int("HAZEL_FOCUS_SEED", 0);
        for (seed in first to first + env_int("HAZEL_FOCUS_SESSIONS", 10) - 1) {
          session(~seed, ~steps=40, code);
        };
      },
    )
  ),
);
