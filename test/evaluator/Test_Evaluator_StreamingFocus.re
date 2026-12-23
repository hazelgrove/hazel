open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_Evaluator_ProbeFocus;

/* Probe upkeep while an evaluation streams. The worker evaluates in slices,
 * and until the last one each probe's samples stop wherever the evaluator
 * has got to. So pins, the focus and automatic requests are judged on a
 * finished result only (the tables in ProbeFocus.re). These replay a real
 * yielding evaluation slice by slice, materialized as EvalResult does. */

type streamed = {
  z: Haz3lcore.Zipper.t,
  syntax: Haz3lcore.CachedSyntax.t,
  info_map: Statics.Map.t,
  targets: Sample.targets,
  /* what the editor is given after each slice */
  partials: list(Dynamics.Map.t),
  final: Dynamics.Map.t,
};

let dynamics_of = (state: EvaluatorState.t): Dynamics.Map.t =>
  Sample.Map.finalize(EvaluatorState.get_probes(state));

let stream = (~step_budget=200, code: string): streamed => {
  let z =
    switch (Haz3lcore.Parser.to_zipper(~root=Exp, code)) {
    | Some(z) => z
    | None => fail("Failed to parse: " ++ code)
    };
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = Haz3lcore.CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
  let targets = targets_of_zipper(z, info_map);
  let eval_info = EvalInfo.of_info_map(~probe_all=false, ~targets, info_map);
  let rec go = (evaluation, outbox, partials) =>
    switch (Evaluator.run_yielding_slice(~step_budget, evaluation)) {
    | EvaluationCompleted((_, state)) => (
        List.rev(partials),
        dynamics_of(state),
      )
    | EvaluationYielded(evaluation) =>
      let outbox =
        IncrEval.merge_outbox(
          Evaluator.drain_streaming_outbox(evaluation),
          outbox,
        );
      let partial =
        dynamics_of(StreamCollector.collect_stream_state(outbox, elab));
      go(evaluation, outbox, [partial, ...partials]);
    };
  let (partials, final) =
    go(
      Evaluator.start_yielding_evaluation(
        ~eval_info,
        ~env=Builtins.env_init,
        elab,
      ),
      IncrEval.empty_outbox,
      [],
    );
  {
    z,
    syntax,
    info_map,
    targets,
    partials,
    final,
  };
};

let samples_of = (dynamics: Dynamics.Map.t, id: Id.t): list(Sample.t) =>
  Dynamics.Map.lookup(id, dynamics) |> Option.value(~default=[]);

/* The manual probes, ordered by how deep their samples' stacks run. */
let probes_by_depth = (s: streamed): list(Id.t) => {
  let depth = id =>
    List.fold(samples_of(s.final, id), ~init=0, ~f=(acc, x: Sample.t) =>
      max(acc, List.length(x.call_stack))
    );
  s.z.refractors.manuals
  |> List.map(~f=fst)
  |> List.sort(~compare=(a, b) => Int.compare(depth(a), depth(b)));
};

let upkeep = (~run, ~dynamics, s: streamed, z: Haz3lcore.Zipper.t) =>
  Haz3lcore.ProbeFocus.editor_effects(
    ~autoprobe_mode=Off,
    ~run,
    ~syntax=s.syntax,
    ~info_map=s.info_map,
    ~dynamics,
    z,
  );

let pinned = (z: Haz3lcore.Zipper.t) =>
  z.refractors.sample_focus.pinned_stack;

/* The first partial result that is not empty but would drop the pin. */
let partial_without_pin = (s: streamed, z: Haz3lcore.Zipper.t) =>
  switch (
    List.find(s.partials, ~f=dynamics =>
      !Id.Map.is_empty(dynamics)
      && Option.is_none(
           pinned(Haz3lcore.ProbeFocus.drop_dead_pin(~dynamics, z)),
         )
    )
  ) {
  | Some(dynamics) => dynamics
  | None => fail("no partial result lacks the pinned call")
  };

/* The call made by a probed application, as ProbeProj frames it. */
let frame_of = (ap_id: Id.t, sample: Sample.t): CallStack.frame => {
  id: ap_id,
  name: Option.bind(sample.frame, ~f=(f: CallStack.frame) => f.name),
  fn_def_id:
    Option.bind(sample.frame, ~f=(f: CallStack.frame) => f.fn_def_id),
};

/* What a probe shows in One mode under z's focus and pin. */
let shown = (s: streamed, z: Haz3lcore.Zipper.t, id: Id.t): option(Sample.t) =>
  snd(
    selection(
      {
        z,
        syntax: s.syntax,
        info_map: s.info_map,
        dynamics: s.final,
        targets: s.targets,
      },
      z,
      id,
    ),
  );

let step_into = (s: streamed, ap_id: Id.t, sample: Sample.t) =>
  Haz3lcore.ProbePerform.go(
    ~statics={
      ...Haz3lcore.CachedStatics.empty,
      info_map: s.info_map,
    },
    ~syntax=s.syntax,
    StepInto(sample.call_stack, frame_of(ap_id, sample)),
    s.z,
  );

let value_of = (sample: option(Sample.t)): string =>
  switch (sample) {
  | Some(s) => Test_Evaluator_Probes.format_sample_value(s.value)
  | None => "⊖"
  };

let cell_samples = (cell: Web.CellEditor.Model.t, id: Id.t) =>
  samples_of(Web.EvalResult.Model.dynamics(cell.result), id);

/* An edit's first pass still sees the previous program's result. A
   focus request must wait for the re-run, not settle on those samples. With Auto Probe the
   editor resolves requests a second time, after updating the probes. */
let request_after_edit = (name, autoprobe_mode) =>
  test_case(
    "A focus request after an edit waits for the re-run" ++ name,
    `Quick,
    () => {
      let queued = ref([]);
      let cell_calculate = cell_calculate(~autoprobe_mode);
      let z =
        switch (
          Haz3lcore.Parser.to_zipper(
            ~root=Exp,
            "let f = fun x -> ^^probe(x * 10) in f(1)",
          )
        ) {
        | Some(z) => z
        | None => fail("Failed to parse")
        };
      let probe_id =
        switch (z.refractors.manuals) {
        | [(id, _)] => id
        | _ => fail("expected one probe")
        };
      let cell =
        Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
        |> cell_calculate(~is_edited=true, ~queued)
        |> deliver(~queued)
        |> cell_calculate(~is_edited=false, ~queued);
      check(
        int,
        "the first run's samples",
        1,
        List.length(cell_samples(cell, probe_id)),
      );
      let edited =
        switch (
          Haz3lcore.Parser.to_zipper(
            ~root=Exp,
            ~zipper_init=cell_zipper(cell),
            " + f(2)",
          )
        ) {
        | Some(z) =>
          Haz3lcore.SampleFocusPerform.set_pending_probe([probe_id], z)
        | None => fail("Failed to edit")
        };
      let cell = {
        ...cell,
        editor: {
          ...cell.editor,
          editor: Haz3lcore.Editor.Model.mk(~root=Exp, edited),
        },
      };
      let cell =
        cell_calculate(~is_edited=true, ~statics_mode=Defer, ~queued, cell);
      check(
        bool,
        "the re-run waits for statics",
        true,
        List.is_empty(queued^),
      );
      check(
        bool,
        "until statics refresh, the request waits",
        true,
        Option.is_some(cell_zipper(cell).refractors.pending_probe_cursor),
      );
      /* Anything else that recalculates meanwhile, such as an earlier run's
         result arriving, must see that statics are still waiting. */
      let cell = cell_calculate(~is_edited=false, ~queued, cell);
      check(
        bool,
        "other recalculations leave the request waiting",
        true,
        Option.is_some(cell_zipper(cell).refractors.pending_probe_cursor),
      );
      let cell =
        cell_calculate(~is_edited=false, ~statics_mode=Force, ~queued, cell);
      check(bool, "the edit is re-run", true, !List.is_empty(queued^));
      check(
        bool,
        "until it is, the request waits",
        true,
        Option.is_some(cell_zipper(cell).refractors.pending_probe_cursor),
      );
      let cell =
        cell |> deliver(~queued) |> cell_calculate(~is_edited=false, ~queued);
      check(
        bool,
        "on the re-run's result it resolves",
        true,
        Option.is_none(cell_zipper(cell).refractors.pending_probe_cursor),
      );
      check(
        int,
        "the re-run's samples",
        2,
        List.length(cell_samples(cell, probe_id)),
      );
    },
  );

let zipper_of = (~zipper_init=?, code: string): Haz3lcore.Zipper.t =>
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, ~zipper_init?, code)) {
  | Some(z) => z
  | None => fail("Failed to parse: " ++ code)
  };

let set_zipper = (cell: Web.CellEditor.Model.t, z): Web.CellEditor.Model.t => {
  ...cell,
  editor: {
    ...cell.editor,
    editor: Haz3lcore.Editor.Model.mk(~root=Exp, z),
  },
};

let has_request = (cell: Web.CellEditor.Model.t): bool =>
  Option.is_some(cell_zipper(cell).refractors.pending_probe_cursor);

/* One cycle of a mode that defers statics. The timer it starts never fires
   here: the tests run without returning to the event loop. */
let consume = (~is_edited) =>
  Web.CodeWithStatics.StaticsDebounce.consume(~is_edited, ~schedule_refresh=() =>
    ()
  );
/* The debounce is the whole page's, so its own tests take it and leave it at
   rest, as a consumed refresh does. */
let with_debounce = (f: unit => unit) => {
  let settle = () => {
    Web.CodeWithStatics.StaticsDebounce.force_on_next := true;
    ignore(consume(~is_edited=false));
  };
  settle();
  Exn.protect(~f, ~finally=settle);
};

/* What a page does with a key or a click, then its recalculation, in the mode
   that the page's debounce gives it. */
let perform = (~autoprobe_mode=?, ~queued, action: Haz3lcore.Action.t, cell) => {
  let is_edited = Haz3lcore.Action.is_edit(action);
  Web.CellEditor.Update.update(
    ~settings=Web.Settings.Model.init,
    MainEditor(Perform(action)),
    cell,
  ).
    model
  |> cell_calculate(
       ~autoprobe_mode?,
       ~is_edited,
       ~statics_mode=consume(~is_edited),
       ~queued,
     );
};

/* The page's recalculation when the debounce fires. */
let refresh = (~autoprobe_mode=?, ~queued, cell) => {
  Web.CodeWithStatics.StaticsDebounce.force_on_next := true;
  cell_calculate(
    ~autoprobe_mode?,
    ~is_edited=false,
    ~statics_mode=consume(~is_edited=false),
    ~queued,
    cell,
  );
};

/* The worker's answer, and the page's recalculation on it. */
let finish = (~autoprobe_mode=?, ~queued, cell) =>
  cell
  |> deliver(~queued)
  |> cell_calculate(
       ~autoprobe_mode?,
       ~is_edited=false,
       ~statics_mode=consume(~is_edited=false),
       ~queued,
     );

/* A program that has run. */
let cell_of = (~autoprobe_mode=?, ~queued, code: string) =>
  Web.CellEditor.Model.mk(
    Haz3lcore.Editor.Model.mk(~root=Exp, zipper_of(code)),
  )
  |> cell_calculate(~autoprobe_mode?, ~is_edited=true, ~queued)
  |> finish(~autoprobe_mode?, ~queued);

let focus_of = (cell: Web.CellEditor.Model.t): Sample.Focus.t =>
  cell_zipper(cell).refractors.sample_focus;

let values = (cell, id: Id.t): list(string) =>
  List.map(cell_samples(cell, id), ~f=s => value_of(Some(s)));

/* The probe whose samples have these values. */
let probe_with_values = (cell, expected: list(string)): Id.t =>
  switch (
    Id.Map.keys(Web.EvalResult.Model.dynamics(cell.result))
    |> List.filter(~f=id =>
         List.equal(String.equal, values(cell, id), expected)
       )
  ) {
  | [id] => id
  | ids => failf("expected one such probe, found %d", List.length(ids))
  };

/* The samples of the probe that the focus is on. */
let focused_values = (cell): list(string) =>
  switch (focus_of(cell).anchor) {
  | Some({ probe_id, _ }) => values(cell, probe_id)
  | None => []
  };

/* Clicks on the sample of `n * 2` with this value. */
let click_body = (value: string, cell): Haz3lcore.Action.t => {
  let samples = cell_samples(cell, probe_with_values(cell, ["200", "90"]));
  switch (
    List.find(samples, ~f=s => String.equal(value_of(Some(s)), value))
  ) {
  | Some(sample) =>
    Project(SampleFocus(Capture(Sample.capture_of_sample(sample), None)))
  | None => fail("no sample " ++ value)
  };
};

/* The user acts while an edit's request waits for its run. */
let by_hand_wins =
    (
      name,
      ~edit: (string, Util.Point.t, string),
      actions: list(Web.CellEditor.Model.t => Haz3lcore.Action.t),
    ) => {
  let (edit_name, at, typed) = edit;
  test_case(
    sprintf("%s ends the focus request of %s", name, edit_name), `Quick, () =>
    with_debounce(() => {
      let queued = ref([]);
      let perform = perform(~autoprobe_mode=All, ~queued);
      let cell =
        cell_of(
          ~autoprobe_mode=All,
          ~queued,
          {|let double = fun n -> n * 2 in
let last = double(100) in
let first = double(45) in
first|},
        );
      let cell =
        cell
        |> perform(click_body("200", cell))
        |> perform(Move(Point(at, None)));
      let cell =
        String.to_list(typed)
        |> List.fold(~init=cell, ~f=(cell, c) =>
             perform(Insert(String.make(1, c)), cell)
           );
      check(bool, "the edit makes a request", true, has_request(cell));
      let cell =
        List.fold(actions, ~init=cell, ~f=(cell, action) =>
          perform(action(cell), cell)
        );
      let by_hand = focus_of(cell);
      let cell = refresh(~autoprobe_mode=All, ~queued, cell);
      check(bool, "the edit is run", false, List.is_empty(queued^));
      let cell = finish(~autoprobe_mode=All, ~queued, cell);
      /* the sample's clock time and place in the order are the new run's */
      let place = (f: Sample.Focus.t) => (
        CallStack.ids_of_stack(f.call_stack),
        f.index,
        Option.map(f.pinned_stack, ~f=CallStack.ids_of_stack),
        Option.map(f.anchor, ~f=a => a.probe_id),
      );
      check(
        bool,
        "the focus is as the user left it",
        true,
        Poly.equal(place(by_hand), place(focus_of(cell))),
      );
      check(bool, "no request is left", false, has_request(cell));
    })
  );
};

/* Focus the probe of `n * 2`, as a click on one of its samples also does. */
let focus_body = (cell: Web.CellEditor.Model.t): Haz3lcore.Action.t => {
  let id = probe_with_values(cell, ["200", "90"]);
  switch (
    List.findi(
      Haz3lcore.ProjectorPerform.refractor_list(cell_zipper(cell)),
      ~f=(_, x) =>
      Id.equal(x, id)
    )
  ) {
  | Some((idx, _)) => Project(Focus(idx, Probe, None))
  | None => fail("no such probe")
  };
};

/* The probed call `double(100)`, as a frame. */
let last_call = cell => {
  let id = probe_with_values(cell, ["200"]);
  frame_of(id, List.hd_exn(cell_samples(cell, id)));
};

let by_hand_cases = () => {
  let cases = [
    ("Picking a sample", [click_body("90")]),
    ("Clicking a sample", [click_body("90"), focus_body]),
    (
      "Pinning the focused call",
      [
        cell => Project(SampleFocus(TogglePin(focus_of(cell).call_stack))),
      ],
    ),
    (
      "Pinning a call",
      [
        cell => {
          let frame = last_call(cell);
          Probe(Pin([frame], frame.id));
        },
      ],
    ),
    (
      "Stepping into a call",
      [cell => Probe(StepInto([], last_call(cell)))],
    ),
    (
      "Choosing a level in the focus bar",
      [_ => Project(SampleFocus(SetIndex(-1)))],
    ),
    ("Clearing the focus", [_ => Project(SampleFocus(Reset))]),
  ];
  let edits: list((string, Util.Point.t, string)) = [
    (
      "an edit",
      {
        row: 2,
        col: 22,
      },
      "1",
    ),
    (
      "an edit that makes a new line",
      {
        row: 3,
        col: 5,
      },
      " +",
    ),
  ];
  List.concat_map(edits, ~f=edit =>
    List.map(cases, ~f=((name, actions)) =>
      by_hand_wins(name, ~edit, actions)
    )
  );
};

/* Auto Probe gives new lines probes, which the last run did not have. */
let request_for_auto_probes = (name, ~last_run) =>
  test_case(
    "Turning Auto Probe on focuses the caret's line after " ++ name, `Quick, () =>
    with_debounce(() => {
      let queued = ref([]);
      let cell =
        cell_of(
          ~queued,
          {|let double = fun n -> ^^probe(n * 2) in
let first = double(45) in
let last = double(100) in
(first, last)|},
        )
        |> last_run(~queued)
        |> perform(
             ~queued,
             Move(
               Point(
                 {
                   row: 2,
                   col: 13,
                 },
                 None,
               ),
             ),
           )
        |> cell_calculate(~autoprobe_mode=All, ~is_edited=false, ~queued);
      check(bool, "a run for the probes", false, List.is_empty(queued^));
      check(bool, "the request waits for it", true, has_request(cell));
      let cell = finish(~autoprobe_mode=All, ~queued, cell);
      check(bool, "on the result it resolves", false, has_request(cell));
      check(
        list(string),
        "to the caret's line",
        ["200"],
        focused_values(cell),
      );
    })
  );

/* Programs of a review of this branch, in a live cell under Auto Probe, whose
   runs all stream before they end. */
let doubles = {|let double = fun n -> n * 2 in
let last = double(100) in
let first = double(45) in
first|};

let defer = Live.act(~statics_mode=Defer);
let type_text = (text, t) =>
  String.to_list(text)
  |> List.fold(~init=t, ~f=(t, c) => defer(Insert(String.of_char(c)), t));
let refresh_statics = Live.calculate(~statics_mode=Force, ~is_edited=false);
let finish_streamed = t =>
  List.fold([10, 25, 60], ~init=t, ~f=(t, steps) => Live.stream(~steps, t))
  |> Live.finish;

/* As far as the first sample of this row. */
let stream_first = (row, t) => {
  let rec go = steps => {
    let t = Live.stream(~steps, t);
    Live.n_samples(row, t) > 0 ? t : go(steps + 10);
  };
  go(10);
};

let review_cases = [
  test_case(
    "Unpinning after a streamed run timed out shows what ran",
    `Quick,
    () => {
      let off = Haz3lcore.AutoProbe.Off;
      let act = Live.act(~autoprobe_mode=off);
      let t =
        Live.load(
          {|let f = fun x -> ^^probe(x * 10) in
let loop: Int -> Int = fun n -> if n < 1 then 0 else loop(n - 1) in
let early = f(1) in
let wait = loop(200) in
let late = f(2) in
late|},
        )
        |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
        |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
        |> Live.finish(~autoprobe_mode=off);
      let probe_id =
        fst(List.hd_exn(cell_zipper(t.cell).refractors.manuals));
      let shown = t => {
        let ed = Live.editor(t);
        value_of(snd(selection(ed, ed.z, probe_id)));
      };
      let late = List.nth_exn(cell_samples(t.cell, probe_id), 1);
      let pin: Haz3lcore.Action.t =
        Project(SampleFocus(TogglePin(late.call_stack)));
      let t =
        t
        |> act(
             Project(
               SampleFocus(Capture(Sample.capture_of_sample(late), None)),
             ),
           )
        |> act(pin)
        |> act(Move(End))
        |> act(Insert(" "))
        |> act(Insert("+"))
        |> act(Insert("0"))
        |> Live.stream(~autoprobe_mode=off, ~steps=300);
      check(
        int,
        "only the early call has streamed",
        1,
        List.length(cell_samples(t.cell, probe_id)),
      );
      let t = Live.time_out(~autoprobe_mode=off, t);
      check(
        bool,
        "the pin stays",
        true,
        Option.is_some(Live.focus(t).pinned_stack),
      );
      check(string, "unpinned", "10", shown(act(pin, t)));
    },
  ),
  test_case(
    "A clicked sample stays, clicked while statics wait or while results stream",
    `Quick,
    () => {
      let edited =
        Live.load(doubles) |> Live.caret_to(2, 20) |> type_text("1");
      let click_on = t => t |> Live.click(0, 0) |> Live.caret_to(2, 15);
      let deferred = edited |> click_on |> refresh_statics |> finish_streamed;
      Live.shows(deferred, [(0, "200")]);
      let streaming =
        edited
        |> refresh_statics
        |> stream_first(0)
        |> click_on
        |> finish_streamed;
      Live.shows(streaming, [(0, "200")]);
    },
  ),
  test_case(
    "A new line typed beside one that stays asks for the focus itself",
    `Quick,
    () => {
      let t =
        Live.load(doubles)
        |> Live.act(Project(SampleFocus(Reset)))
        |> Live.caret_to(3, 0)
        |> type_text("\n")
        |> defer(Move(Vertical(Up, ByChar)))
        |> type_text("let mid = double(50) in")
        |> refresh_statics
        |> finish_streamed;
      check(
        list(string),
        "the focus is on it",
        ["100"],
        focused_values(t.cell),
      );
      Live.shows(t, [(0, "100")]);
    },
  ),
  test_case(
    "Auto Probe turned on over a waiting edit: one streamed run, and no gap left",
    `Quick,
    () => {
      let off = Haz3lcore.AutoProbe.Off;
      let t =
        Live.load(
          {|let f = fun x -> x + 1 in
let g = fun y -> y * 2 in
let r1 = f(5) in
r1|},
        )
        |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
        |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
        |> Live.finish(~autoprobe_mode=off);
      let act = Live.act(~autoprobe_mode=off, ~statics_mode=Defer);
      let t =
        t
        |> Live.act(
             ~autoprobe_mode=off,
             Move(Point(Live.point(3, 0), None)),
           )
        |> act(Insert("\n"))
        |> Live.act(~autoprobe_mode=off, Move(Vertical(Up, ByChar)));
      let t =
        String.to_list("let r2 = g(7) in")
        |> List.fold(~init=t, ~f=(t, c) =>
             act(Insert(String.of_char(c)), t)
           )
        /* on the call: past `in` the caret is on no probe of the line */
        |> Live.act(
             ~autoprobe_mode=off,
             Move(Point(Live.point(3, 10), None)),
           );
      let t = Live.pass(t) |> refresh_statics;
      check(int, "runs", 1, List.length(t.queued^));
      let t = finish_streamed(t);
      check(int, "and none after", 0, List.length(t.queued^));
      Live.shows(t, [(1, "14"), (3, "14")]);
    },
  ),
  test_case(
    "Unpinning a call leaves the statics and the focus alone, also in a run",
    `Quick,
    () => {
      let t = Live.load(doubles) |> Live.click(0, 0);
      let ed = Live.editor(t);
      let call = probe_on_row(ed, 1);
      let frame = frame_of(call, List.hd_exn(cell_samples(t.cell, call)));
      let pin = Live.act(Probe(Pin([frame], call)));
      let t = t |> pin |> Live.caret_to(2, 12);
      let unpinned = pin(t);
      check(
        bool,
        "statics are not left behind",
        false,
        unpinned.cell.editor.statics.outdated,
      );
      Live.shows(unpinned, [(0, "200")]);
      /* the same while an edit's run streams */
      let t =
        t
        |> Live.caret_to(3, 5)
        |> type_text("+1")
        |> refresh_statics
        |> Live.stream(~steps=30)
        |> pin
        |> finish_streamed;
      Live.shows(t, [(0, "200")]);
    },
  ),
  test_case(
    "Undoing a pin made while statics waited gets them and a run",
    `Quick,
    () => {
      let waiting =
        Live.load(doubles)
        |> Live.click(0, 0)
        |> Live.caret_to(2, 20)
        |> type_text("1");
      let queued = waiting.queued^;
      ignore(
        waiting
        |> Live.act(
             Project(
               SampleFocus(TogglePin(Live.focus(waiting).call_stack)),
             ),
           )
        |> refresh_statics
        |> finish_streamed,
      );
      /* undo: the state from before the pin, with the timer long gone */
      waiting.queued := queued;
      let t = Live.pass(waiting);
      check(bool, "refreshed", false, t.cell.editor.statics.outdated);
      let t = finish_streamed(t);
      check(
        list(string),
        "the edited call ran",
        ["200", "830"],
        values(t.cell, probe_on_row(Live.editor(t), 0)),
      );
      check(bool, "no request", true, Option.is_none(Live.request(t)));
    },
  ),
  test_case(
    "A request for a deleted probe ends with a streamed run, also when all is probed",
    `Quick,
    () =>
    Exn.protect(
      ~finally=() => probe_all := false,
      ~f=
        () => {
          let off = Haz3lcore.AutoProbe.Off;
          let t =
            Live.load(
              ~probe_all=true,
              {|let f = fun x -> x * 2 in
let a = f(1) in
let b = ^^probe(f(2)) in
(a, b)|},
            )
            |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
            |> Live.calculate(~autoprobe_mode=off, ~is_edited=false);
          let id = fst(List.hd_exn(cell_zipper(t.cell).refractors.manuals));
          let z =
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              [id],
              cell_zipper(t.cell),
            );
          let act = Live.act(~autoprobe_mode=off, ~statics_mode=Defer);
          let t: Live.t = {
            ...t,
            cell: {
              ...t.cell,
              editor: {
                ...t.cell.editor,
                editor: {
                  ...t.cell.editor.editor,
                  state: {
                    ...t.cell.editor.editor.state,
                    zipper: z,
                  },
                },
              },
            },
          };
          let t =
            t
            |> act(
                 Select(
                   PointToPoint((Live.point(2, 8), Live.point(2, 12))),
                 ),
               )
            |> act(Destruct(Local(Left, ByChar)))
            |> act(Insert("0"));
          check(
            bool,
            "the probe is still kept",
            true,
            Haz3lcore.SampleFocusPerform.has_probe(id, cell_zipper(t.cell)),
          );
          let t =
            Live.calculate(
              ~autoprobe_mode=off,
              ~statics_mode=Force,
              ~is_edited=false,
              t,
            )
            |> Live.stream(~autoprobe_mode=off, ~steps=20)
            |> Live.finish(~autoprobe_mode=off);
          check(bool, "no request", true, Option.is_none(Live.request(t)));
        },
    )
  ),
];

let tests = (
  "Evaluator.StreamingFocus",
  [
    /* Watering Timer: pin a call from the last test, add a probe, and the
       pin was gone once the re-run streamed. */
    test_case(
      "A pin through map survives a streamed re-run",
      `Quick,
      () => {
        let s =
          stream(
            {|let format = fun t -> ^^probe(t * 10) in
let schedule = fun ts -> map(ts, fun t -> ^^probe(format(t))) in
let early = schedule([1, 2]) in
let late = schedule([3, 4, 5]) in
late|},
          );
        let (call_id, body_id) =
          switch (probes_by_depth(s)) {
          | [call_id, body_id] => (call_id, body_id)
          | _ => fail("expected two probes")
          };
        let last = List.nth_exn(samples_of(s.final, call_id), 4);
        let pin_stack = [frame_of(call_id, last), ...last.call_stack];
        /* the user goes to the call and pins it */
        let z =
          Haz3lcore.SampleFocusPerform.capture(
            s.z,
            Sample.capture_of_sample(last),
            Some(call_id),
          )
          |> Haz3lcore.SampleFocusPerform.toggle_pin_call(_, pin_stack);
        let partial = partial_without_pin(s, z);
        check(
          bool,
          "a partial result judged as finished drops the pin",
          true,
          Option.is_none(
            pinned(
              upkeep(~run=Finished(s.targets), ~dynamics=partial, s, z),
            ),
          ),
        );
        let z = upkeep(~run=Unsettled, ~dynamics=partial, s, z);
        check(
          bool,
          "while streaming the pin stays",
          true,
          Poly.equal(pinned(z), Some(pin_stack)),
        );
        check(
          bool,
          "after a timeout the pin stays",
          true,
          Poly.equal(
            pinned(upkeep(~run=Stopped, ~dynamics=partial, s, z)),
            Some(pin_stack),
          ),
        );
        let z = upkeep(~run=Finished(s.targets), ~dynamics=s.final, s, z);
        check(
          bool,
          "on the result the pin stays",
          true,
          Poly.equal(pinned(z), Some(pin_stack)),
        );
        check(
          string,
          "the body shows the pinned call",
          "50",
          value_of(shown(s, z, body_id)),
        );
      },
    ),
    /* Growth Plotter: step into update's 4th call (made by fold_left) and
       the re-run landed on its first call. */
    test_case(
      "Step into a call made by fold_left survives a streamed re-run",
      `Quick,
      () => {
        let s =
          stream(
            {|let update = fun (m, a) -> ^^probe(m + a) in
let run = fun (m, xs) -> fold_left(xs, fun (m, a) -> ^^probe(update(m, a)), m) in
let early = run(0, [1, 2]) in
run(early, [30, 40, 50])|},
          );
        let (call_id, body_id) =
          switch (probes_by_depth(s)) {
          | [call_id, body_id] => (call_id, body_id)
          | _ => fail("expected two probes")
          };
        let fourth = List.nth_exn(samples_of(s.final, call_id), 3);
        let z = step_into(s, call_id, fourth);
        let stepped = pinned(z);
        let partial = partial_without_pin(s, z);
        check(
          bool,
          "a partial result judged as finished drops the step",
          true,
          Option.is_none(
            pinned(
              upkeep(~run=Finished(s.targets), ~dynamics=partial, s, z),
            ),
          ),
        );
        let z = upkeep(~run=Unsettled, ~dynamics=partial, s, z);
        check(
          bool,
          "while streaming the step stays",
          true,
          Poly.equal(pinned(z), stepped),
        );
        let z = upkeep(~run=Finished(s.targets), ~dynamics=s.final, s, z);
        check(
          bool,
          "on the result the step stays",
          true,
          Poly.equal(pinned(z), stepped),
        );
        check(
          string,
          "the body shows the stepped-into call",
          "73",
          value_of(shown(s, z, body_id)),
        );
      },
    ),
    /* Growth Plotter's first step: inside a stepped-into call, a new
       probe's focus request picked from the samples streamed so far, all
       from an earlier call. */
    test_case(
      "A new probe's focus waits for the result",
      `Quick,
      () => {
        let s =
          stream(
            {|let update = fun (m, a) -> m + a in
let run = fun (m, xs) -> fold_left(xs, fun (m, a) -> ^^probe(update(m, a)), m) in
let early = run(0, [1, 2]) in
^^probe(run(early, [30, 40, 50]))|},
          );
        let (run_id, call_id) =
          switch (probes_by_depth(s)) {
          | [run_id, call_id] => (run_id, call_id)
          | _ => fail("expected two probes")
          };
        let z =
          step_into(s, run_id, List.hd_exn(samples_of(s.final, run_id)));
        let z = Haz3lcore.SampleFocusPerform.set_pending_probe([call_id], z);
        /* streamed so far: update's calls from `early` only */
        let partial =
          switch (
            List.find(
              s.partials,
              ~f=d => {
                let calls = samples_of(d, call_id);
                !List.is_empty(calls) && List.length(calls) <= 2;
              },
            )
          ) {
          | Some(d) => d
          | None => fail("no partial result with only early calls")
          };
        let z' = upkeep(~run=Unsettled, ~dynamics=partial, s, z);
        check(
          bool,
          "while streaming the request waits",
          true,
          Option.is_some(z'.refractors.pending_probe_cursor),
        );
        check(
          bool,
          "after a timeout too: none that streamed is under the pin",
          true,
          Option.is_some(
            upkeep(~run=Stopped, ~dynamics=partial, s, z').refractors.
              pending_probe_cursor,
          ),
        );
        let z' = upkeep(~run=Finished(s.targets), ~dynamics=s.final, s, z');
        check(
          bool,
          "on the result the request resolves",
          true,
          Option.is_none(z'.refractors.pending_probe_cursor),
        );
        check(
          string,
          "the focus lands on a call inside the stepped-into run",
          "33",
          value_of(shown(s, z', call_id)),
        );
      },
    ),
    /* What each may decide is in the tables at the top of ProbeFocus.re. */
    test_case(
      "The run that a result's dynamics come from",
      `Quick,
      () => {
        let check = (name, expected, result) =>
          check(
            string,
            name,
            Dynamics.show_run(expected),
            Dynamics.show_run(
              Web.EvalResult.Model.(
                run({
                  ...init,
                  result,
                })
              ),
            ),
          );
        let ok =
          ProgramResult.ResultOk(
            ProgramResult.{
              result: Exp.fresh(EmptyHole),
              state: EvaluatorState.empty,
            },
          );
        check(
          "awaiting the worker",
          Unsettled,
          OldValue(ProgramResult.awaiting_worker_ack),
        );
        check("evaluating", Unsettled, OldValue(ProgramResult.evaluating));
        check("failed", Stopped, OldValue(ResultFail(Timeout)));
        check("ok", Finished(Sample.no_targets), OldValue(ok));
        check("ok, but just arrived", Unsettled, NewValue(ok));
      },
    ),
    /* A result arrives before the dynamics are brought up to it, which leaves
       the last streamed ones to be judged. */
    test_case(
      "A pin survives the arrival of a streamed re-run's result",
      `Quick,
      () => {
        let queued = ref([]);
        let z =
          switch (
            Haz3lcore.Parser.to_zipper(
              ~root=Exp,
              {|let f = fun x -> ^^probe(x * 10) in
let loop: Int -> Int = fun n -> if n < 1 then 0 else loop(n - 1) in
let early = f(1) in
let wait = loop(200) in
let late = f(2) in
late|},
            )
          ) {
          | Some(z) => z
          | None => fail("Failed to parse")
          };
        let cell =
          Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
          |> cell_calculate(~is_edited=true, ~queued)
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        let probe_id =
          switch (cell_zipper(cell).refractors.manuals) {
          | [(id, _)] => id
          | _ => fail("expected one probe")
          };
        let late = List.nth_exn(cell_samples(cell, probe_id), 1);
        let z =
          Haz3lcore.SampleFocusPerform.toggle_pin_call(
            cell_zipper(cell),
            late.call_stack,
          );
        let z =
          switch (
            Haz3lcore.Parser.to_zipper(~root=Exp, ~zipper_init=z, " + 0")
          ) {
          | Some(z) => z
          | None => fail("Failed to edit")
          };
        let cell = {
          ...cell,
          editor: {
            ...cell.editor,
            editor: Haz3lcore.Editor.Model.mk(~root=Exp, z),
          },
        };
        let cell = cell_calculate(~is_edited=true, ~queued, cell);
        /* What the worker streams before it reaches the pinned call. */
        let request =
          switch (queued^) {
          | [request, ..._] => request
          | [] => fail("no evaluation was requested")
          };
        let rec first_samples = (evaluation, outbox) =>
          switch (Evaluator.run_yielding_slice(~step_budget=200, evaluation)) {
          | EvaluationCompleted(_) => fail("finished before streaming")
          | EvaluationYielded(evaluation) =>
            let outbox =
              IncrEval.merge_outbox(
                Evaluator.drain_streaming_outbox(evaluation),
                outbox,
              );
            let state =
              StreamCollector.collect_stream_state(outbox, request.expr);
            Id.Map.is_empty(dynamics_of(state))
              ? first_samples(evaluation, outbox) : outbox;
          };
        let streamed =
          first_samples(
            Evaluator.start_yielding_evaluation(
              ~eval_info=request.eval_info_map,
              ~env=Builtins.env_init,
              request.expr,
            ),
            IncrEval.empty_outbox,
          );
        let receive = (action, cell) =>
          Web.CellEditor.Update.update(
            ~settings=Web.Settings.Model.init,
            ResultAction(action),
            cell,
          ).
            model
          |> cell_calculate(~is_edited=false, ~queued);
        let cell =
          cell
          |> receive(
               UpdateStreamingEval(this_request(), IncrEval.empty_outbox),
             )
          |> receive(MergeStreamingEval(this_request(), streamed));
        check(
          int,
          "the pinned call has not streamed",
          1,
          List.length(cell_samples(cell, probe_id)),
        );
        let cell =
          cell
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        check(
          bool,
          "on the result the pin stays",
          true,
          Option.is_some(pinned(cell_zipper(cell))),
        );
      },
    ),
    /* The samples of a run that stopped do not say that the call is gone. */
    test_case(
      "A failed re-run's result leaves a focus that it did not reach",
      `Quick,
      () => {
        let queued = ref([]);
        let z =
          switch (
            Haz3lcore.Parser.to_zipper(
              ~root=Exp,
              "let f = fun x -> ^^probe(x * 10) in f(1)",
            )
          ) {
          | Some(z) => z
          | None => fail("Failed to parse")
          };
        let cell =
          Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
          |> cell_calculate(~is_edited=true, ~queued)
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        let z =
          switch (
            Haz3lcore.Parser.to_zipper(
              ~root=Exp,
              ~zipper_init=cell_zipper(cell),
              " + 0",
            )
          ) {
          | Some(z) => z
          | None => fail("Failed to edit")
          };
        /* a focus on a call that no sample is in */
        let stale: Language.CallStack.t = [
          {
            id: Id.mk(),
            name: None,
            fn_def_id: None,
          },
        ];
        let z =
          Haz3lcore.Zipper.update_refractors(z, r =>
            {
              ...r,
              sample_focus: {
                ...r.sample_focus,
                call_stack: stale,
                index: 0,
              },
            }
          );
        let cell = {
          ...cell,
          editor: {
            ...cell.editor,
            editor: Haz3lcore.Editor.Model.mk(~root=Exp, z),
          },
        };
        let cell = cell_calculate(~is_edited=true, ~queued, cell);
        let focus = cell =>
          cell_zipper(cell).refractors.sample_focus.call_stack;
        check(
          bool,
          "while the re-run is pending the focus stays",
          true,
          Poly.equal(focus(cell), stale),
        );
        let cell =
          Web.CellEditor.Update.update(
            ~settings=Web.Settings.Model.init,
            ResultAction(UpdateResult(this_request(), ResultFail(Timeout))),
            cell,
          ).
            model
          |> cell_calculate(~is_edited=false, ~queued);
        check(
          bool,
          "on the failure it stays",
          true,
          Poly.equal(focus(cell), stale),
        );
      },
    ),
    /* A result that arrives while an edit's statics wait judges nothing. If
       the refresh then starts no re-run, it has to. */
    test_case(
      "A refresh that starts no re-run still judges the pin",
      `Quick,
      () => {
        let queued = ref([]);
        let z =
          switch (
            Haz3lcore.Parser.to_zipper(
              ~root=Exp,
              "let f = fun x -> ^^probe(x * 10) in f(1)",
            )
          ) {
          | Some(z) => z
          | None => fail("Failed to parse")
          };
        let cell =
          Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
          |> cell_calculate(~is_edited=true, ~queued);
        /* a pin on a call the program does not make */
        let z =
          Haz3lcore.SampleFocusPerform.toggle_pin_call(
            cell_zipper(cell),
            [
              {
                id: Id.mk(),
                name: None,
                fn_def_id: None,
              },
            ],
          );
        let cell = {
          ...cell,
          editor: {
            ...cell.editor,
            editor: Haz3lcore.Editor.Model.mk(~root=Exp, z),
          },
        };
        let cell =
          cell_calculate(~is_edited=true, ~statics_mode=Defer, ~queued, cell);
        /* the refresh is still to come */
        Web.CodeWithStatics.StaticsDebounce.force_on_next := true;
        let cell =
          cell
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        check(
          bool,
          "while statics wait the pin is not judged",
          true,
          Option.is_some(pinned(cell_zipper(cell))),
        );
        Web.CodeWithStatics.StaticsDebounce.force_on_next := false;
        let cell =
          cell_calculate(
            ~is_edited=false,
            ~statics_mode=Force,
            ~queued,
            cell,
          );
        check(bool, "no re-run", true, List.is_empty(queued^));
        check(
          bool,
          "the refresh drops the dead pin",
          true,
          Option.is_none(pinned(cell_zipper(cell))),
        );
      },
    ),
    test_case(
      "A focus request on code that never ran is given up on the result",
      `Quick,
      () => {
        let queued = ref([]);
        let z =
          zipper_of(
            {|let f = fun x -> ^^probe(x * 10) in
let g = fun x -> ^^probe(x + 1) in g(1)|},
          );
        let cell =
          Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
          |> cell_calculate(~is_edited=true, ~queued)
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        let never_run =
          switch (
            List.filter(z.refractors.manuals, ~f=((id, _)) =>
              List.is_empty(cell_samples(cell, id))
            )
          ) {
          | [(id, _)] => id
          | _ => fail("expected one probe without samples")
          };
        /* a focus on a call that no sample is in */
        let stale: CallStack.t = [
          {
            id: Id.mk(),
            name: None,
            fn_def_id: None,
          },
        ];
        let focus_is_stale = cell =>
          Poly.equal(
            cell_zipper(cell).refractors.sample_focus.call_stack,
            stale,
          );
        let request = z =>
          Haz3lcore.Zipper.update_refractors(z, r =>
            {
              ...r,
              pending_probe_cursor:
                Some({
                  ids: [never_run],
                  kind: Explicit,
                }),
              sample_focus: {
                ...r.sample_focus,
                call_stack: stale,
                index: 0,
              },
            }
          );
        let cell =
          zipper_of(~zipper_init=cell_zipper(cell), " + g(2)")
          |> request
          |> set_zipper(cell)
          |> cell_calculate(~is_edited=true, ~statics_mode=Defer, ~queued);
        check(bool, "it waits for the statics", true, has_request(cell));
        let cell =
          cell_calculate(
            ~is_edited=false,
            ~statics_mode=Force,
            ~queued,
            cell,
          );
        check(bool, "it waits for the re-run", true, has_request(cell));
        let cell =
          Web.CellEditor.Update.update(
            ~settings=Web.Settings.Model.init,
            ResultAction(
              UpdateStreamingEval(this_request(), IncrEval.empty_outbox),
            ),
            cell,
          ).
            model
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "it waits while that streams", true, has_request(cell));
        check(bool, "and the focus with it", true, focus_is_stale(cell));
        let cell =
          cell
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "on the result it is over", false, has_request(cell));
        check(
          bool,
          "and the focus aligns to a call that ran",
          false,
          focus_is_stale(cell),
        );
        /* clicking the probe once everything has run */
        let cell =
          cell_zipper(cell)
          |> request
          |> set_zipper(cell)
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "no re-run", true, List.is_empty(queued^));
        check(bool, "a later one is over at once", false, has_request(cell));
      },
    ),
    /* Adding a probe is no edit of the program, and the finished run it starts
       from has no samples for it: it must not count as code that never ran. */
    test_case(
      "A focus request on a new probe waits for its first run",
      `Quick,
      () => {
        let queued = ref([]);
        let z = zipper_of("let f = fun x -> ^^probe(x * 10) in f(1)");
        let manuals = z.refractors.manuals;
        let probe_id =
          switch (manuals) {
          | [(id, _)] => id
          | _ => fail("expected one probe")
          };
        let with_manuals = (manuals, z) =>
          Haz3lcore.Zipper.update_refractors(z, r =>
            {
              ...r,
              manuals,
            }
          );
        let cell =
          Web.CellEditor.Model.mk(
            Haz3lcore.Editor.Model.mk(~root=Exp, with_manuals([], z)),
          )
          |> cell_calculate(~is_edited=true, ~queued)
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        let cell =
          cell_zipper(cell)
          |> with_manuals(manuals)
          |> Haz3lcore.SampleFocusPerform.set_pending_probe([probe_id])
          |> set_zipper(cell)
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "a run for it", true, !List.is_empty(queued^));
        check(bool, "the request waits for it", true, has_request(cell));
        let cell =
          cell
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "on the result it resolves", false, has_request(cell));
        check(
          bool,
          "to the new probe's sample",
          true,
          Poly.equal(
            cell_zipper(cell).refractors.sample_focus.call_stack,
            List.hd_exn(cell_samples(cell, probe_id)).call_stack,
          ),
        );
      },
    ),
    /* Derivation exercises never defer statics: their mode is always Normal. */
    test_case("Another mode's waiting statics hold no request", `Quick, () =>
      with_debounce(() => {
        let queued = ref([]);
        let z = zipper_of("let f = fun x -> ^^probe(x * 10) in f(1)");
        let probe_ids = List.map(z.refractors.manuals, ~f=fst);
        /* a code exercise's edit, just before the switch */
        ignore(consume(~is_edited=true));
        let cell =
          Web.CellEditor.Model.mk(
            Haz3lcore.Editor.Model.mk(
              ~root=Exp,
              Haz3lcore.SampleFocusPerform.set_pending_probe(probe_ids, z),
            ),
          )
          |> cell_calculate(~is_edited=true, ~queued)
          |> deliver(~queued)
          |> cell_calculate(~is_edited=false, ~queued);
        check(bool, "it resolves on the result", false, has_request(cell));
      })
    ),
    /* Statics find the new line only in the refresh, after the edit's pass. */
    test_case(
      "An edit that makes a new line focuses it only if it is a gap",
      `Quick,
      () =>
      with_debounce(() => {
        let queued = ref([]);
        let perform = perform(~autoprobe_mode=All, ~queued);
        let cell =
          cell_of(
            ~autoprobe_mode=All,
            ~queued,
            {|let double = fun n -> n * 2 in
let last = double(100) in
let first = double(45) in
first|},
          );
        let cell =
          cell
          |> perform(click_body("200", cell))
          |> perform(Move(End))
          |> perform(Insert(" "))
          |> perform(Insert("+"))
          |> perform(Insert("1"))
          |> refresh(~autoprobe_mode=All, ~queued)
          |> finish(~autoprobe_mode=All, ~queued);
        check(
          list(string),
          "the new line shows its sample",
          ["91"],
          values(cell, probe_with_values(cell, ["91"])),
        );
        check(
          list(string),
          "the focus stays where the user put it",
          ["200", "90"],
          focused_values(cell),
        );
        check(bool, "no request is left", false, has_request(cell));
      })
    ),
    /* Adding a probe starts its run at once, though it is an edit and so
       starts the debounce too. */
    test_case("A new probe's focus does not wait for the debounce", `Quick, () =>
      with_debounce(() => {
        let queued = ref([]);
        let cell =
          cell_of(
            ~queued,
            {|let double = fun n -> n * 2 in
let first = ^^probe(double(45)) in
let last = double(100) in
(first, last)|},
          )
          |> perform(
               ~queued,
               Move(
                 Point(
                   {
                     row: 0,
                     col: 24,
                   },
                   None,
                 ),
               ),
             )
          |> perform(~queued, Probe(ToggleManual));
        check(bool, "a run for it", false, List.is_empty(queued^));
        check(bool, "the request waits for it", true, has_request(cell));
        let cell = finish(~queued, cell);
        check(
          bool,
          "the debounce has not fired",
          true,
          Web.CodeWithStatics.StaticsDebounce.pending(),
        );
        check(bool, "on the result it resolves", false, has_request(cell));
        check(
          list(string),
          "to the new probe",
          ["90", "200"],
          focused_values(cell),
        );
      })
    ),
    request_for_auto_probes("a finished run", ~last_run=(~queued as _) =>
      Fn.id
    ),
    request_for_auto_probes("a timeout", ~last_run=(~queued, cell) => {
      let cell =
        cell
        |> perform(~queued, Insert(" "))
        |> perform(~queued, Insert("+"));
      let cell = refresh(~queued, cell);
      check(bool, "the edit is run", false, List.is_empty(queued^));
      queued := [];
      Web.CellEditor.Update.update(
        ~settings=Web.Settings.Model.init,
        ResultAction(UpdateResult(this_request(), ResultFail(Timeout))),
        cell,
      ).
        model
      |> cell_calculate(~is_edited=false, ~queued);
    }),
    request_after_edit("", Off),
    request_after_edit(", with Auto Probe", All),
    ...by_hand_cases() @ review_cases,
  ],
);
