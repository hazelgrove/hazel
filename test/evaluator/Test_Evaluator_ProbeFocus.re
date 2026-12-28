open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Sample focus upkeep against real evaluations. A program is loaded under
 * a multi probe on its root (autoprobe's All mode) and evaluated once.
 *
 * Automatic focus moves (ProbeFocus.editor_effects): the edited or newly
 * placed autoprobe line moves the focus only when it would otherwise show
 * ⊖, i.e. to fill a gap. An edit is simulated by putting the caret on a
 * line and running two passes of editor_effects: the edit's, on the dynamics
 * from before the edit, and the one on the new dynamics. Both read these dynamics, which is what
 * happens when the edited line's probe survives the edit. */

type editor = {
  z: Haz3lcore.Zipper.t,
  syntax: Haz3lcore.CachedSyntax.t,
  info_map: Statics.Map.t,
  dynamics: Dynamics.Map.t,
  /* the probes of the run that the dynamics come from */
  targets: Sample.targets,
};

/* The autoprobe line on a (0-based) row. */
let ephemeral_on_row =
    (z: Haz3lcore.Zipper.t, syntax: Haz3lcore.CachedSyntax.t, row: int): Id.t =>
  switch (
    Id.Map.to_alist(z.refractors.multis.ephemerals)
    |> List.map(~f=fst)
    |> List.filter(~f=id =>
         switch (
           Haz3lcore.TermData.extreme_measures(
             id,
             syntax.term_data,
             syntax.measured,
           )
         ) {
         | Some((_, end_pt)) => end_pt.row == row
         | None => false
         }
       )
  ) {
  | [id] => id
  | ids =>
    fail(
      sprintf(
        "expected one probe on row %d, found %d",
        row,
        List.length(ids),
      ),
    )
  };

/* ~unprobed_rows: lines whose probe is suppressed before evaluating. */
let load = (~unprobed_rows: list(int)=[], code: string): editor => {
  let z =
    switch (CorpusUtil.load_at_end(~root=Exp, ~source="probe focus", code)) {
    | Some(z) => z
    | None => fail("Failed to parse: " ++ code)
    };
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    Haz3lcore.CachedSyntax.mk(
      ~root=Exp,
      z,
      ~show_implicit_quantifiers=false,
      ~info_map=Haz3lcore.PageStatics.local(info_map),
      ~dyn_map=Id.Map.empty,
    );
  let seg = Haz3lcore.Zipper.unselect_and_zip(z);
  let root_id = Haz3lcore.Segment.root_id(Haz3lcore.Segment.skel(seg), seg);
  let z =
    Haz3lcore.ProbePerform.add_multi(
      root_id,
      ~drill=false,
      ~request=None,
      ~syntax,
      ~info_map=Haz3lcore.PageStatics.local(info_map),
      z,
    );
  let syntax =
    Haz3lcore.CachedSyntax.mk(
      ~root=Exp,
      z,
      ~show_implicit_quantifiers=false,
      ~info_map=Haz3lcore.PageStatics.local(info_map),
      ~dyn_map=Id.Map.empty,
    );
  let z =
    z
    |> Haz3lcore.ProbePerform.add_suppression(
         List.map(~f=ephemeral_on_row(z, syntax), unprobed_rows),
       )
    |> Haz3lcore.ProbePerform.add_ids_from_multi_term(
         ~syntax,
         ~info_map=Haz3lcore.PageStatics.local(info_map),
       )
    /* start from a settled editor: no request in flight */
    |> Haz3lcore.SampleFocusPerform.clear_pending_probe_cursor;
  let targets = targets_of_zipper(z, info_map);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  {
    z,
    syntax,
    info_map,
    dynamics: Sample.Map.finalize(EvaluatorState.get_probes(state)),
    targets,
  };
};

let statics_of = (ed: editor) => Haz3lcore.PageStatics.local(ed.info_map);

let probe_on_row = (ed: editor, row: int): Id.t =>
  ephemeral_on_row(ed.z, ed.syntax, row);

let samples_of = (ed: editor, id: Id.t): list(Sample.t) =>
  Dynamics.Map.lookup(id, ed.dynamics) |> Option.value(~default=[]);

/* The call that a sample is the result of, as pins name it. */
let call_of = (sample: Sample.t): list(Id.t) =>
  switch (Sample.call_of(sample)) {
  | Some(call) => CallStack.ids_of_stack(call)
  | None => fail("the sample is of no call")
  };

/* What the page says of a probe's line. */
let line = (ed: editor, z: Haz3lcore.Zipper.t, id: Id.t): Shown.line =>
  Shown.of_run(z.refractors.sample_focus, ed.dynamics)
  |> Shown.line(id)
  |> Option.value(
       ~default=
         Shown.{
           samples: [],
           index: None,
           goes_to: None,
           has_focus: false,
           is_reachable: false,
         },
     );

/* The samples of a probe that the pin leaves, and the one it shows in One
 * mode. */
let selection =
    (ed: editor, z: Haz3lcore.Zipper.t, id: Id.t)
    : (list(Sample.t), option(Sample.t)) => {
  let { samples, index, _ }: Shown.line = line(ed, z, id);
  (samples, Option.map(index, ~f=List.nth_exn(samples)));
};

/* P on a sample, as ProbeProj does it. */
let pin_action = (sample: Sample.t): Haz3lcore.Action.t =>
  switch (Haz3lcore.ProbeProj.pin(sample)) {
  | Some(Probe(pin)) => Probe(pin)
  | Some(SampleFocus(pin)) => Project(SampleFocus(pin))
  | Some(_) => fail("P only pins")
  | None => fail("nothing to pin")
  };

/* The call that a sample was taken in. */
let enclosing_call = (sample: Sample.t): list(Id.t) =>
  CallStack.ids_of_stack(sample.call_stack);

/* What a row shows in One mode: its aligned sample's value, ⍟ when a pin
 * hides every sample, or ⊖. */
let shown = (ed: editor, z: Haz3lcore.Zipper.t, row: int): string =>
  switch (selection(ed, z, probe_on_row(ed, row))) {
  | (_, Some(sample)) =>
    Test_Evaluator_Probes.format_sample_value(sample.value)
  | ([], None) => "⍟"
  | ([_, ..._], None) => "⊖"
  };

/* Click the k-th sample (evaluation order) of a row's probe. */
let click =
    (ed: editor, z: Haz3lcore.Zipper.t, row: int, k: int): Haz3lcore.Zipper.t =>
  Haz3lcore.SampleFocusPerform.capture(
    z,
    Sample.capture_of_sample(
      List.nth_exn(samples_of(ed, probe_on_row(ed, row)), k),
    ),
  );

let caret_on_row =
    (ed: editor, z: Haz3lcore.Zipper.t, row: int): Haz3lcore.Zipper.t =>
  switch (Haz3lcore.Move.jump_to_id_indicated(z, probe_on_row(ed, row))) {
  | Some(z) => z
  | None => fail(Printf.sprintf("could not put the caret on row %d", row))
  };

let effects =
    (
      ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
      ~run=?,
      ~dynamics,
      ed: editor,
      z: Haz3lcore.Zipper.t,
    )
    : Haz3lcore.Zipper.t =>
  Haz3lcore.ProbeFocus.editor_effects(
    /* load places the probes */
    ~autoprobe_mode,
    ~run=Option.value(run, ~default=Dynamics.Finished(ed.targets)),
    ~syntax=ed.syntax,
    ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
    ~dynamics,
    z,
  );

/* What an edit's action leaves in the state (Editor.Update.update) */
let mark_edited =
  Haz3lcore.Zipper.update_refractors(_, r =>
    {
      ...r,
      line_edited: true,
    }
  );

let edit_on_row =
    (ed: editor, z: Haz3lcore.Zipper.t, row: int): Haz3lcore.Zipper.t =>
  caret_on_row(ed, z, row)
  |> mark_edited
  |> effects(~run=Unsettled, ~dynamics=ed.dynamics, ed)
  |> effects(~dynamics=ed.dynamics, ed);

let resolve = (ed: editor, z: Haz3lcore.Zipper.t): Haz3lcore.Zipper.t =>
  Haz3lcore.ProbeFocus.resolve_pending_probe_cursor(
    ~run=Finished(ed.targets),
    ~autoprobe_mode=Off,
    ~dynamics=ed.dynamics,
    ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
    z,
  );

let focus_testable =
  testable(Sample.Focus.pp, (a, b) => Sample.Focus.equal(a, b));

let shows = (ed, z, row, expected) =>
  check(string, sprintf("row %d shows", row), expected, shown(ed, z, row));

/* rows: 0 row, 1 n, 2 n == 1, 3 "one", 4 "other", 5 inner map, 6 outer map */
let nested_map = {|map([[1, 2], [3, 4]], fun row ->
  map(row, fun n ->
    if n == 1
    then "one"
    else "other"
  )
)|};

/* rows: 0 minutes, 1 minutes > 60, 2 then, 3 else, 5 times, 6 t,
 * 7 format(t), 8 the map call (its closing paren on its own line, as after
 * pressing Return before it), 10 schedule call */
let timer = {|let format(minutes: Int): String =
  if minutes > 60
  then string_of_int(minutes / 60) ++ "h"
  else string_of_int(minutes) ++ "m"
in
let schedule(times: [Int]): [String] =
  map(times, fun t ->
    format(t)
  )
in
schedule([20, 60, 100])|};

/* rows: 0 x, 1 x > 100, 2 100, 3 x < 0, 4 0, 5 x, 7 to 9 the calls */
let clamp = {|let clamp(x: Int): Int =
  if x > 100
  then 100
  else if x < 0
  then 0
  else x
in
clamp(150);
clamp(-45);
clamp(92)|};

/* clamp's lines on rows 0 to 5, as above; no call reaches row 4 */
let clamp_no_negative = {|let clamp(x: Int): Int =
  if x > 100
  then 100
  else if x < 0
  then 0
  else x
in
clamp(150);
clamp(92)|};

/* A nested map, n * 10. rows: 0 row, 1 n, 2 n * 10, 3 inner map, 4 outer
 * map. map is a recursive library function, so the path runs through map
 * frames for both maps and each iteration: at 40 it reads map ❯ map ❯ λ ❯
 * map ❯ map ❯ λ (focus bar indices 0 to 5). */
let nested_map_times_ten = {|map([[1, 2], [3, 4]], fun row ->
  map(row, fun n ->
    n * 10
  )
)|};

/* rows: 0 x, 1 case x (its scrutinee), 2 1, 3 x * fact(x - 1), 4 the case,
 * 6 fact(5). x's samples: 5, 4, 3, 2, 1, 0. */
let fact = {|let fact = fun x ->
  case x
  | 0 => 1
  | _ => x * fact(x - 1)
  end
in
fact(5)|};

/* The recursive call on its own line. rows: 0 x, 4 fact(x - 1), 5 x * rest,
 * 8 fact(4). The call line's samples, in evaluation order: 1, 1, 2, 6 (6 is
 * fact(4)'s call fact(3)). */
let fact_let = {|let fact = fun x ->
  case x
  | 0 => 1
  | _ =>
    let rest = fact(x - 1) in
    x * rest
  end
in
fact(4)|};

/* fact_let called on 1: fact(1) runs rows 4 and 5, fact(0) row 2 */
let fact_let_1 = {|let fact = fun x ->
  case x
  | 0 => 1
  | _ =>
    let rest = fact(x - 1) in
    x * rest
  end
in
fact(1)|};

/* rows: 0 y, 1 y * 2, 3 x, 4 g(x), 5 g(x + 1), 7 f(3), 8 f(5) */
let two_calls_in_f = {|let g(y: Int): Int =
  y * 2
in
let f(x: Int): Int =
  g(x);
  g(x + 1)
in
f(3);
f(5)|};

/* rows: 0 x, 1 x < 0, 2 "neg", 3 x == 0, 4 "zero", 5 "pos", 7 and 8 the maps */
let classify_twice = {|let classify(x) =
  if x < 0
  then "neg"
  else if x == 0
  then "zero"
  else "pos"
in
let a = map([-1, 0], classify) in
let b = map([5], classify) in
(a, b)|};

/* rows: 0 x, 1 x < 0, 2 "neg", 3 "pos", 5 first's line, 6 second's, 7 first(-1),
 * 8 second(5) */
let two_callers = {|let helper(x) =
  if x < 0
  then "neg"
  else "pos"
in
let first(a) = helper(a) in
let second(b) = helper(b) in
let r1 = first(-1) in
let r2 = second(5) in
(r1, r2)|};

/* rows: 0 x * 2, 2 double(n), 3 the map */
let two_callers_in_map = {|let double(x) = x * 2 in
map([-1, 5], fun n ->
  double(n)
)|};

/* The i-th entry of the focus bar from the outer end, without a pin. */
let on_bar = (z: Haz3lcore.Zipper.t, i: int): list(Id.t) => {
  let calls = z.refractors.sample_focus.calls;
  List.drop(calls, List.length(calls) - i - 1);
};
let bar = (z: Haz3lcore.Zipper.t, i: int): Haz3lcore.Zipper.t =>
  Haz3lcore.SampleFocusPerform.move_to(z, on_bar(z, i));

/* The page's setting of that name. */
let probe_all = ref(false);

/* A cell evaluated as on the page: calculate queues a worker request,
   which `deliver` answers as the worker would. */
let cell_calculate =
    (
      ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
      ~is_edited,
      ~statics_mode=Web.StaticsMode.Normal,
      ~queued,
      cell,
    ) =>
  Web.CellEditor.Update.calculate(
    ~settings={
      ...CoreSettings.on,
      probe_all: probe_all^,
    },
    ~autoprobe_mode,
    ~is_edited,
    ~statics_mode,
    ~queue_worker=
      Some(
        request => {
          queued := [request, ...queued^];
          Web.WorkerClient.new_request_id();
        },
      ),
    ~stitch=Fn.id,
    cell,
  );

let last_request = (~queued): WorkerProgram.prepared =>
  switch (queued^) {
  | [request, ..._] => WorkerProgram.prepare(request)
  | [] => fail("no evaluation was requested")
  };

let on_result = (action, cell: Web.CellEditor.Model.t) =>
  Web.CellEditor.Update.update(
    ~settings=Web.Settings.Model.init,
    ~mode=Editable,
    ResultAction(action),
    cell,
  ).
    model;

let deliver = (~queued, cell: Web.CellEditor.Model.t) => {
  let request = last_request(~queued);
  queued := [];
  let result: ProgramResult.t(ProgramResult.inner) =
    switch (WorkerServer.evaluate_sync(request)) {
    | Ok((result, state)) =>
      ResultOk({
        result,
        state,
      })
    | Error(e) => ResultFail(e)
    };
  on_result(UpdateResult(result), cell);
};

let cell_zipper = (cell: Web.CellEditor.Model.t) =>
  cell.editor.editor.state.zipper;

let request_waits = (msg, cell) =>
  check(
    bool,
    msg,
    true,
    Option.is_some(cell_zipper(cell).refractors.pending_probe_cursor),
  );

/* A cell under Auto Probe, driven by the actions and results that the page
   sends it. */
module Live = {
  type t = {
    queued: ref(list(WorkerServer.Request.value)),
    cell: Web.CellEditor.Model.t,
  };

  /* As the page does, a deferred refresh is waited for until it comes. */
  let refresh_waits = Web.CodeWithStatics.StaticsDebounce.force_on_next;
  let calculate =
      (
        ~autoprobe_mode=Haz3lcore.AutoProbe.All,
        ~statics_mode=Web.StaticsMode.Normal,
        ~is_edited,
        { queued, cell },
      ) => {
    switch (statics_mode) {
    | Defer => refresh_waits := true
    | Force => refresh_waits := false
    | Normal
    | Remote => ()
    };
    {
      queued,
      cell:
        cell_calculate(
          ~autoprobe_mode,
          ~is_edited,
          ~statics_mode,
          ~queued,
          cell,
        ),
    };
  };

  /* a pass in which nothing changes, or a result comes in */
  let pass = calculate(~is_edited=false);

  let finish = (~autoprobe_mode=?, { queued, cell }) =>
    calculate(
      ~autoprobe_mode?,
      ~is_edited=false,
      {
        queued,
        cell: deliver(~queued, cell),
      },
    );

  /* the worker's first `steps` steps, streamed */
  let stream = (~autoprobe_mode=?, ~steps, { queued, cell }) => {
    let request = last_request(~queued);
    let evaluation =
      Evaluator.start_yielding_evaluation(
        ~eval_info=request.eval_info_map,
        ~env=Builtins.env_init,
        request.expr,
      );
    ignore(Evaluator.run_yielding_slice(~step_budget=steps, evaluation));
    let update = Evaluator.drain_streaming_outbox(evaluation);
    calculate(
      ~autoprobe_mode?,
      ~is_edited=false,
      {
        queued,
        cell:
          cell
          |> on_result(StartStreamingEval)
          |> on_result(MergeStreamingEval(update)),
      },
    );
  };

  let time_out = (~autoprobe_mode=?, { queued, cell }) => {
    queued := [];
    calculate(
      ~autoprobe_mode?,
      ~is_edited=false,
      {
        queued,
        cell: on_result(UpdateResult(ResultFail(Timeout)), cell),
      },
    );
  };

  let act =
      (
        ~autoprobe_mode=?,
        ~statics_mode=?,
        action: Haz3lcore.Action.t,
        { queued, cell },
      ) =>
    calculate(
      ~autoprobe_mode?,
      ~statics_mode?,
      ~is_edited=Haz3lcore.Action.is_edit(action),
      {
        queued,
        cell:
          Web.CellEditor.Update.update(
            ~settings=Web.Settings.Model.init,
            ~mode=Editable,
            MainEditor(Perform(action)),
            cell,
          ).
            model,
      },
    );

  let load =
      (
        ~autoprobe_mode=?,
        ~probe_all as all=false,
        ~parse=CorpusUtil.load_at_end(~root=Exp, ~source="probe focus"),
        code: string,
      )
      : t => {
    probe_all := all;
    /* another test may have left them: no timer fires while tests run */
    Web.CodeWithStatics.StaticsDebounce.timer_id := None;
    refresh_waits := false;
    let z =
      switch (parse(code)) {
      | Some(z) => z
      | None => fail("Failed to parse: " ++ code)
      };
    calculate(
      ~autoprobe_mode?,
      ~is_edited=true,
      {
        queued: ref([]),
        cell:
          Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z)),
      },
    )
    |> finish(~autoprobe_mode?);
  };

  let point = (row, col): Util.Point.t => {
    row,
    col,
  };

  /* Select columns of a row, delete them, then type. */
  let retype = (~row, ~from, ~until, text, t) => {
    let t =
      t
      |> act(Select(PointToPoint((point(row, from), point(row, until)))))
      |> act(Destruct(Local(Left, ByChar)));
    String.to_list(text)
    |> List.fold(~init=t, ~f=(t, c) => act(Insert(String.of_char(c)), t));
  };

  let caret_to = (row, col) => act(Move(Point(point(row, col), None)));

  let editor = ({ cell, _ }): editor => {
    z: cell_zipper(cell),
    syntax: cell.editor.editor.syntax,
    info_map: cell.editor.statics.info_map,
    dynamics: Web.EvalResult.Model.dynamics(cell.result),
    targets: cell.editor.statics.targets,
  };

  /* The page's focus of a probe, which follows a click on its sample too */
  let focus_probe = (~autoprobe_mode=?, id, t) => {
    let refractors =
      Haz3lcore.ProjectorPerform.refractor_list(cell_zipper(t.cell));
    switch (List.findi(refractors, ~f=(_, id') => Id.equal(id, id'))) {
    | Some((idx, _)) =>
      act(~autoprobe_mode?, Project(Focus(idx, Probe, None)), t)
    | None => fail("no such probe")
    };
  };

  let click = (~autoprobe_mode=?, row, k, t) => {
    let ed = editor(t);
    let id = probe_on_row(ed, row);
    act(
      ~autoprobe_mode?,
      Project(
        SampleFocus(
          Capture(
            Sample.capture_of_sample(List.nth_exn(samples_of(ed, id), k)),
          ),
        ),
      ),
      t,
    )
    |> focus_probe(~autoprobe_mode?, id);
  };

  let sample = (row, k, t) => {
    let ed = editor(t);
    List.nth_exn(samples_of(ed, probe_on_row(ed, row)), k);
  };

  /* Pin the call that the k-th sample of a row was taken in */
  let pin_enclosing_call = (row, k, t) =>
    act(
      Project(SampleFocus(TogglePin(enclosing_call(sample(row, k, t))))),
      t,
    );

  /* and the call that it is the result of */
  let pin_call = (row, k, t) =>
    act(Probe(Pin(call_of(sample(row, k, t)))), t);

  let focus = (t): Sample.Focus.t =>
    cell_zipper(t.cell).refractors.sample_focus;

  let bar = (i, t) =>
    act(Project(SampleFocus(MoveTo(on_bar(cell_zipper(t.cell), i)))), t);

  /* P on the caret's line, as ProbeProj does it with the sample shown there */
  let press_p = t => {
    let ed = editor(t);
    let id =
      switch (
        Haz3lcore.ProbePerform.caret_line(
          ~syntax=ed.syntax,
          ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
          ed.z,
        )
      ) {
      | Some(id) => id
      | None => fail("no probe at the caret")
      };
    switch (snd(selection(ed, ed.z, id))) {
    | Some(sample) => act(pin_action(sample), t)
    | None => fail("the line shows no sample")
    };
  };

  let unpin = t =>
    switch (focus(t).pinned) {
    | Some(pinned) => act(Project(SampleFocus(TogglePin(pinned))), t)
    | None => fail("no pin")
    };

  let request = (t): option(Haz3lcore.Refractors.pending_probe_cursor) =>
    cell_zipper(t.cell).refractors.pending_probe_cursor;

  /* Step into the call that the k-th sample of a row is the result of */
  let step_action = (sample: Sample.t): Haz3lcore.Action.probe =>
    switch (sample.frame) {
    | Some(frame) => StepInto(enclosing_call(sample), frame)
    | None => fail("no call")
    };
  let step_into = (row, k, t) =>
    act(Probe(step_action(sample(row, k, t))), t);

  let n_samples = (row, t) => {
    let ed = editor(t);
    List.length(samples_of(ed, probe_on_row(ed, row)));
  };

  /* what each row shows */
  let shows = (t, rows: list((int, string))) =>
    List.iter(
      rows,
      ~f=((row, expected)) => {
        let ed = editor(t);
        shows(ed, ed.z, row, expected);
      },
    );

  let same_focus = (msg, expected, t) =>
    check(focus_testable, msg, focus(expected), focus(t));
};

/* rows: 1 a, 2 a * 2, 5 b, 6 b * 3, 8 r, 9 s */
let two_functions = "let f(x) =\nlet a = x + 1 in\na * 2\nin\nlet g(y) =\nlet b = y + 10 in\nb * 3\nin\nlet r = f(5) in\nlet s = g(1) in\nr + s";

/* A cell where Auto Probe follows the caret. */
module At_caret = {
  let mode = Haz3lcore.AutoProbe.Caret;
  /* what follows leaves the runs that wait in t alone */
  let from = (t: Live.t): Live.t => {
    ...t,
    queued: ref(t.queued^),
  };
  let act = (action, t) => Live.act(~autoprobe_mode=mode, action, from(t));
  let finish = t => Live.finish(~autoprobe_mode=mode, from(t));
  let move = (row, col) => act(Move(Point(Live.point(row, col), None)));
  /* the caret in f, on the first of its lines */
  let in_f = (~row=1, code) => Live.load(code) |> move(row, 5) |> finish;
  /* or unpin */
  let pin = call => act(Project(SampleFocus(TogglePin(call))));
  let retype = (~row, ~from, ~until, text, t) => {
    let point = Live.point;
    let t =
      t
      |> act(Select(PointToPoint((point(row, from), point(row, until)))))
      |> act(Destruct(Local(Left, ByChar)));
    String.to_list(text)
    |> List.fold(~init=t, ~f=(t, c) => act(Insert(String.of_char(c)), t));
  };
  let has_pin = (msg, call, t) =>
    check(
      option(list(testable(Id.pp, Id.equal))),
      msg,
      call,
      Live.focus(t).pinned,
    );
};

/* `f(1)` run once, then edited to `f(1) + f(2)` with a focus request on
   its probe, as adding or focusing one leaves it. */
let run_then_edit = (~queued) => {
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
  let edited =
    switch (
      Haz3lcore.Parser.to_zipper(
        ~root=Exp,
        ~zipper_init=cell_zipper(cell),
        " + f(2)",
      )
    ) {
    | Some(z) =>
      Haz3lcore.SampleFocusPerform.set_pending_probe(
        ~kind=Explicit,
        [probe_id],
        z,
      )
    | None => fail("Failed to edit")
    };
  /* the edit keeps the cell's statics, as typing does until they refresh */
  let editor = cell.editor;
  let cell = {
    ...cell,
    editor: {
      ...editor,
      editor: {
        ...editor.editor,
        state: {
          ...editor.editor.state,
          zipper: edited,
        },
      },
    },
  };
  (probe_id, cell);
};

/* After the re-run's result arrives, the request resolves on it. */
let resolves_on_rerun = (~queued, probe_id, cell) => {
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
    List.length(
      Id.Map.find(Web.EvalResult.Model.dynamics(cell.result), probe_id)
      |> Option.value(~default=[]),
    ),
  );
};

/* Probes on a labeled entry go to its value; rows: 0 x, 1 the record */
module Entry = {
  let off = Haz3lcore.AutoProbe.Off;
  let act = Live.act(~autoprobe_mode=off);
  let finish = Live.finish(~autoprobe_mode=off);
  let manual = (t: Live.t): Id.t =>
    switch (Haz3lcore.SampleFocusPerform.probes(cell_zipper(t.cell))) {
    | [id] => id
    | ids => fail(sprintf("expected one probe, found %d", List.length(ids)))
    };
  let line_of = (t: Live.t, id): Shown.line => {
    let ed = Live.editor(t);
    line(ed, ed.z, id);
  };
  let showing = (t: Live.t): string => {
    let { samples, index, _ }: Shown.line = line_of(t, manual(t));
    switch (index) {
    | Some(i) =>
      Test_Evaluator_Probes.format_sample_value(
        List.nth_exn(samples, i).value,
      )
    | None => "none of " ++ string_of_int(List.length(samples))
    };
  };
  let load = Live.load(~autoprobe_mode=off);
  /* `(p==x, ..)` with a probe on the comparison, whose k-th sample was clicked */
  let compared = {|let f = fun x ->
  (^^probe(p==g(x)), 2)
in
(f(1), f(3))|};
  let program = "let g = fun y -> y * 10 in let p = 10 in\n" ++ compared;
  let click = (k, t) => {
    let id = manual(t);
    let sample = List.nth_exn(samples_of(Live.editor(t), id), k);
    act(
      Project(SampleFocus(Capture(Sample.capture_of_sample(sample)))),
      t,
    );
  };
  let sample = (k, t) =>
    List.nth_exn(samples_of(Live.editor(t), manual(t)), k);
  /* delete the second `=`, so that `p` is a label */
  let to_entry = t =>
    t
    |> act(Move(Point(Live.point(2, 6), None)))
    |> act(Destruct(Local(Left, ByChar)));
};

/* Stream the run under way slice by slice, as the worker does, and then finish
 * it. After each slice the pin and the focus have to be as they were before.
 * `unreached` counts the slices with samples but none yet of the pinned call:
 * a run that ended there would drop the pin. */
let replay = (t: Live.t): (Live.t, int) => {
  let request = last_request(~queued=t.queued);
  let update = (action, t: Live.t) =>
    Live.pass({
      ...t,
      cell: on_result(action, t.cell),
    });
  let rec go = (evaluation, t: Live.t, unreached) =>
    switch (Evaluator.run_yielding_slice(~step_budget=200, evaluation)) {
    | EvaluationCompleted(_) => (t, unreached)
    | EvaluationYielded(evaluation) =>
      let streamed =
        update(
          MergeStreamingEval(Evaluator.drain_streaming_outbox(evaluation)),
          t,
        );
      Live.same_focus("a slice leaves the focus and the pin", t, streamed);
      let { dynamics, _ } = Live.editor(streamed);
      let is_unreached =
        !Id.Map.is_empty(dynamics)
        && !Shown.of_run(Live.focus(streamed), dynamics).has_pinned_call;
      go(evaluation, streamed, unreached + Bool.to_int(is_unreached));
    };
  let (streamed, unreached) =
    go(
      Evaluator.start_yielding_evaluation(
        ~eval_info=request.eval_info_map,
        ~env=Builtins.env_init,
        request.expr,
      ),
      update(StartStreamingEval, t),
      0,
    );
  (Live.finish(streamed), unreached);
};

/* Start from real sample stacks. The editor decides which frames to
   request, and the bar itself decides which names and jumps to show. */
let frame_answers = () => {
  open Haz3lcore;
  let ed = load(nested_map_times_ten);
  Test_WorkerServer.Loop.with_worker((~send, ~take_posted) =>
    List.iteri(
      [0, 1, 2, 3],
      ~f=(i, k) => {
        let z = click(ed, ed.z, 2, k);
        let editor = Editor.Model.mk(~root=Exp, z);
        let editor = {
          ...editor,
          syntax: {
            ...ed.syntax,
            sources: {
              ...ed.syntax.sources,
              dynamics: ed.dynamics,
            },
          },
        };
        let frames = Editor.Model.shown(editor).bar;
        check(bool, "focused frames", true, !List.is_empty(frames));
        let request_id = i + 1;
        let input: WorkerProgram.input(Segment.t) = {
          program: Pieces(MakeTerm.semantic_source(z), Exp),
          settings: CoreSettings.on,
          ana: None,
          question:
            Some({
              ...PageReply.question(editor),
              check_only: true,
            }),
          probe_ids: CachedStatics.probe_ids_of_zipper(z),
          focus: WorkerProgram.focus(z.refractors.sample_focus.pinned),
        };
        send({
          request_id,
          batch: [
            (
              "",
              {
                input,
                previous: None,
                prev: IncrEval.empty,
              },
            ),
          ],
        });
        ignore(Test_WorkerServer.Loop.drain());
        let reply =
          List.find_map_exn(
            take_posted(), ~f=(m: WorkerServer.ServerMessage.t) =>
            switch (m) {
            | Checked({ reply, _ }) => reply
            | _ => None
            }
          );
        let remote =
          PageStatics.of_cache(
            PageReply.receive(
              ~request_id,
              reply,
              {
                ...CachedStatics.empty,
                requested: request_id,
                revision: 0,
              },
            ),
          );
        let labels = info_map =>
          List.map(frames, ~f=(frame: CallStack.frame) =>
            Web.SampleFocusBar.get_fn_info(~info_map, frame.id)
          );
        check(
          bool,
          "frame labels and jumps",
          true,
          Poly.equal(labels(statics_of(ed)), labels(remote)),
        );
      },
    )
  );
};
/* What the page does to a probe on a row, one step at a time. */
[@deriving show({ with_path: false })]
type step =
  /* The projector's pointerdown sends Focus; then a click on a type probe's
     arrow sends its new model, and one on a value the sample. */
  | Click(int)
  /* Pin the selected call, or unpin it. */
  | Pin
  /* Turn a value probe into a type probe, or the reverse. */
  | Switch(int)
  | Type_space;

/* A program with at most one probe a row: a value or type probe where [kinds]
 * says, and with [auto] a value probe of autoprobe on each row it leaves. */
[@deriving show({ with_path: false })]
type probed = {
  code: string,
  kinds: list((int, Haz3lcore.ProjectorCore.Kind.t)),
  auto: bool,
  steps: list(step),
};

/* Take the steps, and check after each that only value probes choose the
 * selected call:
 * - a click on a type probe leaves the sample focus as it was,
 * - a click on a value probe with samples selects a call of that probe,
 * - no step moves the focus to a sample of another kind of probe,
 * - without a value probe nothing is selected,
 * - a selected call shows at a value probe, if one has samples and no pin
 *   holds the call. */
let only_value_probes_select = (ed: editor, { kinds, auto, steps, _ }) => {
  open Haz3lcore;
  let settings = {
    ...CoreSettings.on,
    assist: false,
  };
  let statics = {
    ...CachedStatics.empty,
    info_map: ed.info_map,
  };
  let focus_of = (m: Editor.Model.t) =>
    m.state.zipper.refractors.sample_focus;
  let kind_at = (m: Editor.Model.t, id) =>
    ProbePerform.refractor_kind(id, m.state.zipper);
  let calculate = (~is_edited=false, m: Editor.Model.t) => {
    let targets = CachedStatics.probe_ids_of_zipper(m.state.zipper);
    let dynamics = Id.Map.filter_keys(ed.dynamics, ~f=Id.Map.mem(targets));
    Editor.Update.calculate(
      ~settings,
      ~autoprobe_mode=Off,
      ~is_edited,
      ~run=Finished(ed.targets),
      statics,
      dynamics,
      m,
    );
  };
  let act = (~is_edited=false, m: Editor.Model.t, a: Action.t) =>
    switch (Editor.Update.update(~settings, a, statics, ed.dynamics, m)) {
    | Ok(m) => calculate(~is_edited, m)
    | Error(e) => failf("%s", Action.Failure.show(e))
    };
  let with_zipper = (m: Editor.Model.t, f) =>
    calculate({
      ...m,
      state: {
        ...m.state,
        zipper: f(m.state.zipper),
      },
    });
  let click = (m: Editor.Model.t, id, kind: ProjectorCore.Kind.t) => {
    let idx =
      ProjectorPerform.refractor_list(m.state.zipper)
      |> List.findi(~f=(_, id') => Id.equal(id, id'))
      |> Option.value_exn
      |> fst;
    let before = focus_of(m);
    let m = act(m, Project(Focus(idx, kind, None)));
    /* A pin can leave samples from another call off the line.
       Click only a sample that is actually offered. */
    switch (kind, line(ed, m.state.zipper, id).samples) {
    | (Statics, _) =>
      let m = act(m, Project(SetModel(idx, kind, "Dynamic", None)));
      if (!Sample.Focus.equal(before, focus_of(m))) {
        fail("a click on a type probe changed the sample focus");
      };
      m;
    | (_, []) => m
    | (_, [first, ..._]) =>
      switch (focus_of(m).probe) {
      /* Among autoprobe's probes, Focus alone may take one around this. */
      | Some(probe_id) when auto || Id.equal(probe_id, id) => ()
      | _ => fail("a click on a value probe selected no call of it")
      };
      act(
        m,
        Project(SampleFocus(Capture(Sample.capture_of_sample(first)))),
      );
    };
  };
  let take = (m: Editor.Model.t, step) => {
    let toggle = (toggle, id) =>
      with_zipper(
        m,
        ProbePerform.changing_probes(
          ~syntax=m.syntax,
          ~info_map=statics_of(ed),
          toggle(~syntax=m.syntax, id, statics_of(ed)),
        ),
      );
    switch (step) {
    | Click(row) =>
      let id = probe_on_row(ed, row);
      switch (kind_at(m, id)) {
      | Some(kind) => click(m, id, kind)
      | None => m
      };
    | Pin =>
      switch (focus_of(m).calls) {
      | [] => m
      | stack => act(m, Project(SampleFocus(TogglePin(stack))))
      }
    | Switch(row) =>
      let id = probe_on_row(ed, row);
      switch (kind_at(m, id)) {
      | Some(Statics) =>
        toggle(
          (~syntax, id, info_map) =>
            ProbePerform.toggle_manual(~syntax, id, ~info_map),
          id,
        )
      | Some(_) =>
        toggle(
          (~syntax as _, id, info_map) =>
            ProbePerform.toggle_statics(id, info_map),
          id,
        )
      | None => m
      };
    | Type_space => act(~is_edited=true, m, Insert(" "))
    };
  };
  let start = {
    let z =
      List.fold(kinds, ~init=ed.z, ~f=(z, (row, kind)) =>
        Zipper.add_manual(probe_on_row(ed, row), kind, z)
      );
    let z =
      auto
        ? z
        : Zipper.update_refractors(z, r =>
            {
              ...r,
              multis: Refractors.init.multis,
            }
          );
    calculate(Editor.Model.mk(z, ~root=Exp));
  };
  List.fold(
    steps,
    ~init=start,
    ~f=(m, step) => {
      let before = focus_of(m);
      let m = take(m, step);
      let after = focus_of(m);
      switch (after.probe) {
      | Some(probe_id)
          when
            !Option.equal(Id.equal, before.probe, after.probe)
            && !
                 Poly.equal(
                   kind_at(m, probe_id),
                   Some(ProjectorCore.Kind.Probe),
                 ) =>
        failf("%s selected a call no value probe shows", show_step(step))
      | _ => ()
      };
      let value_probes =
        Refractors.focus_probe_ids(m.state.zipper.refractors);
      /* [index] says the line shows a sample. [has_focus] would
         require it still to be the very line the user clicked, even
         when that line has become a type display. */
      let shown =
        Shown.of_run(
          after,
          Id.Map.filter_keys(ed.dynamics, ~f=id =>
            List.mem(value_probes, id, ~equal=Id.equal)
          ),
        );
      if (!List.is_empty(after.calls)
          && Option.is_none(after.pinned)
          && List.exists(value_probes, ~f=id =>
               !List.is_empty(samples_of(ed, id))
             )
          && !
               List.exists(value_probes, ~f=id =>
                 Option.exists(Shown.line(id, shown), ~f=l =>
                   Option.is_some(l.index)
                 )
               )) {
        failf("%s left a call that no value probe shows", show_step(step));
      };
      let has_value_probe =
        !Id.Map.is_empty(m.state.zipper.refractors.multis.ids)
        || List.exists(m.state.zipper.refractors.manuals, ~f=((_, entry)) =>
             Poly.equal(entry.kind, ProjectorCore.Kind.Probe)
           );
      if (!has_value_probe && !Sample.Focus.equal(after, Sample.Focus.init)) {
        failf(
          "%s left a call selected without a value probe",
          show_step(step),
        );
      };
      m;
    },
  )
  |> ignore;
};

let calls = "let f =\nfun n ->\nn\nin\nf(1)\n+ f(2)";

/* The programs of the law, each with its number of rows and evaluated once. */
let law_programs =
  lazy(
    [
      (calls, [1, 2, 4, 5]),
      (clamp, [0, 1, 2, 3, 4, 5, 7, 8, 9]),
      (
        "let f(x) =\nx + 1 in\nlet g(y) =\nf(y) * 2 in\ng(1);\ng(f(3))",
        [0, 1, 2, 3, 4, 5],
      ),
    ]
    |> List.map(~f=((code, rows)) => (code, (rows, load(code))))
  );
let loaded = code =>
  List.Assoc.find_exn(Lazy.force(law_programs), code, ~equal=String.equal);

let arb_probed = {
  open QCheck.Gen;
  let gen = {
    let* (code, (rows, _)) = oneof_list(Lazy.force(law_programs));
    let row = oneof_list(rows);
    let* kinds =
      List.map(rows, ~f=row =>
        oneof_weighted([
          (1, return([])),
          (2, return([(row, Haz3lcore.ProjectorCore.Kind.Statics)])),
          (1, return([(row, Haz3lcore.ProjectorCore.Kind.Probe)])),
        ])
      )
      |> flatten_list
      |> map(List.concat);
    let+ auto = oneof_weighted([(3, return(false)), (1, return(true))])
    and+ steps =
      list_size(
        int_range(1, 8),
        oneof_weighted([
          (5, map(r => Click(r), row)),
          (1, return(Pin)),
          (2, map(r => Switch(r), row)),
          (1, return(Type_space)),
        ]),
      );
    {
      code,
      kinds,
      auto,
      steps,
    };
  };
  let shrink = p =>
    QCheck.Iter.map(
      steps =>
        {
          ...p,
          steps,
        },
      QCheck.Shrink.list(p.steps),
    );
  QCheck.make(~print=show_probed, ~shrink, gen);
};

/* A type probe and a value probe cannot both own one automatic sample. */
let shadowed_auto_probe = () => {
  open Haz3lcore;
  let ed = load("1");
  let id = probe_on_row(ed, 0);
  let choose = (z: Zipper.t) =>
    List.length(Refractors.focus_probe_ids(z.refractors));
  check(int, "one auto probe", 1, choose(ed.z));
  check(
    int,
    "replaced with a type",
    0,
    choose(Zipper.add_manual(id, Statics, ed.z)),
  );
  check(
    int,
    "replaced with a value",
    1,
    choose(Zipper.add_manual(id, Probe, ed.z)),
  );
};

/* Replacing an auto probe with a type probe must not let the next
   click on that type choose another call. */
let switched_type = () => {
  let code = "let f(x) =\nx + 1 in\nlet g(y) =\nf(y) * 2 in\ng(1);\ng(f(3))";
  only_value_probes_select(
    snd(loaded(code)),
    {
      code,
      kinds: [(0, Statics), (3, Statics), (4, Probe), (5, Probe)],
      auto: true,
      steps: [Click(1), Switch(1), Click(1)],
    },
  );
};

let only_value_probes_select_law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=400,
    "only value probes choose the selected call",
    arb_probed,
    probed => {
      only_value_probes_select(snd(loaded(probed.code)), probed);
      true;
    },
  );

/* There are n + 1 calls to f and one to g. Looking for one pin
   halfway down f must not compare its entire stack at each call. */
let check_pin_work = (n, ()) => {
  let code =
    Printf.sprintf(
      "let f(n) =\nif n <= 0 then 0 else f(n - 1)\nin\nlet g(y) =\nlet b = y + 10 in\nb * 3\nin\nlet r = f(%d) in\nlet s = g(1) in\nr + s",
      n,
    );
  let t = At_caret.in_f(~row=1, code);
  let samples =
    samples_of(Live.editor(t), probe_on_row(Live.editor(t), 1));
  let deep = enclosing_call(List.nth_exn(samples, n / 2));
  let in_g = t |> At_caret.pin(deep) |> At_caret.move(4, 5);
  let before = EvaluatorState.pin_comparisons^;
  let in_g = At_caret.finish(in_g);
  let comparisons = EvaluatorState.pin_comparisons^ - before;
  At_caret.has_pin("deep recursion pinned in g", Some(deep), in_g);
  check(
    bool,
    Printf.sprintf(
      "%d comparisons for %d frames in %d calls",
      comparisons,
      List.length(deep),
      n + 2,
    ),
    true,
    comparisons >= List.length(deep) && comparisons <= n + 2,
  );
};

let tests = (
  "Evaluator.ProbeFocus",
  [
    test_case("worker answers for the focused sample", `Slow, frame_answers),
    test_case(
      "Nested map: focusing the outer map's result keeps the selected iteration",
      `Quick,
      () => {
        let ed = load(nested_map_times_ten);
        /* click 10, press Right twice: 30, in the row [3, 4] */
        let z = click(ed, click(ed, ed.z, 2, 0), 2, 2);
        shows(ed, z, 2, "30");
        shows(ed, z, 1, "3");
        shows(ed, z, 0, "[3, 4]");
        /* the outer result: the focus moves to the top level, and the
           calls below stay on the path (map's own recursion does not cut
           it: map has no probed lines) */
        let z' = click(ed, z, 4, 0);
        check(
          int,
          "the path is kept",
          List.length(z.refractors.sample_focus.calls),
          List.length(z'.refractors.sample_focus.calls),
        );
        shows(ed, z', 2, "30");
        shows(ed, z', 1, "3");
        shows(ed, z', 0, "[3, 4]");
      },
    ),
    test_case(
      "Nested map: moving up the path from 40 keeps 40",
      `Quick,
      () => {
        let ed = load(nested_map_times_ten);
        let z = click(ed, ed.z, 2, 3);
        shows(ed, z, 2, "40");
        shows(ed, z, 1, "4");
        let keeps_40 = (what, z') => {
          check(string, what ++ ": n * 10", "40", shown(ed, z', 2));
          check(string, what ++ ": n", "4", shown(ed, z', 1));
          check(string, what ++ ": row", "[3, 4]", shown(ed, z', 0));
        };
        /* the row line's sample [3, 4] */
        keeps_40("row clicked", click(ed, z, 0, 1));
        /* the inner map's result [30, 40] */
        keeps_40("inner result clicked", click(ed, z, 3, 1));
        /* the focus bar's outer λ (map ❯ map ❯ λ) */
        keeps_40("bar's outer λ", bar(z, 2));
        /* and the top level */
        keeps_40("bar's top level", bar(z, -1));
      },
    ),
    test_case(
      "Recursion: the focus bar moves every line of the function, the clicked one too",
      `Quick,
      () => {
        let ed = load(fact);
        /* click x's 5, press Right twice: fact(3) */
        let z = click(ed, click(ed, ed.z, 0, 0), 0, 2);
        shows(ed, z, 0, "3");
        shows(ed, z, 1, "3");
        shows(ed, z, 4, "6");
        /* the bar's outermost fact: fact(5) on every line, x included */
        let z = bar(z, 0);
        shows(ed, z, 0, "5");
        shows(ed, z, 1, "5");
        shows(ed, z, 3, "120");
        shows(ed, z, 4, "120");
        /* click case x's 5, then the bar's third fact: fact(3) on every
           line, case x included */
        let z = click(ed, z, 1, 0);
        shows(ed, z, 1, "5");
        let z = bar(z, 2);
        shows(ed, z, 1, "3");
        shows(ed, z, 0, "3");
        shows(ed, z, 3, "6");
        shows(ed, z, 4, "6");
      },
    ),
    test_case(
      "Recursion: clicking the call's result shows that call, not a deeper one",
      `Quick,
      () => {
        let ed = load(fact);
        let z = click(ed, click(ed, ed.z, 0, 0), 0, 2);
        shows(ed, z, 0, "3");
        /* fact(5)'s result where it is called */
        let z = click(ed, z, 6, 0);
        shows(ed, z, 6, "120");
        shows(ed, z, 0, "5");
        shows(ed, z, 1, "5");
        shows(ed, z, 4, "120");
        shows(ed, z, 2, "⊖");
        /* the deeper calls stay on the bar (as ghosts): its third fact
           entry goes back down to fact(3) */
        let z = bar(z, 2);
        shows(ed, z, 0, "3");
        shows(ed, z, 4, "6");
      },
    ),
    test_case(
      "Recursion: clicking the recursive call's line keeps the call you are in",
      `Quick,
      () => {
        let ed = load(fact_let);
        /* click x's 4, press Right twice (fact(2)), then the bar's
           outermost fact: fact(4) */
        let z = bar(click(ed, click(ed, ed.z, 0, 0), 0, 2), 0);
        shows(ed, z, 0, "4");
        shows(ed, z, 4, "6");
        /* the call line's 6, fact(4)'s call fact(3): the line keeps the
           clicked sample, and the function's lines stay on fact(4) */
        let z = click(ed, z, 4, 3);
        shows(ed, z, 4, "6");
        shows(ed, z, 0, "4");
        shows(ed, z, 5, "24");
      },
    ),
    test_case(
      "Recursion: clicking the recursive call's line shows no line of the deeper call",
      `Quick,
      () => {
        let ed = load(fact_let);
        /* x's 1: fact(1), which takes the _ branch */
        let z = click(ed, ed.z, 0, 3);
        shows(ed, z, 2, "⊖");
        /* the call line's 1, fact(1)'s call fact(0): fact's lines stay on
           fact(1), so the 0 branch, which only fact(0) runs, shows ⊖ */
        let z = click(ed, z, 4, 0);
        shows(ed, z, 4, "1");
        shows(ed, z, 0, "1");
        shows(ed, z, 5, "1");
        shows(ed, z, 2, "⊖");
      },
    ),
    test_case(
      "Recursion: clicking the outer call shows one call of the function, probed lines disjoint",
      `Quick,
      () => {
      /* fact(1)'s lines (rows 4 and 5, or none) and fact(0)'s (row 2)
         do not overlap */
      List.iter(
        ~f=
          unprobed_rows => {
            let ed = load(~unprobed_rows, fact_let_1);
            let z = click(ed, ed.z, 8, 0);
            shows(ed, z, 8, "1");
            shows(ed, z, 2, "⊖");
            if (!List.mem(unprobed_rows, 5, ~equal=Int.equal)) {
              shows(ed, z, 5, "1");
            };
          },
        [[0, 1, 6], [0, 1, 4, 5, 6]],
      )
    }),
    test_case(
      "Editing a line that shows a sample leaves an enclosing-call focus alone",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* Focus the [1, 2] row's call: no n is chosen, so the lines below
           show its first inner call, n = 1, together; the else branch did
           not run there. */
        let z = click(ed, ed.z, 0, 0);
        shows(ed, z, 1, "1");
        shows(ed, z, 3, "\"one\"");
        shows(ed, z, 4, "⊖");
        let z' = edit_on_row(ed, z, 3);
        check(
          focus_testable,
          "focus unchanged",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        shows(ed, z', 1, "1");
        shows(ed, z', 3, "\"one\"");
        check(
          bool,
          "request resolved",
          true,
          Option.is_none(z'.refractors.pending_probe_cursor),
        );
      },
    ),
    test_case(
      "Editing a line that shows ⊖ moves the focus to the first call reaching it",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* Focus the n = 1 call, which never reaches the else branch. */
        let z = click(ed, ed.z, 1, 0);
        shows(ed, z, 4, "⊖");
        let z' = edit_on_row(ed, z, 4);
        shows(ed, z', 4, "\"other\"");
        shows(ed, z', 1, "2");
        shows(ed, z', 3, "⊖");
      },
    ),
    test_case(
      "An edit's request waits for the dynamics after the edit",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* Focus the n = 1 call, which never reaches the else branch. */
        let z = click(ed, ed.z, 1, 0);
        shows(ed, z, 4, "⊖");
        /* Before the edit the else line ran under n = 1 too: there its
           probe has a sample at the n = 1 call (then line's, relabelled). */
        let id3 = probe_on_row(ed, 3);
        let id4 = probe_on_row(ed, 4);
        let stale =
          Id.Map.set(
            ed.dynamics,
            ~key=id4,
            ~data=
              List.map(samples_of(ed, id3), ~f=(s: Sample.t) =>
                {
                  ...s,
                  syntax_id: id4,
                }
              ),
          );
        /* the edit's pass leaves the request for the next one */
        let z' =
          caret_on_row(ed, z, 4)
          |> mark_edited
          |> effects(~run=Unsettled, ~dynamics=stale, ed);
        check(
          focus_testable,
          "focus unchanged",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        check(
          bool,
          "request pending",
          true,
          Option.is_some(z'.refractors.pending_probe_cursor),
        );
        /* after the edit the else line shows ⊖: the focus moves to n = 2 */
        let z' = effects(~dynamics=ed.dynamics, ed, z');
        shows(ed, z', 4, "\"other\"");
        shows(ed, z', 1, "2");
      },
    ),
    test_case(
      "With no focus yet, an automatic request sets one",
      `Quick,
      () => {
        /* Nothing selected: no line shows ⊖, but each would show its own
           first sample, and those come from different calls. */
        let ed = load(nested_map);
        let z' = edit_on_row(ed, ed.z, 4);
        check(
          bool,
          "focus set",
          true,
          Option.is_some(z'.refractors.sample_focus.probe),
        );
        /* the else line's first sample, n = 2, is now the focus */
        shows(ed, z', 1, "2");
        shows(ed, z', 3, "⊖");
      },
    ),
    test_case(
      "With a focus on the top level, an automatic request still only fills gaps",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* the whole program's sample: a focus with an empty path */
        let z = click(ed, ed.z, 6, 0);
        check(
          bool,
          "a focus is set",
          true,
          Option.is_some(z.refractors.sample_focus.probe),
        );
        shows(ed, z, 3, "\"one\"");
        let z' = edit_on_row(ed, z, 3);
        check(
          focus_testable,
          "focus unchanged",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
      },
    ),
    test_case(
      "Return before a call's closing paren keeps a selected iteration",
      `Quick,
      () => {
        /* The study's line-break case: an iteration of the map callback is
           selected, and the caret's row now holds the enclosing map call,
           whose sample lies on the focus path. */
        let ed = load(timer);
        let z = click(ed, ed.z, 6, 1);
        shows(ed, z, 6, "60");
        shows(ed, z, 7, "\"60m\"");
        let z' = edit_on_row(ed, z, 8);
        check(
          focus_testable,
          "focus unchanged (path, level and focal sample)",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        shows(ed, z', 6, "60");
      },
    ),
    test_case(
      "New autoprobe lines move the focus only into a gap",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* the new line is the then line, with the caret on it */
        let pend = (row, z) =>
          Haz3lcore.SampleFocusPerform.set_pending_probe(
            ~kind=Fill_gap,
            [probe_on_row(ed, row)],
            caret_on_row(ed, z, row),
          );
        let z = click(ed, ed.z, 0, 0);
        /* the then line shows "one" under the [1, 2] row: nothing moves */
        let z' = resolve(ed, pend(3, z));
        check(
          focus_testable,
          "aligned: focus unchanged",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        /* under the [3, 4] row it shows ⊖: the focus moves to n = 1 */
        let z = click(ed, ed.z, 0, 1);
        shows(ed, z, 3, "⊖");
        let z' = resolve(ed, pend(3, z));
        shows(ed, z', 3, "\"one\"");
        shows(ed, z', 1, "1");
      },
    ),
    test_case(
      "Explicit requests capture even when the probe shows a sample",
      `Quick,
      () => {
        let ed = load(two_calls_in_f);
        /* Focus f(3)'s x: g(x + 1) on row 5 already shows 8, while g's
           lines show f(3)'s first call, g(3). */
        let z = click(ed, ed.z, 3, 0);
        shows(ed, z, 5, "8");
        shows(ed, z, 0, "3");
        let z_gap =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Fill_gap,
              [probe_on_row(ed, 5)],
              z,
            ),
          );
        check(
          focus_testable,
          "Fill_gap leaves focus unchanged",
          z.refractors.sample_focus,
          z_gap.refractors.sample_focus,
        );
        let z' =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Explicit,
              [probe_on_row(ed, 5)],
              z,
            ),
          );
        /* Explicit captures row 5's sample (g(4)) and moves g's lines to it. */
        check(
          focus_testable,
          "focus moves to the requested line's sample",
          click(ed, ed.z, 5, 0).refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        shows(ed, z', 0, "4");
        shows(ed, z', 1, "8");
      },
    ),
    test_case(
      "Explicit requests capture a probe showing ⊖",
      `Quick,
      () => {
        let ed = load(nested_map);
        let z = caret_on_row(ed, click(ed, ed.z, 0, 0), 4);
        shows(ed, z, 4, "⊖");
        let z' =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Explicit,
              [probe_on_row(ed, 4)],
              z,
            ),
          );
        /* the else line's sample is captured: the focus narrows to n = 2 */
        shows(ed, z', 1, "2");
        shows(ed, z', 3, "⊖");
      },
    ),
    test_case(
      "Showing a hidden autoprobe line again captures, as adding a probe does",
      `Quick,
      () => {
        let ed = load(nested_map);
        let id = probe_on_row(ed, 4);
        let toggle = z =>
          Haz3lcore.ProbePerform.toggle_probe(
            ~syntax=ed.syntax,
            id,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
            z,
          );
        /* the calculate after each action rebuilds the autoprobe lines */
        let recalc =
          Haz3lcore.ProbePerform.add_ids_from_multi_term(
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
          );
        /* Cmd+E on the else line hides it; again shows it */
        let z = click(ed, ed.z, 0, 0) |> toggle |> recalc |> toggle |> recalc;
        check(
          bool,
          "explicit request for the line",
          true,
          switch (z.refractors.pending_probe_cursor) {
          | Some({ ids, kind: Explicit }) =>
            List.mem(ids, id, ~equal=Id.equal)
          | _ => false
          },
        );
        shows(ed, resolve(ed, z), 1, "2");
      },
    ),
    test_case(
      "An automatic request never replaces a pending explicit one",
      `Quick,
      () => {
        let ed = load(nested_map);
        let id3 = probe_on_row(ed, 3);
        let id4 = probe_on_row(ed, 4);
        let z =
          ed.z
          |> Haz3lcore.SampleFocusPerform.set_pending_probe(
               ~kind=Explicit,
               [id3],
             )
          |> Haz3lcore.SampleFocusPerform.set_pending_probe(
               ~kind=Fill_gap,
               [id4],
             );
        check(
          bool,
          "explicit request kept",
          true,
          Option.equal(
            Haz3lcore.Refractors.equal_pending_probe_cursor,
            z.refractors.pending_probe_cursor,
            Some({
              ids: [id3],
              kind: Explicit,
            }),
          ),
        );
      },
    ),
    test_case(
      "A request asks for its own lines, not for the one the caret is on",
      `Quick,
      () => {
        let ed = load(nested_map);
        /* [1, 2] row focused, caret on the n line (which shows a sample),
           explicit request for the else line */
        let z = caret_on_row(ed, click(ed, ed.z, 0, 0), 1);
        let z' =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Explicit,
              [probe_on_row(ed, 4)],
              z,
            ),
          );
        /* the else line is captured (n = 2), not the caret's n line */
        shows(ed, z', 1, "2");
        shows(ed, z', 4, "\"other\"");
        shows(ed, z', 3, "⊖");
      },
    ),
    test_case(
      "Pin enclosing call pins the whole call, probed or not", `Quick, () => {
      /* With the calls probed, the pin's span is clamp(150)'s own sample;
         without, it filters by stack. */
      List.iter(
        ~f=
          unprobed_rows => {
            let ed = load(~unprobed_rows, clamp);
            /* P on the x > 100 sample of clamp(150) */
            let z = click(ed, ed.z, 1, 0);
            let pin =
              enclosing_call(
                List.hd_exn(samples_of(ed, probe_on_row(ed, 1))),
              );
            let z = Haz3lcore.SampleFocusPerform.toggle_pin_call(z, pin);
            shows(ed, z, 1, "true");
            shows(ed, z, 2, "100");
            /* lines only the other calls reach are hidden by the pin */
            shows(ed, z, 3, "⍟");
            shows(ed, z, 5, "⍟");
          },
        [[], [7, 8, 9]],
      )
    }),
    test_case(
      "A dropped pin (sample gone or probe removed) leaves other probes unfiltered; removing another probe keeps the pin",
      `Quick,
      () => {
        let ed = load(clamp);
        let call1_id = probe_on_row(ed, 7);
        let call3_id = probe_on_row(ed, 9);
        let call1_sample = List.hd_exn(samples_of(ed, call1_id));
        /* Pin clamp(150) via Probe(Pin), promoting its probe to manual. */
        let z_pinned =
          Haz3lcore.ProbePerform.go(
            ~syntax=ed.syntax,
            ~statics=statics_of(ed),
            Pin(call_of(call1_sample)),
            click(ed, ed.z, 7, 0),
          );
        shows(ed, z_pinned, 8, "⍟");
        shows(ed, z_pinned, 3, "⍟");
        /* Case 1: drop_dead_pin when the pinned call's samples are gone. */
        let without_call1 =
          Id.Map.map(ed.dynamics, ~f=samples =>
            List.filter(samples, ~f=(s: Sample.t) =>
              !Id.equal(s.syntax_id, call1_id)
              && !
                   List.exists(s.call_stack, ~f=(f: CallStack.frame) =>
                     Id.equal(f.id, call1_id)
                   )
            )
          );
        let z_dropped =
          Haz3lcore.ProbeFocus.drop_dead_pin(
            ~dynamics=without_call1,
            z_pinned,
          );
        check(
          bool,
          "drop_dead_pin clears the pin",
          true,
          Option.is_none(z_dropped.refractors.sample_focus.pinned),
        );
        /* Other probes are no longer filtered by the dropped pin. */
        check(
          int,
          "clamp body probe has all 3 samples unfiltered",
          3,
          fst(selection(ed, z_dropped, probe_on_row(ed, 0))) |> List.length,
        );
        shows(ed, z_dropped, 8, "0");
        /* Case 2: removing another probe leaves the pin alone. */
        let changing =
          Haz3lcore.ProbePerform.changing_probes(
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
          );
        let z_other_rm =
          changing(
            Haz3lcore.ProbePerform.rm_manual([call3_id]),
            Haz3lcore.Zipper.add_manual(call3_id, Probe, z_pinned),
          );
        check(
          bool,
          "removing another probe keeps the pin",
          true,
          Option.is_some(z_other_rm.refractors.sample_focus.pinned),
        );
        shows(ed, z_other_rm, 8, "⍟");
        /* Case 3: removing the pinned probe drops the pin and unfilters. */
        let z_no_pin =
          changing(
            z =>
              Haz3lcore.ProbePerform.rm_manual([call1_id], z)
              |> Haz3lcore.ProbePerform.add_suppression([call1_id]),
            z_pinned,
          );
        check(
          bool,
          "removing pinned probe clears the pin",
          true,
          Option.is_none(z_no_pin.refractors.sample_focus.pinned),
        );
        check(
          int,
          "other probe unfiltered after removing pinned probe",
          3,
          fst(selection(ed, z_no_pin, probe_on_row(ed, 0))) |> List.length,
        );
        shows(ed, z_no_pin, 8, "0");
      },
    ),
    test_case(
      "Step-into on a recursive function shows the entered call on every line, call site probed or not",
      `Quick,
      () => {
        let ed = load(fact_let);
        let step_into = (row, k, z) => {
          let id = probe_on_row(ed, row);
          let sample = List.nth_exn(samples_of(ed, id), k);
          /* Ask about the actual frame on the sample, even when the
             cursor has moved away from this call. Use the worker's sparse
             answer for all three jumps and check every sample below. */
          open Haz3lcore;
          let step = Live.step_action(sample);
          let q = PageReply.question(Editor.Model.mk(~root=Exp, z));
          let full =
            CachedStatics.init(
              ~settings=CoreSettings.on,
              ~root=Exp,
              ~stitch=Fn.id,
              ~is_dynamic_term=false,
              z,
            );
          let reply =
            PageReply.answer(
              {
                ...q,
                probe_sites:
                  Web.SlideCommands.probe_sites(Perform(Probe(step))),
              },
              full,
            );
          let sparse =
            PageReply.receive(
              ~request_id=full.revision,
              reply,
              {
                ...CachedStatics.empty,
                requested: full.revision,
              },
            );
          ProbePerform.go(
            ~syntax=ed.syntax,
            ~statics=PageStatics.of_cache(sparse),
            step,
            z,
          );
        };
        /* Step into outer call fact(4) (row 8, sample 0). */
        let z4 = step_into(8, 0, ed.z);
        shows(ed, z4, 0, "4");
        shows(ed, z4, 4, "6");
        shows(ed, z4, 5, "24");
        shows(ed, z4, 8, "24");
        /* Step into recursive call fact(3) (row 4, sample 3 = value 6):
         * every line inside fact shows fact(3), including fact(x - 1) = 2
         * (not the outer call's pinned sample 6), so stepping in again
         * reaches fact(2). */
        let z3 = step_into(4, 3, z4);
        shows(ed, z3, 0, "3");
        shows(ed, z3, 4, "2");
        shows(ed, z3, 5, "6");
        shows(ed, z3, 2, "⊖");
        shows(ed, z3, 8, "24");
        /* Step into fact(2) (row 4, sample 2 = value 2). */
        let z2 = step_into(4, 2, z3);
        shows(ed, z2, 0, "2");
        shows(ed, z2, 4, "1");
        shows(ed, z2, 5, "2");
        /* Without the call site in dynamics (unprobed): falls back to stack
         * filtering and shows the exact same values for body lines. */
        let ed_unprobed = {
          ...ed,
          dynamics: Id.Map.remove(ed.dynamics, probe_on_row(ed, 4)),
        };
        shows(ed_unprobed, z3, 0, "3");
        shows(ed_unprobed, z3, 5, "6");
        shows(ed_unprobed, z3, 2, "⊖");
        shows(ed_unprobed, z3, 8, "24");
      },
    ),
    test_case(
      "Step-into on two calls of one function filters to the entered call, probed or not",
      `Quick,
      () => {
        let ed = load(clamp);
        let call2_id = probe_on_row(ed, 8);
        let call2_sample = List.hd_exn(samples_of(ed, call2_id));
        let z =
          Haz3lcore.ProbePerform.go(
            ~syntax=ed.syntax,
            ~statics=statics_of(ed),
            Live.step_action(call2_sample),
            ed.z,
          );
        let check_view = (label, ed') => {
          check(string, label ++ ": x", "-45", shown(ed', z, 0));
          check(string, label ++ ": x < 0", "true", shown(ed', z, 3));
          check(string, label ++ ": 0 branch", "0", shown(ed', z, 4));
          check(
            string,
            label ++ ": 100 branch hidden",
            "⍟",
            shown(ed', z, 2),
          );
          check(
            string,
            label ++ ": clamp(150) hidden",
            "⍟",
            shown(ed', z, 7),
          );
          check(
            string,
            label ++ ": clamp(92) hidden",
            "⍟",
            shown(ed', z, 9),
          );
        };
        check_view("probed call site", ed);
        shows(ed, z, 8, "0");
        let ed_unprobed = {
          ...ed,
          dynamics: Id.Map.remove(ed.dynamics, call2_id),
        };
        check_view("unprobed call site", ed_unprobed);
      },
    ),
    test_case(
      "Recursion: pinning a call where it is called shows that call",
      `Quick,
      () => {
        /* Click the k-th sample of the recursive call's line, then pin the
           call it is the result of. */
        let pin_call = (ed, k) => {
          let call_id = probe_on_row(ed, 4);
          let sample = List.nth_exn(samples_of(ed, call_id), k);
          Haz3lcore.ProbePerform.go(
            ~syntax=ed.syntax,
            ~statics=statics_of(ed),
            Pin(call_of(sample)),
            click(ed, ed.z, 4, k),
          );
        };
        /* fact(4)'s call fact(3), its 6: all of fact's lines are fact(3)'s,
           the recursive call's too, whose value there is fact(2)'s 2, but
           where the 6 is what was clicked */
        let ed = load(fact_let);
        let shows_fact_3 = (~call_line="2", z) => {
          shows(ed, z, 0, "3");
          shows(ed, z, 2, "⊖");
          shows(ed, z, 4, call_line);
          shows(ed, z, 5, "6");
          shows(ed, z, 8, "24");
        };
        let z = pin_call(ed, 3);
        shows_fact_3(~call_line="6", z);
        /* so does moving into the pinned call, back up to where it is
           called, and out to the top level */
        shows_fact_3(bar(z, 1));
        shows_fact_3(~call_line="6", bar(bar(z, 1), 0));
        shows_fact_3(bar(bar(z, 1), -1));
        /* fact(1)'s call fact(0), which runs the 0 branch only */
        let ed = load(fact_let_1);
        let z = pin_call(ed, 0);
        List.iter(
          [(z, "1"), (bar(z, 1), "⊖"), (bar(bar(z, 1), 0), "1")],
          ~f=((z, call_line)) => {
            shows(ed, z, 0, "0");
            shows(ed, z, 2, "1");
            shows(ed, z, 4, call_line);
            shows(ed, z, 5, "⍟");
          },
        );
      },
    ),
    test_case(
      "Under a pin, a request for a line the pinned call never runs leaves the focus",
      `Quick,
      () => {
        let ed = load(clamp);
        /* pin clamp(150), which takes the x > 100 branch only */
        let z = click(ed, ed.z, 1, 0);
        let pin =
          enclosing_call(List.hd_exn(samples_of(ed, probe_on_row(ed, 1))));
        let z = Haz3lcore.SampleFocusPerform.toggle_pin_call(z, pin);
        shows(ed, z, 2, "100");
        /* an explicit request for the else-if branch (row 4), as adding a
           probe there makes: its samples all come from the other calls */
        let z' =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Explicit,
              [probe_on_row(ed, 4)],
              z,
            ),
          );
        check(
          focus_testable,
          "focus unchanged",
          z.refractors.sample_focus,
          z'.refractors.sample_focus,
        );
        shows(ed, z', 1, "true");
        shows(ed, z', 2, "100");
        check(
          bool,
          "request resolved",
          true,
          Option.is_none(z'.refractors.pending_probe_cursor),
        );
        /* one for that line and then the 100 of clamp(150) goes on to it */
        let z' =
          resolve(
            ed,
            Haz3lcore.SampleFocusPerform.set_pending_probe(
              ~kind=Explicit,
              [probe_on_row(ed, 4), probe_on_row(ed, 2)],
              z,
            ),
          );
        check(
          option(testable(Id.pp, Id.equal)),
          "the focus is on the second line",
          Some(probe_on_row(ed, 2)),
          z'.refractors.sample_focus.probe,
        );
        shows(ed, z', 2, "100");
      },
    ),
    test_case(
      "A call deleted and typed again: the focus follows the caret's line to the new call",
      `Slow,
      () => {
        let run = click_calls => {
          let t = Live.load(clamp) |> click_calls;
          Live.shows(t, [(0, "-45"), (3, "true"), (4, "0"), (2, "⊖")]);
          let t = Live.retype(~row=8, ~from=0, ~until=10, "clamp(-7)", t);
          /* nothing is judged before the new program has run */
          check(
            int,
            "the path is kept until then",
            1,
            List.length(Live.focus(t).calls),
          );
          let t = Live.finish(t);
          Live.shows(
            t,
            [
              (0, "-7"),
              (1, "false"),
              (2, "⊖"),
              (3, "true"),
              (4, "0"),
              (5, "⊖"),
              (7, "100"),
              (8, "0"),
              (9, "92"),
            ],
          );
        };
        /* the call's own sample, then x's; and the call's alone */
        run(t => t |> Live.click(8, 0) |> Live.click(0, 1));
        run(Live.click(8, 0));
      },
    ),
    test_case(
      "A deleted call's focus comes back when the deletion is undone",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(8, 0) |> Live.click(0, 1);
        let after =
          before
          |> Live.retype(~row=8, ~from=0, ~until=10, "clamp(-7)")
          |> Live.finish;
        check(
          bool,
          "the focus is on another call",
          false,
          Sample.Focus.equal(Live.focus(before), Live.focus(after)),
        );
        /* Undo restores the model from before the edit (Test_Undo), which is
           then recalculated as an edit. */
        let undone = before |> Live.calculate(~is_edited=true) |> Live.pass;
        Live.same_focus("focus restored", before, undone);
        Live.shows(undone, [(0, "-45"), (4, "0"), (2, "⊖")]);
      },
    ),
    test_case(
      "A run that times out does not end the focus; the next finished one does",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(8, 0) |> Live.click(0, 1);
        let t =
          before
          |> Live.retype(~row=8, ~from=0, ~until=10, "clamp(-7)")
          |> Live.stream(~steps=120)
          |> Live.time_out;
        check(
          bool,
          "the path is kept when the run times out",
          true,
          List.equal(
            Id.equal,
            Live.focus(before).calls,
            Live.focus(t).calls,
          ),
        );
        let t =
          t |> Live.caret_to(8, 8) |> Live.act(Insert("8")) |> Live.finish;
        Live.shows(t, [(0, "-78"), (4, "0"), (5, "⊖")]);
      },
    ),
    test_case(
      "While results stream in, a focused call that has not run yet keeps the focus",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(9, 0) |> Live.click(0, 2);
        Live.shows(before, [(0, "92"), (4, "⊖")]);
        /* an edit on another line, so clamp(92) is still there */
        let t = Live.retype(~row=8, ~from=7, ~until=9, "46", before);
        let t = Live.stream(~steps=120, t);
        check(
          bool,
          "clamp(150) has a sample, clamp(92) none yet",
          true,
          Live.n_samples(7, t) == 1 && Live.n_samples(9, t) == 0,
        );
        Live.same_focus("kept while streaming", before, t);
        /* the result's first pass still has the streamed samples */
        let t = Live.finish(t);
        Live.same_focus("kept when finished", before, t);
        Live.shows(t, [(0, "92"), (4, "⊖")]);
      },
    ),
    test_case(
      "Under a pin, a focus on a deleted call goes to the pinned call",
      `Quick,
      () => {
        let t = Live.load(two_calls_in_f);
        /* pin f(3), then go to its g(x + 1): y = 4 */
        let ed = Live.editor(t);
        let sample = List.hd_exn(samples_of(ed, probe_on_row(ed, 7)));
        let pin = call_of(sample);
        let t =
          t
          |> Live.click(7, 0)
          |> Live.act(Probe(Pin(pin)))
          |> Live.click(0, 1);
        Live.shows(t, [(0, "4"), (3, "3"), (8, "⍟")]);
        let t =
          t
          |> Live.retype(~row=5, ~from=2, ~until=10, "g(x + 7)")
          |> Live.finish;
        check(
          bool,
          "still pinned",
          true,
          Option.equal(
            List.equal(Id.equal),
            Some(pin),
            Live.focus(t).pinned,
          ),
        );
        check(
          bool,
          "the focus is on the pinned call",
          true,
          List.equal(Id.equal, pin, Live.focus(t).calls),
        );
        Live.shows(
          t,
          [(0, "3"), (1, "6"), (3, "3"), (5, "20"), (8, "⍟")],
        );
      },
    ),
    test_case(
      "A deleted call remembered below the focus is forgotten, and the focus stays",
      `Quick,
      () => {
        /* f(5)'s g(x + 1), then back up to f(5) */
        let t =
          Live.load(two_calls_in_f) |> Live.click(0, 3) |> Live.click(3, 1);
        Live.shows(t, [(0, "6"), (1, "12"), (3, "5")]);
        let t =
          t
          |> Live.retype(~row=5, ~from=2, ~until=10, "g(x + 7)")
          |> Live.finish;
        /* g's lines show its first call in f(5) again */
        Live.shows(t, [(0, "5"), (1, "10"), (3, "5"), (5, "24")]);
      },
    ),
    test_case(
      "An edit on a line that never ran leaves nothing behind that moves the focus",
      `Quick,
      () => {
        let run = pin => {
          let before =
            Live.load(clamp_no_negative)
            |> Live.click(7, 0)
            |> pin
            |> Live.click(0, 0);
          let t =
            before
            |> Live.retype(~row=4, ~from=7, ~until=8, "7")
            |> Live.finish;
          check(int, "the line never ran", 0, Live.n_samples(4, t));
          check(bool, "no request", true, Option.is_none(Live.request(t)));
          /* row 5 shows no sample of clamp(150) */
          let t = Live.caret_to(5, 7, t);
          Live.same_focus("the caret moves, the focus does not", before, t);
          Live.shows(t, [(0, "150"), (2, "100")]);
          t;
        };
        Live.shows(run(Fn.id), [(5, "⊖")]);
        let pin_first_call = Live.pin_call(7, 0);
        Live.shows(run(pin_first_call), [(5, "⍟")]);
      },
    ),
    test_case(
      "An automatic request waits for its line to run, through streamed results",
      `Quick,
      () => {
        let before =
          Live.load(clamp_no_negative)
          |> Live.click(7, 0)
          |> Live.click(0, 0);
        let edited = Live.retype(~row=5, ~from=7, ~until=8, "x + 1", before);
        let t = Live.stream(~steps=120, edited);
        check(
          bool,
          "clamp(150) has run, the edited line not yet",
          true,
          Live.n_samples(0, t) == 1 && Live.n_samples(5, t) == 0,
        );
        check(bool, "still pending", true, Option.is_some(Live.request(t)));
        Live.same_focus("focus unchanged", before, t);
        let t = Live.finish(t);
        Live.shows(t, [(0, "92"), (5, "93"), (2, "⊖")]);
      },
    ),
    test_case(
      "A run that times out neither meets nor ends an automatic request",
      `Quick,
      () => {
        let before =
          Live.load(clamp_no_negative)
          |> Live.click(7, 0)
          |> Live.click(0, 0);
        let t =
          before
          |> Live.retype(~row=4, ~from=7, ~until=8, "7")
          |> Live.stream(~steps=1000)
          |> Live.time_out;
        check(bool, "still pending", true, Option.is_some(Live.request(t)));
        /* a gap, and it has a streamed sample */
        let t = Live.caret_to(5, 7, t);
        check(bool, "the gap has a sample", true, Live.n_samples(5, t) > 0);
        Live.same_focus("the caret moves, the focus does not", before, t);
        let t =
          t |> Live.caret_to(4, 8) |> Live.act(Insert("1")) |> Live.finish;
        check(
          bool,
          "the next finished run ends it",
          true,
          Option.is_none(Live.request(t)),
        );
        Live.same_focus("focus unchanged", before, t);
      },
    ),
    test_case(
      "Undo and redo are no edits: they restore the focus and request nothing",
      `Quick,
      () => {
        /* clamp(150) focused; row 4, a gap, edited, then the focus brought
           back by hand */
        let before =
          Live.load(clamp) |> Live.click(7, 0) |> Live.click(0, 0);
        let edited =
          before
          |> Live.caret_to(4, 8)
          |> Live.act(Insert("7"))
          |> Live.finish
          |> Live.click(0, 0);
        /* they restore the model (Test_Undo), which is then recalculated as
           an edit, with the caret on the line edited */
        let restored = t => Live.calculate(~is_edited=true, t);
        let caret_there = before |> Live.caret_to(4, 8);
        List.iter(
          [("undo", caret_there), ("redo", edited)],
          ~f=((name, state)) => {
            let t = restored(state);
            check(
              bool,
              name ++ ": no request",
              true,
              Option.is_none(Live.request(t)),
            );
            Live.same_focus(name ++ ": the focus is restored", state, t);
            let t = Live.act(Unselect, t);
            Live.same_focus(name ++ ": and stays", state, t);
            Live.shows(t, [(0, "150"), (4, "⊖")]);
          },
        );
      },
    ),
    test_case(
      "A request ends with the first finished run that had its probe, met or not",
      `Quick,
      () => {
        let ed = load(clamp);
        let id = probe_on_row(ed, 4);
        /* clamp(150) focused, a request for the clamp(-45) line, where the
           caret is */
        let z = caret_on_row(ed, click(ed, ed.z, 0, 0), 4);
        let pend = kind =>
          Haz3lcore.SampleFocusPerform.set_pending_probe(~kind, [id], z);
        let pending = (z: Haz3lcore.Zipper.t) =>
          Option.is_some(z.refractors.pending_probe_cursor);
        let stopped = (ed: editor) =>
          Haz3lcore.ProbeFocus.resolve_pending_probe_cursor(
            ~run=Stopped,
            ~autoprobe_mode=Off,
            ~dynamics=ed.dynamics,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
          );
        let never_ran = {
          ...ed,
          dynamics: Id.Map.remove(ed.dynamics, id),
        };
        let not_probed = {
          ...never_ran,
          targets: Id.Map.remove(ed.targets, id),
        };
        List.iter(
          [
            ("automatic", Haz3lcore.Refractors.Fill_gap),
            ("explicit", Explicit),
          ],
          ~f=((name, kind)) => {
            let waits = (msg, z) => {
              check(bool, name ++ ", " ++ msg, true, pending(z));
              z;
            };
            let waiting =
              pend(kind)
              |> resolve(not_probed)
              |> waits("probe not in the run")
              |> stopped(never_ran)
              |> waits("no sample in a run that stopped");
            check(
              bool,
              name ++ ", line never ran",
              false,
              pending(resolve(never_ran, waiting)),
            );
            shows(ed, resolve(ed, waiting), 0, "-45");
          },
        );
        /* a run that stopped meets the user's request, not an automatic one */
        shows(ed, stopped(ed, pend(Explicit)), 0, "-45");
        shows(ed, stopped(ed, pend(Fill_gap)), 0, "150");
      },
    ),
    test_case(
      "A probe added on a line that never ran leaves nothing behind that moves the focus",
      `Quick,
      () => {
        let before =
          Live.load(clamp_no_negative)
          |> Live.click(7, 0)
          |> Live.click(0, 0);
        /* the 0 on row 4, hidden and shown again: the user's own request */
        let toggle = Live.act(Probe(ToggleManual));
        let t = before |> Live.caret_to(4, 7) |> toggle |> Live.finish;
        let t = toggle(t);
        check(bool, "a request", true, Option.is_some(Live.request(t)));
        let t = Live.finish(t);
        check(int, "the line never ran", 0, Live.n_samples(4, t));
        check(bool, "no request", true, Option.is_none(Live.request(t)));
        let t = Live.caret_to(5, 7, t);
        Live.same_focus("the caret moves, the focus does not", before, t);
      },
    ),
    test_case(
      "What the user does with the focus ends a request that still waits",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(7, 0) |> Live.click(0, 0);
        /* the 0 on row 4, which clamp(150) does not reach: edited, an
           automatic request; hidden and shown again, the user's */
        let edited = Live.retype(~row=4, ~from=7, ~until=8, "7");
        let toggle = Live.act(Probe(ToggleManual));
        let shown_again = t =>
          t |> Live.caret_to(4, 7) |> toggle |> Live.finish |> toggle;
        let focus_action = a => Live.act(Project(SampleFocus(a)));
        let by_hand = [
          ("click", Live.click(0, 2)),
          ("focus bar", focus_action(MoveTo([]))),
          ("reset", focus_action(Reset)),
          ("Step into", Live.step_into(9, 0)),
          ("pin", Live.pin_enclosing_call(0, 0)),
        ];
        List.iter(
          [("automatic", edited), ("explicit", shown_again)],
          ~f=((kind, request)) => {
            let waiting = request(before);
            check(
              bool,
              kind ++ ": waits",
              true,
              Option.is_some(Live.request(waiting)),
            );
            /* and with nothing done by hand, it is met */
            Live.shows(Live.finish(request(before)), [(0, "-45")]);
            List.iter(
              by_hand,
              ~f=((name, act)) => {
                let t = act(request(before));
                let name = kind ++ ", " ++ name;
                check(
                  bool,
                  name ++ ": no request",
                  true,
                  Option.is_none(Live.request(t)),
                );
                Live.same_focus(name ++ ": kept", t, Live.finish(t));
              },
            );
          },
        );
      },
    ),
    test_case(
      "Moving the caret while a request waits changes nothing about it",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(7, 0) |> Live.click(0, 0);
        /* the line edited shows a sample, the caret's line then a gap */
        let t =
          before
          |> Live.retype(~row=2, ~from=7, ~until=10, "120")
          |> Live.caret_to(4, 7)
          |> Live.finish;
        Live.shows(t, [(0, "150"), (2, "120"), (4, "⊖")]);
        /* the other way around */
        let t =
          before
          |> Live.retype(~row=4, ~from=7, ~until=8, "7")
          |> Live.caret_to(2, 8)
          |> Live.finish;
        Live.shows(t, [(0, "-45"), (2, "⊖"), (4, "7")]);
      },
    ),
    test_case(
      "Under a pin an edit requests nothing, also when the pin is taken away",
      `Quick,
      () => {
        let t =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.click(0, 0)
          |> Live.pin_enclosing_call(0, 0)
          |> Live.retype(~row=4, ~from=7, ~until=8, "7");
        check(bool, "none", true, Option.is_none(Live.request(t)));
        let t = t |> Live.pin_enclosing_call(0, 0) |> Live.finish;
        Live.shows(t, [(0, "150"), (4, "⊖")]);
      },
    ),
    test_case(
      "An edit that changes the program's root keeps the pin and the focus",
      `Quick,
      () => {
        /* pin clamp(150), then type 1; in front of the program */
        let before =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.pin_enclosing_call(0, 0)
          |> Live.click(0, 0);
        let t = before |> Live.caret_to(0, 0);
        let t =
          List.fold(["1", ";"], ~init=t, ~f=(t, c) =>
            Live.act(Insert(c), t)
          );
        check(
          bool,
          "the root is another",
          false,
          List.equal(
            Id.equal,
            cell_zipper(before.cell).refractors.autoprobe_target,
            cell_zipper(t.cell).refractors.autoprobe_target,
          ),
        );
        Live.same_focus("before the run", before, t);
        let t = Live.finish(t);
        Live.same_focus("after it", before, t);
        Live.shows(t, [(2, "100"), (4, "⍟")]);
      },
    ),
    test_case(
      "Under Auto Probe, the line of the whole program can be hidden, and the focus stays",
      `Quick,
      () => {
        let before = Live.load(nested_map) |> Live.click(1, 0);
        let toggle = t =>
          t |> Live.caret_to(6, 1) |> Live.act(Probe(ToggleManual));
        let has_line = t =>
          Id.Map.mem(
            cell_zipper(t.Live.cell).refractors.multis.ephemerals,
            probe_on_row(Live.editor(before), 6),
          );
        let t = toggle(before);
        check(bool, "hidden", false, has_line(t));
        let t = Live.finish(t);
        Live.same_focus("the focus stays", before, t);
        check(bool, "shown again", true, has_line(toggle(t)));
      },
    ),
    test_case(
      "Turning Auto Probe off ends the pin of a call it probed, and only that",
      `Quick,
      () => {
        /* the user's probe on part of a line takes that line */
        let probe = (row, col, t) =>
          t
          |> Live.caret_to(row, col)
          |> Live.act(Probe(ToggleManual))
          |> Live.finish;
        let pinned_after_off = t => {
          let off = Live.calculate(~autoprobe_mode=Off, ~is_edited=false);
          Option.is_some(Live.focus(off(t)).pinned);
        };
        /* x on row 1 keeps a probe when Auto Probe is off */
        let t = Live.load(clamp) |> probe(1, 5);
        let pin = Live.pin_enclosing_call(0, 0);
        check(bool, "a probed call", false, pinned_after_off(pin(t)));
        /* the 150 of clamp(150) */
        check(
          bool,
          "a call without a probe",
          true,
          pinned_after_off(t |> probe(7, 7) |> pin),
        );
      },
    ),
    test_case(
      "Replacing the only probe on a line keeps the focus",
      `Quick,
      () => {
        let off = Live.calculate(~autoprobe_mode=Off, ~is_edited=false);
        let act = Live.act(~autoprobe_mode=Off);
        let toggle = (row, col, t) =>
          t
          |> act(Move(Point(Live.point(row, col), None)))
          |> act(Probe(ToggleManual));
        /* x on row 1, then 100 on the same row */
        let before =
          Live.load(clamp)
          |> Live.click(0, 0)
          |> Live.act(Move(Point(Live.point(1, 5), None)))
          |> Live.act(Probe(ToggleManual))
          |> Live.finish
          |> off;
        let t = toggle(1, 10, before);
        check(
          bool,
          "another probe",
          false,
          List.equal(
            Id.equal,
            List.map(cell_zipper(before.cell).refractors.manuals, ~f=fst),
            List.map(cell_zipper(t.cell).refractors.manuals, ~f=fst),
          ),
        );
        /* in that call, without the line that has its probe no more */
        check(
          focus_testable,
          "the focus stays",
          {
            ...Live.focus(before),
            probe: None,
          },
          Live.focus(t),
        );
      },
    ),
    test_case(
      "After a run that timed out, unpinning puts a lost focus on the caret's line at once",
      `Quick,
      () => {
        /* pin clamp(150), then delete it; the run comes only to clamp(-45) */
        let t =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.click(0, 0)
          |> Live.pin_enclosing_call(0, 0)
          |> Live.retype(~row=7, ~from=0, ~until=10, "1")
          |> Live.stream(~steps=1000)
          |> Live.time_out;
        check(
          bool,
          "a run that stopped ends no pin",
          true,
          Option.is_some(Live.focus(t).pinned),
        );
        let t = Live.caret_to(4, 7, t);
        let t = Live.unpin(t);
        Live.shows(t, [(0, "-45"), (4, "0"), (5, "⊖")]);
        /* a focus that is not lost stays */
        let t = t |> Live.click(0, 1) |> Live.pin_enclosing_call(0, 1);
        let unpinned = Live.unpin(t);
        Live.shows(unpinned, [(0, "92"), (4, "⊖")]);
        check(
          bool,
          "no request is left",
          true,
          Option.is_none(Live.request(unpinned)),
        );
      },
    ),
    test_case(
      "A clicked sample stays while an edit waits, or a run streams, and the caret moves on",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(7, 0) |> Live.click(0, 0);
        List.iter(
          [Fn.id, Live.stream(~steps=120)],
          ~f=part => {
            let t =
              before
              |> Live.retype(~row=4, ~from=7, ~until=8, "7")
              |> Live.click(0, 2)
              |> part
              |> Live.caret_to(4, 7);
            check(
              bool,
              "no request",
              true,
              Option.is_none(Live.request(t)),
            );
            Live.shows(Live.finish(t), [(0, "92"), (4, "⊖")]);
          },
        );
        /* the user's own request is for its line, not the caret's */
        let ed = Live.editor(before);
        let t =
          before
          |> Live.retype(~row=2, ~from=7, ~until=10, "120")
          |> Live.focus_probe(probe_on_row(ed, 5))
          |> Live.caret_to(4, 7)
          |> Live.finish;
        Live.shows(t, [(0, "92"), (4, "⊖")]);
      },
    ),
    test_case(
      "Auto Probe following a click to another definition leaves the focus on the click",
      `Quick,
      () => {
        /* a probe of the user's on y in g, and the caret in f */
        let caret = Haz3lcore.AutoProbe.Caret;
        let move = (row, col): Haz3lcore.Action.t =>
          Move(Point(Live.point(row, col), None));
        let pass = Live.calculate(~autoprobe_mode=caret, ~is_edited=false);
        let act = Live.act(~autoprobe_mode=caret);
        let t =
          Live.load(two_calls_in_f)
          |> act(move(1, 2))
          |> act(Probe(ToggleManual))
          |> act(move(4, 3))
          |> Live.finish(~autoprobe_mode=caret)
          |> pass;
        let (y, _) = List.hd_exn(cell_zipper(t.cell).refractors.manuals);
        let ed = Live.editor(t);
        let sample = List.nth_exn(samples_of(ed, y), 2);
        let clicked =
          act(
            Project(
              SampleFocus(Capture(Sample.capture_of_sample(sample))),
            ),
            t,
          );
        let t = Live.focus_probe(~autoprobe_mode=caret, y, clicked);
        check(
          bool,
          "Auto Probe has followed",
          false,
          List.equal(
            Id.equal,
            cell_zipper(clicked.cell).refractors.autoprobe_target,
            cell_zipper(t.cell).refractors.autoprobe_target,
          ),
        );
        check(bool, "no request", true, Option.is_none(Live.request(t)));
        Live.same_focus("the click's focus", clicked, t);
      },
    ),
    test_case(
      "A line typed after Enter, before the statics, gets the focus",
      `Quick,
      () => {
        /* with no focus, so that whichever line asks gets it */
        let t =
          List.fold(
            [
              "\n",
              ...List.map(String.to_list("clamp(3);"), ~f=String.of_char),
            ],
            ~init=
              Live.load(clamp)
              |> Live.act(Project(SampleFocus(Reset)))
              |> Live.caret_to(7, 11),
            ~f=(t, c) =>
            Live.act(~statics_mode=Defer, Insert(c), t)
          )
          |> Live.calculate(~statics_mode=Force, ~is_edited=false)
          |> Live.finish;
        Live.shows(t, [(0, "3"), (7, "100"), (8, "3")]);
        /* Enter after the last line, whose own line is then still the
           caret's */
        let t =
          List.fold(
            ["\n", "+", "3"],
            ~init=
              Live.load(clamp)
              |> Live.act(Project(SampleFocus(Reset)))
              |> Live.caret_to(9, 9),
            ~f=(t, c) =>
            Live.act(~statics_mode=Defer, Insert(c), t)
          )
          |> Live.calculate(~statics_mode=Force, ~is_edited=false)
          |> Live.finish;
        check(
          option(testable(Id.pp, Id.equal)),
          "the focus is on the new line",
          Some(probe_on_row(Live.editor(t), 10)),
          Live.focus(t).probe,
        );
      },
    ),
    test_case(
      "Auto Probe turned on while an edit waits: one run, with the new line",
      `Quick,
      () => {
        let off = Haz3lcore.AutoProbe.Off;
        let count = ref(0);
        let t =
          Live.load(clamp)
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
          |> Live.finish(~autoprobe_mode=off)
          |> Live.act(
               ~autoprobe_mode=off,
               Move(Point(Live.point(4, 8), None)),
             );
        let t =
          List.fold([" ", "+", " ", "7"], ~init=t, ~f=(t, c) =>
            Live.act(~autoprobe_mode=off, ~statics_mode=Defer, Insert(c), t)
          );
        t.queued := [];
        let t = Live.pass(t);
        count := List.length(t.queued^);
        check(int, "a run", 1, count^);
        let t = Live.calculate(~statics_mode=Force, ~is_edited=false, t);
        check(int, "and no other", 1, List.length(t.queued^));
        let t = Live.finish(t);
        check(int, "the new line has its sample", 1, Live.n_samples(4, t));
        Live.shows(t, [(4, "7")]);
      },
    ),
    test_case(
      "Pinning, unpinning and stepping in are no edits",
      `Quick,
      () => {
        let t =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.click(0, 0)
          |> Live.caret_to(4, 7);
        let ed = Live.editor(t);
        let sample = List.hd_exn(samples_of(ed, probe_on_row(ed, 7)));
        let pin: Haz3lcore.Action.t = Probe(Pin(call_of(sample)));
        let step: Haz3lcore.Action.t = Probe(Live.step_action(sample));
        List.iter([pin, step], ~f=a =>
          check(bool, "no edit", false, Haz3lcore.Action.is_edit(a))
        );
        let unpinned = t |> Live.act(pin) |> Live.act(pin);
        Live.same_focus("the caret's line asks for nothing", t, unpinned);
        check(
          bool,
          "undo takes them back",
          true,
          List.for_all([pin, step], ~f=Haz3lcore.Action.is_historic),
        );
      },
    ),
    test_case(
      "Statics that an edit left behind are refreshed when nothing else will",
      `Quick,
      () => {
        /* undoing a pin made while the refresh was waiting restores such a
           state, long after the page's timer */
        let waiting =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.caret_to(4, 8)
          |> Live.act(~statics_mode=Defer, Insert("7"));
        let outdated = (t: Live.t) =>
          Haz3lcore.CachedStatics.outdated(t.cell.editor.statics);
        check(bool, "waits", true, outdated(Live.pass(waiting)));
        Live.refresh_waits := false;
        let t = Live.pass(waiting);
        check(bool, "refreshed", false, outdated(t));
        check(bool, "and run", false, List.is_empty(t.queued^));
      },
    ),
    test_case(
      "A request for a probe whose expression is gone ends, also when all is probed",
      `Quick,
      () => {
      List.iter(
        [false, true],
        ~f=probe_all => {
          let ed = load(clamp);
          let gone = Id.mk();
          let z =
            ed.z
            |> Haz3lcore.Zipper.add_manual(gone, Probe)
            |> Haz3lcore.SampleFocusPerform.set_pending_probe(
                 ~kind=Explicit,
                 [gone],
               );
          /* with probe_all the targets are the program's expressions */
          let targets =
            probe_all
              ? ed.targets
              : Id.Map.set(
                  ed.targets,
                  ~key=gone,
                  ~data=snd(List.hd_exn(Id.Map.to_alist(ed.targets))),
                );
          let z =
            Haz3lcore.ProbeFocus.resolve_pending_probe_cursor(
              ~run=Finished(targets),
              ~autoprobe_mode=Off,
              ~dynamics=ed.dynamics,
              ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
              z,
            );
          check(
            bool,
            "ended",
            true,
            Option.is_none(z.refractors.pending_probe_cursor),
          );
        },
      )
    }),
    test_case(
      "Lines that statics find after an edit ask for the focus only while its request waits",
      `Quick,
      () => {
        let before =
          Live.load(clamp) |> Live.click(7, 0) |> Live.click(0, 0);
        /* row 4's 0 made 0 + 7, a new term; its statics are deferred */
        let deferred = t =>
          List.fold([" ", "+", " ", "7"], ~init=t, ~f=(t, c) =>
            Live.act(~statics_mode=Defer, Insert(c), t)
          );
        let refresh = Live.calculate(~statics_mode=Force, ~is_edited=false);
        let edited = () => before |> Live.caret_to(4, 8) |> deferred;
        let t = edited() |> Live.caret_to(2, 8) |> refresh |> Live.finish;
        Live.shows(t, [(0, "-45"), (4, "7")]);
        /* a click before the refresh */
        let clicked = edited() |> Live.click(0, 2);
        let t = refresh(clicked);
        check(bool, "no request", true, Option.is_none(Live.request(t)));
        let t = Live.finish(t);
        Live.same_focus("the click's focus", clicked, t);
        Live.shows(t, [(0, "92"), (4, "⊖")]);
      },
    ),
    /* With the worker, the edit's result stays pending (with the old
       dynamics) until the worker answers; neither the edit's second pass
       nor a caret move meanwhile may settle the request on them. */
    test_case(
      "With the worker, an edit's request waits for its result",
      `Quick,
      () => {
        let queued = ref([]);
        let (probe_id, cell) = run_then_edit(~queued);
        let cell = cell_calculate(~is_edited=true, ~queued, cell);
        check(bool, "the edit is re-run", true, !List.is_empty(queued^));
        request_waits("after the edit's passes", cell);
        let cell = cell_calculate(~is_edited=false, ~queued, cell);
        request_waits("after a caret move while it runs", cell);
        resolves_on_rerun(~queued, probe_id, cell);
      },
    ),
    /* While typing, statics (and so the re-run) wait for the debounce. */
    test_case(
      "While statics are deferred, an edit's request waits",
      `Quick,
      () => {
        Web.CodeWithStatics.StaticsDebounce.timer_id := None;
        Live.refresh_waits := false;
        Exn.protect(
          ~finally=() => Live.refresh_waits := false,
          ~f=
            () => {
              let queued = ref([]);
              let (probe_id, cell) = run_then_edit(~queued);
              Live.refresh_waits := true;
              let cell =
                cell_calculate(
                  ~is_edited=true,
                  ~statics_mode=Defer,
                  ~queued,
                  cell,
                );
              check(
                bool,
                "nothing re-runs yet",
                true,
                List.is_empty(queued^),
              );
              request_waits("after the edit's passes", cell);
              let cell = cell_calculate(~is_edited=false, ~queued, cell);
              check(
                bool,
                "still nothing re-runs before the refresh",
                true,
                List.is_empty(queued^),
              );
              request_waits("after a caret move before the refresh", cell);
              Live.refresh_waits := false;
              let cell =
                cell_calculate(
                  ~is_edited=false,
                  ~statics_mode=Force,
                  ~queued,
                  cell,
                );
              check(
                bool,
                "the refresh re-runs",
                true,
                !List.is_empty(queued^),
              );
              request_waits("while the re-run runs", cell);
              resolves_on_rerun(~queued, probe_id, cell);
            },
        );
      },
    ),
    test_case(
      "Deep recursion: judging a path of 400 calls takes one pass",
      `Quick,
      () => {
        let deep = {|let f(n: Int): Int =
  if n == 0
  then 0
  else 1 + f(n - 1)
in
f(400);
f(399)|};
        let ed = load(deep);
        /* n's 0, 400 calls deep, in f(400) */
        let z = click(ed, ed.z, 0, 400);
        check(
          int,
          "the path",
          401,
          List.length(z.refractors.sample_focus.calls),
        );
        /* f(400) gone: f(399)'s samples differ from its calls in the
           outermost frame only, so no call of the path is found */
        let call_id = probe_on_row(ed, 5);
        let without_f_400 =
          Id.Map.map(ed.dynamics, ~f=samples =>
            List.filter(samples, ~f=(s: Sample.t) =>
              !Id.equal(s.syntax_id, call_id)
              && !
                   List.exists(s.call_stack, ~f=(f: CallStack.frame) =>
                     Id.equal(f.id, call_id)
                   )
            )
          );
        let before = Shown.work^;
        let z' = effects(~dynamics=without_f_400, ed, z);
        check(
          int,
          "the focus is now the caret's line, f(399)",
          1,
          List.length(z'.refractors.sample_focus.calls),
        );
        /* a path is followed only up to the first call that did not run */
        let worked = Shown.work^ - before;
        check(bool, sprintf("in %d steps", worked), true, worked < 4000);
      },
    ),
    test_case(
      "A pin ends only with a finished run that has no sample of its call",
      `Quick,
      () => {
        let pinned = t => Option.is_some(Live.focus(t).pinned);
        let pin_stays = (msg, t) => check(bool, msg, true, pinned(t));
        /* pin clamp(92), the last call, then edit the first one */
        let t =
          Live.load(clamp)
          |> Live.click(5, 0)
          |> Live.pin_enclosing_call(5, 0)
          |> Live.retype(~row=7, ~from=6, ~until=9, "160");
        /* the run has not come to clamp(92) */
        let part = Live.stream(~steps=60, t);
        check(int, "x so far", 1, Live.n_samples(0, part));
        pin_stays("streaming", part);
        let t = Live.time_out(part);
        pin_stays("timed out", t);
        let t =
          t |> Live.retype(~row=7, ~from=6, ~until=9, "170") |> Live.finish;
        pin_stays("finished", t);
        Live.shows(t, [(0, "92"), (7, "⍟")]);
        /* clamp(92) deleted */
        let t = Live.retype(~row=9, ~from=0, ~until=9, "7", t);
        pin_stays("until the next result", t);
        check(bool, "then it ends", false, pinned(Live.finish(t)));
      },
    ),
    test_case(
      "A clicked call shows its own callees, and nothing beside it",
      `Quick,
      () => {
        let all_show = (ed, z, l) =>
          List.iter(l, ~f=((row, expected)) => shows(ed, z, row, expected));
        /* map's calls have no line: classify is just beneath the clicked map */
        let ed = load(classify_twice);
        let z = click(ed, ed.z, 8, 0);
        all_show(
          ed,
          z,
          [
            (0, "5"),
            (1, "false"),
            (2, "⊖"),
            (3, "false"),
            (4, "⊖"),
            (5, "\"pos\""),
          ],
        );
        let ed = load(two_callers);
        let z = click(ed, ed.z, 8, 0);
        let helper = [(0, "5"), (1, "false"), (2, "⊖"), (3, "\"pos\"")];
        all_show(ed, z, helper @ [(5, "⊖"), (6, "\"pos\"")]);
        /* Clicked inside second, then up to the top level: first is below it
           now, but helper is first of all what second called. */
        let z = bar(click(ed, ed.z, 6, 0), -1);
        all_show(ed, z, helper @ [(5, "\"neg\""), (6, "\"pos\"")]);
        /* also when helper's call was not clicked, only the one around it */
        let ed =
          load(
            "let helper(x) =\n  x + 1\nin\nlet first(a) = helper(a) in\nlet second(b) =\n  let c = b in\n  helper(c)\nin\nlet r1 = first(-1) in\nlet r2 = second(5) in\n(r1, r2)",
          );
        let z = bar(click(ed, ed.z, 5, 0), -1);
        all_show(ed, z, [(0, "5"), (1, "6"), (3, "0"), (6, "6")]);
      },
    ),
    test_case(
      "A call pinned from beside it is where you are",
      `Quick,
      () => {
        let ed = load(two_callers);
        let call = (row, k) =>
          call_of(List.nth_exn(samples_of(ed, probe_on_row(ed, row)), k));
        /* on first(-1), pin second(5) */
        let z =
          Haz3lcore.SampleFocusPerform.toggle_pin_call(
            click(ed, ed.z, 7, 0),
            call(8, 0),
          );
        let in_second = z =>
          List.iter(
            [
              (0, "5"),
              (1, "false"),
              (2, "⍟"),
              (3, "\"pos\""),
              (6, "\"pos\""),
            ],
            ~f=((row, expected)) =>
            shows(ed, z, row, expected)
          );
        in_second(z);
        check(
          list(testable(Id.pp, Id.equal)),
          "the focus bar shows the pinned call",
          call(8, 0),
          z.refractors.sample_focus.calls,
        );
        /* the pinned line keeps its other samples; clicking one stays in the
           pin */
        let ed = load(two_callers_in_map);
        let line = probe_on_row(ed, 2);
        let z =
          Haz3lcore.SampleFocusPerform.toggle_pin_call(
            ed.z,
            call_of(List.nth_exn(samples_of(ed, line), 1)),
          );
        shows(ed, z, 0, "10");
        let z = click(ed, z, 2, 0);
        shows(ed, z, 2, "-2");
        shows(ed, z, 0, "10");
      },
    ),
    test_case(
      "Lines probed by hand take the focus as Auto Probe's do",
      `Quick,
      () => {
        let off = Haz3lcore.AutoProbe.Off;
        let act = Live.act(~autoprobe_mode=off);
        let caret = (row, col): Haz3lcore.Action.t =>
          Move(Point(Live.point(row, col), None));
        let finish = Live.finish(~autoprobe_mode=off);
        /* the user's probe that ends on a row */
        let on_row = (t: Live.t, row) => {
          let ed = Live.editor(t);
          List.map(ed.z.refractors.manuals, ~f=fst)
          |> List.find_exn(~f=id =>
               Haz3lcore.TermData.extreme_measures(
                 id,
                 ed.syntax.term_data,
                 ed.syntax.measured,
               )
               |> Option.exists(~f=((_, p: Util.Point.t)) => p.row == row)
             );
        };
        let shows = (t, l) => {
          let ed = Live.editor(t);
          List.iter(l, ~f=((row, expected)) =>
            check(
              string,
              sprintf("row %d shows", row),
              expected,
              switch (snd(selection(ed, ed.z, on_row(t, row)))) {
              | Some(s) => Test_Evaluator_Probes.format_sample_value(s.value)
              | None => "⊖"
              },
            )
          );
        };
        let click = (t: Live.t, row) => {
          let ed = Live.editor(t);
          let id = on_row(t, row);
          let sample = List.hd_exn(samples_of(ed, id));
          act(
            Project(
              SampleFocus(Capture(Sample.capture_of_sample(sample))),
            ),
            t,
          );
        };
        let probed =
          List.fold(
            [(2, 8), (3, 8), (6, 1), (7, 1)],
            ~init=
              Live.load(
                {|let classify(x) =
  if x < 0
  then "neg"
  else "pos"
in
0;
classify(-1);
classify(5)|},
              )
              |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
              |> Live.calculate(~autoprobe_mode=off, ~is_edited=false),
            ~f=(t, (row, col)) =>
            t |> act(caret(row, col)) |> act(Probe(ToggleManual))
          )
          |> finish;
        let focused = click(probed, 6);
        shows(focused, [(2, "\"neg\""), (3, "⊖")]);
        /* an edit of a gap */
        let t = focused |> act(caret(3, 11)) |> act(Insert("!")) |> finish;
        shows(t, [(2, "⊖"), (3, "\"pos!\"")]);
        /* the focused call goes, with the caret at the other */
        let without_first = t =>
          t
          |> act(
               Select(PointToPoint((Live.point(6, 0), Live.point(6, 12)))),
             )
          |> act(Destruct(Local(Left, ByChar)))
          |> act(Insert("7"));
        let t = focused |> without_first |> act(caret(7, 1)) |> finish;
        shows(t, [(2, "⊖"), (3, "\"pos\"")]);
        check(
          option(testable(Id.pp, Id.equal)),
          "the focus is on the caret's line",
          Some(on_row(t, 7)),
          Live.focus(t).probe,
        );
      },
    ),
    test_case(
      "The caret is on its line also before the probed term",
      `Quick,
      () => {
        let ed = load(clamp);
        let line = (row, col) => {
          let z =
            Haz3lcore.Move.to_point(
              ~measured=ed.syntax.measured,
              ~goal=Live.point(row, col),
              ed.z,
            )
            |> Option.value_exn;
          Haz3lcore.ProbePerform.caret_line(
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
            z,
          );
        };
        List.iter(
          [(2, 0), (2, 4), (2, 8), (4, 1), (4, 4), (5, 3), (0, 2)],
          ~f=((row, col)) =>
          check(
            option(testable(Id.pp, Id.equal)),
            sprintf("at %d:%d", row, col),
            Some(probe_on_row(ed, row)),
            line(row, col),
          )
        );
      },
    ),
    test_case(
      "The line edited is not forgotten while Auto Probe is at another definition",
      `Quick,
      () => {
        let caret = Haz3lcore.AutoProbe.Caret;
        let act = Live.act(~autoprobe_mode=caret);
        let move = (row, col): Haz3lcore.Action.t =>
          Move(Point(Live.point(row, col), None));
        let t =
          Live.load(clamp)
          |> act(move(2, 8))
          |> Live.finish(~autoprobe_mode=caret);
        /* clamp(-45): row 2 is a gap */
        let t = Live.click(~autoprobe_mode=caret, 0, 1, t);
        Live.shows(t, [(0, "-45"), (2, "⊖")]);
        let t =
          t
          |> act(move(2, 10))
          |> act(~statics_mode=Defer, Insert("0"))
          |> act(move(8, 4))
          /* back in the definition, on another line */
          |> act(move(0, 4))
          |> Live.calculate(
               ~autoprobe_mode=caret,
               ~statics_mode=Force,
               ~is_edited=false,
             )
          |> Live.finish(~autoprobe_mode=caret);
        Live.shows(t, [(0, "150"), (2, "1000")]);
      },
    ),
    test_case(
      "Auto Probe going from the caret's definition to the whole program asks for its lines",
      `Quick,
      () => {
        let caret = Haz3lcore.AutoProbe.Caret;
        let act = Live.act(~autoprobe_mode=caret);
        /* unused never runs: no focus */
        let t =
          Live.load("let unused(x) = x + 1 in\n42")
          |> act(Project(SampleFocus(Reset)))
          |> act(Move(Point(Live.point(0, 17), None)))
          |> Live.finish(~autoprobe_mode=caret);
        let has_focus = t => Option.is_some(Live.focus(t).probe);
        check(bool, "no focus", false, has_focus(t));
        let t = t |> Live.pass |> Live.finish;
        check(bool, "then on 42", true, has_focus(t));
      },
    ),
    test_case(
      "Taking away the probe of the pinned call ends the pin, in whatever way",
      `Quick,
      () => {
        let caret = (row, col) => Live.caret_to(row, col);
        let pinned = t => Option.is_some(Live.focus(t).pinned);
        /* the pin is on clamp(150), whose line, row 7, is Auto Probe's */
        let t =
          Live.load(clamp)
          |> Live.click(0, 0)
          |> Live.pin_enclosing_call(0, 0);
        check(bool, "pinned", true, pinned(t));
        let off = Live.calculate(~autoprobe_mode=Off, ~is_edited=false);
        List.iter(
          [
            (
              "hidden",
              t => t |> caret(7, 5) |> Live.act(Probe(ToggleManual)),
              false,
            ),
            (
              "another probe on its line",
              t => t |> caret(7, 8) |> Live.act(Probe(ToggleManual)),
              false,
            ),
            (
              "its type instead",
              t => t |> caret(7, 5) |> Live.act(Probe(ToggleStatics)),
              false,
            ),
            ("Auto Probe off", t => off(t), false),
            ("all removed", Live.act(Probe(RemoveAll)), false),
            (
              "another line hidden",
              t => t |> caret(8, 5) |> Live.act(Probe(ToggleManual)),
              true,
            ),
            (
              "Auto Probe only at the caret's definition",
              t => Live.calculate(~autoprobe_mode=Caret, ~is_edited=false, t),
              true,
            ),
          ],
          ~f=((msg, change, stays)) =>
          check(bool, msg, stays, pinned(change(t)))
        );
      },
    ),
    test_case(
      "A pin stays when Auto Probe follows the caret into the function pinned",
      `Quick,
      () => {
        let caret = Haz3lcore.AutoProbe.Caret;
        let move = (row, col) =>
          Live.act(
            ~autoprobe_mode=caret,
            Move(Point(Live.point(row, col), None)),
          );
        /* the caret at clamp(-45), the only line with a probe */
        let at_call =
          Live.load(clamp)
          |> move(8, 5)
          |> Live.finish(~autoprobe_mode=caret);
        let call = Live.sample(8, 0, at_call);
        /* as P does on a line in the function; on the call's own line it makes
           the probe there the user's */
        let pinned =
          Live.act(
            ~autoprobe_mode=caret,
            Project(SampleFocus(TogglePin(call_of(call)))),
            at_call,
          );
        let inside =
          pinned |> move(1, 5) |> Live.finish(~autoprobe_mode=caret);
        check(
          bool,
          "no probe at the call",
          false,
          Haz3lcore.SampleFocusPerform.has_probe(
            call.syntax_id,
            cell_zipper(inside.cell),
          ),
        );
        check(
          option(list(testable(Id.pp, Id.equal))),
          "the pin",
          Some(call_of(call)),
          Live.focus(inside).pinned,
        );
        Live.shows(inside, [(0, "-45"), (4, "0"), (5, "⍟")]);
      },
    ),
    test_case(
      "A pin set inside a function stays when the caret goes to another",
      `Quick,
      () => {
        let t = At_caret.in_f(two_functions);
        let call = enclosing_call(Live.sample(1, 0, t));
        let pinned = At_caret.pin(call, t);
        check(int, "a pin starts no run", 0, List.length(pinned.queued^));
        let in_g = pinned |> At_caret.move(5, 5);
        At_caret.has_pin("before the run", Some(call), in_g);
        let in_g = At_caret.finish(in_g);
        At_caret.has_pin("in g", Some(call), in_g);
        Live.shows(in_g, [(5, "⍟"), (6, "⍟")]);
        check(
          list(option(string)),
          "the bar names the pinned call",
          [Some("f")],
          {
            let ed = Live.editor(in_g);
            Shown.of_run(ed.z.refractors.sample_focus, ed.dynamics).bar
            |> List.map(~f=(f: CallStack.frame) => f.name);
          },
        );
        /* an edit there runs f(5) no more than it must */
        let edited =
          in_g
          |> At_caret.retype(~row=5, ~from=12, ~until=14, "20")
          |> At_caret.finish;
        At_caret.has_pin("g edited", Some(call), edited);
        let back = edited |> At_caret.move(1, 5) |> At_caret.finish;
        At_caret.has_pin("back in f", Some(call), back);
        Live.shows(back, [(1, "6"), (2, "12")]);
        /* unpinned in g, no probe tells of f(5), and the focus is g's */
        let unpinned = in_g |> At_caret.pin(call);
        check(int, "nor does unpinning", 0, List.length(unpinned.queued^));
        At_caret.has_pin("unpinned", None, unpinned);
        Live.shows(unpinned, [(5, "11"), (6, "33")]);
      },
    ),
    test_case(
      "A pin ends with its call, also where no probe looks",
      `Quick,
      () => {
        /* rows: 0 c, 2 a, 3 a * 2, 6 b, 7 b * 3, 9 r */
        let t =
          At_caret.in_f(
            ~row=2,
            "let c = true in\nlet f(x) =\nlet a = x + 1 in\na * 2\nin\nlet g(y) =\nlet b = y + 10 in\nb * 3\nin\nlet r = if c then f(5) else 0 in\nlet s = g(1) in\nr + s",
          );
        let call = enclosing_call(Live.sample(2, 0, t));
        let in_g =
          t |> At_caret.pin(call) |> At_caret.move(6, 5) |> At_caret.finish;
        At_caret.has_pin("in g", Some(call), in_g);
        let set_c = (~from, ~until, value) =>
          At_caret.retype(~row=0, ~from, ~until, value);
        let off = in_g |> set_c(~from=8, ~until=12, "false");
        At_caret.has_pin("until the next result", Some(call), off);
        /* the call is back before any run was without it */
        let on = t =>
          t |> set_c(~from=8, ~until=13, "true") |> At_caret.finish;
        At_caret.has_pin("no run was without it", Some(call), on(off));
        let gone = At_caret.finish(off);
        At_caret.has_pin("c is false", None, gone);
        At_caret.has_pin("an ended pin does not come back", None, on(gone));
        /* the call deleted: typed again, it is another one */
        let deleted =
          in_g |> At_caret.retype(~row=9, ~from=18, ~until=22, "7");
        At_caret.has_pin("f(5) deleted", None, At_caret.finish(deleted));
        At_caret.has_pin(
          "f(5) typed anew",
          None,
          in_g
          |> At_caret.retype(~row=9, ~from=18, ~until=22, "f(5)")
          |> At_caret.finish,
        );
        /* with another argument it is the same */
        At_caret.has_pin(
          "f(6)",
          Some(call),
          in_g
          |> At_caret.retype(~row=9, ~from=20, ~until=21, "6")
          |> At_caret.finish,
        );
      },
    ),
    test_case(
      "A pin stays while Auto Probe is at a definition without lines",
      `Quick,
      () => {
        let t =
          At_caret.in_f(
            ~row=2,
            "type T = + C(Int) in\nlet f(x) =\nx + 1\nin\nf(1)",
          );
        let call = enclosing_call(Live.sample(2, 0, t));
        let at_type =
          t |> At_caret.pin(call) |> At_caret.move(0, 5) |> At_caret.finish;
        At_caret.has_pin("at the type", Some(call), at_type);
        let back = at_type |> At_caret.move(2, 5) |> At_caret.finish;
        At_caret.has_pin("and back in f", Some(call), back);
      },
    ),
    test_case(
      "A run is due that ends only a call remembered below the focus",
      `Quick,
      () => {
        let ed = load(clamp);
        let is_due = z =>
          Haz3lcore.ProbeFocus.is_due(
            ~run=Finished(ed.targets),
            ~autoprobe_mode=All,
            ~dynamics=ed.dynamics,
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
            z,
          );
        let z = click(ed, ed.z, 0, 0);
        check(bool, "a focus that ran", false, is_due(z));
        let with_gone =
          Haz3lcore.SampleFocusPerform.update(z, focus =>
            {
              ...focus,
              calls: [Id.mk(), ...focus.calls],
            }
          );
        check(
          bool,
          "and a deeper call that did not",
          true,
          is_due(with_gone),
        );
      },
    ),
    test_case(
      "A call pinned while a run is under way that does not look for it",
      `Quick,
      () => {
        let t = At_caret.in_f(two_functions);
        let call = enclosing_call(Live.sample(1, 0, t));
        /* the run for g's lines has started, and those of f are still known */
        let in_g = t |> At_caret.move(5, 5);
        let pinned = At_caret.pin(call, in_g);
        check(int, "one run", 1, List.length(pinned.queued^));
        let t = At_caret.finish(pinned);
        At_caret.has_pin("it does not say", Some(call), t);
        check(int, "so another looks", 1, List.length(t.queued^));
        let t = At_caret.finish(t);
        At_caret.has_pin("the call was made", Some(call), t);
        check(int, "and no more", 0, List.length(t.queued^));
        /* the same, with the call deleted */
        let t =
          At_caret.in_f(two_functions)
          |> At_caret.retype(~row=8, ~from=8, ~until=12, "7");
        let t = At_caret.pin(call, t) |> At_caret.finish |> At_caret.finish;
        At_caret.has_pin("the call was not made", None, t);
        check(int, "and that is all", 0, List.length(t.queued^));
      },
    ),
    test_case(
      "A result kept from a run without the pin does not end it",
      `Quick,
      () => {
        let t = At_caret.in_f(two_functions);
        let call = enclosing_call(Live.sample(1, 0, t));
        let in_g =
          t |> At_caret.pin(call) |> At_caret.move(5, 5) |> At_caret.finish;
        /* unpinned, f(5) evaluated with a probe, and then with none: its result
           is kept, and nothing says that the call was made */
        let without =
          in_g
          |> At_caret.pin(call)
          |> At_caret.move(1, 5)
          |> At_caret.finish
          |> At_caret.move(5, 5)
          |> At_caret.finish;
        At_caret.has_pin("unpinned", None, without);
        /* undo brings back the pin, with what the last run kept */
        let restored = {
          ...without,
          cell: {
            ...without.cell,
            editor: in_g.cell.editor,
          },
        };
        let t = restored |> Live.pass(~autoprobe_mode=Caret);
        let t = List.is_empty(t.queued^) ? t : At_caret.finish(t);
        At_caret.has_pin("the pin", Some(call), t);
      },
    ),
    test_case(
      "Under probe_all, a streamed result without the pin does not end it",
      `Quick,
      () => {
        /* rows: 0 h, 1 g, 2 t, 3 s */
        let code = "let h = fun s -> string_length(s) in\nlet g(y) = y + 1 in\nlet t = map([\"a\", \"bb\"], h) in\nlet s = g(1) in\n(t, s)";
        let t = Live.load(~probe_all=true, code);
        let h_call = enclosing_call(Live.sample(0, 0, t));
        /* edit h to builtin string_length: the call inside map has no user AST
           nodes, so only Pin records it; stream so t enters incr_eval without Pin */
        let edited =
          Live.retype(~row=0, ~from=8, ~until=33, "string_length", t);
        let streamed = Live.stream(~steps=500, edited);
        let pinned =
          Live.act(Project(SampleFocus(TogglePin(h_call))), streamed);
        let after2 = Live.finish(pinned);
        At_caret.has_pin("run 3 queued", Some(h_call), after2);
        let after3 = Live.finish(after2);
        At_caret.has_pin(
          "builtin call inside map stays pinned",
          Some(h_call),
          after3,
        );
        /* also verify Sample.Map.dominated never drops a nested Pin sample */
        let top_frame: CallStack.frame = {
          id: Id.mk(),
          name: Some("f"),
          fn_def_id: None,
        };
        let inner_frame: CallStack.frame = {
          id: Id.mk(),
          name: Some("h"),
          fn_def_id: None,
        };
        let top_pin = Sample.mk_pinned(~step=1, ~frame=top_frame, []);
        let nested_pin =
          Sample.mk_pinned(~step=2, ~frame=inner_frame, [top_frame]);
        let probes =
          Sample.Map.extend(top_pin.syntax_id, top_pin, Sample.Map.empty);
        check(
          bool,
          "nested Pin is not dominated by top-level Pin at Id.invalid",
          false,
          Sample.Map.dominated(nested_pin, probes),
        );
      },
    ),
    test_case(
      "Replacing an inner call site of a nested or map pin ends the pin",
      `Quick,
      () => {
        /* 1. Nested call inside a separate helper: probe on row 5 is on `1 + h(x)` */
        let code = "let h(z) =\nlet c = z + 1 in\nc * 2\nin\nlet f(x) =\nlet a = 1 + h(x) in\na * 3\nin\nlet g(y) =\nlet b = y + 10 in\nb * 4\nin\nlet r = f(5) in\nlet s = g(1) in\nr + s";
        let t = At_caret.in_f(~row=1, code);
        let call = enclosing_call(Live.sample(1, 0, t));
        let in_f =
          t |> At_caret.pin(call) |> At_caret.move(5, 5) |> At_caret.finish;
        At_caret.has_pin("in f", Some(call), in_f);
        let retyped =
          in_f
          |> At_caret.retype(~row=5, ~from=12, ~until=16, "h(x)")
          |> At_caret.finish;
        At_caret.has_pin("h(x) typed anew ends pin", None, retyped);
        /* 2. Inner call inside an inline lambda passed to map */
        let code_map = "let double(x) =\nx * 2\nin\nlet r = map([1, 2], fun n ->\n1 + double(n)\n) in\nr";
        let t = At_caret.in_f(~row=1, code_map);
        let call = enclosing_call(Live.sample(1, 0, t));
        let in_r =
          t |> At_caret.pin(call) |> At_caret.move(4, 5) |> At_caret.finish;
        At_caret.has_pin("in map lambda", Some(call), in_r);
        let retyped =
          in_r
          |> At_caret.retype(~row=4, ~from=4, ~until=13, "double(n)")
          |> At_caret.finish;
        At_caret.has_pin("double(n) typed anew ends pin", None, retyped);
      },
    ),
    test_case(
      "Pin checking does not grow quadratically with recursion depth",
      `Slow,
      check_pin_work(2000),
    ),
    test_case(
      "An arrow goes from ⊖ where a click does, and else along the line",
      `Quick,
      () => {
        /* clamp(-45): row 5 is a gap, with a sample of clamp(92) */
        let t = Live.load(clamp) |> Live.click(0, 1);
        Live.shows(t, [(0, "-45"), (5, "⊖")]);
        let arrow = (row, offset) => {
          let ed = Live.editor(t);
          Haz3lcore.ProbeProj.arrow_target(
            line(ed, ed.z, probe_on_row(ed, row)),
            offset,
          )
          |> Option.map(~f=(s: Sample.t) =>
               Test_Evaluator_Probes.format_sample_value(s.value)
             );
        };
        List.iter(
          [
            ("left on ⊖", 5, 1, Some("92")),
            ("right on ⊖", 5, (-1), Some("92")),
            ("left on -45", 0, 1, Some("150")),
            ("right on -45", 0, (-1), Some("92")),
            ("left at the end of row 7", 7, 1, None),
            ("right at the end of row 7", 7, (-1), None),
          ],
          ~f=((msg, row, offset, expected)) =>
          check(option(string), msg, expected, arrow(row, offset))
        );
      },
    ),
    test_case(
      "The argument of a partial application keeps its one sample over an edit",
      `Quick,
      () => {
        let off = Haz3lcore.AutoProbe.Off;
        let samples = t =>
          switch (cell_zipper(t.Live.cell).refractors.manuals) {
          | [(id, _)] => List.length(samples_of(Live.editor(t), id))
          | _ => fail("expected one probe")
          };
        let t =
          Live.load(
            "let f = fun x -> x in\nlet p = f(_) in\np(^^probe(5));\n1",
          )
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=false);
        check(int, "at first", 1, samples(t));
        /* so that 5 is reused, where p(5) is evaluated anew */
        let act = Live.act(~autoprobe_mode=off);
        let t =
          t
          |> act(Move(Point(Live.point(0, 18), None)))
          |> act(Insert("+"))
          |> act(Insert("1"))
          |> Live.finish(~autoprobe_mode=off);
        check(int, "after an edit of f", 1, samples(t));
      },
    ),
    test_case(
      "Focusing a fold leaves a waiting request alone",
      `Quick,
      () => {
        let t =
          Live.load(clamp)
          |> Live.click(7, 0)
          |> Live.click(0, 0)
          |> Live.caret_to(7, 3)
          |> Live.act(Project(SetIndicated(Specific(Fold))))
          |> Live.finish;
        Live.shows(t, [(0, "150"), (4, "⊖")]);
        let t = Live.retype(~row=4, ~from=7, ~until=8, "7", t);
        let waiting = Live.request(t);
        check(bool, "a request", true, Option.is_some(waiting));
        let t = Live.act(Project(Focus(0, Fold, None)), t);
        check(
          bool,
          "still waits",
          true,
          Option.equal(
            Haz3lcore.Refractors.equal_pending_probe_cursor,
            waiting,
            Live.request(t),
          ),
        );
        Live.shows(Live.finish(t), [(0, "-45"), (4, "7")]);
      },
    ),
    test_case(
      "What a run settles, in every combination of pin, focus, request and caret",
      `Slow,
      () => {
        /* THE LIFE OF ... and WHEN A RUN ENDS, for a run without clamp(150).
           The three calls are on rows 7 to 9; each reaches these rows: */
        let ed = load(clamp);
        let gone = 7;
        let reached =
          fun
          | 7 => [0, 1, 2]
          | 8 => [0, 1, 3, 4]
          | _ => [0, 1, 3, 5];
        let mem = (l, row) => List.mem(l, row, ~equal=Int.equal);
        let gone_id = probe_on_row(ed, gone);
        let dynamics =
          Id.Map.map(ed.dynamics, ~f=samples =>
            List.filter(samples, ~f=(s: Sample.t) =>
              !Id.equal(s.syntax_id, gone_id)
              && !
                   List.exists(s.call_stack, ~f=(f: CallStack.frame) =>
                     Id.equal(f.id, gone_id)
                   )
            )
          );
        let ran = row => mem(reached(8) @ reached(9), row);
        let stack_of = call => {
          let k = call - 7;
          enclosing_call(
            List.nth_exn(samples_of(ed, probe_on_row(ed, 0)), k),
          );
        };
        let set = (z, f) => Haz3lcore.Zipper.update_refractors(z, f);
        let off_the_lines = 6;
        List.iter(
          [
            (`No_focus, None),
            (`In(8), Some(8)),
            (`In(gone), Some(gone)),
            /* at the top level, with the call that is gone remembered */
            (`Above(gone), None),
          ],
          ~f=((focus, focused)) =>
          List.iter([None, Some(8), Some(gone)], ~f=pin =>
            List.iter(
              [
                None,
                ...List.concat_map(
                     [Haz3lcore.Refractors.Explicit, Fill_gap, If_lost],
                     ~f=kind =>
                     [Some((kind, 0)), Some((kind, 2)), Some((kind, 4))]
                   ),
              ],
              ~f=request =>
              List.iter([5, 2, off_the_lines], ~f=caret =>
                List.iter(
                  [Dynamics.Finished(ed.targets), Stopped, Unsettled],
                  ~f=run => {
                    let reachable =
                      switch (pin, request) {
                      /* under a pin only the user requests */
                      | (Some(_), Some((Fill_gap | If_lost, _))) => false
                      | (Some(_), Some((Explicit, _)) | None)
                      | (None, _) => true
                      };
                    if (reachable) {
                      let z =
                        switch (
                          Haz3lcore.Move.to_point(
                            ~measured=ed.syntax.measured,
                            ~goal=Live.point(caret, 1),
                            ed.z,
                          )
                        ) {
                        | Some(z) => z
                        | None => fail("no caret")
                        };
                      let z =
                        switch (focus) {
                        | `No_focus => z
                        | `In(call) => click(ed, z, 0, call - 7)
                        | `Above(call) => bar(click(ed, z, 0, call - 7), -1)
                        };
                      let z =
                        set(z, r =>
                          {
                            ...r,
                            sample_focus: {
                              ...r.sample_focus,
                              pinned: Option.map(pin, ~f=stack_of),
                            },
                            pending_probe_cursor:
                              Option.map(
                                request,
                                ~f=((kind, row)): Haz3lcore.Refractors.pending_probe_cursor =>
                                {
                                  ids: [probe_on_row(ed, row)],
                                  kind,
                                }
                              ),
                          }
                        );
                      let before = z.refractors.sample_focus;
                      let (finished, ended) =
                        switch (run) {
                        | Finished(_) => (true, true)
                        | Stopped => (false, true)
                        | Unsettled => (false, false)
                        };
                      let is_gone = Option.equal(Int.equal, Some(gone));
                      /* 1 */
                      let pin' = finished && is_gone(pin) ? None : pin;
                      /* 2 */
                      let had = !Poly.equal(focus, `No_focus);
                      let dies =
                        had && !Option.equal(Int.equal, focused, Some(8));
                      let focus' =
                        finished && dies
                          ? Option.is_some(pin') ? `Pinned : `None
                          : had ? `Same : `None;
                      let lost = Poly.equal(focus', `None) || dies;
                      /* 3 */
                      let shown = row =>
                        ran(row)
                        && Option.for_all(pin', ~f=pin =>
                             pin != gone && mem(reached(pin), row)
                           );
                      let (focus', waits) =
                        switch (request) {
                        | None => (focus', false)
                        /* the line that has the focus */
                        | Some((Explicit, 0))
                            when
                              !ended
                              && Poly.equal(focus, `In(8))
                              && !is_gone(pin) => (
                            focus',
                            false,
                          )
                        | Some(_) when !ended => (focus', true)
                        | Some((Explicit, row)) =>
                          shown(row)
                            ? (`Line(row), false) : (focus', !finished)
                        | Some((Fill_gap, _)) when !finished => (
                            focus',
                            true,
                          )
                        | Some((Fill_gap, row)) =>
                          let is_gap =
                            Poly.equal(focus', `None)
                            || !mem(reached(8), row);
                          (
                            shown(row) && is_gap ? `Line(row) : focus',
                            false,
                          );
                        | Some((If_lost, row)) =>
                          lost
                            ? (ran(row) ? `Line(row) : `None, false)
                            : (focus', false)
                        };
                      /* 4 */
                      let focus' =
                        finished
                        && had
                        && !waits
                        && Poly.equal(focus', `None)
                        && caret != off_the_lines
                        && ran(caret)
                          ? `Line(caret) : focus';
                      let z = effects(~run, ~dynamics, ed, z);
                      let after = z.refractors.sample_focus;
                      let msg =
                        sprintf(
                          "focus %s, pin %s, request %s, caret %d, %s",
                          switch (focus) {
                          | `No_focus => "none"
                          | `In(n) => sprintf("in %d", n)
                          | `Above(n) => sprintf("above %d", n)
                          },
                          Option.value_map(
                            pin,
                            ~default="none",
                            ~f=Int.to_string,
                          ),
                          switch (request) {
                          | None => "none"
                          | Some((kind, row)) =>
                            sprintf(
                              "%s %d",
                              Haz3lcore.Refractors.show_request_kind(kind),
                              row,
                            )
                          },
                          caret,
                          finished
                            ? "finished" : ended ? "stopped" : "running",
                        );
                      check(
                        option(list(testable(Id.pp, Id.equal))),
                        msg ++ ": the pin",
                        Option.map(pin', ~f=stack_of),
                        after.pinned,
                      );
                      check(
                        bool,
                        msg ++ ": a request waits",
                        waits,
                        Option.is_some(z.refractors.pending_probe_cursor),
                      );
                      let has_focus = Sample.Focus.is_set(after);
                      check(
                        string,
                        msg ++ ": the focus",
                        switch (focus') {
                        | `None => "none"
                        | `Same => "same"
                        | `Pinned => "the pinned call"
                        | `Line(row) => sprintf("on row %d", row)
                        },
                        switch (focus', after.probe) {
                        | (`Line(_), Some(probe)) =>
                          List.find([0, 2, 4, 5], ~f=row =>
                            Id.equal(probe_on_row(ed, row), probe)
                          )
                          |> Option.value_map(
                               ~default="elsewhere",
                               ~f=sprintf("on row %d"),
                             )
                        | (_, None) when !has_focus => "none"
                        | (`Pinned, None)
                            when
                              Option.equal(
                                List.equal(Id.equal),
                                after.pinned,
                                Some(after.calls),
                              ) => "the pinned call"
                        | (_, probe)
                            when
                              Option.equal(Id.equal, probe, before.probe)
                              && List.equal(
                                   Id.equal,
                                   after.calls,
                                   before.calls,
                                 ) => "same"
                        | _ => "elsewhere"
                        },
                      );
                    };
                  },
                )
              )
            )
          )
        );
      },
    ),
    test_case(
      "Unpinned during a run, the line the caret was on then takes the focus",
      `Quick,
      () => {
        let t =
          Live.load(
            "let f(x) = x + 1 in\n\nlet a = f(1) in\nlet b = f(2) in\n(a, b)",
          )
          |> Live.click(2, 0)
          |> Live.pin_call(2, 0)
          |> Live.retype(~row=2, ~from=8, ~until=12, "0")
          |> Live.caret_to(3, 9)
          |> Live.unpin
          |> Live.caret_to(1, 0)
          |> Live.finish;
        check(
          option(testable(Id.pp, Id.equal)),
          "the focus is on f(2)",
          Some(probe_on_row(Live.editor(t), 3)),
          Live.focus(t).probe,
        );
      },
    ),
    test_case(
      "A finished run is judged as soon as the statics left behind catch up",
      `Quick,
      () => {
        /* undo can restore a state whose run has finished, but whose refresh
           has come and gone */
        let t =
          Live.load(clamp)
          |> Live.click(0, 0)
          |> Live.pin_enclosing_call(0, 0)
          |> Live.retype(~row=7, ~from=0, ~until=10, "1")
          |> Live.act(~statics_mode=Defer, Insert(" "))
          |> Live.finish;
        let pinned = t => Option.is_some(Live.focus(t).pinned);
        check(
          bool,
          "statics are behind",
          true,
          Haz3lcore.CachedStatics.outdated(t.cell.editor.statics),
        );
        check(bool, "the pin waits", true, pinned(t));
        Live.refresh_waits := false;
        let t = Live.pass(t);
        check(bool, "no run follows", true, List.is_empty(t.queued^));
        check(bool, "the pin has ended", false, pinned(t));
      },
    ),
    test_case(
      "Auto Probe turned on with the caret after `in` starts from that line",
      `Quick,
      () => {
        let off = Haz3lcore.AutoProbe.Off;
        List.iter(
          /* on the call, after `in`, and before the `let` */

            [11, 16, 0],
            ~f=col => {
              let t =
                Live.load(
                  "let g(y) =\n  y * 2\nin\nlet r1 = g(3) in\nlet r2 = g(7) in\n(r1, r2)",
                )
                |> Live.act(Project(SampleFocus(Reset)))
                |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
                |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
                |> Live.finish(~autoprobe_mode=off)
                |> Live.act(
                     ~autoprobe_mode=off,
                     Move(Point(Live.point(4, col), None)),
                   )
                |> Live.pass
                |> Live.finish;
              Live.shows(t, [(0, "7"), (1, "14"), (4, "14")]);
            },
          );
      },
    ),
    test_case(
      "Caret to All asks for nothing in a program that is one definition",
      `Quick,
      () => {
        let act = mode =>
          Live.act(
            ~autoprobe_mode=mode,
            Move(Point(Live.point(0, 0), None)),
          );
        let t =
          Live.load("1 + 2")
          |> act(Caret)
          |> act(Caret)
          |> Live.act(~autoprobe_mode=Caret, Project(SampleFocus(Reset)));
        let anchors = t => Live.editor(t).z.refractors.autoprobe_target;
        let caret_anchors = anchors(t);
        let t = act(All, t);
        check(
          bool,
          "the same lines",
          true,
          List.equal(Id.equal, caret_anchors, anchors(t)),
        );
        check(bool, "a focus", false, Option.is_some(Live.focus(t).probe));
      },
    ),
    test_case(
      "Pinned with no focus, the pinned call's own line shows it",
      `Quick,
      () => {
        let no_focus =
          Live.load(two_callers) |> Live.act(Project(SampleFocus(Reset)));
        let call = probe_on_row(Live.editor(no_focus), 8);
        let pinned = Live.pin_call(8, 0, no_focus);
        Live.shows(pinned, [(0, "5"), (6, "\"pos\"")]);
        let ed = Live.editor(pinned);
        check(
          option(string),
          "the pinned call's line",
          Some("\"pos\""),
          snd(selection(ed, ed.z, call))
          |> Option.map(~f=(s: Sample.t) =>
               Test_Evaluator_Probes.format_sample_value(s.value)
             ),
        );
        /* also when only the pin is set */
        let ed = Live.editor(no_focus);
        let z =
          Haz3lcore.SampleFocusPerform.update_pinned_call(ed.z, _ =>
            Live.focus(pinned).pinned
          );
        shows(ed, z, 8, "\"pos\"");
        shows(ed, z, 0, "5");
      },
    ),
    test_case(
      "P on a pinned call's line unpins it",
      `Quick,
      () => {
        let pinned = (t): option(int) =>
          Option.map(Live.focus(t).pinned, ~f=List.length);
        let check_pin = (msg, expected, t) =>
          check(option(int), msg, expected, pinned(t));
        let t = Live.load("let f(x) =\n  x + 1\nin\nf(1);\nf(2)");
        let t = t |> Live.click(3, 0) |> Live.press_p;
        check_pin("f(1) is pinned", Some(1), t);
        check_pin("and unpinned", None, Live.press_p(t));
        /* a recursive call: fact(1), called by fact(2) */
        let t =
          Live.load(
            "let fact(n) =\n  if n == 0\n  then 1\n  else\n    let sub = fact(n - 1) in\n    n * sub\nin\nfact(3)",
          );
        let ed = Live.editor(t);
        let id = probe_on_row(ed, 4);
        let (k, in_fact_2) =
          List.findi_exn(samples_of(ed, id), ~f=(_, s: Sample.t) =>
            List.length(s.call_stack) == 2
          );
        let t = t |> Live.click(4, k) |> Live.press_p;
        check_pin("fact(1) is pinned", Some(3), t);
        check_pin(
          "and unpinned by its own sample",
          None,
          Live.act(pin_action(in_fact_2), t),
        );
        check_pin("and by P on it, which it shows", None, Live.press_p(t));
        check_pin(
          "in fact(1), the line shows its call of fact(0)",
          Some(4),
          t |> Live.bar(2) |> Live.press_p,
        );
        check_pin(
          "from a line inside fact(1), which is no call",
          None,
          t |> Live.caret_to(1, 4) |> Live.press_p,
        );
      },
    ),
    test_case(
      "The lines of a partially applied function show its call",
      `Quick,
      () => {
        let t =
          Live.load(
            "let add(x, y) =\n  let s = x + y in\n  s\nin\nlet p = add(10, _) in\np(5)",
          );
        let body = [(0, "(10, 5)"), (1, "15"), (2, "15"), (5, "15")];
        Live.shows(Live.act(Project(SampleFocus(Reset)), t), body);
        let t = Live.click(5, 0, t);
        Live.shows(t, body);
        Live.shows(Live.press_p(t), List.take(body, 3));
      },
    ),
    test_case(
      "⊖ goes to the nearest sample: the same test's, not the first one's",
      `Quick,
      () => {
        /* rows: 0 nums, 1 acc and xs, 3 [], 4 the rule for ::, 7 go(0, nums) */
        let t =
          Live.load(
            "let sum(nums) =\n  let go = fun (acc, xs) ->\n    case xs\n    | [] => acc\n    | x::rest => go(acc + x, rest)\n    end\n  in\n  go(0, nums)\nin\ntest sum([1, 2, 3]) == 6 end;\ntest sum([5]) == 5 end",
          )
          |> Live.click(0, 1);
        Live.shows(t, [(0, "[5]"), (3, "⊖")]);
        let id = probe_on_row(Live.editor(t), 3);
        /* with an arrow, or by an edit of the line */
        let in_second_test = [(0, "[5]"), (3, "5")];
        Live.shows(Live.focus_probe(id, t), in_second_test);
        let edited =
          t
          |> Live.caret_to(3, 15)
          |> Live.act(Insert(" "))
          |> Live.act(Insert("+"))
          |> Live.act(Insert(" "))
          |> Live.act(Insert("0"))
          |> Live.finish;
        Live.shows(edited, in_second_test);
      },
    ),
    test_case(
      "Moved up out of a recursion, its helper shows with the call shown",
      `Quick,
      () => {
        /* rows: 1 v * 10, 3 n, 5 then, 6 else, 9 g(x), 11 f(2) */
        let t =
          Live.load(
            "let h(v) =\n  v * 10\nin\nlet g(n) =\n  if n == 0\n  then 0\n  else h(n) + g(n - 1)\nin\nlet f(x) =\n  g(x)\nin\nf(2)",
          )
          |> Live.click(5, 0);
        Live.shows(t, [(1, "⊖"), (3, "0"), (5, "0"), (6, "⊖")]);
        /* in f(2): g shows its outermost call, with the call of h in it */
        let in_f = [(1, "20"), (3, "2"), (5, "⊖"), (6, "30")];
        Live.shows(Live.bar(0, t), in_f);
        Live.shows(Live.click(11, 0, t), in_f);
      },
    ),
    test_case(
      "A call edited to another function's is that function's",
      `Quick,
      () => {
        /* rows: 1 n + 1, 4 a(n), 6 the call */
        let t =
          Live.load("let a(n) =\n  n + 1\nin\nlet b(n) =\n  a(n)\nin\na(1)")
          |> Live.click(1, 0);
        let names = t =>
          List.map(
            Shown.of_run(Live.focus(t), Live.editor(t).dynamics).bar,
            ~f=(f: CallStack.frame) =>
            Option.value(f.name, ~default="?")
          );
        check(list(string), "in the call of a", ["a"], names(t));
        let t = Live.retype(~row=6, ~from=0, ~until=1, "b", t) |> Live.finish;
        check(list(string), "then of b", ["b"], names(t));
        Live.shows(t, [(1, "2"), (4, "2"), (6, "2")]);
      },
    ),
    test_case(
      "A line left with the focus bar is come back to with an arrow",
      `Quick,
      () => {
        let t =
          Live.load(
            "let go(n) =\n  if n == 0\n  then 0\n  else go(n - 1)\nin\ngo(2)",
          )
          |> Live.click(2, 0);
        let id = probe_on_row(Live.editor(t), 2);
        let up = Live.bar(0, t);
        Live.shows(up, [(0, "2"), (2, "⊖")]);
        Live.shows(Live.focus_probe(id, up), [(0, "0"), (2, "0")]);
        /* where the sample was clicked, the focus stays */
        Live.same_focus("on it", t, Live.focus_probe(id, t));
      },
    ),
    test_case(
      "A line that an edit keeps its call from is come to with an arrow",
      `Quick,
      () => {
        let t = Live.load(clamp) |> Live.click(2, 0);
        Live.shows(t, [(0, "150"), (2, "100")]);
        let id = probe_on_row(Live.editor(t), 2);
        /* 150 becomes 10; row 8's -45 becomes 450 */
        let t =
          t
          |> Live.retype(~row=8, ~from=6, ~until=9, "450")
          |> Live.retype(~row=7, ~from=6, ~until=9, "10")
          |> Live.finish;
        Live.shows(t, [(0, "10"), (2, "⊖")]);
        Live.shows(Live.focus_probe(id, t), [(0, "450"), (2, "100")]);
      },
    ),
    test_case(
      "A pin stays when the last probe in its call is taken away",
      `Quick,
      () => {
        let off = Haz3lcore.AutoProbe.Off;
        let act = Live.act(~autoprobe_mode=off);
        let probe = (row, col, t) =>
          t
          |> act(Move(Point(Live.point(row, col), None)))
          |> act(Probe(ToggleManual));
        let t =
          Live.load(
            "let f(x) =\n  let _ = print(x) in\n  x + 1\nin\nlet a = f(1) in\nlet b = 2 + 2 in\na + b",
          )
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=false)
          |> probe(2, 5)
          |> probe(5, 11)
          |> Live.finish(~autoprobe_mode=off);
        let ed = Live.editor(t);
        let in_f =
          /* not the print's, which is in a call of its own */
          List.concat_map(
            cell_zipper(t.cell).refractors.manuals, ~f=((id, _)) =>
            samples_of(ed, id)
          )
          |> List.find_exn(~f=(s: Sample.t) => !List.is_empty(s.call_stack));
        let pinned =
          act(Project(SampleFocus(TogglePin(enclosing_call(in_f)))), t);
        check(
          bool,
          "f(1) is pinned",
          true,
          Option.is_some(Live.focus(pinned).pinned),
        );
        let t = pinned |> probe(2, 5) |> Live.finish(~autoprobe_mode=off);
        /* the program makes the call as before, and the user has not ended it */
        check(
          bool,
          "also when no probe is left in it",
          true,
          Option.is_some(Live.focus(t).pinned),
        );
      },
    ),
    test_case(
      "On a pinned recursive call's line: its other calls, by arrow and by click",
      `Quick,
      () => {
        /* rows: 0 n, 4 sub's call, whose samples are fact(0), fact(1) and
           fact(2), 5 n * sub */
        let fact_sub = {|let fact(n) =
  if n == 0
  then 1
  else
    let sub = fact(n - 1) in
    n * sub
in
fact(3)|};
        let loaded = Live.load(fact_sub);
        /* before a pin makes it a probe of the user's */
        let id = probe_on_row(Live.editor(loaded), 4);
        let at = t => {
          let ed = Live.editor(t);
          line(ed, ed.z, id);
        };
        let click = sample =>
          Live.act(
            Project(
              SampleFocus(Capture(Sample.capture_of_sample(sample))),
            ),
          );
        List.iter(
          [0, 1],
          ~f=k => {
            let t = Live.pin_call(4, k, loaded);
            /* the pinned call's own sample, then the others */
            List.iter(
              [k, 0, 1, 2],
              ~f=k' => {
                let msg = sprintf("fact(%d) pinned, fact(%d) clicked", k, k');
                let t = click(List.nth_exn(at(t).samples, k'), t);
                check(option(int), msg, Some(k'), at(t).index);
                check(
                  bool,
                  msg ++ ", with the focus",
                  true,
                  at(t).has_focus,
                );
                /* the other lines stay in the pinned call */
                Live.shows(t, [(0, Int.to_string(k))]);
              },
            );
          },
        );
        /* fact(0) pinned: its line has no sample in it, and ⊖ goes to one */
        let t = Live.pin_call(4, 0, loaded);
        check(option(int), "⊖", None, at(t).index);
        let t = click(Option.value_exn(at(t).goes_to), t);
        check(bool, "clicked, it shows it", true, at(t).has_focus);
      },
    ),
    test_case(
      "A call edited into a constructor is no call: its pin and focus end",
      `Quick,
      () => {
        let program = {|type T = + C(Int) in
let f(x) =
  x + 1
in
f(1);
f(2)|};
        List.iter(
          [
            /* no edit asks for its line under a pin: the caret's has it */
            (Live.pin_call(4, 0), 5),
            (Live.click(4, 0), 4),
            (Live.click(2, 0), 4),
          ],
          ~f=((choose, row)) => {
            let loaded = Live.load(program);
            let line = probe_on_row(Live.editor(loaded), row);
            let t =
              loaded
              |> choose
              |> Live.retype(~row=4, ~from=0, ~until=1, "C")
              |> Live.caret_to(5, 0)
              |> Live.finish;
            check(
              bool,
              "no pin",
              true,
              Option.is_none(Live.focus(t).pinned),
            );
            check(
              option(testable(Id.pp, Id.equal)),
              "the line that has the focus",
              Some(line),
              Live.focus(t).probe,
            );
            Live.shows(t, [(2, "3"), (5, "3")]);
          },
        );
      },
    ),
    test_case(
      "A clicked call that an edit elsewhere makes a constructor's ends",
      `Quick,
      () => {
        let t =
          Live.load(
            "type T = + C(Int) in\nlet f(x) =\n  x + 1\nin\nlet (g, n) = (f, 1) in\ng(n)",
          )
          |> Live.click(5, 0)
          |> Live.retype(~row=4, ~from=14, ~until=15, "C")
          |> Live.finish;
        check(int, "its line has a sample", 1, Live.n_samples(5, t));
        check(
          option(testable(Id.pp, Id.equal)),
          "but the line edited has the focus",
          Some(probe_on_row(Live.editor(t), 4)),
          Live.focus(t).probe,
        );
      },
    ),
    test_case(
      "A focus at the top level ends when its line stops running",
      `Quick,
      () => {
        /* the then branch, which an edit turns off */
        let t =
          Live.load("let c = true in\nif c\nthen 10\nelse 20")
          |> Live.click(2, 0);
        check(bool, "a focus", true, Sample.Focus.is_set(Live.focus(t)));
        let t = Live.retype(~row=0, ~from=8, ~until=12, "false", t);
        let t = Live.finish(t);
        check(int, "then did not run", 0, Live.n_samples(2, t));
        check(
          option(testable(Id.pp, Id.equal)),
          "the line edited has the focus",
          Some(probe_on_row(Live.editor(t), 0)),
          Live.focus(t).probe,
        );
      },
    ),
    test_case(
      "A pinned call edited to another function's is named after that",
      `Quick,
      () => {
        let t =
          Live.load("let a(n) =\n  n + 1\nin\nlet b(n) =\n  n + 2\nin\na(1)")
          |> Live.pin_call(6, 0)
          |> Live.retype(~row=6, ~from=0, ~until=1, "b")
          |> Live.finish;
        check(
          list(string),
          "on the focus bar",
          ["b"],
          List.map(
            Shown.of_run(Live.focus(t), Live.editor(t).dynamics).bar, ~f=f =>
            Option.value(f.name, ~default="?")
          ),
        );
        Live.shows(t, [(1, "⍟"), (4, "3")]);
      },
    ),
    test_case(
      "Through a typed partial application, one call of a recursion is shown",
      `Quick,
      () => {
        /* rows: 1 the test, 2 and 3 the arms, 8 p(1) */
        let t =
          Live.load(
            {|let go(n, m) =
  if m == 0
  then n
  else go(m - 1, m - 1)
in
let mk: Int -> (Int -> Int) =
  fun a -> go(a, _) in
let p = mk(0) in
p(1)|},
          );
        let arms = t => {
          let ed = Live.editor(t);
          List.map([2, 3], ~f=row => shown(ed, ed.z, row));
        };
        let reset = Live.act(Project(SampleFocus(Reset)), t);
        check(list(string), "the first call's", ["⊖", "0"], arms(reset));
        check(
          list(string),
          "with the call clicked",
          ["⊖", "0"],
          arms(Live.click(8, 0, t)),
        );
      },
    ),
    test_case(
      "Under a pin, the calls of its arguments can be gone into",
      `Quick,
      () => {
        /* rows: 1 x + 1, 2 a * 2, 5 y + 10, 8 g(3), 9 f(..) */
        let t =
          Live.load(
            "let g(x) =\n  let a = x + 1 in\n  a * 2\nin\nlet f(y) =\n  y + 10\nin\nf(\n  g(3)\n)",
          )
          |> Live.pin_call(9, 0);
        Live.shows(t, [(1, "⊖"), (2, "⊖"), (5, "18"), (8, "8")]);
        let bar = t => {
          let shown = Shown.of_run(Live.focus(t), Live.editor(t).dynamics);
          (
            List.map(shown.bar, ~f=f => Option.value(f.name, ~default="?")),
            shown.bar_pin,
          );
        };
        let bar_testable = pair(list(string), option(int));
        check(
          bar_testable,
          "the pin is on the bar",
          (["f"], Some(0)),
          bar(t),
        );
        let in_g = [(1, "4"), (2, "8"), (5, "⊖"), (8, "8")];
        let is_reachable = (row, t) => {
          let ed = Live.editor(t);
          line(ed, ed.z, probe_on_row(ed, row)).is_reachable;
        };
        check(bool, "g is come to with an arrow", true, is_reachable(1, t));
        List.iter(
          [("a line of g", (1, 0)), ("the call of g", (8, 0))],
          ~f=((name, (row, k))) => {
            let t = Live.click(row, k, t);
            Live.shows(t, in_g);
            check(bar_testable, name, (["g"], None), bar(t));
            check(bool, "and f from there", true, is_reachable(5, t));
            Live.shows(Live.click(5, 0, t), [(1, "⊖"), (5, "18")]);
          },
        );
      },
    ),
    test_case(
      "The bar and the colors have the pinned call where the lines have it",
      `Quick,
      () => {
        let shown = t =>
          Shown.of_run(Live.focus(t), Live.editor(t).dynamics);
        /* rows: 1 y + 1, 4 g(x), 6 f(10) */
        let t =
          Live.load("let g(y) =\n  y + 1\nin\nlet f(x) =\n  g(x)\nin\nf(10)")
          |> Live.click(4, 0);
        check(
          option(int),
          "the call of g was clicked",
          Some(2),
          Option.map(shown(t).clicked, ~f=List.length),
        );
        let in_f = Live.sample(4, 0, t);
        let after_step = Live.step_into(6, 0, t);
        let t = Live.press_p(t);
        let { here, clicked, bar_from, bar_pin, _ }: Shown.t = shown(t);
        check(
          pair(int, pair(int, option(int))),
          "you are in the call of g, and not above it",
          (2, (1, Some(1))),
          (List.length(here), (bar_from, bar_pin)),
        );
        check(
          bool,
          "which is not clicked beyond",
          true,
          Option.is_none(clicked),
        );
        /* no sample is chosen after Step into */
        check(
          bool,
          "the steps are those in f",
          true,
          Option.exists(shown(after_step).steps, ~f=((first, last)) =>
            first <= in_f.step_start && last >= in_f.step_end
          ),
        );
      },
    ),
    test_case(
      "A focus on a line at the top level ends with the line's probe",
      `Quick,
      () => {
        let after = change =>
          Live.load("let a = 1 + 2 in\nlet b = 3 + 4 in\na + b")
          |> Live.click(0, 0)
          |> change
          |> Live.finish
          |> Live.focus;
        let hide = Live.act(Probe(ToggleManual));
        check(
          focus_testable,
          "none, as the caret's line has no probe",
          Sample.Focus.init,
          after(hide),
        );
        let row_1 = ref(Id.invalid);
        let focus =
          after(t => {
            row_1 := probe_on_row(Live.editor(t), 1);
            t |> hide |> Live.caret_to(1, 9);
          });
        check(
          option(testable(Id.pp, Id.equal)),
          "or on the line that the caret has come to",
          Some(row_1^),
          focus.probe,
        );
      },
    ),
    test_case(
      "A focus that Auto Probe has left behind ends when it is turned off",
      `Quick,
      () => {
        let mode = Haz3lcore.AutoProbe.Caret;
        let act = Live.act(~autoprobe_mode=mode);
        let caret_to = (row, col) =>
          act(Move(Point(Live.point(row, col), None)));
        let finish = Live.finish(~autoprobe_mode=mode);
        let off = Live.calculate(~autoprobe_mode=Off, ~is_edited=false);
        /* a probe by hand on row 1's 3, which stays */
        let on_a =
          Live.load("let a = 1 + 2 in\nlet b = 3 + 4 in\na + b")
          |> off
          |> Live.act(
               ~autoprobe_mode=Off,
               Move(Point(Live.point(1, 8), None)),
             )
          |> Live.act(~autoprobe_mode=Off, Probe(ToggleManual))
          |> caret_to(0, 9)
          |> finish
          |> Live.click(~autoprobe_mode=mode, 0, 0);
        let (by_hand, _) =
          List.hd_exn(cell_zipper(on_a.cell).refractors.manuals);
        let left = on_a |> caret_to(1, 8) |> finish;
        Live.same_focus("Auto Probe elsewhere: it stays", on_a, left);
        /* no run follows */
        check(
          option(testable(Id.pp, Id.equal)),
          "the caret's line has it",
          Some(by_hand),
          Live.focus(off(left)).probe,
        );
      },
    ),
    test_case(
      "Left with the focus bar, a line of a function is no focus when its call is gone",
      `Quick,
      () => {
        let mode = Haz3lcore.AutoProbe.Caret;
        let act = Live.act(~autoprobe_mode=mode);
        let caret_to = (row, col) =>
          act(Move(Point(Live.point(row, col), None)));
        let finish = Live.finish(~autoprobe_mode=mode);
        /* Auto Probe goes from f to a, so that nothing says that f(a) ran */
        let t =
          Live.load("let a = 1 + 2 in\nlet f(x) =\n  x + 1\nin\nf(a)")
          |> caret_to(2, 7)
          |> finish
          |> Live.click(~autoprobe_mode=mode, 2, 0)
          |> act(Project(SampleFocus(MoveTo([]))))
          |> caret_to(0, 13)
          |> finish;
        check(
          option(testable(Id.pp, Id.equal)),
          "the caret's line has it",
          Some(probe_on_row(Live.editor(t), 0)),
          Live.focus(t).probe,
        );
        check(int, "at the top level", 0, List.length(Live.focus(t).calls));
      },
    ),
    test_case(
      "Unpinning leaves no focus on a line that a stopped run did not come to",
      `Quick,
      () => {
        /* rows: 0 10 + 1, 1 x * 2, 3 2 + 3, 4 f(..) */
        let t =
          Live.load("let a = 10 + 1 in\nlet f(x) = x * 2 in\nf(\n  2 + 3\n)")
          |> Live.pin_call(4, 0)
          |> Live.click(3, 0);
        let ed = Live.editor(t);
        let first = probe_on_row(ed, 0);
        let pinned = Option.value_exn(ed.z.refractors.sample_focus.pinned);
        let z =
          Haz3lcore.SampleFocusPerform.toggle_pin_call(
            caret_on_row(ed, ed.z, 0),
            pinned,
          )
          |> effects(
               ~autoprobe_mode=All,
               ~run=Stopped,
               ~dynamics=Id.Map.filter_keys(ed.dynamics, ~f=Id.equal(first)),
               ed,
             );
        check(
          option(testable(Id.pp, Id.equal)),
          "it goes to the caret's line",
          Some(first),
          z.refractors.sample_focus.probe,
        );
      },
    ),
    test_case(
      "A pin ends when an edit makes the call one that does not match",
      `Quick,
      () => {
        let t =
          Live.load("let f = fun 1 ->\n  2 in\nlet p = f(_) in\np(1)")
          |> Live.pin_call(3, 0);
        let t = Live.retype(~row=3, ~from=2, ~until=3, "3", t);
        check(bool, "pinned", true, Option.is_some(Live.focus(t).pinned));
        check(
          bool,
          "and not when the run is there",
          true,
          Option.is_none(Live.focus(Live.finish(t)).pinned),
        );
      },
    ),
    test_case(
      "Turning Auto Probe off clears its probes and focus in one pass",
      `Quick,
      () => {
        let t =
          Live.load("let f(x) =\n  x + 1\nin\nf(1)")
          |> Live.click(1, 0)
          |> Live.calculate(~autoprobe_mode=Off, ~is_edited=false);
        check(
          int,
          "no ephemeral probes left",
          0,
          Id.Map.length(cell_zipper(t.cell).refractors.multis.ephemerals),
        );
        check(
          focus_testable,
          "focus is reset",
          Sample.Focus.init,
          Live.focus(t),
        );
      },
    ),
    test_case(
      "A pin of a call through map stays while a re-run streams",
      `Quick,
      () => {
        /* rows: 0 t, 1 t * 10, 4 the inner t, 5 format(t) */
        let edited =
          Live.load(
            {|let format = fun t ->
  t * 10
in
let schedule = fun ts ->
  map(ts, fun t ->
    format(t)
  )
in
let early = schedule([1, 2]) in
let late = schedule([3, 4, 5]) in
late|},
          )
          |> Live.pin_call(5, 4)
          |> Live.caret_to(8, 23)
          |> Live.act(Insert("0"));
        Live.shows(edited, [(0, "5"), (1, "50")]);
        let (t, unreached) = replay(edited);
        check(bool, "the early calls stream first", true, unreached > 0);
        Live.same_focus("the result leaves the pin", edited, t);
        Live.shows(t, [(0, "5"), (1, "50")]);
        check(int, "of the new run", 5, Live.n_samples(4, t));
      },
    ),
    test_case(
      "A step into a call made by fold_left stays while a re-run streams",
      `Quick,
      () => {
        /* rows: 1 m + a, 4 the inner (m, a), 5 update(m, a) */
        let edited =
          Live.load(
            {|let update = fun (m, a) ->
  m + a
in
let run = fun (m, xs) ->
  fold_left(xs, fun (m, a) ->
    update(m, a)
  , m)
in
let early = run(0, [1, 2]) in
run(early, [30, 40, 50])|},
          )
          |> Live.step_into(5, 3)
          |> Live.caret_to(9, 22)
          |> Live.act(Insert("0"));
        Live.shows(edited, [(1, "73")]);
        let (t, unreached) = replay(edited);
        check(bool, "the early calls stream first", true, unreached > 0);
        Live.same_focus("the result leaves the step", edited, t);
        Live.shows(t, [(1, "73")]);
        check(int, "of the new run", 5, Live.n_samples(4, t));
      },
    ),
    test_case(
      "A type in the margin is no probe",
      `Quick,
      () => {
        let probe_id = Id.mk();
        let statics_id = Id.mk();
        let eph_id = Id.mk();
        let z0 =
          Haz3lcore.Zipper.init()
          |> Haz3lcore.Zipper.add_manual(probe_id, Probe)
          |> Haz3lcore.Zipper.add_manual(statics_id, Statics)
          |> Haz3lcore.Zipper.update_ephemerals(m =>
               Id.Map.set(
                 m,
                 ~key=eph_id,
                 ~data=Haz3lcore.Refractors.mk_entry(Probe),
               )
             );
        check(
          bool,
          "manual Probe counts as probe",
          true,
          Haz3lcore.SampleFocusPerform.has_probe(probe_id, z0),
        );
        check(
          bool,
          "manual Statics does not count as probe",
          false,
          Haz3lcore.SampleFocusPerform.has_probe(statics_id, z0),
        );
        check(
          bool,
          "ephemeral Probe counts as probe",
          true,
          Haz3lcore.SampleFocusPerform.has_probe(eph_id, z0),
        );
      },
    ),
    test_case(
      "Unpinning via P on the pinned call's line does not promote it to manual",
      `Quick,
      () => {
        let t =
          Live.load("let f(x) =\n  x + 1\nin\nf(1)")
          |> Live.click(1, 0)
          |> Live.press_p
          |> Live.click(3, 0)
          |> Live.press_p;
        check(bool, "unpinned", true, Option.is_none(Live.focus(t).pinned));
        check(
          int,
          "f(1) was not promoted to manual",
          0,
          List.length(cell_zipper(t.cell).refractors.manuals),
        );
      },
    ),
    test_case(
      "A call with labeled arguments, clicked, names them and can be pinned",
      `Quick,
      () => {
        let t =
          Live.load("let f = fun (a=x, b=y) ->\n  x + y\nin\nf(a=1, b=2)")
          |> Live.click(3, 0);
        /* kept, since pinning makes the line's probe a manual one */
        let id = probe_on_row(Live.editor(t), 3);
        let sample = Live.sample(3, 0, t);
        /* the probe of the call's line, as the page draws it, with the menu
           of its sample open */
        let menu = t => {
          let ed = Live.editor(t);
          let line = line(ed, ed.z, id);
          let info: Haz3lcore.ProjectorBase.info = {
            program_value: false,
            id,
            syntax: [],
            statics: Id.Map.find(ed.info_map, id),
            dynamics:
              Some({
                samples: samples_of(ed, id),
                line,
                shown:
                  Shown.of_run(ed.z.refractors.sample_focus, ed.dynamics),
              }),
            checking: None,
            elaborated: None,
            utility: Haz3lcore.ProjectorInfo.utility_shown,
          };
          Test_ProbeDrawer.with_menu(
            Haz3lcore.ProbeProj.sample_menu(id, sample), () =>
            Test_ProbeDrawer.view(info, Test_ProbeDrawer.plain).offside
            |> Option.value_exn
            |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
            |> Virtual_dom_test_helpers.Node_helpers.select_first_exn(
                 ~selector=".sample-context-menu",
               )
          );
        };
        let texts = (selector, t) =>
          menu(t)
          |> Virtual_dom_test_helpers.Node_helpers.select(~selector)
          |> List.map(~f=Virtual_dom_test_helpers.Node_helpers.inner_text);
        let has_focus = t => {
          let ed = Live.editor(t);
          line(ed, ed.z, id).has_focus;
        };
        check(bool, "the clicked line has the focus", true, has_focus(t));
        check(
          list(string),
          "arguments under their labels",
          ["a = 1 ,", "b = 2 )"],
          texts(".call-arg-row", t),
        );
        check(
          list(string),
          "can be pinned",
          ["Pin this call P"],
          texts(".pin-action", t),
        );
        let t = Live.press_p(t);
        check(
          option(list(Alcotest.string)),
          "the call is pinned",
          Some(List.map(~f=Id.to_string, call_of(sample))),
          Option.map(~f=List.map(~f=Id.to_string), Live.focus(t).pinned),
        );
        Live.shows(t, [(1, "3")]);
        let ed = Live.editor(t);
        check(
          option(Alcotest.int),
          "the call's line shows the call under the pin",
          Some(0),
          line(ed, ed.z, id).index,
        );
        check(
          list(string),
          "can be unpinned",
          ["Unpin this call P"],
          texts(".pin-action", t),
        );
        check(
          list(string),
          "labels under the pin",
          ["a = 1 ,", "b = 2 )"],
          texts(".call-arg-row", t),
        );
        let t = Live.press_p(t);
        check(bool, "unpinned", true, Option.is_none(Live.focus(t).pinned));
      },
    ),
    test_case(
      "A saved probe on a labeled entry shows the entry's value",
      `Quick,
      () => {
        let t = Entry.load("let x = 1 in (^^probe(p=[x + 1]), q=2)");
        check(string, "its value", "[2]", Entry.showing(t));
      },
    ),
    test_case(
      "The focus goes along when an edit makes an entry of the probed line",
      `Quick,
      () => {
        let before = Entry.load(Entry.program) |> Entry.click(1);
        check(string, "compared", "false", Entry.showing(before));
        let t = Entry.to_entry(before) |> Entry.finish;
        check(
          bool,
          "the probe moved",
          false,
          Id.equal(Entry.manual(before), Entry.manual(t)),
        );
        check(
          focus_testable,
          "the same call, and the line of the value",
          {
            ...Live.focus(before),
            probe: Some(Entry.manual(t)),
          },
          Live.focus(t),
        );
        check(string, "its value there", "30", Entry.showing(t));
      },
    ),
    test_case(
      "A pin stays when an edit makes an entry of the probed line",
      `Quick,
      () => {
        let before = Entry.load(Entry.program) |> Entry.click(1);
        let call = enclosing_call(Entry.sample(1, before));
        let before =
          before |> Entry.act(Project(SampleFocus(TogglePin(call))));
        let t = Entry.to_entry(before);
        let is_pinned = t =>
          Option.equal(
            List.equal(Id.equal),
            Live.focus(t).pinned,
            Some(call),
          );
        check(bool, "pinned", true, is_pinned(t));
        let t = Entry.finish(t);
        check(bool, "after the run", true, is_pinned(t));
        check(
          bool,
          "on the value's line",
          true,
          Entry.line_of(t, Entry.manual(t)).has_focus,
        );
        check(string, "the pinned call's", "30", Entry.showing(t));
        /* the field's value is a call: pin that one */
        let inner = call_of(Entry.sample(1, t));
        let t = t |> Entry.act(Probe(Pin(inner)));
        check(string, "the call of the value", "30", Entry.showing(t));
      },
    ),
    test_case(
      "A request goes along when an edit makes an entry of the probed line",
      `Quick,
      () => {
        let t = Entry.load(Entry.program) |> Entry.click(1);
        let t =
          Live.focus_probe(~autoprobe_mode=Entry.off, Entry.manual(t), t);
        let id = Entry.manual(t);
        let z =
          Haz3lcore.SampleFocusPerform.reset(cell_zipper(t.cell))
          |> Haz3lcore.SampleFocusPerform.set_pending_probe(
               ~kind=Explicit,
               [id],
             );
        let value = Id.mk();
        let z =
          Haz3lcore.SampleFocusPerform.move_probes(
            ~f=id' => Id.equal(id, id') ? value : id',
            z,
          );
        check(
          bool,
          "on the value",
          true,
          Option.exists(z.refractors.pending_probe_cursor, ~f=({ ids, _ }) =>
            List.equal(Id.equal, ids, [value])
          ),
        );
      },
    ),
    test_case(
      "The caret at a field's = is on the line of its value",
      `Quick,
      () => {
        let t =
          Live.load(
            "let r = (\n  p = string_of_int(\n    2\n  ),\n  q = 4\n) in\nr",
          );
        let on = (row, col) => {
          let ed = Live.editor(Live.caret_to(row, col, t));
          Haz3lcore.ProbePerform.caret_line(
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
            ed.z,
          );
        };
        let probe = row => Some(probe_on_row(Live.editor(t), row));
        let same = (msg, a, b) =>
          check(bool, msg, true, Option.equal(Id.equal, a, b));
        same("a field on one row", probe(4), on(4, 4));
        same("the = of a field whose value ends below", probe(3), on(1, 4));
        Live.shows(t, [(3, "\"2\""), (4, "4")]);
      },
    ),
    test_case(
      "The focus and the pin that went along to an entry's value stay while its run streams",
      `Quick,
      () => {
        let before = Entry.load(Entry.program) |> Entry.click(1);
        let call = enclosing_call(Entry.sample(1, before));
        let t =
          before
          |> Entry.act(Project(SampleFocus(TogglePin(call))))
          |> Entry.to_entry;
        let value = Entry.manual(t);
        let (t, _) = replay(t);
        let line = Entry.line_of(t, value);
        check(bool, "the value's line", true, line.has_focus);
        check(int, "of the pinned call", 1, List.length(line.samples));
      },
    ),
    test_case(
      "A request that a stopped run has no sample for waits, and asks for no other pass",
      `Quick,
      () => {
        let z =
          Haz3lcore.Parser.to_zipper(
            ~root=Exp,
            "let loop : Int -> Int = fun n -> loop(n + 1) in let x = loop(0) in ^^probe(x)",
          )
          |> Option.value_exn;
        let id =
          switch (z.refractors.manuals) {
          | [(id, _)] => id
          | _ => fail("expected one probe")
          };
        let z =
          Haz3lcore.SampleFocusPerform.set_pending_probe(
            ~kind=Explicit,
            [id],
            z,
          );
        let queued = ref([]);
        let t: Live.t = {
          queued,
          cell:
            Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z)),
        };
        let off = Haz3lcore.AutoProbe.Off;
        let t =
          t
          |> Live.calculate(~autoprobe_mode=off, ~is_edited=true)
          |> Live.time_out(~autoprobe_mode=off);
        check(
          bool,
          "it waits for the next run",
          true,
          Option.is_some(Live.request(t)),
        );
        let is_due = (dynamics, run) => {
          let ed = Live.editor(t);
          Haz3lcore.ProbeFocus.is_due(
            ~run,
            ~autoprobe_mode=off,
            ~dynamics,
            ~syntax=ed.syntax,
            ~info_map=Haz3lcore.PageStatics.local(ed.info_map),
            ed.z,
          );
        };
        let dynamics = Live.editor(t).dynamics;
        check(bool, "nothing to settle", false, is_due(dynamics, Stopped));
        check(
          bool,
          "a finished run ends it",
          true,
          is_due(dynamics, Finished(Live.editor(t).targets)),
        );
        let sampled = {
          let ed = Entry.load("let x = 1 in ^^probe(x)");
          samples_of(Live.editor(ed), Entry.manual(ed));
        };
        check(
          bool,
          "a stopped one with a sample meets it",
          true,
          is_due(Id.Map.singleton(id, sampled), Stopped),
        );
      },
    ),
    test_case("Only value probes choose the call: two programs", `Quick, () =>
      List.iter(
        [
          {
            code: calls,
            kinds: [(2, Statics), (4, Probe)],
            auto: false,
            steps: [
              /* nothing selected, then a call, then a pinned one */
              Click(2),
              Click(2),
              Click(4),
              Click(2),
              Pin,
              Click(2),
              /* type probes only */
              Switch(4),
              Type_space,
              Click(4),
            ],
          },
          {
            /* One call reaches row 2, another row 4: when the probe on row 2
               turns into a type probe, the selected call is that of row 4. */

            code: clamp,
            kinds: [(2, Probe), (4, Probe)],
            auto: false,
            steps: [Click(2), Switch(2), Click(2)],
          },
        ],
        ~f=probed =>
        only_value_probes_select(snd(loaded(probed.code)), probed)
      )
    ),
  ]
  @ only_value_probes_select_law
  @ [
    test_case(
      "a probe replacing an automatic one",
      `Quick,
      shadowed_auto_probe,
    ),
  ]
  @ [test_case("a switched auto probe", `Quick, switched_type)]
  @ [test_case("pin in a short recursion", `Quick, check_pin_work(4))],
);
