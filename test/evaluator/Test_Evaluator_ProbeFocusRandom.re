open Alcotest;
open Language;
open Test_Evaluator_ProbeFocus;

/* Random sessions in a live cell, against the tables in ProbeFocus.re: the
 * user types, undoes, moves the caret, adds, hides and removes probes, changes
 * Auto Probe's mode, folds code, clicks samples, pins and steps into calls,
 * while statics are deferred and runs stream, time out and finish at random
 * moments. After each step the promises of the tables are checked, by this
 * file's own reading of them, and what every line shows is computed from the
 * raw samples (Law).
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
  /* lines the user asked for, and whether one has had the focus, or none could */
  asked: list(Id.t),
  met: bool,
  /* the last line edited, with nothing since that would leave its gap */
  must_fill: option(Id.t),
  /* the pin was taken away, with no request since: a lost focus must be put
     right by the next run, also by one that stopped */
  unpinned: bool,
};

/* Everything undo restores. (Without a worker each state has its own run, which
 * goes on when undo restores it.) */
type state = {
  cell: Web.CellEditor.Model.t,
  queued: list(WorkerServer.Request.value),
  outlook,
};

/* The page's one worker, WorkerServer behind WorkerClient, in the sessions that
 * have it. */
type worker = {
  receive: unit => unit,
  /* what the page has received and not yet applied */
  answers: Queue.t(Web.EvalResult.Update.t),
};

type session = {
  mutable now: state,
  /* with whether the action they take back was an edit, as the page has it */
  mutable undo: list((state, bool)),
  mutable redo: list((state, bool)),
  mutable steps: list(string),
  /* the ids of all programs so far */
  mutable known: Id.Map.t(unit),
  /* the probes that a request of the user's waits for, before the pass */
  mutable requested: list(Id.t),
  /* a setting of the page, so undo leaves it */
  mutable mode: Haz3lcore.AutoProbe.t,
  worker: option(worker),
  rng: Random.State.t,
};

type step =
  /* the focus, or the pin, is what the user has now set */
  | By_hand
  | Reset
  | Clear_all
  | Unpin
  | Edit
  | Restore
  /* the user asks for this probe's samples */
  | Ask(Id.t)
  | Toggle_probe
  | Other;

/* What was deleted and typed again has other ids, but a result kept from before
   (IncrEval compares without them) has samples of the call as it was. */
let is_retyped = (s: session, call: list(Id.t)): bool =>
  List.exists(call, ~f=id =>
    Id.Map.mem(s.known, id)
    && !Id.Map.mem(s.now.cell.editor.statics.info_map, id)
  );

let live = (s: session): Live.t => {
  queued: ref(s.now.queued),
  cell: s.now.cell,
};

let zipper = (s: session) => cell_zipper(s.now.cell);

let manuals = (cell): list(Id.t) =>
  List.filter_map(
    cell_zipper(cell).refractors.manuals,
    ~f=((id, entry: Haz3lcore.Refractors.entry))
    /* not a type in the margin */
    =>
      Haz3lcore.ProjectorCore.Kind.equal(entry.kind, Probe) ? Some(id) : None
    );
let probes = (cell): list(Id.t) =>
  manuals(cell)
  @ Id.Map.keys(cell_zipper(cell).refractors.multis.ephemerals);

let ids = CallStack.ids_of_stack;
let mem = List.mem(~equal=Id.equal);

/* the outermost n calls of a path */
let outer_part = (n, call: list(Id.t)) =>
  List.drop(call, List.length(call) - n);

/* Slow and plain: a call ran if a sample was taken in or beneath it, or is
   its result. */
let has_sample = (dynamics: Dynamics.Map.t, call: list(Id.t)): bool =>
  Id.Map.exists(
    dynamics,
    ~f=
      List.exists(~f=(s: Sample.t) => {
        let stack = ids(s.call_stack);
        switch (s.origin) {
        /* what a print shows is no probe's sample */
        | Print
        | Pin => false
        | Probe =>
          List.is_suffix(stack, ~suffix=call, ~equal=Id.equal)
          || Option.is_some(s.frame)
          && List.equal(Id.equal, [s.syntax_id, ...stack], call)
        };
      }),
  );

/* The top level always did, also when a run stopped before its first sample.
   Of the pinned call, and those that lead to it, the run itself says so. */
let ran = (ed: editor, call: list(Id.t)): bool =>
  List.is_empty(call)
  || has_sample(ed.dynamics, call)
  || Option.exists(ed.z.refractors.sample_focus.pinned, ~f=pinned =>
       List.is_suffix(pinned, ~suffix=call, ~equal=Id.equal)
       && Id.Map.exists(
            ed.dynamics,
            ~f=
              List.exists(~f=(s: Sample.t) =>
                switch (s.origin) {
                | Pin => List.equal(Id.equal, call_of(s), pinned)
                | Print
                | Probe => false
                }
              ),
          )
     );

let program = (cell: Web.CellEditor.Model.t): Exp.t =>
  cell.editor.statics.elaborated;

/* Whether a program makes a call, whatever the probes: from a run of its own,
   from scratch, with every expression probed. Only of one that finishes. */
let latest_calls: ref(option((Exp.t, Dynamics.Map.t))) = ref(None);
let makes = (program: Exp.t, call: list(Id.t)): bool => {
  let samples =
    switch (latest_calls^) {
    | Some((of_, samples)) when phys_equal(of_, program) => samples
    | Some(_)
    | None =>
      let targets = ref(Sample.no_targets);
      let probe = (continue, e: Exp.t): Exp.t => {
        targets :=
          Id.Map.set(
            targets^,
            ~key=Exp.rep_id(e),
            ~data=Sample.empty_capture_spec,
          );
        continue(e);
      };
      ignore(TermBase.Exp.map_term(~f_exp=probe, program));
      switch (
        Evaluator.evaluate_and_limit(
          ~step_limit=1_000_000,
          ~eval_info=EvalInfo.of_targets(targets^),
          ~env=Builtins.env_init,
          program,
        )
      ) {
      | LimitedCompleted((_, state)) =>
        let samples = EvaluatorState.get_probes(state);
        latest_calls := Some((program, samples));
        samples;
      | StepLimitExceeded => fail("a program that finished is endless")
      };
    };
  has_sample(samples, call);
};

/* Where you are; or the clicked call, where a call was clicked on the line where
   it is called. */
let focused_call = (focus: Sample.Focus.t): list(Id.t) => {
  let next = outer_part(focus.index + 2, focus.calls);
  List.length(focus.calls) > focus.index
  + 1
  && Option.equal(Id.equal, List.hd(next), focus.probe)
    ? next : outer_part(focus.index + 1, focus.calls);
};

/* A call that ran; or at the top level, one remembered below it, or a sample of
   the line that was clicked. */
let is_on_something = (ed: editor, focus: Sample.Focus.t): bool =>
  switch (focused_call(focus)) {
  | [_, ..._] as call => ran(ed, call)
  | [] =>
    !List.is_empty(focus.calls)
    && ran(ed, outer_part(1, focus.calls))
    || Option.exists(focus.probe, ~f=id =>
         List.exists(samples_of(ed, id), ~f=(s: Sample.t) =>
           List.is_empty(s.call_stack)
         )
       )
  };

let run = Web.CellEditor.Update.run;

let same_place = (a: Sample.Focus.t, b: Sample.Focus.t) =>
  Sample.Focus.equal(
    a,
    {
      ...b,
      pinned: a.pinned,
    },
  );

let has_focus = Sample.Focus.is_set;

let with_focus = (z: Haz3lcore.Zipper.t, focus) =>
  Haz3lcore.SampleFocusPerform.update(z, _ => focus);

/* WHAT A LINE SHOWS, by brute force: from the raw samples and what the user
 * chose alone, with none of the code that the page uses. */
module Law = {
  /* A call, known by the application that makes it and the call around it; the
     path that the user chose can lead to calls that did not run. */
  type call = {
    name: int,
    id: option(Id.t),
    outer: option(call),
    depth: int,
    /* the function it is of, if any sample says */
    mutable fn: option(Id.t),
    /* the lines with a sample in it, and the first step of any in or beneath it */
    mutable lines: list(Id.t),
    mutable entered: int,
    /* and the last */
    mutable left: int,
  };
  type raw = {
    line: Id.t,
    call,
    /* the call that this sample is the result of */
    result_of: option(call),
    first: int,
    last: int,
  };

  let same = (a, b) => a.name == b.name;
  let rec outer_calls = (call): list(call) => [
    call,
    ...Option.value_map(call.outer, ~default=[], ~f=outer_calls),
  ];
  let rec in_or_beneath = (call, outer) =>
    same(call, outer)
    || call.depth > outer.depth
    && Option.exists(call.outer, ~f=in_or_beneath(_, outer));

  /* Beyond this the law takes too long: a run that an edit made endless. */
  let is_small = (ed: editor) =>
    Id.Map.for_all(ed.dynamics, ~f=samples =>
      List.length(samples) <= 1000
      && List.for_all(samples, ~f=(s: Sample.t) =>
           List.length(s.call_stack) <= 400
         )
    );

  type line = {
    /* how many samples the pin leaves */
    n_left: int,
    /* the sample that a line shows */
    shown: option(raw),
    /* the one that a click or an arrow on it goes to */
    goes_to: option(raw),
    has_focus: bool,
  };

  /* What the focus bar shows and the samples' colors are relative to; calls by
     their ids, and places on the bar counted from the outermost call, 0. */
  type bar = {
    path: list(Id.t),
    here: list(Id.t),
    clicked: option(list(Id.t)),
    from: int,
    pin: option(int),
    /* of the chosen sample, or else of what ran here */
    steps: option((int, int)),
  };

  /* What a run's samples say, whatever the focus. */
  type tree = {
    top: call,
    /* the call that an application makes in another; new if no sample has it */
    call_in: (call, Id.t) => call,
    all: list(raw),
    calls_with_lines: list(call),
  };

  let tree_of = (dynamics: Dynamics.Map.t): tree => {
    let calls = Hashtbl.Poly.create();
    let top = {
      name: 0,
      id: None,
      outer: None,
      depth: 0,
      fn: None,
      lines: [],
      entered: Int.max_value,
      left: Int.min_value,
    };
    let call_in = (outer, id): call =>
      Hashtbl.find_or_add(calls, (outer.name, Id.to_string(id)), ~default=() =>
        {
          name: Hashtbl.length(calls) + 1,
          id: Some(id),
          outer: Some(outer),
          depth: outer.depth + 1,
          fn: None,
          lines: [],
          entered: Int.max_value,
          left: Int.min_value,
        }
      );
    let call_of_frame = (outer, f: CallStack.frame): call => {
      let call = call_in(outer, f.id);
      call.fn = Option.first_some(call.fn, f.fn_def_id);
      call;
    };

    let all: list(raw) =
      Id.Map.data(dynamics)
      |> List.concat
      |> List.filter_map(~f=(s: Sample.t) =>
           switch (s.origin) {
           | Print
           | Pin => None
           | Probe =>
             let call =
               List.fold_right(s.call_stack, ~init=top, ~f=(f, c) =>
                 call_of_frame(c, f)
               );
             call.lines = [s.syntax_id, ...call.lines];
             List.iter(
               outer_calls(call),
               ~f=c => {
                 c.entered = min(c.entered, s.step_start);
                 c.left = max(c.left, s.step_end);
               },
             );
             Some({
               line: s.syntax_id,
               call,
               result_of: Option.map(s.frame, ~f=call_of_frame(call)),
               first: s.step_start,
               last: s.step_end,
             });
           }
         );
    let calls_with_lines =
      List.map(all, ~f=s => s.call)
      |> List.dedup_and_sort(~compare=(a, b) => Int.compare(a.name, b.name));
    {
      top,
      call_in,
      all,
      calls_with_lines,
    };
  };

  /* Most steps leave the run as it is, and making its tree is the slow part. */
  let latest: ref(option((Dynamics.Map.t, tree))) = ref(None);
  let tree_of = dynamics =>
    switch (latest^) {
    | Some((d, tree)) when phys_equal(d, dynamics) => tree
    | Some(_)
    | None =>
      let tree = tree_of(dynamics);
      latest := Some((dynamics, tree));
      tree;
    };

  let read = (ed: editor, focus: Sample.Focus.t): (Id.t => line, bar) => {
    let { top, call_in, all, calls_with_lines } = tree_of(ed.dynamics);
    let call_of_path =
      List.fold_right(~init=top, ~f=(id, c) => call_in(c, id));
    let same_fn = (a, b) =>
      Option.is_some(a.fn) && Option.equal(Id.equal, a.fn, b.fn);
    /* one of each function with lines */
    let fns_with_lines =
      List.dedup_and_sort(calls_with_lines, ~compare=(a, b) =>
        Option.compare(Id.compare, a.fn, b.fn)
      );
    let is_of_lines = call => List.exists(fns_with_lines, ~f=same_fn(call));

    /* where you are, and the path */
    let pinned = Option.map(focus.pinned, ~f=call_of_path);
    let chosen_path = call_of_path(focus.calls);
    let bar =
      List.find_exn(outer_calls(chosen_path), ~f=c =>
        c.depth == focus.index + 1
      );
    /* the evaluation of the pinned call */
    let pinned_sample =
      Option.bind(pinned, ~f=pin =>
        List.find(all, ~f=s => Option.exists(s.result_of, ~f=same(pin)))
      );
    /* a call made for one of its arguments */
    let is_in_argument = call =>
      switch (pinned, pinned_sample) {
      | (Some(pin), Some(s)) =>
        !in_or_beneath(call, pin)
        && !in_or_beneath(pin, call)
        && call.entered <= call.left
        && call.entered >= s.first
        && call.left <= s.last
      | (Some(_), None)
      | (None, _) => false
      };
    let is_inside = call =>
      Option.for_all(pinned, ~f=in_or_beneath(call)) || is_in_argument(call);
    /* the outermost call of the path that you can be in */
    let outermost =
      List.find(List.rev(outer_calls(chosen_path)), ~f=is_inside);
    let (sightline, here) =
      switch (outermost, pinned) {
      | (Some(call), _) => (
          chosen_path,
          bar.depth > call.depth ? bar : call,
        )
      | (None, Some(pin)) => (pin, pin)
      | (None, None) => (chosen_path, bar)
      };
    let next_on_sightline = call =>
      List.find(outer_calls(sightline), ~f=c => c.depth == call.depth + 1);
    /* of a function that is on this path already; those with no lines do not
       count */
    let comes_again = (call, ~in_) =>
      is_of_lines(call) && List.exists(outer_calls(in_), ~f=same_fn(call));
    let clicked =
      next_on_sightline(here)
      |> Option.filter(~f=call =>
           same(bar, here)
           && Option.is_some(focus.probe)
           && Option.equal(Id.equal, call.id, focus.probe)
         );
    let root =
      switch (clicked) {
      | Some(call) when !comes_again(call, ~in_=here) => call
      | Some(_)
      | None => here
      };
    let rec extend = call =>
      switch (next_on_sightline(call)) {
      | Some(next) when !comes_again(next, ~in_=call) => extend(next)
      | Some(_)
      | None => call
      };
    let path = extend(root);
    /* the inner call of a function twice on the path is the one shown */
    let shown_on_path =
      List.filter(outer_calls(path), ~f=call =>
        !
          List.exists(outer_calls(path), ~f=inner =>
            inner.depth > call.depth && same_fn(inner, call)
          )
      );

    /* the calls below the path, in the order they are tried */
    let below =
      List.filter(calls_with_lines, ~f=call =>
        in_or_beneath(call, root) && !in_or_beneath(path, call)
      )
      |> List.map(~f=call => {
           let on_path =
             List.find_exn(outer_calls(call), ~f=in_or_beneath(path));
           ((- on_path.depth, call.entered, call.depth, call.name), call);
         })
      |> List.sort(~compare=((a, _), (b, _)) => Poly.compare(a, b))
      |> List.map(~f=snd);
    let chosen =
      List.fold(
        below,
        ~init=[],
        ~f=(chosen, call) => {
          let shown_calls = outer_calls(path) @ chosen;
          let caller =
            List.find_exn(List.tl_exn(outer_calls(call)), ~f=c =>
              in_or_beneath(root, c) || is_of_lines(c)
            );
          in_or_beneath(root, caller)
          || List.exists(shown_on_path @ chosen, ~f=same(caller))
            ? List.exists(shown_calls, ~f=c =>
                same_fn(c, call) || List.exists(c.lines, ~f=mem(call.lines))
              )
                ? chosen : [call, ...chosen]
            : chosen;
        },
      );

    /* what the pin leaves of a line's samples */
    let is_visible = s =>
      switch (pinned, focus.pinned) {
      | (Some(_), Some([line, ..._])) when Id.equal(s.line, line) => true
      | (Some(pin), _) =>
        switch (pinned_sample) {
        | Some(call) =>
          s.first >= call.first
          && s.last <= call.last
          || Option.is_some(s.result_of)
          && s.first <= call.first
          && s.last >= call.last
        | None =>
          in_or_beneath(s.call, pin)
          || Option.exists(s.result_of, ~f=in_or_beneath(pin))
        }
      | (None, _) => true
      };
    let line = id => {
      let samples =
        List.filter(all, ~f=s => Id.equal(s.line, id) && is_visible(s));
      let in_call = call => List.find(samples, ~f=s => same(s.call, call));
      /* the sample that was clicked, or the line's in the call that the focus
         bar has moved to */
      let chosen_sample =
        Option.equal(Id.equal, Some(id), focus.probe) ? in_call(bar) : None;
      /* innermost first, where you are before what is remembered below it */
      let (above, remembered) =
        List.partition_tf(shown_on_path, ~f=in_or_beneath(here));
      let shown =
        Option.first_some(
          chosen_sample,
          List.find_map(above @ remembered @ chosen, ~f=in_call),
        );
      /* the first under the root, or else under the nearest call around it */
      let nearest = () => {
        let shared = s =>
          List.find_exn(outer_calls(s.call), ~f=in_or_beneath(root)).depth;
        let most =
          List.fold(samples, ~init=0, ~f=(n, s) => max(n, shared(s)));
        List.find(samples, ~f=s => shared(s) == most);
      };
      {
        n_left: List.length(samples),
        shown,
        goes_to: Option.is_some(shown) ? shown : nearest(),
        has_focus: Option.is_some(chosen_sample),
      };
    };
    let path_of = call => List.filter_map(outer_calls(call), ~f=c => c.id);
    let path = path_of(sightline);
    (
      line,
      {
        path,
        here: path_of(here),
        clicked: Option.map(clicked, ~f=path_of),
        from: Option.value(outermost, ~default=here).depth - 1,
        pin:
          Option.bind(focus.pinned, ~f=pin =>
            List.is_suffix(path, ~suffix=pin, ~equal=Id.equal)
              ? Some(List.length(pin) - 1) : None
          ),
        steps:
          switch (Option.map(focus.probe, ~f=line)) {
          | Some({ has_focus: true, shown: Some(s), _ }) =>
            Some((s.first, s.last))
          | Some(_)
          | None =>
            here.depth > 0 && here.entered <= here.left
              ? Some((here.entered, here.left)) : None
          },
      },
    );
  };

  /* The whole answer, for every line. */
  let check_lines = (ed: editor, focus: Sample.Focus.t, lines: list(Id.t)) =>
    if (is_small(ed)) {
      let (read, bar) = read(ed, focus);
      let show = (depth, step) => sprintf("step %d, %d deep", step, depth);
      let law = Option.map(~f=s => show(s.call.depth, s.first));
      let page =
        Option.map(~f=(s: Sample.t) =>
          show(List.length(s.call_stack), s.step_start)
        );
      let same = check(option(string));
      let shown = Shown.of_run(focus, ed.dynamics);
      let call = testable(Fmt.Dump.list(Id.pp), List.equal(Id.equal));
      check(call, "the path on the bar", bar.path, ids(shown.bar));
      check(call, "where you are", bar.here, shown.here);
      check(option(call), "the call clicked", bar.clicked, shown.clicked);
      check(int, "how far up the bar goes", bar.from, shown.bar_from);
      check(option(int), "the pin on the bar", bar.pin, shown.bar_pin);
      check(
        option(pair(int, int)),
        "the steps of the focus",
        bar.steps,
        shown.steps,
      );
      List.iter(
        lines,
        ~f=id => {
          let expected = read(id);
          let actual = line(ed, ed.z, id);
          same(
            "what the line shows",
            law(expected.shown),
            page(snd(selection(ed, ed.z, id))),
          );
          same(
            "where a click on it goes",
            law(expected.goes_to),
            page(actual.goes_to),
          );
          check(
            int,
            "how many samples the pin leaves it",
            expected.n_left,
            List.length(actual.samples),
          );
          check(
            bool,
            "whether the focus is on it",
            expected.has_focus,
            actual.has_focus,
          );
        },
      );
    };

  /* One call is one frame: a frame that is no application of the program's
     comes from a library function that calls. */
  let check_frames = (ed: editor) => {
    let is_own = Id.Map.mem(ed.info_map);
    let rec one_frame_a_call = (stack: CallStack.t) =>
      switch (stack) {
      | [callee, ...[caller, ..._] as callers] =>
        (is_own(callee.id) || !Option.exists(caller.fn_def_id, ~f=is_own))
        && one_frame_a_call(callers)
      | [_]
      | [] => true
      };
    check(
      bool,
      "one frame for one call",
      true,
      Id.Map.for_all(
        ed.dynamics,
        ~f=List.for_all(~f=(s: Sample.t) => one_frame_a_call(s.call_stack)),
      ),
    );
  };
};

let has_ended = (run: Dynamics.run) =>
  switch (run) {
  | Finished(_)
  | Stopped => true
  | Unsettled => false
  };

/* After a step from `before` to the state now. */
let check_step = (s: session, step: step, before: state) => {
  let t = live(s);
  let ed = Live.editor(t);
  let focus = Live.focus(t);
  let request = Live.request(t);
  let run = run(s.now.cell);
  s.known =
    Id.Map.fold(ed.info_map, ~init=s.known, ~f=(~key, ~data as _, known) =>
      Id.Map.set(known, ~key, ~data=())
    );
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
    Haz3lcore.ProbePerform.caret_line(
      ~syntax=ed.syntax,
      ~info_map=ed.info_map,
      ed.z,
    );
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
    | Unpin when Option.is_some(focus.pinned) =>
      promise("no request after a new pin", Option.is_none(request));
      none;
    | By_hand
    | Reset
    | Clear_all =>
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
    | Edit when Option.is_some(focus.pinned) => {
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
        Shown.of_run(was.focus, ed.dynamics) |> Shown.has_focus(id);
      {
        /* it takes the place of a request that waits, also where it is met at
           once */

        ...was,
        asked: [id],
        met: has_it,
        must_fill: None,
        unpinned: was.unpinned && !has_it,
      };
    | Toggle_probe => {
        ...was,
        may_fill: new_probes @ was.may_fill,
        asked: s.requested,
        met: was.met && List.equal(Id.equal, s.requested, was.asked),
        must_fill: None,
      }
    | Restore
    | Other => {
        ...was,
        may_fill: new_probes @ was.may_fill,
      }
    };

  /* Auto Probe can be at a definition with no lines */
  let no_probes =
    List.is_empty(live_probes) && Id.Map.is_empty(ed.z.refractors.multis.ids);
  let was =
    no_probes
      ? {
        ...none,
        focus: was.focus,
      }
      : was;
  /* the focus was where the user's request asked for it, made in this step or
     before it, so nothing has moved */
  let requested =
    s.requested
    @ (
      switch (
        Live.request({
          cell: before.cell,
          queued: ref([]),
        })
      ) {
      | Some({ kind: Explicit, ids }) => ids
      | Some({ kind: Fill_gap | If_lost, _ })
      | None => []
      }
    );
  let was =
    Option.is_some(request)
      ? was
      : {
        ...was,
        /* a run ends a request with none of its probes left; Auto Probe may
           bring such a line back later */
        met:
          was.met
          || has_ended(run)
          && !List.exists(was.asked, ~f=mem(live_probes))
          || Option.exists(focus.probe, ~f=id =>
               mem(requested, id) && mem(was.asked, id)
             ),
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
        | Clear_all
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
      List.is_empty(s.now.queued) && !outdated(s.now.cell),
    )
  | Unsettled =>
    promise(
      "the worker is at what is waited for",
      switch (s.worker) {
      | None => true
      | Some({ answers, _ }) =>
        outdated(s.now.cell)
        || Option.is_some(Web.WorkerClient.latest_request^)
        || !Queue.is_empty(answers)
      },
    )
  };

  let { autoprobe_target, multis, _ }: Haz3lcore.Refractors.t =
    ed.z.refractors;
  promise(
    "turned off, Auto Probe leaves no line of its own",
    !Haz3lcore.AutoProbe.equal(s.mode, Off)
    || List.is_empty(autoprobe_target)
    && (!Id.Map.is_empty(multis.ids) || Id.Map.is_empty(multis.ephemerals)),
  );

  /* THE LIFE OF A PIN */
  switch (cell_zipper(before.cell).refractors.sample_focus.pinned, step) {
  | (
      Some([line, ..._] as pinned),
      By_hand | Edit | Ask(_) | Toggle_probe | Other,
    )
      when Option.is_none(focus.pinned) =>
    promise(
      "a pin ends only with its probe, or when the program no longer makes its call",
      (
        switch (run) {
        | Finished(_) => !makes(program(s.now.cell), pinned)
        | Stopped
        | Unsettled => false
        }
      )
      || List.is_empty(live_probes)
      || mem(probes(before.cell), line)
      && !mem(live_probes, line)
      /* Auto Probe's line may take the place of the probe removed */
      || mem(manuals(before.cell), line)
      && !mem(manuals(s.now.cell), line),
    )
  | _ => ()
  };
  switch (step, focus.pinned) {
  | (Toggle_probe, Some([line, ..._])) =>
    promise(
      "the probe of the pinned call is there",
      mem(live_probes, line)
      || !mem(probes(before.cell), line)
      /* an edit may have taken the line away */
      || outdated(before.cell),
    )
  | _ => ()
  };
  switch (run, focus.pinned) {
  | (Finished(_), Some(pinned)) =>
    promise(
      "the program makes the pinned call",
      makes(program(s.now.cell), pinned)
      || is_retyped(s, pinned)
      && has_sample(ed.dynamics, pinned),
    );
    promise("and the run says so", ran(ed, pinned));
    /* with the focus on it, or on a call around it */
    if (List.is_suffix(pinned, ~suffix=focused_call(focus), ~equal=Id.equal)
        && List.is_suffix(focus.calls, ~suffix=pinned, ~equal=Id.equal)) {
      List.iter(live_probes, ~f=id =>
        promise(
          "the pinned call's lines show it",
          Option.is_some(snd(selection(ed, ed.z, id)))
          || !
               List.exists(fst(selection(ed, ed.z, id)), ~f=sample =>
                 List.equal(Id.equal, ids(sample.call_stack), pinned)
               ),
        )
      );
    };
  | _ => ()
  };

  Law.check_lines(ed, focus, live_probes);
  switch (run) {
  | Finished(_) => Law.check_frames(ed)
  | Stopped
  | Unsettled => ()
  };

  /* THE LIFE OF A FOCUS */
  let was_clicked_call =
    !List.is_empty(focused_call(was.focus))
    && was.focus.index
    + 1 < List.length(focused_call(was.focus));
  /* the clicked line's probe was taken away */
  let forgotten =
    Option.exists(was.focus.probe, ~f=id =>
      mem(probes(before.cell), id) && !mem(live_probes, id)
    )
    && !was_clicked_call
      ? Some({
          ...was.focus,
          probe: None,
        })
      : None;
  /* Auto Probe has gone from the clicked line to another definition; with a call
     remembered, the line may be one of a function */
  let is_left_by_auto_probe =
    Haz3lcore.AutoProbe.equal(s.mode, Caret)
    && List.is_empty(cell_zipper(before.cell).refractors.sample_focus.calls)
    && Option.exists(focus.probe, ~f=id =>
         !mem(live_probes, id)
         && Option.exists(Id.Map.find(ed.info_map, id), ~f=info =>
              !
                List.exists([id, ...Info.ancestors_of(info)], ~f=id =>
                  mem(ed.z.refractors.autoprobe_target, id)
                )
            )
       );
  let is_placed = () =>
    !has_focus(focus) || is_on_something(ed, focus) || is_left_by_auto_probe;
  switch (step) {
  | Toggle_probe
      when
        Option.is_some(forgotten)
        && Option.for_all(was.focus.probe, ~f=id => !mem(live_probes, id))
        /* or else an edit may have taken it away */
        && !outdated(before.cell) =>
    promise(
      "a line without its probe has no focus",
      !Option.equal(Id.equal, was.focus.probe, focus.probe),
    )
  | _ => ()
  };
  let finished =
    switch (run) {
    | Finished(_) => true
    | Stopped
    | Unsettled => false
    };
  let outlook =
    if (same_place(was.focus, focus)) {
      was;
    } else if (no_probes) {
      promise("no probes, no focus", !has_focus(focus));
      none;
    } else if (Option.exists(forgotten, ~f=same_place(_, focus))) {
      {
        ...was,
        focus,
        lost: was.lost || !has_focus(focus),
        unpinned:
          switch (request) {
          | Some({ kind: If_lost, _ }) => true
          | Some({ kind: Explicit | Fill_gap, _ })
          | None => was.unpinned
          },
      };
    } else {
      let is_one_of = l => Option.exists(focus.probe, ~f=mem(l));
      let is_lost =
        Option.exists(forgotten, ~f=f => !has_focus(f))
        || !is_on_something(ed, was.focus);
      let path_dead = !ran(ed, was.focus.calls);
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
          finished || was.unpinned && stopped && is_lost,
        );
        if (is_lost) {
          {
            ...was,
            focus,
            lost: true,
          };
        } else if (path_dead
                   && List.equal(
                        Id.equal,
                        focused_call(focus),
                        focused_call(was.focus),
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
          promise("not under a pin", Option.is_none(focus.pinned));
          promise("only to a line edited or new", is_one_of(was.may_fill));
          let was_gap =
            Option.exists(focus.probe, ~f=id =>
              Option.is_none(
                snd(
                  selection(
                    ed,
                    with_focus(
                      ed.z,
                      {
                        ...was.focus,
                        pinned: focus.pinned,
                      },
                    ),
                    id,
                  ),
                ),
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
    promise("unpinning leaves no lost focus", is_placed())
  | Finished(_)
  | Stopped
  | Unsettled => ()
  };
  if (finished) {
    promise("a finished run leaves no request", Option.is_none(request));
    promise(
      "nor a focus on a call that did not run",
      ran(ed, focused_call(focus)) && ran(ed, focus.calls),
    );
    /* nor one on a line at the top level that did not; if Auto Probe is
       elsewhere, so that the line has no probe, this run does not say */
    promise("nor one on nothing", is_placed());
    /* what was asked for, and could be shown, was */
    let has_samples = id =>
      mem(live_probes, id) && !List.is_empty(fst(selection(ed, ed.z, id)));
    promise(
      "the user's request was met",
      outlook.met || !List.exists(outlook.asked, ~f=has_samples),
    );
    if (List.is_empty(outlook.asked) && Option.is_none(focus.pinned)) {
      Option.iter(outlook.must_fill, ~f=id =>
        promise(
          "the line edited shows a sample",
          !has_samples(id) || Option.is_some(snd(selection(ed, ed.z, id))),
        )
      );
    };
    /* the lines shown of each function belong to one call, except those that can
       be clicked for a call outside the pinned one: its own line, which keeps its
       other calls, and those of its arguments, which its caller computes */
    let is_outside_pin = id =>
      switch (focus.pinned) {
      | Some([line, ..._] as pinned) =>
        Id.equal(line, id)
        || Option.equal(Id.equal, focus.probe, Some(id))
        && !
             List.is_suffix(
               focused_call(focus),
               ~suffix=pinned,
               ~equal=Id.equal,
             )
      | Some([])
      | None => false
      };
    if (has_focus(focus)) {
      let calls =
        List.filter(live_probes, ~f=id => !is_outside_pin(id))
        |> List.filter_map(~f=id =>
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

let explicit_request = (cell): list(Id.t) =>
  switch (cell_zipper(cell).refractors.pending_probe_cursor) {
  | Some({ kind: Explicit, ids }) => ids
  | Some({ kind: Fill_gap | If_lost, _ })
  | None => []
  };

/* The state after a pass. A request that it made goes to the worker. */
let arrive = (s: session, { queued, cell }: Live.t) => {
  switch (s.worker, queued^) {
  | (Some({ answers, _ }), [request, ..._])
      when !List.mem(s.now.queued, request, ~equal=phys_equal) =>
    Web.EvalRequest.request(
      [("", request)], ~pos_of_key=Fn.id, ~dispatch=(_, answer) =>
      Queue.enqueue(answers, answer)
    )
  | (Some(_) | None, _) => ()
  };
  s.now = {
    ...s.now,
    queued: queued^,
    cell,
  };
};

let take = (~updated=?, s: session, step, name, f: Live.t => Live.t) => {
  let before = s.now;
  s.requested =
    explicit_request(Option.value(updated, ~default=before.cell));
  s.steps = [name, ...s.steps];
  arrive(s, f(live(s)));
  check_step(s, step, before);
};

let act = (s: session, step, name, action: Haz3lcore.Action.t) => {
  let before = s.now;
  let is_edit = Haz3lcore.Action.is_edit(action);
  switch (
    Web.CellEditor.Update.update(
      ~settings=Web.Settings.Model.init,
      ~mode=Editable,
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
    take(~updated=updated.model, s, step, name, t =>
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
  s.requested = explicit_request(before.cell);
  /* as History does */
  Web.WorkerClient.cancel();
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

/* More steps than any of these programs takes, unless an edit made it
   endless. */
let budget = 5000;

/* The page applies what the worker has posted. */
let rec apply = (s: session, { answers, _ } as worker) =>
  switch (Queue.dequeue(answers)) {
  | None => ()
  | Some(answer) =>
    let is_result =
      switch (answer) {
      | Answer(_, UpdateResult(_)) => true
      | Answer(_, UpdateStreamingEval(_) | MergeStreamingEval(_)) => false
      | _ => fail("the worker's client sends nothing else")
      };
    take(s, Other, is_result ? "a result" : "a part of one", t =>
      Live.calculate(
        ~autoprobe_mode=s.mode,
        ~is_edited=false,
        {
          queued: is_result ? ref([]) : t.queued,
          cell: on_result(answer, t.cell),
        },
      )
    );
    apply(s, worker);
  };

let answer_of_worker = (s: session, worker, how) => {
  open Test_WorkerServer.Loop;
  let run_slice = () =>
    if (queued^ > 0) {
      /* so long that whatever there is to stream is due */
      now := now^ +. 1000.;
      run_slice();
      worker.receive();
    };
  /* The page's timers do not fire in the tests. */
  let time_out = () =>
    switch (Web.WorkerClient.latest_request^) {
    | None => ()
    | Some({ request, callbacks, _ }) =>
      Web.WorkerClient.latest_request := None;
      callbacks.on_timeout(request.batch);
    };
  switch (how) {
  | `Stream => run_slice()
  | `Time_out => time_out()
  | `Finish =>
    /* more than any of these programs takes, unless an edit made it endless */
    for (_ in 1 to 30) {
      if (Option.is_some(Web.WorkerClient.latest_request^)) {
        run_slice();
      };
    };
    time_out();
  };
  apply(s, worker);
};

let answer_of_own_run = (s: session, how) =>
  switch (s.now.queued, how) {
  | ([], _) => ()
  | (_, `Stream) =>
    let steps = 1 + int(s, int(s, 4) == 0 ? 3000 : 400);
    take(
      s,
      Other,
      Printf.sprintf("stream %d steps", steps),
      Live.stream(~autoprobe_mode=s.mode, ~steps),
    );
  | (_, `Time_out) =>
    take(s, Other, "time out", Live.time_out(~autoprobe_mode=s.mode))
  | ([request, ..._], `Finish) =>
    let evaluation =
      Evaluator.start_yielding_evaluation(
        ~eval_info=request.eval_info_map,
        ~env=Builtins.env_init,
        request.expr,
      );
    switch (Evaluator.run_yielding_slice(~step_budget=budget, evaluation)) {
    | EvaluationCompleted(_) =>
      take(s, Other, "finish", Live.finish(~autoprobe_mode=s.mode))
    | EvaluationYielded(_) =>
      take(s, Other, "too long", Live.time_out(~autoprobe_mode=s.mode))
    };
  };

let answer = (s: session, how) =>
  switch (s.worker) {
  | Some(worker) => answer_of_worker(s, worker, how)
  | None => answer_of_own_run(s, how)
  };

let set_mode = (~mode=?, s: session) => {
  s.mode =
    Option.value(
      mode,
      ~default=
        pick(s, [Haz3lcore.AutoProbe.Off, Off, Caret, Caret, All, All]),
    );
  let runs = List.length(s.now.queued);
  take(
    s,
    Other,
    "Auto Probe " ++ Haz3lcore.AutoProbe.show(s.mode),
    Live.calculate(~autoprobe_mode=s.mode, ~is_edited=false),
  );
  check(
    bool,
    "one run has all of Auto Probe's lines",
    true,
    Haz3lcore.AutoProbe.equal(s.mode, Off)
    || List.length(s.now.queued) <= runs
    + 1,
  );
};

/* The probes from the top: their ids, and so the order of maps, depend on what
   the tests before have made, and a seed is to give the same session alone. */
let probes_from_top = (s: session): list(Id.t) => {
  let ed = Live.editor(live(s));
  let place = id =>
    Haz3lcore.TermData.extreme_measures(
      id,
      ed.syntax.term_data,
      ed.syntax.measured,
    )
    |> Option.map(~f=((first, last): (Util.Point.t, Util.Point.t)) =>
         (last.row, first.row, first.col, last.col)
       );
  List.map(probes(s.now.cell), ~f=id => (place(id), id))
  |> List.stable_sort(~compare=((a, _), (b, _)) => Poly.compare(a, b))
  |> List.map(~f=snd);
};

/* A random sample that some line shows or could show under the pin. */
let sample = (s: session, ok): option((Id.t, Sample.t)) => {
  let ed = Live.editor(live(s));
  switch (
    List.concat_map(probes_from_top(s), ~f=id =>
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

/* The rows of the program. One with a fold or a slider has other columns than
   its text, and None. */
let rows = (s: session): list(option(string)) =>
  String.split(text(s.now.cell), ~on='\n')
  |> List.map(~f=line =>
       String.is_substring(line, ~substring="^^") ? None : Some(line)
     );

let random_place = (s: session) => {
  let rows = rows(s);
  let row = int(s, List.length(rows));
  let length =
    Option.value_map(List.nth_exn(rows, row), ~default=0, ~f=String.length);
  (row, int(s, length + 1));
};

let digits = (s: session): list((int, int)) =>
  List.concat_mapi(rows(s), ~f=(row, line) =>
    Option.value_map(line, ~default=[], ~f=line =>
      List.filter_map(List.range(1, String.length(line) + 1), ~f=col =>
        Char.is_digit(line.[col - 1]) ? Some((row, col)) : None
      )
    )
  );

let key = (s: session, c) =>
  act(s, Edit, "type " ++ String.escaped(c), Insert(c));

/* Edits that mostly leave a program that runs: in and after a number, or of
   a whole call. */
let edit = (s: session) => {
  let places = digits(s);
  let calls =
    List.filter_mapi(rows(s), ~f=(row, line) =>
      switch (String.split(Option.value(line, ~default=""), ~on='(')) {
      | [f, arg]
          when
            String.for_all(f, ~f=Char.is_alpha)
            && !String.is_empty(f)
            && String.length(arg) > 1
            && Char.is_digit(arg.[String.length(arg) - 1 - 1]) =>
        Some((row, f, String.length(f) + 1 + String.length(arg)))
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

/* The functions of the program, and where it calls them. */
let functions = (s: session): list(string) =>
  List.filter_map(rows(s), ~f=row =>
    Option.bind(row, ~f=String.chop_prefix(~prefix="let "))
    |> Option.bind(~f=String.lsplit2(~on='('))
    |> Option.map(~f=fst)
    |> Option.filter(~f=String.for_all(~f=Char.is_alpha))
  );
let is_type = String.is_prefix(~prefix="type ");
let has_constructor = (s: session) =>
  List.exists(rows(s), ~f=Option.exists(~f=is_type));
let calls_of = (s: session, f): list((int, int)) =>
  List.concat_mapi(rows(s), ~f=(row, line) =>
    Option.filter(line, ~f=line => !is_type(line))
    |> Option.value_map(~default=[], ~f=line =>
         String.substr_index_all(line, ~may_overlap=false, ~pattern=f ++ "(")
         |> List.filter(~f=col =>
              col == 0
              || !Char.is_alphanum(line.[col - 1])
              && !String.is_prefix(line, ~prefix="let " ++ f ++ "(")
            )
         |> List.map(~f=col => (row, col))
       )
  );

/* Select a word, and type another. */
let replace = (s: session, ~row, ~col, word, other) => {
  act(
    s,
    Other,
    sprintf("select %s on row %d", word, row),
    Select(
      PointToPoint((
        Live.point(row, col),
        Live.point(row, col + String.length(word)),
      )),
    ),
  );
  String.iter(other, ~f=c => key(s, String.of_char(c)));
};

/* Where a condition is written out: turning it stops a branch from running. */
let edit_condition = (s: session) => {
  let places =
    List.concat_mapi(rows(s), ~f=(row, line) =>
      List.concat_map(
        [("true", "false"), ("false", "true")], ~f=((b, other)) =>
        String.substr_index_all(
          Option.value(line, ~default=""),
          ~may_overlap=false,
          ~pattern=b,
        )
        |> List.map(~f=col => (row, col, b, other))
      )
    );
  if (!List.is_empty(places)) {
    let (row, col, b, other) = pick(s, places);
    replace(s, ~row, ~col, b, other);
  };
};

/* Make a call one of another function of the program, or no call but a
   constructor's; or make one of that. */
let edit_callee = (s: session) =>
  switch (functions(s) @ (has_constructor(s) ? ["C"] : [])) {
  | []
  | [_] => ()
  | [_, _, ..._] as fs =>
    let f = pick(s, fs);
    switch (calls_of(s, f)) {
    | [] => ()
    | calls =>
      let (row, col) = pick(s, calls);
      let g = pick(s, List.filter(fs, ~f=g => !String.equal(f, g)));
      replace(s, ~row, ~col, f, g);
    };
  };

let focus_bar = (s: session) => {
  let ed = Live.editor(live(s));
  let { bar, bar_from, _ }: Shown.t =
    Shown.of_run(Live.focus(live(s)), ed.dynamics);
  let n = List.length(bar);
  let i = bar_from + int(s, n - bar_from);
  act(
    s,
    By_hand,
    Printf.sprintf("focus bar %d", i),
    Project(SampleFocus(MoveTo(List.drop(ids(bar), n - i - 1)))),
  );
};

let gaps = (s: session): list(Id.t) => {
  let ed = Live.editor(live(s));
  List.filter(probes_from_top(s), ~f=id =>
    switch (selection(ed, ed.z, id)) {
    | ([_, ..._], None) => true
    | (_, Some(_))
    | ([], None) => false
    }
  );
};

/* Click ⊖, or come to it with an arrow; often in a finished run, where it is
   known where this goes, and after leaving a line with the focus bar. */
let to_gap = (s: session) => {
  if (int(s, 2) == 0) {
    answer(s, `Finish);
  };
  if (int(s, 2) == 0) {
    focus_bar(s);
  };
  switch (gaps(s)) {
  | [] => ()
  | lines =>
    /* often the line that the focus has left */
    let left =
      Live.focus(live(s)).probe
      |> Option.filter(~f=List.mem(lines, ~equal=Id.equal));
    let id =
      switch (left) {
      | Some(id) when int(s, 2) == 0 => id
      | Some(_)
      | None => pick(s, lines)
      };
    let ed = Live.editor(live(s));
    /* as Law has it */
    let goes_to = line(ed, ed.z, id).goes_to;
    let is_there = () => {
      let ed = Live.editor(live(s));
      let line = line(ed, ed.z, id);
      line.has_focus && Option.equal(Sample.equal, line.goes_to, goes_to);
    };
    if (int(s, 2) == 0) {
      Option.iter(
        goes_to,
        ~f=sample => {
          act(
            s,
            By_hand,
            "click a gap",
            Project(
              SampleFocus(Capture(Sample.capture_of_sample(sample))),
            ),
          );
          check(bool, "a click on ⊖ goes to that sample", true, is_there());
        },
      );
    } else {
      let settled =
        switch (run(s.now.cell)) {
        | Finished(targets) => Id.Map.mem(targets, id)
        | Stopped
        | Unsettled => false
        };
      focus_probe(s, Ask(id), id);
      /* the caret can bring other lines of Auto Probe, and so a run */
      if (settled && List.is_empty(s.now.queued)) {
        check(bool, "and an arrow does", true, is_there());
      };
    };
  };
};

/* P on a line: pin the call it is of, or the one around it, or unpin. */
let pin_line = (s: session) => {
  let ed = Live.editor(live(s));
  let shown = id =>
    Option.map(snd(selection(ed, ed.z, id)), ~f=sample => (id, sample));
  switch (List.filter_map(probes_from_top(s), ~f=shown)) {
  | [] => ()
  | lines =>
    let (id, sample) = pick(s, lines);
    let call =
      Option.is_some(sample.frame)
        ? [id, ...ids(sample.call_stack)] : ids(sample.call_stack);
    let pinned = () => Live.focus(live(s)).pinned;
    let before = pinned();
    switch (call) {
    | [] =>
      check(
        bool,
        "P pins a call",
        true,
        Option.is_none(Haz3lcore.ProbeProj.pin(sample)),
      )
    | [_, ..._] =>
      act(
        s,
        Option.is_some(before) ? Unpin : By_hand,
        "P on the line that shows "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        pin_action(sample),
      );
      check(
        option(list(testable(Id.pp, Id.equal))),
        "P pins the call shown, or unpins it",
        Option.equal(List.equal(Id.equal), before, Some(call))
          ? None : Some(call),
        pinned(),
      );
    };
  };
};

/* Go along a line: with an arrow, or a click on one of its samples, or on its ⊖.
   The focus then is there. */
let go_along = (s: session, id) => {
  let ed = Live.editor(live(s));
  let shown = line(ed, ed.z, id);
  let { samples, index, goes_to, _ }: Shown.line = shown;
  let arrow = Haz3lcore.ProbeProj.arrow_target(shown);
  let (name, target) =
    switch (index, int(s, 3)) {
    | (_, 0) => ("right", arrow(-1))
    | (_, 1) => ("left", arrow(1))
    | (Some(_), _) => (
        "click",
        List.is_empty(samples) ? None : Some(pick(s, samples)),
      )
    | (None, _) => ("click ⊖", goes_to)
    };
  Option.iter(
    target,
    ~f=sample => {
      act(
        s,
        By_hand,
        name
        ++ " on a line, to "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        Project(SampleFocus(Capture(Sample.capture_of_sample(sample)))),
      );
      let ed = Live.editor(live(s));
      let now = line(ed, ed.z, id);
      check(
        bool,
        "the line shows the sample gone to",
        true,
        now.has_focus
        && Option.equal(Sample.equal, now.goes_to, Some(sample)),
      );
    },
  );
};

/* Some steps along one line, as with the arrow keys held. */
let along_a_line = (s: session) =>
  switch (probes_from_top(s)) {
  | [] => ()
  | lines =>
    let id = pick(s, lines);
    for (_ in 0 to int(s, 4)) {
      go_along(s, id);
    };
  };

/* Pin a call, best a recursive one, and go along its line. */
let on_pinned_line = (s: session) => {
  let is_recursive = (sample: Sample.t) =>
    Option.exists(sample.frame, ~f=({ fn_def_id: fn, _ }) =>
      Option.is_some(fn)
      && List.exists(sample.call_stack, ~f=f =>
           Option.equal(Id.equal, f.fn_def_id, fn)
         )
    );
  if (Option.is_none(Live.focus(live(s)).pinned)) {
    Option.iter(sample(s, is_recursive), ~f=((_, sample)) =>
      act(s, By_hand, "pin a recursive call", Probe(Pin(call_of(sample))))
    );
  };
  for (_ in 0 to int(s, 3)) {
    Option.bind(Live.focus(live(s)).pinned, ~f=List.hd)
    |> Option.iter(~f=go_along(s));
  };
};

/* Click a sample in a call made for an argument of the pinned one; without a
   pin, pin a call that has such. */
let in_argument = (s: session) => {
  let is_in_argument = (pin: Sample.t, sample: Sample.t) => {
    let call = call_of(pin);
    let stack = ids(sample.call_stack);
    sample.step_start >= pin.step_start
    && sample.step_end <= pin.step_end
    && List.length(stack) >= List.length(call)
    && !List.is_suffix(stack, ~suffix=call, ~equal=Id.equal);
  };
  let all =
    Live.editor(live(s)).dynamics
    |> Id.Map.data
    |> List.concat
    |> List.filter(~f=(sample: Sample.t) =>
         Sample.equal_origin(sample.origin, Probe)
       );
  if (Option.is_none(Live.focus(live(s)).pinned)) {
    sample(s, sample =>
      Option.is_some(sample.frame)
      && List.exists(all, ~f=is_in_argument(sample))
    )
    |> Option.iter(~f=((_, sample)) =>
         act(
           s,
           By_hand,
           "pin a call with a call in its argument",
           Probe(Pin(call_of(sample))),
         )
       );
  };
  let pinned = Live.focus(live(s)).pinned;
  let pin =
    List.find(all, ~f=sample =>
      Option.is_some(sample.frame)
      && Option.equal(List.equal(Id.equal), Some(call_of(sample)), pinned)
    );
  Option.bind(pin, ~f=pin => sample(s, is_in_argument(pin)))
  |> Option.iter(~f=((_, sample: Sample.t)) =>
       act(
         s,
         By_hand,
         "click in an argument "
         ++ Test_Evaluator_Probes.format_sample_value(sample.value),
         Project(SampleFocus(Capture(Sample.capture_of_sample(sample)))),
       )
     );
  if (int(s, 2) == 0) {
    focus_bar(s);
  };
};

/* Show a number as a slider or fold it, or focus such a projector, as clicking
   on it does, or take it away. */
let project = (s: session) =>
  switch (Live.editor(live(s)).syntax.projector_list, digits(s)) {
  | ([], []) => ()
  | ([], places) =>
    let (row, col) = pick(s, places);
    caret(s, row, col);
    let kind = pick(s, [Haz3lcore.ProjectorCore.Kind.Fold, Slider]);
    act(
      s,
      Edit,
      "show as a " ++ Haz3lcore.ProjectorCore.Kind.show(kind),
      Project(SetIndicated(Specific(kind))),
    );
  | ([_, ..._] as projectors, _) =>
    let idx = int(s, List.length(projectors));
    let explicit = () =>
      switch (Live.request(live(s))) {
      | Some({ kind: Explicit, ids }) => ids
      | Some({ kind: Fill_gap | If_lost, _ })
      | None => []
      };
    let before = explicit();
    act(s, Other, "focus a projector", Project(Focus(idx, Fold, None)));
    check(
      bool,
      "focusing a projector asks for nothing",
      true,
      List.is_empty(explicit()) || List.equal(Id.equal, explicit(), before),
    );
    if (int(s, 3) == 0) {
      act(s, Edit, "take the projector away", Project(RemoveIndicated));
    };
  };

/* Toggle at the end of one of Auto Probe's lines. */
let hide = (s: session) => {
  let ed = Live.editor(live(s));
  switch (
    List.filter(
      probes_from_top(s),
      ~f=Id.Map.mem(ed.z.refractors.multis.ephemerals),
    )
  ) {
  | [] => ()
  | lines =>
    let line = pick(s, lines);
    Haz3lcore.TermData.extreme_measures(
      line,
      ed.syntax.term_data,
      ed.syntax.measured,
    )
    |> Option.iter(~f=((_, last: Util.Point.t)) => {
         caret(s, last.row, last.col);
         act(s, Toggle_probe, "hide the line", Probe(ToggleManual));
       });
  };
};

let toggle = (s: session) => {
  let (row, col) = random_place(s);
  caret(s, row, col);
  act(s, Toggle_probe, "toggle a probe", Probe(ToggleManual));
};

let toggle_auto = (s: session) => {
  let (row, col) = random_place(s);
  caret(s, row, col);
  act(s, Toggle_probe, "toggle probes on lines", Probe(ToggleAuto));
};

/* The focus bar's button */
let clear_all = (s: session) => {
  set_mode(~mode=Off, s);
  act(s, Clear_all, "clear all", Probe(RemoveAll));
  check(bool, "no probes", true, List.is_empty(probes(s.now.cell)));
  check(bool, "and no focus", false, has_focus(Live.focus(live(s))));
};

/* Pin the call around a line that Auto Probe shows at the caret, go to look at
   other definitions, and come back: the pin is there all the while. */
let pin_and_look_elsewhere = (s: session) => {
  let settle = () => {
    refresh(s);
    answer(s, `Finish);
  };
  let pinned = () => Live.focus(live(s)).pinned;
  set_mode(~mode=Caret, s);
  let (row, col) = random_place(s);
  caret(s, row, col);
  settle();
  if (Option.is_none(pinned())) {
    Option.iter(
      sample(s, sample => !List.is_empty(sample.call_stack)),
      ~f=((_, sample)) =>
      act(
        s,
        By_hand,
        "pin the call around "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        Project(SampleFocus(TogglePin(enclosing_call(sample)))),
      )
    );
  };
  Option.iter(
    pinned(),
    ~f=call => {
      /* unless it is of what was there before the program was retyped */
      let stays = msg =>
        switch (run(s.now.cell)) {
        | Finished(_) when !makes(program(s.now.cell), call) => ()
        | Finished(_)
        | Stopped
        | Unsettled =>
          check(
            option(list(testable(Id.pp, Id.equal))),
            msg,
            Some(call),
            pinned(),
          )
        };
      for (_ in 0 to int(s, 3)) {
        let (row, col) = random_place(s);
        caret(s, row, col);
        if (int(s, 3) > 0) {
          settle();
        };
        stays("the pin stays when the caret goes elsewhere");
      };
      caret(s, row, col);
      settle();
      stays("and when it comes back");
    },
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
  let goes_into = (sample: Sample.t) =>
    !
      phys_equal(
        ed.z,
        Haz3lcore.ProbePerform.go(
          ~statics=s.now.cell.editor.statics,
          ~syntax=ed.syntax,
          Live.step_action(sample),
          ed.z,
        ),
      );
  switch (int(s, 162)) {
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
          Project(SampleFocus(Capture(Sample.capture_of_sample(sample)))),
        );
        /* the page's other half of a click */
        focus_probe(s, By_hand, id);
      },
    )
  | n when n < 50 => focus_bar(s)
  | n when n < 51 => act(s, Reset, "reset", Project(SampleFocus(Reset)))
  | n when n < 55 =>
    switch (focus.pinned) {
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
          Project(SampleFocus(TogglePin(enclosing_call(sample)))),
        )
      )
    }
  | n when n < 58 =>
    Option.iter(sample(s, is_call), ~f=((_, sample)) =>
      act(
        s,
        /* the pinned call again: unpins it */
        Option.is_some(focus.pinned) ? Unpin : By_hand,
        "pin the call with result "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        Probe(Pin(call_of(sample))),
      )
    )
  | n when n < 62 =>
    Option.iter(sample(s, is_own_call), ~f=((_, sample)) =>
      act(
        s,
        /* it does nothing if the function's definition is in a fold */
        goes_into(sample) ? By_hand : Other,
        "step into the call with result "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        Probe(Live.step_action(sample)),
      )
    )
  | n when n < 64 =>
    switch (probes_from_top(s)) {
    | [] => ()
    | ids =>
      let id = pick(s, ids);
      focus_probe(s, Ask(id), id);
    }
  | n when n < 69 => toggle(s)
  | n when n < 75 =>
    /* long after the last edit, or not */
    if (int(s, 2) == 0) {
      refresh(s);
    };
    switch (s.undo) {
    | [] => ()
    | [(state, is_edit), ...rest] =>
      s.undo = rest;
      s.redo = [(s.now, is_edit), ...s.redo];
      restore(s, "undo", state, ~is_edit);
    };
  | n when n < 79 =>
    switch (s.redo) {
    | [] => ()
    | [(state, is_edit), ...rest] =>
      s.redo = rest;
      s.undo = [(s.now, is_edit), ...s.undo];
      restore(s, "redo", state, ~is_edit);
    }
  | n when n < 83 => answer(s, `Stream)
  | n when n < 85 => answer(s, `Time_out)
  | n when n < 90 => refresh(s)
  | n when n < 100 => answer(s, `Finish)
  | n when n < 103 => hide(s)
  | n when n < 105 =>
    let (row, col) = random_place(s);
    caret(s, row, col);
    act(s, Toggle_probe, "toggle a type", Probe(ToggleStatics));
  | n when n < 110 => project(s)
  | n when n < 117 => to_gap(s)
  | n when n < 124 => pin_line(s)
  | n when n < 130 => edit_callee(s)
  | n when n < 136 => on_pinned_line(s)
  | n when n < 142 => edit_condition(s)
  | n when n < 150 => in_argument(s)
  | n when n < 157 => along_a_line(s)
  | n when n < 161 => toggle_auto(s)
  | _ => clear_all(s)
  };
};

/* However the runs were overtaken and undone, the cell ends with the result of
 * its own program. */
let is_of_its_program = (s: session) => {
  let { result, editor, _ }: Web.CellEditor.Model.t = s.now.cell;
  let { elaborated, info_map, targets, _ }: Haz3lcore.CachedStatics.t =
    editor.statics;
  switch (
    Web.EvalResult.Model.get_value(result),
    Web.EvalResult.Model.run(result),
  ) {
  | (Some(shown), _) =>
    let request: WorkerServer.Request.value = {
      expr: elaborated,
      eval_info_map:
        EvalInfo.of_info_map(~probe_all=probe_all^, ~targets, info_map),
      prev: IncrEval.empty,
    };
    switch (WorkerServer.evaluate_sync(request)) {
    | Ok((value, _)) =>
      check(bool, "its own result", true, Exp.fast_equal(shown, value))
    | Error(_) => fail("a result of a program that fails")
    };
  /* an edit has made it endless */
  | (None, Stopped) => ()
  | (None, Finished(_) | Unsettled) => fail("no result")
  };
};

let session = (~worker=?, ~seed, ~steps, code) => {
  let { cell, _ }: Live.t = Live.load(~probe_all=seed mod 4 == 0, code);
  let s = {
    now: {
      cell,
      queued: [],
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
    known: Id.Map.empty,
    requested: [],
    mode: All,
    worker,
    rng: Random.State.make([|seed|]),
  };
  /* a third of the sessions start in another mode, some of them with only
     the user's own probes */
  try(
    {
      if (seed mod 3 == 0) {
        set_mode(s);
        for (_ in 1 to 3) {
          toggle(s);
        };
      };
      /* and in some many lines are hidden */
      if (seed mod 5 == 1) {
        for (_ in 1 to 6) {
          hide(s);
        };
      };
      for (_ in 1 to steps) {
        step(s);
      };
      refresh(s);
      answer(s, `Finish);
      /* after the steps, so that a seed's are the same as without */
      for (_ in 1 to 3) {
        pin_and_look_elsewhere(s);
        for (_ in 1 to 4) {
          step(s);
        };
      };
      refresh(s);
      answer(s, `Finish);
      if (Option.is_some(worker)) {
        is_of_its_program(s);
      };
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

let partial = {|let add(x, y) =
  let s = x + y in
  s
in
let p = add(10, _) in
let q = p(1) in
p(5)|};

let tests_of_sum = {|let sum(nums) =
  let go = fun (acc, xs) ->
    case xs
    | [] => acc
    | x::rest => go(acc + x, rest)
    end
  in
  go(0, nums)
in
test sum([1, 2, 3]) == 6 end;
test sum([5]) == 5 end;
test sum([]) == 0 end|};

let helper_in_recursion = {|let h(v) =
  v * 10
in
let g(n) =
  if n == 0
  then 0
  else h(n) + g(n - 1)
in
let f(x) =
  g(x)
in
f(2)|};

let one_calls_another = {|let a(n) =
  n + 1
in
let b(n) =
  a(n)
in
let r = a(1) in
b(2)|};

let printing = {|let f(x) =
  let _ = print(x) in
  x + 1
in
let a = f(1) in
let b = f(2) in
a + b|};

let typed_partial = {|let go(n, m) =
  if m == 0
  then n
  else go(m - 1, m - 1)
in
let mk: Int -> (Int -> Int) =
  fun a -> go(a, _) in
let p = mk(0) in
p(1);
p(2)|};

let constructor = {|type T = + C(Int) in
let f(x) =
  x + 1
in
let g(y) =
  f(y)
in
f(1);
g(2);
f(3)|};

let conditions = {|let c = true in
let f(x) =
  if c
  then x + 1
  else x * 2
in
let r = f(1) in
if c
then f(2)
else 20|};

let sub_on_its_line = {|let fact(n) =
  if n == 0
  then 1
  else
    let sub = fact(n - 1) in
    n * sub
in
fact(3)|};

let deep = {|let f(n) =
  if n == 0
  then 0
  else 1 + f(n - 1)
in
f(3);
f(290)|};

let arguments = {|let g(x) =
  let a = x + 1 in
  a * 2
in
let f(y) =
  let h = fun z ->
    g(z) + y in
  h
in
f(
  g(3)
)(
  g(f(1)(2))
)|};

let one_branch = {|let h(x) =
  x * 10
in
let g(x) =
  if x == 0
  then h(0)
  else
    let a = x + 1 in
    h(a)
in
let run(z) =
  let r1 = g(0) in
  let r2 = g(z) in
  r1 + r2
in
run(5)|};

let no_calls = {|type T = + Pair(Int, Int) in
let mk = Pair(1, _) in
let f = fun 1 ->
  2 in
let p = f(_) in
mk(2);
p(3);
p(1)|};

let type_function = {|let twice = typfun a -> fun (f, x) ->
  let y = f(x) in
  f(y)
in
let inc(n) =
  n + 1
in
twice@<Int>(inc, 1);
twice@<Int>(fun s ->
  s * 2, 5)|};

/* The worker takes several slices for it. */
let several_slices = {|let fib(n) =
  if n < 2
  then n
  else
    let a = fib(n - 1) in
    a + fib(n - 2)
in
fib(3);
fib(9)|};

/* With seeds that find faults this law has found before: each was seen to fail
   with one of their repairs undone, one or more for each program. */
let programs = [
  ("clamp", clamp, [0, 13]),
  ("clamp, a line that never runs", clamp_no_negative, [3, 20]),
  ("two calls in f", two_calls_in_f, [13, 24]),
  ("recursion", fact, [20, 23]),
  ("recursion on its own line", fact_let, [27, 39]),
  ("nested map", nested_map, [36]),
  ("two callers", two_callers, [0, 24]),
  ("a function mapped twice", classify_twice, [10, 26, 2000006]),
  ("two callers in a map", two_callers_in_map, [21, 31]),
  ("a partial application", partial, [13, 22]),
  ("several tests", tests_of_sum, [1, 6]),
  ("a helper called in a recursion", helper_in_recursion, [4, 19]),
  ("a function that another calls", one_calls_another, [0, 28]),
  ("printing", printing, [12, 21]),
  ("a typed partial application", typed_partial, [12, 26]),
  ("a constructor for a call", constructor, [4, 13]),
  ("conditions", conditions, [19, 30]),
  ("a recursive call on its own line", sub_on_its_line, [0, 34]),
  ("a recursion a few hundred deep", deep, [1, 4, 18]),
  ("calls in arguments", arguments, [4, 13, 31]),
  ("a call in one branch", one_branch, [3, 37]),
  ("applications that are no calls", no_calls, [12, 39]),
  ("calls of a type function", type_function, [2, 12]),
];

let env_int = name =>
  Option.map(Stdlib.Sys.getenv_opt(name), ~f=Int.of_string);

let print_drawn = ((n, seed)) => {
  let (name, _, _) = List.nth_exn(programs, n);
  Printf.sprintf(
    "%s, seed %d: HAZEL_FOCUS_SEED=%d ./run_tests test Evaluator.ProbeFocusRandom %d",
    name,
    seed,
    seed,
    n,
  );
};

/* New sessions, by QCHECK_SEED; the nightly run has many more of them. */
let drawn =
  QCheck.Test.make(
    ~name="sessions with new seeds",
    ~count=10,
    QCheck.make(
      ~print=print_drawn,
      QCheck.Gen.(
        pair(
          int_bound(List.length(programs) - 1),
          int_bound(1_000_000_000),
        )
      ),
    ),
    ((n, seed)) => {
      let (_, code, _) = List.nth_exn(programs, n);
      session(~seed, ~steps=40, code);
      true;
    },
  );

/* HAZEL_FOCUS_SEED=1000 HAZEL_FOCUS_SESSIONS=500 runs these seeds instead */
let tests = (
  "Evaluator.ProbeFocusRandom",
  List.map(programs, ~f=((name, code, seeds)) =>
    test_case(
      name,
      `Quick,
      () => {
        let seeds =
          switch (env_int("HAZEL_FOCUS_SEED")) {
          | None => seeds
          | Some(first) =>
            List.init(
              Option.value(env_int("HAZEL_FOCUS_SESSIONS"), ~default=1), ~f=n =>
              first + n
            )
          };
        List.iter(seeds, ~f=seed => session(~seed, ~steps=40, code));
      },
    )
  )
  @ [
    test_case("with the page's worker", `Quick, () =>
      List.iter([0, 1, 2, 3], ~f=seed =>
        Test_WorkerServer.Loop.with_client((~receive) =>
          session(
            ~worker={
              receive,
              answers: Queue.create(),
            },
            ~seed,
            ~steps=40,
            several_slices,
          )
        )
      )
    ),
    QCheck_alcotest.to_alcotest(drawn),
  ],
);
