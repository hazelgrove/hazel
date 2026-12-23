open Alcotest;
open Language;
open Test_Evaluator_ProbeFocus;

/* Random sessions in a live cell, against the tables in ProbeFocus.re: the
 * user types, undoes, moves the caret, adds, hides and removes probes, changes
 * Auto Probe's mode, folds code, clicks samples, pins and steps into calls,
 * while statics are deferred and runs stream, time out and finish at random
 * moments, or are overtaken by the next edit's or abandoned by an undo. After
 * each step the promises of the tables are checked, by this file's own reading
 * of them, and what every line shows is computed from the raw samples (Law).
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
  /* the probes that a request of the user's waits for, before the pass */
  mutable requested: list(Id.t),
  /* a setting of the page, so undo leaves it */
  mutable mode: Haz3lcore.AutoProbe.t,
  mutable worker: option(running),
  /* how many requests there have been */
  mutable sent: int,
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

/* WHAT A LINE SHOWS, by brute force: from the raw samples and the fields of
 * the focus alone, with none of the code that the page uses. A call is its
 * list of frame ids, innermost first; the functions of its frames come from
 * the samples. */
module Law = {
  type call = list(Id.t);
  type raw = {
    line: Id.t,
    call,
    /* of the innermost frame */
    fn: option(Id.t),
    first: int,
    last: int,
  };

  let in_or_beneath = (call: call, outer: call) =>
    List.is_suffix(call, ~suffix=outer, ~equal=Id.equal);
  let same = List.equal(Id.equal);
  let outer_part = (n, call) => List.drop(call, List.length(call) - n);
  let rec outer_calls = (call: call): list(call) =>
    switch (call) {
    | [] => [[]]
    | [_, ...caller] => [call, ...outer_calls(caller)]
    };

  let raw = (ed: editor): list(raw) =>
    Id.Map.to_alist(ed.dynamics)
    |> List.concat_map(~f=((_, samples)) =>
         List.filter_map(samples, ~f=(s: Sample.t) =>
           switch (s.origin) {
           | Print => None
           | Probe =>
             Some({
               line: s.syntax_id,
               call: ids(s.call_stack),
               fn: Option.bind(List.hd(s.call_stack), ~f=f => f.fn_def_id),
               first: s.step_start,
               last: s.step_end,
             })
           }
         )
       );

  /* Beyond this the law takes too long: a run that an edit made endless. */
  let is_small = (raws: list(raw)) =>
    List.length(raws) <= 250
    && List.for_all(raws, ~f=s => List.length(s.call) <= 30);

  /* The sample that each line shows. */
  let shown =
      (ed: editor, focus: Sample.Focus.t, all: list(raw))
      : (Id.t => option(raw)) => {
    let pinned = Option.map(focus.pinned_stack, ~f=ids);
    let sightline_frames =
      switch (focus.pinned_stack) {
      | Some(p) when !in_or_beneath(ids(focus.call_stack), ids(p)) => p
      | Some(_)
      | None => focus.call_stack
      };
    let sightline = ids(sightline_frames);
    let fn_of_call = (call: call): option(Id.t) => {
      let n = List.length(sightline) - List.length(call);
      n >= 0 && in_or_beneath(sightline, call)
        ? Option.bind(List.nth(sightline_frames, n), ~f=f => f.fn_def_id)
        : List.find_map(all, ~f=s => same(s.call, call) ? s.fn : None);
    };
    let has_lines = fn =>
      List.exists(all, ~f=s => Option.equal(Id.equal, s.fn, Some(fn)));
    let fns = call =>
      List.filter_map(outer_calls(call), ~f=c =>
        List.is_empty(c) ? None : fn_of_call(c)
      )
      |> List.filter(~f=has_lines);

    /* the root, and the path below it */
    let here = {
      let n_bar = focus.index + 1;
      let n =
        switch (pinned) {
        | None => n_bar
        | Some(p) when in_or_beneath(ids(focus.call_stack), p) =>
          max(n_bar, List.length(p))
        | Some(p) => List.length(p)
        };
      outer_part(n, sightline);
    };
    let next_on_sightline = call =>
      List.length(call) < List.length(sightline)
        ? Some(outer_part(List.length(call) + 1, sightline)) : None;
    let is_clicked = call =>
      switch (focus.anchor, call) {
      | (Some(anchor), [frame, ...caller]) =>
        Id.equal(anchor.probe_id, frame)
        && same(ids(anchor.stack), here)
        && same(caller, here)
      | (_, []) => false
      | (None, _) => false
      };
    let comes_again = (call, ~in_) =>
      Option.exists(fn_of_call(call), ~f=mem(fns(in_)));
    let root =
      switch (next_on_sightline(here)) {
      | Some(call) when is_clicked(call) && !comes_again(call, ~in_=here) => call
      | Some(_)
      | None => here
      };
    let rec extend = call =>
      switch (next_on_sightline(call)) {
      | Some(next) when !comes_again(next, ~in_=root) => extend(next)
      | Some(_)
      | None => call
      };
    let path = extend(root);
    let on_path = in_or_beneath(path);
    /* the inner call of a function twice on the path is the one shown */
    let is_shown_on_path = call =>
      on_path(call)
      && !
           List.exists(outer_calls(path), ~f=inner =>
             List.length(inner) > List.length(call)
             && Option.is_some(fn_of_call(call))
             && Option.equal(Id.equal, fn_of_call(inner), fn_of_call(call))
           );

    /* the calls below the path, in the order they are tried */
    let calls =
      List.map(all, ~f=s => s.call)
      |> List.dedup_and_sort(~compare=List.compare(Id.compare));
    let below = {
      let entered = call =>
        List.filter(all, ~f=s => in_or_beneath(s.call, call))
        |> List.map(~f=s => s.first)
        |> List.fold(~init=Int.max_value, ~f=min);
      let depth_on_path = call =>
        List.find_exn(outer_calls(call), ~f=on_path) |> List.length;
      List.filter(calls, ~f=call =>
        in_or_beneath(call, root) && !on_path(call)
      )
      |> List.map(~f=call =>
           (
             (- depth_on_path(call), entered(call), List.length(call)),
             call,
           )
         )
      |> List.stable_sort(~compare=((a, _), (b, _)) => Poly.compare(a, b))
      |> List.map(~f=snd);
    };
    let lines_of = call =>
      List.filter(all, ~f=s => same(s.call, call)) |> List.map(~f=s => s.line);
    let chosen =
      List.fold(
        below,
        ~init=[],
        ~f=(chosen, call) => {
          let is_shown = c => on_path(c) || List.mem(chosen, c, ~equal=same);
          let caller =
            List.find(List.tl_exn(outer_calls(call)), ~f=c =>
              !in_or_beneath(c, root)
              || same(c, root)
              || List.mem(calls, c, ~equal=same)
            );
          let shown_calls = outer_calls(path) @ chosen;
          let is_new =
            switch (fn_of_call(call)) {
            | Some(fn)
                when
                  List.exists(shown_calls, ~f=c =>
                    Option.equal(Id.equal, fn_of_call(c), Some(fn))
                  ) =>
              false
            | Some(_)
            | None =>
              !
                List.exists(
                  List.concat_map(shown_calls, ~f=lines_of),
                  ~f=mem(lines_of(call)),
                )
            };
          Option.for_all(caller, ~f=is_shown) && is_new
            ? [call, ...chosen] : chosen;
        },
      );

    line => {
      let is_call =
        Option.is_some(
          Option.bind(
            Statics.Map.lookup(line, ed.info_map),
            ~f=Sample.Focus.cur_var_ap,
          ),
        );
      let samples = List.filter(all, ~f=s => Id.equal(s.line, line));
      /* the evaluation of the pinned call */
      let pinned_sample =
        switch (pinned) {
        | Some([frame, ...caller]) =>
          List.find(all, ~f=s =>
            Id.equal(s.line, frame) && same(s.call, caller)
          )
        | Some([])
        | None => None
        };
      let samples =
        switch (pinned) {
        | None => samples
        | Some(p)
            when is_call && Option.exists(List.hd(p), ~f=Id.equal(line)) => samples
        | Some(p) =>
          List.filter(samples, ~f=s =>
            switch (pinned_sample) {
            | Some(pin) =>
              s.first >= pin.first
              && s.last <= pin.last
              || is_call
              && s.first <= pin.first
              && s.last >= pin.last
            | None =>
              in_or_beneath(s.call, p)
              || is_call
              && mem(p, line)
              && in_or_beneath(p, s.call)
            }
          )
        };
      /* the clicked sample, and the pinned call's own, show themselves as
         long as their call is on the path and shown */
      let by_ref = (~call, ~step, own) =>
        own && (!in_or_beneath(sightline, call) || is_shown_on_path(call))
          ? List.find(samples, ~f=s =>
              same(s.call, call) && Option.for_all(step, ~f=n => n == s.first)
            )
          : None;
      let clicked =
        Option.bind(focus.anchor, ~f=a =>
          by_ref(
            ~call=ids(a.stack),
            ~step=a.opened,
            Id.equal(a.probe_id, line),
          )
        );
      let own_pin =
        switch (pinned) {
        | Some([frame, ...caller]) =>
          by_ref(~call=caller, ~step=None, Id.equal(frame, line))
        | Some([])
        | None => None
        };
      let first_of = call => List.find(samples, ~f=s => same(s.call, call));
      /* innermost first, where you are before what is remembered below it */
      let (above, remembered) =
        List.partition_tf(
          List.filter(outer_calls(path), ~f=is_shown_on_path),
          ~f=in_or_beneath(here),
        );
      [
        () => clicked,
        () => own_pin,
        () => List.find_map(above @ remembered, ~f=first_of),
        () => List.find_map(chosen, ~f=first_of),
      ]
      |> List.find_map(~f=f => f());
    };
  };

  let check = (ed: editor, focus: Sample.Focus.t, lines: list(Id.t)) => {
    let all = raw(ed);
    if (is_small(all)) {
      let shown = shown(ed, focus, all);
      List.iter(
        lines,
        ~f=line => {
          let show = (call, step) =>
            sprintf(
              "step %d in [%s]",
              step,
              String.concat(~sep=" ", List.map(call, ~f=Id.show)),
            );
          check(
            option(string),
            "what the line shows",
            Option.map(shown(line), ~f=s => show(s.call, s.first)),
            Option.map(snd(selection(ed, ed.z, line)), ~f=s =>
              show(ids(s.call_stack), s.step_start)
            ),
          );
        },
      );
    };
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
  let caret_line = Haz3lcore.ProbePerform.caret_line(~syntax=ed.syntax, ed.z);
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
        met:
          was.met
          || Option.exists(focus.anchor, ~f=a =>
               mem(requested, a.probe_id) && mem(was.asked, a.probe_id)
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
      /* drawn once more after Auto Probe is turned off */
      || Haz3lcore.AutoProbe.equal(s.mode, Off)
      && !mem(manuals(s.now.cell), frame.id)
      /* Auto Probe's line may take the place of the probe removed */
      || mem(manuals(before.cell), frame.id)
      && !mem(manuals(s.now.cell), frame.id),
    )
  | _ => ()
  };
  switch (step, focus.pinned_stack) {
  | (Toggle_probe, Some([frame, ..._])) =>
    promise(
      "the probe of the pinned call is there",
      mem(live_probes, frame.id) || !mem(probes(before.cell), frame.id),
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

  Law.check(ed, focus, live_probes);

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
    } else if (no_probes) {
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
                snd(
                  selection(
                    ed,
                    with_focus(
                      ed.z,
                      {
                        ...was.focus,
                        pinned_stack: focus.pinned_stack,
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
    /* the lines shown of each function belong to one call, except the pinned
       call's own line, which can be clicked for its other calls */
    let is_pinned_line = id =>
      switch (focus.pinned_stack) {
      | Some([frame, ..._]) => Id.equal(frame.id, id)
      | Some([])
      | None => false
      };
    if (has_focus(focus)) {
      let calls =
        List.filter(live_probes, ~f=id => !is_pinned_line(id))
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

/* More steps than any of these programs takes, unless an edit made it
   endless. */
let budget = 5000;

/* Requests go out as the page sends them, and the worker drops what it was
   doing for each. */
let send = (s: session, request: WorkerServer.Request.value) => {
  s.sent = s.sent + 1;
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

let explicit_request = (cell): list(Id.t) =>
  switch (cell_zipper(cell).refractors.pending_probe_cursor) {
  | Some({ kind: Explicit, ids }) => ids
  | Some({ kind: Fill_gap | If_lost, _ })
  | None => []
  };

let take = (~updated=?, s: session, step, name, f: Live.t => Live.t) => {
  let before = s.now;
  s.requested =
    explicit_request(Option.value(updated, ~default=before.cell));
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
  s.mode = pick(s, [Haz3lcore.AutoProbe.Off, Off, Caret, Caret, All, All]);
  let sent = s.sent;
  let pass = () =>
    take(
      s,
      Other,
      "Auto Probe " ++ Haz3lcore.AutoProbe.show(s.mode),
      Live.calculate(~autoprobe_mode=s.mode, ~is_edited=false),
    );
  /* probes turned off are drawn once more (clear_autoprobe) */
  pass();
  pass();
  check(
    bool,
    "one run has all of Auto Probe's lines",
    true,
    Haz3lcore.AutoProbe.equal(s.mode, Off)
    || s.sent <= sent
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

let is_call = (sample: Sample.t) => Option.is_some(sample.frame);

let step = (s: session) => {
  let ed = Live.editor(live(s));
  let focus = zipper(s).refractors.sample_focus;
  /* of a function of the program, which one can step into */
  let is_own_call = (sample: Sample.t) =>
    Option.bind(sample.frame, ~f=frame => frame.fn_def_id)
    |> Option.exists(~f=Id.Map.mem(ed.info_map));
  switch (int(s, 113)) {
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
  | n when n < 86 => answer(s, `Stream)
  | n when n < 88 => answer(s, `Time_out)
  | n when n < 93 => refresh(s)
  | n when n < 103 => answer(s, `Finish)
  | n when n < 106 => hide(s)
  | n when n < 108 =>
    let (row, col) = random_place(s);
    caret(s, row, col);
    act(s, Toggle_probe, "toggle a type", Probe(ToggleStatics));
  | _ => project(s)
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
    requested: [],
    mode: All,
    worker: None,
    sent: 0,
    answers: Queue.create(),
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
  ("two callers", two_callers),
  ("a function mapped twice", classify_twice),
  ("two callers in a map", two_callers_in_map),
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
