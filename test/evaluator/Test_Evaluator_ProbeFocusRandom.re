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
  /* lines the user asked for, and whether one has had the focus */
  asked: list(Id.t),
  met: bool,
  /* the last line edited, with nothing since that would leave its gap */
  must_fill: option(Id.t),
  /* the pin was taken away, with no request since: a lost focus must be put
     right by the next run, also by one that stopped */
  unpinned: bool,
};

/* Everything undo restores. (The app gives the answer of a run that was under
 * way to whatever state undo restores; here each state has its own run.) */
type state = {
  cell: Web.CellEditor.Model.t,
  queued: list(WorkerServer.Request.value),
  outlook,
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
           /* what a print shows is no probe's sample */
           Sample.is_probe_origin(s.origin)
           && (
             List.is_suffix(stack, ~suffix=call, ~equal=Id.equal)
             || List.equal(Id.equal, [s.syntax_id, ...stack], call)
           );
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

/* WHAT A LINE SHOWS, by brute force: from the raw samples and the fields of
 * the focus alone, with none of the code that the page uses. A call is its
 * list of frame ids, innermost first. The function of a call is what the
 * samples say; the focus names functions too, but an edit can have made its
 * calls calls of others. */
module Law = {
  type call = list(Id.t);
  type raw = {
    line: Id.t,
    call,
    /* the function of each of these calls: its own, its caller's, ... */
    fns: list(option(Id.t)),
    /* and of the call that this sample is the result of */
    callee: option(Id.t),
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
               fns: List.map(s.call_stack, ~f=f => f.fn_def_id),
               callee: Option.bind(s.frame, ~f=f => f.fn_def_id),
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

  type what_lines_show = {
    /* the sample that a line shows */
    shown: Id.t => option(raw),
    /* the one that a click or an arrow on it goes to if it shows ⊖ */
    goes_to: Id.t => option(raw),
  };

  let read =
      (ed: editor, focus: Sample.Focus.t, all: list(raw)): what_lines_show => {
    let pinned = Option.map(focus.pinned_stack, ~f=ids);
    let sightline =
      switch (pinned) {
      | Some(p) when !in_or_beneath(ids(focus.call_stack), p) => p
      | Some(_)
      | None => ids(focus.call_stack)
      };
    let fn_of_call = (call: call): option(Id.t) =>
      List.find_map(all, ~f=s =>
        if (!List.is_empty(call) && in_or_beneath(s.call, call)) {
          List.nth_exn(s.fns, List.length(s.call) - List.length(call));
        } else if (same([s.line, ...s.call], call)) {
          s.callee;
        } else {
          None;
        }
      );
    let has_lines = fn =>
      List.exists(all, ~f=s =>
        switch (s.fns) {
        | [Some(f), ..._] => Id.equal(f, fn)
        | [None, ..._]
        | [] => false
        }
      );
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
      | Some(next) when !comes_again(next, ~in_=call) => extend(next)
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
          let is_shown = c =>
            is_shown_on_path(c) || List.mem(chosen, c, ~equal=same);
          let caller =
            List.find(List.tl_exn(outer_calls(call)), ~f=c =>
              in_or_beneath(root, c) || List.mem(calls, c, ~equal=same)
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
          Option.for_all(caller, ~f=c => same(c, root) || is_shown(c))
          && is_new
            ? [call, ...chosen] : chosen;
        },
      );

    let is_call = line =>
      Option.is_some(
        Option.bind(
          Statics.Map.lookup(line, ed.info_map),
          ~f=Sample.Focus.cur_var_ap,
        ),
      );
    /* what the pin leaves of a line's samples */
    let visible = line => {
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
      switch (pinned) {
      | None => samples
      | Some(p)
          when
            is_call(line) && Option.exists(List.hd(p), ~f=Id.equal(line)) => samples
      | Some(p) =>
        List.filter(samples, ~f=s =>
          switch (pinned_sample) {
          | Some(pin) =>
            s.first >= pin.first
            && s.last <= pin.last
            || is_call(line)
            && s.first <= pin.first
            && s.last >= pin.last
          | None =>
            in_or_beneath(s.call, p)
            || is_call(line)
            && mem(p, line)
            && in_or_beneath(p, s.call)
          }
        )
      };
    };
    let shown = line => {
      let samples = visible(line);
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
    /* the first under the call where you are, or else around it */
    let goes_to = line =>
      List.find_map(outer_calls(root), ~f=around =>
        List.find(visible(line), ~f=s => in_or_beneath(s.call, around))
      );
    {
      shown,
      goes_to,
    };
  };

  /* The sample that a click or an arrow on this line goes to, if it shows ⊖,
     as ids of its call and its first step. */
  let gap_goes_to = (ed: editor, line): option((call, int)) => {
    let all = raw(ed);
    if (is_small(all)) {
      let { shown, goes_to } = read(ed, ed.z.refractors.sample_focus, all);
      Option.is_some(shown(line))
        ? None : Option.map(goes_to(line), ~f=s => (s.call, s.first));
    } else {
      None;
    };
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

  let check = (ed: editor, focus: Sample.Focus.t, lines: list(Id.t)) => {
    let all = raw(ed);
    if (is_small(all)) {
      let { shown, _ } = read(ed, focus, all);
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
      /* it was clicked, and the focus bar has not moved since */
      let has_it =
        Option.exists(was.focus.anchor, ~f=a =>
          Id.equal(a.probe_id, id)
          && List.length(a.stack) == was.focus.index
          + 1
        );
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
      List.is_empty(s.now.queued) && !outdated(s.now.cell),
    )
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
  switch (run) {
  | Finished(_) => Law.check_frames(ed)
  | Stopped
  | Unsettled => ()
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
        /* the clicked line did not run in its call this time */
        let anchor_gone =
          Option.exists(was.focus.anchor, ~f=a =>
            !
              List.exists(samples_of(ed, a.probe_id), ~f=(s: Sample.t) =>
                List.equal(Id.equal, ids(s.call_stack), ids(a.stack))
              )
          );
        let was_unanchored = {
          ...was.focus,
          anchor: None,
          time: None,
          step_range: None,
        };
        /* at the top level, with no call left on the path: no focus either */
        let nothing_left =
          path_dead && List.is_empty(Sample.Focus.focused_call(was.focus));
        if (dead || nothing_left) {
          {
            ...was,
            focus,
            lost: true,
          };
        } else if (finished
                   && anchor_gone
                   && same_place(was_unanchored, focus)) {
          {
            ...was,
            focus,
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
  let { queued, cell }: Live.t = f(live(s));
  s.now = {
    ...s.now,
    queued: queued^,
    cell,
  };
  check_step(s, step, before);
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
  let { queued, cell }: Live.t =
    Live.calculate(
      ~autoprobe_mode=s.mode,
      ~statics_mode=is_edit ? Defer : Normal,
      ~is_edited=is_edit,
      live(s),
    );
  s.now = {
    ...s.now,
    queued: queued^,
    cell,
  };
  check_step(s, Restore, before);
  /* Auto Probe's lines come back with a state from before it was turned off, and
     go as they went then */
  if (Haz3lcore.AutoProbe.equal(s.mode, Off)) {
    take(
      s,
      Other,
      "the next frame",
      Live.calculate(~autoprobe_mode=s.mode, ~is_edited=false),
    );
  };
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

let answer = (s: session, how) =>
  switch (s.now.queued, how) {
  | ([], _) => ()
  | (_, `Stream) =>
    let steps = 1 + int(s, 400);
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

let set_mode = (s: session) => {
  s.mode = pick(s, [Haz3lcore.AutoProbe.Off, Off, Caret, Caret, All, All]);
  let runs = List.length(s.now.queued);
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
let calls_of = (s: session, f): list((int, int)) =>
  List.concat_mapi(rows(s), ~f=(row, line) =>
    Option.value_map(line, ~default=[], ~f=line =>
      String.substr_index_all(line, ~may_overlap=false, ~pattern=f ++ "(")
      |> List.filter(~f=col =>
           col == 0
           || !Char.is_alphanum(line.[col - 1])
           && !String.is_prefix(line, ~prefix="let " ++ f ++ "(")
         )
      |> List.map(~f=col => (row, col))
    )
  );

/* Make a call one of another function of the program. */
let edit_callee = (s: session) =>
  switch (functions(s)) {
  | []
  | [_] => ()
  | [_, _, ..._] as fs =>
    let f = pick(s, fs);
    switch (calls_of(s, f)) {
    | [] => ()
    | calls =>
      let (row, col) = pick(s, calls);
      let g = pick(s, List.filter(fs, ~f=g => !String.equal(f, g)));
      act(
        s,
        Other,
        sprintf("select %s on row %d", f, row),
        Select(
          PointToPoint((
            Live.point(row, col),
            Live.point(row, col + String.length(f)),
          )),
        ),
      );
      String.iter(g, ~f=c => key(s, String.of_char(c)));
    };
  };

/* What the page knows of a probe, as ProbeProj has it. */
let dynamics_info = (ed: editor, id): Dynamics.Info.t => {
  let sample_focus = ed.z.refractors.sample_focus;
  {
    samples: samples_of(ed, id),
    sample_focus,
    pinned_interval:
      Haz3lcore.ProjectorInfo.pinned_interval(~sample_focus, ed.dynamics),
    below:
      Sample.Selection.below_of(
        ~cursor=sample_focus,
        ~probe_id=id,
        ed.dynamics,
      ),
  };
};

let focus_bar = (s: session) => {
  let i = int(s, List.length(Live.focus(live(s)).call_stack) + 1) - 1;
  act(
    s,
    By_hand,
    Printf.sprintf("focus bar %d", i),
    Project(SampleFocus(SetIndex(i))),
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

/* The clicked sample, if it is this line's and you are in its call: the focus
   bar moves you, and leaves the sample remembered. */
let focus_on_line = (s: session, line): option(Sample.span_ref) => {
  let focus = Live.focus(live(s));
  Option.filter(focus.anchor, ~f=anchor =>
    Id.equal(anchor.probe_id, line)
    && List.length(anchor.stack) == focus.index
    + 1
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
      Option.map(Live.focus(live(s)).anchor, ~f=anchor => anchor.probe_id)
      |> Option.filter(~f=List.mem(lines, ~equal=Id.equal));
    let id =
      switch (left) {
      | Some(id) when int(s, 2) == 0 => id
      | Some(_)
      | None => pick(s, lines)
      };
    let ed = Live.editor(live(s));
    let expected = Law.gap_goes_to(ed, id);
    let goes_there = () =>
      Option.iter(expected, ~f=((call, step)) => {
        check(
          bool,
          "⊖ goes to the sample nearest to where you are",
          true,
          Option.exists(focus_on_line(s, id), ~f=a =>
            List.equal(Id.equal, ids(a.stack), call)
            && Option.equal(Int.equal, a.opened, Some(step))
          ),
        )
      });
    if (int(s, 2) == 0) {
      Dynamics.Info.most_aligned_sample(
        ap_id_of(ed, id),
        dynamics_info(ed, id),
      )
      |> Option.iter(~f=sample => {
           act(
             s,
             By_hand,
             "click a gap",
             Project(
               SampleFocus(
                 Capture(
                   Sample.capture_of_sample(sample),
                   ap_id_of(ed, id),
                 ),
               ),
             ),
           );
           goes_there();
         });
    } else {
      let settled =
        switch (run(s.now.cell)) {
        | Finished(targets) => Id.Map.mem(targets, id)
        | Stopped
        | Unsettled => false
        };
      let before = focus_on_line(s, id);
      focus_probe(s, Ask(id), id);
      switch (before) {
      | Some(_) =>
        /* as when another call of the pinned line was clicked */
        check(
          option(testable(Sample.pp_span_ref, Poly.equal)),
          "an arrow leaves the focus on its line",
          before,
          focus_on_line(s, id),
        )
      /* the caret can bring other lines of Auto Probe, and so a run */
      | None =>
        if (settled && List.is_empty(s.now.queued)) {
          goes_there();
        }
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
    let ap_id = ap_id_of(ed, id);
    let call =
      Option.is_some(ap_id)
        ? [id, ...ids(sample.call_stack)] : ids(sample.call_stack);
    let pinned = () => Option.map(Live.focus(live(s)).pinned_stack, ~f=ids);
    let before = pinned();
    switch (Haz3lcore.ProbeProj.pin(~ap_id, sample)) {
    | None => check(bool, "P pins a call", true, List.is_empty(call))
    | Some(action) =>
      act(
        s,
        Option.is_some(before) ? Unpin : By_hand,
        "P on the line that shows "
        ++ Test_Evaluator_Probes.format_sample_value(sample.value),
        switch (action) {
        | Probe(a) => Probe(a)
        | SampleFocus(a) => Project(SampleFocus(a))
        | Remove
        | Escape(_)
        | EscapeToLineEnd(_)
        | SetSyntax(_)
        | JoinTextLines(_)
        | FocusById(_) => fail("P pins")
        },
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
  switch (int(s, 130)) {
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
  | n when n < 50 => focus_bar(s)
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
  | _ => edit_callee(s)
  };
};

let session = (~seed, ~steps, code) => {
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
    requested: [],
    mode: All,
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
      refresh(s);
      answer(s, `Finish);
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
  ("a partial application", partial),
  ("several tests", tests_of_sum),
  ("a helper called in a recursion", helper_in_recursion),
  ("a function that another calls", one_calls_another),
  ("printing", printing),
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
