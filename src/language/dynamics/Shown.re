open Util;

/* See Shown.rei; what a line shows is specified in ProbeFocus.re. */

/* A call, as a node in the tree of calls: its caller is above it. */
type call = {
  uid: int, /* a caller's is less than its callees' */
  caller: option(call),
  depth: int, /* the top level's is 0 */
  frame: CallStack.frame,
  /* the first step that anything in or beneath it ran */
  mutable entered: int,
  /* and the last */
  mutable left: int,
  /* the lines with a sample taken in it */
  mutable lines: list(Id.t),
};

/* A callee's key: its caller's uid and its frame's id. */
module CalleeKey = {
  type t = (int, Id.t);
  let compare = Tuple2.compare(~cmp1=Int.compare, ~cmp2=Id.compare);
  let sexp_of_t = Tuple2.sexp_of_t(Int.sexp_of_t, Id.sexp_of_t);
  let hash: t => int = Hashtbl.hash;
};

/* The calls of a run: those that a sample was taken in or beneath, or that one
 * is the result of; and after them, by uid, those that only the run's word for
 * the pinned call tells of (Sample.mk_pinned). */
type run = {
  top: call,
  callees: Hashtbl.t((int, Id.t), call),
  calls: array(call), /* by uid */
  n_sampled: int,
  samples: Id.Map.t(list((Sample.t, call))), /* each line's */
  /* Whether a call is one of a function with probed lines, also if it did not
     come to any. Library functions (map, fold_left) and unprobed helpers have
     none, so they never cut the path: a nested or iterating map call is no
     recursive call of anything the user sees. */
  has_lines: call => bool,
};

let work = ref(0);

let top_frame: CallStack.frame = {
  id: Id.invalid,
  name: None,
  fn_def_id: None,
};

/* Goes through the samples once. The evaluator's stacks share their tails, so
 * that a stack is followed out only to the first part of it seen before. */
let run_of = (all: Id.Map.t(list(Sample.t))): run => {
  let mk = (~uid, ~caller, frame) => {
    uid,
    caller,
    depth: Option.value_map(caller, ~default=0, ~f=c => c.depth + 1),
    frame,
    entered: Int.max_value,
    left: Int.min_value,
    lines: [],
  };
  let top = mk(~uid=0, ~caller=None, top_frame);
  let calls = ref([top]);
  let n = ref(1);
  let callees = Hashtbl.create(~size=256, (module CalleeKey));
  let callee = (caller: call, frame: CallStack.frame): call => {
    let key = (caller.uid, frame.id);
    switch (Hashtbl.find(callees, key)) {
    | Some(c) => c
    | None =>
      let c = mk(~uid=n^, ~caller=Some(caller), frame);
      incr(n);
      Hashtbl.set(callees, ~key, ~data=c);
      calls := [c, ...calls^];
      c;
    };
  };
  let seen: PhysMemo.t(CallStack.t, call) = PhysMemo.create();
  let call_of = (stack: CallStack.t): call => {
    let rec follow_out = (stack: CallStack.t, inner) => {
      incr(work);
      switch (stack, PhysMemo.find(seen, stack)) {
      | ([], _) => (top, inner)
      | (_, Some(c)) => (c, inner)
      | ([frame, ...callers], None) =>
        follow_out(callers, [(frame, stack), ...inner])
      };
    };
    let (outer, inner) = follow_out(stack, []);
    List.fold(
      inner,
      ~init=outer,
      ~f=(caller, (frame, stack)) => {
        let c = callee(caller, frame);
        PhysMemo.set(seen, stack, c);
        c;
      },
    );
  };
  let fns = Hash_set.create((module Id.Key));
  let pinned = ref([]);
  let samples =
    Id.Map.map(
      all,
      ~f=
        List.filter_map(~f=(s: Sample.t) =>
          switch (s.origin) {
          | Print => None
          | Pin =>
            pinned := Option.to_list(Sample.call_of(s)) @ pinned^;
            None;
          | Probe =>
            let c = call_of(s.call_stack);
            c.entered = min(c.entered, s.step_start);
            c.left = max(c.left, s.step_end);
            c.lines = [s.syntax_id, ...c.lines];
            Option.iter(s.frame, ~f=frame => ignore(callee(c, frame)));
            Some((s, c));
          }
        ),
    );
  let n_sampled = n^;
  List.iter(pinned^, ~f=stack => ignore(call_of(stack)));
  let calls = Array.of_list_rev(calls^);
  for (uid in Array.length(calls) - 1 downto 1) {
    let c = calls[uid];
    Option.iter(
      c.caller,
      ~f=caller => {
        caller.entered = min(caller.entered, c.entered);
        caller.left = max(caller.left, c.left);
      },
    );
    if (!List.is_empty(c.lines)) {
      Option.iter(c.frame.fn_def_id, ~f=Hash_set.add(fns));
    };
  };
  {
    top,
    callees,
    calls,
    n_sampled,
    samples,
    has_lines: c => Option.exists(c.frame.fn_def_id, ~f=Hash_set.mem(fns)),
  };
};

/* The calls of a path that ran, from the top level in. */
let calls_on = (run: run, path: list(Id.t)): list(call) => {
  let rec follow_in = (c, outer_first, ran) => {
    incr(work);
    switch (outer_first) {
    | [id, ...rest] =>
      switch (Hashtbl.find(run.callees, (c.uid, id))) {
      | Some(c) => follow_in(c, rest, [c, ...ran])
      | None => List.rev(ran)
      }
    | [] => List.rev(ran)
    };
  };
  follow_in(run.top, List.rev(path), [run.top]);
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type line = {
  samples: list(Sample.t),
  index: option(int),
  goes_to: option(Sample.t),
  has_focus: bool,
  is_reachable: bool,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  focus: Sample.Focus.t,
  lines: Id.Map.t(line),
  here: list(Id.t),
  clicked: option(list(Id.t)),
  chosen: option(Sample.t),
  steps: option((int, int)),
  bar: CallStack.t,
  bar_from: int,
  bar_pin: option(int),
  n_ran: int,
  is_on_something: bool,
  has_pinned_call: bool,
};

let answer = (run: run, focus: Sample.Focus.t): t => {
  let { calls, index, probe, pinned }: Sample.Focus.t = focus;
  let n_calls = Array.length(run.calls);
  let n_pinned = Option.value_map(pinned, ~default=0, ~f=List.length);

  /* THE PIN leaves the samples taken while the pinned call was evaluated, its
     arguments with it, and those of calls whose evaluation contains it; if its
     own line has none, those beneath it, and of the calls that lead to it. */
  let pinned_path = Option.value_map(pinned, ~default=[], ~f=calls_on(run));
  let leads_to_pin = Array.create(~len=n_calls, false);
  List.iter(pinned_path, ~f=c => leads_to_pin[c.uid] = true);
  let pinned_call =
    List.last(pinned_path) |> Option.filter(~f=c => c.depth == n_pinned);
  let in_pinned = Array.create(~len=n_calls, false);
  Option.iter(pinned_call, ~f=pin =>
    Array.iter(run.calls, ~f=c =>
      in_pinned[c.uid] =
        c.uid == pin.uid
        || Option.exists(c.caller, ~f=caller => in_pinned[caller.uid])
    )
  );
  let samples_of = id =>
    Id.Map.find(run.samples, id) |> Option.value(~default=[]);
  let pinned_line = Option.bind(pinned, ~f=List.hd);
  let pinned_sample =
    Option.both(pinned_line, Option.bind(pinned_call, ~f=c => c.caller))
    |> Option.bind(~f=((id, caller)) =>
         List.find(samples_of(id), ~f=((_, c)) => c.uid == caller.uid)
       )
    |> Option.map(~f=fst);
  let is_visible = ((s: Sample.t, c)) =>
    Option.is_none(pinned)
    || Option.equal(Id.equal, Some(s.syntax_id), pinned_line)
    || (
      switch (pinned_sample) {
      | Some(pin) =>
        switch (
          Sample.Focus.step_containment(
            ~focus_range=Some((pin.step_start, pin.step_end)),
            s,
          )
        ) {
        | StepEqual
        | StepContainedWithin => true
        | StepContains => Option.is_some(s.frame)
        | StepDisjointBefore
        | StepDisjointAfter
        | StepNoFocus => false
        }
      | None =>
        in_pinned[c.uid]
        || Option.exists(s.frame, ~f=frame =>
             Hashtbl.find(run.callees, (c.uid, frame.id))
             |> Option.exists(~f=callee => leads_to_pin[callee.uid])
           )
      }
    );

  /* Whether the call was made for an argument of the pinned one. Those that
     lead to it are not as deep. */
  let is_in_argument = c =>
    Option.exists(pinned_sample, ~f=(pin: Sample.t) =>
      !in_pinned[c.uid]
      && c.depth >= n_pinned
      && c.entered >= pin.step_start
      && c.entered <= pin.step_end
    );

  /* THE PATH: the user's, if it comes to a call that the pin leaves, or else the
     pinned call's (they clicked another sample of its line, which shows them
     all). Where you are is the focus bar's position, but never above the first
     such call: the lines of those are hidden. */
  let is_told_of = c => c.uid < run.n_sampled || leads_to_pin[c.uid];
  let calls_that_ran = List.take_while(calls_on(run, calls), ~f=is_told_of);
  let n_outside =
    switch (pinned) {
    | None => Some(0)
    | Some(pin) when Sample.Focus.runs_through(calls, ~call=pin) =>
      Some(n_pinned)
    | Some(_) =>
      List.find(calls_that_ran, ~f=is_in_argument)
      |> Option.map(~f=c => c.depth)
    };
  let (stored, n_here) =
    switch (n_outside, pinned) {
    | (Some(n), _) => (calls, max(index + 1, n))
    | (None, Some(pin)) => (pin, n_pinned)
    | (None, None) => (calls, index + 1)
    };
  let here = List.drop(stored, List.length(stored) - n_here);
  let ran = Option.is_some(n_outside) ? calls_that_ran : pinned_path;
  let fn_of = c => run.has_lines(c) ? c.frame.fn_def_id : None;
  let (outer, below) = List.split_n(ran, n_here + 1);
  /* below where you are, the path goes on up to the first call of a function
     that is on it already */
  let (_, path) =
    List.fold_until(
      below,
      ~init=(List.filter_map(outer, ~f=fn_of), List.rev(outer)),
      ~finish=Fn.id,
      ~f=((fns, path), c) =>
      switch (fn_of(c)) {
      | Some(fn) when List.mem(fns, fn, ~equal=Id.equal) => Stop((fns, path))
      | fn => Continue((Option.to_list(fn) @ fns, [c, ...path]))
      }
    );
  /* THE ROOT: where you are, or the call that was clicked where it is called.
     Not a call of a function that is shown where you are. */
  let is_at_call_site = Sample.Focus.is_at_call_site(focus);
  let is_clicked_call =
    is_at_call_site && Option.is_some(n_outside) && index + 1 == n_here;
  let n_path = List.length(path) - 1;
  let n_root =
    is_clicked_call && (n_path > n_here || List.length(ran) - 1 <= n_here)
      ? n_here + 1 : n_here;

  /* By uid: whether the call is shown (its function's lines show it, and those
     of its callees may), and how deep the path leads to it. */
  let shown = Array.create(~len=n_calls, false);
  let path_depth = Array.create(~len=n_calls, -1);
  List.iter(path, ~f=c => path_depth[c.uid] = c.depth);
  Array.iter(run.calls, ~f=c =>
    if (path_depth[c.uid] < 0) {
      Option.iter(c.caller, ~f=caller =>
        path_depth[c.uid] = path_depth[caller.uid]
      );
    }
  );
  let is_on_path = c => path_depth[c.uid] == c.depth;

  /* The functions and lines that a call shows already. Of a function called
     twice on the path, the inner call is shown. */
  let fns = Hash_set.create((module Id.Key));
  let lines = Hash_set.create((module Id.Key));
  let show = c => {
    shown[c.uid] = true;
    Option.iter(c.frame.fn_def_id, ~f=Hash_set.add(fns));
    List.iter(c.lines, ~f=Hash_set.add(lines));
  };
  let is_shown_elsewhere = c =>
    Option.exists(c.frame.fn_def_id, ~f=Hash_set.mem(fns));
  List.iter(path, ~f=c =>
    if (!is_shown_elsewhere(c)) {
      show(c);
    } else {
      List.iter(c.lines, ~f=Hash_set.add(lines));
    }
  );

  /* THE CHOICE beneath the root, made once for all lines: made line by line,
     neighbouring ones would show different calls (both branches of an if). Only
     in calls that are shown, where one of a function without lines does not
     count. */
  let around = Array.create(~len=n_calls, 0);
  Array.iter(run.calls, ~f=c =>
    Option.iter(c.caller, ~f=caller =>
      around[c.uid] = run.has_lines(caller) ? caller.uid : around[caller.uid]
    )
  );
  let is_inside_shown = c => {
    let caller = run.calls[around[c.uid]];
    caller.depth <= n_root || shown[caller.uid];
  };
  Array.to_list(run.calls)
  |> List.filter(~f=(c: call) =>
       !List.is_empty(c.lines)
       && path_depth[c.uid] >= n_root
       && !is_on_path(c)
     )
  |> List.sort(
       ~compare=
         Comparable.lexicographic([
           (a, b) => Int.compare(path_depth[b.uid], path_depth[a.uid]),
           (a, b) => Int.compare(a.entered, b.entered),
           (a, b) => Int.compare(a.depth, b.depth),
           (a, b) => Int.compare(a.uid, b.uid),
         ]),
     )
  |> List.iter(~f=(c: call) =>
       if (is_inside_shown(c)
           && !is_shown_elsewhere(c)
           && !List.exists(c.lines, ~f=Hash_set.mem(lines))) {
         show(c);
       }
     );

  /* THE CHOSEN SAMPLE: the clicked line's, in the call where the bar stands. */
  let bar_call = List.nth(calls_that_ran, index + 1);
  let is_chosen = ((s: Sample.t, c)) =>
    Option.equal(Id.equal, Some(s.syntax_id), probe)
    && Option.exists(bar_call, ~f=b => b.uid == c.uid);

  /* EACH LINE: the chosen sample, or the one in the call that is shown: of
     those on the path the innermost where you are or around it, then the
     innermost of those remembered below, then one that the choice shows. */
  let rank = ((_, c) as sample) =>
    if (is_chosen(sample)) {
      Int.max_value;
    } else if (!shown[c.uid]) {
      (-1);
    } else if (!is_on_path(c)) {
      0;
    } else if (c.depth <= n_here) {
      n_path + 1 + c.depth;
    } else {
      c.depth;
    };
  let shared_with_root = ((_, c)) => min(path_depth[c.uid], n_root);
  let first_with_most = (samples, ~f) =>
    List.foldi(samples, ~init=None, ~f=(i, best, sample) =>
      switch (best) {
      | Some((_, most, _)) when most >= f(sample) => best
      | Some(_)
      | None => Some((i, f(sample), sample))
      }
    );
  /* The up and down arrows stop at a line that has a sample in a call around or
     beneath where you are. Under a pin, only in another function's or in the
     same one: a move to another call of the function where you are would change
     what its other lines show; the focus bar moves along a recursion. And from
     the pinned call they lead to those of its arguments, and back. */
  let here_call = List.nth(ran, n_here);
  let here_fn = Option.bind(here_call, ~f=c => c.frame.fn_def_id);
  let is_here_in_argument = Option.exists(here_call, ~f=is_in_argument);
  let is_related = c =>
    min(path_depth[c.uid], n_here) == min(c.depth, n_here)
    || is_in_argument(c)
    || is_here_in_argument
    && in_pinned[c.uid];
  let line = samples => {
    let samples = List.filter(samples, ~f=is_visible);
    let shows =
      first_with_most(samples, ~f=rank)
      |> Option.filter(~f=((_, rank, _)) => rank >= 0);
    {
      samples: List.map(samples, ~f=fst),
      index: Option.map(shows, ~f=((i, _, _)) => i),
      goes_to:
        (
          Option.is_some(shows)
            ? shows : first_with_most(samples, ~f=shared_with_root)
        )
        |> Option.map(~f=((_, _, (s, _))) => s),
      has_focus:
        Option.exists(shows, ~f=((_, _, sample)) => is_chosen(sample)),
      is_reachable:
        List.exists(samples, ~f=((_, c)) =>
          is_related(c)
          && (
            Option.is_none(pinned)
            || c.depth == n_here
            || !Option.equal(Id.equal, c.frame.fn_def_id, here_fn)
          )
        ),
    };
  };
  let lines = Id.Map.map(run.samples, ~f=line);
  let chosen =
    Option.bind(probe, ~f=Id.Map.find(lines))
    |> Option.bind(~f=line => line.has_focus ? line.goes_to : None);
  let n_ran = List.length(calls_that_ran) - 1;
  {
    focus,
    lines,
    here,
    clicked:
      is_clicked_call
        ? Some(List.drop(calls, List.length(calls) - n_here - 1)) : None,
    chosen,
    steps:
      switch (chosen, here_call) {
      | (Some(s), _) => Some((s.step_start, s.step_end))
      | (None, Some(c)) when c.depth > 0 && c.entered <= c.left =>
        Some((c.entered, c.left))
      | (None, Some(_) | None) => None
      },
    bar:
      List.map(
        List.take(stored, List.length(stored) - List.length(ran) + 1), ~f=id =>
        {
          ...top_frame,
          id,
        }
      )
      @ List.rev_map(List.drop(ran, 1), ~f=c => c.frame),
    bar_from: Option.value(n_outside, ~default=n_pinned) - 1,
    bar_pin:
      Option.bind(pinned, ~f=pin =>
        Sample.Focus.runs_through(stored, ~call=pin)
          ? Some(n_pinned - 1) : None
      ),
    n_ran,
    is_on_something:
      n_ran >= index
      + (is_at_call_site ? 2 : 1)
      && (n_ran > 0 || Option.is_some(chosen)),
    has_pinned_call: Option.is_none(pinned) || Option.is_some(pinned_call),
  };
};

/* A render asks once for each line, of the same samples and focus; an action
 * asks before and after it moves the focus. */
let runs: PhysMemo.t(Id.Map.t(list(Sample.t)), (run, ref(list(t)))) =
  PhysMemo.create();
let of_run = (focus: Sample.Focus.t, all: Id.Map.t(list(Sample.t))): t => {
  let (run, answers) =
    PhysMemo.find_or_add(runs, all, ~compute=() => (run_of(all), ref([])));
  switch (
    List.find(answers^, ~f=known =>
      phys_equal(known.focus, focus)
      || Sample.Focus.equal(known.focus, focus)
    )
  ) {
  | Some(known) => known
  | None =>
    let new_ = answer(run, focus);
    answers := [new_, ...List.take(answers^, 1)];
    new_;
  };
};

let line = (id: Id.t, shown: t): option(line) =>
  Id.Map.find(shown.lines, id);
let has_focus = (id: Id.t, shown: t): bool =>
  Option.exists(line(id, shown), ~f=line => line.has_focus);
