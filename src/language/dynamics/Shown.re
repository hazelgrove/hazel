open Util;

/* See Shown.rei; what a line shows is specified in ProbeFocus.re. */

/* A call, as a node in the tree of calls: its caller is above it. */
type call = {
  uid: int, /* a caller's is less than its callees' */
  caller: option(call),
  depth: int, /* the top level's is 0 */
  /* which function it is of can be missing in some samples' frames */
  mutable frame: CallStack.frame,
  /* the first step that anything in or beneath it ran */
  mutable entered: int,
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
 * is the result of. */
type run = {
  top: call,
  callees: Hashtbl.t((int, Id.t), call),
  calls: array(call), /* by uid */
  samples: Id.Map.t(list((Sample.t, call))), /* each line's */
  /* The functions with probed lines. Library functions (map, fold_left) and
     unprobed helpers have none, so they never cut the path: a nested or
     iterating map call is no recursive call of anything the user sees. */
  has_lines: Id.t => bool,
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
    lines: [],
  };
  let top = mk(~uid=0, ~caller=None, top_frame);
  let calls = ref([top]);
  let n = ref(1);
  let callees = Hashtbl.create(~size=256, (module CalleeKey));
  let callee = (caller: call, frame: CallStack.frame): call => {
    let key = (caller.uid, frame.id);
    switch (Hashtbl.find(callees, key)) {
    | Some(c) =>
      if (Option.is_none(c.frame.fn_def_id)) {
        c.frame = frame;
      };
      c;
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
  let samples =
    Id.Map.map(
      all,
      ~f=
        List.filter_map(~f=(s: Sample.t) =>
          switch (s.origin) {
          | Print => None
          | Probe =>
            let c = call_of(s.call_stack);
            c.entered = min(c.entered, s.step_start);
            c.lines = [s.syntax_id, ...c.lines];
            Option.iter(s.frame, ~f=frame => ignore(callee(c, frame)));
            Some((s, c));
          }
        ),
    );
  let calls = Array.of_list_rev(calls^);
  for (uid in Array.length(calls) - 1 downto 1) {
    let c = calls[uid];
    Option.iter(c.caller, ~f=caller =>
      caller.entered = min(caller.entered, c.entered)
    );
    if (!List.is_empty(c.lines)) {
      Option.iter(c.frame.fn_def_id, ~f=Hash_set.add(fns));
    };
  };
  {
    top,
    callees,
    calls,
    samples,
    has_lines: Hash_set.mem(fns),
  };
};

/* The calls of a path that ran, from the top level in. */
let calls_on = (run: run, path: list(Id.t)): list(call) => {
  let rec follow_in = (c, outer_first, ran) =>
    switch (outer_first) {
    | [id, ...rest] =>
      switch (Hashtbl.find(run.callees, (c.uid, id))) {
      | Some(c) => follow_in(c, rest, [c, ...ran])
      | None => List.rev(ran)
      }
    | [] => List.rev(ran)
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
  chosen: option(Sample.t),
  bar: CallStack.t,
  n_ran: int,
  has_focused_call: bool,
  has_pinned_call: bool,
};

let is_beneath = List.is_suffix(~equal=Id.equal);

let answer = (run: run, focus: Sample.Focus.t): t => {
  let { calls, index, probe, pinned }: Sample.Focus.t = focus;
  let n_pinned = Option.value_map(pinned, ~default=0, ~f=List.length);

  /* THE PATH: the user's, or the pinned call's when that does not run through
     the pinned call (they clicked another sample of its line, which shows them
     all). Where you are is the focus bar's position, and under a pin at least
     the pinned call: the lines of the calls above it are hidden. */
  let runs_through_pin =
    Option.for_all(pinned, ~f=pin => is_beneath(calls, ~suffix=pin));
  let stored =
    runs_through_pin ? calls : Option.value(pinned, ~default=calls);
  let n_here = runs_through_pin ? max(index + 1, n_pinned) : n_pinned;
  let here = List.drop(stored, List.length(stored) - n_here);
  let ran = calls_on(run, stored);
  let fn_of = c => Option.filter(c.frame.fn_def_id, ~f=run.has_lines);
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
  let is_clicked_call = {
    let inner = List.drop(calls, List.length(calls) - index - 2);
    index
    + 2 <= List.length(calls)
    && Option.equal(Id.equal, List.hd(inner), probe);
  };
  let n_path = List.length(path) - 1;
  let n_root =
    is_clicked_call
    && runs_through_pin
    && index
    + 1 == n_here
    && (n_path > n_here || List.length(ran) - 1 <= n_here)
      ? n_here + 1 : n_here;

  /* By uid: whether the call is shown (its function's lines show it, and those
     of its callees may), and how deep the path leads to it. */
  let n_calls = Array.length(run.calls);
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
     in calls that are shown, where one without lines does not count. */
  let around = Array.create(~len=n_calls, 0);
  Array.iter(run.calls, ~f=c =>
    Option.iter(c.caller, ~f=caller =>
      around[c.uid] =
        List.is_empty(caller.lines) ? around[caller.uid] : caller.uid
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

  /* THE PIN leaves the samples taken while the pinned call was evaluated, and
     those of calls whose evaluation contains it; if its own line has none, those
     beneath it, and of the calls that lead to it. */
  let pinned_path = Option.map(pinned, ~f=calls_on(run));
  let pinned_call =
    Option.bind(pinned_path, ~f=List.last)
    |> Option.filter(~f=c => c.depth == n_pinned);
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
        s.step_start >= pin.step_start
        && s.step_end <= pin.step_end
        || Option.is_some(s.frame)
        && s.step_start <= pin.step_start
        && s.step_end >= pin.step_end
      | None =>
        in_pinned[c.uid]
        || Option.exists(s.frame, ~f=frame =>
             Hashtbl.find(run.callees, (c.uid, frame.id))
             |> Option.exists(~f=callee =>
                  List.exists(Option.value(pinned_path, ~default=[]), ~f=c =>
                    c.uid == callee.uid
                  )
                )
           )
      }
    );

  /* THE CHOSEN SAMPLE: the clicked line's, in the call where the bar stands. */
  let bar = calls_on(run, calls);
  let bar_call = List.nth(bar, index + 1);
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
     what its other lines show; the focus bar moves along a recursion. */
  let here_fn = Option.bind(List.nth(ran, n_here), ~f=c => c.frame.fn_def_id);
  let is_related = c =>
    min(path_depth[c.uid], n_here) == min(c.depth, n_here);
  let line = samples => {
    let samples = List.filter(samples, ~f=is_visible);
    let shows =
      first_with_most(samples, ~f=rank)
      |> Option.filter(~f=((_, rank, _)) => rank >= 0);
    {
      samples: List.map(samples, ~f=fst),
      index: Option.map(shows, ~f=((i, _, _)) => i),
      goes_to:
        Option.first_some(
          shows,
          first_with_most(samples, ~f=shared_with_root),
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
  let n_ran = List.length(bar) - 1;
  {
    focus,
    lines,
    here,
    chosen:
      Option.bind(probe, ~f=Id.Map.find(lines))
      |> Option.bind(~f=line => line.has_focus ? line.goes_to : None),
    bar:
      List.map(List.take(calls, List.length(calls) - n_ran), ~f=id =>
        {
          ...top_frame,
          id,
        }
      )
      @ List.rev_map(List.drop(bar, 1), ~f=c => c.frame),
    n_ran,
    has_focused_call: n_ran >= index + (is_clicked_call ? 2 : 1),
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
    List.find(answers^, ~f=known => Sample.Focus.equal(known.focus, focus))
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
