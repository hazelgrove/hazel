open Util;

/* Specifies which environment bindings to capture for a sample.
 * This could be extended to specify other aspects of capture. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type capture_spec = {refs: Binding.s};

let empty_capture_spec: capture_spec = { refs: [] };

/* Maps expression/pattern IDs to their capture specifications.
 * Presence in this map means "collect a sample when evaluated". */
type targets = Id.Map.t(capture_spec);

let no_targets: targets = Id.Map.empty;

/* Deriving functions for targets type alias */
let pp_targets = (fmt, targets: targets) =>
  Id.Map.pp(pp_capture_spec, fmt, targets);
let show_targets = (targets: targets) =>
  Format.asprintf("%a", pp_targets, targets);
let sexp_of_targets = (targets: targets) =>
  Id.Map.sexp_of_t(sexp_of_capture_spec, targets);
let targets_of_sexp = sexp => Id.Map.t_of_sexp(capture_spec_of_sexp, sexp);
let yojson_of_targets = (targets: targets) =>
  Id.Map.yojson_of_t(yojson_of_capture_spec, targets);
let targets_of_yojson = json =>
  Id.Map.t_of_yojson(capture_spec_of_yojson, json);
let equal_targets = (t1: targets, t2: targets) =>
  Id.Map.equal(equal_capture_spec, t1, t2);

/* A probe sample records a value and an environment,
 * along with a `call_stack` which records partial information
 * about the execution trace prior to the sample being taken */

module Env = {
  /* To avoid unnecessary de/serialization from evaluation worker,
   * we refrain from retaining certain large un-educational values,
   * such as closures. Which values are made opaque can be modulated
   * via the below `elide` function */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type elided_value = CallStack.elided_value;

  /* A probe environment entry is a variable binding
   * along with its corresponding elided value */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type entry = {
    binding: Binding.t,
    value: elided_value,
  };

  /* A probe environment is a summarized version of the
   * dynamic environment of the probed expression */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = list(entry);

  let empty = [];

  /* Selectively elide dynamic information not currently
   * being used in the live probe UI, for (putative, unbenchmarked)
   * performance purposes for worker de/serialization */
  let elide = (env: Environment.t(Exp.t), d: DHExp.t): elided_value =>
    switch ((d |> DHExp.strip_ascriptions).term) {
    | Fun(_)
    | FixF(_)
    | Closure(_)
    | BuiltinFun(_) => Opaque
    | _ => Val(d |> DHExp.strip_ascriptions |> Substitution.in_exp(env))
    };

  let mk_entry = (env: Environment.t(Exp.t), { name, id, _ }: Binding.t) =>
    switch (Environment.lookup(env, name)) {
    | Some(d) =>
      let binding =
        Binding.{
          name,
          id,
        };
      Some({
        binding,
        value: elide(env, d),
      });
    | None => None
    };

  let filter = (env: Environment.t(Exp.t), bound_in: Binding.s) =>
    List.filter_map(~f=mk_entry(env), bound_in);

  /* Remove opaque values (like function literals) from environment entries */
  let remove_opaques: list(entry) => list(entry) =
    List.filter_map(~f=(en: entry) =>
      switch (en.value) {
      | Opaque => None
      | Val(_) => Some(en)
      }
    );
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type origin =
  | Probe
  | Print /* Print statements for probes study */
  | Pin; /* See mk_pinned */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: int, /* Primary ID (unique-ish) */
  syntax_id: Id.t, /* Syntax ID of probed expression */
  value: DHExp.t, /* Value of expression */
  env: Env.t, /* (Filtered) Environment Values  */
  call_stack: CallStack.t, /* Call stacks as ap ids */
  args: option(Env.elided_value), /* Argument value if probe is on an Ap */
  frame: option(CallStack.frame),
  time: float, /* Time of evaluation */
  seq: int, /* Sequence number: a count index of each sample taken */
  origin, /* Is this sample from a probe or a print statement */
  step_start: int, /* Step count when expression began evaluation */
  step_end: int /* Step count when expression finished evaluation */
};

let seq_counter = ref(0);

let mk =
    (
      ~origin: origin=Probe,
      ~args: option(Env.elided_value)=None,
      ~frame: option(CallStack.frame)=None,
      ~step_start: int,
      ~step_end: int,
      syntax_id: Id.t,
      value: DHExp.t,
      env: Environment.t(Exp.t),
      stack: CallStack.t,
      spec: capture_spec,
    )
    : t => {
  /* content-derived id; cheap discriminators first so hash_param's bounded
   * traversal can't collide deep stacks sharing a prefix */
  id: Hashtbl.hash_param(64, 256, (List.length(stack), syntax_id, stack)),
  syntax_id,
  value,
  env: Env.filter(env, spec.refs),
  call_stack: stack,
  args,
  frame,
  time: JsUtil.precise_timestamp(),
  seq: {
    seq_counter := seq_counter^ + 1;
    seq_counter^;
  },
  origin,
  step_start,
  step_end,
};

/* That a run has made the pinned call, which it says also if no probe looks. Of
 * no line: its id is no probe's. */
let mk_pinned = (~step: int, ~frame: CallStack.frame, stack: CallStack.t): t =>
  mk(
    ~origin=Pin,
    ~frame=Some(frame),
    ~step_start=step,
    ~step_end=step,
    Id.invalid,
    Tuple([]) |> DHExp.fresh,
    Environment.empty,
    stack,
    empty_capture_spec,
  );

[@deriving (show({ with_path: false }), sexp, yojson)]
type sample = t;

/* Two orderings: RAW (newest-first, from `Log`; `lookup`/`fold` reverse
 * on read) and FINALIZED (`finalize` converts once for display). */
module Map = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(list(sample));

  let empty = Id.Map.empty;

  let lookup = (id, map) => Id.Map.find(map, id) |> Option.map(~f=List.rev);

  let fold = (f, map: t, init) =>
    Id.Map.fold(map, ~init, ~f=(~key as id, ~data as samples, acc) =>
      f(id, List.rev(samples), acc)
    );

  let finalize = (map: t): t => Id.Map.map(map, ~f=List.rev);
};

/* The samples as they are recorded. The evaluator joins two of these at every
   level of a program, so joining has to cost what the smaller one holds. */
module Log = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type of_probe = {
    /* In order */
    samples: JoinList.t(sample),
    /* Whether one of them has an empty call stack */
    outside_calls: bool,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(of_probe);

  let empty: t = Id.Map.empty;

  /* Ascription dominance: a non-empty call_stack sample is dominated by
   * an existing empty call_stack sample for the same syntax_id. Guards
   * against duplicates from Asc distribution through typed functions,
   * where inner values get re-evaluated at deeper call stacks (the
   * different-stack smear; the same-stack flavor is prevented at source
   * by span suppression in Evaluator.eval_3). Shared by the inline
   * minting path and the batch fold — both go through
   * ObsTrace.fold_step. */
  let add = (sample: sample, log: t): t => {
    /* only probes' samples dominate and are dominated */
    let is_probe = equal_origin(sample.origin, Probe);
    let outside_calls = is_probe && List.is_empty(sample.call_stack);
    switch (Id.Map.find(log, sample.syntax_id)) {
    | Some({ outside_calls: true, _ }) when is_probe && !outside_calls => log
    | existing =>
      let { samples, outside_calls: before } =
        Option.value(
          existing,
          ~default={
            samples: JoinList.empty,
            outside_calls: false,
          },
        );
      Id.Map.set(
        log,
        ~key=sample.syntax_id,
        ~data={
          samples: JoinList.add_last(samples, sample),
          outside_calls: outside_calls || before,
        },
      );
    };
  };

  let append = (first: t, last: t): t =>
    Id.Map.merge_skewed(first, last, ~combine=(~key as _, first, last) =>
      {
        samples: JoinList.append(first.samples, last.samples),
        outside_calls: first.outside_calls || last.outside_calls,
      }
    );

  let map_samples = (~f: sample => sample, log: t): t =>
    Id.Map.map(log, ~f=of_probe =>
      {
        ...of_probe,
        samples: JoinList.map(of_probe.samples, ~f),
      }
    );

  /* RAW, as Map has them */
  let to_map = (log: t): Map.t =>
    Id.Map.map(log, ~f=({ samples, _ }) => JoinList.to_list_rev(samples));
};

/* Display mode for probe samples */
module Window = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type mode =
    | Single /* Show the one sample of the line (Shown.line) */
    | Many; /* Show multiple samples in a scrollable window */

  /* Max samples to display for each mode */
  let max_samples = (mode: mode): int =>
    switch (mode) {
    | Single => 1
    | Many => 30
    };

  /* Calculate new window offset to keep cursor visible.
   * Returns the minimum adjustment needed to show cursor_idx
   * within the window [home, home + max_samples). */
  let adjusted_offset =
      (~cursor_idx: int, ~current_offset: int, ~max_samples: int, ~total: int)
      : int =>
    if (total <= max_samples) {
      0;
    } else if (cursor_idx < current_offset) {
      cursor_idx;
    } else if (cursor_idx >= current_offset + max_samples) {
      cursor_idx - max_samples + 1;
    } else {
      current_offset;
    };
};

/* What the user chose, and nothing that a run says: a run says which calls
 * there are, of which functions, and what a line shows (Shown.of_run). */
module Focus = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    /* A call, by the ids of the applications that lead to it, innermost first:
       the one where the user is, or a deeper one they came from. */
    calls: list(Id.t),
    /* Where the focus bar stands on that path, which is where the user is: -1 at
       the top level, 0 in its outermost call. */
    index: int,
    /* the probe whose sample they clicked */
    probe: option(Id.t),
    /* the pinned call, as in `calls` */
    pinned: option(list(Id.t)),
  };

  let init: t = {
    calls: [],
    index: (-1),
    probe: None,
    pinned: None,
  };

  /* Without one, a line shows what it does from the top level. */
  let is_set = (focus: t): bool =>
    Option.is_some(focus.probe) || !List.is_empty(focus.calls);

  let is_at_call_site = ({ calls, index, probe, _ }: t): bool =>
    Option.is_some(probe)
    && Option.equal(
         Id.equal,
         probe,
         List.nth(calls, List.length(calls) - index - 2),
       );

  /* Relative call-stack depth between two samples */
  type relative_level =
    | Above(int)
    | Below(int)
    | Same
    | Unrelated;

  /* Step-range containment relationship between two samples */
  type step_containment =
    | StepEqual /* Same step range */
    | StepContainedWithin /* This sample is strictly inside the focus */
    | StepContains /* This sample strictly contains the focus */
    | StepDisjointBefore /* This sample finishes before focus starts */
    | StepDisjointAfter /* This sample starts after focus finishes */
    | StepNoFocus; /* No focus sample to compare against */

  let step_containment =
      (~focus_range: option((int, int)), sample: sample): step_containment =>
    switch (focus_range) {
    | None => StepNoFocus
    | Some((fs, fe)) =>
      let (ss, se) = (sample.step_start, sample.step_end);
      if (ss == fs && se == fe) {
        StepEqual;
      } else if (ss >= fs && se <= fe) {
        StepContainedWithin;
      } else if (ss <= fs && se >= fe) {
        StepContains;
      } else if (se < fs) {
        StepDisjointBefore;
      } else {
        StepDisjointAfter;
      };
    };

  /* How many calls the second is beneath the first. */
  let is_below = ListUtil.suffix_at_depth(~eq=Id.equal);

  let relative_level = (here: list(Id.t), call: list(Id.t)): relative_level =>
    switch (is_below(here, call), is_below(call, here)) {
    | (Some(0), _) => Same
    | (Some(n), _) => Below(n)
    | (None, Some(n)) => Above(n)
    | (None, None) => Unrelated
    };
};

/* The call that a sample is the result of. */
let call_of = (sample: t): option(CallStack.t) =>
  Option.map(sample.frame, ~f=frame => [frame, ...sample.call_stack]);

/* Sample selection and filtering logic */
module Selection = {
  /* Categorizes why no samples are shown for a probe */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type empty_status =
    | NoSamplesExist /* Probe was never evaluated */
    | HiddenByPin /* Samples exist but filtered by current pin */
    | NotAligned; /* Single mode: samples exist but the line shows none of them */

  let get_empty_status =
      (~num_total: int, ~num_shown: int): option(empty_status) =>
    if (num_shown > 0) {
      None;
    } else if (num_total == 0) {
      Some(HiddenByPin);
    } else {
      Some(NotAligned);
    };

  /* Check if two samples belong to the same function call */
  let is_same_call = (s1: t, s2: t): bool =>
    switch (List.rev(s2.call_stack), List.rev(s1.call_stack)) {
    | ([], _)
    | (_, []) => false
    | ([f1, ..._], [f2, ..._]) => CallStack.equal_frame(f1, f2)
    };

  /* Group samples by function call, with indices */
  let group_by_call = (samples: list(t)): list(list(t)) => {
    let grouped =
      samples
      |> ListUtil.group_consecutive((s1, s2) => is_same_call(s1, s2))
      |> List.map(~f=List.rev);
    /* Flatten if all groups are singletons */
    List.for_all(~f=g => List.length(g) == 1, grouped)
      ? [List.concat(grouped)] : grouped;
  };

  /* Number and group samples for display */
  let collate = (samples: list(t)): (int, list(list(t))) => (
    List.length(samples),
    group_by_call(samples),
  );
};

/* A click on a sample. */
module Capture = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    probe_id: Id.t,
    stack: list(Id.t), /* the call it was taken in */
    is_call: bool /* it is the result of a call, made there */
  };
};

let capture_of_sample = (sample: t): Capture.t => {
  probe_id: sample.syntax_id,
  stack: CallStack.ids_of_stack(sample.call_stack),
  is_call: Option.is_some(sample.frame),
};
