[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type capture_spec = {
  refs: Binding.s,
  full: bool,
};
let empty_capture_spec: capture_spec;
type targets = Util.Id.Map.t(capture_spec);
let no_targets: targets;
let pp_targets: (Format.formatter, targets) => unit;
let show_targets: targets => string;
let sexp_of_targets: targets => Sexplib0.Sexp.t;
let targets_of_sexp: Sexplib0.Sexp.t => Util.Id.Map.t(capture_spec);
let yojson_of_targets: targets => Yojson.Safe.t;
let targets_of_yojson: Yojson.Safe.t => Util.Id.Map.t(capture_spec);
let equal_targets: (targets, targets) => bool;
module Env: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type elided_value = CallStack.elided_value;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type entry = {
    binding: Binding.t,
    value: elided_value,
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = list(entry);
  let empty: list('a);
  let elide: (~full: bool=?, Environment.t(Exp.t), DHExp.t) => elided_value;
  let mk_entry:
    (~full: bool=?, Environment.t(Exp.t), Binding.t) => option(entry);
  let filter:
    (~full: bool=?, Environment.t(Exp.t), Binding.s) => list(entry);
  let remove_opaques: list(entry) => list(entry);
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type origin =
  | Probe
  | Print
  | Pin;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: int,
  syntax_id: Util.Id.t,
  value: DHExp.t,
  env: Env.t,
  call_stack: CallStack.t,
  args: option(Env.elided_value),
  frame: option(CallStack.frame),
  time: float,
  seq: int,
  origin,
  step_start: int,
  step_end: int,
};
let mk:
  (
    ~origin: origin=?,
    ~args: option(Env.elided_value)=?,
    ~frame: option(CallStack.frame)=?,
    ~step_start: int,
    ~step_end: int,
    Util.Id.t,
    DHExp.t,
    Environment.t(Exp.t),
    CallStack.t,
    capture_spec
  ) =>
  t;
/* That a run has made the pinned call, which it says also if no probe looks. Of
   no line: its id is no probe's. */
let mk_pinned: (~step: int, ~frame: CallStack.frame, CallStack.t) => t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type sample = t;
/* A second run takes the sample again with functions included. The
   step distinguishes iterations of the same call. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type span_ref = {
  probe_id: Id.t,
  stack: CallStack.t,
  opened: option(int),
};

let ref_of_sample: t => span_ref;
let ref_matches: (span_ref, t) => bool;

module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Util.Id.Map.t(list(sample));
  let empty: Util.Id.Map.t('c);
  let lookup: (Util.Id.Key.t, Util.Id.Map.t(list('a))) => option(list('a));
  let fold: ((Util.Id.Key.t, list(sample), 'a) => 'a, t, 'a) => 'a;
  let extend: (Util.Id.Key.t, sample, t) => Util.Id.Map.t(list(sample));
  let finalize: t => t;
  let dominated: (sample, t) => bool;
};
module Window: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type mode =
    | Single
    | Many;
  let max_samples: mode => int;
  let adjusted_offset:
    (~cursor_idx: int, ~current_offset: int, ~max_samples: int, ~total: int) =>
    int;
};
/* What the user chose, and nothing that a run says, which Shown.of_run adds. */
module Focus: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    /* a call, by the ids of the applications that lead to it, innermost first */
    calls: list(Util.Id.t),
    /* where the focus bar stands on that path: -1 is the top level */
    index: int,
    /* the probe whose sample was clicked */
    probe: option(Util.Id.t),
    pinned: option(list(Util.Id.t)),
  };
  let init: t;
  let is_set: t => bool;
  /* A call was clicked where it is called: the next one on the path. */
  let is_at_call_site: t => bool;
  type relative_level =
    | Above(int)
    | Below(int)
    | Same
    | Unrelated;
  type step_containment =
    | StepEqual
    | StepContainedWithin
    | StepContains
    | StepDisjointBefore
    | StepDisjointAfter
    | StepNoFocus;
  let step_containment:
    (~focus_range: option((int, int)), sample) => step_containment;
  /* How many calls the second is beneath the first, if it is or is the same. */
  let is_below: (list(Util.Id.t), list(Util.Id.t)) => option(int);
  /* Whether a path comes to the call, or is the one to it. */
  let runs_through: (list(Util.Id.t), ~call: list(Util.Id.t)) => bool;
  /* Of the second to the first. */
  let relative_level: (list(Util.Id.t), list(Util.Id.t)) => relative_level;
};
/* The call that a sample is the result of, on the line of a call. */
let call_of: t => option(CallStack.t);
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type empty_status =
    | NoSamplesExist
    | HiddenByPin
    | NotAligned;
  let get_empty_status:
    (~num_total: int, ~num_shown: int) => option(empty_status);
  let is_same_call: (t, t) => bool;
  let group_by_call: list(t) => list(list(t));
  let collate: list(t) => (int, list(list(t)));
};
module Capture: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    probe_id: Util.Id.t,
    stack: list(Util.Id.t),
    is_call: bool,
  };
};
let capture_of_sample: t => Capture.t;
