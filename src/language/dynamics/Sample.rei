[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type capture_spec = {refs: Binding.s};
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
  let elide: (Environment.t(Exp.t), DHExp.t) => elided_value;
  let mk_entry: (Environment.t(Exp.t), Binding.t) => option(entry);
  let filter: (Environment.t(Exp.t), Binding.s) => list(entry);
  let remove_opaques: list(entry) => list(entry);
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type origin =
  | Probe
  | Print;
let is_probe_origin: origin => bool;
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
[@deriving (show({ with_path: false }), sexp, yojson)]
type sample = t;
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
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type span_ref = {
  probe_id: Util.Id.t,
  stack: CallStack.t,
  opened: option(int),
};
let ref_of_sample: t => span_ref;
let ref_matches: (span_ref, t) => bool;
module Focus: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type pending_focus = {
    probe_id: Util.Id.t,
    target_stack: CallStack.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    call_stack: CallStack.t,
    index: int,
    pinned_stack: option(CallStack.t),
    indicated_call: option(Util.Id.t),
    time: option(float),
    seq: int,
    step_range: option((int, int)),
    pending_focus: option(pending_focus),
    anchor: option(span_ref),
  };
  let init: t;
  let pinned_span: t => option(span_ref);
  /* Where you are: the call whose lines are shown. The focus bar's position,
     and under a pin at least the pinned call. */
  let shown_stack: t => CallStack.t;
  /* The focus bar's position, or the clicked call when a call was clicked where it is
     called. */
  let focused_call: t => CallStack.t;
  /* Whether the focus is on this probe's sample. */
  let is_on: (Util.Id.t, t) => bool;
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
  type relation = {
    is_call_cursor: bool,
    is_more_precise_than_cursor: bool,
    relative_level_to_cursor: relative_level,
    is_call_above_call_cursor: option(int),
    is_below_indicated_call: option(int),
  };
  let is_below:
    (list(CallStack.frame), list(CallStack.frame)) => option(int);
  let relative_level: (CallStack.t, CallStack.t) => relative_level;
  let cur_call: (option(Util.Id.t), sample) => option(CallStack.t);
  let cur_var_ap: Info.t => option(Util.Id.t);
  let relation:
    (~trimmed: bool, ~ap_id: option(Util.Id.t), t, sample) => relation;
  let is_related: relation => bool;
};
module Selection: {
  let is_reachable_pinned: (~cursor: Focus.t, list(sample)) => bool;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type empty_status =
    | NoSamplesExist
    | HiddenByPin
    | NotAligned
    | Evaluating;
  let get_empty_status:
    (~num_total: int, ~num_shown: int, ~is_evaluating: bool=?, unit) =>
    option(empty_status);
  let filter_by_pin:
    (
      ~ap_id: option(Util.Id.t),
      ~pinned: option(CallStack.t),
      ~pinned_interval: option((int, int))=?,
      list(t)
    ) =>
    list(t);
  /* The outermost calls of a path that the samples show to have run, with the
     samples' frames: the function of a call can change from run to run. */
  let calls_that_ran:
    (~all: Util.Id.Map.t(list(t)), CallStack.t) => CallStack.t;
  /* The samples shown below the sightline, chosen once for all probes: the
     first call of each function in execution order, and only inside calls
     that are themselves shown. `path` is the sightline alignment reads, and
     `root`, a suffix of it, where you are or the clicked call: nothing beside
     it is shown. */
  let coordinated_below:
    (~root: CallStack.t, ~path: CallStack.t, Util.Id.Map.t(list(t))) =>
    Util.Id.Map.t(span_ref);
  /* How a line with no sample on the sightline picks one: by its place in
     the coordinated choice, or on its own, which is only for callers without
     the whole program's samples. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type below =
    | Coordinated({
        pick: option(span_ref),
        root: CallStack.t,
        path: CallStack.t,
      })
    | PerLine;
  let below_of:
    (~cursor: Focus.t, ~probe_id: Util.Id.t, Util.Id.Map.t(list(t))) => below;
  let most_aligned_index:
    (~ap_id: option(Util.Id.t), ~below: below, Focus.t, list(t)) =>
    option(int);
  /* The sample at that index, or, if there is none, the one that a click or an
     arrow on the line goes to: the nearest to where you are. */
  let most_aligned_sample:
    (~ap_id: option(Util.Id.t), ~below: below, ~cursor: Focus.t, list(t)) =>
    option(t);
  let is_same_call: (t, t) => bool;
  let group_by_call: list(t) => list(list(t));
  let collate: list(t) => (int, list(list(t)));
  let select:
    (
      ~mode: Window.mode,
      ~offset: int,
      ~ap_id: option(Util.Id.t),
      ~pinned: option(CallStack.t),
      ~pinned_interval: option((int, int))=?,
      ~below: below,
      ~cursor: Focus.t,
      list(t)
    ) =>
    (list(t), int);
};
module Cursor = Focus;
module Capture: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    probe_id: Util.Id.t,
    time: float,
    seq: int,
    call_stack: CallStack.t,
    /* the frame of the call the sample is of, if it is a call site's */
    frame: option(CallStack.frame),
    step_start: int,
    step_end: int,
  };
};
let capture_of_sample: t => Capture.t;
