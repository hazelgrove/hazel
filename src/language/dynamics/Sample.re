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
  | Print; /* Print statements for probes study */

/* Whether a sample comes from a probe line, which selection and alignment
   read; print samples are shown apart. */
let is_probe_origin = (o: origin): bool =>
  switch (o) {
  | Probe => true
  | Print => false
  };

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

[@deriving (show({ with_path: false }), sexp, yojson)]
type sample = t;

/* Two orderings: RAW (newest-first; `extend` builds, `lookup`/`fold` reverse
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

  let extend = (id, report, map: t) =>
    Id.Map.change(map, id, ~f=opt =>
      switch (opt) {
      | Some(a) => Some([report, ...a])
      | None => Some([report])
      }
    );

  let finalize = (map: t): t => Id.Map.map(map, ~f=List.rev);

  /* Ascription dominance: a non-empty call_stack sample is dominated by
   * an existing empty call_stack sample for the same syntax_id. Guards
   * against duplicates from Asc distribution through typed functions,
   * where inner values get re-evaluated at deeper call stacks (the
   * different-stack smear; the same-stack flavor is prevented at source
   * by span suppression in Evaluator.eval_3). Shared by the inline
   * minting path and the batch fold — both go through
   * ObsTrace.fold_step. */
  let dominated = (sample: sample, map: t): bool =>
    Option.exists(Id.Map.find(map, sample.syntax_id), ~f=existing =>
      List.exists(
        ~f=
          (s: sample) =>
            !List.is_empty(sample.call_stack) && List.is_empty(s.call_stack),
        existing,
      )
    );
};

/* Display mode for probe samples */
module Window = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type mode =
    | Single /* Show one sample aligned with sightline */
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

/* THE SIGHTLINE
 *
 * The sample focus is a sightline through the call tree: a positioned
 * path that determines which sample each probe displays. It stores
 * (call_stack, index) where call_stack is the full path and index
 * divides it into three zones:
 *
 *   above:  where you ARE (context — calls you're nested inside)
 *   focus:  where you're LOOKING (the active depth)
 *   below:  where you've BEEN or are PEEKING (retained/extended path)
 *
 * A probe aligns with the sightline by suffix matching: a sample is
 * on the sightline if its call stack is a suffix of the sightline's
 * path. This enforces coherence (samples at different depths must be
 * on the same path through the call tree).
 *
 * The below-focus zone is populated two ways:
 *
 *   Retention: navigating shallower keeps deeper frames. If the new
 *     sample's stack is a suffix of the current sightline, we keep the
 *     full sightline and lower the index.
 *
 *   Extension: clicking an app probe prepends the application as a
 *     frame below the focus (peeking into a call without entering it).
 *
 * Both produce frames below the index that participate identically in
 * alignment. This is what makes one sightline sufficient: the full
 * path encodes the user's chosen branch at every depth without needing
 * separate state per nesting level.
 *
 * ALIGNMENT (read side — Selection.most_aligned_index):
 *
 * Two-tier suffix scan, in priority order:
 *   1. Above-focus scan (shown_stack): "where am I?" — finds the
 *      sample at the user's active depth. Governs direct interaction.
 *   2. Full sightline scan (call_stack): "where was I?" — recovers
 *      retained/extended selections for probes at other nesting levels.
 *
 * Where you are beats where you've been. The effective stack caps the
 * scan to handle recursive functions (where all frames share one ID
 * and suffix matching would otherwise always pick the deepest sample).
 *
 * See plans/sample-focus-sightline.md for the full exegesis. */
/* A reference to an observation span (equivalently: to a sample — every
 * sample IS a span close). Identity, not projection: the probed syntax id
 * plus the call-stack instance it evaluated at. Edit-stable for the same
 * reason SampleLength's content hash is: built from syntax ids, so it
 * re-matches automatically across whole-program re-evaluations, and dies
 * (drops) when no counterpart exists. Focus stores these alongside the
 * legacy coordinate projections, which derive from them and are slated
 * for deletion once consumers migrate. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type span_ref = {
  probe_id: Id.t,
  stack: CallStack.t,
  /* Start step of the referenced span. Within a run (probe_id, stack)
   * practically names one span: iterations of map/fold bodies differ in
   * stack depth, since both are recursive. `opened` pins the exact
   * instance anyway. An edit earlier in the program shifts the steps: the
   * reference then names nothing, and the call stack decides. None for call
   * pins, which name the call by its stack (resolves to the first span at
   * that stack). */
  opened: option(int),
};

let ref_of_sample = (s: t): span_ref => {
  probe_id: s.syntax_id,
  stack: s.call_stack,
  opened: Some(s.step_start),
};

let ref_matches = (r: span_ref, s: t): bool =>
  Id.equal(r.probe_id, s.syntax_id)
  && CallStack.equal(r.stack, s.call_stack)
  && Option.for_all(r.opened, ~f=o => o == s.step_start);

module Focus = {
  open OptUtil.Syntax;

  /* Pending focus state for step-into functionality.
   * When set, the system will focus the matching sample
   * after evaluation completes. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type pending_focus = {
    probe_id: Id.t, /* The probe we're stepping into */
    target_stack: CallStack.t /* The call stack to match */
  };

  /* Focus.t fields:
   * - call_stack: Full call context; may be deeper than effective cursor
   * - index: Effective depth in call_stack (-1 = top-level, 0+ = inside calls)
   * - pinned_stack: If set, filters samples to those under this call context
   * - indicated_call: Syntax ID of function call under syntax cursor (for step-into)
   * - time: Timestamp of focused sample (for time-based correlation)
   * - seq: Sequence number of focused sample (for ordering-based correlation)
   * - step_range: (start, end) step counts of focused sample
   * - pending_focus: After step-into, where to focus when evaluation completes */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    call_stack: CallStack.t,
    index: int,
    pinned_stack: option(CallStack.t),
    indicated_call: option(Id.t),
    time: option(float),
    seq: int,
    step_range: option((int, int)),
    pending_focus: option(pending_focus),
    /* Span reference for the focused sample, which the coordinate fields
     * above project from. Populated wherever the actual sample is in hand;
     * Selection.most_aligned_index reads it first. */
    anchor: option(span_ref),
  };

  let init: t = {
    call_stack: [],
    index: (-1),
    pinned_stack: None,
    indicated_call: None,
    time: None,
    seq: 0,
    step_range: None,
    pending_focus: None,
    anchor: None,
  };

  /* The pinned call's sample reference, derived from pinned_stack: the
   * head frame names the call site probe and the tail is its call stack
   * (opened=None takes the first sample at that stack). None when unpinned
   * or on an empty stack. */
  let pinned_span = (cursor: t): option(span_ref) =>
    switch (cursor.pinned_stack) {
    | Some([head, ...stack]) =>
      Some({
        probe_id: head.id,
        stack,
        opened: None,
      })
    | Some([])
    | None => None
    };

  /* The above-focus portion of the sightline: call_stack sliced to
   * index + 1 elements from the outer end. This is the focus bar's
   * position. It is not exported, and only the functions below read it:
   * under a pin it can lie outside the pinned call, whose lines are then the
   * ones shown. Every other reader asks shown_stack. */
  let bar_stack = (cursor: t): CallStack.t =>
    ListUtil.slice(0, cursor.index + 1, cursor.call_stack |> List.rev)
    |> List.rev;

  /* The path whose calls are shown: call_stack, whose frames name their
   * functions; or the pinned call, when call_stack does not run through it
   * (you clicked another sample of the pinned line, which shows them all). */
  let sightline = (cursor: t): CallStack.t =>
    switch (cursor.pinned_stack) {
    | Some(pinned)
        when
          !
            List.is_suffix(
              cursor.call_stack,
              ~suffix=pinned,
              ~equal=CallStack.equal_frame,
            ) => pinned
    | Some(_)
    | None => cursor.call_stack
    };

  /* Where you are, the call whose lines are shown: the focus bar's position,
   * and under a pin at least the pinned call (you clicked a call where it is
   * called and pinned it, or moved up out of the pin). The pin hides the
   * lines of the calls above it, so a recursive function's lines would
   * otherwise show nothing: not the call where you are, nor the pinned one. */
  let shown_stack = (cursor: t): CallStack.t => {
    let line = sightline(cursor);
    let n_bar = List.length(bar_stack(cursor));
    let n =
      switch (cursor.pinned_stack) {
      | None => n_bar
      | Some(pinned) =>
        phys_equal(line, cursor.call_stack)
          ? max(n_bar, List.length(pinned)) : List.length(pinned)
      };
    List.drop(line, List.length(line) - n);
  };

  /* Whether the focus is on this probe's sample: it was clicked, and you are
   * still in the call where it is. (The focus bar moves you, and leaves the
   * clicked sample remembered.) */
  let is_on = (probe_id: Id.t, cursor: t): bool =>
    Option.exists(cursor.anchor, ~f=anchor =>
      Id.equal(anchor.probe_id, probe_id)
      && CallStack.equal(anchor.stack, bar_stack(cursor))
    );

  /* The call the focus is on: the clicked call, when a call was clicked
   * where it is called (its frame is then just below where you are), else
   * where you are. Empty at the top level. */
  let focused_call = (cursor: t): CallStack.t => {
    let eff = bar_stack(cursor);
    let one_deeper =
      List.drop(
        cursor.call_stack,
        List.length(cursor.call_stack) - List.length(eff) - 1,
      );
    switch (cursor.anchor, one_deeper) {
    | (Some(anchor), [frame, ...callers])
        when
          List.length(callers) == List.length(eff)
          && Id.equal(anchor.probe_id, frame.id)
          && CallStack.equal(anchor.stack, callers) => one_deeper
    | (Some(_) | None, _) => eff
    };
  };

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

  /* How is a sample related to the cursor? */
  type relation = {
    is_call_cursor: bool,
    is_more_precise_than_cursor: bool,
    relative_level_to_cursor: relative_level,
    is_call_above_call_cursor: option(int),
    is_below_indicated_call: option(int),
  };

  let is_below = ListUtil.suffix_at_depth(~eq=CallStack.equal_frame);

  let relative_level = (cs1: CallStack.t, cs2: CallStack.t): relative_level =>
    switch (is_below(cs1, cs2), is_below(cs2, cs1)) {
    | (Some(0), Some(0)) => Same
    | (Some(n), None) => Below(n)
    | (None, Some(n)) => Above(n)
    | (_, _) => Unrelated
    };

  let cur_call = (ap_id: option(Id.t), sample: sample): option(CallStack.t) => {
    let* ap_id = ap_id;
    Some(CallStack.extend(~callee=sample.frame, ap_id, sample.call_stack));
  };

  /* Returns Some(ap_id) only when cursor is on an application with a variable
     in function position (enabling step-into and pinning). Excludes constructor
     applications and applications with non-variable functions (e.g. lambdas). */
  let cur_var_ap = (info: Info.t): option(Id.t) =>
    switch (info) {
    | InfoExp({
        user_term: { term: Ap(_, { term: Var(_), _ }, _), _ } as ap,
        _,
      }) =>
      Some(Exp.rep_id(ap))
    | _ => None
    };

  let relation =
      (~trimmed: bool, ~ap_id: option(Id.t), cursor: t, sample: sample)
      : relation => {
    let this = sample.call_stack;
    let cursor_stack = trimmed ? shown_stack(cursor) : cursor.call_stack;
    {
      is_call_cursor: CallStack.equal(cursor_stack, this),
      is_more_precise_than_cursor:
        List.length(cursor.call_stack) > List.length(sample.call_stack),
      relative_level_to_cursor: relative_level(cursor_stack, this),
      is_call_above_call_cursor: {
        let* cur_call = cur_call(ap_id, sample);
        is_below(cur_call, cursor_stack);
      },
      is_below_indicated_call: {
        let* cur_ap = cursor.indicated_call;
        is_below(CallStack.extend(~callee=None, cur_ap, cursor_stack), this);
      },
    };
  };

  let is_related = (relation: relation): bool =>
    switch (relation.relative_level_to_cursor) {
    | Above(_)
    | Below(_)
    | Same => true
    | Unrelated => false
    };
};

/* Sample selection and filtering logic */
module Selection = {
  /* Pin-gated "strict" reachability for ArrowUp/Down probe navigation.
   *
   * Given a cursor and the pin-filtered samples of a candidate probe,
   * returns true iff some sample of that probe satisfies:
   *   (a) sample.call_stack equals where you are (Focus.shown_stack), OR
   *   (b) the target's enclosing fn_def_id differs from the cursor's
   *       AND the two stacks are related (one is a suffix of the other).
   *
   * See ProbeProj.is_cursor_aligned for the full design rationale.
   * Pure function, exposed so tests can assert reachability directly. */
  let is_reachable_pinned =
      (~cursor: Focus.t, target_samples: list(sample)): bool => {
    let effective = Focus.shown_stack(cursor);
    let fn_of_innermost = (stack: CallStack.t): option(Id.t) =>
      switch (stack) {
      | [] => None
      | [frame, ..._] => frame.fn_def_id
      };
    let cursor_fn = fn_of_innermost(effective);
    let target_fn =
      switch (target_samples) {
      | [] => None
      | [s, ..._] => fn_of_innermost(s.call_stack)
      };
    List.exists(
      ~f=
        (sample: sample) =>
          if (CallStack.equal(sample.call_stack, effective)) {
            true;
                /* rule (a) */
          } else if (!Option.equal(Id.equal, target_fn, cursor_fn)) {
            /* rule (b) */
            List.is_suffix(
              effective,
              ~suffix=sample.call_stack,
              ~equal=CallStack.equal_frame,
            )
            || List.is_suffix(
                 sample.call_stack,
                 ~suffix=effective,
                 ~equal=CallStack.equal_frame,
               );
          } else {
            false;
          },
      target_samples,
    );
  };

  /* Categorizes why no samples are shown for a probe */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type empty_status =
    | NoSamplesExist /* Probe was never evaluated */
    | HiddenByPin /* Samples exist but filtered by current pin */
    | NotAligned /* Single mode: samples exist but none align with sightline */
    | Evaluating; /* Waiting for evaluation after step-into */

  /* Determine why no samples are shown.
   * Returns None if samples ARE shown, Some(status) if empty.
   * ~is_evaluating: true if we're waiting for this probe's samples after step-into */
  let get_empty_status =
      (~num_total: int, ~num_shown: int, ~is_evaluating: bool=false, ())
      : option(empty_status) =>
    if (num_shown > 0) {
      None;
    } else if (is_evaluating) {
      Some(Evaluating);
    } else if (num_total == 0) {
      Some(HiddenByPin);
    } else {
      Some(NotAligned);
    };

  /* Filter samples by pinned call stack.
   * Print-origin samples are excluded — they are only for the Printarium. */
  let filter_by_pin =
      (
        ~ap_id: option(Id.t),
        ~pinned: option(CallStack.t),
        ~pinned_interval: option((int, int))=None,
        samples: list(t),
      )
      : list(t) => {
    let samples =
      List.filter(~f=(s: t) => is_probe_origin(s.origin), samples);
    switch (pinned) {
    | Some(_) when Option.is_some(pinned_interval) =>
      /* Pinned-interval semantics, three rules:
       * 1. The pinned probe itself shows ALL its samples (escape) —
       *    other instances of the pinned call stay browsable.
       * 2. Other probes keep samples whose span lies WITHIN the pinned
       *    span — "observed during the pinned evaluation". Total (no
       *    stack-id degeneracy) and correct for pinning any span:
       *    a call pin keeps its dynamic extent, a leaf pin only its
       *    instant.
       * 3. Call probes additionally keep samples whose span CONTAINS
       *    the pinned span — dynamic ancestors, i.e. the derivation
       *    spine above the pin. Interval generalization of the legacy
       *    breadcrumb compromise (calls-only keeps it a spine, not
       *    every enclosing expression). Whether "above" belongs in
       *    chips at all or only in the focus bar is an open design
       *    question — this rule is the one to delete if the latter. */
      let (ps, pe) = Option.value_exn(pinned_interval);
      let is_pinned_probe =
        switch (Option.bind(pinned, ~f=List.hd), ap_id) {
        | (Some(head), Some(ap)) => Id.equal(head.id, ap)
        | _ => false
        };
      List.filter(
        ~f=
          (sample: t) =>
            is_pinned_probe
            || sample.step_start >= ps
            && sample.step_end <= pe
            || Option.is_some(ap_id)
            && sample.step_start <= ps
            && sample.step_end >= pe,
        samples,
      );
    | Some(pinned_stack) =>
      /* Extract just the Id.t from head of pinned_stack for comparison */
      let pinned_head_id =
        Option.map(~f=(f: CallStack.frame) => f.id, List.hd(pinned_stack));
      /* Compare by ID only - pinned_stack may have None for function names
       * but actual samples have real names from evaluation */
      let pinned_ids = CallStack.ids_of_stack(pinned_stack);
      List.filter(
        ~f=
          (sample: t) => {
            let sample_ids = CallStack.ids_of_stack(sample.call_stack);
            Option.equal(Id.equal, pinned_head_id, ap_id)
            /* Sample is at or below pin (current behavior) */
            || List.is_suffix(
                 sample_ids,
                 ~suffix=pinned_ids,
                 ~equal=Id.equal,
               )
            /* Probe is on an application in the pinned call chain,
             * and sample is above pin on same ancestral path (breadcrumbs) */
            || List.is_suffix(
                 pinned_ids,
                 ~suffix=sample_ids,
                 ~equal=Id.equal,
               )
            && Option.exists(ap_id, ~f=id =>
                 List.mem(pinned_ids, id, ~equal=Id.equal)
               );
          },
        samples,
      );
    | None => samples
    };
  };

  /* The functions whose bodies have probed lines: the function of the
   * innermost frame of every sample. Library functions (map, fold_left)
   * and unprobed helpers have none, so their frames never cut the path:
   * a nested or iterating map call is not a recursive call of anything
   * the programmer sees. One render asks once per probe, on the same
   * samples. */
  let lines_memo: ref(option((Id.Map.t(list(t)), Id.t => bool))) =
    ref(None);
  let has_lines = (all: Id.Map.t(list(t))): (Id.t => bool) =>
    switch (lines_memo^) {
    | Some((a, has)) when phys_equal(a, all) => has
    | _ =>
      let fns = Hash_set.create((module Id.Key));
      Id.Map.iter(all, ~f=samples =>
        List.iter(samples, ~f=(s: t) =>
          switch (s.call_stack) {
          | [{ fn_def_id: Some(fn), _ }, ..._]
              when is_probe_origin(s.origin) =>
            Hash_set.add(fns, fn)
          | _ => ()
          }
        )
      );
      let has = fn => Hash_set.mem(fns, fn);
      lines_memo := Some((all, has));
      has;
    };

  /* How many of the outermost frames these stacks have in common, and whether
   * those are all of the second's. */
  let shared_depth = (path: CallStack.t, stack: CallStack.t): (int, bool) => {
    let n_path = List.length(path);
    let n_stack = List.length(stack);
    let n = min(n_path, n_stack);
    /* `shared` frames in common, further in than these two */
    let rec walk = (shared, path: CallStack.t, stack: CallStack.t) =>
      switch (path, stack) {
      | ([], _)
      | (_, []) => shared
      | ([f, ...path], [g, ...stack]) =>
        walk(CallStack.equal_frame(f, g) ? shared + 1 : 0, path, stack)
      };
    let shared =
      walk(0, List.drop(path, n_path - n), List.drop(stack, n_stack - n));
    (shared, shared == n_stack);
  };

  /* The calls of a path that ran, from the outermost in, as the samples have
   * them: a call ran if a sample was taken in it or beneath it, or is of its
   * result where it is called. (A call that ran was called, so its callers ran
   * too.) Judged on eval RESULTS, not statics: stacks contain library
   * (builtin) frame ids absent from UI statics, and samples and stacks both
   * come from the worker.
   *
   * The frames are the samples', and only they say of which function a call
   * is: a path is kept from run to run, and an edit can make its calls calls of
   * other functions.
   *
   * One pass over the samples: a path is as long as the recursion is deep, and
   * so is the list of samples. Memoized on physical identity: every line asks
   * for the focus's path, and every pass for that and the pin, and the inputs
   * are ref-stable. */
  let ran_memo:
    ref(option((Id.Map.t(list(t)), list((CallStack.t, CallStack.t))))) =
    ref(None);
  let calls_that_ran =
      (~all: Id.Map.t(list(t)), path: CallStack.t): CallStack.t => {
    let known =
      switch (ran_memo^) {
      | Some((a, known)) when phys_equal(a, all) => known
      | Some(_)
      | None => []
      };
    switch (List.Assoc.find(known, path, ~equal=phys_equal)) {
    | Some(ran) => ran
    | None =>
      let from_outermost = Array.of_list(List.rev(path));
      let n_path = Array.length(from_outermost);
      let deeper = ((n, ran), s: t) =>
        if (n == n_path || !is_probe_origin(s.origin)) {
          (n, ran);
        } else {
          let (shared, is_whole_stack) = shared_depth(path, s.call_stack);
          let is_result =
            is_whole_stack
            && shared < n_path
            && Id.equal(s.syntax_id, from_outermost[shared].id);
          if (is_result && shared + 1 > n) {
            (
              shared + 1,
              CallStack.extend(~callee=s.frame, s.syntax_id, s.call_stack),
            );
          } else if (shared > n) {
            (
              shared,
              List.drop(s.call_stack, List.length(s.call_stack) - shared),
            );
          } else {
            (n, ran);
          };
        };
      let (_, ran) =
        Id.Map.fold(all, ~init=(0, []), ~f=(~key as _, ~data, found) =>
          List.fold(data, ~init=found, ~f=deeper)
        );
      ran_memo := Some((all, [(path, ran), ...List.take(known, 1)]));
      ran;
    };
  };

  /* The path that alignment reads, and its root, by the table WHAT A LINE
   * SHOWS in ProbeFocus.re. The root is where you are (Focus.shown_stack:
   * under a pin, at least the pinned call), or the clicked call: a click on a
   * call's sample where it is called (perspective extension) puts that call
   * just below where you are, and its lines show that call. A clicked recursive
   * call of a function already where you are is no root: its lines show the call
   * where you are, the clicked sample's own.
   *
   * Below the root, the path is the sightline (calls remembered from before
   * moving up) as far as each function comes once: of a recursion, the outermost
   * call is shown, as it is where nothing is remembered. The rest stays stored
   * for navigating back down. Only functions with probed lines (~has_lines) cut:
   * a function without lines passes through. */
  let alignment_path =
      (cursor: Focus.t, all: Id.Map.t(list(t))): (CallStack.t, CallStack.t) => {
    let has_lines = has_lines(all);
    let stored = Focus.sightline(cursor);
    let ran = calls_that_ran(~all, stored);
    /* a call that did not run is one of no function yet */
    let did_not_run =
      List.take(stored, List.length(stored) - List.length(ran))
      |> List.map(~f=(f: CallStack.frame) =>
           {
             ...f,
             fn_def_id: None,
           }
         );
    let sightline = did_not_run @ ran;
    let n_below =
      List.length(sightline) - List.length(Focus.shown_stack(cursor));
    let here = List.drop(sightline, n_below);
    let below_outer_first = List.rev(List.take(sightline, n_below));
    let fn_of = (f: CallStack.frame) =>
      Option.filter(f.fn_def_id, ~f=has_lines);
    let is_among = (fns, f) =>
      Option.exists(fn_of(f), ~f=fn => List.mem(fns, fn, ~equal=Id.equal));
    let rec extend = (~fns, path, outer_first) =>
      switch (outer_first) {
      | [f, ...rest] when !is_among(fns, f) =>
        extend(~fns=Option.to_list(fn_of(f)) @ fns, [f, ...path], rest)
      | [_, ..._]
      | [] => path
      };
    let fns = List.filter_map(here, ~f=fn_of);
    let root =
      switch (cursor.anchor, below_outer_first) {
      | (Some(r), [f, ..._])
          when
            Id.equal(r.probe_id, f.id)
            && CallStack.equal(r.stack, here)
            && !is_among(fns, f) => [
          f,
          ...here,
        ]
      | (Some(_) | None, _) => here
      };
    (root, extend(~fns, here, below_outer_first));
  };

  /* A call on the path of a function that is called again deeper on it
   * (recursion) is not the one shown: the deeper call is. That is so only down
   * to where you are; below it the path has each function once. */
  let shadowed = (~path: CallStack.t, call: CallStack.t): bool => {
    let n_deeper = List.length(path) - List.length(call);
    switch (List.nth(path, n_deeper)) {
    | Some({ fn_def_id: Some(fn), _ }) =>
      List.take(path, n_deeper)
      |> List.exists(~f=(f: CallStack.frame) =>
           Option.equal(Id.equal, f.fn_def_id, Some(fn))
         )
    | Some({ fn_def_id: None, _ })
    | None => false
    };
  };

  /* A call, as a node in the tree of call stacks: its parent is its caller.
   * Stacks are interned frame by frame, so a call is found in time linear
   * in its depth and its caller in constant time. (Tables keyed by whole
   * stacks degrade badly under recursion, whose stacks repeat one id: the
   * generic hash reads only a list's first few elements.) */
  type call = {
    uid: int,
    caller: option(call),
    depth: int,
    /* the depth of the nearest call on the path, itself or above it */
    mutable path_depth: int,
    /* its samples, latest first */
    mutable samples: list(t),
    /* the first step anything in or beneath it ran */
    mutable entered: int,
    /* shown, or not (its function is shown elsewhere); None until decided,
       and for calls with no samples */
    mutable status: option(bool),
    /* for a call with no samples: whether the nearest call above it that
       has any is shown */
    mutable inside: option(bool),
  };

  /* A callee's key: its caller's uid and its frame's id. */
  module CalleeKey = {
    type t = (int, Id.t);
    let compare = Tuple2.compare(~cmp1=Int.compare, ~cmp2=Id.compare);
    let sexp_of_t = Tuple2.sexp_of_t(Int.sexp_of_t, Id.sexp_of_t);
    let hash: t => int = Hashtbl.hash;
  };

  /* Lines that run below the end of the sightline have no sample on it,
   * so something has to choose which of their calls to show, and the
   * choice must be made for all of them together: chosen line by line,
   * neighbouring lines show different calls (both branches of an if at
   * once, a recursive helper's arguments from its first call beside its
   * result from its last).
   *
   * The coordinated choice, made once from every probe's samples, by the
   * table WHAT A LINE SHOWS in ProbeFocus.re: beneath the root, show the
   * first call of each function in execution order (for recursion, the
   * outermost), and only inside calls that are themselves shown. The calls
   * beneath the end of the path come first, then those beneath the call that
   * leads to it, and so on up to the root: a call on the path is shown, so
   * its callees go before those of the calls beside it. A call of a function
   * already shown, on the sightline or by an earlier call, shows nothing, nor
   * does anything beneath it. Frames with no probed samples (library
   * functions like map, unprobed helpers) pass through.
   *
   * `root` is on `path`: a suffix of it.
   *
   * Returns the chosen sample of each probe the choice covers. */
  let coordinated_below =
      (~root: CallStack.t, ~path: CallStack.t, all: Id.Map.t(list(t)))
      : Id.Map.t(span_ref) => {
    let n_root = List.length(root);
    let count = ref(0);
    let mk = (caller, depth) => {
      incr(count);
      {
        uid: count^,
        caller,
        depth,
        path_depth: Option.value_map(caller, ~default=0, ~f=c => c.path_depth),
        samples: [],
        entered: Int.max_value,
        status: None,
        inside: None,
      };
    };
    let top = mk(None, 0);
    let callees: Hashtbl.t((int, Id.t), call) =
      Hashtbl.create(~size=256, (module CalleeKey));
    let callee = (caller: call, f: CallStack.frame): call =>
      switch (Hashtbl.find(callees, (caller.uid, f.id))) {
      | Some(c) => c
      | None =>
        let c = mk(Some(caller), caller.depth + 1);
        Hashtbl.set(callees, ~key=(caller.uid, f.id), ~data=c);
        c;
      };
    /* The evaluator's stacks share their tails, and consecutive samples
       mostly come from neighbouring calls. So the last stack's calls are
       kept by depth, and a stack looks up only the frames above the
       deepest tail it shares (physically) with the last one. */
    let spine: Hashtbl.t(int, (CallStack.t, call)) =
      Hashtbl.create(~size=64, (module Int));
    Hashtbl.set(spine, ~key=0, ~data=([], top));
    let spine_depth = ref(0);
    let call_of = (stack: CallStack.t): call => {
      /* (frame, the stack from that frame out), outermost first */
      let rec above_shared = (depth, stack: CallStack.t, above) =>
        switch (stack) {
        | [f, ...callers]
            when
              depth > spine_depth^
              || !phys_equal(fst(Hashtbl.find_exn(spine, depth)), stack) =>
          above_shared(depth - 1, callers, [(f, stack), ...above])
        | _ => (depth, above)
        };
      let (shared, above) = above_shared(List.length(stack), stack, []);
      let c =
        List.foldi(
          above,
          ~init=snd(Hashtbl.find_exn(spine, shared)),
          ~f=(i, caller, (f, stack)) => {
            let c = callee(caller, f);
            Hashtbl.set(spine, ~key=shared + i + 1, ~data=(stack, c));
            c;
          },
        );
      spine_depth := shared + List.length(above);
      c;
    };
    /* First, so that the calls beneath them know the path. */
    let rec mark_path = (c: call) => {
      c.path_depth = c.depth;
      Option.iter(c.caller, ~f=mark_path);
    };
    mark_path(call_of(path));
    let on_path = (c: call) => c.path_depth == c.depth;
    let beneath_root = (c: call) =>
      c.path_depth >= n_root && c.depth > n_root;
    let shown = Hash_set.create((module Id.Key));
    /* The functions shown: those on the path, then each shown call's. A
       later call of one shows nothing, even when its lines are disjoint
       from the shown call's (the two arms of an if, probed alone). */
    let shown_fns = Hash_set.create((module Id.Key));
    List.iter(path, ~f=(f: CallStack.frame) =>
      Option.iter(f.fn_def_id, ~f=fn => Hash_set.add(shown_fns, fn))
    );
    /* a call's function: its innermost frame's, shared by its samples */
    let fn_of = (c: call): option(Id.t) =>
      switch (c.samples) {
      | [{ call_stack: [f, ..._], _ }, ..._] => f.fn_def_id
      | [{ call_stack: [], _ }, ..._]
      | [] => None
      };
    let instances = ref([]);
    Id.Map.iter(all, ~f=samples =>
      List.iter(samples, ~f=(s: t) =>
        if (is_probe_origin(s.origin)) {
          let c = call_of(s.call_stack);
          if (on_path(c)) {
            Hash_set.add(shown, s.syntax_id);
          };
          if (!List.is_empty(c.samples)) {
            c.samples = [s, ...c.samples];
          } else if (beneath_root(c)) {
            instances := [c, ...instances^];
            c.samples = [s];
          };
        }
      )
    );
    /* Execution order: a call's key is the first step anything beneath it
     * ran, so a call sorts before the calls it makes (ties: shallower
     * first), and separate calls (one test's run, then the next) in the
     * order they ran. A caller's key is never later than its callee's, so
     * the walk up stops at the first call already entered as early. */
    List.iter(
      instances^,
      ~f=c => {
        let first =
          List.fold(c.samples, ~init=Int.max_value, ~f=(m, s: t) =>
            min(m, s.step_start)
          );
        let rec up = (c: call) =>
          if (c.depth > n_root && c.entered > first) {
            c.entered = first;
            switch (c.caller) {
            | Some(caller) => up(caller)
            | None => ()
            };
          };
        up(c);
      },
    );
    let ordered =
      List.sort(
        instances^,
        ~compare=
          Comparable.lexicographic([
            (a, b) => Int.compare(b.path_depth, a.path_depth),
            (a, b) => Int.compare(a.entered, b.entered),
            (a, b) => Int.compare(a.depth, b.depth),
            (a, b) => Int.compare(a.uid, b.uid),
          ]),
      );
    /* Calls on the remembered part of the path are shown already. */
    List.iter(ordered, ~f=c =>
      if (on_path(c)) {
        c.status = Some(true);
      }
    );
    /* Whether the nearest call above `c` that has samples is shown. Callers
       come first in `ordered`, so theirs is decided by the time c asks. */
    let rec inside_shown = (c: call): bool =>
      switch (c.caller) {
      | None => true
      | Some(caller) when caller.depth <= n_root => true
      | Some({ status: Some(shown), _ }) => shown
      | Some({ inside: Some(shown), _ }) => shown
      | Some(caller) =>
        let shown = inside_shown(caller);
        caller.inside = Some(shown);
        shown;
      };
    List.fold(ordered, ~init=Id.Map.empty, ~f=(chosen, c) =>
      if (Option.is_some(c.status)) {
        chosen;
      } else {
        let samples = List.rev(c.samples);
        let fn = fn_of(c);
        if (inside_shown(c)
            && !Option.exists(fn, ~f=fn => Hash_set.mem(shown_fns, fn))
            && !
                 List.exists(samples, ~f=(s: t) =>
                   Hash_set.mem(shown, s.syntax_id)
                 )) {
          c.status = Some(true);
          Option.iter(fn, ~f=Hash_set.add(shown_fns));
          let chosen =
            List.fold(samples, ~init=chosen, ~f=(chosen, s: t) =>
              Id.Map.mem(chosen, s.syntax_id)
                ? chosen
                : Id.Map.set(
                    chosen,
                    ~key=s.syntax_id,
                    ~data=ref_of_sample(s),
                  )
            );
          List.iter(samples, ~f=(s: t) => Hash_set.add(shown, s.syntax_id));
          chosen;
        } else {
          c.status = Some(false);
          chosen;
        };
      }
    );
  };

  /* One render asks once per probe; the samples and focus are shared. */
  let coordinated_memo:
    ref(
      option(
        (Id.Map.t(list(t)), CallStack.t, CallStack.t, Id.Map.t(span_ref)),
      ),
    ) =
    ref(None);
  /* The root and the path under `cursor`, and the coordinated choice. */
  let coordinated =
      (~cursor: Focus.t, all: Id.Map.t(list(t)))
      : (CallStack.t, CallStack.t, Id.Map.t(span_ref)) => {
    let (root, path) = alignment_path(cursor, all);
    switch (coordinated_memo^) {
    | Some((a, r, p, chosen))
        when
          phys_equal(a, all)
          && CallStack.equal(r, root)
          /* the choice also reads the path's functions */
          && CallStack.equal_with_functions(p, path) => (
        root,
        path,
        chosen,
      )
    | _ =>
      let chosen = coordinated_below(~root, ~path, all);
      coordinated_memo := Some((all, root, path, chosen));
      (root, path, chosen);
    };
  };

  /* How a line with no sample on the sightline picks one.
   * - Coordinated({pick, root, path}): this probe's sample in the
   *   coordinated choice (coordinated_below), if it has one; otherwise the
   *   line shows ⊖. The choice was made under `root` and `path`
   *   (alignment_path), which the line's own alignment reads too.
   * - PerLine: the line's first related sample, chosen on its own. Only
   *   for callers without the whole program's samples. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type below =
    | Coordinated({
        pick: option(span_ref),
        root: CallStack.t,
        path: CallStack.t,
      })
    | PerLine;

  /* This probe's place in the coordinated choice under `cursor`. */
  let below_of =
      (~cursor: Focus.t, ~probe_id: Id.t, all: Id.Map.t(list(t))): below => {
    let (root, path, chosen) = coordinated(~cursor, all);
    Coordinated({
      pick: Id.Map.find(chosen, probe_id),
      root,
      path,
    });
  };

  /* Find the sample most aligned with the sightline.
   *
   * Alignment = suffix matching: a sample is on the sightline if its
   * call stack is a suffix of the sightline's path.
   *
   * Two-tier scan:
   *   1a. Suffix match against shown_stack (above-focus portion).
   *       "Where am I?" — finds the sample at the user's active depth.
   *   1b. Suffix match against full call_stack (including below-focus).
   *       "Where was I?" — recovers retained or extended selections
   *       for probes at other nesting levels.
   *
   * Tier 1a takes priority: where you are beats where you've been.
   * The effective stack caps the scan to handle recursive functions
   * (where identical frame IDs make all depths mutual suffixes).
   *
   * Fallback tiers:
   *   2.  Below the sightline: the coordinated choice (~below); or, for
   *       PerLine callers, the direct callee of the indicated call
   *       (step-into), then any related sample.
   */
  let rec most_aligned_index =
          (
            ~ap_id: option(Id.t),
            ~below: below,
            cursor: Focus.t,
            samples: list(t),
          )
          : option(int) => {
    /* Reference-first: if the cursor holds the IDENTITY of one of
     * this probe's samples — the anchored (clicked) sample, or the
     * pinned sample — display it by reference; no matching. The
     * stack-pattern tiers below remain the fallback for probes the
     * cursor holds no reference into, and for refs whose sample a
     * later run no longer has: the call decides then, not the step, at
     * which another call's sample can start. Fixes the
     * fact-pin misalignment: a pinned recursive call's stack PATTERN
     * matches two distinct spans; its reference names exactly one. */
    let by_ref = (r: option(span_ref)): option(int) =>
      Option.bind(r, ~f=r =>
        List.findi(samples, ~f=(_, s) => ref_matches(r, s))
      )
      |> Option.map(~f=fst);
    let tiers = () => {
      most_aligned_by_tiers(~ap_id, ~below, ~by_ref, cursor, samples);
    };
    /* A span reference (anchor or pinned call) is shown by reference only
     * while the path runs through it. Moving the focus with the stack focus
     * bar leaves the anchor alone, and stepping into a recursive call moves
     * the path deeper than the pinned call's caller frame: moved up a
     * recursion the sample is off the cut path, and moved down it is
     * shadowed by the deeper call. Either way the line shows the call where
     * you are, as the other lines of its function do. A reference whose
     * stack is not on the sightline at all is another sample of the pinned
     * line, clicked under the pin. */
    let ref_on_path = (r: option(span_ref)): bool =>
      switch (below, r) {
      | (Coordinated({ path, _ }), Some(r)) =>
        let r_ids = CallStack.ids_of_stack(r.stack);
        !
          List.is_suffix(
            CallStack.ids_of_stack(Focus.sightline(cursor)),
            ~suffix=r_ids,
            ~equal=Id.equal,
          )
        || List.is_suffix(
             CallStack.ids_of_stack(path),
             ~suffix=r_ids,
             ~equal=Id.equal,
           )
        && !shadowed(~path, r.stack);
      | (Coordinated(_), None)
      | (PerLine, Some(_) | None) => true
      };
    let pinned_span = Focus.pinned_span(cursor);
    switch (ref_on_path(cursor.anchor) ? by_ref(cursor.anchor) : None) {
    | Some(_) as res => res
    | None =>
      switch (ref_on_path(pinned_span) ? by_ref(pinned_span) : None) {
      | Some(_) as res => res
      | None => tiers()
      }
    };
  }

  and most_aligned_by_tiers =
      (
        ~ap_id: option(Id.t),
        ~below: below,
        ~by_ref: option(span_ref) => option(int),
        cursor: Focus.t,
        samples: list(t),
      )
      : option(int) => {
    /* Coordinated callers align against the path cut at recursive
       re-entry and skip shadowed samples; PerLine keeps the old reading. */
    let path =
      switch (below) {
      | Coordinated({ path, _ }) => path
      | PerLine => cursor.call_stack
      };
    let path_ids = CallStack.ids_of_stack(path);
    /* on the sightline: at or above its end, the top level included */
    let is_on_sightline = (s: t) =>
      List.is_suffix(
        path_ids,
        ~suffix=CallStack.ids_of_stack(s.call_stack),
        ~equal=Id.equal,
      );
    let is_shadowed = (~on: CallStack.t, s: t) =>
      switch (below) {
      | Coordinated(_) => shadowed(~path=on, s.call_stack)
      | PerLine => false
      };
    let coordinated_pick =
      switch (below) {
      | Coordinated({ pick, _ }) => by_ref(pick)
      | PerLine => None
      };
    let suffix_scan = (stack: CallStack.t): option(int) =>
      List.fold_left(
        ~f=
          (best: option((int, int)), (i, sample: t)) => {
            let slen = List.length(sample.call_stack);
            if (slen > 0
                && slen > Option.value_map(best, ~default=0, ~f=snd)
                && List.is_suffix(
                     stack,
                     ~suffix=sample.call_stack,
                     ~equal=CallStack.equal_frame,
                   )
                && !is_shadowed(~on=stack, sample)) {
              Some((i, slen));
            } else {
              best;
            };
          },
        ~init=None,
        List.mapi(~f=(i, s) => (i, s), samples),
      )
      |> Option.map(~f=fst);
    /* Tier 1a: suffix match against above-focus (where you are) */
    let here = {
      let here = Focus.shown_stack(cursor);
      switch (below) {
      /* the same, in the frames of this run */
      | Coordinated({ path, _ }) =>
        List.drop(path, List.length(path) - List.length(here))
      | PerLine => here
      };
    };
    let effective_match = suffix_scan(here);
    /* Pinned: the pin is a declared context, so alignment must be
     * deterministic under it — history-free. Pick the candidate closest
     * to the pin's level (shallowest stack; candidates were already
     * filtered to the pinned span's extent). Without this, tier 1b's
     * where-you've-been scan leaks click history into the pinned view:
     * under recursion's identical frame ids it selects the DEEPEST
     * previously-visited level (the fact-slide "x shows 1 instead of 3"
     * misalignment, first observed on the autofocus branch in April —
     * a side effect of sightline preservation, not a dev behavior).
     * Explicit focus-bar navigation still reaches deeper levels via
     * tier 1a above. */
    let pinned_shallowest = () =>
      switch (cursor.pinned_stack) {
      | None => None
      | Some(_) =>
        List.mapi(~f=(i, s: t) => (i, s), samples)
        /* off the sightline, only the coordinated choice decides */
        |> List.filter(~f=((_, s)) =>
             switch (below) {
             | Coordinated(_) =>
               is_on_sightline(s) && !is_shadowed(~on=path, s)
             | PerLine => true
             }
           )
        |> List.map(~f=((i, s: t)) => (i, List.length(s.call_stack)))
        /* Core's min_elt keeps the first (lowest-index) sample on a tie */
        |> List.min_elt(~compare=((_, d1), (_, d2)) =>
             Int.compare(d1, d2)
           )
        |> Option.map(~f=fst)
      };
    /* Tier 1b: suffix match against full sightline (where you've been) */
    let full_match =
      switch (effective_match) {
      | Some(_) => effective_match
      | None =>
        switch (cursor.pinned_stack) {
        | None => suffix_scan(path)
        | Some(_) =>
          /* under a pin, a line below the sightline takes the coordinated
             choice before the pin's shallowest-candidate rule */
          switch (coordinated_pick) {
          | Some(_) as res => res
          | None => pinned_shallowest()
          }
        }
      };
    /* Fallback tiers use above-focus stack (depth-relative comparisons) */
    let find = (predicate: Focus.relation => bool): option(int) =>
      List.findi(samples, ~f=(_, sample: t) =>
        predicate(Focus.relation(~trimmed=true, ~ap_id, cursor, sample))
      )
      |> Option.map(~f=fst);
    let result =
      switch (full_match) {
      | Some(_) as result => result
      | None =>
        switch (find(rel => rel.is_call_cursor)) {
        | Some(_) as result => result
        | None =>
          switch (below) {
          | Coordinated(_) =>
            /* No step-into tier: a clicked call is on the path already,
               unless the path cut it as a recursive call of a function
               shown where you are, and then its lines must not show. */
            switch (coordinated_pick) {
            | Some(_) as result => result
            | None =>
              /* the top level's empty stack, which the suffix scans
                 skip; off the path (below it, in another branch, or
                 shadowed by a deeper call), only the coordinated
                 choice decides */
              List.findi(samples, ~f=(_, s: t) =>
                List.is_empty(s.call_stack)
              )
              |> Option.map(~f=fst)
            }
          | PerLine =>
            switch (
              find(rel =>
                Option.equal(Int.equal, rel.is_below_indicated_call, Some(0))
              )
            ) {
            | Some(_) as result => result
            | None =>
              let indirect =
                find(rel => Option.is_some(rel.is_below_indicated_call));
              Option.is_none(indirect) ? find(Focus.is_related) : indirect;
            }
          }
        }
      };
    result;
  };

  /* The sample that a line shows, or, if it shows ⊖, the one that a click or an
   * arrow on it goes to: the first under the root, else under the nearest call
   * around the root, which at the top level is the first of all. */
  let most_aligned_sample =
      (
        ~ap_id: option(Id.t),
        ~below: below,
        ~cursor: Focus.t,
        samples: list(t),
      )
      : option(t) =>
    switch (most_aligned_index(~ap_id, ~below, cursor, samples)) {
    | Some(idx) => List.nth(samples, idx)
    | None =>
      let root =
        switch (below) {
        | Coordinated({ root, _ }) => root
        | PerLine => Focus.shown_stack(cursor)
        };
      let shared = (s: t) => fst(shared_depth(root, s.call_stack));
      /* the first of those that share most */
      List.fold(samples, ~init=None, ~f=(nearest, s) =>
        switch (nearest) {
        | Some((n, _)) when n >= shared(s) => nearest
        | Some(_)
        | None => Some((shared(s), s))
        }
      )
      |> Option.map(~f=snd);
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

  /* Select samples to display based on cursor position and window mode.
   * Pure function - offset is passed in and new offset returned. */
  let select =
      (
        ~mode: Window.mode,
        ~offset: int,
        ~ap_id: option(Id.t),
        ~pinned: option(CallStack.t),
        ~pinned_interval: option((int, int))=None,
        ~below: below,
        ~cursor: Focus.t,
        samples: list(t),
      )
      : (list(t), int) => {
    let filtered = filter_by_pin(~ap_id, ~pinned, ~pinned_interval, samples);
    let first_idx = most_aligned_index(~ap_id, ~below, cursor, filtered);
    if (Option.is_none(first_idx) && Poly.equal(mode, Single)) {
      ([], offset);
    } else {
      let cursor_idx = first_idx |> Option.value(~default=0);
      let total = List.length(filtered);
      let max = Window.max_samples(mode);
      let new_offset =
        Window.adjusted_offset(
          ~cursor_idx,
          ~current_offset=offset,
          ~max_samples=max,
          ~total,
        );
      let selected = ListUtil.slice(new_offset, max, filtered) |> List.rev;
      (selected, new_offset);
    };
  };
};

/* Backward-compatible alias used by older callsites. */
module Cursor = Focus;

/* Lightweight capture data for passing through actions.
   In a submodule to avoid type inference issues with Sample.t
   which has overlapping field names. */
module Capture = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    probe_id: Id.t, /* the clicked sample's identity (with call_stack) */
    time: float,
    seq: int,
    call_stack: CallStack.t,
    /* the clicked call site's call, when the sample has one */
    frame: option(CallStack.frame),
    step_start: int,
    step_end: int,
  };
};

let capture_of_sample = (sample: t): Capture.t => {
  probe_id: sample.syntax_id,
  time: sample.time,
  seq: sample.seq,
  call_stack: sample.call_stack,
  frame: sample.frame,
  step_start: sample.step_start,
  step_end: sample.step_end,
};
