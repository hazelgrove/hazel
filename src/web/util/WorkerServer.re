open Util;
module Js = Js_of_ocaml.Js;

[@deriving (show, sexp, yojson)]
type key = string;

module Request = {
  /* the incremental cache lives in the worker, per batch key. a stale or
     missing one is safe (reuse_check re-verifies every entry), just a
     colder eval */
  [@deriving (show, sexp, yojson)]
  type prev_source =
    | UseResident;
  /* what to stream during this evaluation. only the pending-eval
     highlight reads effect-free entries, so with it off [Effects] ships
     just the effect-bearing ones; the completion response is unaffected */
  [@deriving (show, sexp, yojson)]
  type stream_interest =
    | Full
    | Effects;
  /* W2b, behind __w2flip: the worker-resident program (synced via
     SyncProgram), which the worker elaborates from its OWN statics, so
     nothing of the program ships */
  [@deriving (show, sexp, yojson)]
  type resident = {probe_all: bool};
  /* a cell's program: in pieces (EvalPieces), each posted once (the
     default), or the resident one */
  [@deriving (show, sexp, yojson)]
  type program =
    | Pieces(EvalPieces.program)
    | Resident(resident);
  /* a cell's evaluation as the main thread queues it */
  [@deriving (show, sexp, yojson)]
  type value = {
    program,
    prev: prev_source,
    stream: stream_interest,
  };
  [@deriving (show, sexp, yojson)]
  type batch = list((key, value));
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch,
  };
};

/* a request as posted: every program's layout (each piece's key and
   hash) or resident reference, and the pieces the worker doesn't hold */
module Posted = {
  /* the resident program as of the last sync posted ahead of this
     request, which postMessage FIFO delivers first */
  [@deriving (show, sexp, yojson)]
  type resident = {
    generation: int,
    probe_all: bool,
  };
  [@deriving (show, sexp, yojson)]
  type program =
    | Pieces(EvalPieces.layout)
    | Resident(resident);
  [@deriving (show, sexp, yojson)]
  type value = {
    program,
    prev: Request.prev_source,
    stream: Request.stream_interest,
  };
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch: list((key, value)),
    pieces: list((EvalPieces.hash, string)),
  };
};

/* a request as the worker evaluates it: its programs composed */
module Evaluation = {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Request.prev_source,
    stream: Request.stream_interest,
  };
  [@deriving (show, sexp, yojson)]
  type batch = list((key, value));
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch,
    /* items answered with an error, not evaluated: a resident program
       the worker doesn't have */
    refused: list((key, string)),
  };
};

module Response = {
  [@deriving (show, sexp, yojson)]
  type value =
    Result.t(
      (Language.Exp.t, Language.EvaluatorState.t),
      Language.ProgramResult.error,
    );
  [@deriving (show, sexp, yojson)]
  type t = list((string, value));

  let (sexp_of_t, t_of_sexp) =
    Util.StructureShareSexp.structure_share_in(sexp_of_t, t_of_sexp);
};

/* ===== W2a segment residency (plans/w2-worker-residency.md) =====
   Main is authoritative; it syncs SEGMENTS here and this side derives
   term + per-item statics (Haz3lcore.ResidentProgram) and answers
   with a summary. Version-stamped: any schema change bumps this and
   mismatched builds demand resync instead of mis-decoding. Separate
   from the pieces an Evaluate carries: those compose one request's
   program; this is a program the worker keeps across requests. */
let w2_protocol_version = 1;

module SyncProgram = {
  [@deriving (show, sexp, yojson)]
  type payload =
    /* full resync: root + analysis settings + the whole segment */
    | Full(Haz3lcore.Sort.t, Language.CoreSettings.t, Haz3lcore.Segment.t)
    /* per-item delta: changed slices + the complete post-change
       (item id, fingerprint) roster for drift detection */
    | Items(
        list((Util.Id.t, Haz3lcore.Segment.t, int)),
        list((Util.Id.t, int)),
      );
  [@deriving (show, sexp, yojson)]
  type t = {
    version: int,
    key,
    generation: int,
    /* current probe set — analysis + sample-target input, rides every
       sync (probe toggles can change with no segment change) */
    probe_ids: list(Util.Id.t),
    payload,
  };
};

module ClientMessage = {
  [@deriving (show, sexp, yojson)]
  type t =
    | Evaluate(Posted.t)
    | Sync(SyncProgram.t);
};

module ServerMessage = {
  /* Reuse-pass predictions sent before evaluation slices begin. */
  [@deriving (show, sexp, yojson)]
  type reuse_predictions =
    list((key, Language.IncrEval.t(Language.EvaluatorState.t)));

  /* Cache entries completed so far for one batch item. */
  [@deriving (show, sexp, yojson)]
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);

  /* Instant liveness ping — must not do ReusePass or other batch work. */
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};

  /* Predicted reusable cache entries for initializing streamed state. */
  [@deriving (show, sexp, yojson)]
  type reuse_plan = {
    request_id: int,
    initial: reuse_predictions,
  };

  [@deriving (show, sexp, yojson)]
  type stream = {
    request_id: int,
    key,
    update: stream_update,
  };

  [@deriving (show, sexp, yojson)]
  type result = {
    request_id: int,
    response: Response.t,
    /* Time the worker spent inside the evaluator for this batch, so the
     * Evaluation panel can separate evaluation from the queue + result
     * serialization + transfer that the client's round trip also covers.
     * A TimeUtil.span rather than a Core one so the derived converters resolve;
     * see TimeUtil. */
    eval_time: TimeUtil.span,
  };

  /* the request named pieces the worker doesn't hold (a restart, a
     message lost or out of order): post it again with all of them */
  [@deriving (show, sexp, yojson)]
  type resend = {request_id: int};

  /* W2a: worker's answer to a SyncProgram — the per-item statics
     summary, or a demand for full resync (drift, missing state, or
     protocol-version skew) */
  [@deriving (show, sexp, yojson)]
  type sync_verdict =
    | SyncOk(Haz3lcore.ResidentProgram.Summary.t)
    | NeedResync(string);

  [@deriving (show, sexp, yojson)]
  type summary_msg = {
    version: int,
    key,
    generation: int,
    verdict: sync_verdict,
  };

  [@deriving (show, sexp, yojson)]
  type t =
    | Ack(ack)
    | ReusePlan(reuse_plan)
    | Stream(stream)
    | Result(result)
    | Resend(resend)
    /* The worker's coverage counters so far, after each Result; see
     * CoverageHook. */
    | Coverage(string)
    | Summary(summary_msg);
};

/* Candidate encodings for the worker payloads; `Marshal` is active (see
 * `Active`), the rest are benchmarked against it (WorkerMetrics). Strings and
 * `all_of_encoding` are ppx-derived — no hand-maintained name lists. */
[@deriving (show({with_path: false}), sexp, yojson, enumerate)]
type encoding =
  | Direct
  | Marshal
  | Sexp;

/* An encode/decode pair per direction over the wire messages (the request
 * direction carries ClientMessage.t, the response direction ServerMessage.t);
 * the forms are abstract so only encode/decode can cross the boundary and the
 * directions can't be swapped. */
module type ENCODING = {
  type request;
  type response;
  let encode_request: ClientMessage.t => request;
  let decode_request: request => ClientMessage.t;
  let encode_response: ServerMessage.t => response;
  let decode_response: response => ServerMessage.t;
  /* Size of the encoded form (exact for the string encodings, an estimate for
   * the identity one), reported here since only the encoding knows its form. */
  let size_request: request => Core.Byte_units.t;
  let size_response: response => Core.Byte_units.t;
};

/* Post the live value graph unchanged (pre-#2368 behavior): unsafe as the
 * active encoding since Chrome's clone overflows on deep payloads, kept as the
 * benchmark baseline (the overflow surfaces there as a caught exception). */
module DirectEncoding: ENCODING = {
  open Js_of_ocaml;
  type request = ClientMessage.t;
  type response = ServerMessage.t;
  let encode_request = Fn.id;
  let decode_request = Fn.id;
  let encode_response = Fn.id;
  let decode_response = Fn.id;
  /* No serialized form, so estimate the in-memory footprint by an iterative
   * walk with a visited set (a relative measure, not exact bytes). */
  let size_fn =
    Js.Unsafe.pure_js_expr(
      {|(function (root) {
           var seen = new Set(), stack = [root], total = 0;
           while (stack.length) {
             var v = stack.pop();
             if (v === null || v === undefined) continue;
             var t = typeof v;
             if (t === 'number') { total += 8; }
             else if (t === 'string') { total += v.length; }
             else if (t === 'boolean') { total += 4; }
             else if (t === 'object') {
               if (seen.has(v)) continue;
               seen.add(v);
               if (ArrayBuffer.isView(v)) { total += v.byteLength; }
               else if (Array.isArray(v)) {
                 total += 8 * v.length;
                 for (var i = 0; i < v.length; i++) stack.push(v[i]);
               } else {
                 var ks = Object.keys(v);
                 for (var i = 0; i < ks.length; i++) {
                   total += ks[i].length + 8;
                   stack.push(v[ks[i]]);
                 }
               }
             }
           }
           return total;
         })|},
    );
  let size: 'a. 'a => Core.Byte_units.t =
    x =>
      Core.Byte_units.of_bytes_int(
        Js.Unsafe.fun_call(size_fn, [|Js.Unsafe.inject(x)|]),
      );
  let size_request = (r: request) => size(r);
  let size_response = (r: response) => size(r);
};

/* jsoo Marshal (iterative → depth-safe) to a flat string clone copies without
 * recursing. The active encoding and the #2368 fix. */
module MarshalEncoding: ENCODING = {
  type request = string;
  type response = string;
  let encode_request = (req: ClientMessage.t): request =>
    Marshal.to_string(req, []);
  let decode_request = (w: request): ClientMessage.t =>
    Marshal.from_string(w, 0);
  let encode_response = (resp: ServerMessage.t): response =>
    Marshal.to_string(resp, []);
  let decode_response = (w: response): ServerMessage.t =>
    Marshal.from_string(w, 0);
  let size_request = (w: request) =>
    Core.Byte_units.of_bytes_int(String.length(w));
  let size_response = (w: response) =>
    Core.Byte_units.of_bytes_int(String.length(w));
};

/* Serialize via the derived sexp converters; recurses per AST level, so deep
 * expressions overflow — a benchmark comparison only. */
module SexpEncoding: ENCODING = {
  type request = string;
  type response = string;
  let encode_request = (req: ClientMessage.t): request =>
    Sexplib.Sexp.to_string(ClientMessage.sexp_of_t(req));
  let decode_request = (w: request): ClientMessage.t =>
    ClientMessage.t_of_sexp(Sexplib.Sexp.of_string(w));
  let encode_response = (resp: ServerMessage.t): response =>
    Sexplib.Sexp.to_string(ServerMessage.sexp_of_t(resp));
  let decode_response = (w: response): ServerMessage.t =>
    ServerMessage.t_of_sexp(Sexplib.Sexp.of_string(w));
  let size_request = (w: request) =>
    Core.Byte_units.of_bytes_int(String.length(w));
  let size_response = (w: response) =>
    Core.Byte_units.of_bytes_int(String.length(w));
};

/* Behavior for an encoding tag (exhaustive — a new variant must be added). */
let module_of_encoding = (e: encoding): (module ENCODING) =>
  switch (e) {
  | Direct => (module DirectEncoding)
  | Marshal => (module MarshalEncoding)
  | Sexp => (module SexpEncoding)
  };

/* The active encoding on the boundary (WorkerClient / on_request); swap to
 * change it. */
module Active = MarshalEncoding;

let error_response = exn =>
  switch (exn) {
  | Language.EvaluatorError.Exception(reason) =>
    print_endline("EvaluatorError:" ++ Language.EvaluatorError.show(reason));
    Error(Language.ProgramResult.EvaulatorError(reason));
  | exn =>
    print_endline("EXN:" ++ Exn.to_string(exn));
    Error(Language.ProgramResult.UnknownException(Exn.to_string(exn)));
  };

/* the worker's own per-key incremental caches (async path) */
let resident: Stdlib.Hashtbl.t(key, Language.EvaluatorState.incr_eval) =
  Stdlib.Hashtbl.create(4);

let resolve_prev =
    (~key: key, prev: Request.prev_source): Language.EvaluatorState.incr_eval =>
  switch (prev) {
  | UseResident =>
    Option.value(
      Stdlib.Hashtbl.find_opt(resident, key),
      ~default=Language.IncrEval.empty,
    )
  };

let store_resident = (key: key, response: Response.value): unit =>
  switch (response) {
  | Ok((_, state)) =>
    Stdlib.Hashtbl.replace(
      resident,
      key,
      state.Language.EvaluatorState.incr_eval,
    )
  | Error(_) => ()
  };

/* the main thread's evaluation: cold, with nothing to stream */
let evaluate_sync =
    (~eval_info: Language.EvalInfo.t, expr: Language.Exp.t): Response.value => {
  switch (
    Language.Evaluator.evaluate(
      ~eval_info,
      ~env=Language.Builtins.env_init,
      expr,
    )
  ) {
  | exception exn => error_response(exn)
  | (result, state) =>
    /* Drop transient eval-only data (probe enter-data can hold large arg
     * values) before serializing over postMessage. */
    Ok((result, Language.EvaluatorState.clear_transient(state)))
  };
};

type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);

type running = {
  request_id: int,
  key,
  remaining: Evaluation.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
};

type runtime =
  | Idle
  | Planning
  | Starting
  | Running(running);

type model = {
  latest_request: option(Evaluation.t),
  runtime,
  slice_already_scheduled: bool,
};

let slice_step_budget = 5000;
/* Cumulative trampoline-step backstop across slices for a single batch item.
 * Wall-clock timeout + worker terminate is the primary runaway guard; this
 * stops pathological cases that somehow evade the client timer.
 *
 * Units are trampoline TRANSITIONS (one per Bind/Next/Done), not evaluator
 * steps — hundreds of transitions per reduction, roughly 1M transitions ≈ 2s
 * of sliced evaluation in-browser. The backstop must sit well beyond the 20s
 * client timer or ordinary heavy programs (e.g. range(1,5000)) get killed at
 * ~2s and surface as spurious "Evaluation timed out". */
let total_step_limit = 100_000_000;
let initial_model = {
  latest_request: None,
  runtime: Idle,
  slice_already_scheduled: false,
};

/* Worker execution model (three phases per request):
 * 1. Instant `Ack` — liveness only; no ReusePass.
 * 2. `ReusePlan` — predicted reusable entries for streamed state.
 * 3. Eval slices — `Stream` updates, then `Result`.
 * A newer request replaces `latest_request`; the next slice abandons stale work. */

/* Incremental reuse pays for itself only past a certain program size:
   the reuse pre-pass is a full evaluation-shaped walk and every
   evaluated node runs a reuse check, which for a demo-sized program
   (a few hundred statics entries) cost 2-3x the evaluation itself.
   Below the threshold, evaluate from scratch. (Measured 2026-09-08 on
   the graph livelit slide: 2.0s -> see the commit message.) */
let incremental_min_statics = 2500;

let incremental_min_prev_steps = 100_000;

let wants_incremental =
    (~prev: Language.EvaluatorState.incr_eval, req_value: Evaluation.value)
    : bool =>
  Util.Id.Map.cardinal(req_value.eval_info_map.statics)
  >= incremental_min_statics
  || prev.steps >= incremental_min_prev_steps;

/* the cache an evaluation starts from: the resident one, if the gate wants it */
let gated_prev = (~key: key, req_value: Evaluation.value) => {
  let prev = resolve_prev(~key, req_value.prev);
  wants_incremental(~prev, req_value) ? prev : Language.IncrEval.empty;
};

/* the reuse plan computed for a batch item, handed to its evaluation so
   the pre-pass runs once per request (keyed by the item's expr identity:
   the plan and the evaluation see the same decoded request) */
let planned_reuse:
  ref(
    list((Language.Exp.t, Language.IncrEval.t(Language.EvaluatorState.t))),
  ) =
  ref([]);

let predict_reuse_for_request = ((key, req_value): (key, Evaluation.value)) => {
  let Evaluation.{expr, eval_info_map, _} = req_value;
  let prev = gated_prev(~key, req_value);
  let stream =
    if (Language.IncrEval.is_empty(prev)) {
      Language.IncrEval.empty;
    } else {
      switch (
        Language.ReusePass.reuse_pass(
          ~prev,
          ~eval_info=eval_info_map,
          ~env=Language.Builtins.env_init,
          expr,
        )
      ) {
      | exception _ => Language.IncrEval.empty
      | stream => stream
      };
    };
  /* a superseded request's plan is never taken: keep only the newest
     few so abandoned plans (whole reuse streams) don't accumulate */
  planned_reuse :=
    [(expr, stream), ...Util.ListUtil.take(3, planned_reuse^)];
  (key, stream);
};

let take_planned_reuse =
    (expr: Language.Exp.t)
    : option(Language.IncrEval.t(Language.EvaluatorState.t)) => {
  let found = List.find(planned_reuse^, ~f=((e, _)) => phys_equal(e, expr));
  planned_reuse :=
    List.filter(planned_reuse^, ~f=((e, _)) => !phys_equal(e, expr));
  Option.map(found, ~f=snd);
};

/* Evaluator time accumulated for the request in flight, reported back in the
 * result. Timed unconditionally — the worker cannot see whether the Evaluation
 * panel is open, and two clock reads per slice (5000 trampoline steps) is noise
 * against the slice itself. */
let eval_total = ref(Core.Time_ns.Span.zero);

let timed_eval: 'a. (unit => 'a) => 'a =
  f => {
    let (span, x) = TimeUtil.timed(f);
    eval_total := Core.Time_ns.Span.(eval_total^ + span);
    x;
  };

let stream_min_interval_ms: ref(float) = ref(100.);

/* the running batch item's interest (items run one at a time) */
let current_stream_interest: ref(Request.stream_interest) =
  ref(Request.Full);

let start_evaluation =
    (~key: key, req_value: Evaluation.value): evaluation_start => {
  let Evaluation.{expr, eval_info_map, stream, _} = req_value;
  current_stream_interest := stream;
  let planned = take_planned_reuse(expr);
  /* stream cadence scales with program size: each posted chunk costs
     the client a stream-collection + recalc cycle that grows with it */
  stream_min_interval_ms :=
    Float.max(
      100.,
      Float.min(
        1000.,
        float_of_int(Util.Id.Map.cardinal(eval_info_map.statics)) /. 12.,
      ),
    );
  switch (
    Language.Evaluator.start_yielding_evaluation(
      ~prev=gated_prev(~key, req_value),
      ~eval_info=eval_info_map,
      ~env=Language.Builtins.env_init,
      ~reuse_stream=?planned,
      expr,
    )
  ) {
  | exception exn => CompletedImmediately(error_response(exn))
  | evaluation => Yielding(evaluation)
  };
};

let is_latest = (model, request_id) =>
  switch (model.latest_request) {
  | Some({request_id: latest_request_id, _}) =>
    request_id == latest_request_id
  | None => false
  };

/* All worker→client messages cross postMessage in the Active encoding
 * (see ENCODING above): posting the live value graph overflows Chrome's
 * structured clone on deep results (#2368). */
let post_message = (msg: ServerMessage.t): unit =>
  Js_of_ocaml.Worker.post_message(Active.encode_response(msg));

let post_batch_result = (model, request_id, completed) =>
  if (is_latest(model, request_id)) {
    post_message(
      ServerMessage.Result({
        request_id,
        response: List.rev(completed),
        eval_time: eval_total^,
      }),
    );
    switch (Option.bind(CoverageHook.snapshot, ~f=snapshot => snapshot())) {
    | Some(coverage) => post_message(ServerMessage.Coverage(coverage))
    | None => ()
    };
  };

/* main-thread consumers read only entry keys, [seq] and each state's
   probes/tests/steps; the reuse-cache payload (prev_elab, reuse map,
   probe targets, value, nested incr_eval) stays in the worker, as
   decoding it would dominate main-thread heap churn */
let slim_hole: Lazy.t(Language.Exp.t) = lazy(Language.Exp.fresh(EmptyHole));
let slim_state = (state: Language.EvaluatorState.t) =>
  Language.EvaluatorState.{
    ...state,
    incr_eval: Language.IncrEval.empty,
  };
let slim_entries =
    (incr: Language.IncrEval.t(Language.EvaluatorState.t))
    : Language.IncrEval.t(Language.EvaluatorState.t) =>
  Language.IncrEval.{
    entries:
      Id.Map.map(
        (e: Language.IncrEval.entry(Language.EvaluatorState.t)) =>
          Language.IncrEval.{
            prev_elab: Lazy.force(slim_hole),
            prev_reuse_map: Language.IncrEval.empty_reuse_map,
            prev_probe_targets:
              Language.EvalInfo.ProbeTargets(
                Language.SubexpProbeTargets.empty,
              ),
            value: Lazy.force(slim_hole),
            state: slim_state(e.state),
            seq: e.seq,
          },
        incr.entries,
      ),
    steps: incr.steps,
  };
let slim_stream_update =
    (u: Language.IncrEval.outbox(Language.EvaluatorState.t))
    : Language.IncrEval.outbox(Language.EvaluatorState.t) =>
  Language.IncrEval.{
    completed: slim_entries(u.completed),
    current:
      Option.map(
        ~f=
          (c: Language.IncrEval.current(Language.EvaluatorState.t)) =>
            Language.IncrEval.{
              ...c,
              state: slim_state(c.state),
            },
        u.current,
      ),
  };

let post_stream_update =
    (
      ~allow_empty=false,
      model,
      request_id,
      key,
      update: Language.IncrEval.outbox(Language.EvaluatorState.t),
    ) =>
  if (is_latest(model, request_id)
      && (allow_empty || !Language.IncrEval.outbox_is_empty(update))) {
    post_message(
      ServerMessage.Stream({
        request_id,
        key,
        update: slim_stream_update(update),
      }),
    );
  };

/* stream posts are throttled: each costs the client a full
   update/calculate/render cycle. undrained entries accumulate in the
   outbox; completion flushes unconditionally */
let last_stream_post: ref(float) = ref(0.);

let entry_has_effects =
    (e: Language.IncrEval.entry(Language.EvaluatorState.t)): bool =>
  Language.EvaluatorState.(
    !List.is_empty(e.state.tests)
    || !Util.Id.Map.is_empty(e.state.probes)
    || !List.is_empty(e.state.theorems)
  );

/* [Effects]: husks (ids + step counts) only feed the pending-eval
   highlight, which is off; a chunk filtered to empty isn't posted */
let filter_stream_interest =
    (u: Language.IncrEval.outbox(Language.EvaluatorState.t))
    : Language.IncrEval.outbox(Language.EvaluatorState.t) =>
  switch (current_stream_interest^) {
  | Full => u
  | Effects =>
    Language.IncrEval.{
      completed: {
        ...u.completed,
        entries:
          Util.Id.Map.filter(
            (_, e) => entry_has_effects(e),
            u.completed.entries,
          ),
      },
      current: None,
    }
  };

let flush_stream_update = (~force=false, model, request_id, key, evaluation) => {
  let now: float = Js.Unsafe.global##.Date##now();
  if (force || Float.(now -. last_stream_post^ >= stream_min_interval_ms^)) {
    last_stream_post := now;
    let update =
      Language.Evaluator.drain_streaming_outbox(evaluation)
      |> filter_stream_interest;
    post_stream_update(model, request_id, key, update);
  };
};

/* ACK must be cheap: the client treats missing ACK as a dead worker and will
 * terminate/respawn. ReusePass belongs in `ReusePlan`, not here. */
let post_ack = (request_id: int) =>
  post_message(ServerMessage.Ack({request_id: request_id}));

let post_reuse_plan = (model, request: Evaluation.t) =>
  if (is_latest(model, request.request_id)) {
    post_message(
      ServerMessage.ReusePlan({
        request_id: request.request_id,
        /* the evaluation keeps the full plan; the client gets what it
           reads, as with streams */
        initial:
          List.map(
            ~f=
              item => {
                let (key, plan) = predict_reuse_for_request(item);
                (key, slim_entries(plan));
              },
            request.batch,
          ),
      }),
    );
  };

/* Dom_html.window is unavailable in a worker, so go through the global
 * object for setTimeout. */
let schedule_async = callback =>
  ignore(Js.Unsafe.global##setTimeout(Js.wrap_callback(callback), 0.));

/* the main thread only displays a budget-pruned copy, so anything past
   the budget is marshal/decode dead weight. its elisions are marked, so
   the display still notes them when what's left fits its own budget */
let value_ship_budget = 6_000;
let prune_value_size = (e: Language.Exp.t): Language.Exp.t =>
  Language.TermPrune.prune_noting(
    ~prefix="[worker] ",
    ~budget=value_ship_budget,
    ~purpose="shipping",
    e,
  );

/* a finished item's cache stays resident; its response drops it (the UI
   never reads it: prev is worker-resident, predictions come via
   ReusePlan) */
let complete = (key: key, response: Response.value): (key, Response.value) => {
  store_resident(key, response);
  (
    key,
    switch (response) {
    | Ok((exp, state)) =>
      Ok((
        exp |> Language.TermPrune.prune_closure_envs |> prune_value_size,
        slim_state(state),
      ))
    | Error(_) as e => e
    },
  );
};

let rec evaluate_next_batch_item = (model, request_id, completed, remaining) =>
  switch (remaining) {
  | [] =>
    let model = {
      ...model,
      runtime: Idle,
    };
    post_batch_result(model, request_id, completed);
    model;
  | [(key, req_value), ...remaining] =>
    switch (timed_eval(() => start_evaluation(~key, req_value))) {
    | CompletedImmediately(response) =>
      evaluate_next_batch_item(
        model,
        request_id,
        [complete(key, response), ...completed],
        remaining,
      )
    | Yielding(evaluation) =>
      let model = {
        ...model,
        runtime:
          Running({
            request_id,
            key,
            remaining,
            completed,
            evaluation,
          }),
      };
      model;
    }
  }
and begin_latest_batch = model =>
  switch (model.latest_request) {
  | None => {
      ...model,
      runtime: Idle,
    }
  | Some({request_id, batch, refused}) =>
    evaluate_next_batch_item(
      model,
      request_id,
      List.map(
        ~f=
          ((key, why)) =>
            (key, Error(Language.ProgramResult.UnknownException(why))),
        refused,
      ),
      batch,
    )
  }
and finish_current_item = (model, running, response) =>
  evaluate_next_batch_item(
    model,
    running.request_id,
    [complete(running.key, response), ...running.completed],
    running.remaining,
  )
and plan_latest_batch = model =>
  switch (model.latest_request) {
  | None => {
      ...model,
      runtime: Idle,
    }
  | Some(request) =>
    post_reuse_plan(model, request);
    {
      ...model,
      runtime: Starting,
    };
  }
and run_scheduled_slice = model => {
  let model = {
    ...model,
    slice_already_scheduled: false,
  };
  switch (model.runtime) {
  | Idle => model
  | Planning => plan_latest_batch(model)
  | Starting => begin_latest_batch(model)
  | Running(running) when !is_latest(model, running.request_id) =>
    plan_latest_batch(model)
  | Running(running) =>
    switch (
      timed_eval(() =>
        Language.Evaluator.run_yielding_slice(
          ~step_budget=slice_step_budget,
          running.evaluation,
        )
      )
    ) {
    | exception exn =>
      finish_current_item(model, running, error_response(exn))
    | EvaluationCompleted(value) =>
      flush_stream_update(
        ~force=true,
        model,
        running.request_id,
        running.key,
        running.evaluation,
      );
      finish_current_item(model, running, Ok(value));
    | EvaluationYielded(evaluation) =>
      flush_stream_update(model, running.request_id, running.key, evaluation);
      if (Language.Evaluator.yielding_step_count(evaluation)
          >= total_step_limit) {
        finish_current_item(
          model,
          running,
          Error(Language.ProgramResult.Timeout),
        );
      } else {
        let model = {
          ...model,
          runtime:
            Running({
              ...running,
              evaluation,
            }),
        };
        model;
      };
    }
  };
};

/* ===== W2a residency ===== */

/* one resident program (the current slide); a sync for a different
   key evicts (plan §4.8) */
type resident =
  option((key, Language.CoreSettings.t, Haz3lcore.ResidentProgram.t));

let resident_slot: ref(resident) = ref(None);

/* a Resident item's program, GENERATION included: a rejected sync
   (roster mismatch, unknown item) retains the old resident, and
   Sync(g)/Evaluate(Resident(g)) are FIFO — without the generation
   gate the eval right after a rejected Sync(g) would run the previous
   program and label its result generation g. A miss is the item's
   error; the client's recovery resync makes the next attempt
   servable. */
let resolve_resident =
    (~key: key, r: Posted.resident)
    : result((Language.Exp.t, Language.EvalInfo.t), string) =>
  switch (resident_slot^) {
  | Some((k, _, rp))
      when String.equal(k, key) && rp.generation != r.generation =>
    Error(
      Printf.sprintf(
        "resident generation mismatch: have %d, want %d",
        rp.generation,
        r.generation,
      ),
    )
  | Some((k, settings, rp)) when String.equal(k, key) =>
    switch (Haz3lcore.DefStatics.whole_elab(rp.statics)) {
    | None => Error("resident elaboration gap")
    | Some(expr) =>
      let info_map = rp.statics.merged;
      let targets =
        Haz3lcore.CachedStatics.compute_targets(
          ~settings,
          ~info_map,
          ~probe_ids=rp.probe_ids,
          (),
        );
      Ok((
        expr,
        Language.EvalInfo.of_info_map(
          ~probe_all=r.probe_all,
          ~targets,
          info_map,
        ),
      ));
    }
  | _ => Error("no resident program for key " ++ key)
  };

/* Pure over the slot — the loopback tests drive this directly. Runs
   synchronously in onmessage: statics are per-item incremental and the
   eval loop yields between slices, so summaries preempt eval work
   rather than queueing behind it (plan §4.2). */
let handle_sync =
    (resident: resident, sync: SyncProgram.t): (resident, ServerMessage.t) => {
  let answer = verdict =>
    ServerMessage.Summary({
      version: w2_protocol_version,
      key: sync.key,
      generation: sync.generation,
      verdict,
    });
  if (sync.version != w2_protocol_version) {
    (resident, answer(NeedResync("protocol-version-skew")));
  } else {
    switch (sync.payload) {
    | Full(root, settings, seg) =>
      let prev =
        switch (resident) {
        | Some((k, _, rp)) when String.equal(k, sync.key) => Some(rp)
        | _ => None
        };
      let rp =
        Haz3lcore.ResidentProgram.sync_full(
          ~settings,
          ~generation=sync.generation,
          ~root,
          ~probe_ids=sync.probe_ids,
          seg,
          prev,
        );
      (
        Some((sync.key, settings, rp)),
        answer(SyncOk(Haz3lcore.ResidentProgram.summarize(rp))),
      );
    | Items(changed, roster) =>
      switch (resident) {
      | Some((k, settings, rp)) when String.equal(k, sync.key) =>
        switch (
          Haz3lcore.ResidentProgram.sync_items(
            ~settings,
            ~generation=sync.generation,
            ~probe_ids=sync.probe_ids,
            ~changed,
            ~roster,
            rp,
          )
        ) {
        | Ok(rp') => (
            Some((sync.key, settings, rp')),
            answer(SyncOk(Haz3lcore.ResidentProgram.summarize(rp'))),
          )
        | Error(RosterMismatch) => (
            resident,
            answer(NeedResync("roster-mismatch")),
          )
        | Error(UnknownItem(_)) => (
            resident,
            answer(NeedResync("unknown-item")),
          )
        }
      | _ => (resident, answer(NeedResync("no-resident-program")))
      }
    };
  };
};

/* ===== the per-piece request ===== */

/* the pieces of the last request received, by hash: what the client
   counts on the worker holding */
let held: Stdlib.Hashtbl.t(EvalPieces.hash, EvalPieces.content) =
  Stdlib.Hashtbl.create(256);

type received =
  | Composed(Evaluation.t)
  | Missing(list(EvalPieces.key))
  | Malformed(string);

/* one item composed: its program, the pieces it lacks, or why the
   worker refuses it */
type composition =
  | Program(Language.Exp.t, Language.EvalInfo.t)
  | Lacks(list(EvalPieces.key))
  | Refused(string);

/* [posted]'s programs, from the pieces it carries and those held (a
   Resident item's from the resident slot). a piece whose bytes don't
   hash to its listed hash isn't taken. the pieces it lists are held
   next, whatever it composes to */
let receive = (posted: Posted.t): received => {
  let fresh = Stdlib.Hashtbl.create(16);
  List.iter(
    ~f=
      ((hash, bytes)) =>
        if (Poly.equal(EvalPieces.hash_of(bytes), hash)) {
          switch (EvalPieces.decode(bytes)) {
          | content => Stdlib.Hashtbl.replace(fresh, hash, content)
          | exception _ => ()
          };
        },
    posted.pieces,
  );
  let layouts =
    List.filter_map(
      ~f=
        ((_, v: Posted.value)) =>
          switch (v.program) {
          | Pieces(layout) => Some(layout)
          | Resident(_) => None
          },
      posted.batch,
    );
  let next = Stdlib.Hashtbl.create(Stdlib.Hashtbl.length(held) + 16);
  List.iter(
    ~f=
      layout =>
        List.iter(
          ~f=
            (s: EvalPieces.slot) =>
              switch (
                Stdlib.Hashtbl.find_opt(fresh, s.hash),
                Stdlib.Hashtbl.find_opt(held, s.hash),
              ) {
              | (Some(c), _)
              | (None, Some(c)) => Stdlib.Hashtbl.replace(next, s.hash, c)
              | (None, None) => ()
              },
          EvalPieces.slots(layout),
        ),
    layouts,
  );
  Stdlib.Hashtbl.reset(held);
  Stdlib.Hashtbl.iter(Stdlib.Hashtbl.replace(held), next);
  let piece = Stdlib.Hashtbl.find_opt(held);
  /* residents resolve only once no pieces are missing: a resent
     request would resolve them again */
  let resolve = (key, r): composition =>
    switch (resolve_resident(~key, r)) {
    | Ok((expr, eval_info_map)) => Program(expr, eval_info_map)
    | Error(why) => Refused(why)
    | exception exn => Refused(Stdlib.Printexc.to_string(exn))
    };
  switch (
    List.map(
      ~f=
        ((key, v: Posted.value)) =>
          (
            key,
            v,
            switch (v.program) {
            | Pieces(layout) =>
              switch (EvalPieces.assemble(~piece, layout)) {
              | Ok((expr, eval_info_map)) =>
                Either.First(Program(expr, eval_info_map))
              | Error(keys) => Either.First(Lacks(keys))
              }
            | Resident(r) => Either.Second(r)
            },
          ),
      posted.batch,
    )
  ) {
  | exception (EvalPieces.Malformed(why)) => Malformed(why)
  | assembled =>
    let missing =
      List.concat_map(
        ~f=
          ((_, _, c)) =>
            switch (c) {
            | Either.First(Lacks(keys)) => keys
            | First(Program(_) | Refused(_))
            | Second(_) => []
            },
        assembled,
      );
    if (!List.is_empty(missing)) {
      Missing(missing);
    } else {
      let composed =
        List.map(
          ~f=
            ((key, v, c)) =>
              (
                key,
                v,
                switch (c) {
                | Either.First(c) => c
                | Second(r) => resolve(key, r)
                },
              ),
          assembled,
        );
      Composed({
        request_id: posted.request_id,
        batch:
          List.filter_map(
            ~f=
              ((key, v: Posted.value, c)) =>
                switch (c) {
                | Program(expr, eval_info_map) =>
                  Some((
                    key,
                    Evaluation.{
                      expr,
                      eval_info_map,
                      prev: v.prev,
                      stream: v.stream,
                    },
                  ))
                | Lacks(_)
                | Refused(_) => None
                },
            composed,
          ),
        refused:
          List.filter_map(
            ~f=
              ((key, _, c)) =>
                switch (c) {
                | Refused(why) => Some((key, why))
                | Program(_)
                | Lacks(_) => None
                },
            composed,
          ),
      });
    };
  };
};

let install_message_handler = () => {
  let model = ref(initial_model);

  let rec commit = next_model => {
    let should_schedule_slice =
      switch (next_model.runtime) {
      | Idle => false
      | Planning
      | Starting
      | Running(_) => !next_model.slice_already_scheduled
      };
    model :=
      should_schedule_slice
        ? {
          ...next_model,
          slice_already_scheduled: true,
        }
        : next_model;
    if (should_schedule_slice) {
      schedule_async(() => commit(run_scheduled_slice(model^)));
    };
  };

  let on_evaluate = (posted: Posted.t): unit => {
    post_ack(posted.request_id);
    switch (receive(posted)) {
    | Composed(request) =>
      eval_total := Core.Time_ns.Span.zero;
      commit({
        ...model^,
        latest_request: Some(request),
        runtime: Planning,
      });
    | Missing(_) =>
      post_message(Resend({request_id: posted.request_id}));
      commit({
        ...model^,
        latest_request: None,
        runtime: Idle,
      });
    | Malformed(why) =>
      post_message(
        Result({
          request_id: posted.request_id,
          response:
            List.map(
              ~f=
                ((key, _)) =>
                  (
                    key,
                    Error(
                      Language.ProgramResult.UnknownException(
                        "eval request: " ++ why,
                      ),
                    ),
                  ),
              posted.batch,
            ),
          eval_time: Core.Time_ns.Span.zero,
        }),
      );
      commit({
        ...model^,
        latest_request: None,
        runtime: Idle,
      });
    };
  };

  let on_request = (req: Active.request): unit =>
    switch (Active.decode_request(req)) {
    | ClientMessage.Evaluate(posted) => on_evaluate(posted)
    | ClientMessage.Sync(sync) =>
      let (resident, msg) = handle_sync(resident_slot^, sync);
      resident_slot := resident;
      post_message(msg);
    };

  Js_of_ocaml.Worker.set_onmessage(on_request);
};
