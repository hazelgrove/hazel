open Util;
module Js = Js_of_ocaml.Js;

[@deriving (show, sexp, yojson)]
type key = string;

module Request = {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Language.EvaluatorState.incr_eval,
  };
  [@deriving (show, sexp, yojson)]
  type batch = list((key, value));
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch,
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

module ClientMessage = {
  [@deriving (show, sexp, yojson)]
  type t =
    | Evaluate(Request.t);
};

module ServerMessage = {
  /* Reuse-pass predictions for immediate UI tinting (frozen vs re-eval). */
  [@deriving (show, sexp, yojson)]
  type reuse_predictions =
    list((key, Language.IncrEval.t(Language.EvaluatorState.t)));

  /* Cache entries completed so far for one batch item. */
  [@deriving (show, sexp, yojson)]
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);

  /* Instant liveness ping — must not do ReusePass or other batch work. */
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};

  /* Predicted reusable cache entries for UI tinting (frozen vs re-eval). */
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

  [@deriving (show, sexp, yojson)]
  type t =
    | Ack(ack)
    | ReusePlan(reuse_plan)
    | Stream(stream)
    | Result(result)
    /* The worker's coverage counters so far, after each Result; see
     * CoverageHook. */
    | Coverage(string)
    /* A malformed request has no trustworthy request_id. */
    | DecodeError(string);
};

/* Candidate encodings for the worker payloads; `Marshal` is active (see
 * `Active`), the rest are benchmarked against it (WorkerMetrics). Strings and
 * `all_of_encoding` are ppx-derived — no hand-maintained name lists. */
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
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
  let size: 'a. 'a => Core.Byte_units.t = x =>
    Core.Byte_units.of_bytes_int(
      Js.Unsafe.fun_call(size_fn, [|Js.Unsafe.inject(x)|]),
    );
  let size_request = (r: request) => size(r);
  let size_response = (r: response) => size(r);
};

/* jsoo Marshal (iterative → depth-safe) to a flat string clone copies without
 * recursing. The active encoding and the #2368 fix.
 *
 * jsoo's `caml_output_val` checks `v !== (v | 0)` to decide whether a JS number
 * needs `CODE_DOUBLE_LITTLE`. Because `-0.0 | 0 === 0` and `-0.0 === 0`, `-0.0`
 * takes the `PREFIX_SMALL_INT` branch and unmarshals as `+0.0`. With the fix
 * below, all finite numbers (including both signed zeros and subnormals) and
 * both infinities round-trip bit-for-bit. NaNs remain NaNs. jsoo 5.9.1's
 * `Int64.float_of_bits` and `Int64.bits_of_float` canonicalize NaN signs and
 * payloads, so those bits can already be lost before encoding.
 *
 * To preserve `-0.0` in every float anywhere in the transferred structures
 * (expressions, patterns, coverage constraints, probe samples, float arrays,
 * etc.) while staying depth-proof (iterative) and leaving the caller's graph
 * unmutated:
 * - Before Marshal, walk OCaml blocks (`Array.isArray`) iteratively and
 *   temporarily replace each `-0.0` field with `[253]` (a 0-field block with
 *   `Obj.double_tag`, which cannot exist in live jsoo values because floats are
 *   unboxed JS numbers).
 * - Restore every patched slot in `finally` even if traversal or Marshal raises.
 * - Prefix the marshaled string with `\001` iff at least one `-0.0` was patched
 *   (OCaml Marshal headers always start with magic byte `0x84`).
 * - On decode, when the `\001` prefix is present, unmarshal from offset 1 and
 *   iteratively restore `[253]` back to `-0.0`; otherwise unmarshal from offset
 *   0 with zero extra work.
 * - jsoo 6.x marshals `Double_array_tag` (tag 254: `float array` and all-float
 *   records) directly as raw doubles via `caml_int64_bits_of_float`, preserving
 *   `-0.0` natively (and coercing `[253]` to `253.0` if patched). Probe once at
 *   module init and skip tag-254 blocks when Marshal already handles them. */
module MarshalNegZero: {
  let neg_zero_prefix: char;
  let to_string: 'a => string;
  let from_string: string => 'a;
} = {
  open Js_of_ocaml;

  let neg_zero_prefix = '\001';

  /* True on toolchains (e.g. jsoo 6.x) where `Marshal` preserves `-0.0` inside
   * `Double_array_tag` (254) blocks natively. */
  let marshal_preserves_double_array_neg_zero: bool = {
    let decoded: array(float) =
      Marshal.from_string(Marshal.to_string([|(-0.0)|], []), 0);
    Int64.equal(Int64.bits_of_float(decoded[0]), Int64.bits_of_float(-0.0));
  };

  let marshal_preserving_neg_zero_js =
    Js.Unsafe.pure_js_expr(
      {|(function (root, marshal_fn, skip_double_array) {
           var sentinel = [253];
           var patches = [], applied = 0;
           try {
             if (root === 0 && 1 / root < 0) {
               return [0, 1, marshal_fn(sentinel)];
             }
             if (
               Array.isArray(root) &&
               !(skip_double_array && typeof root[0] === 'number' && (root[0] & 0xff) === 254)
             ) {
               var seen = new Set();
               var stack = [root];
               seen.add(root);
               while (stack.length) {
                 var arr = stack.pop();
                 for (var i = 1; i < arr.length; i++) {
                   var v = arr[i];
                   if (v === 0 && 1 / v < 0) {
                     // Reserve space before writing. Only undo successful writes.
                     patches.push(arr, i);
                     arr[i] = sentinel;
                     applied = patches.length;
                   } else if (Array.isArray(v) && !seen.has(v)) {
                     seen.add(v);
                     if (
                       !(skip_double_array && typeof v[0] === 'number' && (v[0] & 0xff) === 254)
                     ) {
                       stack.push(v);
                     }
                   }
                 }
               }
             }
             return [0, applied > 0 ? 1 : 0, marshal_fn(root)];
           } finally {
             for (var k = applied - 2; k >= 0; k -= 2) {
               patches[k][patches[k + 1]] = -0;
             }
           }
         })|},
    );

  let restore_neg_zero_js =
    Js.Unsafe.pure_js_expr(
      {|(function (root, skip_double_array) {
           if (
             Array.isArray(root) &&
             root.length === 1 &&
             typeof root[0] === 'number' &&
             (root[0] & 0xff) === 253
           ) {
             return -0;
           }
           if (
             Array.isArray(root) &&
             !(skip_double_array && typeof root[0] === 'number' && (root[0] & 0xff) === 254)
           ) {
             var seen = new Set();
             var stack = [root];
             seen.add(root);
             while (stack.length) {
               var arr = stack.pop();
               for (var i = 1; i < arr.length; i++) {
                 var v = arr[i];
                 if (Array.isArray(v)) {
                   if (
                     v.length === 1 &&
                     typeof v[0] === 'number' &&
                     (v[0] & 0xff) === 253
                   ) {
                     arr[i] = -0;
                   } else if (!seen.has(v)) {
                     seen.add(v);
                     if (
                       !(skip_double_array && typeof v[0] === 'number' && (v[0] & 0xff) === 254)
                     ) {
                       stack.push(v);
                     }
                   }
                 }
               }
             }
           }
           return root;
         })|},
    );

  let marshal_cb =
    Js.wrap_callback((x: Js.Unsafe.any) => Marshal.to_string(x, []));

  let skip_double_array_js = Js.bool(marshal_preserves_double_array_neg_zero);

  let to_string: 'a. 'a => string = v => {
    let (has_neg_zero, bytes): (bool, string) =
      Js.Unsafe.fun_call(
        marshal_preserving_neg_zero_js,
        [|
          Js.Unsafe.inject(v),
          Js.Unsafe.inject(marshal_cb),
          Js.Unsafe.inject(skip_double_array_js),
        |],
      );
    has_neg_zero ? String.of_char(neg_zero_prefix) ++ bytes : bytes;
  };

  let from_string: 'a. string => 'a = w =>
    if (String.length(w) > 0 && Char.equal(w.[0], neg_zero_prefix)) {
      let decoded = Marshal.from_string(w, 1);
      Js.Unsafe.fun_call(
        restore_neg_zero_js,
        [|
          Js.Unsafe.inject(decoded),
          Js.Unsafe.inject(skip_double_array_js),
        |],
      );
    } else {
      Marshal.from_string(w, 0);
    };
};

module MarshalEncoding: ENCODING = {
  type request = string;
  type response = string;
  let encode_request = (req: ClientMessage.t): request =>
    MarshalNegZero.to_string(req);
  let decode_request = (w: request): ClientMessage.t =>
    MarshalNegZero.from_string(w);
  let encode_response = (resp: ServerMessage.t): response =>
    MarshalNegZero.to_string(resp);
  let decode_response = (w: response): ServerMessage.t =>
    MarshalNegZero.from_string(w);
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

let decode_error = (direction, exn) =>
  "Could not decode the evaluation worker "
  ++ direction
  ++ ". The page and worker may be running different versions. Reload the page. "
  ++ Exn.to_string(exn);

let error_response = exn =>
  switch (exn) {
  | Language.EvaluatorError.Exception(reason) =>
    print_endline("EvaluatorError:" ++ Language.EvaluatorError.show(reason));
    Error(Language.ProgramResult.EvaulatorError(reason));
  | exn =>
    print_endline("EXN:" ++ Exn.to_string(exn));
    Error(Language.ProgramResult.UnknownException(Exn.to_string(exn)));
  };

let evaluate_sync = (req_value: Request.value): Response.value => {
  let Request.{ expr, eval_info_map, prev } = req_value;
  switch (
    Language.Evaluator.evaluate(
      ~prev,
      ~eval_info=eval_info_map,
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
  remaining: Request.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
};

type runtime =
  | Idle
  | Planning
  | Starting
  | Running(running);

type model = {
  latest_request: option(Request.t),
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
 * of sliced evaluation in-browser when this was sized. #2793 roughly halved
 * the transitions the same work takes (206,834 to 96,438 on PerfBudgets),
 * so both this limit and slice_step_budget now allow about twice the
 * work they did. The backstop must sit well beyond the 20s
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
 * 2. `ReusePlan` — predicted reusable entries for frozen/re-eval tinting.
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

let wants_incremental = (req_value: Request.value): bool =>
  Util.Id.Map.length(req_value.eval_info_map.statics)
  >= incremental_min_statics
  || req_value.prev.steps >= incremental_min_prev_steps;

/* the reuse plan computed for a batch item, handed to its evaluation so
   the pre-pass runs once per request (keyed by the item's expr identity:
   the plan and the evaluation see the same decoded request) */
let planned_reuse:
  ref(
    list((Language.Exp.t, Language.IncrEval.t(Language.EvaluatorState.t))),
  ) =
  ref([]);

let predict_reuse_for_request = ((key, req_value): (key, Request.value)) => {
  let Request.{ expr, eval_info_map, prev } = req_value;
  let stream =
    if (!wants_incremental(req_value)) {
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
  planned_reuse := [(expr, stream), ...List.take(planned_reuse^, 3)];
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

let timed_eval: 'a. (unit => 'a) => 'a = f => {
  let (span, x) = TimeUtil.timed(f);
  eval_total := Core.Time_ns.Span.(eval_total^ + span);
  x;
};

let start_evaluation = (req_value: Request.value): evaluation_start => {
  let Request.{ expr, eval_info_map, prev } = req_value;
  let planned = take_planned_reuse(expr);
  switch (
    Language.Evaluator.start_yielding_evaluation(
      ~prev=wants_incremental(req_value) ? prev : Language.IncrEval.empty,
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
  | Some({ request_id: latest_request_id, _ }) =>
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
        update,
      }),
    );
  };

let flush_stream_update = (model, request_id, key, evaluation) => {
  let update = Language.Evaluator.drain_streaming_outbox(evaluation);
  post_stream_update(model, request_id, key, update);
};

/* ACK must be cheap: the client treats missing ACK as a dead worker and will
 * terminate/respawn. ReusePass belongs in `ReusePlan`, not here. */
let post_ack = (request: Request.t) =>
  post_message(ServerMessage.Ack({ request_id: request.request_id }));

let post_reuse_plan = (model, request: Request.t) =>
  if (is_latest(model, request.request_id)) {
    post_message(
      ServerMessage.ReusePlan({
        request_id: request.request_id,
        initial: List.map(~f=predict_reuse_for_request, request.batch),
      }),
    );
  };

/* Dom_html.window is unavailable in a worker, so go through the global
 * object for setTimeout. */
let schedule_async = callback =>
  ignore(
    Js.Unsafe.global##setTimeout(Js.wrap_callback(callback), Js.float(0.)),
  );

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
    switch (timed_eval(() => start_evaluation(req_value))) {
    | CompletedImmediately(response) =>
      evaluate_next_batch_item(
        model,
        request_id,
        [(key, response), ...completed],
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
  | Some({ request_id, batch }) =>
    evaluate_next_batch_item(model, request_id, [], batch)
  }
and finish_current_item = (model, running, response) =>
  evaluate_next_batch_item(
    model,
    running.request_id,
    [(running.key, response), ...running.completed],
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

let handle_request = (~on_evaluate, ~post, req: Active.request) =>
  switch (Active.decode_request(req)) {
  /* `exn` is extensible; any decoding failure lacks a trustworthy request_id,
   * so every exception must be reported as DecodeError. */
  | exception exn =>
    post(ServerMessage.DecodeError(decode_error("request", exn)))
  | ClientMessage.Evaluate(request) => on_evaluate(request)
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

  let on_evaluate = request => {
    post_ack(request);
    eval_total := Core.Time_ns.Span.zero;
    commit({
      ...model^,
      latest_request: Some(request),
      runtime: Planning,
    });
  };

  Js_of_ocaml.Worker.set_onmessage(
    handle_request(~on_evaluate, ~post=post_message),
  );
};
