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
  /* Cache entries completed so far for one batch item. */
  [@deriving (show, sexp, yojson)]
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);

  /* Instant liveness ping — must not do batch work. */
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};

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
    | Stream(stream)
    | Result(result)
    /* The worker's coverage counters so far, after each Result; see
     * CoverageHook. */
    | Coverage(string)
    /* The handler is installed. The page can now elaborate for this worker. */
    | Ready(int);
};

/* Candidate encodings for the worker payloads; `Marshal` is active (see
 * `Active`), the rest are benchmarked against it (WorkerMetrics). Strings and
 * `all_of_encoding` are ppx-derived — no hand-maintained name lists. */
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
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

/* Marshal is iterative, so a deep term survives structured clone (#2368).
 * Its bytes cross postMessage in a JS string in both directions. A Wasm
 * OCaml string is a GC array, which structured clone cannot copy. */
module MarshalEncoding: ENCODING = {
  type request = Js.t(Js.js_string);
  type response = Js.t(Js.js_string);
  /* JS Zarith represents small Int/Nat values as OCaml ints. A number
     between the two engines' limits would be marshalled as an immediate
     and truncated on input. Give only those numbers Zarith's BigInt
     representation (_z). All other ints on this wire fit the evaluator,
     and double arrays (including FloatUtil.t) are already portable.

     Only a JS page with a narrower worker needs this. Set.forEach visits
     newly added blocks without recursion. Usually nothing needs replacing.
     Otherwise copy the graph for Marshal, preserving sharing and cycles
     including the previous cache. */
  let for_narrow_worker =
    Js.Unsafe.pure_js_expr(
      {|(function (root, max) {
          var blocks = new Set([root]), replacements = new Map();
          blocks.forEach(function (src) {
            for (var i = 1; i < src.length; i++) {
              var v = src[i];
              if (Array.isArray(v) && v[0] !== 254) blocks.add(v);
              if (typeof v === 'number' && (v > max || v < -max - 1))
                replacements.set(v, BigInt(v));
            }
          });
          if (!replacements.size) return root;
          blocks.forEach(function (src) { replacements.set(src, src.slice()); });
          blocks.forEach(function (src) {
            var dst = replacements.get(src);
            for (var i = 1; i < src.length; i++) {
              var v = src[i];
              if (replacements.has(v)) dst[i] = replacements.get(v);
            }
          });
          return replacements.get(root);
        })|},
    );
  let encode_request = (req: ClientMessage.t): request => {
    let max = Language.SInt.max_value();
    let req =
      max == Int.max_value
        ? req
        : Js.Unsafe.fun_call(
            for_narrow_worker,
            [|Js.Unsafe.inject(req), Js.Unsafe.inject(max)|],
          );
    Js.bytestring(Marshal.to_string(req, []));
  };
  let decode_request = (w: request): ClientMessage.t =>
    Marshal.from_string(Js.to_bytestring(w), 0);
  let encode_response = (resp: ServerMessage.t): response =>
    Js.bytestring(Marshal.to_string(resp, []));
  let decode_response = (w: response): ServerMessage.t =>
    Marshal.from_string(Js.to_bytestring(w), 0);
  let size_request = (w: request) =>
    Core.Byte_units.of_bytes_int(w##.length);
  let size_response = (w: response) =>
    Core.Byte_units.of_bytes_int(w##.length);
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
  | Language.EvaluatorState.StepCountOverflow =>
    Error(Language.ProgramResult.Timeout)
  | Language.EvaluatorError.Exception(reason) =>
    print_endline("EvaluatorError:" ++ Language.EvaluatorError.show(reason));
    Error(Language.ProgramResult.EvaulatorError(reason));
  | exn =>
    print_endline("EXN:" ++ Exn.to_string(exn));
    Error(Language.ProgramResult.UnknownException(Exn.to_string(exn)));
  };

/* Code compiled to Wasm cannot catch its own stack overflow: the engine lets no
 * Wasm handler see it, and it would end the worker, and the page's use of Wasm
 * with it (WorkerClient.fallback). A frame of JS can. js_of_ocaml makes the
 * same exception of it by itself. */
let on_wasm =
  switch (Stdlib.Sys.backend_type) {
  | Other("wasm_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };
let overflows =
  Js.Unsafe.pure_js_expr(
    {|(function (f) {
        try { f(); return false; } catch (e) {
          if (e && /maximum call stack|too much recursion/i.test(e.message))
            return true;
          throw e;
        }
      })|},
  );
let catching_overflow: 'a. (unit => 'a) => 'a = f =>
  if (on_wasm) {
    let result = ref(None);
    let run = Js.wrap_callback(() => result := Some(f()));
    if (Js.to_bool(
          Js.Unsafe.fun_call(overflows, [|Js.Unsafe.inject(run)|]),
        )) {
      raise(Stdlib.Stack_overflow);
    };
    Option.value_exn(result^);
  } else {
    f();
  };

let evaluate_sync = (req_value: Request.value): Response.value => {
  let Request.{ expr, eval_info_map, prev } = req_value;
  switch (
    Language.Evaluator.evaluate(
      ~prev,
      ~eval_info=eval_info_map,
      ~env=Language.Builtins.env_for_evaluator(),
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

/* Each Stream costs the page a recalculation and a render, which took far
 * longer than the evaluation when every slice posted one. So a request's first
 * is due after first_stream_ms, and a shorter evaluation posts only its Result;
 * the next are due stream_gap_ms after the one before. */
let first_stream_ms = 500.;
let stream_gap_ms = 1000.;

/* What a request has yet to stream. */
type unposted = {
  /* from the items that have succeeded; the Result will have it too */
  finished: list((key, ServerMessage.stream_update)),
  /* when it is to be posted, with the running item's */
  due: float,
};

type running = {
  request_id: int,
  key,
  remaining: Request.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
  unposted,
};

type runtime =
  | Idle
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

/* A request is answered in two phases: an `Ack` at once, for liveness only,
   then slices of evaluation, which post `Stream` updates and at the end the
   `Result`. A newer request replaces `latest_request`, and the next slice
   abandons stale work.

   The evaluation reuses the run before only past a certain program size:
   every node evaluated in its place runs a reuse check, which for a
   demo-sized program (a few hundred statics entries) cost 2-3x the
   evaluation itself. Below the threshold it starts from scratch. (Measured
   2026-09-08 on the graph livelit slide: 2.0s -> see the commit message. A
   walk of the program that found what to reuse beforehand was part of that
   cost, and has gone since.) */
let incremental_min_statics = 2500;

let incremental_min_prev_steps = 100_000;

let wants_incremental = (req_value: Request.value): bool =>
  Util.Id.Map.length(req_value.eval_info_map.statics)
  >= incremental_min_statics
  || req_value.prev.steps >= incremental_min_prev_steps;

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
  switch (
    catching_overflow(() =>
      Language.Evaluator.start_yielding_evaluation(
        ~prev=wants_incremental(req_value) ? prev : Language.IncrEval.empty,
        ~eval_info=eval_info_map,
        ~env=Language.Builtins.env_for_evaluator(),
        expr,
      )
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

let flush_stream_update = (model, { request_id, key, evaluation, _ }) =>
  post_stream_update(
    model,
    request_id,
    key,
    Language.Evaluator.drain_streaming_outbox(evaluation),
  );

let stream_if_due = (model, running): running => {
  let now = JsUtil.precise_timestamp();
  if (Float.(now < running.unposted.due)) {
    running;
  } else {
    List.iter(running.unposted.finished, ~f=((key, update)) =>
      post_stream_update(model, running.request_id, key, update)
    );
    flush_stream_update(model, running);
    {
      ...running,
      unposted: {
        finished: [],
        due: now +. stream_gap_ms,
      },
    };
  };
};

/* ACK must be cheap: the client treats missing ACK as a dead worker and will
 * terminate/respawn. */
let post_ack = (request: Request.t) =>
  post_message(ServerMessage.Ack({ request_id: request.request_id }));

let rec evaluate_next_batch_item =
        (model, request_id, unposted, completed, remaining) =>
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
        unposted,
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
            unposted,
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
    evaluate_next_batch_item(
      model,
      request_id,
      {
        finished: [],
        due: JsUtil.precise_timestamp() +. first_stream_ms,
      },
      [],
      batch,
    )
  }
and finish_current_item = (model, running, response) => {
  let unposted =
    switch (response) {
    | Ok(_) => {
        ...running.unposted,
        finished: [
          (
            running.key,
            Language.Evaluator.drain_streaming_outbox(running.evaluation),
          ),
          ...running.unposted.finished,
        ],
      }
    | Error(_) =>
      /* the Result will have nothing of it but the error */
      flush_stream_update(model, running);
      running.unposted;
    };
  evaluate_next_batch_item(
    model,
    running.request_id,
    unposted,
    [(running.key, response), ...running.completed],
    running.remaining,
  );
}
and run_scheduled_slice = model => {
  let model = {
    ...model,
    slice_already_scheduled: false,
  };
  switch (model.runtime) {
  | Idle => model
  | Starting => begin_latest_batch(model)
  | Running(running) when !is_latest(model, running.request_id) =>
    begin_latest_batch(model)
  | Running(running) =>
    switch (
      timed_eval(() =>
        catching_overflow(() =>
          Language.Evaluator.run_yielding_slice(
            ~step_budget=slice_step_budget,
            running.evaluation,
          )
        )
      )
    ) {
    | exception exn =>
      finish_current_item(model, running, error_response(exn))
    | EvaluationCompleted((result, state)) =>
      /* Drop transient eval-only data (probe enter-data can hold large arg
       * values) before serializing over postMessage, matching evaluate_sync. */
      finish_current_item(
        model,
        running,
        Ok((result, Language.EvaluatorState.clear_transient(state))),
      )
    | EvaluationYielded(evaluation) =>
      let running =
        stream_if_due(
          model,
          {
            ...running,
            evaluation,
          },
        );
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
          runtime: Running(running),
        };
        model;
      };
    }
  };
};

let install_message_handler = () => {
  let model = ref(initial_model);

  /* A slice asks for the next one by a message to itself, and so lets requests
   * in between. Not by setTimeout(0): browsers make nested timers wait 4 ms, and
   * a slice can take less than one.
   *
   * A request waits for one slice at most: by the HTML Standard all of these
   * messages come through one queue, in order. In a browser that broke this only
   * time would be lost: a slice reads the model when it runs, so it drops what
   * a later request has overtaken. */
  let channel = Js.Unsafe.new_obj(Js.Unsafe.global##.MessageChannel, [||]);

  let commit = next_model => {
    let should_schedule_slice =
      switch (next_model.runtime) {
      | Idle => false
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
      ignore(channel##.port2##postMessage(0));
    };
  };
  channel##.port1##.onmessage :=
    Js.wrap_callback(_ => {
      /* Clear slice_already_scheduled before running the slice so an uncaught
       * exception cannot leave the worker permanently unable to schedule
       * subsequent requests. */
      let current = {
        ...model^,
        slice_already_scheduled: false,
      };
      model :=
        {
          ...current,
          runtime: Idle,
        };
      commit(run_scheduled_slice(current));
    });

  let on_request = (req: Active.request): unit => {
    let ClientMessage.Evaluate(request) = Active.decode_request(req);
    post_ack(request);
    eval_total := Core.Time_ns.Span.zero;
    commit({
      ...model^,
      latest_request: Some(request),
      runtime: Starting,
    });
  };

  Js_of_ocaml.Worker.set_onmessage(on_request);
  post_message(Ready(Language.SInt.max_value()));
};
