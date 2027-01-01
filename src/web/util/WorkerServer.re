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
    /* The editor's foreign store (ForeignStore.snapshot): the program's
       queries read the store, and the worker has none of its own
       (^ticket(1071)). */
    foreign: list((string, Language.Exp.t)),
    /* No pending source edits or reused entries to decorate. */
    store_refresh: bool,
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
    | Coverage(string);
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

/* Requests to a given worker arrive in order. After a successful post
   the two endpoints agree on the latest immutable program, even when a
   newer request cancels its evaluation. Never reuse a previous answer. */
module Active = {
  type program = (int, Language.Exp.t, Language.EvalInfo.t);
  let program = (req: Request.t) =>
    switch (req.batch) {
    | [(_, v)] => Some((req.request_id, v.expr, v.eval_info_map))
    | _ => None
    };
  type request =
    | Full(MarshalEncoding.request)
    | Store(string);
  /* A store refresh often replays every test. Keep one immutable set of
     reports at each endpoint, identified by the result that sent it.
     Compare the actual recorded instances, never just the test ids or
     statuses. The expression, probes and all other fields still travel. */
  type reports = ref(option((int, Language.TestMap.t)));
  let reports = (): reports => ref(None);
  type response =
    | Plain(MarshalEncoding.response)
    | Remember(MarshalEncoding.response)
    | SameTests(int, MarshalEncoding.response);

  let size_response = w =>
    switch (w) {
    | Plain(bytes)
    | Remember(bytes)
    | SameTests(_, bytes) => MarshalEncoding.size_response(bytes)
    };

  let encode_response = (~reports: option(reports)=?, msg: ServerMessage.t) =>
    switch (reports, msg) {
    | (
        Some(cache),
        Result({ response: [(key, Ok((expr, state)))], _ } as result),
      ) =>
      switch (cache^) {
      | Some((base, tests))
          when Language.TestMap.same_instances(tests, state.tests) =>
        let response = [
          (
            key,
            Ok((
              expr,
              {
                ...state,
                tests: Language.TestMap.empty,
              },
            )),
          ),
        ];
        SameTests(
          base,
          MarshalEncoding.encode_response(
            Result({
              ...result,
              response,
            }),
          ),
        );
      | Some(_)
      | None =>
        let bytes = MarshalEncoding.encode_response(msg);
        cache := Some((result.request_id, state.tests));
        Remember(bytes);
      }
    /* A failed or multi-cell result also clears the receiving end. */
    | (Some(cache), Result(_)) =>
      cache := None;
      Plain(MarshalEncoding.encode_response(msg));
    | (None, _)
    | (Some(_), Ack(_) | Stream(_) | Coverage(_)) =>
      Plain(MarshalEncoding.encode_response(msg))
    };

  let decode_response = (~reports: option(reports)=?, w) =>
    switch (w) {
    | Plain(bytes) =>
      let msg = MarshalEncoding.decode_response(bytes);
      switch (msg) {
      | Result(_) => Option.iter(reports, ~f=cache => cache := None)
      | Ack(_)
      | Stream(_)
      | Coverage(_) => ()
      };
      msg;
    | Remember(bytes)
    | SameTests(_, bytes) =>
      switch (reports, MarshalEncoding.decode_response(bytes)) {
      | (
          Some(cache),
          Result({ response: [(key, Ok((expr, state)))], _ } as result) as msg,
        ) =>
        switch (w, cache^) {
        | (Remember(_), _) =>
          cache := Some((result.request_id, state.tests));
          msg;
        | (SameTests(base, _), Some((id, tests))) when Int.equal(base, id) =>
          ServerMessage.Result({
            ...result,
            response: [
              (
                key,
                Ok((
                  expr,
                  {
                    ...state,
                    tests,
                  },
                )),
              ),
            ],
          })
        | (SameTests(_, _) | Plain(_), _) =>
          invalid_arg("worker test report base mismatch")
        }
      | _ =>
        invalid_arg("worker test reports require a single result and a cache")
      }
    };

  let size_request = w =>
    switch (w) {
    | Full(bytes) => MarshalEncoding.size_request(bytes)
    | Store(bytes) => Core.Byte_units.of_bytes_int(String.length(bytes))
    };
  let encode_request = (~previous=?, msg: ClientMessage.t) =>
    switch (previous, msg) {
    | (
        Some((base, expr, info)),
        Evaluate({ request_id, batch: [(key, v)] }),
      )
        when
          v.store_refresh
          && phys_equal(v.prev, Language.IncrEval.empty)
          && phys_equal(v.expr, expr)
          && phys_equal(v.eval_info_map, info) =>
      Store(Marshal.to_string((base, request_id, key, v.foreign), []))
    | _ => Full(MarshalEncoding.encode_request(msg))
    };
  let decode_request = (~previous=?, w): ClientMessage.t =>
    switch (w) {
    | Full(bytes) => MarshalEncoding.decode_request(bytes)
    | Store(bytes) =>
      let (base, request_id, key, foreign) = Marshal.from_string(bytes, 0);
      switch (previous) {
      | Some((id, expr, eval_info_map)) when id == base =>
        Evaluate({
          request_id,
          batch: [
            (
              key,
              {
                expr,
                eval_info_map,
                prev: Language.IncrEval.empty,
                foreign,
                store_refresh: true,
              },
            ),
          ],
        })
      | _ => failwith("worker refresh without its program")
      };
    };
};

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
  let Request.{ expr, eval_info_map, prev, foreign, _ } = req_value;
  Language.ForeignStore.replace_all(foreign);
  /* (#2873 bug 7) each evaluation of the program its own store */
  Language.BuiltinsAct.reset();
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
  progress: ServerMessage.stream_update => ServerMessage.stream_update,
  store_refresh: bool,
  reads_at_start: int,
  last_progress: Core.Time_ns.t,
};

type runtime =
  | Idle
  | Starting
  | Running(running);

type model = {
  latest_request: option(Request.t),
  refresh_cache: Language.EvaluatorState.incr_eval,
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
  refresh_cache: Language.IncrEval.empty,
  runtime: Idle,
  slice_already_scheduled: false,
};

/* Worker execution model (two phases per request):
 * 1. Instant `Ack` — liveness only.
 * 2. Eval slices — `Stream` updates, then `Result`.
 * A newer request replaces `latest_request`; the next slice abandons stale work. */

/* Incremental reuse pays for itself only past a certain program size:
   every node evaluated in its place runs a reuse check, which for a
   demo-sized program (a few hundred statics entries) cost 2-3x the
   evaluation itself. Below the threshold, evaluate from scratch.
   (Measured 2026-09-08 on the graph livelit slide: 2.0s -> see the
   commit message. A walk of the program that found what to reuse
   beforehand was part of that cost, and has gone since.) */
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
  let Request.{ expr, eval_info_map, prev, foreign, _ } = req_value;
  /* the worker's store becomes the editor's copy, before the run */
  Language.ForeignStore.replace_all(foreign);
  /* (#2873 bug 7) each evaluation of the program its own store */
  Language.BuiltinsAct.reset();
  switch (
    Language.Evaluator.start_yielding_evaluation(
      ~retain_descendants=
        !req_value.store_refresh || prev.steps >= incremental_min_prev_steps,
      ~prev=wants_incremental(req_value) ? prev : Language.IncrEval.empty,
      ~eval_info=eval_info_map,
      ~env=Language.Builtins.env_init,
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

let sent_reports = Active.reports();
let post_batch_result = (model, request_id, completed) =>
  if (is_latest(model, request_id)) {
    let reports =
      Language.IncrEval.is_empty(model.refresh_cache)
        ? None : Some(sent_reports);
    if (Option.is_none(reports)) {
      sent_reports := None;
    };
    Js_of_ocaml.Worker.post_message(
      Active.encode_response(
        ~reports?,
        ServerMessage.Result({
          request_id,
          response: List.rev(completed),
          eval_time: eval_total^,
        }),
      ),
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

/* An unchanged program has no pending source decorations and a foreign
   write starts without a cache from the editor. Publish the current observations at
   the root: the same StreamCollector runs here instead of in the editor,
   without transferring closures and reuse metadata after each slice.
   Keep test and probe observations in the final result too. */
let progress_for = (request: Request.value) => {
  let id = Language.Exp.rep_id(request.expr);
  if (!request.store_refresh
      || !Language.IncrEval.is_empty(request.prev)
      || Id.equal(id, Id.invalid)) {
    Fn.id;
  } else {
    let accumulated = ref(Language.IncrEval.empty_outbox);
    update => {
      accumulated := Language.IncrEval.merge_outbox(update, accumulated^);
      let state =
        Language.StreamCollector.collect_stream_state(
          accumulated^,
          request.expr,
        );
      Language.IncrEval.set_outbox_current(
        ~id,
        ~state={
          ...state,
          incr_eval: Language.IncrEval.empty,
        },
        Language.IncrEval.empty_outbox,
      );
    };
  };
};

let flush_stream_update = (model, running: running, evaluation) => {
  let update = Language.Evaluator.drain_streaming_outbox(evaluation);
  if (!Language.IncrEval.outbox_is_empty(update)) {
    post_stream_update(
      model,
      running.request_id,
      running.key,
      running.progress(update),
    );
  };
};

/* ACK must be cheap: the client treats missing ACK as a dead worker and will
 * terminate/respawn. */
let post_ack = (request: Request.t) =>
  post_message(ServerMessage.Ack({ request_id: request.request_id }));

/* Yield to the worker event loop so a newer request can cancel this
   evaluation. Chaining zero-delay timers adds the browser's nested timer
   delay to every slice. A port message is a task too, without that delay.
   commit keeps at most one slice outstanding. */
let schedule_async = {
  let schedule =
    lazy(
      Js.Unsafe.pure_js_expr(
        {|(function () {
      if (typeof MessageChannel !== "function")
        return function (resume) { setTimeout(resume, 0); };
      var channel = new MessageChannel();
      return function (resume) {
        channel.port1.onmessage = function () {
          channel.port1.onmessage = null;
          resume();
        };
        channel.port2.postMessage(null);
      };
    })()|},
      )
    );
  callback =>
    ignore(
      Js.Unsafe.fun_call(
        Lazy.force(schedule),
        [|Js.Unsafe.inject(Js.wrap_callback(callback))|],
      ): Js.Unsafe.any,
    );
};

/* A foreign write invalidates query answers. A cheap rerun can build a
   megabyte-scale cache of closures even when the displayed result is tiny.
   On a store-only rerun, let the next source edit start cold for such
   programs. Keep the cache for expensive evaluations and source edits. */
let result_state = (~store_refresh, state: Language.EvaluatorState.t) => {
  let state = Language.EvaluatorState.clear_transient(state);
  if (store_refresh && state.incr_eval.steps < incremental_min_prev_steps) {
    {
      ...state,
      incr_eval: Language.IncrEval.empty,
    };
  } else {
    state;
  };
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
    /* Only a compact request can inherit a completed cache. Keep the
       original request for progress and result serialization below. */
    let input: Request.value =
      Language.IncrEval.is_empty(model.refresh_cache)
        ? req_value
        : {
          ...req_value,
          prev: model.refresh_cache,
        };
    let reads_at_start = Language.ForeignStore.read_count();
    switch (timed_eval(() => start_evaluation(input))) {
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
            progress: progress_for(req_value),
            store_refresh:
              req_value.store_refresh
              && Language.IncrEval.is_empty(req_value.prev),
            reads_at_start,
            last_progress: Core.Time_ns.now(),
          }),
      };
      model;
    };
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
        Language.Evaluator.run_yielding_slice(
          ~step_budget=slice_step_budget,
          running.evaluation,
        )
      )
    ) {
    | exception exn =>
      finish_current_item(model, running, error_response(exn))
    | EvaluationCompleted((result, state)) =>
      /* The final Result carries the complete state and immediately
         replaces any stream in EvalResult. Send a partial update only
         if other items still have to run before we can post Result. */
      if (!List.is_empty(running.remaining)) {
        flush_stream_update(model, running, running.evaluation);
      };
      /* Retain at most one completed cache, only for a single cell
         that actually queried the store. Never keep a partial run. */
      let refresh_cache =
        switch (running.remaining, running.completed) {
        | ([], [])
            when running.reads_at_start != Language.ForeignStore.read_count() =>
          state.incr_eval
        | _ => Language.IncrEval.empty
        };
      let model = {
        ...model,
        refresh_cache,
      };
      finish_current_item(
        model,
        running,
        Ok((
          result,
          result_state(~store_refresh=running.store_refresh, state),
        )),
      );
    | EvaluationYielded(evaluation) =>
      /* Yield for cancellation every slice. A slice is often much shorter
         than a frame. Accumulate its observations in the evaluator outbox
         until there is useful visual progress to publish. */
      let now = Core.Time_ns.now();
      let elapsed = Core.Time_ns.diff(now, running.last_progress);
      let at_limit =
        Language.Evaluator.yielding_step_count(evaluation) >= total_step_limit;
      let running =
        if (at_limit
            || Float.(
                 Core.Time_ns.Span.to_ms(elapsed) >= 100.
                 || Core.Time_ns.Span.to_ms(elapsed) < 0.
               )) {
          flush_stream_update(model, running, evaluation);
          {
            ...running,
            last_progress: now,
          };
        } else {
          running;
        };
      if (at_limit) {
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

let install_message_handler = () => {
  let model = ref(initial_model);

  let rec commit = next_model => {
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
      schedule_async(() => commit(run_scheduled_slice(model^)));
    };
  };

  let on_request = (req: Active.request): unit => {
    let previous = Option.bind(model^.latest_request, ~f=Active.program);
    let ClientMessage.Evaluate(request) =
      Active.decode_request(~previous?, req);
    post_ack(request);
    eval_total := Core.Time_ns.Span.zero;
    commit({
      ...model^,
      latest_request: Some(request),
      /* Store was checked against the last request ID by decode_request.
         A source edit or batch always breaks the chain, even mid-slice. */
      refresh_cache:
        switch (req) {
        | Store(_) => model^.refresh_cache
        | Full(_) =>
          sent_reports := None;
          Language.IncrEval.empty;
        },
      runtime: Starting,
    });
  };

  Js_of_ocaml.Worker.set_onmessage(on_request);
};
