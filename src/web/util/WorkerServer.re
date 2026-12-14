open Util;
module Js = Js_of_ocaml.Js;

[@deriving (show, sexp, yojson)]
type key = string;

module Request = {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    /* The document (slide, tutorial or exercise) the request is for. Keys
       are positions within a document, so Held keeps a cache per document
       and key. Empty for a caller with only one document. */
    [@sexp.default ""] [@yojson.default ""]
    doc: string,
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
    | Coverage(string);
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

let evaluate_sync =
    (~prev: Language.EvaluatorState.incr_eval, req_value: Request.value)
    : Response.value => {
  let Request.{expr, eval_info_map, _} = req_value;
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

/* The best incremental cache known for each document and key: its last
   finished run's cache plus every entry a later run has computed since (so a
   superseded run's progress carries into the next run, and a finished run
   replaces it all). The key's next request evaluates against it; responses
   leave it out. Every entry is checked again before reuse, so a merged entry
   can cost reuse but never give a wrong result.
   At most max_keys caches are held: when a new key would pass the bound, the
   least recently stored other documents are dropped whole until there is
   room. The document being evaluated is never dropped, so its own run never
   wipes the keys it already stored. */
module Held = {
  let max_keys = 32;
  let table:
    Stdlib.Hashtbl.t((string, key), Language.EvaluatorState.incr_eval) =
    Stdlib.Hashtbl.create(8);
  /* When each document last stored a cache, by a counter. */
  let clock = ref(0);
  let last_used: Stdlib.Hashtbl.t(string, int) = Stdlib.Hashtbl.create(8);

  let clear = () => {
    Stdlib.Hashtbl.reset(table);
    Stdlib.Hashtbl.reset(last_used);
    clock := 0;
  };

  let find = (~doc: string, key: key): Language.EvaluatorState.incr_eval =>
    Stdlib.Hashtbl.find_opt(table, (doc, key))
    |> Option.value(~default=Language.IncrEval.empty);

  /* The held document other than [doc] that least recently stored a cache. */
  let least_recent_other = (~doc: string): option(string) =>
    Stdlib.Hashtbl.fold(
      ((d, _), _, oldest) =>
        if (String.equal(d, doc)) {
          oldest;
        } else {
          let stamp =
            Stdlib.Hashtbl.find_opt(last_used, d) |> Option.value(~default=0);
          switch (oldest) {
          | Some((_, oldest_stamp)) when oldest_stamp <= stamp => oldest
          | Some(_)
          | None => Some((d, stamp))
          };
        },
      table,
      None,
    )
    |> Option.map(~f=fst);

  let drop_document = (d: string) => {
    Stdlib.Hashtbl.filter_map_inplace(
      ((d', _), cache) => String.equal(d', d) ? None : Some(cache),
      table,
    );
    Stdlib.Hashtbl.remove(last_used, d);
  };

  let rec make_room = (~doc: string, key: key) =>
    if (Stdlib.Hashtbl.length(table) >= max_keys
        && !Stdlib.Hashtbl.mem(table, (doc, key))) {
      switch (least_recent_other(~doc)) {
      | None => ()
      | Some(d) =>
        drop_document(d);
        make_room(~doc, key);
      };
    };

  let set = (~doc: string, key: key, cache: Language.EvaluatorState.incr_eval) => {
    make_room(~doc, key);
    Stdlib.Hashtbl.replace(table, (doc, key), cache);
    clock := clock^ + 1;
    Stdlib.Hashtbl.replace(last_used, doc, clock^);
  };

  /* Adds the entries a running evaluation has computed so far. [steps] is
     that evaluation's work so far, so the cost gate (wants_incremental) sees
     an expensive run that never finished. */
  let add_stream =
      (
        ~doc: string,
        key: key,
        ~steps: int,
        stream: Language.EvaluatorState.incr_eval,
      ) =>
    if (!Language.IncrEval.is_empty(stream)) {
      let held = find(~doc, key);
      set(
        ~doc,
        key,
        {
          ...Language.IncrEval.add_stream(stream, held),
          steps: max(held.steps, steps),
        },
      );
    };

  /* Keeps a finished run's cache and returns the response without it. */
  let keep =
      (~doc: string, key: key, response: Response.value): Response.value =>
    switch (response) {
    | Ok((result, state)) =>
      set(~doc, key, state.incr_eval);
      Ok((
        result,
        {
          ...state,
          incr_eval: Language.IncrEval.empty,
        },
      ));
    | Error(_) =>
      Stdlib.Hashtbl.remove(table, (doc, key));
      response;
    };
};

type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);

type running = {
  request_id: int,
  key,
  doc: string,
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

let wants_incremental =
    (~prev: Language.EvaluatorState.incr_eval, req_value: Request.value): bool =>
  Util.Id.Map.length(req_value.eval_info_map.statics)
  >= incremental_min_statics
  || prev.steps >= incremental_min_prev_steps;

/* the reuse plan computed for a batch item, handed to its evaluation so
   the pre-pass runs once per request (keyed by the item's expr identity:
   the plan and the evaluation see the same decoded request) */
let planned_reuse:
  ref(
    list((Language.Exp.t, Language.IncrEval.t(Language.EvaluatorState.t))),
  ) =
  ref([]);

let predict_reuse_for_request =
    (
      ~prev: Language.EvaluatorState.incr_eval,
      (key, req_value): (key, Request.value),
    ) => {
  let Request.{expr, eval_info_map, _} = req_value;
  let stream =
    if (!wants_incremental(~prev, req_value)) {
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

let start_evaluation =
    (~prev: Language.EvaluatorState.incr_eval, req_value: Request.value)
    : evaluation_start => {
  let Request.{expr, eval_info_map, _} = req_value;
  let planned = take_planned_reuse(expr);
  switch (
    Language.Evaluator.start_yielding_evaluation(
      ~prev=
        wants_incremental(~prev, req_value) ? prev : Language.IncrEval.empty,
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

let flush_stream_update = (model, request_id, ~doc, key, evaluation) => {
  let update = Language.Evaluator.drain_streaming_outbox(evaluation);
  Held.add_stream(
    ~doc,
    key,
    ~steps=Language.Evaluator.yielding_step_count(evaluation),
    update.completed,
  );
  post_stream_update(model, request_id, key, update);
};

/* ACK must be cheap: the client treats missing ACK as a dead worker and will
 * terminate/respawn. ReusePass belongs in `ReusePlan`, not here. */
let post_ack = (request: Request.t) =>
  post_message(ServerMessage.Ack({request_id: request.request_id}));

let post_reuse_plan = (model, request: Request.t) =>
  if (is_latest(model, request.request_id)) {
    post_message(
      ServerMessage.ReusePlan({
        request_id: request.request_id,
        initial:
          List.map(
            ~f=
              ((key, req_value) as item) => {
                let Request.{doc, _} = req_value;
                predict_reuse_for_request(~prev=Held.find(~doc, key), item);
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
    let Request.{doc, _} = req_value;
    let prev = Held.find(~doc, key);
    switch (timed_eval(() => start_evaluation(~prev, req_value))) {
    | CompletedImmediately(response) =>
      evaluate_next_batch_item(
        model,
        request_id,
        [(key, Held.keep(~doc, key, response)), ...completed],
        remaining,
      )
    | Yielding(evaluation) =>
      let model = {
        ...model,
        runtime:
          Running({
            request_id,
            key,
            doc,
            remaining,
            completed,
            evaluation,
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
  | Some({request_id, batch}) =>
    evaluate_next_batch_item(model, request_id, [], batch)
  }
and finish_current_item = (model, running, response) =>
  evaluate_next_batch_item(
    model,
    running.request_id,
    [
      (running.key, Held.keep(~doc=running.doc, running.key, response)),
      ...running.completed,
    ],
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
        ~doc=running.doc,
        running.key,
        running.evaluation,
      );
      finish_current_item(model, running, Ok(value));
    | EvaluationYielded(evaluation) =>
      flush_stream_update(
        model,
        running.request_id,
        ~doc=running.doc,
        running.key,
        evaluation,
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

  let on_request = (req: Active.request): unit => {
    let ClientMessage.Evaluate(request) = Active.decode_request(req);
    post_ack(request);
    eval_total := Core.Time_ns.Span.zero;
    commit({
      ...model^,
      latest_request: Some(request),
      runtime: Planning,
    });
  };

  Js_of_ocaml.Worker.set_onmessage(on_request);
};
