open Util;
module Js = Js_of_ocaml.Js;

[@deriving (show, sexp, yojson)]
type key = string;

module Request = WorkerProgram;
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
  [@deriving sexp]
  type t =
    | Evaluate(Request.posted)
    | Cancel({
        request_id: int,
        keep: bool,
      });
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
    value_answer: option(Haz3lcore.PageReply.t),
    request_id: int,
    response: Response.t,
    reuse: Request.reuse,
    /* Time the worker spent inside the evaluator for this batch, so the
     * Evaluation panel can separate evaluation from the queue + parsing and
     * type checking + result serialization + transfer that the client's round
     * trip also covers.
     * A TimeUtil.span rather than a Core one so the derived converters resolve;
     * see TimeUtil. */
    eval_time: TimeUtil.span,
  };

  [@deriving (show, sexp, yojson)]
  type t =
    | NeedFull(ack)
    | Ack(ack)
    | Checking(ack)
    | Checked({
        key: string,
        request_id: int,
        reply: option(Haz3lcore.PageReply.t),
      })
    | Stream(stream)
    | Result(result)
    /* The worker's coverage counters so far, after each Result; see
     * CoverageHook. */
    | Coverage(string);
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

let evaluate_sync = (req_value: Request.prepared): Response.value => {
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
  | WaitingForLoad
  | Starting(Request.t)
  | Running(running);

type model = {
  copies: Request.copies,
  answers: list((int, Haz3lcore.PageReply.t)),
  walk:
    option((Request.input(Haz3lcore.Segment.t), Haz3lcore.CachedStatics.t)),
  revision: int,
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
  copies: Request.empty,
  walk: None,
  answers: [],
  revision: 0,
  runtime: Idle,
  slice_already_scheduled: false,
};

/* Worker execution model (two phases per request):
 * 1. Instant `Ack` — liveness only.
 * 2. Each cell announces Checking and Checked around preparation.
 *    Eval slices — `Stream` updates, then `Result`.
 * Each message replaces the pending or running batch. A queued slice
 * reads the current runtime, never the one that scheduled it. */

/* Incremental reuse pays for itself only past a certain program size:
   every node evaluated in its place runs a reuse check, which for a
   demo-sized program (a few hundred statics entries) cost 2-3x the
   evaluation itself. Below the threshold, evaluate from scratch.
   (Measured 2026-09-08 on the graph livelit slide: 2.0s -> see the
   commit message. A walk of the program that found what to reuse
   beforehand was part of that cost, and has gone since.) */
let incremental_min_statics = 2500;

let incremental_min_prev_steps = 100_000;

let wants_incremental = (req_value: Request.prepared): bool =>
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

let start_prepared = (req_value: Request.prepared): evaluation_start => {
  let Request.{ expr, eval_info_map, prev } = req_value;
  switch (
    timed_eval(() =>
      Language.Evaluator.start_yielding_evaluation(
        ~prev=wants_incremental(req_value) ? prev : Language.IncrEval.empty,
        ~eval_info=eval_info_map,
        ~env=Language.Builtins.env_init,
        expr,
      )
    )
  ) {
  | exception exn => CompletedImmediately(error_response(exn))
  | evaluation => Yielding(evaluation)
  };
};

let start_evaluation = value => start_prepared(Request.prepare(value));

/* All worker→client messages cross postMessage in the Active encoding
 * (see ENCODING above): posting the live value graph overflows Chrome's
 * structured clone on deep results (#2368). */
let post_message = (msg: ServerMessage.t): unit =>
  Js_of_ocaml.Worker.post_message(Active.encode_response(msg));

let post_batch_result = (~value_answer, copies, request_id, completed) => {
  let (response, reuse) = Request.difference(copies, List.rev(completed));
  post_message(
    ServerMessage.Result({
      value_answer,
      request_id,
      response,
      reuse,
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
      request_id,
      key,
      update: Language.IncrEval.outbox(Language.EvaluatorState.t),
    ) =>
  if (!Language.IncrEval.outbox_is_empty(update)) {
    post_message(
      ServerMessage.Stream({
        request_id,
        key,
        update,
      }),
    );
  };

let flush_stream_update = ({ request_id, key, evaluation, _ }) =>
  post_stream_update(
    request_id,
    key,
    Language.Evaluator.drain_streaming_outbox(evaluation),
  );

let stream_if_due = (running): running => {
  let now = JsUtil.precise_timestamp();
  if (Float.(now < running.unposted.due)) {
    running;
  } else {
    List.iter(running.unposted.finished, ~f=((key, update)) =>
      post_stream_update(running.request_id, key, update)
    );
    flush_stream_update(running);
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

/* The same walk answers an ordinary request and a change of site while
   its value is still running. Neither path needs to reconstruct a context. */
let answer =
    (
      model,
      request_id,
      value: Request.value,
      question: Haz3lcore.PageReply.question,
      walk,
    ) => {
  let base =
    List.find(model.answers, ~f=((id, _)) =>
      Option.equal(Int.equal, Some(id), question.previous)
    );
  let full =
    Haz3lcore.PageReply.answer(
      ~base=?Option.map(base, ~f=snd),
      ~include_forms=Option.is_none(question.previous),
      {
        ...question,
        check_only: Request.checks_only(value.Request.input),
      },
      walk,
    );
  let reply =
    Option.value_map(base, ~default=full, ~f=b =>
      Haz3lcore.PageReply.difference(b, full)
    );
  (
    {
      ...model,
      walk: Some((value.input, walk)),
      answers: [(request_id, full), ...Option.to_list(base)],
    },
    reply,
  );
};
let rec evaluate_next_batch_item =
        (model, request_id, unposted, completed, remaining) =>
  switch (remaining) {
  | [] =>
    let model = {
      ...model,
      runtime: Idle,
    };
    /* The page uses incremental entries only for the debug overlay. Keep
       the real cache here. The page selects it by identity of the summary
       returned with this Result, via Request.finished on both sides. */
    let visible =
      switch (model.walk) {
      | Some(({ question: Some(q), _ }, _))
          when
            !q.show_incremental_deco
            && List.Assoc.mem(model.answers, request_id, ~equal=Int.equal) =>
        List.map(completed, ~f=((key, result)) =>
          (
            key,
            Result.map(result, ~f=((exp, state: Language.EvaluatorState.t)) =>
              (
                exp,
                {
                  ...state,
                  incr_eval: {
                    ...Language.IncrEval.empty,
                    steps: state.incr_eval.steps,
                  },
                },
              )
            ),
          )
        )
      | _ => completed
      };
    /* The read-only value used to run Statics.mk on the page at the end
       of every edit. It has the dynamic context and the value itself as
       its term (the editor used to stitch it in place of parsed syntax). */
    let value_answer =
      switch (model.walk, completed) {
      | (
          Some(({ settings, question: Some(_), _ }, _)),
          [(_, Ok((exp, _)))],
        )
          when List.Assoc.mem(model.answers, request_id, ~equal=Int.equal) =>
        let checked =
          Haz3lcore.CachedStatics.init_from_term(
            ~settings={
              ...settings,
              assist: false,
            },
            ~is_dynamic_term=true,
            exp,
          );
        Some(
          Haz3lcore.PageReply.answer(Haz3lcore.PageReply.display, checked),
        );
      | _ => None
      };
    post_batch_result(~value_answer, model.copies, request_id, visible);
    {
      ...model,
      copies: Request.finished(model.copies, request_id, completed),
    };
  | [(key, req_value), ...remaining] =>
    /* While this cell parses and checks, even a new request's Ack
       must wait. Always end this phase, including on a cell error. */
    post_message(Checking({ request_id: request_id }));
    let prepare = () =>
      switch (req_value.Request.input.question) {
      | None => (model, None, Some(Request.prepare(req_value)))
      | Some(question) =>
        let walk =
          switch (model.walk) {
          | Some((input, last))
              when Request.same_input(input, req_value.input) => last
          | Some((_, last)) => Request.check_program(~last, req_value)
          | None =>
            Request.check_program(
              ~last=Haz3lcore.CachedStatics.empty,
              req_value,
            )
          };
        let (next, reply) =
          answer(model, request_id, req_value, question, walk);
        let input =
          Request.checks_only(req_value.input)
            ? None
            : Some(
                Request.of_statics(
                  ~prev=req_value.prev,
                  ~pinned=req_value.input.pinned,
                  walk,
                ),
              );
        (next, Some(reply), input);
      };
    let prepared =
      try(Ok(prepare())) {
      | exn => Error(exn)
      };
    let (model, reply) =
      switch (prepared) {
      | Ok((next, reply, _)) => (next, reply)
      | Error(_) => (model, None)
      };
    post_message(
      Checked({
        key,
        request_id,
        reply,
      }),
    );
    if (Option.is_some(reply) && Request.checks_only(req_value.input)) {
      evaluate_next_batch_item(
        model,
        request_id,
        unposted,
        completed,
        remaining,
      );
    } else {
      switch (
        switch (prepared) {
        | Error(exn) => raise(exn)
        | Ok((_, _, Some(value))) => start_prepared(value)
        | Ok((_, _, None)) => assert(false)
        }
      ) {
      | exception exn =>
        /* A preparation failure belongs to this cell. Keep its siblings running. */
        evaluate_next_batch_item(
          model,
          request_id,
          unposted,
          [(key, error_response(exn)), ...completed],
          remaining,
        )
      | CompletedImmediately(response) =>
        evaluate_next_batch_item(
          model,
          request_id,
          unposted,
          [(key, response), ...completed],
          remaining,
        )
      | Yielding(evaluation) =>
        /* Count from the first evaluation. A long type check before it
           must not cause another page render for a short evaluation. */
        let unposted =
          List.is_empty(completed)
            ? {
              ...unposted,
              due: JsUtil.precise_timestamp() +. first_stream_ms,
            }
            : unposted;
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
      };
    };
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
      flush_stream_update(running);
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
and run_scheduled_slice = (~step_limit, model) => {
  let model = {
    ...model,
    slice_already_scheduled: false,
  };
  switch (model.runtime) {
  | Idle
  | WaitingForLoad => model
  | Starting({ request_id, batch }) =>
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
      /* Drop transient eval-only data (probe enter-data can hold large arg
       * values) before serializing over postMessage, matching evaluate_sync. */
      finish_current_item(
        model,
        running,
        Ok((result, Language.EvaluatorState.clear_transient(state))),
      )
    | EvaluationYielded(evaluation) =>
      let running =
        stream_if_due({
          ...running,
          evaluation,
        });
      if (Language.Evaluator.yielding_step_count(evaluation) >= step_limit) {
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

let install_message_handler = (~step_limit=total_step_limit, ~on_walk=?, ()) => {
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

  let commit = (next_model: model) => {
    /* The retention test tags each installed cache without taking a
       reference to the model or making it part of a message. */
    if (!phys_equal(next_model.walk, model^.walk)) {
      switch (on_walk, next_model.walk) {
      | (Some(mark), Some((_, st))) => Option.iter(st.definitions, ~f=mark)
      | _ => ()
      };
    };
    let should_schedule_slice =
      switch (next_model.runtime) {
      | Idle
      | WaitingForLoad => false
      | Starting(_)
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
      commit(run_scheduled_slice(~step_limit, current));
    });

  let evaluate = (posted: Request.posted) => {
    let request_id = posted.request_id;
    if (request_id < model^.revision) {
      post_message(NeedFull({ request_id: request_id }));
    } else {
      switch (Request.receive(model^.copies, posted)) {
      | None =>
        /* Even a missed edit overtakes the old evaluation. Remember
           the new number so late deltas cannot restart an older batch.
           A duplicate of the current edit leaves its run alone. */
        if (request_id > model^.revision) {
          commit({
            ...model^,
            revision: request_id,
            runtime: WaitingForLoad,
          });
        };
        post_message(NeedFull({ request_id: request_id }));
      | Some((copies, request)) =>
        post_ack(request);
        /* A duplicate repaired in full already has its evaluation. */
        let repairing =
          switch (model^.runtime) {
          | WaitingForLoad => true
          | Idle
          | Starting(_)
          | Running(_) => false
          };
        if (request_id > model^.revision || repairing) {
          let current = {
            ...model^,
            revision: request_id,
            copies,
          };
          switch (current.runtime, current.walk, request.batch) {
          | (
              Running(run),
              Some((input, walk)),
              [
                (
                  key,
                  { input: { question: Some(question), _ }, _ } as value,
                ),
              ],
            )
              when
                String.equal(key, run.key)
                && List.Assoc.mem(
                     current.answers,
                     run.request_id,
                     ~equal=Int.equal,
                   )
                && Request.same_input(input, value.input) =>
            /* The slice is already queued. Retarget the response, preserving
               the trampoline, its step count, stream and evaluation clock. */
            post_message(Checking({ request_id: request_id }));
            switch (answer(current, request_id, value, question, walk)) {
            | (next, reply) =>
              post_message(
                Checked({
                  request_id,
                  key,
                  reply: Some(reply),
                }),
              );
              commit({
                ...next,
                runtime:
                  Running({
                    ...run,
                    request_id,
                  }),
              });
            | exception exn =>
              post_message(
                Checked({
                  request_id,
                  key,
                  reply: None,
                }),
              );
              post_batch_result(
                ~value_answer=None,
                current.copies,
                request_id,
                [(key, error_response(exn))],
              );
              commit({
                ...current,
                runtime: Idle,
              });
            };
          | _ =>
            eval_total := Core.Time_ns.Span.zero;
            commit({
              ...current,
              runtime: Starting(request),
            });
          };
        };
      };
    };
  };

  Js_of_ocaml.Worker.set_onmessage(req =>
    switch (Active.decode_request(req)) {
    | Evaluate(posted) => evaluate(posted)
    | Cancel({ request_id, keep }) =>
      /* A queued slice will see Idle, or the next request. An undo
         within the same editor keeps the last source and caches. */
      if (request_id > model^.revision) {
        commit({
          ...model^,
          runtime: Idle,
          revision: request_id,
          walk: keep ? model^.walk : None,
          answers: keep ? model^.answers : [],
          copies: keep ? model^.copies : Request.empty,
        });
      }
    }
  );
};
