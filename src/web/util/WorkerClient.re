open Js_of_ocaml;
open WorkerServer;

let name = "worker.js"; // Worker file name
/* Warm-worker ack timeout. Must exceed a typical eval slice so a busy
 * but healthy worker is not killed mid-slice before it can ACK. */
let ack_timeout_ms = 5000;
/* After terminate+respawn the browser must fetch/parse worker.js (multi-MB). */
let ack_cold_start_timeout_ms = 15000;
let max_ack_retries = 3;
let eval_timeout_ms = 20000; // Evaluation timeout in ms

type callbacks = {
  on_result:
    (~final_streams: list((key, ServerMessage.stream_update)), Response.t) =>
    unit,
  on_timeout: Request.batch => unit,
  on_ack: ServerMessage.reuse_predictions => unit,
  on_stream: (key, ServerMessage.stream_update) => unit,
};

type latest = {
  request: Request.t,
  callbacks,
  ack_retries: int,
  /* posted with every piece, after the worker asked */
  resent: bool,
};

/* The live worker's latest coverage, and the last from each worker
 * restart_worker terminated. See CoverageHook. */
let live_coverage: ref(option(string)) = ref(None);
let retired_coverage: ref(list(string)) = ref([]);

let worker_coverage = (): list(string) =>
  Option.to_list(live_coverage^) @ retired_coverage^;

let next_request_id = ref(0);
let latest_request: ref(option(latest)) = ref(None);
let ack_timeout_id = ref(None);

/* The request whose messages are still being taken, if any. */
let latest_request_id = (): option(int) =>
  Option.map(l => l.request.request_id, latest_request^);
let eval_timeout_id = ref(None);

let clear_timer = timer_ref => {
  switch (timer_ref^) {
  | Some(id) => Dom_html.window##clearTimeout(id)
  | None => ()
  };
  timer_ref := None;
};

let clear_timeouts = () => {
  clear_timer(ack_timeout_id);
  clear_timer(eval_timeout_id);
};

/* A deadline measured on a main-thread timer is only fair if the page could
   hear the worker meanwhile. When the main thread is blocked -- statics on a
   large slide held Firefox's for 22-26 s at a stretch -- the timer fires late,
   and the worker's reply, sent long before, is queued BEHIND it: the timeout
   ran first, killed a healthy worker that had answered in 30 ms, respawned
   it, and the respawn's own blocked stretch did it again, so the slide never
   drew ("Evaluation timed out").

   So a timer that fires more than [late_slack_ms] late does not decide. It
   waits [grace_ms] more, long enough for anything already queued to be
   handled first, and asks again; a grace timer that is itself late waits
   again. A worker that is really gone is still caught, as soon as the page
   has been free to hear it. */
let late_slack_ms = 250.;
let grace_ms = 500;
let rec set_deadline = (timer_ref, ~delay_ms: int, on_expire: unit => unit) => {
  let due = Util.JsUtil.precise_timestamp() +. float_of_int(delay_ms);
  timer_ref :=
    Some(
      Dom_html.window##setTimeout(
        Js.wrap_callback(() =>
          if (Util.JsUtil.precise_timestamp() -. due > late_slack_ms) {
            set_deadline(timer_ref, ~delay_ms=grace_ms, on_expire);
          } else {
            on_expire();
          }
        ),
        float_of_int(delay_ms),
      ),
    );
};

/* Run f on the current request iff request_id still matches it; messages
 * and timers for superseded requests are dropped. */
let with_latest = (request_id, f) =>
  switch (latest_request^) {
  | Some({request: {request_id: latest_id, _}, _} as latest)
      when request_id == latest_id =>
    f(latest)
  | Some(_)
  | None => ()
  };

/* the pieces the worker holds: those of the last request posted to it,
   as it keeps exactly those. a new worker holds none */
let held: Hashtbl.t(EvalPieces.hash, unit) = Hashtbl.create(256);

/* what the worker holds once it receives [request] */
let hold = (request: Request.t): unit => {
  Hashtbl.reset(held);
  List.iter(
    ((_, v: Request.value)) =>
      List.iter(
        ((hash, _)) => Hashtbl.replace(held, hash, ()),
        v.program.pieces,
      ),
    request.batch,
  );
};

/* a piece as posted: [shared], the values the worker already has go as
   references (Util.ShareCodec); plain when it is not shared or is too
   deep to walk, with its bytes' hash */
let posted_piece =
    (~shared: bool, hash: EvalPieces.hash, piece: EvalPieces.piece)
    : EvalPieces.posted => {
  let plain = c => {
    let bytes = EvalPieces.encode(c);
    EvalPieces.Plain(bytes, EvalPieces.hash_of(bytes));
  };
  switch (piece) {
  | Bytes(bytes) => Plain(bytes, hash) /* its hash is its bytes' */
  | Content(c) when shared =>
    switch (Util.ShareCodec.Client.encode(c)) {
    | c => Shared(EvalPieces.encode(c))
    | exception _ => plain(c)
    }
  | Content(c) => plain(c)
  };
};

/* [request] as posted: its programs' layouts, and the pieces the worker
   doesn't hold ([full]: all of them), encoded in order ([shared]: each can
   refer to the values of those before it) */
let posted_of = (~full: bool, ~shared=false, request: Request.t): Posted.t => {
  let seen = Hashtbl.create(64);
  {
    request_id: request.request_id,
    batch:
      List.map(
        ((key, v: Request.value)) =>
          (
            key,
            Posted.{
              layout: v.program.layout,
              prev: v.prev,
              stream: v.stream,
            },
          ),
        request.batch,
      ),
    pieces:
      List.concat_map(
        ((_, v: Request.value)) =>
          List.filter(
            ((hash, _)) =>
              (full || !Hashtbl.mem(held, hash))
              && !Hashtbl.mem(seen, hash)
              && {
                Hashtbl.replace(seen, hash, ());
                true;
              },
            v.program.pieces,
          ),
        request.batch,
      )
      /* (List.map applies in order) */
      |> List.map(((hash, piece)) =>
           (hash, posted_piece(~shared, hash, piece))
         ),
  };
};

/* Both directions cross postMessage in the Active encoding, not as live
 * values, to dodge the structured-clone overflow on deep results (#2368;
 * see WorkerServer.Active). Callers still deal in Request.t/Response.t.
 *
 * Encodes once: the Evaluation panel needs the posted byte length, and records
 * the send here so its latency clock starts as close to the post as it can.
 * Benchmarking the request-side encodings ([metrics]) happens before, keeping
 * that (heavy) work outside the latency clock. */
/* (^ticket(513)) The pieces a request posts go shared (Util.ShareCodec):
   a changed definition is a new piece, and a livelit release changes one,
   which in Kids' Choice was ~490 KB posted per release, against ~16 KB
   when the whole request was shared (before #2469's pieces), and the
   first post came ~70 ms later. Shared, its values the worker already has
   go as references. Whether the worker's table must start over with the
   next request: at first, after the worker restarts, for a request posted
   in full (a Resend: a piece it could not resolve), or when the client's
   table is full. */
let share_reset = ref(true);

let post_evaluate = (~full=false, ~metrics=false, worker, request: Request.t) => {
  if (full || Util.ShareCodec.Client.size() > Util.ShareCodec.max_entries) {
    share_reset := true;
  };
  let reset = share_reset^;
  if (reset) {
    Util.ShareCodec.Client.reset();
  };
  share_reset := false;
  /* (^report(46)) while the page keeps its benchmark timeline, so does the
     worker, sent after each result (ServerMessage.Timeline) */
  if (Util.BenchMarks.on()) {
    worker##postMessage(Active.encode_request(ClientMessage.Record(true)));
  };
  /* (^report(46)) on the benchmark timeline: the request's pieces made,
     encoded and posted, with its id and size */
  let bytes = ref(0.);
  Util.BenchMarks.time(
    ~extra=
      () =>
        Util.BenchMarks.[
          ("id", num(float_of_int(request.request_id))),
          ("bytes", num(bytes^)),
        ],
    "post to worker",
    () => {
      let msg =
        ClientMessage.EvaluateShared(
          reset,
          posted_of(~full, ~shared=true, request),
        );
      if (metrics) {
        WorkerMetrics.record_request(request.request_id, msg);
      };
      let encoded = Active.encode_request(msg);
      EvalMetrics.record_sent(~request, ~encoded);
      if (Util.BenchMarks.on()) {
        bytes := Core.Byte_units.bytes_float(Active.size_request(encoded));
      };
      worker##postMessage(encoded);
      hold(request);
    },
  );
};

let fail_latest = latest => {
  clear_timeouts();
  latest_request := None;
  EvalMetrics.record_timeout(~id=latest.request.request_id);
  latest.callbacks.on_timeout(latest.request.batch);
};

/* Drop the in-flight request without invoking timeout/result callbacks.
 * Used when navigating away (slide/exercise switch) so stale stream chunks
 * cannot land on the newly selected editor. The worker may still finish the
 * abandoned request; client-side with_latest ignores its messages. A
 * subsequent request() posts Evaluate and the server abandons stale slices. */
let cancel = (): unit => {
  clear_timeouts();
  latest_request := None;
};

/* (^report(50)'s next step 4: leave the worker out when the compiled run has answered) A request made just after the
   slide's compiled run answered a livelit's event (HazelJitRun.step), as the event's commit makes one: the page's
   livelits are already drawn from that run, and the worker's answer would only draw them again, to the same picture.
   So it is held [hold_ms] and replaced by any request made meanwhile: a run of steps costs the worker one run, after the
   last, and the page takes none of its messages while the steps come. The request in flight, for a model before, is
   dropped, as posting a newer one would drop it. Probes, tests and every other cell still get the worker's answer,
   later. */
let hold_ms = 400.;
let held_timeout_id = ref(None);
/* (^report(51)) set while a request held for the compiled run's answer is
   posted: its reuse plan and stream updates restate what the compiled run
   drew, so EvalRequest holds them for its result */
let posted_after_answer = ref(false);

let hold_if_answered = (batch: Request.batch, post: unit => unit): unit => {
  clear_timer(held_timeout_id);
  switch (batch) {
  | [_, ..._] when Language.HazelJitRun.take_answered(~ms=1000.) =>
    cancel();
    Util.BenchMarks.mark("worker request held: the compiled run answered");
    held_timeout_id :=
      Some(
        Dom_html.window##setTimeout(
          Js.wrap_callback(() => {
            held_timeout_id := None;
            posted_after_answer := true;
            switch (post()) {
            | () => posted_after_answer := false
            | exception e =>
              posted_after_answer := false;
              raise(e);
            };
          }),
          hold_ms,
        ),
      );
  | _ => post()
  };
};

/* Shared responses (WorkerServer.post_message): after one named a value
   this client does not hold, the rest of the old stream is ignored until
   the worker starts its table over. */
let awaiting_response_reset = ref(false);

/* A response as the worker meant it, a shared one decoded. None: ignored,
   while waiting for the worker's reset. Error: it named a value this
   client does not hold; the caller asks for the reset (and the
   evaluation again, whose answer it was). */
let unshare = (msg: ServerMessage.t): option(result(ServerMessage.t, unit)) =>
  switch (msg) {
  | ServerMessage.Shared(reset, shared) =>
    if (reset) {
      Util.ShareCodec.Worker.reset();
      awaiting_response_reset := false;
    };
    if (awaiting_response_reset^) {
      None;
    } else {
      switch (Util.ShareCodec.Worker.decode(shared)) {
      | msg => Some(Ok(msg))
      | exception _ =>
        Util.ShareCodec.Worker.reset();
        awaiting_response_reset := true;
        Some(Error());
      };
    };
  | msg => Some(Ok(msg))
  };

/* the worker asked for every piece of the latest request: set below,
   where the ack timeout is (the handler is installed before it) */
let resend: ref(latest => unit) = ref(_ => ());

let setup_worker_message_handler = worker => {
  worker##.onmessage :=
    Dom.handler(evt => {
      /* Stop the latency clock first thing, before any decode/benchmark. */
      let now = Util.JsUtil.precise_timestamp();
      /* (^report(46)) a large answer kept as it came, for its breakdown */
      AnswerParts.keep(evt##.data);
      DataExperiment.keep(evt##.data);
      let handle = (msg: ServerMessage.t) =>
        switch (msg) {
        | ServerMessage.Shared(_) => () /* unshared before here */
        | ServerMessage.WithData(_) => () /* made terms before here */
        | ServerMessage.Resend({request_id}) =>
          /* (^ticket(513)) a superseded request was missing pieces too:
             what the client counts the worker holding, and the share
             table, are off, so the next request starts both over */
          switch (latest_request^) {
          | Some({request: {request_id: latest_id, _}, _} as latest)
              when request_id == latest_id =>
            resend^(latest)
          | _ =>
            share_reset := true;
            Hashtbl.reset(held);
          }
        | ServerMessage.Ack({request_id}) =>
          /* Liveness only — reuse tinting arrives next via ReusePlan. */
          with_latest(request_id, _ => clear_timer(ack_timeout_id))
        | ServerMessage.ReusePlan({request_id, initial}) =>
          with_latest(request_id, latest => latest.callbacks.on_ack(initial))
        | ServerMessage.Stream({request_id, key, update}) =>
          with_latest(request_id, latest =>
            latest.callbacks.on_stream(key, update)
          )
        | ServerMessage.Result(result) as msg =>
          with_latest(
            result.request_id,
            latest => {
              clear_timeouts();
              latest_request := None;
              /* Hand the result off first; benchmarking the other encodings
               * can take tens of ms and must not delay evaluation latency. */
              latest.callbacks.on_result(
                ~final_streams=
                  List.map(
                    (st: ServerMessage.stream) => (st.key, st.update),
                    result.final_streams,
                  ),
                result.response,
              );
              WorkerMetrics.record_response(result.request_id, msg);
              EvalMetrics.record_done(~now, ~encoded=evt##.data, result);
            },
          )
        | ServerMessage.Coverage(coverage) => live_coverage := Some(coverage)
        | ServerMessage.Timeline(marks) =>
          /* (^report(46)) the worker's own steps, on the page's clock */
          let origin = Util.BenchMarks.time_origin();
          List.iter(
            (m: ServerMessage.mark) =>
              Util.BenchMarks.(
                mark(
                  ~at=m.at -. origin,
                  ~extra=[
                    ("ms", num(m.ms)),
                    ...List.map(((k, v)) => (k, num(v)), m.extra),
                  ],
                  "worker: " ++ m.what,
                )
              ),
            marks,
          );
        };
      /* (^report(46)) on the benchmark timeline: each message from the
         worker decoded, then handled, by kind; a result with the worker's
         own evaluator time */
      let decoded =
        Util.BenchMarks.time(
          ~extra=
            () =>
              Util.BenchMarks.[
                (
                  "bytes",
                  num(
                    Core.Byte_units.bytes_float(
                      Active.size_response(evt##.data),
                    ),
                  ),
                ),
              ],
          "worker message decoded",
          () => unshare(Active.decode_response(evt##.data)),
        );
      /* (^ticket(718)) samples' values carried as data, made terms again */
      let decoded =
        switch (decoded) {
        | Some(Ok(ServerMessage.WithData(_) as m)) =>
          Some(
            Ok(
              Util.BenchMarks.time(
                ~extra=
                  () =>
                    [("to_term ms", Util.BenchMarks.num(Wire.to_term_ms^))],
                "samples' values made terms",
                () => Wire.in_(m),
              ),
            ),
          )
        | d => d
        };
      let handle = (msg: ServerMessage.t) =>
        Util.BenchMarks.time(
          ~extra=
            () =>
              Util.BenchMarks.(
                switch (msg) {
                | ServerMessage.Result(result) => [
                    ("kind", str("result")),
                    ("id", num(float_of_int(result.request_id))),
                    (
                      "eval_ms",
                      num(Core.Time_ns.Span.to_ms(result.eval_time)),
                    ),
                  ]
                | ServerMessage.Stream(_) => [("kind", str("stream"))]
                | ServerMessage.Ack(_) => [("kind", str("ack"))]
                | ServerMessage.ReusePlan(_) => [
                    ("kind", str("reuse plan")),
                  ]
                | ServerMessage.Resend(_) => [("kind", str("resend"))]
                | ServerMessage.Coverage(_) => [("kind", str("coverage"))]
                | ServerMessage.Timeline(_) => [("kind", str("timeline"))]
                | ServerMessage.Shared(_) => [("kind", str("shared"))]
                | ServerMessage.WithData(_) => [("kind", str("with data"))]
                }
              ),
          "worker message handled",
          () => handle(msg),
        );
      switch (decoded) {
      | Some(Ok(msg)) => handle(msg)
      | None => ()
      | Some(Error ()) =>
        worker##postMessage(
          Active.encode_request(ClientMessage.ResetResponses),
        );
        switch (latest_request^) {
        | Some(latest) => post_evaluate(worker, latest.request)
        | None => ()
        };
      };
      Js._true;
    });
};

let init_worker: unit => Js.t(Worker.worker(Active.request, Active.response)) =
  () => {
    let worker = Worker.create(name);
    setup_worker_message_handler(worker);
    worker;
  };

/* Created on first use, not at module init: the test binary links this
   module (via ScratchMode) under node, where Worker doesn't exist. */
let worker_ref:
  ref(option(Js.t(Worker.worker(Active.request, Active.response)))) =
  ref(None);

let get_worker = () =>
  switch (worker_ref.contents) {
  | Some(w) => w
  | None =>
    let w = init_worker();
    worker_ref.contents = Some(w);
    w;
  };

let restart_worker = (): unit => {
  EvalMetrics.incr_restarts();
  switch (worker_ref.contents) {
  | Some(w) => w##terminate
  | None => ()
  };
  Hashtbl.reset(held);
  share_reset := true;
  retired_coverage := worker_coverage();
  live_coverage := None;
  worker_ref.contents = Some(init_worker());
};

/* Wall-clock cap for the whole request (including ACK wait). On expiry the
 * worker is terminated so a runaway eval cannot keep a core busy after the
 * UI has already shown Timeout. */
let start_eval_timeout = latest => {
  clear_timer(eval_timeout_id);
  set_deadline(eval_timeout_id, ~delay_ms=eval_timeout_ms, () =>
    with_latest(
      latest.request.request_id,
      latest => {
        restart_worker();
        fail_latest(latest);
      },
    )
  );
};

let rec start_ack_timeout = (~cold_start, latest) => {
  clear_timer(ack_timeout_id);
  let duration = cold_start ? ack_cold_start_timeout_ms : ack_timeout_ms;
  set_deadline(ack_timeout_id, ~delay_ms=duration, () =>
    with_latest(latest.request.request_id, latest =>
      if (latest.ack_retries >= max_ack_retries) {
        restart_worker();
        fail_latest(latest);
      } else {
        let latest = {
          ...latest,
          ack_retries: latest.ack_retries + 1,
        };
        latest_request := Some(latest);
        restart_worker();
        post_evaluate(get_worker(), latest.request);
        start_ack_timeout(~cold_start=true, latest);
      }
    )
  );
};

/* asked again after posting every piece: fail it rather than loop */
resend :=
  (
    latest =>
      if (latest.resent) {
        print_endline("eval worker: pieces missing from a full request");
        fail_latest(latest);
      } else {
        clear_timer(ack_timeout_id);
        let latest = {
          ...latest,
          resent: true,
        };
        latest_request := Some(latest);
        post_evaluate(~full=true, get_worker(), latest.request);
        start_ack_timeout(~cold_start=false, latest);
      }
  );

/* (^ticket(1018)) The page's first request is posted after its first frame.
   Its post encodes every piece on the main thread (on Gnome World, 3.6 MB in
   0.7-1.1 s), and the first frame does not need its answer: a game livelit
   draws from the compiled run. So the first request waits for two animation
   frames after the view that made it, and, if a livelit has subscribed (a
   game's tick), for two more after its first message, and while the statics
   wait to be worked out again (below); at most [first_wait_ms] after the
   first of those frames. A request made meanwhile replaces it, as
   it would replace one in flight; the timeouts start at the post. */
type first_post =
  | NotYet
  | Waiting
  | Posted;
let first_post = ref(NotYet);
let first_wait_ms = 4000.;
/* (^ticket(1018)) and while the program's statics wait to be worked out
   again (CodeWithStatics.StaticsDebounce, set there): the boot's analysis
   ran without dynamics, so its refresh, a second after the first frame,
   elaborates the program anew and makes the request that counts, every
   piece new. Held, the first request is replaced by it, and the main
   thread posts one (on Gnome World, 0.6-0.8 s) rather than two. */
let hold_first_post: ref(unit => bool) = ref(() => false);

let post_latest = () =>
  switch (latest_request^) {
  | Some(latest) =>
    post_evaluate(~metrics=true, get_worker(), latest.request);
    start_eval_timeout(latest);
    start_ack_timeout(~cold_start=false, latest);
  | None => ()
  };

let after_first_frame = (k: unit => unit): unit => {
  let frames = ref(0);
  let since_delivered = ref(0);
  let started = ref(None);
  let rec next = () =>
    ignore(
      Dom_html.window##requestAnimationFrame(
        Js.wrap_callback(_ => {
          let now = Util.JsUtil.precise_timestamp();
          let t0 =
            switch (started^) {
            | Some(t) => t
            | None =>
              started := Some(now);
              now;
            };
          incr(frames);
          if (Haz3lcore.LivelitProj.delivered^ > 0) {
            incr(since_delivered);
          };
          let livelits_drawn =
            Haz3lcore.LivelitProj.subscribed^ == 0 || since_delivered^ >= 2;
          let held = hold_first_post^;
          let ready = frames^ >= 2 && livelits_drawn && !held();
          if (ready || now -. t0 > first_wait_ms) {
            ignore(Dom_html.window##setTimeout(Js.wrap_callback(k), 0.));
          } else {
            next();
          };
        }),
      ),
    );
  next();
};

let request =
    (
      batch: Request.batch,
      ~on_result:
         (
           ~final_streams: list((key, ServerMessage.stream_update)),
           Response.t
         ) =>
         unit,
      ~on_timeout: Request.batch => unit,
      ~on_ack: ServerMessage.reuse_predictions => unit,
      ~on_stream: (key, ServerMessage.stream_update) => unit,
    )
    : unit =>
  switch (batch) {
  | [] => ()
  | _ =>
    clear_timeouts();
    next_request_id := next_request_id^ + 1;
    let request: Request.t = {
      request_id: next_request_id^,
      batch,
    };
    let latest = {
      request,
      callbacks: {
        on_result,
        on_timeout,
        on_ack,
        on_stream,
      },
      ack_retries: 0,
      resent: false,
    };
    latest_request := Some(latest);
    /* The request id doubles as the metrics row id, so the two panels
     * correlate. */
    /* no animation frames to wait for (the tests, under node): at once */
    if (!
          Js.Optdef.test(
            Js.Unsafe.get(Js.Unsafe.global, "requestAnimationFrame"),
          )) {
      first_post := Posted;
    };
    switch (first_post^) {
    | Posted => post_latest()
    | Waiting => () /* the wait posts the latest */
    | NotYet =>
      first_post := Waiting;
      Util.BenchMarks.mark("first worker request held for the first frame");
      after_first_frame(() => {
        first_post := Posted;
        post_latest();
      });
    };
  };
