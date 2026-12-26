open Js_of_ocaml;
open WorkerServer;

/* Decide once, before sharing or editing changes the query string. */
let wasm_requested = lazy(Util.JsUtil.QueryParams.has_param("wasm"));
let fell_back = ref(false);

/* A module defining one empty struct requires Wasm GC. */
let has_wasm_gc = () =>
  Js.to_bool(
    Js.Unsafe.pure_js_expr(
      {|(typeof WebAssembly !== "undefined" && typeof WebAssembly.validate === "function" &&
         WebAssembly.validate(new Uint8Array([0,97,115,109,1,0,0,0,1,3,1,95,0])))|},
    ),
  );

/* Warm-worker ack timeout. Must exceed a typical eval slice so a busy
 * but healthy worker is not killed mid-slice before it can ACK. */
let ack_timeout_ms = 5000;
/* After terminate+respawn the browser must fetch/parse worker.js (multi-MB). */
let ack_cold_start_timeout_ms = 15000;
let max_ack_retries = 3;
let eval_timeout_ms = 20000; // Evaluation timeout in ms

type callbacks = {
  on_result: Response.t => unit,
  on_timeout: Request.batch => unit,
  on_ack: Request.batch => unit,
  on_stream: (key, ServerMessage.stream_update) => unit,
};

type latest = {
  request: Request.t,
  callbacks,
  ack_retries: int,
};

/* The live worker's latest coverage, and the last from each worker
 * restart_worker terminated. See CoverageHook. */
let live_coverage: ref(option(string)) = ref(None);
let retired_coverage: ref(list(string)) = ref([]);

let worker_coverage = (): list(string) =>
  Option.to_list(live_coverage^) @ retired_coverage^;

/* The last number given to a request. */
let last_request_id = ref(0);
/* The last there was when the page last cancelled. */
let last_abandoned = ref(0);

let new_request_id = (): int => {
  /* A session can outlive a worker. Keep even the next id representable
     on the wire, and start a new cancellation interval on wrap. */
  if (last_request_id^ >= Language.SInt.max_value()) {
    last_request_id := 0;
    last_abandoned := 0;
  };
  incr(last_request_id);
  last_request_id^;
};
let is_abandoned = (request_id: int): bool =>
  request_id <= last_abandoned^ || request_id > last_request_id^;
let latest_request: ref(option(latest)) = ref(None);
let ack_timeout_id = ref(None);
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
   and the worker's reply, sent long before, can be queued BEHIND it: the
   timeout ran first, killed a healthy worker that had answered in 30 ms,
   respawned it, and the respawn's own blocked stretch did it again, so the
   slide never drew ("Evaluation timed out").

   So a timer that fires more than [late_slack_ms] late does not decide. It
   waits [grace_ms] more, long enough for anything already queued to be
   handled first, and asks again. A grace timer that is itself late may wait
   again, but at most [max_postponements] times per deadline: a hidden tab's
   timers are throttled to about once a second, so every grace timer there
   fires late, and without a cap a runaway loop in a background tab would
   never be stopped (until the worker's own ~200 s step limit) and a dead
   worker never reported. The cap bounds that to a few seconds past the
   deadline (about 3 s with timers throttled to 1 s), while a busy but
   visible page still hears any queued reply first. */
let late_slack_ms = 250.;
let grace_ms = 500;
let max_postponements = 2;

type deadline_check =
  | Expire
  | Postpone;

/* What a deadline timer does when it fires [late_ms] after it was due,
   having already been postponed [postponed] times. */
let check_deadline = (~late_ms: float, ~postponed: int): deadline_check =>
  Float.(late_ms > late_slack_ms) && postponed < max_postponements
    ? Postpone : Expire;

let set_deadline = (timer_ref, ~delay_ms: int, on_expire: unit => unit) => {
  let rec arm = (~delay_ms, ~postponed) => {
    let due = Util.JsUtil.precise_timestamp() +. float_of_int(delay_ms);
    timer_ref :=
      Some(
        Dom_html.window##setTimeout(
          Js.wrap_callback(() =>
            switch (
              check_deadline(
                ~late_ms=Util.JsUtil.precise_timestamp() -. due,
                ~postponed,
              )
            ) {
            | Postpone => arm(~delay_ms=grace_ms, ~postponed=postponed + 1)
            | Expire => on_expire()
            }
          ),
          Js.float(float_of_int(delay_ms)),
        ),
      );
  };
  arm(~delay_ms, ~postponed=0);
};

/* Run f on the current request iff request_id still matches it; messages
 * and timers for superseded requests are dropped. */
let with_latest = (request_id, f) =>
  switch (latest_request^) {
  | Some({ request: { request_id: latest_id, _ }, _ } as latest)
      when request_id == latest_id =>
    f(latest)
  | Some(_)
  | None => ()
  };

/* Both directions cross postMessage in the Active encoding, not as live
 * values, to dodge the structured-clone overflow on deep results (#2368;
 * see WorkerServer.Active). Callers still deal in Request.t/Response.t.
 *
 * Encodes once: the Evaluation panel needs the posted byte length, and records
 * the send here so its latency clock starts as close to the post as it can. */
let post_evaluate = (worker, request: Request.t) => {
  let encoded = Active.encode_request(ClientMessage.Evaluate(request));
  EvalMetrics.record_sent(~request, ~encoded);
  worker##postMessage(encoded);
};

let fail_latest = latest => {
  clear_timeouts();
  latest_request := None;
  EvalMetrics.record_timeout(~id=latest.request.request_id);
  latest.callbacks.on_timeout(latest.request.batch);
};

/* Drop the in-flight request without invoking timeout/result callbacks. The
 * worker may still finish it; client-side with_latest ignores its messages. A
 * subsequent request() posts Evaluate and the server abandons stale slices. */
let cancel = (): unit => {
  clear_timeouts();
  latest_request := None;
  last_abandoned := last_request_id^;
};

/* Main starts the worker while IndexedDB loads. Wasm installs its
   handler asynchronously. Until Ready, hold the first calculation (or
   on a restart, the latest request) so neither can race that handler. */
type worker = Js.t(Worker.worker(Active.request, Active.response));
let worker_ref: ref(option(worker)) = ref(None);
let current = w => Option.exists(worker_ref^, ~f=Js.strict_equals(w));
let startup_timeout_id = ref(None);
let waiting: ref(option(unit => unit)) = ref(None);
let on_engine_change: ref(unit => unit) = ref(() => ());

let when_ready = f => {
  let run = () => Option.iter(worker_ref^, ~f);
  Option.is_some(startup_timeout_id^) ? waiting := Some(run) : run();
};

let ready = max => {
  clear_timer(startup_timeout_id);
  let next = waiting^;
  waiting := None;
  if (max != Language.SInt.max_value()) {
    /* Any old batch, including carried cells, was elaborated for another
       engine. A fresh calculation issues the replacement requests. */
    cancel();
    Language.SInt.set_max_value(max);
    on_engine_change^();
  };
  Option.iter(next, ~f=f => f());
};

let setup_worker_message_handler = worker => {
  worker##.onmessage :=
    Dom.handler(evt => {
      /* Stop the latency clock first thing, before any decode/benchmark. */
      let now = Util.JsUtil.precise_timestamp();
      if (current(worker)) {
        switch (Active.decode_response(evt##.data)) {
        | ServerMessage.Ready(max) => ready(max)
        | ServerMessage.Ack({ request_id }) =>
          with_latest(
            request_id,
            latest => {
              clear_timer(ack_timeout_id);
              latest.callbacks.on_ack(latest.request.batch);
            },
          )
        | ServerMessage.Stream({ request_id, key, update }) =>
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
              latest.callbacks.on_result(result.response);
              WorkerMetrics.record_response(result.request_id, msg);
              EvalMetrics.record_done(~now, ~encoded=evt##.data, result);
            },
          )
        | ServerMessage.Coverage(coverage) => live_coverage := Some(coverage)
        };
      };
      Js._true;
    });
};

let create = name => {
  let worker = Worker.create(name);
  worker_ref := Some(worker);
  setup_worker_message_handler(worker);
  worker;
};

let retire = () => {
  clear_timer(startup_timeout_id);
  Option.iter(worker_ref^, ~f=w => w##terminate);
  worker_ref := None;
  retired_coverage := worker_coverage();
  live_coverage := None;
};

/* Only the Wasm page installs this hook. The wider JavaScript worker's
   Ready message itself cannot be decoded by a Wasm page. */
let reload_page =
  Js.Optdef.to_option(
    Js.Unsafe.get(Js.Unsafe.global, "__hazelPageFallback"),
  );

let fallback = why => {
  fell_back := true;
  retire();
  switch (reload_page) {
  | Some(reload) =>
    cancel();
    waiting := None;
    ignore(
      Js.Unsafe.fun_call(reload, [|Js.Unsafe.inject(Js.string(why))|]),
    );
  | None =>
    Console.console##warn(
      Js.string("Hazel: " ++ why ++ ". Using the JavaScript worker."),
    );
    ignore(create("worker.js"));
    /* The JS worker is synchronous and has the page's own range. */
    ready(Int.max_value);
  };
};

let start = () =>
  switch (worker_ref^) {
  | Some(_) => ()
  | None when fell_back^ && Option.is_some(reload_page) => ()
  | None when fell_back^ || !Lazy.force(wasm_requested) =>
    ignore(create("worker.js"))
  | None when !has_wasm_gc() => fallback("WebAssembly GC is unavailable")
  | None =>
    switch (create("worker.bc.wasm.js")) {
    | exception _ => fallback("Could not create the Wasm worker")
    | w =>
      let fail = why =>
        if (current(w)) {
          fallback(why);
        };
      w##.onerror :=
        Dom.handler(evt => {
          Dom.preventDefault(evt);
          fail("The Wasm worker failed");
          Js._false;
        });
      set_deadline(startup_timeout_id, ~delay_ms=ack_cold_start_timeout_ms, () =>
        fail("The Wasm worker did not start in time")
      );
    }
  };

let restart_worker = () => {
  EvalMetrics.incr_restarts();
  retire();
  start();
};

let send_when_ready = (latest, after_post) => {
  start();
  when_ready(worker =>
    with_latest(
      latest.request.request_id,
      latest => {
        post_evaluate(worker, latest.request);
        after_post(latest);
      },
    )
  );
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
        send_when_ready(latest, start_ack_timeout(~cold_start=true));
      }
    )
  );
};

/* A request supersedes the one in flight only for the keys it carries:
   the rest of the old batch rides along, its replies still going to the
   old callbacks. Otherwise a cell whose inputs have not changed since
   never hears back (Next onto a task slide: the slide's Auto Probe
   default re-requests YourImpl alone, and HiddenTests stayed empty).

   The old callbacks answer with the old request's number (EvalRequest), as
   they must: it is the one that a carried cell has kept. */
let supersede =
    (prev: option(latest), batch: Request.batch, callbacks: callbacks)
    : (Request.batch, callbacks) =>
  switch (prev) {
  | None => (batch, callbacks)
  | Some(prev) =>
    /* Invariant: a key is absent from [batch] only because its inputs did not
       change, so the old request's expr/prev for it are still current. A
       caller that omits a cell for any other reason (say, after an edit)
       would get the stale value evaluated and delivered as if fresh. */
    let carried =
      List.filter(prev.request.batch, ~f=((key, _)) =>
        !List.Assoc.mem(batch, key, ~equal=String.equal)
      );
    switch (carried) {
    | [] => (batch, callbacks)
    | [_, ..._] =>
      let is_old = key => List.Assoc.mem(carried, key, ~equal=String.equal);
      let split = (old_f, new_f, items) => {
        let (old, fresh) =
          List.partition_tf(items, ~f=((key, _)) => is_old(key));
        if (!List.is_empty(old)) {
          old_f(old);
        };
        if (!List.is_empty(fresh)) {
          new_f(fresh);
        };
      };
      (
        batch @ carried,
        {
          on_result: split(prev.callbacks.on_result, callbacks.on_result),
          on_timeout: split(prev.callbacks.on_timeout, callbacks.on_timeout),
          on_ack: split(prev.callbacks.on_ack, callbacks.on_ack),
          on_stream: (key, update) =>
            (is_old(key) ? prev.callbacks.on_stream : callbacks.on_stream)(
              key,
              update,
            ),
        },
      );
    };
  };

let request =
    (
      ~request_id: int,
      batch: Request.batch,
      ~on_result: Response.t => unit,
      ~on_timeout: Request.batch => unit,
      ~on_ack: Request.batch => unit,
      ~on_stream: (key, ServerMessage.stream_update) => unit,
    )
    : unit => {
  clear_timeouts();
  let (batch, callbacks) =
    supersede(
      latest_request^,
      batch,
      {
        on_result,
        on_timeout,
        on_ack,
        on_stream,
      },
    );
  let request: Request.t = {
    request_id,
    batch,
  };
  /* The request id doubles as the metrics row id, so the two panels correlate.
   * Benchmarking the request-side encodings happens before the post, keeping
   * that (heavy) work outside the latency clock. */
  WorkerMetrics.record_request(
    request.request_id,
    ClientMessage.Evaluate(request),
  );
  let latest = {
    request,
    callbacks,
    ack_retries: 0,
  };
  latest_request := Some(latest);
  send_when_ready(
    latest,
    latest => {
      start_eval_timeout(latest);
      start_ack_timeout(~cold_start=false, latest);
    },
  );
};
