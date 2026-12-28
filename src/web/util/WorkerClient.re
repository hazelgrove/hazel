/* Browser boot selects Slides after creating a worker. A failed startup
   selects Unavailable. Tests and tools start in Local. */
type slide_mode =
  | Local
  | Slides
  | Unavailable;
let slide_mode = ref(Local);
open Js_of_ocaml;
open WorkerServer;

let name = "worker.js"; // Worker file name
/* A warm worker can answer between evaluation slices. A type check
   cannot yield. Give it its own limit, beyond the 22–26 s seen on a
   large slide, even if another request arrives while it is checking. */
let check_timeout_ms = 60000;
let ack_timeout_ms = 5000;
/* After terminate+respawn the browser must fetch/parse worker.js (multi-MB). */
let ack_cold_start_timeout_ms = 15000;
let max_ack_retries = 3;
let eval_timeout_ms = 20000; // Evaluation timeout in ms

type callbacks = {
  on_checked: (string, option(Haz3lcore.PageReply.t)) => unit,
  on_result:
    (~value_answer: option(Haz3lcore.PageReply.t), Response.t) => unit,
  on_timeout: Request.batch => unit,
  on_ack: Request.batch => unit,
  on_stream: (key, ServerMessage.stream_update) => unit,
};

type latest = {
  request: Request.t,
  callbacks,
  ack_retries: int,
  repaired: bool,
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
  last_request_id := last_request_id^ + 1;
  last_request_id^;
};
let is_abandoned = (request_id: int): bool => request_id <= last_abandoned^;
let latest_request: ref(option(latest)) = ref(None);
/* A slide has two terminal messages. Keep the request until both
   arrive so either can be recovered without replaying the other. */
type outstanding =
  | Both
  | CheckOnly
  | ResultOnly;
let outstanding = ref(ResultOnly);
let ack_timeout_id = ref(None);
let eval_timeout_id = ref(None);
let eval_remaining = ref(eval_timeout_ms);
let eval_started = ref(0.);
/* This timer belongs to the worker. Superseding or cancelling a request
   must neither forget nor extend a check already in progress. */
let check_timeout_id = ref(None);
let checking = ref(None);
/* There is one preparation per key, even in an overtaken multi-editor batch.
   Keep each request's remaining keys until all of them finish or a later
   Ack/Result proves the worker moved past it, so a repeated Checked cannot
   resume the clock twice and a second cell's Checking is not dropped. */
let unchecked: ref(list((int, list(string)))) = ref([]);
/* An earlier request may start checking before the worker has heard
   about a new key. Only a message from the worker proves it is past
   that request. A fresh worker can retry the same number. */
let checked_through = ref(0);
let past = id => {
  checked_through := Int.max(checked_through^, id);
  unchecked := List.filter(unchecked^, ~f=((r, _)) => r > checked_through^);
};

let clear_timer = timer_ref => {
  switch (timer_ref^) {
  | Some(id) => Dom_html.window##clearTimeout(id)
  | None => ()
  };
  timer_ref := None;
};

let stop_check = () => {
  clear_timer(check_timeout_id);
  checking := None;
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

let worker_ref:
  ref(option(Js.t(Worker.worker(Active.request, Active.response)))) =
  ref(None);

let copies = ref(Request.empty);

/* Both directions cross postMessage in the Active encoding, not as live
 * values, to dodge the structured-clone overflow on deep results (#2368;
 * see WorkerServer.Active). Callers still deal in Request.t/Response.t.
 *
 * Encodes once: the Evaluation panel needs the posted byte length, and records
 * the send here so its latency clock starts as close to the post as it can. */
let post_evaluate = (worker, request: Request.t) => {
  unchecked :=
    [
      (request.request_id, List.map(request.batch, ~f=fst)),
      ...List.Assoc.remove(unchecked^, request.request_id, ~equal=Int.equal),
    ];
  let (next, posted) = Request.post(copies^, request);
  let message = ClientMessage.Evaluate(posted);
  WorkerMetrics.record_request(request.request_id, message);
  let encoded = Active.encode_request(message);
  EvalMetrics.record_sent(~request, ~encoded);
  worker##postMessage(encoded);
  copies := next;
};

let fail_latest = latest => {
  clear_timeouts();
  latest_request := None;
  let left = outstanding^;
  if (!Poly.equal(left, ResultOnly)) {
    List.iter(latest.request.batch, ~f=((key, _)) =>
      latest.callbacks.on_checked(key, None)
    );
  };
  if (!Poly.equal(left, CheckOnly)) {
    EvalMetrics.record_timeout(~id=latest.request.request_id);
    latest.callbacks.on_timeout(latest.request.batch);
  };
};

let cancel = (~keep=false, ()): unit => {
  let running = Option.is_some(latest_request^);
  clear_timeouts();
  latest_request := None;
  last_abandoned := last_request_id^;
  /* A restored result may need no request at all. Stop any displaced
     run now. Release both copies only when we leave the cells. */
  if (running || !keep && !phys_equal(copies^, Request.empty)) {
    if (!keep) {
      copies := Request.empty;
    };
    Option.iter(worker_ref^, ~f=worker =>
      worker##postMessage(
        Active.encode_request(
          Cancel({
            request_id: new_request_id(),
            keep,
          }),
        ),
      )
    );
  };
};

let rec setup_worker_message_handler = worker => {
  worker##.onmessage :=
    Dom.handler(evt => {
      /* Stop the latency clock first thing, before any decode/benchmark. */
      let now = Util.JsUtil.precise_timestamp();
      switch (Active.decode_response(evt##.data)) {
      | ServerMessage.NeedFull({ request_id }) =>
        with_latest(request_id, latest =>
          if (!latest.repaired) {
            latest_request :=
              Some({
                ...latest,
                repaired: true,
              });
            copies := Request.empty;
            post_evaluate(worker, latest.request);
          }
        )
      | ServerMessage.Ack({ request_id }) =>
        with_latest(
          request_id,
          latest => {
            /* The new Ack proves that the worker finished any check
               overtaken by this request, even if its Checked was lost. */
            past(request_id - 1);
            let overtook = Option.exists(checking^, ~f=id => id < request_id);
            if (overtook) {
              stop_check();
              start_eval_timeout(latest);
            };
            if (overtook || Option.is_some(ack_timeout_id^)) {
              clear_timer(ack_timeout_id);
              latest.callbacks.on_ack(latest.request.batch);
            };
          },
        )
      | ServerMessage.Checking({ request_id }) =>
        if (request_id > checked_through^
            && !Option.exists(checking^, ~f=id => id >= request_id)) {
          stop_check();
          checking := Some(request_id);
          start_check_timeout(request_id, now);
        }
      | ServerMessage.Checked({ key, request_id, reply }) =>
        let current =
          Option.exists(latest_request^, ~f=l =>
            l.request.request_id == request_id
          );
        switch (List.Assoc.find(unchecked^, request_id, ~equal=Int.equal)) {
        | Some(keys) when List.mem(keys, key, ~equal=String.equal) =>
          let rest = List.filter(keys, ~f=k => !String.equal(key, k));
          unchecked :=
            List.Assoc.add(unchecked^, request_id, rest, ~equal=Int.equal);
          past(List.is_empty(rest) ? request_id : request_id - 1);
          if (Option.exists(checking^, ~f=id => id <= request_id)) {
            stop_check();
            Option.iter(
              latest_request^,
              ~f=latest => {
                start_eval_timeout(latest);
                if (!current) {
                  start_ack_timeout(~cold_start=false, latest);
                };
              },
            );
          };
        | Some(_)
        | None => ()
        };
        with_latest(
          request_id,
          latest => {
            clear_timer(ack_timeout_id);
            if (!Poly.equal(outstanding^, ResultOnly)) {
              if (Poly.equal(outstanding^, CheckOnly)) {
                clear_timeouts();
                latest_request := None;
              };
              outstanding := ResultOnly;
              Option.iter(reply, ~f=Haz3lcore.PageReply.install_forms);
              latest.callbacks.on_checked(key, reply);
            };
          },
        );
      | ServerMessage.Stream({ request_id, key, update }) =>
        with_latest(request_id, latest =>
          if (!Poly.equal(outstanding^, CheckOnly)) {
            latest.callbacks.on_stream(key, update);
          }
        )
      | ServerMessage.Result(result) as msg =>
        with_latest(result.request_id, latest =>
          if (!Poly.equal(outstanding^, CheckOnly)) {
            clear_timeouts();
            stop_check();
            past(result.request_id);
            if (Poly.equal(outstanding^, Both)) {
              /* The worker has finished checking. Give a reordered
                 answer one grace period before asking for it again. */
              outstanding := CheckOnly;
              set_deadline(eval_timeout_id, ~delay_ms=grace_ms, () =>
                with_latest(result.request_id, retry)
              );
            } else {
              latest_request := None;
            };
            /* Hand the result off first; benchmarking the other encodings
             * can take tens of ms and must not delay evaluation latency. */
            let response =
              Request.expand(copies^, result.reuse, result.response);
            copies := Request.finished(copies^, result.request_id, response);
            latest.callbacks.on_result(
              ~value_answer=result.value_answer,
              response,
            );
            WorkerMetrics.record_response(result.request_id, msg);
            EvalMetrics.record_done(~now, ~encoded=evt##.data, result);
          }
        )
      | ServerMessage.Coverage(coverage) => live_coverage := Some(coverage)
      };
      Js._true;
    });
}

and init_worker
    : unit => Js.t(Worker.worker(Active.request, Active.response)) =
    () => {
  let worker = Worker.create(name);
  setup_worker_message_handler(worker);
  worker##.onerror :=
    Dom.handler(_ => {
      /* A fault can also happen after the ack. Bound retries exactly as
         for a silent worker, within the original evaluation deadline. */
      switch (latest_request^) {
      | Some(latest) => retry(latest)
      | None => retire_worker()
      };
      Js._true;
    });
  worker;
}

/* Main starts the worker at page load (see there); get_worker also creates
   it on first use if nothing has yet. Not at module init: the test binary
   links this module (via ScratchMode) under node, where Worker doesn't
   exist. */
and get_worker = () =>
  switch (worker_ref.contents) {
  | Some(w) => w
  | None =>
    let w = init_worker();
    worker_ref.contents = Some(w);
    w;
  }

and retire_worker = (): unit => {
  stop_check();
  checked_through := 0;
  unchecked := [];
  copies := Request.empty;
  EvalMetrics.incr_restarts();
  switch (worker_ref.contents) {
  | Some(w) =>
    /* A queued reply from the retired worker can have the very number
       that is about to be retried. */
    w##.onmessage := Dom.handler(_ => Js._true);
    w##.onerror := Dom.handler(_ => Js._true);
    w##terminate;
  | None => ()
  };
  retired_coverage := worker_coverage();
  live_coverage := None;
  worker_ref := None;
}
and restart_worker = () => {
  retire_worker();
  worker_ref := Some(init_worker());
}

and start_check_timeout = (request_id, now) => {
  if (Option.is_some(eval_timeout_id^)) {
    let elapsed = Float.to_int(now -. eval_started^);
    eval_remaining := Int.max(0, eval_remaining^ - elapsed);
  };
  clear_timeouts();
  set_deadline(check_timeout_id, ~delay_ms=check_timeout_ms, () =>
    switch (latest_request^) {
    | None => retire_worker()
    | Some(latest) when latest.request.request_id == request_id =>
      /* A slide cannot finish its display without this check.
         Once, reload the worker and resend the same request in
         full, even if the user typed nothing after the crash. */
      if (latest.ack_retries == 0
          && List.exists(latest.request.batch, ~f=((_, v)) =>
               Option.is_some(v.Request.input.question)
             )) {
        retry(latest);
      } else {
        restart_worker();
        fail_latest(latest);
      }
    | Some(latest) => retry(latest)
    }
  );
}
and start_ack_timeout = (~cold_start, latest) => {
  clear_timer(ack_timeout_id);
  let duration = cold_start ? ack_cold_start_timeout_ms : ack_timeout_ms;
  set_deadline(ack_timeout_id, ~delay_ms=duration, () =>
    with_latest(latest.request.request_id, retry)
  );
}
and retry = latest =>
  if (latest.ack_retries >= max_ack_retries) {
    if (Option.is_some(ack_timeout_id^) && Poly.equal(slide_mode^, Slides)) {
      slide_mode := Unavailable;
    };
    retire_worker();
    fail_latest(latest);
  } else {
    restart_worker();
    let request = latest.request;
    let request =
      if (Poly.equal(outstanding^, CheckOnly)) {
        clear_timer(eval_timeout_id);
        let batch =
          List.map(
            request.batch,
            ~f=((key, v)) => {
              let question =
                Option.map(v.input.question, ~f=q =>
                  {
                    ...q,
                    check_only: true,
                  }
                );
              (
                key,
                {
                  ...v,
                  input: {
                    ...v.input,
                    question,
                  },
                },
              );
            },
          );
        {
          ...request,
          batch,
        };
      } else {
        request;
      };
    let latest = {
      ...latest,
      request,
      ack_retries: latest.ack_retries + 1,
    };
    latest_request := Some(latest);
    post_evaluate(get_worker(), latest.request);
    if (Option.is_none(eval_timeout_id^)) {
      start_eval_timeout(latest);
    };
    start_ack_timeout(~cold_start=true, latest);
  }

/* Count Ack waits and all evaluation slices in the same budget, excluding
   only the time the worker spends preparing cells. */
and start_eval_timeout = latest => {
  clear_timer(eval_timeout_id);
  eval_started := Util.JsUtil.precise_timestamp();
  set_deadline(eval_timeout_id, ~delay_ms=eval_remaining^, () =>
    with_latest(
      latest.request.request_id,
      latest => {
        restart_worker();
        fail_latest(latest);
      },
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
       change, so the old request's input/prev for it are still current. A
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
          on_result: (~value_answer, results) =>
            split(
              prev.callbacks.on_result(~value_answer=None),
              callbacks.on_result(~value_answer),
              results,
            ),
          on_timeout: split(prev.callbacks.on_timeout, callbacks.on_timeout),
          on_checked: (key, reply) =>
            (is_old(key) ? prev.callbacks.on_checked : callbacks.on_checked)(
              key,
              reply,
            ),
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
      ~on_checked=(_, _) => (),
      batch: Request.batch,
      ~on_result:
         (~value_answer: option(Haz3lcore.PageReply.t), Response.t) => unit,
      ~on_timeout: Request.batch => unit,
      ~on_ack: Request.batch => unit,
      ~on_stream: (key, ServerMessage.stream_update) => unit,
    )
    : unit => {
  /* Only a change of the evaluation input gets a fresh budget. Account
     for the live slice before replacing the callback and deadline. */
  let running = Poly.equal(outstanding^, CheckOnly) ? None : latest_request^;
  let continuing =
    switch (running, batch) {
    | (Some({ request: { batch: [(k, old)], _ }, _ }), [(key, now)]) =>
      Option.is_some(now.input.question)
      && Option.is_some(old.input.question)
      && String.equal(key, k)
      && Request.same_input(old.input, now.input)
    /* Only a single-cell slide request with the same input continues the
       in-flight evaluation's budget. */
    | (None, _)
    | (Some(_), _) => false
    };
  if (!continuing) {
    eval_remaining := eval_timeout_ms;
  } else if (Option.is_some(eval_timeout_id^)) {
    eval_remaining :=
      Int.max(
        0,
        eval_remaining^
        - Float.to_int(Util.JsUtil.precise_timestamp() -. eval_started^),
      );
  };
  clear_timeouts();
  let (batch, callbacks) =
    supersede(
      running,
      batch,
      {
        on_checked,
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
  let latest = {
    request,
    callbacks,
    ack_retries: 0,
    repaired: false,
  };
  outstanding :=
    (
      switch (batch) {
      | [(_, { input: { question: Some(_), _ }, _ })] => Both
      | []
      | [(_, { input: { question: None, _ }, _ })]
      | [_, _, ..._] => ResultOnly
      }
    );
  latest_request := Some(latest);
  post_evaluate(get_worker(), latest.request);
  if (Option.is_none(check_timeout_id^)) {
    start_eval_timeout(latest);
    start_ack_timeout(~cold_start=false, latest);
  };
};
