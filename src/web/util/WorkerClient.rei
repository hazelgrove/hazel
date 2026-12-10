let name: string;
let ack_timeout_ms: int;
let ack_cold_start_timeout_ms: int;
let max_ack_retries: int;
let eval_timeout_ms: int;
type callbacks = {
  on_result: WorkerServer.Response.t => unit,
  on_timeout: WorkerServer.Request.batch => unit,
  on_ack: WorkerServer.ServerMessage.reuse_predictions => unit,
  on_stream:
    (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit,
};
type latest = {
  request: WorkerServer.Request.t,
  callbacks,
  ack_retries: int,
};
let live_coverage: ref(option(string));
let retired_coverage: ref(list(string));
let worker_coverage: unit => list(string);
let next_request_id: ref(int);
let latest_request: ref(option(latest));
let ack_timeout_id: ref(option(Js_of_ocaml.Dom_html.timeout_id));
let eval_timeout_id: ref(option(Js_of_ocaml.Dom_html.timeout_id));
let clear_timer: ref(option(Js_of_ocaml.Dom_html.timeout_id)) => unit;
let clear_timeouts: unit => unit;
let late_slack_ms: float;
let grace_ms: int;
let max_postponements: int;
type deadline_check =
  | Expire
  | Postpone;
let check_deadline: (~late_ms: float, ~postponed: int) => deadline_check;
let set_deadline:
  (
    ref(option(Js_of_ocaml.Dom_html.timeout_id)),
    ~delay_ms: int,
    unit => unit
  ) =>
  unit;
let with_latest: (int, latest => unit) => unit;
let post_evaluate:
  (
    Js_of_ocaml.Js.t({
      ..
      postMessage: WorkerServer.Active.request => Js_of_ocaml.Js.meth('res),
    }),
    WorkerServer.Request.t
  ) =>
  'res;
let fail_latest: latest => unit;
let cancel: unit => unit;
let setup_worker_message_handler:
  Js_of_ocaml.Js.t({
    ..
    onmessage:
      Js_of_ocaml.Js.gen_prop({
        ..
        set:
          Js_of_ocaml.Dom.event_listener(
            'a,
            Js_of_ocaml__.Js.t({
              ..
              _type:
                Js_of_ocaml__.Js.readonly_prop(
                  Js_of_ocaml__.Js.t(Js_of_ocaml__.Js.js_string),
                ),
              currentTarget:
                Js_of_ocaml__.Js.readonly_prop(
                  Js_of_ocaml__.Js.opt(Js_of_ocaml__.Js.t('b)),
                ),
              data:
                Js_of_ocaml.Js.gen_prop({
                  ..
                  get: WorkerServer.Active.response,
                }),
              srcElement:
                Js_of_ocaml__.Js.readonly_prop(
                  Js_of_ocaml__.Js.opt(Js_of_ocaml__.Js.t('b)),
                ),
              target:
                Js_of_ocaml__.Js.readonly_prop(
                  Js_of_ocaml__.Js.opt(Js_of_ocaml__.Js.t('b)),
                ),
            }),
          ) =>
          unit,
      }),
  }) =>
  unit;
let init_worker:
  unit =>
  WorkerServer.Js.t(
    Js_of_ocaml.Worker.worker(
      WorkerServer.Active.request,
      WorkerServer.Active.response,
    ),
  );
let worker_ref:
  ref(
    option(
      WorkerServer.Js.t(
        Js_of_ocaml.Worker.worker(
          WorkerServer.Active.request,
          WorkerServer.Active.response,
        ),
      ),
    ),
  );
let get_worker:
  unit =>
  WorkerServer.Js.t(
    Js_of_ocaml.Worker.worker(
      WorkerServer.Active.request,
      WorkerServer.Active.response,
    ),
  );
let restart_worker: unit => unit;
let start_eval_timeout: latest => unit;
let start_ack_timeout: (~cold_start: bool, latest) => unit;
let supersede:
  (option(latest), WorkerServer.Request.batch, callbacks) =>
  (WorkerServer.Request.batch, callbacks);
let request:
  (
    WorkerServer.Request.batch,
    ~on_result: WorkerServer.Response.t => unit,
    ~on_timeout: WorkerServer.Request.batch => unit,
    ~on_ack: WorkerServer.ServerMessage.reuse_predictions => unit,
    ~on_stream:
      (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit
  ) =>
  unit;
