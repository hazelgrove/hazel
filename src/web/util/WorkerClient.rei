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
let worker_coverage: unit => list(string);
let latest_request: ref(option(latest));
let eval_timeout_ms: int;
let late_slack_ms: float;
let max_postponements: int;
type deadline_check =
  | Expire
  | Postpone;
let check_deadline: (~late_ms: float, ~postponed: int) => deadline_check;
let cancel: unit => unit;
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
let setup_worker_message_handler:
  WorkerServer.Js.t(
    Js_of_ocaml.Worker.worker(
      WorkerServer.Active.request,
      WorkerServer.Active.response,
    ),
  ) =>
  unit;
let create_worker:
  ref(
    string =>
    WorkerServer.Js.t(
      Js_of_ocaml.Worker.worker(
        WorkerServer.Active.request,
        WorkerServer.Active.response,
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
