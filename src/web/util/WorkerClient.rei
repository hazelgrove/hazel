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
/* Runs the function on the in-flight request if it still has this id. */
let with_latest: (int, latest => unit) => unit;
let cancel: unit => unit;
/* A number for a new request. */
let new_request_id: unit => int;
/* Whether the page has cancelled since this request. */
let is_abandoned: int => bool;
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
let supersede:
  (option(latest), WorkerServer.Request.batch, callbacks) =>
  (WorkerServer.Request.batch, callbacks);
let request:
  (
    ~request_id: int,
    WorkerServer.Request.batch,
    ~on_result: WorkerServer.Response.t => unit,
    ~on_timeout: WorkerServer.Request.batch => unit,
    ~on_ack: WorkerServer.ServerMessage.reuse_predictions => unit,
    ~on_stream:
      (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit
  ) =>
  unit;
