type callbacks = {
  on_result: WorkerServer.Response.t => unit,
  on_timeout: WorkerServer.Request.batch => unit,
  on_ack: WorkerServer.Request.batch => unit,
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
/* Per-cell tickets for queued evaluations across all modes.
   A ticket stays live until its final Answer is consumed, its key is
   superseded by a newer request, or cancel() drops in-flight work. */
let issue_tickets:
  WorkerServer.Request.batch => list((WorkerServer.key, int));
let abandoned: int => bool;
let consumed: int => unit;
let cancel: unit => unit;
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
    ~on_ack: WorkerServer.Request.batch => unit,
    ~on_stream:
      (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit
  ) =>
  unit;
