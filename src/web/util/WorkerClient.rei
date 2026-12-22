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
  /* Posted with every piece, after the worker asked. */
  resent: bool,
};
let worker_coverage: unit => list(string);
let latest_request: ref(option(latest));
let late_slack_ms: float;
let max_postponements: int;
type deadline_check =
  | Expire
  | Postpone;
let check_deadline: (~late_ms: float, ~postponed: int) => deadline_check;

/* The pieces the worker holds: those of the last request posted to it. */
let held: Stdlib.Hashtbl.t(EvalPieces.hash, unit);
/* What the worker holds once it receives the request. */
let hold: WorkerServer.Request.t => unit;
/* The request as posted: its programs' layouts, and the pieces the worker
   doesn't hold ([full]: all of them). */
let posted_of: (~full: bool, WorkerServer.Request.t) => WorkerServer.Posted.t;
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
    ~on_ack: WorkerServer.ServerMessage.reuse_predictions => unit,
    ~on_stream:
      (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit
  ) =>
  unit;
