/* Browser boot selects Slides after creating a worker. A failed startup
   selects Unavailable. Tests and tools start in Local. */
type slide_mode =
  | Local
  | Slides
  | Unavailable;
let slide_mode: ref(slide_mode);
type callbacks = {
  on_checked: (string, option(Haz3lcore.PageReply.t)) => unit,
  on_result:
    (~value_answer: option(Haz3lcore.PageReply.t), WorkerServer.Response.t) =>
    unit,
  on_timeout: WorkerServer.Request.batch => unit,
  on_ack: WorkerServer.Request.batch => unit,
  on_stream:
    (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit,
};
type latest = {
  request: WorkerServer.Request.t,
  callbacks,
  ack_retries: int,
  repaired: bool,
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
/* Drops the request in flight, and lets every cell that still waits for an
   answer ask again when it is next calculated (EvalResult.must_ask_again).

   To be called by whatever replaces cells of the page other than by editing
   them, if
   - a cell that waits can leave the page and come back as it was: undo and
     redo (History), a crash (CrashHandling), another slide or mode. Its
     request may have been overtaken meanwhile, and it would wait for ever; or
   - a cell can go for good, or its key pass to another: [supersede] would
     carry the key along, and the page wait for a program it no longer has.
   A reset or an edit that keeps the keys needs none: the new cells ask under
   the same keys. */
/* Pass ~keep=true only when history restores the same cells. */
let cancel: (~keep: bool=?, unit) => unit;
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
    ~on_checked: (string, option(Haz3lcore.PageReply.t)) => unit=?,
    WorkerServer.Request.batch,
    ~on_result:
      (
        ~value_answer: option(Haz3lcore.PageReply.t),
        WorkerServer.Response.t
      ) =>
      unit,
    ~on_timeout: WorkerServer.Request.batch => unit,
    ~on_ack: WorkerServer.Request.batch => unit,
    ~on_stream:
      (WorkerServer.key, WorkerServer.ServerMessage.stream_update) => unit
  ) =>
  unit;
