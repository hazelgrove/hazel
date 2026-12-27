/* Shared wiring for modes that evaluate cells on the worker: collects what the
 * cells of one pass ask into one request. */
type t;
let mk: unit => t;
/* Claim the number before the editor places the probes to queue. */
let reserve: t => int;
/* Adds a cell's program and gives the request's number, for the cell's
 * EvalResult to keep: it is taken with the first program, and every answer
 * that `send` dispatches bears it. */
let queue: (t, WorkerServer.key, WorkerServer.Request.value) => int;
/* Sends the request, if a cell asked: translates worker keys back to mode
 * positions and turns the worker's lifecycle callbacks into EvalResult
 * actions, each an Answer to this request. `dispatch` delivers one action to
 * one position. */
let send:
  /* None ends a failed check. A check-only request has no value to wait for. */
  (
    ~schedule: (int, unit => unit) => unit=?,
    ~checked: (int, option(Haz3lcore.PageReply.t)) => unit=?,
    t,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~dispatch: ('pos, EvalResult.Update.t) => unit
  ) =>
  unit;
