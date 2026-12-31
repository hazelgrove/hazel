/* Shared wiring for modes that evaluate cells on the worker: collects what the
 * cells of one pass ask into one request. */
type t;
let mk: unit => t;
/* A cell can queue a program for a new request number. It also reports
 * the number it still expects, even when its inputs were unchanged. */
let queue: (t, WorkerServer.key) => CellEditor.Update.worker;
/* Sends the request, if a cell asked: translates worker keys back to mode
 * positions and turns the worker's lifecycle callbacks into EvalResult
 * actions, each an Answer to this request. `dispatch` delivers one action to
 * one position. */
let send:
  (
    t,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~dispatch: ('pos, EvalResult.Update.t) => unit
  ) =>
  unit;
