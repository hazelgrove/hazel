/* Shared wiring for modes that evaluate cells on the worker: collects what the
 * cells of one pass ask into one request. */
type t;
let mk: unit => t;
/* Adds a cell's program and gives the request's number, for the cell's
 * EvalResult to keep: it is taken with the first program, and every answer
 * that `send` dispatches bears it. */
let queue: (t, WorkerServer.key, WorkerServer.Request.value) => int;
/* Sends the request, if a cell asked: translates worker keys back to mode
 * positions and turns the worker's lifecycle callbacks into EvalResult
 * actions, each an Answer to this request. `dispatch` delivers one action to
 * one position. */
let send:
  (
    ~keep_other: (WorkerServer.key, int) => bool=?,
    t,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~asked: 'pos => option(int),
    ~dispatch: ('pos, EvalResult.Update.t) => unit
  ) =>
  unit;
let calculate_slide:
  (
    ~key: string,
    ~asked: WorkerServer.key => option(int),
    ~dispatch: EvalResult.Update.t => unit,
    ~settings: Language.CoreSettings.t,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~is_edited: bool,
    ~statics_mode: StaticsMode.t=?,
    ~ana: Language.Typ.t=?,
    CellEditor.Model.t
  ) =>
  CellEditor.Model.t;
