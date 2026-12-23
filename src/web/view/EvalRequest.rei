let request:
  (
    WorkerServer.Request.batch,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~dispatch: ('pos, EvalResult.Update.t) => unit,
    ~on_timeout: (EvalResult.Update.t, WorkerServer.Request.batch) => unit
  ) =>
  unit;
