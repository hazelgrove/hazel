let request:
  (
    WorkerServer.Request.batch,
    ~pos_of_key: WorkerServer.key => 'pos,
    ~dispatch: ('pos, EvalResult.Update.t) => unit
  ) =>
  unit;
