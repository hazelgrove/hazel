/* Shared wiring for modes that evaluate cells on the worker: translates
 * worker keys back to mode positions and turns the worker's lifecycle
 * callbacks into EvalResult actions. `dispatch` delivers one action to one
 * position. Only the cells in a batch are waiting for it. Other cells
 * can already have results that a timeout would discard. */
let request =
    (
      batch: WorkerServer.Request.batch,
      ~pos_of_key: WorkerServer.key => 'pos,
      ~dispatch: ('pos, EvalResult.Update.t) => unit,
    )
    : unit =>
  WorkerClient.request(
    batch,
    ~on_result=
      List.iter(~f=((key, result)) => {
        let result: Language.ProgramResult.t(Language.ProgramResult.inner) =
          switch (result) {
          | Ok((r, s)) =>
            ResultOk({
              result: r,
              state: s,
            })
          | Error(e) => ResultFail(e)
          };
        dispatch(pos_of_key(key), EvalResult.Update.UpdateResult(result));
      }),
    ~on_timeout=
      List.iter(~f=((key, _)) =>
        dispatch(
          pos_of_key(key),
          EvalResult.Update.UpdateResult(ResultFail(Timeout)),
        )
      ),
    ~on_ack=
      List.iter(~f=((key, _)) =>
        dispatch(pos_of_key(key), EvalResult.Update.StartStreamingEval)
      ),
    ~on_stream=(key, stream) =>
    dispatch(pos_of_key(key), EvalResult.Update.MergeStreamingEval(stream))
  );
