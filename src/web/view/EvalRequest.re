/* Shared wiring for modes that evaluate cells on the worker: translates
 * worker keys back to mode positions and turns the worker's lifecycle
 * callbacks into EvalResult actions, which carry the request's number.
 * `dispatch` delivers one action to one position; `on_timeout` delivers the
 * one it is given for a timed-out batch (exercise modes mark every stitched
 * cell, not just the batch items). */
let request =
    (
      batch: WorkerServer.Request.batch,
      ~pos_of_key: WorkerServer.key => 'pos,
      ~dispatch: ('pos, EvalResult.Update.t) => unit,
      ~on_timeout: (EvalResult.Update.t, WorkerServer.Request.batch) => unit,
    )
    : unit => {
  let request_id = WorkerClient.upcoming_request();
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
        dispatch(
          pos_of_key(key),
          EvalResult.Update.UpdateResult(request_id, result),
        );
      }),
    ~on_timeout=on_timeout(UpdateResult(request_id, ResultFail(Timeout))),
    ~on_ack=
      List.iter(~f=((key, stream)) =>
        dispatch(
          pos_of_key(key),
          EvalResult.Update.UpdateStreamingEval(
            request_id,
            Language.IncrEval.outbox_of_completed(stream),
          ),
        )
      ),
    ~on_stream=(key, stream) =>
    dispatch(
      pos_of_key(key),
      EvalResult.Update.MergeStreamingEval(request_id, stream),
    )
  );
};
