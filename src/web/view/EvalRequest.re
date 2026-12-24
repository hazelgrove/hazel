/* Shared wiring for modes that evaluate cells on the worker: translates
 * worker keys back to mode positions and turns the worker's lifecycle
 * callbacks into EvalResult actions, each an Answer to this request.
 * `dispatch` delivers one action to one position. */
let request =
    (
      batch: WorkerServer.Request.batch,
      ~pos_of_key: WorkerServer.key => 'pos,
      ~dispatch: ('pos, EvalResult.Update.t) => unit,
    )
    : unit => {
  let request_id = WorkerClient.upcoming_request();
  let answer = (key, action) =>
    dispatch(pos_of_key(key), EvalResult.Update.Answer(request_id, action));
  WorkerClient.request(
    batch,
    ~on_result=
      List.iter(~f=((key, result)) =>
        answer(
          key,
          UpdateResult(
            switch (result) {
            | Ok((r, s)) =>
              ResultOk({
                result: r,
                state: s,
              })
            | Error(e) => ResultFail(e)
            },
          ),
        )
      ),
    ~on_timeout=
      List.iter(~f=((key, _)) =>
        answer(key, UpdateResult(ResultFail(Timeout)))
      ),
    ~on_ack=
      List.iter(~f=((key, stream)) =>
        answer(
          key,
          UpdateStreamingEval(Language.IncrEval.outbox_of_completed(stream)),
        )
      ),
    ~on_stream=(key, stream) =>
    answer(key, MergeStreamingEval(stream))
  );
};
