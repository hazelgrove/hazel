/* Shared wiring for modes that evaluate cells on the worker: translates
 * worker keys back to mode positions, wraps every callback in
 * EvalResult.Update.Answer(ticket, ...), and returns the ticket assigned to
 * each key in [batch] so the caller can store it in cell.result.asked. */
let request =
    (
      batch: WorkerServer.Request.batch,
      ~pos_of_key: WorkerServer.key => 'pos,
      ~dispatch: ('pos, EvalResult.Update.t) => unit,
    )
    : (WorkerServer.key => option(int)) => {
  let tickets = WorkerClient.issue_tickets(batch);
  let ticket_of = key => List.Assoc.find(tickets, key, ~equal=String.equal);
  let send = (key, action) =>
    Option.iter(ticket_of(key), ~f=id =>
      dispatch(pos_of_key(key), EvalResult.Update.Answer(id, action))
    );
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
        send(key, EvalResult.Update.UpdateResult(result));
      }),
    ~on_timeout=
      List.iter(~f=((key, _)) =>
        send(key, EvalResult.Update.UpdateResult(ResultFail(Timeout)))
      ),
    ~on_ack=
      List.iter(~f=((key, _)) =>
        send(key, EvalResult.Update.StartStreamingEval)
      ),
    ~on_stream=(key, stream) =>
    send(key, EvalResult.Update.MergeStreamingEval(stream))
  );
  ticket_of;
};
