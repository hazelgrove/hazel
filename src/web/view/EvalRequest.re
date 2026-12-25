type t = {
  mutable request_id: option(int),
  mutable batch: WorkerServer.Request.batch,
};

let mk = (): t => {
  request_id: None,
  batch: [],
};

let queue = (t, key, value) => {
  let request_id =
    switch (t.request_id) {
    | Some(request_id) => request_id
    | None => WorkerClient.new_request_id()
    };
  t.request_id = Some(request_id);
  t.batch = t.batch @ [(key, value)];
  request_id;
};

let send = (t, ~pos_of_key, ~dispatch) =>
  switch (t.request_id) {
  | None => ()
  | Some(request_id) =>
    let answer = (key, action) =>
      dispatch(
        pos_of_key(key),
        EvalResult.Update.Answer(request_id, action),
      );
    WorkerClient.request(
      ~request_id,
      t.batch,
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
            UpdateStreamingEval(
              Language.IncrEval.outbox_of_completed(stream),
            ),
          )
        ),
      ~on_stream=(key, stream) =>
      answer(key, MergeStreamingEval(stream))
    );
  };
