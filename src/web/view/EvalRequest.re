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
  /* The last pass over a cell owns its entry. */
  t.batch = List.Assoc.add(t.batch, ~equal=String.equal, key, value);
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
      List.rev(t.batch),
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
      ~on_ack=List.iter(~f=((key, _)) => answer(key, StartStreamingEval)),
      ~on_stream=(key, stream) =>
      answer(key, MergeStreamingEval(stream))
    );
  };
