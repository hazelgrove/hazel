type t = ref(option(WorkerServer.Request.t));

let mk = (): t => ref(None);

let queue = (t: t, key, value) => {
  let (request_id, batch) =
    switch (t^) {
    | Some({ request_id, batch }) => (request_id, batch)
    | None => (WorkerClient.new_request_id(), [])
    };
  /* The last pass over a cell owns its entry. */
  t :=
    Some({
      request_id,
      batch: List.Assoc.add(batch, ~equal=String.equal, key, value),
    });
  request_id;
};

let send = (t: t, ~pos_of_key, ~asked, ~dispatch) =>
  switch (t^) {
  | None => ()
  | Some({ request_id, batch }) =>
    let answer = (key, action) =>
      dispatch(
        pos_of_key(key),
        EvalResult.Update.Answer(request_id, action),
      );
    WorkerClient.request(
      {
        request_id,
        batch: List.rev(batch),
      },
      ~keep=
        (key, owner_id) =>
          Option.equal(Int.equal, asked(pos_of_key(key)), Some(owner_id)),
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
      ~on_stream=(key, stream) => answer(key, MergeStreamingEval(stream)),
    );
  };
