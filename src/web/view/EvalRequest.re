type t = {
  mutable request_id: option(int),
  mutable batch: WorkerServer.Request.batch,
};

let mk = (): t => {
  request_id: None,
  batch: [],
};

let reserve = t => {
  let request_id =
    switch (t.request_id) {
    | Some(request_id) => request_id
    | None => WorkerClient.new_request_id()
    };
  t.request_id = Some(request_id);
  request_id;
};
let queue = (t, key, value) => {
  let request_id = reserve(t);
  t.batch = t.batch @ [(key, value)];
  request_id;
};

let send =
    (
      ~schedule=(_, f) => f(),
      ~checked=(_, _) => (),
      t,
      ~pos_of_key,
      ~dispatch,
    ) =>
  switch (t.request_id) {
  | None => ()
  | Some(request_id) =>
    let answer = (key, action) =>
      dispatch(
        pos_of_key(key),
        EvalResult.Update.Answer(request_id, action),
      );
    schedule(request_id, () =>
      WorkerClient.request(
        ~request_id,
        ~on_checked=(_, reply) => checked(request_id, reply),
        t.batch,
        ~on_result=
          (~value_answer, results) =>
            List.iter(results, ~f=((key, result)) =>
              answer(
                key,
                switch (result, value_answer) {
                | (Ok((result, state)), Some(reply)) =>
                  SlideValue(
                    {
                      result,
                      state,
                    },
                    reply,
                  )
                | (Ok((result, state)), None) =>
                  UpdateResult(
                    ResultOk({
                      result,
                      state,
                    }),
                  )
                | (Error(e), _) => UpdateResult(ResultFail(e))
                },
              )
            ),
        ~on_timeout=
          List.iter(~f=((key, _)) =>
            answer(key, UpdateResult(ResultFail(Timeout)))
          ),
        ~on_ack=
          List.iter(~f=((key, value: WorkerProgram.value)) =>
            if (Option.is_none(value.input.question)) {
              answer(key, StartStreamingEval);
            }
          ),
        ~on_stream=(key, stream) => answer(key, MergeStreamingEval(stream)),
      )
    );
  };
