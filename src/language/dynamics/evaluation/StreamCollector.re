open Transition;

module CollectStreamEVMode =
  AccumulatingEVMode.Make({
    type t = EvaluatorState.t;
    let empty = EvaluatorState.empty;
    let combine = EvaluatorState.append;
  });

module CollectStreamTransition = Transition(CollectStreamEVMode);

/* `before` has the states of the steps that led to `d`, the last one first.
   They wait there, not on the stack, as each `let` of a program is a step. */
let rec collect_stream_state_for =
        (
          ~before: list(EvaluatorState.t)=[],
          stream: IncrEval.outbox(EvaluatorState.t),
          d: DHExp.t,
        )
        : EvaluatorState.t => {
  let finish = state =>
    List.fold(before, ~init=state, ~f=(state, req_state) =>
      EvaluatorState.append(req_state, state)
    );
  let id = DHExp.rep_id(d);
  switch (Id.Map.find(stream.completed.entries, id)) {
  | Some(entry) =>
    let state = EvaluatorState.rebase(entry.state);
    let state = EvaluatorState.add_incr_entry(state, id, entry);
    finish(state);
  | None =>
    switch (stream.current) {
    /* Id.invalid is shared by all Exp.temp nodes (probes off). Matching it
     * here collides with temps this walk itself creates and truncates
     * collection — streamed results appear to go backwards. */
    | Some({ id: current_id, state })
        when Id.equal(id, current_id) && !Id.equal(current_id, Id.invalid) =>
      finish(EvaluatorState.rebase(state))
    | Some(_)
    | None =>
      switch (d.term) {
      /* What a `let` steps to is a closure around its body. All that its rule
         (CompleteClosure) needs is the body, so go on with that. */
      | Closure(_, body) =>
        collect_stream_state_for(
          ~before=[EvaluatorState.empty, ...before],
          stream,
          body,
        )
      | _ =>
        let (req_state, rule) =
          CollectStreamTransition.transition(
            (~in_closure=?, _env, child) => {
              ignore(in_closure);
              (collect_stream_state_for(stream, child), Indet);
            },
            ~mode=`Environment,
            ~targets=Sample.no_targets,
            Builtins.env_init,
            d,
          );
        switch (rule) {
        | Step({ expr, is_value: false, _ }) =>
          collect_stream_state_for(
            ~before=[req_state, ...before],
            stream,
            expr,
          )
        | Step({ is_value: true, _ })
        | Constructor
        | Value
        | Indet => finish(req_state)
        };
      }
    }
  };
};

let collect_stream_state =
    (stream: IncrEval.outbox(EvaluatorState.t), d: DHExp.t): EvaluatorState.t => {
  let state = collect_stream_state_for(stream, d);
  {
    ...state,
    incr_eval: {
      ...state.incr_eval,
      entries:
        Id.Map.merge_skewed(
          state.incr_eval.entries,
          stream.completed.entries,
          ~combine=(~key as _, existing, _streamed) =>
          existing
        ),
    },
  };
};
