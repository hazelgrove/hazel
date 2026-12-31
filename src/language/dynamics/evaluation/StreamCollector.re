open Transition;

/* Use the transition's order, including module steps. A requirement
   and the step that follows it can each be the rest of a program. */
let append = (left, right) => {
  open Trampoline.Syntax;
  let.trampoline l = left;
  let.trampoline r = right;
  Trampoline.return(EvaluatorState.append(l, r));
};

module CollectStreamEVMode =
  AccumulatingEVMode.Make({
    type t = Trampoline.t(EvaluatorState.t);
    let empty = Trampoline.return(EvaluatorState.empty);
    let combine = append;
  });

module CollectStreamTransition = Transition(CollectStreamEVMode);

let rec collect_stream_state_for =
        (stream: IncrEval.outbox(EvaluatorState.t), d: DHExp.t)
        : Trampoline.t(EvaluatorState.t) => {
  let next = child =>
    Trampoline.Next(() => collect_stream_state_for(stream, child));
  let id = DHExp.rep_id(d);
  switch (Id.Map.find(stream.completed.entries, id)) {
  | Some(entry) => Trampoline.return(EvaluatorState.rebase(entry.state))
  | None =>
    switch (stream.current) {
    /* Id.invalid is shared by all Exp.temp nodes (probes off). Matching it
     * here collides with temps this walk itself creates and truncates
     * collection — streamed results appear to go backwards. */
    | Some({ id: current_id, state })
        when Id.equal(id, current_id) && !Id.equal(current_id, Id.invalid) =>
      Trampoline.return(EvaluatorState.rebase(state))
    | Some(_)
    | None =>
      let (req_state, rule) =
        CollectStreamTransition.transition(
          (~in_closure=?, _env, child) => {
            ignore(in_closure);
            (next(child), Indet);
          },
          ~mode=`Environment,
          ~targets=Sample.no_targets,
          Builtins.env_init,
          d,
        );
      switch (rule) {
      | Step({ expr, is_value: false, _ })
      | ModuleStep({ rest: expr, _ }) => append(req_state, next(expr))
      | Step({ is_value: true, _ })
      | Constructor
      | Value
      | Indet => req_state
      };
    }
  };
};

let collect_stream_state =
    (stream: IncrEval.outbox(EvaluatorState.t), d: DHExp.t): EvaluatorState.t => {
  let state = Trampoline.run(collect_stream_state_for(stream, d));
  {
    ...state,
    incr_eval: {
      ...state.incr_eval,
      entries: stream.completed.entries,
    },
  };
};
