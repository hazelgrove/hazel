open Transition;

module ReusePassEVMode =
  AccumulatingEVMode.Make({
    type t = IncrEval.t(EvaluatorState.t);
    let empty = IncrEval.empty;
    let combine = IncrEval.add_stream;
  });

module ReusePassTransition = Transition(ReusePassEVMode);

let update_reuse_map_after_effects =
    (
      ~rhs_reused: Id.t => bool,
      ~reuse_map: IncrEval.reuse_map,
      effects: list(EvaluatorState.effect),
    )
    : IncrEval.reuse_map =>
  List.fold_left(
    ~f=
      (reuse_map, effect) =>
        switch (effect) {
        | EvaluatorState.RecordPatMatch({pat, rhs, _}) =>
          let source_id = DHExp.rep_id(rhs);
          IncrEval.update_maps_after_binding(
            ~rhs_reused=rhs_reused(source_id),
            ~source_id,
            pat,
            ~reuse_map,
          );
        | _ => reuse_map
        },
    ~init=reuse_map,
    effects,
  );

let rec reuse_pass_for =
        (
          ~reuse_check,
          ~eval_info: EvalInfo.t,
          ~reuse_map: IncrEval.reuse_map,
          d: DHExp.t,
        )
        : IncrEval.t(EvaluatorState.t) => {
  let id = DHExp.rep_id(d);
  switch (reuse_check(~reuse_map, ~id, d)) {
  | Some(entry) => IncrEval.add_entry(id, entry, IncrEval.empty)
  | None =>
    let (req_stream, rule) =
      ReusePassTransition.transition(
        (~in_closure=?, _env, child) => {
          ignore(in_closure);
          (
            reuse_pass_for(~reuse_check, ~eval_info, ~reuse_map, child),
            Indet,
          );
        },
        ~mode=`Environment,
        ~targets=eval_info.targets,
        Builtins.env_init,
        d,
      );
    switch (rule) {
    /* A directly visible function can step even in this non-evaluating
     * pass. As in the evaluator, its body is outside the cache. */
    | Step({kind: TypFunAp | FunAp, _}) => req_stream
    | Step({expr, side_effects, is_value: false, _}) =>
      let reuse_map =
        update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(req_stream.entries, source_id),
          ~reuse_map,
          side_effects,
        );
      IncrEval.add_stream(
        req_stream,
        reuse_pass_for(~reuse_check, ~eval_info, ~reuse_map, expr),
      );
    | Step({is_value: true, _})
    | Constructor
    | Value
    | Indet => req_stream
    };
  };
};

let reuse_pass =
    (
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: IncrEval.reuse_map=IncrEval.clean_reuse_map_of_env(env),
      d: DHExp.t,
    )
    : IncrEval.t(EvaluatorState.t) => {
  let reuse_check =
    IncrEval.make_reuse_check(~prev, ~eval_info, ~call_stack=CallStack.empty);
  reuse_pass_for(~reuse_check, ~eval_info, ~reuse_map, d);
};
