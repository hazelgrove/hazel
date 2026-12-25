open Transition;

let reusable_entry =
    (
      ~same_program_term: IncrEval.same_program_term,
      ~prev: EvaluatorState.incr_eval,
      ~eval_info: EvalInfo.t,
      ~reuse_map: IncrEval.reuse_map,
      ~ascribed: option(Typ.t),
      d: DHExp.t,
    )
    : option(IncrEval.entry(EvaluatorState.t)) =>
  IncrEval.reuse_check(
    ~same_program_term,
    ~prev,
    ~reuse_map,
    ~eval_info,
    ~ascribed,
    ~id=DHExp.rep_id(d),
  );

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
        | EvaluatorState.RecordPatMatch({ pat, rhs, _ }) =>
          let source_id = DHExp.rep_id(rhs);
          IncrEval.update_maps_after_binding(
            ~rhs_reused=rhs_reused(source_id),
            ~source_id,
            pat,
            ~reuse_map,
          );
        | RecordTest(_)
        | RecordStackFrame(_)
        | RecordTheorem(_)
        | RecordPrint(_) => reuse_map
        },
    ~init=reuse_map,
    effects,
  );

let rec reuse_pass_for =
        (
          ~same_program_term: IncrEval.same_program_term,
          ~prev: EvaluatorState.incr_eval,
          ~eval_info: EvalInfo.t,
          ~reuse_map: IncrEval.reuse_map,
          ~ascribed: option(Typ.t)=None,
          d: DHExp.t,
        )
        : IncrEval.t(EvaluatorState.t) => {
  let reuse_pass_for = reuse_pass_for(~same_program_term, ~prev, ~eval_info);
  let id = DHExp.rep_id(d);
  switch (
    reusable_entry(
      ~same_program_term,
      ~prev,
      ~eval_info,
      ~reuse_map,
      ~ascribed,
      d,
    )
  ) {
  | Some(entry) => IncrEval.add_entry(id, entry, IncrEval.empty)
  | None =>
    let (req_stream, rule) =
      ReusePassTransition.transition(
        (~in_closure=?, _env, child) => {
          ignore(in_closure);
          (reuse_pass_for(~reuse_map, child), Indet);
        },
        ~mode=`Environment,
        ~targets=eval_info.targets,
        Builtins.env_init,
        d,
      );
    switch (rule) {
    | Step({ expr, side_effects, kind, is_value: false })
        when stays_in_place(kind) =>
      let reuse_map =
        update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(req_stream.entries, source_id),
          ~reuse_map,
          side_effects,
        );
      IncrEval.add_stream(
        req_stream,
        reuse_pass_for(
          ~reuse_map,
          ~ascribed=pushed_ascription(kind, d),
          expr,
        ),
      );
    | Step(_)
    | Constructor
    | Value
    | Indet => req_stream
    };
  };
};

let reuse_pass =
    (
      ~same_program_term: IncrEval.same_program_term=IncrEval.same_program_term(),
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: IncrEval.reuse_map=IncrEval.clean_reuse_map_of_env(env),
      d: DHExp.t,
    )
    : IncrEval.t(EvaluatorState.t) =>
  reuse_pass_for(~same_program_term, ~prev, ~eval_info, ~reuse_map, d);
