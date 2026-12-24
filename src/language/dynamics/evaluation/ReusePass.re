open Transition;

let reusable_entry =
    (
      ~same_elab: IncrEval.same_elab,
      ~prev: EvaluatorState.incr_eval,
      ~eval_info: EvalInfo.t,
      ~reuse_map: IncrEval.reuse_map,
      ~ascribed: option(Typ.t),
      d: DHExp.t,
    )
    : option(IncrEval.entry(EvaluatorState.t)) =>
  IncrEval.reuse_check(
    ~same_elab,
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

/* `before` has what the steps that led to `d` reuse, the last one first. They
   wait there, not on the stack, as each `let` of a program is a step. */
let rec reuse_pass_for =
        (
          ~same_elab: IncrEval.same_elab,
          ~prev: EvaluatorState.incr_eval,
          ~eval_info: EvalInfo.t,
          ~reuse_map: IncrEval.reuse_map,
          ~ascribed: option(Typ.t)=None,
          ~before: list(IncrEval.t(EvaluatorState.t))=[],
          d: DHExp.t,
        )
        : IncrEval.t(EvaluatorState.t) => {
  let finish = stream =>
    List.fold(before, ~init=stream, ~f=(stream, req_stream) =>
      IncrEval.add_stream(req_stream, stream)
    );
  let id = DHExp.rep_id(d);
  switch (
    reusable_entry(~same_elab, ~prev, ~eval_info, ~reuse_map, ~ascribed, d)
  ) {
  | Some(entry) => finish(IncrEval.add_entry(id, entry, IncrEval.empty))
  | None =>
    switch (d.term) {
    /* What a `let` steps to is a closure around its body. All that its rule
       (CompleteClosure) needs is the body, so go on with that. */
    | Closure(_, body) =>
      reuse_pass_for(~same_elab, ~prev, ~eval_info, ~reuse_map, ~before, body)
    | _ =>
      let (req_stream, rule) =
        ReusePassTransition.transition(
          (~in_closure=?, _env, child) => {
            ignore(in_closure);
            (
              reuse_pass_for(~same_elab, ~prev, ~eval_info, ~reuse_map, child),
              Indet,
            );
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
            ~rhs_reused=
              source_id => Id.Map.mem(req_stream.entries, source_id),
            ~reuse_map,
            side_effects,
          );
        reuse_pass_for(
          ~same_elab,
          ~prev,
          ~eval_info,
          ~reuse_map,
          ~ascribed=pushed_ascription(kind, d),
          ~before=[req_stream, ...before],
          expr,
        );
      | Step(_)
      | Constructor
      | Value
      | Indet => finish(req_stream)
      };
    }
  };
};

let reuse_pass =
    (
      ~same_elab: IncrEval.same_elab=IncrEval.same_elab(),
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: IncrEval.reuse_map=IncrEval.clean_reuse_map_of_env(env),
      d: DHExp.t,
    )
    : IncrEval.t(EvaluatorState.t) =>
  reuse_pass_for(~same_elab, ~prev, ~eval_info, ~reuse_map, d);
