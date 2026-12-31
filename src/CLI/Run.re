open Language;

let statics_and_elab = StandaloneProgram.statics_and_elab;

let elaborate = (exp: Exp.t): Exp.t => snd(statics_and_elab(exp));

let evaluate = exp => {
  let (infos, elab) = statics_and_elab(exp);
  (infos, fst(Evaluator.evaluate(~env=Builtins.env_init, elab)));
};

/* Eval-only entry points for `hazel bench-eval`: parse/statics excluded. */
let elab_and_eval_info = StandaloneProgram.prepare;

let evaluate_elab = (elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

let evaluate_elab_incr = (~eval_info: EvalInfo.t, elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab));

/* The results of the tests that evaluating `elab` runs. */
let test_results = (elab: Exp.t): TestResults.t => {
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  TestResults.mk_results(EvaluatorState.get_tests(state));
};
