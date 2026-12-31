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

/* Evaluate and return both the result and test results */
let evaluate_with_tests = (exp: Exp.t): (Exp.t, TestResults.t) => {
  let (result, state) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborate(exp));
  let test_results = TestResults.mk_results(EvaluatorState.get_tests(state));
  (result, test_results);
};
