open Language;
open Util;

let statics_and_elab = StandaloneProgram.statics_and_elab;

let elaborate = (exp: Exp.t): Exp.t => snd(statics_and_elab(exp));

/* The result, which keeps its closures: print it with Print.print */
let evaluate = (exp: Exp.t): Exp.t => {
  let (result, _) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborate(exp));
  result;
};

/* Eval-only entry points for `hazel bench-eval`: parse/statics excluded. */
let elab_and_eval_info = StandaloneProgram.prepare;

let evaluate_elab = (elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

let evaluate_elab_incr = (~eval_info: EvalInfo.t, elab: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab));

/* Evaluate with a probe_map to collect probe samples.
 * The probe_map tells the evaluator which expressions to record. */
let evaluate_with_probe_map =
    (~sample_map: Id.Map.t(Sample.capture_spec), exp: Exp.t)
    : (Exp.t, Sample.Map.t) => {
  let elaborated = elaborate(exp);
  let (result, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(sample_map),
      ~env=Builtins.env_init,
      elaborated,
    );
  (result, state.probes);
};

/* Evaluate and return both the result and test results */
let evaluate_with_tests = (exp: Exp.t): (Exp.t, TestResults.t) => {
  let (result, state) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborate(exp));
  let test_results = TestResults.mk_results(EvaluatorState.get_tests(state));
  (result, test_results);
};
