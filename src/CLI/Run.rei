let evaluate: Language.Exp.t => (Language.Statics.Map.t, Language.Exp.t);
let elab_and_eval_info:
  Language.Exp.t => (Language.Exp.t, Language.EvalInfo.t);
let evaluate_elab: Language.Exp.t => Language.Exp.t;
let evaluate_elab_incr:
  (~eval_info: Language.EvalInfo.t, Language.Exp.t) => Language.Exp.t;
let statics_and_elab:
  Language.Exp.t => (Language.Statics.Map.t, Language.Exp.t);
/* The results of the tests that evaluating an elaboration runs. */
let test_results: Language.Exp.t => Language.TestResults.t;
