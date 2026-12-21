let elaborate: Language.Exp.t => Language.Exp.t;
let evaluate: Language.Exp.t => Language.Exp.t;
let elab_and_eval_info:
  Language.Exp.t => (Language.Exp.t, Language.EvalInfo.t);
let evaluate_elab: Language.Exp.t => Language.Exp.t;
let evaluate_elab_incr:
  (~eval_info: Language.EvalInfo.t, Language.Exp.t) => Language.Exp.t;
let evaluate_with_tests:
  Language.Exp.t => (Language.Exp.t, Language.TestResults.t);
