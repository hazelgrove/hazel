let statics_and_elab: Exp.t => (Statics.Map.t, Exp.t);
let eval_info: (Statics.Map.t, Exp.t) => EvalInfo.t;
let prepare: Exp.t => (Exp.t, EvalInfo.t);
