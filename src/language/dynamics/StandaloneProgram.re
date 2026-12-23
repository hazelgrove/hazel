/* A whole program evaluated on its own, outside the editor: statics and
   elaboration with the default settings and the builtins context, then the
   eval info the editor's first run of it would have (every probe on, no
   targets). The one place the CLI (`hazel bench-eval`), the evaluator
   tests and the performance report's harnesses (bench/) set this up, so
   that what they evaluate cannot drift apart. */

let statics_and_elab = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
  Statics.mk(
    CoreSettings.on,
    Builtins.ctx_init(Some(Operators.default_mode)),
    exp,
  );

let eval_info = (info_map: Statics.Map.t, elab: Exp.t): EvalInfo.t =>
  EvalInfo.of_info_map(
    ~probe_all=CoreSettings.on.probe_all,
    ~targets=Id.Map.empty,
    ~program=elab,
    info_map,
  );

/* The elaborated program and its eval info. */
let prepare = (exp: Exp.t): (Exp.t, EvalInfo.t) => {
  let (info_map, elab) = statics_and_elab(exp);
  (elab, eval_info(info_map, elab));
};
