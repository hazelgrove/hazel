[@deriving (show({with_path: false}), sexp, yojson)]
type t = Exp.t;

let fold = (env: Environment.t(Exp.t), e: Exp.t): t =>
  Definitions.fold(env, Substitution.in_exp(Environment.empty, e));

let as_written = (e: Exp.t): t => e;

let exp = (shown: t): Exp.t => shown;

let generalize =
    (
      ~statics: ProofStatics.t,
      ~env: Environment.t(Exp.t),
      ~index: int,
      selector: t,
      target: Occurrence.t,
      goal: Exp.t,
    )
    : (t, int) =>
  Occurrence.generalize(~statics, ~env, ~index, selector, target, goal);
