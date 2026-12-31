/* Whether the pattern of a filter, in the environment [fenv] of its
   definition, matches an expression in the environment [denv]. */
let matches_exp:
  (~denv: Environment.t(Exp.t), Exp.t, ~fenv: Environment.t(Exp.t), Exp.t) =>
  bool;
let is_filter_value: (Environment.t(Exp.t), Exp.t) => bool;
