[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  name: string,
  rule: ProofRule.t,
  exp: Exp.t,
  is_captured: bool,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = list(entry);
let add_exp: (string, Exp.t, t) => list(entry);
let of_ctx: (~builtins: t, ~env: Environment.t(Exp.t), Ctx.t) => t;
let lookup_rule: (string, t) => option(ProofRule.t);
