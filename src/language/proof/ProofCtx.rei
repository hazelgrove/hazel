[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  name: string,
  rule: ProofRule.t,
  typ: Typ.t,
  exp: Exp.t,
  is_captured: bool,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = list(entry);
let add_exp: (string, Exp.t, t) => list(entry);
let of_env:
  (~builtins: list(entry), ~ctx: Ctx.t, Environment.t(Exp.t)) => list(entry);
let lookup_rule: (string, t) => option(ProofRule.t);
