[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  ctx: Ctx.t,
  env: Environment.t(Exp.t),
};
let of_ctx_and_env: (Ctx.t, Environment.t(Exp.t)) => t;
let add_from_pattern: (t, Pat.t, Typ.t) => t;
let add_hypothesis: (t, Var.t, Exp.t) => (t, Binding.t);
let get_ctx: t => Ctx.t;
let ctx_for_new_term: t => Ctx.t;
let get_env: t => Environment.t(Exp.t);
