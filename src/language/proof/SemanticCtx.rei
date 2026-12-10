[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  ctx: Ctx.t,
  env: Environment.t(Exp.t),
};
let free_name: (t, Var.t) => Var.t;
let of_ctx_and_env: (Ctx.t, Environment.t(Exp.t)) => t;
let add_entry: (t, Util.Id.t, Var.t, Typ.t, option(Exp.t)) => t;
let add_entry_free_name: (t, Var.t, Typ.t, option(Exp.t)) => (t, Binding.t);
let add_from_pattern: (t, Pat.t, Typ.t) => t;
let add_hypothesis: (t, Var.t, Exp.t) => (t, Binding.t);
let get_ctx: t => Ctx.t;
let get_env: t => Environment.t(Exp.t);
