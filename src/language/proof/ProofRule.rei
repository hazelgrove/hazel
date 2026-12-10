[@deriving (show({with_path: false}), sexp, yojson)]
type conclusion =
  | Equality(Exp.t, Exp.t)
  | Other(Exp.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  bindings: list(Ctx.entry),
  conclusion,
};
let exp_to_rule: Exp.t => t;
let rule_to_exp: t => Exp.t;
let rule_to_typ: t => Typ.t;
let conclusion_exp: t => Exp.t;
let get_empty_bindings:
  list(Ctx.entry) => list((Var.t, (TermBase.typ_t, option('a))));
let can_eq:
  (~info_map: Statics.Map.t, ~env: Environment.t(Exp.t), t, Exp.t) =>
  (option(Exp.t), option(Exp.t));
let is_active:
  (~info_map: Statics.Map.t, ~env: Environment.t(Exp.t), t, Exp.t) => bool;
let get_coctx: (Ctx.t, Typ.t, t) => CoCtx.t;
