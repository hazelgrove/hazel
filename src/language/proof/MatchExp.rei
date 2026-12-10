[@deriving (show({with_path: false}), sexp, yojson)]
type match_ctx = list((string, (Typ.t, option(Exp.t))));
let match_ctx_has: (match_ctx, string) => bool;
type alphas = list((string, string));
let are_alpha_equiv: (alphas, string, string) => bool;
let is_in_alphas_l: (alphas, string) => bool;
let match_any: (match_ctx, Any.t, Any.t) => option(unit);
let match_pat: (Pat.t, Pat.t) => option(alphas);
let match_typ: (Typ.t, Typ.t) => option(unit);
let match_tpat: (TPat.t, TPat.t) => option(unit);
let substitute_exp: (match_ctx, Exp.t) => Exp.t;
let match_exp:
  (
    ~info_map: Statics.Map.t,
    ~alphas: alphas=?,
    ~exp_env: Environment.t(Exp.t),
    ~exp_r_ctx: match_ctx,
    Exp.t,
    Exp.t
  ) =>
  option(match_ctx);
