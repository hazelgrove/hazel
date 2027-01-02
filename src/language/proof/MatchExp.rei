[@deriving (show({ with_path: false }), sexp, yojson)]
type match_ctx = list((string, (Typ.t, option(Exp.t))));
type alphas = list((string, string));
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

let matches_pattern: (~env: Environment.t(Exp.t)=?, Exp.t, Exp.t) => bool;
