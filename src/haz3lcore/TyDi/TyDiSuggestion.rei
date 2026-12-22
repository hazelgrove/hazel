[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy_all =
  | FromMissingShards;
[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy_common =
  | NewForm(Language.Typ.t)
  | FromCtx(Language.Typ.t)
  | FromCtxAp(Language.Typ.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy_exp =
  | Common(strategy_common);
[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy_pat =
  | Common(strategy_common)
  | FromCoCtx(Language.Typ.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy_typ =
  | NewForm
  | FromCtx;
[@deriving (show({ with_path: false }), sexp, yojson)]
type strategy =
  | Any(strategy_all)
  | Exp(strategy_exp)
  | Pat(strategy_pat)
  | Typ(strategy_typ);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tail_delim = {
  text: string,
  hole_before: bool,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  content: string,
  strategy,
  tail: list(tail_delim),
};
let flat_of_tail: list(tail_delim) => string;
let head_of: t => string;
let compare: (t, t) => int;
