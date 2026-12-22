[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_result = {
  results: list(bool),
  percentage: float,
};
let check: (Language.Exp.t, list(Language.Exp.t => bool)) => syntax_result;
[@deriving (show({ with_path: false }), sexp, yojson)]
type predicate =
  | VarApplied(string)
  | IsRecursive(string)
  | IsNotRecursive(string)
  | IsTailRecursive(string);
let predicate_fn:
  (predicate, Language.Grammar.exp_t(Language.IdTagged.IdTag.t)) => bool;
