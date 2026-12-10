[@deriving (show({with_path: false}), sexp, yojson)]
type syntax_result = {
  results: list(bool),
  percentage: float,
};
let find_in_let:
  (string, Language.Pat.t, Language.Exp.t, list(Language.Exp.t)) =>
  list(Language.Exp.t);
let find_fn:
  (string, Language.Exp.t, list(Language.Exp.t)) => list(Language.Exp.t);
let var_mention_upat:
  (string, Language.Grammar.pat_t(Language.IdTagged.IdTag.t)) => bool;
let var_mention_mpat: (string, Language.MPat.t) => bool;
let var_mention:
  (string, Language.Grammar.exp_t(Language.IdTagged.IdTag.t)) => bool;
let var_applied:
  (string, Language.Grammar.exp_t(Language.IdTagged.IdTag.t)) => bool;
let is_recursive: (string, Language.Exp.t) => bool;
let tail_check: (string, Language.Exp.t) => bool;
let is_tail_recursive: (string, Language.Exp.t) => bool;
let check: (Language.Exp.t, list(Language.Exp.t => bool)) => syntax_result;
[@deriving (show({with_path: false}), sexp, yojson)]
type predicate =
  | VarApplied(string)
  | IsRecursive(string)
  | IsNotRecursive(string)
  | IsTailRecursive(string);
let predicate_fn:
  (predicate, Language.Grammar.exp_t(Language.IdTagged.IdTag.t)) => bool;
