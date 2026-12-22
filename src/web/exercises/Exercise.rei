[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Code(CodeExercise.spec)
  | Derivation(DerivationExercise.spec)
  | Theorem(TheoremExercise.spec);
let id_of: t => Haz3lcore.Id.t;
let title_of: t => string;
let max_points_of: t => int;
