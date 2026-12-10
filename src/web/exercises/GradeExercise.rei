let settings: Language.CoreSettings.t;
type report = {
  summary: string,
  overall: Grading.score,
};
let evaluate_term: Language.Exp.t => option(Language.Exp.t);
let count_verified_tree: DrvGrading.VerifiedTree.t => (int, int);
let score_of_verified_tree:
  (DerivationExercise.spec, DrvGrading.VerifiedTree.t) => Grading.score;
let grade_derivation:
  (DerivationExercise.spec, DerivationExercise.persistent_state) => report;
let grade_theorem: (TheoremExercise.spec, 'a) => report;
