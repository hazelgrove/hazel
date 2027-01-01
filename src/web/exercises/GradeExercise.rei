type report = {
  summary: string,
  overall: Grading.score,
};
let score_of_verified_tree:
  (DerivationExercise.spec, DrvGrading.VerifiedTree.t) => Grading.score;
let grade_code:
  (~step_limit: int=?, ~on_limit: unit => unit=?, CodeExercise.eds) =>
  CodeGrading.GradingReport.t;
let grade_derivation:
  (DerivationExercise.spec, DerivationExercise.persistent_state) => report;
let grade_theorem:
  (TheoremExercise.spec, TheoremExerciseMode.Model.persistent) => report;
