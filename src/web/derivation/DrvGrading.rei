module ExternalError: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | NoRule
    | NotAvailable
    | NoAbbr
    | NotAJudgment
    | NoResult;
};
module ProofTree: {
  type t = list(Util.Tree.p(DerivationExercise.abbr(res)))
  and res =
    DerivationExercise.deduction(
      Core.result(Language.Drv.Exp.t, ExternalError.t),
    );
  let conclusion_of_result:
    option(Language.Exp.t) =>
    Core.result(Language.Drv.Exp.t, ExternalError.t);
  let mk:
    (
      DerivationExercise.p(Haz3lcore.Editor.t),
      ~stitched_results: DerivationExercise.stitched(option(Language.Exp.t))
    ) =>
    t;
};
module VerifiedTree: {
  type t = list(Util.Tree.p(info))
  and info = {
    rule: option(rule),
    res,
  }
  and res =
    | Correct
    | PartialCorrect(Language.RuleVerify.specced)
    | Incorrect(Language.RuleVerify.failure)
    | Pending(ExternalError.t)
  [@deriving (show({ with_path: false }), sexp, yojson)]
  and rule = {
    rule: Language.Rule.t,
    spec: Language.RuleSpec.t,
  };
  let verify_single:
    (
      Language.RuleImage.rule_set,
      list((DerivationExercise.tree(info), option(Language.Drv.Exp.t))),
      DerivationExercise.abbr(ProofTree.res),
      list((DerivationExercise.tree(info), option(Language.Drv.Exp.t)))
    ) =>
    (Util.Tree.p(info), option(Language.Drv.Exp.t));
  let verify: (Language.RuleImage.rule_set, ProofTree.t) => t;
  let mk:
    (
      DerivationExercise.p(Haz3lcore.Editor.t),
      ~stitched_results: DerivationExercise.stitched(option(Language.Exp.t))
    ) =>
    t;
};
