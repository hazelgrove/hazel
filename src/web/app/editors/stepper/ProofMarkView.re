open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Util;
open Language;

/* Proof-check marks (ProofMark.t) as messages, shared by the cursor
   inspector, the stepper and the obligations panel so a failure reads the
   same everywhere. */

/* How the prover's read-only views show expressions: inline, with the
 * user's display settings. A read-only view draws no projectors, so a
 * folded function shows as its name rather than as a fold, and tables
 * print as code. */
let code_view_settings =
    (settings: CoreSettings.t): Haz3lcore.ExpToSegment.Settings.t => {
  ...
    Haz3lcore.ExpToSegment.Settings.of_core(
      ~inline=true,
      ~fold_fn_bodies=settings.evaluation.show_fn_bodies ? `NoFold : `Text,
      settings,
    ),
  project_tables: false,
};

let view_exp = (~globals, exp: Exp.t) =>
  div(
    ~attrs=[clss(["code-box-container"])],
    [
      CodeViewable.view_exp(
        ~globals,
        ~settings=code_view_settings(globals.settings.core),
        exp,
      ),
    ],
  );

let message = (~globals, m: ProofMark.t): list(Node.t) => {
  let view_exp_box = view_exp(~globals);
  switch (m) {
  | MissingIncoming => [
      text("No incoming goal to act on (an earlier step failed)."),
    ]
  | MalformedProofTerm => [
      text("This step contains text that isn't a valid proof step."),
    ]
  | MalformedEqualityName => [
      text("Expected an equality name (a variable referring to an axiom)."),
    ]
  | UnknownEquality(name) => [text("Unknown equality \"" ++ name ++ "\".")]
  | CitesCaptured({theorem, rebound}) =>
    let quote = x => "`" ++ x ++ "`";
    [
      text(
        switch (rebound) {
        | [x] =>
          quote(theorem)
          ++ " is about an earlier "
          ++ quote(x)
          ++ "; "
          ++ quote(x)
          ++ " has been rebound since "
          ++ quote(theorem)
          ++ " was stated."
        | _ =>
          quote(theorem)
          ++ " is about earlier "
          ++ String.concat(~sep=", ", List.map(~f=quote, rebound))
          ++ "; they have been rebound since "
          ++ quote(theorem)
          ++ " was stated."
        },
      ),
    ];
  | RuleDoesNotApply({equality, direction}) => [
      text(
        "Equality \""
        ++ equality
        ++ "\" doesn't apply in the "
        ++ (
          switch ((direction: Direction.t)) {
          | Left => "left"
          | Right => "right"
          }
        )
        ++ " direction here.",
      ),
    ]
  | UnderdeterminedInstantiation({equality}) => [
      text(
        "Rule \""
        ++ equality
        ++ "\" matched, but quantified variables remain undetermined; supply an explicit instantiation.",
      ),
    ]
  | PossiblyDivergentInstantiation({equality, var}) => [
      text(
        "Applying \""
        ++ equality
        ++ "\" here instantiates "
        ++ var
        ++ " at an expression that may not terminate.",
      ),
    ]
  | PatternNotFound({selector, index: 0}) => [
      text("Could not find "),
      view_exp_box(selector),
      text(" in the goal."),
    ]
  | PatternNotFound({selector, index}) => [
      text("Could not find "),
      view_exp_box(selector),
      text(
        " at index "
        ++ string_of_int(index)
        ++ " in the goal. Matches count from 0.",
      ),
    ]
  | NothingToStep => [
      text(
        "Nothing to evaluate at the root of the goal. Focus on a subterm with `at`.",
      ),
    ]
  | ExpectedForallGoal => [text("Expected a `forall` goal here.")]
  | ExpectedImplicationGoal({assumption}) => [
      text("`assume` needs a goal of the form "),
      view_exp_box(assumption),
      text(" ==> …. Use `have` to add a fact to any goal."),
    ]
  | BinderCaptures({var}) => [
      text(
        "`" ++ var ++ "` is already used in the goal. Choose another name.",
      ),
    ]
  | MalformedGeneralize => [
      text("`generalize` expects a bare in-scope variable."),
    ]
  | UnknownFactReverted => [text("No fact in scope matches this `revert`.")]
  | UnknownInstantiationVar({equality, var}) => [
      text("`" ++ var ++ "` is not a binder of `" ++ equality ++ "`."),
    ]
  | RevertFactNotQuantified({var}) => [
      text("The reverted fact is not quantified over `" ++ var ++ "`."),
    ]
  };
};
