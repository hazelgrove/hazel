open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Util;
open Language;

/* Proof-check marks (ProofMark.t) as messages, shared by the cursor
   inspector, the stepper and the obligations panel so a failure reads the
   same everywhere. */

let view_exp = (~globals, exp: Exp.t) =>
  div(
    ~attrs=[clss(["code-box-container"])],
    [
      CodeViewable.view_exp(
        ~globals,
        ~settings=CodeViewable.read_only_settings(globals.settings.core),
        exp,
      ),
    ],
  );

let view_any = (~globals, any: Any.t) =>
  div(
    ~attrs=[clss(["code-box-container"])],
    [
      CodeViewable.view_any(
        ~globals,
        ~settings=CodeViewable.read_only_settings(globals.settings.core),
        any,
      ),
    ],
  );

/* `missing`: a pattern no case covers, from the statics, which an
   uncovered split names. */
let message =
    (~globals, ~missing: option(Any.t)=?, m: ProofMark.t): list(Node.t) => {
  let view_exp_box = view_exp(~globals);
  switch (m) {
  | InductionNotExhaustive when Option.is_some(missing) => [
      text("No case covers "),
      view_any(~globals, Option.value_exn(missing)),
    ]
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
  | FloatAlgebrite => [
      text("Algebraic rewrites are refused on float-typed expressions."),
    ]
  | AlgebraUnevaluated({var}) => [
      text(
        "`"
        ++ var
        ++ "` is a function's parameter here. It may stand for an unfinished computation, so algebra can't treat it as a number. State the fact for each argument instead, as `forall x -> f(x) == g(x)`.",
      ),
    ]
  | AlgebraUnverified => [
      text(
        "Algebra can't prove these equal. It proves equations between Int, Nat, Bool and String expressions (arithmetic, comparisons, &&, ||, !, if, ++ and some builtins) over variables of those types.",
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
  | RelationMismatch({expected, actual}) => [
      text(
        "Expected "
        ++ Relation.glyph(expected)
        ++ " here, but this step gives "
        ++ Relation.glyph(actual)
        ++ ".",
      ),
    ]
  | RelationsInconsistent({first, second}) => [
      text(
        "A "
        ++ Relation.glyph(first)
        ++ " step then a "
        ++ Relation.glyph(second)
        ++ " step don't relate the goals they start and end with.",
      ),
    ]
  | NotLiftable({relation, around}) => [
      text("No law lifts a " ++ Relation.glyph(relation) ++ " step out of "),
      view_exp_box(around),
      text(". A step there has to give back an equal part."),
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
  | InductionNotExhaustive => [
      text("The cases don't cover the scrutinee's type."),
    ]
  | InductionScrutineeUntyped => [
      text(
        "The type of what this splits on is unknown, so its cases can't be checked. Split on a variable with a type, as in `forall xs: [Int] ->`.",
      ),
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
