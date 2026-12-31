/* What an algebra step of the prover accepts (RewriteChecker): only rewrites
   that hold in Hazel's own numbers, whatever the variables stand for. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Util;
module StepperBase = Web.StepperBase;

type theorem = {
  ctx: SemanticCtx.t,
  goal: Exp.t,
};

/* The first theorem of a program, as the prover starts on it: see
   Theorems.re. */
let theorem_of = (program: string): theorem => {
  let (info_map, elaborated) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(program),
    );
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elaborated);
  switch (EvaluatorState.get_theorems(state)) {
  | [] => failf("no theorem in: %s", program)
  | [(id, _, env, statement), ..._] =>
    let rule =
      ProofRule.exp_to_rule(
        Substitution.in_exp(Environment.empty, statement),
      );
    let ctx =
      Statics.Map.ctx_of(id, info_map)
      |> Option.value_exn
      |> List.fold_left(~f=Ctx.extend, ~init=_, List.rev(rule.bindings));
    {
      ctx: SemanticCtx.of_ctx_and_env(ctx, env),
      goal:
        ProofRule.conclusion_exp(rule)
        |> Substitution.in_exp(Builtins.env_init)
        |> Exp.replace_all_ids,
    };
  };
};

let calculate = (~exp, ~ctx, step) =>
  StepperBase.Stepper.calculate(
    ~settings=Calc.OldValue(CoreSettings.on),
    ~exp,
    ~ctx,
    ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
    step,
  );

let update = (action, step) =>
  StepperBase.Stepper.update(~settings=Web.Settings.Model.init, action, step).model;

let result_of = (step: StepperBase.step_model) =>
  switch (step.step_kind) {
  | MissingStep({ open_box: RewritesOpen({ cached_result, _ }), _ }) =>
    cached_result
  /* Every other state means the rewrite box is closed. */
  | _ => fail("expected an open rewrite box")
  };

let selection_changes = () => {
  let { ctx, goal } =
    theorem_of("theorem t = forall n : Int -> n + n == 2 * n in t");
  let (lhs, rhs) = Test_ProofCtx.sides(goal);
  let (start, _, _) =
    calculate(~exp=NewValue(goal), ~ctx=NewValue(ctx), StepperBase.init_step);
  let act = (action, step) => {
    let (step, _, _) =
      calculate(~exp=OldValue(goal), ~ctx=OldValue(ctx), update(action, step));
    step;
  };
  let select = e => act(EditorAction(Select(Term(Id(Exp.rep_id(e), Left)))));
  let checked =
    start
    |> select(lhs)
    |> act(StepKindAction(MissingStep(ProposeRewrite)))
    |> act(StepKindAction(MissingStep(UpdateResult(true))));
  check(option(bool), "same selection", Some(true), result_of(checked));
  check(option(bool), "other side", None, result_of(select(rhs, checked)));
  let (changed, _, _) =
    calculate(~exp=OldValue(goal), ~ctx=NewValue(ctx), checked);
  check(option(bool), "new scope", None, result_of(changed));
};

let tests = (
  "AlgebraCheck",
  [test_case("a verdict belongs to its selection and scope", `Quick, selection_changes)],
);
