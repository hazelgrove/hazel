type t =
  | Value
  | Indet
  | Expr;
module ValueCheckerEVMode: {
  type result = t;
  type inner_result = t;
  type requirement('a);
  type requirements('a, 'b);
  let req_final:
    (DHExp.t => inner_result, EvalCtx.t => EvalCtx.t, DHExp.t) =>
    requirement(DHExp.t);
  let req_all_final:
    (
      DHExp.t => inner_result,
      (EvalCtx.t, (list(DHExp.t), list(DHExp.t))) => EvalCtx.t,
      list(DHExp.t)
    ) =>
    requirement(list(DHExp.t));
  let (let.): (requirements('a, DHExp.t), 'a => Transition.rule) => result;
  let (and.):
    (requirements('a, 'c => 'b), requirement('c)) =>
    requirements(('a, 'c), 'b);
  let otherwise: (Environment.t(Exp.t), 'a) => requirements(unit, 'a);
};
module CV: {
  let get_fn_name_from_expr: DHExp.t => option(string);
  let get_fn_def_id_from_expr: DHExp.t => option(Util.Id.t);
  let drv_transition:
    (Environment.t(DHExp.t), IdTagged.FreshGrammar.Exp.t) =>
    IdTagged.FreshGrammar.Exp.t;
  let transition:
    (
      (Environment.t(Exp.t), DHExp.t) => ValueCheckerEVMode.inner_result,
      ~mode: [
        | `Environment
        | `Substitution
      ],
      ~targets: Sample.targets=?,
      Environment.t(Exp.t),
      DHExp.t
    ) =>
    ValueCheckerEVMode.result;
};
/* As the evaluator sees it: a function or a stuck form without its closure is
   still able to step. */
let check_value:
  (Environment.t(Exp.t), DHExp.t) => ValueCheckerEVMode.inner_result;
/* Value, stuck (Indet), or still able to step (Expr), for both raw
   samples and results with their environments substituted. */
let classify: Exp.t => t;
let is_value: Exp.t => bool;
