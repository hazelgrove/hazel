module type ACC = {
  type t;
  let empty: t;
  let combine: (t, t) => t;
};
module Make:
  (M: ACC) =>
   {
    type result = (M.t, Transition.rule);
    type inner_result = (M.t, Transition.rule);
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
