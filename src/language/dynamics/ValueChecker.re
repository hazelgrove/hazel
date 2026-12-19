open Transition;

type t =
  | Value
  | Indet
  | Expr;

module ValueCheckerEVMode: {
  include EV_MODE with type inner_result = t and type result = t;
} = {
  type result = t;
  type inner_result = result;

  type requirement('a) = ('a, result);
  type requirements('a, 'b) = ('a, result);

  let combine = (r1, r2) =>
    switch (r1, r2) {
    | (Expr, _) => Expr
    | (_, Expr) => Expr
    | (Indet, _) => Indet
    | (_, Indet) => Indet
    | (Value, Value) => Value
    };

  let req_final = (vc, _, d) => (d, vc(d));
  let req_all_final = (vc, _, ds) =>
    List.fold_right(
      ~f=((v1, r1), (v2, r2)) => ([v1, ...v2], combine(r1, r2)),
      ~init=([], Value),
      List.map(~f=req_final(vc, x => x), ds),
    );

  let otherwise = (_, _) => ((), Value);

  let (let.) = ((v, r), rule) =>
    switch (r, rule(v)) {
    | (_, Constructor) => r
    | (Expr, Indet) => Expr
    | (_, Indet) => Indet
    | (Expr, Value) => Expr
    | (_, Value) => Value
    | (_, Step(_)) => Expr
    };

  let (and.) = ((v1, r1), (v2, r2)) => {
    ((v1, v2), combine(r1, r2));
  };
};

module CV = Transition(ValueCheckerEVMode);

let rec check_value = (~in_closure=?, env, d) =>
  CV.transition(check_value, ~mode=`Environment, ~in_closure?, env, d);

/* Check if an expression is a fully-evaluated value */
let is_value = (exp: Exp.t): bool =>
  Poly.equal(check_value(Environment.empty, exp), Value);

/* Filter patterns see substitution-mode values. Ignore annotations on
   each required child just as equality does at the wildcard itself. */
let rec check_stepper_value = (~in_closure=?, env, d: Exp.t) =>
  switch (d.term) {
  | Asc(inner, _)
  | Parens(inner) => check_stepper_value(~in_closure?, env, inner)
  | _ =>
    CV.transition(
      check_stepper_value,
      ~mode=`Substitution,
      ~in_closure?,
      env,
      d,
    )
  };

let is_stepper_value = (env, exp) =>
  Poly.equal(check_stepper_value(env, exp), Value);
