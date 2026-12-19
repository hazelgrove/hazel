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
      List.map(~f=req_final(vc, Fn.id), ds),
    );

  let otherwise = (_, _) => ((), Value);

  let (let.) = ((v, r), rule) =>
    switch (r, rule(v)) {
    | (_, Constructor) => r
    | (Expr, Indet) => Expr
    | (_, Indet) => Indet
    | (Expr, Value) => Expr
    | (_, Value) => Value
    | (_, Step(_) | ModuleStep(_)) => Expr
    };

  let (and.) = ((v1, r1), (v2, r2)) => {
    ((v1, v2), combine(r1, r2));
  };
};

module CV = Transition(ValueCheckerEVMode);

let rec check = (~mode, env, d) =>
  CV.transition(check(~mode), ~mode, env, d);

let check_value = (env, d) => check(~mode=`Environment, env, d);

/* A displayed result can contain bare functions. Substitution mode
   classifies them without taking a step to close them. */
let classify = check(~mode=`Substitution, Environment.empty);

let is_value = exp => Poly.equal(classify(exp), Value);
