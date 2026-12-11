open Alcotest;
open Language;

/* The statics, the evaluator's record of theorem `name` (its environment
   and goal), and the rules the old stepper offers in its proof. */
let at_theorem =
    (program: string, name: string)
    : (Statics.Map.t, Environment.t(Exp.t), Exp.t, ProofCtx.t) => {
  let exp = Test_Evaluator_Prelude.parse_exp(program);
  let (statics, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  switch (
    List.find(EvaluatorState.get_theorems(state), ~f=((_, n, _, _)) =>
      String.equal(n, name)
    )
  ) {
  | Some((id, _, env, goal)) =>
    let ctx =
      Statics.Map.ctx_of(id, statics) |> Option.value(~default=Ctx.empty);
    (statics, env, goal, ProofCtx.of_ctx(~builtins=[], ~env, ctx));
  | None => fail("theorem " ++ name ++ " is never reached")
  };
};

let sides = (goal: Exp.t): (Exp.t, Exp.t) =>
  switch (ProofRule.exp_to_rule(goal).conclusion) {
  | Equality(l, r) => (l, r)
  | Other(_) => fail("the goal is not an equation")
  };

/* Whether the rule `name` rewrites `exp`, in either direction. */
let rewrites = (program, ~theorem, ~rule, exp_of_goal) => {
  let (info_map, env, goal, rules) = at_theorem(program, theorem);
  switch (ProofCtx.lookup_rule(rule, rules)) {
  | Some(r) =>
    switch (ProofRule.can_eq(~info_map, ~env, r, exp_of_goal(goal))) {
    | (None, None) => false
    | (Some(_), _)
    | (_, Some(_)) => true
    }
  | None => false
  };
};

let tests = (
  "ProofCtx",
  [
    test_case(
      "a lemma about a let-bound function rewrites a goal that uses it",
      `Quick,
      () =>
      check(
        bool,
        "t1 rewrites f(2)",
        true,
        rewrites(
          {|
let f = fun (n : Int) -> n + 1 in
theorem t1 = forall (n : Int) -> f(n) == n + 1 in
theorem t2 = f(2) == 3 in
()
|},
          ~theorem="t2",
          ~rule="t1",
          goal =>
          fst(sides(goal))
        ),
      )
    ),
    test_case(
      "an outer theorem about a name a parameter rebinds is captured",
      `Quick,
      () => {
        let program = {|
let x = 1 in
theorem t1 = x == 1 in
let g = fun (x : Int) -> (theorem t2 = x == 1 in x) in
g(2)
|};
        let (_, _, _, rules) = at_theorem(program, "t2");
        check(
          list(pair(string, bool)),
          "t1 is in scope but captured",
          [("t1", true)],
          List.map(rules, ~f=(e: ProofCtx.entry) => (e.name, e.is_captured)),
        );
        check(
          bool,
          "t1 can't be cited",
          false,
          rewrites(program, ~theorem="t2", ~rule="t1", goal =>
            fst(sides(goal))
          ),
        );
      },
    ),
    test_case(
      "an inner theorem hides an outer one of the same name",
      `Quick,
      () => {
        let program = {|
theorem t = 1 == 2 in
theorem t = 3 == 4 in
theorem goal = 3 == 1 in
()
|};
        let (_, _, _, rules) = at_theorem(program, "goal");
        check(
          list(string),
          "one t",
          ["t"],
          List.map(rules, ~f=(e: ProofCtx.entry) => e.name),
        );
        check(
          bool,
          "the inner t rewrites 3",
          true,
          rewrites(program, ~theorem="goal", ~rule="t", goal =>
            fst(sides(goal))
          ),
        );
        check(
          bool,
          "the outer t is gone",
          false,
          rewrites(program, ~theorem="goal", ~rule="t", goal =>
            snd(sides(goal))
          ),
        );
      },
    ),
  ],
);
