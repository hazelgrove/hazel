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

/* The variable can stand before, between or after the facts, or be
   absent. Rename the inner fact only. That brings the outer fact back
   into view without changing what the last expression means. */
let fact_names = {
  let cases = {
    open QCheck.Gen;
    let* x = oneof_list(["x", "t", "lemma", "t'"]);
    let* n = int_range(1, 100);
    let* pos = oneof_list([None, Some(0), Some(1), Some(2)]);
    let+ wrap = oneof_list([`Here, `Function, `Module]);
    let value = Int.to_string(n + 2);
    let bind = i =>
      Option.equal(Int.equal, pos, Some(i))
        ? Printf.sprintf("let %s = %s in ", x, value) : "";
    let prop = n => Printf.sprintf("%d == %d", n, n);
    let outer = (x, prop(n));
    let program = name => {
      let inner = (name, prop(n + 1));
      let fact = ((h, p)) => Printf.sprintf("theorem %s = %s in ", h, p);
      let e =
        bind(0) ++ fact(outer) ++ bind(1) ++ fact(inner) ++ bind(2) ++ x;
      let source =
        switch (wrap) {
        | `Here => e
        | `Function => "(fun (u : Int) -> " ++ e ++ ")(0)"
        | `Module => "module M = { let v = " ++ e ++ " } in M.v"
        };
      (source, String.equal(name, x) ? [inner] : [inner, outer]);
    };
    (
      wrap,
      x,
      Option.map(pos, ~f=_ => value),
      [program(x), program(x ++ "1")],
    );
  };
  let print = ((_, _, _, programs)) =>
    String.concat(~sep="\n", List.map(programs, ~f=fst));
  let aim = QuickAndSlow.aim(~minimum=1);
  let here = aim("at top level");
  let fn = aim("inside a function");
  let mod_ = aim("inside a module");
  let free = aim("unbound as an expression");
  let shared = aim("also a variable");
  QuickAndSlow.law(
    ~aims=[here, fn, mod_, free, shared],
    ~quick=12,
    ~count=120,
    "A fact hides only facts, and renaming it leaves expression bindings alone",
    QCheck.make(~print, cases),
    ((wrap, x, value, programs)) => {
      let bound = Option.is_some(value);
      QuickAndSlow.reach(bound ? shared : free);
      QuickAndSlow.reach(
        switch (wrap) {
        | `Here => here
        | `Function => fn
        | `Module => mod_
        },
      );
      List.iter(
        programs,
        ~f=((source, expected)) => {
          let exp = AtOnce.exp(source);
          let (statics, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          let (ctx, marks) =
            Id.Map.data(statics)
            |> List.find_map(
                 ~f=
                   fun
                   | Info.InfoExp({
                       user_term: { term: Var(y), _ },
                       ctx,
                       marks,
                       _,
                     })
                       when String.equal(x, y) =>
                     Some((ctx, marks))
                   /* This is the only variable use of x in the program. */
                   | _ => None,
               )
            |> Option.value_exn(~message=source);
          let require = (message, holds) =>
            if (!holds) {
              QCheck.Test.fail_reportf("%s in %s", message, source);
            };
          require(
            "wrong free variables",
            Bool.equal(
              !bound,
              List.mem(Exp.free_vars(exp), x, ~equal=String.equal),
            ),
          );
          require(
            "wrong marks",
            List.equal(Poly.equal, marks, bound ? [] : [Mark.Free(x)]),
          );
          let visible = Ctx.filter_shadowed(ctx);
          require(
            "wrong variable binding",
            Bool.equal(bound, Option.is_some(Ctx.lookup_var(visible, x))),
          );
          let show = QCheck_Util.show_core_exp;
          let facts =
            Ctx.get_theorem_entries(visible)
            |> List.map(~f=(h: Ctx.theorem_entry) => (h.name, show(h.prop)));
          let rules =
            ProofCtx.of_ctx(~builtins=[], ~env=Builtins.env_init, ctx)
            |> List.filter_map(~f=(r: ProofCtx.entry) =>
                 r.is_captured ? None : Some((r.name, show(r.exp)))
               );
          require(
            "wrong facts in statics",
            List.equal(Poly.equal, facts, expected),
          );
          require(
            "wrong rules in the stepper",
            List.equal(Poly.equal, rules, expected),
          );
          Option.iter(value, ~f=v =>
            require(
              "wrong value",
              String.equal(v, show(Test_Evaluator_Prelude.evaluate(elab))),
            )
          );
        },
      );
      true;
    },
  );
};

let tests = (
  "ProofCtx",
  fact_names
  @ [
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
      "even the same value under a new let captures the lemma",
      `Quick,
      () => {
        let program = "let x = 1 in theorem t = x + 1 == 2 in let x = 1 in theorem g = x + 1 == 2 in ()";
        let (_, _, _, rules) = at_theorem(program, "g");
        check(
          bool,
          "cannot cite t",
          true,
          Option.is_none(ProofCtx.lookup_rule("t", rules)),
        );
      },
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
