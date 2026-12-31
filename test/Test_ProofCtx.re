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

/* Inside a function applied to a type, a goal has the rules that it has when
   the type is written in the function's place. */
let applied_types = {
  let cases = {
    open QCheck.Gen;
    let* ty =
      oneof_list([("Int", "1"), ("Bool", "true"), ("[Int]", "[1]")]);
    let* depth = int_range(1, 3);
    let+ facts =
      list_size(
        int_range(1, 4),
        triple(
          oneof_list([
            "(None@<T> == None@<T>) == true",
            "forall (x : T) -> x == (fun (z : T) -> z)(x)",
            "forall (x : [T]) -> x == x @ ([] : [T])",
            "forall (x : T) -> (x, 1) == (y, 1)",
            "(y : T) == y",
          ]),
          oneof_list(["t", "u", "v"]),
          bool,
        ),
      );
    (ty, depth, facts);
  };
  let program = (~written, ((ty, value), depth, facts)) => {
    let body = (t, inside) => {
      let facts =
        List.map(
          facts,
          ~f=((statement, name, below)) => {
            let fact =
              Printf.sprintf(
                "theorem %s = %s in ",
                name,
                String.substr_replace_all(statement, ~pattern="T", ~with_=t),
              );
            below ? fact ++ "let w = 0 in " : fact;
          },
        );
      Printf.sprintf(
        "(fun (y : %s) -> %s%s)",
        t,
        String.concat(facts),
        inside,
      );
    };
    let rec nest = n =>
      n == 0
        ? "(theorem g = true == true in ())"
        : {
          let a = "a" ++ Int.to_string(n);
          written
            ? body(ty, nest(n - 1)) ++ "(" ++ value ++ ")"
            : Printf.sprintf(
                "(typfun %s -> %s)@<%s>(%s)",
                a,
                body(a, nest(n - 1)),
                ty,
                value,
              );
        };
    nest(depth);
  };
  let rules = source => {
    let (_, _, _, rules) = at_theorem(source, "g");
    List.map(rules, ~f=(r: ProofCtx.entry) =>
      (r.name, r.is_captured ? "captured" : QCheck_Util.show_core_exp(r.exp))
    );
  };
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "A fact's rule has the types its function was applied to",
    QCheck.make(~print=program(~written=false), cases),
    case => {
      let show = rules =>
        List.map(rules, ~f=((name, exp)) => name ++ ": " ++ exp)
        |> String.concat(~sep="\n");
      let (applied, written) = (
        rules(program(~written=false, case)),
        rules(program(~written=true, case)),
      );
      List.equal(Poly.equal, applied, written)
      || QCheck.Test.fail_reportf(
           "applied:\n%s\nwritten:\n%s",
           show(applied),
           show(written),
         );
    },
  );
};

let tests = (
  "ProofCtx",
  fact_names
  @ applied_types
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
      "a lemma about a member of a module rewrites a goal about it", `Quick, () =>
      List.iter(
        [
          ("module M = { let n = 1 } in", "M.n == 1", "M.n == 1", true),
          (
            "module M = { let n(x : Int) = x } in",
            "forall x : Int -> M.n(x) == x",
            "M.n(2) == 2",
            true,
          ),
          (
            "module M = { module N = { let n = 1 } } in",
            "M.N.n == 1",
            "M.N.n == 1",
            true,
          ),
          (
            "module M : { type T; let n : T; let f : T -> Int } = { type T = Int; let n = 1; let f(x : T) = x } in",
            "M.f(M.n) == 1",
            "M.f(M.n) == 1",
            true,
          ),
          /* In a functor's body the parameter is bound, not a member's value. */
          (
            "module F(A : { let n : Int }) = { let n = A.n } in module M = { let n = 1 } in",
            "F(M).n == 1",
            "F(M).n == 1",
            true,
          ),
          /* As any other values, equal modules are not told apart by name. */
          (
            "module M = { let n = 1 } in module K = { let n = 1 } in",
            "M.n == 1",
            "K.n == 1",
            true,
          ),
          (
            "module M = { let n = 1 } in module K = { let n = 2 } in",
            "M.n == 1",
            "K.n == 2",
            false,
          ),
          (
            "module M = { let n = 1; let k = 1 } in",
            "M.n == 1",
            "M.k == 1",
            false,
          ),
          (
            "",
            "(fun (a, b) -> { let n = a })(1, 2).n == 1",
            "(fun (c, d) -> { let n = c })(1, 2).n == 1",
            true,
          ),
          (
            "",
            "(fun (a, b) -> { let n = a })(1, 2).n == 1",
            "(fun (b, a) -> { let n = a })(1, 2).n == 2",
            false,
          ),
          /* The rule's variable in a module stands for no other term, also
             not for a variable of the goal with the same name. */
          (
            "",
            "forall x : Int -> (x, { let n = x }.n) == (x, x)",
            "forall x : Int -> (5, { let n = x }.n) == (5, x)",
            false,
          ),
        ],
        ~f=((modules, lemma, goal, cited)) => {
          let program =
            Printf.sprintf(
              "%s theorem h = %s in theorem g = %s in ()",
              modules,
              lemma,
              goal,
            );
          check(
            bool,
            program,
            cited,
            rewrites(program, ~theorem="g", ~rule="h", goal =>
              fst(sides(goal))
            ),
          );
        },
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
