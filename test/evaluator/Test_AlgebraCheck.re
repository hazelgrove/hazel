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

/* What the prover makes of a replacement typed into its editor. */
let typed_in = (ctx: SemanticCtx.t, source: string): Exp.t =>
  Statics.mk(CoreSettings.on, SemanticCtx.get_ctx(ctx), parse_exp(source))
  |> snd
  |> Substitution.in_exp(SemanticCtx.get_env(ctx));

let sides = (goal: Exp.t): (Exp.t, Exp.t) =>
  switch (Exp.term_of(Exp.strip_wrappers(goal))) {
  | BinOp(Poly(Equals) | Float(Equals), l, r) => (l, r)
  /* Whatever the form, it is not an equation, and the test fails. */
  | _ => failf("not an equation: %s", QCheck_Util.show_core_exp(goal))
  };

/* Whether the left side of the theorem `binders lhs == rhs` may be replaced
   by the right side, as typed in by hand. */
let check_sides =
    (~defs="", ~binders, ~eq="==", lhs, rhs): Web.RewriteChecker.result => {
  let { ctx, goal } =
    theorem_of(
      Printf.sprintf(
        "%s theorem t = %s (%s) %s (%s) in t",
        defs,
        binders,
        lhs,
        eq,
        rhs,
      ),
    );
  Web.RewriteChecker.check_rewrite(
    ~ctx,
    ~goal,
    ~from_=fst(sides(goal)),
    ~to_=typed_in(ctx, rhs),
  );
};

let accepts = (~defs="", ~binders, ~eq="==", lhs, rhs): bool =>
  switch (check_sides(~defs, ~binders, ~eq, lhs, rhs)) {
  | Valid => true
  | Refused(_) => false
  };

let ints = "forall a : Int -> forall b : Int -> forall i : Int -> ";

let case = (~defs=?, ~binders=ints, ~eq=?, name, expected, rewrites) =>
  test_case(name, `Quick, () =>
    List.iter(rewrites, ~f=((lhs, rhs)) =>
      check(
        bool,
        lhs ++ " to " ++ rhs,
        expected,
        accepts(~defs?, ~binders, ~eq?, lhs, rhs),
      )
    )
  );

/* Takes one algebra step from the goal of a theorem, whose part `at` is
   replaced by `with_`. Returns the goal it leaves. */
let step = (program: string, ~at: string, ~with_: string): string => {
  let { ctx, goal } = theorem_of(program);
  let step: StepperBase.step_model = {
    ...StepperBase.init_step,
    step_kind:
      AlgebriteStep({
        at_idx: 0,
        at_exp: typed_in(ctx, at),
        with_exp: typed_in(ctx, with_),
        next_exp: Calc.Pending,
      }),
  };
  let (_, last, _) =
    StepperBase.Stepper.calculate(
      ~settings=Calc.NewValue(CoreSettings.on),
      ~exp=Calc.NewValue(goal),
      ~ctx=Calc.NewValue(ctx),
      ~ana=Calc.NewValue(Typ.fresh(Atom(Bool))),
      step,
    );
  QCheck_Util.show_core_exp(DHExp.strip_ascriptions(Calc.get_value(last)));
};

let step_case = (name, program, ~at, ~with_, expected) =>
  test_case(name, `Quick, () =>
    check(string, name, expected, step(program, ~at, ~with_))
  );

/* Arithmetic for the property tests, with operands that fail for some values
   of the variables (division, `f`) and one that never has a value (`loop`). */
module Arith = {
  type arith =
    | Var(string)
    | Lit(int)
    | Neg(arith)
    | Add(arith, arith)
    | Sub(arith, arith)
    | Mul(arith, arith)
    | Square(arith)
    | Div(arith, arith)
    | F(arith)
    | Loop(arith);

  let defs = "let f = fun x : Int -> 10 / x in let loop : Int -> Int = fun x -> loop(x) in ";
  let vars = ["a", "b", "i"];

  let rec show =
    fun
    | Var(x) => x
    | Lit(n) => string_of_int(n)
    | Neg(e) => "(-" ++ show(e) ++ ")"
    | Add(l, r) => binary(l, "+", r)
    | Sub(l, r) => binary(l, "-", r)
    | Mul(l, r) => binary(l, "*", r)
    | Square(e) => "(" ++ show(e) ++ " ** 2)"
    | Div(l, r) => binary(l, "/", r)
    | F(e) => "f(" ++ show(e) ++ ")"
    | Loop(e) => "loop(" ++ show(e) ++ ")"
  and binary = (l, op, r) => "(" ++ show(l) ++ op ++ show(r) ++ ")";

  open QCheck.Gen;

  let leaf =
    oneof([
      map(x => Var(x), oneof_list(vars)),
      map(n => Lit(n), int_range(0, 3)),
    ]);

  let rec gen = size =>
    if (size <= 1) {
      leaf;
    } else {
      let sub = gen(size / 2);
      oneof_weighted([
        (1, map(e => Neg(e), sub)),
        (3, map2((l, r) => Add(l, r), sub, sub)),
        (2, map2((l, r) => Sub(l, r), sub, sub)),
        (3, map2((l, r) => Mul(l, r), sub, sub)),
        (1, map(e => Square(e), sub)),
        (2, map2((l, r) => Div(l, r), sub, sub)),
        (1, map(e => F(e), sub)),
        (1, map(e => Loop(e), leaf)),
      ]);
    };

  /* The laws of a commutative ring that keep every operand, so that they
     hold also where an operand has no value. */
  let sound = (e: arith): list(arith) =>
    [
      Add(e, Lit(0)),
      Mul(Lit(1), e),
      Neg(Neg(e)),
      Add(e, Mul(Lit(0), Var("a"))),
    ]
    @ (
      switch (e) {
      | Add(l, r) => [Add(r, l), Sub(l, Neg(r)), Sub(r, Neg(l))]
      | Sub(l, r) => [Add(l, Neg(r)), Neg(Sub(r, l))]
      | Mul(Add(x, y), r) => [
          Mul(r, Add(x, y)),
          Add(Mul(x, r), Mul(y, r)),
        ]
      | Mul(l, r) => [Mul(r, l), Neg(Mul(Neg(l), r))]
      | Square(Add(x, y)) => [
          Add(Square(x), Add(Mul(Lit(2), Mul(x, y)), Square(y))),
        ]
      | Square(x) => [Mul(x, x)]
      | Neg(Add(x, y)) => [Sub(Neg(x), y)]
      | Neg(x) => [Mul(x, Neg(Lit(1))), Sub(Lit(0), x)]
      | Var(_)
      | Lit(_)
      | Div(_)
      | F(_)
      | Loop(_) => []
      }
    );

  /* Laws of the real or complex numbers, or that forget an operand. Some of
     what they give is right all the same. */
  let tempting = (e: arith): list(arith) =>
    [
      Add(e, Sub(F(e), F(e))),
      Add(e, Mul(Lit(0), Div(Lit(1), e))),
      Div(e, Lit(1)),
    ]
    @ (
      switch (e) {
      | Mul(Div(x, y), z) => [Div(Mul(x, z), y), x]
      | Mul(Var("i"), Var("i")) => [Neg(Lit(1))]
      | Mul(l, _) => [Mul(l, Lit(0)), Lit(0)]
      | Div(Mul(x, _), _) => [x]
      | Div(l, r) => [Mul(Div(l, r), Div(r, r)), Lit(1), Div(r, l)]
      | F(Add(x, y)) => [Add(F(x), F(y))]
      | Sub(_) => [Lit(0)]
      | F(x)
      | Loop(x)
      | Neg(x) => [x]
      | Square(_) => [Neg(Lit(1)), Lit(0)]
      | Add(l, _) => [l]
      | Var(_)
      | Lit(_) => []
      }
    );

  /* `e` with laws applied at random places. The arguments of an opaque
     operand are left alone, as it is equal only to itself. */
  let rec rewrite = (~laws, e: arith): QCheck.Gen.t(arith) => {
    let go = rewrite(~laws);
    let* e =
      switch (e) {
      | Neg(x) => map(x => Neg(x), go(x))
      | Square(x) => map(x => Square(x), go(x))
      | Add(l, r) => map2((l, r) => Add(l, r), go(l), go(r))
      | Sub(l, r) => map2((l, r) => Sub(l, r), go(l), go(r))
      | Mul(l, r) => map2((l, r) => Mul(l, r), go(l), go(r))
      | Var(_)
      | Lit(_)
      | Div(_)
      | F(_)
      | Loop(_) => return(e)
      };
    switch (laws(e)) {
    | [] => return(e)
    | rewritten =>
      oneof_weighted([(2, return(e)), (1, oneof_list(rewritten))])
    };
  };

  let pairs = rewrite_gen =>
    QCheck.make(
      ~print=((l, r)) => show(l) ++ " to " ++ show(r),
      {
        let* size = int_range(2, 12);
        let* e = gen(size);
        let+ e' = rewrite_gen(e);
        (e, e');
      },
    );
};

/* The context of theorems about three variables of the given type, with the
   operands of Arith defined. Made once, as making it evaluates a program. */
let arith_ctx = (typ: string): Lazy.t(SemanticCtx.t) =>
  lazy({
    let program =
      "use Int in "
      ++ Arith.defs
      ++ "theorem t = "
      ++ (
        List.map(Arith.vars, ~f=x => "forall " ++ x ++ " : Int -> ")
        |> String.concat
      )
      ++ "a == a in t";
    theorem_of(
      String.substr_replace_all(program, ~pattern="Int", ~with_=typ),
    ).
      ctx;
  });

/* Whether `lhs` may be replaced by `rhs`, and the two sides. */
let check_arith = (ctx, (lhs, rhs)) => {
  let ctx = Lazy.force(ctx);
  let (from_, to_) = (
    typed_in(ctx, Arith.show(lhs)),
    typed_in(ctx, Arith.show(rhs)),
  );
  let goal = Exp.fresh(BinOp(Poly(Equals), from_, to_));
  let is_accepted =
    switch (Web.RewriteChecker.check_rewrite(~ctx, ~goal, ~from_, ~to_)) {
    | Valid => true
    | Refused(_) => false
    };
  (is_accepted, from_, to_);
};

type outcome =
  | Number(string)
  | NoValue;

/* Evaluates one side of a goal, with values for its variables. */
let outcome_of = (values: list((string, Exp.t)), e: Exp.t): outcome =>
  switch (
    Evaluator.evaluate_and_limit(
      ~env=Environment.empty,
      ~step_limit=1000,
      Substitution.in_exp(
        Environment.add_bindings(Environment.empty, values),
        e,
      ),
    )
  ) {
  | LimitedCompleted((result, _)) =>
    switch (Exp.term_of(Exp.strip_wrappers(result))) {
    | Atom(a) => Number(Atom.to_literal(a))
    /* An Int or SInt expression that ended in anything else is stuck. */
    | _ => NoValue
    }
  | StepLimitExceeded => NoValue
  };

/* Small numbers, where division fails or rounds, and large ones, where SInt
   wraps around. */
let numbers = [(-3), (-2), (-1), 0, 1, 2, 3, 5, 46341, 1073741823];

let accepted_is_equal = (mode, atom: int => Atom.t) => {
  let ctx = arith_ctx(mode);
  let accepted = ref(0);
  let refused = ref(0);
  let law =
    QCheck.Test.make(
      ~name="accepted in " ++ mode ++ ": both sides have the same value",
      ~count=150,
      QCheck.pair(
        Arith.pairs(
          Arith.rewrite(~laws=e => Arith.sound(e) @ Arith.tempting(e)),
        ),
        QCheck.make(
          QCheck.Gen.(
            list_size(
              return(12),
              list_size(
                return(List.length(Arith.vars)),
                oneof_list(numbers),
              ),
            )
          ),
        ),
      ),
      ((sides, assignments)) => {
        let (is_accepted, l, r) = check_arith(ctx, sides);
        if (is_accepted) {
          incr(accepted);
          List.for_all(
            assignments,
            ~f=numbers => {
              let values =
                List.map2_exn(Arith.vars, numbers, ~f=(x, n) =>
                  (x, Exp.fresh(Atom(atom(n))))
                );
              Poly.equal(outcome_of(values, l), outcome_of(values, r));
            },
          );
        } else {
          incr(refused);
          true;
        };
      },
    );
  let (name, speed, run) = QCheck_alcotest.to_alcotest(law);
  (
    name,
    speed,
    arg => {
      run(arg);
      /* Else the law would say little. */
      check(bool, "many accepted", true, accepted^ > 30);
      check(bool, "many refused", true, refused^ > 30);
    },
  );
};

let rearranged_is_accepted = {
  let ctx = arith_ctx("Int");
  QCheck.Test.make(
    ~name="a rearranged polynomial is accepted",
    ~count=150,
    Arith.pairs(Arith.rewrite(~laws=Arith.sound)),
    sides => {
      let (is_accepted, _, _) = check_arith(ctx, sides);
      is_accepted;
    },
  );
};

let tests = (
  "AlgebraCheck",
  [
    case(
      "Int division is not exact",
      false,
      [("a / 2 * 2", "a"), ("a / a", "1")],
    ),
    case(
      "division is opaque, also where it is exact",
      false,
      [("a * 2 / 2", "a")],
    ),
    case(
      "i and e are variables like any other",
      false,
      ~binders="forall i : Int -> forall e : Int -> ",
      [("i * i", "-1"), ("i ** 2", "0 - 1"), ("e", "2")],
    ),
    case(
      "polynomials",
      true,
      [
        ("(a + b) ** 2", "a * a + 2 * a * b + b ** 2"),
        ("(a - b) * (a + b)", "a ** 2 - b ** 2"),
        ("a - a", "0"),
        ("0 * a", "0"),
        ("a ** 0", "1"),
        ("-(a - b)", "b - a"),
        ("a ** (1 + 1)", "a * a"),
        ("2 ** 100 * a", "a * 1267650600228229401496703205376"),
      ],
    ),
    case(
      "wrong polynomials",
      false,
      [("a + a", "3 * a"), ("a * b", "a + b"), ("a ** 2", "a")],
    ),
    case(
      "an opaque operand is equal to itself",
      true,
      ~defs="let f = fun x : Int -> 10 / x in let p = (1, a=2) in",
      [
        ("f(a) + f(a)", "2 * f(a)"),
        ("a / b + 1", "1 + a / b"),
        ("(if a == 0 then 1 else 2) * 3", "3 * (if a == 0 then 1 else 2)"),
        ("p.a + a", "a + p.a"),
        ("a ** b * a", "a * a ** b"),
      ],
    ),
    case(
      "an opaque operand is not equal to another",
      false,
      ~defs="let f = fun x : Int -> 10 / x in",
      [("f(a)", "f(b)"), ("a / b", "b / a"), ("a ** b", "b ** a")],
    ),
    case(
      "an operand that may have no value does not go away or appear",
      false,
      ~defs=Arith.defs,
      [
        ("f(a) - f(a)", "0"),
        ("0 * (1 / a)", "0"),
        ("0", "0 * loop(a)"),
        ("a ** b * 0", "0"),
        ("a", "a + 0 * f(b)"),
      ],
    ),
    case("a power that always fails", false, [("a ** (-1) * a", "1")]),
    case(
      "a variable of unknown type may not be a number",
      false,
      ~binders="forall x -> ",
      [("x + 0", "x"), ("x - x", "0")],
    ),
    test_case(
      "an operand whose type clashes with its operator is refused", `Quick, () =>
      List.iter(
        ["Float", "String", "Bool", "Int -> Int", "Nat"],
        ~f=typ => {
          let binders = Printf.sprintf("forall x : %s -> ", typ);
          List.iter(
            [
              ("x - x", "0"),
              ("x + 0", "x"),
              ("(x : Int) - (x : Int)", "0"),
            ],
            ~f=((lhs, rhs)) =>
            check(
              bool,
              typ ++ ": " ++ lhs ++ " to " ++ rhs,
              false,
              accepts(~binders, lhs, rhs),
            )
          );
        },
      )
    ),
    case(
      "two holes may be filled differently",
      false,
      ~defs="let f = fun x : Int -> 10 / x in",
      [("a + f(?)", "f(?) + a"), ("f((a : ?)) + 1", "1 + f((a : ?))")],
    ),
    case(
      "Float arithmetic rounds",
      false,
      ~binders="forall x : Float -> forall y : Float -> forall z : Float -> ",
      ~eq="==.",
      [
        ("(x +. y) +. z", "x +. (y +. z)"),
        ("x +. 0.0", "x"),
        ("x -. x", "0.0"),
        ("x /. 2.0 *. 2.0", "x"),
      ],
    ),
    case(
      "Nat polynomials",
      true,
      ~defs="use Nat in",
      ~binders="forall a : Nat -> forall b : Nat -> ",
      [("(a + b) ** 2", "a * a + 2 * a * b + b ** 2"), ("0 * a", "0")],
    ),
    case(
      "Nat division is not exact",
      false,
      ~defs="use Nat in",
      ~binders="forall a : Nat -> ",
      [("a / 2 * 2", "a"), ("monus(a, 1) + 1", "a")],
    ),
    case(
      "a definition stands for its value",
      true,
      ~defs="let n = 3 in",
      [("n + n", "6"), ("a * 3", "n * a")],
    ),
    case(
      "a definition that fails has no value",
      false,
      ~defs="let bad : Int = 1 / 0 in",
      [("0 * bad", "0")],
    ),
    case(
      "a polynomial too large to multiply out is refused",
      false,
      [("(a + b + i + 1) ** 900", "(1 + a + b + i) ** 900")],
    ),
    test_case(
      "refusals report their reason",
      `Quick,
      () => {
        let result_typ =
          testable(
            Fmt.of_to_string(Web.RewriteChecker.show_result),
            Web.RewriteChecker.equal_result,
          );
        let check_reason = (~defs=?, ~binders=ints, ~eq=?, lhs, rhs, expected) =>
          check(
            result_typ,
            lhs ++ " to " ++ rhs,
            expected,
            check_sides(~defs?, ~binders, ~eq?, lhs, rhs),
          );
        check_reason(
          ~binders="forall n -> ",
          "n + 0",
          "n",
          Refused(UnknownType),
        );
        check_reason(
          ~binders="forall x : Float -> ",
          ~eq="==.",
          "x +. 0.0",
          "x",
          Refused(Float),
        );
        check_reason(
          ~defs="let f = fun x : Int -> 10 / x in",
          "a + f(?)",
          "f(?) + a",
          Refused(HasHole),
        );
        check_reason("a + 0", "?", Refused(HasHole));
        check_reason(
          "(a + b + i + 1) ** 900",
          "(1 + a + b + i) ** 900",
          Refused(TooLarge),
        );
        check_reason("a + a", "3 * a", Refused(NotEqual));
      },
    ),
    step_case(
      "an algebra step replaces one side by the other",
      "theorem t = forall n : Int -> n + n == 2 * n in t",
      ~at="n + n",
      ~with_="2 * n",
      "2 * n == 2 * n",
    ),
    step_case(
      "an algebra step that does not hold is not taken",
      "theorem half = forall n : Int -> n / 2 * 2 == n in half",
      ~at="n / 2 * 2",
      ~with_="n",
      "n / 2 * 2 == n",
    ),
    /* The parameter can be bound to `1 / 0`, which evaluation goes past. */
    step_case(
      "a function's parameter need not stand for a value",
      "theorem t = forall n : Int -> (fun x : Int -> 0 * x)(1 / n) == 0 in t",
      ~at="0 * x",
      ~with_="0",
      "(fun x:(Int) -> 0 * x)(1 / n) == 0",
    ),
    step_case(
      "a function's parameter hides a variable of the same name",
      "theorem t = forall n : Int -> (fun s : String -> s ++ \"\")(\"\") == \"\" in t",
      ~at="s ++ \"\"",
      ~with_="s",
      "(fun s:(String) -> s ++ \"\")(\"\") == \"\"",
    ),
    step_case(
      "algebra under a function",
      "theorem t = (fun x : Int -> x + x)(1) == 2 in t",
      ~at="x + x",
      ~with_="2 * x",
      "(fun x:(Int) -> 2 * x)(1) == 2",
    ),
    test_case(
      "a refused step keeps itself and later steps and recovers when context fits again",
      `Quick,
      () => {
        let valid_thm =
          theorem_of("theorem t = forall n : Int -> n + n + 0 == 2 * n in t");
        let broken_thm =
          theorem_of("theorem t = forall n : In -> n + n + 0 == 2 * n in t");
        let calc = (~exp, ~ctx, step) =>
          StepperBase.Stepper.calculate(
            ~settings=Calc.OldValue(CoreSettings.on),
            ~exp,
            ~ctx,
            ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
            step,
          );
        let mk_alg = (ctx, at, with_, next_step): StepperBase.step_model => {
          ...StepperBase.init_step,
          step_kind:
            AlgebriteStep({
              at_idx: 0,
              at_exp: typed_in(ctx, at),
              with_exp: typed_in(ctx, with_),
              next_exp: Calc.Pending,
            }),
          next_step,
        };
        let refl_step: StepperBase.step_model = {
          ...StepperBase.init_step,
          step_kind:
            AxiomStep({
              name: "reflexivity",
              at_idx: 0,
              at_exp: typed_in(valid_thm.ctx, "2 * n == 2 * n"),
              direction: Direction.Right,
              equality: "Reflexive(==)",
              next_exp: Calc.Pending,
            }),
        };
        let proof =
          mk_alg(
            valid_thm.ctx,
            "n + n + 0",
            "n + n",
            Some(mk_alg(valid_thm.ctx, "n + n", "2 * n", Some(refl_step))),
          );
        /* Pass 1: proof is complete with `n : Int`. */
        let (m1, _, v1) =
          calc(
            ~exp=Calc.NewValue(valid_thm.goal),
            ~ctx=Calc.NewValue(valid_thm.ctx),
            proof,
          );
        check(
          option(bool),
          "proven true initially",
          Some(true),
          Calc.get_value(v1),
        );
        /* Pass 2: editing `Int` to `In` refuses the first step, marks the
           proof incomplete, and keeps the step and its later steps. */
        let (m2, last2, v2) =
          calc(
            ~exp=Calc.NewValue(broken_thm.goal),
            ~ctx=Calc.NewValue(broken_thm.ctx),
            m1,
          );
        check(
          option(bool),
          "incomplete when type is broken",
          None,
          Calc.get_value(v2),
        );
        check(
          string,
          "stops at the broken step's goal",
          "n + n + 0 == 2 * n",
          QCheck_Util.show_core_exp(
            DHExp.strip_ascriptions(Calc.get_value(last2)),
          ),
        );
        check(
          bool,
          "broken step marked invalid",
          false,
          m2.step_valid |> Calc.get_saved_exc,
        );
        check(
          bool,
          "broken step stays an AlgebriteStep",
          true,
          switch (m2.step_kind) {
          | AlgebriteStep(_) => true
          /* Any other step kind means the step was dropped. */
          | _ => false
          },
        );
        check(
          bool,
          "later steps are kept",
          true,
          Option.is_some(m2.next_step),
        );
        /* Pass 3: an unchanged pass keeps the broken step invalid (does not
           reuse stale cached next_exp). */
        let (m3, _, v3) =
          calc(
            ~exp=Calc.OldValue(broken_thm.goal),
            ~ctx=Calc.OldValue(broken_thm.ctx),
            m2,
          );
        check(
          option(bool),
          "still incomplete on unchanged pass",
          None,
          Calc.get_value(v3),
        );
        check(
          bool,
          "still marked invalid on unchanged pass",
          false,
          m3.step_valid |> Calc.get_saved_exc,
        );
        /* Pass 4: restoring `Int` brings the whole proof back. */
        let (m4, _, v4) =
          calc(
            ~exp=Calc.NewValue(valid_thm.goal),
            ~ctx=Calc.NewValue(valid_thm.ctx),
            m3,
          );
        check(
          option(bool),
          "recovers to proven true",
          Some(true),
          Calc.get_value(v4),
        );
        check(
          bool,
          "step valid again",
          true,
          m4.step_valid |> Calc.get_saved_exc,
        );
        /* Opening a saved proof whose first algebra step is refused preserves
           later steps and recovers once the type is provided. */
        let untyped_thm =
          theorem_of("theorem t = forall n -> n + n + 0 == 2 * n in t");
        let saved = StepperBase.Stepper.persist(m1);
        let (opened, _, v_opened) =
          calc(
            ~exp=Calc.NewValue(untyped_thm.goal),
            ~ctx=Calc.NewValue(untyped_thm.ctx),
            StepperBase.Stepper.unpersist(saved),
          );
        check(
          option(bool),
          "saved proof with refused step is incomplete",
          None,
          Calc.get_value(v_opened),
        );
        check(
          bool,
          "saved proof keeps later steps",
          true,
          Option.is_some(opened.next_step),
        );
        let (_, _, v_fixed) =
          calc(
            ~exp=Calc.NewValue(valid_thm.goal),
            ~ctx=Calc.NewValue(valid_thm.ctx),
            opened,
          );
        check(
          option(bool),
          "saved proof recovers when type is added",
          Some(true),
          Calc.get_value(v_fixed),
        );
        /* Explicitly removing a broken step drops it and its later steps. */
        let removed =
          StepperBase.Stepper.update(
            ~settings=Web.Settings.Model.init,
            RemoveStep,
            m2,
          ).
            model;
        check(
          bool,
          "removed step becomes MissingStep",
          true,
          switch (removed.step_kind) {
          | MissingStep(_) => true
          /* Any other step kind means RemoveStep failed. */
          | _ => false
          },
        );
        check(
          bool,
          "removed step drops later steps",
          true,
          Option.is_none(removed.next_step),
        );
      },
    ),
    test_case(
      "a shown Valid in the rewrite box is cleared when selection changes",
      `Quick,
      () => {
        let { ctx, goal } =
          theorem_of("theorem t = forall n : Int -> n + n == 2 * n in t");
        let (lhs, rhs) = sides(goal);
        let calc = (~exp, ~ctx, step) => {
          let (m, _, _) =
            StepperBase.Stepper.calculate(
              ~settings=Calc.OldValue(CoreSettings.on),
              ~exp,
              ~ctx,
              ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
              step,
            );
          m;
        };
        let update = (action, step) =>
          StepperBase.Stepper.update(
            ~settings=Web.Settings.Model.init,
            action,
            step,
          ).
            model;
        let cached_result_of = (step: StepperBase.step_model) =>
          switch (step.step_kind) {
          | MissingStep({ open_box: RewritesOpen({ cached_result, _ }), _ }) => cached_result
          /* Any other state means the rewrite box is not open. */
          | _ => failf("expected MissingStep with RewritesOpen")
          };
        let result_opt_typ =
          option(
            testable(
              Fmt.of_to_string(Web.RewriteChecker.show_result),
              Web.RewriteChecker.equal_result,
            ),
          );
        let m0 =
          calc(
            ~exp=Calc.NewValue(goal),
            ~ctx=Calc.NewValue(ctx),
            StepperBase.init_step,
          );
        let m1 =
          m0
          |> update(
               EditorAction(Select(Term(Id(Exp.rep_id(lhs), Left)))),
             )
          |> calc(~exp=Calc.OldValue(goal), ~ctx=Calc.OldValue(ctx));
        let m2 =
          m1
          |> update(StepKindAction(MissingStep(ProposeRewrite)))
          |> calc(~exp=Calc.OldValue(goal), ~ctx=Calc.OldValue(ctx));
        let m3 =
          m2
          |> update(
               StepKindAction(
                 MissingStep(UpdateResult(Web.RewriteChecker.Valid)),
               ),
             )
          |> calc(~exp=Calc.OldValue(goal), ~ctx=Calc.OldValue(ctx));
        check(
          result_opt_typ,
          "Valid is kept while selection is unchanged",
          Some(Valid),
          cached_result_of(m3),
        );
        let m4 =
          m3
          |> update(
               EditorAction(Select(Term(Id(Exp.rep_id(rhs), Left)))),
             )
          |> calc(~exp=Calc.OldValue(goal), ~ctx=Calc.OldValue(ctx));
        check(
          result_opt_typ,
          "Valid is cleared when selection changes",
          None,
          cached_result_of(m4),
        );
      },
    ),
    QCheck_alcotest.to_alcotest(rearranged_is_accepted),
    accepted_is_equal("Int", n => Int(Bigint.of_int(n))),
    accepted_is_equal("SInt", n => SInt(n)),
    /* A Nat is never negative, and Nat has no `-`, so sides with one are
       refused. */
    accepted_is_equal("Nat", n => Nat(Bigint.of_int(abs(n)))),
  ],
);
