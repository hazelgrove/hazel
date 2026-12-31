/* What an algebra step of the prover accepts (RewriteChecker): only rewrites
   that hold in Hazel's own numbers, whatever the variables stand for. */

open Alcotest;
open Language;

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
      AtOnce.exp(program),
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
  Statics.mk(CoreSettings.on, SemanticCtx.ctx_for_new_term(ctx), AtOnce.exp(source))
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

let result_typ = testable(
  Fmt.of_to_string(Web.RewriteChecker.show_result),
  Web.RewriteChecker.equal_result,
);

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
  let (lhs, rhs) = sides(goal);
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
    |> act(StepKindAction(MissingStep(UpdateResult(Valid))));
  check(option(result_typ), "same selection", Some(Valid), result_of(checked));
  check(option(result_typ), "other side", None, result_of(select(rhs, checked)));
  let (changed, _, _) =
    calculate(~exp=OldValue(goal), ~ctx=NewValue(ctx), checked);
  check(option(result_typ), "new scope", None, result_of(changed));
};

let defs = "let f = fun x : Int -> 10 / x in let loop : Int -> Int = fun x -> loop(x) in ";
let tests = (
  "AlgebraCheck",
  [
    test_case("a verdict belongs to its selection and scope", `Quick, selection_changes),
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
      ~defs=defs,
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
        ["Float", "String", "Bool", "(Int -> Int)", "Nat"],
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
      ~binders="forall x : Float -> ",
      ~eq="==.",
      [

        ("x", "x"),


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
  ],
);
