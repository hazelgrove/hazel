open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
  ],
);

/* Programs where the stepper and the evaluator once disagreed. */
module AgreesWithEvaluator = {
  open Language;
  open Alcotest;
  open Test_Evaluator_Oracles;

  /* Big-step alpha-renames the later Ap-pattern binder, small-step does not;
     duplicate binders are last-wins, so the two agree. */
  let repro_forall_ap_pat_confluence =
    check_confluence(~name="forall x(x) -> x (duplicate-binder alpha)", () =>
      IdTagged.FreshGrammar.(
        Exp.forall(Pat.ap(Pat.var("x"), Pat.var("x")), Exp.var("x"))
      )
    );

  /* Control for the above: a single binder was never in question. */
  let repro_forall_simple_confluence =
    check_confluence(~name="forall x -> x", () =>
      IdTagged.FreshGrammar.(Exp.forall(Pat.var("x"), Exp.var("x")))
    );

  /* Both evaluators keep the hole around the unit (the printer strips it, so
     it shows as `(())`). */
  let repro_unit_parens_confluence =
    check_confluence(~name="DynamicErrorHole around unit", () =>
      IdTagged.FreshGrammar.(
        Exp.dynamic_error_hole(
          Exp.parens(Exp.tuple([])),
          InvalidOperationError.DivideByZero,
        )
      )
    );

  let tests = (
    "Evaluator.Stepper: agrees with the evaluator",
    [
      repro_forall_ap_pat_confluence,
      repro_forall_simple_confluence,
      /* An indet Theorem/Forall under a fixpoint must keep its closure: in
         Environment mode the fix unrolls into a Closure, and if the Indet
         branch does not ask to keep it, big-step leaves `x` free while
         small-step substitutes. */
      confluence_regression_test(
        ~name="Confluence: indet theorem under a fixpoint keeps its closure",
        "fix x -> (theorem ? = y in x)",
      ),
      confluence_regression_test(
        ~name="Confluence: indet forall under a fixpoint keeps its closure",
        "fix x -> (forall y -> x)",
      ),
      /* #2128: duplicate binders are last-wins in both evaluators. */
      confluence_regression_test(
        ~name="Confluence: duplicate binder (#2128)",
        "fun (x::x) -> x",
      ),
      /* A cast pushed into a stuck case's branch composes with the cast the
         branch already has, whichever arrives first. */
      confluence_regression_test(
        ~name="Confluence: two casts pushed into a stuck case",
        "(fix _ -> case () | `a` => _ end):`a`",
      ),
      repro_unit_parens_confluence,
      /* A cast to a `rec` type keeps the `rec` whether it reaches the value
         through a closure (stepper) or after evaluation (evaluator). */
      test_case(
        "Stepper and evaluator agree on a cast to a rec type", `Quick, () =>
        stepper_agrees(
          "(hide undefined in if ? then _ else _):(rec ?_? -> (x=?))",
        )
      ),
    ],
  );
};

/* Programs where one step once changed the type to a less precise one. */
module OneStepKeepsTheType = {
  open Alcotest;
  open Test_Evaluator_Oracles;

  let tests = (
    "Evaluator.Stepper: one step keeps the type",
    [
      /* Negation's kind decided by the context, then re-decided by the operand
         once a step exposes it. */
      test_case("Preservation: - undefined:Float:?_?", `Quick, () =>
        one_step_preserves("- undefined:Float:?_?")
      ),
      test_case(
        "Preservation: negating a case that yields a float", `Quick, () =>
        one_step_preserves("- case _ | ? => 1.5| ? => proof_object x end end")
      ),
      /* A `fix` stepping to a bare `_` in an argument slot. */
      test_case("Preservation: ()(_, fix _ -> _, _, `a`)", `Quick, () =>
        one_step_preserves("()(_, fix _ -> _, _, `a`)")
      ),
      /* Stepping substitutes a constructor under a module binding of the same
         name; read back by name, it would mean the module. */
      test_case("Preservation: let y = A in module A = 1 in y", `Quick, () =>
        one_step_preserves("let y = A in module A = 1 in y")
      ),
      test_case("Preservation: { module y = A; module A = 1 }", `Quick, () =>
        one_step_preserves("{ module y = A; module A = 1 }")
      ),
    ],
  );
};
