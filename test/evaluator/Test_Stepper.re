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

/* Small-step and big-step must agree. Takes a thunk so counterexamples with
   no surface syntax can be built as terms. */
let check_confluence = (~name, mk_uexp) =>
  test_case(
    name,
    `Quick,
    () => {
      let elab = elaborate(mk_uexp());
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=1000,
          elab,
        ),
        full_small_step_reduction(~step_limit=1000, elab),
      ) {
      | (LimitedCompleted((big, _)), LimitedCompleted((small, _))) =>
        check(testable_core_exp, "small step and big step agree", small, big)
      | _ =>
        fail("Expected both evaluators to complete within the step limit")
      };
    },
  );

let confluence_regression_test = (~name, src) =>
  check_confluence(~name, () => parse_exp(src));

/* Programs on which the stepper and the evaluator must agree. */
module AgreesWithEvaluator = {
  open Language;
  open Alcotest;

  /* Big-step alpha-renames the later Ap-pattern binder, small-step does not;
     duplicate binders are last-wins, so the two agree. */
  let forall_duplicate_binder_agrees =
    check_confluence(~name="forall x(x) -> x (duplicate-binder alpha)", () =>
      IdTagged.FreshGrammar.(
        Exp.forall(Pat.ap(Pat.var("x"), Pat.var("x")), Exp.var("x"))
      )
    );

  /* The same with a single binder, for comparison. */
  let forall_single_binder_agrees =
    check_confluence(~name="forall x -> x", () =>
      IdTagged.FreshGrammar.(Exp.forall(Pat.var("x"), Exp.var("x")))
    );

  /* Both evaluators keep the hole around the unit (the printer strips it, so
     it shows as `(())`). */
  let hole_around_unit_agrees =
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
      forall_duplicate_binder_agrees,
      forall_single_binder_agrees,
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
      /* Duplicate binders are last-wins in both evaluators. */
      confluence_regression_test(
        ~name="Confluence: duplicate binders are last-wins",
        "fun (x::x) -> x",
      ),
      /* A cast pushed into a stuck case's branch composes with the cast the
         branch already has, whichever arrives first. */
      confluence_regression_test(
        ~name="Confluence: two casts pushed into a stuck case",
        "(fix _ -> case () | `a` => _ end):`a`",
      ),
      hole_around_unit_agrees,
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

/* One step keeps a program's type, not a less precise one. */
module OneStepKeepsTheType = {
  open Alcotest;

  let tests = (
    "Evaluator.Stepper: one step keeps the type",
    [
      /* A `fix` stepping to a bare `_` in an argument slot. */
      test_case("Preservation: ()(_, fix _ -> _, _, `a`)", `Quick, () =>
        one_step_preserves("()(_, fix _ -> _, _, `a`)")
      ),
    ],
  );
};
