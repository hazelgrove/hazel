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
    /* Issue #2790: substituting into a mismatched annotation leaves the
       copied term under an Asc wrapper that equals it up to ascriptions.
       Every offered step must still persist and refresh to itself. */
    test_case(
      "Steps inside a substituted ascription persist",
      `Quick,
      () => {
        let steps = exp =>
          switch (
            EvaluatorStep.get_status(
              ~settings=CoreSettings.on,
              exp,
              Environment.empty,
            )
          ) {
          | AutoStep(step) => [step]
          | AvailableSteps(steps) => steps
          };
        let exp = elaborate(parse_exp("let x : Bool = 1 + 1 in x"));
        let exp =
          switch (
            List.find(
              ~f=
                (step: EvaluatorStep.step) =>
                  String.equal(
                    Transition.stepper_justification(
                      EvaluatorStep.get_step_kind(step),
                    ),
                    Transition.stepper_justification(LetBind("x")),
                  ),
              steps(exp),
            )
            |> Option.bind(~f=EvaluatorStep.take_step)
          ) {
          | Some(exp) => exp
          | None => fail("expected a LetBind(x) step")
          };
        check(bool, "steps are offered", false, List.is_empty(steps(exp)));
        List.iter(
          ~f=
            (step: EvaluatorStep.step) => {
              let refreshed =
                EvaluatorStep.refresh_step(
                  ~settings=CoreSettings.on,
                  exp,
                  Environment.empty,
                  EvaluatorStep.persist(step),
                );
              check(
                option(testable(Fmt.using(Id.show, Fmt.string), Id.equal)),
                Transition.show_step_kind(EvaluatorStep.get_step_kind(step))
                ++ " refreshes to itself",
                Some(EvaluatorStep.get_step_id(step)),
                refreshed
                |> Option.map(~f=((_, step)) =>
                     EvaluatorStep.get_step_id(step)
                   ),
              );
            },
          steps(exp),
        );
      },
    ),
    /* exp_idx and nth_exp must stay inverse on nested occurrences: in
       `(1 : Int) : Int`, the ascriptions and the literal all equal `1` up to
       ascriptions, and are indexed 0, 1, ... in pre-order. */
    test_case(
      "exp_idx and nth_exp round-trip on nested ascriptions",
      `Quick,
      () => {
        let root = parse_exp("(1 : Int) : Int");
        let nodes = ref([]);
        let _ =
          Exp.map_term(
            ~f_exp=
              (cont, exp) => {
                nodes := [exp, ...nodes^];
                cont(exp);
              },
            root,
          );
        let nodes = List.rev(nodes^);
        let literal = List.last_exn(nodes);
        let occurrences =
          List.filter(~f=Equality.ignoring_ascriptions.exp(literal), nodes);
        check(
          bool,
          "asc wrappers and literal all occur",
          true,
          List.length(occurrences) >= 3,
        );
        List.iteri(
          ~f=
            (i, node) => {
              check(
                int,
                "exp_idx is pre-order index",
                i,
                ProofHacks.exp_idx(node, root),
              );
              check(
                option(testable(Fmt.using(Id.show, Fmt.string), Id.equal)),
                "nth_exp returns the same node",
                Some(Exp.rep_id(node)),
                ProofHacks.nth_exp(literal, i, root)
                |> Option.map(~f=Exp.rep_id),
              );
            },
          occurrences,
        );
      },
    ),
  ],
);
