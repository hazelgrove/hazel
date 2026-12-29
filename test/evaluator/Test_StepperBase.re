open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Util;
open Haz3lcore;

// Import StepperBase types from web module
module StepperBase = Web.StepperBase;

// Helper constructors for step_kind_model
module StepKindHelpers = {
  // Create a SingleStep that will automatically take the next available step
  let mk_auto_single_step = (exp: Exp.t): StepperBase.step_kind_model => {
    let status =
      EvaluatorStep.get_status(
        ~settings=CoreSettings.on,
        exp,
        Environment.empty,
      );
    switch (status) {
    | AutoStep(step)
    | AvailableSteps([step, ..._]) =>
      StepperBase.SingleStep({
        persistent_evalobj: EvaluatorStep.persist(step),
        evalobj: Calc.Pending,
        next_exp: Calc.Pending,
      })
    | AvailableSteps([]) => failwith("No step available for expression")
    };
  };

  // Create an AxiomStep at a specific subexpression
  let mk_axiom_step =
      (
        ~name="reflexivity",
        ~at_idx=0,
        ~direction=Direction.Right,
        ~equality="Reflexive(==)",
        at_exp,
      ) // Required parameter at the end
      : StepperBase.step_kind_model => {
    StepperBase.AxiomStep({
      name,
      at_idx,
      at_exp,
      direction,
      equality,
      next_exp: Calc.Pending,
    });
  };

  // Create a MissingStep (for testing validation)
  let mk_missing_step = (): StepperBase.step_kind_model =>
    StepperBase.MissingStep(Web.MissingStep.Model.init);

  // Create an InductionStep with a scrutinee expression
  let mk_induction_step =
      (~exp: option(Exp.t)=?, ()): StepperBase.step_kind_model =>
    StepperBase.InductionStep(Web.InductionStep.init(~exp?, ()));
};

// Helper to create a minimal step model for testing
let mk_test_step =
    (~step_kind: StepperBase.step_kind_model, ~next_step=None, ())
    : StepperBase.step_model => {
  expr: Calc.Pending,
  editor: Calc.Pending,
  step_kind,
  next_step,
  hidden: Calc.Pending,
  proof_validity: Calc.Pending,
  editor_info_map: Calc.Pending,
};

// Helper constructors for InductionCase
module InductionCaseHelpers = {
  let mk_pattern_editor = (pattern_str: string): Web.CodeWithStatics.Model.t => {
    let pattern_exp = parse_exp(pattern_str);
    let editor =
      Editor.Model.mk(
        ~root=Exp,
        Zipper.unzip(
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            pattern_exp,
          ),
        ),
      );
    Web.CodeWithStatics.Model.mk(editor);
  };

  // Create an InductionCase from a pattern string
  let mk_case =
      (
        ~pattern_str: string,
        ~inner_exp: option(Exp.t)=?,
        ~last_exp: option(Exp.t)=?,
        ~step: option(StepperBase.step_model)=?,
        (),
      )
      : Web.InductionCase.model'(StepperBase.step_model) => {
    {
      pattern: mk_pattern_editor(pattern_str),
      elab_pattern: Calc.Pending,
      inner_exp:
        inner_exp
        |> Option.map(~f=exp => Calc.Calculated(exp))
        |> Option.value(~default=Calc.Pending),
      step: step |> Option.value(~default=StepperBase.init_step),
      last_exp:
        last_exp
        |> Option.map(~f=exp => Calc.Calculated(exp))
        |> Option.value(~default=Calc.Pending),
      inner_ctx: Calc.Pending,
      hypotheses: Calc.Pending,
      pattern_info: Calc.Pending,
    };
  };

  // Build a step chain by linking step_kinds into next_step fields
  let rec build_step_chain =
          (step_kinds: list(StepperBase.step_kind_model))
          : option(StepperBase.step_model) =>
    switch (step_kinds) {
    | [] => None
    | [kind] => Some(mk_test_step(~step_kind=kind, ()))
    | [kind, ...rest] =>
      Some(
        mk_test_step(~step_kind=kind, ~next_step=build_step_chain(rest), ()),
      )
    };

  // Create an induction case from a pattern, goal, and list of step_kinds
  let mk_case_with_steps =
      (
        ~pattern_str: string,
        ~goal_str: string,
        step_kinds: list(StepperBase.step_kind_model),
      )
      : Web.InductionCase.model'(StepperBase.step_model) => {
    let goal_exp = parse_exp(goal_str);
    let step =
      build_step_chain(step_kinds)
      |> Option.value(~default=StepperBase.init_step);
    mk_case(~pattern_str, ~inner_exp=goal_exp, ~step, ());
  };

  // Create an InductionStep with scrutinee and cases
  let mk_induction_with_cases =
      (
        ~scrut_str: string,
        ~cases: list(Web.InductionCase.model'(StepperBase.step_model)),
      )
      : StepperBase.step_kind_model => {
    // Create a complete InductionStep model directly by matching the structure
    // Since we can't easily access the base fields, we create everything from scratch
    let scrut_editor = mk_pattern_editor(scrut_str);

    let ind_model: Web.InductionStep.model'(StepperBase.step_model) = {
      scrut: scrut_editor,
      cases,
      elab_scrut_raw: Calc.Pending,
      elab_scrut_sub: Calc.Pending,
      scrut_ty: Calc.Pending,
      scrut_co_ctx: Calc.Pending,
      result: Calc.Pending,
      join_exp: Calc.Pending,
      is_exhaustive: Calc.Pending,
      validity: Calc.Pending,
    };

    (StepperBase.InductionStep(ind_model): StepperBase.step_kind_model);
  };
};

// Helper to run calculate with minimal dependencies, all of them new unless
// ~changed=false
let test_calculate =
    (
      ~changed=true,
      ~exp: Exp.t,
      ~ctx=Builtins.ctx_init(Some(Int)),
      ~ana=IdTagged.FreshGrammar.Typ.int(), // Use a fresh type for ana
      step: StepperBase.step_model,
    )
    : (StepperBase.step_model, Calc.t(Exp.t), Calc.t(option(bool))) => {
  let given = x => changed ? Calc.NewValue(x) : Calc.OldValue(x);
  let settings = given(CoreSettings.on);
  let exp_calc = given(exp);
  let ctx_calc = given(SemanticCtx.of_ctx_and_env(ctx, Builtins.env_init));
  let ana_calc = given(ana);

  StepperBase.Stepper.calculate(
    ~settings,
    ~exp=exp_calc,
    ~ctx=ctx_calc,
    ~ana=ana_calc,
    step,
  );
};

// Run a single step and return the result expression
let run_single_step = (~exp, ~step_kind) => {
  let step = mk_test_step(~step_kind, ());
  let (_, final_exp, _) = test_calculate(~exp, step);
  Calc.get_value(final_exp);
};

// Run a step chain and return the final result
let run_step_chain =
    (
      ~initial_exp,
      ~step_kinds: list(StepperBase.step_kind_model),
      ~ctx=?,
      (),
    ) => {
  switch (InductionCaseHelpers.build_step_chain(step_kinds)) {
  | Some(root_step) =>
    let (model, final_exp, validity) =
      test_calculate(~exp=initial_exp, ~ctx?, root_step);
    (model, Calc.get_value(final_exp), Calc.get_value(validity));
  | None => failwith("Empty step chain")
  };
};

let tests = (
  "StepperBase",
  [
    // ============================================================
    // Basic calculation tests
    // ============================================================
    test_case(
      "calculate empty missing step",
      `Quick,
      () => {
        let exp = parse_exp("1 + 2");
        let step =
          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
        let (_, final_exp, _) = test_calculate(~exp, step);
        check(
          dhexp_typ,
          "expression unchanged",
          exp,
          Calc.get_value(final_exp),
        );
      },
    ),
    /* A theorem's context has the program's use mode. */
    test_case(
      "a step shows an elaborated negation and its literal as they are",
      `Quick,
      () => {
        let exp = IdTagged.FreshGrammar.Exp.(un_op(Int(Minus), int(1)));
        let step =
          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
        let (model, _, _) =
          test_calculate(
            ~exp,
            ~ctx=Builtins.ctx_init(Some(Float)),
            ~ana=IdTagged.FreshGrammar.Typ.unknown(Internal),
            step,
          );
        let editor = Calc.get_saved_exc(~print="editor", model.editor);
        check(dhexp_typ, "shown term", exp, editor.statics.elaborated);
      },
    ),
    /* The result's stepper has no use mode, and these terms are new. */
    test_case(
      "a term typed in the rewrite or induction editor is elaborated",
      `Quick,
      () => {
        let editor =
          InductionCaseHelpers.mk_pattern_editor("let x : Float = 1. in - x");
        let errors_in = (step_kind: StepperBase.step_kind_model) => {
          let (model, _, _) =
            test_calculate(
              ~exp=parse_exp("true"),
              ~ctx=Builtins.ctx_init(None),
              mk_test_step(~step_kind, ()),
            );
          let editor: Web.CodeWithStatics.Model.t =
            switch (model.step_kind) {
            | MissingStep({ open_box: RewritesOpen({ editor, _ }), _ }) => editor
            | InductionStep({ scrut, _ }) => scrut
            /* the step kinds below are the two above */
            | _ => Alcotest.fail("expected an editor")
            };
          List.length(editor.statics.error_ids);
        };
        check(
          int,
          "errors in a rewrite",
          0,
          errors_in(
            MissingStep({
              ...Web.MissingStep.Model.init,
              open_box:
                RewritesOpen({
                  editor,
                  cached_exp: Calc.Pending,
                  cached_result: None,
                }),
            }),
          ),
        );
        check(
          int,
          "errors in an induction scrutinee",
          0,
          errors_in(
            InductionCaseHelpers.mk_induction_with_cases(
              ~scrut_str="let x : Float = 1. in - x",
              ~cases=[],
            ),
          ),
        );
      },
    ),
    test_case(
      "a literal in the pattern of an induction case takes the type matched on",
      `Quick,
      () => {
        let step_kind =
          InductionCaseHelpers.mk_induction_with_cases(
            ~scrut_str="1.5",
            ~cases=[
              InductionCaseHelpers.mk_case(
                ~pattern_str="1",
                ~inner_exp=parse_exp("true"),
                (),
              ),
            ],
          );
        let (model, _, _) =
          test_calculate(
            ~exp=parse_exp("true"),
            ~ctx=Builtins.ctx_init(None),
            mk_test_step(~step_kind, ()),
          );
        switch (model.step_kind) {
        | InductionStep({ cases: [case], _ }) =>
          switch (
            Calc.get_saved_exc(~print="pattern", case.elab_pattern).term
          ) {
          | Atom(atom) =>
            check(string, "literal", Atom.show(Float(1.)), Atom.show(atom))
          /* the pattern typed above is a literal */
          | _ => Alcotest.fail("expected a literal")
          }
        /* the step kind above has one case */
        | _ => Alcotest.fail("expected one case")
        };
      },
    ),
    // ============================================================
    // SingleStep tests
    // ============================================================
    test_case(
      "single step: simple arithmetic",
      `Quick,
      () => {
        let exp = parse_exp("1 + 2");
        let result =
          run_single_step(
            ~exp,
            ~step_kind=StepKindHelpers.mk_auto_single_step(exp),
          );
        check(dhexp_typ, "1 + 2 -> 3", parse_exp("3"), result);
      },
    ),
    test_case(
      "single step: beta reduction",
      `Quick,
      () => {
        let exp =
          Exp.fresh(
            Ap(
              Forward,
              Exp.fresh(
                Fun(
                  Pat.fresh(Var("x")),
                  Exp.fresh(
                    BinOp(
                      Int(Plus),
                      Exp.fresh(Var("x")),
                      Exp.fresh(Atom(Int(Bigint.of_int(1)))),
                    ),
                  ),
                  None,
                  None,
                ),
              ),
              Exp.fresh(Atom(Int(Bigint.of_int(5)))),
            ),
          );
        let elab = elaborate(exp);
        let result =
          run_single_step(
            ~exp=elab,
            ~step_kind=StepKindHelpers.mk_auto_single_step(elab),
          );
        // After beta reduction, should have 5 + 1
        let expected_pattern = parse_exp("5 + 1");
        check(
          dhexp_typ,
          "(fun x -> x + 1)(5) reduces",
          expected_pattern,
          result,
        );
      },
    ),
    test_case(
      "single step: let binding",
      `Quick,
      () => {
        let exp = parse_exp("let x = 5 in x + 1");
        let elab = elaborate(exp);
        let (model, result, _) =
          run_step_chain(
            ~initial_exp=elab,
            ~step_kinds=[StepKindHelpers.mk_auto_single_step(elab)],
            (),
          );
        let expected = parse_exp("5 + 1");
        check(dhexp_typ, "let x = 5 in x + 1 -> 5 + 1", expected, result);
        module H = Virtual_dom_test_helpers.Node_helpers;
        let label =
          StepperBase.StepKind.view_justification(
            ~globals=
              Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
            ~focus=None,
            ~inject=_ => Ui_effect.Ignore,
            ~take_focus=_ => Ui_effect.Ignore,
            ~hide_stepper=Ui_effect.Ignore,
            ~undo=None,
            ~is_toplevel=true,
            model.step_kind,
          );
        check(
          string,
          "the saved step explains what changed",
          "substitution for x",
          H.inner_text(H.unsafe_convert_exn(label)),
        );
      },
    ),
    // ============================================================
    // Validity tests
    // ============================================================
    test_case(
      "validity: true expression",
      `Quick,
      () => {
        let exp = parse_exp("true");
        let step =
          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
        let (_, _, validity) = test_calculate(~exp, step);
        check(
          option(bool),
          "true is valid",
          Some(true),
          Calc.get_value(validity),
        );
      },
    ),
    test_case(
      "validity: false expression",
      `Quick,
      () => {
        let exp = parse_exp("false");
        let step =
          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
        let (_, _, validity) = test_calculate(~exp, step);
        check(
          option(bool),
          "false is refutable",
          Some(false),
          Calc.get_value(validity),
        );
      },
    ),
    test_case(
      "validity: unknown expression",
      `Quick,
      () => {
        let exp = parse_exp("42");
        let step =
          mk_test_step(~step_kind=StepKindHelpers.mk_missing_step(), ());
        let (_, _, validity) = test_calculate(~exp, step);
        check(
          option(bool),
          "42 is not a boolean",
          None,
          Calc.get_value(validity),
        );
      },
    ),
    test_case(
      "validity: single step to true",
      `Quick,
      () => {
        let exp = parse_exp("1 == 1");
        let elab = elaborate(exp);
        let step_kind = StepKindHelpers.mk_auto_single_step(elab);
        let step = mk_test_step(~step_kind, ());
        let (_, final_exp, validity) = test_calculate(~exp=elab, step);
        // After evaluation, 1 == 1 should become true
        check(
          dhexp_typ,
          "1 == 1 evaluates to true",
          parse_exp("true"),
          Calc.get_value(final_exp),
        );
        // But validity on a SingleStep checks the *next* expression
        // So we need to check the model's proof_validity field
        check(
          option(bool),
          "validity is Some(true)",
          Some(true),
          Calc.get_value(validity),
        );
      },
    ),
    // ============================================================
    // Step Chain tests
    // ============================================================
    test_case(
      "step chain: two arithmetic steps",
      `Quick,
      () => {
        let exp = parse_exp("1 + 2 + 3");
        let elab = elaborate(exp);
        // First step: 1 + 2 -> 3
        // Second step: 3 + 3 -> 6
        let step1 = StepKindHelpers.mk_auto_single_step(elab);
        let after_first = run_single_step(~exp=elab, ~step_kind=step1);
        let step2 = StepKindHelpers.mk_auto_single_step(after_first);

        let (_, final_exp, _) =
          run_step_chain(~initial_exp=elab, ~step_kinds=[step1, step2], ());
        check(dhexp_typ, "1 + 2 + 3 -> 6", parse_exp("6"), final_exp);
      },
    ),
    test_case(
      "step chain: validity propagation true",
      `Quick,
      () => {
        // Chain that ends in true should have validity Some(true)
        // Use a simpler expression that requires fewer steps
        let exp = parse_exp("1 == 1");
        let elab = elaborate(exp);

        // Take one step: 1 == 1 -> true
        let step1 = StepKindHelpers.mk_auto_single_step(elab);

        let (_, final_exp, validity) =
          run_step_chain(~initial_exp=elab, ~step_kinds=[step1], ());

        check(dhexp_typ, "reduces to true", parse_exp("true"), final_exp);
        check(option(bool), "chain validity is true", Some(true), validity);
      },
    ),
    // ============================================================
    // Equality tests
    // ============================================================
    test_case(
      "equality: expression with same structure",
      `Quick,
      () => {
        // Test that two expressions with same structure but different IDs
        // are considered equal for validity purposes
        let exp1 = parse_exp("true");
        let exp2 = parse_exp("true");
        // They should be equal according to DHExp.fast_equal
        check(
          bool,
          "structurally equal",
          true,
          DHExp.fast_equal(exp1, exp2),
        );
      },
    ),
    // ============================================================
    // InductionStep tests
    // ============================================================
    test_case(
      "induction step: create with scrutinee",
      `Quick,
      () => {
        // Test that we can create an InductionStep with a scrutinee
        let scrut_exp = parse_exp("n");
        let step_kind = StepKindHelpers.mk_induction_step(~exp=scrut_exp, ());
        let step = mk_test_step(~step_kind, ());

        // Just verify it calculates without crashing
        let (_, _, _) = test_calculate(~exp=parse_exp("true"), step);
        // If we get here, the test passed
        check(bool, "induction step created", true, true);
      },
    ),
    test_case(
      "induction step: exhaustiveness check empty",
      `Quick,
      () => {
        // An InductionStep with no cases should not be exhaustive
        let scrut_exp = parse_exp("true");
        let elab = elaborate(scrut_exp);
        let step_kind = StepKindHelpers.mk_induction_step(~exp=elab, ());
        let step = mk_test_step(~step_kind, ());

        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);

        // Extract the InductionStep from the model to check exhaustiveness
        switch (model.step_kind) {
        | StepperBase.InductionStep(ind_model) =>
          let is_exhaustive =
            ind_model.is_exhaustive
            |> Calc.get_saved_exc(~print="is_exhaustive not calculated");
          check(bool, "empty induction not exhaustive", false, is_exhaustive);
        | _ => failwith("Expected InductionStep")
        };
      },
    ),
    test_case(
      "an induction that loses a case is judged again",
      `Quick,
      () => {
        let exp = parse_exp("true");
        let judged = (model: StepperBase.step_model) =>
          switch (model.step_kind) {
          | InductionStep({ is_exhaustive, validity, _ }) => (
              Calc.get_saved_exc(is_exhaustive),
              Calc.get_saved_exc(validity),
            )
          | _ => fail("expected induction")
          };
        let remove_last = (i, model: StepperBase.step_model) => {
          let step_kind =
            StepperBase.StepKind.update(
              ~settings=Web.Settings.Model.init,
              InductionStep(RemoveCase(i)),
              model.step_kind,
            ).
              model;
          let (model, _, _) =
            test_calculate(
              ~changed=false,
              ~exp,
              {
                ...model,
                step_kind,
              },
            );
          model;
        };
        let step_kind =
          InductionCaseHelpers.mk_induction_with_cases(
            ~scrut_str="(2 : ?)",
            ~cases=
              List.map(["true", "false"], ~f=pattern_str =>
                InductionCaseHelpers.mk_case(~pattern_str, ())
              ),
          );
        let (both, _, _) =
          test_calculate(~exp, mk_test_step(~step_kind, ()));
        let one = remove_last(1, both);
        let none = remove_last(0, one);
        let verdict = Alcotest.(pair(bool, option(bool)));
        check(bool, "both cases", true, fst(judged(both)));
        check(verdict, "one case", (false, None), judged(one));
        check(verdict, "no case", (false, None), judged(none));
      },
    ),
    test_case(
      "induction on an unknown needs a complete set of cases",
      `Quick,
      () => {
        let covers = (~scrut_str="(2 : ?)", patterns, expected) => {
          let cases =
            List.map(patterns, ~f=pattern_str =>
              InductionCaseHelpers.mk_case(~pattern_str, ())
            );
          let step_kind =
            InductionCaseHelpers.mk_induction_with_cases(~scrut_str, ~cases);
          let (model, _, _) =
            test_calculate(
              ~exp=parse_exp("true"),
              /* as a context from a program that runs, without a use mode */
              ~ctx=Builtins.ctx_init(None),
              mk_test_step(~step_kind, ()),
            );
          switch (model.step_kind) {
          | InductionStep({ is_exhaustive, _ }) =>
            check(
              bool,
              String.concat(patterns, ~sep=" | "),
              expected,
              Calc.get_saved_exc(is_exhaustive),
            )
          | _ => fail("expected induction")
          };
        };
        covers([], false);
        covers(["3"], false);
        covers(["true", "false"], true);
        /* A `3` is a Float here, also when the patterns are read again. */
        let floats = covers(~scrut_str="((2.0, ?) : (Float, ?))");
        floats(["(3, true)", "(4, false)"], false);
        floats(["(3.0, true)", "(4.0, false)"], false);
        floats(["(_, true)", "(_, false)"], true);
        floats(["(3, (a=true, b=_))", "(4, (a=false, b=_))"], false);
      },
    ),
    test_case(
      "induction step: validity with no cases on concrete type",
      `Quick,
      () => {
        // An InductionStep with no cases on a concrete type (like Int) should be None (not valid)
        // because it's not exhaustive
        let scrut_exp = parse_exp("42"); // Int type - concrete
        let elab = elaborate(scrut_exp);
        let step_kind = StepKindHelpers.mk_induction_step(~exp=elab, ());
        let step = mk_test_step(~step_kind, ());

        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);

        // Check that validity is None - concrete type with no cases is not valid
        switch (model.step_kind) {
        | StepperBase.InductionStep(ind_model) =>
          let ind_validity =
            ind_model.validity
            |> Calc.get_saved_exc(~print="validity not calculated");
          check(
            option(bool),
            "no cases on concrete type is not valid",
            None,
            ind_validity,
          );
        | _ => failwith("Expected InductionStep")
        };
      },
    ),
    test_case(
      "induction step: calculate result expression",
      `Quick,
      () => {
        // An InductionStep should calculate a result expression (join_exp)
        let scrut_exp = parse_exp("n");
        let step_kind = StepKindHelpers.mk_induction_step(~exp=scrut_exp, ());
        let step = mk_test_step(~step_kind, ());

        let (model, _, _) = test_calculate(~exp=parse_exp("true"), step);

        // Check that result and join_exp are calculated
        switch (model.step_kind) {
        | StepperBase.InductionStep(ind_model) =>
          let result = ind_model.result |> Calc.get_saved_opt;
          let join_exp = ind_model.join_exp |> Calc.get_saved_opt;
          // Both should be calculated (even if the result might be an error)
          check(bool, "result is calculated", true, Option.is_some(result));
          check(
            bool,
            "join_exp is calculated",
            true,
            Option.is_some(join_exp),
          );
        | _ => failwith("Expected InductionStep")
        };
      },
    ),
    // Complete proof of xs == xs by induction with proof steps
    test_case(
      "induction step: complete proof xs == xs",
      `Quick,
      () => {
        // Build induction proof: for all xs, xs == xs
        // The inductive case generates an inductive hypothesis "ih: tl == tl"
        // by substituting xs->tl in the goal "xs == xs".
        // Base case: [] == [] (by reflexivity)
        // Inductive case: hd::tl == hd::tl (using reflexivity, with IH available)
        // Note: The IH exists and could be used in a more complex proof
        let step =
          mk_test_step(
            ~step_kind=
              InductionCaseHelpers.mk_induction_with_cases(
                ~scrut_str="xs",
                ~cases=[
                  InductionCaseHelpers.mk_case_with_steps(
                    ~pattern_str="[]",
                    ~goal_str="[] == []",
                    [
                      StepKindHelpers.mk_axiom_step(
                        ~name="Reflexive(==)",
                        ~equality="Reflexive(==)",
                        parse_exp("[] == []"),
                      ),
                    ],
                  ),
                  InductionCaseHelpers.mk_case_with_steps(
                    ~pattern_str="hd::tl",
                    ~goal_str="hd::tl == hd::tl",
                    [
                      StepKindHelpers.mk_axiom_step(
                        ~name="ih",
                        ~equality="ih",
                        parse_exp("tl"),
                      ),
                      StepKindHelpers.mk_axiom_step(
                        ~name="Reflexive(==)",
                        ~equality="Reflexive(==)",
                        parse_exp("hd::tl == hd::tl"),
                      ),
                    ],
                  ),
                ],
              ),
            (),
          );

        // Run calculate on the entire proof structure
        // Need to add xs to context with List type for IH generation to work
        let xs_entry: Ctx.entry =
          VarEntry({
            name: TyVar.of_written("xs"),
            id: Id.invalid,
            typ: List(Atom(Int) |> Typ.temp) |> Typ.temp,
            custom_statics: None,
            member_aliases: [],
            stands_for: None,
          });
        let ctx_with_xs =
          Ctx.extend(Builtins.ctx_init(Some(Int)), xs_entry);
        let (model, _, _) =
          test_calculate(~exp=parse_exp("xs == xs"), ~ctx=ctx_with_xs, step);

        // Verify the proof
        switch (model.step_kind) {
        | InductionStep({ cases, is_exhaustive, validity, _ }) =>
          check(int, "should have 2 cases", 2, List.length(cases));
          check(
            bool,
            "should be exhaustive",
            true,
            is_exhaustive
            |> Calc.get_saved_opt
            |> Option.value(~default=false),
          );

          // Verify inductive hypothesis IS generated
          let inductive_case = List.nth_exn(cases, 1);
          let hypotheses =
            inductive_case.Web.InductionCase.hypotheses
            |> Calc.get_saved_opt
            |> Option.value(~default=[]);

          check(
            int,
            "inductive case should have 2 hypotheses (case_eq and ih)",
            2,
            List.length(hypotheses),
          );

          let has_ih =
            List.exists(
              ~f=((binding, _)) => String.equal(binding.Binding.name, "ih"),
              hypotheses,
            );
          check(bool, "should have 'ih' hypothesis", true, has_ih);

          // Proof should be valid with reflexivity steps
          check(
            option(option(bool)),
            "proof should be valid",
            Some(Some(true)),
            validity |> Calc.get_saved_opt,
          );
        | _ => Alcotest.fail("Expected InductionStep")
        };
      },
    ),
  ],
);
