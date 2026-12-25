open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let id_testable = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let offered_steps = (exp: Exp.t): list(EvaluatorStep.step) =>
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

/* A step saved with `persist` must be found again in the state that offered
   it. */
let check_refreshes_to_itself = (exp: Exp.t, step: EvaluatorStep.step) =>
  check(
    option(id_testable),
    Transition.show_step_kind(EvaluatorStep.get_step_kind(step))
    ++ " refreshes to itself",
    Some(EvaluatorStep.get_step_id(step)),
    EvaluatorStep.refresh_step(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
      EvaluatorStep.persist(step),
    )
    |> Option.map(~f=((_, step)) => EvaluatorStep.get_step_id(step)),
  );

/* Steps `exp` to completion, always taking the first offered step, and calls
   `on_state(exp, steps)` on every state reached (including the final one)
   with the steps offered there. Returns the final state. */
let step_through =
    (~on_state: (Exp.t, list(EvaluatorStep.step)) => unit, exp: Exp.t): Exp.t => {
  let rec go = (fuel, exp) => {
    let steps = offered_steps(exp);
    on_state(exp, steps);
    switch (steps) {
    | [] => exp
    | [step, ..._] =>
      if (fuel == 0) {
        Alcotest.fail("Step limit exceeded");
      };
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(fuel - 1, exp)
      | None => Alcotest.fail("take_step failed")
      };
    };
  };
  go(100, exp);
};

/* Elaborates `body` under a recursive `fac` whose calls are wrapped in a
   `pause fac($v)` filter, so the filter sits directly around each redex
   (#2331). */
let pause_fac_program = (body: string): Exp.t =>
  elaborate(
    parse_exp(
      {|let fac : Int -> Int =
          fun n -> if n < 2 then 2 else n * fac(n - 1)
        in
        pause fac($v) in
        |}
      ++ body,
    ),
  );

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
    /* #2331: a `pause` filter directly around a redex made
       EvaluatorStep.persist raise "exp_idx: e1 not found in e2", crashing
       the stepper. Every step offered along the way must persist and
       refresh back to itself. */
    test_case(
      "Steps under a pause filter persist and refresh (#2331)", `Quick, () => {
      check(
        dhexp_typ,
        "fac(3) = 12",
        parse_exp("12"),
        step_through(
          ~on_state=
            (exp, steps) =>
              List.iter(steps, ~f=check_refreshes_to_itself(exp)),
          pause_fac_program("fac(3)"),
        ),
      )
    }),
    /* `nth_exp` must invert `exp_idx` for every subexpression, including
       equal-up-to-wrapper occurrences (siblings, and a `pause` filter
       directly around a redex, #2331). Checked on every state along the
       evaluation of a program with a `pause` filter. */
    test_case(
      "nth_exp inverts exp_idx on every subexpression (#2331)",
      `Quick,
      () => {
        let check_all = (e: Exp.t) => {
          let subs = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (cont, sub) => {
                  subs := [sub, ...subs^];
                  cont(sub);
                },
              e,
            );
          List.iter(subs^, ~f=sub =>
            check(
              bool,
              "nth_exp (exp_idx sub e) returns sub",
              true,
              switch (ProofHacks.nth_exp(sub, ProofHacks.exp_idx(sub, e), e)) {
              | Some(found) => Id.equal(Exp.rep_id(found), Exp.rep_id(sub))
              | None => false
              },
            )
          );
        };
        let _ =
          step_through(
            ~on_state=(exp, _) => check_all(exp),
            pause_fac_program("fac(3) + fac(3)"),
          );
        ();
      },
    ),
    /* Issue #2790: substituting into a mismatched annotation leaves the
       copied term under an Asc wrapper that equals it up to ascriptions.
       Every offered step must still persist and refresh to itself. */
    test_case(
      "Steps inside a substituted ascription persist",
      `Quick,
      () => {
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
              offered_steps(exp),
            )
            |> Option.bind(~f=EvaluatorStep.take_step)
          ) {
          | Some(exp) => exp
          | None => fail("expected a LetBind(x) step")
          };
        let steps = offered_steps(exp);
        check(bool, "steps are offered", false, List.is_empty(steps));
        List.iter(steps, ~f=check_refreshes_to_itself(exp));
      },
    ),
    /* The stepper runs the builtins by substituting env_init into the
       program (StepperView.calculate). A builtin's own calls to other
       builtins must go in with it, out of reach of the user's bindings
       (issue 2685). */
    test_case(
      "slice steps to its value under a user's drop",
      `Quick,
      () => {
        let program =
          elaborate(
            parse_exp(
              {|let drop = fun (xs, n) -> xs in slice(1, 2, [10, 20])|},
            ),
          )
          |> Substitution.in_exp(Builtins.env_init)
          |> Exp.replace_all_ids;
        check(
          testable_exp(),
          "final state",
          parse_exp("[20]"),
          step_through(~on_state=(_, _) => (), program),
        );
      },
    ),
    /* exp_idx and nth_exp must stay inverse on nested occurrences: in
       `(1 : Int) : Int`, both ascriptions, the parentheses and the literal
       all equal `1` up to ascriptions, and are indexed in pre-order. */
    test_case(
      "exp_idx and nth_exp round-trip on nested ascriptions",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let literal = Exp.int(1);
        let inner = Exp.asc(literal, Typ.int());
        let parens = Exp.parens(inner);
        let root = Exp.asc(parens, Typ.int());
        let pre_order = [root, parens, inner, literal];
        let nth_id = i =>
          ProofHacks.nth_exp(literal, i, root)
          |> Option.map(~f=Language.Exp.rep_id);
        List.iteri(
          pre_order,
          ~f=(i, node) => {
            check(int, "exp_idx", i, ProofHacks.exp_idx(node, root));
            check(
              option(id_testable),
              "nth_exp returns the same node",
              Some(Language.Exp.rep_id(node)),
              nth_id(i),
            );
          },
        );
        check(
          option(id_testable),
          "there are no other occurrences",
          None,
          nth_id(List.length(pre_order)),
        );
      },
    ),
    /* 2782/F143: an argument that had yet to run was cast, and the cast went into
       its branches, without end. */
    test_case(
      "Stepping a labeled function called through ? on if/let terminates",
      `Quick,
      () => {
      List.iter(
        [
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub in g(if true then (a=10, b=3) else (a=0, b=0))",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub in g(let p = (a=10, b=3) in p)",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in sub(b=_, a=5)(1)",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : Int -> Int = sub(_, 3) in g(10)",
        ],
        ~f=src => {
          let expected =
            switch (src) {
            | s when String.is_substring(s, ~substring="a=5") => "4"
            | _ => "7"
            };
          check(
            dhexp_typ,
            src,
            parse_exp(expected),
            step_through(
              ~on_state=(_, _) => (),
              elaborate(parse_exp(src)),
            ),
          );
        },
      )
    }),
    /* The steps of a `case` are not shown, so they are taken without asking. */
    test_case(
      "A case is matched only once its scrutinee has a value", `Quick, () =>
      List.iter(
        [
          ("case 1 + 1 | x => fun y -> x end", "fun y -> 2"),
          (
            "case [1 + 1] | [x] => fun y -> x | _ => fun y -> 0 end",
            "fun y -> 2",
          ),
          ("case (1 + 1, 2) | (x, z) => fun y -> x end", "fun y -> 2"),
        ],
        ~f=((src, expected)) =>
        check(
          dhexp_typ,
          src,
          parse_exp(expected),
          step_through(~on_state=(_, _) => (), elaborate(parse_exp(src))),
        )
      )
    ),
    test_case(
      "A derivation term reads the variables that it quotes", `Quick, () =>
      List.iter(
        [
          "let $x = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
          "let $t = of_alfa_typ Num end in of_alfa_exp fun x : $t -> x end",
          "let $x = of_alfa_exp 2 end in (fun $y -> of_alfa_exp $x + $y end)(of_alfa_exp $x end)",
          "let $p = of_alfa_pat x end in of_alfa_exp fun $p -> x end",
          "let $a = of_alfa_tpat a end in of_alfa_typ rec $a -> Num end",
          /* A term of another sort, a value that is no term, and no value. */
          "let $t = of_alfa_typ Num end in of_alfa_exp $t + 1 end",
          "let $x = 3 in of_alfa_exp $x + 1 end",
          "of_alfa_exp $x + 1 end",
          /* In a term that is malformed, the parts are read too. */
          "let $a = of_alfa_tpat a end in of_alfa_typ rec $a is Num end",
          /* The variable that has no definition is what is not found. */
          "let $x = $u in of_alfa_exp $x + 1 end",
        ],
        ~f=src => {
          let elaborated = elaborate(parse_exp(src));
          check(
            dhexp_typ,
            src,
            evaluate(elaborated),
            step_through(~on_state=(_, _) => (), elaborated),
          );
        },
      )
    ),
    /* Otherwise the unfinished definition is no derivation term, for good. */
    test_case(
      "What is quoted is bound only once it has a value",
      `Quick,
      () => {
        let rec go = (choose, fuel, exp) =>
          switch (fuel > 0 ? single_step(~choose, exp) : None) {
          | Some(exp) => go(choose, fuel - 1, exp)
          | None => exp
          };
        List.iter(
          [
            (
              "let $x = if true then of_alfa_exp 2 end else of_alfa_exp 3 end in of_alfa_exp $x + 1 end",
              "of_alfa_exp 2 + 1 end",
            ),
            (
              "(fun $x -> of_alfa_exp $x + 1 end)(if true then of_alfa_exp 2 end else of_alfa_exp 3 end)",
              "of_alfa_exp 2 + 1 end",
            ),
            (
              "let f = fun $x -> of_alfa_exp $x + 1 end in f(f(of_alfa_exp 2 end))",
              "of_alfa_exp 2 + 1 + 1 end",
            ),
            (
              "case (if true then of_alfa_exp 2 end else of_alfa_exp 3 end) | $x => of_alfa_exp $x + 1 end end",
              "of_alfa_exp 2 + 1 end",
            ),
            /* What does not quote it can be bound before. */
            ("let $x = of_alfa_exp 2 end in 1 + 1", "2"),
          ],
          ~f=((src, expected)) => {
            let elaborated = elaborate(parse_exp(src));
            check(
              dhexp_typ,
              src,
              parse_exp(expected),
              evaluate(elaborated),
            );
            List.iter([List.hd, List.last], ~f=choose =>
              check(
                dhexp_typ,
                src,
                parse_exp(expected),
                go(choose, 100, elaborated),
              )
            );
          },
        );
      },
    ),
    test_case(
      "A name annotated with the type of derivation terms can be quoted",
      `Quick,
      () =>
      List.iter(
        [
          "let $x : ALFAExp = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
          "(fun $x : ALFAExp -> of_alfa_exp $x + 1 end)(of_alfa_exp 2 end)",
          "type T = ALFAExp in let $x : T = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
          "let ($x, y) : (ALFAExp, Int) = (of_alfa_exp 2 end, 1) in of_alfa_exp $x + 1 end",
          "let $x : ? = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
        ],
        ~f=src => {
          let (info_map, elaborated) =
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              parse_exp(src),
            );
          check(
            int,
            src ++ ": static errors",
            0,
            List.length(Statics.Map.error_ids(info_map)),
          );
          let expected = parse_exp("of_alfa_exp 2 + 1 end");
          check(dhexp_typ, src, expected, evaluate(elaborated));
          check(
            dhexp_typ,
            src,
            expected,
            step_through(~on_state=(_, _) => (), elaborated),
          );
        },
      )
    ),
  ],
);
