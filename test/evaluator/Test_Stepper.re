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
    (
      ~fuel=100,
      ~on_state: (Exp.t, list(EvaluatorStep.step)) => unit,
      exp: Exp.t,
    )
    : Exp.t => {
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
  go(fuel, exp);
};

/* The marks the stepper panel puts on a step: it checks the step's own term,
   where the builtins are in scope. */
let marks_in_panel = (exp: Exp.t) => {
  let (info_map, _) =
    Statics.mk(
      ~ana=Unknown(SynSwitch) |> Typ.fresh,
      CoreSettings.on,
      Builtins.ctx_init(None),
      exp,
    );
  Test_Statics_Prelude.errors(info_map)
  |> List.map(~f=((_, marks)) => Test_Statics_Prelude.Marks(marks));
};

/* No state of the stepped program is marked, the elaborated one included. */
let no_marks_when_stepped = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let shown = ref(0);
      let on_state = (exp, _) => {
        shown := shown^ + 1;
        check(
          list(Test_Statics_Prelude.testable_issue),
          Printf.sprintf("state %d: %s", shown^, src),
          [],
          marks_in_panel(exp),
        );
      };
      let _: Exp.t =
        step_through(~fuel=1000, ~on_state, elaborate(parse_exp(src)));
      check(bool, "takes steps", true, shown^ > 1);
    },
  );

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
    /* 2892/F13: a recursive function stands inside itself once unrolled, its
       type variable then under a binder of the same name. */
    no_marks_when_stepped(
      "An unrolled polymorphic function, annotated",
      "let f : poly A -> A -> Int -> Int = typfun A -> fun x -> fun n -> if n == 0 then 0 else f@<A>(x)(n - 1) in f@<Bool>(true)(3)",
    ),
    no_marks_when_stepped(
      "An unrolled polymorphic function, its parameter annotated",
      "let f = typfun A -> fun x : A -> fun n : Int -> if n == 0 then 0 else f@<A>(x)(n - 1) in f@<Bool>(true)(3)",
    ),
    no_marks_when_stepped(
      "A list literal's type in an unrolled polymorphic function",
      "let f : poly A -> A -> Int -> [A] = typfun A -> fun x -> fun n -> if n == 0 then [] else [x] @ f@<A>(x)(n - 1) in f@<Bool>(true)(2)",
    ),
    no_marks_when_stepped(
      "A constructor's type in an unrolled polymorphic function",
      "let f : poly A -> A -> Int -> (+ No + Yes(A)) = typfun A -> fun x -> fun n -> if n == 0 then Yes(x) else case f@<A>(x)(n - 1) | Yes(y) => Yes(y) | No => No end in f@<Bool>(true)(2)",
    ),
    /* Beside an alias of its name, a binder is renamed when the program is
       elaborated; a step then puts it under another so renamed. */
    no_marks_when_stepped(
      "A renamed binder of a function that calls itself",
      "type A = Int in let f : poly A -> [A] -> [A] = typfun A -> fun l -> case l | [] => [] | h :: t => h :: f@<A>(t) end in f@<Bool>([true, false])",
    ),
    no_marks_when_stepped(
      "A constructor pattern under a binder renamed as its own was",
      "type A = Int in let or_else : poly A -> (+ No + Yes(A), A) -> A = typfun A -> fun (o, d) -> case o | Yes(x) => x | No => d end in let same : poly A -> A -> A = typfun A -> fun x -> or_else@<A>((Yes(x), x)) in same@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "Mutually recursive functions",
      "let (e, o) = (fun n -> if n == 0 then true else o(n - 1), fun n -> if n == 0 then false else e(n - 1)) in e(3)",
    ),
    no_marks_when_stepped(
      "Mutually recursive functions, annotated",
      "let (e, o) : (Int -> Bool, Int -> Bool) = (fun n -> if n == 0 then true else o(n - 1), fun n -> if n == 0 then false else e(n - 1)) in e(3)",
    ),
    /* Only the inner binder is renamed. A type of the outer one, still
       called `A`, is not a use of the inner one. */
    no_marks_when_stepped(
      "A parameter's type at the outer of two type variables of one name",
      "(typfun A -> fun k : ((A -> Int) -> Int) -> typfun A -> k(fun y -> 0))@<Bool>(fun g -> g(true))@<Int>",
    ),
    no_marks_when_stepped(
      "A list literal's type at the outer of two type variables of one name",
      "(typfun A -> fun x : A -> typfun A -> fun y : A -> ([x], [y]))@<Int>(1)@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "A constructor and its pattern at the outer of two type variables of one name",
      "(typfun A -> fun x : (+ No + Yes(A)) -> typfun A -> fun y : A -> case x | Yes(z) => (Yes(z) : (+ No + Yes(?)), y) | No => (No : (+ No + Yes(?)), y) end)@<Int>(Yes(1))@<Bool>(true)",
    ),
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
  ],
);
