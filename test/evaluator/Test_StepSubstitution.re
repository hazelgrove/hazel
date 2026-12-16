open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Steps that substitute into a body (let, theorem, fixpoint unroll, type
   function application, function application, case selection) record which
   variables they substitute, so the stepper can show them next to the step. */

let step_kind =
  testable(Fmt.using(Transition.show_step_kind, Fmt.string), Poly.equal);

/* The kinds of the steps the stepper takes on `s`, in order, always taking
   the first available step. */
let step_kinds =
    (~settings=CoreSettings.on, s: string): list(Transition.step_kind) => {
  let rec go = (fuel, exp) =>
    if (fuel == 0) {
      [];
    } else {
      switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
      | AutoStep(step)
      | AvailableSteps([step, ..._]) => [
          EvaluatorStep.get_step_kind(step),
          ...switch (EvaluatorStep.take_step(step)) {
             | Some(exp) => go(fuel - 1, exp)
             | None => []
             },
        ]
      | AvailableSteps([]) => []
      };
    };
  go(200, elaborate(parse_exp(s)));
};

let first_kind =
    (~settings=CoreSettings.on, p: Transition.step_kind => bool, s: string) =>
  switch (List.find(~f=p, step_kinds(~settings, s))) {
  | Some(k) => k
  | None => Alcotest.fail("No matching step in: " ++ s)
  };

let with_fixpoints: CoreSettings.t = {
  ...CoreSettings.on,
  evaluation: {
    ...CoreSettings.on.evaluation,
    show_fixpoints: true,
  },
};

let let_bind_of =
  first_kind(
    fun
    | Transition.LetBind(_) => true
    | _ => false,
  );
let theorem_bind_of =
  first_kind(
    fun
    | Transition.TheoremBind(_) => true
    | _ => false,
  );
let fix_unwrap_of =
  first_kind(
    ~settings=with_fixpoints,
    fun
    | Transition.FixUnwrap(_) => true
    | _ => false,
  );
let typ_fun_ap_of =
  first_kind(
    fun
    | Transition.TypFunAp(_) => true
    | _ => false,
  );
let fun_ap_of =
  first_kind(
    fun
    | Transition.FunAp(_) => true
    | _ => false,
  );
let case_apply_of =
  first_kind(
    fun
    | Transition.CaseApply(_) => true
    | _ => false,
  );

let check_step = (~kind, ~justification, ~hover_vars, k: Transition.step_kind) => {
  check(step_kind, "kind", kind, k);
  check(
    string,
    "justification",
    justification,
    Transition.stepper_justification(k),
  );
  check(
    list(string),
    "hover vars",
    hover_vars,
    Transition.stepper_justification_vars(k),
  );
};

let tests = (
  "Evaluator.StepSubstitution",
  [
    test_case("Let binding one variable names it", `Quick, () =>
      let_bind_of("let x = 1 in x + 1")
      |> check_step(
           ~kind=LetBind(["x"]),
           ~justification="substitution for x",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding several variables lists them on hover", `Quick, () =>
      let_bind_of("let (a, b, c) = (1, 2, 3) in a + b + c")
      |> check_step(
           ~kind=LetBind(["a", "b", "c"]),
           ~justification="substitution for ...",
           ~hover_vars=["a", "b", "c"],
         )
    ),
    test_case("Let binding no variables", `Quick, () =>
      let_bind_of("let _ = 1 in 2")
      |> check_step(
           ~kind=LetBind([]),
           ~justification="substitution",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding labeled tuple preserves pattern order", `Quick, () =>
      let_bind_of("let (b=y, a=x) = (a=1, b=2) in x + y")
      |> check_step(
           ~kind=LetBind(["y", "x"]),
           ~justification="substitution for ...",
           ~hover_vars=["y", "x"],
         )
    ),
    test_case("Let binding duplicate names records both bindings", `Quick, () =>
      let_bind_of("let (x, x) = (1, 2) in x")
      |> check_step(
           ~kind=LetBind(["x", "x"]),
           ~justification="substitution for ...",
           ~hover_vars=["x", "x"],
         )
    ),
    /* Contrasts with LetBind(["x"]), whose label already names x. */
    test_case(
      "Function application lists its single parameter on hover", `Quick, () =>
      fun_ap_of("(fun x -> x + 1)(1)")
      |> check_step(
           ~kind=FunAp(["x"]),
           ~justification="apply function",
           ~hover_vars=["x"],
         )
    ),
    test_case("Function application lists its parameters", `Quick, () =>
      fun_ap_of("(fun (x, y) -> x + y)(1, 2)")
      |> check_step(
           ~kind=FunAp(["x", "y"]),
           ~justification="apply function",
           ~hover_vars=["x", "y"],
         )
    ),
    test_case(
      "Function application with unit pattern has no hover", `Quick, () =>
      fun_ap_of("(fun () -> 1)()")
      |> check_step(
           ~kind=FunAp([]),
           ~justification="apply function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Function application with wildcard pattern has no hover", `Quick, () =>
      fun_ap_of("(fun _ -> 1)(2)")
      |> check_step(
           ~kind=FunAp([]),
           ~justification="apply function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Deferred application has no hover; subsequent FunAp lists params",
      `Quick,
      () => {
        let kinds = step_kinds("(fun (x, y) -> x + y)(1, _)(2)");
        let deferred =
          switch (
            List.find(
              ~f=
                fun
                | Transition.DeferredAp => true
                | _ => false,
              kinds,
            )
          ) {
          | Some(k) => k
          | None => Alcotest.fail("No DeferredAp step")
          };
        check_step(
          ~kind=DeferredAp,
          ~justification="deferred application",
          ~hover_vars=[],
          deferred,
        );
        let fun_ap =
          switch (
            List.find(
              ~f=
                fun
                | Transition.FunAp(_) => true
                | _ => false,
              kinds,
            )
          ) {
          | Some(k) => k
          | None => Alcotest.fail("No FunAp step")
          };
        check_step(
          ~kind=FunAp(["x", "y"]),
          ~justification="apply function",
          ~hover_vars=["x", "y"],
          fun_ap,
        );
      },
    ),
    test_case("Case selection lists the matched rule's variables", `Quick, () =>
      case_apply_of("case [1, 2] | [] => 0 | hd :: tl => hd end")
      |> check_step(
           ~kind=CaseApply(["hd", "tl"]),
           ~justification="case selection",
           ~hover_vars=["hd", "tl"],
         )
    ),
    test_case("Theorem binding one variable names it", `Quick, () =>
      theorem_bind_of("theorem t1 = 1 == 1 in 0")
      |> check_step(
           ~kind=TheoremBind(["t1"]),
           ~justification="theorem substitution for t1",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Theorem binding zero or several variables matches LetBind rule",
      `Quick,
      () => {
        check_step(
          ~kind=TheoremBind([]),
          ~justification="theorem substitution",
          ~hover_vars=[],
          TheoremBind([]),
        );
        check_step(
          ~kind=TheoremBind(["t1", "t2"]),
          ~justification="theorem substitution for ...",
          ~hover_vars=["t1", "t2"],
          TheoremBind(["t1", "t2"]),
        );
      },
    ),
    test_case(
      "Fixpoint unroll lists its recursive variable on hover", `Quick, () =>
      fix_unwrap_of(
        "let f : Int -> Int = fun n -> if n == 0 then 0 else f(n - 1) in f(1)",
      )
      |> check_step(
           ~kind=FixUnwrap(["f"]),
           ~justification="unroll fixpoint",
           ~hover_vars=["f"],
         )
    ),
    test_case(
      "Mutual fixpoint unroll lists all bound variables in pattern order",
      `Quick,
      () =>
      fix_unwrap_of(
        "let (f, g) : (Int -> Int, Int -> Int) = (fun n -> if n == 0 then 0 else g(n - 1), fun n -> if n == 0 then 0 else f(n - 1)) in f(1)",
      )
      |> check_step(
           ~kind=FixUnwrap(["f", "g"]),
           ~justification="unroll fixpoint",
           ~hover_vars=["f", "g"],
         )
    ),
    test_case(
      "Type function application lists its type parameter on hover", `Quick, () =>
      typ_fun_ap_of("(typfun a -> fun (x : a) -> x)@<Int>(1)")
      |> check_step(
           ~kind=TypFunAp(["a"]),
           ~justification="apply type function",
           ~hover_vars=["a"],
         )
    ),
    test_case(
      "Type function application with no type variable has no hover",
      `Quick,
      () =>
      check_step(
        ~kind=TypFunAp([]),
        ~justification="apply type function",
        ~hover_vars=[],
        TypFunAp([]),
      )
    ),
    test_case("Case selection binding nothing has no hover", `Quick, () =>
      case_apply_of("case 1 | 1 => true | _ => false end")
      |> check_step(
           ~kind=CaseApply([]),
           ~justification="case selection",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Non-binding steps have no hover variables",
      `Quick,
      () => {
        first_kind(
          fun
          | Transition.BinOp(_) => true
          | _ => false,
          "1 + 2",
        )
        |> check_step(
             ~kind=BinOp(Operators.Int(Operators.Plus)),
             ~justification="arithmetic",
             ~hover_vars=[],
           );
        first_kind(
          fun
          | Transition.Seq => true
          | _ => false,
          "1; 2",
        )
        |> check_step(~kind=Seq, ~justification="sequence", ~hover_vars=[]);
        List.iter(
          ~f=
            k =>
              check(
                list(string),
                Transition.show_step_kind(k),
                [],
                Transition.stepper_justification_vars(k),
              ),
          Transition.[
            InvalidStep,
            VarLookup,
            Seq,
            RecordTheorem,
            WrapClosure,
            FixClosure,
            UpdateTest,
            DeferredAp,
            AscriptionTypAp,
            AscriptionAp,
            BuiltinWrap,
            BuiltinAp("string_length"),
            UnOp(Operators.Int(Operators.Minus)),
            BinOp(Operators.Int(Operators.Plus)),
            MarkIncomparable,
            Dot,
            Conditional(true),
            Projection,
            TupleExtension,
            ListCons,
            ListConcat,
            CompleteClosure,
            CompleteFilter,
            Ascription,
            RemoveTypeAlias,
            RemoveUse,
            RemoveParens,
          ],
        );
      },
    ),
  ],
);
