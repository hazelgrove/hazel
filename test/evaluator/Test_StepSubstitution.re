open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Steps that substitute into a body (let, theorem, function and type
   application, fixpoint unrolling, case selection) record which names they
   substitute, so the stepper can show them next to the step. */

let step_kind =
  testable(Fmt.using(Transition.show_step_kind, Fmt.string), Poly.equal);

/* The kinds of the steps the stepper takes on `s`, in order, always taking
   the first available step. */
let step_kinds = (s: string): list(Transition.step_kind) => {
  let rec go = (fuel, exp) =>
    if (fuel == 0) {
      [];
    } else {
      switch (
        EvaluatorStep.get_status(
          ~settings=CoreSettings.on,
          exp,
          Environment.empty,
        )
      ) {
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

/* Which rule a step came from, ignoring what it carries. */
type rule_form =
  | LetForm
  | TheoremForm
  | FixForm
  | TypFunForm
  | FunForm
  | CaseForm
  | DeferredForm
  | BinOpForm
  | SeqForm
  | UntestedForm;

let rule_form: Transition.step_kind => rule_form =
  fun
  | LetBind(_) => LetForm
  | TheoremBind(_) => TheoremForm
  | FixUnwrap(_) => FixForm
  | TypFunAp(_) => TypFunForm
  | FunAp(_) => FunForm
  | CaseApply(_) => CaseForm
  | DeferredAp => DeferredForm
  | BinOp(_) => BinOpForm
  | Seq => SeqForm
  | InvalidStep
  | VarLookup
  | RecordTheorem
  | WrapClosure
  | FixClosure
  | UpdateTest
  | AscriptionAp
  | BuiltinWrap
  | BuiltinAp(_)
  | UnOp(_)
  | MarkIncomparable
  | Dot
  | Conditional(_)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CompleteClosure
  | CompleteFilter
  | Ascription
  | RemoveTypeAlias
  | RemoveUse
  | RemoveParens
  | RemoveExplicitNonlabel => UntestedForm;

let first_of = (form: rule_form, s: string): Transition.step_kind =>
  switch (List.find(~f=k => Poly.equal(rule_form(k), form), step_kinds(s))) {
  | Some(k) => k
  | None => Alcotest.fail("No matching step in: " ++ s)
  };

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
      first_of(LetForm, "let x = 1 in x + 1")
      |> check_step(
           ~kind=LetBind(["x"]),
           ~justification="substitution for x",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding three variables names them in the line", `Quick, () =>
      first_of(LetForm, "let (a, b, c) = (1, 2, 3) in a + b + c")
      |> check_step(
           ~kind=LetBind(["a", "b", "c"]),
           ~justification="substitution for a, b, c",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding four variables lists them in the popup", `Quick, () =>
      first_of(LetForm, "let (a, b, c, d) = (1, 2, 3, 4) in a + d")
      |> check_step(
           ~kind=LetBind(["a", "b", "c", "d"]),
           ~justification="substitution for ...",
           ~hover_vars=["a", "b", "c", "d"],
         )
    ),
    test_case("Let binding no variables", `Quick, () =>
      first_of(LetForm, "let _ = 1 in 2")
      |> check_step(
           ~kind=LetBind([]),
           ~justification="substitution",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding labeled tuple preserves pattern order", `Quick, () =>
      first_of(LetForm, "let (b=y, a=x) = (a=1, b=2) in x + y")
      |> check_step(
           ~kind=LetBind(["y", "x"]),
           ~justification="substitution for y, x",
           ~hover_vars=[],
         )
    ),
    test_case("Let binding duplicate names records both bindings", `Quick, () =>
      first_of(LetForm, "let (x, x) = (1, 2) in x")
      |> check_step(
           /* the step that takes off the value's parentheses substitutes in
              the pattern first, which renames the second binder */
           ~kind=LetBind(["x", "x'"]),
           ~justification="substitution for x, x'",
           ~hover_vars=[],
         )
    ),
    test_case("Function application names its parameter", `Quick, () =>
      first_of(FunForm, "(fun x -> x + 1)(1)")
      |> check_step(
           ~kind=FunAp(["x"]),
           ~justification="apply function, substituting x",
           ~hover_vars=[],
         )
    ),
    test_case("Function application names its parameters", `Quick, () =>
      first_of(FunForm, "(fun (x, y) -> x + y)(1, 2)")
      |> check_step(
           ~kind=FunAp(["x", "y"]),
           ~justification="apply function, substituting x, y",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Function application with many parameters uses the popup", `Quick, () =>
      first_of(FunForm, "(fun (a, b, c, d) -> a + d)(1, 2, 3, 4)")
      |> check_step(
           ~kind=FunAp(["a", "b", "c", "d"]),
           ~justification="apply function, substituting ...",
           ~hover_vars=["a", "b", "c", "d"],
         )
    ),
    test_case(
      "Function application with unit pattern names nothing", `Quick, () =>
      first_of(FunForm, "(fun () -> 1)()")
      |> check_step(
           ~kind=FunAp([]),
           ~justification="apply function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Function application with wildcard pattern names nothing", `Quick, () =>
      first_of(FunForm, "(fun _ -> 1)(2)")
      |> check_step(
           ~kind=FunAp([]),
           ~justification="apply function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Deferred application names nothing; the later FunAp does",
      `Quick,
      () => {
        let program = "(fun (x, y) -> x + y)(1, _)(2)";
        first_of(DeferredForm, program)
        |> check_step(
             ~kind=DeferredAp,
             ~justification="deferred application",
             ~hover_vars=[],
           );
        first_of(FunForm, program)
        |> check_step(
             ~kind=FunAp(["x", "y"]),
             ~justification="apply function, substituting x, y",
             ~hover_vars=[],
           );
      },
    ),
    test_case("Case selection names the matched rule's variables", `Quick, () =>
      first_of(CaseForm, "case [1, 2] | [] => 0 | hd :: tl => hd end")
      |> check_step(
           ~kind=CaseApply(["hd", "tl"]),
           ~justification="case selection, substituting hd, tl",
           ~hover_vars=[],
         )
    ),
    test_case("Case selection binding nothing names nothing", `Quick, () =>
      first_of(CaseForm, "case 1 | 1 => true | _ => false end")
      |> check_step(
           ~kind=CaseApply([]),
           ~justification="case selection",
           ~hover_vars=[],
         )
    ),
    test_case("Theorem substitution names the theorem", `Quick, () =>
      first_of(TheoremForm, "theorem p = 1 in 2")
      |> check_step(
           ~kind=TheoremBind(["p"]),
           ~justification="theorem substitution for p",
           ~hover_vars=[],
         )
    ),
    test_case("Unrolling a recursive function names it", `Quick, () =>
      first_of(
        FixForm,
        "let f = fun n -> if n == 0 then 0 else f(n - 1) in f(1)",
      )
      |> check_step(
           ~kind=FixUnwrap(["f"]),
           ~justification="unroll fixpoint, substituting f",
           ~hover_vars=[],
         )
    ),
    test_case("Unrolling mutually recursive functions names both", `Quick, () =>
      first_of(FixForm, "let (f, g) = (fun n -> g(n), fun n -> n) in f(1)")
      |> check_step(
           ~kind=FixUnwrap(["f", "g"]),
           ~justification="unroll fixpoint, substituting f, g",
           ~hover_vars=[],
         )
    ),
    test_case("Type application names the type variable", `Quick, () =>
      first_of(TypFunForm, "(typfun a -> fun x : a -> x)@<Int>(1)")
      |> check_step(
           ~kind=TypFunAp(["a"]),
           ~justification="apply type function, substituting a",
           ~hover_vars=[],
         )
    ),
    test_case("Type application names each type variable", `Quick, () =>
      first_of(
        TypFunForm,
        "(typfun a, b -> fun (x : a, y : b) -> x)@<Int, Bool>(1, true)",
      )
      |> check_step(
           ~kind=TypFunAp(["a", "b"]),
           ~justification="apply type function, substituting a, b",
           ~hover_vars=[],
         )
    ),
    test_case("Four type variables go in the popup", `Quick, () =>
      first_of(TypFunForm, "(typfun a, b, c, d -> 1)@<Int, Int, Int, Int>")
      |> check_step(
           ~kind=TypFunAp(["a", "b", "c", "d"]),
           ~justification="apply type function, substituting ...",
           ~hover_vars=["a", "b", "c", "d"],
         )
    ),
    /* The program does not show the names in a constructor's type. */
    test_case("A constructor's type application names nothing", `Quick, () =>
      first_of(TypFunForm, "Some@<Int>(1)")
      |> check_step(
           ~kind=TypFunAp([]),
           ~justification="apply type function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Type application without a type variable names nothing", `Quick, () =>
      first_of(TypFunForm, "(typfun ? -> 1)@<Int>")
      |> check_step(
           ~kind=TypFunAp([]),
           ~justification="apply type function",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Type application disambiguates renamed sibling binders", `Quick, () =>
      first_of(
        TypFunForm,
        "let f : ? = typfun ?, b -> fun x -> x in let g : poly b, c -> ? -> (b, c) = f in g@<Int, String>((1, \"hi\"))",
      )
      |> check_step(
           ~kind=TypFunAp(["b", "b1"]),
           ~justification="apply type function, substituting b, b1",
           ~hover_vars=[],
         )
    ),
    test_case(
      "Non-binding steps have no hover variables",
      `Quick,
      () => {
        first_of(BinOpForm, "1 + 2")
        |> check_step(
             ~kind=BinOp(Operators.Int(Operators.Plus)),
             ~justification="arithmetic",
             ~hover_vars=[],
           );
        first_of(SeqForm, "1; 2")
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
