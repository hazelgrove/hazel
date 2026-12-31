open Alcotest;
open Language;
open Test_Evaluator_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* A step records which names it substitutes, so the stepper can show
   them next to the step. A theorem step records the name of its fact. */

let step_kind =
  testable(Fmt.using(Transition.show_step_kind, Fmt.string), Poly.equal);

/* The kinds of the steps the stepper takes on `s`, in order, always taking
   the first available step. */
let step_kinds = (s: string): list(Transition.step_kind) => {
  let kinds = ref([]);
  let _ =
    Test_Stepper.step_through(
      ~on_state=
        (_, steps) =>
          kinds :=
            kinds^
            @ List.map(~f=EvaluatorStep.get_step_kind, List.take(steps, 1)),
      elaborate(parse_exp(s)),
    );
  kinds^;
};

/* The text as it is drawn. H.inner_text strips each piece and joins them with
   spaces. */
let rec drawn_text = (node: H.t): string =>
  switch (node) {
  | Text(text) => text
  | Element({ children, _ }) =>
    String.concat(List.map(children, ~f=drawn_text))
  | Widget => ""
  };

/* What the view of a step shows: its line, the names in the code font, and
   whether they are in a popup. */
let view = (kind: Transition.step_kind): (string, list(string), bool) => {
  let node = Web.SingleStep.justification_view(kind) |> H.unsafe_convert_exn;
  let names = node =>
    List.map(H.select(node, ~selector=".substituted-var"), ~f=H.inner_text);
  switch (node) {
  | Text(line) => (line, [], false)
  | Element(_) =>
    switch (H.select_first(node, ~selector=".substitutions-hint")) {
    | Some(hint) => (H.inner_text(hint), names(node), true)
    | None => (drawn_text(node), names(node), false)
    }
  | Widget => fail("a widget as a step's label")
  };
};

/* The names are in the line, in the code font, or in the popup that the line's
   "..." stands for. */
let names_have_a_place = (kind: Transition.step_kind): bool => {
  let (line, names, in_popup) = view(kind);
  String.is_suffix(
    line,
    ~suffix=in_popup ? "..." : String.concat(~sep=", ", names),
  )
  && List.equal(
       String.equal,
       names,
       Transition.stepper_justification(kind).names,
     );
};

/* Stepping `s` takes a step of exactly this kind, which the stepper shows
   like this. */
let check_step = (s: string, ~kind, ~justification, ~hover_vars) => {
  let kinds = step_kinds(s);
  check(
    list(step_kind),
    "steps with names that are not shown",
    [],
    List.filter(kinds, ~f=kind => !names_have_a_place(kind)),
  );
  if (!List.mem(kinds, kind, ~equal=Poly.equal)) {
    check(list(step_kind), "no such step", [kind], kinds);
  };
  let (line, names, in_popup) = view(kind);
  check(string, "justification", justification, line);
  check(list(string), "hover vars", hover_vars, in_popup ? names : []);
};

/* Every name is shown exactly once, in the code font: in the line, or else in
   the popup that the line's "..." stands for, which Tab reaches. */
let names_shown_once =
  QCheck.Test.make(
    ~name="The view shows every name once, in the line or in the popup",
    ~count=200,
    QCheck.(
      list_size(
        Gen.int_range(0, 6),
        string_size_of(Gen.int_range(1, 12), Gen.char_range('a', 'z')),
      )
    ),
    names => {
      let (line, shown, in_popup) = view(LetBind(names));
      let in_line =
        List.is_empty(names)
          ? "substitution"
          : "substitution for " ++ String.concat(~sep=", ", names);
      List.equal(String.equal, shown, names)
      && String.equal(line, in_popup ? "substitution for ..." : in_line)
      && Bool.equal(
           in_popup,
           Web.SingleStep.justification_view(LetBind(names))
           |> H.unsafe_convert_exn
           |> H.to_string_html
           |> String.is_substring(~substring="tabindex=\"0\""),
         );
    },
  );

/* A theorem's name replaces nothing. */
let popup_headings = () => {
  let heading = kind =>
    Web.SingleStep.justification_view(kind)
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector=".substitutions-label")
    |> H.inner_text;
  let names = ["addition_is_commutative"];
  check(string, "let", "substituted", heading(LetBind(names)));
  check(string, "theorem", "theorem", heading(TheoremBind(names)));
};

/* A user can choose between substituting the whole right-hand side and
   stepping inside it. Only an abbreviated label should offer a popup. */
let offered_labels = {
  let compared = QuickAndSlow.aim(~minimum=1, "programs offering a step");
  let plain = QuickAndSlow.aim(~minimum=1, "labels without a popup");
  let abbreviated = QuickAndSlow.aim(~minimum=1, "labels with a popup");
  QuickAndSlow.law(
    ~quick=30,
    ~count=1000,
    ~aims=[compared, plain, abbreviated],
    "A step shows the names it substitutes, in the line or in a popup",
    ~slow_cases=QCheck_Util.arb_exp_full(),
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    rhs => {
      open IdTagged.FreshGrammar;
      let name = "value_before_rounding";
      let program = Exp.let_(Pat.var(name), rhs, Exp.var(name));
      let steps =
        Test_Stepper.offered_steps(
          ~env=Builtins.env_init,
          elaborate(program),
        );
      if (!List.is_empty(steps)) {
        QuickAndSlow.reach(compared);
      };
      List.for_all(
        steps,
        ~f=step => {
          let kind = EvaluatorStep.get_step_kind(step);
          let (_, _, in_popup) = view(kind);
          QuickAndSlow.reach(in_popup ? abbreviated : plain);
          names_have_a_place(kind);
        },
      );
    },
  );
};

let tests = (
  "Evaluator.StepSubstitution",
  offered_labels
  @ [
    QCheck_alcotest.to_alcotest(~speed_level=`Quick, names_shown_once),
    test_case("The popup says what its names are", `Quick, popup_headings),
    test_case("Short names stand in the line, however many", `Quick, () =>
      check_step(
        "let (a, b, c, d) = (1, 2, 3, 4) in a + d",
        ~kind=LetBind(["a", "b", "c", "d"]),
        ~justification="substitution for a, b, c, d",
        ~hover_vars=[],
      )
    ),
    test_case(
      "The names fit up to twenty columns, including the separator",
      `Quick,
      () => {
        /* 税 takes two columns, one character and three bytes. */
        check_step(
          "let (starting_balance, 税) = (8, 2) in starting_balance - 税",
          ~kind=LetBind(["starting_balance", "税"]),
          ~justification="substitution for starting_balance, 税",
          ~hover_vars=[],
        );
        check_step(
          "let (remaining_balance, 税) = (8, 2) in remaining_balance - 税",
          ~kind=LetBind(["remaining_balance", "税"]),
          ~justification="substitution for ...",
          ~hover_vars=["remaining_balance", "税"],
        );
      },
    ),
    test_case("Let binding no variables", `Quick, () =>
      check_step(
        "let _ = 1 in 2",
        ~kind=LetBind([]),
        ~justification="substitution",
        ~hover_vars=[],
      )
    ),
    test_case("Let binding labeled tuple preserves pattern order", `Quick, () =>
      check_step(
        "let (b=y, a=x) = (a=1, b=2) in x + y",
        ~kind=LetBind(["y", "x"]),
        ~justification="substitution for y, x",
        ~hover_vars=[],
      )
    ),
    test_case("Let binding duplicate names records both bindings", `Quick, () =>
      check_step(
        "let (x, x) = (1, 2) in x",
        /* the step that takes off the value's parentheses substitutes in
           the pattern first, which renames the second binder */
        ~kind=LetBind(["x", "x'"]),
        ~justification="substitution for x, x'",
        ~hover_vars=[],
      )
    ),
    test_case(
      "Function application names parameters, not argument labels", `Quick, () =>
      check_step(
        "(fun (_=x, b=y) -> x + y)(_=1, b=2)",
        ~kind=FunAp(["x", "y"]),
        ~justification="apply function, substituting x, y",
        ~hover_vars=[],
      )
    ),
    test_case(
      "Function application with a long parameter list uses the popup",
      `Quick,
      () =>
      check_step(
        "(fun (alpha, beta, gamma, delta) -> alpha)(1, 2, 3, 4)",
        ~kind=FunAp(["alpha", "beta", "gamma", "delta"]),
        ~justification="apply function, substituting ...",
        ~hover_vars=["alpha", "beta", "gamma", "delta"],
      )
    ),
    test_case(
      "Function application with unit pattern names nothing", `Quick, () =>
      check_step(
        "(fun () -> 1)()",
        ~kind=FunAp([]),
        ~justification="apply function",
        ~hover_vars=[],
      )
    ),
    test_case(
      "Function application with wildcard pattern names nothing", `Quick, () =>
      check_step(
        "(fun _ -> 1)(2)",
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
        check_step(
          program,
          ~kind=DeferredAp,
          ~justification="deferred application",
          ~hover_vars=[],
        );
        check_step(
          program,
          ~kind=FunAp(["x", "y"]),
          ~justification="apply function, substituting x, y",
          ~hover_vars=[],
        );
      },
    ),
    test_case("Case selection names the matched rule's variables", `Quick, () =>
      check_step(
        "case [1, 2] | [] => 0 | hd :: tl => hd end",
        ~kind=CaseApply(["hd", "tl"]),
        ~justification="case selection, substituting hd, tl",
        ~hover_vars=[],
      )
    ),
    test_case("Case selection binding nothing names nothing", `Quick, () =>
      check_step(
        "case 1 | 1 => true | _ => false end",
        ~kind=CaseApply([]),
        ~justification="case selection",
        ~hover_vars=[],
      )
    ),
    test_case("The theorem step names the fact", `Quick, () =>
      check_step(
        "theorem p = 1 in 2",
        ~kind=TheoremBind(["p"]),
        ~justification="theorem p",
        ~hover_vars=[],
      )
    ),
    test_case("Unrolling a recursive function names it", `Quick, () =>
      check_step(
        "let f = fun n -> if n == 0 then 0 else f(n - 1) in f(1)",
        ~kind=FixUnwrap(["f"]),
        ~justification="unroll fixpoint, substituting f",
        ~hover_vars=[],
      )
    ),
    test_case("Unrolling mutually recursive functions names both", `Quick, () =>
      check_step(
        "let (f, g) = (fun n -> g(n), fun n -> n) in f(1)",
        ~kind=FixUnwrap(["f", "g"]),
        ~justification="unroll fixpoint, substituting f, g",
        ~hover_vars=[],
      )
    ),
    test_case("Type application names the type variable", `Quick, () =>
      check_step(
        "(typfun a -> fun x : a -> x)@<Int>(1)",
        ~kind=TypFunAp(["a"]),
        ~justification="apply type function, substituting a",
        ~hover_vars=[],
      )
    ),
    test_case("Type application skips unnamed parameters", `Quick, () =>
      check_step(
        "(typfun first, ?, third -> 7)@<Int, Bool, String>",
        ~kind=TypFunAp(["first", "third"]),
        ~justification="apply type function, substituting first, third",
        ~hover_vars=[],
      )
    ),
    test_case(
      "A cast can supply a sibling's type name",
      `Quick,
      () => {
        check_step(
          "let f : ? = typfun ?, b -> 1 in let g : poly b, c -> ? = f in g@<Int, Bool>",
          ~kind=TypFunAp(["b", "b1"]),
          ~justification="apply type function, substituting b, b1",
          ~hover_vars=[],
        );
        check_step(
          "let f : ? = typfun b, ? -> 1 in let g : poly a, b -> ? = f in g@<Int, Bool>",
          ~kind=TypFunAp(["b1", "b"]),
          ~justification="apply type function, substituting b1, b",
          ~hover_vars=[],
        );
        /* Mentioning the renamed parameter must not also displace
           its sibling. */
        check_step(
          "let f : ? = typfun b, ? -> fun (x : b) -> x in let g : poly a, b -> ? = f in g@<Int, Bool>",
          ~kind=TypFunAp(["b1", "b"]),
          ~justification="apply type function, substituting b1, b",
          ~hover_vars=[],
        );
      },
    ),
    test_case(
      "Type application without a type variable names nothing", `Quick, () =>
      check_step(
        "(typfun ? -> 1)@<Int>",
        ~kind=TypFunAp([]),
        ~justification="apply type function",
        ~hover_vars=[],
      )
    ),
    test_case(
      "Module bindings show exported names in pattern order",
      `Quick,
      () => {
        check_step(
          "{ let (a=x,b=y) = (a=1,b=2) }",
          ~kind=ModuleBind(["x", "y"]),
          ~justification="module binding for x, y",
          ~hover_vars=[],
        );
        check_step(
          "{ let (alpha, beta, gamma, delta) = (1,2,3,4) }",
          ~kind=ModuleBind(["alpha", "beta", "gamma", "delta"]),
          ~justification="module binding for ...",
          ~hover_vars=["alpha", "beta", "gamma", "delta"],
        );
        check_step(
          "{ let _ = 1 }",
          ~kind=ModuleBind([]),
          ~justification="module binding",
          ~hover_vars=[],
        );
      },
    ),
    test_case(
      "Non-binding steps name nothing",
      `Quick,
      () => {
        check_step(
          "1 + 2",
          ~kind=BinOp(Operators.Int(Operators.Plus)),
          ~justification="arithmetic",
          ~hover_vars=[],
        );
        check_step(
          "1; 2",
          ~kind=Seq,
          ~justification="sequence",
          ~hover_vars=[],
        );
      },
    ),
  ],
);
