open Alcotest;
open Language;
open Test_Evaluator_Prelude;

open IdTagged.FreshGrammar;
open Exp;

/* A label not known yet is a hole in the value, so a final tuple or
   partial application carrying one is indeterminate. */
let finality_case = (name, ~indet, src) =>
  test_case(name, `Quick, () =>
    check(
      Alcotest.string,
      "final form",
      indet ? "indet" : "value",
      switch (
        ValueChecker.check_value(Environment.empty, parse_and_evaluate(src))
      ) {
      | Value => "value"
      | Indet => "indet"
      | Expr => "expression"
      },
    )
  );
let finality_tests = [
  finality_case(
    "A tuple with a label not known yet is indet",
    ~indet=true,
    "(?=1, b=2)",
  ),
  finality_case(
    "A tuple with known labels is a value",
    ~indet=false,
    "(a=1, b=2)",
  ),
  finality_case(
    "A partial application with a label not known yet is indet",
    ~indet=true,
    "string_concat(?=\"a\", _)",
  ),
  finality_case(
    "A partial application with known labels is a value",
    ~indet=false,
    "string_concat(\"a\", _)",
  ),
];

let tests = (
  "Evaluator.LabeledTuples",
  finality_tests
  @ [
    test_case(
      "Unknown label keeps a named let pattern indeterminate",
      `Quick,
      () => {
        let program = "let (a=x, b=y) = (?=1, b=2) in x";
        parse_and_evaluate_test(program, program);
      },
    ),
    /* The cast stays: filling the hole with a label other than a would
       make it fail */
    test_case("Typed let keeps the cast of an unknown field label", `Quick, () =>
      parse_and_evaluate_test(
        "((?=1, b=2) : (a=Int, b=Int)).a",
        "let t : (a=Int, b=Int) = (?=1, b=2) in t.a",
      )
    ),
    test_case(
      "Unknown argument label does not reduce a function application",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "(fun (a=x : Int, b=y : Int) -> x)(?=1, b=2)",
        "let f = fun (a=x : Int, b=y : Int) -> x in f(?=1, b=2)",
      )
    ),
    test_case(
      "Equality after extension keeps unknown labels indeterminate", `Quick, () =>
      parse_and_evaluate_test(
        "(?=1, 2, 3) == (?=1, 2, 3)",
        "((?=1) ... (2, 3)) == ((?=1) ... (2, 3))",
      )
    ),
    /* Filling ? with b would join the entries, so the extension waits */
    test_case(
      "Tuple extension waits on an unknown label that could collide",
      `Quick,
      () =>
      parse_and_evaluate_test("(?=1) ... (b=2)", "(?=1) ... (b=2)")
    ),
    test_case(
      "Tuple extension waits on a right-hand unknown label", `Quick, () =>
      parse_and_evaluate_test("(a=1) ... (?=2)", "(a=1) ... (?=2)")
    ),
    test_case("Tuple extension waits on two unknown labels", `Quick, () =>
      parse_and_evaluate_test("(?=1) ... (?=2)", "(?=1) ... (?=2)")
    ),
    /* No fill of ? can collide with unlabeled entries */
    test_case(
      "Tuple extension of an unknown label with unlabeled entries steps",
      `Quick,
      () =>
      parse_and_evaluate_test("(?=1, 2, 3)", "(?=1) ... (2, 3)")
    ),
    /* ? cannot be filled with b, which the left side already names */
    test_case(
      "Tuple extension steps when no valid fill of an unknown label collides",
      `Quick,
      () =>
      parse_and_evaluate_test("(?=1, b=2)", "(?=1, b=3) ... (b=2)")
    ),
    /* ? cannot be filled with b, which the right side already names */
    test_case(
      "Tuple extension steps when no valid fill of a right-hand unknown label collides",
      `Quick,
      () =>
      parse_and_evaluate_test("(b=3, ?=2)", "(b=1) ... (b=3, ?=2)")
    ),
    /* ? could be filled with c, which would then be omitted */
    test_case("Omitting labels waits on an unknown label", `Quick, () =>
      check(
        Alcotest.string,
        "still an application",
        Language.Exp.show_cls(Language.Exp.Ap),
        Language.Exp.show_cls(
          Language.Exp.cls_of_term(
            Language.Exp.term_of(
              parse_and_evaluate("omit_labels((?=1, b=2), `c`)"),
            ),
          ),
        ),
      )
    ),
    /* ? cannot be filled with b, which the tuple already names */
    test_case(
      "Omitting a label the tuple names steps past an unknown label",
      `Quick,
      () =>
      parse_and_evaluate_test("(?=1)", "omit_labels((?=1, b=2), `b`)")
    ),
    /* Every valid fill of ? differs from b, so the projection is 2 */
    test_case("Projecting past an unknown label steps", `Quick, () =>
      parse_and_evaluate_test("2", "(?=1, b=2).b")
    ),
    test_case("Reordered labeled partial application evaluates", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun (a=x : Int, b=y : String) -> x in f(b=_, a=1)(\"hi\")",
      )
    ),
    test_case(
      "Multiple reordered deferrals evaluate in parameter order", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun (a=x : Int, b=y : String) -> x in f(b=_, a=_)(1, \"hi\")",
      )
    ),
    /* A deferral's arguments are unlabeled, so labeled ones do not fill it */
    test_case("Labeled arguments to a deferral are indeterminate", `Quick, () =>
      switch (
        parse_and_evaluate(
          "let f = fun (a=x : Int, b=y : Int) -> x - y in f(a=_, b=_)(a=10, b=3)",
        ).
          term
      ) {
      | Ap(_, { term: DeferredAp(_), _ }, _) => ()
      | _ => fail("the deferred application was applied")
      }
    ),
    test_case(
      "Automatic label insertion in pattern for labeled tuple", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let x : (a=Int) -> Int = fun a -> a in x(2)|},
      )
    ),
    test_case("Ascription removal for labels in let pattern", `Quick, () => {
      parse_and_evaluate_test("(a=1)", {|let x : (a=Int) = (a=1) in x|})
    }),
    /* The second entry's label differs from the type's, so the ascription
       stays stuck, as one of another size does (Cyrus, #2982) */
    test_case("Repeated label ascribed to a labeled tuple type", `Quick, () =>
      parse_and_evaluate_test(
        {|(a=1, a=2) : (a=Int, b=Int)|},
        {|((a=1, a=2) : (a=Int, b=Int))|},
      )
    ),
    test_case("Labeled tuple field access", `Quick, () =>
      parse_and_evaluate_test("1", {|(a=1,b=2).a|})
    ),
    test_case(
      "A value lifted into a singleton tuple keeps its elaboration's labels",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        {|let f = fun (t : (a=(b=Int, c=Int))) -> t.a.b in f((1, 2))|},
      )
    ),
    test_case(
      "A module lifted into a singleton tuple runs as if labelled by hand",
      `Quick,
      () =>
      evaluation_test(
        "lifted module",
        evaluate(
          elaborate(
            parse_exp({|let x : (a=(y=Int)) = (a={ let y = 1 }) in x.a.y|}),
          ),
        ),
        elaborate(
          parse_exp({|let x : (a=(y=Int)) = { let y = 1 } in x.a.y|}),
        ),
      )
    ),
    test_case("Anonymous function with explicit label", `Quick, () => {
      parse_and_evaluate_test(
        "5",
        {|let fn : (a=String) -> Int =
  fun (a=a : String) -> string_length(a)
in fn("hello")|},
      )
    }),
    test_case("Anonymous function without explicit label", `Quick, () => {
      parse_and_evaluate_test(
        "5",
        {|let fn : (a=String) -> Int =
            fun (a : String) -> string_length(a)
          in fn("hello")|},
      )
    }),
    test_case("Inconsistent labels", `Quick, () => {
      parse_and_evaluate_test(
        {|(a=3, b="") : (c=Bool, d=Float)|},
        {|(a=3, b="") : (c=Bool, d=Float)|},
      )
    }),
    test_case("Dot operation for missing label", `Quick, () =>
      parse_and_evaluate_test("(a=1,b=2).c", "(a=1,b=2).c")
    ),
    test_case(
      "Unlabeled pattern binds a labeled element's value, not its label (#2070)",
      `Quick,
      () =>
      parse_and_evaluate_test("3", {|let (a,b,c) = (?=1, 2, b=3) in c|})
    ),
    test_case("Desructuring labeled tuple", `Quick, () =>
      parse_and_evaluate_test(
        "(1, 2, 3.0)",
        {|let (a=a', b=b', c) = (a=1, b=2, 3.0) in (a',b',c)|},
      )
    ),
    test_case("Labeled tuple projection", `Quick, () =>
      evaluation_test(
        "(a=1, b=2, c=?).a",
        int(1),
        dot(
          tuple_entries([
            labeled("a", int(1)),
            labeled("b", int(2)),
            labeled("c", empty_hole()),
          ]),
          Label.label("a"),
        ),
      )
    ),
    test_case("hole field projection", `Quick, () =>
      parse_and_evaluate_test("?.a", "?.a")
    ),
    test_case(
      "Indet projection",
      `Quick,
      () => {
        parse_and_evaluate_test("(true) . a", "(true) . a");
        parse_and_evaluate_test("((true) . a): Int", "((true) . a): Int");
        parse_and_evaluate_test(
          ~msg="Duplicate labels projected are indet",
          "(a=1, a=2).a",
          {|(a=1, a=2).a|},
        );
      },
    ),
    test_case(
      "Extension",
      `Quick,
      () => {
        parse_and_evaluate_test("(a=1,b=2,c=3)", {|(a=1, b=2) ... (c=3)|});
        parse_and_evaluate_test("(1,2,3,4)", {|(1, 2) ... (3, 4)|});
        parse_and_evaluate_test(
          "(a=1, b=2, 3, c=4)",
          {|(a=0, b=2) ... (a=1, 3, c=4)|},
        );
      },
    ),
    test_case("labeled tuple multi-label selection", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1, b=2)",
        {|select_labels((a=1,b=2,c=3), `a`, `b`)|},
      )
    ),
    test_case("labeled tuple multi-label projection", `Quick, () =>
      parse_and_evaluate_test(
        "(3, 1, 3)",
        {|project_labels((a=1,b=2,c=3), `c`, `a`, `c`)|},
      )
    ),
    test_case("Omit labels", `Quick, () =>
      parse_and_evaluate_test(
        "(c=3)",
        {|omit_labels((a=1,b=2,c=3), `a`, `b`)|},
      )
    ),
    test_case("Omit all labels", `Quick, () =>
      parse_and_evaluate_test(
        "(1,2,3,4)",
        {|omit_all_labels((a=1,b=2,3,c=4))|},
      )
    ),
    test_case("Explicitly unlabeled tuple entry", `Quick, () =>
      parse_and_evaluate_test("1", {|let (_=x) = (_=1) in x|})
    ),
  ],
);
