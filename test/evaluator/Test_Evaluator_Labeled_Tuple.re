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

/* Programs and their results. A value goes into a tuple type of one labeled
   entry as that entry, by its type; one whose type is not known, when a cast
   meets it. */
let evaluates = (name, programs) =>
  test_case(name, `Quick, () =>
    List.iter(programs, ~f=((expected, program)) =>
      parse_and_evaluate_test(expected, program)
    )
  );

let singleton_lift_tests = [
  evaluates(
    "A value that already is the labeled tuple is not lifted again",
    [
      ("(a=1)", "let r = (a=1) in r : (a=Int)"),
      ("(a=1)", "let r = (a=1) in let x : (a=Int) = r in x"),
      ("1", "let r = (a=1) in let (a=x) = r in x"),
      ("1", "let (a=x) = (let y = (a=1) in y) in x"),
      ("1", "let r : (a=Int) = 1 in let x : (a=Int) = r in x.a"),
      ("(b=(a=1))", "let r = (a=1) in let x : (b=(a=Int)) = r in x"),
      (
        "(b=(a=1), c=1)",
        "let r = (a=1) in let x : (b=(a=Int), c=Int) = (r, 1) in x",
      ),
      ("(a=1)", "let f = fun _ -> (a=1) in f(()) : (a=Int)"),
      ("2", "let x : (a=Int) = if true then 2 else (a=1) in x.a"),
    ],
  ),
  evaluates(
    "One of unknown type is not either",
    [
      ("(a=1)", "let r : ? = (a=1) in r : (a=Int)"),
      ("(a=1)", "let r : ? = (a=1) in let x : (a=Int) = r in x"),
      ("(a=1)", "let f : ? -> ? = fun x -> (a=x) in f(1) : (a=Int)"),
      ("1", "let f = fun (y : ?) -> let (a=x) = y in x in f((a=1))"),
    ],
  ),
  evaluates(
    "A value of unknown type that is not the labeled tuple is lifted",
    [
      ("(a=1)", "(1 : ?) : (a=Int)"),
      ("1", "let v : ? = 1 in let r : (a=Int) = v in r.a"),
      ("1", "let f = fun (y : ?) -> let (a=x) = y in x in f(1)"),
      ("(a=(1, 2))", "let v : ? = (1, 2) in v : (a=(Int, Int))"),
      ("(a=(b=1))", "let v : ? = (b=1) in v : (a=(b=Int))"),
      ("(b=1)", "let f = fun (y : ?) -> let (a=x) = y in x in f((b=1))"),
      ("(a=[1])", "let v : ? = [1] in v : (a=[Int])"),
      ("(x=())", "() : (x=?)"),
    ],
  ),
  evaluates(
    "A function of unknown type is lifted whole",
    [
      (
        "2",
        "let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in r.a(1)",
      ),
      (
        "2",
        "let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in case r | (a=g) => g(1) end",
      ),
      (
        "3",
        "let add = fun (x, y) -> x + y in let v : ? = add(_, 1) in let r : (a=Int -> Int) = v in r.a(2)",
      ),
      (
        "3",
        "let add = fun (x, y) -> x + y in let r : (a=Int -> Int) = add(_, 1) in r.a(2)",
      ),
    ],
  ),
  /* Another name on a value that is no tuple's is an error, and a recursive
     type that unrolls to the tuple would lift without end. */
  evaluates(
    "A cast does not lift past a wrong label or into a recursive type",
    [
      ("(b=1) : (a=Int)", "let v : ? = (b=1) in v : (a=Int)"),
      ("1 : rec t -> (a=t)", "let v : ? = 1 in v : rec t -> (a=t)"),
      (
        "[] : rec t -> (x=())",
        "let x : (rec t -> (x=())) = if true then [] else () in x",
      ),
    ],
  ),
  evaluates(
    "A tuple of several entries is lifted into a labeled entry",
    [
      ("(a=(1, 2))", "(1, 2) : (a=(Int, Int))"),
      ("1", "let f : (a=(Int, Int)) -> Int = fun (x, y) -> x in f((1, 2))"),
    ],
  ),
  evaluates(
    "A parameter is lifted into a labeled entry, however deep",
    [
      (
        {|"x!"|},
        {|let f : (name=String) -> String = fun name -> name ++ "!" in f("x")|},
      ),
      ("2", "let f : (a=Int) -> Int = fun (a : Int) -> a + 1 in f(1)"),
      ("2", "let f : (a=Int) -> Int = fun (b : Int) -> b + 1 in f(1)"),
      ("2", "let f : (a=(b=Int)) -> Int = fun (b : Int) -> b + 1 in f(1)"),
      ("1", "case (b=(a=1)) | (a=x) => x end"),
      ("1", "case (b=(c=(a=1))) | (a=x) => x end"),
    ],
  ),
  evaluates(
    "A recursive type is unrolled to see whether it has the label",
    [
      ("(x=1)", "let p : (rec t -> ?) = (x=1) in p"),
      ("(x=1)", "case (x=1) | (p : (rec t -> ?)) => p end"),
      ("1", "let p : (rec t -> ?) = (x=1) in p.x"),
      ("1", "let p : (rec t -> (x=Int)) = (x=1) in p.x"),
    ],
  ),
  /* Which branch runs is not known, but that the value is the tuple is. */
  evaluates(
    "An undecided if or case is lifted whole",
    [
      ("5", "let x : (a=Int) = if ? then 1 else 2 in let (a=y) = x in 5"),
      (
        "5",
        "let x : (a=Int) = case ? | 1 => 1 | _ => 2 end in let (a=y) = x in 5",
      ),
      (
        "5",
        "let x : (a=(b=Int)) = if ? then 1 else 2 in let (a=(b=y)) = x in 5",
      ),
    ],
  ),
  /* A branch of unknown type may be the tuple or its entry's value. */
  evaluates(
    "Each branch of an if or a case is lifted, or not, by itself",
    List.concat_map(["(a=2)", "2"], ~f=v =>
      List.map(
        [
          "if true then v else 1",
          "if true then (if true then v else 1) else 3",
          "case 0 | 0 => v | _ => 1 end",
          "(let z = 1 in if z == 1 then v else z)",
        ],
        ~f=branches =>
        (
          "2",
          Printf.sprintf(
            "let v : ? = %s in let x : (a=Int) = %s in x.a",
            v,
            branches,
          ),
        )
      )
    ),
  ),
  /* The rule is one for every place where a labeled tuple is expected. */
  evaluates(
    "A value of unknown type is lifted wherever it goes",
    List.concat_map(["1", "(a=1)"], ~f=v =>
      List.map(
        [
          "let f = fun (a=y : Int) -> y in f(v)",
          "let f = fun ((a=y), z) -> y in f(v, 2)",
          "let f = fun (x : (a=Int), y) -> x.a in f(_, 2)(v)",
          "type T = +A((a=Int)) in case A(v) | A(z) => z.a end",
          "let (x, y) : ((a=Int), Int) = (v, 2) in x.a",
          "case [v] : [(a=Int)] | [x] => x.a | _ => 0 end",
        ],
        ~f=program =>
        ("1", "let v : ? = " ++ v ++ " in " ++ program)
      )
    ),
  ),
  /* f(_)(v) is f(v), and f(l=_)(v) is f((l=v)). */
  evaluates(
    "A single deferral makes the argument a full application would have",
    [
      ("1", "let f = fun (_=x : Int) -> x in f(_=_)(1)"),
      ("1", "let f = fun (a=x : Int) -> x in f(_)(1)"),
      ("1", "let f = fun (a=x : Int) -> x in f(a=_)(1)"),
      ("2", "let f = fun (x : Int) -> x + 1 in f(_)(1)"),
    ],
  ),
  evaluates(
    "The builtins that take labels off give what is written with _",
    List.map(
      [
        "omit_all_labels((a=1))",
        "omit_labels((b=2, 1), `b`)",
        "project_labels((a=1, b=2), `a`)",
      ],
      ~f=call =>
      ("(a=(_=1))", "(" ++ call ++ " : ?) : (a=(_=Int))")
    ),
  ),
  /* 2782/F96: the value has its label, and a rule of another is not for it */
  evaluates(
    "A case takes the rule of the value's label",
    [
      ("1", "let t : ? = (b=1) in case t | (a=x) => 0 | (b=y) => y end"),
      ("1", "let t : ? = (b=1) in case t | (a=(b=x)) => 0 | (b=y) => y end"),
      (
        "1",
        "let t : ? = [(b=1)] in case t | [(a=x)] => 0 | [(b=y)] => y end",
      ),
      ("2", "let t : ? = (b=1) in case t | (a=x) => 0 | _ => 2 end"),
      (
        "0",
        "let t : (a=(b=Int)) = (b=1) in case t | (a=x) => 0 | _ => 2 end",
      ),
    ],
  ),
  test_case(
    "It waits at a rule of one label if the value has none", `Quick, () =>
    List.iter(
      [
        "let t : ? = (?=1) in case t | (a=x) => 0 | (b=y) => 1 end",
        "let t : ? = (_=1) in case t | (a=x) => 0 | _ => 1 end",
        "let t : ? = 1 in case t | (a=x) => 0 | _ => 1 end",
      ],
      ~f=program =>
      check(
        Alcotest.bool,
        program,
        true,
        switch (parse_and_evaluate(program).term) {
        | Match(_) => true
        /* any other result is an arm's */
        | _ => false
        },
      )
    )
  ),
  evaluates(
    "With the type known, the value is that type's",
    [
      (
        "1",
        "let f = fun (x : (a=(b=Int))) -> case x | (a=(b=1)) => 1 | _ => 0 end in f((b=1))",
      ),
      ("1", "let t : ? = (b=1) in case t | (b=y) => y | (a=x) => 0 end"),
    ],
  ),
  evaluates(
    "A pattern without a label binds the value of an entry written with _",
    [
      ("2", "let (_=x) = (_=1) in x + 1"),
      ("3", "let (x, y) = (_=1, 2) in x + y"),
      ("3", "(fun (x, y) -> x + y)(_=1, 2)"),
      ("3", "let (a=x, y) = (a=1, _=2) in x + y"),
    ],
  ),
  evaluates(
    "A tuple of unknown type is put in the order of its names",
    [
      ("10", "let t : ? = (b=3, a=10) in let x : (a=Int, b=Int) = t in x.a"),
      ("(a=10, b=3)", "((b=3, a=10) : ?) : (a=Int, b=Int)"),
      ("2", "case ((b=1, a=2) : ?) | (a=x, b=y) => x | _ => 0 end"),
      ("7", "let f = fun (a=x, b=y) -> x - y in f((b=3, a=10) : ?)"),
      (
        "10",
        "let t : (b=Int, a=Int) = (b=3, a=10) in ((t : ?) : (a=Int, b=Int)).a",
      ),
      ("0", "case ((b=1, a=2) : ?) | (a=3, b=y) => y | _ => 0 end"),
    ],
  ),
  evaluates(
    "A pair of unknown type gets no labels",
    [
      (
        "(fun (a=x : Int, b=y : Int) -> x - y)((10, 3) : (a=Int, b=Int))",
        "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g = fun p -> sub(p) in g((10, 3))",
      ),
      (
        "(1, 2) : (a=Int, b=Int)",
        "let p : ? = (1, 2) in let r : (a=Int, b=Int) = p in r",
      ),
      (
        "((1, 2) : (a=Int, b=Int)).b",
        "let p : ? = (1, 2) in (p : (a=Int, b=Int)).b",
      ),
      (
        "let (a=x, b=y) = ((1, 2) : (a=?, b=?)) in x + y",
        "let f = fun p -> let (a=x, b=y) = p in x + y in f((1, 2))",
      ),
      ("0", "case ((1, 2) : ?) | (a=x, b=y) => x | _ => 0 end"),
      /* one entry has the label asked for, and the other has none */
      (
        "(a=1, 2) : (a=Int, b=Int)",
        "let p : ? = (a=1, 2) in let r : (a=Int, b=Int) = p in r",
      ),
    ],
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
  ]
  @ singleton_lift_tests,
);
