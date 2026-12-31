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
    "Outside an application, _ gets the same label cast as a hole",
    [
      ("?:(a=Int)", "{ let x : (a=Int) = ? }.x"),
      ("?:(a=Int)", "{ let x : (a=Int) = _ }.x"),
    ],
  ),
  evaluates(
    "A value that already is the labeled tuple is not lifted again",
    [
      ("(a=1)", "let r = (a=1) in r : (a=Int)"),
      ("(a=1)", "let r = (a=1) in let x : (a=Int) = r in x"),
      ("1", "let r = (a=1) in let x : (a=Int) = r in x.a"),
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
      (
        "(x=1)",
        "type T = ? in let u : T = (x=1) in let v : (x=Int) = if true then u else 3 in v",
      ),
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
  /* Another name on a value that is no tuple's is an error, and a type that
     is nothing but labels would lift without end. */
  evaluates(
    "A cast does not lift past a wrong label or into nothing but labels",
    [
      ("(b=1) : (a=Int)", "let v : ? = (b=1) in v : (a=Int)"),
      ("1 : rec t -> (a=t)", "let v : ? = 1 in v : rec t -> (a=t)"),
      (
        "(x=([] : ()))",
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
      ("1", "let f = fun (_=x : Int) -> x in f(_=_)(_=1)"),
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
        "let v = (b=1) in let t : (a=(b=Int)) = v in case t | (a=x) => 0 | _ => 2 end",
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
        "let f = fun (x : (a=(b=Int))) -> case x | (a=(b=1)) => 1 | _ => 0 end in let v = (b=1) in f(v)",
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
        "(fun (a=x : Int, b=y : Int) -> x)((?=1, b=2) : (a=Int, b=Int))",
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
      "Multiple reordered deferrals are given in the order written", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun (a=x : Int, b=y : String) -> x in f(b=_, a=_)(\"hi\", 1)",
      )
    ),
    test_case("Labeled arguments fill the deferrals of their name", `Quick, () =>
      parse_and_evaluate_test(
        "7",
        "let f = fun (a=x : Int, b=y : Int) -> x - y in f(a=_, b=_)(b=3, a=10)",
      )
    ),
    test_case(
      "Automatic label insertion in pattern for labeled tuple", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let x : (a=Int) -> Int = fun a -> a in x(2)|},
      )
    ),
    /* A name says nothing of the value: one that is the label of the value's only
       field gives what any other name gives. */
    test_case(
      "What a variable is bound to does not depend on its name",
      `Quick,
      () => {
        let values = ["(a=3)", "(a=(b=3))"];
        let ways = [
          "let $ = * in $",
          "let ($, z) = (*, 4) in $",
          "let ($ : ?) = * in $",
          "case * | $ => $ end",
          "case [*] | [$] => $ | _ => ? end",
          "case (*, 4) | ($, z) => $ end",
          "{ let $ = * }.$",
          "{ let ($, z) = (*, 4) }.$",
          "module M = { let $ = * } in M.$",
          "module M = { module N = { let $ = * } } in M.N.$",
        ];
        List.iter(ways, ~f=way =>
          List.iter(
            values,
            ~f=value => {
              let program = name =>
                way
                |> String.substr_replace_all(~pattern="$", ~with_=name)
                |> String.substr_replace_all(~pattern="*", ~with_=value);
              check(
                list(Alcotest.string),
                program("a"),
                [],
                Haz3lcore.ErrorPrint.all(
                  fst(
                    Statics.mk(
                      CoreSettings.on,
                      Builtins.ctx_init(Some(Int)),
                      parse_exp(program("a")),
                    ),
                  ),
                ),
              );
              check(
                dhexp_typ,
                program("a"),
                parse_and_evaluate(program("x")),
                parse_and_evaluate(program("a")),
              );
            },
          )
        );
        parse_and_evaluate_test("3", "module M = { let a = (a=3) } in M.a.a");
      },
    ),
    test_case("Ascription removal for labels in let pattern", `Quick, () => {
      parse_and_evaluate_test("(a=1)", {|let x : (a=Int) = (a=1) in x|})
    }),
    /* As (1, 2) does (#3687; it was to be stuck in #2982) */
    test_case("Repeated label ascribed to a labeled tuple type", `Quick, () =>
      parse_and_evaluate_test(
        {|(a=1, b=2)|},
        {|((a=1, a=2) : (a=Int, b=Int))|},
      )
    ),
    /* Casting twice to a type is casting to it once: composing the two casts
       keeps the `rec`, so the value isn't lifted, as it isn't under one. */
    test_case("Two casts to a recursive type compose to one", `Quick, () =>
      parse_and_evaluate_test(
        "1 : rec t -> (a=t)",
        {|let v : ? = 1 in (v : rec t -> (a=t)) : rec t -> (a=t)|},
      )
    ),
    /* A cast between distinct labels stays stuck on the tuple rather than
       letting a pattern under the target labels match it. */
    test_case(
      "A rule doesn't match a tuple stuck under mismatched labels", `Quick, () =>
      parse_and_evaluate_test(
        {|case (a=3, b=4) : (c=Int, d=Int) | (c=x, d=y) => x + y | _ => 0 end|},
        {|let r : ? = (a=3, b=4) in
let s : (c=Int, d=Int) = r in
case s | (c=x, d=y) => x + y | _ => 0 end|},
      )
    ),
    /* Elaboration takes the `_=` off a pattern's field and leaves it on an
       expression's; the pattern binds what the field holds. */
    test_case("A pattern binds the value of a field marked _=", `Quick, () =>
      List.iter(
        [
          ("2", {|let (_=x) = (_=1) in x + 1|}),
          ("3", {|let (x, y) = (_=1, 2) in x + y|}),
          ("2", {|case (_=1) | (_=x) => x + 1 end|}),
          ("3", {|(fun (x, y) -> x + y)(_=1, 2)|}),
          ("3", {|let (a=x, y) = (a=1, _=2) in x + y|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Only a pattern with no label of its own does: one that names a label
       meets the `_=` field as it is, and doesn't match it. */
    test_case("A labeled pattern doesn't bind a field marked _=", `Quick, () =>
      List.iter(
        [
          (
            "0",
            {|let t : ? = (_=1, 2) in case t | (a=x, y) => x | _ => 0 end|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A cast pushed onto a labeled field goes on to what the field holds,
       all the way down when evaluating in one go. */
    test_case("A cast on a lifted field finishes", `Quick, () =>
      List.iter(
        [
          ("(x=())", {|() : (x=?)|}),
          ("(x=())", {|let p : (x=?) = () in p|}),
          ("(a=(b=1))", {|(a=(b=1)) : (a=(b=?))|}),
          ("(a=1, b=(c=2))", {|(a=1, b=(c=2)) : (a=?, b=(c=Int))|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A deferred application is a function, so it becomes the field of a
       one-field record it is cast to, as a `fun` does. */
    test_case(
      "A deferred application lifts into a singleton label", `Quick, () =>
      List.iter(
        [
          (
            "3",
            {|let add = fun (x, y) -> x + y in let v : ? = add(_, 1) in let r : (a=Int -> Int) = v in r.a(2)|},
          ),
          (
            "3",
            {|let add = fun (x, y) -> x + y in let r : (a=Int -> Int) = add(_, 1) in r.a(2)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Whether a value takes a one-field record's label is decided by the
       head of its own type, with a recursive type unrolled: `rec t -> ?`
       is unknown, and `rec t -> (x=Int)` already has the label. */
    test_case(
      "A recursive type is unrolled to decide a singleton lift", `Quick, () =>
      List.iter(
        [
          ("(x=1)", {|let p : (rec t -> ?) = (x=1) in p|}),
          ("(x=1)", {|case (x=1) | (p : (rec t -> ?)) => p end|}),
          ("1", {|let p : (rec t -> ?) = (x=1) in p.x|}),
          ("1", {|let p : (rec t -> (x=Int)) = (x=1) in p.x|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Labels stack: a tuple expected at a one-field label becomes that
       field, rather than the label being refused for arity. */
    test_case("Wide tuple lifted into a singleton label", `Quick, () =>
      parse_and_evaluate_test("(a=(1, 2))", {|(1, 2) : (a=(Int, Int))|})
    ),
    test_case("Wide tuple pattern lifted into a singleton label", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let f : (a=(Int, Int)) -> Int = fun (x, y) -> x in f((1, 2))|},
      )
    ),
    /* The function's type has the label, not only its parameter's pattern:
       each is applied at that type. */
    test_case("A parameter lifted into a singleton label", `Quick, () =>
      List.iter(
        [
          (
            {|"x!"|},
            {|let f : (name=String) -> String = fun name -> name ++ "!" in f("x")|},
          ),
          ("2", {|let f : (a=Int) -> Int = fun (a : Int) -> a + 1 in f(1)|}),
          ("2", {|let f : (a=Int) -> Int = fun (b : Int) -> b + 1 in f(1)|}),
          (
            "3",
            {|let f : (a=(Int, Int)) -> Int = fun (x, y) -> x + y in f((1, 2))|},
          ),
          (
            "2",
            {|let f : (a=(b=Int)) -> Int = fun (b : Int) -> b + 1 in f(1)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A value that already has the labeled type must not be lifted into a
       further field: the label is in its type, not in its syntax. */
    test_case(
      "Ascribing a variable that already has the record type", `Quick, () =>
      parse_and_evaluate_test("(a=1)", {|let r = (a=1) in r : (a=Int)|})
    ),
    test_case(
      "Annotating a variable that already has the record type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let r = (a=1) in let x : (a=Int) = r in x|},
      )
    ),
    test_case(
      "Ascribing a call that already returns the record type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let f = fun _ -> (a=1) in f(()) : (a=Int)|},
      )
    ),
    /* Of unknown type, it may still be the record at runtime: the cast
       decides, so it isn't wrapped again. */
    test_case(
      "Ascribing a variable of unknown type that is the record", `Quick, () =>
      parse_and_evaluate_test("(a=1)", {|let r : ? = (a=1) in r : (a=Int)|})
    ),
    test_case(
      "Annotating a variable of unknown type that is the record", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let r : ? = (a=1) in let x : (a=Int) = r in x|},
      )
    ),
    test_case(
      "Ascribing a call of unknown type that returns the record", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let f : ? -> ? = fun x -> (a=x) in f(1) : (a=Int)|},
      )
    ),
    /* One that isn't the record is lifted when the cast or the pattern
       meets it, as it would have been by its type. */
    test_case(
      "Annotating a variable of unknown type that isn't the record", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let v : ? = 1 in let r : (a=Int) = v in r.a|},
      )
    ),
    test_case(
      "Matching a variable of unknown type that isn't the record", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let f = fun (y : ?) -> let (a=x) = y in x in f(1)|},
      )
    ),
    /* Each branch is lifted, or not, by its own type: the whole's is `Int`
       here though one branch is the record. */
    test_case("A branch that is the record isn't wrapped again", `Quick, () =>
      List.iter(
        [
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = if true then v else 1 in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = case 0 | 0 => v | _ => 1 end in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = if true then (if true then v else 1) else 3 in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = (let z = 1 in if z == 1 then v else z) in x.a|},
          ),
          (
            "(a=(b=1))",
            {|let v : ? = (b=1) in let x : (a=(b=Int)) = if true then v else 1 in x|},
          ),
          (
            "2",
            {|let g : Int -> (a=Int) = fun n -> (let v : ? = (a=2) in if n > 0 then v else 1) in g(1).a|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Which branch runs isn't known, but that the value is a record is. */
    test_case("An undecided if or case is the record all the same", `Quick, () =>
      List.iter(
        [
          {|let x : (a=Int) = if ? then 1 else 2 in let (a=y) = x in 5|},
          {|let x : (a=Int) = case ? | 1 => 1 | _ => 2 end in let (a=y) = x in 5|},
          {|let x : (a=(b=Int)) = if ? then 1 else 2 in let (a=(b=y)) = x in 5|},
        ],
        ~f=program =>
        parse_and_evaluate_test("5", program)
      )
    ),
    test_case("A branch that isn't the record is lifted", `Quick, () =>
      List.iter(
        [
          (
            "2",
            {|let v : ? = 2 in let x : (a=Int) = if true then v else 1 in x.a|},
          ),
          (
            "1",
            {|let v : ? = 2 in let x : (a=Int) = if false then v else 1 in x.a|},
          ),
          /* no pattern here casts the argument: the branch does */
          (
            "2",
            {|let f : (a=Int) -> Int = fun r -> r.a in let v : ? = 2 in f(if true then v else 1)|},
          ),
          ("2", {|let x : (a=Int) = if true then 2 else (a=1) in x.a|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A binder's pattern gives the value its type, so it takes a record
       under another label as its field, as statics does when the value's
       type is known. A rule's pattern is checked against the scrutinee:
       there a record under another label is another record, and the
       rules tell them apart, as they do on a typed scrutinee. */
    test_case(
      "A record under another label: a binder takes it, a rule passes it",
      `Quick,
      () =>
      List.iter(
        [
          ("(b=1)", {|let (a=x) = (b=1) in x|}),
          (
            "(b=1)",
            {|let f = fun (y : ?) -> let (a=x) = y in x in f((b=1))|},
          ),
          (
            {|"b"|},
            {|let t : ? = (b=1) in case t | (a=x) => "a" | (b=y) => "b" end|},
          ),
          (
            "0",
            {|let f = fun (y : ?) -> case y | (a=x) => x | _ => 0 end in f((b=1))|},
          ),
          (
            "2",
            {|let t : ? = (c=(b=1), d=2) in case t | (c=(a=x), d=y) => 0 | (c=(b=x), d=y) => x + 1 end|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case(
      "A record of known type passes a rule for another label", `Quick, () =>
      List.iter(
        [
          ({|"b"|}, {|case (b=1) | (a=x) => "a" | (b=y) => "b" end|}),
          ({|"b"|}, {|case (b=1) | a=x => "a" | b=y => "b" end|}),
          ({|"b"|}, {|case (b="s") | (a=1) => "a" | (b=y) => "b" end|}),
          (
            "2",
            {|case (c=(b=1), d=2) | (c=(a=x), d=y) => 0 | (c=(b=x), d=y) => x + 1 end|},
          ),
          (
            "2",
            {|case [(b=1)] | [(a=x)] => 0 | [(b=x)] => x + 1 | _ => 9 end|},
          ),
          (
            "2",
            {|type T = L((b=Int)) + M in case L((b=1)) | L((a=x)) => 0 | L((b=x)) => x + 1 | _ => 9 end|},
          ),
          (
            "1",
            {|let f = fun (y : (b=Int)) -> case y | (a=x) => 0 | (b=y) => y end in f(1)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* The field may itself be the record the rule names. */
    test_case(
      "A rule for a record inside a field is lifted to the field", `Quick, () =>
      List.iter(
        [
          ("1", {|case (b=(a=1)) | (a=x) => x end|}),
          ("1", {|case (b=(c=(a=1))) | (a=x) => x end|}),
          ("1", {|let v : ? = (a=1) in case (b=v) | (a=x) => x end|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case("Ascribing a record of other labels of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=(b=1))",
        {|let v : ? = (b=1) in v : (a=(b=Int))|},
      )
    ),
    /* A function value is a closure: the whole closure becomes the field,
       or the record is stuck inside it. */
    test_case("Lifting a function of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in r.a(1)|},
      )
    ),
    test_case("Matching a lifted function of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in case r | (a=g) => g(1) end|},
      )
    ),
    test_case("Ascribing a tuple of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=(1, 2))",
        {|let v : ? = (1, 2) in v : (a=(Int, Int))|},
      )
    ),
    /* Statics lifts at a one-field labeled type, not at a recursive type
       that unrolls to one, which would lift without end. */
    test_case("A cast to a recursive labeled type doesn't lift", `Quick, () =>
      parse_and_evaluate_test(
        "1 : rec t -> (a=t)",
        {|let v : ? = 1 in v : rec t -> (a=t)|},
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
      "A module lifted into a singleton tuple keeps its members", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let x : (a={ let y : Int }) = { let y = 1 } in x.a.y|},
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
          "(1, 2).a",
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
