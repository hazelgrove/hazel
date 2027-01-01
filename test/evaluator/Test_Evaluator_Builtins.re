open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

/* A call that reaches every other builtin the named one uses, but for the
   `reverse` in `sort`, which no call reaches: it is for merging two empty
   lists. */
let call_of_builtin = (name: string): string =>
  switch (name) {
  | "mem" => "mem([1, 2], 2)"
  | "flat_map"
  | "concat_map" => name ++ "([1, 2], fun x -> [x, x])"
  | "slice" => "slice(1, 3, [10, 20, 30, 40])"
  | "sort" => "sort(fun (x, y) -> if x < y then Lt else Gt, [3, 1, 2])"
  | "unique" => "unique([1, 1, 2])"
  | "group_on_key" => "group_on_key([1, 2, 3], fun x -> x == 2)"
  | "pivot_table" => {|pivot_table([("r", "c", 1), ("r", "d", 2)], fun (_, c, _) -> c, fun (r, _, _) -> r, fun rows -> rows)|}
  | _ =>
    fail("no call that shows what " ++ name ++ " does with other builtins")
  };

/* The two deliberate errors are outside the slide's passing assertions. */
let check_float_slide = (text, probes: Sample.Map.t) => {
  open Alcotest;
  let path =
    Test_MenhirCorpus.corpus_roots
    |> List.map(~f=dir => Filename.concat(dir, "docs/reference/floats.hz"))
    |> List.find_exn(~f=Stdlib.Sys.file_exists);
  let expected =
    Haz3lcore.PersistentZipper.of_slide_text(In_channel.read_all(path));
  check(string, "registered Floats source", expected.backup_text, text);
  let values =
    Id.Map.data(probes)
    |> List.concat
    |> List.map(~f=(s: Sample.t) => s.value.term);
  /* Both counts select exact probe results. Any other term, including a
     future constructor, is neither a DivideByZero hole nor a string atom. */
  let errors =
    List.count(
      values,
      ~f=
        fun
        | DynamicErrorHole(_, DivideByZero) => true
        | _ => false,
    );
  check(int, "integer division and float remainder by zero", 2, errors);
  List.iter(["0.0", "-0.0"], ~f=sign =>
    check(
      int,
      "one clamp probe showing " ++ sign,
      1,
      List.count(
        values,
        ~f=
          fun
          | Atom(String(s)) => String.equal(s, sign)
          | _ => false,
      ),
    )
  );
};

let tests = (
  "Evaluator.Builtins",
  [
    slide_tests_pass(~check_slide=check_float_slide, "Floats"),
    test_case(
      "a local shadows a builtin before and after another binding",
      `Quick,
      () => {
        let base = Builtins.env_init;
        let local = int(7);
        let env = Environment.extend(base, ("string_of_int", local));
        let nested = Environment.extend(env, ("x", int(8)));
        List.iter([env, nested], ~f=ctx =>
          check(
            Alcotest.bool,
            "local binding",
            true,
            Option.exists(
              Environment.lookup(ctx, "string_of_int"),
              ~f=phys_equal(local),
            ),
          )
        );
        check(
          Alcotest.bool,
          "outer environment unchanged",
          false,
          Option.exists(
            Environment.lookup(base, "string_of_int"),
            ~f=phys_equal(local),
          ),
        );
      },
    ),
    /* A builtin that refers to one declared after it fails here: its closure
       binds only builtins before it. One closed over more than it refers to
       fails too: printing it could then take exponential space. */
    test_case(
      "every Hazel builtin is closed over just its free variables", `Quick, () =>
      List.iter(Builtins.hazel_fns, ~f=({ name, _ }: BuiltinsUtil.hazel_fn) =>
        switch (Environment.lookup(Builtins.env_init, name)) {
        | Some(d) =>
          switch (DHExp.term_of(d)) {
          | FixF(_, _, Some(env)) =>
            check(
              Alcotest.(list(string)),
              name ++ "'s closure",
              Language.Exp.free_vars(d),
              Environment.to_list(env)
              |> List.map(~f=fst)
              |> List.sort(~compare=String.compare),
            )
          | _ => fail(name ++ " is not a closed fixpoint")
          }
        | None => fail(name ++ " is missing from env_init")
        }
      )
    ),
    /* Issue 2685. */
    test_case(
      "a user's names do not change the Hazel builtins that use them",
      `Quick,
      () =>
      List.iter(
        Builtins.hazel_fns,
        ~f=({ name, _ }: BuiltinsUtil.hazel_fn) => {
          let fix = Environment.lookup(Builtins.env_init, name);
          let used =
            Option.value_map(fix, ~default=[], ~f=Language.Exp.free_vars);
          if (!List.is_empty(used)) {
            let call = call_of_builtin(name);
            let expected = parse_and_evaluate(call);
            List.iter(
              used,
              ~f=x => {
                let program = "let " ++ x ++ " = 0 in " ++ call;
                evaluation_test(
                  program,
                  expected,
                  elaborate(parse_exp(program)),
                );
              },
            );
          };
        },
      )
    ),
    test_case("Builtin Function application", `Quick, () =>
      evaluation_test(
        "float_of_int(1)",
        float(1.0),
        ap(Forward, var("float_of_int"), int(1)),
      )
    ),
    test_case("Multi-arg builtin with ascription", `Quick, () =>
      evaluation_test(
        {|string_compare(("Hello", "World"):(?, ?))|},
        BuiltinsADT.Ord.lt,
        ap(
          Forward,
          builtin_fun("string_compare"),
          asc(
            tuple([string("Hello"), string("World")]),
            Typ.(prod([Typ.unknown(Internal), Typ.unknown(Internal)])),
          ),
        ),
      )
    ),
    test_case("String_concat builtin", `Quick, () => {
      parse_and_evaluate_test(
        {|"hazel hello world"|},
        {|string_join(" ", ["hazel", "hello", "world"])|},
      )
    }),
    test_case("Multi arg builtin ascription", `Quick, () =>
      evaluation_test(
        {|string_compare(("Hello": ?, "World": ?):(?, ?))|},
        BuiltinsADT.Ord.lt,
        ap(
          Forward,
          builtin_fun("string_compare"),
          asc(
            tuple([
              asc(string("Hello"), Typ.unknown(Internal)),
              asc(string("World"), Typ.unknown(Internal)),
            ]),
            Typ.(prod([Typ.unknown(Internal), Typ.unknown(Internal)])),
          ),
        ),
      )
    ),
    test_case("string_escaped", `Quick, () =>
      parse_and_evaluate_test({|"\\hello"|}, {|string_escaped("\hello")|})
    ),
    test_case("string_uppercase", `Quick, () =>
      parse_and_evaluate_test({|"HELLO"|}, {|string_uppercase("hello")|})
    ),
    test_case("string_lowercase", `Quick, () =>
      parse_and_evaluate_test({|"hello"|}, {|string_lowercase("HELLO")|})
    ),
    test_case("string_capitalize", `Quick, () =>
      parse_and_evaluate_test({|"Hello"|}, {|string_capitalize("hello")|})
    ),
    test_case("string_uncapitalize", `Quick, () =>
      parse_and_evaluate_test({|"hello"|}, {|string_uncapitalize("Hello")|})
    ),
    test_case("string_match true", `Quick, () =>
      evaluation_test(
        {|string_match(("hazel", "hazel"))|},
        bool(true),
        ap(
          Forward,
          builtin_fun("string_match"),
          tuple([string("hazel"), string("hazel")]),
        ),
      )
    ),
    test_case("string_match false", `Quick, () =>
      evaluation_test(
        {|string_match(("hazel", "world"))|},
        bool(false),
        ap(
          Forward,
          builtin_fun("string_match"),
          tuple([string("hazel"), string("world")]),
        ),
      )
    ),
    test_case("string_replace", `Quick, () =>
      evaluation_test(
        {|string_replace(("ha+zel", "haazelhzel", "world"))|},
        string("worldworld"),
        ap(
          Forward,
          builtin_fun("string_replace"),
          tuple([string("ha*zel"), string("hazelhzel"), string("world")]),
        ),
      )
    ),
    test_case("string_search found", `Quick, () =>
      evaluation_test(
        {|string_search(("h.+z", "hazel", 0))|},
        int(0),
        ap(
          Forward,
          builtin_fun("string_search"),
          tuple([string("h.+z"), string("hazel"), int(0)]),
        ),
      )
    ),
    test_case("string_search not found", `Quick, () =>
      evaluation_test(
        {|string_search(("foo", "hazel", 0))|},
        int(-1),
        ap(
          Forward,
          builtin_fun("string_search"),
          tuple([string("foo"), string("hazel"), int(0)]),
        ),
      )
    ),
    test_case("string_of_float writes a float as Hazel shows it", `Quick, () =>
      List.iter(
        [
          ("string_of_float(4.0)", {|"4.0"|}),
          ("string_of_float(0.0000172)", {|"0.0000172"|}),
          ("string_of_float(0.1 +. 0.2)", {|"0.30000000000000004"|}),
          (
            "string_of_float(12345678901234567890.0 *. 1000.0)",
            {|"12345678901234568000000.0"|},
          ),
          ("string_of_float(infinity)", {|"inf"|}),
          ("string_of_float(neg_infinity)", {|"-inf"|}),
          ("string_of_float(nan)", {|"nan"|}),
        ],
        ~f=((program, expected)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case("Builtins on floats, ints and colors return", `Quick, () =>
      List.iter(
        [
          ("is_finite(1.0)", "true"),
          ("is_infinite(infinity)", "true"),
          ("is_nan(nan)", "true"),
          ("abs_int(0 - 3)", "3"),
          ("color_lightness(Transparent)", "0."),
          ("color_lightness(color_mix(Transparent, Transparent, 0.5))", "0."),
          /* a start past any machine integer finds nothing */
          ({|string_search("a", "a", 99999999999999999999) + 1|}, "0"),
        ],
        ~f=((program, expected)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* the parser has no syntax for Nat and SInt literals */
    test_case(
      "Builtins on Nat and SInt return",
      `Quick,
      () => {
        let call = (name, a, b) =>
          ap(Forward, builtin_fun(name), tuple([a, b]));
        let n = i => nat(Bigint.of_int(i));
        List.iter(
          [
            ("monus(2, 5)", n(0), call("monus", n(2), n(5))),
            ("monus(5, 2)", n(3), call("monus", n(5), n(2))),
            ("nat_mod(7, 2)", n(1), call("nat_mod", n(7), n(2))),
            (
              "sint_mod(7, 2)",
              sint(1),
              call("sint_mod", sint(7), sint(2)),
            ),
          ],
          ~f=((msg, expected, d)) =>
          evaluation_test(msg, expected, d)
        );
      },
    ),
  ],
);
