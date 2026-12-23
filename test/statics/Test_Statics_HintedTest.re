open Alcotest;
open Language;
open Test_Statics_Prelude;

let errors_with_messages = (map: Statics.Map.t): list((string, string)) =>
  Statics.Map.error_ids(map)
  |> List.filter_map(~f=id => Statics.Map.lookup(id, map))
  |> List.concat_map(~f=info =>
       Info.marks_of(info)
       |> List.map(~f=mark =>
            (
              Haz3lcore.ErrorPrint.term_string_of(info),
              Haz3lcore.ErrorPrint.string_of_marks(info, [mark]),
            )
          )
     )
  |> List.sort(~compare=Poly.compare);

let warnings_of = (map: Statics.Map.t): list(Warning.list_item) =>
  Statics.Map.warning_ids(map)
  |> List.filter_map(~f=id => Statics.Map.lookup(id, map))
  |> List.concat_map(~f=info => Info.warnings_of(info));

let check_errors = (name, program, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let (map, _) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(program),
        );
      check(
        list(pair(string, string)),
        "errors",
        List.sort(~compare=Poly.compare, expected),
        errors_with_messages(map),
      );
    },
  );

let no_errors = (name, program) => check_errors(name, program, []);

let tests = (
  "Statics.HintedTest",
  [
    no_errors("string literal hint", {|hint "msg" test false end|}),
    no_errors(
      "parenthesized string literal hint",
      {|hint ("msg") test false end|},
    ),
    no_errors(
      "projector-wrapped string literal hint",
      {|hint ^^fold("msg") test false end|},
    ),
    no_errors("empty hole hint", {|hint ? test false end|}),
    no_errors("parenthesized empty hole hint", {|hint (?) test false end|}),
    check_errors(
      "non-string literal hint",
      {|hint 1 test false end|},
      [("1", "Expected a string literal")],
    ),
    check_errors(
      "parenthesized non-string literal hint",
      {|hint (1) test false end|},
      [("1", "Expected a string literal")],
    ),
    check_errors(
      "string expression hint",
      {|hint ("a" ++ "b") test false end|},
      [({|"a" ++ "b"|}, "Expected a string literal")],
    ),
    check_errors(
      "ascribed string literal hint",
      {|hint ("a" : String) test false end|},
      [({|"a":String|}, "Expected a string literal")],
    ),
    test_case(
      "invalid token hint keeps only its own error",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let exp = Exp.hinted_test(Exp.bool(false), Exp.invalid("@"));
        let (map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(
          list(pair(string, string)),
          "errors",
          [("@", {|"@" isn't a valid token|})],
          errors_with_messages(map),
        );
      },
    ),
    test_case(
      "parenthesized invalid token hint keeps only its own error",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let exp =
          Exp.hinted_test(Exp.bool(false), Exp.parens(Exp.invalid("@")));
        let (map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(
          list(pair(string, string)),
          "errors",
          [("@", {|"@" isn't a valid token|})],
          errors_with_messages(map),
        );
      },
    ),
    check_errors(
      "broken expression hint keeps only its own error",
      {|hint ~ test false end|},
      [(" ~ ", "Broken expression")],
    ),
    check_errors(
      "unbound variable hint keeps only its own error",
      {|hint x test false end|},
      [("x", "Variable x is not bound")],
    ),
    test_case(
      "bound variable hint is marked but not unused",
      `Quick,
      () => {
        let (map, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp({|let x = "a" in hint x test false end|}),
          );
        check(
          list(pair(string, string)),
          "errors",
          [("x", "Expected a string literal")],
          errors_with_messages(map),
        );
        check(int, "no warnings", 0, List.length(warnings_of(map)));
      },
    ),
    check_errors(
      "inner type error still shows alongside hint error",
      {|hint (1 + true) test false end|},
      [
        ("1 + true", "Expected a string literal"),
        ("true", "Expecting type Int but got inconsistent type Bool"),
      ],
    ),
    test_case(
      "unused variable warning inside invalid hint still shows",
      `Quick,
      () => {
        let (map, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp({|hint (let u = 1 in "a") test false end|}),
          );
        check(
          list(pair(string, string)),
          "errors",
          [("let u = 1 in\n\"a\"", "Expected a string literal")],
          errors_with_messages(map),
        );
        check(
          bool,
          "has unused warning for u",
          true,
          List.exists(
            ~f=
              fun
              | Warning.Pat(UnusedVar("u")) => true
              | _ => false,
            warnings_of(map),
          ),
        );
      },
    ),
    test_case(
      "test inside hint is marked and elaborated hint is empty hole",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let exp =
          Exp.hinted_test(Exp.bool(true), Exp.test(Exp.bool(false)));
        let (map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(
          list(pair(string, string)),
          "errors",
          [("test false end", "Expected a string literal")],
          errors_with_messages(map),
        );
        switch (elab.term) {
        | HintedTest(_, hint_elab) =>
          check(
            bool,
            "elaborated hint is EmptyHole",
            true,
            switch (hint_elab.term) {
            | EmptyHole => true
            | _ => false
            },
          )
        | _ => fail("expected HintedTest")
        };
      },
    ),
  ],
);
