open Alcotest;
open Haz3lcore;

let yojson_testable = testable(Yojson.Safe.pp, Yojson.Safe.equal);
let yojson_result_testable = result(yojson_testable, string);

let test_round_trip = (~name, ~json: Yojson.Safe.t) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp_result = HazelJson.JsonADT.yojson_to_exp(json);
      switch (exp_result) {
      | Ok(exp) =>
        check(bool, "a value", true, Language.ValueChecker.is_value(exp));
        let json_result = HazelJson.JsonADT.exp_to_yojson(exp);
        check(yojson_result_testable, name, Ok(json), json_result);
      | Error(msg) => fail("yojson_to_exp failed: " ++ msg)
      };
    },
  );

/* Programs as evaluation leaves them, and their JSON: parentheses, a
   closure or a negation that evaluation has not yet taken off. */
let test_converts = (~name, exp: Language.Exp.t, json: Yojson.Safe.t) =>
  test_case(name, `Quick, () =>
    check(
      yojson_result_testable,
      name,
      Ok(json),
      HazelJson.JsonADT.exp_to_yojson(exp),
    )
  );

let wrapped_tests = {
  open Language;
  open IdTagged.FreshGrammar;
  let wrap = e => Exp.parens(Exp.closure(Environment.empty, e));
  let ctr = name => Exp.constructor(name, None);
  let ap = (name, arg) => Exp.ap(Forward, ctr(name), arg);
  let pair = (k, v) => Exp.tuple([k, v]);
  let list_lit = Exp.list_lit(~ty=Typ.unknown(Internal));
  [
    test_converts(
      ~name="wrapped value",
      wrap(ap("Int", Exp.int(7))),
      `Int(7),
    ),
    test_converts(
      ~name="wrapped constructor",
      Exp.ap(Forward, wrap(ctr("Int")), Exp.int(7)),
      `Int(7),
    ),
    test_converts(
      ~name="wrapped argument",
      ap("Int", wrap(Exp.int(7))),
      `Int(7),
    ),
    test_converts(
      ~name="wrapped negation",
      ap("Int", wrap(Exp.un_op(Int(Minus), Exp.int(7)))),
      `Int(-7),
    ),
    test_converts(
      ~name="wrapped negated number",
      ap("Int", Exp.un_op(Int(Minus), wrap(Exp.int(3)))),
      `Int(-3),
    ),
    test_converts(
      ~name="wrapped pair",
      ap(
        "Assoc",
        list_lit([wrap(pair(Exp.string("k"), ap("Int", Exp.int(1))))]),
      ),
      `Assoc([("k", `Int(1))]),
    ),
    test_converts(
      ~name="wrapped key",
      ap(
        "Assoc",
        list_lit([pair(wrap(Exp.string("k")), ap("Int", Exp.int(1)))]),
      ),
      `Assoc([("k", `Int(1))]),
    ),
    /* Before evaluation -2.5 is a minus applied to 2.5, as for Int. */
    test_converts(
      ~name="negated float",
      ap("Float", Exp.un_op(Int(Minus), Exp.float(2.5))),
      `Float(-2.5),
    ),
    test_converts(
      ~name="float negation",
      ap("Float", Exp.un_op(Float(Minus), Exp.float(2.5))),
      `Float(-2.5),
    ),
    /* A key is unescaped as a String value is: one literal, one string. */
    test_converts(
      ~name="escaped key and value",
      ap(
        "Assoc",
        list_lit([
          pair(Exp.string("a\\nb"), ap("String", Exp.string("a\\nb"))),
        ]),
      ),
      `Assoc([("a\nb", `String("a\nb"))]),
    ),
  ];
};

/* The same object can have both a newline key and a literal escape. */
let key_law = {
  open QCheck.Gen;
  let fragment =
    string_size(~gen=oneof_list(['a', 'n', '\\', '\n']), int_range(0, 16));
  QuickAndSlow.law(
    ~quick=100,
    ~count=300,
    "JSON preserves distinct newline and backslash keys",
    QCheck.make(~print=String.escaped, fragment),
    prefix => {
      let line = prefix ++ "\n";
      let literal = prefix ++ "\\n";
      let json =
        `Assoc([(line, `String(literal)), (literal, `String(line))]);
      switch (HazelJson.JsonADT.yojson_to_exp(json)) {
      | Error(_) => false
      | Ok(exp) =>
        switch (HazelJson.JsonADT.exp_to_yojson(exp)) {
        | Error(_) => false
        | Ok(decoded) => Yojson.Safe.equal(json, decoded)
        }
      };
    },
  );
};

let tests = (
  "HazelJson.JsonADT",
  key_law
  @ [
    test_case(
      "a failed cast is not JSON",
      `Quick,
      () => {
        let stuck =
          Test_Evaluator_Prelude.parse_and_evaluate(
            "let x : ? = Int(7) in (x : String)",
          );
        check(
          bool,
          "rejected",
          true,
          Result.is_error(HazelJson.JsonADT.exp_to_yojson(stuck)),
        );
      },
    ),
  ]
  @ wrapped_tests
  @ [
    test_round_trip(
      ~name="newlines and literal escapes are distinct in keys and values",
      ~json=
        `Assoc([
          ("a\\nb", `String("a\nb")),
          ("a\nb", `String("a\\nb")),
          ("\\", `String("\\\\n")),
        ]),
    ),
    /* Null */
    test_round_trip(~name="null", ~json=`Null),
    /* Bool */
    test_round_trip(~name="bool_true", ~json=`Bool(true)),
    test_round_trip(~name="bool_false", ~json=`Bool(false)),
    /* Int */
    test_round_trip(~name="int_zero", ~json=`Int(0)),
    test_round_trip(~name="int_positive", ~json=`Int(42)),
    test_round_trip(~name="int_negative", ~json=`Int(-7)),
    test_round_trip(~name="int_large", ~json=`Int(999999)),
    /* Float */
    test_round_trip(~name="float_positive", ~json=`Float(3.14)),
    test_round_trip(~name="float_zero", ~json=`Float(0.0)),
    test_round_trip(~name="float_negative", ~json=`Float(-2.5)),
    /* String */
    test_round_trip(~name="string_hello", ~json=`String("hello")),
    test_round_trip(~name="string_empty", ~json=`String("")),
    test_round_trip(~name="string_spaces", ~json=`String("hello world")),
    /* List */
    test_round_trip(~name="list_empty", ~json=`List([])),
    test_round_trip(~name="list_single_int", ~json=`List([`Int(42)])),
    test_round_trip(
      ~name="list_multiple_ints",
      ~json=`List([`Int(1), `Int(2), `Int(3)]),
    ),
    test_round_trip(
      ~name="list_mixed_types",
      ~json=`List([`Int(1), `String("two"), `Bool(true)]),
    ),
    test_round_trip(
      ~name="list_nested",
      ~json=`List([`List([`Int(1), `Int(2)]), `List([`Int(3)])]),
    ),
    /* Assoc (JSON objects) */
    test_round_trip(~name="assoc_empty", ~json=`Assoc([])),
    test_round_trip(
      ~name="assoc_single",
      ~json=`Assoc([("key", `Int(42))]),
    ),
    test_round_trip(
      ~name="assoc_multiple",
      ~json=`Assoc([("name", `String("Alice")), ("age", `Int(30))]),
    ),
    /* Nested/compositional */
    test_round_trip(
      ~name="nested_assoc_in_list",
      ~json=
        `List([
          `Assoc([("id", `Int(1)), ("name", `String("Alice"))]),
          `Assoc([("id", `Int(2)), ("name", `String("Bob"))]),
        ]),
    ),
    test_round_trip(
      ~name="nested_list_in_assoc",
      ~json=`Assoc([("items", `List([`Int(1), `Int(2), `Int(3)]))]),
    ),
    test_round_trip(
      ~name="deeply_nested",
      ~json=
        `Assoc([
          (
            "data",
            `Assoc([("values", `List([`Int(1), `Null, `Bool(true)]))]),
          ),
          ("meta", `String("test")),
        ]),
    ),
    test_round_trip(
      ~name="null_in_list",
      ~json=`List([`Null, `Int(1), `Null]),
    ),
    test_round_trip(
      ~name="complex_nested",
      ~json=
        `Assoc([
          (
            "users",
            `List([
              `Assoc([
                ("name", `String("Alice")),
                ("scores", `List([`Int(95), `Int(87), `Int(92)])),
                ("active", `Bool(true)),
              ]),
              `Assoc([
                ("name", `String("Bob")),
                ("scores", `List([])),
                ("active", `Bool(false)),
              ]),
            ]),
          ),
          ("count", `Int(2)),
        ]),
    ),
  ],
);
