open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar;
open Exp;

/* A dynamic error (7 / 0, int_mod(7, 0), string_sub out of range) is a
   final hole around the call or operation that failed. Its contents are
   already-computed values, so nothing runs inside it again: evaluating it,
   projecting it out of a structure, or stepping it leaves it as it is. */

let mod_by_zero = (name, m, n) =>
  dynamic_error_hole(
    ap(Forward, builtin_fun(name), tuple([m, n])),
    DivideByZero,
  );
let int_mod_hole = mod_by_zero("int_mod", int(7), int(0));
let div_hole =
  dynamic_error_hole(bin_op(Int(Divide), int(7), int(0)), DivideByZero);
let (nat7, nat0) = (nat(Bigint.of_int(7)), nat(Bigint.zero));

/* Exact structure, dynamic errors included (not ignored). */
let evaluates_to = (src, expected) =>
  test_case(src, `Quick, () =>
    evaluation_test(src, expected, elaborate(parse_exp(src)))
  );
/* For literals the parser has no syntax for (SInt, Nat). */
let term_evaluates_to = (msg, d, expected) =>
  test_case(msg, `Quick, () => evaluation_test(msg, expected, d));

/* A partial primitive reports the error around the call or operation. */
let partial_primitives = {
  let stopped = (name, arg, err) => {
    let call = ap(Forward, builtin_fun(name), arg);
    term_evaluates_to(
      name ++ " outside its domain",
      call,
      dynamic_error_hole(call, err),
    );
  };
  let large = Bigint.(of_int(Int.max_value) + one);
  let power = (name, kind, one, exponent) => {
    let op = bin_op(kind, one, exponent);
    term_evaluates_to(name, op, dynamic_error_hole(op, IntegerTooBig));
  };
  [
    stopped("int_of_float", float(Float.nan), NonFiniteFloat),
    stopped("nat_of_float", float(Float.infinity), NonFiniteFloat),
    stopped("bool_of_string", string("a"), InvalidBoolOfString),
    stopped("string_unescaped", string("\\q"), InvalidEscape),
    stopped(
      "string_match",
      tuple([string("["), string("x")]),
      InvalidPattern,
    ),
    stopped(
      "string_replace",
      tuple([string("("), string("x"), string("y")]),
      InvalidPattern,
    ),
    stopped(
      "string_search",
      tuple([string("["), string("x"), int(0)]),
      InvalidPattern,
    ),
    stopped(
      "string_search",
      tuple([string("["), string("x"), big_int(large)]),
      InvalidPattern,
    ),
    evaluates_to({|string_match("{", "{")|}, bool(true)),
    evaluates_to({|string_unescaped("\123")|}, string("{")),
    /* The exponent fits but the result cannot. */
    stopped(
      "int_power",
      tuple([int(2), int(Int.max_value)]),
      IntegerTooBig,
    ),
    stopped(
      "nat_power",
      tuple([nat7, nat(Bigint.of_int(Int.max_value))]),
      IntegerTooBig,
    ),
    power("Int result too large", Int(Power), int(2), int(Int.max_value)),
    power(
      "Nat result too large",
      Nat(Power),
      nat7,
      nat(Bigint.of_int(Int.max_value)),
    ),
    stopped("int_power", tuple([int(1), big_int(large)]), IntegerTooBig),
    stopped("nat_power", tuple([nat7, nat(large)]), IntegerTooBig),
    power("Int exponent too large", Int(Power), int(1), big_int(large)),
    power("Nat exponent too large", Nat(Power), nat7, nat(large)),
  ];
};

let evaluation_tests = [
  /* the whole call, under the builtin's own name */
  evaluates_to("int_mod(7, 0)", int_mod_hole),
  evaluates_to(
    "float_mod(7., 0.)",
    mod_by_zero("float_mod", float(7.), float(0.)),
  ),
  term_evaluates_to(
    "sint_mod(7, 0)",
    ap(Forward, builtin_fun("sint_mod"), tuple([sint(7), sint(0)])),
    mod_by_zero("sint_mod", sint(7), sint(0)),
  ),
  term_evaluates_to(
    "nat_mod(7, 0)",
    ap(Forward, builtin_fun("nat_mod"), tuple([nat7, nat0])),
    mod_by_zero("nat_mod", nat7, nat0),
  ),
  evaluates_to(
    {|string_sub("abc", 5, 2)|},
    dynamic_error_hole(
      ap(
        Forward,
        builtin_fun("string_sub"),
        tuple([string("abc"), int(5), int(2)]),
      ),
      IndexOutOfBounds,
    ),
  ),
  /* the hole appears once, not nested */
  evaluates_to(
    "int_mod(7, 0) + 1",
    bin_op(Int(Plus), int_mod_hole, int(1)),
  ),
  evaluates_to(
    "let x = int_mod(7, 0) in (x, x)",
    tuple([int_mod_hole, int_mod_hole]),
  ),
  /* evaluating the hole again (here, after projecting it out) keeps it */
  evaluates_to(
    "[(a = int_mod(7, 0), b = 1)].a",
    list_lit(~ty=Typ.unknown(Internal), [int_mod_hole]),
  ),
  evaluates_to(
    "[(a = 7 / 0, b = 1)].a",
    list_lit(~ty=Typ.unknown(Internal), [div_hole]),
  ),
  evaluates_to("fst((7 / 0, 1))", div_hole),
  /* in a larger context: the hole is kept and the rest is left unevaluated */
  evaluates_to("(7 / 0) + 1", bin_op(Int(Plus), div_hole, int(1))),
  evaluates_to(
    "if 7 / 0 < 0 then 1 else 2",
    if_(bin_op(Int(LessThan), div_hole, int(0)), int(1), int(2)),
  ),
  evaluates_to("let f = fun x -> x in f(7 / 0)", div_hole),
  /* A deferred application fails at the completed call. */
  evaluates_to("int_mod(7, _)(0)", int_mod_hole),
  evaluates_to("let f = int_mod(_, 0) in f(7)", int_mod_hole),
];

/* A final hole is indeterminate: not a value, but nothing left to step. */
let value_checker_tests = [
  test_case("ValueChecker: an error hole is Indet", `Quick, () =>
    check(
      Alcotest.bool,
      "check_value",
      true,
      Poly.equal(
        ValueChecker.check_value(Environment.empty, div_hole),
        ValueChecker.Indet,
      ),
    )
  ),
];

/* The stepper takes one step to the hole, and then has nothing to step:
   it used to find the hole's contents steppable and step forever, each
   step adding another error layer. */
let final_after_one_step = (msg, d, expected) =>
  test_case(
    "Stepper: " ++ msg ++ " is final after one step",
    `Quick,
    () => {
      let stepped = single_step(d);
      check(
        option(dhexp_typ),
        msg ++ ": one step",
        Some(expected),
        stepped,
      );
      check(
        option(dhexp_typ),
        msg ++ ": then final",
        None,
        Option.bind(stepped, ~f=single_step),
      );
    },
  );

let stepper_tests = [
  final_after_one_step(
    "int_mod(7, 0)",
    ap(Forward, builtin_fun("int_mod"), tuple([int(7), int(0)])),
    int_mod_hole,
  ),
  final_after_one_step(
    "7 / 0",
    bin_op(Int(Divide), int(7), int(0)),
    div_hole,
  ),
  /* stepping past the hole into the rest of the program */
  final_after_one_step(
    "(7 / 0) + 1",
    bin_op(Int(Plus), bin_op(Int(Divide), int(7), int(0)), int(1)),
    bin_op(Int(Plus), div_hole, int(1)),
  ),
];

/* The hole wraps the call that failed as written, not a copy rebuilt by the
   builtin, so a call made with |> keeps its shape, as an operator's does. */
let piped_hole = (name, args, err) =>
  dynamic_error_hole(ap(Reverse, builtin_fun(name), tuple(args)), err);

let pipeline_tests = [
  evaluates_to(
    "7 |> int_mod(_,0)",
    piped_hole("int_mod", [int(7), int(0)], DivideByZero),
  ),
  evaluates_to(
    {|"a" |> (int_of_string : String -> Int)|},
    asc(
      dynamic_error_hole(
        ap(Reverse, builtin_fun("int_of_string"), string("a")),
        InvalidOfString,
      ),
      Typ.int(),
    ),
  ),
  evaluates_to(
    "(7, 0) |> int_mod",
    piped_hole("int_mod", [int(7), int(0)], DivideByZero),
  ),
  evaluates_to(
    "(7., 0.) |> float_mod",
    piped_hole("float_mod", [float(7.), float(0.)], DivideByZero),
  ),
  term_evaluates_to(
    "(7, 0) |> sint_mod",
    ap(Reverse, builtin_fun("sint_mod"), tuple([sint(7), sint(0)])),
    piped_hole("sint_mod", [sint(7), sint(0)], DivideByZero),
  ),
  term_evaluates_to(
    "(7, 0) |> nat_mod",
    ap(Reverse, builtin_fun("nat_mod"), tuple([nat7, nat0])),
    piped_hole("nat_mod", [nat7, nat0], DivideByZero),
  ),
  evaluates_to(
    {|("abc", 5, 2) |> string_sub|},
    piped_hole(
      "string_sub",
      [string("abc"), int(5), int(2)],
      IndexOutOfBounds,
    ),
  ),
];

let tests = (
  "Evaluator.DynamicErrors",
  evaluation_tests
  @ pipeline_tests
  @ partial_primitives
  @ value_checker_tests
  @ stepper_tests,
);
