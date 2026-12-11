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
  /* bit operations: a negative Int shift count; an SInt result past the
     host int (64-bit results; SInt is held in a host int today) */
  evaluates_to(
    "1 << -1",
    dynamic_error_hole(
      bin_op(Int(ShiftLeft), int(1), int(-1)),
      NegativeShift,
    ),
  ),
  term_evaluates_to(
    "8 >> -2",
    bin_op(Int(ShiftRight), int(8), int(-2)),
    dynamic_error_hole(
      bin_op(Int(ShiftRight), int(8), int(-2)),
      NegativeShift,
    ),
  ),
  term_evaluates_to(
    "use SInt in 1 << 63",
    bin_op(SInt(ShiftLeft), sint(1), sint(63)),
    dynamic_error_hole(
      bin_op(SInt(ShiftLeft), sint(1), sint(63)),
      IntegerTooBig,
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
  evaluates_to("[(a = int_mod(7, 0), b = 1)].a", list_lit([int_mod_hole])),
  evaluates_to("[(a = 7 / 0, b = 1)].a", list_lit([div_hole])),
  evaluates_to("fst((7 / 0, 1))", div_hole),
  /* in a larger context: the hole is kept and the rest is left unevaluated */
  evaluates_to("(7 / 0) + 1", bin_op(Int(Plus), div_hole, int(1))),
  evaluates_to(
    "if 7 / 0 < 0 then 1 else 2",
    if_(bin_op(Int(LessThan), div_hole, int(0)), int(1), int(2)),
  ),
  evaluates_to("let f = fun x -> x in f(7 / 0)", div_hole),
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

let tests = (
  "Evaluator.DynamicErrors",
  evaluation_tests @ value_checker_tests @ stepper_tests,
);
