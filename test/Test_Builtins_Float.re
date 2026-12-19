open Alcotest;
open Language;
open IdTagged.FreshGrammar;

/* The float builtins at their edges: NaN, infinities and signed zeros.
   #2727 moved ceil, floor and float_mod onto Core's Float and kept round,
   float_min, float_max and float_clamp on Stdlib's, so these pin what
   Hazel computes for the cases where the two libraries (or a careless
   swap) could differ. */

let imp_of = (name: string): (DHExp.t => option(DHExp.t)) => {
  let named = (f: BuiltinsUtil.fn) => String.equal(f.name, name);
  switch (List.find(~f=named, BuiltinsBase.numeric_fns)) {
  | Some(f) => f.imp
  | None => failwith("unknown numeric builtin: " ++ name)
  };
};

let as_float = (d: option(DHExp.t)): float =>
  switch (d) {
  | Some(d) =>
    switch (Unboxing.unbox(Atom(Float), d)) {
    | Matches(f) => f
    | DoesNotMatch
    | IndetMatch =>
      failwith("expected a Float result, got " ++ DHExp.show(d))
    }
  | None => failwith("builtin did not reduce")
  };

let call1 = (name, x) => as_float(imp_of(name, Exp.float(x)));
let call2 = (name, x, y) =>
  as_float(imp_of(name, Exp.tuple([Exp.float(x), Exp.float(y)])));
let call3 = (name, x, y, z) =>
  as_float(
    imp_of(name, Exp.tuple([Exp.float(x), Exp.float(y), Exp.float(z)])),
  );

/* Exact equality that tells -0. from 0. and treats every NaN as equal. */
let exact_float =
  testable(Fmt.float, (a, b) =>
    Float.is_nan(a)
    && Float.is_nan(b)
    || Int64.equal(Int64.bits_of_float(a), Int64.bits_of_float(b))
  );

let nan = Float.nan;
let inf = Float.infinity;
let neg_inf = Float.neg_infinity;

let pins = (name, cases) =>
  test_case(name, `Quick, () =>
    List.iter(cases, ~f=((msg, expected, actual)) =>
      check(exact_float, msg, expected, actual)
    )
  );

let rounding_tests = [
  pins(
    "ceil",
    [
      ("ceil(1.2)", 2., call1("ceil", 1.2)),
      ("ceil(-1.2)", (-1.), call1("ceil", -1.2)),
      ("ceil(-0.5) keeps the sign", (-0.), call1("ceil", -0.5)),
      ("ceil(nan)", nan, call1("ceil", nan)),
      ("ceil(infinity)", inf, call1("ceil", inf)),
      ("ceil(neg_infinity)", neg_inf, call1("ceil", neg_inf)),
    ],
  ),
  pins(
    "floor",
    [
      ("floor(1.8)", 1., call1("floor", 1.8)),
      ("floor(-0.5)", (-1.), call1("floor", -0.5)),
      ("floor(0.5)", 0., call1("floor", 0.5)),
      ("floor(-0.)", (-0.), call1("floor", -0.)),
      ("floor(nan)", nan, call1("floor", nan)),
      ("floor(neg_infinity)", neg_inf, call1("floor", neg_inf)),
    ],
  ),
  pins(
    "round rounds halves away from zero",
    [
      ("round(2.5)", 3., call1("round", 2.5)),
      ("round(-2.5)", (-3.), call1("round", -2.5)),
      ("round(-0.5)", (-1.), call1("round", -0.5)),
      ("round(nan)", nan, call1("round", nan)),
    ],
  ),
];

let mod_tests = [
  pins(
    "float_mod takes the sign of the dividend",
    [
      ("float_mod(7.5, 2.)", 1.5, call2("float_mod", 7.5, 2.)),
      ("float_mod(-7.5, 2.)", (-1.5), call2("float_mod", -7.5, 2.)),
      ("float_mod(7.5, -2.)", 1.5, call2("float_mod", 7.5, -2.)),
    ],
  ),
  /* float_mod uses IEEE fmod (Float.mod_float), except on zero divisors which
     still produce a DivideByZero error hole. These pin both the IEEE
     non-finite rules and finite cases where the old fractional(m /. n) *. n
     formula lost precision (giving 0., 1.5, and 1 ULP low respectively). */
  pins(
    "float_mod precision on large and non-dyadic finite inputs",
    [
      ("float_mod(1e20, 3.)", 1., call2("float_mod", 1e20, 3.)),
      ("float_mod(1e16 +. 1., 3.)", 1., call2("float_mod", 1e16 +. 1., 3.)),
      (
        "float_mod(0.3, 0.1)",
        0.3 -. 2. *. 0.1,
        call2("float_mod", 0.3, 0.1),
      ),
    ],
  ),
  pins(
    "float_mod with nan and infinities",
    [
      ("float_mod(nan, 2.)", nan, call2("float_mod", nan, 2.)),
      ("float_mod(7., nan)", nan, call2("float_mod", 7., nan)),
      ("float_mod(infinity, 2.)", nan, call2("float_mod", inf, 2.)),
      ("float_mod(neg_infinity, 2.)", nan, call2("float_mod", neg_inf, 2.)),
      ("float_mod(7., infinity)", 7., call2("float_mod", 7., inf)),
      ("float_mod(7., neg_infinity)", 7., call2("float_mod", 7., neg_inf)),
    ],
  ),
  test_case("float_mod by either zero is a divide-by-zero error", `Quick, () =>
    List.iter(
      [0., (-0.)],
      ~f=n => {
        let args = Exp.tuple([Exp.float(7.), Exp.float(n)]);
        let expected =
          Exp.dynamic_error_hole(
            Exp.ap(Forward, Exp.builtin_fun("float_mod"), args),
            DivideByZero,
          );
        let is_div_by_zero =
          Option.equal(
            DHExp.fast_equal,
            imp_of("float_mod", args),
            Some(expected),
          );
        check(bool, Fmt.str("float_mod(7., %g)", n), true, is_div_by_zero);
      },
    )
  ),
];

let min_max_tests = [
  pins(
    "float_min and float_max on signed zeros and nan",
    [
      ("float_min(-0., 0.)", (-0.), call2("float_min", -0., 0.)),
      ("float_min(0., -0.)", (-0.), call2("float_min", 0., -0.)),
      ("float_max(0., -0.)", 0., call2("float_max", 0., -0.)),
      ("float_max(-0., 0.)", 0., call2("float_max", -0., 0.)),
      ("float_min(nan, 1.)", nan, call2("float_min", nan, 1.)),
      ("float_max(1., nan)", nan, call2("float_max", 1., nan)),
    ],
  ),
  /* Core's Float.min/max would flip the signed zeros in the first two
     cases (giving -0. and 0.). */
  pins(
    "float_clamp on signed zeros and nan",
    [
      ("float_clamp(-0., 0., 1.)", 0., call3("float_clamp", -0., 0., 1.)),
      (
        "float_clamp(0., -1., -0.)",
        (-0.),
        call3("float_clamp", 0., -1., -0.),
      ),
      ("float_clamp(5., 1., 0.)", 1., call3("float_clamp", 5., 1., 0.)),
      ("float_clamp(-5., 0., 1.)", 0., call3("float_clamp", -5., 0., 1.)),
      ("float_clamp(nan, 0., 1.)", nan, call3("float_clamp", nan, 0., 1.)),
      ("float_clamp(0.5, nan, 1.)", nan, call3("float_clamp", 0.5, nan, 1.)),
    ],
  ),
];

let tests = ("Builtins.Float", rounding_tests @ mod_tests @ min_max_tests);
