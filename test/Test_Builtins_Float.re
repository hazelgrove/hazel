open Alcotest;
open Language;
open IdTagged.FreshGrammar;

/* The float builtins at their edges: NaN, infinities and signed zeros.
   #2727 moved ceil, floor and float_mod onto Core's Float and gave round,
   float_min, float_max and float_clamp Hazel's own semantics (HazelFloat),
   so these pin what Hazel computes for the cases where Stdlib's and Core's
   Float (or a careless swap) could differ. */

let imp_of = (f: BuiltinFun.t): (DHExp.t => option(DHExp.t)) =>
  Builtins.fn_of(f).imp;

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

let call1 = (f, x) => as_float(imp_of(f, Exp.float(x)));
let call2 = (f, x, y) =>
  as_float(imp_of(f, Exp.tuple([Exp.float(x), Exp.float(y)])));
let call3 = (f, x, y, z) =>
  as_float(
    imp_of(f, Exp.tuple([Exp.float(x), Exp.float(y), Exp.float(z)])),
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
      ("ceil(1.2)", 2., call1(Num(Ceil), 1.2)),
      ("ceil(-1.2)", (-1.), call1(Num(Ceil), -1.2)),
      ("ceil(-0.5) keeps the sign", (-0.), call1(Num(Ceil), -0.5)),
      ("ceil(nan)", nan, call1(Num(Ceil), nan)),
      ("ceil(infinity)", inf, call1(Num(Ceil), inf)),
      ("ceil(neg_infinity)", neg_inf, call1(Num(Ceil), neg_inf)),
    ],
  ),
  pins(
    "floor",
    [
      ("floor(1.8)", 1., call1(Num(Floor), 1.8)),
      ("floor(-0.5)", (-1.), call1(Num(Floor), -0.5)),
      ("floor(0.5)", 0., call1(Num(Floor), 0.5)),
      ("floor(-0.)", (-0.), call1(Num(Floor), -0.)),
      ("floor(nan)", nan, call1(Num(Floor), nan)),
      ("floor(neg_infinity)", neg_inf, call1(Num(Floor), neg_inf)),
    ],
  ),
  pins(
    "round rounds halves away from zero",
    [
      ("round(0.5)", 1., call1(Num(Round), 0.5)),
      ("round(-0.5)", (-1.), call1(Num(Round), -0.5)),
      ("round(1.5)", 2., call1(Num(Round), 1.5)),
      ("round(-1.5)", (-2.), call1(Num(Round), -1.5)),
      ("round(2.5)", 3., call1(Num(Round), 2.5)),
      ("round(-2.5)", (-3.), call1(Num(Round), -2.5)),
    ],
  ),
  pins(
    "round just below a half, and signed zeros",
    [
      (
        "round(0.49999999999999994)",
        0.,
        call1(Num(Round), 0.49999999999999994),
      ),
      (
        "round(-0.49999999999999994)",
        (-0.),
        call1(Num(Round), -0.49999999999999994),
      ),
      ("round(-0.4) keeps the sign", (-0.), call1(Num(Round), -0.4)),
      ("round(0.)", 0., call1(Num(Round), 0.)),
      ("round(-0.)", (-0.), call1(Num(Round), -0.)),
    ],
  ),
  pins(
    "round on nan, infinities and large integers",
    [
      ("round(nan)", nan, call1(Num(Round), nan)),
      ("round(infinity)", inf, call1(Num(Round), inf)),
      ("round(neg_infinity)", neg_inf, call1(Num(Round), neg_inf)),
      /* 2^52 + 1 and 2^53 + 2 are exact integers; 2^53 + 1 is not a float
         (it rounds to 2^53 at parse time), so round must return it as is. */
      (
        "round(4503599627370497.)",
        4503599627370497.,
        call1(Num(Round), 4503599627370497.),
      ),
      (
        "round(-4503599627370497.)",
        (-4503599627370497.),
        call1(Num(Round), -4503599627370497.),
      ),
      (
        "round(4503599627370495.5)",
        4503599627370496.,
        call1(Num(Round), 4503599627370495.5),
      ),
      (
        "round(9007199254740992.)",
        9007199254740992.,
        call1(Num(Round), 9007199254740992.),
      ),
      (
        "round(2^53 +. 1.)",
        9007199254740992. +. 1.,
        call1(Num(Round), 9007199254740992. +. 1.),
      ),
      (
        "round(9007199254740994.)",
        9007199254740994.,
        call1(Num(Round), 9007199254740994.),
      ),
    ],
  ),
];

let mod_tests = [
  pins(
    "float_mod takes the sign of the dividend",
    [
      ("float_mod(7.5, 2.)", 1.5, call2(Mod(Float), 7.5, 2.)),
      ("float_mod(-7.5, 2.)", (-1.5), call2(Mod(Float), -7.5, 2.)),
      ("float_mod(7.5, -2.)", 1.5, call2(Mod(Float), 7.5, -2.)),
    ],
  ),
  /* float_mod uses IEEE fmod (Float.mod_float), except on zero divisors which
     still produce a DivideByZero error hole. These pin both the IEEE
     non-finite rules and finite cases where the old fractional(m /. n) *. n
     formula lost precision (giving 0., 1.5, and 1 ULP low respectively). */
  pins(
    "float_mod precision on large and non-dyadic finite inputs",
    [
      ("float_mod(1e20, 3.)", 1., call2(Mod(Float), 1e20, 3.)),
      ("float_mod(1e16 +. 1., 3.)", 1., call2(Mod(Float), 1e16 +. 1., 3.)),
      (
        "float_mod(0.3, 0.1)",
        0.3 -. 2. *. 0.1,
        call2(Mod(Float), 0.3, 0.1),
      ),
    ],
  ),
  pins(
    "float_mod with nan and infinities",
    [
      ("float_mod(nan, 2.)", nan, call2(Mod(Float), nan, 2.)),
      ("float_mod(7., nan)", nan, call2(Mod(Float), 7., nan)),
      ("float_mod(infinity, 2.)", nan, call2(Mod(Float), inf, 2.)),
      ("float_mod(neg_infinity, 2.)", nan, call2(Mod(Float), neg_inf, 2.)),
      ("float_mod(7., infinity)", 7., call2(Mod(Float), 7., inf)),
      ("float_mod(7., neg_infinity)", 7., call2(Mod(Float), 7., neg_inf)),
      ("float_mod(0., 2.)", 0., call2(Mod(Float), 0., 2.)),
      ("float_mod(-0., 2.)", (-0.), call2(Mod(Float), -0., 2.)),
      ("float_mod(0., infinity)", 0., call2(Mod(Float), 0., inf)),
    ],
  ),
  test_case("float_mod by either zero is a divide-by-zero error", `Quick, () =>
    List.iter(
      [0., (-0.)],
      ~f=n => {
        let args = Exp.tuple([Exp.float(7.), Exp.float(n)]);
        let expected =
          Exp.dynamic_error_hole(
            Exp.ap(Forward, Exp.builtin_fun(Mod(Float)), args),
            DivideByZero,
          );
        let is_div_by_zero =
          Option.equal(
            DHExp.fast_equal,
            imp_of(Mod(Float), args),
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
      ("float_min(-0., 0.)", (-0.), call2(Num(FloatMin), -0., 0.)),
      ("float_min(0., -0.)", (-0.), call2(Num(FloatMin), 0., -0.)),
      ("float_max(0., -0.)", 0., call2(Num(FloatMax), 0., -0.)),
      ("float_max(-0., 0.)", 0., call2(Num(FloatMax), -0., 0.)),
      ("float_min(nan, 1.)", nan, call2(Num(FloatMin), nan, 1.)),
      ("float_min(1., nan)", nan, call2(Num(FloatMin), 1., nan)),
      ("float_max(nan, 1.)", nan, call2(Num(FloatMax), nan, 1.)),
      ("float_max(1., nan)", nan, call2(Num(FloatMax), 1., nan)),
      ("float_min(nan, infinity)", nan, call2(Num(FloatMin), nan, inf)),
      (
        "float_max(neg_infinity, nan)",
        nan,
        call2(Num(FloatMax), neg_inf, nan),
      ),
    ],
  ),
  pins(
    "float_min and float_max on infinities",
    [
      (
        "float_min(neg_infinity, 1.)",
        neg_inf,
        call2(Num(FloatMin), neg_inf, 1.),
      ),
      (
        "float_min(1., neg_infinity)",
        neg_inf,
        call2(Num(FloatMin), 1., neg_inf),
      ),
      ("float_min(infinity, 1.)", 1., call2(Num(FloatMin), inf, 1.)),
      ("float_max(infinity, 1.)", inf, call2(Num(FloatMax), inf, 1.)),
      ("float_max(1., infinity)", inf, call2(Num(FloatMax), 1., inf)),
      (
        "float_max(neg_infinity, 1.)",
        1.,
        call2(Num(FloatMax), neg_inf, 1.),
      ),
      (
        "float_min(neg_infinity, infinity)",
        neg_inf,
        call2(Num(FloatMin), neg_inf, inf),
      ),
      (
        "float_max(neg_infinity, infinity)",
        inf,
        call2(Num(FloatMax), neg_inf, inf),
      ),
    ],
  ),
  /* Core's Float.min/max would flip the signed zeros in the first two
     cases (giving -0. and 0.). */
  pins(
    "float_clamp on signed zeros and nan",
    [
      ("float_clamp(-0., 0., 1.)", 0., call3(Num(FloatClamp), -0., 0., 1.)),
      (
        "float_clamp(0., -1., -0.)",
        (-0.),
        call3(Num(FloatClamp), 0., -1., -0.),
      ),
      ("float_clamp(5., 1., 0.)", 1., call3(Num(FloatClamp), 5., 1., 0.)),
      ("float_clamp(-5., 0., 1.)", 0., call3(Num(FloatClamp), -5., 0., 1.)),
      (
        "float_clamp(nan, 0., 1.)",
        nan,
        call3(Num(FloatClamp), nan, 0., 1.),
      ),
      (
        "float_clamp(0.5, nan, 1.)",
        nan,
        call3(Num(FloatClamp), 0.5, nan, 1.),
      ),
      (
        "float_clamp(0.5, 0., nan)",
        nan,
        call3(Num(FloatClamp), 0.5, 0., nan),
      ),
      (
        "float_clamp(0.5, 1., 0.) with swapped bounds",
        0.5,
        call3(Num(FloatClamp), 0.5, 1., 0.),
      ),
      ("float_clamp(-5., 1., 0.)", 0., call3(Num(FloatClamp), -5., 1., 0.)),
      (
        "float_clamp(-0., -0., 0.)",
        (-0.),
        call3(Num(FloatClamp), -0., -0., 0.),
      ),
      ("float_clamp(0., -0., 0.)", 0., call3(Num(FloatClamp), 0., -0., 0.)),
      (
        "float_clamp(-0., 0., -0.)",
        (-0.),
        call3(Num(FloatClamp), -0., 0., -0.),
      ),
      ("float_clamp(-1., 0., 1.)", 0., call3(Num(FloatClamp), -1., 0., 1.)),
      (
        "float_clamp(-1., -0., 1.)",
        (-0.),
        call3(Num(FloatClamp), -1., -0., 1.),
      ),
      (
        "float_clamp(infinity, 0., 1.)",
        1.,
        call3(Num(FloatClamp), inf, 0., 1.),
      ),
      (
        "float_clamp(neg_infinity, 0., 1.)",
        0.,
        call3(Num(FloatClamp), neg_inf, 0., 1.),
      ),
    ],
  ),
];

/* HazelFloat directly, so the module's own contract is pinned independently
   of the builtins wired to it. */
let hazel_float_tests = [
  pins(
    "HazelFloat.round",
    [
      ("round(0.5)", 1., HazelFloat.round(0.5)),
      ("round(-0.5)", (-1.), HazelFloat.round(-0.5)),
      ("round(1.5)", 2., HazelFloat.round(1.5)),
      ("round(-1.5)", (-2.), HazelFloat.round(-1.5)),
      ("round(2.5)", 3., HazelFloat.round(2.5)),
      ("round(-2.5)", (-3.), HazelFloat.round(-2.5)),
      ("round(2.4)", 2., HazelFloat.round(2.4)),
      ("round(-2.6)", (-3.), HazelFloat.round(-2.6)),
      (
        "round(0.49999999999999994)",
        0.,
        HazelFloat.round(0.49999999999999994),
      ),
      (
        "round(-0.49999999999999994)",
        (-0.),
        HazelFloat.round(-0.49999999999999994),
      ),
      ("round(0.)", 0., HazelFloat.round(0.)),
      ("round(-0.)", (-0.), HazelFloat.round(-0.)),
      ("round(nan)", nan, HazelFloat.round(nan)),
      ("round(infinity)", inf, HazelFloat.round(inf)),
      ("round(neg_infinity)", neg_inf, HazelFloat.round(neg_inf)),
      (
        "round(4503599627370497.)",
        4503599627370497.,
        HazelFloat.round(4503599627370497.),
      ),
      (
        "round(2^53 +. 1.)",
        9007199254740992. +. 1.,
        HazelFloat.round(9007199254740992. +. 1.),
      ),
      (
        "round(-9007199254740994.)",
        (-9007199254740994.),
        HazelFloat.round(-9007199254740994.),
      ),
    ],
  ),
  pins(
    "HazelFloat.min and HazelFloat.max",
    [
      ("min(-0., 0.)", (-0.), HazelFloat.min(-0., 0.)),
      ("min(0., -0.)", (-0.), HazelFloat.min(0., -0.)),
      ("max(-0., 0.)", 0., HazelFloat.max(-0., 0.)),
      ("max(0., -0.)", 0., HazelFloat.max(0., -0.)),
      ("min(-0., -0.)", (-0.), HazelFloat.min(-0., -0.)),
      ("max(0., 0.)", 0., HazelFloat.max(0., 0.)),
      ("min(nan, 1.)", nan, HazelFloat.min(nan, 1.)),
      ("min(1., nan)", nan, HazelFloat.min(1., nan)),
      ("max(nan, 1.)", nan, HazelFloat.max(nan, 1.)),
      ("max(1., nan)", nan, HazelFloat.max(1., nan)),
      ("min(infinity, neg_infinity)", neg_inf, HazelFloat.min(inf, neg_inf)),
      ("max(neg_infinity, infinity)", inf, HazelFloat.max(neg_inf, inf)),
      ("min(2., 1.)", 1., HazelFloat.min(2., 1.)),
      ("max(2., 1.)", 2., HazelFloat.max(2., 1.)),
    ],
  ),
  pins(
    "HazelFloat.clamp",
    [
      ("clamp(5., ~lo=0., ~hi=1.)", 1., HazelFloat.clamp(5., ~lo=0., ~hi=1.)),
      (
        "clamp(5., ~lo=1., ~hi=0.)",
        1.,
        HazelFloat.clamp(5., ~lo=1., ~hi=0.),
      ),
      (
        "clamp(-5., ~lo=1., ~hi=0.)",
        0.,
        HazelFloat.clamp(-5., ~lo=1., ~hi=0.),
      ),
      (
        "clamp(0.5, ~lo=1., ~hi=0.)",
        0.5,
        HazelFloat.clamp(0.5, ~lo=1., ~hi=0.),
      ),
      (
        "clamp(nan, ~lo=0., ~hi=1.)",
        nan,
        HazelFloat.clamp(nan, ~lo=0., ~hi=1.),
      ),
      (
        "clamp(0.5, ~lo=nan, ~hi=1.)",
        nan,
        HazelFloat.clamp(0.5, ~lo=nan, ~hi=1.),
      ),
      (
        "clamp(0.5, ~lo=0., ~hi=nan)",
        nan,
        HazelFloat.clamp(0.5, ~lo=0., ~hi=nan),
      ),
      (
        "clamp(-0., ~lo=0., ~hi=1.)",
        0.,
        HazelFloat.clamp(-0., ~lo=0., ~hi=1.),
      ),
      (
        "clamp(0., ~lo=-1., ~hi=-0.)",
        (-0.),
        HazelFloat.clamp(0., ~lo=-1., ~hi=-0.),
      ),
      (
        "clamp(-0., ~lo=-0., ~hi=0.)",
        (-0.),
        HazelFloat.clamp(-0., ~lo=-0., ~hi=0.),
      ),
      (
        "clamp(0., ~lo=0., ~hi=-0.)",
        0.,
        HazelFloat.clamp(0., ~lo=0., ~hi=-0.),
      ),
    ],
  ),
];

/* A conversion builtin applied to an atom. */
let converted = (type a, c: Atom.conversion, to_: Atom.kind(a), x: Atom.t): a => {
  let name = Atom.show_conversion(c);
  switch (Atom.converter(c)) {
  | OneFun(from, ret, f) =>
    switch (Option.map(Atom.unbox(from, x), ~f)) {
    | Some(Ok(y)) => Option.value_exn(Atom.unbox(to_, Atom.repack(ret, y)))
    | Some(Error(_))
    | None => failwith(name ++ " did not convert")
    }
  | TwoFun(_) => failwith(name ++ " takes two arguments")
  };
};

/* As EvalResult prints a result. */
let result_text = (f: float): string =>
  Exp.float(f)
  |> Haz3lcore.ExpToSegment.exp_to_segment(
       ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
       ~settings=
         Haz3lcore.ExpToSegment.Settings.of_core(
           ~inline=false,
           CoreSettings.on,
         ),
     )
  |> Haz3lcore.Printer.of_segment(~holes="?");

let conversion_tests = [
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name=
        "string_of_float is a finite float's text in a result, and float_of_string reads it back",
      ~count=1000,
      /* any 64 bits, so nan and the infinities too */
      QCheck.float,
      f => {
        let text = converted(StringOfFloat, String, Float(f));
        let back = converted(FloatOfString, Float, String(text));
        /* a result names the infinities, as code has to */
        (Float.is_inf(f) || String.equal(text, result_text(f)))
        && (
          Float.is_nan(f)
            ? Float.is_nan(back) : Util.FloatUtil.same(back, f)
        );
      },
    ),
  ),
];

let tests = (
  "Builtins.Float",
  rounding_tests
  @ mod_tests
  @ min_max_tests
  @ hazel_float_tests
  @ conversion_tests,
);
