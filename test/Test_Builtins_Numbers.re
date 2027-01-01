open Language;
open Test_Evaluator_Prelude;
open IdTagged.FreshGrammar.Exp;

/* Run actual applications, including the partial ones which must report their errors. */
let call = (name, arg) => ap(Forward, builtin_fun(name), arg);
let expect = (name, arg, value) =>
  evaluation_test(name, value, call(name, arg));
/* A failed builtin keeps the direction and the operands of its call. */
let stopped = (name, arg, err) =>
  List.iter(
    [Operators.Forward, Reverse],
    ~f=dir => {
      let op = ap(dir, builtin_fun(name), arg);
      evaluation_test(
        name ++ " keeps the failed call",
        dynamic_error_hole(op, err),
        op,
      );
    },
  );

let integers = {
  let signed = QCheck.gen(Test_Atom.short_digits);
  let large = Bigint.(of_int(Int.max_value) + one);
  QCheck.make(
    ~print=Bigint.to_string,
    QCheck.Gen.(
      oneof_weighted([
        (3, map(Bigint.of_int, int_range(-6, 6))),
        (2, map(Bigint.of_int, signed)),
        (2, map(n => Bigint.(of_int(n) * large * large), signed)),
        (
          2,
          map2(
            (edge, offset) => Bigint.(of_int(edge) + of_int(offset)),
            oneof_list([Int.min_value, Int.max_value]),
            int_range(-1, 1),
          ),
        ),
        (1, pure(Bigint.zero)),
      ])
    ),
  );
};

let negative = QuickAndSlow.aim(~minimum=40, "negative divisors");
let huge = QuickAndSlow.aim(~minimum=40, "large dividends");
let zero_divisors = QuickAndSlow.aim(~minimum=10, "zero divisors");

/* Euclidean residue is truncating remainder adjusted into [0, |divisor|). */
let euclidean = (x, y) => {
  let args = tuple([big_int(x), big_int(y)]);
  if (Bigint.equal(y, Bigint.zero)) {
    stopped("int_mod", args, DivideByZero);
  } else {
    let r = Bigint.rem(x, y);
    expect(
      "int_mod",
      args,
      big_int(Bigint.(r < zero) ? Bigint.(r + abs(y)) : r),
    );
  };
};

/* Magnitude removes only the sign and natural subtraction stops at zero. */
let magnitudes = (x, y) => {
  let positive = n => Bigint.(max(n, neg(n)));
  let (a, b) = (positive(x), positive(y));
  expect("abs_int", big_int(x), big_int(a));
  expect(
    "monus",
    tuple([nat(a), nat(b)]),
    nat(Bigint.(max(zero, a - b))),
  );
};

/* Only nonnegative integers convert to Nat, including zero. */
let natural = n =>
  if (Bigint.(n < zero)) {
    stopped("nat_of_int", big_int(n), NegativeNat);
  } else {
    expect("nat_of_int", big_int(n), nat(n));
  };

/* Conversion to SInt preserves precisely the integers in its closed range. */
let bounded_conversion = n => {
  let check = (name, make, value) =>
    if (Bigint.(
          value < of_int(Int.min_value) || value > of_int(Int.max_value)
        )) {
      stopped(name, make(value), IntegerTooBig);
    } else {
      expect(
        name,
        make(value),
        sint(Int.of_string(Bigint.to_string(value))),
      );
    };
  check("sint_of_int", big_int, n);
  check("sint_of_nat", nat, Bigint.abs(n));
};

/* At the largest machine exponent (odd), only 0 and the units fit on JS,
   and each one is its own power. */
let largest_power = n => {
  let check = (name, kind, make, base) => {
    let x = make(base);
    let y = make(Bigint.of_int(Int.max_value));
    let args = tuple([x, y]);
    let op = bin_op(kind, x, y);
    if (Bigint.(abs(base) <= one)) {
      expect(name, args, x);
      evaluation_test(name, x, op);
    } else {
      stopped(name, args, IntegerTooBig);
      evaluation_test(name, dynamic_error_hole(op, IntegerTooBig), op);
    };
  };
  check("int_power", Int(Power), big_int, n);
  check("nat_power", Nat(Power), nat, Bigint.abs(n));
};

let limits =
  QuickAndSlow.law(
    ~quick=12,
    ~count=200,
    "bounded_conversion and largest_power on Int and Nat",
    integers,
    n => {
      bounded_conversion(n);
      largest_power(n);
      true;
    },
  );

let signed_arithmetic =
  QuickAndSlow.law(
    ~quick=20,
    ~count=400,
    ~aims=[negative, huge, zero_divisors],
    "Magnitude, natural conversion, monus and Euclidean residue on signed integers",
    QCheck.pair(integers, integers),
    ((x, y)) => {
      if (Bigint.(y < zero)) {
        QuickAndSlow.reach(negative);
      };
      if (Option.is_none(Bigint.to_int(x))) {
        QuickAndSlow.reach(huge);
      };
      if (Bigint.equal(y, Bigint.zero)) {
        QuickAndSlow.reach(zero_divisors);
      };
      magnitudes(x, y);
      natural(x);
      euclidean(x, y);
      true;
    },
  );

/* A finite float truncates toward zero and must fit in SInt to convert. */
let small_integer = f => {
  let truncated = Stdlib.Float.trunc(f);
  if (Float.(
        truncated >= of_int(Int.min_value)
        && truncated <= of_int(Int.max_value)
      )) {
    expect("sint_of_float", float(f), sint(int_of_float(truncated)));
  } else {
    stopped(
      "sint_of_float",
      float(f),
      Float.is_finite(f) ? IntegerTooBig : NonFiniteFloat,
    );
  };
  true;
};

/* A sign or base prefix without digits does not denote zero. */
let needs_digits = ((sign, prefix)) => {
  let arg = string(sign ++ prefix);
  stopped("int_of_string", arg, InvalidOfString);
  stopped("nat_of_string", arg, InvalidOfString);
  if (!String.is_empty(prefix) && !String.is_empty(sign)) {
    let misplaced = string(prefix ++ sign ++ "1");
    stopped("int_of_string", misplaced, InvalidOfString);
    stopped("nat_of_string", misplaced, InvalidOfString);
  };
  let one = string(sign ++ prefix ++ "1");
  let negative = String.equal(sign, "-");
  expect("int_of_string", one, int(negative ? (-1) : 1));
  if (negative) {
    stopped("nat_of_string", one, NegativeNat);
  } else {
    expect("nat_of_string", one, nat(Bigint.one));
  };
  true;
};

/* On small whole numbers every numeric representation denotes the same
   integer. This table gives both arguments and expected results. */
let forms = n => {
  let signed = [
    ("int", int(n)),
    ("sint", sint(n)),
    ("float", float(Float.of_int(n))),
  ];
  n < 0 ? signed : [("nat", nat(Bigint.of_int(n))), ...signed];
};

/* Conversion preserves a representable number, and only zero is false. */
let numeric_conversions = n => {
  let values = forms(n);
  let digits = Int.to_string(n);
  List.iter(
    values,
    ~f=((src, arg)) => {
      List.iter(values, ~f=((dst, expected)) =>
        if (!String.equal(src, dst)) {
          expect(dst ++ "_of_" ++ src, arg, expected);
        }
      );
      if (n < 0) {
        stopped("nat_of_" ++ src, arg, NegativeNat);
      };
      expect("bool_of_" ++ src, arg, bool(n != 0));
      let text = String.equal(src, "float") ? digits ++ ".0" : digits;
      expect("string_of_" ++ src, arg, string(text));
      expect(src ++ "_of_string", string(text), arg);
    },
  );
  if (n < 0) {
    stopped("nat_of_string", string(digits), NegativeNat);
  };
};

/* A Boolean has the numeric value 0 or 1 and the literal text false or true. */
let boolean_conversions = b => {
  List.iter(forms(b ? 1 : 0), ~f=((dst, value)) =>
    expect(dst ++ "_of_bool", bool(b), value)
  );
  let text = string(b ? "true" : "false");
  expect("string_of_bool", bool(b), text);
  expect("bool_of_string", text, bool(b));
};

let conversions =
  QuickAndSlow.law(
    ~quick=6,
    ~count=60,
    "Every conversion agrees on small integers, booleans and their decimal or literal text",
    QCheck.pair(Test_Atom.short_digits, QCheck.bool),
    ((n, b)) => {
      numeric_conversions(n);
      boolean_conversions(b);
      true;
    },
  );

/* Small integer operators agree with exact arithmetic. Named division and
   power outside their domains mark the failed call. */
let arithmetic = (kind, make, x, y) => {
  let args = tuple([make(x), make(y)]);
  let name = op => kind ++ "_" ++ op;
  let gives = (op, z) => expect(name(op), args, make(z));
  gives("plus", x + y);
  gives("times", x * y);
  if (!String.equal(kind, "nat")) {
    gives("minus", x - y);
  };
  if (y == 0) {
    stopped(name("divide"), args, DivideByZero);
    stopped(name("mod"), args, DivideByZero);
  } else {
    let q = int_of_float(Float.of_int(x) /. Float.of_int(y));
    gives("divide", q);
    if (String.equal(kind, "int")) {
      euclidean(Bigint.of_int(x), Bigint.of_int(y));
    } else {
      gives("mod", x - q * y);
    };
  };
  if (y < 0) {
    stopped(name("power"), args, NegativeExponent);
  } else {
    gives("power", List.fold(List.init(y, ~f=_ => x), ~init=1, ~f=( * )));
  };
};

/* Each order test is determined by the sign of the difference. */
let order = (kind, make, x, y) => {
  let args = tuple([make(x), make(y)]);
  let difference = x - y;
  let gives = (op, b) => expect(kind ++ "_" ++ op, args, bool(b));
  gives("lt", difference < 0);
  gives("lte", difference <= 0);
  gives("gt", difference > 0);
  gives("gte", difference >= 0);
};

let small = QCheck.int_range(-6, 6);
let small_operations =
  QuickAndSlow.law(
    ~quick=5,
    ~count=80,
    "Small powers, quotients, sums, differences, products and order agree with integer arithmetic",
    QCheck.pair(small, small),
    ((x, y)) => {
      let numbers = (kind, make, x, y) => {
        arithmetic(kind, make, x, y);
        order(kind, make, x, y);
      };
      numbers("int", int, x, y);
      numbers("sint", sint, x, y);
      numbers("nat", n => nat(Bigint.of_int(n)), Int.abs(x), Int.abs(y));
      order("float", n => float(Float.of_int(n)), x, y);
      true;
    },
  );

/* Completing a partial application or casting the function preserves the
   direction, and the failed call contains the results of both operands. */
let failed_application = n => {
  let input = Int.to_string(n) ++ " + 1";
  let zero = "1 - 1";
  let check_call = (dir, fn, arg, expected) => {
    let source =
      switch (dir) {
      | Operators.Forward => fn ++ "(" ++ arg ++ ")"
      | Reverse => "(" ++ arg ++ ") |> " ++ fn
      };
    Alcotest.check(
      dhexp_typ,
      source,
      expected,
      DHExp.strip_ascriptions(parse_and_evaluate(source)),
    );
  };
  List.iter(
    [Operators.Forward, Reverse],
    ~f=dir => {
      let args = tuple([int(n + 1), int(0)]);
      let error =
        dynamic_error_hole(
          ap(dir, builtin_fun("int_mod"), args),
          DivideByZero,
        );
      check_call(dir, "int_mod", input ++ ", " ++ zero, error);
      check_call(dir, "int_mod(_, " ++ zero ++ ")", input, error);
      check_call(
        dir,
        "(int_mod : (Int, Int) -> Int)",
        input ++ ", " ++ zero,
        error,
      );
    },
  );
  true;
};

let applications =
  QuickAndSlow.law(
    ~quick=2,
    ~count=30,
    "Failed primitive calls keep direction and evaluated operands through casts and deferrals",
    QCheck.int_range(0, 100),
    failed_application,
  );

let tests = (
  "Builtins.Numbers",
  signed_arithmetic
  @ applications
  @ limits
  @ small_operations
  @ conversions
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "sint_of_float only converts in-range truncations",
      Test_Atom.any_float,
      small_integer,
    )
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=60,
      "Integer strings require digits",
      QCheck.pair(
        QCheck.oneof_list(["", "-", "+"]),
        QCheck.oneof_list(["", "0x", "0o", "0b", "0X", "0O", "0B"]),
      ),
      needs_digits,
    ),
);
