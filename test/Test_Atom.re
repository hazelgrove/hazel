open Alcotest;
open Language;
open Poly;

let short_digits =
  QCheck.make(
    ~print=string_of_int,
    /* one to six digits, either sign */
    QCheck.Gen.(
      map2(
        (k, drop) => k / Int.pow(10, drop),
        int_range(-999999, 999999),
        int_range(0, 5),
      )
    ),
  );
let exponent = QCheck.int_range(-30, 30);
let decimal = (k, e) => float_of_string(Printf.sprintf("%de%d", k, e));

/* Any 64 bits, and beside them short decimals: random bits nearly always need
   16 or 17 digits. */
let any_float =
  QCheck.make(
    ~print=Printf.sprintf("%.17g"),
    QCheck.Gen.(
      oneof([
        float,
        map2(decimal, QCheck.gen(short_digits), QCheck.gen(exponent)),
      ])
    ),
  );

/* Whether the nearest decimal with one significant digit fewer than the text of
   `f` reads back as another float. A zero or a one-digit text has none. */
let needs_every_digit = (f: float): bool => {
  let digits =
    Atom.to_literal(Float({ f: f }))
    |> String.filter(~f=Char.is_digit)
    |> String.strip(~drop=Char.equal('0'))
    |> String.length;
  digits <= 1
  || !
       Util.FloatUtil.same(
         float_of_string(Printf.sprintf("%.*e", digits - 2, f)),
         f,
       );
};

/* What a conversion builtin makes of a string: the number, or why none. */
let of_string = (name: string, text: string): string =>
  switch (
    List.find_exn(Atom.converter_builtins, ~f=((n, _)) =>
      String.equal(n, name)
    )
  ) {
  | (_, OneFun(from, to_, f)) =>
    switch (Option.map(Atom.unbox(from, String(text)), ~f)) {
    | Some(Ok(x)) => Atom.to_literal(Atom.repack(to_, x))
    | Some(Error(e)) => InvalidOperationError.show(e)
    | None => failwith(name ++ " takes no string")
    }
  | (_, TwoFun(_)) => failwith(name ++ " takes two arguments")
  };

/* Integers as one may write them, and nearly: any part can be missing. */
let integer_text =
  QCheck.make(
    ~print=Printf.sprintf("%S"),
    ~shrink=QCheck.Shrink.string,
    QCheck.Gen.(
      map(
        String.concat,
        flatten_list([
          oneof_list(["", "", "-", "+"]),
          oneof_list(["", "", "0x", "0X", "0b", "0o", "0u", "_", " "]),
          oneof_list(["", "", "", "-", "+"]),
          oneof([
            return(""),
            string_size(~gen=oneof_list(['0', '1', '7', 'f', '_']), 1 -- 4),
            /* about the ends of SInt on both engines */
            map(
              ((n, d)) => Bigint.(to_string(of_int(n) + of_int(d))),
              pair(oneof_list([Int.max_value, Int.max_value lsr 1]), 0 -- 2),
            ),
          ]),
        ]),
      )
    ),
  );

let same_integer =
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="Int, Nat and SInt read the same integer from a string",
      ~count=500,
      integer_text,
      text => {
        let int = of_string("int_of_string", text);
        let expect = (name, expected) => {
          let found = of_string(name, text);
          String.equal(found, expected)
          || QCheck.Test.fail_reportf(
               "%s gives %s and Int %s",
               name,
               found,
               int,
             );
        };
        /* Int's own answer, but for a number that the type does not have */
        let or_error = (has, error) =>
          switch (Bigint.of_string_opt(int)) {
          | Some(n) when !has(n) => InvalidOperationError.show(error)
          | Some(_)
          | None => int
          };
        List.for_all([Int.max_value, Int.max_value lsr 1], ~f=max =>
          Test_Operators.with_max(
            max,
            () => {
              let top = Bigint.of_int(max);
              expect(
                "nat_of_string",
                or_error(n => Bigint.(n >= zero), NegativeNat),
              )
              && expect(
                   "sint_of_string",
                   or_error(
                     n => Bigint.(n <= top && n >= - top - one),
                     IntegerTooBig,
                   ),
                 );
            },
          )
        );
      },
    ),
  );

let no_digits =
  test_case("A string with no digits is zero", `Quick, () =>
    List.iter(["", "-", "+", "0x", "-0x", "0b", "0o"], ~f=text =>
      List.iter(["int_of_string", "nat_of_string", "sint_of_string"], ~f=name =>
        check(
          string,
          Printf.sprintf("%s(%S)", name, text),
          "0",
          of_string(name, text),
        )
      )
    )
  );

let tests = (
  "Atom",
  [
    same_integer,
    no_digits,
    test_case("A float prints as a decimal that reads back as it", `Quick, () =>
      List.iter(
        [
          0.0000172,
          1.72128496811e-05,
          1e20,
          1.0 /. 3.0,
          0.1,
          100.0,
          (-2.5),
          0.0,
          (-0.0),
          /* the least and the greatest float */
          5e-324,
          1.7976931348623157e308,
        ],
        ~f=f => {
          let text = Atom.to_literal(Float({ f: f }));
          check(
            bool,
            text ++ " has no digit to spare",
            true,
            needs_every_digit(f),
          );
          /* `Float.equal` would take -0.0 read back as 0.0 for the same. */
          check(
            bool,
            text,
            true,
            Util.FloatUtil.same(float_of_string(text), f),
          );
          check(
            bool,
            text ++ " is a decimal",
            true,
            String.contains(text, '.') && !String.contains(text, 'e'),
          );
        },
      )
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="Any finite float prints as a decimal that reads back as it",
        ~count=1000,
        any_float,
        f => {
          /* `any_float` draws any 64 bits, NaN and infinity included,
             and those have no decimal. */
          QCheck.assume(Float.is_finite(f));
          let text = Atom.to_literal(Float({ f: f }));
          Util.FloatUtil.same(float_of_string(text), f)
          && String.contains(text, '.')
          && !String.contains(text, 'e');
        },
      ),
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="No finite float prints more digits than it needs",
        ~count=1000,
        any_float,
        f => {
          QCheck.assume(Float.is_finite(f));
          needs_every_digit(f);
        },
      ),
    ),
    test_case("The least float prints one significant digit", `Quick, () =>
      check(
        string,
        "5e-324",
        "0." ++ String.make(323, '0') ++ "5",
        Atom.to_literal(Float({ f: 5e-324 })),
      )
    ),
    /* `Quick, so that the quick tests check it too */
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(
        ~name="Floats are equal exactly when they print alike",
        ~count=1000,
        QCheck.quad(any_float, short_digits, short_digits, exponent),
        ((a, j, k, e)) => {
          let sum = decimal(j, e) +. decimal(k, e);
          List.iter(
            [
              (a, a),
              (a, Stdlib.Float.succ(a)),
              (a, Stdlib.Float.pred(a)),
              (a, Float.neg(a)),
              (0.0, (-0.0)),
              (0.000017, 0.0000172),
              (0.1 +. 0.2, 0.3),
              (sum, float_of_string(Atom.to_literal(Float({ f: sum })))),
              /* the same sum, added in decimals */
              (sum, decimal(j + k, e)),
            ],
            ~f=((x, y)) =>
            if (!Float.is_inf(x) && !Float.is_inf(y)) {
              let (a, b) = Atom.(Float({ f: x }), Float({ f: y }));
              check(
                bool,
                Printf.sprintf("%.17g and %.17g", x, y),
                String.equal(Atom.to_literal(a), Atom.to_literal(b)),
                Atom.equal(a, b),
              );
            }
          );
          true;
        },
      ),
    ),
    test_case(
      "conversions_from: Int has one entry per other class",
      `Quick,
      () => {
        let fns = Atom.conversions_from(Atom.Int);
        check(int, "5 conversions", 5, List.length(fns));
        let names = List.map(~f=fst, fns);
        List.iter(
          ~f=
            expected =>
              check(
                bool,
                "has " ++ expected,
                true,
                List.mem(names, expected, ~equal=Poly.equal),
              ),
          [
            "sint_of_int",
            "nat_of_int",
            "float_of_int",
            "bool_of_int",
            "string_of_int",
          ],
        );
      },
    ),
    test_case(
      "conversions_from: Nat has conversions to all other classes",
      `Quick,
      () => {
        let fns = Atom.conversions_from(Atom.Nat);
        check(int, "5 conversions", 5, List.length(fns));
        let names = List.map(~f=fst, fns);
        check(
          bool,
          "no self-conversion",
          false,
          List.mem(names, "nat_of_nat", ~equal=Poly.equal),
        );
      },
    ),
    test_case(
      "compare_builtin: numeric and string classes have builtin compares",
      `Quick,
      () => {
        check(
          option(string),
          "Int",
          Some("int_compare"),
          Atom.compare_builtin(Atom.Int),
        );
        check(
          option(string),
          "SInt",
          Some("sint_compare"),
          Atom.compare_builtin(Atom.SInt),
        );
        check(
          option(string),
          "Nat",
          Some("nat_compare"),
          Atom.compare_builtin(Atom.Nat),
        );
        check(
          option(string),
          "Float",
          Some("float_compare"),
          Atom.compare_builtin(Atom.Float),
        );
        check(
          option(string),
          "String",
          Some("string_compare"),
          Atom.compare_builtin(Atom.String),
        );
      },
    ),
    test_case("compare_builtin: Bool has no builtin compare", `Quick, () =>
      check(option(string), "Bool", None, Atom.compare_builtin(Atom.Bool))
    ),
    /* `Atom.equal` compares within a class only: atoms of different
       classes are distinct even when their values coincide. */
    test_case(
      "equal: equal-valued atoms of different classes are distinct",
      `Quick,
      () => {
        let classes_of = (n, x): list((string, Atom.t)) => [
          ("Int", Int(Util.Bigint.of_int(n))),
          ("Nat", Nat(Util.Bigint.of_int(n))),
          ("SInt", SInt(n)),
          ("Float", Float({ f: x })),
        ];
        List.iter(
          [(1, 1.0), (0, 0.0), (0, (-0.0))],
          ~f=((n, x)) => {
            let atoms = classes_of(n, x);
            List.iter(atoms, ~f=((name_a, a)) =>
              List.iter(atoms, ~f=((name_b, b)) =>
                check(
                  bool,
                  Printf.sprintf("%s(%d) vs %s(%d)", name_a, n, name_b, n),
                  String.equal(name_a, name_b),
                  Atom.equal(a, b),
                )
              )
            );
          },
        );
      },
    ),
    test_case(
      "conversions_from: uses <target>_of_<source> scheme",
      `Quick,
      () => {
        let int_conversions = Atom.conversions_from(Atom.Int);
        check(
          string,
          "int->sint",
          "sint_of_int",
          fst(
            List.find_exn(int_conversions, ~f=((_, to_: Atom.cls)) =>
              Atom.equal_cls(to_, Atom.SInt)
            ),
          ),
        );
        let nat_conversions = Atom.conversions_from(Atom.Nat);
        check(
          string,
          "nat->string",
          "string_of_nat",
          fst(
            List.find_exn(nat_conversions, ~f=((_, to_: Atom.cls)) =>
              to_ == Atom.String
            ),
          ),
        );
      },
    ),
  ],
);
