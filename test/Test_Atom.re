open Alcotest;
open Language;
open Poly;

let tests = (
  "Atom",
  [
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
    /* `Atom.same` compares within a class only: atoms of different
       classes are distinct even when their values coincide. */
    test_case(
      "same: equal-valued atoms of different classes are distinct",
      `Quick,
      () => {
        let classes_of = (n, x): list((string, Atom.t)) => [
          ("Int", Int(Util.Bigint.of_int(n))),
          ("Nat", Nat(Util.Bigint.of_int(n))),
          ("SInt", SInt(n)),
          ("Float", Float(x)),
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
                  Atom.same(a, b),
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
    test_case(
      "to_literal: floats print the shortest literal that reads back exactly",
      `Quick,
      () =>
      List.iter(
        ~f=
          ((f, expected)) =>
            check(string, expected, expected, Atom.to_literal(Float(f))),
        [
          (3.141592653589793, "3.141592653589793"),
          (0.1, "0.1"),
          (0.1 +. 0.2, "0.30000000000000004"),
          (0.0000001, "1e-07"),
          (123456789.123, "123456789.123"),
          (1e300, "1e300"),
          (3., "3."),
          ((-2.), "-2."),
          (0., "0."),
          (Float.infinity, "inf"),
          (Float.neg_infinity, "-inf"),
          (Float.nan, "nan"),
          ((-0.), "-0."),
          (5e-324, "5e-324"),
          (1e-310, "1e-310"),
        ],
      )
    ),
    test_case(
      "to_literal: float literals re-lex as the same float", `Quick, () =>
      List.iter(
        ~f=
          f => {
            let lit = Atom.to_literal(Float(f));
            check(
              bool,
              lit ++ " is a float token",
              true,
              Token.is_float(lit),
            );
            check(
              bool,
              lit ++ " reads back exactly",
              true,
              Float.equal(Float.of_string(lit), f),
            );
          },
        [
          3.141592653589793,
          0.1 +. 0.2,
          0.0000001,
          1e-300,
          1e300,
          Float.max_finite_value,
          5e-324,
          123456789.123,
          42.,
          (-1.5),
        ],
      )
    ),
  ],
);
