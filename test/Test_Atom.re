open Alcotest;
open Language;
open Poly;

let tests = (
  "Atom",
  [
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
          let text = Atom.to_literal(Float(f));
          /* the shortest such decimal: one digit fewer reads back as
             another float */
          let shorter = String.drop_suffix(text, 1);
          check(
            bool,
            text ++ " has no digit to spare",
            false,
            String.is_suffix(shorter, ~suffix=".")
              ? false : Float.equal(float_of_string(shorter), f),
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
        QCheck.float,
        f => {
          /* `QCheck.float` draws any 64 bits, NaN and infinity included,
             and those have no decimal. */
          QCheck.assume(Float.is_finite(f));
          let text = Atom.to_literal(Float(f));
          Util.FloatUtil.same(float_of_string(text), f)
          && String.contains(text, '.')
          && !String.contains(text, 'e');
        },
      ),
    ),
    test_case("The least float prints one significant digit", `Quick, () =>
      check(
        string,
        "5e-324",
        "0." ++ String.make(323, '0') ++ "5",
        Atom.to_literal(Float(5e-324)),
      )
    ),
    test_case(
      "Floats are equal exactly when they print alike",
      `Quick,
      () => {
        let floats = [0.0, (-0.0), 0.000017, 0.0000172, 0.1 +. 0.2, 0.3];
        List.iter(floats, ~f=a =>
          List.iter(
            floats,
            ~f=b => {
              let (a, b) = Atom.(Float(a), Float(b));
              check(
                bool,
                Atom.to_literal(a) ++ " and " ++ Atom.to_literal(b),
                String.equal(Atom.to_literal(a), Atom.to_literal(b)),
                Atom.equal(a, b),
              );
            },
          )
        );
      },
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
