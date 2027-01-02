open Alcotest;
open Language;

let cls = testable(Atom.pp_cls, Atom.equal_cls);
let targets = (from_: Atom.cls): list(Atom.cls) =>
  List.map(Atom.conversions_from(from_), ~f=c =>
    snd(Atom.classes_of_conversion(c))
  );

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
    Atom.to_literal(Float(f))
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

/* Print the common operand once, and format a message only on failure. */
let check_float = (x, ys) =>
  if (!Float.is_inf(x)) {
    let a = Atom.Float(x);
    let printed = Atom.to_literal(a);
    List.iter(ys, ~f=y =>
      if (!Float.is_inf(y)) {
        let b = Atom.Float(y);
        let same = String.equal(printed, Atom.to_literal(b));
        if (!Bool.equal(same, Atom.equal(a, b))) {
          failf("%.17g and %.17g: same spelling = %b", x, y, same);
        };
      }
    );
  };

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
          let text = Atom.to_literal(Float(f));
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
        Atom.to_literal(Float(5e-324)),
      )
    ),
    test_case(
      "Float equality at signed zero and rounding boundaries", `Quick, () =>
      List.iter(
        [(0.0, (-0.0)), (0.000017, 0.0000172), (0.1 +. 0.2, 0.3)],
        ~f=((x, y)) =>
        check_float(x, [y])
      )
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=500,
      ~count=1000,
      "Floats are equal exactly when they print alike",
      QCheck.quad(any_float, short_digits, short_digits, exponent),
      ((a, j, k, e)) => {
        check_float(
          a,
          [a, Stdlib.Float.succ(a), Stdlib.Float.pred(a), Float.neg(a)],
        );
        let sum = decimal(j, e) +. decimal(k, e);
        /* The sum read back and the same sum added in decimals. */
        check_float(
          sum,
          [
            float_of_string(Atom.to_literal(Float(sum))),
            decimal(j + k, e),
          ],
        );
        true;
      },
    )
  @ [
    test_case(
      "conversions_from: Int converts to every other class", `Quick, () =>
      check(
        list(cls),
        "targets",
        [SInt, Nat, Float, Bool, String],
        targets(Atom.Int),
      )
    ),
    test_case("conversions_from: no self-conversion", `Quick, () =>
      List.iter(Atom.all_of_cls, ~f=c =>
        check(
          bool,
          Atom.show_cls(c),
          false,
          List.mem(targets(c), c, ~equal=Atom.equal_cls),
        )
      )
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
  ],
);
