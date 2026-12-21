open Alcotest;
open Language;

let cls = testable(Atom.pp_cls, Atom.equal_cls);
let targets = (from_: Atom.cls): list(Atom.cls) =>
  List.map(Atom.conversions_from(from_), ~f=c =>
    snd(Atom.classes_of_conversion(c))
  );

let tests = (
  "Atom",
  [
    test_case("conversions_from: Int converts to every other class", `Quick, () =>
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
  ],
);
