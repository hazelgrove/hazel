open Alcotest;
open Language;

let cls = testable(Atom.pp_cls, Atom.equal_cls);

let tests = (
  "Atom",
  [
    test_case("conversions_from: Int converts to every other class", `Quick, () =>
      check(
        list(cls),
        "targets",
        [SInt, Nat, Float, Bool, String],
        Atom.conversions_from(Atom.Int),
      )
    ),
    test_case("conversions_from: no self-conversion", `Quick, () =>
      List.iter(Atom.all_of_cls, ~f=c =>
        check(
          bool,
          Atom.show_cls(c),
          false,
          List.mem(Atom.conversions_from(c), c, ~equal=Atom.equal_cls),
        )
      )
    ),
  ],
);
