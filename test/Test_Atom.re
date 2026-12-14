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
  ],
);
