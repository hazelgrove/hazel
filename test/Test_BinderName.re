open Alcotest;
open Haz3lcore;
open Language;

let tests = (
  "BinderName",
  [
    test_case(
      "pattern, type-pattern and module-pattern binder names",
      `Quick,
      () => {
        check(
          option(string),
          "single var",
          Some("x"),
          BinderName.pat(Pat.fresh(Var("x"))),
        );
        check(
          option(string),
          "tuple pattern skips field label",
          Some("(a, b)"),
          BinderName.pat(
            Pat.fresh(
              Tuple([
                Grammar.Unlabeled(Pat.fresh(Var("a"))),
                TupleEntry.labeled("lbl", Pat.fresh(Var("b"))),
              ]),
            ),
          ),
        );
        check(
          option(string),
          "wildcard binds nothing",
          None,
          BinderName.pat(Pat.fresh(Wild)),
        );
        check(
          option(string),
          "type alias head",
          Some("T"),
          BinderName.tpat(TPat.fresh(Var(TyVar.of_written("T")))),
        );
        check(
          option(string),
          "module binder",
          Some("M"),
          BinderName.mpat(MPat.fresh(Var("M"))),
        );
      },
    ),
  ],
);
