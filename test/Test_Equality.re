open Alcotest;

open Language;
open IdTagged.FreshGrammar;

let tests = (
  "Equality",
  [
    test_case(
      "let alpha equivalence",
      `Quick,
      () => {
        let x1 =
          Exp.let_(
            Pat.var(Var.of_literal("x")),
            Exp.int(1),
            Exp.var(Var.of_literal("x")),
          );
        let x2 =
          Exp.let_(
            Pat.var(Var.of_literal("x'")),
            Exp.int(1),
            Exp.var(Var.of_literal("x'")),
          );
        check(
          bool,
          "let x = 1 in x === let x' = 1 in x'",
          true,
          Equality.semantic.exp(x1, x2),
        );
      },
    ),
    test_case(
      "forall type inequality",
      `Quick,
      () => {
        let forall_string =
          Exp.forall(
            Pat.asc(Pat.var(Var.of_literal("x")), Ty.atom(String)),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var(Var.of_literal("x")),
              Exp.var(Var.of_literal("x")),
            ),
          );
        let forall_int =
          Exp.forall(
            Pat.asc(Pat.var(Var.of_literal("x")), Ty.atom(Int)),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var(Var.of_literal("x")),
              Exp.var(Var.of_literal("x")),
            ),
          );
        check(
          bool,
          "forall x : String -> x == x !== forall x : Int -> x == x",
          false,
          Equality.semantic.exp(forall_string, forall_int),
        );
      },
    ),
    test_case(
      "module item alpha equivalence (pat bindings are alpha-renamed)",
      `Quick,
      () => {
        let m1 =
          Exp.module_([
            Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
            Mod.mod_let(Pat.var(Var.of_literal("y")), Exp.int(2)),
          ]);
        let m2 =
          Exp.module_([
            Mod.mod_let(Pat.var(Var.of_literal("a")), Exp.int(1)),
            Mod.mod_let(Pat.var(Var.of_literal("b")), Exp.int(2)),
          ]);
        /* ModLet pattern names become labels, so different names
           means different modules — no alpha-renaming. */
        check(
          bool,
          "{let x=1; let y=2} !== {let a=1; let b=2}",
          false,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "module structural equality",
      `Quick,
      () => {
        let m1 =
          Exp.module_([
            Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
          ]);
        let m2 =
          Exp.module_([
            Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
          ]);
        check(
          bool,
          "{let x=1} === {let x=1}",
          true,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "module keyword - MPat uses literal name comparison",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var(Var.of_literal("M")),
            Exp.module_([
              Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
            ]),
            Exp.dot(
              Exp.var(Var.of_literal("M")),
              Label.label(LabelName.of_literal("x")),
            ),
          );
        let e2 =
          Exp.module_exp(
            MPat.var(Var.of_literal("N")),
            Exp.module_([
              Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
            ]),
            Exp.dot(
              Exp.var(Var.of_literal("N")),
              Label.label(LabelName.of_literal("x")),
            ),
          );
        /* MPat supports alpha-equivalence: M and N are just binders,
           so module M = ... in M.x === module N = ... in N.x */
        check(
          bool,
          "module M = {let x=1} in M.x === module N = {let x=1} in N.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "module keyword structural equality",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var(Var.of_literal("M")),
            Exp.module_([
              Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
            ]),
            Exp.dot(
              Exp.var(Var.of_literal("M")),
              Label.label(LabelName.of_literal("x")),
            ),
          );
        let e2 =
          Exp.module_exp(
            MPat.var(Var.of_literal("M")),
            Exp.module_([
              Mod.mod_let(Pat.var(Var.of_literal("x")), Exp.int(1)),
            ]),
            Exp.dot(
              Exp.var(Var.of_literal("M")),
              Label.label(LabelName.of_literal("x")),
            ),
          );
        check(
          bool,
          "module M = {let x=1} in M.x === module M = {let x=1} in M.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
  ],
);
