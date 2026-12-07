/* Splice terms are transparent wrappers, like Parens and Projector. These
 * tests check that helpers which look through Projector also look through
 * Splice. */
open Alcotest;
open Language;
open Haz3lcore;

module F = IdTagged.FreshGrammar;

let exp_splice = (e: Exp.t): Exp.t => (Splice(e): Exp.term) |> Exp.temp;
let pat_splice = (p: Pat.t): Pat.t => (Splice(p): Pat.term) |> Pat.fresh;
let typ_splice = (t: Typ.t): Typ.t => (Splice(t): Typ.term) |> Typ.temp;

let tests = (
  "SpliceWrappers",
  [
    test_case(
      "Exp.strip_projectors removes a splice",
      `Quick,
      () => {
        let stripped = Exp.strip_projectors(exp_splice(F.Exp.int(3)));
        check(
          bool,
          "no splice left",
          true,
          switch (Exp.term_of(stripped)) {
          | Atom(Int(_)) => true
          | _ => false
          },
        );
      },
    ),
    test_case("HazelJson.exp_to_yojson looks through a splice", `Quick, () =>
      switch (HazelJson.JsonADT.yojson_to_exp(`Int(3))) {
      | Ok(exp) =>
        check(
          result(testable(Yojson.Safe.pp, Yojson.Safe.equal), string),
          "spliced JSON value",
          Ok(`Int(3)),
          HazelJson.JsonADT.exp_to_yojson(exp_splice(exp)),
        )
      | Error(msg) => fail("yojson_to_exp failed: " ++ msg)
      }
    ),
    test_case("Typ.is_arrow_like looks through a splice", `Quick, () =>
      check(
        bool,
        "spliced arrow",
        true,
        Typ.is_arrow_like(
          typ_splice(F.Typ.arrow(F.Typ.int(), F.Typ.int())),
        ),
      )
    ),
    test_case("Typ.weak_head_normalize removes a splice", `Quick, () =>
      check(
        string,
        "normalized cls",
        Typ.show_cls(Typ.cls_of_term(F.Typ.int().term)),
        Typ.show_cls(
          Typ.cls_of_term(
            Typ.weak_head_normalize(
              Builtins.ctx_init(None),
              typ_splice(F.Typ.int()),
            ).
              term,
          ),
        ),
      )
    ),
    test_case(
      "Pat and Typ cls_of_term look through a splice, like Exp",
      `Quick,
      () => {
        check(
          string,
          "pat",
          Pat.show_cls(Pat.cls_of_term(F.Pat.var("x").term)),
          Pat.show_cls(Pat.cls_of_term(pat_splice(F.Pat.var("x")).term)),
        );
        check(
          string,
          "typ",
          Typ.show_cls(Typ.cls_of_term(F.Typ.int().term)),
          Typ.show_cls(Typ.cls_of_term(typ_splice(F.Typ.int()).term)),
        );
      },
    ),
    test_case(
      "ModuleHelpers.pat_for_bound_name looks through a splice",
      `Quick,
      () => {
        let found =
          ModuleHelpers.pat_for_bound_name(
            "x",
            F.Pat.tuple([pat_splice(F.Pat.var("x")), F.Pat.var("y")]),
          );
        check(
          bool,
          "finds the var under the splice",
          true,
          switch (found.term) {
          | Var("x") => true
          | _ => false
          },
        );
      },
    ),
  ],
);
