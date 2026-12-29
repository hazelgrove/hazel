open Alcotest;
open Language;
open Test_Statics_Prelude;

/* A MultiHole mixing Exp and non-Exp children: statics threads the info
   map through the children left to right. Every child must land in the map,
   and only the Exp children survive elaboration, in source order, as a
   right-nested Seq. */

let tests = (
  "Statics.MultiHole",
  [
    test_case(
      "mixed Exp and Pat children are all info-mapped; Exps elaborate in order",
      `Quick,
      () => {
        let e1 = Exp.fresh(Atom(SInt(1)));
        let p = Pat.fresh(Var("x"));
        let e2 = Exp.fresh(Atom(SInt(2)));
        let term = Exp.fresh(MultiHole([Exp(e1), Pat(p), Exp(e2)]));
        let (info_map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        check(
          list(testable(Id.pp, Id.equal)),
          "children without an info entry",
          [],
          List.filter(
            [Exp.rep_id(e1), Pat.rep_id(p), Exp.rep_id(e2)], ~f=id =>
            !Id.Map.mem(info_map, id)
          ),
        );
        check(
          testable_exp,
          "elaboration",
          Exp.fresh(
            Seq(Exp.fresh(Atom(SInt(1))), Exp.fresh(Atom(SInt(2)))),
          ),
          elab,
        );
      },
    ),
  ],
);
