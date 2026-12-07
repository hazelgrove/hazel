open Alcotest;
open Language;
open Poly;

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
        List.iter([Exp.rep_id(e1), Pat.rep_id(p), Exp.rep_id(e2)], ~f=id =>
          check(
            bool,
            "child has an info entry",
            true,
            Id.Map.mem(info_map, id),
          )
        );
        switch (elab.term) {
        | Seq({term: Atom(SInt(1)), _}, {term: Atom(SInt(2)), _}) => ()
        | _ => fail("expected Seq(1, 2)")
        };
      },
    ),
  ],
);
